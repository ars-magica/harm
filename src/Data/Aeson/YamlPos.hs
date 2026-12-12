-----------------------------------------------------------------------------
-- |
-- Module      :  Data.Aeson.YamlPos
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Map aeson error paths to line numbers in YAML text.
--
-- Aeson reports 'FromJSON' errors with a path into the parsed value,
-- e.g. @Error in $.design[1].spell: ...@, but by then the YAML text
-- has been parsed into an aeson value and the position in the source
-- file is lost.  This module scans the block style YAML text and
-- resolves such paths to the line number of the corresponding node,
-- so that error messages can pin-point the source location.
--
-- The scanner supports the block style used by the harm data files:
-- mappings, block sequences (including sequences at the same
-- indentation as their parent key), quoted keys and scalars,
-- multi-line quoted and plain scalars, and block scalars.  Flow
-- style is treated as opaque scalars, which are located at their own
-- line.  If the text cannot be scanned, or the path is not found, the
-- functions return 'Nothing' and the caller falls back to reporting
-- the path without a line number.
--
-----------------------------------------------------------------------------
module Data.Aeson.YamlPos
    ( Seg(..)
    , parseAesonPath
    , showSegs
    , aesonField
    , yamlPathLine
    , yamlFieldLine
    ) where

import Data.Char ( isDigit, isSpace )
import Data.List ( dropWhileEnd, isPrefixOf )

-- | One segment of an aeson error path: either a mapping key or a
-- sequence index.
data Seg = Key String | Idx Int
    deriving (Eq, Show)

-- | A scanned YAML node with its position.
data Node = Node { nodeLine :: Int, nodeKind :: Kind }
    deriving (Eq, Show)

data Kind = Scalar
          | MapK [ (String, Node, Int) ]   -- key, value, key line
          | SeqK [ Node ]
    deriving (Eq, Show)

-- | One line of YAML text: number, indentation, and content.
type Line = (Int, Int, String)

-- * Error path parsing

-- | Parse an aeson error message of the form
-- @Error in $.design[1].spell: message@ into its path segments and
-- the remaining message.  Returns 'Nothing' if the message does not
-- have this format.
parseAesonPath :: String -> Maybe ([Seg], String)
parseAesonPath s = do
    r <- after "Error in " s
    let (p, msg) = breakColon r
    segs <- parsePath p
    return (segs, msg)
  where
    breakColon t = case findSub ": " t of
        Just i -> (take i t, drop (i + 2) t)
        Nothing -> (t, "")

parsePath :: String -> Maybe [Seg]
parsePath "$" = Just []
parsePath ('$':r) = goPath r
parsePath _ = Nothing

goPath :: String -> Maybe [Seg]
goPath [] = Just []
goPath ('.':r) = let (k, r') = break (\c -> c == '.' || c == '[') r
                in  (Key k :) <$> goPath r'
goPath ('[':r) = let (ds, r') = span isDigit r
                 in  case r' of
                        (']':r'') -> (Idx (read ds) :) <$> goPath r''
                        _ -> Nothing
goPath _ = Nothing

-- | Render path segments in the aeson format, e.g. @$.a[0].b@.
showSegs :: [Seg] -> String
showSegs segs = "$" ++ concatMap f segs
  where
    f (Key k) = "." ++ k
    f (Idx i) = "[" ++ show i ++ "]"

-- | Extract the field name which failed to parse, from the two most
-- common aeson error messages:
--
-- + @key \"name\" not found@
-- + @failed to parse field name: ...@
aesonField :: String -> Maybe String
aesonField s
    | Just r <- after "failed to parse field " s
    , (k, _) <- break (== ':') r
    , not (null k) = Just (trim k)
    | Just r <- after "key \"" s
    , (k, _) <- break (== '"') r
    , not (null k) = Just k
    | otherwise = Nothing

-- * Scanning block style YAML

-- | Find the line number of the value at the given aeson path.
-- The line numbers are 1-based.  Returns 'Nothing' if the text
-- cannot be scanned or the path is not found.
yamlPathLine :: String -> [Seg] -> Maybe Int
yamlPathLine s segs = do
    root <- scanYaml s
    nodeLine <$> findPath segs root

-- | Find the line number of a key in the mapping at the given path.
-- This gives the exact line of a missing or malformed field when the
-- error message names the field, e.g. from 'aesonField'.
yamlFieldLine :: String -> [Seg] -> String -> Maybe Int
yamlFieldLine s segs k = do
    root <- scanYaml s
    n <- findPath segs root
    case nodeKind n of
        MapK es -> lookup k [ (key, kl) | (key, _, kl) <- es ]
        _ -> Nothing

-- | Scan the text and return the root node.
scanYaml :: String -> Maybe Node
scanYaml s = case yamlLines s of
    [] -> Nothing
    ((_, i, _):_) -> fst (parseBlock i (yamlLines s))

-- | Split the text into numbered lines, dropping blank lines,
-- comments, and document markers.  Comments are stripped outside
-- quoted strings.
yamlLines :: String -> [Line]
yamlLines s =
    [ (n, i, c)
    | (n, l) <- zip [1 :: Int ..] (lines s)
    , let i = length (takeWhile (== ' ') l)
    , let c = trim (stripComment l)
    , not (null c)
    , c /= "---"
    , c /= "..."
    ]

-- | Remove a trailing comment, respecting quoted strings.
stripComment :: String -> String
stripComment = go False False True
  where
    go _ _ _ [] = []
    go inS inD sp (c:cs)
      | inD = case c of
          '\\' -> case cs of
              (d:ds) -> c : d : go inS inD False ds
              [] -> [c]
          '"' -> c : go False False False cs
          _ -> c : go inS inD (c == ' ') cs
      | inS = case c of
          '\'' -> case cs of
              ('\'':ds) -> c : '\'' : go True False False ds
              _ -> c : go False False False cs
          _ -> c : go True False (c == ' ') cs
      | c == '#' && sp = []
      | c == '"' = c : go False True False cs
      | c == '\'' = c : go True False False cs
      | otherwise = c : go False False (c == ' ') cs

-- | Parse the block starting at the first line, which has the given
-- indentation.  Returns the node and the remaining lines.
parseBlock :: Int -> [Line] -> (Maybe Node, [Line])
parseBlock i ls = case ls of
    [] -> (Nothing, [])
    ((n, ind, c):_)
      | ind /= i -> (Nothing, ls)
      | isItem c -> case parseSequence i ls of
            (ns, ls') | null ns -> (Nothing, ls)
                      | otherwise -> (Just (Node n (SeqK ns)), ls')
      | otherwise -> case parseMapping i ls of
            (es, ls') | null es -> (Nothing, ls)
                      | otherwise -> (Just (Node n (MapK es)), ls')

-- | Parse a mapping at the given indentation.
parseMapping :: Int -> [Line] -> ([(String, Node, Int)], [Line])
parseMapping i ls = case ls of
    [] -> ([], [])
    ((n, ind, c):rest)
      | ind /= i -> ([], ls)
      | isItem c -> ([], ls)
      | otherwise -> case splitKey c of
          Nothing -> ([], ls)
          Just (k, v) ->
              let (node, ls') = parseValue i n v rest
                  (es, ls'') = parseMapping i ls'
              in  ((k, node, n) : es, ls'')

-- | Parse a block sequence at the given indentation.
parseSequence :: Int -> [Line] -> ([Node], [Line])
parseSequence i ls = case ls of
    [] -> ([], [])
    ((n, ind, c):_)
      | ind /= i || not (isItem c) -> ([], ls)
      | otherwise ->
          let rest = if c == "-" then "" else drop 2 c
              ki = ind + (length c - length rest)
              (node, ls') = itemNode n ki i rest ls
          in  case parseSequence i ls' of
                (ns, ls'') -> (node : ns, ls'')

-- | Parse the value of a sequence item.  The item line itself has
-- already been matched by the caller; @ls@ is the list of lines
-- starting with it, and the item content starts at virtual
-- indentation @ki@ on that line.  @i@ is the indentation of the
-- dash, and @ls'@ is the lines following the item line.
itemNode :: Int -> Int -> Int -> String -> [Line] -> (Node, [Line])
itemNode n ki i v (_:ls')
    | null v = case ls' of   -- nested block or empty value
          ((_, ind2, _):_) | ind2 > i -> case parseBlock ind2 ls' of
              (Just node, ls'') -> (node, ls'')
              (Nothing, _)      -> (Node n Scalar, ls')
          _ -> (Node n Scalar, ls')
    | isKeyLine v =     -- mapping starting on the dash line
          let (es, ls'') = parseMapping ki ((n, ki, v) : ls')
          in  (Node n (MapK es), ls'')
    | isQuote v = case closeQuote v of   -- multi-line quoted scalar
          Just _ -> (Node n Scalar, ls')
          Nothing -> (Node n Scalar, skipToClose (head v) ls')
    | otherwise =     -- plain scalar, with continuation lines
          (Node n Scalar, dropDeeper i ls')
itemNode n _ _ _ [] = (Node n Scalar, [])

-- | Parse the value of a mapping key at line @n@.  The value is
-- either on the same line, or a nested block.
parseValue :: Int -> Int -> String -> [Line] -> (Node, [Line])
parseValue i n v ls
    | null v = case ls of   -- nested block, same-indent sequence, or null
          ((_, ind2, c2):_)
              | ind2 > i -> fromBlock (parseBlock ind2 ls)
              | ind2 == i && isItem c2 -> fromBlock (parseBlock i ls)
          _ -> (Node n Scalar, ls)
    | isBlockScalar v = (Node n Scalar, dropDeeper i ls)
    | isQuote v = case closeQuote v of
          Just _ -> (Node n Scalar, ls)
          Nothing -> (Node n Scalar, skipToClose (head v) ls)
    | otherwise = (Node n Scalar, dropDeeper i ls)
  where
    -- default to an empty scalar if the nested block cannot be parsed
    fromBlock (Just node, ls') = (node, ls')
    fromBlock (Nothing, ls')   = (Node n Scalar, ls')

-- | Follow an aeson path into a scanned node.
findPath :: [Seg] -> Node -> Maybe Node
findPath [] n = Just n
findPath (Key k : ss) (Node _ (MapK es)) = do
    n <- lookup k [ (key, node) | (key, node, _) <- es ]
    findPath ss n
findPath (Idx i : ss) (Node _ (SeqK ns))
    | i >= 0, i < length ns = findPath ss (ns !! i)
findPath _ _ = Nothing

-- * Lexical helpers

-- | True if the line content is a block sequence item.
isItem :: String -> Bool
isItem c = c == "-" || "- " `isPrefixOf` c

-- | True if the content starts a quoted scalar.
isQuote :: String -> Bool
isQuote s@(_:_)= head s == '"' || head s == '\''
isQuote _ = False

-- | True if the content starts a block scalar (literal or folded).
isBlockScalar :: String -> Bool
isBlockScalar v = not (null v) && (head v == '|' || head v == '>')

-- | True if the content has the form @key: value@.
isKeyLine :: String -> Bool
isKeyLine c = splitKey c /= Nothing

-- | Split @key: value@ into key and value, handling quoted keys.
splitKey :: String -> Maybe (String, String)
splitKey ('"':cs) = do
    (k, r) <- closeD id cs
    v <- afterColon r
    return (k, v)
  where
    closeD _ [] = Nothing
    closeD acc ('\\':c:r) = closeD (acc . (c :)) r
    closeD acc ('"':r) = Just (acc [], r)
    closeD acc (c:r) = closeD (acc . (c :)) r
splitKey ('\'':cs) = do
    (k, r) <- closeS id cs
    v <- afterColon r
    return (k, v)
  where
    closeS _ [] = Nothing
    closeS acc ('\'':'\'':r) = closeS (acc . ('\'' :)) r
    closeS acc ('\'':r) = Just (acc [], r)
    closeS acc (c:r) = closeS (acc . (c :)) r
splitKey s = do
    (k, v) <- plainKey s
    return (trim k, v)

-- | Split a plain @key: value@ line.
plainKey :: String -> Maybe (String, String)
plainKey s = case colonPos 0 s of
    Nothing -> Nothing
    Just i -> Just (take i s, trim (drop (i + 1) s))
  where
    colonPos _ [] = Nothing
    colonPos i (':':r) | null r || head r == ' ' = Just i
                       | otherwise = colonPos (i + 1) r
    colonPos i (_:r) = colonPos (i + 1) r

-- | The value after the colon following a quoted key.
afterColon :: String -> Maybe String
afterColon (':':r) = Just (trim r)
afterColon [] = Just ""
afterColon _ = Nothing

-- | Check that a quoted scalar is closed on the same line.
closeQuote :: String -> Maybe ()
closeQuote ('"':cs) = go cs
  where
    go [] = Nothing
    go ('\\':_:r) = go r
    go ('"':_) = Just ()
    go (_:r) = go r
closeQuote ('\'':cs) = go cs
  where
    go [] = Nothing
    go ('\'':'\'':r) = go r
    go ('\'':_) = Just ()
    go (_:r) = go r
closeQuote _ = Just ()

-- | Drop lines until the closing quote of a multi-line scalar is
-- found.  This is approximate: any line containing the quote
-- character closes the scalar.
skipToClose :: Char -> [Line] -> [Line]
skipToClose q = go
  where
    go [] = []
    go ((_, _, c):rest) | q `elem` c = rest
                       | otherwise = go rest

-- | Drop lines indented deeper than the given level, e.g.
-- continuation lines of plain scalars and block scalar content.
dropDeeper :: Int -> [Line] -> [Line]
dropDeeper i = dropWhile (\(_, ind, _) -> ind > i)

-- | Trim leading and trailing space.
trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

-- | The text following the first occurrence of a substring, if any.
after :: String -> String -> Maybe String
after pat = go
  where
    go t | pat `isPrefixOf` t = Just (drop (length pat) t)
         | otherwise = case t of
             [] -> Nothing
             (_:r) -> go r

-- | The position of the first occurrence of a substring, if any.
findSub :: String -> String -> Maybe Int
findSub pat = go 0
  where
    go i t | pat `isPrefixOf` t = Just i
           | otherwise = case t of
               [] -> Nothing
               (_:r) -> go (i + 1) r
