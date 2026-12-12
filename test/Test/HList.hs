-----------------------------------------------------------------------------
-- |
-- Module      :  Test.HList
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Tests for "Data.HList".
--
-----------------------------------------------------------------------------
module Test.HList ( hlistTests ) where

import Test.QuickCheck
import Data.HList
import Test.Common ( genString )

genHList :: Gen HList
genHList = sized gen
  where
    gen 0 = hlist <$> genString
    gen n = do
        s <- genString
        k <- choose (0, 2 :: Int)
        xs <- vectorOf k (gen (n `div` 3))
        return (HList s xs)

-- | fromHList flattens the tree depth first: the header line followed
-- by the lines of the subsidiaries in order.
prop_fromHList :: Bool
prop_fromHList = and
    [ fromHList (HList "" []) == []
    , fromHList (hlist "") == []
    , fromHList (hlist "a") == [ "a" ]
    , fromHList (HList "a" [ hlist "b", hlist "c" ]) == [ "a", "b", "c" ]
    , fromHList (HList "a" [ HList "b" [ hlist "c" ] ]) == [ "a", "b", "c" ]
    , fromHList (HList "a" [ HList "" [ hlist "b" ] ]) == [ "a", "", "b" ]
    , fromHList (HList "a" [ hlist "" ]) == [ "a", "" ]
    ]

-- | indentList renders every header as a bullet, indented one level
-- further per generation.  The reference implementation works on
-- lines rather than the tree, mirroring the historical rendering
-- through the retired OList type.
prop_indentList :: Property
prop_indentList = forAll genHList $ \h ->
    fromHList (indentList h) == indentRef "+ " h

indentRef :: String -> HList -> [ String ]
indentRef s (HList x ys) = (s ++ x) : concatMap (indentRef ("    " ++ s)) ys

-- | toHList drops leading empty strings; the first remaining string
-- becomes the header and the rest single-line subsidiaries.
prop_toHList :: [ String ] -> Bool
prop_toHList xs = toHList xs == case dropWhile null xs of
    []      -> HList "" []
    (y:ys)  -> HList y (map hlist ys)

-- | appendToHList appends children at the end of the subsidiary list.
prop_appendToHList :: Property
prop_appendToHList =
    forAll ((,) <$> listOf genHList <*> genHList) $ \(ys, HList s xs) ->
        appendToHList ys (HList s xs) == HList s (xs ++ ys)

-- | maybeHList gives Nothing for an empty string.
prop_maybeHList :: String -> Bool
prop_maybeHList s = maybeHList s == (if null s then Nothing else Just (HList s []))

prop_isEmptyHList :: Bool
prop_isEmptyHList = and
    [ isEmptyHList (HList "" [])
    , not (isEmptyHList (HList "x" []))
    , not (isEmptyHList (HList "" [ hlist "x" ]))
    ]

hlistTests :: [(String, Property)]
hlistTests =
    [ ("Data.HList: fromHList flattens the tree", property prop_fromHList)
    , ("Data.HList: indentList renders bullets", property prop_indentList)
    , ("Data.HList: toHList drops leading empty strings", property prop_toHList)
    , ("Data.HList: appendToHList", property prop_appendToHList)
    , ("Data.HList: maybeHList", property prop_maybeHList)
    , ("Data.HList: isEmptyHList", property prop_isEmptyHList)
    ]
