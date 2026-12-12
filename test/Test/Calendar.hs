-----------------------------------------------------------------------------
-- |
-- Module      :  Test.Calendar
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Tests for "ArM.Story.Calendar".
--
-----------------------------------------------------------------------------
module Test.Calendar ( calendarTests ) where

import Test.QuickCheck
import ArM.Story.Calendar

-- | All five seasons, including 'NoSeason'.
genSeason :: Gen Season
genSeason = elements [Spring, Summer, Autumn, Winter, NoSeason]

-- | A year range that is safe against integer overflow in the
-- season arithmetic.
genYear :: Gen Int
genYear = choose (-5000, 5000)

-- | seasonNext and seasonPrev are mutually inverse.
prop_season_roundtrip :: Property
prop_season_roundtrip = forAll ((,) <$> genSeason <*> genYear) $ \(s, y) ->
    let t = SeasonTime s y
    in  seasonNext (seasonPrev t) === t .&&. seasonPrev (seasonNext t) === t

-- | Four seasons make one year.
prop_season_year :: Property
prop_season_year = forAll ((,) <$> genSeason <*> genYear) $ \(s, y) ->
    s /= NoSeason ==>
        iterate seasonNext (SeasonTime s y) !! 4 === SeasonTime s (y + 1)
        .&&. iterate seasonPrev (SeasonTime s y) !! 4 === SeasonTime s (y - 1)

-- | Showing a season time and parsing it back gives the same time.
prop_show_parse_roundtrip :: Property
prop_show_parse_roundtrip = forAll ((,) <$> genSeason <*> genYear) $ \(s, y) ->
    parseSeasonTime (Just (show (SeasonTime s y))) === SeasonTime s y

-- | Special season times are parsed from their documented spellings.
prop_parse_specials :: Bool
prop_parse_specials = and
    [ parseSeasonTime Nothing            == NoTime
    , parseSeasonTime (Just "GameStart") == GameStart
    , parseSeasonTime (Just "Game Start") == GameStart
    , parseSeasonTime (Just "Start")     == GameStart
    , parseSeasonTime (Just "NoTime")    == NoTime
    , parseSeasonTime (Just "N/A")       == NoTime
    , parseSeasonTime (Just (show GameStart)) == GameStart
    , parseSeasonTime (Just (show NoTime))    == NoTime
    ]

-- | Time moves forward under the Ord instance.
prop_season_order :: Property
prop_season_order = forAll ((,) <$> genSeason <*> genYear) $ \(s, y) ->
    s /= NoSeason ==> SeasonTime s y < seasonNext (SeasonTime s y)

-- | The game season is the season following the last advancement,
-- except at game start.
prop_gameSeason :: Property
prop_gameSeason = forAll ((,) <$> genSeason <*> genYear) $ \(s, y) ->
    SeasonTime s y /= GameStart ==> gameSeason (SeasonTime s y) === seasonNext (SeasonTime s y)

prop_gameSeason_specials :: Bool
prop_gameSeason_specials =
    gameSeason GameStart == GameStart && gameSeason NoTime == NoTime

-- | showKey uses the game season, with fixed keys for special times.
prop_showKey :: Bool
prop_showKey = and
    [ showKey (SeasonTime Spring 1220) == "1220_Summer1220"
    , showKey (SeasonTime Autumn 1220) == "1220_Winter1220"
    , showKey (SeasonTime Winter 1220) == "1221_Spring1221"
    , showKey GameStart == "0010_GameStart"
    , showKey NoTime    == "9999_NoTime"
    ]

calendarTests :: [(String, Property)]
calendarTests =
    [ ("ArM.Story.Calendar: seasonNext and seasonPrev are inverse", property prop_season_roundtrip)
    , ("ArM.Story.Calendar: four seasons make one year", property prop_season_year)
    , ("ArM.Story.Calendar: show and parse round trip", property prop_show_parse_roundtrip)
    , ("ArM.Story.Calendar: special times are parsed", property prop_parse_specials)
    , ("ArM.Story.Calendar: time moves forward", property prop_season_order)
    , ("ArM.Story.Calendar: gameSeason is the next season", property prop_gameSeason)
    , ("ArM.Story.Calendar: gameSeason at special times", property prop_gameSeason_specials)
    , ("ArM.Story.Calendar: showKey uses the game season", property prop_showKey)
    ]
