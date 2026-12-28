-- | Tests of the sort keys of origins ('sortKeyIn', 'keyBetween') and of reading an origin back from its text ('readOrigin'),
--   by which the Atlas keeps the order of the elements of a script (issue #1781).
--   They need no files, so the paths of Windows are tested on every platform.
module Ampersand.Test.Twin.OriginTest
  ( twinOriginTest,
  )
where

import Ampersand.Basics
import Ampersand.Input.ADL1.FilePos
import qualified RIO.List as L
import qualified RIO.Text as T

twinOriginTest :: (HasLogFunc env) => RIO env Bool
twinOriginTest = do
  logInfo "Starting tests of the sort keys of origins."
  let failed = [check | (check, False) <- checks]
  mapM_ (\check -> logError $ "  failed: " <> display check) failed
  if null failed
    then logInfo $ "✅ Passed: " <> display (length checks) <> " checks of the sort keys of origins."
    else logError "❗❗❗ Failed: sort keys of origins."
  pure (null failed)

checks :: [(Text, Bool)]
checks =
  [ ( "the keys of places in a file sort as text in the order of file, line and column",
      let places = [("a.adl", 9, 40), ("a.adl", 12, 3), ("a.adl", 12, 10), ("a.adl", 100, 1), ("b.adl", 1, 1)]
          keys = [sortKeyIn ["a.adl", "b.adl"] (FileLoc (FilePos f l c) "") | (f, l, c) <- places]
       in all isJust keys && L.sort keys == keys
    ),
    ( "a line of seven digits sorts after a line of six digits",
      sortKeyIn ["a.adl"] (loc "a.adl" 999999 1) < sortKeyIn ["a.adl"] (loc "a.adl" 1234567 1)
    ),
    ( "a place of an Atlas keeps its key, and an origin without a place in a script has none",
      sortKeyIn [] (AtlasLoc "15") == Just "15" && isNothing (sortKeyIn [] OriginAtlas) && isNothing (sortKeyIn [] OriginUnknown)
    ),
    ( "a key between two keys lies strictly between them",
      and [lo < k && k < hi | (lo, hi) <- pairsOfKeys, let k = keyBetween (Just lo) (Just hi)]
    ),
    ( "a key before the first and after the last lies outside them",
      and [keyBetween Nothing (Just k) < k && keyBetween (Just k) Nothing > k | k <- keysOfFile]
    ),
    ( "a hundred elements put one after another at the same place come in the order they were put there",
      let lo = keyOf 3
          hi = keyOf 4
          inserted = L.scanl (\k _ -> keyBetween (Just k) (Just hi)) lo [1 .. 100 :: Int]
       in L.sort inserted == inserted && L.nub inserted == inserted && all (< hi) inserted
    ),
    ( "a hundred elements put one before another at the same place come in the reverse order",
      let lo = keyOf 3
          hi = keyOf 4
          inserted = L.scanl (\k _ -> keyBetween (Just lo) (Just k)) hi [1 .. 100 :: Int]
       in L.sort inserted == reverse inserted && all (> lo) inserted
    ),
    ( "no key that keyBetween makes ends in 0, so another key always fits next to it",
      and [maybe False (/= '0') (lastChar (keyBetween lo hi)) | lo <- Nothing : (Just <$> keysOfFile), hi <- Nothing : (Just <$> keysOfFile), lo < hi || isNothing hi]
    ),
    ( "an origin read back from its text is the same origin, also for a path of Windows",
      and
        [ readOrigin (tshow o) == o
          | o <-
              [ loc "realty.adl" 12 3,
                loc "/tmp/proj/realty.adl" 7 1,
                loc "C:\\Users\\ann\\realty.adl" 7 1,
                AtlasLoc "212135"
              ]
        ]
    ),
    ( "a text that is no place stays the same text",
      readOrigin "Atlas@" == Origin "Atlas@" && readOrigin "some text" == Origin "some text"
    )
  ]
  where
    loc f l c = FileLoc (FilePos f l c) ""
    keyOf l = fromMaybe "" (sortKeyIn ["a.adl"] (loc "a.adl" l 1))
    keysOfFile = [keyOf l | l <- [1, 2, 9, 10, 99, 100]]
    pairsOfKeys = [(a, b) | a <- keysOfFile <> ["15", "151", "19"], b <- keysOfFile <> ["15", "151", "19"], a < b]
    lastChar = listToMaybe . reverse . T.unpack
