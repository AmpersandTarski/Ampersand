{-# LANGUAGE ScopedTypeVariables #-}

-- | The round trip over FormalAmpersand.
--   A script is ground to a population of FormalAmpersand (the meatgrinder, 'transformersFormalAmpersand'),
--   and the script is restored from that population ('restoreContext').
--   The round trip restores everything except the atoms.
--
--   Two comparisons check it:
--
--     1. The restored script, ground again, gives the same meta-population as the original.
--        This finds what the way back loses.
--     2. The restored context, exported as a script, equals the export of the original without its populations.
--        This finds what the meatgrinder never writes, which the first comparison cannot see.
--
--   A difference that is known stands in 'knownGaps' with its reason.
--   The test fails on every other difference, and on a known gap that no longer occurs,
--   so the list shrinks as the round trip improves and cannot go stale.
module Ampersand.Test.FormalAmpersand.RoundtripTests
  ( doAllFormalAmpersandRoundtripTests,
  )
where

import Ampersand.ADL1
import Ampersand.ADL1.P2A_Converters (pCtx2aCtx)
import Ampersand.Basics
import Ampersand.Core.ShowAStruct (AStruct (showA))
import Ampersand.FSpec.ToFSpec.ADL2FSpec (makeFSpec)
import Ampersand.FSpec.Transformers (Transformer (..), transformersFormalAmpersand)
import Ampersand.Input.ADL1.CtxError (Guarded (..))
import Ampersand.Input.FromMetaPopulation (MetaPopulation, RelKey, restoreContext)
import Ampersand.Input.Parsing (parseCtx)
import Ampersand.Options.FSpecGenOptsParser (defFSpecGenOpts)
import Ampersand.Types.Config (HasRunner, extendWith)
import qualified RIO.List as L
import qualified RIO.Map as Map
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T
import RIO.Directory (listDirectory)
import RIO.FilePath (takeExtension, (</>))

-- | The folder with the scripts that make the round trip.
scriptFolder :: FilePath
scriptFolder = "testing/Travis/testcases/FormalAmpersandRoundtrip"

doAllFormalAmpersandRoundtripTests :: (HasRunner env) => RIO env Bool
doAllFormalAmpersandRoundtripTests = do
  files <- L.sort . filter ((== ".adl") . takeExtension) <$> listDirectory scriptFolder
  results <- mapM (roundtrip . (scriptFolder </>)) files
  pure (not (null files) && and results)

-- | A difference that the round trip shows: the script, which comparison, and what differs.
type Finding = (FilePath, Text, Text)

roundtrip :: (HasRunner env) => FilePath -> RIO env Bool
roundtrip file = do
  script <- fromRight "" <$> readFileUtf8 file
  let fSpecGenOpts = defFSpecGenOpts (file NE.:| [])
  extendWith fSpecGenOpts $ do
    env <- ask
    let compile pCtx = do
          aCtx <- pCtx2aCtx env pCtx
          pure (aCtx, metaPopulation (transformersFormalAmpersand (makeFSpec env aCtx)))
        outcome = do
          (pCtx, _) <- parseCtx file script
          (aCtx1, mp1) <- compile pCtx
          restored <- restoreContext mp1
          (aCtx2, mp2) <- compile restored
          pure (aCtx1, mp1, aCtx2, mp2)
    case outcome of
      Errors es -> report [(file, "restore", "the round trip fails: " <> T.intercalate "; " (tshow <$> NE.toList es))]
      Checked (aCtx1, mp1, aCtx2, mp2) _ ->
        report (populationFindings file mp1 mp2 <> exportFindings file (showA aCtx1) (showA aCtx2))
  where
    report findings = do
      let unexpected = [f | f <- findings, f `notElem` knownGaps]
          gone = [g | g@(f, _, _) <- knownGaps, f == file, g `notElem` findings]
      mapM_ (\(_, leg, what) -> logError . display $ "❗ " <> T.pack file <> " (" <> leg <> "): " <> what) unexpected
      mapM_ (\(_, leg, what) -> logError . display $ "❗ " <> T.pack file <> " (" <> leg <> "): no longer differs, so remove it from knownGaps: " <> what) gone
      if null unexpected && null gone
        then do
          logInfo . display $ "✅ Passed: the round trip over FormalAmpersand of " <> T.pack file
          pure True
        else pure False

metaPopulation :: [Transformer] -> MetaPopulation
metaPopulation ts =
  Map.fromListWith
    (<>)
    [ ((fullName (tRel t), fullName (tSrc t), fullName (tTrg t)), [(atomText (ppLeft p), atomText (ppRight p)) | p <- tPairs t])
      | t <- ts
    ]
  where
    atomText :: PAtomValue -> Text
    atomText v = case v of
      ScriptString _ x -> x
      ScriptInt _ i -> tshow i
      other -> tshow other

-- | Comparison 1: every relation of FormalAmpersand has the same pairs before and after the round trip.
populationFindings :: FilePath -> MetaPopulation -> MetaPopulation -> [Finding]
populationFindings file mp1 mp2 =
  [ (file, "meta-population", showKey k <> ": " <> tshow (Set.size only1) <> " pairs only in the original, " <> tshow (Set.size only2) <> " only in the restored script")
    | k <- Set.toList (Map.keysSet mp1 <> Map.keysSet mp2),
      let s1 = Set.fromList (Map.findWithDefault [] k mp1)
          s2 = Set.fromList (Map.findWithDefault [] k mp2)
          only1 = s1 Set.\\ s2
          only2 = s2 Set.\\ s1,
      s1 /= s2
  ]
    <> [ (file, "meta-population detail", showKey k <> " " <> side <> ": " <> tshow p)
         | k <- Set.toList (Map.keysSet mp1 <> Map.keysSet mp2),
           let s1 = Set.fromList (Map.findWithDefault [] k mp1)
               s2 = Set.fromList (Map.findWithDefault [] k mp2),
           (side, ps) <- [("only in the original", s1 Set.\\ s2), ("only in the restored script", s2 Set.\\ s1)],
           p <- take 3 (Set.toList ps)
       ]
  where
    showKey :: RelKey -> Text
    showKey (r, s, t) = r <> "[" <> s <> "*" <> t <> "]"

-- | Comparison 2: the restored context, exported, has the lines of the export of the original, populations aside.
exportFindings :: FilePath -> Text -> Text -> [Finding]
exportFindings file original restored =
  [(file, "export", "only in the original: " <> l) | l <- withoutPopulation original L.\\ lines' restored]
    <> [(file, "export", "only in the restored script: " <> l) | l <- lines' restored L.\\ withoutPopulation original]
  where
    -- White space is no content, and the populations stay out of the round trip.
    withoutPopulation = filter (not . ("POPULATION " `T.isInfixOf`)) . lines'
    lines' = filter (not . T.null . T.strip) . T.lines

-- | The differences that are known, each with the reason why the round trip has it.
knownGaps :: [Finding]
knownGaps =
  [ -- FormalAmpersand gives a concept without REPRESENT the type OBJECT or ALPHANUMERIC,
    -- so a REPRESENT ... TYPE ALPHANUMERIC cannot be told from no REPRESENT at all.
    (core, "export", "only in the original: REPRESENT Name TYPE ALPHANUMERIC")
  ]
  where
    core = scriptFolder </> "Core.adl"
