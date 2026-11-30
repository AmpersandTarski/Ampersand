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
import Ampersand.Input.Parsing (parseFilesTransitive)
import Ampersand.Misc.HasClasses (Roots (..))
import Ampersand.Options.FSpecGenOptsParser (defFSpecGenOpts)
import Ampersand.Types.Config (HasRunner, extendWith)
import qualified RIO.List as L
import qualified RIO.Map as Map
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T
import RIO.Directory (listDirectory)
import RIO.FilePath (takeExtension, takeFileName, (</>))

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
  let fSpecGenOpts = defFSpecGenOpts (file NE.:| [])
  extendWith fSpecGenOpts $ do
    env <- ask
    -- The script is read as the compiler reads it, so that the statements outside the context,
    -- such as INTERFACE ... ON and FRONTEND, are part of it.
    (_, parsed) <- parseFilesTransitive (Roots (file NE.:| []))
    let compile pCtx = do
          aCtx <- pCtx2aCtx env pCtx
          pure (aCtx, metaPopulation (transformersFormalAmpersand (makeFSpec env aCtx)))
        outcome = do
          pCtx <- parsed
          (aCtx1, mp1) <- compile pCtx
          restored <- restoreContext mp1
          (aCtx2, mp2) <- compile restored
          pure (aCtx1, mp1, aCtx2, mp2)
    case outcome of
      Errors es -> report [(file, "restore", "the round trip fails: " <> T.intercalate "; " (tshow <$> NE.toList es))]
      Checked (aCtx1, mp1, aCtx2, mp2) _ ->
        report (populationFindings file mp1 mp2 <> exportFindings file (showA aCtx1) (showA aCtx2) <> metaFindings file aCtx1 aCtx2)
  where
    report findings = case (lookup (takeFileName file) knownGaps, findings) of
      (Nothing, []) -> do
        logInfo . display $ "✅ Passed: the round trip over FormalAmpersand of " <> T.pack file
        pure True
      (Nothing, _) -> do
        mapM_ (\(_, leg, what) -> logError . display $ "❗ " <> T.pack file <> " (" <> leg <> "): " <> what) findings
        pure False
      (Just reason, _ : _) -> do
        logInfo . display $ "✅ Passed: " <> T.pack file <> " differs, as known: " <> reason
        pure True
      (Just _, []) -> do
        logError . display $ "❗ " <> T.pack file <> " makes the round trip now, so remove it from knownGaps."
        pure False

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

-- | Comparison 3: the restored context has the metadata of the original.
--   The compiler keeps statements about deployment there, such as FRONTEND and the database of NAMED,
--   and neither the meatgrinder nor the export writes them, so the other comparisons cannot see their loss.
metaFindings :: FilePath -> A_Context -> A_Context -> [Finding]
metaFindings file a1 a2 =
  [(file, "metadata", "only in the original: " <> m) | m <- metas a1 L.\\ metas a2]
    <> [(file, "metadata", "only in the restored script: " <> m) | m <- metas a2 L.\\ metas a1]
  where
    metas :: A_Context -> [Text]
    metas = map (\m -> text1ToText (mtName m) <> " = " <> mtVal m) . ctxmetas

-- | The scripts that are known not to make the round trip, each with the reason.
--   Every such script holds one part of the language that FormalAmpersand does not hold yet,
--   so that a known loss does not hide another one.
knownGaps :: [(FilePath, Text)]
knownGaps =
  [ ("Represent.adl", "FormalAmpersand gives a concept without REPRESENT the type OBJECT or ALPHANUMERIC, so REPRESENT ... TYPE ALPHANUMERIC cannot be told from no REPRESENT."),
    ("Ident.adl", "FormalAmpersand holds an IDENT statement only as the rule it generates, not its concept and terms."),
    ("View.adl", "FormalAmpersand does not hold VIEW statements."),
    ("Enforce.adl", "FormalAmpersand holds an ENFORCE statement only as the rule it generates, not its relation, operator and term."),
    ("RoleTerms.adl", "FormalAmpersand holds the roles that a term after FOR denotes, not the term."),
    ("Frontend.adl", "FormalAmpersand does not hold FRONTEND statements, and the export does not write them either.")
  ]
