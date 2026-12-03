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
import Ampersand.FSpec.FSpec (violationsOfInvariants)
import Ampersand.FSpec.ToFSpec.CreateFspec (MetaModel (..), grindInto)
import Ampersand.Input.Parsing (parseFilesTransitive, parseFormalAmpersand)
import Ampersand.Misc.HasClasses (Roots (..))
import Ampersand.Options.FSpecGenOptsParser (defFSpecGenOpts)
import Ampersand.Types.Config (HasRunner, extendWith)
import RIO.Directory (listDirectory)
import RIO.FilePath (takeExtension, takeFileName, (</>))
import qualified RIO.List as L
import qualified RIO.Map as Map
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T
import System.Environment (lookupEnv)

-- | The folder with the scripts that make the round trip.
scriptFolder :: FilePath
scriptFolder = "testing/Travis/testcases/FormalAmpersandRoundtrip"

doAllFormalAmpersandRoundtripTests :: (HasRunner env) => RIO env Bool
doAllFormalAmpersandRoundtripTests = do
  corpus <- liftIO (lookupEnv "AMPERSAND_ROUNDTRIP_CORPUS")
  case corpus of
    Just listFile -> measure listFile
    Nothing -> do
      files <- L.sort . filter ((== ".adl") . takeExtension) <$> listDirectory scriptFolder
      results <- mapM (roundtrip . (scriptFolder </>)) files
      pure (not (null files) && and results)

-- | A difference that the round trip shows: the script, which comparison, and what differs.
type Finding = (FilePath, Text, Text)

-- | What the round trip of one script gives.
data Outcome
  = -- | The original does not compile, so there is nothing to grind.
    Unreadable Text
  | -- | The script could not be restored, or the restored script does not compile.
    NotRestored Text
  | -- | The script was restored, with the differences that the comparisons found.
    Restored [Finding]

outcomeOf :: (HasRunner env) => FilePath -> RIO env Outcome
outcomeOf file = do
  let fSpecGenOpts = defFSpecGenOpts (file NE.:| [])
  extendWith fSpecGenOpts $ do
    env <- ask
    -- The script is read as the compiler reads it, so that the statements outside the context,
    -- such as INTERFACE ... ON and FRONTEND, are part of it.
    (_, parsed) <- parseFilesTransitive (Roots (file NE.:| []))
    let compile pCtx = do
          aCtx <- pCtx2aCtx env pCtx
          pure (aCtx, metaPopulation (transformersFormalAmpersand (makeFSpec env aCtx)))
        errorsOf es = T.intercalate "; " (tshow <$> NE.toList es)
    pure $ case parsed >>= compile of
      Errors es -> Unreadable (errorsOf es)
      Checked (aCtx1, mp1) _ -> case restoreContext mp1 >>= compile of
        Errors es -> NotRestored (errorsOf es)
        Checked (aCtx2, mp2) _ ->
          Restored
            ( populationFindings file mp1 mp2
                <> exportFindings file (showA (withoutPopulations aCtx1)) (showA (withoutPopulations aCtx2))
                <> metaFindings file aCtx1 aCtx2
                <> boxOrderFindings file mp1
            )

-- | The meta-population of a script, together with FormalAmpersand, violates no invariant of FormalAmpersand.
--   This validates the meatgrinder: a transformer that writes a wrong pair, or misses one, breaks a rule.
--   It holds for every script, also for one whose way back is a known gap.
faRuleViolations :: (HasRunner env) => FilePath -> RIO env [Text]
faRuleViolations file = extendWith (defFSpecGenOpts (file NE.:| [])) $ do
  env <- ask
  (_, parsed) <- parseFilesTransitive (Roots (file NE.:| []))
  case parsed >>= pCtx2aCtx env of
    Errors _ -> pure [] -- the round trip reports a script that does not compile
    Checked aCtx _ -> do
      formalAmpersand <- parseFormalAmpersand
      meta <- grindInto FormalAmpersand (pure (makeFSpec env aCtx))
      pure $ case (\fa m -> makeFSpec env <$> pCtx2aCtx env (fa `mergeContexts` m)) <$> formalAmpersand <*> meta of
        Errors es -> ["FormalAmpersand with the meta-population does not compile: " <> T.intercalate "; " (tshow <$> NE.toList es)]
        Checked (Errors es) _ -> ["FormalAmpersand with the meta-population does not compile: " <> T.intercalate "; " (tshow <$> NE.toList es)]
        Checked (Checked fSpec _) _ ->
          [ fullName r <> " (" <> tshow (origin r) <> "): " <> tshow (Set.size vs) <> " violations, for instance " <> T.intercalate ", " (pairText <$> take 2 (toList vs))
            | (r, vs) <- violationsOfInvariants fSpec
          ]
  where
    pairText p = "(" <> showValADL (apLeft p) <> ", " <> showValADL (apRight p) <> ")"

roundtrip :: (HasRunner env) => FilePath -> RIO env Bool
roundtrip file = do
  violations <- faRuleViolations file
  mapM_ (\v -> logError . display $ "❗ " <> T.pack file <> " (rules of FormalAmpersand): " <> v) violations
  restored <- roundtripOnly file
  pure (null violations && restored)

roundtripOnly :: (HasRunner env) => FilePath -> RIO env Bool
roundtripOnly file = do
  outcome <- outcomeOf file
  case (lookup (takeFileName file) knownGaps, outcome) of
    (Nothing, Restored []) -> do
      logInfo . display $ "✅ Passed: the round trip over FormalAmpersand of " <> T.pack file
      pure True
    (Nothing, Restored findings) -> do
      mapM_ (\(_, leg, what) -> logError . display $ "❗ " <> T.pack file <> " (" <> leg <> "): " <> what) findings
      pure False
    -- A known gap is a restored script that differs; a script that cannot be restored is a failure, known gap or not.
    (Just reason, Restored (_ : _)) -> do
      logInfo . display $ "✅ Passed: " <> T.pack file <> " differs, as known: " <> reason
      pure True
    (Just _, Restored []) -> do
      logError . display $ "❗ " <> T.pack file <> " makes the round trip now, so remove it from knownGaps."
      pure False
    (_, Unreadable msg) -> failWith ("does not compile: " <> msg)
    (_, NotRestored msg) -> failWith ("cannot be restored: " <> msg)
  where
    failWith msg = do
      logError . display $ "❗ " <> T.pack file <> " " <> msg
      pure False

-- | A measurement over many scripts, such as the regression set, that fails on nothing.
--   The file lists one script per line; every script gives one line with its outcome,
--   and an exception in one script does not stop the others.
--   Run it with @AMPERSAND_ROUNDTRIP_CORPUS=list.txt stack exec ampersand -- test@.
measure :: (HasRunner env) => FilePath -> RIO env Bool
measure listFile = do
  files <- filter (not . T.null) . T.lines . fromRight "" <$> readFileUtf8 listFile
  mapM_ (one (length files == 1)) (T.unpack <$> files)
  pure True
  where
    -- A list of one script also shows every finding of that script.
    one detailed file = do
      result <- tryAny (outcomeOf file >>= evaluate . force')
      logInfo . display . T.intercalate "\t" $ "CORPUS" : T.pack file : case result of
        Left e -> ["exception", T.take 200 (tshow e)]
        Right (Unreadable msg) -> ["unreadable", T.take 200 msg]
        Right (NotRestored msg) -> ["not-restored", T.take 200 msg]
        Right (Restored []) -> ["restored", ""]
        Right (Restored fs@((_, leg, what) : _)) -> ["differs", tshow (length fs) <> " findings; first (" <> leg <> "): " <> T.take 200 what]
      case result of
        Right (Restored fs) | detailed -> mapM_ (\(_, leg, what) -> logInfo . display $ "  (" <> leg <> ") " <> what) fs
        _ -> pure ()
    -- The outcome is evaluated completely, so that an exception in it is caught here.
    force' o = case o of
      Restored fs -> fs `deepseq` o
      Unreadable m -> m `deepseq` o
      NotRestored m -> m `deepseq` o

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

-- | Comparison 4: a box keeps the order of its items without their positions in a script,
--   as a box that is made in an Atlas has none, and whatever order a database gives its pairs:
--   the copy without positions lists the pairs of siObjs the other way round.
--   The restore with and without those positions must agree.
boxOrderFindings :: FilePath -> MetaPopulation -> [Finding]
boxOrderFindings file mp = case (boxOrders <$> restoreContext mp, boxOrders <$> restoreContext withoutPositions) of
  (Checked withPos _, Checked withoutPos _)
    | withPos == withoutPos -> []
    | otherwise -> [(file, "box order", "without positions the items of a box come in another order: " <> tshow withoutPos)]
  _ -> [(file, "box order", "the meta-population without the positions of box items cannot be restored")]
  where
    withoutPositions =
      Map.adjust reverse ("FormalAmpersand.siObjs", "FormalAmpersand.Box", "FormalAmpersand.BoxItem")
        . Map.delete ("FormalAmpersand.origin", "FormalAmpersand.BoxItem", "FormalAmpersand.Origin")
        $ mp
    boxOrders :: P_Context -> [[Text]]
    boxOrders ctx = concatMap (orders . ifc_Obj) (ctx_ifcs ctx)
    orders :: P_BoxItem TermPrim -> [[Text]]
    orders item = case item of
      P_BoxItemTerm {obj_msub = Just P_Box {si_box = items}} -> map itemName items : concatMap orders items
      _ -> []
    itemName :: P_BoxItem TermPrim -> Text
    itemName item = maybe "" text1ToText (obj_PlainName item)

-- | The populations stay out of the round trip, in the context and in its patterns.
withoutPopulations :: A_Context -> A_Context
withoutPopulations ctx = ctx {ctxpopus = [], ctxpats = [pat {ptups = []} | pat <- ctxpats ctx]}

-- | Comparison 2: the restored context, exported, has the lines of the export of the original, populations aside.
exportFindings :: FilePath -> Text -> Text -> [Finding]
exportFindings file original restored =
  [(file, "export", "only in the original: " <> l) | l <- withoutPopulation original L.\\ lines' restored]
    <> [(file, "export", "only in the restored script: " <> l) | l <- lines' restored L.\\ withoutPopulation original]
  where
    -- White space is no content; the populations are left out of both contexts before the export.
    withoutPopulation = lines'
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
    ("Frontend.adl", "FormalAmpersand does not hold FRONTEND statements, and the export does not write them either."),
    ("SharedDatabase.adl", "FormalAmpersand does not hold a system of contexts: INCLUDES, NAMED, FRONTEND and the purposes of an included context.")
  ]
