-- | The round trip of a population through a spreadsheet.
--   @ampersand population --output-format XLSX@ writes the population of a script to a .xlsx file,
--   and a script that INCLUDEs that file reads it back. Every pair must come back, in its direction.
--
--   The population that the test uses is the meta-population of the scripts of the round trip over
--   FormalAmpersand (recipe Grind), because it has relations that are stored in the table of their target,
--   relations that are stored in a table of their own, and specialisations that share a table.
module Ampersand.Test.Population.XlsxRoundtripTests
  ( doAllXlsxRoundtripTests,
  )
where

import Ampersand.ADL1
import Ampersand.Basics
import Ampersand.FSpec.FSpec (FSpec (..))
import Ampersand.FSpec.ToFSpec.CreateFspec (createFspec)
import Ampersand.Input.ADL1.CtxError (Guarded (..))
import Ampersand.Input.Xslx.XLSX (parseXlsxFile)
import Ampersand.Misc.HasClasses (FSpecGenOpts (..), Recipe (..))
import Ampersand.Options.FSpecGenOptsParser (defFSpecGenOpts)
import Ampersand.Output.Population2Xlsx (fSpec2PopulationXlsx)
import Ampersand.Types.Config (HasRunner, extendWith)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified RIO.ByteString.Lazy as BL
import RIO.Directory (createDirectoryIfMissing, getTemporaryDirectory, listDirectory, removeDirectoryRecursive)
import RIO.FilePath (takeBaseName, takeExtension, (</>))
import qualified RIO.List as L
import qualified RIO.Map as Map
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T
import RIO.Time (getCurrentTime)

-- | The scripts whose meta-population makes the round trip through a spreadsheet.
scriptFolder :: FilePath
scriptFolder = "testing/Travis/testcases/FormalAmpersandRoundtrip"

doAllXlsxRoundtripTests :: (HasRunner env) => RIO env Bool
doAllXlsxRoundtripTests = do
  files <- L.sort . filter ((== ".adl") . takeExtension) <$> listDirectory scriptFolder
  results <- mapM (roundtrip . (scriptFolder </>)) files
  pure (not (null files) && and results)

-- | The pairs of a population per relation name, with every atom as text.
type Pairs = Map.Map Text (Set.Set (Text, Text))

roundtrip :: (HasRunner env) => FilePath -> RIO env Bool
roundtrip file = do
  -- The spreadsheet is read as with --no-trim-cellvalues: trimming is meant for spreadsheets that people fill in,
  -- and it removes the spaces around a text that a script wrote, such as the PRAGMA " works on ".
  let opts = (defFSpecGenOpts (file NE.:| [])) {xrecipe = Grind, xtrimXLSXCells = False}
  extendWith opts $ do
    gFSpec <- createFspec
    case gFSpec of
      Errors es -> failWith ("does not compile with the recipe Grind: " <> tshow (NE.toList es))
      Checked fSpec _ -> do
        tmp <- (</> ("ampersand-xlsx-roundtrip-" <> takeBaseName file)) <$> getTemporaryDirectory
        createDirectoryIfMissing True tmp
        let xlsxFile = tmp </> "population.xlsx"
        now <- utcTimeToPOSIXSeconds <$> getCurrentTime
        BL.writeFile xlsxFile (fSpec2PopulationXlsx now fSpec)
        parsed <- parseXlsxFile Nothing xlsxFile
        removeDirectoryRecursive tmp
        case parsed of
          Errors es -> failWith ("the spreadsheet cannot be read: " <> tshow (NE.toList es))
          Checked (pCtx, _) _ ->
            case differences (written fSpec) (readBack pCtx) of
              [] -> do
                logInfo . display $ "✅ Passed: the population of " <> T.pack file <> " makes the round trip through a spreadsheet"
                pure True
              ds -> failWith (T.intercalate "; " (take 5 ds))
  where
    failWith msg = do
      logError . display $ "❗❗❗ Failed: the population of " <> T.pack file <> " through a spreadsheet: " <> msg
      pure False

-- | The pairs that the spreadsheet holds: the population of every relation of the script.
written :: FSpec -> Pairs
written fSpec =
  Map.fromListWith
    (<>)
    [ (fullName rel, Set.fromList [(aText (apLeft p), aText (apRight p)) | p <- toList (pairsInExpr fSpec (EDcD rel))])
      | rel <- toList (vrels fSpec)
    ]
  where
    aText :: AAtomValue -> Text
    aText v = case v of
      AAVString {aavtxt = t} -> t
      AAVInteger _ i -> tshow i
      AAVFloat _ x -> number x
      AAVBoolean _ b -> tshow b
      other -> tshow other

-- | The pairs that a script reads back from the spreadsheet.
readBack :: P_Context -> Pairs
readBack pCtx =
  Map.fromListWith
    (<>)
    [ (fullName (p_nrnm (p_nmdr pop)), Set.fromList [(pText (ppLeft p), pText (ppRight p)) | p <- p_popps pop])
      | pop@P_RelPopu {} <- ctx_pops pCtx
    ]
  where
    pText :: PAtomValue -> Text
    pText v = case v of
      ScriptString _ t -> t
      XlsxString _ t -> t
      ScriptInt _ i -> tshow i
      XlsxDouble _ x -> number x
      ScriptFloat _ x -> number x
      ComnBool _ b -> tshow b
      other -> tshow other

-- | A number as text, without a fraction when it is whole, because a spreadsheet keeps every number as a double.
number :: Double -> Text
number x
  | x == fromInteger (round x) = tshow (round x :: Integer)
  | otherwise = tshow x

-- | What differs per relation name. A relation that is empty is absent from the spreadsheet,
--   so only a relation with pairs counts.
differences :: Pairs -> Pairs -> [Text]
differences w r =
  [ nm
      <> ": "
      <> tshow (Set.size (ws Set.\\ rs))
      <> " pairs are lost, "
      <> tshow (Set.size (rs Set.\\ ws))
      <> " come back that were not written"
      <> maybe "" (\p -> ", for instance " <> tshow p) (listToMaybe (Set.toList (ws Set.\\ rs) <> Set.toList (rs Set.\\ ws)))
    | nm <- Set.toList (Map.keysSet w <> Map.keysSet r),
      let ws = Map.findWithDefault Set.empty nm w
          rs = Map.findWithDefault Set.empty nm r,
      ws /= rs
  ]
