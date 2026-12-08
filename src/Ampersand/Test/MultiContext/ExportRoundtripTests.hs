-- | The export of a system of contexts reads back as the system that was compiled.
--
--   For every script in the folder of systems that compile, the test compiles the script,
--   exports it ('exportScripts'), reads the export with the parser of the compiler and compiles it again.
--   The two compiled contexts, written out as script text, have the same lines.
--   Every context that the system includes is also an application of its own, so the test compiles
--   each of them on its own as well (option @--context@), from the original and from the export,
--   and requires the same lines; a statement that the export puts in the wrong context shows there.
--   The export itself goes through the parser, because a declaration with a prefix (DC-27)
--   is refused only there.
--
--   The interfaces of an included context are compared only from the compiled context,
--   because the joined context does not hold those of a context on another database (DC-21).
--
--   The lines are compared as sets, because the export of any script writes a role rule and a
--   representation of a pattern both inside and outside the pattern, which does not change the context.
module Ampersand.Test.MultiContext.ExportRoundtripTests
  ( doAllExportRoundtripTests,
  )
where

import Ampersand.Basics
import Ampersand.Core.A2P_Converters (aCtx2pCtx)
import Ampersand.Core.AbstractSyntaxTree (A_Context (..), ExplObj (..), Purpose (..))
import Ampersand.Core.ParseTree (foreignContexts)
import Ampersand.Core.ShowAStruct (AStruct (showA))
import Ampersand.FSpec.FSpec (originalContext)
import Ampersand.FSpec.ToFSpec.CreateFspec (createFspec)
import Ampersand.Input.ADL1.CtxError (Guarded (..))
import Ampersand.Misc.HasClasses (FSpecGenOpts (..))
import Ampersand.Options.FSpecGenOptsParser (defFSpecGenOpts)
import Ampersand.Output.ExportSystem (exportScripts)
import Ampersand.Types.Config (HasRunner, extendWith)
import RIO.Directory (listDirectory)
import RIO.FilePath (takeExtension, (</>))
import qualified RIO.List as L
import qualified RIO.NonEmpty as NE
import qualified RIO.Text as T

-- | The folder with the systems of contexts that compile.
scriptFolder :: FilePath
scriptFolder = "testing/Travis/testcases/MultiContext/shouldSucceed"

doAllExportRoundtripTests :: (HasRunner env) => RIO env Bool
doAllExportRoundtripTests = do
  files <- L.sort . filter ((== ".adl") . takeExtension) <$> listDirectory scriptFolder
  results <- mapM (exportRoundtrip . (scriptFolder </>)) files
  pure (not (null files) && and results)

-- | The compiled context of a script, as the command export gets it.
--   The text names the context of the system to compile; the empty text names the first context in the file.
compileFile :: (HasRunner env) => Text -> FilePath -> RIO env (Guarded A_Context)
compileFile context file = extendWith (defFSpecGenOpts (file NE.:| [])) {xcompiledContext = context} $ do
  fSpec <- createFspec
  pure (fSpec >>= maybe (fatal "A script compiles to a context.") pure . originalContext)

exportRoundtrip :: (HasRunner env) => FilePath -> RIO env Bool
exportRoundtrip file = do
  original <- compileFile "" file
  case original of
    Errors es -> failWith ("does not compile: " <> errorsOf es)
    Checked aCtx1 _ -> withSystemTempDirectory "ampersand-export" $ \dir -> do
      let scripts = exportScripts (dir </> "export.adl") (aCtx2pCtx aCtx1)
      mapM_ (uncurry writeFileUtf8) scripts
      oks <- mapM (sameContext dir) ("" : map fst (foreignContexts (ctxmetas aCtx1)))
      when (and oks)
        $ logInfo
        . display
        $ "✅ Passed: the export of "
        <> T.pack file
        <> " reads back as the same system ("
        <> tshow (length scripts)
        <> " file(s), "
        <> tshow (length oks)
        <> " context(s))."
      pure (and oks)
  where
    -- The context with this label (the empty label for the compiled one) compiles from the export as from the original.
    sameContext dir lbl = do
      before <- compileFile lbl file
      after <- compileFile lbl (dir </> "export.adl")
      let which = if T.null lbl then "" else " (context " <> lbl <> ")"
      case (before, after) of
        (Errors _, Errors _) -> pure True -- a context that does not compile on its own, in both
        (Checked _ _, Errors es) -> failWith ("is exported as a script that does not compile" <> which <> ": " <> errorsOf es)
        (Errors es, Checked _ _) -> failWith ("compiles only from its export" <> which <> ": " <> errorsOf es)
        (Checked a1 _, Checked a2 _) -> case (linesOf (included a1) L.\\ linesOf (included a2), linesOf (included a2) L.\\ linesOf (included a1)) of
          ([], []) -> pure True
          (lost, added) -> do
            mapM_ (\l -> logError . display $ "❗ " <> T.pack file <> which <> ": only in the original: " <> l) lost
            mapM_ (\l -> logError . display $ "❗ " <> T.pack file <> which <> ": only in the export: " <> l) added
            pure False
      where
        included a
          | T.null lbl = a
          | otherwise = a {ctxifcs = [], ctxps = [p | p <- ctxps a, not (isInterface (explObj p))]}
        isInterface x = case x of
          ExplInterface _ -> True
          _ -> False
    errorsOf es = T.intercalate "; " (tshow <$> NE.toList es)
    failWith msg = do
      logError . display $ "❗ " <> T.pack file <> " " <> msg
      pure False

-- | The lines of a compiled context as script text, without the files in which its contexts are found,
--   because the export puts them in other files.
linesOf :: A_Context -> [Text]
linesOf =
  L.nub
    . filter (\l -> not (any (`T.isPrefixOf` l) ["META \"multicontext.file\"", "META \"multicontext.stated\""]))
    . filter (not . T.null)
    . map T.strip
    . T.lines
    . showA
