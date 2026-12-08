{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}

-- | Clean a project.
module Ampersand.Commands.ExportAsADL
  ( exportAsAdl,
  )
where

import Ampersand.Basics
import Ampersand.Core.A2P_Converters (aCtx2pCtx)
import Ampersand.FSpec
import Ampersand.Misc.HasClasses
import Ampersand.Output.ExportSystem (exportScripts)
import RIO.Directory
import RIO.FilePath
import qualified RIO.Text as T

-- | For importing and analysing data, Ampersand allows you to annotate an Excel spreadsheet (.xlsx) and turn it into an Ampersand model.
-- By default 'doGenADL' exports the model to Export.adl, ready to be picked up by the user and refined by adding rules.
-- 1. To analyze data in a spreadsheet, prepare your spreadsheet, foo.xlsx,  and run "Ampersand --dataAnalysis foo.xlsx".
--    Expect to find a file "MetaModel.adl" in your working directory upon successful termination.
-- 2. To perform a round-trip test, use an Ampersand-script foo.adl and run and run "Ampersand --export foo.adl".
--    Expect to find a file "Export.adl" in your working directory which should be semantically equivalent to foo.adl.
--    A system of contexts is exported as a script per context, which the compiler reads as the system that was compiled.
exportAsAdl :: (HasOutputFile env, HasDirOutput env, HasLogFunc env) => FSpec -> RIO env ()
exportAsAdl fSpec = case originalContext fSpec of
  Nothing -> logInfo "To generate a data analysis script, your model should contain a context, but it contains a module."
  Just ctx -> do
    env <- ask
    logDebug $ "Generating data analysis script (ADL) for " <> (display . fullName) fSpec <> "..."
    liftIO $ createDirectoryIfMissing True (takeDirectory (outputFile' env))
    forM_ (exportScripts (outputFile' env) (aCtx2pCtx ctx)) $ \(file, script) -> do
      writeFileUtf8 file script
      logInfo $ ".adl-file written to: " <> display (T.pack file)
    where
      outputFile' env = view dirOutputL env </> view outputfileL env
