{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}

-- | Generate a prototype from a project.
module Ampersand.Commands.Test
  ( test,
    HasTestOpts (..),
  )
where

import Ampersand.Basics
import Ampersand.Misc.HasClasses (HasTestOpts (..))
import Ampersand.Test.Enforce.EnforceOperationTests (doAllEnforceOperationTests)
import Ampersand.Test.Express.ExpressParserTest (expressParserTest)
import Ampersand.Test.FormalAmpersand.RoundtripTests (doAllFormalAmpersandRoundtripTests)
import Ampersand.Test.FormalAmpersand.WarningsTest (formalAmpersandWarningsTest)
import Ampersand.Test.IFC.IFCBinderTest (ifcBinderTest)
import Ampersand.Test.IFC.IFCRegressionTest (ifcRegressionTest)
import Ampersand.Test.IFC.IFCWiringTest (ifcWiringTest)
import Ampersand.Test.Incremental.CandidateProperties (doAllCandidatePropertyTests)
import Ampersand.Test.Incremental.CostProfileTests (doAllCostProfileTests)
import Ampersand.Test.Incremental.Properties (doAllIncrementalPropertyTests)
import Ampersand.Test.MultiContext.ExportRoundtripTests (doAllExportRoundtripTests)
import Ampersand.Test.MultiContext.QualifyProperties (doAllQualifyPropertyTests)
import Ampersand.Test.Multitable.StorageLayoutTests (doAllStorageLayoutTests)
import Ampersand.Test.Names.IdWithoutTypeTest (idWithoutTypeTest)
import Ampersand.Test.Normalizer.ConjunctSoundnessTests (doAllConjunctSoundnessTests)
import Ampersand.Test.Parser.QuickChecks
import Ampersand.Test.Population.XlsxRoundtripTests (doAllXlsxRoundtripTests)
import Ampersand.Test.Prototype.RolesTest (prototypeRolesTest)
import Ampersand.Test.Regression (regressionTest)
import Ampersand.Test.Serve.ServeTest (serveTest)
import Ampersand.Test.Step.StepParserTest (stepParserTest)
import Ampersand.Test.Twin.OriginTest (twinOriginTest)
import Ampersand.Test.Twin.SpanTest (twinSpanTest)
import Ampersand.Test.Twin.TermsTest (twinTermsTest)
import Ampersand.Test.Twin.UpdateTest (twinUpdateTest)
import Ampersand.Test.TypeChecker.AmbiguousGeneralisationTests (doAllAmbiguousGeneralisationTests)
import Ampersand.Types.Config (HasRunner)

test :: (HasTestOpts env, HasRunner env) => RIO env ()
test = do
  idWithoutTypeTest'
  storageLayoutTest
  ambiguousGeneralisationTest
  enforceOperationTest
  conjunctSoundnessTest
  parserRoundtripTest
  formalAmpersandRoundtripTest
  formalAmpersandWarningsTest'
  prototypeRolesTest'
  xlsxRoundtripTest
  incrementalPropertyTest
  candidatePropertyTest
  costProfileTest
  qualifyPropertyTest
  exportRoundtripTest
  stepReaderTest
  expressTest
  ifcBinderTest'
  ifcWiringTest'
  ifcRegressionTest'
  serveTest'
  twinTermsTest'
  twinOriginTest'
  twinSpanTest'
  twinUpdateTest'
  regressionTest

-- | The text by which the JSON files of a prototype name a concept keeps the dots of its name space.
idWithoutTypeTest' :: (HasRunner env) => RIO env ()
idWithoutTypeTest' = do
  success <- idWithoutTypeTest
  unless success
    $ exitWith (SomeTestsFailed ["Test of the unique text of a name in a name space failed!"])

-- | The HTTP/JSON service @ampersand serve@: every endpoint answered through
--   the real application, without a network socket.
twinTermsTest' :: (HasRunner env) => RIO env ()
twinTermsTest' = do
  success <- twinTermsTest
  unless success
    $ exitWith (SomeTestsFailed ["Test of the edits on terms of a twin failed!"])

-- | The spans of elements, by which the twin replaces the text of one element in a script.
twinSpanTest' :: (HasRunner env) => RIO env ()
twinSpanTest' = do
  success <- twinSpanTest
  unless success
    $ exitWith (SomeTestsFailed ["Test of the spans of elements failed!"])

-- | The updates of a twin, each equal to the parse of the script it gives.
twinUpdateTest' :: (HasRunner env) => RIO env ()
twinUpdateTest' = do
  success <- twinUpdateTest
  unless success
    $ exitWith (SomeTestsFailed ["Test of the updates of a twin failed!"])

-- | The sort keys by which the Atlas keeps the order of the elements of a script.
twinOriginTest' :: (HasRunner env) => RIO env ()
twinOriginTest' = do
  success <- twinOriginTest
  unless success
    $ exitWith (SomeTestsFailed ["Test of the sort keys of origins failed!"])

serveTest' :: (HasRunner env) => RIO env ()
serveTest' = do
  success <- serveTest
  unless success
    $ exitWith (SomeTestsFailed ["Test of the HTTP/JSON service (ampersand serve) failed!"])

ifcRegressionTest' :: (HasRunner env) => RIO env ()
ifcRegressionTest' = do
  success <- ifcRegressionTest
  unless success
    $ exitWith (SomeTestsFailed ["IFC end-to-end regression test failed!"])

ifcBinderTest' :: (HasRunner env) => RIO env ()
ifcBinderTest' = do
  success <- ifcBinderTest
  unless success
    $ exitWith (SomeTestsFailed ["IFC binder test failed!"])

ifcWiringTest' :: (HasRunner env) => RIO env ()
ifcWiringTest' = do
  success <- ifcWiringTest
  unless success
    $ exitWith (SomeTestsFailed ["IFC wiring test failed!"])

stepReaderTest :: (HasRunner env) => RIO env ()
stepReaderTest = do
  success <- stepParserTest
  unless success
    $ exitWith (SomeTestsFailed ["STEP/Part-21 reader test failed!"])

expressTest :: (HasRunner env) => RIO env ()
expressTest = do
  success <- expressParserTest
  unless success
    $ exitWith (SomeTestsFailed ["EXPRESS schema reader test failed!"])

-- | The code-to-model bridge of the incremental evaluator (issue #1683):
--   QuickCheck properties binding the ZSet functions and the engine to the
--   lemmas of proofs/incremental/.
incrementalPropertyTest :: (HasRunner env) => RIO env ()
incrementalPropertyTest = do
  logInfo "Starting incremental-evaluator property tests."
  success <- doAllIncrementalPropertyTests
  if success
    then logInfo "✅ Passed."
    else do
      logError "❗❗❗ Failed. Incremental-evaluator property tests."
      exitWith (SomeTestsFailed ["Incremental-evaluator property test failed!"])

-- | The code-to-model bridge of the candidate calculus (issue #1684):
--   QuickCheck properties binding widen\/narrow\/candidateTerms to the
--   K-lemmas of proofs\/incremental\/Candidates.thy (claim PRF-7).
candidatePropertyTest :: (HasRunner env) => RIO env ()
candidatePropertyTest = do
  logInfo "Starting candidate-calculus property tests."
  success <- doAllCandidatePropertyTests
  if success
    then logInfo "✅ Passed."
    else do
      logError "❗❗❗ Failed. Candidate-calculus property tests."
      exitWith (SomeTestsFailed ["Candidate-calculus property test failed!"])

-- | The route classification of the cost gate (issue #1692): every DC-17
--   route class on a miniature context, plus the structural counterexample.
costProfileTest :: (HasRunner env) => RIO env ()
costProfileTest = do
  logInfo "Starting cost-profile classification tests."
  success <- doAllCostProfileTests
  if success
    then logInfo "\x2705 Passed."
    else do
      logError "\x2757\x2757\x2757 Failed. Cost-profile classification tests."
      exitWith (SomeTestsFailed ["Cost-profile classification test failed!"])

-- | The export of a system of contexts reads back as the system that was compiled (DC-27).
exportRoundtripTest :: (HasRunner env) => RIO env ()
exportRoundtripTest = do
  logInfo "Starting the round trip of the export of systems of contexts."
  success <- doAllExportRoundtripTests
  if success
    then logInfo "\x2705 Passed."
    else do
      logError "\x2757\x2757\x2757 Failed. The round trip of the export of systems of contexts."
      exitWith (SomeTestsFailed ["The round trip of the export of systems of contexts failed!"])

-- | Joining the contexts of a system: an included context contributes its names with a prefix,
--   and a context that is reached along two paths contributes them once.
qualifyPropertyTest :: (HasRunner env) => RIO env ()
qualifyPropertyTest = do
  logInfo "Starting property tests of systems of contexts (CONTEXT ... INCLUDES ...)."
  success <- doAllQualifyPropertyTests
  if success
    then logInfo "\x2705 Passed."
    else do
      logError "\x2757\x2757\x2757 Failed. Property tests of systems of contexts."
      exitWith (SomeTestsFailed ["Property test of systems of contexts failed!"])

-- | Which concepts get a table (issues #1672, #1716 and #1727): a typology is
--   stored as a whole or not at all, and a specialisation that is stored apart
--   has a table whether or not a term names it (claim PRF-13).
storageLayoutTest :: (HasRunner env) => RIO env ()
storageLayoutTest = do
  logInfo "Starting tests of the storage layout (which concepts get a table)."
  success <- doAllStorageLayoutTests
  if success
    then logInfo "\x2705 Passed."
    else do
      logError "\x2757\x2757\x2757 Failed. Tests of the storage layout."
      exitWith (SomeTestsFailed ["Test of the storage layout failed!"])

-- | A term that needs the join of two concepts with several smallest common
--   generalisations is ambiguous, with or without MULTITABLE and whatever the
--   concepts are called (issue #1794).
ambiguousGeneralisationTest :: (HasRunner env) => RIO env ()
ambiguousGeneralisationTest = do
  logInfo "Starting tests of the ambiguous generalisation (two smallest common generalisations)."
  success <- doAllAmbiguousGeneralisationTests
  if success
    then logInfo "\x2705 Passed."
    else do
      logError "\x2757\x2757\x2757 Failed. Tests of the ambiguous generalisation."
      exitWith (SomeTestsFailed ["Test of the ambiguous generalisation failed!"])

-- | The rules of an ENFORCE statement say which relation they maintain and whether
--   they add or remove pairs (issue #1762), for the set-based repair in the runtime.
enforceOperationTest :: (HasRunner env) => RIO env ()
enforceOperationTest = do
  logInfo "Starting tests of the operation that the rules of ENFORCE statements record."
  success <- doAllEnforceOperationTests
  if success
    then logInfo "\x2705 Passed."
    else do
      logError "\x2757\x2757\x2757 Failed. Tests of the rules of ENFORCE statements."
      exitWith (SomeTestsFailed ["Test of the rules of ENFORCE statements failed!"])

-- | The conjuncts of a rule have the violations of the rule itself (issue #1775):
--   a rewrite law of the normaliser that changes the meaning of a term shows here.
conjunctSoundnessTest :: (HasRunner env) => RIO env ()
conjunctSoundnessTest = do
  logInfo "Starting tests that the conjuncts of a rule have the violations of the rule."
  success <- doAllConjunctSoundnessTests
  if success
    then logInfo "\x2705 Passed."
    else do
      logError "\x2757\x2757\x2757 Failed. Conjuncts that differ from their rule."
      exitWith (SomeTestsFailed ["Test of the conjuncts of rules failed!"])

-- | The round trip over FormalAmpersand: a script, ground to its meta-population and restored from it, is the same script.
formalAmpersandRoundtripTest :: (HasRunner env) => RIO env ()
formalAmpersandRoundtripTest = do
  logInfo "Starting the round trip over FormalAmpersand (meatgrinder and its way back)."
  success <- doAllFormalAmpersandRoundtripTests
  if success
    then logInfo "\x2705 Passed."
    else do
      logError "\x2757\x2757\x2757 Failed. The round trip over FormalAmpersand."
      exitWith (SomeTestsFailed ["The round trip over FormalAmpersand failed!"])

-- | A script that RAP grinds with FormalAmpersand gets no warning about FormalAmpersand (issue #1814).
formalAmpersandWarningsTest' :: (HasRunner env) => RIO env ()
formalAmpersandWarningsTest' = do
  logInfo "Starting the test that FormalAmpersand compiles without warnings."
  success <- formalAmpersandWarningsTest
  unless success
    $ exitWith (SomeTestsFailed ["FormalAmpersand compiles with warnings!"])

-- | Every role of a script is a role of its prototype, also a role that only maintains a rule (issue #1792).
prototypeRolesTest' :: (HasRunner env) => RIO env ()
prototypeRolesTest' = do
  logInfo "Starting the test that every role of a script is a role of its prototype."
  success <- prototypeRolesTest
  unless success
    $ exitWith (SomeTestsFailed ["A role of the script is no role of the prototype!"])

-- | A population makes the round trip through a spreadsheet: every pair comes back, in its direction.
xlsxRoundtripTest :: (HasRunner env) => RIO env ()
xlsxRoundtripTest = do
  logInfo "Starting the round trip of populations through a spreadsheet (.xlsx)."
  success <- doAllXlsxRoundtripTests
  if success
    then logInfo "\x2705 Passed."
    else do
      logError "\x2757\x2757\x2757 Failed. The round trip of populations through a spreadsheet."
      exitWith (SomeTestsFailed ["The round trip of populations through a spreadsheet failed!"])

parserRoundtripTest :: (HasRunner env) => RIO env ()
parserRoundtripTest = do
  logInfo "Starting Quickcheck tests."
  success <- doAllQuickCheckPropertyTests
  if success
    then logInfo "✅ Passed."
    else do
      logError "❗❗❗ Failed. Quickcheck tests."
      exitWith (SomeTestsFailed ["Quickcheck test failed!"])
