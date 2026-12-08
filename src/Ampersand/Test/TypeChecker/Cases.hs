-- | A small runner for tests of the type checker that read its message.
--
--   The regression runner compares exit codes, so it cannot tell one kind of
--   type error from another. A 'Case' sends a script through the real pipeline
--   (parse → typecheck) and compares the verdict with what it expects,
--   message included.
module Ampersand.Test.TypeChecker.Cases
  ( Verdict (..),
    Case (..),
    runCases,
  )
where

import Ampersand.ADL1.P2A_Converters (pCtx2aCtx)
import Ampersand.Basics
import Ampersand.Input.ADL1.CtxError (Guarded (..))
import Ampersand.Input.Parsing (parseCtx)
import Ampersand.Options.FSpecGenOptsParser (defFSpecGenOpts)
import Ampersand.Types.Config (HasRunner, extendWith)
import qualified RIO.NonEmpty as NE
import qualified RIO.Text as T

-- | What the type checker has to say about a model.
data Verdict
  = -- | The model has no type error.
    Accepted
  | -- | The model has a type error, and its message contains each of these texts and none of the texts after them.
    Rejected [Text] [Text]

data Case = Case
  { caseLabel :: Text,
    caseModel :: [Text],
    caseExpect :: Verdict
  }

-- | Run every case, also after one has failed, and report whether all passed.
runCases :: (HasRunner env) => [Case] -> RIO env Bool
runCases cs = and <$> mapM runCase cs

runCase :: (HasRunner env) => Case -> RIO env Bool
runCase c = do
  let fileName = "TypeCheckerTest.adl"
  extendWith (defFSpecGenOpts (fileName NE.:| [])) $ case parseCtx fileName (T.unlines (caseModel c)) of
    Errors es -> failWith ("could not be parsed: " <> tshow (NE.toList es))
    Checked (pCtx, _) _ -> do
      env <- ask
      case (pCtx2aCtx env pCtx, caseExpect c) of
        (Checked _ _, Accepted) -> pass
        (Checked _ _, Rejected _ _) -> failWith "the model was accepted"
        (Errors es, Accepted) -> failWith ("the model was rejected: " <> tshow (NE.toList es))
        (Errors es, Rejected present absent) ->
          let msg = tshow (NE.toList es)
           in case ([t | t <- present, not (t `T.isInfixOf` msg)], [t | t <- absent, t `T.isInfixOf` msg]) of
                ([], []) -> pass
                (missing, unwanted) ->
                  failWith
                    ( "the message misses "
                        <> tshow missing
                        <> " and contains "
                        <> tshow unwanted
                        <> ": "
                        <> msg
                    )
  where
    pass = do
      logInfo . display $ "✅ Passed: " <> caseLabel c
      pure True
    failWith msg = do
      logError . display $ "❗❗❗ Failed: " <> caseLabel c <> ": " <> msg
      pure False
