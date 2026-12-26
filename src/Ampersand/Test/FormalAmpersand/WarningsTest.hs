-- | FormalAmpersand compiles without warnings (issue #1814).
--   RAP grinds every script that a user writes with the recipe Grind,
--   which compiles the script together with FormalAmpersand.
--   A warning about a rule of FormalAmpersand is then shown to a user who never wrote that rule,
--   and it hides the messages about the user's own script.
--   This test grinds the script of a beginner, which contains nothing to warn about,
--   so every warning it gives comes from FormalAmpersand or from what the compiler adds to it.
--   It counts every kind of warning, so that a new rule in FormalAmpersand
--   or a new kind of warning in the compiler cannot bring them back unnoticed.
module Ampersand.Test.FormalAmpersand.WarningsTest
  ( formalAmpersandWarningsTest,
  )
where

import Ampersand.Basics
import Ampersand.FSpec.ToFSpec.CreateFspec (createFspec)
import Ampersand.Input.ADL1.CtxError (Guarded (..))
import Ampersand.Misc.HasClasses (FSpecGenOpts (..), Recipe (..))
import Ampersand.Options.FSpecGenOptsParser (defFSpecGenOpts)
import Ampersand.Types.Config (HasRunner, extendWith)
import qualified RIO.NonEmpty as NE
import qualified RIO.Text as T

-- | The script of the beginner, from issue #1814.
beginnerScript :: FilePath
beginnerScript = "testing/FormalAmpersandWarnings/Try.adl"

formalAmpersandWarningsTest :: (HasRunner env) => RIO env Bool
formalAmpersandWarningsTest =
  extendWith ((defFSpecGenOpts (beginnerScript NE.:| [])) {xrecipe = Grind}) $ do
    gFSpec <- createFspec
    case gFSpec of
      Errors es -> failWith ("does not compile with the recipe Grind: " <> T.intercalate "; " (tshow <$> NE.toList es))
      Checked _ [] -> do
        logInfo . display $ "✅ Passed: " <> T.pack beginnerScript <> " compiles with FormalAmpersand (recipe Grind) without warnings"
        pure True
      Checked _ ws -> do
        mapM_ (logError . display . tshow) ws
        failWith (tshow (length ws) <> " warnings, shown above")
  where
    failWith msg = do
      logError . display $ "❗❗❗ Failed: " <> T.pack beginnerScript <> " with FormalAmpersand (recipe Grind): " <> msg
      pure False
