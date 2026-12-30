-- | Every role of a script is a role of its prototype (issue #1792).
--   A role is an atom of @PrototypeContext.Role@ through a pair that the compiler writes for it.
--   A role that only maintains a rule got no such pair, so no session could take it,
--   nobody saw the violations of its rule, and a violation could not lie with it.
--   This test compiles a script with such a role and looks for it among the roles that have a label.
--   The role of the ExecEngine is no role of a session, so it is not among them.
module Ampersand.Test.Prototype.RolesTest
  ( prototypeRolesTest,
  )
where

import Ampersand.Basics
import Ampersand.Core.ParseTree (PAtomPair (..))
import Ampersand.FSpec.ToFSpec.CreateFspec (createFspec)
import Ampersand.FSpec.Transformers (Transformer (..), transformersPrototypeContext)
import Ampersand.Input.ADL1.CtxError (Guarded (..))
import Ampersand.Misc.HasClasses (FSpecGenOpts (..), Recipe (..))
import Ampersand.Options.FSpecGenOptsParser (defFSpecGenOpts)
import Ampersand.Types.Config (HasRunner, extendWith)
import qualified RIO.List as L
import qualified RIO.NonEmpty as NE
import qualified RIO.Text as T

rolesScript :: FilePath
rolesScript = "testing/PrototypeRoles/Roles.adl"

prototypeRolesTest :: (HasRunner env) => RIO env Bool
prototypeRolesTest =
  extendWith ((defFSpecGenOpts (rolesScript NE.:| [])) {xrecipe = Prototype}) $ do
    gFSpec <- createFspec
    case gFSpec of
      Errors es -> failWith ("does not compile with the recipe Prototype: " <> T.intercalate "; " (tshow <$> NE.toList es))
      Checked fSpec _ -> do
        let labelled =
              L.sort
                [ T.filter (/= '"') (tshow (ppLeft pair))
                  | t <- transformersPrototypeContext fSpec,
                    fullName (tRel t) == "PrototypeContext.label",
                    fullName (tSrc t) == "PrototypeContext.Role",
                    pair <- tPairs t
                ]
        if all (`elem` labelled) ["Librarian", "Member"] && "ExecEngine" `notElem` labelled
          then do
            logInfo . display $ "✅ Passed: Librarian and Member are roles of " <> T.pack rolesScript <> ", and ExecEngine is not"
            pure True
          else failWith ("expected the roles Librarian and Member and not ExecEngine, found " <> T.intercalate ", " labelled)
  where
    failWith msg = do
      logError . display $ "❗❗❗ Failed: " <> T.pack rolesScript <> ": " <> msg
      pure False
