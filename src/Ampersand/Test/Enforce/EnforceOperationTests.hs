-- | Tests of what the rules of an ENFORCE statement say about their relation (issue #1762).
--
--   A runtime repairs the violations of such a rule with one set-based statement, and it
--   reads from `rules.json` which relation the rule maintains and whether a violation is a
--   pair to add or to remove. The rule's term cannot tell: the rule that removes pairs from
--   `ENFORCE light := trigger` reads `light |- trigger`, and the rule that adds pairs reads
--   `trigger |- light`, so both sides are relations. The compiler records both facts where
--   it makes the rule, and these tests check them through the real pipeline
--   (parse → typecheck → 'makeFSpec'), and the field `maintainedByEnforce` of a relation (issue #1695).
module Ampersand.Test.Enforce.EnforceOperationTests
  ( doAllEnforceOperationTests,
  )
where

import Ampersand.ADL1
import Ampersand.ADL1.P2A_Converters (pCtx2aCtx)
import Ampersand.Basics
import Ampersand.FSpec.FSpec (FSpec (..))
import Ampersand.FSpec.ToFSpec.ADL2FSpec (makeFSpec)
import Ampersand.Input.ADL1.CtxError (Guarded (..))
import Ampersand.Input.Parsing (parseCtx)
import Ampersand.Options.FSpecGenOptsParser (defFSpecGenOpts)
import Ampersand.Types.Config (HasRunner, extendWith)
import qualified RIO.List as L
import qualified RIO.NonEmpty as NE
import qualified RIO.Text as T

-- | A model, the operations of the rules of its ENFORCE statements as pairs of the name
--   of the relation and "insert" or "delete", sorted, and the relations maintained by an ENFORCE.
data Case = Case
  { caseLabel :: Text,
    caseModel :: [Text],
    caseOperations :: [(Text, Text)],
    caseMaintained :: [Text]
  }

cases :: [Case]
cases =
  [ Case
      ":= between two relations makes one rule that adds pairs and one that removes them"
      (model ["ENFORCE light := trigger"])
      [("light", "delete"), ("light", "insert")]
      ["light"],
    Case
      ">: makes only a rule that adds pairs"
      (model ["ENFORCE light >: trigger"])
      [("light", "insert")]
      ["light"],
    Case
      ":< makes only a rule that removes pairs"
      (model ["ENFORCE light :< trigger"])
      [("light", "delete")]
      ["light"],
    Case
      ">: of a union makes one rule per part, each adding pairs"
      (model ["ENFORCE light >: trigger \\/ switch"])
      [("light", "insert"), ("light", "insert")]
      ["light"],
    Case
      "a flipped left-hand side maintains the relation itself"
      (model ["ENFORCE light~ := trigger~"])
      [("light", "delete"), ("light", "insert")]
      ["light"]
  ]
  where
    model extra =
      [ "CONTEXT EnforceOperationTest IN ENGLISH",
        "RELATION trigger[Room*Lamp]",
        "RELATION switch[Room*Lamp]",
        "RELATION light[Room*Lamp]"
      ]
        <> extra
        <> ["ENDCONTEXT"]

doAllEnforceOperationTests :: (HasRunner env) => RIO env Bool
doAllEnforceOperationTests = do
  results <- mapM runCase cases
  pure (and results)

runCase :: (HasRunner env) => Case -> RIO env Bool
runCase c = do
  let fileName = "EnforceOperationTest.adl"
      fSpecGenOpts = defFSpecGenOpts (fileName NE.:| [])
  extendWith fSpecGenOpts $ case parseCtx fileName (T.unlines (caseModel c)) of
    Errors es -> failWith ("could not be parsed: " <> tshow (NE.toList es))
    Checked (pCtx, _) _ -> do
      env <- ask
      case pCtx2aCtx env pCtx of
        Errors es -> failWith ("could not be typechecked: " <> tshow (NE.toList es))
        Checked aCtx _ ->
          let fSpec = makeFSpec env aCtx
              operations = L.sort (mapMaybe operationOf (toList (fallRules fSpec)))
              maintained = L.sort [fullName (enfRel e) | e <- allEnforces fSpec]
           in if operations == caseOperations c && L.nub maintained == caseMaintained c
                then do
                  logInfo . display $ "✅ Passed: " <> caseLabel c
                  pure True
                else
                  failWith
                    ( "expected "
                        <> tshow (caseOperations c, caseMaintained c)
                        <> ", got "
                        <> tshow (operations, maintained)
                    )
  where
    failWith msg = do
      logError . display $ "❗❗❗ Failed: " <> caseLabel c <> ": " <> msg
      pure False
    operationOf :: Rule -> Maybe (Text, Text)
    operationOf r = case rrkind r of
      Enforce op rel -> Just (fullName rel, opText op)
      _ -> Nothing
    opText EnforceInsert = "insert"
    opText EnforceDelete = "delete"
