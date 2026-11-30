-- | Tests that the normaliser keeps the meaning of a rule (issue #1775).
--
--   The prototype checks a rule through its conjuncts: the compiler normalises
--   the rule, splits it into conjuncts, and generates SQL for the violations of
--   each conjunct. A rewrite law that changes the meaning of a term therefore
--   changes which pairs the ExecEngine inserts, while @ampersand check@ and
--   @ampersand validate@ stay silent: @validate@ compares the SQL of the rule
--   itself with the evaluator, not the SQL of its conjuncts.
--
--   So these tests compile each model through the real pipeline
--   (parse → typecheck → 'makeFSpec') and compare, on the population of the
--   model, the violations of every rule with the violations of its conjuncts.
--   The comparison uses the evaluator of the compiler ('pairsInExpr'), which
--   does not normalise.
module Ampersand.Test.Normalizer.ConjunctSoundnessTests
  ( doAllConjunctSoundnessTests,
  )
where

import Ampersand.ADL1
import Ampersand.ADL1.P2A_Converters (pCtx2aCtx)
import Ampersand.Basics
import Ampersand.Core.ShowAStruct (showA)
import Ampersand.FSpec.FSpec (FSpec (..))
import Ampersand.FSpec.ToFSpec.ADL2FSpec (makeFSpec)
import Ampersand.Input.ADL1.CtxError (Guarded (..))
import Ampersand.Input.Parsing (parseCtx)
import Ampersand.Options.FSpecGenOptsParser (defFSpecGenOpts)
import Ampersand.Types.Config (HasRunner, extendWith)
import qualified RIO.List as L
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T

-- | A model with a population on which a wrong rewrite would show.
data Case = Case
  { caseLabel :: Text,
    caseModel :: [Text]
  }

cases :: [Case]
cases =
  [ Case
      "a leading identity of a specialisation restricts the source (issue #1775)"
      (model ["RELATION s[B*A]", "ENFORCE s := I[B];r"]),
    Case
      "a trailing identity of a specialisation restricts the target"
      (model ["RELATION t[A*B]", "ENFORCE t := r;I[B]"]),
    Case
      "identities of a specialisation on both sides restrict source and target"
      (model ["RELATION u[B*B]", "ENFORCE u := I[B];r;I[B]"]),
    Case
      "a leading identity of a specialisation survives an intersection with V"
      (model ["RELATION s[B*A]", "ENFORCE s := I[B];r /\\ V[B*A]"]),
    Case
      "a leading identity of a generalisation keeps the source of a complement"
      ( model
          [ "RELATION sBA[B*A]",
            "RELATION w[A*A]",
            "POPULATION sBA CONTAINS [ (\"b1\", \"a2\") ]",
            "RULE leading : -(I[A];sBA);r |- w"
          ]
      ),
    Case
      "a trailing identity of a generalisation keeps the target of a complement"
      ( model
          [ "RELATION sAB[A*B]",
            "RELATION w[A*A]",
            "POPULATION sAB CONTAINS [ (\"a2\", \"b1\") ]",
            "RELATION q[A*A]",
            "POPULATION q CONTAINS [ (\"a2\", \"a1\") ]",
            "RULE trailing : q;-(sAB;I[A]) |- w"
          ]
      ),
    Case
      "two identities keep the signature of a complement"
      ( model
          [ "RELATION w[A*A]",
            "RULE meet : -(I[A];I[B]);r |- w"
          ]
      )
  ]
  where
    model extra =
      [ "CONTEXT ConjunctSoundness IN ENGLISH",
        "CLASSIFY B ISA A",
        "RELATION r[A*A]",
        "POPULATION r[A*A] CONTAINS [ (\"a1\", \"a2\"), (\"b1\", \"a2\"), (\"a2\", \"b1\") ]",
        "POPULATION B CONTAINS [ \"b1\" ]"
      ]
        <> extra
        <> ["ENDCONTEXT"]

doAllConjunctSoundnessTests :: (HasRunner env) => RIO env Bool
doAllConjunctSoundnessTests = do
  results <- mapM runCase cases
  pure (and results)

runCase :: (HasRunner env) => Case -> RIO env Bool
runCase c = do
  let fileName = "ConjunctSoundnessTest.adl"
      fSpecGenOpts = defFSpecGenOpts (fileName NE.:| [])
  extendWith fSpecGenOpts $ case parseCtx fileName (T.unlines (caseModel c)) of
    Errors es -> failWith ("could not be parsed: " <> tshow (NE.toList es))
    Checked (pCtx, _) _ -> do
      env <- ask
      case pCtx2aCtx env pCtx of
        Errors es -> failWith ("could not be typechecked: " <> tshow (NE.toList es))
        Checked aCtx _ ->
          case differences (makeFSpec env aCtx) of
            [] -> do
              logInfo . display $ "✅ Passed: " <> caseLabel c
              pure True
            problems -> failWith (T.intercalate "; " problems)
  where
    failWith msg = do
      logError . display $ "❗❗❗ Failed: " <> caseLabel c <> ": " <> msg
      pure False

-- | Every rule whose violations differ from the union of the violations of its conjuncts.
differences :: FSpec -> [Text]
differences fSpec =
  [ "rule "
      <> fullName rule
      <> " ("
      <> showA (formalExpression rule)
      <> ") has violations "
      <> tshow (Set.toList expected)
      <> ", its conjuncts "
      <> T.intercalate ", " (map (showA . rcConjunct) conjs)
      <> " have "
      <> tshow (Set.toList found)
    | rule <- rules,
      let conjs = [cj | cj <- allConjuncts fSpec, name rule `elem` fmap name (rc_orgRules cj)],
      let expected = pairsInExpr fSpec (notCpl (formalExpression rule)),
      let found = Set.unions [pairsInExpr fSpec (notCpl (rcConjunct cj)) | cj <- conjs],
      expected /= found
  ]
  where
    rules = L.nubBy (\x y -> name x == name y) [rule | cj <- allConjuncts fSpec, rule <- NE.toList (rc_orgRules cj)]
