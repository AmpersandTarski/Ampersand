-- | Tests of the ambiguous generalisation (issue #1794).
--
--   Two concepts come together in their join: the smallest concept that
--   generalises both. A typology has one root, so two concepts of one typology
--   always have a generalisation in common, but they can have several smallest
--   ones, none below another:
--
--   > CLASSIFY Document, Claim ISA Artefact
--   > CLASSIFY Document, Claim ISA Publicatie
--   > CLASSIFY Artefact, Publicatie ISA Ding
--
--   Such a typology is allowed. A term that needs the join of @Document@ and
--   @Claim@ is ambiguous, with or without @REPRESENT ... TYPE MULTITABLE@, and
--   the type checker reports that ambiguity with both candidates. The verdict
--   does not depend on the names of the concepts. Naming a candidate in the
--   term, or relating the candidates with a @CLASSIFY@, removes the ambiguity.
--
--   The regression runner compares exit codes. These tests also read the
--   message, through the real pipeline (parse → typecheck).
module Ampersand.Test.TypeChecker.AmbiguousGeneralisationTests
  ( doAllAmbiguousGeneralisationTests,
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

-- | The message of an ambiguity contains these texts, for the two candidates @c1@ and @c2@.
ambiguous :: Text -> Text -> Text -> Verdict
ambiguous kind c1 c2 =
  Rejected
    [ "Ambiguity in the " <> kind,
      "neither is a specialisation of the other",
      c1,
      c2,
      "CLASSIFY"
    ]
    ["Cannot match"]

-- | A typology in which @Document@ and @Claim@ have two smallest common
--   generalisations, @g1@ and @g2@, followed by statements and one rule.
diamond :: Text -> Text -> [Text] -> Text -> [Text]
diamond g1 g2 extra term =
  [ "CONTEXT Diamond",
    "CLASSIFY Document, Claim ISA " <> g1,
    "CLASSIFY Document, Claim ISA " <> g2,
    "CLASSIFY " <> g1 <> ", " <> g2 <> " ISA Ding",
    "RELATION r[Tekst*Document]",
    "RELATION s[Claim*Naam]",
    "RELATION p[Document*Tekst]",
    "RELATION q[Claim*Tekst]"
  ]
    <> extra
    <> [ "RULE Probe : " <> term,
         "ENDCONTEXT"
       ]

marked :: Text -> [Text]
marked c = ["REPRESENT " <> c <> " TYPE MULTITABLE"]

cases :: [Case]
cases =
  [ Case
      "a composition through two concepts with two smallest generalisations is ambiguous"
      (diamond "Artefact" "Publicatie" [] "r;s |- V[Tekst*Naam]")
      (ambiguous "composition" "Artefact" "Publicatie"),
    Case
      "the message offers both candidates as a term"
      (diamond "Artefact" "Publicatie" [] "r;s |- V[Tekst*Naam]")
      (Rejected ["r;I[Artefact];s", "r;I[Publicatie];s"] []),
    Case
      "the ambiguity does not depend on MULTITABLE: the first candidate is marked"
      (diamond "Artefact" "Publicatie" (marked "Artefact") "r;s |- V[Tekst*Naam]")
      (ambiguous "composition" "Artefact" "Publicatie"),
    Case
      "the ambiguity does not depend on MULTITABLE: the second candidate is marked"
      (diamond "Artefact" "Publicatie" (marked "Publicatie") "r;s |- V[Tekst*Naam]")
      (ambiguous "composition" "Artefact" "Publicatie")
  ]
    <> [ Case
           ("the verdict does not depend on the name of a concept: the marked candidate is called " <> nm)
           (diamond nm "Publicatie" (marked nm) "r;s |- V[Tekst*Naam]")
           (ambiguous "composition" nm "Publicatie")
         | nm <- ["Item", "Zaak", "Aaa", "Zzz"]
       ]
    <> [ Case
           "a union of relations whose sources have two smallest generalisations is ambiguous"
           (diamond "Artefact" "Publicatie" [] "p \\/ q |- V[Ding*Tekst]")
           (ambiguous "union" "Artefact" "Publicatie"),
         Case
           "an intersection of relations whose sources have two smallest generalisations is ambiguous"
           (diamond "Artefact" "Publicatie" [] "p /\\ q |- V[Ding*Tekst]")
           (ambiguous "intersection" "Artefact" "Publicatie"),
         Case
           "naming a candidate in a composition removes the ambiguity"
           (diamond "Artefact" "Publicatie" [] "r;I[Publicatie];s |- V[Tekst*Naam]")
           Accepted,
         Case
           "naming the other candidate in a composition removes the ambiguity"
           (diamond "Artefact" "Publicatie" [] "r;I[Artefact];s |- V[Tekst*Naam]")
           Accepted,
         Case
           "naming a candidate in both operands of a union removes the ambiguity"
           (diamond "Artefact" "Publicatie" [] "I[Publicatie];p \\/ I[Publicatie];q |- V[Ding*Tekst]")
           Accepted,
         Case
           "relating the two candidates removes the ambiguity"
           (diamond "Artefact" "Publicatie" ["CLASSIFY Artefact ISA Publicatie"] "r;s |- V[Tekst*Naam]")
           Accepted,
         Case
           "a declared common specialisation is the meet, so the composition needs no join"
           (diamond "Artefact" "Publicatie" ["CLASSIFY DocClaim IS Document /\\ Claim"] "r;s |- V[Tekst*Naam]")
           Accepted,
         Case
           "two concepts with one smallest generalisation come together in it"
           [ "CONTEXT Siblings",
             "CLASSIFY Document, Claim ISA Artefact",
             "RELATION r[Tekst*Document]",
             "RELATION s[Claim*Naam]",
             "RULE Probe : r;s |- V[Tekst*Naam]",
             "ENDCONTEXT"
           ]
           Accepted,
         Case
           "two specialisations of a marked concept are disjoint, which is a mismatch and no ambiguity"
           [ "CONTEXT Siblings",
             "CLASSIFY Document, Claim ISA Artefact",
             "REPRESENT Artefact TYPE MULTITABLE",
             "RELATION r[Tekst*Document]",
             "RELATION s[Claim*Naam]",
             "RULE Probe : r;s |- V[Tekst*Naam]",
             "ENDCONTEXT"
           ]
           (Rejected ["Cannot match"] ["Ambiguity"])
       ]

doAllAmbiguousGeneralisationTests :: (HasRunner env) => RIO env Bool
doAllAmbiguousGeneralisationTests = and <$> mapM runCase cases

runCase :: (HasRunner env) => Case -> RIO env Bool
runCase c = do
  let fileName = "AmbiguousGeneralisationTest.adl"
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
