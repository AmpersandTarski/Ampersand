-- | One test per kind of type error of the compiler (issue #1794, phase 0).
--
--   The type checker of the compiler is the fixed point for FormalAmpersand,
--   the proofs and the article on type checking. Each kind of error that
--   'Ampersand.ADL1.P2A_Converters.term2Expr' can report gets a minimal pair:
--   a script that the type checker rejects with the message of that kind, and a
--   script that differs from it in one place and is accepted. The reference page
--   @docs/reference-material/type-system.md@ names every kind after these tests.
--
--   The ambiguous generalisation, the fourteenth kind, has a module of its own:
--   'Ampersand.Test.TypeChecker.AmbiguousGeneralisationTests'.
module Ampersand.Test.TypeChecker.TypeErrorKindTests
  ( doAllTypeErrorKindTests,
  )
where

import Ampersand.Basics
import Ampersand.Test.TypeChecker.Cases (Case (..), Verdict (..), runCases)
import Ampersand.Types.Config (HasRunner)

-- | A context with these statements.
ctx :: [Text] -> [Text]
ctx statements = ["CONTEXT Kind"] <> statements <> ["ENDCONTEXT"]

-- | A minimal pair: the first model is rejected with a message that contains the texts, the second is accepted.
pair :: Text -> [Text] -> [Text] -> [Text] -> [Case]
pair kind texts failing passing =
  [ Case (kind <> ": rejected") (ctx failing) (Rejected texts []),
    Case (kind <> ": accepted") (ctx passing) Accepted
  ]

cases :: [Case]
cases =
  concat
    [ pair
        "undeclared relation"
        ["Undeclared relation s"]
        ["RELATION r[A*B]", "RULE P : s |- r"]
        ["RELATION r[A*B]", "RULE P : r |- r"],
      pair
        "a signature that no declaration of the relation has"
        ["Undeclared relation r[A*A]"]
        ["RELATION r[A*B]", "RELATION q[B*A]", "RULE P : r[A*A] |- V"]
        ["RELATION r[A*B]", "RELATION q[B*A]", "RULE P : r[A*B] |- V"],
      pair
        "unknown concept"
        ["Concept C does not occur in any concept definition, relation or rule"]
        ["RELATION r[A*B]", "RULE P : r[A*C] |- r"]
        ["RELATION r[A*B]", "RULE P : r[A*B] |- r"],
      pair
        "Kleene star of a relation that is no endorelation"
        ["Kleene star (*) requires an endomorphic relation"]
        ["RELATION r[A*B]", "RULE P : r* |- V"]
        ["RELATION r[A*A]", "RULE P : r* |- V"],
      pair
        "Kleene plus of a relation that is no endorelation"
        ["Kleene plus (+) requires an endomorphic relation"]
        ["RELATION r[A*B]", "RULE P : r+ |- V"]
        ["RELATION r[A*A]", "RULE P : r+ |- V"],
      pair
        "transitive reduction of a relation that is no endorelation"
        ["Transitive reduction (%) requires an endomorphic relation"]
        ["RELATION r[A*B]", "RULE P : r% |- V"]
        ["RELATION r[A*A]", "RULE P : r% |- V"],
      pair
        "composition whose operands do not meet"
        ["Cannot match the signatures on the left and right of the composition"]
        ["RELATION r[A*B]", "RELATION s[C*D]", "RULE P : r;s |- V[A*D]"]
        ["RELATION r[A*B]", "RELATION s[B*D]", "RULE P : r;s |- V[A*D]"],
      pair
        "relative addition whose operands do not meet"
        ["Cannot match the signatures on the left and right of the relative addition"]
        ["RELATION r[A*B]", "RELATION s[C*D]", "RULE P : r!s |- V[A*D]"]
        ["RELATION r[A*B]", "RELATION s[B*D]", "RULE P : r!s |- V[A*D]"],
      pair
        "diamond whose operands do not meet"
        ["Cannot match the signatures on the left and right of the diamond"]
        ["RELATION r[A*B]", "RELATION s[C*D]", "RULE P : r<>s |- V[A*D]"]
        ["RELATION r[A*B]", "RELATION s[B*D]", "RULE P : r<>s |- V[A*D]"],
      pair
        "left residual whose targets do not meet"
        ["Cannot match the signatures on the left and right of the left residual"]
        ["RELATION r[A*B]", "RELATION t[C*D]", "RULE P : r/t |- V[A*C]"]
        ["RELATION r[A*B]", "RELATION t[C*B]", "RULE P : r/t |- V[A*C]"],
      pair
        "right residual whose sources do not meet"
        ["Cannot match the signatures on the left and right of the right residual"]
        ["RELATION r[A*B]", "RELATION t[C*D]", "RULE P : r\\t |- V[B*D]"]
        ["RELATION r[A*B]", "RELATION t[A*D]", "RULE P : r\\t |- V[B*D]"],
      pair
        "union whose sources and targets have no join"
        ["Cannot match the source concepts nor the target concepts in the union"]
        ["RELATION r[A*B]", "RELATION s[C*D]", "RULE P : r \\/ s |- V"]
        ["RELATION r[A*B]", "RELATION s[A*B]", "RULE P : r \\/ s |- V"],
      pair
        "union whose sources have no join"
        ["Cannot match the source concepts on the left side of the union"]
        ["RELATION r[A*B]", "RELATION s[C*B]", "RULE P : r \\/ s |- V"]
        ["RELATION r[A*B]", "RELATION s[A*B]", "RULE P : r \\/ s |- V"],
      pair
        "union whose targets have no join"
        ["Cannot match the target concepts of the right side of the union"]
        ["RELATION r[A*B]", "RELATION s[A*D]", "RULE P : r \\/ s |- V"]
        ["RELATION r[A*B]", "RELATION s[A*B]", "RULE P : r \\/ s |- V"],
      pair
        "intersection whose sources and targets have no meet"
        ["Cannot match the source concepts nor the target concepts in the intersection"]
        ["RELATION r[A*B]", "RELATION s[C*D]", "RULE P : r /\\ s |- V"]
        ["RELATION r[A*B]", "RELATION s[A*B]", "RULE P : r /\\ s |- V"],
      pair
        "equation of a relation with the identity on another concept"
        ["Cannot match the signatures at either side of the equation"]
        ["RELATION result[A*C]", "RULE P : result = I"]
        ["RELATION result[A*A]", "RULE P : result = I"],
      pair
        "ambiguous name of a relation"
        ["Ambiguity in expression r |- r", "[A*B] or [C*D]"]
        ["RELATION r[A*B]", "RELATION r[C*D]", "RULE P : r |- r"]
        ["RELATION r[A*B]", "RELATION r[C*D]", "RULE P : r[A*B] |- r[A*B]"],
      pair
        "ambiguous name of a relation in a subterm"
        ["Ambiguity in subexpression r"]
        ["RELATION r[A*B]", "RELATION r[A*C]", "RELATION s[B*E]", "RELATION s[C*E]", "RULE P : r;s |- V"]
        ["RELATION r[A*B]", "RELATION r[A*C]", "RELATION s[B*E]", "RELATION s[C*E]", "RULE P : r[A*B];s |- V"],
      pair
        "term without a concrete type"
        ["Cannot determine a concrete type for binary term I |- V"]
        ["RELATION r[A*B]", "RULE P : I |- V"]
        ["RELATION r[A*B]", "RULE P : I[A] |- V"],
      pair
        "term whose source is incompatible with the concept its surroundings require"
        ["The term n has source C, which is incompatible with A"]
        ["RELATION r[A*B]", "RELATION n[C*D]", "IDENT IA : A (r, n)"]
        ["RELATION r[A*B]", "RELATION n[A*D]", "IDENT IA : A (r, n)"],
      pair
        "term whose source is narrower than the concept its surroundings require"
        ["The term n has source S, which is narrower than A"]
        ["CLASSIFY S ISA A", "RELATION r[A*B]", "RELATION n[S*D]", "IDENT IA : A (r, n)"]
        ["CLASSIFY S ISA A", "RELATION r[A*B]", "RELATION n[A*D]", "IDENT IA : A (r, n)"]
    ]

doAllTypeErrorKindTests :: (HasRunner env) => RIO env Bool
doAllTypeErrorKindTests = runCases cases
