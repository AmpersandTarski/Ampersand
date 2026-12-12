{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Violations of process rules lie with an actor (issue #1802).
--
--   A process rule is a rule that a role other than the ExecEngine maintains.
--   A script that names the concept ACTOR or VIOLATION, the word TO after MAINTAINS, or the word RECORDS
--   gets for every process rule @r@:
--
--   * the concept @VIOLATION OF r@, a specialisation of VIOLATION, with the relations @src@ and @tgt@;
--   * rules for the ExecEngine that make an atom of that concept for every violation of @r@,
--     place it with an actor, and remove it when the violation is gone;
--   * the rule @r@ itself, restricted to the violations that the session may see.
--
--   A relation with RECORDS gets rules for the ExecEngine that record the actor of the session.
--
--   The additions are made as script text, from the rule as the type checker understands it,
--   as 'hardenRelaxedInvariants' does: the signature of @src@ and @tgt@ is the signature of the rule.
--   A script that names none of this stays as it is, so that existing scripts keep their meaning.
module Ampersand.FSpec.ToFSpec.ViolationAtoms
  ( Machinery (..),
    addViolationAtoms,
    declarationsOf,
  )
where

import Ampersand.ADL1
import Ampersand.ADL1.P2A_Converters (pCtx2aCtx)
import Ampersand.ADL1.PrettyPrinters (prettyPrint, prettyPrintQualified)
import Ampersand.Basics
import Ampersand.Classes
import Ampersand.Classes.ConceptStructure (PConceptStructure (..))
import Ampersand.Core.AbstractSyntaxTree (largerConcepts)
import Ampersand.Core.ShowAStruct (showAQualified)
import Ampersand.Input
import Ampersand.Misc.HasClasses
import Ampersand.Types.Config (HasRunner)
import RIO.Char (toUpper)
import qualified RIO.List as L
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T

-- | How much the compiler adds.
data Machinery
  = -- | The concepts and relations only, so that a script that refers to them can be checked and documented.
    Declarations
  | -- | Also the rules that make the violation atoms and record the actors, for an application that runs.
    Running
  deriving (Eq, Show)

-- | A process rule as the script states it: the roles that maintain it and the term after TO, if any.
data ProcessRule = ProcessRule
  { prName :: !Name,
    prOrigin :: !Origin,
    prRoles :: ![Role],
    prTo :: !(Maybe (Term TermPrim))
  }

-- | The contexts in @ambient@ are the ones that the recipe joins with the script afterwards, such as PrototypeContext
--   for a prototype. Every type check on the way sees their declarations,
--   so that a rule of the script may use their relations (issue #1807).
addViolationAtoms :: (HasFSpecGenOpts env, HasRunner env) => env -> Machinery -> [P_Context] -> P_Context -> Guarded P_Context
addViolationAtoms env machinery ambient pCtx
  | not usesActors = pure pCtx
  | otherwise = do
      checkStatements
      processRules <- collectProcessRules
      signed <- signatures processRules
      let records = [(d, t) | d <- allRelations, Just t <- [dec_records d]]
      declarations <- parsed "the built-in concepts ACTOR and VIOLATION" (genericDeclarations <> concatMap ruleDeclarations signed)
      let declared = pCtx `mergeContexts` declarations
      -- The terms after TO and RECORDS are checked on their own, so that an error names the statement of the script.
      traverse_ (probeTo declared) [(pr, rule) | (pr, rule) <- signed]
      traverse_ (probeRecords declared) records
      let running = do
            rules <-
              parsed
                "the rules that the compiler adds for actors (please report this message)"
                ( genericRules
                    <> concatMap ruleMachinery signed
                    <> concatMap recordMachinery records
                )
            restricted <- traverse restrict signed
            pure (replaceRules restricted declared `mergeContexts` rules)
      case machinery of
        -- The rules of a running application are typechecked here as well, so that `ampersand check` reports
        -- what `ampersand proto` would report.
        Declarations -> declared <$ (running >>= typecheck)
        Running -> running
  where
    typecheck :: P_Context -> Guarded A_Context
    typecheck ctx = pCtx2aCtx env (L.foldl' mergeContexts ctx (map declarationsOf ambient))
    scriptRules :: [P_Rule TermPrim]
    scriptRules = ctx_rs pCtx <> concatMap pt_rls (ctx_pats pCtx)
    allRelations :: [P_Relation]
    allRelations = ctx_ds pCtx <> concatMap pt_dcs (ctx_pats pCtx)
    scriptRoleRules :: [P_RoleRule]
    scriptRoleRules = ctx_rrules pCtx <> concatMap pt_RRuls (ctx_pats pCtx)
    allRoleIsas :: [P_RoleIsa]
    allRoleIsas = ctx_risas pCtx <> concatMap pt_RIsas (ctx_pats pCtx)
    allEnforces :: [P_Enforce TermPrim]
    allEnforces = ctx_enfs pCtx <> concatMap pt_enfs (ctx_pats pCtx)
    allPopulations :: [P_Population]
    allPopulations = ctx_pops pCtx <> concatMap pt_pop (ctx_pats pCtx)

    -- A script uses actors when it names ACTOR or VIOLATION, or writes TO or RECORDS.
    usesActors :: Bool
    usesActors =
      any (isJust . mTo) scriptRoleRules
        || any (isJust . dec_records) allRelations
        || any builtIn (Set.toList namedConcepts)
      where
        builtIn (PCpt nm) = nm `elem` [nameOfACTOR, nameOfVIOLATION] || isJust (violationRuleOf nm)
        builtIn P_ONE = False
    namedConcepts :: Set.Set P_Concept
    namedConcepts =
      Set.unions
        [ pConcs allRelations,
          pConcs scriptRules,
          pConcs (ctx_ifcs pCtx),
          pConcs (ctx_gs pCtx <> concatMap pt_gns (ctx_pats pCtx)),
          pConcs allPopulations,
          pConcs (ctx_ks pCtx <> concatMap pt_ids (ctx_pats pCtx)),
          pConcs (ctx_vs pCtx <> concatMap pt_vds (ctx_pats pCtx)),
          pConcs (map penfExpr allEnforces)
        ]

    isExecEngine :: Role -> Bool
    isExecEngine r = rlName r == nameOfExecEngineRole

    -- What the compiler refuses, each with its reason (docs/reference-material/actors-and-violations.md).
    checkStatements :: Guarded ()
    checkStatements =
      case concat [toWithSeveralRules, toForExecEngine, enforceOnBuiltIn, populationOfRecords] of
        [] -> pure ()
        e : es -> Errors (e NE.:| es)
      where
        toWithSeveralRules =
          [ CTXE (origin rr) "The term after TO places the violations of one rule, so a MAINTAINS statement with TO names one rule. Write a statement for every rule."
            | rr <- scriptRoleRules,
              isJust (mTo rr),
              length (mRules rr) > 1
          ]
        toForExecEngine =
          [ CTXE (origin rr) "A rule that the ExecEngine maintains has no violation atoms, because the ExecEngine resolves its violations within the transaction. So a MAINTAINS statement for the role ExecEngine has no TO."
            | rr <- scriptRoleRules,
              isJust (mTo rr),
              any isExecEngine (mRoles rr)
          ]
        enforceOnBuiltIn =
          [ CTXE (origin enf)
              $ if isRecords
                then "The relation " <> relName <> " records who did something, and nothing but the application writes it. So an ENFORCE statement cannot write it."
                else "An ENFORCE statement on liesWith would place a violation again at every change of its term, and so undo every move that a user makes. Use TO after MAINTAINS to place a new violation, and an interface or an ExecEngine rule to move it."
            | enf <- allEnforces,
              Just relName <- [enforcedRelation (penfRel enf)],
              let isRecords = relName `elem` map (localNameOf . dec_nm . fst) recordsRelations,
              relName == "liesWith" || isRecords
          ]
        populationOfRecords =
          [ CTXE (origin pop) ("The relation " <> fullName pop <> " records who did something, and nothing but the application writes it. So a script gives it no population.")
            | pop@P_RelPopu {} <- allPopulations,
              not (null (p_popps pop)),
              (d, _) <- recordsRelations,
              dec_nm d == name pop,
              maybe True (== dec_sign d) (p_mbSign (p_nmdr pop))
          ]
        recordsRelations = [(d, t) | d <- allRelations, Just t <- [dec_records d]]
        enforcedRelation :: TermPrim -> Maybe Text
        enforcedRelation (PNamedR rel) = Just (localNameOf (p_nrnm rel))
        enforcedRelation (PFlipped prim) = enforcedRelation prim
        enforcedRelation _ = Nothing

    -- The process rules of the script, each with all its roles and its one term after TO.
    collectProcessRules :: Guarded [ProcessRule]
    collectProcessRules = traverse collect (L.nub [r | rr <- scriptRoleRules, not (all isExecEngine (mRoles rr)), r <- NE.toList (mRules rr)])
      where
        collect ruleName =
          -- Several statements may state the term, as an exported script does for every role, as long as it is one term.
          case L.nubBy ((==) `on` (prettyPrint . snd)) [(origin rr, t) | rr <- statements, Just t <- [mTo rr]] of
            (_, _) : (orig, _) : _ -> Errors (pure (CTXE orig ("The rule " <> fullName ruleName <> " has different terms after TO in its MAINTAINS statements. A new violation is placed once, so a rule has one such term.")))
            tos ->
              pure
                ProcessRule
                  { prName = ruleName,
                    prOrigin = maybe (maybe OriginUnknown origin (listToMaybe statements)) fst (listToMaybe tos),
                    prRoles = L.nubBy ((==) `on` rlName) [r | rr <- statements, r <- NE.toList (mRoles rr), not (isExecEngine r)],
                    prTo = snd <$> listToMaybe tos
                  }
          where
            statements = [rr | rr <- scriptRoleRules, ruleName `elem` NE.toList (mRules rr)]

    -- The signature of every process rule, from the declarations and the process rules alone.
    -- A process rule may range over the violations of other process rules, so the rules are typed in rounds:
    -- a round types the rules whose violation concepts are known.
    signatures :: [ProcessRule] -> Guarded [(ProcessRule, Rule)]
    signatures processRules = go [] processRules
      where
        go :: [(ProcessRule, Rule)] -> [ProcessRule] -> Guarded [(ProcessRule, Rule)]
        go known [] = pure (L.sortOn (fullName . prName . fst) known)
        go known todo = do
          let knownNames = map (prName . fst) known
              ready = [pr | pr <- todo, all (`elem` knownNames) (dependencies pr)]
          case ready of
            [] ->
              Errors
                ( pure
                    ( CTXE
                        (maybe OriginUnknown prOrigin (listToMaybe todo))
                        ( "A process rule cannot depend on its own violations, directly or through other process rules, because each new violation would change the rule that made it. That is the case for: "
                            <> T.intercalate ", " (map (fullName . prName) todo)
                            <> "."
                        )
                    )
                )
            _ -> do
              declarations <- parsed "the built-in concepts ACTOR and VIOLATION" (genericDeclarations <> concatMap ruleDeclarations known)
              aCtx <- typecheck (skeleton (map prName ready) `mergeContexts` declarations)
              let typed = [(pr, rule) | pr <- ready, rule <- take 1 (filter ((== prName pr) . name) (Set.toList (udefrules aCtx)))]
              case [pr | pr <- ready, prName pr `notElem` map (prName . fst) typed] of
                missing : _ -> Errors (pure (CTXE (prOrigin missing) ("The rule " <> fullName (prName missing) <> " is maintained by a role, but the script has no rule of that name.")))
                [] -> case [pr | (pr, rule) <- typed, any ((== nameOfVIOLATION) . name) [source (formalExpression rule), target (formalExpression rule)]] of
                  generic : _ -> Errors (pure (CTXE (prOrigin generic) ("The rule " <> fullName (prName generic) <> " ranges over the violations of every process rule, its own included. Narrow it with I[VIOLATION OF s] for another rule s.")))
                  [] -> go (known <> typed) [pr | pr <- todo, prName pr `notElem` map prName ready]
        dependencies :: ProcessRule -> [Name]
        dependencies pr =
          [ r
            | rule <- scriptRules,
              name rule == prName pr,
              PCpt c <- Set.toList (pConcs rule),
              Just ruleText <- [violationRuleOf c],
              r <- map prName processRules,
              fullName r == ruleText
          ]
        skeleton :: [Name] -> P_Context
        skeleton names =
          pCtx
            { ctx_pats = map bare (ctx_pats pCtx),
              ctx_ds = map plain (ctx_ds pCtx),
              ctx_rs = filter wanted (ctx_rs pCtx),
              ctx_ks = [],
              ctx_rrules = [],
              ctx_risas = [],
              ctx_vs = [],
              ctx_ifcs = [],
              ctx_ps = [],
              ctx_pops = [],
              ctx_enfs = []
            }
          where
            wanted r = name r `elem` names
            bare pat =
              pat
                { pt_dcs = map plain (pt_dcs pat),
                  pt_rls = filter wanted (pt_rls pat),
                  pt_RRuls = [],
                  pt_RIsas = [],
                  pt_ids = [],
                  pt_vds = [],
                  pt_xps = [],
                  pt_pop = [],
                  pt_enfs = []
                }

    parsed :: FilePath -> [Text] -> Guarded P_Context
    parsed what statements = fresh . fst <$> parseCtx what (T.unlines (["CONTEXT ViolationAtoms"] <> statements <> ["ENDCONTEXT"]))

    -- What the script states already is not stated again, so that an exported script, which states all of it, reads back as it was.
    -- A relation that the script declares keeps the properties that the compiler gives it, and the meaning that the script gives it.
    fresh :: P_Context -> P_Context
    fresh added =
      added
        { ctx_ds = [if declaredInScript d then d {dec_Mean = []} else d | d <- ctx_ds added],
          ctx_reprs = [r | r <- ctx_reprs added, not (all (`elem` representedInScript) (reprcpts r))],
          ctx_gs = [g | g <- ctx_gs added, (specific g, generics g) `notElem` classifiedInScript]
        }
      where
        declaredInScript d = any (\s -> dec_nm s == dec_nm d && dec_sign s == dec_sign d) allRelations
        representedInScript = concatMap (NE.toList . reprcpts) (ctx_reprs pCtx <> concatMap pt_Reprs (ctx_pats pCtx))
        classifiedInScript = [(specific g, generics g) | g <- ctx_gs pCtx <> concatMap pt_gns (ctx_pats pCtx)]

    -- What every script with actors has.
    genericDeclarations :: [Text]
    genericDeclarations =
      [ "REPRESENT ACTOR TYPE OBJECT",
        "REPRESENT VIOLATION TYPE MULTITABLE",
        "RELATION sessionActor[SESSION*ACTOR] [UNI]",
        "MEANING \"The user of a session. A session without a token has none and is anonymous.\"",
        "RELATION draws[ACTOR*ACTOR]",
        "MEANING \"An actor sees what lies with the actors it draws from, as a member of a work basket or as a deputy.\"",
        "RELATION causer[VIOLATION*ACTOR] [UNI]",
        "MEANING \"The actor of the session whose transaction made the violation arise.\"",
        "RELATION liesWith[VIOLATION*ACTOR] [UNI,TOT]",
        "MEANING \"The user or work basket that the violation lies with.\"",
        "RELATION take[VIOLATION*VIOLATION] [PROP]",
        "MEANING \"A user who adds a violation to this relation takes that violation.\"",
        "RELATION isUser[ACTOR*ACTOR] [PROP]",
        "MEANING \"An actor that a token yields is a user. Any other actor is a work basket.\"",
        "RELATION actorRoles[ACTOR*PrototypeContext.Role]",
        "MEANING \"The roles that the token of the last login of a user held.\""
      ]

    genericRules :: [Text]
    genericRules =
      [ "RELATION PrototypeContext.placed[VIOLATION*ACTOR] [UNI]",
        "MEANING \"The last actor that the violation lay with at the end of a transaction.\"",
        "ROLE ExecEngine MAINTAINS PrototypeContext.takeViolation",
        "RULE PrototypeContext.takeViolation : take[VIOLATION*VIOLATION] |- -V[VIOLATION*VIOLATION]",
        "MEANING \"A violation that a user takes lies with that user.\"",
        "VIOLATION ( TXT \"{EX} InsPair;liesWith;VIOLATION;\", SRC I, TXT \";ACTOR;\", SRC " <> sessionActorFrom "VIOLATION",
        "          , TXT \"{EX} DelPair;take;VIOLATION;\", SRC I, TXT \";VIOLATION;\", TGT I )"
      ]

    -- The actor of the current session, seen from an atom of the given concept.
    sessionActorFrom :: Text -> Text
    sessionActorFrom cpt = "V[" <> cpt <> "*SESSION];\"_SESSION\"[SESSION];sessionActor"

    -- The most generic concept above a concept. A term after SRC has a source at least as wide as that of its
    -- rule, and a rule such as `I[VIOLATION OF r];urgent;liesWith |- liesWith;isUser` is wider than its left-hand side.
    root :: A_Concept -> A_Concept
    root c = case [g | g <- largerConcepts c, null (largerConcepts g)] of
      g : _ -> g
      [] -> c

    -- A concept as a script writes it, and as the ExecEngine names it.
    written :: A_Concept -> Text
    written c
      | c == ONE = "ONE"
      | otherwise = case violationRuleOf (name c) of
          Just ruleText -> "VIOLATION OF " <> ruleText
          Nothing -> fullName c
    violationOf :: ProcessRule -> Text
    violationOf pr = "VIOLATION OF " <> fullName (prName pr)
    suffix :: ProcessRule -> Text
    suffix = capitalise . T.filter (/= '.') . fullName . prName
    basket :: ProcessRule -> Text
    basket pr = tshow (fullName (prName pr)) <> "[ACTOR]"

    ruleDeclarations :: (ProcessRule, Rule) -> [Text]
    ruleDeclarations (pr, rule) =
      [ "CLASSIFY " <> violationOf pr <> " ISA VIOLATION",
        "RELATION src[" <> violationOf pr <> "*" <> written (violationSource rule) <> "] [UNI,TOT]",
        "MEANING " <> tshow ("The source atom of a violation of the rule " <> fullName (prName pr) <> "."),
        "RELATION tgt[" <> violationOf pr <> "*" <> written (violationTarget rule) <> "] [UNI,TOT]",
        "MEANING " <> tshow ("The target atom of a violation of the rule " <> fullName (prName pr) <> "."),
        "POPULATION ACTOR CONTAINS [" <> tshow (fullName (prName pr)) <> "]"
      ]

    -- Whoever may take a role that maintains the rule. A role stands for itself and for every role that is ISA that role.
    mayMaintain :: ProcessRule -> Text
    mayMaintain pr =
      "(I[ACTOR] /\\ actorRoles[ACTOR*PrototypeContext.Role];("
        <> T.intercalate " \\/ " [tshow (fullName r) <> "[PrototypeContext.Role]" | r <- roles]
        <> ");actorRoles[ACTOR*PrototypeContext.Role]~)"
      where
        roles = closure (map rlName (prRoles pr))
        closure rs = case L.nub [rlName spec | isa <- allRoleIsas, rlName (risaGen isa) `elem` rs, spec <- NE.toList (risaSpecs isa), rlName spec `notElem` rs] of
          [] -> rs
          more -> closure (rs <> more)

    -- A violation lies with a work basket or with a user who may take a role that maintains its rule.
    eligible :: ProcessRule -> Text
    eligible pr = "((I[ACTOR] - isUser[ACTOR*ACTOR]) \\/ " <> mayMaintain pr <> ")"

    -- The actor that a new violation is placed with: the actor of the term after TO, else the causer, else the basket of the rule.
    placement :: ProcessRule -> Text
    placement pr = case prTo pr of
      Nothing -> byCauser <> " \\/ (" <> own <> " - " <> dom byCauser <> ");" <> toBasket
      Just toTerm ->
        let byTo = "((" <> single (own <> ";(" <> prettyPrintQualified toTerm <> ")") <> ");" <> eligible pr <> ")"
         in byTo
              <> " \\/ ("
              <> own
              <> " - "
              <> dom byTo
              <> ");"
              <> byCauser
              <> " \\/ (("
              <> own
              <> " - "
              <> dom byTo
              <> ") - "
              <> dom byCauser
              <> ");"
              <> toBasket
      where
        own = "I[" <> violationOf pr <> "]"
        byCauser = "(" <> own <> ";causer;" <> mayMaintain pr <> ")"
        toBasket = "V[" <> violationOf pr <> "*ACTOR];" <> basket pr
        dom t = "(" <> t <> ";" <> t <> "~)"
        -- the pairs of a term that gives exactly one actor
        single t = "(" <> t <> ") - (" <> t <> ");-I[ACTOR]"

    -- The violations of a rule, as the terms whose union they are. A rule with `=` has two: each is bounded by
    -- one side of the rule, where a rule over their union is computed with a Cartesian product.
    violationParts :: Rule -> [Text]
    violationParts rule = case formalExpression rule of
      EInc (l, r) -> ["(" <> par l <> " - " <> par r <> ")"]
      EEqu (l, r) -> ["(" <> par l <> " - " <> par r <> ")", "(" <> par r <> " - " <> par l <> ")"]
      expr -> ["(V[" <> written (source expr) <> "*" <> written (target expr) <> "] - " <> par expr <> ")"]
      where
        par e = "(" <> showAQualified e <> ")"

    -- The violations of a rule, as a term.
    violations :: Rule -> Text
    violations rule = "(" <> T.intercalate " \\/ " (violationParts rule) <> ")"

    -- The concepts of the violations of a rule. The two sides of a rule with `=` may differ in width, and a
    -- violation comes from either side, so its atoms are in the wider concept.
    violationSource, violationTarget :: Rule -> A_Concept
    violationSource rule = case formalExpression rule of
      EEqu (l, r) -> wider (source l) (source r)
      expr -> source expr
    violationTarget rule = case formalExpression rule of
      EEqu (l, r) -> wider (target l) (target r)
      expr -> target expr
    wider :: A_Concept -> A_Concept -> A_Concept
    wider a b
      | a == b || a `elem` largerConcepts b = a
      | b `elem` largerConcepts a = b
      | otherwise = case [c | c <- shared, not (any (\d -> c `elem` largerConcepts d) shared)] of
          c : _ -> c
          [] -> root a
      where
        shared = [c | c <- largerConcepts a, c `elem` largerConcepts b]

    ruleMachinery :: (ProcessRule, Rule) -> [Text]
    ruleMachinery (pr, rule) =
      ("ROLE ExecEngine MAINTAINS " <> T.intercalate ", " (map generated (creators <> ["removeViolation", "placeViolation", "keepPlace", "returnViolation"])))
        : concat
          [ [ "RULE " <> generated creator <> " : " <> part <> " |- src[" <> srcSign <> "]~;tgt[" <> tgtSign <> "]",
              "MEANING " <> tshow ("Every violation of the rule " <> ruleText <> " is an atom."),
              "VIOLATION ( TXT " <> tshow ("{EX} InsAtom;" <> cptId),
              "          , TXT " <> tshow ("{EX} InsPair;src;" <> cptId <> ";_NEW;" <> fullName (violationSource rule) <> ";") <> ", SRC I",
              "          , TXT " <> tshow ("{EX} InsPair;tgt;" <> cptId <> ";_NEW;" <> fullName (violationTarget rule) <> ";") <> ", TGT I",
              "          , TXT \"{EX} InsPair;causer;VIOLATION;_NEW;ACTOR;\", SRC " <> sessionActorFrom (written (root (violationSource rule))) <> " )"
            ]
            | (creator, part) <- zip creators (violationParts rule)
          ]
          <> [ "RULE " <> generated "removeViolation" <> " : " <> own <> " |- src[" <> srcSign <> "];" <> violations rule <> ";tgt[" <> tgtSign <> "]~",
               "MEANING " <> tshow ("An atom of a violation of the rule " <> ruleText <> " exists for as long as its violation does."),
               "VIOLATION ( TXT " <> tshow ("{EX} DelAtom;" <> cptId <> ";") <> ", SRC I )",
               "RULE " <> generated "placeViolation" <> " : " <> own <> " |- liesWith;liesWith~",
               "MEANING " <> tshow ("A new violation of the rule " <> ruleText <> " is placed once: with the actor of the term after TO, else with its causer, else in the work basket of the rule."),
               "VIOLATION ( TXT \"{EX} InsPair;liesWith;VIOLATION;\", SRC I, TXT \";ACTOR;\", SRC " <> placement pr <> " )",
               "RULE " <> generated "keepPlace" <> " : " <> own <> ";liesWith;" <> eligible pr <> " |- PrototypeContext.placed",
               "MEANING \"The application remembers where a violation lay at the end of a transaction.\"",
               "VIOLATION ( TXT \"{EX} InsPair;PrototypeContext.placed;VIOLATION;\", SRC I, TXT \";ACTOR;\", TGT I )",
               "RULE " <> generated "returnViolation" <> " : " <> own <> ";(PrototypeContext.placed /\\ liesWith);(I[ACTOR] - " <> eligible pr <> ") |- -V[" <> violationOf pr <> "*ACTOR]",
               "MEANING " <> tshow ("A violation of the rule " <> ruleText <> " that lies with a user who may no longer take a role that maintains the rule goes to the work basket of the rule."),
               "VIOLATION ( TXT \"{EX} InsPair;liesWith;VIOLATION;\", SRC I, TXT " <> tshow (";ACTOR;" <> ruleText) <> " )",
               -- Written with a complement of V, like returnViolation: the form `|- V;eligible` costs a product in SQL,
               -- which took half the time of all conjuncts of a rule at 4000 violations.
               "RULE " <> generated "eligiblePlace" <> " : " <> own <> ";liesWith;(I[ACTOR] - " <> eligible pr <> ") |- -V[" <> violationOf pr <> "*ACTOR]",
               "MEANING " <> tshow ("A violation of the rule " <> ruleText <> " lies with a work basket or with a user who may take a role that maintains the rule."),
               "MESSAGE " <> tshow ("This work can lie only with a work basket or with a user who may take a role that maintains the rule " <> ruleText <> ".")
             ]
      where
        -- one rule per term of the violations
        creators = take (length (violationParts rule)) ["createViolation", "createOtherViolation"]
        ruleText = fullName (prName pr)
        cptId = fullName (violationConceptName (prName pr))
        own = "I[" <> violationOf pr <> "]"
        generated prefix = "PrototypeContext." <> prefix <> suffix pr
        srcSign = violationOf pr <> "*" <> written (violationSource rule)
        tgtSign = violationOf pr <> "*" <> written (violationTarget rule)

    -- The rule that a role sees: the violations that lie with the actor of the session,
    -- with the basket of the rule, or with an actor that the actor of the session draws from.
    restrict :: (ProcessRule, Rule) -> Guarded (Name, Term TermPrim)
    restrict (pr, rule) = (,) (prName pr) <$> parseRuleTerm "the violations that a session sees" visible
      where
        own = "I[" <> violationOf pr <> "]"
        visible =
          "src["
            <> violationOf pr
            <> "*"
            <> written (violationSource rule)
            <> "]~;("
            <> own
            <> " /\\ liesWith;("
            <> basket pr
            <> ";V[ACTOR*SESSION] \\/ (I[ACTOR] \\/ draws~);sessionActor~);\"_SESSION\"[SESSION];V[SESSION*"
            <> violationOf pr
            <> "]);tgt["
            <> violationOf pr
            <> "*"
            <> written (violationTarget rule)
            <> "] |- -V["
            <> written (violationSource rule)
            <> "*"
            <> written (violationTarget rule)
            <> "]"

    replaceRules :: [(Name, Term TermPrim)] -> P_Context -> P_Context
    replaceRules restricted ctx =
      ctx
        { ctx_rs = map replace (ctx_rs ctx),
          ctx_pats = [pat {pt_rls = map replace (pt_rls pat)} | pat <- ctx_pats ctx]
        }
      where
        replace :: P_Rule TermPrim -> P_Rule TermPrim
        replace r = case lookup (name r) restricted of
          Just term -> r {rr_exp = term}
          Nothing -> r

    -- The rules behind RECORDS: when an atom enters the domain of the term, the application records the actor of the session,
    -- and when it leaves the domain, the pair leaves the relation.
    -- The two rules have the forms @d |- n@ and @n |- d@, in which the oscillation analysis recognises
    -- that the one inserts and the other deletes on disjoint regions (Ampersand.FSpec.Oscillation, solveBound).
    recordMachinery :: (P_Relation, Term TermPrim) -> [Text]
    recordMachinery (d, term) =
      [ "RELATION " <> noticed <> "[" <> src <> "*" <> src <> "] [PROP]",
        "MEANING " <> tshow ("The application has seen this atom in the domain of the term that " <> relText <> " records."),
        "ROLE ExecEngine MAINTAINS " <> generated "record" <> ", " <> generated "unrecord",
        "RULE " <> generated "record" <> " : " <> domain <> " |- " <> noticedSigned,
        "MEANING " <> tshow ("The relation " <> relText <> " records the actor in whose transaction an atom enters the domain of its term."),
        "VIOLATION ( TXT " <> tshow ("{EX} InsPair;" <> noticed <> ";" <> srcId <> ";") <> ", SRC I, TXT " <> tshow (";" <> srcId <> ";") <> ", SRC I",
        "          , TXT " <> tshow ("{EX} InsPair;" <> relText <> ";" <> srcId <> ";") <> ", SRC I, TXT \";ACTOR;\", SRC " <> sessionActorFrom src <> " )",
        "RULE " <> generated "unrecord" <> " : " <> noticedSigned <> " |- " <> domain,
        "MEANING " <> tshow ("When an atom leaves the domain of the term that " <> relText <> " records, its pair leaves the relation."),
        "VIOLATION ( TXT " <> tshow ("{EX} DelPair;" <> noticed <> ";" <> srcId <> ";") <> ", SRC I, TXT " <> tshow (";" <> srcId <> ";") <> ", SRC I",
        "          , TXT " <> tshow ("{EX} DelPair;" <> relText <> ";" <> srcId <> ";") <> ", SRC I, TXT \";ACTOR;\", SRC " <> relText <> "[" <> src <> "*ACTOR] )"
      ]
      where
        relText = fullName (dec_nm d)
        src = prettyPrint (pSrc (dec_sign d))
        srcId = case pSrc (dec_sign d) of
          PCpt nm -> fullName nm
          P_ONE -> "ONE"
        tag = capitalise (localNameOf (dec_nm d)) <> T.filter (/= '.') srcId
        noticed = "PrototypeContext.noticed" <> tag
        noticedSigned = noticed <> "[" <> src <> "*" <> src <> "]"
        generated prefix = "PrototypeContext." <> prefix <> tag
        domain = "(I[" <> src <> "] /\\ (" <> prettyPrintQualified term <> ");(" <> prettyPrintQualified term <> ")~)"

    -- The term after TO has the violations of its rule as source and ACTOR as target.
    probeTo :: P_Context -> (ProcessRule, Rule) -> Guarded ()
    probeTo declared (pr, _) = case prTo pr of
      Nothing -> pure ()
      Just toTerm ->
        probe
          declared
          (prOrigin pr)
          ("The term after TO gives, for a violation of the rule " <> fullName (prName pr) <> ", the actor it lies with, so its type is [" <> violationOf pr <> "*ACTOR].")
          ("I[" <> violationOf pr <> "];(" <> prettyPrintQualified toTerm <> ") |- V[" <> violationOf pr <> "*ACTOR]")

    -- The term after RECORDS has the source concept of its relation as source, and the relation has ACTOR as target.
    probeRecords :: P_Context -> (P_Relation, Term TermPrim) -> Guarded ()
    probeRecords declared (d, term)
      | pTgt (dec_sign d) /= PCpt nameOfACTOR =
          Errors (pure (CTXE (origin d) ("The relation " <> fullName (dec_nm d) <> " records an actor, so its target concept is ACTOR.")))
      | otherwise =
          probe
            declared
            (origin d)
            ("The term after RECORDS has the source concept of the relation " <> fullName (dec_nm d) <> " as its source.")
            ("I[" <> src <> "];(" <> prettyPrintQualified term <> ");(" <> prettyPrintQualified term <> ")~ |- V[" <> src <> "*" <> src <> "]")
      where
        src = prettyPrint (pSrc (dec_sign d))

    -- Type check one rule in the declarations of the script. An error is reported at the statement of the script.
    probe :: P_Context -> Origin -> Text -> Text -> Guarded ()
    probe declared orig explanation ruleText = do
      term <- parseRuleTerm "a term of the script" ruleText
      let probing =
            (declarationsOf declared)
              { ctx_rs =
                  [ P_Rule
                      { pos = orig,
                        rr_nm = probeName,
                        rr_lbl = Nothing,
                        rr_exp = term,
                        rr_mean = [],
                        rr_msg = [],
                        rr_viol = Nothing
                      }
                  ]
              }
      case typecheck probing of
        Checked _ _ -> pure ()
        Errors errs -> Errors (pure (CTXE orig (explanation <> "\n  " <> T.intercalate "\n  " (concatMap (T.lines . tshow) (NE.toList errs)))))
      where
        probeName = case try2Name RuleName "probeOfViolationAtoms" of
          Right (nm, _) -> nm
          Left msg -> fatal msg
    capitalise :: Text -> Text
    capitalise t = case T.uncons t of
      Just (c, rest) -> T.cons (toUpper c) rest
      Nothing -> ""

-- | The concepts, relations and classifications of a context, without its rules, interfaces and population.
declarationsOf :: P_Context -> P_Context
declarationsOf ctx =
  ctx
    { ctx_ds = map plain (ctx_ds ctx),
      ctx_pats = [pat {pt_dcs = map plain (pt_dcs pat), pt_rls = [], pt_RRuls = [], pt_RIsas = [], pt_ids = [], pt_vds = [], pt_xps = [], pt_pop = [], pt_enfs = []} | pat <- ctx_pats ctx],
      ctx_rs = [],
      ctx_ks = [],
      ctx_rrules = [],
      ctx_risas = [],
      ctx_vs = [],
      ctx_ifcs = [],
      ctx_ps = [],
      ctx_pops = [],
      ctx_enfs = []
    }

-- | A relation without its term after RECORDS, for a check that is not about that term:
--   the term may range over violation concepts that such a check does not declare yet.
plain :: P_Relation -> P_Relation
plain d = d {dec_records = Nothing}
