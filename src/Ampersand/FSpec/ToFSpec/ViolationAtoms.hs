{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Violations of process rules lie with a role or with actors (issue #1802).
--
--   A process rule is a rule that a role other than the ExecEngine maintains, or that has a statement SIGNAL r TO t.
--   A script that names the concept Actor or Violation or the violation type of a process rule,
--   or that writes SIGNAL r TO t or the word RECORDS, gets for every process rule @r@:
--
--   * the violation type @VIOL_r@, a product type with the components @SRC@ and @TGT@
--     that specialises Violation, as if the script wrote @CONCEPT VIOL_r (SRC : A, TGT : B)@;
--   * rules for the ExecEngine that make an atom of that concept for every violation of @r@,
--     place it with the actors of the term after TO or else with the roles that maintain @r@,
--     and remove it when the violation is gone;
--   * the rule @r@ itself, restricted to the violations that the session may see.
--
--   A rule that no role maintains has no role for a violation to fall back on.
--   There a new violation lies with every actor that the term after TO gives,
--   and an invariant refuses a transaction in which a violation arises for which the term gives no actor.
--
--   A relation with RECORDS gets rules for the ExecEngine that record the actor of the session.
--
--   The additions are made as script text, from the rule as the type checker understands it,
--   as 'hardenRelaxedInvariants' does: the targets of @SRC@ and @TGT@ are the source and the target of the rule.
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
import Ampersand.Core.A2P_Converters (aConcept2pConcept)
import Ampersand.Core.AbstractSyntaxTree (largerConcepts)
import Ampersand.Core.ParseTree (DefinitionContainer (..))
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
      declarations <- declarationsFor signed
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
      addWarnings ownViolationTypes $ case machinery of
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
    scriptConceptDefs :: [PConceptDef]
    scriptConceptDefs = ctx_cs pCtx <> concatMap pt_cds (ctx_pats pCtx)

    -- The rules that a role other than the ExecEngine maintains.
    maintainedRules :: [Name]
    maintainedRules = L.nub [r | rr <- scriptRoleRules, not (null (mRoles rr)), not (all isExecEngine (mRoles rr)), r <- NE.toList (mRules rr)]

    -- The process rules: a role other than the ExecEngine maintains the rule, or a statement SIGNAL r TO t places its violations.
    -- 'checkStatements' has refused such a statement for a rule that the ExecEngine maintains.
    processRuleNames :: [Name]
    processRuleNames = L.nub (maintainedRules <> [r | rr <- scriptRoleRules, isJust (mTo rr), r <- NE.toList (mRules rr)])

    -- A script uses actors when it names Actor, Violation or the violation type of a process rule, or writes SIGNAL r TO t or RECORDS.
    usesActors :: Bool
    usesActors =
      any (isJust . mTo) scriptRoleRules
        || any (isJust . dec_records) allRelations
        || any builtIn (Set.toList namedConcepts)
      where
        builtIn (PCpt nm) = nm `elem` [nameOfActor, nameOfViolation] || nm `elem` map violationTypeName processRuleNames
        builtIn P_ONE = False
    namedConcepts :: Set.Set P_Concept
    namedConcepts =
      Set.unions
        [ Set.fromList (map (PCpt . name) scriptConceptDefs),
          pConcs allRelations,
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
      case concat [toForExecEngine, enforceOnBuiltIn, populationOfRecords, namesAroseIn] of
        [] -> pure ()
        e : es -> Errors (e NE.:| es)
      where
        toForExecEngine =
          [ CTXE (origin rr) ("The ExecEngine maintains the rule " <> fullName r <> " and resolves its violations within the transaction, so there is no violation to place. A statement SIGNAL " <> fullName r <> " TO with a term is for a rule that the ExecEngine does not maintain.")
            | rr <- scriptRoleRules,
              isJust (mTo rr),
              r <- NE.toList (mRules rr),
              r `notElem` maintainedRules,
              r `elem` execEngineRules
          ]
        execEngineRules = [r | rr <- scriptRoleRules, any isExecEngine (mRoles rr), r <- NE.toList (mRules rr)]
        enforceOnBuiltIn =
          [ CTXE (origin enf)
              $ if isRecords
                then "The relation " <> relName <> " records who did something, and nothing but the application writes it. So an ENFORCE statement cannot write it."
                else "An ENFORCE statement on liesWith would place a violation again at every change of its term, and so undo every move that a user makes. Use SIGNAL <rule> TO <term> to place a new violation, and an interface or an ExecEngine rule to move it."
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
        namesAroseIn =
          [ CTXE orig ("The application keeps in " <> aroseIn <> " in which anonymous session a violation arose, and forgets it when that session ends. An anonymous visitor leaves no trace, so a script does not name this relation.")
            | orig <-
                [origin prim | prim <- scriptPrims, mentionsAroseIn prim]
                  <> [origin pop | pop@P_RelPopu {} <- allPopulations, fullName pop == aroseIn]
          ]
        -- A declaration of the relation is not refused: it shows nothing,
        -- and a script that is restored from a meta-population declares what the compiler declared.
        mentionsAroseIn :: TermPrim -> Bool
        mentionsAroseIn (PNamedR rel) = fullName (p_nrnm rel) == aroseIn
        mentionsAroseIn (PFlipped prim) = mentionsAroseIn prim
        mentionsAroseIn _ = False
        -- Every leaf of every term that the script writes.
        scriptPrims :: [TermPrim]
        scriptPrims =
          concat
            [ concatMap toList scriptRules,
              concatMap toList allEnforces,
              concatMap (toList . ifc_Obj) (ctx_ifcs pCtx),
              concatMap toList (ctx_ks pCtx <> concatMap pt_ids (ctx_pats pCtx)),
              concatMap toList (ctx_vs pCtx <> concatMap pt_vds (ctx_pats pCtx)),
              concatMap toList [t | rr <- scriptRoleRules, Just t <- [mTo rr]],
              concatMap toList [t | d <- allRelations, Just t <- [dec_records d]]
            ]
        enforcedRelation :: TermPrim -> Maybe Text
        enforcedRelation (PNamedR rel) = Just (localNameOf (p_nrnm rel))
        enforcedRelation (PFlipped prim) = enforcedRelation prim
        enforcedRelation _ = Nothing

    -- The process rules of the script, each with all its roles and its one term after TO.
    collectProcessRules :: Guarded [ProcessRule]
    collectProcessRules = traverse collect processRuleNames
      where
        collect ruleName =
          -- Several statements may state the term, as long as it is one term.
          case L.nubBy ((==) `on` (prettyPrint . snd)) [(origin rr, t) | rr <- statements, Just t <- [mTo rr]] of
            (_, _) : (orig, _) : _ -> Errors (pure (CTXE orig ("The rule " <> fullName ruleName <> " has different terms after TO in its SIGNAL statements. A new violation is placed once, so a rule has one such term.")))
            tos ->
              pure
                ProcessRule
                  { prName = ruleName,
                    prOrigin = maybe (maybe OriginUnknown origin (listToMaybe statements)) fst (listToMaybe tos),
                    prRoles = L.nubBy ((==) `on` rlName) [r | rr <- statements, r <- mRoles rr, not (isExecEngine r)],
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
              declarations <- declarationsFor known
              aCtx <- typecheck (skeleton (map prName ready) `mergeContexts` declarations)
              let typed = [(pr, rule) | pr <- ready, rule <- take 1 (filter ((== prName pr) . name) (Set.toList (udefrules aCtx)))]
              case [pr | pr <- ready, prName pr `notElem` map (prName . fst) typed] of
                missing : _ -> Errors (pure (CTXE (prOrigin missing) ("The script has a statement about the rule " <> fullName (prName missing) <> ", but it has no rule of that name.")))
                [] -> case [pr | (pr, rule) <- typed, any ((== nameOfViolation) . name) [source (formalExpression rule), target (formalExpression rule)]] of
                  generic : _ -> Errors (pure (CTXE (prOrigin generic) ("The rule " <> fullName (prName generic) <> " ranges over the violations of every process rule, its own included. Narrow it with I[VIOL_s] for another rule s.")))
                  [] -> go (known <> typed) [pr | pr <- todo, prName pr `notElem` map prName ready]
        dependencies :: ProcessRule -> [Name]
        dependencies pr =
          [ r
            | rule <- scriptRules,
              name rule == prName pr,
              PCpt c <- Set.toList (pConcs rule),
              r <- map prName processRules,
              c == violationTypeName r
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

    -- The concepts and relations that every script with actors has, and the violation type of every given process rule.
    declarationsFor :: [(ProcessRule, Rule)] -> Guarded P_Context
    declarationsFor signed = do
      declarations <- parsed "the built-in concepts Actor and Violation" (genericDeclarations <> concatMap ruleDeclarations signed)
      pure (fresh declarations {ctx_cs = ctx_cs declarations <> map violationType signed})

    -- The violation type of a rule is a product type: CONCEPT VIOL_r (SRC : A, TGT : B).
    -- It is made as a statement and not as text, because its name is in the name space of its rule.
    violationType :: (ProcessRule, Rule) -> PConceptDef
    violationType (pr, rule) =
      PConceptDef
        { pos = prOrigin pr,
          cdname = violationTypeName (prName pr),
          cdlbl = Nothing,
          cddef2 = PCDDefNew (PMeaning (P_Markup Nothing Nothing ("A violation of the rule " <> fullName (prName pr) <> "."))),
          cdmean = [],
          cdfrom = CONTEXT (ctx_nm pCtx),
          cdcomps =
            Just
              [ P_Component (prOrigin pr) (componentName pr "SRC") (aConcept2pConcept (violationSource rule)),
                P_Component (prOrigin pr) (componentName pr "TGT") (aConcept2pConcept (violationTarget rule))
              ]
        }
    -- The components SRC and TGT of the violation type of a rule, in the name space of the rule.
    componentName :: ProcessRule -> Text -> Name
    componentName pr txt = case try2Name RelationName txt of
      Right (nm, _) -> withNameSpace (nameSpaceOf (prName pr)) nm
      Left msg -> fatal msg
    srcOf, tgtOf :: ProcessRule -> Text
    srcOf pr = fullName (componentName pr "SRC")
    tgtOf pr = fullName (componentName pr "TGT")

    -- A script that defines a concept VIOL_r itself, without the components, means the violation type of the rule r.
    ownViolationTypes :: [Warning]
    ownViolationTypes =
      [ mkViolationTypeWarning (origin cd) (fullName (name cd)) (fullName r)
        | cd <- scriptConceptDefs,
          isNothing (cdcomps cd),
          r <- processRuleNames,
          name cd == violationTypeName r
      ]

    -- What the script states already is not stated again, so that an exported script, which states all of it, reads back as it was.
    -- A relation that the script declares keeps the properties that the compiler gives it, and the meaning that the script gives it.
    fresh :: P_Context -> P_Context
    fresh added =
      added
        { ctx_cs = [cd | cd <- ctx_cs added, not (any (sameDefinition cd) scriptConceptDefs)],
          ctx_ds = [if declaredInScript d then d {dec_Mean = []} else d | d <- ctx_ds added],
          ctx_reprs = [r | r <- ctx_reprs added, not (all (`elem` representedInScript) (reprcpts r))],
          ctx_gs = [g | g <- ctx_gs added, (specific g, generics g) `notElem` classifiedInScript]
        }
      where
        sameDefinition a b = name a == name b && components a == components b
        components = fmap (map (\c -> (cmp_name c, cmp_target c))) . cdcomps
        declaredInScript d = any (\s -> dec_nm s == dec_nm d && dec_sign s == dec_sign d) allRelations
        representedInScript = concatMap (NE.toList . reprcpts) (ctx_reprs pCtx <> concatMap pt_Reprs (ctx_pats pCtx))
        classifiedInScript = [(specific g, generics g) | g <- ctx_gs pCtx <> concatMap pt_gns (ctx_pats pCtx)]

    -- What every script with actors has.
    genericDeclarations :: [Text]
    genericDeclarations =
      [ "CONCEPT Violation \"A violation of a rule that an actor resolves.\"",
        "REPRESENT Actor TYPE OBJECT",
        "REPRESENT Violation TYPE MULTITABLE",
        "REPRESENT PrototypeContext.DateTime TYPE DATETIME",
        "RELATION sessionActor[SESSION*Actor] [UNI]",
        "MEANING \"The user of a session. A session without a token has none and is anonymous.\"",
        "RELATION draws[Actor*Actor]",
        "MEANING \"An actor sees what lies with the actors it draws from, as a member of a work basket or as a deputy.\"",
        "RELATION causer[Violation*Actor] [UNI]",
        "MEANING \"The actor that caused the violation. The runtime records it when the violation arises, and nothing changes it afterwards.\"",
        "RELATION liesWith[Violation*Actor]",
        "MEANING \"An actor in whose work basket the violation lies. A violation may lie with several actors.\"",
        "RELATION liesWith[Violation*PrototypeContext.Role]",
        "MEANING \"A role that the violation lies with. Every violation lies with at least one role or actor.\"",
        "RELATION arose[Violation*PrototypeContext.DateTime] [UNI]",
        "MEANING \"The moment at which the violation arose.\"",
        "RELATION PrototypeContext.sessionActiveRoles[SESSION*PrototypeContext.Role] [UNI]",
        "RELATION " <> aroseIn <> "[Violation*SESSION] [UNI]",
        "MEANING \"The anonymous session in which the violation arose. The pair is gone when that session ends.\"",
        "RELATION take[Violation*Violation] [PROP]",
        "MEANING \"A user who adds a violation to this relation reserves it: from then on it lies with that user only.\"",
        "RELATION isUser[Actor*Actor] [PROP]",
        "MEANING \"An actor that a token yields is a user. Any other actor is a work basket.\"",
        "RELATION actorRoles[Actor*PrototypeContext.Role]",
        "MEANING \"The roles that the token of the last login of a user held.\""
      ]

    -- The relation in which the application keeps the anonymous session in which a violation arose.
    -- Only the rules of this module read and write it: 'checkStatements' refuses a script that names it,
    -- because an anonymous visitor leaves no trace, so no interface or rule of a script shows which session caused what.
    aroseIn :: Text
    aroseIn = "PrototypeContext.aroseIn"
    -- The session of the transaction, if it has no actor.
    anonymousSession :: Text
    anonymousSession = "(\"_SESSION\"[SESSION] - sessionActor;sessionActor~)"

    -- A user who takes a violation becomes the only one it lies with. One rule does all of it in one repair,
    -- so that no other rule sees the violation while it lies with nobody. The ExecEngine computes every segment
    -- before it runs the first action; a segment with several atoms stands for all of them, and an action with
    -- an empty segment is skipped. A session without an actor therefore changes nothing but `take`.
    genericRules :: [Text]
    genericRules =
      [ "RELATION PrototypeContext.placed[Violation*Actor]",
        "MEANING \"An actor that might have the violation and that it lay with at the end of a transaction.\"",
        "RELATION PrototypeContext.isPlaced[Violation*Violation] [PROP]",
        "MEANING \"The application has placed the violation.\"",
        "ROLE ExecEngine MAINTAINS PrototypeContext.takeViolation",
        "RULE PrototypeContext.takeViolation : take[Violation*Violation] |- -V[Violation*Violation]",
        "MEANING \"A violation that a user takes lies with that user only.\"",
        "VIOLATION ( TXT \"{EX} InsPair;liesWith;Violation;\", SRC I, TXT \";Actor;\", SRC " <> me,
        "          , TXT \"{EX} DelPair;liesWith;Violation;\", SRC I, TXT \";Actor;\", SRC " <> withActor <> ";(liesWith[Violation*Actor] - " <> me <> ")",
        "          , TXT \"{EX} DelPair;liesWith;Violation;\", SRC I, TXT \";PrototypeContext.Role;\", SRC " <> withActor <> ";liesWith[Violation*PrototypeContext.Role]",
        "          , TXT \"{EX} DelPair;take;Violation;\", SRC I, TXT \";Violation;\", TGT I )"
      ]
      where
        me = sessionActorFrom "Violation"
        -- every violation if the session has an actor, and none if it has not
        withActor = domOn "Violation" me

    -- The atoms of a concept that a term starts from, written so that SQL computes a domain and no product.
    domOn :: Text -> Text -> Text
    domOn cpt t = "(I[" <> cpt <> "] /\\ (" <> t <> ");(" <> t <> ")~)"

    -- The actor of the current session, seen from an atom of the given concept.
    sessionActorFrom :: Text -> Text
    sessionActorFrom cpt = "V[" <> cpt <> "*SESSION];\"_SESSION\"[SESSION];sessionActor"

    -- The most generic concept above a concept. A term after SRC has a source at least as wide as that of its
    -- rule, and a rule such as `I[VIOL_r];urgent;liesWith |- liesWith;isUser` is wider than its left-hand side.
    root :: A_Concept -> A_Concept
    root c = case [g | g <- largerConcepts c, null (largerConcepts g)] of
      g : _ -> g
      [] -> c

    -- A concept as a script writes it, and as the ExecEngine names it.
    written :: A_Concept -> Text
    written c
      | c == ONE = "ONE"
      | otherwise = fullName c
    violationOf :: ProcessRule -> Text
    violationOf pr = fullName (violationTypeName (prName pr))
    suffix :: ProcessRule -> Text
    suffix = capitalise . T.filter (/= '.') . fullName . prName

    ruleDeclarations :: (ProcessRule, Rule) -> [Text]
    ruleDeclarations (pr, _) = ["CLASSIFY " <> violationOf pr <> " ISA Violation"]

    -- The roles that maintain a rule. A role stands for itself and for every role that is ISA that role.
    maintainers :: ProcessRule -> Text
    maintainers pr = "(" <> T.intercalate " \\/ " [tshow (fullName r) <> "[PrototypeContext.Role]" | r <- roles] <> ")"
      where
        roles = closure (map rlName (prRoles pr))
        closure rs = case L.nub [rlName spec | isa <- allRoleIsas, rlName (risaGen isa) `elem` rs, spec <- NE.toList (risaSpecs isa), rlName spec `notElem` rs] of
          [] -> rs
          more -> closure (rs <> more)

    -- Whoever may take a role that maintains the rule.
    mayMaintain :: ProcessRule -> Text
    mayMaintain pr = "(I[Actor] /\\ actorRoles[Actor*PrototypeContext.Role];" <> maintainers pr <> ";actorRoles[Actor*PrototypeContext.Role]~)"

    -- A violation lies with a work basket or with a user who may take a role that maintains its rule.
    eligible :: ProcessRule -> Text
    eligible pr = "((I[Actor] - isUser[Actor*Actor]) \\/ " <> mayMaintain pr <> ")"

    -- The violations of a rule that lie with no actor and with no role.
    unplaced :: ProcessRule -> Text
    unplaced pr =
      "((I["
        <> violationOf pr
        <> "] - "
        <> domOn (violationOf pr) ("(I[" <> violationOf pr <> "];liesWith[Violation*Actor])")
        <> ") - "
        <> domOn (violationOf pr) ("(I[" <> violationOf pr <> "];liesWith[Violation*PrototypeContext.Role])")
        <> ")"

    -- The actors that the term after TO gives for a violation and that may have it.
    -- A rule that no role maintains has no role that says who may have a violation, so there every actor of the term may have it.
    actorsOfTerm :: ProcessRule -> Term TermPrim -> Text
    actorsOfTerm pr toTerm
      | null (prRoles pr) = "(I[" <> violationOf pr <> "];(" <> prettyPrintQualified toTerm <> "))"
      | otherwise = "(I[" <> violationOf pr <> "];(" <> prettyPrintQualified toTerm <> ");" <> eligible pr <> ")"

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
      ("ROLE ExecEngine MAINTAINS " <> T.intercalate ", " (map generated (creators <> ["removeViolation"] <> placers <> (if hasRole then ["keepPlace", "returnViolation"] else []))))
        : concat
          [ [ "RULE " <> generated creator <> " : " <> part <> " |- " <> srcOf pr <> "[" <> srcSign <> "]~;" <> tgtOf pr <> "[" <> tgtSign <> "]",
              "MEANING " <> tshow ("Every violation of the rule " <> ruleText <> " is an atom."),
              "VIOLATION ( TXT " <> tshow ("{EX} InsAtom;" <> cptId),
              "          , TXT " <> tshow ("{EX} InsPair;" <> srcOf pr <> ";" <> cptId <> ";_NEW;" <> fullName (violationSource rule) <> ";") <> ", SRC I",
              "          , TXT " <> tshow ("{EX} InsPair;" <> tgtOf pr <> ";" <> cptId <> ";_NEW;" <> fullName (violationTarget rule) <> ";") <> ", TGT I",
              "          , TXT \"{EX} InsPair;causer;Violation;_NEW;Actor;\", SRC " <> sessionActorFrom (written (root (violationSource rule))),
              -- Only an anonymous session is kept: for a session with an actor the segment is empty, and the ExecEngine skips the action.
              "          , TXT \"{EX} InsPair;" <> aroseIn <> ";Violation;_NEW;SESSION;\", SRC V[" <> written (root (violationSource rule)) <> "*SESSION];" <> anonymousSession,
              "          , TXT \"{EX} InsPair;arose;Violation;_NEW;PrototypeContext.DateTime;{php}date(DATE_ISO8601)\" )"
            ]
            | (creator, part) <- zip creators (violationParts rule)
          ]
          <> [ "RULE " <> generated "removeViolation" <> " : " <> own <> " |- " <> srcOf pr <> "[" <> srcSign <> "];" <> violations rule <> ";" <> tgtOf pr <> "[" <> tgtSign <> "]~",
               "MEANING " <> tshow ("An atom of a violation of the rule " <> ruleText <> " exists for as long as its violation does."),
               "VIOLATION ( TXT " <> tshow ("{EX} DelAtom;" <> cptId <> ";") <> ", SRC I )"
             ]
          <> concat
            [ [ "RULE " <> generated "placeWithActors" <> " : " <> notPlaced <> ";" <> actorsOfTerm pr toTerm <> " |- -V[" <> violationOf pr <> "*Actor]",
                "MEANING " <> tshow ("A new violation of the rule " <> ruleText <> " is placed once, with the actors that the term after TO gives" <> (if hasRole then " and that may have it." else ".")),
                "VIOLATION ( TXT \"{EX} InsPair;liesWith;Violation;\", SRC I, TXT \";Actor;\", TGT I",
                "          , TXT \"{EX} InsPair;PrototypeContext.isPlaced;Violation;\", SRC I, TXT \";Violation;\", SRC I )"
              ]
              | Just toTerm <- [prTo pr]
            ]
          <> concat
            [ -- A rule that no role maintains has no role for a violation to fall back on, so its term gives an actor for every new violation.
              -- The rule reads the violations that the application has not placed, so a later change of the term leaves a placed violation where it lies.
              [ "RULE " <> generated "actorFor" <> " : " <> notPlaced <> " |- " <> actorsOfTerm pr toTerm <> ";" <> actorsOfTerm pr toTerm <> "~",
                "MEANING " <> tshow ("The term after TO gives at least one actor for every new violation of the rule " <> ruleText <> "."),
                "MESSAGE " <> tshow ("A violation of the rule " <> ruleText <> " would lie with nobody: the term after TO in the statement SIGNAL " <> ruleText <> " gives no actor for it."),
                "VIOLATION ( TXT \"(\", SRC " <> srcOf pr <> "[" <> srcSign <> "], TXT \", \", SRC " <> tgtOf pr <> "[" <> tgtSign <> "], TXT \")\" )"
              ]
              | not hasRole,
                Just toTerm <- [prTo pr]
            ]
          <> concat
            [ [ "RULE " <> generated "placeWithRoles" <> " : " <> withNobody <> ";V[" <> violationOf pr <> "*PrototypeContext.Role];" <> maintainers pr <> " |- -V[" <> violationOf pr <> "*PrototypeContext.Role]",
                "MEANING " <> tshow ("A violation of the rule " <> ruleText <> " that lies with nobody lies with the roles that maintain the rule, unless it is new and the term after TO gives an actor that may have it."),
                "VIOLATION ( TXT \"{EX} InsPair;liesWith;Violation;\", SRC I, TXT \";PrototypeContext.Role;\", TGT I",
                "          , TXT \"{EX} InsPair;PrototypeContext.isPlaced;Violation;\", SRC I, TXT \";Violation;\", SRC I )",
                "RULE " <> generated "keepPlace" <> " : " <> own <> ";liesWith[Violation*Actor];" <> eligible pr <> " |- PrototypeContext.placed",
                "MEANING \"The application remembers with which actors a violation lay at the end of a transaction.\"",
                "VIOLATION ( TXT \"{EX} InsPair;PrototypeContext.placed;Violation;\", SRC I, TXT \";Actor;\", TGT I )",
                "RULE " <> generated "returnViolation" <> " : " <> own <> ";(PrototypeContext.placed /\\ liesWith[Violation*Actor]);(I[Actor] - " <> eligible pr <> ") |- -V[" <> violationOf pr <> "*Actor]",
                "MEANING " <> tshow ("A violation of the rule " <> ruleText <> " leaves a user who may no longer take a role that maintains the rule."),
                "VIOLATION ( TXT \"{EX} DelPair;liesWith;Violation;\", SRC I, TXT \";Actor;\", TGT I )",
                -- Written with a complement of V, like returnViolation: the form `|- V;eligible` costs a product in SQL,
                -- which took half the time of all conjuncts of a rule at 4000 violations.
                "RULE " <> generated "eligiblePlace" <> " : " <> own <> ";liesWith[Violation*Actor];(I[Actor] - " <> eligible pr <> ") |- -V[" <> violationOf pr <> "*Actor]",
                "MEANING " <> tshow ("A violation of the rule " <> ruleText <> " lies with a work basket or with a user who may take a role that maintains the rule."),
                "MESSAGE " <> tshow ("This work can lie only with a work basket or with a user who may take a role that maintains the rule " <> ruleText <> ".")
              ]
              | hasRole
            ]
      where
        -- A rule that a role maintains keeps its violations with that role or with whoever may take it.
        hasRole = not (null (prRoles pr))
        -- one rule per term of the violations
        creators = take (length (violationParts rule)) ["createViolation", "createOtherViolation"]
        placers = ["placeWithActors" | isJust (prTo pr)] <> ["placeWithRoles" | hasRole]
        -- A violation that the application has not placed yet. The placing rules do not read liesWith for it,
        -- so that a repair that removes a pair of liesWith cannot make a new violation of placeWithActors:
        -- the rules that place and the rules that take away form no cycle (Ampersand.FSpec.Oscillation).
        notPlaced = "(" <> own <> " - " <> own <> ";PrototypeContext.isPlaced;" <> own <> ")"
        -- the violations that lie with nobody, except the new ones that placeWithActors places
        withNobody = case prTo pr of
          Nothing -> unplaced pr
          Just toTerm -> "(" <> unplaced pr <> " - (" <> notPlaced <> " /\\ " <> domOn (violationOf pr) (actorsOfTerm pr toTerm) <> "))"
        ruleText = fullName (prName pr)
        cptId = violationOf pr
        own = "I[" <> violationOf pr <> "]"
        generated prefix = "PrototypeContext." <> prefix <> suffix pr
        srcSign = violationOf pr <> "*" <> written (violationSource rule)
        tgtSign = violationOf pr <> "*" <> written (violationTarget rule)

    -- The rule that a session sees. The term alone says which violations those are, so an application shows the rule to every session:
    -- the violations that lie with the actor of the session or with an actor that this actor draws from;
    -- for a session with an actor, the violations that lie with its active role;
    -- and for a session without an actor, the violations that arose in it.
    -- An anonymous session thus sees what it caused and nothing of the work of others, and a user sees what lies with them in every role.
    restrict :: (ProcessRule, Rule) -> Guarded (Name, Term TermPrim)
    restrict (pr, rule) = (,) (prName pr) <$> parseRuleTerm "the violations that a session sees" visible
      where
        own = "I[" <> violationOf pr <> "]"
        visible =
          srcOf pr
            <> "["
            <> violationOf pr
            <> "*"
            <> written (violationSource rule)
            <> "]~;(("
            <> own
            <> " /\\ liesWith[Violation*Actor];(I[Actor] \\/ draws~);sessionActor~;\"_SESSION\"[SESSION];V[SESSION*"
            <> violationOf pr
            <> "]) \\/ ("
            <> own
            <> " /\\ liesWith[Violation*PrototypeContext.Role];PrototypeContext.sessionActiveRoles~;(\"_SESSION\"[SESSION] /\\ sessionActor;sessionActor~);V[SESSION*"
            <> violationOf pr
            <> "]) \\/ ("
            <> own
            <> " /\\ "
            <> aroseIn
            <> ";"
            <> anonymousSession
            <> ";V[SESSION*"
            <> violationOf pr
            <> "]));"
            <> tgtOf pr
            <> "["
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
        "          , TXT " <> tshow ("{EX} InsPair;" <> relText <> ";" <> srcId <> ";") <> ", SRC I, TXT \";Actor;\", SRC " <> sessionActorFrom src <> " )",
        "RULE " <> generated "unrecord" <> " : " <> noticedSigned <> " |- " <> domain,
        "MEANING " <> tshow ("When an atom leaves the domain of the term that " <> relText <> " records, its pair leaves the relation."),
        "VIOLATION ( TXT " <> tshow ("{EX} DelPair;" <> noticed <> ";" <> srcId <> ";") <> ", SRC I, TXT " <> tshow (";" <> srcId <> ";") <> ", SRC I",
        "          , TXT " <> tshow ("{EX} DelPair;" <> relText <> ";" <> srcId <> ";") <> ", SRC I, TXT \";Actor;\", SRC " <> relText <> "[" <> src <> "*Actor] )"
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

    -- The term after TO has the violations of its rule as source and Actor as target.
    probeTo :: P_Context -> (ProcessRule, Rule) -> Guarded ()
    probeTo declared (pr, _) = case prTo pr of
      Nothing -> pure ()
      Just toTerm ->
        probe
          declared
          (prOrigin pr)
          ("The term after TO gives, for a violation of the rule " <> fullName (prName pr) <> ", the actors it lies with, so its type is [" <> violationOf pr <> "*Actor].")
          ("I[" <> violationOf pr <> "];(" <> prettyPrintQualified toTerm <> ") |- V[" <> violationOf pr <> "*Actor]")

    -- The term after RECORDS has the source concept of its relation as source, and the relation has Actor as target.
    probeRecords :: P_Context -> (P_Relation, Term TermPrim) -> Guarded ()
    probeRecords declared (d, term)
      | pTgt (dec_sign d) /= PCpt nameOfActor =
          Errors (pure (CTXE (origin d) ("The relation " <> fullName (dec_nm d) <> " records an actor, so its target concept is Actor.")))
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
