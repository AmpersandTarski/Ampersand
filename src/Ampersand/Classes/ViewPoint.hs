{-# LANGUAGE DuplicateRecordFields #-}

module Ampersand.Classes.ViewPoint (Language (..), ruleFromIdentity) where

import Ampersand.ADL1
import Ampersand.Basics hiding (Identity, Ord (..))
import Ampersand.Classes.Relational (HasProps (properties), guaranteedProperties)
import qualified RIO.List as L
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T

-- Language exists because there are many data structures that behave like an ontology, such as Pattern, P_Context, and Rule.
-- These data structures are accessed by means of a common set of functions (e.g. rules, relations, etc.)

class Language a where
  relsDefdIn ::
    a ->
    -- | all relations that are declared in the scope of this viewpoint.
    --   These are user defined relations and all generated relarations,
    --   i.e. one relation for each GEN and one for each signal rule.
    --   Don't confuse relsDefdIn with bindedRelationsIn, which gives the relations that are
    --   used in a.)
    Relations
  udefrules ::
    a ->
    -- | all user defined rules that are maintained within this viewpoint,
    --   which are not property-, enforce- and not identity rules.
    Rules
  proprules ::
    a ->
    -- | all property rules that are maintained within this viewpoint.
    Rules
  proprules x =
    Set.fromList
      $ [rulefromProp p d | d <- toList $ relsDefdIn x, p <- toList (properties d), not (guaranteedByView d p)]
    where
      -- A derived relation that is a database view (issue #1744) has the population of its
      -- definition, so a property that the definition guarantees needs no rule: the rule would
      -- recompute the view to find nothing. A property the shape of the definition does not
      -- guarantee keeps its rule.
      derivedDefs = [(enfRel e, enfExpr e) | e <- enforces x, enfStorage e == DerivedView]
      guaranteedByView d p = case lookup d derivedDefs of
        Just definition -> p `elem` guaranteedProperties definition
        Nothing -> False
  identityRules :: a -> Rules -- all identity rules that are maintained within this viewpoint.
  identityRules x = Set.fromList . map ruleFromIdentity $ identities x
  enforceRules :: a -> Rules -- all enforcement rules that are maintained within this viewpoint.
  enforceRules = Set.fromList . concatMap enfRules . enforces
  unionRules :: a -> Rules -- the rules that follow from `CLASSIFY C IS A \/ B` statements (issue #1716)
  unionRules = Set.fromList . map ruleFromUnion . conceptUnions
  allRules :: a -> Rules
  allRules x = udefrules x `Set.union` proprules x `Set.union` identityRules x `Set.union` enforceRules x `Set.union` unionRules x
  conceptUnions :: a -> [AUnion] -- all `CLASSIFY C IS A \/ B` statements that are defined in a (issue #1716)
  conceptUnions _ = []
  identities ::
    a ->
    -- | all keys that are defined in a
    [IdentityRule]
  viewDefs ::
    a ->
    -- | all views that are defined in a
    [ViewDef]
  enforces :: a -> [AEnforce] -- all Enforce statements that are defined in a
  gens ::
    a ->
    -- | all generalizations that are valid within this viewpoint
    [AClassify]
  patterns ::
    a ->
    -- | all patterns that are used in this viewpoint
    [Pattern]
  udefRoleRules ::
    a ->
    -- | all user defined RoleRules that are maintained within this viewpoint
    RoleRules
  allRoleRules :: a -> RoleRules

-- allRoleRules x = udefRoleRules x `Set.union` foldMapM roleRuleFromEnforceRule (enforces x)

-- | The rule that `CLASSIFY C IS A \/ B` states (issue #1716): every C is an A
--   or a B. The other direction, that every A and every B is a C, is in the
--   concept graph. The method is that of the 2015 paper on the type system,
--   which reads `CLASSIFY A ISA B` as the rule `I[A] = I[B] /\ I[A]`.
ruleFromUnion :: AUnion -> Rule
ruleFromUnion un =
  Rule
    { rrnm =
        withNameSpace
          (nameSpaceOf (ungen un))
          $ case try2Name RuleName ("union" <> (tshow . abs . hash . tshow $ un)) of
            Left err -> fatal $ "Not a proper Name: " <> err
            Right (nm, _) -> nm,
      rrlbl = Just . Label $ "Union rule for " <> fullName (ungen un),
      formalExpression = term,
      rrfps = origin un,
      rrmean = map toMeaning [minBound ..],
      rrmsg = [],
      rrviol = Nothing,
      rrpat = Nothing,
      rrkind = UnionDef (ungen un),
      rrOriginalTerm = tshow term
    }
  where
    term = EDcI (ungen un) .|-. unionOfMembers (fmap EDcI (unmembers un))
    unionOfMembers (x NE.:| xs) = foldr (.\/.) x xs
    toMeaning lang =
      Meaning
        . Markup lang
        . string2Blocks ReST
        $ case lang of
          English -> "Every " <> fullName (ungen un) <> " is one of " <> members
          Dutch -> "Elke " <> fullName (ungen un) <> " is een van " <> members
    members = T.intercalate ", " (map fullName (NE.toList (unmembers un)))

ruleFromIdentity :: IdentityRule -> Rule
ruleFromIdentity identity =
  mkKeyRule
    $ foldr (./\.) h t
    .|-. EDcI (idCpt identity)
  where
    {-    diamond e1 e2 = (flp e1 .\. e2) ./\. (e1 ./. flp e2)  -}
    (h NE.:| t) =
      fmap (\expr -> expr .:. flp expr) (identityAts identity)
    mkKeyRule term =
      Rule
        { rrnm = identityRuleName (name identity),
          rrlbl = Just . Label $ "Identity " <> identityLabel,
          formalExpression = term,
          rrfps = origin identity, -- position in source file
          rrmean = map toMeaning [minBound ..],
          rrmsg = map toMessage [minBound ..],
          rrviol = Nothing,
          rrpat = idPat identity,
          rrkind = Identity (idCpt identity), -- This rule was not specified as a rule in the Ampersand script, but has been generated by a computer
          -- Machine-generated identity rule: no original (pre-typecheck) term exists,
          -- so we record the generated expression instead.
          rrOriginalTerm = tshow term
        }
      where
        toMeaning lang =
          Meaning
            . Markup lang
            . string2Blocks ReST
            $ case lang of
              English -> "Identity rule, following from identity " <> fullName identity
              Dutch -> "Identiteitsregel, volgend uit identiteit " <> fullName identity
        identityLabel = case idlabel identity of
          Just (Label lbl) -> lbl
          Nothing -> localNameOf identity
        -- The message that a user reads when two atoms have the same values, such as
        -- "Another Shortage has the same order and product."
        -- A term that is no relation has no name to show, so the message then names the identity.
        toMessage lang =
          Markup lang
            . string2Blocks ReST
            $ case lang of
              English -> "Another " <> localNameOf (idCpt identity) <> " has the same " <> enumerate "and" <> "."
              Dutch -> "Er is al een " <> localNameOf (idCpt identity) <> " met gelijke " <> enumerate "en" <> "."
        enumerate conjunction = case traverse relationName (NE.toList (identityAts identity)) of
          Nothing -> identityLabel
          Just [] -> identityLabel
          Just [nm] -> nm
          Just nms -> T.intercalate ", " (L.take (length nms - 1) nms) <> " " <> conjunction <> " " <> T.concat (L.drop (length nms - 1) nms)
        relationName expr = case expr of
          EDcD rel -> Just (localNameOf rel)
          _ -> Nothing

instance (Eq a, Language a) => Language [a] where
  relsDefdIn = Set.unions . map relsDefdIn
  udefrules = Set.unions . map udefrules
  identities = concatMap identities
  viewDefs = concatMap viewDefs
  enforces = concatMap enforces
  gens = L.nub . concatMap gens
  patterns = concatMap patterns
  udefRoleRules = Set.unions . map udefRoleRules
  allRoleRules = Set.unions . map allRoleRules

instance (Eq a, Language a) => Language (Set.Set a) where
  relsDefdIn = Set.unions . map relsDefdIn . toList
  udefrules = Set.unions . map udefrules . toList
  identities = L.nub . concatMap identities . toList
  viewDefs = L.nub . concatMap viewDefs . toList
  enforces = L.nub . concatMap enforces . toList
  gens = L.nub . concatMap gens . toList
  patterns = L.nub . concatMap patterns . toList
  udefRoleRules = Set.unions . map udefRoleRules . toList
  allRoleRules = Set.unions . map allRoleRules . toList

instance Language A_Context where
  relsDefdIn context =
    uniteRels
      ( relsDefdIn (patterns context)
          `Set.union` ctxds context
      )
    where
      -- relations with the same name, but different properties (decprps,pragma,etc.) may exist and need to be united
      -- decprps are united, all others are taken from the head.
      uniteRels :: Relations -> Relations
      uniteRels ds =
        Set.fromList
          . map fun
          . eqClass (==)
          $ toList ds
        where
          fun :: NE.NonEmpty Relation -> Relation
          fun rels =
            (NE.head rels)
              { decprps = Set.unions . fmap decprps $ rels
              }
  udefrules context = udefrules (ctxpats context) `Set.union` ctxrs context
  identities context = concatMap identities (ctxpats context) <> ctxks context
  viewDefs context = concatMap viewDefs (ctxpats context) <> ctxvs context
  enforces context = concatMap enforces (ctxpats context) <> ctxEnforces context
  gens context = L.nub $ concatMap gens (ctxpats context) <> ctxgs context
  conceptUnions = ctxunions
  patterns = ctxpats
  udefRoleRules context = udefRoleRules (ctxpats context) `Set.union` ctxrrules context
  allRoleRules context =
    allRoleRules (ctxpats context)
      `Set.union` ctxrrules context
      `Set.union` foldMap roleRuleFromEnforceRule (ctxEnforces context)

instance Language Pattern where
  relsDefdIn = ptdcs
  udefrules = ptrls -- all user defined rules in this pattern
  identities = ptids
  viewDefs = ptvds
  enforces = ptenfs
  gens = ptgns
  patterns pat = [pat]
  udefRoleRules = ptrrs
  allRoleRules pat = ptrrs pat `Set.union` foldMap roleRuleFromEnforceRule (ptenfs pat)

roleRuleFromEnforceRule :: AEnforce -> RoleRules
roleRuleFromEnforceRule x = Set.fromList . map mkRoleRule . enfRules $ x
  where
    mkRoleRule rul =
      A_RoleRule
        { arPos = origin rul,
          arRole =
            Role
              { pos = origin x,
                rlName = nameOfExecEngineRole,
                rlLbl = Nothing,
                rlIsService = False
              },
          arRule = name rul,
          arTo = Nothing,
          arSignal = False
        }
