{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UndecidableInstances #-}

module Ampersand.FSpec.Transformers
  ( nameSpaceFormalAmpersand,
    transformersFormalAmpersand,
    transformersPrototypeContext,
    Transformer (..),
    PopAtom (..),
    instances,
    identityRuleOf,
    productTypesOf,
  )
where

import Ampersand.ADL1
import Ampersand.Basics hiding (first, second)
import Ampersand.Classes
import Ampersand.Core.ParseTree (DefinitionContainer (..), originFiles, readOrigin, sortKeyIn)
import Ampersand.Core.ShowAStruct (AStruct (showA))
import Ampersand.FSpec.FSpec
import Ampersand.FSpec.Instances
import Data.Typeable (typeOf)
import qualified RIO.List as L
import qualified RIO.Map as Map
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T

-- import qualified Text.Pandoc.Shared as P

-- | The function that retrieves the population of
--   some relation of Formal Ampersand of a given
--   ampersand script.
data Transformer = Transformer
  { tRel :: Name, -- name of relation
    tSrc :: Name, -- name of source
    tTrg :: Name, -- name of target
    tPairs :: [PAtomPair] -- the population of this relation from the user's script.
  }

-- | This datatype reflects the nature of an atom. It is use to construct
--   the atom.
data PopAtom
  = -- | Any Text. must be:
    --      * unique in the scope of the entire fspec
    --      * storable in a 255 database field
    DirtyId !Text1
  | -- | Intended to be observable by users. Not a 'dirty id'.
    PopAlphaNumeric !Text
  | PopInt !Integer
  deriving (Eq, Ord)

instance Show PopAtom where
  show x =
    case x of
      DirtyId str -> show str
      PopAlphaNumeric str -> show str
      PopInt i -> show i

dirtyId :: (Unique a) => a -> Maybe PopAtom
dirtyId x = DirtyId <$> idWithoutType x

dirtyId' :: (Unique e) => e -> PopAtom
dirtyId' x = case dirtyId x of
  Nothing -> fatal $ "Not a valid dirtyId could be generated: " <> tshow (typeOf x) <> ": " <> text1ToText (showUnique x)
  Just pa -> pa

dirtyIdWithoutType :: (Unique a) => a -> Maybe PopAtom
dirtyIdWithoutType x = DirtyId <$> idWithoutType x

dirtyIdWithoutType' :: (Unique e) => e -> PopAtom
dirtyIdWithoutType' x = case dirtyIdWithoutType x of
  Nothing -> fatal $ "Not a valid dirtyIdWithoutType could be generated: " <> tshow (typeOf x) <> ": " <> text1ToText (showUnique x)
  Just pa -> pa

-- Function for PrototypeContext transformers. These atoms don't need to have a type prefix
toTransformer :: (Text, Text, Text, [(PopAtom, PopAtom)]) -> Transformer
toTransformer (rel, src, tgt, tuples) =
  Transformer rel' src' tgt' tuples'
  where
    rel' = case try2Name RelationName $ tshow rel of
      Left err -> fatal $ "Not a valid RelationName: `" <> err <> "`"
      Right (nm, _) -> nm
    src' = case try2Name ConceptName $ tshow src of
      Left err -> fatal $ "Not a valid ConceptName for soucre: `" <> err <> "`"
      Right (nm, _) -> nm
    tgt' = case try2Name ConceptName $ tshow tgt of
      Left err -> fatal $ "Not a valid ConceptName for soucre: `" <> err <> "`"
      Right (nm, _) -> nm
    tuples' :: [PAtomPair]
    tuples' = map popAtomPair2PAtomPair tuples
    popAtomPair2PAtomPair (a, b) =
      PPair MeatGrinder (pAtom2AtomValue a) (pAtom2AtomValue b)
    pAtom2AtomValue :: PopAtom -> PAtomValue
    pAtom2AtomValue atm =
      case atm of
        DirtyId str -> ScriptString MeatGrinder (text1ToText str)
        PopAlphaNumeric str -> ScriptString MeatGrinder str
        PopInt i -> ScriptInt MeatGrinder i

nameSpaceFormalAmpersand :: NameSpace
nameSpaceFormalAmpersand =
  [ case try2Namepart "FormalAmpersand" of
      Left (Left err) -> fatal $ "Not a valid NamePart: " <> err
      Left (Right np) -> np
      Right np -> np
  ]

-- | The list of all transformers, one for each and every relation in Formal Ampersand.
transformersFormalAmpersand :: FSpec -> [Transformer]
transformersFormalAmpersand = withSortKeys . transformersFormalAmpersand'

-- | The transformers, with the sort key of every origin that one of them writes (issue #1781).
--   The Atlas sorts the elements of a context by the keys of their origins, in the order of the script.
withSortKeys :: [Transformer] -> [Transformer]
withSortKeys ts =
  ts
    <> [ toTransformer
           ( "FormalAmpersand.sortKey",
             "FormalAmpersand.Origin",
             "FormalAmpersand.SortKey",
             [ (PopAlphaNumeric txt, PopAlphaNumeric key)
               | (txt, o) <- origins,
                 Just key <- [sortKeyIn (originFiles (snd <$> origins)) o]
             ]
           )
       ]
  where
    originConcept = tTrg (toTransformer ("FormalAmpersand.origin", "FormalAmpersand.Rule", "FormalAmpersand.Origin", []))
    origins = [(txt, readOrigin txt) | txt <- L.nub [txt | t <- ts, tTrg t == originConcept, PPair _ _ (ScriptString _ txt) <- tPairs t]]

-- | The product types of a script: every concept that a CONCEPT statement gives a list of components, with that list.
-- | The rule that says that two atoms of a product type with the same components are the same atom:
--   the rule of its identity, or, for a product type without components, the rule that it has one atom at most.
identityRuleOf :: A_Context -> AConceptDef -> [(Origin, Name, A_Concept)] -> [Rule]
identityRuleOf ctx cd comps =
  if null comps
    then [r | r <- Set.elems (udefrules ctx), fullName r == fullName cd, origin r == origin cd]
    else [ruleFromIdentity idf | idf <- identities ctx, idCpt idf == acdcpt cd, origin idf == origin cd]

productTypesOf :: FSpec -> [(AConceptDef, [(Origin, Name, A_Concept)])]
productTypesOf fSpec = L.nubBy ((==) `on` (acdcpt . fst)) [(cd, comps) | cd <- conceptDefs fSpec, Just comps <- [acdcomps cd]]

transformersFormalAmpersand' :: FSpec -> [Transformer]
transformersFormalAmpersand' fSpec =
  map
    toTransformer
    [ {-
      -}
      ( "FormalAmpersand.allConjuncts",
        "FormalAmpersand.Context",
        "FormalAmpersand.Conjunct",
        [ (dirtyId' ctx, dirtyId' conj)
          | ctx :: A_Context <- instanceList fSpec,
            conj :: Conjunct <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.allRoles",
        "FormalAmpersand.Context",
        "FormalAmpersand.Role",
        [ (dirtyId' ctx, dirtyId' rol)
          | ctx :: A_Context <- instanceList fSpec,
            rol :: Role <- instanceList fSpec
        ]
      ),
      -- ( "FormalAmpersand.allRules",
      --   "FormalAmpersand.Pattern",
      --   "FormalAmpersand.Rule",
      --   {-Inj-}
      --   [ (dirtyId' pat, dirtyId' rul)
      --     | pat :: Pattern <- instanceList fSpec,
      --       rul :: Rule <- Set.elems $ allRules pat
      --   ]
      -- ),
      ( "FormalAmpersand.allRules",
        "FormalAmpersand.Rule",
        "FormalAmpersand.Context",
        [ (dirtyId' rul, dirtyId' ctx)
          | ctx :: A_Context <- instanceList fSpec,
            rul :: Rule <- Set.elems $ allRules ctx
        ]
      ),
      ( "FormalAmpersand.arg",
        "FormalAmpersand.UnaryTerm",
        "FormalAmpersand.Term",
        [ (dirtyId' expr, dirtyId' x)
          | expr :: Expression <- instanceList fSpec,
            Just x <- [arg expr]
        ]
      ),
      -- ( "FormalAmpersand.asMarkdown",
      --   "FormalAmpersand.Markup",
      --   "FormalAmpersand.Text",
      --   [ (dirtyId' mrk, (PopAlphaNumeric . P.stringify . amPandoc) mrk)
      --     | mrk :: Markup <- instanceList fSpec
      --   ]
      -- ),
      ( "FormalAmpersand.bind",
        "FormalAmpersand.BindedRelation",
        "FormalAmpersand.Relation",
        [ (dirtyId' expr, dirtyId' x)
          | expr :: Expression <- instanceList fSpec,
            Just x <- [bindedRel expr]
        ]
      ),
      ( "FormalAmpersand.concepts",
        "FormalAmpersand.Pattern",
        "FormalAmpersand.Concept",
        [ (dirtyId' pat, dirtyId' cpt)
          | pat :: Pattern <- instanceList fSpec,
            cpt :: A_Concept <- Set.elems $ concs pat
        ]
      ),
      ( "FormalAmpersand.rcConjunct",
        "FormalAmpersand.Conjunct",
        "FormalAmpersand.Term",
        [ (dirtyId' conj, dirtyId' (rcConjunct conj))
          | conj :: Conjunct <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.context",
        "FormalAmpersand.Concept",
        "FormalAmpersand.Context",
        [ (dirtyId' cpt, dirtyId' ctx)
          | ctx :: A_Context <- instanceList fSpec,
            cpt :: A_Concept <- Set.toList . concs $ ctx
        ]
      ),
      ( "FormalAmpersand.context",
        "FormalAmpersand.Interface",
        "FormalAmpersand.Context",
        [ (dirtyId' ifc, dirtyId' ctx)
          | ctx :: A_Context <- instanceList fSpec,
            ifc :: Interface <- ctxifcs ctx
        ]
      ),
      ( "FormalAmpersand.context",
        "FormalAmpersand.Isa",
        "FormalAmpersand.Context",
        [ (dirtyId' isa, dirtyId' ctx)
          | ctx :: A_Context <- instanceList fSpec,
            isa@Isa {} <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.context",
        "FormalAmpersand.IsE",
        "FormalAmpersand.Context",
        [ (dirtyId' ise, dirtyId' ctx)
          | ctx :: A_Context <- instanceList fSpec,
            ise@IsE {} <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.context",
        "FormalAmpersand.Pattern",
        "FormalAmpersand.Context",
        [ (dirtyId' pat, dirtyId' ctx)
          | ctx :: A_Context <- instanceList fSpec,
            pat :: Pattern <- instanceList fSpec
        ]
      ),
      -- ( "FormalAmpersand.context",
      --   "FormalAmpersand.Population",
      --   "FormalAmpersand.Context",
      --   [ (dirtyId' pop, dirtyId' ctx)
      --     | ctx :: A_Context <- instanceList fSpec,
      --       pop :: Population <- instanceList fSpec
      --   ]
      -- ),
      -- ( "FormalAmpersand.ctxcds",
      --   "FormalAmpersand.ConceptDef",
      --   "FormalAmpersand.Context",
      --   [ (dirtyId' cdf, dirtyId' ctx)
      --     | ctx :: A_Context <- instanceList fSpec,
      --       cdf :: AConceptDef <- instanceList fSpec
      --   ]
      -- ),
      ( "FormalAmpersand.relsDefdIn",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Context", ---contains ALL relations defined in this context
        [ (dirtyId' rel, dirtyId' ctx)
          | ctx :: A_Context <- instanceList fSpec,
            rel :: Relation <- Set.elems $ relsDefdIn ctx
        ]
      ),
      ( "FormalAmpersand.ctxds",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Context",
        [ (dirtyId' rel, dirtyId' ctx)
          | ctx :: A_Context <- instanceList fSpec,
            rel :: Relation <- Set.elems $ ctxds ctx
        ]
      ),
      ( "FormalAmpersand.ctxrs",
        "FormalAmpersand.Rule",
        "FormalAmpersand.Context",
        [ (dirtyId' rul, dirtyId' ctx)
          | ctx :: A_Context <- instanceList fSpec,
            rul :: Rule <- Set.elems . ctxrs $ ctx
        ]
      ),
      ( "FormalAmpersand.declaredIn",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Pattern",
        [ (dirtyId' rel, dirtyId' pat)
          | pat :: Pattern <- instanceList fSpec,
            rel :: Relation <- Set.elems $ relsDefdIn pat
        ]
      ),
      ( "FormalAmpersand.decMean",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Meaning",
        [ (dirtyId' rel, dirtyId' mean)
          | rel :: Relation <- instanceList fSpec,
            mean :: Meaning <- decMean rel
        ]
      ),
      ( "FormalAmpersand.decprL",
        "FormalAmpersand.Relation",
        "FormalAmpersand.String",
        [ (dirtyId' rel, (PopAlphaNumeric . decprL) rel)
          | rel :: Relation <- instanceList fSpec,
            (not . T.null . decprL) rel
        ]
      ),
      ( "FormalAmpersand.decprM",
        "FormalAmpersand.Relation",
        "FormalAmpersand.String",
        [ (dirtyId' rel, (PopAlphaNumeric . decprM) rel)
          | rel :: Relation <- instanceList fSpec,
            (not . T.null . decprM) rel
        ]
      ),
      ( "FormalAmpersand.decprR",
        "FormalAmpersand.Relation",
        "FormalAmpersand.String",
        [ (dirtyId' rel, (PopAlphaNumeric . decprR) rel)
          | rel :: Relation <- instanceList fSpec,
            (not . T.null . decprR) rel
        ]
      ),
      ( "FormalAmpersand.first",
        "FormalAmpersand.BinaryTerm",
        "FormalAmpersand.Term",
        [ (dirtyId' expr, dirtyId' x)
          | expr :: Expression <- instanceList fSpec,
            Just x <- [first expr]
        ]
      ),
      ( "FormalAmpersand.formalTerm",
        "FormalAmpersand.Rule",
        "FormalAmpersand.Term",
        [ (dirtyId' rul, dirtyId' (formalExpression rul))
          | rul :: Rule <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.gengen",
        "FormalAmpersand.Isa",
        "FormalAmpersand.Concept",
        [ (dirtyId' isa, dirtyId' (gengen isa))
          | isa@Isa {} <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.gengen",
        "FormalAmpersand.IsE",
        "FormalAmpersand.Concept",
        [ (dirtyId' ise, dirtyId' cpt)
          | ise@IsE {} <- instanceList fSpec,
            cpt <- NE.toList $ genrhs ise
        ]
      ),
      ( "FormalAmpersand.genspc",
        "FormalAmpersand.IsE",
        "FormalAmpersand.Concept",
        [ (dirtyId' ise, dirtyId' (genspc ise))
          | ise@IsE {} <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.genspc",
        "FormalAmpersand.Isa",
        "FormalAmpersand.Concept",
        [ (dirtyId' isa, dirtyId' (genspc isa))
          | isa@Isa {} <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.isProductType",
        "FormalAmpersand.Concept",
        "FormalAmpersand.Concept",
        [ (dirtyId' (acdcpt cd), dirtyId' (acdcpt cd))
          | (cd, _) <- productTypesOf fSpec
        ]
      ),
      ( "FormalAmpersand.component",
        "FormalAmpersand.Concept",
        "FormalAmpersand.Relation",
        [ (dirtyId' (acdcpt cd), dirtyId' rel)
          | (cd, comps) <- productTypesOf fSpec,
            (_, nm, tgt) <- comps,
            rel :: Relation <- instanceList fSpec,
            name rel == nm,
            source rel == acdcpt cd,
            target rel == tgt
        ]
      ),
      ( "FormalAmpersand.sequenceNr",
        "FormalAmpersand.Relation",
        "FormalAmpersand.SequenceNumber",
        [ (dirtyId' rel, PopInt nr)
          | (cd, comps) <- productTypesOf fSpec,
            ((_, nm, tgt), nr) <- zip comps [0 ..],
            rel :: Relation <- instanceList fSpec,
            name rel == nm,
            source rel == acdcpt cd,
            target rel == tgt
        ]
      ),
      ( "FormalAmpersand.identity",
        "FormalAmpersand.Concept",
        "FormalAmpersand.Rule",
        [ (dirtyId' (acdcpt cd), dirtyId' rul)
          | (cd, comps) <- productTypesOf fSpec,
            ctx :: A_Context <- instanceList fSpec,
            rul <- identityRuleOf ctx cd comps
        ]
      ),
      ( "FormalAmpersand.identityRules",
        "FormalAmpersand.Rule",
        "FormalAmpersand.Context",
        [ (dirtyId' rul, dirtyId' ctx)
          | ctx :: A_Context <- instanceList fSpec,
            rul <- Set.elems $ identityRules ctx
        ]
      ),
      ( "FormalAmpersand.identityRules",
        "FormalAmpersand.Rule",
        "FormalAmpersand.Pattern",
        [ (dirtyId' rul, dirtyId' pat)
          | pat :: Pattern <- instanceList fSpec,
            rul <- Set.elems $ identityRules pat
        ]
      ),
      ( "FormalAmpersand.ifcInputs",
        "FormalAmpersand.Interface",
        "FormalAmpersand.Relation",
        [] -- TODO future work
      ),
      ( "FormalAmpersand.ifcObj",
        "FormalAmpersand.Interface",
        "FormalAmpersand.ObjectDef",
        [ (dirtyId' ifc, dirtyId' (ifcObj ifc))
          | ifc :: Interface <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.ifcOutputs",
        "FormalAmpersand.Interface",
        "FormalAmpersand.Relation",
        [] -- TODO future work
      ),
      ( "FormalAmpersand.ifcPos",
        "FormalAmpersand.Interface",
        "FormalAmpersand.Origin",
        [ (dirtyId' ifc, popatom)
          | ifc :: Interface <- instanceList fSpec,
            Just popatom <- [originToPopAtom ifc]
        ]
      ),
      ( "FormalAmpersand.ifcPurpose",
        "FormalAmpersand.Interface",
        "FormalAmpersand.Purpose",
        [ (dirtyId' ifc, dirtyId' purp)
          | ifc :: Interface <- instanceList fSpec,
            purp <- purposes fSpec ifc
        ]
      ),
      ( "FormalAmpersand.ifcRoles",
        "FormalAmpersand.Interface",
        "FormalAmpersand.Role",
        [ (dirtyId' ifc, dirtyId' rol)
          | ifc <- instanceList fSpec,
            rol <- ifcRoles ifc
        ]
      ),
      ( "FormalAmpersand.isAPI",
        "FormalAmpersand.Interface",
        "FormalAmpersand.Interface",
        [ (dirtyId' ifc, dirtyId' ifc)
          | ifc :: Interface <- instanceList fSpec,
            ifcIsAPI ifc
        ]
      ),
      -- the following transformer can be calculated by the Exec Engine. So it can be removed here if so desired.
      ( "FormalAmpersand.isPublic",
        "FormalAmpersand.Interface",
        "FormalAmpersand.Interface",
        [ (dirtyId' ifc, dirtyId' ifc)
          | ifc :: Interface <- instanceList fSpec,
            null (ifcRoles ifc)
        ]
      ),
      ( "FormalAmpersand.isa",
        "FormalAmpersand.Concept",
        "FormalAmpersand.Concept",
        [ (dirtyId' (genspc ise), dirtyId' gCpt)
          | ise@IsE {} <- instanceList fSpec,
            gCpt <- NE.toList $ genrhs ise
        ]
          ++ [ (dirtyId' (genspc isa), dirtyId' (gengen isa))
               | isa@Isa {} <- instanceList fSpec
             ]
      ),
      -- The pairs of the ROLE ... ISA ... statements (issue #1376)
      ( "FormalAmpersand.isaRole",
        "FormalAmpersand.Role",
        "FormalAmpersand.Role",
        [ (dirtyId' (arsSpec ri), dirtyId' (arsGen ri))
          | ctx :: A_Context <- instanceList fSpec,
            ri <- ctxRoleIsas ctx
        ]
      ),
      -- The transitive closure of isaRole, as the compiler computes it
      ( "FormalAmpersand.isaRolePlus",
        "FormalAmpersand.Role",
        "FormalAmpersand.Role",
        [ (dirtyId' spc, dirtyId' gen)
          | ctx :: A_Context <- instanceList fSpec,
            (gen, spcs) <- Map.toList (roleHierarchy (ctxRoleIsas ctx)),
            spc <- Set.toList spcs
        ]
      ),
      ( "FormalAmpersand.label",
        "FormalAmpersand.FieldDef",
        "FormalAmpersand.FieldName",
        [ ( dirtyId' fld,
            PopAlphaNumeric
              ( case objPlainName fld of
                  Nothing -> fatal "This should not happen, because only fields with a label are filtered."
                  Just lbl -> text1ToText lbl
              )
          )
          | obj :: ObjectDef <- instanceList fSpec,
            fld <- fields obj,
            isJust (objPlainName fld)
        ]
      ),
      -- ( "FormalAmpersand.language",
      --   "FormalAmpersand.Context",
      --   "FormalAmpersand.Language",
      --   [ (dirtyId' ctx, (PopAlphaNumeric . tshow . ctxlang) ctx)
      --     | ctx :: A_Context <- instanceList fSpec
      --   ]
      -- ),
      -- ( "FormalAmpersand.language",
      --   "FormalAmpersand.Markup",
      --   "FormalAmpersand.Language",
      --   [ (dirtyId' mrk, (PopAlphaNumeric . tshow . amLang) mrk)
      --     | mrk :: Markup <- instanceList fSpec
      --   ]
      -- ),
      ( "FormalAmpersand.maintains",
        "FormalAmpersand.Role",
        "FormalAmpersand.Rule",
        [ (dirtyId' rol, dirtyId' rul)
          | (rol, rul) <- fRoleRuls fSpec
        ]
      ),
      ( "FormalAmpersand.markup",
        "FormalAmpersand.Meaning",
        "FormalAmpersand.Markup",
        [ (dirtyId' mean, dirtyId' . ameaMrk $ mean)
          | mean :: Meaning <- instanceList fSpec
        ]
      ),
      -- ( "FormalAmpersand.markup",
      --   "FormalAmpersand.Purpose",
      --   "FormalAmpersand.Markup",
      --   [ (dirtyId' purp, dirtyId' . explMarkup $ purp)
      --     | purp :: Purpose <- instanceList fSpec
      --   ]
      -- ),
      ( "FormalAmpersand.meaning",
        "FormalAmpersand.ConceptDef",
        "FormalAmpersand.Meaning",
        [ (dirtyId' cd, dirtyId' mean)
          | cd :: AConceptDef <- instanceList fSpec,
            mean <- acdMeanings cd
        ]
      ),
      ( "FormalAmpersand.meaning",
        "FormalAmpersand.Rule",
        "FormalAmpersand.Meaning",
        [ (dirtyId' rul, dirtyId' mean)
          | rul :: Rule <- instanceList fSpec,
            mean :: Meaning <- rrmean rul
        ]
      ),
      ( "FormalAmpersand.message",
        "FormalAmpersand.Rule",
        "FormalAmpersand.Message",
        [ (dirtyId' rul, dirtyId' msg)
          | rul :: Rule <- instanceList fSpec,
            msg <- rrmsg rul
        ]
      ),
      ( "FormalAmpersand.propertyRule",
        "FormalAmpersand.Relation",
        "FormalAmpersand.PropertyRule",
        [ (dirtyId' rel, dirtyId' rul)
          | ctx :: A_Context <- instanceList fSpec,
            rul <- Set.elems $ proprules ctx,
            Propty _ rel <- [rrkind rul]
        ]
      ),
      ( "FormalAmpersand.declaredthrough",
        "FormalAmpersand.PropertyRule",
        "FormalAmpersand.Property",
        [ (dirtyId' rul, (PopAlphaNumeric . tshow) prop)
          | ctx :: A_Context <- instanceList fSpec,
            rul <- Set.elems $ proprules ctx,
            Propty prop _ <- [rrkind rul]
        ]
      ),
      ( "FormalAmpersand.name",
        "FormalAmpersand.Concept",
        "FormalAmpersand.ConceptName",
        [ (dirtyId' cpt, (PopAlphaNumeric . fullName) cpt)
          | cpt :: A_Concept <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.name",
        "FormalAmpersand.Context",
        "FormalAmpersand.ContextName",
        [ (dirtyId' ctx, (PopAlphaNumeric . fullName) ctx)
          | ctx :: A_Context <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.name",
        "FormalAmpersand.Interface",
        "FormalAmpersand.InterfaceName",
        [ (dirtyId' ifc, (PopAlphaNumeric . fullName) ifc)
          | ifc :: Interface <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.name",
        "FormalAmpersand.Pattern",
        "FormalAmpersand.PatternName",
        [ (dirtyId' pat, (PopAlphaNumeric . fullName) pat)
          | pat :: Pattern <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.name",
        "FormalAmpersand.Relation",
        "FormalAmpersand.RelationName",
        [ (dirtyId' rel, (PopAlphaNumeric . fullName) rel)
          | rel :: Relation <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.name",
        "FormalAmpersand.Role",
        "FormalAmpersand.RoleName",
        [ (dirtyId' rol, (PopAlphaNumeric . fullName) rol)
          | rol :: Role <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.name",
        "FormalAmpersand.Rule",
        "FormalAmpersand.RuleName",
        [ (dirtyId' rul, (PopAlphaNumeric . fullName) rul)
          | rul :: Rule <- instanceList fSpec
        ]
      ),
      -- ( "FormalAmpersand.name",
      --   "FormalAmpersand.View",
      --   "FormalAmpersand.ViewDefName",
      --   [ (dirtyId' vd, PopAlphaNumeric . fullName $ vd)
      --     | vd :: ViewDef <- instanceList fSpec
      --   ]
      -- ),
      ( "FormalAmpersand.objDef",
        "FormalAmpersand.BxExpr",
        "FormalAmpersand.ObjectDef",
        [ (dirtyId' item, dirtyId' obj)
          | item@BxExpr {objE = obj} <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.objView",
        "FormalAmpersand.ObjectDef",
        "FormalAmpersand.View",
        [ (dirtyId' obj, PopAlphaNumeric . fullName $ vw)
          | obj :: ObjectDef <- instanceList fSpec,
            Just vw <- [objmView obj]
        ]
      ),
      ( "FormalAmpersand.origin",
        "FormalAmpersand.ObjectDef",
        "FormalAmpersand.Origin",
        [ (dirtyId' obj, popatom)
          | obj :: ObjectDef <- instanceList fSpec,
            Just popatom <- [originToPopAtom obj]
        ]
      ),
      ( "FormalAmpersand.operator",
        "FormalAmpersand.BinaryTerm",
        "FormalAmpersand.Operator",
        [ (dirtyId' expr, PopAlphaNumeric . tshow $ op)
          | expr :: Expression <- instanceList fSpec,
            Just op <- [binOp expr]
        ]
      ),
      ( "FormalAmpersand.operator",
        "FormalAmpersand.UnaryTerm",
        "FormalAmpersand.Operator",
        [ (dirtyId' expr, PopAlphaNumeric . tshow $ op)
          | expr :: Expression <- instanceList fSpec,
            Just op <- [unaryOp expr]
        ]
      ),
      ( "FormalAmpersand.origin",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Origin",
        [ (dirtyId' rel, popatom)
          | rel :: Relation <- instanceList fSpec,
            Just popatom <- [originToPopAtom rel]
        ]
      ),
      ( "FormalAmpersand.origin",
        "FormalAmpersand.ConceptDef",
        "FormalAmpersand.Origin",
        [ (dirtyId' cd, popatom)
          | cd :: AConceptDef <- instanceList fSpec,
            Just popatom <- [originToPopAtom cd]
        ]
      ),
      ( "FormalAmpersand.origin",
        "FormalAmpersand.Isa",
        "FormalAmpersand.Origin",
        [ (dirtyId' isa, popatom)
          | isa@Isa {} <- instanceList fSpec,
            Just popatom <- [originToPopAtom isa]
        ]
      ),
      ( "FormalAmpersand.origin",
        "FormalAmpersand.IsE",
        "FormalAmpersand.Origin",
        [ (dirtyId' ise, popatom)
          | ise@IsE {} <- instanceList fSpec,
            Just popatom <- [originToPopAtom ise]
        ]
      ),
      ( "FormalAmpersand.origin",
        "FormalAmpersand.Pattern",
        "FormalAmpersand.Origin",
        [ (dirtyId' pat, popatom)
          | pat :: Pattern <- instanceList fSpec,
            Just popatom <- [originToPopAtom pat]
        ]
      ),
      ( "FormalAmpersand.origin",
        "FormalAmpersand.Rule",
        "FormalAmpersand.Origin",
        [ (dirtyId' rul, popatom)
          | rul :: Rule <- instanceList fSpec,
            Just popatom <- [originToPopAtom rul]
        ]
      ),
      ( "FormalAmpersand.rrviol",
        "FormalAmpersand.Rule",
        "FormalAmpersand.PairView",
        [ (dirtyId' rul, dirtyId' pv)
          | rul@Rule {rrviol = Just pv} :: Rule <- instanceList fSpec
        ]
      ),
      -- The term after TO belongs to a rule, with or without a role that maintains the rule (issue #1802).
      ( "FormalAmpersand.placement",
        "FormalAmpersand.Rule",
        "FormalAmpersand.Term",
        [ (dirtyId' rul, dirtyId' (aplTerm pl))
          | rul :: Rule <- instanceList fSpec,
            pl <- take 1 [pl | ctx <- maybeToList (originalContext fSpec), pl <- ctxPlacements ctx, aplRule pl == name rul]
        ]
      ),
      ( "FormalAmpersand.placedInPattern",
        "FormalAmpersand.Rule",
        "FormalAmpersand.Pattern",
        [ (dirtyId' rul, dirtyId' pat)
          | rul :: Rule <- instanceList fSpec,
            pl <- take 1 [pl | ctx <- maybeToList (originalContext fSpec), pl <- ctxPlacements ctx, aplRule pl == name rul],
            pat :: Pattern <- instanceList fSpec,
            Just (name pat) == aplPattern pl
        ]
      ),
      ( "FormalAmpersand.prop",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Property",
        [ (dirtyId' rel, PopAlphaNumeric . tshow $ prop)
          | rel :: Relation <- instanceList fSpec,
            prop <- Set.elems $ decprps rel
        ]
      ),
      ( "FormalAmpersand.purpose",
        "FormalAmpersand.Concept",
        "FormalAmpersand.Purpose",
        [ (dirtyId' cpt, dirtyId' purp)
          | cpt :: A_Concept <- instanceList fSpec,
            purp <- purposes fSpec cpt
        ]
      ),
      ( "FormalAmpersand.purpose",
        "FormalAmpersand.Context",
        "FormalAmpersand.Purpose",
        [ (dirtyId' ctx, dirtyId' purp)
          | ctx :: A_Context <- instanceList fSpec,
            purp <- purposes fSpec ctx
        ]
      ),
      -- ( "FormalAmpersand.purpose",
      --   "FormalAmpersand.IdentityRule",
      --   "FormalAmpersand.Purpose",
      --   [ (dirtyId' idn, dirtyId' purp)
      --     | idn :: IdentityRule <- instanceList fSpec,
      --       purp <- purposes fSpec idn
      --   ]
      -- ),
      ( "FormalAmpersand.purpose",
        "FormalAmpersand.Interface",
        "FormalAmpersand.Purpose",
        [ (dirtyId' ifc, dirtyId' purp)
          | ifc :: Interface <- instanceList fSpec,
            purp <- purposes fSpec ifc
        ]
      ),
      ( "FormalAmpersand.purpose",
        "FormalAmpersand.Pattern",
        "FormalAmpersand.Purpose",
        [ (dirtyId' pat, dirtyId' purp)
          | pat :: Pattern <- instanceList fSpec,
            purp <- purposes fSpec pat
        ]
      ),
      ( "FormalAmpersand.purpose",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Purpose",
        [ (dirtyId' rel, dirtyId' purp)
          | rel :: Relation <- instanceList fSpec,
            purp <- purposes fSpec rel
        ]
      ),
      ( "FormalAmpersand.purpose",
        "FormalAmpersand.Rule",
        "FormalAmpersand.Purpose",
        [ (dirtyId' rul, dirtyId' purp)
          | rul :: Rule <- instanceList fSpec,
            purp <- purposes fSpec rul
        ]
      ),
      ( "FormalAmpersand.purpose",
        "FormalAmpersand.View",
        "FormalAmpersand.Purpose",
        [ (dirtyId' vw, dirtyId' purp)
          | vw :: ViewDef <- instanceList fSpec,
            purp <- purposes fSpec vw
        ]
      ),
      ( "FormalAmpersand.pvsExp",
        "FormalAmpersand.PairViewSegment",
        "FormalAmpersand.Term",
        [ (dirtyId' pvs, dirtyId' (pvsExp pvs))
          | pvs@PairViewExp {} :: PairViewSegment Expression <- instanceList fSpec
        ]
      ),
      -- The term after RECORDS of a relation (issue #1802).
      ( "FormalAmpersand.records",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Term",
        [ (dirtyId' (arcRel r), dirtyId' (arcTerm r))
          | ctx <- maybeToList (originalContext fSpec),
            r <- ctxRecords ctx
        ]
      ),
      -- ( "FormalAmpersand.relsDefdIn",
      --   "FormalAmpersand.Pattern",
      --   "FormalAmpersand.Relation",
      --   [ (dirtyId' pat, dirtyId' rel)
      --     | pat :: Pattern <- instanceList fSpec,
      --       rel <- Set.elems $ relsDefdIn pat
      --   ]
      -- ),
      ( "FormalAmpersand.second",
        "FormalAmpersand.BinaryTerm",
        "FormalAmpersand.Term",
        [ (dirtyId' expr, dirtyId' x)
          | expr :: Expression <- instanceList fSpec,
            Just x <- [second expr]
        ]
      ),
      ( "FormalAmpersand.segment",
        "FormalAmpersand.PairView",
        "FormalAmpersand.PairViewSegment",
        [ (dirtyId' pv, dirtyId' pvs)
          | pv :: PairView Expression <- instanceList fSpec,
            pvs <- NE.toList . ppv_segs $ pv
        ]
      ),
      ( "FormalAmpersand.sequenceNr",
        "FormalAmpersand.PairViewSegment",
        "FormalAmpersand.SequenceNumber",
        [ (dirtyId' pvs, PopInt nr)
          | pv :: PairView Expression <- instanceList fSpec,
            (pvs, nr) <- zip (NE.toList . ppv_segs $ pv) [0 ..]
        ]
      ),
      ( "FormalAmpersand.origin",
        "FormalAmpersand.PairViewSegment",
        "FormalAmpersand.Origin",
        [ (dirtyId' pvs, popatom)
          | pvs :: PairViewSegment Expression <- instanceList fSpec,
            Just popatom <- [originToPopAtom pvs]
        ]
      ),
      ( "FormalAmpersand.showADL",
        "FormalAmpersand.PairView",
        "FormalAmpersand.ShowADL",
        [ (dirtyId' pv, PopAlphaNumeric (showA pv))
          | pv :: PairView Expression <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.showADL",
        "FormalAmpersand.Term",
        "FormalAmpersand.ShowADL",
        [ (dirtyId' expr, PopAlphaNumeric (showA expr))
          | expr :: Expression <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.sign",
        "FormalAmpersand.Term",
        "FormalAmpersand.Signature",
        [ (dirtyId' expr, dirtyId' (sign expr))
          | expr :: Expression <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.sign",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Signature",
        [ (dirtyId' rel, dirtyId' (sign rel))
          | rel :: Relation <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.singleton",
        "FormalAmpersand.Singleton",
        "FormalAmpersand.AtomValue",
        [ (dirtyId' expr, PopAlphaNumeric (tshow x))
          | expr :: Expression <- instanceList fSpec,
            Just x <- [singleton expr]
        ]
      ),
      ( "FormalAmpersand.source",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Concept",
        [ (dirtyId' rel, dirtyId' (source rel))
          | rel :: Relation <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.src",
        "FormalAmpersand.Signature",
        "FormalAmpersand.Concept",
        [ (dirtyId' sgn, dirtyId' (source sgn))
          | sgn :: Signature <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.srcOrTgt",
        "FormalAmpersand.PairViewSegment",
        "FormalAmpersand.SourceOrTarget",
        [ (dirtyId' pvs, PopAlphaNumeric . tshow . pvsSoT $ pvs)
          | pvs@PairViewExp {} :: PairViewSegment Expression <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.target",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Concept",
        [ (dirtyId' rel, dirtyId' (target rel))
          | rel :: Relation <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.label",
        "FormalAmpersand.BxTxt",
        "FormalAmpersand.FieldName",
        [ (dirtyId' item, PopAlphaNumeric (text1ToText lbl))
          | item@BxText {boxPlainName = Just lbl} <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.text",
        "FormalAmpersand.BxTxt",
        "FormalAmpersand.Text",
        [ (dirtyId' item, PopAlphaNumeric (boxtxt item))
          | item@BxText {} <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.text",
        "FormalAmpersand.PairViewSegment",
        "FormalAmpersand.String",
        [ (dirtyId' pvs, PopAlphaNumeric . pvsStr $ pvs)
          | pvs@PairViewText {} :: PairViewSegment Expression <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.tgt",
        "FormalAmpersand.Signature",
        "FormalAmpersand.Concept",
        [ (dirtyId' sgn, dirtyId' (target sgn))
          | sgn :: Signature <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.ttype",
        "FormalAmpersand.Concept",
        "FormalAmpersand.TType",
        [ (dirtyId' cpt, PopAlphaNumeric . tshow . cptTType fSpec $ cpt)
          | cpt :: A_Concept <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.udefrules",
        "FormalAmpersand.Rule",
        "FormalAmpersand.Context",
        [ (dirtyId' rul, dirtyId' ctx)
          | ctx :: A_Context <- instanceList fSpec,
            rul <- Set.elems $ udefrules ctx
        ]
      ),
      ( "FormalAmpersand.udefrules",
        "FormalAmpersand.Rule",
        "FormalAmpersand.Pattern",
        [ (dirtyId' rul, dirtyId' pat)
          | pat :: Pattern <- instanceList fSpec,
            rul <- Set.elems $ udefrules pat
        ]
      ),
      ( "FormalAmpersand.urlEncodedName",
        "FormalAmpersand.Concept",
        "FormalAmpersand.EncodedName",
        [ (dirtyId' cpt, PopAlphaNumeric . text1ToText . urlEncodedName . name $ cpt)
          | cpt :: A_Concept <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.urlEncodedName",
        "FormalAmpersand.Pattern",
        "FormalAmpersand.EncodedName",
        [ (dirtyId' pat, PopAlphaNumeric . text1ToText . urlEncodedName . name $ pat)
          | pat :: Pattern <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.urlEncodedName",
        "FormalAmpersand.Rule",
        "FormalAmpersand.EncodedName",
        [ (dirtyId' rul, PopAlphaNumeric . text1ToText . urlEncodedName . name $ rul)
          | rul :: Rule <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.usedIn",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Term",
        [ (dirtyId' rel, dirtyId' expr)
          | expr :: Expression <- instanceList fSpec,
            rel :: Relation <- Set.elems $ bindedRelationsIn expr
        ]
      ),
      ( "FormalAmpersand.userCpt",
        "FormalAmpersand.Epsilon",
        "FormalAmpersand.Concept",
        [ (dirtyId' expr, dirtyId' x)
          | expr :: Expression <- instanceList fSpec,
            Just (x :: A_Concept) <- [userCpt expr]
        ]
      ),
      ( "FormalAmpersand.userSrc",
        "FormalAmpersand.V",
        "FormalAmpersand.Concept",
        [ (dirtyId' expr, dirtyId' x)
          | expr :: Expression <- instanceList fSpec,
            Just x <- [userSrc expr]
        ]
      ),
      ( "FormalAmpersand.userTgt",
        "FormalAmpersand.V",
        "FormalAmpersand.Concept",
        [ (dirtyId' expr, dirtyId' x)
          | expr :: Expression <- instanceList fSpec,
            Just x <- [userTgt expr]
        ]
      ),
      ( "FormalAmpersand.versionInfo",
        "FormalAmpersand.Context",
        "FormalAmpersand.AmpersandVersion",
        [ (dirtyId' ctx, PopAlphaNumeric (longVersion appVersion))
          | ctx :: A_Context <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.violatable",
        "FormalAmpersand.Interface",
        "FormalAmpersand.Rule",
        [] -- TODO future work
      )
    ]
    <> tmpNewTransformerDefsFA fSpec

-- | The following transformers provide the metamodel needed to run a prototype.
transformersPrototypeContext :: FSpec -> [Transformer]
transformersPrototypeContext fSpec =
  map
    toTransformer
    -- the following transformer is also contained in FormalAmpersand.
    [ ( "PrototypeContext.isAPI",
        "PrototypeContext.Interface",
        "PrototypeContext.Interface",
        [ (dirtyIdWithoutType' ifc, dirtyIdWithoutType' ifc)
          | ifc :: Interface <- instanceList fSpec,
            ifcIsAPI ifc
        ]
      ),
      ( "PrototypeContext.ifcConcept",
        "PrototypeContext.Interface",
        "PrototypeContext.ConceptName",
        [ (dirtyIdWithoutType' ifc, PopAlphaNumeric . fullName . source . objExpression . ifcObj $ ifc)
          | ifc :: Interface <- instanceList fSpec
        ]
      ),
      ( "PrototypeContext.ifcCanCreate",
        "PrototypeContext.Interface",
        "PrototypeContext.Interface",
        interfacesWith crudC
      ),
      ( "PrototypeContext.ifcCanUpdate",
        "PrototypeContext.Interface",
        "PrototypeContext.Interface",
        interfacesWith crudU
      ),
      ( "PrototypeContext.ifcCanDelete",
        "PrototypeContext.Interface",
        "PrototypeContext.Interface",
        interfacesWith crudD
      ),
      -- the following transformer can be calculated by the Exec Engine.
      -- it is also contained in FormalAmpersand.
      ( "PrototypeContext.isPublic",
        "PrototypeContext.Interface",
        "PrototypeContext.Interface",
        [ (dirtyIdWithoutType' ifc, dirtyIdWithoutType' ifc)
          | ifc :: Interface <- instanceList fSpec,
            null (ifcRoles ifc)
        ]
      ),
      -- the following transformer is also contained in FormalAmpersand.
      ( "PrototypeContext.label",
        "PrototypeContext.Interface",
        "PrototypeContext.Label",
        [ (dirtyIdWithoutType' ifc, PopAlphaNumeric . label $ ifc)
          | ifc :: Interface <- instanceList fSpec
        ]
      ),
      -- the following transformer is called name[Role*RoleName] in FormalAmpersand
      -- Every role of the script has a label: the one it was given, or its name.
      -- That pair makes the role an atom of PrototypeContext.Role, also a role that occurs in no FOR clause
      -- because it only maintains a rule. Without the atom no session could take the role,
      -- and a violation could not lie with it (issue #1792).
      -- The role of the ExecEngine is the exception: no session takes it, so it gets a label only when the script gives it one.
      ( "PrototypeContext.label",
        "PrototypeContext.Role",
        "PrototypeContext.Label",
        [ (dirtyIdWithoutType' role, PopAlphaNumeric . label $ role)
          | role :: Role <- instanceList fSpec,
            isJust (rlLbl role) || name role /= nameOfExecEngineRole
        ]
      ),
      -- the following transformer is called ifcRoles[Interface*Role] in FormalAmpersand
      -- Every interface is delivered with at least one role: its explicit FOR-roles, or
      -- the "Any" role when the script couples no role to the interface. "Any" is satisfied
      -- by every authenticated role (but not by the Anonymous no-user role).
      ( "PrototypeContext.ifcRoles",
        "PrototypeContext.Interface",
        "PrototypeContext.Role",
        [ (dirtyIdWithoutType' ifc, dirtyIdWithoutType' role)
          | ifc :: Interface <- instanceList fSpec,
            role <- ifcRoles ifc
        ]
          <> [ (dirtyIdWithoutType' ifc, PopAlphaNumeric "Any")
               | ifc :: Interface <- instanceList fSpec,
                 null (ifcRoles ifc)
             ]
      ),
      ( "PrototypeContext.ifc",
        "PrototypeContext.NavMenuItem",
        "PrototypeContext.Interface",
        [] -- TODO
      ),
      ( "PrototypeContext.label",
        "PrototypeContext.NavMenuItem",
        "PrototypeContext.Label",
        [] -- TODO
      ),
      ( "PrototypeContext.isSubItemOf",
        "PrototypeContext.NavMenuItem",
        "PrototypeContext.NavMenuItem",
        [] -- TODO
      ),
      ( "PrototypeContext.isSubItemOfPlus", -- maintained at runtime (Warshall), empty at generation
        "PrototypeContext.NavMenuItem",
        "PrototypeContext.NavMenuItem",
        []
      ),
      ( "PrototypeContext.isSubItemOfStar", -- maintained at runtime, empty at generation
        "PrototypeContext.NavMenuItem",
        "PrototypeContext.NavMenuItem",
        []
      ),
      ( "PrototypeContext.isSubItemOfCopy", -- scratch for TransitiveClosure, empty at generation
        "PrototypeContext.NavMenuItem",
        "PrototypeContext.NavMenuItem",
        []
      ),
      ( "PrototypeContext.isVisible",
        "PrototypeContext.NavMenuItem",
        "PrototypeContext.NavMenuItem",
        [] -- TODO
      ),
      ( "PrototypeContext.isPartOf",
        "PrototypeContext.NavMenuItem",
        "PrototypeContext.NavMenu",
        [] -- TODO
      ),
      ( "PrototypeContext.seqNr",
        "PrototypeContext.NavMenuItem",
        "PrototypeContext.SeqNr",
        [] -- TODO
      ),
      ( "PrototypeContext.url",
        "PrototypeContext.NavMenuItem",
        "PrototypeContext.URL",
        [] -- TODO
      ),
      ( "PrototypeContext.navItemRoles",
        "PrototypeContext.NavMenuItem",
        "PrototypeContext.Role",
        [] -- TODO
      ),
      ( "PrototypeContext.lastAccess",
        "SESSION",
        "PrototypeContext.DateTime",
        [] -- TODO
      ),
      ( "PrototypeContext.sessionActiveRoles",
        "SESSION",
        "PrototypeContext.Role",
        [] -- TODO
      ),
      ( "PrototypeContext.sessionAllowedRoles",
        "SESSION",
        "PrototypeContext.Role",
        [] -- TODO
      )
    ]
  where
    -- The interfaces in which the object at the root, or an object in a box inside it, has this right.
    interfacesWith right =
      [ (dirtyIdWithoutType' ifc, dirtyIdWithoutType' ifc)
        | ifc :: Interface <- instanceList fSpec,
          any (right . objcrud) (objectsIn (ifcObj ifc))
      ]
    objectsIn obj =
      obj : case objmsub obj of
        Just Box {siObjs = items} -> concat [objectsIn (objE item) | item@BxExpr {} <- items]
        _ -> []

class (Instances a) => HasPurpose a where
  purposes :: FSpec -> a -> [Purpose]
  purposes fSpec a =
    Set.toList . Set.filter (isFor a) . instances $ fSpec
  isFor :: a -> Purpose -> Bool

instance HasPurpose A_Concept where
  isFor cpt purp =
    case explObj purp of
      ExplConcept x -> cpt == x
      _ -> False

instance HasPurpose A_Context where
  isFor ctx purp =
    case explObj purp of
      ExplContext x -> name ctx == x
      _ -> False

instance HasPurpose Relation where
  isFor rel purp =
    case explObj purp of
      ExplRelation x -> rel == x
      _ -> False

instance HasPurpose IdentityRule where
  isFor idf purp =
    case explObj purp of
      ExplInterface x -> name idf == x
      _ -> False

instance HasPurpose Interface where
  isFor ifc purp =
    case explObj purp of
      ExplInterface x -> name ifc == x
      _ -> False

instance HasPurpose Pattern where
  isFor pat purp =
    case explObj purp of
      ExplPattern x -> name pat == x
      _ -> False

instance HasPurpose Rule where
  isFor rul purp =
    case explObj purp of
      ExplRule x -> name rul == x
      _ -> False

instance HasPurpose ViewDef where
  isFor vw purp =
    case explObj purp of
      ExplViewDef x -> name vw == x
      _ -> False

data ExprInfo = ExprInfo
  { binOp' :: Maybe BinOp,
    unaryOp' :: Maybe UnaryOp,
    bindedRel' :: Maybe Relation,
    first' :: Maybe Expression,
    second' :: Maybe Expression,
    arg' :: Maybe Expression, -- argument of a unary expression
    param' :: Maybe PBinOp, -- a relational operator of type (source(Expression) -> target(Expression) -> Bool)
    userCpt' :: Maybe A_Concept, -- the concept of an Epsilon (and thus I too) Expression
    userSrc' :: Maybe A_Concept, -- the source concept of a V Expression
    userTgt' :: Maybe A_Concept, -- the target concept of a V Expression
    singleton' :: Maybe PAtomValue -- the value of a singleton Expression
  }

binOp :: Expression -> Maybe BinOp
binOp = binOp' . exprInfo

unaryOp :: Expression -> Maybe UnaryOp
unaryOp = unaryOp' . exprInfo

bindedRel :: Expression -> Maybe Relation
bindedRel = bindedRel' . exprInfo

first :: Expression -> Maybe Expression
first = first' . exprInfo

second :: Expression -> Maybe Expression
second = second' . exprInfo

arg :: Expression -> Maybe Expression
arg = arg' . exprInfo

userCpt :: Expression -> Maybe A_Concept
userCpt = userCpt' . exprInfo

userSrc :: Expression -> Maybe A_Concept
userSrc = userSrc' . exprInfo

userTgt :: Expression -> Maybe A_Concept
userTgt = userTgt' . exprInfo

singleton :: Expression -> Maybe PAtomValue
singleton = singleton' . exprInfo

exprInfo :: Expression -> ExprInfo
exprInfo expr =
  case expr of
    (EEqu (l, r)) ->
      ExprInfo
        { binOp' = Just Equivalence,
          unaryOp' = Nothing,
          bindedRel' = Nothing,
          first' = Just l,
          second' = Just r,
          arg' = Nothing,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (EInc (l, r)) ->
      ExprInfo
        { binOp' = Just Inclusion,
          unaryOp' = Nothing,
          bindedRel' = Nothing,
          first' = Just l,
          second' = Just r,
          arg' = Nothing,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (EIsc (l, r)) ->
      ExprInfo
        { binOp' = Just Equivalence,
          unaryOp' = Nothing,
          bindedRel' = Nothing,
          first' = Just l,
          second' = Just r,
          arg' = Nothing,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (EUni (l, r)) ->
      ExprInfo
        { binOp' = Just Union,
          unaryOp' = Nothing,
          bindedRel' = Nothing,
          first' = Just l,
          second' = Just r,
          arg' = Nothing,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (EDif (l, r)) ->
      ExprInfo
        { binOp' = Just Difference,
          unaryOp' = Nothing,
          bindedRel' = Nothing,
          first' = Just l,
          second' = Just r,
          arg' = Nothing,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (ELrs (l, r)) ->
      ExprInfo
        { binOp' = Just LeftResidu,
          unaryOp' = Nothing,
          bindedRel' = Nothing,
          first' = Just l,
          second' = Just r,
          arg' = Nothing,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (ERrs (l, r)) ->
      ExprInfo
        { binOp' = Just RightResidu,
          unaryOp' = Nothing,
          bindedRel' = Nothing,
          first' = Just l,
          second' = Just r,
          arg' = Nothing,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (EDia (l, r)) ->
      ExprInfo
        { binOp' = Just Diamond,
          unaryOp' = Nothing,
          bindedRel' = Nothing,
          first' = Just l,
          second' = Just r,
          arg' = Nothing,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (ECps (l, r)) ->
      ExprInfo
        { binOp' = Just Composition,
          unaryOp' = Nothing,
          bindedRel' = Nothing,
          first' = Just l,
          second' = Just r,
          arg' = Nothing,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (ERad (l, r)) ->
      ExprInfo
        { binOp' = Just RelativeAddition,
          unaryOp' = Nothing,
          bindedRel' = Nothing,
          first' = Just l,
          second' = Just r,
          arg' = Nothing,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (EPrd (l, r)) ->
      ExprInfo
        { binOp' = Just CartesianProduct,
          unaryOp' = Nothing,
          bindedRel' = Nothing,
          first' = Just l,
          second' = Just r,
          arg' = Nothing,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (EKl0 e) ->
      ExprInfo
        { binOp' = Nothing,
          unaryOp' = Just KleeneStar,
          bindedRel' = Nothing,
          first' = Nothing,
          second' = Nothing,
          arg' = Just e,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (EKl1 e) ->
      ExprInfo
        { binOp' = Nothing,
          unaryOp' = Just KleenePlus,
          bindedRel' = Nothing,
          first' = Nothing,
          second' = Nothing,
          arg' = Just e,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (EFlp e) ->
      ExprInfo
        { binOp' = Nothing,
          unaryOp' = Just Converse,
          bindedRel' = Nothing,
          first' = Nothing,
          second' = Nothing,
          arg' = Just e,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (ECpl e) ->
      ExprInfo
        { binOp' = Nothing,
          unaryOp' = Just UnaryMinus,
          bindedRel' = Nothing,
          first' = Nothing,
          second' = Nothing,
          arg' = Just e,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (EBrk e) ->
      ExprInfo
        { binOp' = binOp e,
          unaryOp' = unaryOp e,
          bindedRel' = bindedRel e,
          first' = first e,
          second' = second e,
          arg' = arg e,
          param' = Nothing,
          userCpt' = userCpt e,
          userSrc' = userSrc e,
          userTgt' = userTgt e,
          singleton' = singleton e
        }
    (EDcD r) ->
      ExprInfo
        { binOp' = Nothing,
          unaryOp' = Nothing,
          bindedRel' = Just r,
          first' = Nothing,
          second' = Nothing,
          arg' = Nothing,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (EDcI cpt) ->
      ExprInfo
        { binOp' = Nothing,
          unaryOp' = Nothing,
          bindedRel' = Nothing,
          first' = Nothing,
          second' = Nothing,
          arg' = Nothing,
          param' = Nothing,
          userCpt' = Just cpt,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (EBin oper sgn) ->
      ExprInfo
        { binOp' = Nothing,
          unaryOp' = Nothing,
          bindedRel' = Nothing,
          first' = Nothing,
          second' = Nothing,
          arg' = Nothing,
          param' = Just oper,
          userCpt' = Just (source sgn), -- TODO enhance to full signature
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Nothing
        }
    (EDcV sgn) ->
      ExprInfo
        { binOp' = Nothing,
          unaryOp' = Nothing,
          bindedRel' = Nothing,
          first' = Nothing,
          second' = Nothing,
          arg' = Nothing,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Just (source sgn),
          userTgt' = Just (target sgn),
          singleton' = Nothing
        }
    (EMp1 val _) ->
      ExprInfo
        { binOp' = Nothing,
          unaryOp' = Nothing,
          bindedRel' = Nothing,
          first' = Nothing,
          second' = Nothing,
          arg' = Nothing,
          param' = Nothing,
          userCpt' = Nothing,
          userSrc' = Nothing,
          userTgt' = Nothing,
          singleton' = Just val
        }

data UnaryOp
  = KleeneStar
  | KleenePlus
  | Converse
  | UnaryMinus
  | Bracket
  deriving (Eq, Show, Typeable)

instance Unique UnaryOp where
  showUnique = toText1Unsafe . tshow

data BinOp
  = CartesianProduct
  | Composition
  | Diamond
  | Difference
  | Equivalence
  | Inclusion
  | Intersection
  | LeftResidu
  | RightResidu
  | RelativeAddition
  | Union
  deriving (Eq, Show, Typeable)

instance Unique BinOp where
  showUnique = toText1Unsafe . tshow

instance Unique (Either BinOp UnaryOp) where
  showUnique (Left a) = showUnique a
  showUnique (Right b) = showUnique b

-- TODO: fix FormalAmpersand to get Pragma inside it in a proper way.
decprL, decprM, decprR :: Relation -> Text
decprL = maybe "" praLeft . decpr
decprM = maybe "" praMid . decpr
decprR = maybe "" praRight . decpr

tmpNewTransformerDefsFA :: FSpec -> [Transformer]
tmpNewTransformerDefsFA fSpec =
  map
    toTransformer
    [ ( "FormalAmpersand.context",
        "FormalAmpersand.Rule",
        "FormalAmpersand.Context",
        [ (dirtyId' rul, dirtyId' ctx)
          | ctx :: A_Context <- instanceList fSpec,
            rul :: Rule <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.edit",
        "FormalAmpersand.FieldDef",
        "FormalAmpersand.Relation",
        [] -- TODO Future work
      ),
      ( "FormalAmpersand.editFlp",
        "FormalAmpersand.FieldDef",
        "FormalAmpersand.Relation",
        [] -- TODO
      ),
      ( "FormalAmpersand.fst",
        "FormalAmpersand.CombineStrings",
        "FormalAmpersand.String",
        [] -- TODO
      ),
      ( "FormalAmpersand.ifcQuads",
        "FormalAmpersand.Interface",
        "FormalAmpersand.Quad",
        [] -- TODO future work
      ),
      ( "FormalAmpersand.interfaces",
        "FormalAmpersand.Context",
        "FormalAmpersand.Interface",
        [ (dirtyId' ctx, dirtyId' ifc)
          | ctx :: A_Context <- instanceList fSpec,
            ifc :: Interface <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.interfaces",
        "FormalAmpersand.Role",
        "FormalAmpersand.Interface",
        [ (dirtyId' rol, dirtyId' ifc)
          | ifc :: Interface <- instanceList fSpec,
            rol <- ifcRoles ifc
        ]
      ),
      ( "FormalAmpersand.isaCopy",
        "FormalAmpersand.Concept",
        "FormalAmpersand.Concept",
        [] -- TODO
      ),
      ( "FormalAmpersand.isaPlus",
        "FormalAmpersand.Concept",
        "FormalAmpersand.Concept",
        [] -- TODO
      ),
      ( "FormalAmpersand.isaRfx",
        "FormalAmpersand.Concept",
        "FormalAmpersand.Concept",
        [] -- TODO
      ),
      ( "FormalAmpersand.isaRfxCopy",
        "FormalAmpersand.Concept",
        "FormalAmpersand.Concept",
        [] -- TODO
      ),
      ( "FormalAmpersand.isaRfxPlus",
        "FormalAmpersand.Concept",
        "FormalAmpersand.Concept",
        [] -- TODO
      ),
      ( "FormalAmpersand.isaRfxStar",
        "FormalAmpersand.Concept",
        "FormalAmpersand.Concept",
        [] -- TODO
      ),
      ( "FormalAmpersand.isaStar",
        "FormalAmpersand.Concept",
        "FormalAmpersand.Concept",
        [] -- TODO
      ),
      ( "FormalAmpersand.isUni",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Relation",
        [ (dirtyId' rel, dirtyId' rel)
          | rel :: Relation <- instanceList fSpec,
            isUni rel
        ]
      ),
      ( "FormalAmpersand.isTot",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Relation",
        [ (dirtyId' rel, dirtyId' rel)
          | rel :: Relation <- instanceList fSpec,
            isTot rel
        ]
      ),
      ( "FormalAmpersand.isMapping",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Relation",
        [ (dirtyId' rel, dirtyId' rel)
          | rel :: Relation <- instanceList fSpec,
            isMapping rel
        ]
      ),
      ( "FormalAmpersand.isInj",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Relation",
        [ (dirtyId' rel, dirtyId' rel)
          | rel :: Relation <- instanceList fSpec,
            isInj rel
        ]
      ),
      ( "FormalAmpersand.isSur",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Relation",
        [ (dirtyId' rel, dirtyId' rel)
          | rel :: Relation <- instanceList fSpec,
            isSur rel
        ]
      ),
      ( "FormalAmpersand.isBijective",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Relation",
        [ (dirtyId' rel, dirtyId' rel)
          | rel :: Relation <- instanceList fSpec,
            isBijective rel
        ]
      ),
      ( "FormalAmpersand.isAsy",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Relation",
        [ (dirtyId' rel, dirtyId' rel)
          | rel :: Relation <- instanceList fSpec,
            isAsy rel
        ]
      ),
      ( "FormalAmpersand.isSym",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Relation",
        [ (dirtyId' rel, dirtyId' rel)
          | rel :: Relation <- instanceList fSpec,
            isSym rel
        ]
      ),
      ( "FormalAmpersand.isProp",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Relation",
        [ (dirtyId' rel, dirtyId' rel)
          | rel :: Relation <- instanceList fSpec,
            isProp rel
        ]
      ),
      ( "FormalAmpersand.isTrn",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Relation",
        [ (dirtyId' rel, dirtyId' rel)
          | rel :: Relation <- instanceList fSpec,
            isTrn rel
        ]
      ),
      ( "FormalAmpersand.isRfx",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Relation",
        [ (dirtyId' rel, dirtyId' rel)
          | rel :: Relation <- instanceList fSpec,
            isRfx rel
        ]
      ),
      ( "FormalAmpersand.isIrf",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Relation",
        [ (dirtyId' rel, dirtyId' rel)
          | rel :: Relation <- instanceList fSpec,
            isIrf rel
        ]
      ),
      ( "FormalAmpersand.hasAttributes",
        "FormalAmpersand.Concept",
        "FormalAmpersand.Concept",
        [] -- The Atlas will maintain this population, so we don't need to do it here.
      ),
      ( "FormalAmpersand.isAttribute",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Relation",
        [] -- The Atlas will maintain this population, so we don't need to do it here.
      ),
      ( "FormalAmpersand.originatesFrom",
        "FormalAmpersand.Conjunct",
        "FormalAmpersand.Rule",
        [] -- TODO
      ),
      ( "FormalAmpersand.patRules",
        "FormalAmpersand.Pattern",
        "FormalAmpersand.Rule",
        [ (dirtyId' pat, dirtyId' rul)
          | pat :: Pattern <- instanceList fSpec,
            rul <- Set.toList (ptrls pat)
        ]
      ),
      ( "FormalAmpersand.result",
        "FormalAmpersand.CombineStrings",
        "FormalAmpersand.String",
        [] -- TODO
      ),
      ( "FormalAmpersand.snd",
        "FormalAmpersand.CombineStrings",
        "FormalAmpersand.String",
        [] -- TODO
      ),
      ( "FormalAmpersand.uses",
        "FormalAmpersand.Context",
        "FormalAmpersand.Pattern",
        [ (dirtyId' ctx, dirtyId' pat)
          | ctx :: A_Context <- instanceList fSpec,
            pat :: Pattern <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.valid",
        "FormalAmpersand.Concept",
        "FormalAmpersand.Context",
        [] -- TODO Future work
      ),
      ( "FormalAmpersand.valid",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Context",
        [] -- TODO Future work
      ),
      ( "FormalAmpersand.valid",
        "FormalAmpersand.Rule",
        "FormalAmpersand.Context",
        [] -- TODO Future work
      ),
      ( "FormalAmpersand.siHeader",
        "FormalAmpersand.Box",
        "FormalAmpersand.HTMLtemplateCall",
        [ (dirtyId' box, dirtyId' (siHeader box))
          | box@Box {} <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.siConcept",
        "FormalAmpersand.Box",
        "FormalAmpersand.Concept",
        [ (dirtyId' box, dirtyId' (siConcept box))
          | box@Box {} <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.objcruds",
        "FormalAmpersand.ObjectDef",
        "FormalAmpersand.Cruds",
        [ (dirtyId' od, PopAlphaNumeric . tshow . objcrud $ od)
          | od :: ObjectDef <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.objSub",
        "FormalAmpersand.ObjectDef",
        "FormalAmpersand.SubInterface",
        [ (dirtyId' od, dirtyId' si)
          | od :: ObjectDef <- instanceList fSpec,
            Just si <- [objmsub od]
        ]
      ),
      ( "FormalAmpersand.objTerm",
        "FormalAmpersand.ObjectDef",
        "FormalAmpersand.Term",
        [ (dirtyId' od, dirtyId' (objExpression od))
          | od :: ObjectDef <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.origin",
        "FormalAmpersand.SubInterface",
        "FormalAmpersand.Origin",
        [ (dirtyId' si, popatom)
          | si :: SubInterface <- instanceList fSpec,
            Just popatom <- [originToPopAtom si]
        ]
      ),
      ( "FormalAmpersand.siObjs",
        "FormalAmpersand.Box",
        "FormalAmpersand.BoxItem",
        [ (dirtyId' bx, dirtyId' item)
          | bx@Box {} <- instanceList fSpec,
            item <- siObjs bx
        ]
      ),
      ( "FormalAmpersand.sequenceNr",
        "FormalAmpersand.BoxItem",
        "FormalAmpersand.SequenceNumber",
        [ (dirtyId' item, PopInt nr)
          | bx@Box {} <- instanceList fSpec,
            (item, nr) <- zip (siObjs bx) [0 ..]
        ]
      ),
      ( "FormalAmpersand.isLink",
        "FormalAmpersand.InterfaceRef",
        "FormalAmpersand.InterfaceRef",
        [ (dirtyId' ref, dirtyId' ref)
          | ref@InterfaceRef {} <- instanceList fSpec,
            siIsLink ref
        ]
      ),
      ( "FormalAmpersand.references",
        "FormalAmpersand.InterfaceRef",
        "FormalAmpersand.Interface",
        [ (dirtyId' ref, dirtyId' ifc)
          | ref@InterfaceRef {} <- instanceList fSpec,
            ifc :: Interface <- instanceList fSpec,
            name ifc == siIfcId ref
        ]
      ),
      ( "FormalAmpersand.origin",
        "FormalAmpersand.BoxItem",
        "FormalAmpersand.Origin",
        [ (dirtyId' item, popatom)
          | item :: BoxItem <- instanceList fSpec,
            Just popatom <- [originToPopAtom item]
        ]
      ),
      ( "FormalAmpersand.concept",
        "FormalAmpersand.ConceptDef",
        "FormalAmpersand.Concept",
        [ (dirtyId' cd, dirtyId' cpt)
          | cd :: AConceptDef <- instanceList fSpec,
            cpt :: A_Concept <- instanceList fSpec,
            name cpt == name cd
        ]
      ),
      ( "FormalAmpersand.language",
        "FormalAmpersand.Markup",
        "FormalAmpersand.Language",
        [ (dirtyId' mkp, PopAlphaNumeric . tshow . amLang $ mkp)
          | mkp :: Markup <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.text",
        "FormalAmpersand.Markup",
        "FormalAmpersand.MarkupText",
        [ (dirtyId' mkp, PopAlphaNumeric . markup2Markdown $ mkp)
          | mkp :: Markup <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.explRefIds",
        "FormalAmpersand.Purpose",
        "FormalAmpersand.Text",
        [ (dirtyId' prp, PopAlphaNumeric txt)
          | prp :: Purpose <- instanceList fSpec,
            txt <- explRefIds prp
        ]
      ),
      ( "FormalAmpersand.explMarkup",
        "FormalAmpersand.Purpose",
        "FormalAmpersand.Markup",
        [ (dirtyId' prp, dirtyId' (explMarkup prp))
          | prp :: Purpose <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.origin",
        "FormalAmpersand.Purpose",
        "FormalAmpersand.Origin",
        [ (dirtyId' prp, popatom)
          | prp :: Purpose <- instanceList fSpec,
            Just popatom <- [originToPopAtom prp]
        ]
      ),
      ( "FormalAmpersand.language",
        "FormalAmpersand.Context",
        "FormalAmpersand.Language",
        [ (dirtyId' ctx, PopAlphaNumeric . tshow . ctxlang $ ctx)
          | ctx :: A_Context <- instanceList fSpec
        ]
      ),
      ( "FormalAmpersand.label",
        "FormalAmpersand.ConceptDef",
        "FormalAmpersand.Label",
        [(dirtyId' cd, PopAlphaNumeric lbl) | cd :: AConceptDef <- instanceList fSpec, Just (Label lbl) <- [mLabel cd]]
      ),
      ( "FormalAmpersand.label",
        "FormalAmpersand.Relation",
        "FormalAmpersand.Label",
        [(dirtyId' rel, PopAlphaNumeric lbl) | rel :: Relation <- instanceList fSpec, Just (Label lbl) <- [mLabel rel]]
      ),
      ( "FormalAmpersand.label",
        "FormalAmpersand.Rule",
        "FormalAmpersand.Label",
        [(dirtyId' rul, PopAlphaNumeric lbl) | rul :: Rule <- instanceList fSpec, Just (Label lbl) <- [mLabel rul]]
      ),
      ( "FormalAmpersand.label",
        "FormalAmpersand.Pattern",
        "FormalAmpersand.Label",
        [(dirtyId' pat, PopAlphaNumeric lbl) | pat :: Pattern <- instanceList fSpec, Just (Label lbl) <- [mLabel pat]]
      ),
      ( "FormalAmpersand.label",
        "FormalAmpersand.Interface",
        "FormalAmpersand.Label",
        [(dirtyId' ifc, PopAlphaNumeric lbl) | ifc :: Interface <- instanceList fSpec, Just (Label lbl) <- [mLabel ifc]]
      ),
      ( "FormalAmpersand.definedIn",
        "FormalAmpersand.ConceptDef",
        "FormalAmpersand.Pattern",
        [ (dirtyId' cd, dirtyId' pat)
          | cd :: AConceptDef <- instanceList fSpec,
            PATTERN pnm <- [acdfrom cd],
            pat :: Pattern <- instanceList fSpec,
            name pat == pnm
        ]
      ),
      ( "FormalAmpersand.definedIn",
        "FormalAmpersand.Isa",
        "FormalAmpersand.Pattern",
        [(dirtyId' g, dirtyId' pat) | pat :: Pattern <- instanceList fSpec, g@Isa {} <- ptgns pat]
      ),
      ( "FormalAmpersand.definedIn",
        "FormalAmpersand.IsE",
        "FormalAmpersand.Pattern",
        [(dirtyId' g, dirtyId' pat) | pat :: Pattern <- instanceList fSpec, g@IsE {} <- ptgns pat]
      ),
      ( "FormalAmpersand.unionMember",
        "FormalAmpersand.Concept",
        "FormalAmpersand.Concept",
        [ (dirtyId' (ungen u), dirtyId' m)
          | ctx :: A_Context <- instanceList fSpec,
            u <- ctxunions ctx,
            m <- NE.toList (unmembers u)
        ]
      ),
      ( "FormalAmpersand.unionOrigin",
        "FormalAmpersand.Concept",
        "FormalAmpersand.Origin",
        [ (dirtyId' (ungen u), popatom)
          | ctx :: A_Context <- instanceList fSpec,
            u <- ctxunions ctx,
            Just popatom <- [originToPopAtom u]
        ]
      ),
      ( "FormalAmpersand.signals",
        "FormalAmpersand.Role",
        "FormalAmpersand.Rule",
        [ (dirtyId' (arRole rr), dirtyId' rul)
          | ctx <- maybeToList (originalContext fSpec),
            rr <- Set.toList (udefRoleRules ctx),
            arSignal rr,
            rul :: Rule <- instanceList fSpec,
            name rul == arRule rr
        ]
      ),
      ( "FormalAmpersand.maintainsInPattern",
        "FormalAmpersand.Role",
        "FormalAmpersand.Rule",
        [ (dirtyId' (arRole rr), dirtyId' rul)
          | pat :: Pattern <- instanceList fSpec,
            rr <- Set.toList (ptrrs pat),
            rul <- Set.toList (ptrls pat),
            name rul == arRule rr
        ]
      ),
      ( "FormalAmpersand.isService",
        "FormalAmpersand.Role",
        "FormalAmpersand.Role",
        [(dirtyId' rol, dirtyId' rol) | rol :: Role <- instanceList fSpec, rlIsService rol]
      ),
      ( "FormalAmpersand.isTransactional",
        "FormalAmpersand.Interface",
        "FormalAmpersand.Interface",
        [(dirtyId' ifc, dirtyId' ifc) | ifc :: Interface <- instanceList fSpec, ifcIsTransactional ifc]
      ),
      ( "FormalAmpersand.templateType",
        "FormalAmpersand.HTMLtemplateCall",
        "FormalAmpersand.TemplateName",
        [(dirtyId' (siHeader box), PopAlphaNumeric (text1ToText (btType (siHeader box)))) | box@Box {} <- instanceList fSpec]
      ),
      ( "FormalAmpersand.templateKeys",
        "FormalAmpersand.HTMLtemplateCall",
        "FormalAmpersand.TemplateKeys",
        [ (dirtyId' (siHeader box), PopAlphaNumeric (T.unwords (keyText <$> btKeys (siHeader box))))
          | box@Box {} <- instanceList fSpec,
            not (null (btKeys (siHeader box)))
        ]
      )
    ]
  where
    -- An attribute of a template as it is written in a script: a key, or a key with a value.
    keyText :: TemplateKeyValue -> Text
    keyText k = text1ToText (tkkey k) <> maybe "" (\v -> "=" <> tshow v) (tkval k)

originToPopAtom :: (Traced a) => a -> Maybe PopAtom
originToPopAtom x = case origin x of
  OriginUnknown -> Nothing
  OriginAtlas -> Nothing
  AtlasLoc {} -> standard
  Origin txt -> Just (PopAlphaNumeric txt)
  PropertyRule {} -> standard
  FileLoc {} -> standard
  XLSXLoc {} -> standard
  MeatGrinder -> Nothing
  where
    standard = Just . PopAlphaNumeric . tshow . origin $ x
