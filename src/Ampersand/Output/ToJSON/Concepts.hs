{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Ampersand.Output.ToJSON.Concepts (Concepts, Segment) where

import Ampersand.ADL1
import qualified Ampersand.Basics.Name as Name
import Ampersand.Core.AbstractSyntaxTree (largerConcepts, smallerConcepts)
import Ampersand.Core.ParseTree (foreignContexts, labelsOnOwnDatabase, statedClassifications)
import Ampersand.FSpec
import Ampersand.FSpec.Transformers (identityRuleOf, productTypesOf)
import Ampersand.Output.ToJSON.JSONutils
import qualified RIO.List as L
import qualified RIO.Set as Set

newtype Concepts = Concepts [Concept] deriving (Generic, Show)

data Concept = Concept
  { cptJSONname :: Text,
    cptJSONlabel :: Text,
    cptJSONtype :: Text,
    cptJSONgeneralizations :: [Text],
    -- | The generalizations in whose table the application of this database stores every atom of
    --   this concept: those that a classification stated by a context on this database reaches (issue #1776).
    --   In a script that is no system of contexts these are all generalizations.
    cptJSONrestoredGeneralizations :: [Text],
    cptJSONspecializations :: [Text],
    cptJSONdirectGens :: [Text],
    cptJSONdirectSpecs :: [Text],
    cptJSONaffectedConjuncts :: [Text],
    cptJSONinterfaces :: [Text],
    cptJSONdefaultViewName :: Maybe Text,
    -- | Nothing for a concept that has no concept table of its own: ONE, a
    --   MULTITABLE union concept, and a concept of a typology of values that
    --   stores no relation and that no generated query enumerates (issue #1672).
    cptJSONconceptTable :: Maybe TableCols,
    -- | Every table that holds a row for an atom of this concept, with the
    --   columns of that row that name the atom (issue #1716). In a typology
    --   with a MULTITABLE concept an atom has a row in the table of its own
    --   concept and in the table of each generalisation that is stored apart;
    --   a runtime that adds or deletes an atom must touch every one of these.
    --   For an unmarked typology this is the one table of `conceptTable`.
    cptJSONconceptTables :: [TableCols],
    -- | For a concept without a table of its own that is the union of its
    --   members (`CLASSIFY C IS A \/ B` with `REPRESENT C TYPE MULTITABLE`,
    --   issue #1716): the query that lists its atoms, one column `atomId`,
    --   as the union of the tables of its members. Nothing otherwise.
    cptJSONallAtomsQuery :: Maybe Text,
    cptJSONlargestConcept :: Text,
    -- | For a product type, `CONCEPT T (a : A, b : B)`: its components in the order of the declaration.
    --   Nothing for any other concept; an empty list for a product type without components, which has one atom at most.
    --   Each component is a relation in relations.json, which tells in which table and column it is stored.
    --   The components identify an atom, so a runtime keeps a unique index over their columns
    --   and makes an atom together with all of its components.
    cptJSONcomponents :: Maybe [Component],
    -- | For a product type: the name in rules.json of the rule that two atoms with the same components break.
    --   The unique index over the components guards the same rule in the database,
    --   so a runtime that the database refuses a row reports a violation of this rule. Nothing for any other concept.
    cptJSONidentityRule :: Maybe Text
  }
  deriving (Generic, Show)

data Component = Component
  { cmpJSONname :: Text,
    -- | The signature of the relation, as in the field `signature` of relations.json.
    cmpJSONrelation :: Text,
    cmpJSONtarget :: Text
  }
  deriving (Generic, Show)

data TableCols = TableCols
  { tclJSONname :: Text,
    tclJSONcols :: [Text]
  }
  deriving (Generic, Show)

data View = View
  { vwJSONlabel :: Text,
    vwJSONisDefault :: Bool,
    vwJSONhtmlTemplate :: Maybe FilePath,
    vwJSONsegments :: [Segment]
  }
  deriving (Generic, Show)

data Segment = Segment
  { segJSONseqNr :: Integer,
    segJSONlabel :: Maybe Text,
    segJSONsegType :: Text,
    segJSONexpADL :: Maybe Text,
    segJSONexpSQL :: Maybe Text,
    segJSONtext :: Maybe Text
  }
  deriving (Generic, Show)

instance ToJSON Concept where
  toJSON = amp2Jason

instance ToJSON Component where
  toJSON = genericToJSON ampersandDefault

instance ToJSON Concepts where
  toJSON = amp2Jason

instance ToJSON View where
  toJSON = amp2Jason

instance ToJSON Segment where
  toJSON = amp2Jason

-- TableCols is reached as `Maybe TableCols`, so it needs a ToJSON of its own
-- rather than one borrowed from a JSON instance.
instance ToJSON TableCols where
  toJSON = genericToJSON ampersandDefault

instance JSON FSpec Concepts where
  fromAmpersand env fSpec _ = (Concepts . map (fromAmpersand env fSpec) . filter isUsed . toList . concs) fSpec
    where
      isUsed :: A_Concept -> Bool
      isUsed ONE = True -- ONE is always there, even if not explicitly mentioned in the FSpec.
      isUsed cpt = cpt `Set.member` (concs (instanceList fSpec :: [Relation]) `Set.union` concs (instanceList fSpec :: [AClassify]))

instance JSON A_Concept Concept where
  fromAmpersand _env fSpec cpt =
    Concept
      { cptJSONname = fullName cpt,
        cptJSONlabel = case conceptLabel fSpec cpt of
          Nothing -> localNameOf cpt
          Just (Name.Label t) -> t,
        cptJSONtype = tshow . cptTType fSpec $ cpt,
        cptJSONgeneralizations = map (text1ToText . idWithoutType') . largerConcepts $ cpt,
        cptJSONrestoredGeneralizations = map (text1ToText . idWithoutType') . filter restored . largerConcepts $ cpt,
        cptJSONspecializations = map (text1ToText . idWithoutType') . smallerConcepts $ cpt,
        cptJSONdirectGens = map (text1ToText . idWithoutType') $ L.nub [g | (s, g) <- fsisa fSpec, s == cpt],
        cptJSONdirectSpecs = map (text1ToText . idWithoutType') $ L.nub [s | (s, g) <- fsisa fSpec, g == cpt],
        cptJSONaffectedConjuncts = maybe [] (map (text1ToText . rc_id)) . lookup cpt . allConjsPerConcept $ fSpec,
        cptJSONinterfaces = fmap fullName . filter hasAsSourceCpt . interfaceS $ fSpec,
        cptJSONdefaultViewName = fmap fullName . getDefaultViewForConcept fSpec $ cpt,
        -- The table of a generalisation is not the table of the concept: a runtime
        -- that took it for one would count every atom of the generalisation as an
        -- atom of this concept (issue #1727).
        cptJSONconceptTable = case (lookupCpt fSpec cpt, conceptTablesOf fSpec cpt) of
          (_ : _, own : _) -> Just own
          _ -> Nothing, -- this concept has no concept table of its own; see issue #1672
        cptJSONconceptTables = conceptTablesOf fSpec cpt,
        cptJSONallAtomsQuery = case unionMembersIn (conceptUnions fSpec) cpt of
          Nothing -> Nothing
          Just _ -> Just (allAtomsQueryOf fSpec cpt),
        cptJSONlargestConcept = text1ToText . idWithoutType' . largestConcept fSpec $ cpt,
        cptJSONcomponents = case mapMaybe acdcomps . filter ((== name cpt) . name) . conceptDefs $ fSpec of
          [] -> Nothing
          comps : _ ->
            Just
              [ Component
                  { cmpJSONname = fullName nm,
                    cmpJSONrelation = fullName nm <> tshow (Sign cpt tgt),
                    cmpJSONtarget = text1ToText (idWithoutType' tgt)
                  }
                | (_, nm, tgt) <- comps
              ],
        cptJSONidentityRule =
          listToMaybe
            [ fullName rul
              | (cd, comps) <- productTypesOf fSpec,
                acdcpt cd == cpt,
                ctx <- instanceList fSpec :: [A_Context],
                rul <- identityRuleOf ctx cd comps
            ]
      }
    where
      hasAsSourceCpt :: Interface -> Bool
      hasAsSourceCpt ifc = (source . objExpression . ifcObj) ifc `elem` cpts
      cpts = cpt : largerConcepts cpt
      -- A generalization on this database is restored here: a context on another database cannot state a
      -- classification into it, because it does not include this context. A generalization of a context on
      -- another database is restored here when a context on this database states a classification that reaches it.
      restored :: A_Concept -> Bool
      restored g = case statedClassifications ms of
        Nothing -> True
        Just pairs -> not (ownedElsewhere g) || fullName g `Set.member` reachable pairs (Set.singleton (fullName cpt))
      ms = metas fSpec
      ownedElsewhere :: A_Concept -> Bool
      ownedElsewhere c = case nameSpaceOf (name c) of
        h : _ -> namePartToText h `elem` filter (`notElem` labelsOnOwnDatabase ms) (map fst (foreignContexts ms))
        [] -> False
      -- The concepts that the stated classifications lead to from the given ones, in one or more steps.
      reachable :: [(Text, Text)] -> Set.Set Text -> Set.Set Text
      reachable pairs from =
        let next = Set.fromList [gen | (spc, gen) <- pairs, spc `Set.member` from] `Set.union` from
         in if next == from then from else reachable pairs next

-- | The query that lists the atoms of a concept without a table of its own
--   (issue #1716), in one column `atomId`, as the runtime's `getAllAtoms`
--   expects it.
allAtomsQueryOf :: FSpec -> A_Concept -> Text
allAtomsQueryOf fSpec cpt =
  "SELECT DISTINCT \"src\" AS \"atomId\" FROM (" <> sqlQuery fSpec (EDcI cpt) <> ") AS \"members\""

-- | The tables that hold a row for an atom of the concept, the concept's own
--   table first, each with the columns of that row that name the atom: the
--   column of the concept itself and of every generalisation that shares the
--   table. A generalisation without a table of its own contributes no column
--   (issue #1672); a generalisation stored apart in this context (issue #1716)
--   contributes a table of its own; a generalisation that another context owns
--   contributes nothing, because its table lives in the database of that
--   context.
conceptTablesOf :: FSpec -> A_Concept -> [TableCols]
conceptTablesOf fSpec cpt =
  [ TableCols
      { tclJSONname = tshow (sqlname t),
        tclJSONcols = [text1ToText . sqlColumNameToText1 . attSQLColName $ att | (t', att) <- cols, t' == t]
      }
    | t <- ownFirst (L.nub (map fst cols))
  ]
  where
    cols = concatMap (lookupCpt fSpec) $ cpt : filter (not . ownedElsewhere) (largerConcepts cpt)
    ownFirst ts = case lookupCpt fSpec cpt of
      (own, _) : _ -> own : filter (/= own) ts
      [] -> ts
    -- A concept of another context is stored elsewhere if that context lands on another database.
    -- On the same database its table is in this database, and it may be the table of this concept.
    foreignLabels = filter (`notElem` labelsOnOwnDatabase (metas fSpec)) (map fst (foreignContexts (metas fSpec)))
    ownedElsewhere :: A_Concept -> Bool
    ownedElsewhere c = case nameSpaceOf (name c) of
      h : _ -> namePartToText h `elem` foreignLabels
      [] -> False

instance JSON ViewDef View where
  fromAmpersand env fSpec vd =
    View
      { vwJSONlabel = fullName vd,
        vwJSONisDefault = vdIsDefault vd,
        vwJSONhtmlTemplate = fmap templateName . vdhtml $ vd,
        vwJSONsegments = fmap (fromAmpersand env fSpec) . vdats $ vd
      }
    where
      templateName (ViewHtmlTemplateFile fn) = fn

instance JSON ViewSegment Segment where
  fromAmpersand _ fSpec seg =
    Segment
      { segJSONseqNr = vsmSeqNr seg,
        segJSONlabel = text1ToText <$> vsmlabel seg,
        segJSONsegType = case vsmLoad seg of
          ViewExp {} -> "Exp"
          ViewText {} -> "Text",
        segJSONexpADL = case vsmLoad seg of
          ViewExp expr -> Just . showA $ expr
          _ -> Nothing,
        segJSONexpSQL = case vsmLoad seg of
          ViewExp expr -> Just $ sqlQuery fSpec expr
          _ -> Nothing,
        segJSONtext = case vsmLoad seg of
          ViewText str -> Just str
          _ -> Nothing
      }
