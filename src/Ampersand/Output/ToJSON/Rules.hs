{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Ampersand.Output.ToJSON.Rules (Rulez) where

import Ampersand.ADL1
import Ampersand.FSpec
import Ampersand.Output.ToJSON.JSONutils
import qualified RIO.NonEmpty as NE

data Rulez = Rulez
  { rulJSONinvariants :: ![JsonRule],
    rulJSONsignals :: ![JsonRule]
  }
  deriving (Generic, Show)

data JsonRule = JsonRule
  { rulJSONname :: !Text,
    rulJSONlabel :: !Text,
    rulJSONruleAdl :: !Text,
    rulJSONorigin :: !Text,
    rulJSONmeaning :: !Text,
    rulJSONmessage :: !Text,
    rulJSONsrcConceptName :: !Text,
    rulJSONtgtConceptName :: !Text,
    rulJSONconjunctIds :: ![Text],
    rulJSONpairView :: !(Maybe JsonPairView),
    -- | Present for a rule that an ENFORCE statement generates (issue #1762): the relation
    --   it maintains and whether its violations are pairs to add (@"insert"@) or to remove
    --   (@"delete"@). A runtime can then repair all violations with one set-based statement
    --   instead of one InsPair or DelPair per pair. The pair view stays, so a runtime that
    --   does not know this field keeps repairing pair by pair.
    rulJSONenforce :: !(Maybe JsonEnforce),
    -- | The violation type of a process rule in a script with actors, such as @VIOL_approved@.
    --   The term of such a rule says which violations a session sees, so a runtime shows the rule to every session.
    rulJSONviolationType :: !(Maybe Text)
  }
  deriving (Generic, Show)

data JsonEnforce = JsonEnforce
  { enfJSONrelation :: !Text,
    enfJSONoperation :: !Text
  }
  deriving (Generic, Show)

newtype JsonPairView = JsonPairView [JsonPairViewSegment]
  deriving (Generic, Show)

data JsonPairViewSegment = JsonPairViewSegment
  { pvsJSONseqNr :: !Int,
    pvsJSONsegType :: !Text,
    pvsJSONtext :: !(Maybe Text),
    pvsJSONsrcOrTgt :: !(Maybe Text),
    pvsJSONexpTgt :: !(Maybe Text),
    pvsJSONexpSQL :: !(Maybe Text),
    pvsJSONexpIsIdent :: !(Maybe Bool)
  }
  deriving (Generic, Show)

instance ToJSON Rulez where
  toJSON = amp2Jason

instance ToJSON JsonRule where
  toJSON = amp2Jason

instance ToJSON JsonEnforce where
  toJSON = amp2Jason

instance ToJSON JsonPairView where
  toJSON = amp2Jason

instance ToJSON JsonPairViewSegment where
  toJSON = amp2Jason

instance JSON FSpec Rulez where
  fromAmpersand env fSpec _ =
    Rulez
      { rulJSONinvariants = map (fromAmpersand env fSpec) . toList $ invariants fSpec,
        rulJSONsignals = map (fromAmpersand env fSpec) . toList $ signals fSpec
      }

instance JSON Rule JsonRule where
  fromAmpersand env fSpec rule =
    JsonRule
      { rulJSONname = fullName rule,
        rulJSONlabel = label rule,
        rulJSONruleAdl = showA . formalExpression $ rule,
        rulJSONorigin = tshow . origin $ rule,
        rulJSONmeaning = showMeaning,
        rulJSONmessage = showMessage,
        rulJSONsrcConceptName = text1ToText . idWithoutType' . source . formalExpression $ rule,
        rulJSONtgtConceptName = text1ToText . idWithoutType' . target . formalExpression $ rule,
        rulJSONconjunctIds = maybe [] (map (text1ToText . rc_id) . NE.toList) . lookup rule . allConjsPerRule $ fSpec,
        rulJSONpairView = fmap (fromAmpersand env fSpec) (rrviol rule),
        rulJSONenforce = case rrkind rule of
          Enforce op rel -> Just (fromAmpersand env fSpec (op, rel))
          _ -> Nothing,
        rulJSONviolationType =
          let vt = violationTypeName (name rule)
           in if isSignal fSpec rule && vt `elem` map name (toList (concs fSpec)) then Just (fullName vt) else Nothing
      }
    where
      showMeaning :: Text
      showMeaning = maybe mempty (markup2Markdown . ameaMrk) $ meaning (defOutputLang fSpec) rule
      showMessage :: Text
      showMessage = case filter (\x -> amLang x == defOutputLang fSpec) (rrmsg rule) of
        [] -> mempty
        -- the prototype shows the message as it is, so it is plain text
        h : _ -> markup2Plain h

instance JSON (EnforceOperation, Relation) JsonEnforce where
  fromAmpersand _ _ (op, rel) =
    JsonEnforce
      { enfJSONrelation = fullName rel <> (tshow . sign) rel,
        enfJSONoperation = case op of
          EnforceInsert -> "insert"
          EnforceDelete -> "delete"
      }

instance JSON (PairView Expression) JsonPairView where
  fromAmpersand env fSpec pv =
    JsonPairView
      . zipWith (curry (fromAmpersand env fSpec)) [0 ..]
      . NE.toList
      . ppv_segs
      $ pv

instance JSON (Int, PairViewSegment Expression) JsonPairViewSegment where
  fromAmpersand _ fSpec (nr, pvs) =
    JsonPairViewSegment
      { pvsJSONseqNr = nr,
        pvsJSONsegType = case pvs of
          PairViewText {} -> "Text"
          PairViewExp {} -> "Exp",
        pvsJSONtext = case pvs of
          PairViewText _ str -> Just str
          PairViewExp {} -> Nothing,
        pvsJSONsrcOrTgt = case pvs of
          PairViewText {} -> Nothing
          PairViewExp _ srcOrTgt _ -> Just . tshow $ srcOrTgt,
        pvsJSONexpTgt = case pvs of
          PairViewText {} -> Nothing
          PairViewExp _ _ e -> Just . tshow . target $ e,
        pvsJSONexpSQL = case pvs of
          PairViewText {} -> Nothing
          -- SRC I and TGT I need no query: the prototype puts the violating atom
          -- in the message itself (expIsIdent). A query for I[C] would read the
          -- table of C, which a concept of integers or dates does not have (issue #1727).
          PairViewExp _ _ e
            | isIdent e -> Nothing
            | otherwise -> Just . sqlQuery fSpec $ e,
        pvsJSONexpIsIdent = case pvs of
          PairViewText {} -> Nothing
          PairViewExp _ _ e -> Just . isIdent $ e -- show $ e
      }
