-- | The twin of a script: the typechecked context that the Atlas of RAP edits through its population.
--
-- A twin holds its context in the form that the compiler writes back from the A-structure
-- ('aCtx2pCtx'), in which every relation in a term has its full signature,
-- and the meta-population that the meatgrinder makes of it, which is what the Atlas shows.
-- Its key is a hash of that context, so equal contexts have equal keys,
-- and asking the same edit twice gives the same answer:
-- a dry run of the framework and the commit that follows it find the same twin.
--
-- An edit names an element by its atom in the meta-population, as the Atlas knows it.
-- A list of edits is applied as one transaction: the result is typechecked once, at the end,
-- and a result that does not typecheck is not a twin, only diagnostics.
module Ampersand.Twin.Twin
  ( Twin (..),
    Edit (..),
    compileTwin,
    applyEdits,
    Delta (..),
    delta,
  )
where

import Ampersand.ADL1.P2A_Converters (pCtx2aCtx)
import Ampersand.Basics
import Ampersand.Core.A2P_Converters (aCtx2pCtx)
import Ampersand.Core.ParseTree
import Ampersand.Core.ShowPStruct (showP)
import Ampersand.FSpec.ToFSpec.ADL2FSpec (makeFSpec)
import Ampersand.FSpec.Transformers (transformersFormalAmpersand)
import Ampersand.Input.ADL1.CtxError (Guarded (..), mkGenericParserError)
import Ampersand.Input.FromMetaPopulation (MetaPopulation, RelKey, metaPopulation)
import Ampersand.Misc.HasClasses (HasFSpecGenOpts)
import Ampersand.Twin.Context (renameRelationIn)
import Ampersand.Types.Config (HasRunner)
import qualified RIO.Map as Map
import qualified RIO.Set as Set

data Twin = Twin
  { -- | A hash of the context, as text.
    twinKey :: !Text,
    -- | The context, with every relation in a term written with its signature.
    twinContext :: !P_Context,
    -- | The meta-population of the context: what the Atlas holds.
    twinPopulation :: !MetaPopulation
  }

-- | An edit of the Atlas, on an element named by its atom in the meta-population.
data Edit
  = -- | Rename a relation in its declaration, and with it every use of it.
    RenameRelation
    { editRelation :: !Text,
      editName :: !Text
    }

-- | Typecheck a context and make it a twin.
compileTwin :: (HasFSpecGenOpts env, HasRunner env) => env -> P_Context -> Guarded Twin
compileTwin env pCtx = do
  aCtx <- pCtx2aCtx env pCtx
  let explicit = aCtx2pCtx aCtx
  pure
    Twin
      { twinKey = tshow (abs (hash (showP explicit))),
        twinContext = explicit,
        twinPopulation = metaPopulation (transformersFormalAmpersand (makeFSpec env aCtx))
      }

-- | Apply a list of edits in order, and typecheck the result once.
--   Each edit looks up its element in the population of the twin it started from,
--   so the atoms of a list are atoms the Atlas showed before the transaction.
applyEdits :: (HasFSpecGenOpts env, HasRunner env) => env -> [Edit] -> Twin -> Guarded Twin
applyEdits env edits twin = foldM step (twinContext twin) edits >>= compileTwin env
  where
    mp = twinPopulation twin
    step ctx edit = case edit of
      RenameRelation rel newText -> do
        (oldNm, sgn) <- relationOf rel
        new <- toName RelationName newText
        let clash =
              [ r
                | (r, nm) <- pairsOf "name" "Relation" "RelationName",
                  r /= rel,
                  nm == newText,
                  signOf r == Just sgn
              ]
        if null clash
          then pure (renameRelationIn oldNm sgn new ctx)
          else mkGenericParserError OriginAtlas ("A relation " <> newText <> showP sgn <> " exists already, so renaming would merge two relations.")
    signOf r = case relationOf r of
      Checked (_, s) _ -> Just s
      Errors _ -> Nothing
    relationOf :: Text -> Guarded (Name, P_Sign)
    relationOf rel = case (one "name" "Relation" "RelationName" rel, one "source" "Relation" "Concept" rel, one "target" "Relation" "Concept" rel) of
      (Just nm, Just s, Just t) -> do
        n <- toName RelationName nm
        src <- concept s
        tgt <- concept t
        pure (n, P_Sign src tgt)
      _ -> mkGenericParserError OriginAtlas ("The Atlas has no relation " <> rel <> " with a name, a source and a target.")
    concept c = case one "name" "Concept" "ConceptName" c of
      Just nm -> PCpt <$> toName ConceptName nm
      Nothing -> mkGenericParserError OriginAtlas ("The Atlas has no concept " <> c <> " with a name.")
    pairsOf r s t = Map.findWithDefault [] (fa r, fa s, fa t) mp
    one r s t a = listToMaybe [y | (x, y) <- pairsOf r s t, x == a]
    fa x = "FormalAmpersand." <> x

toName :: NameType -> Text -> Guarded Name
toName typ txt = case try2Name typ txt of
  Left err -> mkGenericParserError OriginAtlas err
  Right (nm, _) -> pure nm

-- | The pairs that the Atlas must add and remove to go from one twin to the next, per relation of FormalAmpersand.
data Delta = Delta
  { added :: !(Map.Map RelKey [(Text, Text)]),
    removed :: !(Map.Map RelKey [(Text, Text)])
  }

delta :: MetaPopulation -> MetaPopulation -> Delta
delta old new =
  Delta
    { added = minus new old,
      removed = minus old new
    }
  where
    minus a b =
      Map.filter (not . null)
        $ Map.mapWithKey (\k ps -> Set.toList (Set.fromList ps `Set.difference` Set.fromList (Map.findWithDefault [] k b))) a
