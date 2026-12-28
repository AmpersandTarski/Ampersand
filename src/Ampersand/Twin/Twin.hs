-- | The twin of a script: the P-structure of the user's context, which the Atlas of RAP edits through its population.
--
-- A twin holds the context as the parser read it, so that the script it gives back is the script the user wrote,
-- with every edit of the Atlas replayed on it.
-- The typechecker judges the result after every list of edits, and its judgement comes back as diagnostics;
-- a context that does not typecheck is still a twin, because the Atlas keeps an edit with an error
-- and shows the error at the element (design choice OK-35 in RAP).
--
-- The atoms of the Atlas come from the meatgrinder, which needs a context that typechecks.
-- A twin therefore keeps the meta-population of its last context that typechecked,
-- and with it the bindings of that context: which declaration each relation without a signature stands for.
-- An edit names an element by its atom in that meta-population, as the Atlas knows it,
-- and finds the declaration through its origin, which no edit changes.
--
-- The key of a twin is a hash of its script, and of the script it was last typechecked in when it does not typecheck,
-- so equal twins have equal keys, and asking the same edit twice gives the same answer:
-- a dry run of the framework and the commit that follows it find the same twin.
module Ampersand.Twin.Twin
  ( Twin (..),
    Edit (..),
    compileTwin,
    applyEdits,
    Delta (..),
    delta,
    Located (..),
    locate,
  )
where

import Ampersand.ADL1.P2A_Converters (pCtx2aCtx)
import Ampersand.Basics
import Ampersand.Core.ParseTree
import Ampersand.Core.ShowPStruct (showP)
import Ampersand.FSpec.ToFSpec.ADL2FSpec (makeFSpec)
import Ampersand.FSpec.Transformers (transformersFormalAmpersand)
import Ampersand.Input.ADL1.CtxError (CtxError, Guarded (..), mkGenericParserError)
import Ampersand.Input.FromMetaPopulation (MetaPopulation, RelKey, metaPopulation)
import Ampersand.Misc.HasClasses (HasFSpecGenOpts)
import Ampersand.Twin.Bindings (Bindings, bindings)
import Ampersand.Twin.Context
import Ampersand.Types.Config (HasRunner)
import qualified RIO.List as L
import qualified RIO.Map as Map
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T

data Twin = Twin
  { -- | A hash of the script, as text.
    twinKey :: !Text,
    -- | The context, as the parser read it and the edits changed it.
    twinContext :: !P_Context,
    -- | Whether the context typechecks.
    twinTyped :: !Bool,
    -- | What the typechecker found, empty when the context typechecks.
    twinDiagnostics :: ![CtxError],
    -- | The meta-population of the last context of this twin that typechecked: what the Atlas holds.
    --   Empty when no context of this twin ever typechecked.
    twinPopulation :: !MetaPopulation,
    -- | The bindings of the last context that typechecked.
    twinBindings :: !Bindings,
    -- | The key of the last twin in this line that typechecked, empty when there was none.
    twinTypedKey :: !Text
  }

-- | An edit of the Atlas, on an element named by its atom in the meta-population.
data Edit
  = -- | Rename a relation in its declaration, and with it every use of it.
    RenameRelation
    { editRelation :: !Text,
      editName :: !Text
    }

-- | Typecheck a context and make it a twin.
--   The twin it came from, if any, gives the population and the bindings when the context does not typecheck.
compileTwin :: (HasFSpecGenOpts env, HasRunner env) => env -> Maybe Twin -> P_Context -> Twin
compileTwin env previous pCtx = case pCtx2aCtx env pCtx of
  Checked aCtx _ ->
    let key = tshow (abs (hash script))
     in Twin
          { twinKey = key,
            twinContext = pCtx,
            twinTyped = True,
            twinDiagnostics = [],
            twinPopulation = metaPopulation (transformersFormalAmpersand (makeFSpec env aCtx)),
            twinBindings = bindings pCtx aCtx,
            twinTypedKey = key
          }
  Errors errs ->
    let typedKey = maybe "" twinTypedKey previous
     in Twin
          { twinKey = tshow (abs (hash (script, typedKey))),
            twinContext = pCtx,
            twinTyped = False,
            twinDiagnostics = NE.toList errs,
            twinPopulation = maybe Map.empty twinPopulation previous,
            twinBindings = maybe Map.empty twinBindings previous,
            twinTypedKey = typedKey
          }
  where
    script = showP pCtx

-- | Apply a list of edits in order, and typecheck the result once.
--   Each edit looks up its element in the population of the twin it started from,
--   so the atoms of a list are atoms the Atlas showed before the transaction.
--   Only an edit that cannot be applied makes the list fail; a type error does not.
applyEdits :: (HasFSpecGenOpts env, HasRunner env) => env -> [Edit] -> Twin -> Guarded Twin
applyEdits env edits twin = compileTwin env (Just twin) <$> foldM step (twinContext twin) edits
  where
    mp = twinPopulation twin
    step ctx edit = case edit of
      RenameRelation rel newText -> do
        d <- declarationOf ctx rel
        new <- toName RelationName newText
        -- A name that another relation has already would let a place without a signature
        -- stand for another declaration than before, so the new name must be fresh.
        if new == dec_nm d
          then pure ctx
          else do
            when (any ((== new) . dec_nm) (declarations ctx))
              $ mkGenericParserError OriginAtlas ("A relation called " <> fullName new <> " exists already, so renaming could make a place stand for another relation than before.")
            renameRelationIn (Binder (twinBindings twin) (declarations ctx)) d new ctx
    -- The declaration of the relation with this atom, found through its origin.
    declarationOf :: P_Context -> Text -> Guarded P_Relation
    declarationOf ctx rel = case [o | (r, o) <- pairsOf "origin" "Relation" "Origin", r == rel] of
      o : _ -> case [d | d <- declarations ctx, sameOrigin (tshow (origin d)) o] of
        d : _ -> pure d
        [] -> mkGenericParserError OriginAtlas ("The relation " <> rel <> " of the Atlas has no declaration in the script.")
      [] -> mkGenericParserError OriginAtlas ("The Atlas has no relation " <> rel <> " with an origin.")
    pairsOf r s t = Map.findWithDefault [] (fa r, fa s, fa t) mp
    fa x = "FormalAmpersand." <> x

-- | Two origins as text name the same place when they agree after the last separator of directories, @/@ or, on Windows, @\\@.
--   The service writes every script in a scratch directory named after its content,
--   so the same place in two versions of a script has two directories in its origin.
--   Positions that shift with the text are the subject of the next step of issue #1781.
sameOrigin :: Text -> Text -> Bool
sameOrigin a b = inFile a == inFile b
  where
    inFile = T.takeWhileEnd (\c -> c /= '/' && c /= '\\')

toName :: NameType -> Text -> Guarded Name
toName typ txt = case try2Name typ txt of
  Left err -> mkGenericParserError OriginAtlas err
  Right (nm, _) -> pure nm

-- | The pairs that the Atlas must add and remove to go from one twin to the next, per relation of FormalAmpersand,
--   and the atoms that another atom replaces: an element that keeps its place in the script but gets another atom,
--   such as a relation that is renamed or a purpose with another text, so that the Atlas can follow it (issue #1781).
data Delta = Delta
  { added :: !(Map.Map RelKey [(Text, Text)]),
    removed :: !(Map.Map RelKey [(Text, Text)]),
    renamed :: ![(Text, Text)]
  }

delta :: MetaPopulation -> MetaPopulation -> Delta
delta old new =
  Delta
    { added = minus new old,
      removed = minus old new,
      renamed = replacements old new
    }
  where
    minus a b =
      Map.filter (not . null)
        $ Map.mapWithKey (\k ps -> Set.toList (Set.fromList ps `Set.difference` Set.fromList (Map.findWithDefault [] k b))) a

-- | The atoms of one population that an atom of another replaces: the old atom is gone, the new one is new,
--   and they are the only such atoms of their kind at one place in the script.
--   An element that moved and changed at once has no such place, so the Atlas sees it removed and added.
replacements :: MetaPopulation -> MetaPopulation -> [(Text, Text)]
replacements old new =
  [ (o, n)
    | k <- Map.keys (Map.filterWithKey (\key _ -> isOrigin key) new),
      let olds = Map.findWithDefault [] k old
          news = Map.findWithDefault [] k new
          oldAtoms = Set.fromList (fst <$> olds)
          newAtoms = Set.fromList (fst <$> news)
          gone = [(a, place p) | (a, p) <- olds, a `Set.notMember` newAtoms]
          came = [(a, place p) | (a, p) <- news, a `Set.notMember` oldAtoms],
      (o, po) <- gone,
      length [a | (a, p) <- gone, p == po] == 1,
      [n] <- [[a | (a, pn) <- came, pn == po]]
  ]
  where
    isOrigin (rel, _, tgt) = rel `elem` ["FormalAmpersand.origin", "FormalAmpersand.ifcPos"] && tgt == "FormalAmpersand.Origin"
    -- A place compares as 'sameOrigin' compares it, after the last separator of directories.
    place = T.takeWhileEnd (\c -> c /= '/' && c /= '\\')

-- | A diagnostic with the element of the context it concerns:
--   its atom in the population of the twin, or, for an element that has no atom there yet, its name.
data Located = Located
  { locMessage :: !Text,
    locAtom :: !(Maybe Text),
    locElement :: !(Maybe Text)
  }

-- | The element a diagnostic concerns is the statement with the origin of the diagnostic,
--   such as a relation that the Atlas added, which has no position in a file;
--   otherwise it is the statement in which its position lies: the last statement of the script that starts at or before that position.
locate :: Twin -> CtxError -> Located
locate twin err = case container of
  Just (o, nm) -> case [a | ((r, _, _), ps) <- Map.toList (twinPopulation twin), r == "FormalAmpersand.origin", (a, t) <- ps, sameOrigin t (tshow o)] of
    a : _ -> Located msg (Just a) Nothing
    [] -> Located msg Nothing (Just nm)
  Nothing -> Located msg Nothing Nothing
  where
    msg = tshow err
    ctx = twinContext twin
    pats = ctx_pats ctx
    container = case [s | s@(o, _) <- statements, o == origin err] of
      s : _ -> Just s
      [] -> containing
    containing = do
      (file, at) <- position (origin err)
      fmap snd . L.maximumByMaybe (comparing fst) $ [(p, s) | s@(o, _) <- statements, Just (f, p) <- [position o], f == file, p <= at]
    position o = case o of
      FileLoc (FilePos f l c) _ -> Just (f, (l, c))
      _ -> Nothing
    statements =
      [(origin d, fullName d <> showP (dec_sign d)) | d <- declarations ctx]
        <> [(origin r, fullName (rr_nm r)) | r <- ctx_rs ctx <> concatMap pt_rls pats]
        <> [(origin i, fullName (ix_name i)) | i <- ctx_ks ctx <> concatMap pt_ids pats]
        <> [(origin v, fullName (vd_nm v)) | v <- ctx_vs ctx <> concatMap pt_vds pats]
        <> [(origin i, fullName (ifc_Name i)) | i <- ctx_ifcs ctx]
        <> [(origin e, maybe "ENFORCE" fullName (penfNm e)) | e <- ctx_enfs ctx <> concatMap pt_enfs pats]
        <> [(origin p, "PURPOSE") | p <- ctx_ps ctx <> concatMap pt_xps pats]
        <> [(origin p, fullName (pt_nm p)) | p <- pats]
