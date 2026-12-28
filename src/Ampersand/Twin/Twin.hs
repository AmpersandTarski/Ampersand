{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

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
-- The twin also keeps the script as the user wrote it.
-- An update of the Atlas gives the text of one nonterminal, and the twin replaces the text of that element in the script,
-- leaving every other character as it was, comments included ("Ampersand.Twin.Update").
-- The places of the elements after it move, and the twin keeps those moves until its context typechecks again,
-- because the Atlas names its elements by the origins of the last population that typechecked.
--
-- The key of a twin is a hash of its script, and of the script it was last typechecked in when it does not typecheck,
-- so equal twins have equal keys, and asking the same edit twice gives the same answer:
-- a dry run of the framework and the commit that follows it find the same twin.
module Ampersand.Twin.Twin
  ( Twin (..),
    Edit (..),
    Nonterminal (..),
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
import Ampersand.Input.ADL1.Lexer (lexer)
import Ampersand.Input.ADL1.LexerToken (Token (..), lexemeText)
import Ampersand.Input.FromMetaPopulation (MetaPopulation, RelKey, metaPopulation)
import Ampersand.Misc.HasClasses (HasFSpecGenOpts)
import Ampersand.Twin.Bindings (Bindings, bindings)
import Ampersand.Twin.Context
import Ampersand.Twin.Shift (mkShift, moveOrigin, shiftOrigin, shiftOrigins)
import Ampersand.Twin.Span (Span (..), offsetOf)
import Ampersand.Twin.Update
import Ampersand.Types.Config (HasRunner)
import Data.Typeable (eqT, (:~:) (Refl))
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
    twinTypedKey :: !Text,
    -- | The script as the user wrote it, with every update of the Atlas in it.
    twinScript :: !Text,
    -- | The path of the script, as the origins of the context name it.
    twinFile :: !FilePath,
    -- | The moves of the places in the script since the last context that typechecked, oldest first:
    --   they bring an origin in the population to its place in the script.
    --   A replacement of the whole script adds the shifts that compare the two scripts, in which a place can be lost.
    twinShifts :: ![Shift],
    -- | The moves of the edits that made this twin from the one before it, oldest first.
    twinStepShifts :: ![Shift]
  }

-- | An edit of the Atlas, on an element named by its atom in the meta-population.
data Edit
  = -- | Rename a relation in its declaration, and with it every use of it.
    --   Only the names change in the script, so comments and layout stay.
    RenameRelation
      { editRelation :: !Text,
        editName :: !Text
      }
  | -- | Replace an element by the text of its nonterminal.
    Update
      { editElement :: !Text,
        editNonterminal :: !Nonterminal,
        editText :: !Text
      }
  | -- | Add an element, given as the text of its nonterminal, at the end of the context or of the pattern with this atom.
    Insert
      { editNonterminal :: !Nonterminal,
        editText :: !Text,
        editPattern :: !(Maybe Text)
      }

-- | Typecheck a context and make it a twin of a script.
--   The twin it came from, if any, gives the population and the bindings when the context does not typecheck.
--   The step shifts are the moves of the edits since that twin, oldest first, which 'delta' uses to pair atoms;
--   the tracked shifts are the moves that bring an origin of the last population to its place in this script.
--   They are the same for edits; for a replacement of the whole script there are no step shifts,
--   and the tracked shifts compare the two scripts ('diffShifts').
compileTwin :: (HasFSpecGenOpts env, HasRunner env) => env -> Maybe Twin -> FilePath -> Text -> [Shift] -> [Shift] -> P_Context -> Twin
compileTwin env previous file0 script steps tracked pCtx = case pCtx2aCtx env pCtx of
  Checked aCtx _ ->
    let key = tshow (abs (hash script))
     in Twin
          { twinKey = key,
            twinContext = pCtx,
            twinTyped = True,
            twinDiagnostics = [],
            twinPopulation = metaPopulation (transformersFormalAmpersand (makeFSpec env aCtx)),
            twinBindings = bindings pCtx aCtx,
            twinTypedKey = key,
            twinScript = script,
            twinFile = file,
            twinShifts = [],
            twinStepShifts = steps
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
            twinTypedKey = typedKey,
            twinScript = script,
            twinFile = file,
            twinShifts = maybe [] twinShifts previous <> tracked,
            twinStepShifts = steps
          }
  where
    -- The path of the script as the origins of the context name it, which may differ from the path it was written to,
    -- such as @/private/var@ for @/var@ on macOS, so that the origins of an update are those of the rest of the context.
    file = case ctx_pos pCtx of
      FileLoc (FilePos f _ _) _ : _ -> f
      _ -> file0

-- | Apply a list of edits in order, and typecheck the result once.
--   Each edit looks up its element in the population of the twin it started from,
--   so the atoms of a list are atoms the Atlas showed before the transaction.
--   Only an edit that cannot be applied makes the list fail; a type error does not.
applyEdits :: (HasFSpecGenOpts env, HasRunner env) => env -> [Edit] -> Twin -> Guarded Twin
applyEdits env edits twin = do
  (ctx', script', shifts) <- foldM step (twinContext twin, twinScript twin, []) edits
  pure (compileTwin env (Just twin) file script' shifts shifts ctx')
  where
    mp = twinPopulation twin
    file = twinFile twin
    step (ctx, script, shifts) edit = case edit of
      RenameRelation rel newText -> do
        d <- declarationOf ctx shifts rel
        new <- toName RelationName newText
        -- A name that another relation has already would let a place without a signature
        -- stand for another declaration than before, so the new name must be fresh.
        if new == dec_nm d
          then pure (ctx, script, shifts)
          else do
            when (any ((== new) . dec_nm) (declarations ctx))
              $ mkGenericParserError OriginAtlas ("A relation called " <> fullName new <> " exists already, so renaming could make a place stand for another relation than before.")
            renamed' <- renameRelationIn (Binder (twinBindings twin) (declarations ctx)) d new ctx
            (script', ctx', more) <- renameInScript file script ctx renamed' d newText
            pure (ctx', script', shifts <> more)
      Update element nt txt -> do
        (sh, ctx') <- case nt of
          RelationDef -> do
            d <- declarationOf ctx shifts element
            start <- placeOf (origin d)
            updateRelation file script ctx start txt
          Purpose -> do
            start <- placeIn shifts =<< originOf "Purpose" element
            updatePurpose file script ctx start txt
          Meaning -> do
            (rel, n) <- case [(r, length [m' | (r', m') <- before, r' == r]) | (before, (r, m) : _) <- splits (pairsOf "decMean" "Relation" "Meaning"), m == element] of
              found : _ -> pure found
              [] -> mkGenericParserError OriginAtlas ("The Atlas has no meaning " <> element <> " of a relation.")
            d <- declarationOf ctx shifts rel
            start <- placeOf (origin d)
            updateMeaning file script ctx start n txt
        pure (ctx', shiftText sh, shifts <> [sh])
      Insert nt txt mPat -> do
        patName <- case mPat of
          Nothing -> pure Nothing
          Just pat -> do
            o <- originOf "Pattern" pat
            o' <- moved shifts o
            case [pt_nm p | p <- ctx_pats ctx, sameOrigin (tshow (origin p)) (tshow o')] of
              nm : _ -> pure (Just nm)
              [] -> mkGenericParserError OriginAtlas ("The pattern " <> pat <> " of the Atlas is not in the script.")
        (sh, ctx') <- insertElement file script ctx patName nt txt
        pure (ctx', shiftText sh, shifts <> [sh])
    -- The declaration of the relation with this atom, found through its origin, moved to its place in the script.
    declarationOf :: P_Context -> [Shift] -> Text -> Guarded P_Relation
    declarationOf ctx shifts rel = do
      o <- moved shifts =<< originOf "Relation" rel
      case [d | d <- declarations ctx, sameOrigin (tshow (origin d)) (tshow o)] of
        d : _ -> pure d
        [] -> mkGenericParserError OriginAtlas ("The relation " <> rel <> " of the Atlas has no declaration in the script.")
    -- The origin of an element of the Atlas, as the population that typechecked last gives it.
    originOf :: Text -> Text -> Guarded Origin
    originOf kind atom = case [o | (a, o) <- pairsOf "origin" kind "Origin", a == atom] of
      o : _ -> pure (readOrigin o)
      [] -> mkGenericParserError OriginAtlas ("The Atlas has no " <> kind <> " " <> atom <> " with an origin.")
    -- An origin of the population, moved by the shifts since that population and by those of this list of edits.
    --   A place in text that the user replaced is lost until the next typecheck gives the element a new place.
    moved :: [Shift] -> Origin -> Guarded Origin
    moved shifts o = case foldM (flip moveOrigin) o (twinShifts twin <> shifts) of
      Just o' -> pure o'
      Nothing -> mkGenericParserError OriginAtlas "The element of the Atlas was in text of the script that was replaced, so its place is not known until the script typechecks again."
    placeIn shifts o = placeOf =<< moved shifts o
    placeOf o = case o of
      FileLoc (FilePos _ ln col) _ -> pure (ln, col)
      _ -> mkGenericParserError OriginAtlas "The element has no place in the script."
    splits xs = [L.splitAt i xs | i <- [0 .. length xs - 1]]
    pairsOf r s t = Map.findWithDefault [] (fa r, fa s, fa t) mp
    fa x = "FormalAmpersand." <> x

-- | Write a rename in the script: the name changes at every place where the renamed context has another name than before,
--   and in the declaration, so comments and layout stay.
--   The names are replaced from the last to the first, so the places before a name keep their place,
--   and every replacement moves the origins after it.
renameInScript :: FilePath -> Text -> P_Context -> P_Context -> P_Relation -> Text -> Guarded (Text, P_Context, [Shift])
renameInScript file script old new d newText = do
  tokens <- case lexer file (T.unpack script) of
    Right (ts, _) -> pure ts
    Left _ -> mkGenericParserError OriginAtlas "The script of the twin cannot be read."
  let oldName = fullName (dec_nm d)
      atPlace (ln, col) = [t | t <- tokens, let FilePos _ l c = tokPos t, (l, c) == (ln, col)]
      declPlace = place (origin d)
      -- The name of the declaration is the token after RELATION.
      declName = case dropWhile (\t -> Just (posOf t) /= declPlace) tokens of
        _ : t : _ -> [t]
        _ -> []
      posOf t = let FilePos _ l c = tokPos t in (l, c)
      uses = L.nub [pl | o <- renamedPlaces old new, Just pl <- [place o], Just pl /= declPlace]
  useTokens <- forM uses $ \pl -> case atPlace pl of
    t : _ | lexemeText (tokLex t) == oldName -> pure t
    _ -> mkGenericParserError OriginAtlas ("The name " <> oldName <> " is not written at a place where the relation is used, so the rename cannot keep the script.")
  nameToken <- case declName of
    [t] | lexemeText (tokLex t) == oldName -> pure t
    _ -> mkGenericParserError OriginAtlas ("The declaration of " <> oldName <> " does not start with its name.")
  let spans = L.sortOn (Down . spanStart) [Span (offsetOf script (posOf t)) (offsetOf script (endOf t)) | t <- nameToken : useTokens]
      endOf t = let FilePos _ l c = tokEnd t in (l, c)
      go (txt, ctx, shs) s = let sh = mkShift file txt s newText in (shiftText sh, shiftOrigins sh ctx, shs <> [sh])
      (script', ctx', shifts) = foldl' go (script, new, []) spans
  pure (script', ctx', shifts)
  where
    place o = case o of
      FileLoc (FilePos _ l c) _ -> Just (l, c)
      _ -> Nothing

-- | The origins of the names that differ between a context and the same context with a relation renamed.
renamedPlaces :: P_Context -> P_Context -> [Origin]
renamedPlaces old new = [origin a | (a, b) <- zip (namedRels old) (namedRels new), p_nrnm a /= p_nrnm b]

-- | Every reference to a relation by name in a structure, in the order of a traversal.
namedRels :: forall a. (Data a) => a -> [P_NamedRel]
namedRels x = case eqT @a @P_NamedRel of
  Just Refl -> [x]
  Nothing -> case eqT @a @Text of
    Just Refl -> []
    Nothing -> concat (gmapQ namedRels x)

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

-- | The delta from the population of one twin to that of the next, given the shifts of the places in the script between them.
delta :: [Shift] -> MetaPopulation -> MetaPopulation -> Delta
delta shifts old new =
  Delta
    { added = minus new old,
      removed = minus old new,
      renamed = replacements shifts old new
    }
  where
    minus a b =
      Map.filter (not . null)
        $ Map.mapWithKey (\k ps -> Set.toList (Set.fromList ps `Set.difference` Set.fromList (Map.findWithDefault [] k b))) a

-- | The atoms of one population that an atom of another replaces: the old atom is gone, the new one is new,
--   and they are the only such atoms of their kind at one place in the script,
--   where the place of an old atom is moved by the shifts of the edits between the two populations.
--   So an element after an update keeps its atom in the Atlas, although its origin moved.
replacements :: [Shift] -> MetaPopulation -> MetaPopulation -> [(Text, Text)]
replacements shifts old new =
  [ (o, n)
    | k <- Map.keys (Map.filterWithKey (\key _ -> isOrigin key) new),
      let olds = Map.findWithDefault [] k old
          news = Map.findWithDefault [] k new
          oldAtoms = Set.fromList (fst <$> olds)
          newAtoms = Set.fromList (fst <$> news)
          gone = [(a, place (move p)) | (a, p) <- olds, a `Set.notMember` newAtoms]
          came = [(a, place p) | (a, p) <- news, a `Set.notMember` oldAtoms],
      (o, po) <- gone,
      length [a | (a, p) <- gone, p == po] == 1,
      [n] <- [[a | (a, pn) <- came, pn == po]]
  ]
  where
    isOrigin (rel, _, tgt) = rel `elem` ["FormalAmpersand.origin", "FormalAmpersand.ifcPos"] && tgt == "FormalAmpersand.Origin"
    -- A place compares as 'sameOrigin' compares it, after the last separator of directories.
    place = T.takeWhileEnd (\c -> c /= '/' && c /= '\\')
    move p = tshow (foldl' (flip shiftOrigin) (readOrigin p) shifts)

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
  Just (o, nm) -> case [a | ((r, _, _), ps) <- Map.toList (twinPopulation twin), r == "FormalAmpersand.origin", (a, t) <- ps, Just m <- [moved t], sameOrigin m (tshow o)] of
    a : _ -> Located msg (Just a) Nothing
    [] -> Located msg Nothing (Just nm)
  Nothing -> Located msg Nothing Nothing
  where
    msg = tshow err
    ctx = twinContext twin
    -- An origin of the population is at the place the edits since then moved it to.
    moved t = tshow <$> foldM (flip moveOrigin) (readOrigin t) (twinShifts twin)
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
