-- | An update of the twin of a script: the text of one nonterminal replaces the text of one element, or is added (issue #1781).
--
-- The twin keeps the user's script next to its P-structure.
-- An update parses its text with the parser of its nonterminal, at the place in the script where the element begins,
-- so the new element has the origins a parse of the whole script would give it.
-- It replaces the text of the element in the script, leaving every other character as it was,
-- replaces the element in the P-structure, and moves the origins of everything after it.
-- The result equals the parse of the new script, up to the order of the populations,
-- which the property in "Ampersand.Test.Twin.UpdateTest" checks and a Lean proof states for a model of the grammar.
module Ampersand.Twin.Update
  ( Nonterminal (..),
    updateRelation,
    updatePurpose,
    updateMeaning,
    insertElement,
    canonical,
  )
where

import Ampersand.Basics
import Ampersand.Core.ParseTree
import Ampersand.Input.ADL1.CtxError (Guarded (..), mkGenericParserError)
import Ampersand.Input.ADL1.Parser (AmpParser, pContext, pMeaning, pPurpose, pRelationDef)
import Ampersand.Input.ADL1.ParsingLib (parseFrom)
import Ampersand.Twin.Shift
import Ampersand.Twin.Span
import qualified RIO.List as L
import qualified RIO.Text as T

-- | The nonterminals whose text an update can give.
data Nonterminal = RelationDef | Meaning | Purpose
  deriving (Eq, Show)

-- | Replace the declaration of a relation that begins at a place in a script by the declaration in a text.
--   The populations written in the old declaration, as @= [...]@, go, and those of the new one come.
updateRelation :: FilePath -> Text -> P_Context -> (Int, Int) -> Text -> Guarded (Text, P_Context)
updateRelation fn script ctx start txt = do
  (sh, ((rel, pops), _)) <- replaceText pRelationDef fn script start txt
  let s = shiftSpan sh
      inOld = within fn script s
      replaceIn ds = [if inOld (dec_pos d) then rel else shiftOrigins sh d | d <- ds]
      popsOut ps = [shiftOrigins sh p | p <- ps, not (inOld (origin p))]
      inPattern = any (any (inOld . dec_pos) . pt_dcs) (ctx_pats ctx)
      ctx' =
        (shiftOrigins sh ctx {ctx_ds = [], ctx_pats = [], ctx_pops = []})
          { ctx_ds = replaceIn (ctx_ds ctx),
            ctx_pops = popsOut (ctx_pops ctx) <> (if inPattern then [] else pops),
            ctx_pats =
              [ if any (inOld . dec_pos) (pt_dcs p)
                  then p' {pt_dcs = replaceIn (pt_dcs p), pt_pop = popsOut (pt_pop p) <> pops}
                  else p'
                | p <- ctx_pats ctx,
                  let p' = shiftOrigins sh p
              ]
          }
  pure (shiftText sh, ctx')

-- | Replace a purpose that begins at a place in a script by the purpose in a text.
updatePurpose :: FilePath -> Text -> P_Context -> (Int, Int) -> Text -> Guarded (Text, P_Context)
updatePurpose fn script ctx start txt = do
  (sh, (prp, _)) <- replaceText pPurpose fn script start txt
  let inOld = within fn script (shiftSpan sh)
      ctx' =
        (shiftOrigins sh ctx)
          { ctx_ps = replaceIn' (ctx_ps ctx),
            ctx_pats = [p {pt_xps = replaceIn' (pt_xps p0)} | p0 <- ctx_pats ctx, let p = shiftOrigins sh p0]
          }
      -- The purpose is found by its place in the old script, before its origin moves.
      replaceIn' xs = [if inOld (origin x) then prp else shiftOrigins sh x | x <- xs]
  pure (shiftText sh, ctx')

-- | Replace the meaning with the given number (counted from 0) of the relation that begins at a place in a script
--   by the meaning in a text.
updateMeaning :: FilePath -> Text -> P_Context -> (Int, Int) -> Int -> Text -> Guarded (Text, P_Context)
updateMeaning fn script ctx start n txt = do
  spans <- meaningSpans fn script start
  case drop n spans of
    (_, s) : _ -> do
      let (ln, col) = positionIn script (spanStart s)
      (sh, (m, _)) <- replaceText pMeaning fn script (ln, col) txt
      let atDecl = within fn script (Span (offsetOf script start) (offsetOf script start + 1))
          change d
            | atDecl (dec_pos d) = (shiftOrigins sh d) {dec_Mean = [if i == n then m else x | (i, x) <- zip [0 ..] (dec_Mean d)]}
            | otherwise = shiftOrigins sh d
          ctx' =
            (shiftOrigins sh ctx)
              { ctx_ds = map change (ctx_ds ctx),
                ctx_pats = [(shiftOrigins sh p) {pt_dcs = map change (pt_dcs p)} | p <- ctx_pats ctx]
              }
      pure (shiftText sh, ctx')
    [] -> mkGenericParserError OriginAtlas ("The relation has no meaning number " <> tshow n <> ".")

-- | Add an element, given as the text of its nonterminal, at the end of the context, or at the end of the pattern with the given name.
--   It goes on a line of its own, just before @ENDCONTEXT@ or @ENDPATTERN@.
insertElement :: FilePath -> Text -> P_Context -> Maybe Name -> Nonterminal -> Text -> Guarded (Text, P_Context)
insertElement fn script ctx mPat nt txt = do
  endKeyword <- case mPat of
    Nothing -> do
      start <- placeOf (case ctx_pos ctx of o : _ -> o; [] -> OriginUnknown)
      (_, s) <- spanOf pContext fn script start
      pure (spanEnd s - T.length "ENDCONTEXT")
    Just nm -> case [p | p <- ctx_pats ctx, pt_nm p == nm] of
      p : _ -> offsetOf script <$> placeOf (pt_end p)
      [] -> mkGenericParserError OriginAtlas ("The context has no pattern " <> fullName nm <> ".")
  let lineStart = T.length (T.dropWhileEnd (/= '\n') (T.take endKeyword script))
      onOwnLine = T.all (`elem` [' ', '\t']) (T.take (endKeyword - lineStart) (T.drop lineStart script))
      (at, inserted) = if onOwnLine then (lineStart, txt <> "\n") else (endKeyword, "\n" <> txt <> "\n")
      sh = mkShift fn script (Span at at) inserted
      place = positionIn (shiftText sh) (if onOwnLine then at else at + 1)
      ctx0 = shiftOrigins sh ctx
      intoPattern f = [if Just (pt_nm p) == mPat then f p else p | p <- ctx_pats ctx0]
  unless (T.strip txt == txt && not (hasComment txt))
    $ mkGenericParserError OriginAtlas "The text of an update has no comments and no white space around it."
  ctx' <- case nt of
    RelationDef -> do
      ((rel, pops), _) <- parseFrom pRelationDef fn txt place
      pure $ case mPat of
        Nothing -> ctx0 {ctx_ds = ctx_ds ctx0 <> [rel], ctx_pops = ctx_pops ctx0 <> pops}
        Just _ -> ctx0 {ctx_pats = intoPattern (\p -> p {pt_dcs = pt_dcs p <> [rel], pt_pop = pt_pop p <> pops})}
    Purpose -> do
      (prp, _) <- parseFrom pPurpose fn txt place
      pure $ case mPat of
        Nothing -> ctx0 {ctx_ps = ctx_ps ctx0 <> [prp]}
        Just _ -> ctx0 {ctx_pats = intoPattern (\p -> p {pt_xps = pt_xps p <> [prp]})}
    Meaning -> mkGenericParserError OriginAtlas "A meaning belongs to a relation, so it is added by an update of that relation."
  pure (shiftText sh, ctx')
  where
    placeOf o = case o of
      FileLoc (FilePos _ ln col) _ -> pure (ln, col)
      _ -> mkGenericParserError OriginAtlas "The context has no place in the script."

-- | Parse the text of an update at the place where the old element begins, and replace the old text by it.
--   The text must be lexically closed: read in the new script at that place, the element ends where the text ends,
--   so a trailing comment or a token that merges with what follows cannot change the rest of the script.
replaceText :: AmpParser a -> FilePath -> Text -> (Int, Int) -> Text -> Guarded (Shift, (a, Maybe FilePos))
replaceText parser fn script start txt = do
  unless (T.strip txt == txt && not (hasComment txt))
    $ mkGenericParserError OriginAtlas "The text of an update has no comments and no white space around it."
  (_, s) <- spanOf parser fn script start
  new <- parseFrom parser fn txt start
  let sh = mkShift fn script s txt
  (_, s') <- spanOf parser fn (shiftText sh) start
  unless (s' == Span (spanStart s) (spanStart s + T.length txt))
    $ mkGenericParserError OriginAtlas "The text of the update does not end where its element ends in the script."
  pure (sh, new)

-- | Whether an origin lies in a span of the script of the file.
within :: FilePath -> Text -> Span -> Origin -> Bool
within fn script s o = case o of
  FileLoc (FilePos f ln col) _
    | baseOf f == baseOf fn ->
        let off = offsetOf script (ln, col) in spanStart s <= off && off < max (spanEnd s) (spanStart s + 1)
  _ -> False
  where
    baseOf = T.takeWhileEnd (\c -> c /= '/' && c /= '\\') . T.pack

-- | The line and column of an offset in a script.
positionIn :: Text -> Int -> (Int, Int)
positionIn txt off = T.foldl' step (1, 1) (T.take off txt)
  where
    step (ln, _) '\n' = (ln + 1, 1)
    step (ln, col) '\t' = (ln, col + 8 - ((col - 1) `mod` 8))
    step (ln, col) _ = (ln, col + 1)

-- | A context with its populations in the order of their origins.
--   A population is a set of pairs, so its place in the list has no meaning;
--   the parser lists the populations of @POPULATION@ statements before those written in relation declarations.
canonical :: P_Context -> P_Context
canonical ctx =
  ctx
    { ctx_pops = L.sortOn (show . origin) (ctx_pops ctx),
      ctx_pats = [p {pt_pop = L.sortOn (show . origin) (pt_pop p)} | p <- ctx_pats ctx]
    }
