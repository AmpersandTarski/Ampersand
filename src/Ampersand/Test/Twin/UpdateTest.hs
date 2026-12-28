-- | Tests of the updates of a twin ("Ampersand.Twin.Update"), by which the Atlas changes one element of a script (issue #1781).
--
-- The property that matters: an update of the parsed script equals the parse of the script with the text of the element replaced,
-- up to the order of the populations ('canonical').
-- For a script @s@, an element @e@ that the nonterminal @N@ produced, and a text @t@ that @N@ parses:
--
-- > update (parse s) e t  =  parse (s with the text of e replaced by t)
--
-- The comparison is on 'show', which prints every origin, so an origin that does not move along fails the test.
module Ampersand.Test.Twin.UpdateTest
  ( twinUpdateTest,
  )
where

import Ampersand.Basics
import Ampersand.Core.ParseTree
import Ampersand.Core.ShowPStruct (showP)
import Ampersand.Input.ADL1.CtxError (Guarded (..))
import Ampersand.Input.ADL1.Parser (pRelationDef)
import Ampersand.Input.Parsing (parseCtx)
import Ampersand.Test.Parser.ArbitraryTree ()
import Ampersand.Twin.Shift (diffShifts, moveOrigin)
import Ampersand.Twin.Span (Span (..), offsetOf, spanOf)
import Ampersand.Twin.Update
import qualified Data.Text as DT
import qualified RIO.Text as T
import Test.QuickCheck

twinUpdateTest :: (HasLogFunc env) => RIO env Bool
twinUpdateTest = do
  logInfo "Starting tests of the updates of a twin."
  let failed = [check | (check, False) <- checks]
  mapM_ (\check -> logError $ "  failed: " <> display check) failed
  results <- forM properties $ \(nm, prop) -> do
    r <- liftIO $ quickCheckWithResult stdArgs {maxSuccess = 200, maxSize = 12, maxDiscardRatio = 20, chatty = False} prop
    unless (isSuccess r) $ logError . display $ "  failed: " <> nm <> "\n" <> T.pack (output r)
    pure (isSuccess r)
  let ok = null failed && and results
  if ok
    then logInfo $ "✅ Passed: " <> display (length checks) <> " checks and " <> display (length properties) <> " properties of the updates of a twin."
    else logError "❗❗❗ Failed: updates of a twin."
  pure ok

fileName :: FilePath
fileName = "script.adl"

-- | The script of issue #1781, comment "RAP replaces the text of the edited element".
realty :: Text
realty =
  T.unlines
    [ "CONTEXT Realty IN ENGLISH",
      "-- Commentaar van de gebruiker.",
      "RELATION owns[Person*Realty]",
      "  MEANING \"A person owns a realty.\"",
      "-- Nog een commentaar.",
      "RELATION rents[Person*Realty]",
      "ENDCONTEXT"
    ]

checks :: [(Text, Bool)]
checks =
  [ ( "an update of the properties of owns changes only the declaration of owns, and both comments stay",
      fmap fst (update realty (3, 1) "RELATION owns[Person*Realty] [UNI]\n  MEANING \"A person owns a realty.\"")
        == Right (replaceOnce "RELATION owns[Person*Realty]\n" "RELATION owns[Person*Realty] [UNI]\n" realty)
    ),
    ( "a rename of owns changes only the declaration of owns, and both comments stay",
      fmap fst (update realty (3, 1) "RELATION possesses[Person*Realty]\n  MEANING \"A person owns a realty.\"")
        == Right (replaceOnce "RELATION owns[" "RELATION possesses[" realty)
    ),
    ( "an update moves the origin of the element after it",
      case update realty (3, 1) "RELATION owns[Person*Realty]" of
        Right (_, ctx) -> [placeOf (dec_pos d) | d <- ctx_ds ctx] == [Just (3, 1), Just (5, 1)]
        Left _ -> False
    ),
    ( "a text that ends in a comment is refused, so it cannot comment out the rest of the line",
      isLeft (update realty (3, 1) "RELATION owns[Person*Realty] -- mine")
    ),
    ( "a text with two declarations is refused",
      isLeft (update realty (3, 1) "RELATION owns[Person*Realty] RELATION x[A*B]")
    ),
    ( "a new relation goes on a line of its own just before ENDCONTEXT",
      fmap fst (inserted realty Nothing RelationDef "RELATION leases[Person*Realty]")
        == Right (replaceOnce "ENDCONTEXT" "RELATION leases[Person*Realty]\nENDCONTEXT" realty)
    ),
    ( "a new relation in a pattern goes just before its ENDPATTERN",
      fmap fst (inserted "CONTEXT C\nPATTERN P\n  RELATION r[A*B]\nENDPATTERN\nRELATION s[A*B]\nENDCONTEXT\n" (Just "P") RelationDef "RELATION t[A*B]")
        == Right "CONTEXT C\nPATTERN P\n  RELATION r[A*B]\nRELATION t[A*B]\nENDPATTERN\nRELATION s[A*B]\nENDCONTEXT\n"
    )
  ]
  where
    update script start txt = case parseCtx fileName script of
      Checked (ctx, _) _ -> first shiftText <$> guarded (updateRelation fileName script ctx start txt)
      Errors e -> Left (tshow e)
    inserted script mPat nt txt = case parseCtx fileName script of
      Checked (ctx, _) _ -> first shiftText <$> guarded (insertElement fileName script ctx (either (const Nothing) (Just . fst) . try2Name PatternName =<< mPat) nt txt)
      Errors e -> Left (tshow e)

-- | A text with the first occurrence of one text replaced by another.
replaceOnce :: Text -> Text -> Text -> Text
replaceOnce old new txt = let (before, after) = DT.breakOn old txt in before <> new <> T.drop (T.length old) after

guarded :: Guarded a -> Either Text a
guarded g = case g of
  Checked a _ -> Right a
  Errors e -> Left (tshow e)

placeOf :: Origin -> Maybe (Int, Int)
placeOf o = case o of
  FileLoc (FilePos _ ln col) _ -> Just (ln, col)
  _ -> Nothing

-- | Every update equals the parse of the script it gives, compared with all origins.
properties :: [(Text, Property)]
properties =
  [ ("an update of a relation equals the parse of the new script", property prop_relation),
    ("an update of a purpose equals the parse of the new script", property prop_purpose),
    ("an update of a meaning equals the parse of the new script", property prop_meaning),
    ("a relation added at the end of the context equals the parse of the new script", property prop_insert),
    ("a replacement of the whole script moves a relation it did not touch to that relation, or loses it", property prop_replace),
    ("a relation typed just before another one never takes the place of that other one", property prop_insertBefore)
  ]

-- | A script that 'showP' writes from an arbitrary context, with its parse.
--   A relation at the end makes sure that something follows every element, so an origin that should move can be seen not to.
withScript :: P_Context -> (Text -> P_Context -> Property) -> Property
withScript ctx0 k =
  let (upToEnd, rest) = DT.breakOnEnd "ENDCONTEXT" (showP ctx0)
      script = DT.dropEnd (T.length "ENDCONTEXT") upToEnd <> "RELATION tailOfTheScript[Tail*Tail]\nENDCONTEXT" <> rest
   in case parseCtx fileName script of
        Checked (ctx, _) _ -> k script ctx
        Errors _ -> discard

-- | The update and the parse of the script it gives have the same 'show', up to the order of the populations.
sameAsParse :: Guarded (Shift, P_Context) -> Property
sameAsParse result = case first shiftText <$> result of
  Errors e -> counterexample ("the update was refused: " <> show e) False
  Checked (script', ctx') _ -> case parseCtx fileName script' of
    Errors e -> counterexample ("the new script does not parse: " <> show e <> "\n" <> T.unpack script') False
    Checked (parsed, _) _ ->
      counterexample (T.unpack script')
        $ show (canonical ctx')
        === show (canonical parsed)

-- | The relations of a context whose name no other relation has, so that no declaration merges with another.
singleRelations :: P_Context -> [P_Relation]
singleRelations ctx = [d | d <- ds, length [x | x <- ds, dec_nm x == dec_nm d] == 1, isJust (placeOf (dec_pos d))]
  where
    ds = ctx_ds ctx <> concatMap pt_dcs (ctx_pats ctx)

prop_relation :: P_Context -> P_Relation -> Int -> Property
prop_relation ctx0 newRel i = withScript ctx0 $ \script ctx -> case singleRelations ctx of
  [] -> discard
  rs ->
    let d = pick rs i
        txt = spread (T.strip (showP newRel {dec_nm = dec_nm d}))
     in case placeOf (dec_pos d) of
          Just start -> sameAsParse (updateRelation fileName script ctx start txt)
          Nothing -> discard

prop_purpose :: P_Context -> PPurpose -> Int -> Property
prop_purpose ctx0 newPrp i = withScript ctx0 $ \script ctx ->
  case [p | p <- ctx_ps ctx <> concatMap pt_xps (ctx_pats ctx), isJust (placeOf (origin p))] of
    [] -> discard
    ps ->
      let p = pick ps i
          txt = spread (T.strip (showP newPrp))
       in case placeOf (origin p) of
            Just start -> sameAsParse (updatePurpose fileName script ctx start txt)
            Nothing -> discard

prop_meaning :: P_Context -> PMeaning -> Int -> Property
prop_meaning ctx0 newMean i = withScript ctx0 $ \script ctx ->
  case [(d, n) | d <- singleRelations ctx, n <- [0 .. length (dec_Mean d) - 1]] of
    [] -> discard
    ms ->
      let (d, n) = pick ms i
          txt = spread (T.strip (showP newMean))
       in case placeOf (dec_pos d) of
            Just start -> sameAsParse (updateMeaning fileName script ctx start n txt)
            Nothing -> discard

prop_insert :: P_Context -> P_Relation -> Property
prop_insert ctx0 newRel = withScript ctx0 $ \script ctx ->
  let ds = ctx_ds ctx <> concatMap pt_dcs (ctx_pats ctx)
   in if any ((== dec_nm newRel) . dec_nm) ds
        then discard
        else sameAsParse (insertElement fileName script ctx Nothing RelationDef (T.strip (showP newRel)))

-- | A text with its first space replaced by a new line, so that an update changes the number of lines of the script.
spread :: Text -> Text
spread txt = let (before, after) = T.break (== ' ') txt in if T.null after then txt else before <> "\n  " <> T.drop 1 after

-- | The element of a non-empty list at a number, counted round.
pick :: [a] -> Int -> a
pick xs i = case drop (i `mod` length xs) xs of
  x : _ -> x
  [] -> fatal "pick on an empty list"

-- | A replacement of the whole script: a random stretch of it gives way to nothing, a new relation, or one letter.
--   Every relation outside that stretch is, after 'moveOrigin' through the shifts that compare the two scripts,
--   either lost or at the place of the same relation in the parse of the new script; never at the place of another one.
prop_replace :: P_Context -> P_Relation -> Int -> Int -> Int -> Property
prop_replace ctx0 newRel a b k = withScript ctx0 $ \script ctx ->
  let n = T.length script
      i = a `mod` (n + 1)
      j = i + b `mod` (n - i + 1)
      inserted = pick ["", T.strip (showP newRel) <> "\n", "x"] k
      new = T.take i script <> inserted <> T.drop j script
      shs = diffShifts fileName script new
   in case parseCtx fileName new of
        Errors _ -> discard
        Checked (ctx', _) _ ->
          let ds' = ctx_ds ctx' <> concatMap pt_dcs (ctx_pats ctx')
              untouched d = case placeOf (dec_pos d) of
                Just start | Checked (_, Span st en) _ <- spanOf pRelationDef fileName script start -> j < st || i > en
                _ -> False
              check d = case foldM (flip moveOrigin) (dec_pos d) shs of
                Nothing -> property True
                Just o' ->
                  let there = [x | x <- ds', placeOf (dec_pos x) == placeOf o']
                   in counterexample (T.unpack (fullName (dec_nm d)) <> " moved to " <> show (placeOf o') <> " in\n" <> T.unpack new)
                        $ all (\x -> dec_nm x == dec_nm d && dec_sign x == dec_sign d) there
                        && not (null there)
           in conjoin [check d | d <- singleRelations ctx, untouched d]

-- | A new relation typed at the start of an existing one, so that the new text begins with the same keyword as the text after it.
--   Every relation, the one after the new text included, is then lost or at the place of itself; a shift that kept the place
--   of the relation after the new text would give its atom to the new relation.
prop_insertBefore :: P_Context -> P_Relation -> Int -> Property
prop_insertBefore ctx0 newRel i = withScript ctx0 $ \script ctx -> case singleRelations ctx of
  [] -> discard
  rs
    | any ((== dec_nm newRel) . dec_nm) rs -> discard
    | otherwise ->
        let d = pick rs i
         in case placeOf (dec_pos d) of
              Nothing -> discard
              Just start ->
                let at = offsetOf script start
                    new = T.take at script <> T.strip (showP newRel) <> "\n" <> T.drop at script
                    shs = diffShifts fileName script new
                 in case parseCtx fileName new of
                      Errors _ -> discard
                      Checked (ctx', _) _ ->
                        let ds' = ctx_ds ctx' <> concatMap pt_dcs (ctx_pats ctx')
                            check x = case foldM (flip moveOrigin) (dec_pos x) shs of
                              Nothing -> property True
                              Just o' ->
                                counterexample (T.unpack (fullName (dec_nm x)) <> " moved to " <> show (placeOf o') <> " in\n" <> T.unpack new)
                                  $ all (\y -> dec_nm y == dec_nm x && dec_sign y == dec_sign x) [y | y <- ds', placeOf (dec_pos y) == placeOf o']
                         in conjoin (check <$> rs)
