-- | Tests of the spans of elements ('spanOf'), by which the twin replaces the text of one element in a script (issue #1781).
--
-- The span of an element is right when its text, parsed on its own by the parser of its nonterminal,
-- gives the same element as the script did, and when the span ends at the last token of the element,
-- so a comment after it stays outside.
-- With @AMPERSAND_SPAN_CORPUS=list.txt@ the test measures this over a list of scripts instead,
-- and also counts the elements whose text holds a comment.
module Ampersand.Test.Twin.SpanTest
  ( twinSpanTest,
  )
where

import Ampersand.Basics
import Ampersand.Core.ParseTree
import Ampersand.Core.ShowPStruct (Pretty, showP)
import Ampersand.Input.ADL1.CtxError (Guarded (..))
import Ampersand.Input.ADL1.Parser (AmpParser, pMeaning, pPurpose, pRelationDef)
import Ampersand.Input.ADL1.ParsingLib (pEndOfFile, parseFrom, runParser)
import Ampersand.Input.Parsing (parseCtx)
import Ampersand.Twin.Span
import qualified RIO.List as L
import qualified RIO.Text as T
import System.Environment (lookupEnv)

twinSpanTest :: (HasLogFunc env) => RIO env Bool
twinSpanTest = do
  corpus <- liftIO (lookupEnv "AMPERSAND_SPAN_CORPUS")
  case corpus of
    Just listFile -> measure listFile
    Nothing -> do
      logInfo "Starting tests of the spans of elements."
      let failed = [check | (check, False) <- checks]
      mapM_ (\check -> logError $ "  failed: " <> display check) failed
      if null failed
        then logInfo $ "✅ Passed: " <> display (length checks) <> " checks of the spans of elements."
        else logError "❗❗❗ Failed: spans of elements."
      pure (null failed)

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
  [ ( "the span of a relation ends at its MEANING, so the comment after it stays outside",
      relationTexts realty == Right ["RELATION owns[Person*Realty]\n  MEANING \"A person owns a realty.\"", "RELATION rents[Person*Realty]"]
    ),
    ( "a line and column count a tab up to the next multiple of eight, as the lexer does",
      offsetOf "\tRELATION" (1, 9) == 1 && offsetOf "ab\tc" (1, 9) == 3
    ),
    ( "a span counts a carriage return as a character, so a script with CRLF keeps its other characters",
      relationTexts (T.concatMap (\c -> if c == '\n' then "\r\n" else T.singleton c) realty) == Right ["RELATION owns[Person*Realty]\r\n  MEANING \"A person owns a realty.\"", "RELATION rents[Person*Realty]"]
    ),
    ( "two relations on one line each get their own span",
      relationTexts "CONTEXT C\nRELATION r[A*B] RELATION s[A*B] [UNI]\nENDCONTEXT\n" == Right ["RELATION r[A*B]", "RELATION s[A*B] [UNI]"]
    ),
    ( "a relation after a tab gets the span of its own text",
      relationTexts "CONTEXT C\n\tRELATION r[A*B] -- after a tab\nENDCONTEXT\n" == Right ["RELATION r[A*B]"]
    ),
    ( "the span of a purpose holds its markup over several lines",
      purposeTexts "CONTEXT C\nRELATION r[A*B]\nPURPOSE RELATION r[A*B] {+ one\n  two +} -- after\nENDCONTEXT\n" == Right ["PURPOSE RELATION r[A*B] {+ one\n  two +}"]
    ),
    ( "a comment inside the text of an element is seen, and one inside a string is not",
      hasComment "RELATION r[A*B] -- c\n MEANING \"x\"" && not (hasComment "RELATION r[A*B] MEANING \"a -- b\"")
    ),
    ( "an element found by its span has the origin it has in the script",
      [(ln, col) | (r, _) <- relationsOf realty, FileLoc (FilePos _ ln col) _ <- [dec_pos r]] == [(3, 1), (6, 1)]
    ),
    ( "an escaped quote in a string counts as two characters, so the span after it is right",
      relationTexts "CONTEXT C\nRELATION r[A*B] MEANING \"say \\\"hi\\\" now\" RELATION s[A*B]\nENDCONTEXT\n"
        == Right ["RELATION r[A*B] MEANING \"say \\\"hi\\\" now\"", "RELATION s[A*B]"]
    ),
    ( "the span of a meaning is the text of the MEANING alone",
      [sliceOf realty s | Checked ms _ <- [meaningSpans "script.adl" realty (3, 1)], (_, s) <- ms] == ["MEANING \"A person owns a realty.\""]
    ),
    ( "a text parsed at a place in a file gets the origins of that place",
      case parseFrom pRelationDef "script.adl" "RELATION owns[Person*Realty] [UNI]" (3, 1) of
        Checked ((r, _), Just (FilePos _ 3 35)) _ -> case dec_pos r of
          FileLoc (FilePos "script.adl" 3 1) _ -> True
          _ -> False
        _ -> False
    ),
    ( "a text with tokens after its element is refused",
      case parseFrom pRelationDef "script.adl" "RELATION r[A*B] RELATION s[A*B]" (3, 1) of
        Errors _ -> True
        Checked _ _ -> False
    )
  ]
  where
    relationTexts = textsOf "script.adl" pRelationDef (map dec_pos . allRelations)
    relationsOf script = case parseCtx "script.adl" script of
      Checked (ctx, _) _ -> [(fst r, s) | (r, s) <- spansIn "script.adl" script pRelationDef (map dec_pos (allRelations ctx))]
      Errors _ -> []
    purposeTexts = textsOf "script.adl" pPurpose (map origin . allPurposes)
    textsOf fn parser places script = case parseCtx fn script of
      Checked (ctx, _) _ -> Right [sliceOf script s | (_, s) <- spansIn fn script parser (places ctx)]
      Errors errs -> Left (tshow errs)

-- | The relations and purposes of a context, those in its patterns too, in the order of the script.
allRelations :: P_Context -> [P_Relation]
allRelations ctx = ctx_ds ctx <> concatMap pt_dcs (ctx_pats ctx)

allPurposes :: P_Context -> [PPurpose]
allPurposes ctx = ctx_ps ctx <> concatMap pt_xps (ctx_pats ctx)

-- | The spans of the elements that begin at the given origins in the file, ordered by their place.
spansIn :: FilePath -> Text -> AmpParser a -> [Origin] -> [(a, Span)]
spansIn fn script parser origins =
  L.sortOn
    (spanStart . snd)
    [ found
      | FileLoc (FilePos f ln col) _ <- origins,
        f == fn,
        Checked found _ <- [spanOf parser fn script (ln, col)]
    ]

-- | One line per script: how many relations and purposes it has, how many of their spans fail to give back the element,
--   and how many hold a comment. A last line gives the totals.
measure :: (HasLogFunc env) => FilePath -> RIO env Bool
measure listFile = do
  files <- filter (not . T.null) . T.lines . fromRight "" <$> readFileUtf8 listFile
  counts <- mapM (one . T.unpack) files
  let total = foldl' (zipWith (+)) (replicate 9 0) counts
  logInfo . display . T.intercalate "\t" $ "SPANS-TOTAL" : map tshow total
  pure True
  where
    one :: (HasLogFunc env) => FilePath -> RIO env [Int]
    one file = do
      result <- tryAny (readFileUtf8 file)
      case result of
        Left _ -> report file "unreadable" []
        Right (Left _) -> report file "unreadable" []
        Right (Right script) -> case parseCtx file script of
          Errors _ -> report file "unparsed" []
          Checked (ctx, _) _ -> do
            let rels = judge file script pRelationDef (map dec_pos (allRelations ctx)) (allRelations ctx) fst
                prps = judge file script pPurpose (map origin (allPurposes ctx)) (allPurposes ctx) id
                means = judgeMeanings file script [dec_pos r | r <- allRelations ctx]
            report file "ok" (rels <> prps <> means)
    report file status counts = do
      logInfo . display . T.intercalate "\t" $ "SPANS" : T.pack file : status : map tshow counts
      pure (if length counts == 9 then counts else replicate 9 0)
    -- How many elements, how many of them do not come back from the text of their span, and how many hold a comment.
    judge :: (Pretty b) => FilePath -> Text -> AmpParser a -> [Origin] -> [b] -> (a -> b) -> [Int]
    judge file script parser origins elems pick =
      let inFile = [e | (e, FileLoc (FilePos f _ _) _) <- zip elems origins, f == file]
          spans = spansIn file script parser origins
          back (a, s) = case runParser (parser <* pEndOfFile) file (sliceOf script s) of
            Checked a' _ -> showP (pick a') == showP (pick a)
            Errors _ -> False
       in [ length inFile,
            length inFile - length (filter back spans),
            length (filter (hasComment . sliceOf script . snd) spans)
          ]
    -- The same for the meanings of the relations declared in the file.
    judgeMeanings :: FilePath -> Text -> [Origin] -> [Int]
    judgeMeanings file script origins =
      let spans = concat [ms | FileLoc (FilePos f ln col) _ <- origins, f == file, Checked ms _ <- [meaningSpans file script (ln, col)]]
          back (m, s) = case runParser (pMeaning <* pEndOfFile) file (sliceOf script s) of
            Checked m' _ -> showP m' == showP m
            Errors _ -> False
       in [ length spans,
            length (filter (not . back) spans),
            length (filter (hasComment . sliceOf script . snd) spans)
          ]
