-- | Where the text of an element of a script begins and ends (issue #1781).
--
-- The twin of a script keeps the text the user wrote, and an update from the Atlas replaces the text of one element in it,
-- leaving every other character as it was, comments included.
-- The parser records where an element begins, in its origin; this module finds where it ends,
-- by running the parser of the element's nonterminal from its beginning.
-- The end is the end of the last token the parser accepted,
-- so white space and comments after an element are not part of its text.
module Ampersand.Twin.Span
  ( Span (..),
    offsetOf,
    spanOf,
    meaningSpans,
    sliceOf,
    hasComment,
  )
where

import Ampersand.Basics
import Ampersand.Core.ParseTree (PMeaning, P_Relation (..))
import Ampersand.Input.ADL1.CtxError (Guarded (..), mkGenericParserError)
import Ampersand.Input.ADL1.FilePos (FilePos (..), Origin (OriginAtlas))
import Ampersand.Input.ADL1.Parser (pRelationDefWithMeanings)
import Ampersand.Input.ADL1.ParsingLib (AmpParser, parseAt)
import qualified RIO.Text as T

-- | The text of an element, as the offsets of its first character and of the first character after it.
data Span = Span
  { spanStart :: !Int,
    spanEnd :: !Int
  }
  deriving (Eq, Show)

-- | The offset in a text of a line and column, counted as the lexer counts them:
--   a tab advances to the next multiple of eight plus one, and every other character, a carriage return too, advances one column.
offsetOf :: Text -> (Int, Int) -> Int
offsetOf txt target = go 0 (1, 1) (T.unpack txt)
  where
    go :: Int -> (Int, Int) -> String -> Int
    go n pos _ | pos >= target = n
    go n _ [] = n
    go n pos (c : cs) = go (n + 1) (step pos c) cs
    step (ln, _) '\n' = (ln + 1, 1)
    step (ln, col) '\t' = (ln, col + 8 - ((col - 1) `mod` 8))
    step (ln, col) _ = (ln, col + 1)

-- | Run the parser of a nonterminal on a text from the line and column where an element begins,
--   and give the element with its span.
spanOf :: AmpParser a -> FilePath -> Text -> (Int, Int) -> Guarded (a, Span)
spanOf parser fileName txt start = do
  (a, mEnd) <- parseAt parser fileName txt start
  case mEnd of
    Just (FilePos _ ln col) -> pure (a, Span (offsetOf txt start) (offsetOf txt (ln, col)))
    Nothing -> mkGenericParserError OriginAtlas "The element has no text."

-- | The meanings of the relation declared at a line and column, each with the span of its text.
--   A meaning has no origin of its own, so the twin finds its text through the relation it belongs to.
meaningSpans :: FilePath -> Text -> (Int, Int) -> Guarded [(PMeaning, Span)]
meaningSpans fileName txt start = do
  (((rel, _), places), _) <- parseAt pRelationDefWithMeanings fileName txt start
  pure
    [ (m, Span (offsetOf txt (bl, bc)) (offsetOf txt (el, ec)))
      | (m, (FilePos _ bl bc, Just (FilePos _ el ec))) <- zip (dec_Mean rel) places
    ]

-- | The text of a span.
sliceOf :: Text -> Span -> Text
sliceOf txt (Span b e) = T.take (e - b) (T.drop b txt)

-- | Whether a text holds a comment, as the lexer reads one:
--   @--@ up to the end of the line, or @{- ... -}@, outside double-quoted strings and markup @{+ ... +}@.
hasComment :: Text -> Bool
hasComment = go . T.unpack
  where
    go :: String -> Bool
    go [] = False
    go ('-' : '-' : _) = True
    go ('{' : '-' : _) = True
    go ('{' : '+' : cs) = go (afterMarkup cs)
    go ('"' : cs) = go (afterString cs)
    go (_ : cs) = go cs
    afterMarkup ('+' : '}' : cs) = cs
    afterMarkup (_ : cs) = afterMarkup cs
    afterMarkup [] = []
    afterString ('\\' : _ : cs) = afterString cs
    afterString ('"' : cs) = cs
    afterString (_ : cs) = afterString cs
    afterString [] = []
