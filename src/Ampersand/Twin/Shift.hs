{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | How the places in a script move when the twin replaces the text of one element (issue #1781).
--
-- The twin keeps the user's script, and an update replaces the text in one span of it.
-- Every place after that span moves: on the lines below it only the line number changes,
-- and on the line where the span ends the column changes too, by an amount that a tab after the span can make uneven.
-- A shift therefore maps a place to its offset in the old text, moves the offset, and maps it back to a line and column in the new text,
-- counting as the lexer counts.
module Ampersand.Twin.Shift
  ( Shift,
    mkShift,
    shiftText,
    shiftSpan,
    shiftPos,
    shiftOrigin,
    shiftOrigins,
  )
where

import Ampersand.Basics
import Ampersand.Input.ADL1.FilePos (FilePos (..), Origin (..))
import Ampersand.Twin.Span (Span (..), offsetOf)
import Data.Typeable (eqT, (:~:) (Refl))
import qualified RIO.Text as T

-- | The replacement of the text in one span of a script by another text.
data Shift = Shift
  { -- | The name of the file, after its last directory separator, whose places move.
    shiftFile :: !Text,
    -- | The script before the replacement.
    shiftOld :: !Text,
    -- | The span of the script that is replaced.
    shiftSpan :: !Span,
    -- | The script after the replacement.
    shiftNew :: !Text,
    -- | The line and column where the span ends in the old script.
    shiftEndOld :: !(Int, Int),
    -- | The line and column where the replacement ends in the new script.
    shiftEndNew :: !(Int, Int)
  }

-- | The shift that replaces the text in a span of a script, in the file with the given path.
mkShift :: FilePath -> Text -> Span -> Text -> Shift
mkShift path old s replacement =
  Shift
    { shiftFile = baseName (T.pack path),
      shiftOld = old,
      shiftSpan = s,
      shiftNew = new,
      shiftEndOld = positionOf old (spanEnd s),
      shiftEndNew = positionOf new (spanStart s + T.length replacement)
    }
  where
    new = T.take (spanStart s) old <> replacement <> T.drop (spanEnd s) old

-- | The script after the replacement.
shiftText :: Shift -> Text
shiftText = shiftNew

-- | The place in the new script of a place in the old script.
--   A place before the end of the span stays where it is; the twin replaces what lies inside the span.
shiftPos :: Shift -> FilePos -> FilePos
shiftPos sh fp@(FilePos fn ln col)
  | baseName (T.pack fn) /= shiftFile sh = fp
  | (ln, col) < shiftEndOld sh = fp
  -- Below the line where the span ends, a line keeps its text, so only its number changes.
  | ln > fst (shiftEndOld sh) = FilePos fn (ln + fst (shiftEndNew sh) - fst (shiftEndOld sh)) col
  -- On that line, a tab after the span can move by another amount than the text before it, so the place is counted again.
  | otherwise =
      let off = offsetOf (shiftOld sh) (ln, col)
          moved = T.length (shiftNew sh) - T.length (shiftOld sh)
          (ln', col') = positionOf (shiftNew sh) (off + moved)
       in FilePos fn ln' col'

-- | The place in the new script of an origin in the old one.
shiftOrigin :: Shift -> Origin -> Origin
shiftOrigin sh o = case o of
  FileLoc fp sym -> FileLoc (shiftPos sh fp) sym
  PropertyRule nm o' -> PropertyRule nm (shiftOrigin sh o')
  _ -> o

-- | Move every origin in a structure, such as a context, to its place in the new script.
shiftOrigins :: forall a. (Data a) => Shift -> a -> a
shiftOrigins sh = go
  where
    go :: forall b. (Data b) => b -> b
    go x = case eqT @b @Origin of
      Just Refl -> shiftOrigin sh x
      Nothing -> case eqT @b @Text of
        Just Refl -> x
        Nothing -> gmapT go x

-- | The line and column of an offset in a text, counted as the lexer counts them; the inverse of 'offsetOf'.
positionOf :: Text -> Int -> (Int, Int)
positionOf txt off = T.foldl' step (1, 1) (T.take off txt)
  where
    step (ln, _) '\n' = (ln + 1, 1)
    step (ln, col) '\t' = (ln, col + 8 - ((col - 1) `mod` 8))
    step (ln, col) _ = (ln, col + 1)

-- | A path after its last directory separator, @/@ or, on Windows, @\\@.
baseName :: Text -> Text
baseName = T.takeWhileEnd (\c -> c /= '/' && c /= '\\')
