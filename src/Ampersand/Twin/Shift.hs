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
    diffShift,
    diffShifts,
    moveOrigin,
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
import qualified RIO.List as L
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
    shiftEndNew :: !(Int, Int),
    -- | Whether a place inside the span is lost. A shift of an update keeps them, because the update starts at its element;
    --   a shift that compares two scripts loses them, because another element may now start there.
    shiftLoses :: !Bool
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
      shiftEndNew = positionOf new (spanStart s + T.length replacement),
      shiftLoses = False
    }
  where
    new = T.take (spanStart s) old <> replacement <> T.drop (spanEnd s) old

-- | The shift from one script to another that replaces it, found from the text they have in common at their beginning and at their end.
--   Both are measured apart, so where they overlap, as when the new text repeats a keyword around the change,
--   the span covers the overlap, and a place in it is lost rather than given to another element.
diffShift :: FilePath -> Text -> Text -> Shift
diffShift path old new = (mkShift path old (Span lo hi) (T.take (T.length new - (T.length old - hi) - lo) (T.drop lo new))) {shiftLoses = True}
  where
    common a b = length (takeWhile id (zipWith (==) (T.unpack a) (T.unpack b)))
    p = common old new
    s = common (T.reverse old) (T.reverse new)
    lo = min p (T.length old - s)
    hi = max p (T.length old - s)

-- | The shifts from one script to another that replaces it, one for every block of lines that differs, first to last.
--   The blocks come from the longest common subsequence of the lines, so a line that both scripts have keeps its places,
--   and within a block 'diffShift' compares the text, so a change inside one line keeps the places before it on that line.
--   When the lines between the common beginning and the common end are too many to compare, one shift covers them.
diffShifts :: FilePath -> Text -> Text -> [Shift]
diffShifts path old new
  | old == new = []
  | length middleOld * length middleNew > 4000000 = [diffShift path old new]
  | otherwise = zipWith (diffShift path) (old : steps) steps
  where
    oldL = splitLines old
    newL = splitLines new
    pre = length (takeWhile id (zipWith (==) oldL newL))
    suf = min (length (takeWhile id (zipWith (==) (reverse oldL) (reverse newL)))) (min (length oldL) (length newL) - pre)
    middleOld = take (length oldL - pre - suf) (drop pre oldL)
    middleNew = take (length newL - pre - suf) (drop pre newL)
    matches = (-1, -1) : lcsPairs middleOld middleNew <> [(length middleOld, length middleNew)]
    -- The blocks as the line after which they end, in the old and in the new script.
    blockEnds = [(pre + i', pre + j') | ((i, j), (i', j')) <- zip matches (drop 1 matches), i' - i > 1 || j' - j > 1]
    -- The script after every block up to and including one is replaced.
    steps = [T.concat (take j newL) <> T.concat (drop i oldL) | (i, j) <- blockEnds]

-- | A text as its lines, each with its line end, so that the lines concatenate to the text.
splitLines :: Text -> [Text]
splitLines t
  | T.null t = []
  | otherwise = case T.break (== '\n') t of
      (a, b) | T.null b -> [a]
      (a, b) -> (a <> "\n") : splitLines (T.drop 1 b)

-- | The pairs of indices of a longest common subsequence of two lists, in increasing order.
lcsPairs :: (Eq a) => [a] -> [a] -> [(Int, Int)]
lcsPairs xs ys = walk 0 0 xs ys rows
  where
    -- Row i holds, for every j, the length of a longest common subsequence of @drop i xs@ and @drop j ys@.
    rows = foldr (\x acc -> rowFor x (fromMaybe [] (listToMaybe acc)) : acc) [replicate (length ys + 1) 0] xs
    rowFor x next = L.scanr (\(y, nj, nj1) rj1 -> if x == y then 1 + nj1 else max nj rj1) (0 :: Int) (L.zip3 ys next (drop 1 next))
    at k r = fromMaybe 0 (listToMaybe (drop k r))
    walk i j (x : xs') (y : ys') (r : nx : rest)
      | x == y = (i, j) : walk (i + 1) (j + 1) xs' ys' (map (drop 1) (nx : rest))
      | at 0 nx >= at 1 r = walk (i + 1) j xs' (y : ys') (nx : rest)
      | otherwise = walk i (j + 1) (x : xs') ys' (map (drop 1) (r : nx : rest))
    walk _ _ _ _ _ = []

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

-- | The place in the new script of an origin in the old one, or Nothing for a place that a comparison of two scripts lost.
moveOrigin :: Shift -> Origin -> Maybe Origin
moveOrigin sh o = case o of
  FileLoc (FilePos fn ln col) _
    | shiftLoses sh,
      baseName (T.pack fn) == shiftFile sh,
      let off = offsetOf (shiftOld sh) (ln, col),
      spanStart (shiftSpan sh) <= off,
      off < spanEnd (shiftSpan sh) ->
        Nothing
  PropertyRule nm o' -> PropertyRule nm <$> moveOrigin sh o'
  _ -> Just (shiftOrigin sh o)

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
