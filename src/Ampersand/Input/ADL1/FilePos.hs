{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}

module Ampersand.Input.ADL1.FilePos
  ( FilePos (..),
    Origin (..),
    Traced (..),
    isFuzzyOrigin,
    maybeOrdering,
    readOrigin,
    sortKeyIn,
    originFiles,
    keyBetween,
    sortWithOrigins,
    addPos,
    initPos,
    updatePos,
  )
where

import Ampersand.Basics
import Codec.Xlsx.Types
import Data.Char (digitToInt, intToDigit)
import RIO.Char (isDigit)
import qualified RIO.List as L
import qualified RIO.Text as T

-- | The line number
type Line = Int

-- | The column number
type Column = Int

-- | The name of a symbol
type SymbolName = Text

-- | Makes the initial position for a file
initPos ::
  -- | The file path
  FilePath ->
  -- | The initial position
  FilePos
initPos fn = FilePos fn 1 1

-- | Increases the position of a lexer monad with the given character
updatePos ::
  -- | The file position
  FilePos ->
  -- | The character to add
  Char ->
  -- | The new position
  FilePos
updatePos pos '\n' = addLn 1 pos
updatePos pos '\t' = addTab pos
updatePos pos _ = addPos 1 pos

-- | Adds a tab character to the given position
addTab ::
  -- | The old position
  FilePos ->
  -- | The new position
  FilePos
addTab pos@(FilePos _ _ col) = addPos tabWidth pos
  where
    tabWidth = 8 - ((col - 1) `mod` 8)

-- | Adds one column to the file position
addPos :: Int -> FilePos -> FilePos
addPos n (FilePos fn line col) = FilePos fn line (col + n)

-- | Adds one line to the file position, resetting the column number
addLn :: Int -> FilePos -> FilePos
addLn n (FilePos fn line _) = FilePos fn (line + n) 1

-- | Represents a position within a file, including the file path, line and column numbers
data FilePos = FilePos FilePath Line Column deriving (Eq, Ord, Generic, Typeable, Data)

instance Hashable FilePos where
  hashWithSalt s (FilePos fn l c) = s `hashWithSalt` fn `hashWithSalt` l `hashWithSalt` c

data Origin
  = OriginUnknown
  | OriginAtlas
  | Origin !Text
  | PropertyRule !Text1 !Origin -- Constructor is used to hold the origin of a propertyrule.
  | FileLoc !FilePos !SymbolName
  | XLSXLoc !FilePath !Text !(Int, Int)
  | MeatGrinder -- Constructor is used to specify stuff that originates from meatgrinder
  | -- | A place that an Atlas gave an element, as a sort key among the sort keys of the places in a script (issue #1781).
    --   'keyBetween' makes such a key, so that an element can go between two others without renumbering them.
    AtlasLoc !Text
  deriving (Eq, Ord, Typeable, Generic, Data)

-- Eq and Ord have been removed by desing on Origin. See issue #1035

-- | A fuzzy origin has a constructor that breaks tracability. They should be used as little as possible.
isFuzzyOrigin :: Origin -> Bool
isFuzzyOrigin OriginUnknown = True
isFuzzyOrigin Origin {} = True
isFuzzyOrigin MeatGrinder = True
isFuzzyOrigin _ = False

sortWithOrigins :: (Traced a) => [a] -> [a]
sortWithOrigins xs = sortedNonFuzzy <> fuzzy
  where
    (fuzzy, nonfuzzy) = L.partition (isFuzzyOrigin . origin) xs
    sortedNonFuzzy = L.sortBy nonFuzzyOrdering nonfuzzy
    nonFuzzyOrdering :: (Traced a) => a -> a -> Ordering
    nonFuzzyOrdering x y = case maybeOrdering (origin x) (origin y) of
      Just ordering -> ordering
      Nothing -> fatal "nonFuzzyOrdering must only be used on list containing non-fuzzy origins"

-- | Not all Origins have an ordering. This function serves as a replacement
--   for ordering of Origins in cases where that can be done.
maybeOrdering :: Origin -> Origin -> Maybe Ordering
maybeOrdering x y = case x of
  -- FileLoc{} > XLSXLoc{} > PropertyRule{} > OriginAtlas
  FileLoc fpx _ ->
    case y of
      FileLoc fpy _ -> Just $ compare fpx fpy
      XLSXLoc {} -> Just GT
      PropertyRule {} -> Just GT
      OriginAtlas -> Just GT
      AtlasLoc {} -> Just GT
      _ ->
        if isFuzzyOrigin y
          then Nothing
          else fatal $ "All cases for non-fuzzy orderings must be implemented.\n" <> tshow y
  XLSXLoc fpx wbx (rowx, colx) ->
    case y of
      FileLoc {} -> Just LT
      XLSXLoc fpy wby (rowy, coly) ->
        Just
          $ compare
            (fpx, wbx, (rowx, colx))
            (fpy, wby, (rowy, coly))
      PropertyRule {} -> Just GT
      OriginAtlas -> Just GT
      AtlasLoc {} -> Just GT
      _ ->
        if isFuzzyOrigin y
          then Nothing
          else fatal $ "All cases for non-fuzzy orderings must be implemented.\n" <> tshow y
  PropertyRule _ ox ->
    case y of
      FileLoc {} -> Just LT
      XLSXLoc {} -> Just LT
      PropertyRule _ oy -> maybeOrdering ox oy
      OriginAtlas -> Just GT
      AtlasLoc {} -> Just GT
      _ ->
        if isFuzzyOrigin y
          then Nothing
          else fatal $ "All cases for non-fuzzy orderings must be implemented.\n" <> tshow y
  -- An origin from an Atlas names no place in a file, so it comes after every place that does.
  OriginAtlas ->
    case y of
      OriginAtlas -> Just EQ
      _ -> if isFuzzyOrigin y then Nothing else Just LT
  -- Two places of an Atlas compare by their keys. Against a place in a file a place of an Atlas compares as 'OriginAtlas',
  -- because the key of a place in a file depends on the rank of its file in a context, which an origin does not know:
  -- 'Ampersand.ADL1.PrettyPrinters' orders the elements of a context by 'sortKeyIn'.
  AtlasLoc kx ->
    case y of
      AtlasLoc ky -> Just (compare kx ky)
      OriginAtlas -> Just GT
      _ -> if isFuzzyOrigin y then Nothing else Just LT
  _ ->
    if isFuzzyOrigin x
      then Nothing
      else fatal $ "All cases for non-fuzzy orderings must be implemented.\n" <> tshow x

instance Hashable Origin where
  hashWithSalt s orig =
    s
      `hashWithSalt` case orig of
        OriginUnknown -> (0 :: Int)
        Origin a ->
          (1 :: Int) `hashWithSalt` a
        PropertyRule a b -> (2 :: Int) `hashWithSalt` text1ToText a `hashWithSalt` b
        FileLoc a b -> (3 :: Int) `hashWithSalt` a `hashWithSalt` b
        XLSXLoc a b c -> (4 :: Int) `hashWithSalt` a `hashWithSalt` b `hashWithSalt` c
        MeatGrinder -> (5 :: Int)
        OriginAtlas -> (6 :: Int)
        AtlasLoc k -> (7 :: Int) `hashWithSalt` k

instance Show FilePos where
  show (FilePos fn l c) = fn <> ":" <> show l <> ":" <> show c

instance Show Origin where
  -- The vscode extension expects errors and warnings
  -- to be in a standardized format. The show function
  -- complies to that. Iff for whatever reason
  -- this function is changed, please verify
  -- the proper working of the ampersand-language-extension
  show (FileLoc pos _) = show pos
  show (XLSXLoc filePath sheet (row, col)) =
    filePath
      <> ":"
      <> "\n   Sheet: "
      <> T.unpack sheet
      <> ", Cell: "
      <> (T.unpack . columnIndexToText $ ColumnIndex col)
      <> show row
      <> ". "
  show (PropertyRule dcl o) = "PropertyRule for " <> (T.unpack . text1ToText) dcl <> " which is defined at " <> show o
  show (Origin str) = T.unpack str
  show OriginUnknown = "Unknown origin"
  show MeatGrinder = "MeatGrinder"
  show OriginAtlas = "Atlas"
  show (AtlasLoc k) = "Atlas@" <> T.unpack k

-- | An origin from its text, as 'show' writes it: @file:line:column@, @Atlas@ followed by a sort key, or a text that is kept as it is.
--   A path on Windows has a colon after its drive letter, so only the last two colons separate the line and the column.
readOrigin :: Text -> Origin
readOrigin txt
  | Just k <- T.stripPrefix "Atlas@" txt, not (T.null k), T.all isDigit k = AtlasLoc k
  -- The origin of a property rule names the place of its relation, which is not the place of an element of its own.
  | "PropertyRule for " `T.isPrefixOf` txt = Origin txt
  | otherwise = case reverse (T.split (== ':') txt) of
      c : l : fileParts
        | Just col <- readMaybe (T.unpack c),
          Just ln <- readMaybe (T.unpack l),
          not (null fileParts) ->
            FileLoc (FilePos (T.unpack (T.intercalate ":" (reverse fileParts))) ln col) ""
      _ -> Origin txt

-- | The sort key of an origin among the origins of a context, whose files have the given order.
--   The key is a text of digits, and keys compare as text in the order of the places in the script:
--   first the rank of the file, then the line, then the column, each written by 'natKey'.
--   A place of an Atlas has its own key, and an origin without a place in a script has none.
--   A file that is not in the list ranks after the files that are.
sortKeyIn :: [FilePath] -> Origin -> Maybe Text
sortKeyIn files o = case o of
  FileLoc (FilePos fn ln col) _ -> Just (natKey (fromMaybe (length files) (L.elemIndex fn files)) <> natKey ln <> natKey col)
  AtlasLoc k -> Just k
  _ -> Nothing

-- | The files of some origins, in the order of their paths, which is how 'sortKeyIn' ranks them.
--   The rank depends only on the paths, so a script that goes to an Atlas and comes back gets the same keys,
--   also when the way back does not know the CONTEXT statements of the original.
originFiles :: [Origin] -> [FilePath]
originFiles os = L.sort (L.nub [fn | FileLoc (FilePos fn _ _) _ <- os])

-- | A natural number as a key: the count of its digits, then its digits.
--   No such key is the beginning of another, so a sequence of them compares as text as the sequence of numbers does.
--   A number of more than nine digits has no such key.
natKey :: Int -> Text
natKey n
  | n < 0 = fatal ("A sort key is made of natural numbers, not of " <> tshow n)
  | length digits > 9 = fatal ("A sort key holds a number of at most nine digits, not " <> tshow n)
  | otherwise = tshow (length digits) <> T.pack digits
  where
    digits = show n

-- | A sort key strictly between two keys, the first smaller than the second; a missing key stands for the beginning or the end.
--   The key is made of digits and does not end in 0, so there is always another key between it and any other key,
--   and the keys that are already there keep their values.
keyBetween :: Maybe Text -> Maybe Text -> Text
keyBetween lo hi = T.pack (go (maybe [] T.unpack lo) (T.unpack <$> hi))
  where
    -- A key after the given digits, and before the upper bound if there is one.
    go :: String -> Maybe String -> String
    go a Nothing = after a
    go a (Just b) = case (a, b) of
      (x : xs, y : ys) | x == y -> x : go xs (Just ys)
      -- Below an upper bound that begins with 0 a key begins with 0 too; that bound goes on, since no key ends in 0.
      ([], '0' : ys) -> '0' : go [] (Just ys)
      _ ->
        let da = maybe 0 digitToInt (listToMaybe a)
            db = maybe 10 digitToInt (listToMaybe b)
         in if db - da >= 2
              then [intToDigit ((da + db) `div` 2)]
              else intToDigit da : after (drop 1 a)
    -- A key after the given digits, with no upper bound.
    after :: String -> String
    after a = case a of
      [] -> "5"
      d : rest
        | d < '9' -> [intToDigit (digitToInt d + 1)]
        | otherwise -> d : after rest

class Traced a where
  origin :: a -> Origin
  filenm :: a -> String
  linenr :: a -> Int
  colnr :: a -> Int
  filenm x = case origin x of
    FileLoc (FilePos nm _ _) _ -> nm
    XLSXLoc filePath _ _ -> filePath
    _ -> ""
  linenr x = case origin x of
    FileLoc (FilePos _ l _) _ -> l
    XLSXLoc _ _ (row, _) -> row
    _ -> 0
  colnr x = case origin x of
    FileLoc (FilePos _ _ c) _ -> c
    XLSXLoc _ _ (_, col) -> col
    _ -> 0

instance Traced Origin where
  origin = id
