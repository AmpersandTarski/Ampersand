{-# LANGUAGE DeriveDataTypeable #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

module Ampersand.Basics.Name
  ( Label (..),
    Labeled (..),
    --    mkName,
    MyDotNode,
    mkName,
    Name (..),
    Named (..),
    nameOfExecEngineRole,
    nameOfONE,
    nameOfSESSION,
    nameOfActor,
    nameOfViolation,
    violationTypeName,
    NamePart (..),
    namePartToText,
    namePartToText1,
    NameSpace,
    NameType (..),
    identityRuleName,
    isReservedName,
    isReservedNameSpace,
    postpend,
    prependToPlainName,
    suggestName,
    toMyDotNode,
    isScriptName,
    try2Name,
    try2Namepart,
    try2ScriptName,
    underscoreMessage,
    urlEncodedName,
    withNameSpace,
  )
where

import Ampersand.Basics.Hashing
import Ampersand.Basics.Prelude
import Ampersand.Basics.String (isSafeIdChar, pascal, text1ToText, toText1Unsafe, unCap, upCap, urlEncode)
import Ampersand.Basics.Version (fatal)
import qualified Data.GraphViz.Printing as GVP
import qualified Data.Text1 as T1
import qualified RIO.List as L
import qualified RIO.NonEmpty as NE
import qualified RIO.Text as T
import qualified RIO.Text.Lazy as TL

type NameSpace = [NamePart]

-- A namepart is a single word, that starts with an alphanumeric character
-- and may contain of alphanumeric characters and digits only.
newtype NamePart = NamePart Text1 deriving (Data, Eq, Ord)

instance Show NamePart where
  show (NamePart t1) = T.unpack $ text1ToText t1

data Name = Name
  { -- | A name in a namespace can be seen as a nonempty list of words.
    --   currently, we only deal with 'absolute' names.
    --   the separator that is inbetween the nameParts can be depending on the specific environment.
    --   in an .adl file, we will assume a dot `.` as separator.
    nameParts :: !(NonEmpty NamePart),
    nameType :: !NameType
  }
  deriving (Data)

instance Ord Name where
  compare = compare `on` nameParts

instance Eq Name where
  a == b = compare a b == EQ

instance Show Name where
  show = T.unpack . fullName

instance Hashable Name where
  hashWithSalt s = hashWithSalt s . fullName

instance Named Name where
  name = id

instance GVP.PrintDot Name where
  unqtDot = GVP.text . TL.fromStrict . fullName

-- | This function checks if a text is a proper Namepart.
-- Validation for the rules for the words in a Name. These rules are based on the rules for
--   mariaDB names for tables and columns. (https://mariadb.com/kb/en/columnstore-naming-conventions/)
--   1) Table and column names are restricted to alphanumeric and underscore only, i.e "A-Z a-z 0-9 _".
--      The names are also used in math expressions in the generated documentation, where an underscore
--      has a special meaning; `inMathText` in PandocAux escapes it there (issue #1589).
--      A name does not start with an underscore: such names stay with the compiler.
--      This function accepts an underscore, because the compiler makes names that hold one, such as
--      @VIOL_approved@ and @identity_Key@, and reads them back from a meta population.
--      A name that a script writes holds none, except a violation type: see 'isScriptName'.
--   2) The first character of all table and column names must be an ASCII letter (a-z A-Z).
--   3) ColumnStore reserves certain words that MariaDB does not, such as SELECT, CHAR and TABLE, so even wrapped in backticks these cannot be used.
-- There are three possible outcomes:
--   * Right (Name, Nothing). The text is a proper Name.
--   * Right (Name, Just Label). The text is not a proper Name, but well enough to suggest a name. The Label contains the original text.
--   * Left Text. The returned text contains a message suited as error message. Conversion to a Name failed.
try2Name :: NameType -> Text -> Either Text (Name, Maybe Label)
try2Name typ txt =
  case partitionEithers resultsOfParts of
    ([], []) -> Left "A name must not be empty."
    ([], p : ps) ->
      -- Standard case, no suggestions required.
      Right (mkName typ (p :| ps), Nothing)
    (otherParts, _) -> case partitionEithers otherParts of
      ([], _) ->
        -- Every non-proper namepart has a suggestion
        Right (mkName typ . harvestsuggested $ resultsOfParts, Just . Label $ txt)
      (err : _, _) -> Left err
  where
    harvestsuggested :: [Either (Either Text NamePart) NamePart] -> NonEmpty NamePart
    -- \| all nameparts must be either a proper NamePart or a suggestion for a NamePart
    harvestsuggested lst = case foo <$> lst of
      [] -> fatal "impossible"
      (h : tl) -> h NE.:| tl
      where
        foo :: Either (Either Text NamePart) NamePart -> NamePart
        foo (Right np) = np
        foo (Left (Right np)) = np
        foo (Left (Left err)) = fatal $ "all nameparts must be either a proper NamePart or a suggestion for a NamePart. " <> err
    -- A dot separates a name space from a name, and the name space of a name is a context.
    -- A context stands in no other context, so the name of a context is one part, and a dot in it is no separator.
    parts = case typ of
      ContextName -> [txt]
      _ -> splitOnDots txt
    resultsOfParts = case reverse parts of
      [] -> []
      (h : tl) ->
        let lastPart = try2Namepart (handleFirstChar h)
            namespaceParts = try2Namepart <$> tl
         in reverse (lastPart : namespaceParts)
      where
        handleFirstChar :: Text -> Text
        handleFirstChar t = case typ of
          ConceptName -> upCap t -- convert first char to uppercase
          RelationName
            -- SRC and TGT are the components of a violation type, and they keep their capitals.
            | t `elem` ["SRC", "TGT"] -> t
            | otherwise -> unCap t -- convert first char to lowercase
          _ -> t

-- | This function checks if a text is a proper Namepart. There are three possible outcomes:
--   * Right NamePart. The text is a proper NamePart.
--   * Left (Right NamePart. The text is not a proper NamePart, but a suggestion is returned.
--   * Left (Left Text). The text is not a proper NamePart. An text message is returned about the reason.
try2Namepart :: Text -> Either (Either Text NamePart) NamePart
try2Namepart t = case T.uncons t of
  Nothing -> Left $ Left "Empty namepart"
  Just (h, tl) ->
    if and (isSafeIdChar True h : (isSafeIdChar False <$> T.unpack tl))
      then Right (NamePart (Text1 h tl))
      else case T.uncons . T.dropWhile (not . isSafeIdChar True) . T.filter (isSafeIdChar False) $ t of
        Nothing -> Left $ Left $ "No valid characters in namepart: " <> t
        Just (h', tl') ->
          if isSafeIdChar True h'
            then Left . Right . NamePart $ Text1 h' tl' -- a suggestion, because characters were left out
            else Left . Left $ "First character of namepart must be alphanumeric: " <> t

suggestName :: NameType -> Text1 -> (Name, Maybe Label)
suggestName typ t =
  case try2Name typ . pascal . text1ToText $ t of
    Left msg -> fatal ("suggestName: " <> msg)
    Right (nm, _) ->
      ( nm,
        if text1ToText t == tshow nm then Nothing else (Just . Label . text1ToText) t
      )

-- | A name that a script writes holds no underscore.
--   The one exception is the violation type @VIOL_r@ of a rule @r@,
--   which a script names to range over the violations of that rule.
--   The compiler makes other names with an underscore, such as @identity_Key@; a script cannot write those.
isScriptName :: Name -> Bool
isScriptName nm = all plain spaces && (plain lastPart || isViolationType)
  where
    (lastPart, spaces) = case NE.reverse (nameParts nm) of
      l :| ns -> (namePartToText l, namePartToText <$> ns)
    plain = not . T.any (== '_')
    isViolationType = nameType nm == ConceptName && any ruleName (T.stripPrefix "VIOL_" lastPart)
    ruleName rule = not (T.null rule) && plain rule

-- | 'try2Name' for a text that comes from outside a script, such as a name in double quotes
--   or the header of a spreadsheet: an underscore that 'isScriptName' refuses is left out,
--   and the text as it was becomes the label.
try2ScriptName :: NameType -> Text -> Either Text (Name, Maybe Label)
try2ScriptName typ txt = case try2Name typ txt of
  Right (nm, _)
    | not (isScriptName nm) ->
        (\(nm', _) -> (nm', Just (Label txt))) <$> try2Name typ (T.filter (/= '_') txt)
  result -> result

-- | The message for a name with an underscore that a script may not write.
underscoreMessage :: Text -> Text
underscoreMessage written =
  "The name "
    <> written
    <> " holds an underscore, and a name in a script holds none."
    <> " The one exception is the violation type of a rule, such as VIOL_approved for a rule approved."

namePartToText :: NamePart -> Text
namePartToText (NamePart x) = text1ToText x

namePartToText1 :: NamePart -> Text1
namePartToText1 (NamePart x) = x

mkName :: NameType -> NonEmpty NamePart -> Name
mkName typ xs =
  Name
    { nameParts = xs,
      nameType = typ
    }

nameOfExecEngineRole :: Name
nameOfExecEngineRole =
  Name
    { nameParts = NamePart (Text1 'E' "xecEngine") :| [],
      nameType = RoleName
    }

nameOfONE :: Name
nameOfONE =
  Name
    { nameParts = NamePart (Text1 'O' "NE") :| [],
      nameType = ConceptName
    }

nameOfSESSION :: Name
nameOfSESSION =
  Name
    { nameParts = NamePart (Text1 'S' "ESSION") :| [],
      nameType = ConceptName
    }

-- | The built-in concept of users and work baskets (issue #1802).
nameOfActor :: Name
nameOfActor =
  Name
    { nameParts = NamePart (Text1 'A' "ctor") :| [],
      nameType = ConceptName
    }

-- | The built-in concept that generalises the violation type of every rule (issue #1802).
nameOfViolation :: Name
nameOfViolation =
  Name
    { nameParts = NamePart (Text1 'V' "iolation") :| [],
      nameType = ConceptName
    }

-- | The violation type @VIOL_r@ of a rule @r@: a concept in the name space of the rule,
--   with the name of the rule after @VIOL_@.
violationTypeName :: Name -> Name
violationTypeName ruleName =
  Name
    { nameParts = case NE.reverse (nameParts ruleName) of
        NamePart (Text1 h tl) :| nameSpace -> NE.reverse (NamePart (Text1 'V' ("IOL_" <> T.cons h tl)) :| nameSpace),
      nameType = ConceptName
    }

data NameType
  = ConceptName
  | ContextName
  | EnforceName
  | IdentName
  | InterfaceName
  | PatternName
  | PropertyName
  | RelationName
  | RoleName
  | RuleName
  | SqlAttributeName
  | SqlTableName
  | ViewName
  deriving (Show, Eq, Data, Enum, Bounded)

-- | A name that belongs to the Ampersand system itself keeps its name in every context.
--   Such names are the concepts SESSION, Actor and Violation,
--   and everything in the name spaces that the
--   compiler adds to a script (PrototypeContext and FormalAmpersand).
isReservedName :: Name -> Bool
isReservedName nm =
  nm
    `elem` [nameOfSESSION, nameOfActor, nameOfViolation]
    || case NE.init (nameParts nm) of
      h : _ -> isReservedNameSpace h
      [] -> False

-- | The name spaces of the contexts that the compiler adds to a script.
isReservedNameSpace :: NamePart -> Bool
isReservedNameSpace np = namePartToText np `elem` ["PrototypeContext", "FormalAmpersand"]

withNameSpace :: NameSpace -> Name -> Name
withNameSpace ns nm =
  Name
    { nameParts = prependList ns (nameParts nm),
      nameType = nameType nm
    }

splitOnDots :: Text -> [Text]
splitOnDots = T.split (== '.')

-- | anything could have some name, can't it?
class Named a where
  {-# MINIMAL name #-}
  name :: a -> Name
  fullName1 :: a -> Text1
  fullName1 = toText1Unsafe . fullName
  fullName :: a -> Text
  fullName =
    mconcat
      . L.intersperse "."
      . toList
      . fmap namePartToText
      . nameParts
      . name
  nameSpaceOf :: a -> [NamePart]
  nameSpaceOf = NE.init . nameParts . name
  localName :: a -> NamePart
  localName = NE.last . nameParts . name
  localNameOf :: a -> Text
  localNameOf = namePartToText . localName
  updatedName :: NamePart -> a -> Name
  updatedName txt1 x = Name ws' typ
    where
      Name ws typ = name x
      ws' = NE.reverse (txt1 NE.:| (reverse . NE.tail) ws)

newtype Label = Label Text
  deriving (Data, Ord, Eq)

class (Named a) => Labeled a where
  {-# MINIMAL mLabel #-}
  mLabel :: a -> Maybe Label
  label :: a -> Text
  label x = case mLabel x of
    Nothing -> localNameOf x
    Just (Label lbl) -> lbl

instance Show Label where
  show (Label x) = T.unpack x

-- | The name of the rule that an identity stands for: @IDENT Key : Person(name)@ gives the rule @identity_Key@.
--   The name does not depend on the place of the statement, so a script gives the same rule name on every machine,
--   and a runtime finds the rule of an identity by its name.
identityRuleName :: Name -> Name
identityRuleName nm = (prependToPlainName "identity_" nm) {nameType = RuleName}

prependToPlainName :: Text -> Name -> Name
prependToPlainName
  txt
  Name
    { nameParts = ws,
      nameType = typ
    } =
    Name
      { nameParts =
          prependList (NE.init ws)
            . singleton
            . prepend txt
            . NE.last
            $ ws,
        nameType = typ
      }
    where
      prepend :: Text -> NamePart -> NamePart
      prepend t1 (NamePart (Text1 c t2)) =
        NamePart
          ( case T.uncons (t1 <> T.cons c t2) of
              Nothing -> fatal "impossible"
              Just (h, tl) -> Text1 h tl
          )
      singleton :: a -> NonEmpty a
      singleton = pure

postpend :: Text -> NamePart -> NamePart
postpend t (NamePart txt) = NamePart (txt T1.<>. t)

urlEncodedName :: Name -> Text1
urlEncodedName = toText1Unsafe . urlEncode . fullName

-- Should be in RIO.NonEmpty:
prependList :: [a] -> NonEmpty a -> NonEmpty a
prependList ls ne = case ls of
  [] -> ne
  (x : xs) -> x :| xs <> toList ne

-- | Special type for use in Dot language (Graphviz). It needs to be an instance
--   of Show, but must be quoted, because of the '.' in the fullname.
newtype MyDotNode = MyDotNode Name

toMyDotNode :: (Named a) => a -> MyDotNode
toMyDotNode = MyDotNode . name

instance Show MyDotNode where
  show (MyDotNode nm) = show (fullName nm)

instance GVP.PrintDot MyDotNode where
  unqtDot (MyDotNode x) = GVP.unqtDot (abs . hash . fullName $ x)

instance Ord MyDotNode where
  compare = compare `on` tshow

instance Eq MyDotNode where
  a == b = compare a b == EQ
