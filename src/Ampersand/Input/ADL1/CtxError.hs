{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

-- {-# HLINT ignore "Redundant bracket" #-}

module Ampersand.Input.ADL1.CtxError
  ( CtxError (..),
    Warning,
    addWarning,
    addWarnings,
    GetOneGuarded (..),
    Guarded (..), -- If you use Guarded in a monad, make sure you use "ApplicativeDo" in order to get error messages in parallel.
    lexerError2CtxError,
    lexerWarning2Warning,
    mkBoxRowsnhWarning,
    mkCartesianProductWarning,
    mkUnavoidableCartesianProductWarning,
    mkOscillationWarning,
    mkCaseProblemWarning,
    mkCrudForRefInterfaceError,
    mkCrudWarning,
    mkDanglingPurposeError,
    mkDanglingRefError,
    mkDuplicateComponentError,
    mkEndoPropertyError,
    mkErrorReadingINCLUDE,
    mkGenericParserError,
    mkIncompatibleAtomValueError,
    mkIncompatibleInterfaceError,
    mkIncompatibleViewError,
    mkInterfaceMustBeDefinedOnObject,
    mkInterfaceRefNarrowerError,
    mkInterfaceRefCycleError,
    mkInvalidCRUDError,
    mkInvariantViolationsError,
    mkMultipleComponentListsError,
    mkMultipleDefaultError,
    mkMultipleInterfaceError,
    mkMultipleRepresentTypesError,
    mkMultipleRootsError,
    mkMultipleTypesInTypologyError,
    mkNoBoxItemsWarning,
    mkOperatorError,
    mkConceptNotInSchemaError,
    mkRelationTooNarrowForViewError,
    mkViewTooSpecificError,
    mkViewIncompatibleError,
    mkViewIncomparableError,
    mkViewExpressionMismatchError,
    mkConstrainedExpressionTooNarrowError,
    mkOtherAtomInSessionError,
    mkOtherTupleInSessionError,
    mkSingletonRepresentationError,
    mkParserStateWarning,
    mkRoundTripError,
    mkRoundTripTextError,
    mkSubInterfaceMustBeDefinedOnObject,
    mkTurtleWarning,
    mkViolationTypeWarning,
    mkViolationsShownToNobodyWarning,
    mkUndeclaredError,
    mkUnusedCptDefWarning,
    mkDerivedRelationStoredWarning,
    mkDerivedViewClosureWarning,
    mkDerivedViewWriteWarning,
    mkUnusedInclusionWarning,
    mkOwnPrefixWarning,
    mkNoApplicationWarning,
    mkOrphanedRepresentWarning,
    mustBeBound,
    mustBeOrdered,
    mustBeOrderedConcLst,
    mustBeOrderedLst,
    mustBeValidName,
    nonMatchingRepresentTypes,
    unexpectedType,
    uniqueLabels,
    uniqueNames,
    noAtomSeparatorInConceptNames,
    whenCheckedM,
  )
where

-- SJC: I consider it ill practice to export any CtxError constructors
-- Reason: All error messages should pass through the CtxError module
-- By not exporting anything that takes a string, we prevent other modules from containing error message
-- If you build a function that must generate an error, put it in CtxError and call it instead
-- see `getOneExactly' / `GetOneGuarded' as a nice example
-- Although I also consider it ill practice to export PE
-- for the same reasons, I did this as a quick fix for the parse errors
-- HJO: I consider it ill practice to export any Warning constructors as well, for the same reasons as SJC stated above.

import Ampersand.ADL1
-- import Ampersand.ADL1.Disambiguate (DisambPrim (..))
import Ampersand.Basics
import Ampersand.Core.A2P_Converters (aExpression2pTermPrim)
import Ampersand.Core.AbstractSyntaxTree (CtxError (..), Guarded (..), Warning (..), showWithAliases)
import Ampersand.Core.ShowAStruct
import Ampersand.Core.ShowPStruct
import Ampersand.Input.ADL1.FilePos ()
import Ampersand.Input.ADL1.LexerMessage
import Data.Typeable
import qualified RIO.List as L
import qualified RIO.NonEmpty as NE
import qualified RIO.Text as T

mkRoundTripError :: Text -> NonEmpty CtxError -> Guarded a
mkRoundTripError parsestring err =
  Errors (RoundTripError parsestring (Left err) NE.:| [])

mkRoundTripTextError :: Text -> Text -> Guarded a
mkRoundTripTextError parsestring msg =
  Errors (RoundTripError parsestring (Right msg) NE.:| [])

lexerError2CtxError :: LexerError -> CtxError
lexerError2CtxError = LE

errors :: Guarded t -> Maybe (NE.NonEmpty CtxError)
errors (Checked _ _) = Nothing
errors (Errors lst) = Just lst

unexpectedType :: Origin -> Maybe TType -> Guarded A_Concept
unexpectedType o x =
  Errors
    ( CTXE
        o
        ( ( case x of
              Nothing -> "The Generic Built-in type was unexpeced. "
              Just ttyp -> "Unexpected built-in type: " <> tshow ttyp
          )
            <> "\n  expecting a concept."
        )
        NE.:| []
    )

mkErrorReadingINCLUDE :: Maybe Origin -> [Text] -> Guarded a
mkErrorReadingINCLUDE mo msg =
  Errors . pure $ CTXE (fromMaybe (Origin "command line argument") mo) (T.intercalate "\n    " msg)

mkMultipleRepresentTypesError :: ([A_Concept], [(TType, [Origin])]) -> Guarded a
mkMultipleRepresentTypesError (cpts, tts@((_, o : _) : _)) =
  Errors . pure $ CTXE o msg
  where
    msg =
      T.intercalate "\n"
        $ [ case cpts of
              [cpt] -> "The Concept " <> showWithAliases cpt <> " is representable with multiple types."
              _ -> "The Concepts " <> (T.intercalate "," . map showWithAliases) cpts <> " are representable with multiple types.",
            "The following TYPEs are defined for it:"
          ]
        <> fmap showOrigs tts
    showOrigs :: (TType, [Origin]) -> Text
    showOrigs (t, origs) = "  - " <> tshow t <> " at " <> T.intercalate "," (fmap showMinorOrigin origs)
mkMultipleRepresentTypesError (cpt, _) = fatal ("mkMultipleRepresentTypesError trips over concept " <> tshow cpt)

mkMultipleTypesInTypologyError :: [(A_Concept, TType, [Origin])] -> Guarded a
mkMultipleTypesInTypologyError tripls =
  Errors . pure $ CTXE o msg
  where
    o = case tripls of
      (_, _, x : _) : _ -> x
      _ -> fatal "No origin in list."
    msg =
      T.intercalate "\n"
        $ [ "Concepts in the same typology must have the same TYPE.",
            "The following concepts are in the same typology, but not all",
            "of them have the same TYPE:"
          ]
        <> ["  - REPRESENT " <> showWithAliases c <> " TYPE " <> tshow t <> " at " <> showFullOrig orig | (c, t, origs) <- tripls, orig <- origs]

mkMultipleRootsError :: [A_Concept] -> NE.NonEmpty AClassify -> Guarded a
mkMultipleRootsError roots gs =
  Errors . pure $ CTXE o msg
  where
    o = origin (NE.head gs)
    msg =
      T.intercalate "\n"
        $ [ "A typology must have at most one root concept.",
            "The following CLASSIFY statements define a typology with multiple root concepts: "
          ]
        <> ["  - " <> showA x <> " at " <> showFullOrig (origin x) | x <- NE.toList gs]
        <> ["The following concepts do not comply:"]
        <> ["  Concept " <> showWithAliases cpt <> " has roots " <> rootNames | cpt <- roots]
      where
        rootNames = T.intercalate ", " . map showWithAliases $ roots

nonMatchingRepresentTypes :: Origin -> TType -> TType -> Guarded a
nonMatchingRepresentTypes orig wrongType rightType =
  Errors
    . pure
    $ CTXE orig
    $ "A CLASSIFY statement is only allowed between Concepts that are represented by the same type, but "
    <> tshow wrongType
    <> " is not the same as "
    <> tshow rightType

class GetOneGuarded a b | b -> a where
  {-# MINIMAL getOneExactly | hasNone #-} -- we don't want endless loops, do we?
  getOneExactly :: b -> [a] -> Guarded a
  getOneExactly _ [a] = pure a
  getOneExactly o [] = hasNone o
  getOneExactly o _ =
    case errors (hasNone o :: Guarded a) of
      Nothing -> fatal "No error message!"
      Just (CTXE o' s NE.:| _) -> Errors . pure $ CTXE o' $ "Found too many:\n  " <> s
      Just (PE _ NE.:| _) -> fatal "Didn't expect a PE constructor here"
      Just (LE _ NE.:| _) -> fatal "Didn't expect a LE constructor here"
      Just (RoundTripError _ _ NE.:| _) -> fatal "Didn't expect a RoundTripError constructor here"
  hasNone ::
    b -> -- the object where the problem is arising
    Guarded a
  hasNone o = getOneExactly o []

instance GetOneGuarded Expression P_NamedRel where
  getOneExactly _ [d] = pure d
  getOneExactly o [] =
    Errors
      . pure
      $ CTXE (origin o)
      $ "A relation is used that is not explicitly declared: "
      <> showP o
  getOneExactly o lst =
    Errors
      . pure
      $ CTXE (origin o)
      $ "The use of \""
      <> tshow (p_nrnm o)
      <> "\" is ambiguous."
      <> "\n  Make the type explicit by specifying one of the following:"
      <> T.concat ["\n  - " <> showA l | l <- lst]

instance GetOneGuarded Expression (P_NamedRel, (A_Concept, A_Concept)) where
  getOneExactly (o, (sr, tg)) = getOneExactly (o, (Just sr, Just tg))

instance GetOneGuarded Expression (P_NamedRel, (Maybe A_Concept, Maybe A_Concept)) where
  getOneExactly o lst = case lst of
    [d] -> pure d
    [] ->
      Errors
        . pure
        $ (CTXE . origin . fst) o
        $ "A relation is used that is not explicitly declared: "
        <> showP_T o
    _ ->
      Errors
        . pure
        $ (CTXE . origin . fst) o
        $ "The use of \""
        <> tshow (p_nrnm (fst o))
        <> "\" is ambiguous."
        <> "\n  Make the type explicit by specifying one of the following:"
        <> T.concat ["\n  - " <> showA l | l <- lst]
    where
      showP_T :: (P_NamedRel, (Maybe A_Concept, Maybe A_Concept)) -> Text
      showP_T (p, (src, tgt)) = fullName p <> "[" <> showC src <> "*" <> showC tgt <> "]"
        where
          showC Nothing = "???"
          showC (Just tp) = showA tp

-- | The ExecEngine of the prototype framework reads @_AND@ in the argument of a function as the separator between two atoms,
--   and an atom that the prototype makes has the name of its concept in front.
--   An atom of a concept with @_AND@ in its name would be read as two atoms, so every transaction that makes one is rolled back.
--   The violation type of a rule @r@ is the concept @VIOL_r@, the one name with an underscore that a script writes
--   ('Ampersand.Basics.Name.isScriptName'), so the compiler refuses a rule with a violation type whose name starts with @AND@.
--   The restriction goes when the framework no longer splits on @_AND@ (AmpersandTarski/prototype#633).
noAtomSeparatorInConceptNames :: [(Name, Origin)] -> Guarded ()
noAtomSeparatorInConceptNames named =
  case L.nubBy ((==) `on` fst) [(nm, orig) | (nm, orig) <- named, "_AND" `T.isInfixOf` fullName nm] of
    [] -> pure ()
    e : es -> Errors (fmap err (e NE.:| es))
  where
    err (nm, orig) =
      CTXE orig
        $ "The concept "
        <> fullName nm
        <> " has _AND in its name, which the ExecEngine of the prototype reads as the separator between two atoms."
        <> "\n  An atom has the name of its concept in front, so the prototype would read an atom of this concept as two atoms."
        <> ( if "VIOL_AND" `T.isPrefixOf` localNameOf nm
               then "\n  This concept is the violation type of the rule " <> T.drop 5 (localNameOf nm) <> ": give that rule a name that does not start with AND."
               else "\n  Give the concept another name."
           )

-- | Rules, identity statements, view definitions, interfaces, and box labels
--   need unique names.
uniqueNames ::
  (Named a, Traced a) =>
  -- | The `nameclass` ("rule", "interface", etc.) is used to
  --   provide a more meaningful error message.
  Text ->
  -- | List of things that need to have unique names.
  [a] ->
  Guarded ()
uniqueNames nameclass = uniqueBy name messageFor
  where
    messageFor x =
      CTXE
        (origin $ NE.head x)
        ( "Every "
            <> nameclass
            <> " must have a unique name. "
            <> fullName (NE.head x)
            <> ", however, is used at:"
            <> T.intercalate "\n    " (NE.toList $ fmap (tshow . origin) x)
            <> "."
        )

uniqueLabels :: Origin -> (a -> Text1) -> [a] -> Text -> Guarded ()
uniqueLabels orig toLabel items thing = uniqueBy toLabel (messageFor . fmap toLabel) items
  where
    messageFor :: NonEmpty Text1 -> CtxError
    messageFor x =
      CTXE orig
        . T.intercalate "\n    "
        $ [ "The label `"
              <> text1ToText (NE.head x)
              <> "` occurs "
              <> tshow (NE.length x)
              <> " times in the "
              <> thing
              <> " defined at: ",
            tshow orig <> "."
          ]

-- | Helper function to check for uniqueness.
uniqueBy ::
  (Ord b) =>
  -- | user supplied function to project something out of each element
  (a -> b) ->
  -- | user supplied function to generate the error for a nonempty list
  (NonEmpty a -> CtxError) ->
  -- | List of things that need to have some unique property
  [a] ->
  Guarded ()
uniqueBy fun messageFor a = case (filter moreThanOne . NE.groupAllWith fun) a of
  [] -> pure ()
  x : xs -> Errors . fmap messageFor $ x NE.:| xs
  where
    moreThanOne = not . null . NE.tail

mkDanglingPurposeError :: Purpose -> CtxError
mkDanglingPurposeError p = CTXE (origin p) $ "Purpose refers to non-existent " <> showA (explObj p)

-- Unfortunately, we cannot use position of the explanation object itself because it is not an instance of Trace.
mkDanglingRefError ::
  Text -> -- The type of thing that dangles. eg. "Rule"
  Name -> -- the reference itself. eg. "Rule 42"
  Origin -> -- The place where the thing is found.
  CtxError
mkDanglingRefError entity ref orig =
  CTXE orig $ "Reference to non-existent " <> entity <> ": " <> tshow ref

mkUndeclaredError :: Text -> P_BoxItem a -> Name -> CtxError
mkUndeclaredError entity objDef ref =
  case objDef of
    P_BoxItemTerm {} ->
      CTXE (origin objDef)
        $ "Undeclared "
        <> entity
        <> " "
        <> tshow ref
        <> " referenced at field "
        <> tshow (obj_PlainName objDef)
    _ -> fatal "Unexpected use of mkUndeclaredError."

mkEndoPropertyError :: Origin -> [PProp] -> CtxError
mkEndoPropertyError orig ps =
  CTXE orig msg
  where
    msg = T.intercalate "\n"
      $ case ps of
        [] -> fatal "What property is causing this error???"
        [p] ->
          [ "Property " <> tshow p <> " can only be used for relations where",
            "  source and target are equal."
          ]
        _ ->
          [ "Properties " <> showAnd <> " can only be used for relations where",
            "  source and target are equal."
          ]
      where
        showAnd = commaEng "and" (map tshow ps)

mkMultipleInterfaceError :: Text -> Interface -> [Interface] -> CtxError
mkMultipleInterfaceError role' ifc duplicateIfcs =
  CTXE (origin ifc)
    $ "Multiple interfaces named "
    <> fullName ifc
    <> " for role "
    <> tshow role'
    <> ":"
    <> T.intercalate "\n    " (map (tshow . origin) (ifc : duplicateIfcs))

mkInvalidCRUDError :: Origin -> Text1 -> CtxError
mkInvalidCRUDError o x = CTXE o $ "Invalid CRUD annotation. (doubles and other characters than crud are not allowed): `" <> text1ToText x <> "`."

mkCrudForRefInterfaceError :: Origin -> CtxError
mkCrudForRefInterfaceError o = CTXE o "Crud specification is not allowed in combination with a reference to an interface."

mkIncompatibleAtomValueError :: PAtomValue -> Text -> CtxError
mkIncompatibleAtomValueError pav msg =
  CTXE
    (origin pav)
    ( case msg of
        "" -> fatal "Error message must not be empty."
        _ -> msg
    )

mkInvariantViolationsError :: (Rule -> AAtomPair -> Text) -> (Rule, AAtomPairs) -> CtxError
mkInvariantViolationsError applyViolText (r, ps) =
  CTXE (origin r) violationMessage
  where
    violationMessage :: Text
    violationMessage =
      T.unlines
        $ [ if length ps == 1
              then "There is a violation of RULE " <> fullName r <> ":"
              else "There are " <> tshow (length ps) <> " violations of RULE " <> fullName r <> ":"
          ]
        <> (map ("  " <>) . listPairs 10 . toList $ ps)
    listPairs :: Int -> [AAtomPair] -> [Text]
    listPairs i xs =
      case xs of
        [] -> []
        h : tl
          | i == 0 -> ["  ... (" <> tshow (length xs) <> " more)"]
          | otherwise -> applyViolText r h : listPairs (i - 1) tl

mkInterfaceRefCycleError :: NE.NonEmpty Interface -> CtxError
mkInterfaceRefCycleError cyclicIfcs =
  CTXE (origin (NE.head cyclicIfcs))
    $ "Interfaces form a reference cycle:\n"
    <> (T.unlines . NE.toList $ fmap showIfc cyclicIfcs)
  where
    showIfc :: Interface -> Text
    showIfc i = "- " <> fullName i <> " at position " <> tshow (origin i)

mkIncompatibleInterfaceError :: Origin -> A_Concept -> A_Concept -> Name -> CtxError
mkIncompatibleInterfaceError orig expTgt refSrc ref =
  CTXE orig
    $ "Incompatible reference to interface "
    <> fullName ref
    <> ".\n   It has type "
    <> showWithAliases refSrc
    <> ", which is not comparable to the target "
    <> showWithAliases expTgt
    <> " of the term at this field."

mkInterfaceRefNarrowerError :: Origin -> Name -> Expression -> A_Concept -> CtxError
mkInterfaceRefNarrowerError refOrigin ifcName parentExpr ifcConcept =
  CTXE refOrigin
    $ "The interface "
    <> fullName ifcName
    <> " works on concept "
    <> showWithAliases ifcConcept
    <> ", which is narrower (i.e. more specific) than "
    <> showWithAliases (target parentExpr)
    <> ". Use an interface with a wider (or equal) interface-concept."

mkMultipleDefaultError :: NE.NonEmpty ViewDef -> CtxError
mkMultipleDefaultError vds =
  CTXE (origin . NE.head $ vds)
    $ "Multiple default views for concept "
    <> showWithAliases cpt
    <> ":"
    <> T.intercalate "\n    " (fmap showViewDef (NE.toList vds))
  where
    showViewDef :: ViewDef -> Text
    showViewDef vd = "VIEW " <> fullName vd <> " (at " <> tshow (origin vd) <> ")"
    cpt = case nubOrd . NE.toList . fmap vdcpt $ vds of
      [] -> fatal "There should be at least one concept found in a nonempty list of viewdefs."
      [c] -> c
      _ -> fatal "Different concepts are not acceptable in calling mkMultipleDefaultError"

mkOperatorError :: Origin -> PBinOp -> A_Concept -> TType -> CtxError
mkOperatorError orig oper cpt typ =
  CTXE orig
    $ T.intercalate
      "\n  "
      [ "Illegal use of `" <> tshow oper <> "`",
        "`" <> tshow oper <> "` is used in combination with the concept " <> tshow cpt <> ".",
        "However, " <> tshow cpt <> " is of TYPE " <> tshow typ <> ", which doesn't support " <> tshow oper <> "."
      ]

mkIncompatibleViewError :: (Named b, Named c) => P_BoxItem a -> Name -> b -> c -> CtxError
mkIncompatibleViewError objDef viewId viewRefCptStr viewCptStr =
  case objDef of
    P_BoxItemTerm {} ->
      CTXE (origin objDef)
        $ "Incompatible view annotation <"
        <> fullName viewId
        <> "> at field "
        <> maybe "without a label" tshow (obj_PlainName objDef)
        <> ":"
        <> "\nView "
        <> tshow viewId
        <> " has type "
        <> fullName viewCptStr
        <> ", which should be equal to or more general than the target "
        <> fullName viewRefCptStr
        <> " of the term at this field."
    _ -> fatal "Improper use of mkIncompatibleViewError."

mkOtherAtomInSessionError :: AAtomValue -> CtxError
mkOtherAtomInSessionError atomValue =
  CTXE OriginUnknown $ "The special concept `SESSION` cannot contain an initial population. However it is populated with `" <> showA atomValue <> "`."

mkOtherTupleInSessionError :: Relation -> AAtomPair -> CtxError
mkOtherTupleInSessionError r pr =
  CTXE OriginUnknown $ "The special concept `SESSION` cannot contain an initial population. However it is populated with `" <> showA pr <> "` by populating the relation `" <> showA r <> "`."

-- | Error for when a singleton atom value (e.g. from #"0") cannot be
--   converted to the required representation type of its concept.
mkSingletonRepresentationError :: PAtomValue -> A_Concept -> TType -> CtxError
mkSingletonRepresentationError pav cpt typ =
  CTXE (origin pav)
    $ "The target of "
    <> atomValueText pav
    <> " is "
    <> tshow cpt
    <> ", which requires representation as "
    <> T.toLower (tshow typ)
    <> ". However, "
    <> atomValueKind pav
    <> " is encountered."
  where
    atomValueText :: PAtomValue -> Text
    atomValueText v = case v of
      PSingleton _ str _ -> "\"" <> str <> "\""
      ScriptString _ str -> "\"" <> str <> "\""
      XlsxString _ str -> "\"" <> str <> "\""
      ScriptInt _ i -> tshow i
      ScriptFloat _ f -> tshow f
      XlsxDouble _ d -> tshow d
      ComnBool _ b -> tshow b
      ScriptDate _ d -> tshow d
      ScriptDateTime _ dt -> tshow dt
    atomValueKind :: PAtomValue -> Text
    atomValueKind v = case v of
      PSingleton {} -> "a singleton string"
      ScriptString {} -> "a string"
      XlsxString {} -> "a string"
      ScriptInt {} -> "an integer"
      ScriptFloat {} -> "a float"
      XlsxDouble {} -> "a number"
      ComnBool {} -> "a boolean"
      ScriptDate {} -> "a date"
      ScriptDateTime {} -> "a date/time"

mkConceptNotInSchemaError :: Origin -> Name -> Text -> CtxError
mkConceptNotInSchemaError orig cptName contextName =
  CTXE orig
    $ "Cannot compile "
    <> contextName
    <> " because "
    <> fullName cptName
    <> " does not occur in a RELATION, CLASSIFY, REPRESENT, or RULE statement."

mkRelationTooNarrowForViewError :: Origin -> Expression -> A_Concept -> CtxError
mkRelationTooNarrowForViewError orig expr viewConcept =
  CTXE orig
    $ "The expression "
    <> showA expr
    <> " in the VIEW segment on "
    <> tshow orig
    <> " has source "
    <> (showWithAliases . source) expr
    <> ", which is too specific for the VIEW concept "
    <> showWithAliases viewConcept
    <> "."

mkViewTooSpecificError :: Origin -> P_ViewDef -> Expression -> CtxError
mkViewTooSpecificError orig vd objExpr =
  CTXE orig
    $ T.intercalate "\n  "
    $ [ "The VIEW " <> tshow (name vd) <> " is defined for " <> tshow (vd_cpt vd) <> ".",
        "This is too specific for the target of " <> showA objExpr <> ", which is " <> showA (target objExpr) <> "."
      ]

mkViewIncompatibleError :: Origin -> A_Concept -> P_ViewDef -> Expression -> CtxError
mkViewIncompatibleError orig joinCpt vd objExpr =
  CTXE orig
    $ T.intercalate "\n  "
    $ [ "The VIEW " <> tshow (name vd) <> " is defined for " <> tshow (vd_cpt vd) <> ".",
        "This is incompatible with the target of " <> showA objExpr <> ", which is " <> showA (target objExpr) <> ", even though both are " <> showA joinCpt <> "."
      ]

mkViewIncomparableError :: Origin -> P_ViewDef -> Expression -> CtxError
mkViewIncomparableError orig vd objExpr =
  CTXE orig
    $ T.intercalate "\n  "
    $ [ "The VIEW " <> tshow (name vd) <> " is defined for " <> tshow (vd_cpt vd) <> ".",
        "This is unrelated to the target of " <> showA objExpr <> ", which is " <> showA (target objExpr) <> ". These concepts are in different typologies."
      ]

mkViewExpressionMismatchError :: Origin -> Expression -> A_Concept -> CtxError
mkViewExpressionMismatchError orig expr viewConcept =
  CTXE orig
    $ T.intercalate "\n  "
    $ [ "The expression in a VIEW segment has an incompatible type.",
        "Expression: " <> showA expr,
        "Expression source: " <> (showWithAliases . source) expr,
        "VIEW concept: " <> showWithAliases viewConcept,
        "The source of the expression and the VIEW concept have no ISA relationship.",
        "The expression source must be equal to or more general than the VIEW concept."
      ]

mkConstrainedExpressionTooNarrowError :: Origin -> SrcOrTgt -> Expression -> A_Concept -> CtxError
mkConstrainedExpressionTooNarrowError orig srcOrTgt expr requiredConcept =
  CTXE orig
    $ T.intercalate "\n  "
    $ [ "The " <> tshow srcOrTgt <> " expression is too narrow.",
        "Expression: " <> showA expr,
        "Expression " <> tshow srcOrTgt <> ": " <> showWithAliases actualConcept,
        "Required " <> tshow srcOrTgt <> ": " <> showWithAliases requiredConcept,
        "Atoms of type "
          <> showWithAliases requiredConcept
          <> " that are not "
          <> showWithAliases actualConcept
          <> " will be excluded.",
        "Solution: use "
          <> tshow srcOrTgt
          <> " I["
          <> fullName requiredConcept
          <> "]"
          <> " or explicitly "
          <> tshow srcOrTgt
          <> " I["
          <> fullName requiredConcept
          <> "];I["
          <> fullName actualConcept
          <> "] if you want to filter."
      ]
  where
    actualConcept = case srcOrTgt of
      Src -> source expr
      Tgt -> target expr

mkInterfaceMustBeDefinedOnObject :: P_Interface -> A_Concept -> TType -> CtxError
mkInterfaceMustBeDefinedOnObject ifc cpt tt =
  CTXE (origin ifc)
    . T.intercalate "\n  "
    $ [ "The TYPE of the concept for which an INTERFACE is defined must be OBJECT.",
        "The TYPE of the concept `" <> showWithAliases cpt <> "`, for interface `" <> fullName ifc <> "`, however is " <> tshow tt <> "."
      ]

mkSubInterfaceMustBeDefinedOnObject :: P_SubIfc TermPrim -> A_Concept -> TType -> CtxError
mkSubInterfaceMustBeDefinedOnObject x cpt tt =
  CTXE (origin x)
    . T.intercalate "\n  "
    $ [ "The TYPE of the concept for which a " <> tshow boxTemplate <> " is defined must be OBJECT.",
        "The TYPE of the concept `" <> showWithAliases cpt <> "`, for this " <> tshow boxTemplate <> ", however is " <> tshow tt <> "."
      ]
  where
    boxTemplate = btType . si_header $ x

class ErrorConcept a where
  showEC :: a -> Text

instance ErrorConcept (P_ViewD a) where
  showEC x = showP (vd_cpt x) <> " given in VIEW " <> fullName x

instance ErrorConcept P_IdentDef where
  showEC x = showP (ix_cpt x) <> " given in IDENT rule " <> fullName x

instance (AStruct a2) => ErrorConcept (SrcOrTgt, A_Concept, a2) where
  showEC (p1, c1, e1) = showEC' (p1, c1, showA e1)

showEC' :: (SrcOrTgt, A_Concept, Text) -> Text
showEC' (p1, c1, e1) = showWithAliases c1 <> " (" <> tshow p1 <> " of " <> e1 <> ")"

instance (AStruct declOrExpr, HasSignature declOrExpr) => ErrorConcept (SrcOrTgt, declOrExpr) where
  showEC (p1, e1) =
    case p1 of
      Src -> showEC' (p1, source e1, showA e1)
      Tgt -> showEC' (p1, target e1, showA e1)

instance (AStruct declOrExpr, HasSignature declOrExpr) => ErrorConcept (SrcOrTgt, Origin, declOrExpr) where
  showEC (p1, o, e1) =
    case p1 of
      Src -> showEC' (p1, source e1, showA e1 <> ", " <> showMinorOrigin o)
      Tgt -> showEC' (p1, target e1, showA e1 <> ", " <> showMinorOrigin o)

mustBeOrdered :: (ErrorConcept t1, ErrorConcept t2) => Origin -> t1 -> t2 -> Guarded a
mustBeOrdered o a b =
  Errors
    . pure
    . CTXE (origin o)
    . T.unlines
    $ [ "Type error, cannot match:",
        "  the concept " <> showEC a,
        "  and concept " <> showEC b
      ]

mustBeOrderedLst :: P_SubIfc TermPrim -> Expression -> ObjectDef -> Guarded b
mustBeOrderedLst o objExpr ojd =
  (Errors . pure . CTXE (origin o) . T.unlines)
    [ "Type error in BOX",
      "  Cannot match "
        <> (tshow . target) objExpr
        <> " (the target of "
        <> showA objExpr
        <> ") with "
        <> (showWithAliases . source . objExpression) ojd
        <> " (the source of: "
        <> (showA . objExpression) ojd
        <> " at "
        <> showMinorOrigin (origin ojd)
        <> ")."
    ]

mustBeOrderedConcLst :: Origin -> (SrcOrTgt, Expression) -> (SrcOrTgt, Expression) -> [[A_Concept]] -> Guarded (A_Concept, [A_Concept])
mustBeOrderedConcLst o (p1, e1) (p2, e2) cs =
  Errors
    . pure
    . CTXE (origin o)
    . T.unlines
    $ [ "Ambiguous type when matching: " <> tshow p1 <> " of " <> showA e1,
        " and " <> tshow p2 <> " of " <> showA e2 <> ".",
        "  The type can be " <> T.intercalate " or " (map (T.intercalate "/" . map showWithAliases) cs),
        "  None of these concepts is known to be the smallest, you may want to add an order between them."
      ]

mustBeBound :: Origin -> [(SrcOrTgt, Expression)] -> Guarded a
mustBeBound o [(p, e)] =
  Errors
    . pure
    . CTXE (origin o)
    . T.unlines
    $ [ "An ambiguity arises in type checking. Be more specific by binding the " <> tshow p <> " of the term",
        "  " <> showA e <> ".",
        "  You could add more types inside the term, or just write",
        "  " <> writeBind e <> "."
      ]
mustBeBound o lst =
  Errors
    . pure
    . CTXE (origin o)
    . T.unlines
    $ [ "An ambiguity arises in type checking. Be more specific in the terms ",
        "  " <> T.intercalate " and " (map (showA . snd) lst) <> ".",
        "  You could add more types inside the term, or write:"
      ]
    <> ["  " <> writeBind e | (_, e) <- lst]

mustBeValidName :: Origin -> Text -> Guarded Name
mustBeValidName orig t1 =
  Errors
    . pure
    . CTXE orig
    . T.unlines
    $ [ "A single word is expected as name, which must start with a letter and may contain only alphanumerical letters and digits.",
        "  the following was found: `" <> tshow t1 <> "`."
      ]

writeBind :: Expression -> Text
writeBind (ECpl e) =
  "(" <> showA (EDcV (sign e)) <> " - " <> showA e <> ")"
writeBind e =
  "(" <> showA e <> ") /\\ " <> showA (EDcV (sign e))

lexerWarning2Warning :: LexerWarning -> Warning
lexerWarning2Warning (LexerWarning a b) =
  Warning (FileLoc a "") (T.intercalate "\n" . fmap T.pack $ showLexerWarningInfo b)

mkBoxRowsnhWarning :: Origin -> Warning
mkBoxRowsnhWarning orig =
  Warning orig
    $ T.intercalate
      "\n   "
      [ "The common use of BOX <ROWSNH> has become obsolete. It was used to be able",
        "to have rows without header.",
        "In that case, please use BOX <FORM hideLabels> for this purpose.",
        "If you still want to use this class for some reason, you have to provide",
        "the ROWSNH.html template youself. Failing to do so will cause an error when you",
        "generate your prototype."
      ]

mkNoBoxItemsWarning :: Origin -> Warning
mkNoBoxItemsWarning orig =
  Warning orig
    $ T.intercalate
      "\n    "
      [ "This list of BOX-items is empty."
      ]

mkUnusedInclusionWarning :: Origin -> Text -> Text -> Warning
mkUnusedInclusionWarning orig includer included =
  Warning orig
    $ T.intercalate
      "\n  "
      [ "The context " <> includer <> " includes the context " <> included <> " and refers to nothing in it.",
        "You can leave the inclusion out."
      ]

-- | A name whose prefix is the name of the context in which it stands refers to a thing of that context,
--   which the name without the prefix refers to as well.
mkOwnPrefixWarning :: Origin -> Text -> Text -> Text -> Warning
mkOwnPrefixWarning orig ctx full plain =
  Warning orig
    $ T.intercalate
      "\n  "
      [ "The name " <> full <> " refers to the context " <> ctx <> " itself, in which it stands.",
        "The prefix " <> ctx <> " is superfluous, so you can write " <> plain <> "."
      ]

-- | A context that shares its database with the context that installs it has no application of its own,
--   so its interfaces are not generated.
mkNoApplicationWarning :: Origin -> Text -> Text -> Text -> [Text] -> Warning
mkNoApplicationWarning orig ctx db root ifcs =
  Warning orig
    $ T.intercalate
      "\n  "
      [ "The context " <> ctx <> " lands on the database " <> db <> " together with " <> root <> ", which includes it, so it has no application of its own.",
        "Its interfaces are not generated: " <> T.intercalate ", " ifcs <> ".",
        "Give " <> ctx <> " a database of its own with NAMED if it needs an application."
      ]

-- | A script that defines the concept VIOL_r of a process rule r itself means the violation type of that rule.
mkViolationTypeWarning :: Origin -> Text -> Text -> Warning
mkViolationTypeWarning orig cpt rule =
  Warning orig
    $ "The concept "
    <> cpt
    <> " holds the violations of the rule "
    <> rule
    <> ": it is the violation type of that rule, with the components SRC and TGT."

-- | A rule that no role maintains, while no interface shows its violations.
mkViolationsShownToNobodyWarning :: Origin -> Text -> Text -> Warning
mkViolationsShownToNobodyWarning orig rule cpt =
  Warning
    orig
    ( "No role maintains the rule "
        <> rule
        <> " and no interface shows its violations, so no user gets to see them."
        <> " A user sees a violation in an interface whose term, or the term of one of its fields, has the concept "
        <> cpt
        <> " or Violation as its target."
    )

mkTurtleWarning :: Origin -> [Text] -> Warning
mkTurtleWarning orig msg =
  Warning orig (T.unlines msg)

mkCrudWarning :: P_Cruds -> [Text] -> Warning
mkCrudWarning (P_Cruds o _) msg = Warning o (T.unlines msg)

-- | Under @--derived-views@ a derived relation stays a stored table for a reason (issue #1744).
mkDerivedRelationStoredWarning :: Origin -> Text -> Text -> Warning
mkDerivedRelationStoredWarning orig rel reason =
  Warning orig
    $ "The derived relation "
    <> rel
    <> " stays a stored table, maintained by the ExecEngine, because "
    <> reason
    <> "."

-- | A view whose definition holds a Kleene closure recomputes the whole closure at every use (issue #1744).
mkDerivedViewClosureWarning :: Origin -> Text -> Warning
mkDerivedViewClosureWarning orig rel =
  Warning orig
    $ T.intercalate
      "\n  "
      [ "The derived relation " <> rel <> " is a view whose definition holds a closure (* or +).",
        "The database recomputes the whole closure every time a query reads the view.",
        "Name the relation in --materialize to keep it stored, if that costs less."
      ]

-- | Something in the script writes to a derived relation that is a view (issue #1744).
mkDerivedViewWriteWarning :: Origin -> Text -> Text -> Warning
mkDerivedViewWriteWarning orig rel what =
  Warning orig
    $ T.intercalate
      "\n  "
      [ what <> " writes to the derived relation " <> rel <> ", which is a view under --derived-views.",
        "A view cannot be written: the prototype refuses the write, or the database does.",
        "Name the relation in --materialize to keep it a stored table, or take the write away."
      ]

mkUnusedCptDefWarning :: AConceptDef -> Warning
mkUnusedCptDefWarning cptDef =
  Warning (origin cptDef) $ "The concept '" <> fullName cptDef <> "' is not used in any relation."

-- | Warning emitted by the Stage-1 oscillation-risk analysis
--   ('Ampersand.FSpec.Oscillation'). It names the ExecEngine rules that form a
--   cycle through a non-monotone (delete/merge) edge, and the opposing writes on
--   which they collide — the static twin of the runtime's
--   /Maximum reruns exceeded. Rules fixed in last run: .../ message.
mkOscillationWarning ::
  -- | Origin to attach the warning to (a rule in the cycle)
  Origin ->
  -- | The names of the automated rules in the cycle
  [Text] ->
  Warning
mkOscillationWarning orig ruleNames =
  Warning orig
    . T.intercalate "\n    "
    $ [ "Oscillation risk: the ExecEngine rules "
          <> T.intercalate ", " ruleNames
          <> " can keep undoing each other's repairs, so on some populations the",
        "ExecEngine never settles and aborts with \"Maximum reruns exceeded\".",
        "See https://ampersandtarski.github.io/ampersand/guides/oscillations"
      ]

-- | Warning emitted when the SQL generator will produce a query that computes
--   a Cartesian product. The warning shows the rule (or interface) it occurs in,
--   plus the offending subexpression, both rendered with showP (via
--   'aExpression2pTermPrim') so they appear in the same notation the user wrote.
--
--   When @--verbose@ is active the caller passes a 'Just' for the
--   'verboseExtras' argument, containing
--
--     * the normalized expression that will actually be handed to
--       'selectExpr' (the SQL generator)
--     * a human-readable rendering of the generated SQL statement
--
--   so the user can see how their term is transformed in three steps
--   (term2Expr ▸ conjNF ▸ selectExpr).
mkCartesianProductWarning ::
  -- | Origin of the rule/object containing the offending expression
  Origin ->
  -- | Description of the context (e.g. "RULE foo" or "INTERFACE bar")
  Text ->
  -- | The original term, as written by the user, before type checking
  Text ->
  -- | The complete (original) expression (output of term2Expr)
  Expression ->
  -- | The offending subexpression that forces a Cartesian product
  Expression ->
  -- | When --verbose: (normalized expression, pretty SQL)
  Maybe (Expression, Text) ->
  Warning
mkCartesianProductWarning orig context originalTerm fullExpr offending verboseExtras =
  Warning orig
    $ T.intercalate "\n    " (basicLines <> tipLines)
    <> case verboseExtras of
      Nothing -> ""
      Just (normalized, sql) ->
        "\n    " <> T.intercalate "\n    " (verboseLines normalized sql)
  where
    basicLines =
      [ "SQL will compute a Cartesian product for " <> context,
        "Term: " <> originalTerm,
        "Term (after type checking): " <> (showP . aExpression2pTermPrim) fullExpr
        -- , "(reason: " <> _reasonFor offending <> ")"
      ]
    -- Pattern-specific advice.  Currently only one situation is recognised:
    -- a V at the tail of an ECps-chain on the RHS of an inclusion, used as a
    -- type bridge.  In that case the rule can usually be reformulated on an
    -- endo-relation, which removes the cross join.
    tipLines = case (offending, fullExpr) of
      (EDcV _, EInc (_lhs, rhs))
        | endsInV rhs ->
            [ "tip: the V[A*B] sits at the tail of the right-hand side as a",
              "     type bridge.  Try reformulating the rule on type A*A, e.g.",
              "         (I[A] /\\ lhs;lhs~) |- r;r~",
              "     where r;r~ replaces the prefix that precedes the V."
            ]
      _ -> []
    verboseLines normalized _sql =
      [ "--- verbose ---",
        "Normalized (as offered to selectExpr):",
        "  " <> (showP . aExpression2pTermPrim) normalized
        -- , "Generated SQL:"
      ]
    -- <> map ("  " <>) (T.lines sql)
    _reasonFor e = case e of
      EDcV _ -> "V[A*B] generates a cross join of two concept tables"
      EPrd _ -> "the cartesian product operator (#) is rewritten to l;V;r, which uses V"
      ECpl _ -> "computing the complement requires the full domain V, hence a cross join"
      ERrs _ -> "the right residual (\\) generates a cross join of two concept tables"
      ELrs _ -> "the left residual (/) is rewritten via the right residual, which uses a cross join"
      EDia _ -> "the diamond (<>) is rewritten using residuals, which use cross joins"
      ERad _ -> "relative addition (!) is rewritten using complement/residuals, which use cross joins"
      _ -> "this construct introduces a cross join in SQL"
    -- \| True when the expression is an ECps-chain whose right-most leaf is V.
    --   Recurses to the right because ECps is right-associative in Ampersand.
    endsInV :: Expression -> Bool
    endsInV (ECps (_, r)) = endsInV r
    endsInV (EBrk e) = endsInV e
    endsInV (EDcV _) = True
    endsInV _ = False

-- | Warn about a conjunct whose violation query must compute a Cartesian
--   product of two concept tables: its violation term contains a complement
--   that has no complement-free sibling ("anchor") in the same intersection,
--   so the anchored rewrite (issue #562) cannot turn it into an anti-join.
--   Evaluating such a rule enumerates all source*target candidate pairs on
--   every affected transaction.
mkUnavoidableCartesianProductWarning ::
  -- | Origin of (the first of) the rule(s) this conjunct maintains
  Origin ->
  -- | Names of the rules this conjunct maintains
  NE.NonEmpty Text ->
  -- | The violation term as offered to the SQL generator, pretty printed
  Text ->
  Warning
mkUnavoidableCartesianProductWarning orig ruleNames term =
  Warning orig
    $ T.intercalate
      "\n    "
      [ "The violations of " <> rules <> " are computed with a Cartesian product of two",
        "concept tables: a complement (-) in the violation term has no complement-free",
        "term in the same intersection to bound it, so every evaluation enumerates all",
        "source*target candidate pairs.",
        "Violation term: " <> term,
        "A bounding (positive) term in the rule keeps the query proportional to the",
        "population of that term."
      ]
  where
    rules = case ruleNames of
      nm NE.:| [] -> "RULE " <> nm
      nms -> "RULES " <> T.intercalate ", " (NE.toList nms)

mkCaseProblemWarning :: (Typeable a, Named a) => a -> a -> Warning
mkCaseProblemWarning x y =
  Warning OriginUnknown
    $ T.intercalate
      "\n    "
      [ "Ampersand is case sensitive. you might have meant that the following are equal:",
        tshow (typeOf x) <> " `" <> fullName x <> "` and `" <> fullName y <> "`."
      ]

mkOrphanedRepresentWarning :: P_Representation -> Warning
mkOrphanedRepresentWarning (Repr orig cpts _) =
  Warning orig
    $ "REPRESENT statement references undefined concept(s): "
    <> T.intercalate ", " (map fullName (NE.toList cpts))
    <> ". This statement will be ignored."

-- | The components of one product type have different names, because a component is addressed by its name.
mkDuplicateComponentError :: Origin -> Name -> NE.NonEmpty Name -> Guarded a
mkDuplicateComponentError orig cpt nms =
  Errors
    . pure
    . CTXE orig
    $ "The product type "
    <> fullName cpt
    <> " has more than one component with the name "
    <> T.intercalate ", " (map fullName (NE.toList nms))
    <> ".\n  Every component of a product type has a name of its own."

-- | A product type has one list of components, because the list says what identifies an atom.
mkMultipleComponentListsError :: Name -> NE.NonEmpty Origin -> CtxError
mkMultipleComponentListsError cpt origs =
  CTXE (NE.head origs)
    $ "The concept "
    <> fullName cpt
    <> " has more than one list of components, at:"
    <> T.concat ["\n    " <> tshow o | o <- NE.toList origs]
    <> "\n  A product type has one list of components. Other CONCEPT statements for it state no list."

mkGenericParserError :: Origin -> Text -> Guarded a
mkGenericParserError orig msg = Errors . pure $ CTXE orig msg

mkParserStateWarning :: Origin -> Text -> Warning
mkParserStateWarning = Warning

addWarning :: Warning -> Guarded a -> Guarded a
addWarning _ (Errors a) = Errors a
addWarning w (Checked a ws) = Checked a (ws <> [w])

addWarnings :: [Warning] -> Guarded a -> Guarded a
addWarnings ws ga =
  case ga of
    Checked a ws' -> Checked a (ws <> ws')
    Errors a -> Errors a

-- Shorthand for working with Guarded in a monad
whenCheckedM :: (Monad m) => m (Guarded a) -> (a -> m (Guarded b)) -> m (Guarded b)
whenCheckedM ioGA fIOGB =
  do
    gA <- ioGA
    case gA of
      Errors err -> return $ Errors err
      Checked a ws1 -> do
        gb <- fIOGB a
        return $ addWarnings ws1 gb

showFullOrig :: Origin -> Text
showFullOrig (FileLoc (FilePos filename line column) t) =
  "Error at symbol "
    <> t
    <> " in file "
    <> T.pack filename
    <> " at line "
    <> tshow line
    <> " : "
    <> tshow column
showFullOrig x = tshow x

showMinorOrigin :: Origin -> Text
showMinorOrigin (FileLoc (FilePos _ line column) _) = "line " <> tshow line <> " : " <> tshow column
showMinorOrigin v = tshow v
