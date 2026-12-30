{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TupleSections #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Ampersand.ADL1.PrettyPrinters (Pretty (..), prettyPrint, prettyPrintQualified) where

import Ampersand.Basics hiding (view, (<$>))
import Ampersand.Core.ParseTree
import Data.List (nub)
import RIO.Char (toUpper)
import qualified RIO.List as L
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T
import qualified RIO.Text.Partial as Partial (replace)
import Text.PrettyPrint.Leijen

prettyPrint :: (Pretty a) => a -> Text
prettyPrint x = T.pack $ displayS (renderPretty rfrac col_width doc) ""
  where
    col_width = 120
    rfrac = 0.4
    doc = pretty x

(<~>) :: (Pretty b) => Doc -> b -> Doc
(<~>) a b = a <+> pretty b

(<+\>) :: Doc -> Doc -> Doc
(<+\>) a b = a <$$> b

(<~\>) :: (Pretty b) => Doc -> b -> Doc
(<~\>) a b = a <+\> pretty b

perline :: (Pretty a) => [a] -> Doc
perline = vsep . map pretty

quote :: Text -> Doc
quote = text . show

quotePurpose :: Text -> Doc
quotePurpose p = text "{+" </> escapeExpl p </> text "+}"
  where
    escapeExpl = text . T.unpack . escapeCommentStart . escapeLineComment . escapeExplEnd
    escapeCommentStart = escape "{-"
    escapeLineComment = escape "--"
    escapeExplEnd = escape "+}"
    escape x = replace' x (T.intersperse ' ' x)
    replace' :: Text -> Text -> Text -> Text
    replace' needle replacement haystack
      | T.null needle = fatal "Empty needle."
      | otherwise -- replace is now safe to use, because we have a non-empty needle
        =
          Partial.replace needle replacement haystack

prettyhsep :: (Pretty a) => [a] -> Doc
prettyhsep = hsep . map pretty

commas :: [Doc] -> Doc
commas = encloseSep empty empty comma

listOf :: (Pretty a) => [a] -> Doc
listOf = commas . map pretty

listOfBy :: (a -> Doc) -> [a] -> Doc
listOfBy fun = commas . map fun

listOf1 :: (Pretty a) => NE.NonEmpty a -> Doc
listOf1 = listOf . NE.toList

separate :: (Pretty a) => Text -> [a] -> Doc
separate d xs = encloseSep empty empty ((text . T.unpack) d) $ map pretty xs

-- | The name of a relation or a view as a script writes it.
--   A name in a name space of a script is printed in full, so that the printed script
--   denotes the same relation when it is parsed again.
--   A name in a name space of the Ampersand system (such as PrototypeContext) is printed
--   without it, as it always was: the terms that the compiler prints into generated files
--   stay the same for existing scripts.
printedName :: Name -> Text
printedName nm
  | isReservedName nm = localNameOf nm
  | otherwise = fullName nm

instance Pretty Name where
  pretty = text . T.unpack . fullName

instance Pretty Label where
  pretty (Label x) = text "LABEL" <~> (text . T.unpack . tshow) x

instance Pretty P_Context where
  pretty (PCtx nm lbl _ lang markup pats rs ds cs ks rrules risas reprs vs gs ifcs ps pops metas enfs) =
    text "CONTEXT"
      <~> nm
      <~> lbl
      <~> lang
      <~> markup
      <+\> inScriptOrder
        [ elements metas,
          elements ps,
          elements pats,
          elements rs,
          elements (groupedRelations ds),
          elements cs,
          elements ks,
          elements rrules,
          elements risas,
          elements reprs,
          elements vs,
          elements gs,
          elements pops,
          elements enfs
        ]
      <+\> text "ENDCONTEXT"
      -- Since Ampersand 6 an interface stands outside every CONTEXT block, in the short form that declares it and uses it on this context.
      <+\> inScriptOrder [[(origin ifc, prettyUse nm ifc) | ifc <- ifcs]]

-- | The elements of a context or a pattern, each with its origin and its text.
elements :: (Traced a, Pretty a) => [a] -> [(Origin, Doc)]
elements xs = [(origin x, pretty x) | x <- xs]

-- | The elements of a context or a pattern in the order of their places in the script, across their kinds,
--   so that a script comes back in the order in which it was written.
--   The kinds come in the order of the list, and an element keeps its place in its kind
--   when it has no sort key, such as an element of an Atlas without a place: those come after the others.
--   The places compare by their sort keys ('sortKeyIn'), so that a place that an Atlas gave an element can lie between two places in a file.
--   The files of the elements rank as 'originFiles' ranks them.
inScriptOrder :: [[(Origin, Doc)]] -> Doc
inScriptOrder kinds = vsep (map snd (L.sortOn (place . fst) items))
  where
    items = concat kinds
    files = originFiles (map fst items)
    place :: Origin -> (Int, Text)
    place o = maybe (1, "") (0,) (sortKeyIn files o)

-- | The declaration of an interface together with its use on a context, in the short form @INTERFACE i ON Ctx FOR Role : term box@.
--   It stands for the declaration @INTERFACE i : term box@ followed by the use @INTERFACE i ON Ctx FOR Role@.
prettyUse :: Name -> P_Interface -> Doc
prettyUse ctx (P_Ifc isAPI isTransactional nm lbl roles obj _ _) =
  text (if isTransactional then "TRANSACTIONAL " else "")
    <> text (if isAPI then "API " else "INTERFACE ")
      <~> nm
      <~> lbl
    <+> text "ON"
      <~> ctx
    <+> (if null roles then empty else text "FOR" <+> listOf roles)
    <+> text ":"
      <~> pretty (obj_term obj)
    <+> maybe empty pretty (obj_crud obj)
    <+> prettyObject InterfaceKind obj

-- | Many relations with few sources, as in a data analysis, are grouped per source when they have no place in a file.
groupedRelations :: [P_Relation] -> [P_Relation]
groupedRelations ds =
  if length ds > 4 * length (nub (map src ds))
    then [d | s <- nub (map src ds), d <- ds, src d == s]
    else ds
  where
    src = pSrc . dec_sign

instance Pretty MetaData where
  pretty (MetaData _ nm val) =
    text "META" <+> quote (text1ToText nm) <+> quote val

-- | A role is written after ROLE and a service after SERVICE, so a statement that has both becomes two.
instance Pretty P_RoleRule where
  pretty (Maintain _ roles rules placement signal) =
    vsep
      ( [ if signal && keyword == "ROLE"
            then vsep [text "SIGNAL" <+> pretty rule <+> text "TO ROLE" <+> listOf1 rs | rule <- NE.toList rules]
            else text keyword <+> listOf1 rs <+> text "MAINTAINS" <+> commas (NE.toList . fmap pretty $ rules)
          | (keyword, Just rs) <-
              [ ("ROLE" :: String, NE.nonEmpty (filter (not . rlIsService) roles)),
                ("SERVICE", NE.nonEmpty (filter rlIsService roles))
              ]
        ]
          <> [text "SIGNAL" <+> pretty rule <+> text "TO" <+> pretty t | Just t <- [placement], rule <- NE.toList rules]
      )

instance Pretty P_RoleIsa where
  pretty (P_RoleIsa _ specs gen) =
    text "ROLE" <+> listOf1 specs <+> text "ISA" <~> gen

-- | Every operand that is itself a combination of roles gets brackets, so the printed term parses back to the same term.
instance Pretty RoleTerm where
  pretty t = case t of
    RoleAtom r -> pretty r
    RoleUnion a b -> operand a <+> text "\\/" <+> operand b
    RoleIsect a b -> operand a <+> text "/\\" <+> operand b
    RoleDiff a b -> operand a <+> text "-" <+> operand b
    where
      operand x@(RoleAtom _) = pretty x
      operand x = parens (pretty x)

-- | Whether a role is a service shows in the statement around it (ROLE or SERVICE), not in the role itself.
instance Pretty Role where
  pretty (Role _ nm lbl _) = maybe (pretty nm) ((pretty nm <+>) . pretty) lbl

instance Pretty P_Pattern where
  pretty (P_Pat _ nm lbl rls gns dcs rruls risas reprs cds ids vds xps pop _ enfs) =
    text "PATTERN"
      <~> nm
      <~> lbl
      <+\> inScriptOrder
        [ elements rls,
          elements gns,
          elements dcs,
          elements rruls,
          elements risas,
          elements reprs,
          elements cds,
          elements ids,
          elements vds,
          elements xps,
          elements pop,
          elements enfs
        ]
      <+\> text "ENDPATTERN"

instance Pretty P_Relation where
  pretty (P_Relation nm sign lbl prps dflts pragma mean records _) =
    text "RELATION"
      <+> (text . T.unpack . printedName) nm
      <> pretty sign <~> lbl
      <+> props
      <> maybe empty (\t -> text " RECORDS" <+> pretty t) records
      <+> defaults
      <> maybe empty (\p -> empty <+\> pretty p) pragma
      <> (if null mean then empty else empty <+\> prettyhsep mean)
    where
      props
        | null prps = empty
        | otherwise = pretty $ Set.toList prps
      -- PRAGMA and MEANING follow DEFAULT, as in the parser, and stand also without it.
      defaults
        | null dflts = empty
        | otherwise = text "DEFAULT" <+\> (hsep . map pretty) dflts

instance Pretty Pragma where
  pretty (Pragma _ l m r) = text "PRAGMA" <+> hsep (map quote [l, m, r])

instance (Pretty a) => Pretty (Term a) where
  pretty p = case p of
    Prim a -> pretty a
    -- level 0 (rule)
    PEqu _ t1 t2 -> two t1 t2 "="
    PInc _ t1 t2 -> two t1 t2 " |- "
    -- level 1
    PIsc _ t1 t2 -> two t1 t2 "/\\"
    PUni _ t1 t2 -> two t1 t2 "\\/"
    -- level 2
    PDif _ t1 t2 -> two t1 t2 "-"
    -- level 3
    PLrs _ t1 t2 -> two t1 t2 "/"
    PRrs _ t1 t2 -> two t1 t2 "\\"
    PDia _ t1 t2 -> two t1 t2 "<>"
    -- level 4
    PCps _ t1 t2 -> two t1 t2 ";"
    PRad _ t1 t2 -> two t1 t2 "!"
    PPrd _ t1 t2 -> two t1 t2 "#"
    -- level 5
    PKl0 _ t -> post t "*"
    PKl1 _ t -> post t "+"
    PKl2 _ t -> post t "%"
    PFlp _ t -> post t "~"
    PCpl _ t -> pre t " -" -- a double dash can happen when combined with PDif, therefore the extra space
    -- level 6
    PBrk _ t -> parens $ pretty t
    where
      post t op = pretty t <> text op
      pre t op = text op <> pretty t
      two t1 t2 op = pretty t1 <> text op <> pretty t2

instance Pretty TermPrim where
  pretty p = case p of
    PI _ -> text "I"
    Pid _ cpt -> text "I[" <> pretty cpt <> text "]"
    PBin _ oper -> pretty oper
    PBind _ oper cpt -> pretty oper <> text "[" <> pretty cpt <> text "]"
    Patm _ val mCpt ->
      pretty val <> case mCpt of
        Nothing -> empty
        Just concept -> text "[" <> pretty concept <> text "]"
    PVee _ -> text "V"
    Pfull _ s1 s2 -> text "V" <~> P_Sign s1 s2
    PNamedR rel -> pretty rel
    PFlipped t -> pretty t <> text "~"

-- | A term as the parser reads it back: a relation keeps its name space, also a reserved one such as PrototypeContext,
--   which 'prettyPrint' leaves out for the files that the compiler generates (see 'printedName').
--   The compiler prints a term this way into script text that it parses again (issue #1807).
prettyPrintQualified :: Term TermPrim -> Text
prettyPrintQualified = prettyPrint . fmap Qualified

newtype Qualified = Qualified TermPrim

instance Pretty Qualified where
  pretty (Qualified prim) = case prim of
    PNamedR (PNamedRel _ nm mpSign) -> (text . T.unpack . fullName) nm <> maybe empty pretty mpSign
    PFlipped t -> pretty (Qualified t) <> text "~"
    _ -> pretty prim

instance Pretty PBinOp where
  pretty p = case p of
    LessThan -> text "<"
    LessThanOrEqual -> text "<="
    GreaterThan -> text ">"
    GreaterThanOrEqual -> text ">="

instance Pretty P_NamedRel where
  pretty (PNamedRel _ str mpSign) =
    case mpSign of -- This case statement prevents a space at the right side of the relation name.
      Nothing -> (text . T.unpack . printedName) str
      Just sgn -> (text . T.unpack . printedName) str <> pretty sgn

instance Pretty (PairView TermPrim) where
  pretty (PairView ss) = text "VIOLATION" <+> parens (listOf1 ss)

instance Pretty (PairView (Term TermPrim)) where
  pretty (PairView ss) = text "VIOLATION" <+> parens (listOf1 ss)

instance Pretty (PairViewSegment TermPrim) where
  pretty (PairViewText _ str) = text "TXT" <+> quote str
  pretty (PairViewExp _ srcTgt term) = pretty srcTgt <~> term

instance Pretty (PairViewSegment (Term TermPrim)) where
  pretty (PairViewText _ str) = text "TXT" <+> quote str
  pretty (PairViewExp _ srcTgt term) = pretty srcTgt <~> term

instance Pretty SrcOrTgt where
  pretty = text . map toUpper . show

instance Pretty (P_Rule TermPrim) where
  pretty (P_Rule _ nm lbl expr mean msg viol) =
    text "RULE"
      <+> pretty nm
      <+> pretty lbl
      <+> text ":"
        <~> expr
        <+\> perline mean
        <+\> perline msg
        <~\> viol

instance Pretty (P_Enforce TermPrim) where
  pretty (P_Enforce _ mNm lbl rel flipped op expr) =
    text "ENFORCE"
      <+> maybe empty (\nm -> pretty nm <+> pretty lbl <+> text ":") mNm
      <+> pretty rel
      <+> (if flipped then text "~" else empty)
      <+> pretty op
        <~> expr

instance Pretty EnforceOperator where
  pretty op = case op of
    IsSuperSet _ -> text ">:"
    IsSubSet _ -> text ":<"
    IsSameSet _ -> text ":="

instance Pretty PConceptDef where
  pretty (PConceptDef _ nm lbl def mean _ comps) -- from, the argument before the components, is not used in the parser
    =
    text "CONCEPT" <~> nm <~> lbl
      <+> maybe empty (\cs -> parens (commas (map pretty cs))) comps
      <+> definition
        <+\> perline mean
    where
      -- A product type needs no definition, so an empty one is not written.
      definition = case (comps, def) of
        (Just _, PCDDefLegacy "" "") -> empty
        (Just _, PCDDefNew (PMeaning markup)) | T.null (T.strip (mString markup)) -> empty
        _ -> pretty def

instance Pretty P_Component where
  pretty (P_Component _ nm tgt) = pretty nm <+> text ":" <+> pretty tgt

instance Pretty PCDDef where
  pretty (PCDDefNew mean) = pretty mean
  pretty (PCDDefLegacy def ref) = quote def <+> maybeText ("[" <> ref <> "]")
    where
      maybeText txt =
        if T.null txt
          then empty
          else quote txt

instance Pretty P_Population where
  pretty p = case p of
    P_RelPopu _ _ _ nrel cs -> text "POPULATION" <+> pretty nrel <+> text "CONTAINS" <+> contents cs
    P_CptPopu _ cpt ps -> text "POPULATION" <+> pretty cpt <+> text "CONTAINS" <+> pretty ps
    where
      contents = list . map pretty

instance Pretty P_Representation where
  pretty (Repr _ cs tt) = text "REPRESENT" <+> listOf1 cs <~> text "TYPE" <+> pretty tt

instance Pretty TType where
  pretty = text . show

-- | The declaration of an interface, without its roles: those belong to its use (see 'prettyUse').
instance Pretty P_Interface where
  pretty (P_Ifc isAPI isTransactional nm lbl _ obj _ _) =
    text (if isTransactional then "TRANSACTIONAL " else "")
      <> text (if isAPI then "API " else "INTERFACE ")
        <~> nm
        <~> lbl
      <+> interfaceExpression
      <+> crud (obj_crud obj)
      <+> prettyObject InterfaceKind obj
    where
      interfaceExpression = text ":" <~> pretty (obj_term obj)
      crud Nothing = empty
      crud (Just cruds) = pretty cruds

prettyObject :: ObjectKind -> P_BoxItem TermPrim -> Doc
prettyObject objectKind obj =
  labelPart
    <+> ( case obj of
            (P_BoxItemTerm _ _ _ ctx mCrud mView msub) -> case objectKind of
              InterfaceKind -> view mView <$> pretty msub
              SubInterfaceKind _ -> pretty ctx <+> crud mCrud <+> view mView <$> pretty msub
              IdentSegmentKind -> pretty ctx <+> crud mCrud <+> view mView <$> pretty msub
              ViewSegmentKind -> pretty ctx <+> view mView
            (P_BxTxt _ _ str) ->
              text "TXT" <+> quote str
        )
  where
    -- Don't output label for interfaces (it's already at the interface level)
    labelPart = case objectKind of
      InterfaceKind -> empty
      _ -> maybeQuoteLabel (obj_PlainName obj)
    crud Nothing = empty
    crud (Just cruds) = pretty cruds
    view :: Maybe Name -> Doc
    view Nothing = empty
    view (Just v) = (text . T.unpack) ("<" <> printedName v <> ">")
    maybeQuoteLabel :: Maybe Text1 -> Doc
    maybeQuoteLabel lbl =
      case lbl of
        Nothing -> mempty
        Just t -> case T.words (text1ToText t) of
          [] -> mempty
          [word] -> quote word <> text ":" -- quote just to be safe. Otherwise we have to deal with exceptions.
          _ -> quote (text1ToText t) <> text ":"

instance Pretty P_Cruds where
  pretty (P_Cruds _ str) = (text . T.unpack . text1ToText) str

instance Pretty (P_SubIfc TermPrim) where
  pretty p = case p of
    P_Box _ c bs -> boxSpec c <+> text "[" <> listOfBy (prettyObject (SubInterfaceKind 2)) bs <> text "]"
    P_InterfaceRef _ isLink nm -> text ((if isLink then "LINKTO " else "") ++ "INTERFACE") <~> nm
    where
      boxSpec :: HTMLtemplateCall -> Doc
      boxSpec x = text "BOX " <+> encloseSep (text " <") (text "> ") (text " ") items
        where
          items = (text . T.unpack . text1ToText . btType $ x) : (map prettyKey . btKeys $ x)
          prettyKey :: TemplateKeyValue -> Doc
          prettyKey kv =
            (text . T.unpack . text1ToText . tkkey $ kv)
              <+> ( case tkval kv of
                      Nothing -> mempty
                      Just t -> text " = " <+> (text . show $ t)
                  )

instance Pretty (P_IdentDf TermPrim) where
  pretty (P_Id _ nm lbl cpt ats) =
    text "IDENT" <~> nm <~> lbl <+> text ":" <~> cpt <+> parens (listOf1 ats)

instance Pretty P_ViewDef where
  pretty (P_Vd _ nm lbl cpt isDefault html ats) =
    -- improved syntax. Legacy syntax must not be used here anymore.
    text "VIEW" <~> nm <~> lbl
      <+> text ":"
        <~> cpt
      <+> (if isDefault then text "DEFAULT" else empty)
      <+> braces (listOf ats)
        <~> html
      <+> text "ENDVIEW"

instance Pretty ViewHtmlTemplate where
  pretty (ViewHtmlTemplateFile file) = text "HTML" <+> text "TEMPLATE" <+> quote (T.pack file)

instance Pretty (P_ViewSegment TermPrim) where
  pretty (P_ViewSegment mlab _ pl) =
    ( case mlab of
        Nothing -> empty
        Just str -> (text . T.unpack . tshow . text1ToText $ str) <+> text ":"
    )
      <~> pretty pl

instance Pretty (P_ViewSegmtPayLoad TermPrim) where
  pretty (P_ViewExp expr) = pretty expr
  pretty (P_ViewText txt) = text "TXT" <+> quote txt

instance Pretty PPurpose where
  pretty (PPurpose _ obj markup refIds) =
    text "PURPOSE" <~> obj <~> lang
      <+> refs refIds
        <+\> quotePurpose (mString markup)
    where
      lang = mFormat markup
      refs rs =
        if null rs
          then empty
          else text "REF" <+> quote (T.intercalate "; " rs)

instance Pretty PRef2Obj where
  pretty p = case p of
    PRef2ConceptDef nm -> text "CONCEPT" <~> nm
    PRef2Relation namedRel -> text "RELATION" <~> namedRel
    PRef2Rule nm -> text "RULE" <~> nm
    PRef2IdentityDef nm -> text "IDENT" <~> nm
    PRef2ViewDef nm -> text "VIEW" <~> nm
    PRef2Pattern nm -> text "PATTERN" <~> nm
    PRef2Interface nm -> text "INTERFACE" <~> nm
    PRef2Context nm -> text "CONTEXT" <~> nm
    PRef2Enforce nm -> text "ENFORCE" <~> nm
    PRef2Role nm -> text "ROLE" <~> nm

instance Pretty PMeaning where
  pretty (PMeaning markup) = text "MEANING" <~> markup

instance Pretty PMessage where
  pretty (PMessage markup) = text "MESSAGE" <~> markup

instance Pretty P_Concept where
  pretty (PCpt nm) = pretty nm
  pretty P_ONE = text "ONE"

instance Pretty P_Sign where
  pretty (P_Sign src tgt) = brackets (pretty src <> text "*" <> pretty tgt)

instance Pretty PClassify where
  pretty p =
    case p of
      PClassify _ spc gen isUnion ->
        text "CLASSIFY"
          <+> pretty spc
          <+> ( case (isUnion, NE.length gen, NE.filter (spc /=) gen) of
                  (True, _, _) -> text "IS" <+> separate "\\/" (NE.toList gen)
                  (_, 2, [x]) -> text "ISA" <~> x
                  _ -> text "IS" <+> separate "/\\" (NE.toList gen)
              )

instance Pretty Lang where
  pretty x = text "IN" <+> (text . map toUpper . show $ x)

instance Pretty P_Markup where
  pretty (P_Markup lang format str) =
    pretty lang <~> format <+\> quotePurpose str

instance Pretty PandocFormat where
  pretty = text . map toUpper . show

instance Pretty PProp where
  pretty p = case p of
    P_Uni -> text "UNI"
    P_Inj -> text "INJ"
    P_Map -> text "UNI, TOT"
    P_Sur -> text "SUR"
    P_Tot -> text "TOT"
    P_Bij -> text "INJ, SUR"
    P_Sym -> text "SYM"
    P_Asy -> text "ASY"
    P_Prop -> text "SYM, ASY"
    P_Trn -> text "TRN"
    P_Rfx -> text "RFX"
    P_Irf -> text "IRF"

-- _ -> text . map toUpper . show $ p

instance Pretty PRelationDefault where
  pretty x = case x of
    PDefAtom sOrT pav -> pretty sOrT <+> text "VALUE " <+> (cat . punctuate (text ", ") . toList $ fmap pretty pav)
    PDefEvalPHP sOrT txt -> pretty sOrT <+> text "EVALPHP " <+> text (show txt)

instance Pretty PAtomPair where
  pretty (PPair _ l r) =
    text "("
      <+> pretty l
        <~> text ","
      <+> pretty r
        <~> text ")"

instance Pretty PAtomValue where
  pretty pav =
    case pav of
      PSingleton _o _ mav -> case mav of
        Nothing -> fatal ("The singleton " <> tshow pav <> " has no type, so it cannot be accuratly prettyprinted in a population statement.")
        Just val -> text "{" <+> pretty val <+> text "}"
      ScriptString _o s -> text . show $ s
      XlsxString _o s -> text . show $ s
      ScriptInt _o i -> text . show $ i
      ScriptFloat _o d -> text . show $ d
      XlsxDouble _o d -> text . show $ d
      ComnBool _o b -> text . map toUpper . show $ b
      ScriptDate _o x -> text . show $ x
      ScriptDateTime _o x -> text . show $ x
