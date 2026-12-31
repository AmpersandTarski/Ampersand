{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | The way back of the round trip over FormalAmpersand.
--   The meatgrinder ('Ampersand.FSpec.Transformers') lifts a script to a population of FormalAmpersand.
--   This module restores the script from that population, as a P_Context.
--   Everything is restored except the atoms: the population of the script is not part of the meta-population.
--
--   The input is the meta-population as pairs per relation, the form in which the compiler writes it
--   (@ampersand population --build-recipe Grind@) and in which an Atlas can export it.
module Ampersand.Input.FromMetaPopulation
  ( MetaPopulation,
    RelKey,
    metaPopulation,
    restoreContext,
    metaPopulationFromJSON,
    parseJsonScript,
  )
where

import Ampersand.Basics
import Ampersand.Core.ParseTree
import Ampersand.Core.ProductTypes (collapseProductTypes)
import Ampersand.FSpec.Transformers (Transformer (..))
import Ampersand.Input.ADL1.CtxError (Guarded (..), mkGenericParserError)
import Ampersand.Input.ADL1.Parser (pRule, pTerm)
import Ampersand.Input.ADL1.ParsingLib (AmpParser, pEndOfFile, runParser)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.KeyMap as KM
import qualified RIO.ByteString as B
import qualified RIO.ByteString.Lazy as BL
import qualified RIO.List as L
import qualified RIO.Map as Map
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T

-- | A relation of FormalAmpersand, by its full name and the full names of its source and target,
--   such as @("FormalAmpersand.name", "FormalAmpersand.Relation", "FormalAmpersand.RelationName")@.
type RelKey = (Text, Text, Text)

-- | The meta-population: the pairs of every relation of FormalAmpersand, each atom as text.
type MetaPopulation = Map.Map RelKey [(Text, Text)]

-- | The meta-population that the meatgrinder writes, with every atom as text.
metaPopulation :: [Transformer] -> MetaPopulation
metaPopulation ts =
  Map.fromListWith
    (<>)
    [ ((fullName (tRel t), fullName (tSrc t), fullName (tTrg t)), [(atomText (ppLeft p), atomText (ppRight p)) | p <- tPairs t])
      | t <- ts
    ]
  where
    atomText :: PAtomValue -> Text
    atomText v = case v of
      ScriptString _ x -> x
      ScriptInt _ i -> tshow i
      other -> tshow other

-- | Read a script from a .json file that holds a meta-population, as @ampersand population --output-format JSON@
--   writes it and @POST /population@ of @ampersand serve@ answers, and restore it with 'restoreContext'.
parseJsonScript :: FilePath -> RIO env (Guarded P_Context)
parseJsonScript fp = do
  contents <- B.readFile fp
  pure $ case metaPopulationFromJSON (BL.fromStrict contents) of
    Just gMp -> gMp >>= restoreContext
    Nothing ->
      mkGenericParserError
        (Origin (T.pack fp))
        "This JSON is no meta-population. A .json script is an object with \"atoms\" and \"links\", as ampersand population --build-recipe Grind --output-format JSON writes it."

-- | The meta-population in the JSON that @ampersand population --output-format JSON@ writes:
--   an object with the atoms of every concept and the pairs of every relation.
--   'Nothing' means that the text is no such object.
metaPopulationFromJSON :: BL.ByteString -> Maybe (Guarded MetaPopulation)
metaPopulationFromJSON bytes = case JSON.decode bytes of
  Just (JSON.Object o)
    | Just (JSON.Array links) <- KM.lookup "links" o,
      KM.member "atoms" o ->
        Just (Map.fromListWith (flip (<>)) <$> traverse relationPairs (toList links))
  _ -> Nothing
  where
    relationPairs :: JSON.Value -> Guarded (RelKey, [(Text, Text)])
    relationPairs v = case v of
      JSON.Object r
        | Just (JSON.String rel) <- KM.lookup "relation" r,
          Just (JSON.Array ps) <- KM.lookup "links" r,
          Just key <- relKey rel ->
            pure (key, [(s, t) | JSON.Object p <- toList ps, Just (JSON.String s) <- [KM.lookup "src" p], Just (JSON.String t) <- [KM.lookup "tgt" p]])
      _ -> mkGenericParserError OriginAtlas ("A relation in the meta-population cannot be read: " <> tshow v)
    -- A relation is written as name[source*target].
    relKey :: Text -> Maybe RelKey
    relKey t = case T.break (== '[') t of
      (nm, rest)
        | Just inner <- T.stripSuffix "]" =<< T.stripPrefix "[" rest,
          (s, st) <- T.break (== '*') inner,
          Just tgt <- T.stripPrefix "*" st ->
            Just (nm, s, tgt)
      _ -> Nothing

-- | Restore the script from its meta-population.
restoreContext :: MetaPopulation -> Guarded P_Context
restoreContext mp = case pairs "name" "Context" "ContextName" of
  [(ctxAtom, ctxText)] -> do
    ctxNm <- toName ContextName ctxText
    cptDefs <- traverse conceptDef (pairs "concept" "ConceptDef" "Concept")
    reprs <- catMaybes <$> traverse representation (pairs "ttype" "Concept" "TType")
    allRels <- traverse relation (pairs "name" "Relation" "RelationName")
    -- Every classification with the pattern in which it stands, if it stands in one.
    classifies <-
      concat
        <$> sequence
          [ catMaybes <$> traverse (\a -> fmap (one "definedIn" "Isa" "Pattern" a,) <$> isa a) (atomsOf "genspc" "Isa" "Concept"),
            traverse (\a -> (one "definedIn" "IsE" "Pattern" a,) <$> ise a) (atomsOf "genspc" "IsE" "Concept"),
            traverse (\u -> (unionPattern u,) <$> union u) (L.nub (fst <$> pairs "unionMember" "Concept" "Concept"))
          ]
    allRules <- traverse rule [r | (r, c) <- pairs "udefrules" "Rule" "Context", c == ctxAtom]
    -- A role maintains a rule that the compiler generated, such as the rule of an ENFORCE, without a statement in the script.
    roleRules <- traverse (\p -> (p,) <$> roleRule p) [p | p@(_, rul) <- pairs "maintains" "Role" "Rule", rul `elem` (fst <$> allRules)]
    -- Every statement SIGNAL r TO t with the pattern in which it stands, if it stands in one.
    placements <- traverse (\p@(rul, _) -> (one "placedInPattern" "Rule" "Pattern" rul,) <$> placement p) [p | p@(rul, _) <- pairs "placement" "Rule" "Term", rul `elem` (fst <$> allRules)]
    roleIsas <- traverse roleIsa (pairs "isaRole" "Role" "Role")
    purps <- concat <$> traverse purposesOf purposeHolders
    pats <- traverse (restorePattern allRels allRules roleRules placements cptDefs classifies) (pairs "name" "Pattern" "PatternName")
    ifcs <- traverse interface [i | (c, i) <- pairs "interfaces" "Context" "Interface", c == ctxAtom]
    let inPattern = [a | (a, _) <- pairs "declaredIn" "Relation" "Pattern"]
        rulesInPattern = [a | (a, _) <- pairs "udefrules" "Rule" "Pattern"]
    -- The relations and the rule that a product type stands for are part of its declaration, so they are no statements of their own.
    pure
      . collapseProductTypes
      $ PCtx
        { ctx_nm = ctxNm,
          ctx_lbl = Nothing,
          ctx_pos = [],
          ctx_lang = one "language" "Context" "Language" ctxAtom >>= toLang,
          ctx_markup = Nothing,
          ctx_pats = pats,
          ctx_rs = [r | (a, r) <- allRules, a `notElem` rulesInPattern],
          ctx_ds = [r | (a, r) <- allRels, a `notElem` inPattern],
          ctx_cs = [cd (CONTEXT ctxNm) | (Nothing, cd) <- cptDefs],
          ctx_ks = [],
          ctx_rrules = [rr | (p, rr) <- roleRules, p `notElem` pairs "maintainsInPattern" "Role" "Rule"] <> [rr | (Nothing, rr) <- placements],
          ctx_risas = roleIsas,
          ctx_reprs = reprs,
          ctx_vs = [],
          ctx_gs = [c | (Nothing, c) <- classifies],
          ctx_ifcs = ifcs,
          ctx_ps = purps,
          ctx_pops = [],
          ctx_metas = [],
          ctx_enfs = []
        }
  [] -> mkGenericParserError OriginAtlas "The meta-population holds no context."
  xs -> mkGenericParserError OriginAtlas ("The meta-population holds " <> tshow (length xs) <> " contexts; one is expected.")
  where
    pairs :: Text -> Text -> Text -> [(Text, Text)]
    pairs r s t = Map.findWithDefault [] ("FormalAmpersand." <> r, "FormalAmpersand." <> s, "FormalAmpersand." <> t) mp
    image :: Text -> Text -> Text -> Text -> [Text]
    image r s t a = [b | (x, b) <- pairs r s t, x == a]
    one :: Text -> Text -> Text -> Text -> Maybe Text
    one r s t a = listToMaybe (image r s t a)
    atomsOf :: Text -> Text -> Text -> [Text]
    atomsOf r s t = L.nub (fst <$> pairs r s t)
    labelOf :: Text -> Text -> Maybe Label
    labelOf s a = Label <$> one "label" s "Label" a
    originOf :: Text -> Text -> Origin
    originOf s a = maybe OriginAtlas readOrigin (one "origin" s "Origin" a)

    conceptName :: Text -> Guarded Name
    conceptName a = case one "name" "Concept" "ConceptName" a of
      Just nm -> toName ConceptName nm
      Nothing -> mkGenericParserError OriginAtlas ("The concept " <> a <> " has no name.")
    pConcept :: Text -> Guarded P_Concept
    pConcept a = do
      nm <- conceptName a
      pure (if fullName nm == "ONE" then P_ONE else PCpt nm)

    markup :: Text -> P_Markup
    markup a =
      P_Markup
        { mLang = one "language" "Markup" "Language" a >>= toLang,
          mFormat = Just Markdown,
          mString = fromMaybe "" (one "text" "Markup" "MarkupText" a)
        }
    meaning :: Text -> PMeaning
    meaning a = PMeaning (maybe (P_Markup Nothing Nothing "") markup (one "markup" "Meaning" "Markup" a))

    -- A concept definition, with the pattern in which it stands if it stands in one.
    conceptDef :: (Text, Text) -> Guarded (Maybe Text, DefinitionContainer -> PConceptDef)
    conceptDef (cd, cpt) = do
      nm <- conceptName cpt
      let means = meaning <$> L.sort (image "meaning" "ConceptDef" "Meaning" cd)
          -- The definition that holds the list of components has the place of the identity rule of the product type.
          definitions = L.sort [d | (d, c) <- pairs "concept" "ConceptDef" "Concept", c == cpt]
          identityOrigin = one "identity" "Concept" "Rule" cpt >>= one "origin" "Rule" "Origin"
          holder = case [d | isJust identityOrigin, d <- definitions, one "origin" "ConceptDef" "Origin" d == identityOrigin] of
            d : _ -> Just d
            [] -> listToMaybe definitions
          place :: Text -> Int
          place rel = fromMaybe 0 (one "sequenceNr" "Relation" "SequenceNumber" rel >>= readMaybe . T.unpack)
          component rel = do
            relNm <- maybe (mkGenericParserError OriginAtlas ("The component " <> rel <> " has no name.")) (toName RelationName) (one "name" "Relation" "RelationName" rel)
            sgn <- relSign rel
            pure (P_Component (originOf "Relation" rel) relNm (pTgt sgn))
      comps <-
        if (cpt, cpt) `elem` pairs "isProductType" "Concept" "Concept" && holder == Just cd
          then Just <$> traverse component (L.sortOn place (image "component" "Concept" "Relation" cpt))
          else pure Nothing
      pure . (one "definedIn" "ConceptDef" "Pattern" cd,) $ \container ->
        PConceptDef
          { pos = originOf "ConceptDef" cd,
            cdname = nm,
            cdlbl = labelOf "ConceptDef" cd,
            cddef2 = PCDDefNew (fromMaybe (PMeaning (P_Markup Nothing Nothing "")) (listToMaybe means)),
            cdmean = drop 1 means,
            cdfrom = container,
            cdcomps = comps
          }

    representation :: (Text, Text) -> Guarded (Maybe P_Representation)
    representation (cpt, tt) = case [t | t <- [minBound .. maxBound], tshow t == tt] of
      -- FormalAmpersand derives OBJECT or ALPHANUMERIC for a concept without REPRESENT, so only another type is restored.
      t : _ | t `notElem` [Object, Alphanumeric, TypeOfOne] -> do
        c <- pConcept cpt
        pure (Just Repr {pos = OriginAtlas, reprcpts = c NE.:| [], reprdom = t})
      _ -> pure Nothing

    relation :: (Text, Text) -> Guarded (Text, P_Relation)
    relation (rel, nmText) = do
      nm <- toName RelationName nmText
      sgn <- relSign rel
      let pragma = case (image "decprL" "Relation" "String" rel, image "decprM" "Relation" "String" rel, image "decprR" "Relation" "String" rel) of
            ([], [], []) -> Nothing
            (l, m, r) -> Just (Pragma OriginAtlas (T.concat l) (T.concat m) (T.concat r))
      records <- traverse (term ("the term after RECORDS of relation " <> nmText)) (one "records" "Relation" "Term" rel)
      pure
        ( rel,
          P_Relation
            { dec_nm = nm,
              dec_label = labelOf "Relation" rel,
              dec_sign = sgn,
              dec_prps = Set.fromList (mapMaybe toProp (image "prop" "Relation" "Property" rel)),
              dec_defaults = [],
              dec_pragma = pragma,
              dec_Mean = meaning <$> L.sort (image "decMean" "Relation" "Meaning" rel),
              dec_records = records,
              dec_pos = originOf "Relation" rel
            }
        )
    relSign :: Text -> Guarded P_Sign
    relSign rel = case (one "source" "Relation" "Concept" rel, one "target" "Relation" "Concept" rel) of
      (Just s, Just t) -> P_Sign <$> pConcept s <*> pConcept t
      _ -> mkGenericParserError OriginAtlas ("The relation " <> rel <> " has no signature.")
    namedRel :: Text -> Guarded P_NamedRel
    namedRel rel = case one "name" "Relation" "RelationName" rel of
      Just nmText -> do
        nm <- toName RelationName nmText
        sgn <- relSign rel
        pure (PNamedRel OriginAtlas nm (Just sgn))
      Nothing -> mkGenericParserError OriginAtlas ("The relation " <> rel <> " has no name.")

    -- The compiler reads CLASSIFY A ISA B as A IS A /\ B (an IsE), CLASSIFY A IS B as Isa B A,
    -- and CLASSIFY C IS A \/ B as Isa A C and Isa B C together with a union.
    -- Each statement is restored in the form that the compiler turns into the same classification.
    isa :: Text -> Guarded (Maybe PClassify)
    isa a = case (one "genspc" "Isa" "Concept" a, one "gengen" "Isa" "Concept" a) of
      (Just s, Just g)
        | (g, s) `elem` pairs "unionMember" "Concept" "Concept" -> pure Nothing
        | otherwise -> do
            spc <- pConcept s
            gen <- pConcept g
            pure (Just PClassify {pos = originOf "Isa" a, specific = gen, generics = spc NE.:| [], pc_isUnion = False})
      _ -> mkGenericParserError OriginAtlas ("The classification " <> a <> " is incomplete.")
    ise :: Text -> Guarded PClassify
    ise a = case one "genspc" "IsE" "Concept" a of
      Just s
        | Just gs <- NE.nonEmpty ([s | s `elem` rhs] <> L.sort (filter (/= s) rhs)) -> do
            spc <- pConcept s
            gens <- traverse pConcept gs
            pure PClassify {pos = originOf "IsE" a, specific = spc, generics = gens, pc_isUnion = False}
        where
          rhs = image "gengen" "IsE" "Concept" a
      _ -> mkGenericParserError OriginAtlas ("The classification " <> a <> " is incomplete.")
    -- A union stands where the classifications stand that it implies, one for each member.
    unionPattern :: Text -> Maybe Text
    unionPattern u = listToMaybe [p | a <- atomsOf "genspc" "Isa" "Concept", one "gengen" "Isa" "Concept" a == Just u, Just p <- [one "definedIn" "Isa" "Pattern" a]]
    union :: Text -> Guarded PClassify
    union u = case NE.nonEmpty (L.sort (image "unionMember" "Concept" "Concept" u)) of
      Just ms -> do
        gen <- pConcept u
        members <- traverse pConcept ms
        pure PClassify {pos = maybe OriginAtlas readOrigin (one "unionOrigin" "Concept" "Origin" u), specific = gen, generics = members, pc_isUnion = True}
      Nothing -> mkGenericParserError OriginAtlas ("The union " <> u <> " has no members.")

    term :: Text -> Text -> Guarded (Term TermPrim)
    term = termWith pTerm
    -- A rule is a term with |- or = at its top, which 'pTerm' leaves unread.
    -- The whole text must be read, so that no part of a term is lost unnoticed.
    termWith :: AmpParser (Term TermPrim) -> Text -> Text -> Guarded (Term TermPrim)
    termWith parser context t = case one "showADL" "Term" "ShowADL" t of
      Just txt -> runParser (parser <* pEndOfFile) (T.unpack context) txt
      Nothing -> mkGenericParserError OriginAtlas ("The term " <> t <> " of " <> context <> " has no text.")

    rule :: Text -> Guarded (Text, P_Rule TermPrim)
    rule r = case (one "name" "Rule" "RuleName" r, one "formalTerm" "Rule" "Term" r) of
      (Just nmText, Just t) -> do
        nm <- toName RuleName nmText
        trm <- termWith pRule ("rule " <> nmText) t
        viol <- traverse (pairView nmText) (one "rrviol" "Rule" "PairView" r)
        pure
          ( r,
            P_Rule
              { pos = originOf "Rule" r,
                rr_nm = nm,
                rr_lbl = labelOf "Rule" r,
                rr_exp = trm,
                rr_mean = meaning <$> L.sort (image "meaning" "Rule" "Meaning" r),
                rr_msg = PMessage . markup <$> L.sort (image "message" "Rule" "Message" r),
                rr_viol = viol
              }
          )
      _ -> mkGenericParserError OriginAtlas ("The rule " <> r <> " has no name or no term.")
    pairView :: Text -> Text -> Guarded (PairView (Term TermPrim))
    pairView ruleNm pv = do
      segs <- traverse segment (L.sortOn seqNr (image "segment" "PairView" "PairViewSegment" pv))
      case NE.nonEmpty segs of
        Just ne -> pure (PairView ne)
        Nothing -> mkGenericParserError OriginAtlas ("The violation of rule " <> ruleNm <> " has no segments.")
      where
        seqNr :: Text -> Int
        seqNr s = fromMaybe 0 (one "sequenceNr" "PairViewSegment" "SequenceNumber" s >>= readMaybe . T.unpack)
        segment :: Text -> Guarded (PairViewSegment (Term TermPrim))
        segment s = case (one "text" "PairViewSegment" "String" s, one "srcOrTgt" "PairViewSegment" "SourceOrTarget" s, one "pvsExp" "PairViewSegment" "Term" s) of
          (Just txt, _, _) -> pure (PairViewText (originOf "PairViewSegment" s) txt)
          (_, Just sot, Just t) -> PairViewExp (originOf "PairViewSegment" s) (if sot == "Tgt" then Tgt else Src) <$> term ("the violation of rule " <> ruleNm) t
          _ -> mkGenericParserError OriginAtlas ("A segment of the violation of rule " <> ruleNm <> " is incomplete.")

    role :: Text -> Guarded Role
    role a = do
      nm <- toName RoleName (fromMaybe a (one "name" "Role" "RoleName" a))
      pure (Role OriginAtlas nm Nothing ((a, a) `elem` pairs "isService" "Role" "Role"))
    roleRule :: (Text, Text) -> Guarded P_RoleRule
    roleRule (rol, rul) = do
      rl <- role rol
      rnm <- toName RuleName (fromMaybe rul (one "name" "Rule" "RuleName" rul))
      pure (Maintain OriginAtlas [rl] (rnm NE.:| []) Nothing ((rol, rul) `elem` pairs "signals" "Role" "Rule"))
    -- The term after TO belongs to the rule, so it has a statement of its own: SIGNAL r TO t.
    placement :: (Text, Text) -> Guarded P_RoleRule
    placement (rul, t) = do
      rnm <- toName RuleName (fromMaybe rul (one "name" "Rule" "RuleName" rul))
      toTerm <- term ("the term after TO of rule " <> fullName rnm) t
      pure (Maintain OriginAtlas [] (rnm NE.:| []) (Just toTerm) True)
    roleIsa :: (Text, Text) -> Guarded P_RoleIsa
    roleIsa (spc, gen) = do
      s <- role spc
      g <- role gen
      pure (P_RoleIsa OriginAtlas (s NE.:| []) g)

    interface :: Text -> Guarded P_Interface
    interface i = case (one "name" "Interface" "InterfaceName" i, one "ifcObj" "Interface" "ObjectDef" i) of
      (Just nmText, Just od) -> do
        nm <- toName InterfaceName nmText
        -- The roles keep the order in which the meatgrinder lists them, which is the order after FOR.
        roles <- traverse role (image "ifcRoles" "Interface" "Role" i)
        obj <- objectDef (toText1 nmText) od
        pure
          P_Ifc
            { ifc_IsAPI = (i, i) `elem` pairs "isAPI" "Interface" "Interface",
              ifc_IsTransactional = (i, i) `elem` pairs "isTransactional" "Interface" "Interface",
              ifc_Name = nm,
              ifc_lbl = labelOf "Interface" i,
              ifc_Roles = RoleAtom <$> roles,
              ifc_Obj = obj,
              pos = maybe OriginAtlas readOrigin (one "ifcPos" "Interface" "Origin" i),
              ifc_Prp = ""
            }
      _ -> mkGenericParserError OriginAtlas ("The interface " <> i <> " has no name or no object.")
    -- An object definition: the top of an interface, or a field of a box.
    objectDef :: Maybe Text1 -> Text -> Guarded (P_BoxItem TermPrim)
    objectDef plainName od = case one "objTerm" "ObjectDef" "Term" od of
      Just t -> do
        trm <- term ("the field " <> maybe od text1ToText plainName) t
        vw <- traverse (toName ViewName) (one "objView" "ObjectDef" "View" od)
        sub <- traverse subInterface (one "objSub" "ObjectDef" "SubInterface" od)
        pure
          P_BoxItemTerm
            { obj_PlainName = plainName,
              obj_lbl = Nothing,
              pos = originOf "ObjectDef" od,
              obj_term = trm,
              -- A field that refers to another interface takes the CRUD of that interface and may not state its own.
              obj_crud = case sub of
                Just P_InterfaceRef {} -> Nothing
                _ -> P_Cruds (originOf "ObjectDef" od) <$> (one "objcruds" "ObjectDef" "Cruds" od >>= toText1),
              obj_mView = vw,
              obj_msub = sub
            }
      Nothing -> mkGenericParserError OriginAtlas ("The object definition " <> od <> " has no term.")
    subInterface :: Text -> Guarded (P_SubIfc TermPrim)
    subInterface si = case (one "siHeader" "Box" "HTMLtemplateCall" si, one "references" "InterfaceRef" "Interface" si) of
      (Just header, _) -> do
        -- The items keep the order of their sequence numbers; a meta-population without them falls back on the positions.
        let place a = (one "sequenceNr" "BoxItem" "SequenceNumber" a >>= readMaybe . T.unpack :: Maybe Int)
            byPosition a b = fromMaybe EQ (maybeOrdering (originOf "BoxItem" a) (originOf "BoxItem" b))
        items <- traverse boxItem (L.sortBy (\a b -> compare (place a) (place b) <> byPosition a b) (image "siObjs" "Box" "BoxItem" si))
        pure
          P_Box
            { pos = originOf "SubInterface" si,
              si_header =
                HTMLtemplateCall
                  (originOf "SubInterface" si)
                  (fromMaybe (toText1Unsafe "FORM") (toText1 (fromMaybe header (one "templateType" "HTMLtemplateCall" "TemplateName" header))))
                  (maybe [] (templateKeys (originOf "SubInterface" si)) (one "templateKeys" "HTMLtemplateCall" "TemplateKeys" header)),
              si_box = items
            }
      (_, Just ifc) -> do
        nm <- toName InterfaceName (fromMaybe ifc (one "name" "Interface" "InterfaceName" ifc))
        pure
          P_InterfaceRef
            { pos = originOf "SubInterface" si,
              si_isLink = (si, si) `elem` pairs "isLink" "InterfaceRef" "InterfaceRef",
              si_str = nm
            }
      _ -> mkGenericParserError OriginAtlas ("The subinterface " <> si <> " is neither a box nor a reference.")
    boxItem :: Text -> Guarded (P_BoxItem TermPrim)
    boxItem bi = case (one "objDef" "BxExpr" "ObjectDef" bi, one "text" "BxTxt" "Text" bi) of
      (Just od, _) -> objectDef (one "label" "FieldDef" "FieldName" od >>= toText1) od
      (_, Just txt) -> pure P_BxTxt {obj_PlainName = one "label" "BxTxt" "FieldName" bi >>= toText1, pos = originOf "BoxItem" bi, box_txt = txt}
      _ -> mkGenericParserError OriginAtlas ("The box item " <> bi <> " is incomplete.")

    -- The kinds of things that FormalAmpersand gives a purpose, with the way to refer to such a thing.
    purposeHolders :: [(Text, Text -> Guarded PRef2Obj)]
    purposeHolders =
      [ ("Concept", fmap PRef2ConceptDef . conceptName),
        ("Context", \a -> PRef2Context <$> toName ContextName (fromMaybe a (one "name" "Context" "ContextName" a))),
        ("Pattern", \a -> PRef2Pattern <$> toName PatternName (fromMaybe a (one "name" "Pattern" "PatternName" a))),
        ("Relation", fmap PRef2Relation . namedRel),
        ("Rule", \a -> PRef2Rule <$> toName RuleName (fromMaybe a (one "name" "Rule" "RuleName" a))),
        ("Interface", \a -> PRef2Interface <$> toName InterfaceName (fromMaybe a (one "name" "Interface" "InterfaceName" a)))
      ]
    purposesOf :: (Text, Text -> Guarded PRef2Obj) -> Guarded [PPurpose]
    purposesOf (kind, ref) = traverse purpose (pairs "purpose" kind "Purpose")
      where
        purpose (x, p) = do
          obj <- ref x
          pure
            PPurpose
              { pos = originOf "Purpose" p,
                pexObj = obj,
                pexMarkup = maybe (P_Markup Nothing Nothing "") markup (one "explMarkup" "Purpose" "Markup" p),
                pexRefIDs = L.sort (image "explRefIds" "Purpose" "Text" p)
              }

    restorePattern :: [(Text, P_Relation)] -> [(Text, P_Rule TermPrim)] -> [((Text, Text), P_RoleRule)] -> [(Maybe Text, P_RoleRule)] -> [(Maybe Text, DefinitionContainer -> PConceptDef)] -> [(Maybe Text, PClassify)] -> (Text, Text) -> Guarded P_Pattern
    restorePattern allRels allRules roleRules placements cptDefs classifies (pat, nmText) = do
      nm <- toName PatternName nmText
      pure
        P_Pat
          { pos = originOf "Pattern" pat,
            pt_nm = nm,
            pt_lbl = labelOf "Pattern" pat,
            pt_rls = [r | (a, r) <- allRules, (a, pat) `elem` pairs "udefrules" "Rule" "Pattern"],
            pt_gns = [c | (Just p, c) <- classifies, p == pat],
            pt_dcs = [r | (a, r) <- allRels, (a, pat) `elem` pairs "declaredIn" "Relation" "Pattern"],
            pt_RRuls =
              [rr | (p@(_, r), rr) <- roleRules, p `elem` pairs "maintainsInPattern" "Role" "Rule", (r, pat) `elem` pairs "udefrules" "Rule" "Pattern"]
                <> [rr | (Just p, rr) <- placements, p == pat],
            pt_RIsas = [],
            pt_cds = [cd (PATTERN nm) | (Just p, cd) <- cptDefs, p == pat],
            pt_Reprs = [],
            pt_ids = [],
            pt_vds = [],
            pt_xps = [],
            pt_pop = [],
            pt_end = OriginAtlas,
            pt_enfs = []
          }

-- | The attributes of a template as the meatgrinder writes them: keys, each with an optional value in quotes.
templateKeys :: Origin -> Text -> [TemplateKeyValue]
templateKeys orig = go . T.strip
  where
    go t
      | T.null t = []
      | otherwise =
          let (key, rest) = T.break (\c -> c == '=' || c == ' ') t
           in case T.uncons rest of
                Just ('=', afterEq) ->
                  let (val, rest') = quoted afterEq
                   in mk key (Just val) <> go (T.strip rest')
                _ -> mk key Nothing <> go (T.strip rest)
    mk key val = [TemplateKeyValue orig k val | Just k <- [toText1 key]]
    -- A value is written as a Haskell string literal, so `reads` gives the value and the rest.
    quoted t = case reads (T.unpack t) of
      [(v, r)] -> (T.pack v, T.pack r)
      _ -> (t, "")

toText1 :: Text -> Maybe Text1
toText1 t = uncurry Text1 <$> T.uncons t

toLang :: Text -> Maybe Lang
toLang t = listToMaybe [l | l <- [minBound .. maxBound], tshow l == t]

toProp :: Text -> Maybe PProp
toProp t = case t of
  "UNI" -> Just P_Uni
  "INJ" -> Just P_Inj
  "SUR" -> Just P_Sur
  "TOT" -> Just P_Tot
  "SYM" -> Just P_Sym
  "ASY" -> Just P_Asy
  "TRN" -> Just P_Trn
  "RFX" -> Just P_Rfx
  "IRF" -> Just P_Irf
  _ -> Nothing

toName :: NameType -> Text -> Guarded Name
toName typ txt = case try2Name typ txt of
  Left err -> mkGenericParserError OriginAtlas err
  Right (nm, _) -> pure nm
