{-# LANGUAGE DuplicateRecordFields #-}

module Ampersand.Core.A2P_Converters
  ( aAtomValue2pAtomValue,
    aConcept2pConcept,
    aCtx2pCtx,
    aExpression2pTermPrim,
    aExplObj2PRef2Obj,
    aClassify2pClassify,
    aIdentityDef2pIdentityDef,
    aObjectDef2pObjectDef,
    aRelation2pRelation,
    aProps2Pprops,
    aPopulation2pPopulation,
    aRule2pRule,
    aSign2pSign,
    aViewDef2pViewDef,
    aPattern2pPattern,
    aRoleRule2pRoleRule,
    aInterface2pInterface,
    aPairView2pPairView,
  )
where

import Ampersand.ADL1
import Ampersand.Basics
import Ampersand.Classes
import Ampersand.Core.ProductTypes (collapseProductTypes)
import RIO.Char
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T

-- | A product type comes back as the statement with its components, without the statements that it stands for.
aCtx2pCtx :: A_Context -> P_Context
aCtx2pCtx ctx =
  collapseProductTypes
    PCtx
      { ctx_nm = ctxnm ctx,
        ctx_lbl = ctxlbl ctx,
        ctx_pos = ctxpos ctx,
        ctx_lang = Just $ ctxlang ctx,
        ctx_markup = Just $ ctxmarkup ctx,
        ctx_pats =
          [ pat
              { pt_dcs = map withRecords (pt_dcs pat),
                pt_RRuls = pt_RRuls pat <> [aPlacement2pRoleRule pl | pl <- ctxPlacements ctx, aplPattern pl == Just (name pat)]
              }
            | pat <- map aPattern2pPattern (ctxpats ctx)
          ],
        ctx_rs = map aRule2pRule . toList . ctxrs $ ctx,
        ctx_ds = map (withRecords . aRelation2pRelation) . toList . ctxds $ ctx,
        ctx_cs = map aConcDef2pConcDef $ ctxcdsOutPats ctx,
        ctx_ks = map aIdentityDef2pIdentityDef . ctxks $ ctx,
        -- ctxrrules holds the role rules of the patterns as well; each pattern prints its own.
        ctx_rrules =
          map aRoleRule2pRoleRule (Set.toList (ctxrrules ctx Set.\\ udefRoleRules (ctxpats ctx)))
            <> [aPlacement2pRoleRule pl | pl <- ctxPlacements ctx, isNothing (aplPattern pl)],
        ctx_risas = map aRoleIsa2pRoleIsa . ctxRoleIsas $ ctx,
        ctx_reprs = reprList (ctxInfo ctx),
        ctx_vs = map aViewDef2pViewDef . ctxvs $ ctx,
        ctx_gs = map aClassify2pClassify (ctxgs ctx) <> map aUnion2pClassify (ctxunions ctx),
        ctx_ifcs = map aInterface2pInterface . ctxifcs $ ctx,
        ctx_ps = map aPurpose2pPurpose . ctxps $ ctx,
        ctx_pops = map aPopulation2pPopulation . ctxpopus $ ctx,
        ctx_metas = ctxmetas ctx,
        ctx_enfs = map aEnforce2pEnforce . ctxEnforces $ ctx
      }
  where
    -- A relation gets the term after RECORDS that the context keeps for it (issue #1802).
    withRecords :: P_Relation -> P_Relation
    withRecords d =
      d
        { dec_records =
            listToMaybe
              [ aExpression2pTermPrim (arcTerm r)
                | r <- ctxRecords ctx,
                  decnm (arcRel r) == dec_nm d,
                  aSign2pSign (decsgn (arcRel r)) == dec_sign d
              ]
        }

aEnforce2pEnforce :: AEnforce -> P_Enforce TermPrim
aEnforce2pEnforce enf@(AEnforce orig _ _ rel op expr _ _ _) =
  P_Enforce
    { pos = orig,
      penfNm = enfName enf,
      penfLbl = enfLabel enf,
      penfRel = PNamedR . aRelation2pNamedRel $ rel,
      penfFlipped = False,
      penfOp = op,
      penfExpr = aExpression2pTermPrim expr
    }

aConcDef2pConcDef :: AConceptDef -> PConceptDef
aConcDef2pConcDef aCd =
  PConceptDef
    { pos = origin aCd,
      cdname = name aCd,
      cdlbl = acdlabel aCd,
      cddef2 = PCDDefNew (aMeaning2pMeaning $ acddef2 aCd),
      cdmean = map aMeaning2pMeaning $ acdmean aCd,
      cdfrom = acdfrom aCd,
      cdcomps = fmap (map (\(o, nm, tgt) -> P_Component o nm (aConcept2pConcept tgt))) (acdcomps aCd)
    }

aPattern2pPattern :: Pattern -> P_Pattern
aPattern2pPattern pat =
  P_Pat
    { pos = ptpos pat,
      pt_nm = ptnm pat,
      pt_lbl = ptlbl pat,
      pt_rls = map aRule2pRule . toList . ptrls $ pat,
      pt_gns = map aClassify2pClassify . ptgns $ pat,
      pt_dcs = map aRelation2pRelation . toList . ptdcs $ pat,
      -- the statements SIGNAL r TO t of the pattern stand in the context, which adds them
      pt_RRuls = map aRoleRule2pRoleRule . Set.toList . udefRoleRules $ pat,
      pt_RIsas = [], -- the A-structure keeps the ROLE ... ISA ... statements of patterns in the context
      pt_cds = map aConcDef2pConcDef (ptcds pat),
      pt_Reprs = ptrps pat,
      pt_ids = map aIdentityDef2pIdentityDef . ptids $ pat,
      pt_vds = map aViewDef2pViewDef . ptvds $ pat,
      pt_xps = map aPurpose2pPurpose . ptxps $ pat,
      pt_pop = map aPopulation2pPopulation . ptups $ pat,
      pt_end = ptend pat,
      pt_enfs = map aEnforce2pEnforce . ptenfs $ pat
    }

aRule2pRule :: Rule -> P_Rule TermPrim
aRule2pRule rul =
  P_Rule
    { pos = rrfps rul,
      rr_nm = name rul,
      rr_lbl = rrlbl rul,
      rr_exp = aExpression2pTermPrim (formalExpression rul),
      rr_mean = map aMeaning2pMeaning (rrmean rul),
      rr_msg = map aMarkup2pMessage (rrmsg rul),
      rr_viol = fmap aPairView2pPairView (rrviol rul)
    }

aRelation2pRelation :: Relation -> P_Relation
aRelation2pRelation dcl =
  P_Relation
    { dec_nm = decnm dcl,
      dec_sign = aSign2pSign (decsgn dcl),
      dec_label = declabel dcl,
      dec_prps = aProps2Pprops $ decprps dcl,
      dec_defaults = aRelDefaults2pRelDefaults $ decDefaults dcl,
      dec_pragma = decpr dcl,
      dec_Mean = map aMeaning2pMeaning (decMean dcl),
      dec_records = Nothing,
      dec_pos = decfpos dcl
    }

aRelDefaults2pRelDefaults :: ARelDefaults -> [PRelationDefault]
aRelDefaults2pRelDefaults = map aRelDefaults2pRelDefault . toList

aRelDefaults2pRelDefault :: ARelDefault -> PRelationDefault
aRelDefaults2pRelDefault x = case x of
  ARelDefaultAtom st vals -> PDefAtom st (fmap aAtomValue2pAtomValue vals)
  ARelDefaultEvalPHP st txt -> PDefEvalPHP st txt

aProps2Pprops :: AProps -> Set PProp
aProps2Pprops aps
  | P_Sym `elem` xs && P_Asy `elem` xs =
      Set.singleton P_Prop `Set.union` (xs Set.\\ Set.fromList [P_Sym, P_Asy])
  | P_Uni `elem` xs && P_Tot `elem` xs =
      Set.singleton P_Map `Set.union` (xs Set.\\ Set.fromList [P_Uni, P_Tot])
  | P_Inj `elem` xs && P_Sur `elem` xs =
      Set.singleton P_Bij `Set.union` (xs Set.\\ Set.fromList [P_Inj, P_Sur])
  | otherwise = xs
  where
    xs = Set.map aProp2pProp aps
    aProp2pProp :: AProp -> PProp
    aProp2pProp p = case p of
      Uni -> P_Uni
      Inj -> P_Inj
      Sur -> P_Sur
      Tot -> P_Tot
      Sym -> P_Sym
      Asy -> P_Asy
      Trn -> P_Trn
      Rfx -> P_Rfx
      Irf -> P_Irf

aRelation2pNamedRel :: Relation -> P_NamedRel
aRelation2pNamedRel dcl =
  PNamedRel
    { pos = decfpos dcl,
      p_nrnm = decnm dcl,
      p_mbSign = Just . aSign2pSign $ decsgn dcl
    }

aIdentityDef2pIdentityDef :: IdentityRule -> P_IdentDf TermPrim -- P_IdentDef
aIdentityDef2pIdentityDef iDef =
  P_Id
    { pos = idPos iDef,
      ix_name = idName iDef,
      ix_label = idlabel iDef,
      ix_cpt = aConcept2pConcept (idCpt iDef),
      ix_ats = fmap aExpression2pTermPrim (identityAts iDef)
    }

aRoleIsa2pRoleIsa :: A_RoleIsa -> P_RoleIsa
aRoleIsa2pRoleIsa ri =
  P_RoleIsa
    { pos = arsPos ri,
      risaSpecs = arsSpec ri NE.:| [],
      risaGen = arsGen ri
    }

aRoleRule2pRoleRule :: A_RoleRule -> P_RoleRule
aRoleRule2pRoleRule rr =
  Maintain
    { pos = arPos rr,
      mRoles = [arRole rr],
      mRules = arRule rr NE.:| [],
      mTo = Nothing,
      mSignal = arSignal rr
    }

-- | The statement SIGNAL r TO t.
aPlacement2pRoleRule :: A_Placement -> P_RoleRule
aPlacement2pRoleRule pl =
  Maintain
    { pos = aplPos pl,
      mRoles = [],
      mRules = aplRule pl NE.:| [],
      mTo = Just (aExpression2pTermPrim (aplTerm pl)),
      mSignal = True
    }

aViewDef2pViewDef :: ViewDef -> P_ViewDef
aViewDef2pViewDef vDef =
  P_Vd
    { pos = vdpos vDef,
      vd_nm = name vDef,
      vd_label = vdlabel vDef,
      vd_cpt = aConcept2pConcept (vdcpt vDef),
      vd_isDefault = vdIsDefault vDef,
      vd_html = vdhtml vDef,
      vd_ats = fmap aViewSegment2pP_ViewSegment (vdats vDef)
    }

aClassify2pClassify :: AClassify -> PClassify
aClassify2pClassify gen =
  case gen of
    Isa {} ->
      PClassify
        { pos = genpos gen,
          specific = aConcept2pConcept (genspc gen),
          generics = aConcept2pConcept (gengen gen) NE.:| [],
          pc_isUnion = False
        }
    IsE {} ->
      PClassify
        { pos = genpos gen,
          specific = aConcept2pConcept (genspc gen),
          generics = fmap aConcept2pConcept . genrhs $ gen,
          pc_isUnion = False
        }

-- | `CLASSIFY C IS A \/ B` (issue #1716). The ISA edges it implies are among
--   the AClassify statements already; this statement adds that C is the union.
aUnion2pClassify :: AUnion -> PClassify
aUnion2pClassify un =
  PClassify
    { pos = unpos un,
      specific = aConcept2pConcept (ungen un),
      generics = fmap aConcept2pConcept (unmembers un),
      pc_isUnion = True
    }

aInterface2pInterface :: Interface -> P_Interface
aInterface2pInterface ifc =
  P_Ifc
    { ifc_IsAPI = ifcIsAPI ifc,
      ifc_IsTransactional = ifcIsTransactional ifc,
      ifc_Name = name ifc,
      ifc_lbl = ifclbl ifc,
      -- The role terms as written, because the roles they denote need not be closed under ISA (issue #1376).
      ifc_Roles = if null (ifcRoleTerms ifc) then map RoleAtom (ifcRoles ifc) else ifcRoleTerms ifc,
      ifc_Obj = aObjectDef2pObjectDef (BxExpr (ifcObj ifc)),
      pos = origin ifc,
      ifc_Prp = ifcPurpose ifc
    }

aSign2pSign :: Signature -> P_Sign
aSign2pSign sgn =
  P_Sign
    { pSrc = aConcept2pConcept (source sgn),
      pTgt = aConcept2pConcept (target sgn)
    }

aConcept2pConcept :: A_Concept -> P_Concept
aConcept2pConcept cpt =
  case cpt of
    PlainConcept {} -> PCpt {p_cptnm = name cpt}
    ONE -> P_ONE
    DISJT cs -> toPcpt "><" cs
    UNION cs -> toPcpt "\\/" cs
    ISECT cs -> toPcpt "/\\" cs
  where
    toPcpt sep cs =
      PCpt
        { p_cptnm = case try2Name ConceptName (T.intercalate sep . map tshow . toList $ cs) of
            Left err -> fatal $ "Not a proper concept name: " <> T.intercalate sep (map tshow . toList $ cs) <> ". " <> err
            Right (nm, _) -> nm
        }

aPurpose2pPurpose :: Purpose -> PPurpose
aPurpose2pPurpose p =
  PPurpose
    { pos = explPos p,
      pexObj = aExplObj2PRef2Obj (explObj p),
      pexMarkup = aMarkup2pMarkup (explMarkup p),
      pexRefIDs = explRefIds p
    }

aPopulation2pPopulation :: Population -> P_Population
aPopulation2pPopulation p =
  case p of
    ARelPopu {} ->
      P_RelPopu
        { pos = Origin $ "Origin is not present in Population(" <> fullName pDcl <> ") from A-Structure",
          p_nmdr = pDcl,
          p_popps = map aAtomPair2pAtomPair (toList $ popps p),
          p_src = Nothing,
          p_tgt = Nothing
        }
      where
        pDcl = aRelation2pNamedRel (popdcl p)
    ACptPopu {} ->
      P_CptPopu
        { pos = Origin $ "Origin is not present in Population(" <> fullName (popcpt p) <> ") from A-Structure",
          p_cpt = aConcept2pConcept (popcpt p),
          p_popas = map aAtomValue2pAtomValue (popas p)
        }

aObjectDef2pObjectDef :: BoxItem -> P_BoxItem TermPrim
aObjectDef2pObjectDef x =
  case x of
    BxExpr oDef ->
      P_BoxItemTerm
        { obj_PlainName = objPlainName oDef,
          pos = origin oDef,
          obj_lbl = objlbl oDef,
          obj_term = aExpression2pTermPrim (objExpression oDef),
          obj_crud = case objmsub oDef of
            Just (InterfaceRef _ _ False _) -> Nothing -- Crud specification is not allowed in combination with a reference to an interface.
            _ -> Just $ aCruds2pCruds (objcrud oDef),
          obj_mView = objmView oDef,
          obj_msub = fmap aSubIfc2pSubIfc (objmsub oDef)
        }
    BxText {} ->
      P_BxTxt
        { obj_PlainName = boxPlainName x,
          pos = origin x,
          box_txt = boxtxt x
        }

aExpression2pTermPrim :: Expression -> Term TermPrim
aExpression2pTermPrim expr =
  case expr of
    EEqu (l, r) -> PEqu o (aExpression2pTermPrim l) (aExpression2pTermPrim r)
    EInc (l, r) -> PInc o (aExpression2pTermPrim l) (aExpression2pTermPrim r)
    EIsc (l, r) -> PIsc o (aExpression2pTermPrim l) (aExpression2pTermPrim r)
    EUni (l, r) -> PUni o (aExpression2pTermPrim l) (aExpression2pTermPrim r)
    EDif (l, r) -> PDif o (aExpression2pTermPrim l) (aExpression2pTermPrim r)
    ELrs (l, r) -> PLrs o (aExpression2pTermPrim l) (aExpression2pTermPrim r)
    ERrs (l, r) -> PRrs o (aExpression2pTermPrim l) (aExpression2pTermPrim r)
    EDia (l, r) -> PDia o (aExpression2pTermPrim l) (aExpression2pTermPrim r)
    ECps (l, r) -> PCps o (aExpression2pTermPrim l) (aExpression2pTermPrim r)
    ERad (l, r) -> PRad o (aExpression2pTermPrim l) (aExpression2pTermPrim r)
    EPrd (l, r) -> PPrd o (aExpression2pTermPrim l) (aExpression2pTermPrim r)
    EKl0 e -> PKl0 o (aExpression2pTermPrim e)
    EKl1 e -> PKl1 o (aExpression2pTermPrim e)
    EFlp e -> PFlp o (aExpression2pTermPrim e)
    ECpl e -> PCpl o (aExpression2pTermPrim e)
    EBrk e -> PBrk o (aExpression2pTermPrim e)
    EDcD dcl -> Prim . PNamedR . PNamedRel (origin dcl) (name dcl) . Just . aSign2pSign . sign $ dcl
    EDcI cpt -> Prim . Pid o . aConcept2pConcept $ cpt
    EBin oper sgn -> Prim . PBind o oper . aConcept2pConcept $ source sgn -- TODO enhance PBind to full signature.
    EDcV sgn -> Prim . Pfull o (aConcept2pConcept . source $ sgn) . aConcept2pConcept . target $ sgn
    EMp1 val cpt -> Prim . Patm o val . Just . aConcept2pConcept $ cpt
  where
    o = Origin $ "Origin is not present in Expression: " <> tshow expr

aMeaning2pMeaning :: Meaning -> PMeaning
aMeaning2pMeaning = PMeaning . aMarkup2pMarkup . ameaMrk

aMarkup2pMessage :: Markup -> PMessage
aMarkup2pMessage = PMessage . aMarkup2pMarkup

aMarkup2pMarkup :: Markup -> P_Markup
aMarkup2pMarkup markup =
  P_Markup
    { mLang = Just $ amLang markup,
      -- The text is written as Markdown, so it is read back as Markdown.
      mFormat = Just Markdown,
      mString = markup2Markdown markup
    }

aPairView2pPairView :: PairView Expression -> PairView (Term TermPrim)
aPairView2pPairView pv =
  PairView
    { ppv_segs = NE.map aPairViewSegment2pPairViewSegment (ppv_segs pv)
    }

aViewSegment2pP_ViewSegment :: ViewSegment -> P_ViewSegment TermPrim
aViewSegment2pP_ViewSegment vs =
  P_ViewSegment
    { vsm_labl = vsmlabel vs,
      pos = origin vs,
      vsm_load = aViewSegmentPayLoad2pViewSegmentPayLoad (vsmLoad vs)
    }

aViewSegmentPayLoad2pViewSegmentPayLoad :: ViewSegmentPayLoad -> P_ViewSegmtPayLoad TermPrim
aViewSegmentPayLoad2pViewSegmentPayLoad vsp =
  case vsp of
    ViewExp {} -> P_ViewExp (aExpression2pTermPrim $ vsgmExpr vsp)
    ViewText {} -> P_ViewText (vsgmTxt vsp)

aPairViewSegment2pPairViewSegment :: PairViewSegment Expression -> PairViewSegment (Term TermPrim)
aPairViewSegment2pPairViewSegment x =
  case x of
    PairViewText {} ->
      PairViewText
        { pos = origin x,
          pvsStr = pvsStr x
        }
    PairViewExp {} ->
      PairViewExp
        { pos = origin x,
          pvsSoT = pvsSoT x,
          pvsExp = aExpression2pTermPrim (pvsExp x)
        }

aExplObj2PRef2Obj :: ExplObj -> PRef2Obj
aExplObj2PRef2Obj obj =
  case obj of
    ExplConcept cpt -> PRef2ConceptDef (name cpt)
    ExplRelation rel -> PRef2Relation (aRelation2pNamedRel rel)
    ExplRule str -> PRef2Rule str
    ExplIdentityDef str -> PRef2IdentityDef str
    ExplViewDef str -> PRef2ViewDef str
    ExplPattern str -> PRef2Pattern str
    ExplInterface str -> PRef2Interface str
    ExplContext str -> PRef2Context str
    ExplEnforce str -> PRef2Enforce str
    ExplRole str -> PRef2Role str

aAtomPair2pAtomPair :: AAtomPair -> PAtomPair
aAtomPair2pAtomPair pr =
  PPair
    { pos = Origin "Unknown, but likely due to a meatgrinded population.",
      ppLeft = aAtomValue2pAtomValue (apLeft pr),
      ppRight = aAtomValue2pAtomValue (apRight pr)
    }

aAtomValue2pAtomValue :: AAtomValue -> PAtomValue
aAtomValue2pAtomValue AtomValueOfONE = fatal "Unexpected AtomValueOfONE in conversion to P-structure"
aAtomValue2pAtomValue val =
  case (aavtyp val, val) of
    (Alphanumeric, AAVString {}) -> ScriptString o (aavtxt val)
    (BigAlphanumeric, AAVString {}) -> ScriptString o (aavtxt val)
    (HugeAlphanumeric, AAVString {}) -> ScriptString o (aavtxt val)
    (Password, AAVString {}) -> ScriptString o (aavtxt val)
    (Binary, _) -> fatal $ tshow (aavtyp val) <> " cannot be represented in P-structure currently."
    (BigBinary, _) -> fatal $ tshow (aavtyp val) <> " cannot be represented in P-structure currently."
    (HugeBinary, _) -> fatal $ tshow (aavtyp val) <> " cannot be represented in P-structure currently."
    (Date, AAVDate {}) -> ScriptString o (showValADL val) -- TODO: Needs rethinking. A string or a double?
    (DateTime, AAVDateTime {}) -> ScriptString o (showValADL val) -- TODO: Needs rethinking. A string or a double?
    (Integer, AAVInteger {}) -> ScriptInt o (aavint val)
    (Float, AAVFloat {}) -> ScriptFloat o (aavflt val)
    (Boolean, AAVBoolean {}) -> ComnBool o (aavbool val)
    (Object, AAVString {}) -> ScriptString o (aavtxt val)
    _ -> fatal ("Unexpected combination of value types in aAtomValue2pAtomValue: val=" <> tshow val <> " and type=" <> tshow (aavtyp val))
  where
    o = Origin $ "Origin is not present in AAtomValue: " <> tshow val

aSubIfc2pSubIfc :: SubInterface -> P_SubIfc TermPrim
aSubIfc2pSubIfc sub =
  case sub of
    Box orig _ heading objs ->
      P_Box
        { pos = orig,
          si_header = heading,
          si_box = map aObjectDef2pObjectDef objs
        }
    InterfaceRef orig _ isLinkto str ->
      P_InterfaceRef
        { pos = orig,
          si_isLink = isLinkto,
          si_str = str
        }

aCruds2pCruds :: Cruds -> P_Cruds
aCruds2pCruds x =
  P_Cruds
    (crudOrig x)
    ( toText1Unsafe
        . T.pack
        $ zipWith (curry f) [crudC x, crudR x, crudU x, crudD x] "crud"
    )
  where
    f :: (Bool, Char) -> Char
    f (b, c) = (if b then toUpper else toLower) c
