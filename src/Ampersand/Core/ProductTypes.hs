{-# LANGUAGE DuplicateRecordFields #-}

-- | Product types: a concept with components, as in @CONCEPT T (a : A, b : B)@.
--
--   Such a statement means precisely
--
--   > CONCEPT T
--   > RELATION a[T*A] [UNI,TOT]
--   > RELATION b[T*B] [UNI,TOT]
--   > IDENT T : T (a, b)
--   > VIEW T : T (TXT "(", a, TXT ", ", b, TXT ")")
--
--   'expandProductTypes' adds those statements to a parsed script, so that the type checker and everything
--   after it work with ordinary relations, identities and views.
--   'collapseProductTypes' takes them out again, so that a script that is written from a context
--   holds the statement that its author wrote.
--   A product type without components has no terms for an IDENT statement; it gets the rule @V[T*T] |- I[T]@ instead.
module Ampersand.Core.ProductTypes
  ( expandProductTypes,
    collapseProductTypes,
  )
where

import Ampersand.Basics
import Ampersand.Core.ParseTree
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set

-- | The statements that one product type stands for.
data Generated = Generated
  { genRelations :: [P_Relation],
    genIdentities :: [P_IdentDef],
    genRules :: [P_Rule TermPrim],
    genViews :: [P_ViewDef]
  }

instance Semigroup Generated where
  Generated a b c d <> Generated a' b' c' d' = Generated (a <> a') (b <> b') (c <> c') (d <> d')

instance Monoid Generated where
  mempty = Generated [] [] [] []

-- | The relations that the components of a concept definition stand for, in the order of the components.
componentRelations :: PConceptDef -> [P_Relation]
componentRelations cd =
  [ P_Relation
      { dec_nm = cmp_name c,
        dec_sign = P_Sign (PCpt (cdname cd)) (cmp_target c),
        dec_label = Nothing,
        dec_prps = Set.fromList [P_Uni, P_Tot],
        dec_defaults = [],
        dec_pragma = Nothing,
        dec_Mean = [],
        dec_records = Nothing,
        dec_pos = origin c
      }
    | c <- fromMaybe [] (cdcomps cd)
  ]

-- | The name of the identity of a product type, which is the name of the IDENT statement, of the rule for a product type
--   without components, and of the VIEW statement.
identityName :: NameType -> PConceptDef -> Name
identityName typ cd = mkName typ (nameParts (cdname cd))

generated :: PConceptDef -> Generated
generated cd = case cdcomps cd of
  Nothing -> mempty
  Just comps ->
    Generated
      { genRelations = componentRelations cd,
        genIdentities = case NE.nonEmpty (map componentTerm comps) of
          Nothing -> []
          Just terms ->
            [ P_Id
                { pos = origin cd,
                  ix_name = identityName IdentName cd,
                  ix_label = Nothing,
                  ix_cpt = cpt,
                  ix_ats = terms
                }
            ],
        genRules =
          [ P_Rule
              { pos = origin cd,
                rr_nm = identityName RuleName cd,
                rr_lbl = Nothing,
                rr_exp = PInc (origin cd) (Prim (Pfull (origin cd) cpt cpt)) (Prim (Pid (origin cd) cpt)),
                rr_mean = [],
                -- what a user reads at a second atom
                rr_msg =
                  [ PMessage (P_Markup (Just English) Nothing ("There is one " <> localNameOf cd <> " at most.")),
                    PMessage (P_Markup (Just Dutch) Nothing ("Er is hoogstens één " <> localNameOf cd <> "."))
                  ],
                rr_viol = Nothing
              }
            | null comps
          ],
        genViews =
          [ P_Vd
              { pos = origin cd,
                vd_nm = identityName ViewName cd,
                vd_label = Nothing,
                vd_cpt = cpt,
                vd_isDefault = True,
                vd_html = Nothing,
                vd_ats = viewSegments comps
              }
            | not (null comps)
          ]
      }
  where
    cpt = PCpt (cdname cd)
    componentTerm :: P_Component -> Term TermPrim
    componentTerm c = Prim (PNamedR (PNamedRel (origin c) (cmp_name c) (Just (P_Sign cpt (cmp_target c)))))
    viewSegments comps =
      [textSegment "("]
        <> concat (zipWith (\i c -> [textSegment ", " | i > (0 :: Int)] <> [P_ViewSegment Nothing (origin c) (P_ViewExp (componentTerm c))]) [0 ..] comps)
        <> [textSegment ")"]
    textSegment txt = P_ViewSegment Nothing (origin cd) (P_ViewText txt)

-- | Add the statements that the product types of a script stand for, each to the context or the pattern of its concept.
--   A statement that the script holds already is not added again, so the function may be applied more than once.
--   A relation of a component that the script declares itself, to give it a meaning for instance, gets the properties
--   UNI and TOT in its own declaration; no second declaration is added, because of two declarations of one relation
--   the type checker keeps the meaning of one.
--   The view is left out if the script gives the concept a default view of its own.
expandProductTypes :: P_Context -> P_Context
expandProductTypes ctx =
  ctx
    { ctx_ds = map asComponent (ctx_ds ctx) <> filter undeclared (genRelations ctxGen),
      ctx_ks = ctx_ks ctx <> [k | k <- genIdentities ctxGen, not (any (sameStatement k) (ctx_ks ctx))],
      ctx_rs = ctx_rs ctx <> [r | r <- genRules ctxGen, not (any (sameStatement r) (ctx_rs ctx))],
      ctx_vs = ctx_vs ctx <> [v | v <- genViews ctxGen, wanted v, not (any (sameStatement v) (ctx_vs ctx))],
      ctx_pats = map expandPattern (ctx_pats ctx)
    }
  where
    ctxGen = foldMap generated (ctx_cs ctx)
    expandPattern pat =
      pat
        { pt_dcs = map asComponent (pt_dcs pat) <> filter undeclared (genRelations gen),
          pt_ids = pt_ids pat <> [k | k <- genIdentities gen, not (any (sameStatement k) (pt_ids pat))],
          pt_rls = pt_rls pat <> [r | r <- genRules gen, not (any (sameStatement r) (pt_rls pat))],
          pt_vds = pt_vds pat <> [v | v <- genViews gen, wanted v, not (any (sameStatement v) (pt_vds pat))]
        }
      where
        gen = foldMap generated (pt_cds pat)
    scriptRelations = ctx_ds ctx <> concatMap pt_dcs (ctx_pats ctx)
    undeclared g = not (any (sameRelation g) scriptRelations)
    asComponent d
      | any (sameRelation d) (genRelations allGen) = d {dec_prps = dec_prps d <> Set.fromList [P_Uni, P_Tot]}
      | otherwise = d
    -- A default view that the script states for a product type takes the place of the generated one.
    wanted v = vd_cpt v `notElem` [vd_cpt u | u <- scriptViews, vd_isDefault u, not (isGenerated u)]
    scriptViews = ctx_vs ctx <> concatMap pt_vds (ctx_pats ctx)
    isGenerated u = any (sameStatement u) (genViews allGen)
    allGen = foldMap generated (ctx_cs ctx <> concatMap pt_cds (ctx_pats ctx))

-- | Take out the statements that a product type stands for, so that a script that is written from a context
--   holds the declaration of the product type and not what it means.
--   A relation of a component stays if the script says more about it than the list of components does:
--   a meaning, a label, a pragma, a default, a term after RECORDS or another property than UNI and TOT.
--   A statement @REPRESENT T TYPE OBJECT@ goes as well, as every product type is an object.
collapseProductTypes :: P_Context -> P_Context
collapseProductTypes ctx =
  ctx
    { ctx_ds = filter (not . impliedRelation) (ctx_ds ctx),
      ctx_ks = [k | k <- ctx_ks ctx, not (any (sameStatement k) (genIdentities gen))],
      ctx_rs = [r | r <- ctx_rs ctx, not (any (sameStatement r) (genRules gen))],
      ctx_vs = [v | v <- ctx_vs ctx, not (any (sameStatement v) (genViews gen))],
      ctx_reprs = mapMaybe explicitRepresentation (ctx_reprs ctx),
      ctx_pats = map collapsePattern (ctx_pats ctx)
    }
  where
    productTypes = [cd | cd <- ctx_cs ctx <> concatMap pt_cds (ctx_pats ctx), isJust (cdcomps cd)]
    gen = foldMap generated productTypes
    collapsePattern pat =
      pat
        { pt_dcs = filter (not . impliedRelation) (pt_dcs pat),
          pt_ids = [k | k <- pt_ids pat, not (any (sameStatement k) (genIdentities gen))],
          pt_rls = [r | r <- pt_rls pat, not (any (sameStatement r) (genRules gen))],
          pt_vds = [v | v <- pt_vds pat, not (any (sameStatement v) (genViews gen))],
          pt_Reprs = mapMaybe explicitRepresentation (pt_Reprs pat)
        }
    impliedRelation :: P_Relation -> Bool
    impliedRelation d =
      any (sameRelation d) (genRelations gen)
        && dec_prps d
        `Set.isSubsetOf` Set.fromList [P_Uni, P_Tot, P_Map] -- MAP is how a context writes UNI and TOT together
        && isNothing (dec_label d)
        && null (dec_defaults d)
        && isNothing (dec_pragma d)
        && null (dec_Mean d)
        && isNothing (dec_records d)
    explicitRepresentation :: P_Representation -> Maybe P_Representation
    explicitRepresentation r
      | reprdom r /= Object = Just r
      | otherwise = (\cpts -> r {reprcpts = cpts}) <$> NE.nonEmpty (filter (`notElem` map (PCpt . cdname) productTypes) (NE.toList (reprcpts r)))

-- | A relation is known by its name and its signature.
sameRelation :: P_Relation -> P_Relation -> Bool
sameRelation a b = dec_nm a == dec_nm b && dec_sign a == dec_sign b

-- | A generated identity, rule or view has the name of its concept and the place of the concept definition.
sameStatement :: (Named a, Traced a) => a -> a -> Bool
sameStatement a b = name a == name b && origin a == origin b
