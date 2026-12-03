-- | Edits on the context of a twin.
--
-- A twin holds its context in the form that the compiler writes back from the A-structure
-- ('Ampersand.Core.A2P_Converters.aCtx2pCtx'), in which every relation in a term has its full signature.
-- An edit therefore needs no knowledge of the typechecker:
-- an occurrence of @r[A*B]@ is bound to the declaration of @r[A*B]@ and to no other.
module Ampersand.Twin.Context
  ( renameRelationIn,
  )
where

import Ampersand.Basics
import Ampersand.Core.ParseTree
import Ampersand.Twin.Terms (renameRelation)

-- | @renameRelationIn old sgn new@ renames the declaration of @old[sgn]@ to @new@,
--   and with it every place that refers to it:
--   the terms of rules (with their violations), identities, views, enforcements and interfaces,
--   the populations and the purposes of the relation.
--   A relation with the same name and another signature keeps its name.
renameRelationIn :: Name -> P_Sign -> Name -> P_Context -> P_Context
renameRelationIn old sgn new ctx =
  ctx
    { ctx_pats = inPattern <$> ctx_pats ctx,
      ctx_rs = terms <$> ctx_rs ctx,
      ctx_ds = declaration <$> ctx_ds ctx,
      ctx_ks = terms <$> ctx_ks ctx,
      ctx_vs = terms <$> ctx_vs ctx,
      ctx_ifcs = (\ifc -> ifc {ifc_Obj = terms (ifc_Obj ifc)}) <$> ctx_ifcs ctx,
      ctx_ps = purpose <$> ctx_ps ctx,
      ctx_pops = population <$> ctx_pops ctx,
      ctx_enfs = terms <$> ctx_enfs ctx
    }
  where
    -- Every structure that holds terms is a functor over its primitives; a primitive is a term of one leaf.
    terms :: (Functor f) => f TermPrim -> f TermPrim
    terms = fmap prim
    prim p = case renameRelation old sgn new (Prim p) of
      Prim q -> q
      _ -> p
    inPattern pat =
      pat
        { pt_rls = terms <$> pt_rls pat,
          pt_dcs = declaration <$> pt_dcs pat,
          pt_ids = terms <$> pt_ids pat,
          pt_vds = terms <$> pt_vds pat,
          pt_xps = purpose <$> pt_xps pat,
          pt_pop = population <$> pt_pop pat,
          pt_enfs = terms <$> pt_enfs pat
        }
    declaration d
      | dec_nm d == old && dec_sign d == sgn = d {dec_nm = new}
      | otherwise = d
    purpose p = case pexObj p of
      PRef2Relation r | bound r -> p {pexObj = PRef2Relation (r {p_nrnm = new})}
      _ -> p
    population p = case p of
      P_RelPopu {p_nmdr = r} | bound r || unsignedButBound p r -> p {p_nmdr = r {p_nrnm = new}}
      _ -> p
    bound r = name r == old && p_mbSign r == Just sgn
    -- A population may name its relation without a signature and give source and target apart.
    unsignedButBound p r =
      name r
        == old
        && isNothing (p_mbSign r)
        && p_src p
        == Just (pSrc sgn)
        && p_tgt p
        == Just (pTgt sgn)
