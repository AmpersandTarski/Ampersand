-- | Property tests for joining the contexts of a system (@CONTEXT A INCLUDES B@).
--
--   The compiler joins the context it compiles with every context that this one reaches.
--   A thing of another context gets the label of that context as a prefix ('flattenSystem').
--   The properties below state, for arbitrary contexts:
--
--   * giving every name a prefix ('qualifyContext') changes nothing else, identifies no two things,
--     and yields disjoint names for two prefixes;
--   * a context that includes nothing is joined to itself;
--   * an included context contributes its names with the prefix, and nothing else;
--   * a context that is reached along two paths contributes its names once;
--   * a name whose prefix is the name of its own context refers to the thing without that prefix;
--   * a context whose references carry a prefix can be printed and parsed again,
--     and the parser refuses a relation that is declared with a prefix.
--
--   They are the executable counterparts of the theorems on references
--   in the Lean session @proofs/multicontext@ (proof-track claim PRF-11).
module Ampersand.Test.MultiContext.QualifyProperties
  ( doAllQualifyPropertyTests,
  )
where

import Ampersand.ADL1.PrettyPrinters (prettyPrint)
import Ampersand.Basics
import Ampersand.Core.ParseTree
import Ampersand.Input.ADL1.CtxError (Guarded (..))
import Ampersand.Input.Parsing (parseCtx)
import Ampersand.Input.Qualify
import Ampersand.Test.Parser.ArbitraryTree ()
import qualified RIO.List as L
import qualified RIO.Map as Map
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T
import Test.QuickCheck

doAllQualifyPropertyTests :: (HasLogFunc env) => RIO env Bool
doAllQualifyPropertyTests = and <$> traverse run properties
  where
    run :: (HasLogFunc env) => (Text, Property) -> RIO env Bool
    run (nm, prop) = do
      result <- liftIO $ quickCheckWithResult checkArgs prop
      if isSuccess result
        then logInfo . display $ "\x2705 Passed: " <> nm
        else do
          logError . display $ "\x2757\x2757\x2757 Failed: " <> nm
          -- The end of the counterexample, where the explanation is: an arbitrary context can be very large.
          logError . display . T.takeEnd 3000 . T.pack . output $ result
      pure (isSuccess result)
    checkArgs =
      stdArgs
        { maxSuccess = 100,
          maxSize = 15, -- the same size as the parser round trip, to keep the suite quick
          chatty = False
        }

properties :: [(Text, Property)]
properties =
  [ ("An empty prefix changes no name.", property prop_emptyPrefix),
    ("Every name gets the prefix, except the names of the Ampersand system.", property prop_everyNameQualified),
    ("Qualifying identifies no two names.", property prop_injective),
    ("Two aliases yield disjoint names.", property prop_disjoint),
    ("A nested include yields the names of both aliases.", property prop_nested),
    ("The name of the context and the kinds of names are preserved.", property prop_preserves),
    ("A context whose references carry a prefix can be printed and parsed again.", property prop_roundtrip),
    ("The parser refuses a relation that is declared with a prefix.", property prop_prefixedDeclaration),
    ("The concept names are among the names.", property prop_conceptNames),
    ("A context that includes nothing is joined to itself.", property prop_noInclusion),
    ("An included context contributes its names with the prefix.", property prop_included),
    ("A name with the name of its own context as prefix refers to the name without it.", property prop_ownPrefix),
    ("A context that is reached along two paths contributes its names once.", property prop_diamond)
  ]

-- | An alias as a script can write it. The reserved name spaces are left out,
--   because the compiler refuses them as an alias.
newtype Alias = Alias NamePart
  deriving (Show)

instance Arbitrary Alias where
  arbitrary = elements (map mk ["old", "new", "Reg", "Lib", "x", "Copy2"])
    where
      mk txt = case try2Namepart txt of
        Right np -> Alias np
        _ -> fatal ("Not a valid alias in the test: " <> txt)

-- | All names that the traversal visits, in the order of the traversal.
namesOf :: P_Context -> [Name]
namesOf = getConst . traverseNames (\_ nm -> Const [nm])

qualified :: [NamePart] -> Name -> Name
qualified ns nm
  | isReservedName nm = nm
  | otherwise = withNameSpace ns nm

prop_emptyPrefix :: P_Context -> Property
prop_emptyPrefix ctx = namesOf (qualifyContext [] ctx) === namesOf ctx

prop_everyNameQualified :: Alias -> P_Context -> Property
prop_everyNameQualified (Alias a) ctx =
  namesOf (qualifyContext [a] ctx) === map (qualified [a]) (namesOf ctx)

prop_injective :: Alias -> P_Context -> Property
prop_injective (Alias a) ctx =
  Set.size (Set.fromList (namesOf (qualifyContext [a] ctx))) === Set.size (Set.fromList (namesOf ctx))

prop_disjoint :: Alias -> Alias -> P_Context -> Property
prop_disjoint (Alias a) (Alias b) ctx =
  a
    /= b
    ==> counterexample
      ("shared names: " <> show (Set.toList shared))
      (all isReservedName shared)
  where
    shared = namesIn a `Set.intersection` namesIn b
    namesIn x = Set.fromList (namesOf (qualifyContext [x] ctx))

prop_nested :: Alias -> Alias -> P_Context -> Property
prop_nested (Alias outer) (Alias inner) ctx =
  namesOf (qualifyContext [outer] (qualifyContext [inner] ctx)) === namesOf (qualifyContext [outer, inner] ctx)

prop_preserves :: Alias -> P_Context -> Property
prop_preserves (Alias a) ctx =
  conjoin
    [ counterexample "the name of the context changed" (ctx_nm ctx' === ctx_nm ctx),
      counterexample "the kind of a name changed" (map nameType (namesOf ctx') === map nameType (namesOf ctx)),
      counterexample "the local part of a name changed" (map localName (namesOf ctx') === map localName (namesOf ctx)),
      counterexample "the number of declarations changed" (sizes ctx' === sizes ctx)
    ]
  where
    ctx' = qualifyContext [a] ctx
    sizes c =
      [ length (ctx_pats c),
        length (ctx_rs c),
        length (ctx_ds c),
        length (ctx_cs c),
        length (ctx_ks c),
        length (ctx_rrules c),
        length (ctx_reprs c),
        length (ctx_vs c),
        length (ctx_gs c),
        length (ctx_ifcs c),
        length (ctx_ps c),
        length (ctx_pops c),
        length (ctx_metas c),
        length (ctx_enfs c)
      ]

-- | Printing a context whose references carry a prefix yields a script that the parser accepts,
--   and in which the same names occur.
--   The things it declares keep their names: a statement declares a thing in its own context,
--   so the name it declares holds no dot ('prop_prefixedDeclaration').
prop_roundtrip :: Alias -> P_Context -> Property
prop_roundtrip (Alias a) ctx =
  case parseCtx "qualified context" (prettyPrint ctx') of
    Errors err -> counterexample (T.unpack . T.unlines $ tshow (NE.toList err) : T.lines (prettyPrint ctx')) False
    Checked (parsed, _) _ ->
      counterexample
        ("names that the printed script lost: " <> show (Set.toList (expected `Set.difference` found)))
        . counterexample ("names that the printed script gained: " <> show (Set.toList (found `Set.difference` expected)))
        $ found
        == expected
      where
        found = Set.fromList (map fullName (namesOf (withoutContainers parsed)))
        expected = Set.fromList (map fullName (namesOf (withoutContainers ctx')))
  where
    ctx' = declaredAsWritten ctx (qualifyContext [a] ctx)
    -- A concept definition records the pattern in which it was written.
    -- A script does not print that name: the parser derives it from the place of the definition.
    -- An arbitrary context can record a pattern that does not exist, so the comparison leaves it out.
    -- The same holds for the source and target of a population that was read from a spreadsheet.
    withoutContainers c =
      c
        { ctx_cs = map forget (ctx_cs c),
          ctx_pops = map untyped (ctx_pops c),
          ctx_pats = [pat {pt_cds = map forget (pt_cds pat), pt_pop = map untyped (pt_pop pat)} | pat <- ctx_pats c]
        }
      where
        forget cd = cd {cdfrom = CONTEXT (ctx_nm c)}
        untyped pop = case pop of
          P_RelPopu {} -> pop {p_src = Nothing, p_tgt = Nothing}
          P_CptPopu {} -> pop

-- | The context with prefixed names, in which every thing that a statement declares has the name of the original.
declaredAsWritten :: P_Context -> P_Context -> P_Context
declaredAsWritten orig ctx =
  ctx
    { ctx_pats = zipWith pattern' (ctx_pats orig) (ctx_pats ctx),
      ctx_rs = zipWith rule (ctx_rs orig) (ctx_rs ctx),
      ctx_ds = zipWith relation (ctx_ds orig) (ctx_ds ctx),
      ctx_cs = zipWith conceptDef (ctx_cs orig) (ctx_cs ctx),
      ctx_ks = zipWith ident (ctx_ks orig) (ctx_ks ctx),
      ctx_vs = zipWith viewDef (ctx_vs orig) (ctx_vs ctx),
      ctx_ifcs = zipWith interface (ctx_ifcs orig) (ctx_ifcs ctx),
      ctx_enfs = zipWith enforce (ctx_enfs orig) (ctx_enfs ctx)
    }
  where
    pattern' o p =
      p
        { pt_nm = pt_nm o,
          pt_rls = zipWith rule (pt_rls o) (pt_rls p),
          pt_dcs = zipWith relation (pt_dcs o) (pt_dcs p),
          pt_cds = zipWith conceptDef (pt_cds o) (pt_cds p),
          pt_ids = zipWith ident (pt_ids o) (pt_ids p),
          pt_vds = zipWith viewDef (pt_vds o) (pt_vds p),
          pt_enfs = zipWith enforce (pt_enfs o) (pt_enfs p)
        }
    rule o r = r {rr_nm = rr_nm o}
    relation o d = d {dec_nm = dec_nm o}
    -- A component is a relation that the concept definition declares, so its name is a declared name as well.
    conceptDef o cd = cd {cdname = cdname o, cdcomps = zipWith component <$> cdcomps o <*> cdcomps cd}
    component o c = c {cmp_name = cmp_name o}
    ident o i = i {ix_name = ix_name o}
    viewDef o v = v {vd_nm = vd_nm o}
    interface o i = i {ifc_Name = ifc_Name o}
    enforce o e = e {penfNm = penfNm o}

-- | A statement declares a thing in its own context, so the parser refuses a relation whose name has a prefix.
prop_prefixedDeclaration :: Alias -> P_Context -> P_Relation -> Property
prop_prefixedDeclaration (Alias a) base rel =
  case parseCtx "prefixed declaration" (prettyPrint ctx) of
    Errors _ -> property True
    Checked _ _ -> counterexample (T.unpack (prettyPrint ctx)) False
  where
    ctx = qualifyContext [a] ((emptied base) {ctx_ds = [rel]})

prop_conceptNames :: P_Context -> Property
prop_conceptNames ctx =
  counterexample
    (show (L.sort (Set.toList (conceptNamesOf ctx))))
    (conceptNamesOf ctx `Set.isSubsetOf` Set.fromList (namesOf ctx))

-- | A system of contexts for a test: the viewer comes first, and an edge is includer, included and alias.
systemOf :: [(Text, P_Context)] -> [(Text, Text, NamePart)] -> System
systemOf nodes edges =
  System
    { sysViewer = key (maybe "" fst (listToMaybe nodes)),
      sysNodes = Map.fromList [(key nm, SystemNode (key nm) ctx) | (nm, ctx) <- nodes],
      sysEdges =
        Map.fromListWith
          (flip (<>))
          [(key from, [SystemEdge OriginUnknown (key target) alias (Just alias)]) | (from, target, alias) <- edges],
      sysNamed = [],
      sysFrontends = []
    }
  where
    key nm = (T.unpack nm <> ".adl", nm)

-- | A context without declarations, with the name and the language of the given one.
emptied :: P_Context -> P_Context
emptied ctx =
  ctx
    { ctx_pats = [],
      ctx_rs = [],
      ctx_ds = [],
      ctx_cs = [],
      ctx_ks = [],
      ctx_rrules = [],
      ctx_risas = [],
      ctx_reprs = [],
      ctx_vs = [],
      ctx_gs = [],
      ctx_ifcs = [],
      ctx_ps = [],
      ctx_pops = [],
      ctx_metas = [],
      ctx_enfs = []
    }

-- | The purposes of the interfaces of an included context are not joined.
--   The interfaces themselves are, until the types have been checked.
withoutInterfaces :: P_Context -> P_Context
withoutInterfaces ctx =
  ctx
    { ctx_ps = filter (not . isInterfacePurpose) (ctx_ps ctx),
      ctx_pats = [pat {pt_xps = filter (not . isInterfacePurpose) (pt_xps pat)} | pat <- ctx_pats ctx]
    }
  where
    isInterfacePurpose p = case pexObj p of
      PRef2Interface _ -> True
      _ -> False

joined :: System -> (P_Context -> Property) -> Property
joined sys check = case flattenSystem sys of
  Errors err -> counterexample (show (NE.toList err)) False
  Checked ctx _ -> check ctx

prop_noInclusion :: P_Context -> Property
prop_noInclusion arbitraryCtx =
  joined (systemOf [("V", ctx)] []) $ \result ->
    conjoin
      [ namesOf result === namesOf ctx,
        length (ctx_metas result) === length (ctx_metas ctx)
      ]
  where
    ctx = unprefixed arbitraryCtx

-- | An arbitrary context can declare two views, rules or interfaces with the same name and no position.
--   The compiler tells such declarations apart by their position, and gives up on them when it joins contexts.
--   A script that is read from a file always has positions, so the properties leave such doubles out.
withoutDoubles :: P_Context -> P_Context
withoutDoubles ctx =
  ctx
    { ctx_vs = L.nubBy ((==) `on` vd_nm) (ctx_vs ctx),
      ctx_rs = L.nubBy ((==) `on` rr_nm) (ctx_rs ctx),
      ctx_ifcs = L.nubBy ((==) `on` ifc_Name) (ctx_ifcs ctx)
    }

prop_included :: Alias -> P_Context -> Property
prop_included (Alias a) arbitraryCtx =
  joined (systemOf [("V", emptied ctx), ("J", ctx)] [("V", "J", a)])
    $ \result ->
      Set.fromList (namesOf result) === Set.fromList (namesOf (qualifyContext [a] (withoutInterfaces ctx)))
  where
    ctx = withoutDoubles (unprefixed arbitraryCtx)

-- | A name whose prefix is the name of its own context refers to a thing of that context.
--   So giving every name of a context the name of that context as a prefix changes no name of the joined context.
prop_ownPrefix :: P_Context -> Property
prop_ownPrefix arbitraryCtx =
  joined (systemOf [("J", qualifyContext [own] ctx)] [])
    $ \result -> namesOf result === namesOf ctx
  where
    ctx = withoutDoubles (unprefixed arbitraryCtx)
    own = case try2Namepart "J" of
      Right np -> np
      _ -> fatal "J is a name part"

-- | The context with every name without its prefix, except the names of the Ampersand system.
--   An arbitrary context refers with a prefix to contexts that it does not include,
--   and the compiler refuses such a reference (DC-27), so the properties of a system start from names without one.
unprefixed :: P_Context -> P_Context
unprefixed = runIdentity . traverseNames (const (Identity . plain))
  where
    plain nm
      | isReservedName nm = nm
      | otherwise = mkName (nameType nm) (localName nm NE.:| [])

prop_diamond :: Alias -> Alias -> Alias -> P_Context -> Property
prop_diamond (Alias b) (Alias c) (Alias d) arbitraryCtx =
  let ctx = withoutDoubles (unprefixed arbitraryCtx)
   in b
        /= c
        ==> joined
          ( systemOf
              [("V", emptied ctx), ("B", emptied ctx), ("C", emptied ctx), ("D", ctx)]
              [("V", "B", b), ("V", "C", c), ("B", "D", d), ("C", "D", d)]
          )
          $ \result ->
            conjoin
              [ counterexample "the names of the shared context" $ case Set.toList (Set.map (take 1 . nameSpaceOf) (Set.filter (not . isReservedName) (Set.fromList (namesOf result)))) of
                  prefixes -> property (length prefixes <= 1),
                counterexample "the relations of the shared context" (length (ctx_ds result) <= length (ctx_ds ctx))
              ]
