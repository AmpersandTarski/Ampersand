{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Ampersand.FSpec.ToFSpec.CreateFspec
  ( Recipe (..),
    --  , BuildStep(Grind)
    --  , StartContext(..)
    --  , MetaModel(..)
    createFspec,
    pCtx2Fspec,
    grindInto,
    MetaModel (..),
    cartesianProductWarnings,
    --  , script
    --  , merge
    --  , andThen
  )
where

import Ampersand.ADL1
import Ampersand.ADL1.P2A_Converters (pCtx2aCtx)
import Ampersand.Basics
import Ampersand.Core.A2P_Converters (aRelation2pRelation)
import Ampersand.Core.ParseTree (mkPConcept, relaxedRules)
import Ampersand.Core.ShowAStruct (showA, showAQualified)
import Ampersand.FSpec.FSpec
import Ampersand.FSpec.Instances
import Ampersand.FSpec.Oscillation (warnOscillationRisk)
import Ampersand.FSpec.SQL (SqlQuery (..), prettySQLQuery)
import Ampersand.FSpec.ToFSpec.ADL2FSpec (makeFSpec)
import Ampersand.FSpec.ToFSpec.ConceptTables (termsThatEnumerate)
import Ampersand.FSpec.ToFSpec.NormalForms (conjNF)
import Ampersand.FSpec.ToFSpec.ViolationAtoms (Machinery (..), addViolationAtoms, declarationsOf)
import Ampersand.FSpec.Transformers
import Ampersand.Input
import Ampersand.Input.Qualify (traverseNames)
import Ampersand.Misc.HasClasses
import Ampersand.Runners (logLevel)
import Ampersand.Types.Config (HasRunner, runnerL)
import qualified Data.Functor.Identity as I
import RIO.Char (toUpper)
import RIO.List (sortOn)
import qualified RIO.List as L
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T

-- | creating an FSpec is based on command-line options.
--   It follows a recipe for translating a P_Context (the parsed user script) into an FSpec (the type-checked and enriched result).
--   Ampersand parses its script (userScript) and adds semantics to it, depending on the recipe.
--   Currently, two semantic interpretations are available: FormalAmpersand and PrototypeContext.
--   (There may be more in the future.)
--   There are two relevant operations to take notice of to understand this code:
--    * mergeContexts :: P_Context -> P_Context -> P_Context
--      To merge two contexts means to take the union of the respective sets in the context.
--      mergeContexts behaves almost like a union operator.
--      Its result is a P_Context because the result must be typechecked as a whole.
--    * grind transformers :: FSpec -> P_Context
--      Grinding means to analyse the script down to the binary relations that constitute the metamodel.
--      It assembles these relations to form a valid P_Context.

--   Explanation Grind:
--     The "Grind" option is used for RAP because the "grinded" user script lands in the RAP-database.
--     The function pCtx2Fspec checks the user script for type errors, yielding 'userFspc'.
--     Grinding provides a minimal metamodel, which is devoid of empty relations.

--   Explanation RAP
--     The entire FormalAmpersand metamodel is called 'faScript' in the code below.
--     It is merged into the result so the RAP-database can hold the grinded results of any valid Ampersand script.
--     The metamodel FormalAmpersand is also incorporated in the database, so
--     RAP can populate this metamodel with grinded user scripts for showing an Atlas.
--     It also incorporates PrototypeContext because RAP is a running application.

--   Explanation Prototype
--     The "Prototype" option is used to generate prototypes. It combines the user script
--     with some meta concepts and relations from the prototype context. Furthermore a few management interfaces are added.
--     That is why 'one' is the combination of the user script (uCtx) and the prototype context (pCtx).
--     NOTE! different than with the RAP recipe, we don't want the metaModel of the PrototypeContext, but the context itself
--     Next step is to grind 'one' using the PrototypeContext transformers. That will give us the meta-population in 'two'
--     We return the combination of 'one' and 'two'
--     The compiler typechecks the combination because a user might inadvertedly use concepts from the prototype context.
--     In that case he is in for a suprise, but at least the system does not land on its back.
createFspec ::
  (HasDirOutput env, HasFSpecGenOpts env, HasRunner env) =>
  RIO env (Guarded FSpec)
createFspec =
  do
    env <- ask
    let recipe = view recipeL env
        -- An application that runs needs the rules that make violation atoms; a check or a document needs their declarations only.
        machinery = case recipe of
          Prototype -> Running
          RAP -> Running
          Standard -> Declarations
          Grind -> Declarations
    parsedScript <- snd <$> (parseFilesTransitive =<< view rootFileL)
    -- The P_Context of the user's sourceFile, with what the compiler adds for relaxed invariants
    -- and for violations that lie with an actor (issue #1802).
    -- The argument holds the contexts that the recipe joins with the script afterwards.
    -- The type checks that these additions need see the declarations of those contexts,
    -- so that a rule of the script may use the relations of PrototypeContext (issue #1807).
    let userScriptWith :: [P_Context] -> Guarded P_Context
        userScriptWith ambient = parsedScript >>= hardenRelaxedInvariants env ambient >>= addViolationAtoms env machinery ambient
        userScript = userScriptWith []
    pContext <-
      case recipe of
        Standard -> do
          -- A script that names a relation of PrototypeContext is checked with the declaration of that relation,
          -- so that `ampersand check` accepts what `ampersand proto` accepts. Any other script stays as it is.
          prototypeContextScript <- parsePrototypeContext
          pure $ do
            script <- parsedScript
            pcScript <- prototypeContextScript
            case usedDeclarationsOf pcScript script of
              Nothing -> userScript
              Just prelude -> (`mergeContexts` prelude) <$> userScriptWith [prelude]
        Grind -> do
          formalAmpersandScript <- parseFormalAmpersand
          let userFspc = do
                faScript <- formalAmpersandScript
                checkFormalAmpersandTransformers env faScript
                userScr <- userScript
                pCtx2Fspec env userScr
          grindInto FormalAmpersand userFspc
        Prototype -> do
          prototypeContextScript <- parsePrototypeContext
          let guardedOne = do
                pcScript <- prototypeContextScript
                userPCtx <- userScriptWith [pcScript]
                checkPrototypeContextTransformers env pcScript
                pure $ userPCtx `mergeContexts` pcScript -- this is done to typecheck the combination
          let oneFspec = pCtx2Fspec env =<< guardedOne -- this is done to typecheck the combination
          guardedTwo <- grindInto PrototypeContext oneFspec
          pure $ do
            one <- guardedOne
            two <- guardedTwo
            pure (one `mergeContexts` two)
        RAP -> do
          -- combine userscript, formalAmpersand and prototypeContext
          formalAmpersandScript <- parseFormalAmpersand
          prototypeContextScript <- parsePrototypeContext
          let guardedOne = do
                faScript <- formalAmpersandScript
                pcScript <- prototypeContextScript
                rapPCtx <- userScriptWith [pcScript, faScript]
                pure $ rapPCtx `mergeContexts` pcScript `mergeContexts` faScript
          let oneFspec = pCtx2Fspec env =<< guardedOne -- this is done to typecheck the combination
          -- build a prototype with the combination
          guardedTwo <- grindInto PrototypeContext oneFspec
          pure $ do
            pcScript <- prototypeContextScript
            one <- guardedOne
            two <- guardedTwo
            checkPrototypeContextTransformers env pcScript
            pure (one `mergeContexts` two `mergeContexts` pcScript)
    pure (pCtx2Fspec env =<< pContext)

-- | The declarations of the relations of a prelude that a script names and does not declare itself,
--   with the representations and classifications of their concepts. Nothing if the script names none.
usedDeclarationsOf :: P_Context -> P_Context -> Maybe P_Context
usedDeclarationsOf prelude script
  | null used = Nothing
  | otherwise =
      Just
        decls
          { ctx_pats = [],
            ctx_cs = [],
            ctx_ds = used,
            ctx_reprs = [r | r <- ctx_reprs decls <> concatMap pt_Reprs (ctx_pats decls), any (`elem` concepts) (reprcpts r)],
            ctx_gs = [g | g <- ctx_gs decls <> concatMap pt_gns (ctx_pats decls), specific g `elem` concepts]
          }
  where
    decls = declarationsOf prelude
    names = getConst (traverseNames (\_ nm -> Const (Set.singleton nm)) script)
    declared = ctx_ds script <> concatMap pt_dcs (ctx_pats script)
    used =
      [ d
        | d <- ctx_ds decls <> concatMap pt_dcs (ctx_pats decls),
          dec_nm d `Set.member` names,
          not (any (\own -> dec_nm own == dec_nm d && dec_sign own == dec_sign d) declared)
      ]
    concepts = concatMap (\d -> [pSrc (dec_sign d), pTgt (dec_sign d)]) used

-- | make sure that the relations defined in formalampersand.adl are in sync with the transformers of formal ampersand.
checkFormalAmpersandTransformers :: (HasFSpecGenOpts env, HasRunner env) => env -> P_Context -> Guarded ()
checkFormalAmpersandTransformers env x =
  case pCtx2Fspec env x of
    Errors err ->
      fatal
        . T.intercalate "\n  "
        $ ["Formal Ampersand script does not compile:"]
        <> concatMap (T.lines . tshow) (NE.toList err)
        <> [tshow (length (NE.toList err)) <> " errors found in checkFormalAmpersandTransformers."]
    Checked fSpecOfx _ -> compareSync (transformersFormalAmpersand fSpecOfx) (instanceList fSpecOfx)

-- | make sure that the relations defined in prototypecontext.adl are in sync with the transformers of prototypecontext.
checkPrototypeContextTransformers :: (HasFSpecGenOpts env, HasRunner env) => env -> P_Context -> Guarded ()
checkPrototypeContextTransformers env x =
  case pCtx2Fspec env x of
    Errors err ->
      fatal
        . T.intercalate "\n  "
        $ ["The relations defined in prototypecontext.adl are not in sync with the transformers of prototypecontext:"]
        <> concatMap (T.lines . tshow) (NE.toList err)
        <> [tshow (length (NE.toList err)) <> " errors found in checkPrototypeContextTransformers."]
    Checked fSpecOfx _ -> compareSync (transformersPrototypeContext fSpecOfx) (instanceList fSpecOfx)

compareSync :: [Transformer] -> [Relation] -> Guarded ()
compareSync ts rs = case (filter (not . hasmatchingRel) ts, filter (not . hasmatchingTransformer) rs) of
  ([], []) -> pure ()
  (ts', rs') ->
    fatal
      . T.intercalate "\n  "
      $ [ "Error: There are one or more unmatched relations and transformers that are not in sync.",
          "Please report this to the AmpersandTarski team at",
          "https://github.com/AmpersandTarski/Ampersand/issues/new/choose",
          ""
        ]
      <> (snd <$> sortOn fst errorItems)
    where
      errorItems :: [(Text, Text)]
      errorItems =
        [ (tshow src <> tshow tgt <> tshow nm, tshow nm <> "[" <> tshow src <> "*" <> tshow tgt <> "] is in transformers.hs, but not in .adl")
          | Transformer nm src tgt _ <- ts'
        ]
          <> [ (tshow (source rel) <> tshow (target rel) <> tshow rel, tshow rel <> " is in " <> tshow (origin rel) <> ", but not in transformers.hs")
               | rel <- rs'
             ]
  where
    hasmatchingRel :: Transformer -> Bool
    hasmatchingRel t = any (isMatch t) rs
    hasmatchingTransformer :: Relation -> Bool
    hasmatchingTransformer rel = any (`isMatch` rel) ts
    isMatch :: Transformer -> Relation -> Bool
    isMatch (Transformer nm src tgt _) rel =
      name rel
        == nm
        && name (source rel)
        == src
        && name (target rel)
        == tgt

data MetaModel = FormalAmpersand | PrototypeContext
  deriving (Eq, Ord, Enum, Bounded, Show)

instance Named MetaModel where
  name FormalAmpersand = case try2Name ContextName "FormalAmpersand" of
    Left msg -> fatal $ "MetaModel FormalAmpersand: " <> msg
    Right (nm, _) -> nm
  name PrototypeContext = case try2Name ContextName "PrototypeContext" of
    Left msg -> fatal $ "MetaModel PrototypeContext: " <> msg
    Right (nm, _) -> nm

transformer2pop :: Transformer -> P_Population
transformer2pop tr =
  P_RelPopu
    { p_src = Nothing {- of moet dit zijn: Just (mkPConcept (tSrc tr)) ?? -},
      p_tgt = Nothing {- of moet dit zijn: Just (mkPConcept (tTrg tr)) ?? -},
      pos = MeatGrinder, -- TODO trace to origin
      p_nmdr =
        PNamedRel
          { pos = MeatGrinder, -- TODO trace to origin
            p_nrnm = tRel tr,
            p_mbSign =
              Just
                ( P_Sign
                    (mkPConcept (tSrc tr))
                    (mkPConcept (tTrg tr))
                )
          },
      p_popps = tPairs tr
    }

-- | The 'grindInto' function lifts a model to the population of a metamodel.
--   The model is "ground" with respect to a metamodel defined in transformersFormalAmpersand,
--   The result is delivered as a (Guarded) P_Context, so it can be merged with other Ampersand results.
grindInto :: (HasDirOutput env, HasFSpecGenOpts env, HasRunner env) => MetaModel -> Guarded FSpec -> RIO env (Guarded P_Context)
grindInto metamodel specification = do
  env <- ask
  pContextOfMetaModel <- case metamodel of
    FormalAmpersand -> parseFormalAmpersand
    PrototypeContext -> parsePrototypeContext
  let pCtx = do
        let transformers =
              ( case metamodel of
                  FormalAmpersand -> transformersFormalAmpersand <$> specification
                  PrototypeContext -> transformersPrototypeContext <$> specification
              )
        allTransformers <- filter (not . null . tPairs) <$> transformers
        guardedFSpecOfMetaModel <- pCtx2Fspec env <$> pContextOfMetaModel
        fSpecOfMetaModel <- guardedFSpecOfMetaModel
        specName <- name <$> specification
        pure
          PCtx
            { ctx_nm = prependToPlainName "Grinded_" specName,
              ctx_lbl = Nothing,
              ctx_pos = [],
              ctx_lang = Nothing,
              ctx_markup = Nothing,
              ctx_pats = [],
              ctx_rs = [],
              ctx_ds = aRelation2pRelation <$> instanceList fSpecOfMetaModel,
              ctx_cs = [],
              ctx_ks = [],
              ctx_rrules = [],
              ctx_risas = [],
              ctx_reprs = reprList . fcontextInfo $ fSpecOfMetaModel,
              ctx_vs = [],
              ctx_gs = [],
              ctx_ifcs = [],
              ctx_ps = [],
              ctx_pops = map transformer2pop allTransformers,
              ctx_metas = [],
              ctx_enfs = []
            }
  return pCtx

-- | A context relaxes an invariant of a context it includes by assigning the rule to a role
--   (@ROLE User MAINTAINS new.totalR@). The rule is then a business constraint in that context:
--   its violations are signalled to users. This is how a migration treats the invariants that the
--   desired system has and the existing system lacks.
--
--   For every relaxed invariant @u@ the compiler adds what the method of
--   "Data Migration under a Changing Schema in Ampersand" (RAMiCS 2024, section 4.1, steps 3 and 4) prescribes:
--   a relation @fixed_u@ that registers what satisfies @u@, a rule that is enforced to fill it,
--   and a blocking invariant that keeps what is registered from violating @u@ again.
--   So a violation that a user has repaired cannot return, and once the last violation is repaired
--   everything that the rule applied to is held to it.
--
--   The additions are made as script text, from the rule as the type checker understands it,
--   because the signature of the relation is the signature of the rule.
--
--   The contexts in @ambient@ are the ones that the recipe joins with the script afterwards;
--   the type check of the rules sees their declarations (issue #1807).
hardenRelaxedInvariants :: (HasFSpecGenOpts env, HasRunner env) => env -> [P_Context] -> P_Context -> Guarded P_Context
hardenRelaxedInvariants env ambient pCtx = case relaxedRules (ctx_metas pCtx) of
  [] -> pure pCtx
  relaxed -> do
    aCtx <- pCtx2aCtx env (L.foldl' mergeContexts skeleton (map declarationsOf ambient))
    let rules = Set.toList (udefrules aCtx)
        additions =
          [ (ns, rule)
            | (ns, ruleName) <- relaxed,
              rule <- take 1 (filter ((== ruleName) . fullName) rules),
              -- A script that states the blocking rule itself keeps its own version.
              -- That is also the case for a script that the compiler exported.
              blockName ns rule `notElem` map fullName (ctx_rs pCtx <> concatMap pt_rls (ctx_pats pCtx))
          ]
    if null additions
      then pure pCtx
      else do
        generated <- traverse hardening (L.groupBy ((==) `on` fst) (sortOn fst additions))
        pure (L.foldl' mergeContexts pCtx generated)
  where
    -- A statement declares a thing in its own context, so the script text declares the added things without a prefix.
    -- After parsing, the added things get the prefix of the context whose rules are relaxed.
    -- The terms keep the names of the joined context, which refer to the things of that context.
    hardening :: [(Text, Rule)] -> Guarded P_Context
    hardening group = do
      let ns = maybe "" fst (listToMaybe group)
          added = concat [[localName' "fixed" rule, localName' "fix" rule, localName' "block" rule] | (_, rule) <- group]
          prefixed nm
            | null (nameSpaceOf nm) && localNameOf nm `elem` added = withNameSpace (nameSpaceParts ns) nm
            | otherwise = nm
      (parsed, _) <- parseCtx "the hardening of relaxed invariants" (T.unlines (["CONTEXT Hardening"] <> concatMap (addition . snd) group <> ["ENDCONTEXT"]))
      pure (I.runIdentity (traverseNames (const (I.Identity . prefixed)) parsed))
    nameSpaceParts :: Text -> [NamePart]
    nameSpaceParts ns =
      [ case try2Namepart part of
          Right np -> np
          Left (Right np) -> np
          Left (Left msg) -> fatal ("Not a name space of a relaxed rule: " <> msg)
        | part <- T.split (== '.') ns,
          not (T.null part)
      ]
    localName' :: Text -> Rule -> Text
    localName' prefix rule = prefix <> capitalise (localNameOf rule)
    -- The script may refer to what is added here, for instance to show the registered pairs in an interface.
    -- So the signature of a relaxed rule is taken from the declarations and the relaxed rules alone.
    skeleton :: P_Context
    skeleton =
      pCtx
        { ctx_pats = map bare (ctx_pats pCtx),
          ctx_rs = filter isRelaxed (ctx_rs pCtx),
          ctx_ks = [],
          ctx_rrules = [],
          ctx_risas = [],
          ctx_vs = [],
          ctx_ifcs = [],
          ctx_ps = [],
          ctx_pops = [],
          ctx_enfs = []
        }
    bare pat =
      pat
        { pt_rls = filter isRelaxed (pt_rls pat),
          pt_RRuls = [],
          pt_RIsas = [],
          pt_ids = [],
          pt_vds = [],
          pt_xps = [],
          pt_pop = [],
          pt_enfs = []
        }
    isRelaxed :: P_Rule TermPrim -> Bool
    isRelaxed r = fullName r `elem` map snd (relaxedRules (ctx_metas pCtx))
    blockName :: Text -> Rule -> Text
    blockName ns rule = (if T.null ns then "" else ns <> ".") <> localName' "block" rule
    capitalise :: Text -> Text
    capitalise t = case T.uncons t of
      Just (c, rest) -> T.cons (toUpper c) rest
      Nothing -> ""
    addition :: Rule -> [Text]
    addition rule =
      [ "RELATION " <> fixed <> signature,
        "MEANING " <> quoted ("This pair satisfies the rule " <> fullName rule <> ", and has to keep satisfying it."),
        "ENFORCE " <> qualified "fix" <> " : " <> fixed <> signature <> " >: " <> satisfied,
        "RULE " <> qualified "block" <> " : " <> blocked,
        "MEANING " <> quoted ("What satisfies the rule " <> fullName rule <> " keeps satisfying it."),
        "MESSAGE " <> quoted ("A violation of " <> fullName rule <> " that has been repaired cannot return.")
      ]
      where
        expr = formalExpression rule
        signature = "[" <> fullName (source expr) <> "*" <> fullName (target expr) <> "]"
        qualified prefix = localName' prefix rule
        fixed = qualified "fixed"
        par e = "(" <> showAQualified e <> ")"
        -- What satisfies the rule, and the rule restricted to what is registered.
        (satisfied, blocked) = case expr of
          EInc (l, r) -> (par l <> " /\\ " <> par r, fixed <> signature <> " /\\ " <> par l <> " |- " <> par r)
          EEqu (l, r) -> (par l <> " /\\ " <> par r, fixed <> signature <> " /\\ (" <> par l <> " \\/ " <> par r <> ") |- " <> par l <> " /\\ " <> par r)
          _ -> (par expr, fixed <> signature <> " |- " <> par expr)
        quoted t = "\"" <> T.filter (/= '"') t <> "\""

-- | A term may not ask for all atoms of a concept whose atoms cannot be listed,
--   such as a concept of type INTEGER: every integer exists, and no table holds
--   them (issue #1727).
checkEnumerations :: env -> FSpec -> Guarded ()
checkEnumerations env fSpec =
  case originalContext fSpec of
    Nothing -> pure ()
    Just context ->
      case termsThatEnumerate env context (allConjuncts fSpec) of
        [] -> pure ()
        e : es -> Errors (fmap complaint (e :| es))
      where
        complaint ((orig, what), cpt) =
          CTXE orig
            $ "A term in "
            <> what
            <> " needs all atoms of the concept "
            <> fullName cpt
            <> ", which has the type "
            <> tshow (ctxReprType context cpt)
            <> ".\n  The atoms of a concept of that type cannot be listed: every one of them exists, whether or not it is in use."
            <> "\n  A term asks for all of them with I["
            <> fullName cpt
            <> "], with V, or with a complement over "
            <> fullName cpt
            <> "."
            <> "\n  Bound the term by a relation, for example r~;r in place of I["
            <> fullName cpt
            <> "]."

pCtx2Fspec :: (HasFSpecGenOpts env, HasRunner env) => env -> P_Context -> Guarded FSpec
pCtx2Fspec env c = do
  fSpec <- makeFSpec env <$> pCtx2aCtx env c
  checkEnumerations env fSpec
  checkRowSizes fSpec
  warnCartesianProducts env fSpec
  warnOscillationRisk fSpec
  addWarnings (cartesianProductWarnings env fSpec) $ pure ()
  checkInvariants fSpec
  where
    checkInvariants :: FSpec -> Guarded FSpec
    checkInvariants fSpec =
      if view allowInvariantViolationsL env
        then pure fSpec
        else case violationsOfInvariants fSpec of
          [] -> pure fSpec
          h : tl -> Errors (fmap (mkInvariantViolationsError (applyViolText fSpec)) (h NE.:| tl))

-- | MySQL and MariaDB refuse a table whose row definition exceeds 65535
--   bytes. A wide table of a large typology reaches that limit (issues #838,
--   #1694), and until now the failure surfaced only when the prototype was
--   installed. This check estimates the row size of every generated table the
--   way the database counts it and reports a table that will not fit, with the
--   remedy: mark the root of its hierarchy `MULTITABLE` (issue #1716).
checkRowSizes :: FSpec -> Guarded ()
checkRowSizes fSpec =
  case mapMaybe tooWide [plug | InternalPlug plug <- plugInfos fSpec] of
    [] -> pure ()
    e : es -> Errors (e NE.:| es)
  where
    rowLimit :: Int
    rowLimit = 65535
    tooWide :: PlugSQL -> Maybe CtxError
    tooWide plug
      | bytes > rowLimit =
          Just
            . CTXE (Origin ("the generated table " <> tableName))
            . T.unlines
            $ [ "The table `" <> tableName <> "` would have " <> tshow (length atts) <> " columns and a row definition of about " <> tshow bytes <> " bytes,",
                "  more than the " <> tshow rowLimit <> " bytes that MySQL and MariaDB allow for one table.",
                "  A wide table stores a whole concept hierarchy: one column per concept and one per univalent relation declared on it.",
                "  To store the direct specialisations of a concept in tables of their own, mark it with",
                "    REPRESENT <concept> TYPE MULTITABLE",
                "  or declare fewer univalent relations on the concepts of this hierarchy."
              ]
      | otherwise = Nothing
      where
        tableName = text1ToText (showUnique plug)
        atts = NE.toList (plugAttributes plug)
        -- VARCHAR(255) in utf8mb4 takes 1020 bytes plus 2 length bytes; a TEXT or
        -- BLOB column counts 9 to 12 bytes; plus the timestamp column and a null
        -- bit per nullable column.
        bytes = sum (map (bytesOf . attType) atts) + 4 + (length atts + 7) `div` 8
    bytesOf :: TType -> Int
    bytesOf tt = case tt of
      Alphanumeric -> 1022
      Password -> 1022
      Object -> 1022
      MultiTable -> 1022
      BigAlphanumeric -> 12
      HugeAlphanumeric -> 12
      Binary -> 12
      BigBinary -> 12
      HugeBinary -> 12
      Date -> 3
      DateTime -> 8
      Boolean -> 1
      Integer -> 8
      Float -> 4
      TypeOfOne -> 0

-- | Detect all subexpressions in an Expression that will cause the SQL
--   generator to compute a Cartesian product (i.e. a cross join without an
--   equijoin condition between the two tables).
--
--   Direct Cartesian-producing constructors in SQL.hs:
--
--     * 'EDcV' (when source and target are both not ONE)  — V[A*B] is
--       translated to @FROM tA, tB@
--     * 'EPrd'                                            — rewritten to
--       @l;V;r@ so it always introduces V
--     * 'ECpl' (unless its argument is 'EDcV')            — the complement
--       uses V(sign e) as the closed world
--     * 'ERrs', 'ELrs', 'EDia', 'ERad'                    — translated via
--       right residual / complement, all need cross joins
findCartesianSubexprs :: Expression -> [Expression]
findCartesianSubexprs expr = case expr of
  -- After conjNF, a rule  x |- y  has the form  EUni(ECpl x, y).
  -- The ECpl at the top level is intrinsic to the rule form and does not
  -- by itself cause a Cartesian product in the violations SQL.  We therefore
  -- skip the outer ECpl and continue inside its argument.
  EUni (ECpl x, y) ->
    findCartesianSubexprs x <> findCartesianSubexprs y
  EUni (y, ECpl x) ->
    findCartesianSubexprs y <> findCartesianSubexprs x
  EDcV (Sign s t)
    | s /= ONE && t /= ONE -> [expr]
    | otherwise -> []
  -- V on a single concept (ISgn c) is V[c*c]; a cross join unless c is ONE.
  EDcV (ISgn c)
    | c /= ONE -> [expr]
    | otherwise -> []
  EPrd (l, r) -> expr : findCartesianSubexprs l <> findCartesianSubexprs r
  ECpl e -> case e of
    EDcV _ -> findCartesianSubexprs e -- -V is the empty set, no cartesian
    _ -> expr : findCartesianSubexprs e
  ERrs (l, r) -> expr : findCartesianSubexprs l <> findCartesianSubexprs r
  ELrs (l, r) -> expr : findCartesianSubexprs l <> findCartesianSubexprs r
  EDia (l, r) -> expr : findCartesianSubexprs l <> findCartesianSubexprs r
  ERad (l, r) -> expr : findCartesianSubexprs l <> findCartesianSubexprs r
  -- Recurse into the other subexpressions
  EEqu (l, r) -> findCartesianSubexprs l <> findCartesianSubexprs r
  EInc (l, r) -> findCartesianSubexprs l <> findCartesianSubexprs r
  EIsc (l, r) -> findCartesianSubexprs l <> findCartesianSubexprs r
  EUni (l, r) -> findCartesianSubexprs l <> findCartesianSubexprs r
  EDif (l, r) -> findCartesianSubexprs l <> findCartesianSubexprs r
  ECps (l, r) -> findCartesianSubexprs l <> findCartesianSubexprs r
  EKl0 e -> findCartesianSubexprs e
  EKl1 e -> findCartesianSubexprs e
  EFlp e -> findCartesianSubexprs e
  EBrk e -> findCartesianSubexprs e
  EDcD {} -> []
  EDcI {} -> []
  EBin {} -> []
  EMp1 {} -> []

-- | Warn about every user-defined rule whose expression will cause the SQL
--   generator to compute a Cartesian product.
--
--   In the regular path the warning shows two things:
--
--     * the original Expression (as produced by 'term2Expr', stored in
--       'formalExpression' of the 'Rule'), rendered with @showP@ via
--       'aExpression2pTermPrim';
--     * the offending subexpression that triggers the Cartesian product.
--
--   When @--verbose@ is active (i.e. the runtime log level is at most
--   'LevelInfo'), the warning is extended with
--
--     * the /normalized/ expression as it is offered to the SQL generator
--       ('conjNF' applied to the original expression);
--     * a pretty-printed version of the resulting SQL statement
--       (via 'prettySQLQuery').
warnCartesianProducts ::
  (HasRunner env) =>
  env ->
  FSpec ->
  Guarded ()
warnCartesianProducts env fSpec
  | not verbose = pure () -- silent unless --verbose
  | otherwise = addWarnings warnings $ pure ()
  where
    -- The default log level is LevelInfo; using --verbose lowers it to LevelDebug.
    verbose :: Bool
    verbose = logLevel (view runnerL env) <= LevelDebug

    warnings :: [Warning]
    warnings =
      [ mkCartesianProductWarning
          (rrfps rule)
          ("RULE " <> fullName rule)
          (rrOriginalTerm rule)
          origExpr
          sub
          (Just (normExpr, prettySQL normExpr))
        | rule <- Set.toList (vrules fSpec),
          let origExpr = formalExpression rule,
          -- Search the expression as the SQL generator receives it: normalized
          -- AND anchored, so that rewrites in normStep (e.g. eliminating the
          -- cross join in  x |- I[A]#r  when r is a PROP relation) and the
          -- anchored-complement rewrite actually silence the warning.
          let normExpr = anchorComplements (conjNF env origExpr),
          sub <- findCartesianSubexprs normExpr
      ]

    -- \| Render the SQL query that 'selectExpr' will produce for the
    --   normalized expression, in a human-readable form.
    prettySQL :: Expression -> Text
    prettySQL expr = case prettySQLQuery 6 fSpec expr of
      SqlQueryPlain t -> t
      SqlQueryPretty ls -> T.intercalate "\n" ls
      SqlQuerySimple t -> t

-- | One warning per conjunct whose violation query computes a Cartesian
--   product of two concept tables to evaluate a complement. The violation
--   term is inspected as the SQL generator receives it — normalized and
--   anchored — so after 'anchorComplements' (issue #562) a warning remains
--   only when the term has no complement-free member to anchor on, i.e.
--   when the product is semantically necessary.
--
--   These warnings are always on (unlike 'warnCartesianProducts'): the cost
--   of such a rule grows with the product of two concept populations, which
--   the modeler wants to know before the rule slows down every transaction.
--   With --fail-on-cartesian-product they also make the run fail (exit 46),
--   so a test suite can assert their absence.
cartesianProductWarnings :: env -> FSpec -> [Warning]
cartesianProductWarnings env fSpec =
  [ mkUnavoidableCartesianProductWarning
      (rrfps . NE.head . rc_orgRules $ conj)
      (fullName <$> rc_orgRules conj)
      ((showA . insParentheses) violationTerm)
    | conj <- allConjuncts fSpec,
      let violationTerm = anchorComplements . conjNF env . notCpl . rcConjunct $ conj,
      hasUnanchoredComplement violationTerm
  ]
