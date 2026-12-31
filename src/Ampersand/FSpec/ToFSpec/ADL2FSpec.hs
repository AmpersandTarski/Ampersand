{-# LANGUAGE DuplicateRecordFields #-}

module Ampersand.FSpec.ToFSpec.ADL2FSpec
  ( makeFSpec,
  )
where

import Ampersand.ADL1
import Ampersand.ADL1.DerivedViews (inlineViews, viewDefinitions, viewDefinitionsInOrder)
import Ampersand.Basics hiding (Identity)
import Ampersand.Classes
import Ampersand.Core.AbstractSyntaxTree (geq, largerConcepts, sessionConcept, smallerConcepts)
import qualified Ampersand.Core.AbstractSyntaxTree as AST
import Ampersand.Core.ShowAStruct
import Ampersand.FSpec.Crud
import Ampersand.FSpec.FSpec
import Ampersand.FSpec.ToFSpec.ADL2Plug
import Ampersand.FSpec.ToFSpec.Calc
import Ampersand.FSpec.ToFSpec.ConceptTables
import Ampersand.FSpec.ToFSpec.NormalForms
import Ampersand.FSpec.ToFSpec.Populated
import Ampersand.Misc.HasClasses
import qualified RIO.List as L
import qualified RIO.NonEmpty as NE
import qualified RIO.NonEmpty.Partial as PARTIAL
import qualified RIO.Set as Set
import qualified RIO.Text as T

{- The FSpec-datastructure should contain all "difficult" computations. This data structure is used by all sorts of rendering-engines,
such as the code generator, the functional-specification generator, and future extensions. -}
makeFSpec ::
  (HasFSpecGenOpts env) =>
  env ->
  A_Context ->
  FSpec
makeFSpec env context =
  FSpec
    { fsName = name context,
      fsLabel = ctxlbl context,
      originalContext = Just context,
      fspos = ctxpos context,
      plugInfos = allplugs,
      interfaceS = fSpecAllInterfaces, -- interfaces specified in the Ampersand script
      roleInterfaces = fSpecRoleInterfaces,
      interfaceG =
        [ ifc | ifc <- interfaceGen, let ctxrel = objExpression (ifcObj ifc), isIdent ctxrel
                                                                                && source ctxrel
                                                                                == ONE
                                                                                || ctxrel
                                                                                `notElem` map (objExpression . ifcObj) fSpecAllInterfaces, view genInterfacesL env -- generated interfaces
        ],
      fDeriveProofs = deriveProofs env context,
      fRoleRuls =
        L.nub
          [ (role', rule) -- fRoleRuls says which roles maintain which rules.
            | rule <- toList (allRules context),
              role' <- maintainersOf rule
          ],
      fMaintains = fMaintains',
      fRoles =
        zip
          -- Roles are equal by name, and one role occurs in many places: in a MAINTAINS or SERVICE statement, after FOR, in an ISA statement.
          -- The occurrences of one name are merged, because a role reaches an interface through the hierarchy
          -- without the label that its own FOR clause may give it, and only a SERVICE statement says that it is a service (issue #1376).
          ( (map mergeRoleOccurrences . NE.groupAllWith name)
              ( (map arRole . Set.toList . allRoleRules $ context)
                  <> concatMap rolesInRoleTerm (concatMap ifcRoleTerms (ctxifcs context))
                  <> concatMap ifcRoles (ctxifcs context)
                  <> concat [[arsSpec ri, arsGen ri] | ri <- ctxRoleIsas context] -- a role in a ROLE ... ISA ... statement is a role (issue #1376)
              )
          )
          [0 ..],
      fallRules = allRules context,
      vrules = Set.filter isUserDefined (allRules context),
      grules = Set.filter (not . isUserDefined) (allRules context),
      invariants = Set.filter (not . fIsSignal) (allRules context),
      signals = Set.filter fIsSignal (allRules context),
      allConjuncts = allConjs,
      allConjsPerRule = fSpecAllConjsPerRule,
      allConjsPerDecl = fSpecAllConjsPerDecl,
      allConjsPerConcept = fSpecAllConjsPerConcept,
      vquads = allQuads,
      allUsedDecls = bindedRelationsIn context,
      vrels = relsDefdInContext,
      cptTType = ctxReprType context,
      fsisa = L.nub . concatMap genericAndSpecifics . gens $ context,
      vpatterns = mergeByName . patterns $ context,
      vgens = gens context,
      vIndices = identities context,
      vviews = viewDefs context,
      lookupView = lookupView',
      getDefaultViewForConcept = getDefaultViewForConcept',
      getAllViewsForConcept = getAllViewsForConcept',
      conceptDefs = ctxcds context,
      fSexpls = Set.fromList $ ctxps context <> concatMap ptxps (patterns context),
      metas = ctxmetas context,
      crudInfo = mkCrudInfo (concs context) relsDefdInContext fSpecAllInterfaces,
      atomsInCptIncludingSmaller = atomValuesOf initialpopsDefinedInScript, -- TODO: Write in a nicer way, like `atomsBySmallestConcept`
      atomsBySmallestConcept = \cpt ->
        Set.map apLeft
          . pairsinexpr
          . foldl' (.-.) (EDcI cpt)
          . map (handleType cpt)
          . smallerConcepts
          $ cpt,
      tableContents = tblcontents contextinfo popsWithViews (map fst orderedViewDefs),
      pairsInExpr = pairsinexpr,
      applyViolText = apply_viol_text,
      allViolations =
        [ (r, vs)
          | r <- toList (allRules context),
            let vs = ruleviolations r,
            not (null vs)
        ],
      allExprs = expressionsIn context `Set.union` expressionsIn allConjs,
      fcontextInfo = contextinfo,
      ftypologies = multiKernels contextinfo,
      largestConcept = getLargestConcept,
      specializationsOf = smallerConcepts,
      generalizationsOf = largerConcepts,
      allEnforces = fSpecAllEnforces,
      fDerivedViews = orderedViewDefs,
      fForeignKeys = view foreignKeysL env,
      fSchemaViews = view schemaViewsL env,
      isSignal = fIsSignal,
      conceptLabel = AST.conceptLabel context
    }
  where
    mergeByName :: [Pattern] -> [Pattern]
    mergeByName [] = []
    mergeByName (h : tl) = h' : otherNamedPats
      where
        (sameNamePats, otherNamedPats) = L.partition (\pat -> name h == name pat) tl
        h' = foldr merge h sameNamePats
        merge p1 p2 =
          A_Pat
            { ptnm = name p1,
              ptlbl = mLabel p1 <|> mLabel p2,
              ptpos = ptpos p1,
              ptend = ptend p1,
              ptrls = ptrls p1 <> ptrls p2,
              ptgns = ptgns p1 <> ptgns p2,
              ptdcs = ptdcs p1 <> ptdcs p2,
              ptrrs = ptrrs p1 <> ptrrs p2,
              ptcds = ptcds p1 <> ptcds p2,
              ptrps = ptrps p1 <> ptrps p2,
              ptups = ptups p1 <> ptups p2,
              ptids = ptids p1 <> ptids p2,
              ptvds = ptvds p1 <> ptvds p2,
              ptxps = ptxps p1 <> ptxps p2,
              ptenfs = ptenfs p1 <> ptenfs p2
            }
    mergeRoleOccurrences :: NE.NonEmpty Role -> Role
    mergeRoleOccurrences rs =
      (NE.head rs)
        { rlLbl = listToMaybe (mapMaybe rlLbl (NE.toList rs)),
          rlIsService = any rlIsService rs
        }
    hierarchy :: RoleHierarchy
    hierarchy = roleHierarchy (ctxRoleIsas context)
    -- A rule is a process rule when a role maintains it, or when a statement SIGNAL r TO t says with whom its violations lie (issue #1802).
    fIsSignal :: Rule -> Bool
    fIsSignal r = not (null (maintainersOf r)) || name r `elem` map aplRule (ctxPlacements context)

    getLargestConcept cpt = case largerConcepts cpt of
      [] -> cpt
      x : _ -> getLargestConcept x
    handleType :: A_Concept -> A_Concept -> Expression
    handleType gen spc = EDcI gen .:. EDcI spc .:. EDcI gen -- TODO: check if this is correct
    -- Purpose: to be able to handle types when computing atom values of a concept including smaller concepts.
    fMaintains' :: Role -> Rules
    fMaintains' role' = Set.filter f (allRules context)
      where
        f rule = role' `elem` maintainersOf rule
    pairsinexpr :: Expression -> AAtomPairs
    pairsinexpr = fullContents contextinfo popsWithViews
    -- The derived relations that are views (issue #1744), in creation order.
    orderedViewDefs :: [(Relation, Expression)]
    orderedViewDefs = viewDefinitionsInOrder (viewDefinitions fSpecAllEnforces)
    -- A view has the population of its defining term. The evaluator of the compiler gets
    -- that population as if it were declared, so that every term that reads the view, in a
    -- rule, an interface or `ampersand validate`, means the same here as in the database.
    -- A definition may read a view defined before it, hence the fold.
    popsWithViews :: [Population]
    popsWithViews = foldl' addView initialpopsDefinedInScript orderedViewDefs
      where
        addView pops (rel, definition) =
          pops
            <> [ ARelPopu
                   { popsrc = source rel,
                     poptgt = target rel,
                     popdcl = rel,
                     popps = fullContents contextinfo pops definition
                   }
               ]

    -- Purpose: to write a rule violation in Text as specified in the user's script,
    -- to be used in error messages too.
    apply_viol_text :: Rule -> AAtomPair -> Text
    apply_viol_text rule violPair =
      case rrviol rule of
        Nothing -> "(" <> showA (apLeft violPair) <> ", " <> showA (apRight violPair) <> ")"
        Just pv -> pairsegs
          where
            pairsegs :: Text
            pairsegs =
              let (h NE.:| tl) = NE.map totext . ppv_segs $ pv
               in foldl' (<>) h tl
            totext :: PairViewSegment Expression -> Text
            totext (PairViewText _ str) = str
            totext (PairViewExp _ Src expr) = lrToText apLeft expr
            totext (PairViewExp _ Tgt expr) = lrToText apRight expr
            lrToText :: (AAtomPair -> AAtomValue) -> Expression -> Text
            lrToText g expr =
              case fmap (showA . apRight) . toList . Set.filter (\ap -> g violPair == apLeft ap) . pairsinexpr $ expr of
                [h] -> h
                [] -> ""
                xs -> "{" <> T.intercalate ", " xs <> "}"
    ruleviolations :: Rule -> AAtomPairs
    ruleviolations r =
      case formalExpression r of
        EEqu (antExpr, consExpr) ->
          let cra = pairsinexpr antExpr
              crc = pairsinexpr consExpr
           in (cra Set.\\ crc) `Set.union` (crc Set.\\ cra)
        EInc (antExpr, consExpr) ->
          let cra = pairsinexpr antExpr
              crc = pairsinexpr consExpr
           in cra Set.\\ crc
        expr ->
          -- Rule without |- or =, treat as invariant: expr must be empty
          pairsinexpr (notCpl expr)
    contextinfo = ctxInfo context
    fSpecAllEnforces = ctxEnforces context ++ concatMap ptenfs (patterns context)
    fSpecAllInterfaces :: [Interface]
    fSpecAllInterfaces = ctxifcs context
    fSpecRoleInterfaces :: Role -> [Interface]
    fSpecRoleInterfaces role' = filter (forThisRole role') fSpecAllInterfaces
    forThisRole :: Role -> Interface -> Bool
    forThisRole role' interf = case ifcRoles interf of
      [] -> True -- interface is for all roles
      rs -> role' `elem` rs

    initialpopsDefinedInScript =
      [ let dcl = popdcl (NE.head eqclass)
         in ARelPopu
              { popsrc = source dcl,
                poptgt = target dcl,
                popdcl = dcl,
                popps = Set.unions [popps pop | pop <- NE.toList eqclass]
              }
        | eqclass <- eqCl popdcl [pop | pop@ARelPopu {} <- populations]
      ]
        <> [ ACptPopu
               { popcpt = popcpt (NE.head eqclass),
                 popas = (L.nub . concat) [popas pop | pop <- NE.toList eqclass]
               }
             | eqclass <- eqCl popcpt [pop | pop@ACptPopu {} <- populations]
           ]
      where
        populations = ctxpopus context <> concatMap ptups (patterns context)
    allConjs = makeAllConjs env (allRules context)
    fSpecAllConjsPerRule :: [(Rule, NE.NonEmpty Conjunct)]
    fSpecAllConjsPerRule = converseNE [(conj, rc_orgRules conj) | conj <- allConjs]
    -- A conjunct that reads a view is affected by every relation the view reads, transitively
    -- (issue #1744): the conjunct is listed with those relations and their concepts as well,
    -- so that a transaction on them re-evaluates it.
    fSpecAllConjsPerDecl = converse [(conj, L.nub (toList (bindedRelationsIn (rcConjunct conj)) <> toList (bindedRelationsIn (inlined conj)))) | conj <- allConjs]
    fSpecAllConjsPerConcept =
      converse
        [ (conj, L.nub $ smaller (source e) <> smaller (target e))
          | conj <- allConjs,
            e <- L.nub (toList (modifyablesByInsOrDel (rcConjunct conj)) <> toList (modifyablesByInsOrDel (inlined conj)))
        ]
      where
        smaller :: A_Concept -> [A_Concept]
        smaller cpt = L.nub $ cpt : smallerConcepts cpt
    inlined :: Conjunct -> Expression
    inlined = inlineViews orderedViewDefs . rcConjunct
    allQuads = quadsOfRules env (allRules context)
    relsDefdInContext :: Relations
    relsDefdInContext = relsDefdIn context

    -- A role that is ISA a maintaining role maintains the rule as well (issue #1376).
    maintainersOf :: Rule -> [Role]
    maintainersOf r = L.nub . concatMap (Set.toList . rolesBelow hierarchy) $ directMaintainers
      where
        directMaintainers = case rrkind r of
          UserDefined -> rolesFromScript
          Propty prp dcl
            | prp == Uni && isUni (EDcD dcl) -> [] -- Enforced by the database
            | prp == Inj && isInj (EDcD dcl) -> [] -- Enforced by the database
            | otherwise -> rolesFromScript
          Identity _ -> []
          UnionDef _ -> []
          Enforce _ _ ->
            [ Role
                { pos = origin r,
                  rlName = nameOfExecEngineRole,
                  rlLbl = Nothing,
                  rlIsService = False
                }
            ]
          where
            rolesFromScript = L.nub . map arRole . Set.toList . Set.filter forThisRule . udefRoleRules $ context
            forThisRule :: A_RoleRule -> Bool
            forThisRule x = name r == arRule x
    isUserDefined rul =
      case rrkind rul of
        UserDefined -> True
        Propty _ _ -> False
        Identity _ -> False
        Enforce _ _ -> False
        UnionDef _ -> False
    -- Lookup view by id in fSpec.
    lookupView' :: Name -> Maybe ViewDef
    lookupView' viewId =
      case filter (\v -> name v == viewId) $ viewDefs context of
        [] -> Nothing -- Will be caught by static analysis
        [vd] -> Just vd
        vds -> fatal ("Multiple views with id " <> fullName viewId <> ": " <> tshow (map name vds)) -- Will be caught by static analysis

    -- get all views for a specific concept and all larger concepts.
    getAllViewsForConcept' :: A_Concept -> [ViewDef]
    getAllViewsForConcept' concpt =
      [vd | cpt <- concpt : largerConcepts concpt, vd <- viewDefs context, fromMaybe False (vdcpt vd `geq` cpt)]

    -- viewsOfThisConcept :: A_Concept -> [ViewDef]
    -- viewsOfThisConcept cpt = filter isForConcept $ viewDefs context
    --   where
    --     isForConcept :: ViewDef -> Bool
    --     isForConcept vd = vdcpt vd == cpt

    -- Return the default view for cpt, which is either the view for cpt itself (if it has one) or the view for
    -- cpt's smallest superconcept that has a default view. Return Nothing if there is no default view.
    -- TODO: needs refactoring due to overcomplication caused by bitrot.
    getDefaultViewForConcept' :: A_Concept -> Maybe ViewDef
    getDefaultViewForConcept' concpt =
      case [ vd | cpt <- sortSpecific2Generic (concpt : largerConcepts concpt), vd <- viewDefs context, vdIsDefault vd, fromMaybe False (vdcpt vd `geq` cpt)
           ]
        <> getAllViewsForConcept' concpt of
        vd : _ -> Just vd
        [] -> Nothing
      where
        -- \| This function returns a list of the same concepts, but in an ordering such that if for any two elements a and b in the
        --   list, if a is more specific than b, a will be to the left of b in the resulting list.
        sortSpecific2Generic :: [A_Concept] -> [A_Concept]
        sortSpecific2Generic = go []
          where
            go xs [] = xs
            go xs (y : ys) = case [y' | y' <- L.nub ys, y' `elem` Set.fromList (smallerConcepts y)] of
              [] -> go (xs ++ [y]) ys
              _ : _ -> go xs (ys ++ [y])

    --------------
    -- making plugs
    --------------
    allplugs = genPlugs -- all generated plugs
    genPlugs = InternalPlug <$> makeGeneratedSqlPlugs env context conceptsWithATable
    -- Only concepts that some generated query enumerates get a concept table
    -- of their own; see issue #1672.
    conceptsWithATable = conceptsNeedingATable env context allConjs
    --      where
    -- qlfname :: PlugSQL -> PlugSQL
    -- qlfname x = case T.uncons . view namespaceL $ env of
    --   Nothing -> x
    --   Just (c, tl) ->
    --     x
    --       { sqlname =
    --           withNameSpace
    --             [ case toNamePart (T.cons c tl) of
    --                 Nothing -> fatal "Not a valid NamePart."
    --                 Just np -> np
    --             ]
    --             $ name x
    --       }

    -- TODO151210 -> Plug A is overbodig, want A zit al in plug r
    -- CONTEXT Temp
    -- PATTERN Temp
    -- r::A*B[TOT].
    -- t::E*ECps[UNI].
    -- ENDPATTERN
    -- ENDCONTEXT
    {-
        **************************************
        * Plug E                               *
        * I  [INJ,SUR,UNI,TOT,SYM,ASY,TRN,RFX] *
        * t  [UNI]                             *
        **************************************
        * Plug ECps                            *
        * I  [INJ,SUR,UNI,TOT,SYM,ASY,TRN,RFX] *
        **************************************
        * Plug B                               *
        * I  [INJ,SUR,UNI,TOT,SYM,ASY,TRN,RFX] *
        **************************************
        * Plug A                               *
        * I  [INJ,SUR,UNI,TOT,SYM,ASY,TRN,RFX] *
        **************************************
        * Plug r                               *
        * I  [INJ,SUR,UNI,TOT,SYM,ASY,TRN,RFX] *
        * r  [TOT]                             *
        **************************************
    -}
    -------------------
    -- END: making plugs
    -------------------
    -------------------
    -- making interfaces
    -------------------
    -- interfaces (type BoxItem) can be generated from a basic ontology. That is: they can be derived from a set
    -- of relations together with property constraints. That is what interfaceG does.
    -- This is meant to help a developer to build his own list of interfaces, by providing a set of interfaces that works.
    -- The developer may relabel attributes by names of his own choice.
    -- This is easier than to invent a set of interfaces from scratch.

    -- Rule: a interface must be large enough to allow the required transactions to take place within that interface.
    -- Attributes of an BoxItem have unique names within that BoxItem.

    --- generation of interfaces:
    --  Ampersand generates interfaces for the purpose of quick prototyping.
    --  A script without any mention of interfaces is supplemented
    --  by a number of interface definitions that gives a user full access to all data.
    --  Step 1: select and arrange all relations to obtain a set cRels of total relations
    --          to ensure insertability of entities (signal relations are excluded)
    cRels =
      toList
        $ Set.filter isTot toconsider
        `Set.union` (Set.map flp . Set.filter (not . isTot) . Set.filter isSur $ toconsider)
      where
        toconsider = Set.map EDcD relsDefdInContext
    --  Step 2: select and arrange all relations to obtain a set dRels of injective relations
    --          to ensure deletability of entities (signal relations are excluded)
    dRels =
      toList
        $ Set.filter isInj toconsider
        `Set.union` (Set.map flp . Set.filter (not . isInj) . Set.filter isUni $ toconsider)
      where
        toconsider = Set.map EDcD relsDefdInContext
    --  Step 3: compute longest sequences of total expressions and longest sequences of injective expressions.
    maxTotPaths, maxInjPaths :: [NE.NonEmpty Expression]
    maxTotPaths = map (NE.:| []) cRels -- note: instead of computing the longest sequence, we take sequences of length 1, the function clos1 below is too slow!
    maxInjPaths = map (NE.:| []) dRels -- note: instead of computing the longest sequence, we take sequences of length 1, the function clos1 below is too slow!
    --    Warshall's transitive closure algorithm, adapted for this purpose:
    --     clos1 :: [Expression] -> [[Expression]]
    --     clos1 xs
    --      = foldl' f [ [ x ] | x<-xs] (nub (map source xs) `Set.intersection` nub (map target xs))
    --        where
    --          f :: [[Expression]] -> A_Concept -> [[Expression]]
    --          f q x = q <> [l <> r | l <- q, x == target (last l),
    --                                 r <- q, x == source (head r), null (l `Set.intersection` r)]

    --  Step 4: i) generate interfaces starting with INTERFACE concept: I[Concept]
    --          ii) generate interfaces starting with INTERFACE concepts: V[ONE*Concept]
    --          note: based on a theme one can pick a certain set of generated interfaces (there is not one correct set)
    --                default theme => generate interfaces from the clos total expressions and clos injective expressions (see step1-3).
    --                student theme => generate interface for each concept with relations where concept is source or target (note: step1-3 are skipped)
    defaultGeneratedCruds :: Cruds
    defaultGeneratedCruds =
      Cruds
        { crudOrig = Origin "Defaults generated by automatic interface generator.",
          crudC = True,
          crudR = True,
          crudU = True,
          crudD = True
        }
    interfaceGen = step4a <> step4b
    step4a :: [Interface]
    step4a =
      let recur :: [NE.NonEmpty Expression] -> [ObjectDef]
          recur es =
            [ ObjectDef
                { objPos = orig,
                  objPlainName = Just . toText1Unsafe . showA $ t,
                  objlbl = Nothing,
                  objExpression = t,
                  objcrud = defaultGeneratedCruds,
                  objmView = Nothing,
                  objmsub = Just . Box orig (target t) (simpleBoxHeader orig) . map BxExpr $ recur [PARTIAL.fromList pth | pth <- map NE.tail $ NE.toList cl, not (null pth)]
                }
              | cl <- eqCl NE.head es,
                let t = NE.head . NE.head $ cl
            ]
            where
              orig = Origin "generated recur object: step 4a - default theme"
          -- es is a list of expression lists, each with at least one expression in it. They all have the same source concept (i.e. source.head)
          -- Each expression list represents a path from the origin of a box to the attribute.
          -- 16 Aug 2011: (recur es) is applied once where es originates from (maxTotPaths `Set.union` maxInjPaths) both based on clos
          -- Interfaces for I[Concept] are generated only for concepts that have been analysed to be an entity.
          -- These concepts are collected in gPlugConcepts
          gPlugConcepts :: [A_Concept]
          gPlugConcepts = [c | InternalPlug plug@TblSQL {} <- genPlugs, (c, _) <- take 1 (cLkpTbl plug)]
          -- Each interface gets all attributes that are required to create and delete the object.
          -- All total attributes must be included, because the interface must allow an object to be deleted.
          plugPaths :: [NE.NonEmpty Expression]
          plugPaths =
            [ pth | pth <- L.nub (maxTotPaths <> maxInjPaths), (source . NE.head) pth `elem` gPlugConcepts
            ]
          f :: NE.NonEmpty (NE.NonEmpty Expression) -> Maybe (A_Concept, NE.NonEmpty ObjectDef)
          f cl =
            case recur $ NE.toList cl of
              [] -> Nothing
              h : tl ->
                if isIdent (objExpression h) && null tl
                  then Nothing -- exclude concept A without cRels or dRels (i.e. A in Scalar without total associations to other plugs)
                  else
                    Just
                      ( source . NE.head . NE.head $ cl,
                        h NE.:| tl
                      )
       in [ Ifc
              { ifcIsAPI = False,
                ifcIsTransactional = False,
                ifcname = name c,
                ifclbl = Nothing,
                ifcObj =
                  let orig = Origin "generated object: step 4a - default theme"
                   in ObjectDef
                        { objPos = orig,
                          objPlainName = Just $ fullName1 c,
                          objlbl = Nothing,
                          objExpression = EDcI c,
                          objcrud = defaultGeneratedCruds,
                          objmView = Nothing,
                          objmsub = Just . Box orig c (simpleBoxHeader orig) . map BxExpr $ NE.toList objattributes
                        },
                ifcPos = Origin "generated interface: step 4a - default theme",
                ifcPurpose = "Interface " <> fullName c <> " has been generated by Ampersand.",
                ifcRoles = [],
                ifcRoleTerms = []
              }
            | (c, objattributes) <- mapMaybe f $ eqCl (source . NE.head) plugPaths
          ]
    -- end otherwise: default theme
    -- end stap4a
    step4b -- generate lists of concept instances for those concepts that have a generated INTERFACE in step4a
      =
      [ Ifc
          { ifcIsAPI = False,
            ifcIsTransactional = False,
            ifcname = nm,
            ifclbl = Nothing,
            ifcObj =
              let orig = Origin "generated object: step 4b"
               in ObjectDef
                    { objPos = orig,
                      objPlainName = Just $ fullName1 nm,
                      objlbl = Nothing,
                      objExpression = EDcI ONE,
                      objcrud = defaultGeneratedCruds,
                      objmView = Nothing,
                      objmsub = Just . Box orig ONE (simpleBoxHeader orig) $ [BxExpr att]
                    },
            ifcPos = ifcPos ifcc,
            ifcPurpose = ifcPurpose ifcc,
            ifcRoles = [],
            ifcRoleTerms = []
          }
        | ifcc <- step4a,
          let toNamePart' txt = case try2Namepart txt of
                Left (Left msg) -> fatal $ "Not a valid NamePart: `" <> txt <> "`: " <> msg
                Left (Right np) -> np
                Right np -> np
              c = source (objExpression (ifcObj ifcc))
              nm' :: Int -> Name
              nm' i =
                mkName ConceptName
                  . NE.reverse
                  $ (toNamePart' . plural (ctxlang context) $ localNameOf c <> (if i == 0 then mempty else tshow i))
                  NE.:| reverse (nameSpaceOf (name c))
              nm = case [nm' i | i <- [0 ..], nm' i `notElem` map name (ctxifcs context)] of
                [] -> fatal "impossible"
                h : _ -> h
              att =
                ObjectDef
                  { objPos = Origin "generated attribute object: step 4b",
                    objPlainName = Just $ fullName1 c,
                    objlbl = Nothing,
                    objExpression = EDcV (Sign sessionConcept c),
                    objcrud = defaultGeneratedCruds,
                    objmView = Nothing,
                    objmsub = Nothing
                  }
      ]

----------------------
-- END: making interfaces
----------------------

tblcontents :: ContextInfo -> [Population] -> [Relation] -> PlugSQL -> [[Maybe AAtomValue]]
tblcontents ci ps viewRels plug =
  case plug of
    BinSQL {}
      -- The view of a derived relation holds no rows of its own (issue #1744).
      | any ((`elem` viewRels) . rsDcl) (dLkpTbl plug) -> []
    BinSQL {} ->
      let expr = case dLkpTbl plug of
            [store] ->
              if rsStoredFlipped store
                then EFlp . EDcD . rsDcl $ store
                else EDcD . rsDcl $ store
            ss -> fatal ("Exactly one relation sould be stored in BinSQL. However, there are " <> tshow (length ss))
       in [[(Just . apLeft) p, (Just . apRight) p] | p <- toList $ fullContents ci ps expr]
    TblSQL {} ->
      -- TODO15122010 -> remove the assumptions (see comment data PlugSQL)
      -- attributes are assumed to be in the order kernel+other,
      -- where NULL in a kernel attribute implies NULL in the following kernel attributes
      -- and the first attribute is unique and not null
      -- (r,s,t)<-mLkpTbl: s is assumed to be in the kernel, attExpr t is expected to hold r or (flp r), s and t are assumed to be different
      case attributes plug of
        [] -> fatal "no attributes in plug."
        f : fs ->
          (L.nub . L.transpose)
            ( map Just (toList cAtoms)
                : [ case fExp of
                      EDcI c -> [if a `elem` atomValuesOf ps c then Just a else Nothing | a <- toList cAtoms]
                      _ -> [(lkp att a . fullContents ci ps) fExp | a <- toList cAtoms]
                    | att <- fs,
                      let fExp = attExpr att
                  ]
            )
          where
            cAtoms = (atomValuesOf ps . source . attExpr) f
            lkp :: SqlAttribute -> AAtomValue -> AAtomPairs -> Maybe AAtomValue
            lkp att a pairs =
              case [p | p <- toList pairs, a == apLeft p] of
                [] -> Nothing
                [p] -> Just (apRight p)
                ps' ->
                  fatal
                    . T.unlines
                    $ [ "There is an attempt to populate multiple values into ",
                        "     the row of table `" <> text1ToText (showUnique plug) <> "`, where id = " <> tshow (showValADL a) <> ":",
                        "     Values to be inserted in field `" <> (text1ToText . sqlColumNameToText1 . attSQLColName $ att) <> "` are: " <> tshow (map (showValADL . apRight) ps'),
                        "",
                        "ps: " <> T.intercalate ("\n  |" <> tshow (length ps) <> " ") (fmap tshow ps),
                        "",
                        "ps': " <> tshow ps'
                      ] -- this has happened before due to:
                      --    when using --dev flag
                      --  , when there are violations
                      --  , when you have INCLUDE \"MinimalAST.xlsx\" in formalampersand.)
                      --  , when a relation in formalAmpersand is declared UNI, but actually it isn't.

-- convenient function to give a Box header without keyvalues
simpleBoxHeader :: Origin -> HTMLtemplateCall
simpleBoxHeader orig = HTMLtemplateCall {pos = orig, btType = toText1Unsafe "FORM", btKeys = []}

-- | the function mkUniqueNames ensures case-insensitive unique names like sql plug names
-- mkUniqueNames :: [PlugSQL] -> [PlugSQL]
-- mkUniqueNames = go []
--   where
--     go :: [Name] -> [PlugSQL] -> [PlugSQL]
--     go taken xs =
--       [ p
--         | cl <- eqCl (T.toLower . fullName) xs,
--           p <- -- each equivalence class cl contains (identified a) with the same map toLower (name p)
--             if name (NE.head cl) `elem` taken || length cl > 1
--               then [setlocalName (postpend (tshow i) (localName p)) p | (p, i) <- zip (NE.toList cl) [(1 :: Int) ..]]
--               else NE.toList cl
--       ]
--     setlocalName :: NamePart -> PlugSQL -> PlugSQL
--     setlocalName np p = p {sqlname = updatedName np p}
