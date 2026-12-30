-- | Systems of contexts.
--
--   The statement @CONTEXT A INCLUDES B@ makes everything that context @B@ declares
--   available in context @A@, under the name of @B@ (or an alias) as a prefix.
--   Every context lands on one database. So, a context that is reached along two paths is one context.
--   By default the database of a context carries the name of the context; the statement can give it
--   another name with @NAMED@, and contexts with the same database name land on one database.
--
--   The compiler compiles one context at a time, which we call the viewer.
--   It joins the declarations of the viewer and of every context that the viewer reaches
--   into a single context, in which every thing of another context carries one prefix:
--   the label that the viewer has for that context. This module contains that renaming,
--   as a traversal over the names of a 'P_Context', and the checks on the use of prefixes.
--   The specification is @AmpersandData/FormalAmpersand/MultiContext.adl@.
module Ampersand.Input.Qualify
  ( qualifyContext,
    conceptNamesOf,
    traverseNames,
    traverseNamesWith,
    NameUse (..),
    statementKeys,
    populationKey,
    classifyKey,
    enforceKey,
    purposeKey,
    roleRuleKey,

    -- * Systems of contexts
    ContextKey,
    SystemNode (..),
    SystemEdge (..),
    System (..),
    flattenSystem,
    systemLabels,
    systemDatabases,
  )
where

import Ampersand.Basics
import Ampersand.Core.ParseTree
import Ampersand.Input.ADL1.CtxError
import Ampersand.Input.ADL1.Parser (Frontend (..))
import RIO.Char (isAlphaNum, toLower)
import qualified RIO.List as L
import qualified RIO.Map as Map
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T

-- | The way in which a name occurs in a script.
--   The traversal reports it, so that a caller can treat the kinds of names differently.
data NameUse
  = -- | the name of a concept, where it is defined or where it is used
    ConceptUse
  | -- | the name of a concept in a CLASSIFY statement
    ClassifyUse
  | -- | the name of a concept in a REPRESENT statement
    RepresentUse
  | -- | the name of an interface, where it is defined or where it is referred to
    InterfaceUse
  | -- | the name of any other thing that a context declares:
    --   a relation, rule, identity, view, pattern or enforcement
    ThingUse
  deriving (Eq, Show)

-- | Give every name that the context declares or uses the given name space as a prefix.
--   Names of roles, and the name of the context itself, are left as they are:
--   a role is a function of a person in an organisation, which no context owns.
qualifyContext :: NameSpace -> P_Context -> P_Context
qualifyContext ns = runIdentity . traverseNames (const (Identity . qualify))
  where
    qualify nm
      | isReservedName nm = nm
      | otherwise = withNameSpace ns nm

-- | All names of concepts that occur in a context.
conceptNamesOf :: P_Context -> Set.Set Name
conceptNamesOf = getConst . traverseNames collect
  where
    collect use nm = Const $ case use of
      ThingUse -> Set.empty
      InterfaceUse -> Set.empty
      _ -> Set.singleton nm

-- | A context is identified by the file in which it is found and by its name.
--   Two versions of one context carry the same name and are found in different files.
type ContextKey = (FilePath, Text)

-- | One context of a system, as its script states it.
data SystemNode = SystemNode
  { nodeKey :: !ContextKey,
    -- | the declarations of the context, with the names as its own script writes them
    nodeCtx :: !P_Context
  }

-- | One inclusion: an item of a statement @CONTEXT A INCLUDES B FROM "file" AS alias@.
data SystemEdge = SystemEdge
  { edgeOrigin :: !Origin,
    edgeTarget :: !ContextKey,
    -- | the name of the included context
    edgeName :: !NamePart,
    edgeAlias :: !(Maybe NamePart)
  }

-- | A system of contexts, seen from one of them.
data System = System
  { -- | the context that is being compiled
    sysViewer :: !ContextKey,
    sysNodes :: !(Map.Map ContextKey SystemNode),
    sysEdges :: !(Map.Map ContextKey [SystemEdge]),
    -- | the databases that the inclusion statements name with NAMED: the context, the name and the statement
    sysNamed :: ![(ContextKey, Text, Origin)],
    -- | the front-ends of the system, each with the context whose back-end it talks to
    sysFrontends :: ![(ContextKey, Frontend)]
  }

-- | The database of every context of the system.
--
--   A context lands on the database that an inclusion statement names for it with @NAMED@,
--   or else on a database with the name of the context.
--   Two contexts with the same database name land on one database.
--   A database is installed by one application, that of the context on the database that includes
--   the other contexts on it; so one of them has to include all the others.
--   A database is installed after the databases it reads, so two databases cannot read each other.
--   The result is an error if a context is given two names, if contexts share a database without
--   one of them including the others, or if two databases read each other.
systemDatabases :: System -> Guarded (Map.Map ContextKey Text)
systemDatabases sys = do
  traverse_ oneName (Map.toList namedBy)
  let dbs = Map.fromList [(k, databaseOf k) | k <- Map.keys (sysNodes sys)]
  traverse_ (hasRoot dbs) (L.nub (Map.elems dbs))
  acyclic dbs
  pure dbs
  where
    namedBy :: Map.Map ContextKey [(Text, Origin)]
    namedBy = Map.fromListWith (flip (<>)) [(k, [(d, o)]) | (k, d, o) <- sysNamed sys]
    oneName (k, names) =
      case L.nub (map fst names) of
        _ : _ : _ ->
          mkSystemError
            (map snd names)
            [ "The context " <> snd k <> " lands on two databases: " <> T.intercalate " and " (L.nub (map fst names)) <> ".",
              "  A context lands on one database. Give it one name with NAMED, or leave NAMED out so that its database is called " <> snd k <> "."
            ]
        _ -> pure ()
    -- Without NAMED, the database carries the name of the context.
    -- Two versions of one context carry the same name; they are numbered in the order in which
    -- the inclusion statements of the system mention them, which does not depend on the compiled context.
    databaseOf :: ContextKey -> Text
    databaseOf k = case Map.lookup k namedBy of
      Just ((d, _) : _) -> d
      _ -> case [k' | k' <- mentioned, snd k' == snd k, k' `Map.notMember` namedBy] of
        [_] -> snd k
        same -> snd k <> "_" <> tshow (1 + length (takeWhile (/= k) same))
    mentioned :: [ContextKey]
    mentioned = L.nub ([edgeTarget e | es <- Map.elems (sysEdges sys), e <- es] <> L.sort (Map.keys (sysNodes sys)))
    -- The contexts on one database are installed by one of them, which has to include all the others.
    hasRoot dbs d =
      case [k | (k, d') <- Map.toList dbs, d' == d] of
        members@(_ : _ : _) -> do
          rs <- traverse (\m -> (,) m <$> reached sys {sysViewer = m}) members
          when (null [m | (m, r) <- rs, all (`elem` (m : r)) members])
            $ mkSystemError
              [o | (k, d', o) <- sysNamed sys, k `elem` members, d' == d]
              [ "The contexts " <> T.intercalate ", " (map snd members) <> " land on one database, " <> d <> ", and none of them includes all the others.",
                "  One application installs a database, so the context that includes the others has to be on it as well.",
                "  Include them from one context on that database, or give them databases of their own with NAMED."
              ]
        _ -> pure ()
    -- A database reads another one if a context on it includes a context on the other one.
    acyclic dbs = traverse_ (dfs []) (L.nub (Map.elems dbs))
      where
        readsFrom d = L.nub [d' | (k, es) <- Map.toList (sysEdges sys), Map.lookup k dbs == Just d, e <- es, Just d' <- [Map.lookup (edgeTarget e) dbs], d' /= d]
        -- The path holds the databases on the way to d, the nearest first. A cycle is reported once: from its first database.
        dfs :: [Text] -> Text -> Guarded ()
        dfs path d
          | d `elem` path =
              let cycle' = d : reverse (takeWhile (/= d) path) <> [d]
               in when (Just d == L.minimumMaybe cycle')
                    $ mkSystemError
                      [origin e | (k, es) <- Map.toList (sysEdges sys), Map.lookup k dbs == Just d, e <- es, Map.lookup (edgeTarget e) dbs `elem` map Just path]
                      [ "The databases " <> T.intercalate " and " (L.nub cycle') <> " read each other:",
                        "  " <> T.intercalate " reads " cycle' <> ".",
                        "  A database is installed after the databases it reads, so two databases cannot read each other. Put the contexts that include each other on one database."
                      ]
          | otherwise = traverse_ (dfs (d : path)) (readsFrom d)

-- | The context that installs the database of the given context: the context on that database
--   that includes all the others on it. A context alone on its database is that context.
databaseRoot :: System -> Map.Map ContextKey Text -> ContextKey -> ContextKey
databaseRoot sys dbs k =
  case [m | m <- members, all (\x -> x == m || x `elem` reaches m) members] of
    m : _ -> m
    [] -> fatal ("The database " <> fromMaybe "" (Map.lookup k dbs) <> " has no context that includes the others on it.")
  where
    members = [m | (m, d) <- Map.toList dbs, Just d == Map.lookup k dbs]
    reaches m = case reached sys {sysViewer = m} of
      Checked r _ -> r
      Errors _ -> []

-- | The prefixes by which the script of a context can call the contexts it includes.
prefixesOf :: System -> ContextKey -> [(NamePart, ContextKey)]
prefixesOf sys k =
  L.nub
    [ (p, edgeTarget e)
      | e <- Map.findWithDefault [] k (sysEdges sys),
        p <- maybeToList (edgeAlias e) <> [edgeName e]
    ]

-- | A prefix is proper if it fits one included context.
properPrefixes :: System -> ContextKey -> [(NamePart, ContextKey)]
properPrefixes sys k = [(p, t) | (p, t) <- ps, length (L.nub [t' | (p', t') <- ps, p' == p]) == 1]
  where
    ps = prefixesOf sys k

-- | The contexts that the viewer reaches, the viewer excluded, nearest first.
--   The result is an error if a context includes itself, directly or indirectly.
reached :: System -> Guarded [ContextKey]
reached sys = cycles *> pure (drop 1 (bfs [sysViewer sys] [sysViewer sys]))
  where
    succs k = L.nub (map edgeTarget (Map.findWithDefault [] k (sysEdges sys)))
    bfs seen frontier = case frontier of
      [] -> seen
      k : ks ->
        let new = [t | t <- succs k, t `notElem` seen]
         in bfs (seen <> new) (ks <> new)
    cycles = dfs [] (sysViewer sys)
    dfs :: [ContextKey] -> ContextKey -> Guarded ()
    dfs path k
      | k `elem` path =
          mkSystemError
            [origin e | e <- Map.findWithDefault [] k (sysEdges sys)]
            [ "The context " <> snd k <> " includes itself:",
              "  " <> T.intercalate " includes " (map snd ([k] <> reverse (takeWhile (/= k) path) <> [k])) <> ".",
              "  A context must be deployable without the contexts that include it, so inclusion has no cycles."
            ]
      | otherwise = traverse_ (dfs (k : path)) (succs k)

instance Traced SystemEdge where
  origin = edgeOrigin

-- | The label that the viewer has for every context it reaches.
--   The label is the prefix that the things of that context carry in the joined context.
--   For a context that the viewer includes, it is the alias, or else the name of that context.
--   A context that the viewer reaches in more steps gets its name, with a number if that name is taken.
systemLabels :: System -> Guarded [(ContextKey, NamePart)]
systemLabels sys = do
  ks <- reached sys
  traverse_ canBeNamed (sysViewer sys : ks)
  pure (foldl' assign [] ks)
  where
    direct = Map.findWithDefault [] (sysViewer sys) (sysEdges sys)
    proper = properPrefixes sys (sysViewer sys)
    assign :: [(ContextKey, NamePart)] -> ContextKey -> [(ContextKey, NamePart)]
    assign acc k = acc <> [(k, fresh (preferred k))]
      where
        taken = map snd acc
        fresh p = case [c | c <- p : [postpend (tshow n) p | n <- [2 :: Int ..]], c `notElem` taken, not (isReservedNameSpace c)] of
          c : _ -> c
          [] -> fatal "An infinite list has a first element."
    preferred :: ContextKey -> NamePart
    preferred k =
      case [p | e <- direct, edgeTarget e == k, p <- maybeToList (edgeAlias e) <> [edgeName e], (p, k) `elem` proper] of
        p : _ -> p
        [] -> case [edgeName e | es <- Map.elems (sysEdges sys), e <- es, edgeTarget e == k] of
          n : _ -> n
          [] -> fatal ("The context " <> snd k <> " is reached without an inclusion.")
    -- Every inclusion needs a prefix that fits no other context that the same context includes.
    canBeNamed :: ContextKey -> Guarded ()
    canBeNamed k = traverse_ check (Map.findWithDefault [] k (sysEdges sys))
      where
        check e =
          traverse_ notReserved (edgeAlias e)
            *> hasProperPrefix e
        notReserved alias =
          when (isReservedNameSpace alias)
            $ mkSystemError
              [origin e | e <- Map.findWithDefault [] k (sysEdges sys), edgeAlias e == Just alias]
              [ "The alias " <> namePartToText alias <> " is a name space of the Ampersand system.",
                "  Choose another alias."
              ]
        hasProperPrefix e =
          when (null [() | (_, t) <- properPrefixes sys k, t == edgeTarget e])
            $ mkSystemError
              [edgeOrigin e]
              [ "The context " <> snd k <> " includes two contexts with the name " <> namePartToText (edgeName e) <> ".",
                "  Give each of them a name of its own, by adding AS followed by an alias."
              ]

-- | Join the declarations of the viewer and of every context it reaches into one context.
--   A thing of the viewer keeps its name. A thing of another context gets the label of that context as a prefix.
--   A context that is reached along two paths contributes its declarations once.
--   The joined context carries, as metadata, the label and the name of every context it contains besides the viewer.
flattenSystem :: System -> Guarded P_Context
flattenSystem sys = do
  labels <- systemLabels sys
  dbs <- systemDatabases sys
  let labelOf k = [l | Just l <- [L.lookup k labels]]
      node k = case Map.lookup k (sysNodes sys) of
        Just n -> n
        Nothing -> fatal ("The context " <> snd k <> " has not been read.")
      renamed k = relabel sys labelOf k (nodeCtx (node k))
      rootOf = databaseRoot sys dbs
      dbOf k = fromMaybe (snd k) (Map.lookup k dbs)
  isRoot dbs rootOf
  traverse_ (knowsInstaller labels dbOf rootOf) labels
  frontends <- systemFrontends dbOf
  viewer <- renamed (sysViewer sys)
  -- An interface runs on the back-end of its context. The back-end of a database is the application
  -- of the context that installs it, so the interfaces of the other contexts on that database are its interfaces too.
  -- The interfaces of a context on another database belong to the back-end of that database.
  let onOwnDatabase k = dbOf k == dbOf (sysViewer sys)
  others <- traverse (\(k, _) -> (if onOwnDatabase k then id else withoutInterfaces) <$> renamed k) labels
  let joined = foldl' mergeContexts viewer others
  views <- traverse (\(k, l) -> (,) l <$> systemLabels sys {sysViewer = k}) labels
  -- The table of a context that shares its database with the context that installs it
  -- carries the label that the installing context has for it.
  let prefixOf k
        | rootOf k == k = pure Nothing
        | otherwise = L.lookup k <$> systemLabels sys {sysViewer = rootOf k}
  prefixes <- traverse (\(k, _) -> (,) k <$> prefixOf k) labels
  -- The classifications that the contexts on the own database state, with the names of the joined context.
  -- The application of this database restores them, and no other classification (issue #1776).
  let onOwn = viewer : [c | ((k, _), c) <- zip labels others, onOwnDatabase k]
      stated =
        [ mkStatedClassifyMeta (origin g) (fullName spc) (fullName gen)
          | not (null labels),
            c <- onOwn,
            g <- ctx_gs c <> concatMap pt_gns (ctx_pats c),
            rhs <- NE.toList (generics g),
            -- `CLASSIFY C IS A \/ B` makes each of A and B a specialisation of C.
            let (spc, gen) = if pc_isUnion g then (rhs, specific g) else (specific g, rhs),
            -- The joined context also holds a concept as a classification of itself, which stores nothing.
            spc /= gen
        ]
  pure
    joined
      { ctx_metas =
          ctx_metas joined
            <> [mkForeignMeta (posOf k) l (snd k) | (k, l) <- labels]
            <> [mkFileMeta (posOf k) l (fst k) | (k, l) <- labels]
            <> [ mkStatedMeta (posOf k) l key
                 | not (null labels),
                   (k, l, c) <- (sysViewer sys, Nothing, viewer) : [(k, Just l, c) | ((k, l), c) <- zip labels others],
                   key <- statementKeys c
               ]
            <> [ mkIncludeMeta (edgeOrigin e) (L.lookup k labels) target (edgeAlias e)
                 | k <- sysViewer sys : map fst labels,
                   e <- Map.findWithDefault [] k (sysEdges sys),
                   Just target <- [L.lookup (edgeTarget e) labels]
               ]
            <> [ mkLabelViewMeta (posOf g) owner here there
                 | (owner, theirs) <- views,
                   (g, there) <- theirs,
                   Just here <- [L.lookup g labels]
               ]
            <> [mkDatabaseMeta (posOf (sysViewer sys)) Nothing (dbOf (sysViewer sys)) Nothing | not (null labels)]
            <> [mkDatabaseMeta (posOf k) (Just l) (dbOf k) (join (L.lookup k prefixes)) | (k, l) <- labels]
            <> concatMap relaxed (sysViewer sys : map fst labels)
            <> stated
            <> [mkFrontendMeta (feOrigin fe) (feName fe) (dbOf k) (map (fullName . rlName) (feRoles fe)) | (k, fe) <- frontends]
      }
  where
    -- A front-end has one back-end, that of the database of its context.
    -- Two statements about one front-end that give it two back-ends describe no architecture that can be built,
    -- and neither does a front-end whose service has the name of a back-end or of another front-end.
    systemFrontends dbOf = do
      let byName = Map.fromListWith (flip (<>)) [(feName fe, [(k, fe)]) | (k, fe) <- sysFrontends sys]
          service = T.map toLower . T.filter isAlphaNum
          backends = L.nub (map dbOf (Map.keys (sysNodes sys)))
      traverse_
        ( \(nm, uses) -> case L.nub (map (dbOf . fst) uses) of
            _ : _ : _ ->
              mkSystemError
                (map (feOrigin . snd) uses)
                [ "The front-end " <> nm <> " talks to two back-ends: " <> T.intercalate " and " (L.nub (map (dbOf . fst) uses)) <> ".",
                  "  A front-end has one back-end. Give each back-end a front-end of its own."
                ]
            _ -> pure ()
        )
        (Map.toList byName)
      traverse_
        ( \nm ->
            when (service nm `elem` map service backends || service nm == "db")
              $ mkSystemError
                [feOrigin fe | (_, fe) <- sysFrontends sys, feName fe == nm]
                ["The front-end " <> nm <> " has the name of a back-end, so the two would be one service. Give the front-end another name."]
        )
        (Map.keys byName)
      traverse_
        ( \grp -> case grp of
            a : _ : _ ->
              mkSystemError
                [feOrigin fe | (_, fe) <- sysFrontends sys, service (feName fe) == service a]
                ["The front-ends " <> T.intercalate " and " grp <> " get the same name as a service. Give one of them another name."]
            _ -> pure ()
        )
        (L.groupBy ((==) `on` service) (L.sortOn service (Map.keys byName)))
      pure (sysFrontends sys)

    -- The application of a database is the application of the context that includes the other contexts on it.
    isRoot dbs rootOf =
      let k = sysViewer sys
          r = rootOf k
       in when (r /= k)
            $ mkSystemError
              [o | (k', _, o) <- sysNamed sys, k' == k]
              [ "The context " <> snd k <> " lands on the database " <> fromMaybe "" (Map.lookup k dbs) <> " together with " <> snd r <> ", which includes it.",
                "  One application installs a database, so the application of " <> fromMaybe "" (Map.lookup k dbs) <> " is the application of " <> snd r <> ".",
                "  Compile " <> snd r <> ", or give " <> snd k <> " a database of its own with NAMED."
              ]
    -- A context that reads a database has to know the context that installs it, because that context
    -- gives the tables their names. So it includes that context, directly or indirectly.
    knowsInstaller labels dbOf rootOf (k, _) =
      let r = rootOf k
       in when (r /= k && r /= sysViewer sys && isNothing (L.lookup r labels))
            $ mkSystemError
              [edgeOrigin e | e <- Map.findWithDefault [] (sysViewer sys) (sysEdges sys), edgeTarget e == k]
              [ "The context " <> snd (sysViewer sys) <> " reads the database " <> dbOf k <> " of " <> snd k <> ", which " <> snd r <> " installs, and it does not include " <> snd r <> ".",
                "  The tables of that database carry the names that " <> snd r <> " gives them.",
                "  Include " <> snd r <> " as well, which adds no database, or give " <> snd k <> " a database of its own with NAMED."
              ]
    labelOf' labels k = [l | Just l <- [L.lookup k labels]]
    -- A context relaxes an invariant of a context it includes by assigning the rule to a role.
    -- The rule is an invariant there if the script of that context assigns it to no role.
    relaxed :: ContextKey -> [MetaData]
    relaxed k = case systemLabels sys of
      Errors _ -> []
      Checked labels _ ->
        [ mkRelaxedMeta (origin rr) (labelOf' labels k) (withNameSpace (labelOf' labels t) ruleName)
          | Just n <- [Map.lookup k (sysNodes sys)],
            rr <- roleRulesOf (nodeCtx n),
            nm <- NE.toList (mRules rr),
            h : rest <- [nameSpaceOf nm],
            Just t <- [L.lookup h (properPrefixes sys k)],
            let ruleName = withNameSpace rest (mkName (nameType nm) (localName nm NE.:| [])),
            Just owner <- [Map.lookup t (sysNodes sys)],
            ruleName `notElem` map (asMeantIn sys t) (concatMap (NE.toList . mRules) (roleRulesOf (nodeCtx owner)))
        ]
    roleRulesOf ctx = ctx_rrules ctx <> concatMap pt_RRuls (ctx_pats ctx)
    posOf k = fromMaybe OriginUnknown (listToMaybe (maybe [] (ctx_pos . nodeCtx) (Map.lookup k (sysNodes sys))))
    -- The interfaces of a context are the user interface of its own application.
    -- They stay in the joined context until the types have been checked, because an interface
    -- tells that the atoms of a concept are objects, and a concept has one type in every context.
    -- The type checker leaves them out of its result.
    withoutInterfaces ctx =
      ctx
        { ctx_ps = filter (not . isInterfacePurpose) (ctx_ps ctx),
          ctx_pats = [pat {pt_xps = filter (not . isInterfacePurpose) (pt_xps pat)} | pat <- ctx_pats ctx]
        }
    isInterfacePurpose p = case pexObj p of
      PRef2Interface _ -> True
      _ -> False

-- | A name whose prefix is the name of the context in which it stands refers to a thing of that context.
--   The result is the name without that prefix, or Nothing if the name has no such prefix.
--   An included context with the same name takes precedence: then the prefix refers to that context.
withoutOwnPrefix :: System -> ContextKey -> Name -> Maybe Name
withoutOwnPrefix sys k nm = case nameSpaceOf nm of
  h : rest
    | not (isReservedName nm),
      namePartToText h == snd k,
      h `notElem` map fst (prefixesOf sys k) ->
        Just (withNameSpace rest (mkName (nameType nm) (localName nm NE.:| [])))
  _ -> Nothing

-- | The name as the context k means it: without the prefix that names k itself.
asMeantIn :: System -> ContextKey -> Name -> Name
asMeantIn sys k nm = fromMaybe nm (withoutOwnPrefix sys k nm)

-- | Rename the names in the script of one context to the names of the joined context, and check its prefixes.
relabel :: System -> (ContextKey -> NameSpace) -> ContextKey -> P_Context -> Guarded P_Context
relabel sys labelOf k ctx = addWarnings (unused <> ownPrefixed) (checks $> runIdentity (traverseNames (const (Identity . rename)) ctx))
  where
    proper = properPrefixes sys k
    improper = [p | (p, _) <- prefixesOf sys k, p `notElem` map fst proper]
    targetOf nm = case nameSpaceOf nm of
      h : _ -> L.lookup h proper
      [] -> Nothing
    hasOwnPrefix = isJust . withoutOwnPrefix sys k
    rename nm
      | isReservedName nm = nm
      | Just nm' <- withoutOwnPrefix sys k nm = withNameSpace (labelOf k) nm'
      | otherwise = case (nameSpaceOf nm, targetOf nm) of
          (_ : rest, Just t) -> withNameSpace (labelOf t <> rest) (plain nm)
          _ -> withNameSpace (labelOf k) nm
    ownPrefixed =
      [ mkOwnPrefixWarning (fromMaybe OriginUnknown (listToMaybe (ctx_pos ctx))) (snd k) (fullName nm) (fullName (withoutPrefix nm))
        | nm <- L.nub [nm | (_, nm) <- uses, hasOwnPrefix nm]
      ]
    plain nm = mkName (nameType nm) (localName nm NE.:| [])
    withoutPrefix nm = withNameSpace (drop 1 (nameSpaceOf nm)) (plain nm)
    uses = getConst (traverseNames (\use nm -> Const [(use, nm)]) ctx)
    ownConcepts t = case Map.lookup t (sysNodes sys) of
      Nothing -> Set.empty
      Just n -> Set.map (asMeantIn sys t) (Set.filter (isNothing . targetOfIn t) (conceptNamesOf (nodeCtx n)))
    targetOfIn t nm = case nameSpaceOf nm of
      h : _ -> L.lookup h (properPrefixes sys t)
      [] -> Nothing
    -- An included context that no name of this script refers to. A name with the alias counts for the context.
    unused =
      [ mkUnusedInclusionWarning (edgeOrigin e) (snd k) (namePartToText (edgeName e))
        | e : _ <- L.groupBy ((==) `on` edgeTarget) (L.sortOn edgeTarget (Map.findWithDefault [] k (sysEdges sys))),
          edgeTarget e `notElem` [t | (_, nm) <- uses, Just t <- [targetOf nm]]
      ]
    checks :: Guarded ()
    checks =
      traverse_ ambiguous (L.nub [nm | (_, nm) <- uses, take 1 (nameSpaceOf nm) `elem` map pure improper])
        *> traverse_ unknownConcept (L.nub [(nm, t) | (use, nm) <- uses, use `notElem` [ThingUse, InterfaceUse], Just t <- [targetOf nm]])
        *> traverse_ foreignInterface (L.nub [nm | (InterfaceUse, nm) <- uses, isJust (targetOf nm)])
        *> traverse_ foreignRepresent (L.nub [nm | (RepresentUse, nm) <- uses, isJust (targetOf nm)])
        *> traverse_ noContext (L.nub [nm | (_, nm) <- uses, refersToNothing nm])
    -- A dot separates the name of a context from the name of a thing in it (DC-3, DC-26),
    -- so a prefix that names neither an included context nor the context itself refers to nothing.
    refersToNothing nm = case nameSpaceOf nm of
      h : _ -> not (isReservedName nm) && not (hasOwnPrefix nm) && isNothing (targetOf nm) && h `notElem` improper
      [] -> False
    noContext nm =
      mkSystemError
        (ctx_pos ctx)
        [ "The name " <> fullName nm <> " refers to a context " <> T.intercalate "." (map namePartToText (take 1 (nameSpaceOf nm))) <> ", which " <> snd k <> " does not include.",
          "  A dot separates the name of an included context from the name of a thing in that context.",
          "  Write " <> fullName (withoutPrefix nm) <> " for a thing of " <> snd k <> ", or include the context you mean."
        ]
    ambiguous nm =
      mkSystemError
        (ctx_pos ctx)
        [ "The name " <> fullName nm <> " is ambiguous.",
          "  The context " <> snd k <> " includes two contexts with the name " <> T.intercalate "." (map namePartToText (take 1 (nameSpaceOf nm))) <> ".",
          "  Use the alias of the context you mean."
        ]
    -- Ampersand declares a concept by using it. Without this check, a misspelled name
    -- such as @Registry.Persn@ would silently become a new concept.
    unknownConcept (nm, t) =
      when (withoutPrefix nm `Set.notMember` ownConcepts t)
        $ mkSystemError
          (ctx_pos ctx)
          [ "The name " <> fullName nm <> " does not denote a concept.",
            "  The context " <> snd t <> " has no concept " <> fullName (withoutPrefix nm) <> "."
          ]
    -- The interfaces of a context are the user interface of its own application.
    foreignInterface nm =
      mkSystemError
        (ctx_pos ctx)
        [ "The name " <> fullName nm <> " refers to an interface of another context.",
          "  The interfaces of a context belong to its own application, so another context cannot use them."
        ]
    -- A REPRESENT statement determines how the atoms of a concept are stored,
    -- so only the context that owns a concept can state it.
    foreignRepresent nm =
      mkSystemError
        (ctx_pos ctx)
        [ "A REPRESENT statement mentions the concept " <> fullName nm <> ", which belongs to another context.",
          "  Only the context that declares a concept can state how it is represented."
        ]

mkSystemError :: [Origin] -> [Text] -> Guarded a
mkSystemError origs = mkErrorReadingINCLUDE (listToMaybe origs)

-- | The keys of the statements of a context that declare nothing, with the names of the joined context.
--   A key names the thing that the statement is about, so the export of a joined context can
--   find which context wrote a statement (see 'mkStatedMeta').
statementKeys :: P_Context -> [Text]
statementKeys c =
  L.nub
    $ map populationKey (ctx_pops c <> concatMap pt_pop (ctx_pats c))
    <> map classifyKey (ctx_gs c <> concatMap pt_gns (ctx_pats c))
    <> map enforceKey (ctx_enfs c <> concatMap pt_enfs (ctx_pats c))
    <> map purposeKey (ctx_ps c <> concatMap pt_xps (ctx_pats c))
    <> [roleRuleKey rr nm | rr <- ctx_rrules c <> concatMap pt_RRuls (ctx_pats c), nm <- NE.toList (mRules rr)]

populationKey :: P_Population -> Text
populationKey p = case p of
  P_RelPopu {p_nmdr = PNamedRel _ nm _} -> "POPULATION " <> fullName nm
  P_CptPopu {p_cpt = cpt} -> "POPULATION " <> conceptKey cpt

classifyKey :: PClassify -> Text
classifyKey g =
  T.unwords (["CLASSIFY", conceptKey (specific g), if pc_isUnion g then "IS" else "ISA"] <> L.sort (map conceptKey (NE.toList (generics g))))

enforceKey :: P_Enforce TermPrim -> Text
enforceKey e = "ENFORCE " <> relKey (penfRel e)
  where
    relKey p = case p of
      PNamedR (PNamedRel _ nm _) -> fullName nm
      PFlipped p' -> relKey p'
      _ -> ""

-- | The key of a purpose has the letters and digits of its text, because two contexts can explain one thing,
--   and the compiler writes the text in its own layout.
purposeKey :: PPurpose -> Text
purposeKey p =
  "PURPOSE " <> T.filter isAlphaNum (mString (pexMarkup p)) <> " " <> case pexObj p of
    PRef2ConceptDef nm -> "CONCEPT " <> fullName nm
    PRef2Relation (PNamedRel _ nm _) -> "RELATION " <> fullName nm
    PRef2Rule nm -> "RULE " <> fullName nm
    PRef2IdentityDef nm -> "IDENT " <> fullName nm
    PRef2ViewDef nm -> "VIEW " <> fullName nm
    PRef2Pattern nm -> "PATTERN " <> fullName nm
    PRef2Interface nm -> "INTERFACE " <> fullName nm
    PRef2Context nm -> "CONTEXT " <> fullName nm
    PRef2Enforce nm -> "ENFORCE " <> fullName nm
    PRef2Role r -> "ROLE " <> fullName r

roleRuleKey :: P_RoleRule -> Name -> Text
roleRuleKey rr nm = T.unwords ((if isJust (mTo rr) then "SIGNAL" else "MAINTAINS") : fullName nm : L.sort (map fullName (mRoles rr)))

conceptKey :: P_Concept -> Text
conceptKey c = case c of
  PCpt nm -> fullName nm
  P_ONE -> "ONE"

-- | Visit every name in a context that refers to a concept or to another thing
--   that a context declares. Roles and the name of the context itself are not visited.
traverseNames :: (Applicative f) => (NameUse -> Name -> f Name) -> P_Context -> f P_Context
traverseNames = traverseNamesWith id

-- | 'traverseNames', in which every reference to a relation first passes the given function,
--   so that a caller can change the reference itself, such as its signature.
traverseNamesWith :: (Applicative f) => (P_NamedRel -> P_NamedRel) -> (NameUse -> Name -> f Name) -> P_Context -> f P_Context
traverseNamesWith relRef f ctx =
  ( \pats rs ds cs ks rrules reprs vs gs ifcs ps pops enfs ->
      ctx
        { ctx_pats = pats,
          ctx_rs = rs,
          ctx_ds = ds,
          ctx_cs = cs,
          ctx_ks = ks,
          ctx_rrules = rrules,
          ctx_reprs = reprs,
          ctx_vs = vs,
          ctx_gs = gs,
          ctx_ifcs = ifcs,
          ctx_ps = ps,
          ctx_pops = pops,
          ctx_enfs = enfs
        }
  )
    <$> traverse pattern' (ctx_pats ctx)
    <*> traverse rule (ctx_rs ctx)
    <*> traverse relation (ctx_ds ctx)
    <*> traverse conceptDef (ctx_cs ctx)
    <*> traverse identDef (ctx_ks ctx)
    <*> traverse roleRule (ctx_rrules ctx)
    <*> traverse representation (ctx_reprs ctx)
    <*> traverse viewDef (ctx_vs ctx)
    <*> traverse classify (ctx_gs ctx)
    <*> traverse interface (ctx_ifcs ctx)
    <*> traverse purpose (ctx_ps ctx)
    <*> traverse population (ctx_pops ctx)
    <*> traverse enforce (ctx_enfs ctx)
  where
    thing = f ThingUse
    concept = conceptAs ConceptUse
    conceptAs _ P_ONE = pure P_ONE
    conceptAs use (PCpt nm) = PCpt <$> f use nm
    sign (P_Sign s t) = P_Sign <$> concept s <*> concept t
    namedRel r = case relRef r of
      PNamedRel o nm mSgn -> PNamedRel o <$> thing nm <*> traverse sign mSgn
    termPrim prim = case prim of
      PI _ -> pure prim
      Pid o c -> Pid o <$> concept c
      Patm o v mc -> Patm o v <$> traverse concept mc
      PVee _ -> pure prim
      Pfull o s t -> Pfull o <$> concept s <*> concept t
      PBin _ _ -> pure prim
      PBind o op c -> PBind o op <$> concept c
      PNamedR r -> PNamedR <$> namedRel r
      PFlipped p -> PFlipped <$> termPrim p
    term = traverse termPrim
    pattern' pat =
      ( \nm rls gns dcs rruls cds reprs ids vds xps pops enfs ->
          pat
            { pt_nm = nm,
              pt_rls = rls,
              pt_gns = gns,
              pt_dcs = dcs,
              pt_RRuls = rruls,
              pt_cds = cds,
              pt_Reprs = reprs,
              pt_ids = ids,
              pt_vds = vds,
              pt_xps = xps,
              pt_pop = pops,
              pt_enfs = enfs
            }
      )
        <$> thing (pt_nm pat)
        <*> traverse rule (pt_rls pat)
        <*> traverse classify (pt_gns pat)
        <*> traverse relation (pt_dcs pat)
        <*> traverse roleRule (pt_RRuls pat)
        <*> traverse conceptDef (pt_cds pat)
        <*> traverse representation (pt_Reprs pat)
        <*> traverse identDef (pt_ids pat)
        <*> traverse viewDef (pt_vds pat)
        <*> traverse purpose (pt_xps pat)
        <*> traverse population (pt_pop pat)
        <*> traverse enforce (pt_enfs pat)
    rule r =
      (\nm r' -> r' {rr_nm = nm})
        <$> thing (rr_nm r)
        <*> traverse termPrim r
    relation d =
      (\nm sgn -> d {dec_nm = nm, dec_sign = sgn})
        <$> thing (dec_nm d)
        <*> sign (dec_sign d)
    conceptDef cd =
      (\nm from comps -> cd {cdname = nm, cdfrom = from, cdcomps = comps})
        <$> f ConceptUse (cdname cd)
        <*> container (cdfrom cd)
        <*> traverse (traverse component) (cdcomps cd)
    component c =
      (\nm tgt -> c {cmp_name = nm, cmp_target = tgt})
        <$> thing (cmp_name c)
        <*> concept (cmp_target c)
    container c = case c of
      CONTEXT _ -> pure c
      PATTERN nm -> PATTERN <$> thing nm
      Module _ -> pure c
    identDef i =
      (\nm cpt i' -> i' {ix_name = nm, ix_cpt = cpt})
        <$> thing (ix_name i)
        <*> concept (ix_cpt i)
        <*> traverse termPrim i
    roleRule rr = (\rules placement -> rr {mRules = rules, mTo = placement}) <$> traverse thing (mRules rr) <*> traverse (traverse termPrim) (mTo rr)
    representation r = (\cpts -> r {reprcpts = cpts}) <$> traverse (conceptAs RepresentUse) (reprcpts r)
    viewDef v =
      (\nm cpt v' -> v' {vd_nm = nm, vd_cpt = cpt})
        <$> thing (vd_nm v)
        <*> concept (vd_cpt v)
        <*> traverse termPrim v
    classify g =
      (\spc gens -> g {specific = spc, generics = gens})
        <$> conceptAs ClassifyUse (specific g)
        <*> traverse (conceptAs ClassifyUse) (generics g)
    interface ifc =
      (\nm obj -> ifc {ifc_Name = nm, ifc_Obj = obj})
        <$> f InterfaceUse (ifc_Name ifc)
        <*> boxItem (ifc_Obj ifc)
    boxItem item = case item of
      P_BxTxt {} -> pure item
      P_BoxItemTerm {} ->
        (\trm mView msub -> item {obj_term = trm, obj_mView = mView, obj_msub = msub})
          <$> term (obj_term item)
          <*> traverse thing (obj_mView item)
          <*> traverse subIfc (obj_msub item)
    subIfc si = case si of
      P_Box {} -> (\items -> si {si_box = items}) <$> traverse boxItem (si_box si)
      P_InterfaceRef {} -> (\nm -> si {si_str = nm}) <$> f InterfaceUse (si_str si)
    purpose p = (\obj -> p {pexObj = obj}) <$> ref2Obj (pexObj p)
    ref2Obj r = case r of
      PRef2ConceptDef nm -> PRef2ConceptDef <$> f ConceptUse nm
      PRef2Relation nr -> PRef2Relation <$> namedRel nr
      PRef2Rule nm -> PRef2Rule <$> thing nm
      PRef2IdentityDef nm -> PRef2IdentityDef <$> thing nm
      PRef2ViewDef nm -> PRef2ViewDef <$> thing nm
      PRef2Pattern nm -> PRef2Pattern <$> thing nm
      PRef2Interface nm -> PRef2Interface <$> f InterfaceUse nm
      PRef2Context _ -> pure r
      PRef2Enforce nm -> PRef2Enforce <$> thing nm
      PRef2Role _ -> pure r
    population p = case p of
      P_RelPopu {} ->
        (\s t nr -> p {p_src = s, p_tgt = t, p_nmdr = nr})
          <$> traverse concept (p_src p)
          <*> traverse concept (p_tgt p)
          <*> namedRel (p_nmdr p)
      P_CptPopu {} -> (\c -> p {p_cpt = c}) <$> concept (p_cpt p)
    enforce e =
      (\mNm rel expr -> e {penfNm = mNm, penfRel = rel, penfExpr = expr})
        <$> traverse thing (penfNm e)
        <*> termPrim (penfRel e)
        <*> term (penfExpr e)
