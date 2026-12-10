{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- This module provides an interface to be able to parse a script and to
-- return an FSpec, as tuned by the command line options.
-- This might include that RAP is included in the returned FSpec.
module Ampersand.Input.Parsing
  ( parseFilesTransitive,
    parseFormalAmpersand,
    parsePrototypeContext,
    parseRule,
    parseTerm,
    parseRuleTerm,
    parseCtx,
    ParseCandidate (..), -- exported for use with --daemon
  )
where

import Ampersand.ADL1
  ( Origin (Origin),
    P_Context,
    Term,
    TermPrim,
    ctx_ds,
    ctx_ifcs,
    ctx_nm,
    ctx_pops,
    mergeContexts,
  )
import Ampersand.Basics
import Ampersand.Core.ParseTree (P_Interface (..), Traced (..))
import Ampersand.Core.ShowPStruct (showP)
import Ampersand.Input.ADL1.CtxError
  ( Guarded (..),
    Warning,
    addWarnings,
    mkErrorReadingINCLUDE,
    mkParserStateWarning,
    whenCheckedM,
  )
import Ampersand.Input.ADL1.Parser
  ( FileStatement (..),
    Frontend (..),
    Include (..),
    Inclusion (..),
    InclusionItem (..),
    InterfaceUse (..),
    pFile,
    pRule,
    pTerm,
  )
import Ampersand.Input.ADL1.ParsingLib
import Ampersand.Input.Archi.ArchiAnalyze (archi2PContext)
import Ampersand.Input.FromMetaPopulation (parseJsonScript)
import Ampersand.Input.IFC.IFCAnalyze
  ( defaultSchemaName,
    fileSchemaName,
    ifc2PContextFromTexts,
  )
import Ampersand.Input.PreProcessor
  ( PreProcDefine,
    preProcess,
    processFlags,
  )
import Ampersand.Input.Qualify
  ( ContextKey,
    System (..),
    SystemEdge (..),
    SystemNode (..),
    flattenSystem,
    systemLabels,
  )
import Ampersand.Input.SemWeb.Turtle
import Ampersand.Input.Xslx.XLSX (XlsxIfcSheet, parseXlsxFile, xlsxIfcSheet2pops)
import Ampersand.Misc.HasClasses
import Ampersand.Prototype.StaticFiles_Generated
  ( FileKind (FormalAmpersand, IFCSchemas, PrototypeContext),
    getStaticFileContent,
  )
import Ampersand.Runners (logLevel)
import Ampersand.Types.Config (HasRunner (..))
import Data.RDF
import RIO.Char (toLower)
import RIO.Directory
  ( canonicalizePath,
    doesFileExist,
    getCurrentDirectory,
  )
import RIO.FilePath
  ( equalFilePath,
    joinDrive,
    joinPath,
    normalise,
    pathSeparators,
    splitDirectories,
    splitDrive,
    splitPath,
    takeDirectory,
    takeExtension,
    takeFileName,
    (</>),
  )
import qualified RIO.List as L
import qualified RIO.Map as Map
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T
import Text.Parsec (getState)

-- | Parse Ampersand files and all transitive includes
parseFilesTransitive ::
  (HasDirOutput env, HasFSpecGenOpts env, HasRunner env) =>
  Roots ->
  -- | A tuple containing a list of parsed files and the The resulting context
  RIO env (NonEmpty ParseCandidate, Guarded P_Context)
parseFilesTransitive xs = do
  -- parseFileTransitive . NE.head . getRoots --TODO Fix this, to also take the tail files into account.
  curDir <- liftIO getCurrentDirectory
  canonical <- liftIO . mapM canonicalizePath . getRoots $ xs
  let candidates = mkCandidate curDir <$> canonical
  do
    wanted <- Ampersand.Basics.view compiledContextL
    result <- parseThings wanted candidates
    return (candidates, result)
  where
    mkCandidate :: FilePath -> FilePath -> ParseCandidate
    mkCandidate curdir canonical =
      ParseCandidate
        { pcBasePath = Just curdir,
          pcOrigin = Nothing,
          pcFileKind = Nothing,
          pcCanonical = canonical,
          pcDefineds = Set.empty,
          pcSelect = FirstContext
        }

parseFormalAmpersand :: (HasDirOutput env, HasFSpecGenOpts env, HasRunner env) => RIO env (Guarded P_Context)
parseFormalAmpersand = do
  parseThings ""
    $ ParseCandidate
      { pcBasePath = Nothing,
        pcOrigin = Just $ Origin "Formal Ampersand specification",
        pcFileKind = Just FormalAmpersand,
        pcCanonical = "FormalAmpersand.adl",
        pcDefineds = Set.empty,
        pcSelect = FirstContext
      }
    NE.:| []

parsePrototypeContext :: (HasDirOutput env, HasFSpecGenOpts env, HasRunner env) => RIO env (Guarded P_Context)
parsePrototypeContext = do
  parseThings ""
    $ ParseCandidate
      { pcBasePath = Nothing,
        pcOrigin = Just $ Origin "Ampersand specific system context",
        pcFileKind = Just PrototypeContext,
        pcCanonical = "PrototypeContext.adl",
        pcDefineds = Set.empty,
        pcSelect = FirstContext
      }
    NE.:| []

-- | Parse the context in the given files, and every context that it reaches by inclusion.
--   The result is one context, in which every thing of another context carries a prefix
--   (see 'flattenSystem'). Without an inclusion statement, the result is the context as it is written.
parseThings ::
  (HasDirOutput env, HasFSpecGenOpts env, HasRunner env) =>
  -- | The context to compile, by its name or its alias in the root file. Empty: the context that the root file starts with.
  Text ->
  NonEmpty ParseCandidate ->
  RIO env (Guarded P_Context)
parseThings wanted roots = do
  confined <- asks (^. confineIncludesL)
  -- Where reading is confined, that holds for every file of the system:
  -- the files that INCLUDE names and the files that an inclusion statement names after FROM.
  let confinement = if confined then Just [takeDirectory (pcCanonical pc) | pc <- NE.toList roots] else Nothing
  gRoot <- loadNode confinement roots
  case gRoot of
    Errors err -> pure (Errors err)
    Checked root ws -> do
      gSys <- growSystem confinement [] (Map.singleton (loadedKey root) root)
      pure . addWarnings ws $ do
        (nodes0, edges, named) <- gSys
        -- An interface that a file uses on a context in another file belongs to that context.
        nodes <- foldM attachForeign nodes0 (L.nubBy ((==) `on` (\(_, _, o) -> o)) [x | n <- Map.elems nodes0, x <- loadedForeignIfcs n])
        frontends <- traverse (knownContext nodes) (L.nubBy ((==) `on` (feOrigin . snd)) [x | n <- Map.elems nodes0, x <- loadedFrontends n])
        let sys =
              System
                { sysViewer = loadedKey root,
                  sysNodes = Map.map (\n -> SystemNode (loadedKey n) (loadedCtx n)) nodes,
                  sysEdges = edges,
                  sysNamed = named,
                  sysFrontends = frontends
                }
        viewer <- choose sys
        flattenSystem sys {sysViewer = viewer}
  where
    attachForeign :: Map.Map ContextKey LoadedNode -> (ContextKey, P_Interface, Origin) -> Guarded (Map.Map ContextKey LoadedNode)
    attachForeign nodes (k, ifc, orig) = case Map.lookup k nodes of
      Just n -> pure (Map.insert k n {loadedCtx = (loadedCtx n) {ctx_ifcs = ctx_ifcs (loadedCtx n) <> [ifc]}} nodes)
      Nothing -> notInSystem orig k
    knownContext :: Map.Map ContextKey LoadedNode -> (ContextKey, Frontend) -> Guarded (ContextKey, Frontend)
    knownContext nodes (k, fe)
      | k `Map.member` nodes = pure (k, fe)
      | otherwise = notInSystem (feOrigin fe) k
    notInSystem :: Origin -> ContextKey -> Guarded a
    notInSystem orig (file, nm) =
      mkErrorReadingINCLUDE
        (Just orig)
        [ "The context " <> nm <> " in " <> T.pack (takeFileName file) <> " is not part of the system.",
          "  A context is part of the system if the context you compile includes it, directly or indirectly."
        ]
    choose :: System -> Guarded ContextKey
    choose sys
      | T.null wanted || wanted == snd (sysViewer sys) = pure (sysViewer sys)
      | otherwise = do
          labels <- systemLabels sys
          case [k | (k, l) <- labels, namePartToText l == wanted] of
            k : _ -> pure k
            [] ->
              mkErrorReadingINCLUDE
                Nothing
                [ "The option --context asks for the context " <> wanted <> ".",
                  "  The context " <> snd (sysViewer sys) <> " reaches: " <> T.intercalate ", " (map (namePartToText . snd) labels) <> "."
                ]

-- | A context as it has been read: the files with the same context name, and the files they INCLUDE.
data LoadedNode = LoadedNode
  { loadedKey :: !ContextKey,
    loadedRoot :: !ParseCandidate,
    loadedCtx :: !P_Context,
    -- | the files that this context consists of
    loadedFiles :: ![FilePath],
    -- | the inclusion statements in those files, each with its file and the names of the contexts in that file
    loadedStmts :: ![(FilePath, [Name], Inclusion)],
    -- | the interfaces that those files use on a context in another file, with that context and the use
    loadedForeignIfcs :: ![(ContextKey, P_Interface, Origin)],
    -- | the front-ends that those files state, each with its context
    loadedFrontends :: ![(ContextKey, Frontend)]
  }

-- | Read the contexts that the inclusion statements ask for, until nothing new is found.
--   An inclusion statement can stand in any file of the system.
--   Its names are resolved in the file where it stands.
--   The result holds the contexts, the inclusions, and the databases that the statements name with NAMED.
growSystem ::
  (HasDirOutput env, HasFSpecGenOpts env, HasRunner env) =>
  -- | The directories to which reading is confined, if it is confined.
  Maybe [FilePath] ->
  [Warning] ->
  Map.Map ContextKey LoadedNode ->
  RIO env (Guarded (Map.Map ContextKey LoadedNode, Map.Map ContextKey [SystemEdge], [(ContextKey, Text, Origin)]))
growSystem confinement ws nodes =
  case wanted of
    Errors err -> pure (Errors err)
    Checked es _ ->
      case L.nubBy ((==) `on` fst) [(edgeTarget e, pc) | (_, e, pc) <- es, edgeTarget e `Map.notMember` nodes] of
        [] -> pure (Checked (nodes, Map.fromListWith (flip (<>)) [(k, [e]) | (k, e, _) <- es], named es) ws)
        new -> do
          loaded <- mapM (\(k, pc) -> fmap (\n -> n {loadedKey = k}) <$> loadNode confinement (pc NE.:| [])) new
          case sequenceA loaded of
            Errors err -> pure (Errors err)
            Checked ns ws' -> growSystem confinement (ws <> ws') (foldl' (\m n -> Map.insert (loadedKey n) n m) nodes ns)
  where
    stmts :: [(LoadedNode, FilePath, [Name], Inclusion)]
    stmts = L.nubBy ((==) `on` (\(_, f, _, st) -> (f, incOrigin st))) [(n, f, blocks, st) | n <- Map.elems nodes, (f, blocks, st) <- loadedStmts n]
    wanted :: Guarded [(ContextKey, SystemEdge, ParseCandidate)]
    wanted = concat <$> traverse edgesOf stmts
    -- The databases that the statements name: NAMED after a context before the word INCLUDES
    -- names the database of that context, and NAMED after an included context names the database of that one.
    named :: [(ContextKey, SystemEdge, ParseCandidate)] -> [(ContextKey, Text, Origin)]
    named es =
      L.nub
        $ [ (k, db, incOrigin st)
            | (_, file, _, st) <- stmts,
              (nm, Just db) <- NE.toList (incIncluders st),
              k <- includerKeysIn file nm
          ]
        <> [ (edgeTarget e, db, incOrigin st)
             | (_, _, _, st) <- stmts,
               item <- NE.toList (incItems st),
               Just db <- [itDatabase item],
               (_, e, _) <- es,
               edgeOrigin e == incOrigin st,
               edgeName e == localName (itName item),
               edgeAlias e == itAlias item
           ]
    -- The context before the word INCLUDES is a context in this file,
    -- or a context that an inclusion statement in this file names with FROM.
    includerKeysIn :: FilePath -> Name -> [ContextKey]
    includerKeysIn file nm =
      case [loadedKey m | m <- Map.elems nodes, file `elem` loadedFiles m, snd (loadedKey m) == fullName nm] of
        [] -> filter (`Map.member` nodes) (map fst (viaItemsIn file (localName nm)))
        ks -> ks
    viaItemsIn :: FilePath -> NamePart -> [(ContextKey, ParseCandidate)]
    viaItemsIn file np =
      L.nubBy
        ((==) `on` fst)
        [ targetIn n f' st' item g
          | (n, f', _, st') <- stmts,
            f' == file,
            item <- NE.toList (incItems st'),
            Just g <- [itFrom item],
            localName (itName item) == np || itAlias item == Just np
        ]
    targetIn :: LoadedNode -> FilePath -> Inclusion -> InclusionItem -> FilePath -> (ContextKey, ParseCandidate)
    targetIn n f st item g =
      ( (canonical, fullName (itName item)),
        (loadedRoot n)
          { pcBasePath = Just f,
            pcOrigin = Just (incOrigin st),
            pcCanonical = canonical,
            pcDefineds = processFlags Set.empty (map T.unpack (itDefs item)),
            pcSelect = TheContext (itName item)
          }
      )
      where
        canonical = myNormalise (takeDirectory f </> g)
    edgesOf (n, file, blocks, st) =
      concat
        <$> sequenceA
          [ traverse (edge includer) (NE.toList (incItems st))
            | includer <- L.nub (concatMap (includerKeysIn file . fst) (NE.toList (incIncluders st)))
          ]
      where
        viaItems :: NamePart -> [(ContextKey, ParseCandidate)]
        viaItems = viaItemsIn file
        target :: FilePath -> InclusionItem -> FilePath -> (ContextKey, ParseCandidate)
        target f = targetIn n f st
        edge :: ContextKey -> InclusionItem -> Guarded (ContextKey, SystemEdge, ParseCandidate)
        edge includer item = do
          (k, pc) <- case itFrom item of
            Just g -> pure (target file item g)
            Nothing
              | itName item `elem` blocks -> pure (target file item (takeFileName file))
              | otherwise -> case viaItems (localName (itName item)) of
                  [x] -> pure x
                  [] ->
                    mkErrorReadingINCLUDE
                      (Just (incOrigin st))
                      [ "The context " <> fullName (itName item) <> " is not in this file.",
                        "  Say where it is to be found, by adding FROM followed by the name of its file."
                      ]
                  _ ->
                    mkErrorReadingINCLUDE
                      (Just (incOrigin st))
                      [ "The name " <> fullName (itName item) <> " stands for two contexts in this file.",
                        "  Use the alias of the context you mean."
                      ]
          pure (includer, SystemEdge (incOrigin st) k (localName (itName item)) (itAlias item), pc)

-- | Parse the files of one context.
--   A file that is included with INCLUDE belongs to the same context (a union).
loadNode ::
  (HasDirOutput env, HasFSpecGenOpts env, HasRunner env) =>
  -- | The directories to which reading is confined, if it is confined.
  Maybe [FilePath] ->
  NonEmpty ParseCandidate ->
  RIO env (Guarded LoadedNode)
loadNode confinement pcs = do
  results <- parseADLs confinement [] (NE.toList pcs)
  gCtx <- finalize results
  pure $ do
    rs <- results
    ctx <- gCtx
    let key = (pcCanonical (NE.head pcs), fullName (ctx_nm ctx))
        infos = [(pcCanonical pc, info) | (pc, FromADL _ info) <- rs]
    foreignIfcs <-
      sequenceA
        [ (k,,iuOrigin u) <$> declarationOf infos file u
          | (file, info) <- infos,
            (k, u) <- fiForeignUses info
        ]
    pure
      LoadedNode
        { loadedKey = key,
          loadedRoot = NE.head pcs,
          loadedCtx = ctx,
          loadedFiles = map (pcCanonical . fst) rs,
          loadedStmts = [(pcCanonical pc, fiBlocks info, st) | (pc, FromADL _ info) <- rs, st <- fiInclusions info],
          loadedForeignIfcs = foreignIfcs,
          loadedFrontends = [(fromMaybe key mk, fe) | (_, info) <- infos, (mk, fe) <- fiFrontends info]
        }
  where
    -- \| After collecting the results of all parsed files, we need to
    --   combine all graphs (if any) into a single P_Context. Then, we
    --   need to merge the contexts, and finally, we can
    --   return the resulting P_Context.
    finalize :: (HasFSpecGenOpts env, HasDirOutput env, HasRunner env) => Guarded [(ParseCandidate, SingleFileResult)] -> RIO env (Guarded P_Context)
    finalize (Errors err) = pure (Errors err)
    finalize (Checked results warns) = do
      runner <- Ampersand.Basics.view runnerL
      doTrim <- Ampersand.Basics.view trimXLSXCellsL
      let (contexts, ifcSheets, graphs) = partitionResults (map snd results)
      triplesCtx <- case graphs of
        [] -> pure Nothing
        h : tl -> do
          let combined = mergeGraphs (h NE.:| tl)
          when (logLevel runner == LevelDebug) (writeRdfTList 0 combined)
          pure (Just $ graph2P_Context combined)
      -- Resolve the interface-format worksheets against the merged context, where the
      -- INTERFACE definitions and relations are finally available, and add the resulting
      -- populations. See 'xlsxIfcSheet2pops'.
      let infos = [(pcCanonical pc, info) | (pc, FromADL _ info) <- results]
          withXlsxIfcPops ctxs ws = do
            -- The interfaces that the files use on this context, with the declarations they find.
            used <- attachUses infos
            let merged0 = bar ctxs
                merged = merged0 {ctx_ifcs = ctx_ifcs merged0 <> used}
            case concat <$> traverse (xlsxIfcSheet2pops doTrim (ctx_ifcs merged) (ctx_ds merged)) ifcSheets of
              Errors err -> Errors err
              Checked pops ws3 -> Checked merged {ctx_pops = ctx_pops merged <> pops} (ws <> ws3)
      pure $ case triplesCtx of
        Nothing -> withXlsxIfcPops contexts warns
        Just (Checked pCtx ws2) -> withXlsxIfcPops (contexts <> [pCtx]) (warns <> ws2)
        Just (Errors err) -> Errors err
      where
        partitionResults :: [SingleFileResult] -> ([P_Context], [XlsxIfcSheet], [RDF TList])
        partitionResults = foldr step ([], [], [])
          where
            step (FromADL c _) (cs, ss, gs) = (c : cs, ss, gs)
            step (FromXlsx c s) (cs, ss, gs) = (c : cs, s <> ss, gs)
            step (FromGraph g) (cs, ss, gs) = (cs, ss, g : gs)
        bar :: [P_Context] -> P_Context
        bar xs = case xs of
          [] -> fatal "Impossible"
          h : tl -> foldl' mergeContexts h tl

-- writeSingleRDF ::
--   (HasLogFunc env) =>
--   Guarded [(ParseCandidate, SingleFileResult)] ->
--   RIO env ()
-- writeSingleRDF results = do
--   let graphs = rights . fmap snd <$> results
--   case graphs of
--     Checked xs@(_ : _) _ ->
--       mapM_ (uncurry writeRdfTList) $ zip [0 ..] xs
--     _ -> pure ()

-- | Parses several ADL files
parseADLs ::
  (HasFSpecGenOpts env, HasLogFunc env) =>
  -- | The directories to which reading is confined, if it is confined. A file
  --   from the user must then lie in one of these directories or below. A file
  --   that is built into the compiler is always allowed.
  Maybe [FilePath] ->
  -- | The list of files that have already been parsed
  [ParseCandidate] ->
  -- | A list of files that still are to be parsed.
  [ParseCandidate] ->
  -- | The resulting contexts and the ParseCandidate that is the source for that P_Context
  RIO env (Guarded [(ParseCandidate, SingleFileResult)])
parseADLs confinement parsedFilePaths fpIncludes =
  case fpIncludes of
    [] -> return $ pure []
    x : xs
      | x `elem` parsedFilePaths -> parseADLs confinement parsedFilePaths xs
      | isOutside x ->
          -- The message leaves out where the file was looked for, so that it tells
          -- a caller nothing about the machine that the compiler runs on.
          return
            $ mkErrorReadingINCLUDE
              (pcOrigin x)
              [ "This INCLUDE names a file outside the directory of the script.",
                "Here, the compiler reads no files outside that directory."
              ]
      | otherwise -> whenCheckedM (parseSingleADL x) parseTheRest
      where
        parseTheRest (ctx, includes) =
          whenCheckedM
            (parseADLs confinement (parsedFilePaths <> [x]) (includes <> xs))
            (\rst -> pure . pure $ (x, ctx) : rst) -- return . pure . (:) (x,ctx)
  where
    isOutside :: ParseCandidate -> Bool
    isOutside pc = case (confinement, pcFileKind pc) of
      (Just dirs, Nothing) -> not (any (`contains` pcCanonical pc) dirs)
      _ -> False
    -- Both paths are free of @.@ and @..@: a root is canonicalized, and the path
    -- of an INCLUDE is reduced when its candidate is made.
    contains :: FilePath -> FilePath -> Bool
    contains dir fp = splitDirectories dir `L.isPrefixOf` splitDirectories fp

-- | ParseCandidate is intended to represent an INCLUDE-statement.
--   This information is gathered while parsing and returned alongside the parse result.
data ParseCandidate = ParseCandidate
  { pcBasePath :: Maybe FilePath, -- The absolute path to prepend in case of relative filePaths
    pcOrigin :: Maybe Origin,
    pcFileKind :: Maybe FileKind, -- In case the file is included into ampersand.exe, its FileKind.
    pcCanonical :: FilePath, -- The canonicalized path of the candicate
    pcDefineds :: Set.Set PreProcDefine,
    pcSelect :: Selection -- Which of the contexts in the file are meant
  }

-- | A file can contain several contexts. A selection says which of them are read.
data Selection
  = -- | the context that the file starts with: the file is the root of a script
    FirstContext
  | -- | everything in the file: the file is included with INCLUDE, which brings in its text
    WholeFile
  | -- | the context with this name: the file is named after FROM in an inclusion statement
    TheContext Name
  deriving (Eq)

instance Eq ParseCandidate where
  a == b = pcFileKind a == pcFileKind b && pcCanonical a `equalFilePath` pcCanonical b && pcSelect a == pcSelect b

-- | What a script file contains besides the selected context.
data FileInfo = FileInfo
  { -- | the inclusion statements in the file
    fiInclusions :: ![Inclusion],
    -- | the names of the contexts in the file
    fiBlocks :: ![Name],
    -- | the interfaces that the file declares
    fiDecls :: ![P_Interface],
    -- | the uses of an interface on the selected context
    fiLocalUses :: ![InterfaceUse],
    -- | the uses of an interface on a context in another file, with the file and the name of that context
    fiForeignUses :: ![(ContextKey, InterfaceUse)],
    -- | the front-ends of the file, with the file and the name of their context if that is not the selected context
    fiFrontends :: ![(Maybe ContextKey, Frontend)]
  }

-- | The declaration that a use of an interface names, with the roles of the use.
--   A use finds its declaration in the file in which it stands, and else in another file of the same context,
--   such as a file that it brings in with INCLUDE.
declarationOf :: [(FilePath, FileInfo)] -> FilePath -> InterfaceUse -> Guarded P_Interface
declarationOf infos file u =
  case (\ds -> if null ds then [d | (_, info) <- others, d <- fiDecls info, ifc_Name d == iuName u] else ds) [d | (_, info) <- own, d <- fiDecls info, ifc_Name d == iuName u] of
    [d] -> pure d {ifc_Roles = iuRoles u}
    ds@(_ : _ : _) ->
      mkErrorReadingINCLUDE
        (Just (iuOrigin u))
        [ "There are " <> tshow (length ds) <> " declarations of the interface " <> fullName (iuName u) <> ", so this use does not say which one it means.",
          "  Every interface must have a unique name. The declarations stand at: " <> T.intercalate ", " (map (tshow . origin) ds) <> "."
        ]
    [] ->
      mkErrorReadingINCLUDE
        (Just (iuOrigin u))
        [ "There is no declaration of the interface " <> fullName (iuName u) <> " in " <> T.pack (takeFileName file) <> ".",
          "  Declare it outside every CONTEXT block: INTERFACE " <> fullName (iuName u) <> " : <term> <box>."
        ]
  where
    (own, others) = L.partition ((== file) . fst) infos

-- | The interfaces that the files of a context use on that context.
--   Two uses of one declaration give one interface, for the roles of both.
attachUses :: [(FilePath, FileInfo)] -> Guarded [P_Interface]
attachUses infos = do
  used <- sequenceA [declarationOf infos file u | (file, info) <- infos, u <- fiLocalUses info]
  pure (map combine (L.groupBy ((==) `on` key) (L.sortOn key used)))
  where
    key d = (fullName (ifc_Name d), tshow (origin d))
    combine ds = case ds of
      d : tl -> d {ifc_Roles = concatMap ifc_Roles (d : tl)}
      [] -> fatal "A group is never empty."

-- | The result of parsing a single file. An .xlsx file additionally carries its raw
--   interface-format worksheets ('XlsxIfcSheet'), which can only be resolved after all
--   contexts are merged (because the INTERFACE definitions live in sibling .adl files).
data SingleFileResult
  = FromADL P_Context FileInfo
  | FromXlsx P_Context [XlsxIfcSheet]
  | FromGraph (RDF TList)

-- | Parse an Ampersand file, but not its includes (which are simply returned as a list)
parseSingleADL ::
  (HasFSpecGenOpts env, HasLogFunc env) =>
  ParseCandidate ->
  RIO env (Guarded (SingleFileResult, [ParseCandidate]))
parseSingleADL pc =
  do
    case pcFileKind pc of
      Just _ ->
        {- reading a file that is included into ampersand.exe -}
        logDebug $ "Reading internal file " <> display (T.pack filePath)
      Nothing -> logDebug $ "Reading file " <> display (T.pack filePath)
    exists <- liftIO $ doesFileExist filePath
    if isJust (pcFileKind pc) || exists
      then parseSingleADL'
      else
        return
          $ mkErrorReadingINCLUDE
            (pcOrigin pc)
            [ "While looking for " <> T.pack filePath,
              "   File does not exist."
            ]
  where
    filePath = pcCanonical pc
    parseSingleADL' :: (HasFSpecGenOpts env, HasLogFunc env) => RIO env (Guarded (SingleFileResult, [ParseCandidate]))
    parseSingleADL'
      | -- This feature enables the parsing of Excel files, that are prepared for Ampersand.
        extension == ".xlsx" = do
          popFromExcel <- catchInvalidXlsx $ parseXlsxFile (pcFileKind pc) filePath
          return ((\(ctx, sheets) -> (FromXlsx ctx sheets, [])) <$> popFromExcel) -- An Excel file does not contain include files
      | -- This feature enables the parsing of Archimate models in ArchiMate® Model Exchange File Format
        extension == ".archimate" = do
          ctxFromArchi <- archi2PContext filePath -- e.g. "CA repository.xml"
          logInfo (display (T.pack filePath) <> " has been interpreted as an Archi-repository.")
          case ctxFromArchi of
            Checked ctx _ -> do
              writeFileUtf8 "ArchiMetaModel.adl" (showP ctx)
              logInfo "ArchiMetaModel.adl written"
            Errors _ -> pure ()
          return ((,[]) . fromContext <$> ctxFromArchi) -- An Archimate file does not contain include files
      | -- A .json file holds a meta-population, as `ampersand population` writes it.
        extension == ".json" = do
          ctxFromAtlas <- catchInvalidJSON $ parseJsonScript filePath
          return ((,[]) . fromContext <$> ctxFromAtlas) -- A .json file does not contain include files
      | -- This feature enables the parsing of .json files, that can be generated with the Atlas.
        extension == ".ttl" = do
          mfileContents <- readFileUtf8Lenient filePath
          case mfileContents of
            Left err -> return $ mkErrorReadingINCLUDE (pcOrigin pc) err
            Right fileContents -> return $ (,[]) . fromGraph <$> parseTurtle fileContents
      | -- This feature enables reading IFC (STEP/Part-21) files. Note that the .ifc
        -- extension is overloaded: Ampersand also uses it for interface scripts. We
        -- discriminate on the Part-21 magic header ("ISO-10303-21"); only then do we
        -- treat the file as IFC. Anything else falls through to ordinary ADL parsing.
        extension == ".ifc" = do
          mfileContents <- readFileContents
          case mfileContents of
            Left err -> return $ mkErrorReadingINCLUDE (pcOrigin pc) err
            Right fileContents
              | isStepFile fileContents -> do
                  ctxFromIfc <- parseIfcStep filePath fileContents
                  logInfo (display (T.pack filePath) <> " has been interpreted as an IFC (STEP/Part-21) file.")
                  return ((,[]) . fromContext <$> ctxFromIfc) -- An IFC file does not contain include files
              | otherwise -> parseAsAdl fileContents
      | otherwise = do
          mFileContents <- readFileContents
          case mFileContents of
            Left err -> return $ mkErrorReadingINCLUDE (pcOrigin pc) err
            Right fileContents -> parseAsAdl fileContents
      where
        -- \| Read the file's contents, honouring 'pcFileKind': internal (statically
        -- bundled) files come from the embedded archive, external files from disk.
        -- Both the .ifc branch and the ordinary ADL branch use this, so an internal
        -- interface script such as PrototypeContext's @Interfaces.ifc@ is still found
        -- by the installed binary, which has no source tree on disk.
        readFileContents =
          case pcFileKind pc of
            Just fileKind ->
              case getStaticFileContent fileKind filePath of
                Just cont -> return (Right . stripBom . decodeUtf8 $ cont)
                Nothing -> fatal ("Statically included " <> tshow fileKind <> " files. \n  Cannot find `" <> T.pack filePath <> "`.")
            Nothing ->
              readFileUtf8Lenient filePath
        -- \| Parse already-read text as an ordinary ADL script (with INCLUDEs).
        parseAsAdl :: Text -> RIO env (Guarded (SingleFileResult, [ParseCandidate]))
        parseAsAdl fileContents =
          let -- TODO: This should be cleaned up. Probably better to do all the file reading
              --       first, then parsing and typechecking of each module, building a tree P_Contexts
              meat :: Guarded (SingleFileResult, [Include])
              meat = preProcess filePath (pcDefineds pc) (T.unpack fileContents) >>= parseScriptFile filePath . T.pack >>= chooseContexts
              proces :: Guarded (SingleFileResult, [Include]) -> RIO env (Guarded (SingleFileResult, [ParseCandidate]))
              proces (Errors err) = pure (Errors err)
              proces (Checked (ctxts, includes) ws) =
                addWarnings ws . foo <$> mapM include2ParseCandidate includes
                where
                  foo :: [Guarded ParseCandidate] -> Guarded (SingleFileResult, [ParseCandidate])
                  foo xs = (ctxts,) <$> sequence xs
           in proces meat
        -- \| A Part-21 (STEP/IFC) file starts with the @ISO-10303-21@ magic token.
        isStepFile :: Text -> Bool
        isStepFile t = "ISO-10303-21" `T.isPrefixOf` T.stripStart (stripBomText t)
        stripBomText :: Text -> Text
        stripBomText t = fromMaybe t (T.stripPrefix "\xFEFF" t)
        -- \| Bind an IFC (STEP) file to its EXPRESS schema (chosen via the
        -- FILE_SCHEMA header, default IFC4X3_ADD2) and produce a P_Context. The
        -- schema is loaded from the statically bundled IFCSchemas resource.
        parseIfcStep :: FilePath -> Text -> RIO env (Guarded P_Context)
        parseIfcStep fp ifcText = do
          let schemaName = fromMaybe defaultSchemaName (fileSchemaName ifcText)
              schemaFile = T.unpack schemaName <> ".exp"
          case getStaticFileContent IFCSchemas schemaFile of
            Just cont ->
              pure $ ifc2PContextFromTexts (T.pack fp) ifcText (decodeUtf8 cont)
            Nothing ->
              -- Unknown schema name: fall back to the default schema if possible.
              case getStaticFileContent IFCSchemas (T.unpack defaultSchemaName <> ".exp") of
                Just cont ->
                  pure $ ifc2PContextFromTexts (T.pack fp) ifcText (decodeUtf8 cont)
                Nothing ->
                  pure
                    $ mkErrorReadingINCLUDE
                      (pcOrigin pc)
                      ["No bundled EXPRESS schema found for " <> schemaName <> " (looked for " <> T.pack schemaFile <> ")."]
        -- \| Take from the file the contexts that the candidate asks for.
        --   Fragments with the same context name are united.
        chooseContexts :: ([FileStatement], [(P_Context, [Include])]) -> Guarded (SingleFileResult, [Include])
        chooseContexts (stmts, blocks) =
          traverse_ insideBlock [(ctx_nm c, ifc) | (c, _) <- blocks, ifc <- ctx_ifcs c]
            *> case chosen of
              [] -> case pcSelect pc of
                TheContext nm ->
                  mkErrorReadingINCLUDE
                    (pcOrigin pc)
                    [ "The file " <> T.pack filePath <> " contains no context with the name " <> fullName nm <> ".",
                      "  It contains: " <> T.intercalate ", " (map fullName names) <> "."
                    ]
                _ ->
                  mkErrorReadingINCLUDE
                    (pcOrigin pc)
                    ["The file " <> T.pack filePath <> " contains inclusion statements and no context."]
              (h, incls) : tl -> do
                placedUses <- traverse (\u -> (u,) <$> place (iuContext u) (iuFrom u) (iuOrigin u)) [u | FsInterfaceUse u <- stmts]
                placedFrontends <- traverse (\fe -> (fe,) <$> place (feContext fe) (feFrom fe) (feOrigin fe)) [fe | FsFrontend fe <- stmts]
                let info =
                      FileInfo
                        { fiInclusions = [i | FsInclusion i <- stmts],
                          fiBlocks = names,
                          fiDecls = [d | FsInterface d <- stmts],
                          fiLocalUses = [u | (u, Just Nothing) <- placedUses],
                          fiForeignUses = [(k, u) | (u, Just (Just k)) <- placedUses],
                          fiFrontends = [(mk, fe) | (fe, Just mk) <- placedFrontends]
                        }
                pure (FromADL (foldl' mergeContexts h (map fst tl)) info, incls <> concatMap snd tl)
          where
            names = L.nub (map (ctx_nm . fst) blocks)
            chosenNames = L.nub (map (ctx_nm . fst) chosen)
            -- Where a statement with ON puts its interface or front-end: on the selected context (Just Nothing),
            -- on a context in another file (Just (Just key)), or on another context in this file, which the compiler reads when it reads that context (Nothing).
            place :: Name -> Maybe FilePath -> Origin -> Guarded (Maybe (Maybe ContextKey))
            place ctx from orig = case from of
              Just f
                | not (myNormalise (takeDirectory filePath </> f) `equalFilePath` filePath) ->
                    pure (Just (Just (myNormalise (takeDirectory filePath </> f), fullName ctx)))
              _
                | ctx `elem` chosenNames -> pure (Just Nothing)
                | ctx `elem` names -> pure Nothing
                | otherwise ->
                    mkErrorReadingINCLUDE
                      (Just orig)
                      [ "The context " <> fullName ctx <> " is not in this file.",
                        "  Say where it is to be found, by adding FROM followed by the name of its file."
                      ]
            -- Since Ampersand 6 an interface stands outside every CONTEXT block.
            insideBlock :: (Name, P_Interface) -> Guarded ()
            insideBlock (ctx, ifc) =
              mkErrorReadingINCLUDE
                (Just (origin ifc))
                [ "The interface " <> fullName (ifc_Name ifc) <> " stands inside the context " <> fullName ctx <> ".",
                  "  Since Ampersand 6 an interface stands outside every CONTEXT block.",
                  "  Write it after the block as INTERFACE " <> fullName (ifc_Name ifc) <> " ON " <> fullName ctx <> " FOR ... : ...,",
                  "  which declares the interface and uses it on " <> fullName ctx <> ".",
                  "  The script scripts/interfaces-outside-contexts.py in the Ampersand repository moves the interfaces of a script out of its blocks,",
                  "  and scripts/interface-on-shorthand.py then writes each of them in that way."
                ]
            chosen = case (pcSelect pc, blocks) of
              (WholeFile, _) -> blocks
              (TheContext nm, _) -> filter ((== nm) . ctx_nm . fst) blocks
              (FirstContext, (c, _) : _) -> filter ((== ctx_nm c) . ctx_nm . fst) blocks
              (FirstContext, []) -> []
        fromContext :: P_Context -> SingleFileResult
        fromContext c = FromADL c (FileInfo [] [ctx_nm c] [] [] [] [])
        fromGraph :: RDF TList -> SingleFileResult
        fromGraph = FromGraph
        include2ParseCandidate :: Include -> RIO env (Guarded ParseCandidate)
        include2ParseCandidate (Include org str defs) = do
          let canonical = myNormalise (takeDirectory filePath </> str)
              defineds = processFlags (pcDefineds pc) (map T.unpack defs)
          return
            $ Checked
              ParseCandidate
                { pcBasePath = Just filePath,
                  pcOrigin = Just org,
                  pcFileKind = pcFileKind pc,
                  pcCanonical = canonical,
                  pcDefineds = defineds,
                  pcSelect = WholeFile
                }
              []
        stripBom :: Text -> Text
        stripBom = T.dropPrefix (T.pack ['\239', '\187', '\191'])
        extension = map toLower $ takeExtension filePath
        catchInvalidXlsx :: RIO env a -> RIO env a
        catchInvalidXlsx m = catch m f
          where
            f :: SomeException -> RIO env a
            f exception = fatal ("The file does not seem to have a valid .xlsx structure:\n  " <> tshow exception)
        catchInvalidJSON :: RIO env a -> RIO env a
        catchInvalidJSON m = catch m f
          where
            f :: SomeException -> RIO env a
            f exception = fatal ("The file does not seem to have a valid .json structure:\n  " <> tshow exception)

-- | Reduce a file path such as @a/b/../c@ to @a/c@.
myNormalise :: FilePath -> FilePath
-- see http://neilmitchell.blogspot.nl/2015/10/filepaths-are-subtle-symlinks-are-hard.html why RIO.FilePath doesn't support reduction of x/foo/../bar into x/bar.
-- However, for most Ampersand use cases, we will not deal with symlinks.
-- As long as that assumption holds, we can make the following reductions
myNormalise fp = joinDrive drive . joinPath $ f [] dirs <> [file]
  where
    (drive, path) = splitDrive (normalise fp)
    (dirs, file) = case reverse $ splitPath path of
      [] -> fatal ("Illegal filePath: " <> tshow fp)
      last : reverseInit -> (reverse reverseInit, last)

    f :: [FilePath] -> [FilePath] -> [FilePath]
    f ds [] = ds
    f ds (x : xs)
      | is "." x = f ds xs -- reduce /a/b/./c to /a/b/c/
      | is ".." x = case reverse ds of
          [] -> fatal ("Illegal filePath: " <> tshow fp)
          _ : reverseInit -> f (reverse reverseInit) xs -- reduce a/b/c/../d/ to a/b/d/
      | otherwise = f (ds <> [x]) xs

is :: FilePath -> FilePath -> Bool
is str fp = case L.stripPrefix str fp of
  Just [chr] -> chr `elem` pathSeparators
  _ -> False

-- | Parses an isolated rule
-- In order to read derivation rules, we use the Ampersand parser.
-- Since it is applied on static code only, error messagea may be produced as fatals.
parseRule ::
  -- | The string to be parsed
  Text ->
  -- | The resulting rule
  Term TermPrim
parseRule str =
  case runParser pRule "inside Haskell code" str of
    Checked result _ -> result
    Errors msg -> fatal ("Parse errors in " <> str <> ":\n   " <> tshow msg)

parseTerm :: FilePath -> Text -> Guarded (Term TermPrim)
parseTerm = runParser pTerm

-- | Parses the term of a rule (a term, an inclusion or an equivalence) and reports errors as such.
parseRuleTerm :: FilePath -> Text -> Guarded (Term TermPrim)
parseRuleTerm = runParser pRule

-- | Parses an Ampersand file: its inclusion statements and its contexts
parseScriptFile ::
  -- | The file name (used for error messages)
  FilePath ->
  -- | The string to be parsed
  Text ->
  -- | The statements outside every context, and every context with the files it includes
  Guarded ([FileStatement], [(P_Context, [Include])])
parseScriptFile inp = do
  x <- runParser pFile' inp
  return $ case x of
    Errors err -> Errors err
    Checked (result, state) warns -> Checked result $ warns ++ map toWarning (parseMessages state)
  where
    pFile' = build <$> pFile <*> getState
    build :: a -> ParserState -> (a, ParserState)
    build res state = (res, state)
    toWarning (orig, msg) = mkParserStateWarning orig msg

-- | Parses an Ampersand context
parseCtx ::
  -- | The file name (used for error messages)
  FilePath ->
  -- | The string to be parsed
  Text ->
  -- | The context and a list of included files
  Guarded (P_Context, [Include])
parseCtx inp txt = do
  (stmts, blocks) <- parseScriptFile inp txt
  case blocks of
    [] -> mkErrorReadingINCLUDE Nothing ["The file " <> T.pack inp <> " contains no context."]
    (h, incls) : tl -> do
      let info = FileInfo [] [] [d | FsInterface d <- stmts] [u | FsInterfaceUse u <- stmts, isNothing (iuFrom u)] [] []
          merged = foldl' mergeContexts h (map fst tl)
      used <- attachUses [(inp, info)]
      pure (merged {ctx_ifcs = ctx_ifcs merged <> used}, incls <> concatMap snd tl)
