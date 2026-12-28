{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | An HTTP/JSON server front-end on the Ampersand daemon core.
--
-- It exposes the same parse+typecheck pipeline as @ampersand daemon@
-- (`Ampersand.Daemon.Parser.parseProject`), but driven by HTTP requests
-- instead of file-watching, and returning structured `Load` diagnostics as
-- JSON instead of rendering to a terminal. The daemon core thus has two
-- front-ends: the file watcher for an editor, and this service for callers
-- such as RAP that have a script in memory rather than on disk.
--
-- Endpoints:
--
--   * @GET  \/health@                     — liveness probe
--   * @POST \/check@      {script}        — type-check a full ADL script
--   * @POST \/translate@  {script,term}   — type-check a single term in the script's context
--   * @POST \/fspec@      {dump}          — validate a meta-population as a script
--   * @POST \/import@     {dump}          — reconstruct an .adl script from a meta-population
--   * @POST \/population@ {script[,name]} — the population of the script in terms of FormalAmpersand
--   * @POST \/twin\/open@  {script[,name]} — make a twin of the script; its key and its population
--   * @POST \/twin\/edit@  {key,edits}     — apply edits of the Atlas to a twin; the new key, the changed pairs, the atoms that replace others and the script
--   * @POST \/twin\/replace@ {key,script[,name]} — replace the script of a twin by another; answers as @\/twin\/edit@
module Ampersand.Commands.Serve
  ( runServe,
    newService,
    Reply,
    spliceProbe,
    safeName,
  )
where

import Ampersand.Basics
import Ampersand.Core.ShowPStruct (showP)
import Ampersand.Daemon.Parser (parseProject)
import Ampersand.Daemon.Types (Load (..), Severity (..), isMessage)
import Ampersand.FSpec.ToFSpec.CreateFspec (createFspec)
import Ampersand.Input.ADL1.CtxError (Guarded (..))
import Ampersand.Input.FromMetaPopulation (RelKey, parseJsonScript)
import Ampersand.Input.Parsing (parseFilesTransitive)
import Ampersand.Misc.HasClasses
import Ampersand.Output.ToJSON.ToJson (populationToJSON)
import Ampersand.Twin.Shift (diffShifts)
import Ampersand.Twin.Twin (Delta (..), Edit (..), Located (..), Nonterminal (..), Twin (..), applyEdits, compileTwin, delta, locate)
import Ampersand.Types.Config (ExtendedRunner, HasRunner)
import Data.Aeson ((.:), (.:?), (.=))
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Types as JSONTypes
import Data.Text (splitOn)
import Network.HTTP.Types (Method, Status, hContentType, status200, status400, status404)
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import qualified RIO.ByteString.Lazy as BL
import RIO.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import RIO.FilePath ((</>))
import qualified RIO.List as L
import qualified RIO.Map as Map
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T
import System.Environment (lookupEnv)

-- | The environment constraints needed to run the daemon parse pipeline.
type ServeEnv env =
  ( HasDirOutput env,
    HasDaemonOpts env,
    HasFSpecGenOpts env,
    HasRunner env
  )

-- | The scratch directories that a request is working in right now. A request
--   waits while another request holds the directory it needs; see 'withScript'.
type Busy = TVar (Set FilePath)

-- | The twins the service holds, by key, each with the moment it was last asked for.
--   The service forgets the twin asked for longest ago once it holds more than 'twinLimit',
--   so a dry run that nobody commits does not stay forever.
type Twins = TVar (Map Text (Int, Twin), Int)

twinLimit :: Int
twinLimit = 256

-- | Entry point, wired into the CLI as @ampersand serve@. Reuses 'DaemonOpts'
--   (so 'parseProject' is satisfied) and listens on @AMPERSAND_SERVE_PORT@
--   (default 8080).
runServe :: RIO (ExtendedRunner DaemonOpts) ()
runServe = do
  env <- ask
  mPort <- liftIO $ lookupEnv "AMPERSAND_SERVE_PORT"
  let port = fromMaybe 8080 (mPort >>= readMaybe) :: Int
  logInfo $ "Ampersand serve: listening on http://0.0.0.0:" <> display port
  logInfo "  GET /health | POST /check {script} | POST /translate {script,term} | POST /fspec {dump} | POST /import {dump} | POST /population {script}"
  service <- liftIO $ newService env
  liftIO $ Warp.run port (waiApp service)

-- | What the service answers to a request: a status and a JSON document.
type Reply = (Status, BL.ByteString)

-- | The service itself: a method, a path and a request body in, a reply out.
--   The web server wraps it, and the test suite asks it without a web server.
newService :: (ServeEnv env) => env -> IO (Method -> [Text] -> BL.ByteString -> IO Reply)
newService env0 = do
  busy <- newTVarIO Set.empty
  twins <- newTVarIO (Map.empty, 0)
  -- The service compiles scripts of callers it does not know, so a script may
  -- only INCLUDE files from the scratch directory of its own request.
  let env = set confineIncludesL True env0
  pure $ \method path body -> case (method, path) of
    ("GET", ["health"]) ->
      pure $ jsonResp status200 (JSON.object ["status" .= ("ok" :: Text)])
    ("POST", ["check"]) -> runRIO env (handleCheck busy body)
    ("POST", ["translate"]) -> runRIO env (handleTranslate busy body)
    ("POST", ["fspec"]) -> runRIO env (handleFspec busy body)
    ("POST", ["import"]) -> runRIO env (handleImport busy body)
    ("POST", ["population"]) -> runRIO env (handlePopulation busy body)
    ("POST", ["twin", "open"]) -> runRIO env (handleTwinOpen busy twins body)
    ("POST", ["twin", "edit"]) -> runRIO env (handleTwinEdit twins body)
    ("POST", ["twin", "replace"]) -> runRIO env (handleTwinReplace busy twins body)
    _ -> pure $ jsonResp status404 (JSON.object ["error" .= ("not found" :: Text)])

waiApp :: (Method -> [Text] -> BL.ByteString -> IO Reply) -> Wai.Application
waiApp service req respond = do
  body <- Wai.strictRequestBody req
  (status, reply) <- service (Wai.requestMethod req) (Wai.pathInfo req) body
  respond $ Wai.responseLBS status [(hContentType, "application/json")] reply

-- Request bodies ------------------------------------------------------------

newtype CheckReq = CheckReq Text

instance JSON.FromJSON CheckReq where
  parseJSON = JSON.withObject "CheckReq" $ \v -> CheckReq <$> v .: "script"

-- | Next to the script, @\/population@ takes an optional file name. The name
--   matters, because the compiler records the origin of every element and
--   derives generated names from it. A caller who wants the same population as
--   the command yields on a file of that name, passes the name along.
data PopulationReq = PopulationReq Text (Maybe Text)

-- | @{key, script[, name]}@: the twin with that key gets the context of the script.
data TwinReplaceReq = TwinReplaceReq Text Text (Maybe Text)

instance JSON.FromJSON TwinReplaceReq where
  parseJSON = JSON.withObject "TwinReplaceReq" $ \v ->
    TwinReplaceReq <$> v .: "key" <*> v .: "script" <*> v .:? "name"

instance JSON.FromJSON PopulationReq where
  parseJSON = JSON.withObject "PopulationReq" $ \v ->
    PopulationReq <$> v .: "script" <*> v .:? "name"

newtype FspecReq = FspecReq Text

instance JSON.FromJSON FspecReq where
  parseJSON = JSON.withObject "FspecReq" $ \v -> FspecReq <$> v .: "dump"

data TranslateReq = TranslateReq Text Text

instance JSON.FromJSON TranslateReq where
  parseJSON = JSON.withObject "TranslateReq" $ \v ->
    TranslateReq <$> v .: "script" <*> v .: "term"

-- | @{key, edits: [...]}@: the edits apply in order, as one transaction. An edit is one of
--
--   * @{op: "renameRelation", relation, name}@ — rename a relation, named by its atom, and every place bound to it;
--   * @{element, nonterminal, text}@ — replace the text of the element with that atom by @text@, which the parser
--     reads as the nonterminal @RelationDef@, @Meaning@ or @Purpose@; the rest of the script keeps its text,
--     and the origins after the element move by the difference in length (claim PRF-34);
--   * @{nonterminal, text[, pattern]}@ — add a new @RelationDef@ or @Purpose@ at the end of the context, or at
--     the end of the pattern with that atom; a meaning is added by an update of its relation.
--
--   A text with a comment or with white space around it is refused.
data TwinEditReq = TwinEditReq Text [Edit]

instance JSON.FromJSON TwinEditReq where
  parseJSON = JSON.withObject "TwinEditReq" $ \v ->
    TwinEditReq <$> v .: "key" <*> (v .: "edits" >>= traverse edit)
    where
      edit = JSON.withObject "Edit" $ \e -> do
        op <- e .:? "op"
        case op :: Maybe Text of
          Just "renameRelation" -> RenameRelation <$> e .: "relation" <*> e .: "name"
          Just other -> fail ("unknown edit " <> T.unpack other)
          Nothing -> do
            nt <- e .: "nonterminal" >>= nonterminal
            element <- e .:? "element"
            txt <- e .: "text"
            case element of
              Just atom -> pure (Update atom nt txt)
              Nothing -> Insert nt txt <$> e .:? "pattern"
      nonterminal :: Text -> JSONTypes.Parser Nonterminal
      nonterminal nt = case nt of
        "RelationDef" -> pure RelationDef
        "Meaning" -> pure Meaning
        "Purpose" -> pure Purpose
        _ -> fail ("unknown nonterminal " <> T.unpack nt <> "; known are RelationDef, Meaning and Purpose")

-- Handlers ------------------------------------------------------------------

handleCheck :: (ServeEnv env) => Busy -> BL.ByteString -> RIO env Reply
handleCheck busy = withDecoded $ \(CheckReq script) -> do
  msgs <- checkText busy "script.adl" script
  pure $ resultResp msgs Nothing

handleFspec :: (ServeEnv env) => Busy -> BL.ByteString -> RIO env Reply
handleFspec busy = withDecoded $ \(FspecReq dump) -> do
  -- The parser reads a .json file as a meta-population, so checking the
  -- dump as a .json file validates it as the script it restores.
  msgs <- checkText busy "script.json" dump
  pure $ resultResp msgs Nothing

handleTranslate :: (ServeEnv env) => Busy -> BL.ByteString -> RIO env Reply
handleTranslate busy = withDecoded $ \(TranslateReq script term) -> do
  msgs <- checkText busy "script.adl" (spliceProbe script term)
  pure $ resultResp msgs (Just term)

-- | Reconstruct an .adl script from a population in terms of FormalAmpersand: the meta-population
--   that 'handlePopulation' gives. Reuses the way back of the compiler
--   ('parseJsonScript') and the pretty-printer (showP), so the way back has no second implementation.
handleImport :: Busy -> BL.ByteString -> RIO env Reply
handleImport busy = withDecoded $ \(FspecReq dump) -> do
  result <- withScript busy "script.json" dump parseJsonScript
  pure $ case result of
    Checked ctx _ ->
      jsonResp status200 (JSON.object ["ok" .= True, "adl" .= showP ctx])
    Errors errs ->
      jsonResp status200 (JSON.object ["ok" .= False, "diagnostics" .= map tshow (NE.toList errs)])

-- | A script as text in, its population in terms of FormalAmpersand as JSON
--   out. This is what @ampersand population --build-recipe Grind
--   --output-format json@ writes to a file. Offering it here lets a caller
--   such as RAP obtain the population without a compiler in its own image.
handlePopulation :: (ServeEnv env) => Busy -> BL.ByteString -> RIO env Reply
handlePopulation busy = withDecoded $ \(PopulationReq script mName) ->
  withScript busy (safeName mName) script $ \fp -> do
    env <- ask
    let withThisScript =
          set rootFileL (Roots (fp NE.:| []))
            . set recipeL Grind
    result <- local withThisScript createFspec
    case result of
      Checked fSpec _ ->
        pure (status200, populationToJSON env fSpec)
      Errors errs ->
        pure
          $ jsonResp
            status200
            (JSON.object ["ok" .= False, "diagnostics" .= map tshow (NE.toList errs)])

-- | Make a twin of a script that parses, keep it, and answer its key, its population
--   as pairs per relation of FormalAmpersand, and what the typechecker found.
--   A script that does not typecheck still makes a twin, with an empty population.
handleTwinOpen :: (ServeEnv env) => Busy -> Twins -> BL.ByteString -> RIO env Reply
handleTwinOpen busy twins = withDecoded $ \(PopulationReq script mName) -> do
  result <- withScript busy (safeName mName) script $ \fp -> do
    let roots = Roots (fp NE.:| [])
    (_, parsed) <- local (set rootFileL roots) (parseFilesTransitive roots)
    env <- ask
    pure (compileTwin env Nothing fp script [] [] <$> parsed)
  case result of
    Checked twin _ -> do
      remember twins twin
      pure
        $ jsonResp status200
        $ JSON.object
          [ "ok" .= True,
            "key" .= twinKey twin,
            "typed" .= twinTyped twin,
            "script" .= twinScript twin,
            "adl" .= showP (twinContext twin),
            "population" .= pairsJSON (twinPopulation twin),
            "diagnostics" .= twinDiagnosticsJSON twin
          ]
    Errors errs -> pure (diagnosticsResp (NE.toList errs))

-- | Apply edits to the twin with the given key, keep the result as a new twin next to the old one,
--   and answer its key, the script, what the typechecker found, and how the Atlas follows.
--   From a twin that typechecks to one that typechecks, the Atlas adds and removes the pairs in @added@ and @removed@.
--   To a twin that does not typecheck, both are empty: the Atlas holds the edit already.
--   From a twin that does not typecheck to one that does, @full@ is true and @population@ holds the whole population,
--   because the Atlas may hold pairs from the time in between that no delta would remove.
--   Only edits that cannot be applied, such as one on an atom the twin does not know, answer @ok: false@.
handleTwinEdit :: (ServeEnv env) => Twins -> BL.ByteString -> RIO env Reply
handleTwinEdit twins = withDecoded $ \(TwinEditReq key edits) -> do
  mTwin <- recall twins key
  case mTwin of
    Nothing -> pure $ jsonResp status404 (JSON.object ["ok" .= False, "error" .= ("no twin with key " <> key)])
    Just twin -> do
      env <- ask
      case applyEdits env edits twin of
        Checked twin' _ -> followUp twins twin twin'
        Errors errs -> pure (diagnosticsResp (NE.toList errs))

-- | Replace the script of the twin with the given key by another script, as an edit of the whole script.
--   The answer is that of '/twin/edit', so a change of the script reaches the Atlas as the pairs it adds and removes.
--   Only a script that does not parse is refused.
--   The twin compares the two scripts ('diffShifts'), so an element of the Atlas outside the text that changed
--   can still be edited by its atom when the new script does not typecheck.
handleTwinReplace :: (ServeEnv env) => Busy -> Twins -> BL.ByteString -> RIO env Reply
handleTwinReplace busy twins = withDecoded $ \(TwinReplaceReq key script mName) -> do
  mTwin <- recall twins key
  case mTwin of
    Nothing -> pure $ jsonResp status404 (JSON.object ["ok" .= False, "error" .= ("no twin with key " <> key)])
    Just twin -> do
      result <- withScript busy (safeName mName) script $ \fp -> do
        let roots = Roots (fp NE.:| [])
        (_, parsed) <- local (set rootFileL roots) (parseFilesTransitive roots)
        env <- ask
        pure (compileTwin env (Just twin) fp script [] (diffShifts (twinFile twin) (twinScript twin) script) <$> parsed)
      case result of
        Checked twin' _ -> followUp twins twin twin'
        Errors errs -> pure (diagnosticsResp (NE.toList errs))

-- | Keep the twin that follows from another, and answer how the Atlas follows.
followUp :: (MonadIO m) => Twins -> Twin -> Twin -> m Reply
followUp twins twin twin' = do
  remember twins twin'
  let full = twinTyped twin' && not (twinTyped twin)
      d
        | twinTyped twin' && twinTyped twin = delta (twinStepShifts twin') (twinPopulation twin) (twinPopulation twin')
        | otherwise = Delta Map.empty Map.empty []
  pure
    $ jsonResp status200
    $ JSON.object
    $ [ "ok" .= True,
        "key" .= twinKey twin',
        "typed" .= twinTyped twin',
        "full" .= full,
        "added" .= pairsJSON (added d),
        "removed" .= pairsJSON (removed d),
        "renamed" .= [JSON.object ["from" .= o, "to" .= n] | (o, n) <- renamed d],
        "script" .= twinScript twin',
        "adl" .= showP (twinContext twin'),
        "diagnostics" .= twinDiagnosticsJSON twin'
      ]
    <> ["population" .= pairsJSON (twinPopulation twin') | full]

-- | What the typechecker found in a twin, each with the element it concerns:
--   @{message, atom}@ for an element the Atlas holds, @{message, element}@ for one it does not hold yet.
twinDiagnosticsJSON :: Twin -> JSON.Value
twinDiagnosticsJSON twin =
  JSON.toJSON
    [ JSON.object
        ( ["message" .= locMessage l]
            <> ["atom" .= a | Just a <- [locAtom l]]
            <> ["element" .= e | Just e <- [locElement l]]
        )
      | l <- locate twin <$> twinDiagnostics twin
    ]

-- | Keep a twin, and forget the one asked for longest ago when there are too many.
remember :: (MonadIO m) => Twins -> Twin -> m ()
remember twins twin = atomically $ modifyTVar' twins $ \(m, clock) ->
  let m' = Map.insert (twinKey twin) (clock, twin) m
      oldest = fst <$> listToMaybe (L.sortOn (fst . snd) (Map.toList m'))
   in if Map.size m' > twinLimit
        then (maybe m' (`Map.delete` m') oldest, clock + 1)
        else (m', clock + 1)

-- | The twin with a key, which counts as asking for it.
recall :: (MonadIO m) => Twins -> Text -> m (Maybe Twin)
recall twins key = atomically $ do
  (m, clock) <- readTVar twins
  case Map.lookup key m of
    Nothing -> pure Nothing
    Just (_, twin) -> do
      writeTVar twins (Map.insert key (clock, twin) m, clock + 1)
      pure (Just twin)

-- | Pairs per relation of FormalAmpersand, named as @\/population@ names them:
--   @[{relation: "FormalAmpersand.name[FormalAmpersand.Relation*FormalAmpersand.RelationName]", links: [{src, tgt}]}]@.
pairsJSON :: Map RelKey [(Text, Text)] -> JSON.Value
pairsJSON m =
  JSON.toJSON
    [ JSON.object
        [ "relation" .= (r <> "[" <> s <> "*" <> t <> "]"),
          "links" .= [JSON.object ["src" .= a, "tgt" .= b] | (a, b) <- ps]
        ]
      | ((r, s, t), ps) <- Map.toList m
    ]

diagnosticsResp :: (Show e) => [e] -> Reply
diagnosticsResp errs = jsonResp status200 (JSON.object ["ok" .= False, "diagnostics" .= map tshow errs])

-- Core ----------------------------------------------------------------------

-- | Write @content@ to a file called @fileName@ in a scratch directory of its own,
--   run @action@ on that file, and remove the directory afterwards.
--
--   The directory lies under the system's temporary directory, never in the
--   working directory of the service, so a name chosen by the caller cannot
--   touch a file that belongs to someone else.
--
--   The name of the directory is derived from the content rather than chosen at
--   random. The compiler records the origin of every element, including the
--   path of the source file, and derives generated names from it. With a random
--   path the same script would yield a different population on every request;
--   with this path, equal requests yield equal results.
--
--   Equal requests therefore share a directory. A request that finds its
--   directory in use waits until the other request has removed it, so no
--   request ever sees its script disappear halfway.
withScript :: Busy -> FilePath -> Text -> (FilePath -> RIO env a) -> RIO env a
withScript busy fileName content action = do
  base <- liftIO getTemporaryDirectory
  let dir = base </> ("ampersand-serve-" <> show (abs (hash content)))
      claim = atomically $ do
        inUse <- readTVar busy
        checkSTM (dir `Set.notMember` inUse)
        writeTVar busy (Set.insert dir inUse)
      release = do
        removeDirectoryRecursive dir `catchAny` const (pure ())
        atomically $ modifyTVar' busy (Set.delete dir)
  bracket_ claim release $ do
    createDirectoryIfMissing True dir
    let fp = dir </> fileName
    writeFileUtf8 fp content
    action fp

-- | The file name that the caller passes, reduced to a base name without
--   directories. Without a usable name the script is called @script.adl@.
safeName :: Maybe Text -> FilePath
safeName mName = case mName of
  Just n
    | let bare = T.unpack (T.takeWhileEnd (`notElem` ("/\\" :: String)) n),
      not (null bare),
      bare `notElem` [".", ".."] ->
        bare
  _ -> "script.adl"

-- | Type-check @content@ (written to a file called @fileName@) via the daemon
--   parse pipeline and return the resulting messages.
checkText :: (ServeEnv env) => Busy -> FilePath -> Text -> RIO env [Load]
checkText busy fileName content =
  withScript busy fileName content (fmap (filter isMessage . fst) . parseProject)

-- | Splice the term into the script as a probe rule, just before the last
--   @ENDCONTEXT@, so the type-checker reports any error in the term in context.
--   A rule @e |- e@ is well-typed exactly when @e@ is, and pins down its type.
spliceProbe :: Text -> Text -> Text
spliceProbe script term =
  case splitOn "ENDCONTEXT" script of
    [single] -> single <> probe
    parts ->
      T.intercalate "ENDCONTEXT" (initSafe parts)
        <> probe
        <> "ENDCONTEXT"
        <> lastSafe parts
  where
    probe =
      "\nRULE AmpersandDaemonProbe : ("
        <> term
        <> ") |- ("
        <> term
        <> ")\n"
    initSafe xs = case reverse xs of
      (_ : rest) -> reverse rest
      [] -> []
    lastSafe xs = case reverse xs of
      (x : _) -> x
      [] -> ""

-- Helpers -------------------------------------------------------------------

withDecoded ::
  (JSON.FromJSON a) =>
  (a -> RIO env Reply) ->
  BL.ByteString ->
  RIO env Reply
withDecoded action body = case JSON.eitherDecode body of
  Left e -> pure $ jsonResp status400 (JSON.object ["error" .= T.pack e])
  Right a -> action a

-- | @{ "ok": Bool, "diagnostics": [Load], "term"?: Text }@.
--   @ok@ reflects the absence of /errors/; warnings are reported but do not
--   make the result not-ok.
resultResp :: [Load] -> Maybe Text -> Reply
resultResp msgs mTerm =
  jsonResp status200
    . JSON.object
    $ [ "ok" .= not (any isErrorMsg msgs),
        "diagnostics" .= msgs
      ]
    <> maybe [] (\t -> ["term" .= t]) mTerm

isErrorMsg :: Load -> Bool
isErrorMsg Message {loadSeverity = Error} = True
isErrorMsg _ = False

jsonResp :: Status -> JSON.Value -> Reply
jsonResp st v = (st, JSON.encode v)
