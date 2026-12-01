{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}

-- | Generate what is needed to run a system of contexts.
--
--   Every database of a system has one application: that of the context that includes the other contexts on it.
--   The command @ampersand deploy@ writes, for the database of the context in the root file and every database
--   that it reaches: a Dockerfile that builds the application of that database on the prototype framework,
--   and one compose file that runs the applications next to one database server.
--
--   The script names the databases: a context lands on a database with its own name, unless an inclusion
--   statement gives it another name with @NAMED@. The compose file takes every name from the environment,
--   with the name in the script as the default, so that a deployment can run a version on a database with
--   another name. The application of a database gets the name of its own database, and the names of the
--   databases it reads, each under the name that the script gives it.
module Ampersand.Commands.Deploy
  ( deploy,
  )
where

import Ampersand.ADL1 (AEnforce (..), Cruds (..), HasSignature (..), ObjectDef (..))
import Ampersand.Basics
import Ampersand.Core.ParseTree (contextDatabases, databaseOfLabel, foreignContextFiles, foreignContexts, foreignLabelViews, frontendsOf, ownDatabase, statedClassifications)
import Ampersand.FSpec
import Ampersand.Input.ADL1.CtxError (Guarded (..))
import Ampersand.Misc.HasClasses
import Ampersand.Types.Config (HasRunner)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Encode.Pretty as JSON
import qualified RIO.ByteString.Lazy as BL
import RIO.Char (isAlphaNum, toLower, toUpper)
import RIO.Directory
import RIO.FilePath
import qualified RIO.List as L
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T

-- | One database of the system, as the deployment sees it, with its application.
data Member = Member
  { -- | the name of the service, and of the directory with its Dockerfile
    mId :: !Text,
    -- | the name of the context that installs the database and runs its application
    mName :: !Text,
    -- | the names of the contexts on the database, the one that installs it first
    mContexts :: ![Text],
    -- | the value for the option --context of the compiler; empty for the context in the root file
    mOption :: !Text,
    -- | the variable of the environment that holds the name of the database
    mVar :: !Text,
    -- | the name of the database, unless the environment says otherwise
    mDefaultDb :: !Text,
    -- | the databases it reads: the name by which the generated SQL refers to each of them, and its service
    mReaches :: ![(Text, Text)],
    -- | the databases it writes besides its own: through ENFORCE, CLASSIFY, or an interface that can change their data
    mWrites :: ![Text],
    -- | the port on which its application answers
    mPort :: !Int
  }

-- | A front-end of the system (a FRONTEND statement): a web server that serves the generated interfaces of its
--   front-end and passes the requests to the API on to its back-end, so that the browser sees one origin.
data FrontMember = FrontMember
  { -- | the name of the service, and of the directory with its Dockerfile
    fId :: !Text,
    -- | the name of the front-end in the script
    fName :: !Text,
    -- | the back-end it talks to
    fBackend :: !Member,
    -- | the roles of the front-end; none: every interface of the back-end
    fRoleNames :: ![Text],
    -- | the port on which it answers
    fPort :: !Int
  }

deploy ::
  (HasOutputFile env, HasDirOutput env, HasFSpecGenOpts env, HasTrimXLSXOpts env, HasRunner env) =>
  FSpec ->
  RIO env ()
deploy fSpec = do
  env <- ask
  roots <- mapM (liftIO . canonicalizePath) . NE.toList . getRoots $ view rootFileL env
  outDir <- liftIO . canonicalizePath $ view dirOutputL env
  let composeFile = outDir </> view outputfileL env
      rootFile = case roots of
        h : _ -> h
        [] -> fatal "A script has a root file."
      -- Everything that an image needs has to be inside the directory that Docker builds from.
      scripts = commonDirectory (map takeDirectory (rootFile : map (T.unpack . snd) (foreignContextFiles (metas fSpec))))
      buildDir = commonDirectory [scripts, outDir]
  -- What a database writes follows from the context that installs it, compiled as its image compiles it.
  -- The compiled context is compiled again with the options of the image, because the CRUD defaults decide what an interface can change.
  members <- mapM withWrites (membersOf fSpec)
  let frontends =
        zipWith
          (\i f -> f {fPort = 8080 + length members + i})
          [0 ..]
          [ FrontMember (serviceOf nm) nm m rs 0
            | (nm, db, rs) <- frontendsOf (metas fSpec),
              m <- take 1 [m' | m' <- members, mDefaultDb m' == db]
          ]
  let write file content = do
        liftIO $ createDirectoryIfMissing True (takeDirectory file)
        writeFileUtf8 file content
        logInfo $ "  " <> display (T.pack (makeRelative outDir file))
  logInfo $ "Generating the deployment of " <> display (T.intercalate ", " (concatMap mContexts members)) <> " in " <> display (T.pack outDir)
  when (buildDir /= scripts)
    . logWarn
    $ "Docker builds from "
    <> display (T.pack buildDir)
    <> ", the directory that contains both your scripts and the output. "
    <> "Choose an output directory inside "
    <> display (T.pack scripts)
    <> " to keep what Docker reads small."
  forM_ members $ \m ->
    write (outDir </> T.unpack (mId m) </> "Dockerfile")
      $ dockerfile m (toPosix (makeRelative buildDir scripts)) (toPosix (makeRelative scripts rootFile))
  forM_ frontends $ \f -> do
    write (outDir </> T.unpack (fId f) </> "Dockerfile")
      $ frontendDockerfile f (toPosix (makeRelative buildDir scripts)) (toPosix (makeRelative scripts rootFile)) (toPosix (makeRelative buildDir outDir))
    write (outDir </> T.unpack (fId f) </> "nginx.conf") (nginxConf f)
  write composeFile (compose members frontends (toPosix (relativeTo outDir buildDir)) (toPosix (makeRelative buildDir outDir)))
  write (outDir </> ".env.example") (envExample members frontends)
  write (outDir </> "db-init" </> "01-grants.sh") (grants members)
  write (outDir </> "install.sh") (installScript members)
  -- The generated README tells the reader to run ./install.sh, so the file has to be executable.
  liftIO $ do
    perms <- getPermissions (outDir </> "install.sh")
    setPermissions (outDir </> "install.sh") (setOwnerExecutable True perms)
  write (outDir </> "README.md") (readme members frontends (T.pack (takeFileName composeFile)))
  liftIO $ createDirectoryIfMissing True outDir
  BL.writeFile (outDir </> "system.json") (JSON.encodePretty (systemJson members frontends) <> "\n")
  logInfo "  system.json"
  where
    toPosix = T.map (\c -> if c == '\\' then '/' else c) . T.pack
    withWrites m = do
      result <- local (set compiledContextL (mOption m) . set defaultCrudL (False, True, False, False) . set allConceptTablesL True) createFspec
      case result of
        Checked f _ -> pure m {mWrites = writtenDatabases f}
        Errors err -> fatal ("The context " <> mName m <> " compiled for `ampersand deploy`, and does not compile now:\n" <> tshow err)

-- | The name of a service, made from a name in the script.
serviceOf :: Text -> Text
serviceOf = T.map toLower . T.filter isAlphaNum

-- | The variable of the environment that holds the port of a front-end.
frontendPortVar :: FrontMember -> Text
frontendPortVar f = T.toUpper (fId f) <> "_PORT"

-- | The image of a front-end: the frontend generator of the framework builds the interfaces of the front-end,
--   and a web server serves them and passes the requests to the API on to the back-end.
frontendDockerfile :: FrontMember -> Text -> Text -> Text -> Text
frontendDockerfile f scripts rootFile outDir =
  T.unlines
    $ [ "# The front-end " <> fName f <> ", which talks to the back-end of the database " <> mDefaultDb (fBackend f) <> ".",
        "# Generated by `ampersand deploy`. Build it with the compose file in the directory above,",
        "# which sets the directory that Docker builds from.",
        "ARG FRAMEWORK_IMAGE=ampersandtarski/prototype-framework:latest",
        "FROM ${FRAMEWORK_IMAGE} AS build",
        "",
        "# The scripts of the whole system: a context is compiled together with the contexts it reaches.",
        "COPY " <> (if scripts == "." then "." else scripts <> "/") <> " /usr/local/project/",
        "",
        "# The interfaces of this front-end: those for its roles, and those for every role.",
        "RUN ampersand proto --frontend-version Angular --no-backend /usr/local/project/" <> rootFile <> " \\"
      ]
    <> ["  --context " <> mOption (fBackend f) <> " \\" | not (T.null (mOption (fBackend f)))]
    <> [ "  --for-frontend " <> fName f <> " \\",
         "  --all-concept-tables \\",
         "  --proto-dir /var/www/frontend/src/app/generated \\",
         "  --crud-defaults cRud \\",
         "  --verbose",
         "WORKDIR /var/www/frontend",
         "RUN npx ng build",
         "",
         "# A web server that serves the front-end and passes the API on to the back-end.",
         "FROM nginx:1.27-alpine",
         "COPY --from=build /var/www/frontend/dist/prototype-frontend/ /usr/share/nginx/html/",
         "COPY " <> (if outDir == "." then "" else outDir <> "/") <> fId f <> "/nginx.conf /etc/nginx/conf.d/default.conf"
       ]

-- | The web server of a front-end. The browser reaches the front-end and its API under one origin,
--   so the session cookie and the relative path of the API work as they do with the back-end itself.
nginxConf :: FrontMember -> Text
nginxConf f =
  T.unlines
    [ "# The front-end " <> fName f <> ". Generated by `ampersand deploy`.",
      "server {",
      "  listen 80;",
      "  root /usr/share/nginx/html;",
      "  # The API belongs to the back-end " <> mId (fBackend f) <> ".",
      "  location /api/ {",
      "    proxy_pass http://" <> mId (fBackend f) <> ":80;",
      "    proxy_set_header Host $host;",
      "    proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;",
      "    proxy_set_header X-Forwarded-Proto $scheme;",
      "  }",
      "  # Every other path is a route of the single-page application.",
      "  location / {",
      "    try_files $uri $uri/ /index.html;",
      "  }",
      "}"
    ]

-- | The databases that the compiled context writes besides its own.
--   It writes the database of a relation that an ENFORCE statement fills, of the generic concept of a CLASSIFY statement,
--   and of every relation and concept that one of its interfaces can change.
--   The ENFORCE statements include those of the contexts it reaches, because its ExecEngine runs them (DC-16).
writtenDatabases :: FSpec -> [Text]
writtenDatabases fSpec = L.nub [db | lbl <- labels, Just (db, _) <- [databaseOfLabel ms lbl], Just db /= ownDatabase ms]
  where
    ms = metas fSpec
    foreignLabels = map fst (foreignContexts ms)
    labelOf :: Name -> [Text]
    labelOf nm = [l | h : _ <- [nameSpaceOf nm], let l = namePartToText h, l `elem` foreignLabels]
    -- A classification is restored by the application of the database of the context that states it (issue #1776),
    -- also when both of its concepts belong to one other database.
    labelOfFullName :: Text -> [Text]
    labelOfFullName nm = [l | (l, rest) <- [T.break (== '.') nm], not (T.null rest), l `elem` foreignLabels]
    labels =
      concatMap (labelOf . name . enfRel) (allEnforces fSpec)
        <> concatMap (labelOfFullName . snd) (fromMaybe [] (statedClassifications ms))
        <> concatMap (concatMap objectWrites . allObjects . ifcObj) (interfaceS fSpec)
    allObjects o = o : concatMap allObjects (fields o)
    objectWrites o =
      let c = objcrud o
       in (if crudC c || crudU c || crudD c then concatMap (labelOf . name) (Set.toList (bindedRelationsIn (objExpression o))) else [])
            <> (if crudC c || crudD c then labelOf (name (target (objExpression o))) else [])

-- | The databases of the system: the database of the compiled context first, then the databases it reaches.
--   Every database has one application, that of the context which includes the other contexts on it;
--   the compiler has seen to it that such a context exists, and that no two databases read each other.
membersOf :: FSpec -> [Member]
membersOf fSpec = zipWith withPort [0 ..] (viewer : map other otherDatabases)
  where
    ms = metas fSpec
    others = foreignContexts ms
    views = foreignLabelViews ms
    databases = contextDatabases ms
    ownDb = fromMaybe (fullName fSpec) (ownDatabase ms)
    databaseOf :: Text -> Text
    databaseOf lbl = case [db | (l, db, _) <- databases, l == lbl] of
      db : _ -> db
      [] -> fatal ("The context " <> lbl <> " lands on no database.")
    nameOf :: Text -> Text
    nameOf lbl = case [nm | (l, nm) <- others, l == lbl] of
      nm : _ -> nm
      [] -> fatal ("The context " <> lbl <> " is not part of the system.")
    -- The other databases, each with the label of the context that installs it: the context whose tables carry no prefix there.
    otherDatabases :: [(Text, Text)]
    otherDatabases = L.nub [(db, l) | (l, db, "") <- databases, l /= "", db /= ownDb]
    -- The contexts on a database besides the one that installs it.
    alsoOn :: Text -> Text -> [Text]
    alsoOn db root = [nameOf l | (l, db', _) <- databases, l /= "", l /= root, db' == db]
    viewer =
      Member
        { mId = serviceName ownDb,
          mName = fullName fSpec,
          mContexts = fullName fSpec : alsoOn ownDb "",
          mOption = "",
          mVar = variable ownDb,
          mDefaultDb = ownDb,
          mReaches = L.nub [(db, serviceName db) | (l, db, _) <- databases, l /= "", db /= ownDb],
          mWrites = [],
          mPort = 0
        }
    other (db, root) =
      Member
        { mId = serviceName db,
          mName = nameOf root,
          mContexts = nameOf root : alsoOn db root,
          mOption = root,
          mVar = variable db,
          mDefaultDb = db,
          mReaches = L.nub [(databaseOf here, serviceName (databaseOf here)) | (owner, here, _) <- views, owner == root, databaseOf here /= db],
          mWrites = [],
          mPort = 0
        }
    withPort :: Int -> Member -> Member
    withPort i m = m {mPort = 8080 + i}
    serviceName = serviceOf
    variable = (<> "_DBNAME") . T.map toUpper . T.filter isAlphaNum

-- | The order in which the applications are installed: a database after every database it reads.
installOrder :: [Member] -> [Member]
installOrder = go []
  where
    go done [] = reverse done
    go done todo = case L.partition (all ((`elem` map mId done) . snd) . mReaches) todo of
      ([], rest) -> reverse done <> rest
      (ready, rest) -> go (reverse ready <> done) rest

dockerfile :: Member -> Text -> Text -> Text
dockerfile m scripts rootFile =
  T.unlines
    $ [ "# The application of the database " <> mDefaultDb m <> ", with the context" <> pluralS (mContexts m) <> " " <> T.intercalate ", " (mContexts m) <> ".",
        "# Generated by `ampersand deploy`. Build it with the compose file in the directory above,",
        "# which sets the directory that Docker builds from.",
        "ARG FRAMEWORK_IMAGE=ampersandtarski/prototype-framework:latest",
        "FROM ${FRAMEWORK_IMAGE}",
        "",
        "# The scripts of the whole system: a context is compiled together with the contexts it reaches.",
        "COPY " <> (if scripts == "." then "." else scripts <> "/") <> " /usr/local/project/",
        "",
        "# The backend of this database. Every concept gets a table, because other databases may read it."
      ]
    <> proto ["--no-frontend"] "/var/www/backend"
    <> [ "",
         "# The frontend of this database."
       ]
    <> proto ["--frontend-version Angular", "--no-backend"] "/var/www/frontend/src/app/generated"
    <> [ "",
         "WORKDIR /var/www/frontend",
         "RUN npx ng build",
         "RUN cp -r /var/www/frontend/dist/prototype-frontend/* /var/www/html"
       ]
  where
    pluralS xs = if length xs == 1 then "" else "s"
    proto flags dir =
      [ "RUN ampersand proto " <> T.unwords flags <> " /usr/local/project/" <> rootFile <> " \\"
      ]
        <> ["  --context " <> mOption m <> " \\" | not (T.null (mOption m))]
        <> [ "  --all-concept-tables \\",
             "  --proto-dir " <> dir <> " \\",
             "  --crud-defaults cRud \\",
             "  --verbose"
           ]

compose :: [Member] -> [FrontMember] -> Text -> Text -> Text
compose members frontends buildDir outDir =
  T.unlines
    $ [ "# A system of contexts: " <> T.intercalate ", " (concatMap mContexts members) <> ".",
        "# Generated by `ampersand deploy`.",
        "#",
        "# Every database has an application of its own, on one database server.",
        "# The name of a database comes from the environment, with the name in the script as the default; see .env.example.",
        "#",
        "#   docker compose up -d --build",
        "#   ./install.sh",
        "volumes:",
        "  db-data:",
        "",
        "services:"
      ]
    <> concatMap service members
    <> concatMap frontendService frontends
    <> [ "  db:",
         "    image: mariadb:12.3",
         "    restart: unless-stopped",
         "    command: [\"--lower-case-table-names=1\", \"--sql-mode=ANSI,TRADITIONAL\"]",
         "    environment:",
         "      - MYSQL_ROOT_PASSWORD=${MYSQL_ROOT_PASSWORD:-ampersand}",
         "      - MYSQL_USER=ampersand",
         "      - MYSQL_PASSWORD=${MYSQL_AMPERSAND_PASSWORD:-ampersand}",
         "      # Upgrades the system tables of a database volume made by an older MariaDB at startup.",
         "      - MARIADB_AUTO_UPGRADE=1",
         "      # The names of the databases and the passwords of the applications, for db-init/01-grants.sh."
       ]
    <> concat [["      - " <> mVar m <> "=" <> dbName m, "      - " <> passwordVar m <> "=" <> password m] | m <- members]
    <> [ "    volumes:",
         "      - db-data:/var/lib/mysql",
         "      - ./db-init:/docker-entrypoint-initdb.d",
         "    healthcheck:",
         "      test: [\"CMD\", \"mariadb-admin\", \"ping\", \"-h\", \"127.0.0.1\", \"-uampersand\", \"-p${MYSQL_AMPERSAND_PASSWORD:-ampersand}\", \"--silent\"]",
         "      interval: 2s",
         "      timeout: 5s",
         "      retries: 45"
       ]
  where
    dbName m = "${" <> mVar m <> ":-" <> mDefaultDb m <> "}"
    frontendService f =
      [ "  " <> fId f <> ":",
        "    platform: linux/amd64",
        "    build:",
        "      context: " <> buildDir,
        "      dockerfile: " <> (if outDir == "." then "" else outDir <> "/") <> fId f <> "/Dockerfile",
        "      args:",
        "        - FRAMEWORK_IMAGE=${FRAMEWORK_IMAGE:-ampersandtarski/prototype-framework:latest}",
        "    restart: unless-stopped",
        "    depends_on:",
        "      " <> mId (fBackend f) <> ":",
        "        condition: service_started",
        "    ports:",
        "      - \"${" <> frontendPortVar f <> ":-" <> tshow (fPort f) <> "}:80\"",
        ""
      ]
    byId i = case filter ((== i) . mId) members of
      m : _ -> m
      [] -> fatal ("The context " <> i <> " is not part of the system.")
    service m =
      [ "  " <> mId m <> ":",
        "    platform: linux/amd64",
        "    build:",
        "      context: " <> buildDir,
        "      dockerfile: " <> (if outDir == "." then "" else outDir <> "/") <> mId m <> "/Dockerfile",
        "      args:",
        "        - FRAMEWORK_IMAGE=${FRAMEWORK_IMAGE:-ampersandtarski/prototype-framework:latest}",
        "    restart: unless-stopped",
        "    depends_on:",
        "      db:",
        "        condition: service_healthy"
      ]
        <> concat [["      " <> i <> ":", "        condition: service_started"] | (_, i) <- mReaches m]
        <> [ "    ports:",
             "      - \"${" <> T.dropEnd 7 (mVar m) <> "_PORT:-" <> tshow (mPort m) <> "}:80\"",
             "    environment:",
             "      - AMPERSAND_DEBUG_MODE=${AMPERSAND_DEBUG_MODE:-true}",
             "      - AMPERSAND_DBHOST=db",
             "      - AMPERSAND_DBUSER=" <> mId m,
             "      - AMPERSAND_DBPASS=" <> password m,
             "      - AMPERSAND_DBNAME=" <> dbName m,
             "      - AMPERSAND_SERVER_URL=http://localhost:${" <> T.dropEnd 7 (mVar m) <> "_PORT:-" <> tshow (mPort m) <> "}"
           ]
        <> [ "      - AMPERSAND_CONTEXT_DBNAMES=" <> T.intercalate ";" [lbl <> "=" <> dbName (byId i) | (lbl, i) <- mReaches m]
             | not (null (mReaches m))
           ]
        <> [""]

envExample :: [Member] -> [FrontMember] -> Text
envExample members frontends =
  T.unlines
    $ [ "# The names of the databases. The default is the name in the script:",
        "# the name of the context, or the name that the inclusion statement gives with NAMED.",
        "# A new name means a new, empty database: deploy the new version next to the old one and migrate."
      ]
    <> [mVar m <> "=" <> mDefaultDb m | m <- members]
    <> [ "",
         "# The ports on which the applications answer."
       ]
    <> [T.dropEnd 7 (mVar m) <> "_PORT=" <> tshow (mPort m) | m <- members]
    <> [frontendPortVar f <> "=" <> tshow (fPort f) | f <- frontends]
    <> [ "",
         "MYSQL_ROOT_PASSWORD=ampersand",
         "MYSQL_AMPERSAND_PASSWORD=ampersand",
         "# The passwords of the database users, one per application."
       ]
    <> [passwordVar m <> "=ampersand" | m <- members]
    <> [ "",
         "# The prototype framework. It has to know the setting AMPERSAND_CONTEXT_DBNAMES,",
         "# and its compiler has to know systems of contexts (the option --context).",
         "FRAMEWORK_IMAGE=ampersandtarski/prototype-framework:latest"
       ]

-- | The variable of the environment that holds the password of the database user of an application.
passwordVar :: Member -> Text
passwordVar m = T.dropEnd 7 (mVar m) <> "_DBPASS"

-- | The password of the database user of an application, as the compose file writes it.
password :: Member -> Text
password m = "${" <> passwordVar m <> ":-ampersand}"

-- | The rights of the database users, one user per application (issue #1719).
--   An application has every right on its own database, SELECT on every database it reads,
--   and SELECT, INSERT, UPDATE and DELETE on every database it writes.
--   It is a shell script, because the names of the databases come from the environment of the database server.
grants :: [Member] -> Text
grants members =
  T.unlines
    $ [ "#!/bin/bash",
        "# The rights of the database users, one user per application. Generated by `ampersand deploy`.",
        "# An application has every right on its own database, reads the databases of the contexts it reaches,",
        "# and writes a database of another context only where it enforces a rule on it, classifies into it,",
        "# or has an interface that can change its data.",
        "# The database server runs this script once, when it starts with an empty volume.",
        "set -euo pipefail",
        "mariadb -uroot -p\"${MARIADB_ROOT_PASSWORD:-${MYSQL_ROOT_PASSWORD}}\" <<SQL"
      ]
    <> concatMap user members
    <> ["SQL"]
  where
    db m = "\\`${" <> mVar m <> "}\\`"
    byDb d = case filter ((== d) . mDefaultDb) members of
      m : _ -> m
      [] -> fatal ("The database " <> d <> " is not part of the system.")
    user m =
      [ "CREATE USER IF NOT EXISTS '" <> mId m <> "'@'%' IDENTIFIED BY '${" <> passwordVar m <> "}';",
        "GRANT ALL PRIVILEGES ON " <> db m <> ".* TO '" <> mId m <> "'@'%';"
      ]
        <> [ "GRANT SELECT ON " <> db (byDb d) <> ".* TO '" <> mId m <> "'@'%';"
             | (d, _) <- mReaches m,
               d `notElem` mWrites m
           ]
        <> [ "GRANT SELECT, INSERT, UPDATE, DELETE ON " <> db (byDb d) <> ".* TO '" <> mId m <> "'@'%';"
             | d <- mWrites m
           ]

installScript :: [Member] -> Text
installScript members =
  T.unlines
    $ [ "#!/usr/bin/env bash",
        "# Install the applications of the system, one per database.",
        "# A database is installed after every database it reads, because it has views on their tables.",
        "# Installing an application replaces its database, and no other.",
        "set -euo pipefail",
        "cd \"$(dirname \"$0\")\"",
        "[ -f .env ] && set -a && . ./.env && set +a",
        "",
        "install() {",
        "  echo \"Installing $1 on port $2 ...\"",
        "  for _ in $(seq 1 60); do",
        "    curl -s -o /dev/null \"http://localhost:$2/\" && break",
        "    sleep 2",
        "  done",
        "  curl -sS -f \"http://localhost:$2/api/v1/admin/installer${INSTALLER_OPTIONS:-}\" >/dev/null",
        "}",
        ""
      ]
    <> ["install " <> mId m <> " \"${" <> T.dropEnd 7 (mVar m) <> "_PORT:-" <> tshow (mPort m) <> "}\"" | m <- installOrder members]

readme :: [Member] -> [FrontMember] -> Text -> Text
readme members frontends composeFile =
  T.unlines
    $ [ "# Deployment of a system of contexts",
        "",
        "This directory was generated by `ampersand deploy`.",
        "It runs " <> tshow (length members) <> " database" <> (if length members == 1 then "" else "s") <> ", each with an application of its own,",
        "next to one MariaDB server.",
        "",
        "| Database (default) | Contexts | Service | Port | Reads the databases of |",
        "| --- | --- | --- | --- | --- |"
      ]
    <> [ "| " <> T.intercalate " | " [mDefaultDb m, T.intercalate ", " (mContexts m), mId m, tshow (mPort m), T.intercalate ", " (map snd (mReaches m))] <> " |"
         | m <- members
       ]
    <> ( if null frontends
           then []
           else
             [ "",
               "Every front-end serves the interfaces of its roles and passes the requests to the API on to its back-end.",
               "",
               "| Front-end | Back-end | Roles | Service | Port |",
               "| --- | --- | --- | --- | --- |"
             ]
               <> [ "| " <> T.intercalate " | " [fName f, mId (fBackend f), if null (fRoleNames f) then "every role" else T.intercalate ", " (fRoleNames f), fId f, tshow (fPort f)] <> " |"
                    | f <- frontends
                  ]
       )
    <> [ "",
         "## Running it",
         "",
         "```bash",
         "docker compose -f " <> composeFile <> " up -d --build",
         "./install.sh",
         "```",
         "",
         "`install.sh` installs the applications in this order: " <> T.intercalate ", " (map mId (installOrder members)) <> ".",
         "A database is installed after every database it reads, because it contains views on their tables.",
         "",
         "The images build on the prototype framework that `FRAMEWORK_IMAGE` names.",
         "That framework has to know the setting `AMPERSAND_CONTEXT_DBNAMES`,",
         "and the compiler in it has to know systems of contexts.",
         "With an older framework, the installation of an application that reads another database fails on an unknown database.",
         "",
         "## The names of the databases",
         "",
         "The script names the databases: a context lands on a database with its own name,",
         "unless an inclusion statement gives it another name with `NAMED`, and contexts with the same name share one database.",
         "The compose file takes every name from the environment, with the name in the script as the default,",
         "and gives every application the name of its own database and the names of the databases it reads.",
         "Copy `.env.example` to `.env` to set them.",
         "A new name means a new database, so a new version runs next to the old one until its data has been migrated.",
         "",
         "## Files",
         "",
         "- `" <> composeFile <> "`: the services.",
         "- `<service>/Dockerfile`: the image of one application.",
         "- `db-init/01-grants.sh`: the rights of the database users, one per application.",
         "- `install.sh`: installs every application.",
         "- `system.json`: the same facts for a program to read."
       ]

systemJson :: [Member] -> [FrontMember] -> JSON.Value
systemJson members frontends =
  JSON.object
    [ "contexts"
        JSON..= [ JSON.object
                    [ "service" JSON..= mId m,
                      "context" JSON..= mName m,
                      "contexts" JSON..= mContexts m,
                      "label" JSON..= mOption m,
                      "databaseVariable" JSON..= mVar m,
                      "defaultDatabase" JSON..= mDefaultDb m,
                      "port" JSON..= mPort m,
                      -- `label` is the key under which AMPERSAND_CONTEXT_DBNAMES names the database; since v5.12.0 that is the name of the database in the script
                      "reaches" JSON..= [JSON.object ["label" JSON..= db, "database" JSON..= db, "service" JSON..= i] | (db, i) <- mReaches m],
                      "writes" JSON..= mWrites m,
                      "databaseUser" JSON..= mId m
                    ]
                  | m <- members
                ],
      "frontends"
        JSON..= [ JSON.object
                    [ "service" JSON..= fId f,
                      "frontend" JSON..= fName f,
                      "backend" JSON..= mId (fBackend f),
                      "roles" JSON..= fRoleNames f,
                      "port" JSON..= fPort f
                    ]
                  | f <- frontends
                ],
      "installOrder" JSON..= map mId (installOrder members)
    ]

-- | The deepest directory that contains all given directories.
commonDirectory :: [FilePath] -> FilePath
commonDirectory dirs = case map splitDirectories dirs of
  [] -> "."
  h : tl -> joinPath (foldl' common h tl)
  where
    common xs ys = map fst (takeWhile (uncurry (==)) (zip xs ys))

-- | The path of a directory, relative to another directory that need not contain it.
relativeTo :: FilePath -> FilePath -> FilePath
relativeTo start goal
  | null path = "."
  | otherwise = joinPath path
  where
    shared = length (splitDirectories (commonDirectory [start, goal]))
    path = replicate (length (splitDirectories start) - shared) ".." <> drop shared (splitDirectories goal)
