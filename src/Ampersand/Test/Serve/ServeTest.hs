-- | Tests of the HTTP/JSON service @ampersand serve@.
--
--   Every endpoint is asked through the service itself, with the same
--   environment that the command builds, but without a web server. So the
--   tests see the status and the JSON document that a caller gets.
--
--   Two properties get a test of their own, because a caller relies on them:
--
--   * equal requests yield equal answers, also when they arrive at the same
--     moment (they share a scratch directory, see 'Ampersand.Commands.Serve');
--   * the service writes its scratch files outside its working directory;
--   * a script cannot make the service read a file of the machine it runs on.
module Ampersand.Test.Serve.ServeTest
  ( serveTest,
  )
where

import Ampersand.Basics
import Ampersand.Commands.Serve (Reply, newService, safeName, spliceProbe)
import Ampersand.Input.ADL1.FilePos (keyBetween)
import Ampersand.Misc.HasClasses (DaemonOpts (..))
import Ampersand.Options.FSpecGenOptsParser (defFSpecGenOpts)
import Ampersand.Types.Config (HasRunner, extendWith)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.KeyMap as KM
import Network.HTTP.Types (Method, statusCode)
import qualified RIO.ByteString.Lazy as BL
import RIO.Directory (doesDirectoryExist, getTemporaryDirectory, removeFile)
import RIO.FilePath (takeDirectory, takeFileName, (</>))
import qualified RIO.List as L
import qualified RIO.NonEmpty as NE
import qualified RIO.Text as T
import qualified RIO.Text.Partial as TP

-- | A script that type-checks.
goodScript :: Text
goodScript =
  T.unlines
    [ "CONTEXT Library IN ENGLISH",
      "RELATION owner[Book*Person] [UNI]",
      "RELATION title[Book*Title] [UNI]",
      "POPULATION owner CONTAINS [ (\"b1\",\"ann\") ]",
      "ENDCONTEXT"
    ]

-- | A script with one type error, on line 3: the composition @owner;owner@.
-- | A script for the twin, with two relations called @owns@, so that a rename must tell them apart by their signature,
--   and a relation @holds@ with the signature of one of them, so that renaming to @holds@ would merge two relations.
realtyScript :: Text
realtyScript =
  T.unlines
    [ "CONTEXT Realty IN ENGLISH",
      "RELATION owns[Person*Realty]",
      "MEANING \"A person owns a realty.\"",
      "RELATION owns[Company*Realty]",
      "RELATION holds[Person*Realty]",
      "RELATION drives[Person*Car]",
      "RULE ownersDrive : owns;owns~ |- drives;drives~",
      "PURPOSE RELATION owns[Person*Realty] {+To know who owns what.+}",
      "POPULATION owns[Person*Realty] CONTAINS [ (\"ann\", \"house1\") ]",
      "ENDCONTEXT"
    ]

-- | The script of issue #1781, comment "RAP replaces the text of the edited element": an update keeps both comments.
commentScript :: Text
commentScript =
  T.unlines
    [ "CONTEXT Realty IN ENGLISH",
      "-- Commentaar van de gebruiker.",
      "RELATION owns[Person*Realty]",
      "  MEANING \"A person owns a realty.\"",
      "-- Nog een commentaar.",
      "RELATION rents[Person*Realty]",
      "ENDCONTEXT"
    ]

-- | A script with a rule over two relations: an update of the first breaks the rule, an update of the second repairs it.
breakScript :: Text
breakScript =
  T.unlines
    [ "CONTEXT Break IN ENGLISH",
      "RELATION owns[Person*Realty]",
      "RELATION drives[Person*Car]",
      "RULE ownersDrive : owns;owns~ |- drives;drives~",
      "ENDCONTEXT"
    ]

-- | A script with four relations, for the order that the Atlas gives the elements of a script (issue #1781).
orderScript :: Text
orderScript =
  T.unlines
    [ "CONTEXT Order IN ENGLISH",
      "RELATION a[X*Y]",
      "RELATION b[X*Y]",
      "RELATION c[X*Y]",
      "RELATION d[X*Y]",
      "ENDCONTEXT"
    ]

badScript :: Text
badScript =
  T.unlines
    [ "CONTEXT Library IN ENGLISH",
      "RELATION owner[Book*Person]",
      "RULE r : owner;owner |- owner",
      "ENDCONTEXT"
    ]

-- | A script that includes the file of that name, and is correct if the
--   compiler reads that file.
includingScript :: FilePath -> Text
includingScript included =
  T.unlines
    [ "CONTEXT Library IN ENGLISH",
      "INCLUDE " <> tshow included,
      "ENDCONTEXT"
    ]

-- | The name of a file that the tests put next to the scratch directories,
--   so outside the directory of any request.
outsideFile :: FilePath
outsideFile = "ampersand-serve-test-outside.adl"

-- | Run all tests of the service. Returns 'True' when everything passes.
serveTest :: (HasRunner env) => RIO env Bool
serveTest = do
  logInfo "Starting tests of the HTTP/JSON service (ampersand serve)."
  results <- extendWith daemonOpts $ do
    env <- ask
    service <- liftIO $ newService env
    liftIO $ (pureChecks <>) <$> endpointChecks service
  let failed = [failedCheck | (failedCheck, False) <- results]
  mapM_ (\failedCheck -> logError $ "  failed: " <> display failedCheck) failed
  if null failed
    then logInfo $ "✅ Passed: " <> display (length results) <> " checks of the HTTP/JSON service."
    else logError "❗❗❗ Failed: HTTP/JSON service."
  pure (null failed)
  where
    daemonOpts =
      DaemonOpts
        { xdaemonConfig = ".ampersand",
          x2fSpecGenOpts = defFSpecGenOpts ("script.adl" NE.:| []),
          xshowWarnings = True
        }

-- | The checks that need no service: the two pure functions a request passes through.
pureChecks :: [(Text, Bool)]
pureChecks =
  [ ( "spliceProbe puts the probe rule before the closing ENDCONTEXT",
      spliceProbe "CONTEXT C\nENDCONTEXT\n" "r"
        == "CONTEXT C\n\nRULE AmpersandDaemonProbe : (r) |- (r)\nENDCONTEXT\n"
    ),
    ( "spliceProbe uses the last ENDCONTEXT when the word occurs earlier",
      spliceProbe "CONTEXT C -- ENDCONTEXT\nENDCONTEXT" "r"
        == "CONTEXT C -- ENDCONTEXT\n\nRULE AmpersandDaemonProbe : (r) |- (r)\nENDCONTEXT"
    ),
    ( "spliceProbe appends the probe rule to a script without ENDCONTEXT",
      spliceProbe "CONTEXT C" "r" == "CONTEXT C\nRULE AmpersandDaemonProbe : (r) |- (r)\n"
    ),
    ("safeName keeps a plain file name", safeName (Just "Library.adl") == "Library.adl"),
    ("safeName drops directories", safeName (Just "a/b/Library.adl") == "Library.adl"),
    ("safeName drops a path that climbs out", safeName (Just "../../etc/passwd") == "passwd"),
    ("safeName drops Windows directories", safeName (Just "..\\Library.adl") == "Library.adl"),
    ("safeName refuses ..", safeName (Just "..") == "script.adl"),
    ("safeName refuses a name that ends in a slash", safeName (Just "a/") == "script.adl"),
    ("safeName refuses the empty name", safeName (Just "") == "script.adl"),
    ("safeName has a default", safeName Nothing == "script.adl")
  ]

endpointChecks :: (Method -> [Text] -> BL.ByteString -> IO Reply) -> IO [(Text, Bool)]
endpointChecks service = do
  health <- ask' "GET" ["health"] JSON.Null
  unknown <- ask' "GET" ["nope"] JSON.Null
  malformed <- post "check" ["nope" JSON..= True]
  checkGood <- post "check" ["script" JSON..= goodScript]
  checkBad <- post "check" ["script" JSON..= badScript]
  translateGood <- post "translate" ["script" JSON..= goodScript, "term" JSON..= ("owner;owner~" :: Text)]
  translateBad <- post "translate" ["script" JSON..= goodScript, "term" JSON..= ("owner;owner" :: Text)]
  fspecEmpty <- post "fspec" ["dump" JSON..= ("{}" :: Text)]
  importEmpty <- post "import" ["dump" JSON..= ("{}" :: Text)]
  population1 <- post "population" ["script" JSON..= goodScript]
  population2 <- post "population" ["script" JSON..= goodScript]
  populationBad <- post "population" ["script" JSON..= badScript]
  -- The round trip over FormalAmpersand through the service: what /population gives, /import turns back into a script.
  importBack <- post "import" ["dump" JSON..= decodeUtf8Lenient (BL.toStrict (snd population1))]
  checkBack <- case field "adl" importBack of
    Just (JSON.String adl) -> post "check" ["script" JSON..= adl]
    _ -> pure importBack
  simultaneous <- replicateConcurrently 8 (post "check" ["script" JSON..= goodScript])
  outside <- (</> outsideFile) <$> getTemporaryDirectory
  (includeAbsolute, includeClimbing, includePopulation) <-
    bracket_ (writeFileUtf8 outside goodScript) (removeFile outside)
      $ (,,)
      <$> post "check" ["script" JSON..= includingScript outside]
      <*> post "check" ["script" JSON..= includingScript (".." </> outsideFile)]
      <*> post "population" ["script" JSON..= includingScript outside]
  let scratchDirs = map takeDirectory (diagnosticFiles checkBad)
  scratchLeft <- or <$> mapM doesDirectoryExist scratchDirs
  -- The twin: open a script, then edit it through the atom of a relation, as the Atlas does.
  twinOpened <- ask' "POST" ["twin", "open"] (JSON.object ["script" JSON..= realtyScript])
  let key = textField "key" twinOpened
      owns = relationAtom twinOpened "owns" "Person"
      edit k es = ask' "POST" ["twin", "edit"] (JSON.object ["key" JSON..= k, "edits" JSON..= es])
      rename r n = JSON.object ["op" JSON..= ("renameRelation" :: Text), "relation" JSON..= r, "name" JSON..= (n :: Text)]
  twinSame <- edit key ([] :: [JSON.Value])
  twinRenamed <- edit key [rename owns "possesses"]
  twinClash <- edit key [rename owns "holds"]
  twinUnknown <- edit ("no such key" :: Text) ([] :: [JSON.Value])
  twinSameName <- edit key [rename owns "owns"]
  twinOpenedBad <- ask' "POST" ["twin", "open"] (JSON.object ["script" JSON..= badScript])
  -- A change of the script that breaks the rule, and the change back that repairs it.
  let replace k s = ask' "POST" ["twin", "replace"] (JSON.object ["key" JSON..= k, "script" JSON..= s])
      brokenScript = TP.replace "Person*Realty" "Firm*Realty" realtyScript
  twinBroken <- replace key brokenScript
  twinRepaired <- replace (textField "key" twinBroken) realtyScript
  -- Update commands: the text of one nonterminal replaces the text of one element, and the rest of the script stays (issue #1781).
  let update el nt txt = JSON.object ["element" JSON..= el, "nonterminal" JSON..= (nt :: Text), "text" JSON..= (txt :: Text)]
      insert nt txt = JSON.object ["nonterminal" JSON..= (nt :: Text), "text" JSON..= (txt :: Text)]
      open sc = ask' "POST" ["twin", "open"] (JSON.object ["script" JSON..= (sc :: Text)])
  commentOpened <- open commentScript
  let commentKey = textField "key" commentOpened
      ownsC = relationAtom commentOpened "owns" "Person"
      meaningOfOwns = listToMaybe [m | (r, m) <- links "FormalAmpersand.decMean[FormalAmpersand.Relation*FormalAmpersand.Meaning]" commentOpened, Just r == ownsC]
      purposeOfOwns = listToMaybe [pp | (pp, _) <- links "FormalAmpersand.origin[FormalAmpersand.Purpose*FormalAmpersand.Origin]" twinOpened]
  commentRenamed <- edit commentKey [rename ownsC "possesses"]
  commentUni <- edit commentKey [update ownsC "RelationDef" "RELATION owns[Person*Realty] [UNI]\n  MEANING \"A person owns a realty.\""]
  commentLonger <- edit commentKey [update ownsC "RelationDef" "RELATION owns[Person*Realty]\n  [UNI]\n  MEANING \"A person owns a realty.\""]
  commentMeaning <- edit commentKey [update meaningOfOwns "Meaning" "MEANING \"A person holds a realty.\""]
  commentInsert <- edit commentKey [insert "RelationDef" "RELATION leases[Person*Realty]"]
  commentTrailing <- edit commentKey [update ownsC "RelationDef" "RELATION owns[Person*Realty] -- mine"]
  purposeUpdated <- edit key [update purposeOfOwns "Purpose" "PURPOSE RELATION owns[Person*Realty] {+To know who holds what.+}"]
  -- The breaking update adds a line above drives, so the repair finds drives by an origin that moved.
  breakOpened <- open breakScript
  let breakOwns = relationAtom breakOpened "owns" "Person"
      breakDrives = relationAtom breakOpened "drives" "Person"
  breakBroken <- edit (textField "key" breakOpened) [update breakOwns "RelationDef" "RELATION owns[Firm*Realty]\n  MEANING \"A firm owns a realty.\""]
  breakRepaired <- edit (textField "key" breakBroken) [update breakDrives "RelationDef" "RELATION drives[Firm*Car]"]
  -- The same break typed in the text of the script, through /twin/replace: the Atlas repairs it by an atom all the same (issue #1781).
  -- Then a new line that repeats the start of drives goes in before it: drives is lost, and owns stays editable.
  let typedBreak = TP.replace "owns[Person" "owns[Firm" breakScript
      typedInsert = TP.replace "RELATION drives[Person*Car]" "RELATION drives[Person*Bike]\nRELATION drives[Person*Car]" typedBreak
  replaceBroken <- replace (textField "key" breakOpened) typedBreak
  replaceRepaired <- edit (textField "key" replaceBroken) [update breakDrives "RelationDef" "RELATION drives[Firm*Car]"]
  replaceInserted <- replace (textField "key" replaceBroken) typedInsert
  replaceLost <- edit (textField "key" replaceInserted) [update breakDrives "RelationDef" "RELATION drives[Firm*Car]"]
  replaceOwns <- edit (textField "key" replaceInserted) [update breakOwns "RelationDef" "RELATION owns[Person*Realty]"]
  -- The Atlas puts relation d between a and b by giving its origin a sort key between theirs, and the way back keeps that place.
  -- The script that comes back has d in its text there, and a second round trip keeps the order (issue #1781).
  orderPopulation <- post "population" ["script" JSON..= orderScript]
  orderImported <- post "import" ["dump" JSON..= maybe "" (decodeUtf8Lenient . BL.toStrict . JSON.encode) (placedBetween "d" "a" "b" orderPopulation)]
  orderAgain <- post "population" ["script" JSON..= fromMaybe "" (textField "adl" orderImported)]
  orderReimported <- post "import" ["dump" JSON..= decodeUtf8Lenient (BL.toStrict (snd orderAgain))]
  let adlOf a = fromMaybe "" (textField "adl" a)
      renamedAdl = adlOf twinRenamed
      has t = t `T.isInfixOf` renamedAdl
      sameAdl = adlOf twinSame
      diagnostics a = case field "diagnostics" a of
        Just (JSON.Array ds) -> toList ds
        _ -> []
      noPairs a = field "added" a == Just (JSON.Array mempty) && field "removed" a == Just (JSON.Array mempty)
      atomIs atom d = case d of
        JSON.Object o -> KM.lookup "atom" o == Just (JSON.String atom)
        _ -> False
      -- A script that never typechecked has no atoms yet, so a diagnostic names its element.
      withElement d = case d of
        JSON.Object o -> KM.lookup "element" o == Just (JSON.String "r")
        _ -> False
  pure
    [ ("GET /health answers 200 with status ok", fst health == 200 && field "status" health == Just (JSON.String "ok")),
      ("an unknown path answers 404", fst unknown == 404),
      ("a body without the expected key answers 400", fst malformed == 400),
      ("/check accepts a correct script", fst checkGood == 200 && isOk checkGood),
      ("/check rejects a script with a type error", fst checkBad == 200 && isNotOk checkBad),
      ("/check reports the error on the line where it is", diagnosticLines checkBad == [JSON.Number 3]),
      ("/translate accepts a well-typed term", isOk translateGood),
      ("/translate echoes the term", field "term" translateGood == Just (JSON.String "owner;owner~")),
      ("/translate rejects an ill-typed term", isNotOk translateBad),
      ("/fspec rejects a dump that is no meta-population", isNotOk fspecEmpty),
      ("/import rejects a dump that is no meta-population", isNotOk importEmpty),
      ("/population yields the atoms of the population", isJust (field "atoms" population1)),
      ("/population yields the same answer for the same script", snd population1 == snd population2),
      ("/population rejects a script with a type error", isNotOk populationBad),
      ("/import restores a script from what /population gives", isOk importBack),
      ( "the script that /import restores has the relations of the original",
        case field "adl" importBack of
          Just (JSON.String adl) -> all (`T.isInfixOf` adl) ["owner[Book*Person]", "title[Book*Title]"]
          _ -> False
      ),
      ("the script that /import restores compiles", isOk checkBack),
      ("equal requests at the same moment all get the answer", all isOk simultaneous),
      ( "a script is written in a scratch directory of its own",
        not (null scratchDirs) && all (L.isPrefixOf "ampersand-serve-" . takeFileName) scratchDirs
      ),
      ("the scratch directory is gone after the request", not scratchLeft),
      ("/check refuses an INCLUDE of a file elsewhere on the machine", isNotOk includeAbsolute),
      ("/check refuses an INCLUDE that climbs out of the scratch directory", isNotOk includeClimbing),
      ("/population refuses an INCLUDE of a file elsewhere on the machine", isNotOk includePopulation),
      ("/twin/open makes a twin of a correct script", isOk twinOpened && isJust key && isJust owns),
      ( "/twin/edit without edits gives the same twin and no changed pairs",
        isOk twinSame && textField "key" twinSame == key && field "added" twinSame == Just (JSON.Array mempty)
      ),
      ("/twin/open gives the script of the twin, which an empty edit leaves as it is", textField "adl" twinOpened == Just sameAdl),
      ( "the script of a twin is the script as written: no signatures added, no REST, the purpose unchanged",
        ": owns;owns~ |- drives;drives~"
          `T.isInfixOf` sameAdl
          && not ("REST" `T.isInfixOf` sameAdl)
          && "To know who owns what."
          `T.isInfixOf` sameAdl
          && not ("> To know" `T.isInfixOf` sameAdl)
      ),
      ( "renaming a relation renames its declaration, its rule, its purpose and its population",
        isOk twinRenamed
          && has "RELATION possesses[Person*Realty]"
          && has "possesses;possesses~"
          && has "PURPOSE RELATION possesses[Person*Realty]"
          && has "POPULATION possesses[Person*Realty]"
          && not (has "owns[Person*Realty]")
      ),
      ("renaming a relation leaves a relation with the same name and another signature alone", has "RELATION owns[Company*Realty]"),
      ( "after a rename the statements of the script come in the order in which the user wrote them",
        statementKinds renamedAdl == statementKinds realtyScript
      ),
      ( "/import puts an element that the Atlas placed between two others there",
        isOk orderImported && relationOrder (fromMaybe "" (textField "adl" orderImported)) == ["a", "d", "b", "c"]
      ),
      ( "the Atlas sorts the relations by the sort keys of their origins in the order of the script",
        relationsBySortKey orderAgain == ["a", "d", "b", "c"]
      ),
      ( "the order stays when the element that the Atlas placed stands in the text of the script",
        isOk orderReimported && relationOrder (fromMaybe "" (textField "adl" orderReimported)) == ["a", "d", "b", "c"]
      ),
      ("renaming a relation keeps its MEANING", has "A person owns a realty."),
      ( "renaming a relation tells which atoms replace the atom of the relation and of its purpose",
        let newRelations =
              [ (o, n)
                | Just o <- [owns],
                  (n, nm) <- linksIn "added" "FormalAmpersand.name[FormalAmpersand.Relation*FormalAmpersand.RelationName]" twinRenamed,
                  nm == "possesses"
              ]
         in not (null newRelations)
              && all (`elem` renamedPairs twinRenamed) newRelations
              && length (renamedPairs twinRenamed)
              == 2
              && any (("Purpose" `T.isPrefixOf`) . fst) (renamedPairs twinRenamed)
      ),
      ("an edit that changes nothing replaces no atom", field "renamed" twinSame == Just (JSON.Array mempty)),
      ("renaming a relation to the name of another relation with its signature is refused", isNotOk twinClash),
      ("/twin/edit on an unknown key answers 404", fst twinUnknown == 404),
      ("renaming a relation to its own name changes nothing", isOk twinSameName && textField "key" twinSameName == key),
      ( "/twin/open makes a twin of a script that does not typecheck, with its diagnostics",
        isOk twinOpenedBad
          && isJust (textField "key" twinOpenedBad)
          && field "typed" twinOpenedBad
          == Just (JSON.Bool False)
          && not (null (diagnostics twinOpenedBad))
          && all withElement (diagnostics twinOpenedBad)
      ),
      ( "/twin/replace keeps a script that breaks a rule, with diagnostics at the rule and no changed pairs",
        isOk twinBroken
          && field "typed" twinBroken
          == Just (JSON.Bool False)
          && noPairs twinBroken
          && not (null (diagnostics twinBroken))
          && all (atomIs "ownersDrive") (diagnostics twinBroken)
      ),
      ( "/twin/replace that repairs the rule gives the whole population and the script as before",
        isOk twinRepaired
          && field "typed" twinRepaired
          == Just (JSON.Bool True)
          && field "full" twinRepaired
          == Just (JSON.Bool True)
          && isJust (field "population" twinRepaired)
          && null (diagnostics twinRepaired)
          && textField "adl" twinRepaired
          == Just sameAdl
      ),
      ("/twin/open answers the script as the user wrote it", textField "script" commentOpened == Just commentScript),
      ( "a rename through /twin/edit changes only the name of owns in the script, and both comments stay",
        textField "script" commentRenamed == Just (TP.replace "RELATION owns[" "RELATION possesses[" commentScript)
      ),
      ( "an update of the properties of owns changes only its declaration in the script, and both comments stay",
        textField "script" commentUni
          == Just (TP.replace "RELATION owns[Person*Realty]\n" "RELATION owns[Person*Realty] [UNI]\n" commentScript)
          && field "typed" commentUni
          == Just (JSON.Bool True)
      ),
      ( "an update that adds a line moves the origin of rents, and rents keeps its atom",
        let rents = relationAtom commentOpened "rents" "Person"
            originsIn k = [o | (r, o) <- linksIn k "FormalAmpersand.origin[FormalAmpersand.Relation*FormalAmpersand.Origin]" commentLonger, Just r == rents]
         in any (":6:1" `T.isSuffixOf`) (originsIn "removed")
              && any (":7:1" `T.isSuffixOf`) (originsIn "added")
              && null (renamedPairs commentLonger)
      ),
      ( "an update of a meaning replaces only the text of that MEANING",
        textField "script" commentMeaning == Just (TP.replace "A person owns a realty." "A person holds a realty." commentScript)
      ),
      ( "a new relation goes on a line of its own just before ENDCONTEXT",
        textField "script" commentInsert == Just (TP.replace "ENDCONTEXT" "RELATION leases[Person*Realty]\nENDCONTEXT" commentScript)
      ),
      ("an update whose text ends in a comment is refused", isNotOk commentTrailing),
      ( "an update of a purpose replaces only the text of that PURPOSE",
        textField "script" purposeUpdated == Just (TP.replace "To know who owns what." "To know who holds what." realtyScript)
      ),
      ( "an update that breaks a rule keeps the script, with a diagnostic at the rule",
        isOk breakBroken
          && field "typed" breakBroken
          == Just (JSON.Bool False)
          && all (atomIs "ownersDrive") (diagnostics breakBroken)
          && not (null (diagnostics breakBroken))
      ),
      ( "the next update repairs the rule, found by the origin that the breaking update moved",
        isOk breakRepaired
          && field "typed" breakRepaired
          == Just (JSON.Bool True)
          && field "full" breakRepaired
          == Just (JSON.Bool True)
          && textField "script" breakRepaired
          == Just (TP.replace "RELATION drives[Person*Car]" "RELATION drives[Firm*Car]" (TP.replace "RELATION owns[Person*Realty]" "RELATION owns[Firm*Realty]\n  MEANING \"A firm owns a realty.\"" breakScript))
      ),
      ( "after /twin/replace with a script that does not typecheck, an update by atom repairs it",
        field "typed" replaceBroken
          == Just (JSON.Bool False)
          && isOk replaceRepaired
          && field "typed" replaceRepaired
          == Just (JSON.Bool True)
          && textField "script" replaceRepaired
          == Just (TP.replace "drives[Person" "drives[Firm" typedBreak)
      ),
      ( "an element whose start lies in text that /twin/replace changed is refused, not confused with the new element there",
        field "typed" replaceInserted == Just (JSON.Bool False) && isNotOk replaceLost
      ),
      ( "an element before the changed text stays editable after /twin/replace",
        isOk replaceOwns && textField "script" replaceOwns == Just (TP.replace "owns[Firm" "owns[Person" typedInsert)
      )
    ]
  where
    post endpoint = ask' "POST" [endpoint] . JSON.object
    ask' method path body = first statusCode <$> service method path (JSON.encode body)

-- | A response as the tests look at it: the status code and the body.
type Answer = (Int, BL.ByteString)

field :: JSON.Key -> Answer -> Maybe JSON.Value
field key (_, body) = case JSON.decode body of
  Just (JSON.Object o) -> KM.lookup key o
  _ -> Nothing

textField :: JSON.Key -> Answer -> Maybe Text
textField key answer = case field key answer of
  Just (JSON.String t) -> Just t
  _ -> Nothing

-- | The atoms that an answer of the twin says another atom replaces, as pairs of the old and the new atom.
renamedPairs :: Answer -> [(Text, Text)]
renamedPairs answer = case field "renamed" answer of
  Just (JSON.Array rs) ->
    [ (o, n)
      | JSON.Object r <- toList rs,
        Just (JSON.String o) <- [KM.lookup "from" r],
        Just (JSON.String n) <- [KM.lookup "to" r]
    ]
  _ -> []

-- | The keywords of the statements of a script in their order, for the statements that stand on a line of their own.
statementKinds :: Text -> [Text]
statementKinds script =
  [ w
    | line <- T.lines script,
      not (" " `T.isPrefixOf` line),
      Just w <- [listToMaybe (T.words line)],
      w `elem` ["CONTEXT", "RELATION", "RULE", "PURPOSE", "POPULATION", "ENDCONTEXT"]
  ]

-- | The names of the relations that a script declares, in the order of the script.
relationOrder :: Text -> [Text]
relationOrder script = [T.takeWhile (/= '[') rest | line <- T.lines script, Just rest <- [T.stripPrefix "RELATION " line]]

-- | The names of the relations in the answer of @\/population@, sorted as the Atlas sorts them: by the sort keys of their origins.
relationsBySortKey :: Answer -> [Text]
relationsBySortKey answer =
  map snd
    . L.sortOn fst
    $ [ (key, nm)
        | (r, nm) <- dumpLinks "FormalAmpersand.name[FormalAmpersand.Relation*FormalAmpersand.RelationName]",
          (r', o) <- dumpLinks "FormalAmpersand.origin[FormalAmpersand.Relation*FormalAmpersand.Origin]",
          r' == r,
          (o', key) <- dumpLinks "FormalAmpersand.sortKey[FormalAmpersand.Origin*FormalAmpersand.SortKey]",
          o' == o
      ]
  where
    dumpLinks rel = linksIn "links" rel answer

-- | The answer of @\/population@ with the origin of one relation changed into a place of an Atlas
--   between the places of two other relations, as the Atlas does when a user drags a relation there.
placedBetween :: Text -> Text -> Text -> Answer -> Maybe JSON.Value
placedBetween moved before after answer = do
  JSON.Object top <- JSON.decode (snd answer)
  JSON.Array rels <- KM.lookup "links" top
  let pairsOf rel =
        [ (src, tgt)
          | JSON.Object r <- toList rels,
            KM.lookup "relation" r == Just (JSON.String rel),
            Just (JSON.Array ls) <- [KM.lookup "links" r],
            JSON.Object l <- toList ls,
            Just (JSON.String src) <- [KM.lookup "src" l],
            Just (JSON.String tgt) <- [KM.lookup "tgt" l]
        ]
      originRel = "FormalAmpersand.origin[FormalAmpersand.Relation*FormalAmpersand.Origin]"
      atomOf n = listToMaybe [a | (a, m) <- pairsOf "FormalAmpersand.name[FormalAmpersand.Relation*FormalAmpersand.RelationName]", m == n]
      keyOf n = do
        a <- atomOf n
        o <- lookup a (pairsOf originRel)
        lookup o (pairsOf "FormalAmpersand.sortKey[FormalAmpersand.Origin*FormalAmpersand.SortKey]")
  atom <- atomOf moved
  lo <- keyOf before
  hi <- keyOf after
  let place = JSON.String ("Atlas@" <> keyBetween (Just lo) (Just hi))
      retarget r = case r of
        JSON.Object o | KM.lookup "relation" o == Just (JSON.String originRel) -> JSON.Object (maybe o (\ls -> KM.insert "links" (relink ls) o) (KM.lookup "links" o))
        other -> other
      relink v = case v of
        JSON.Array ls -> JSON.Array (setPlace <$> ls)
        other -> other
      setPlace v = case v of
        JSON.Object l | KM.lookup "src" l == Just (JSON.String atom) -> JSON.Object (KM.insert "tgt" place l)
        other -> other
  pure (JSON.Object (KM.insert "links" (JSON.Array (retarget <$> rels)) top))

-- | The pairs of a relation of FormalAmpersand in the population of a twin, named as @\/population@ names it.
links :: Text -> Answer -> [(Text, Text)]
links = linksIn "population"

-- | The pairs of a relation of FormalAmpersand in one field of an answer, such as @population@ or @added@.
linksIn :: JSON.Key -> Text -> Answer -> [(Text, Text)]
linksIn key rel answer =
  [ (s, t)
    | Just (JSON.Array rs) <- [field key answer],
      JSON.Object r <- toList rs,
      KM.lookup "relation" r == Just (JSON.String rel),
      Just (JSON.Array ls) <- [KM.lookup "links" r],
      JSON.Object l <- toList ls,
      Just (JSON.String s) <- [KM.lookup "src" l],
      Just (JSON.String t) <- [KM.lookup "tgt" l]
  ]

-- | The atom of the relation with a name and a source concept, as the Atlas would find it.
relationAtom :: Answer -> Text -> Text -> Maybe Text
relationAtom answer nm src =
  listToMaybe
    [ r
      | (r, n) <- links "FormalAmpersand.name[FormalAmpersand.Relation*FormalAmpersand.RelationName]" answer,
        n == nm,
        (r', c) <- links "FormalAmpersand.source[FormalAmpersand.Relation*FormalAmpersand.Concept]" answer,
        r' == r,
        (c', cn) <- links "FormalAmpersand.name[FormalAmpersand.Concept*FormalAmpersand.ConceptName]" answer,
        c' == c,
        cn == src
    ]

isOk, isNotOk :: Answer -> Bool
isOk answer = field "ok" answer == Just (JSON.Bool True)
isNotOk answer = field "ok" answer == Just (JSON.Bool False)

-- | One field of every structured diagnostic in the answer.
diagnosticFields :: JSON.Key -> Answer -> [JSON.Value]
diagnosticFields key answer = case field "diagnostics" answer of
  Just (JSON.Array ds) -> [v | JSON.Object d <- toList ds, Just v <- [KM.lookup key d]]
  _ -> []

diagnosticLines :: Answer -> [JSON.Value]
diagnosticLines = diagnosticFields "line"

diagnosticFiles :: Answer -> [FilePath]
diagnosticFiles answer = [T.unpack f | JSON.String f <- diagnosticFields "file" answer]
