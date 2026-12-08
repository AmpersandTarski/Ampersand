{-# LANGUAGE OverloadedStrings #-}

-- | The export of a compiled script as script text.
--
--   A script without inclusions is exported as one context.
--   A system of contexts is compiled into one joined context, in which a thing of an included context
--   carries the label of that context as a prefix (see 'Ampersand.Input.Qualify.flattenSystem').
--   Such a prefix may stand in a reference, but not in a declaration (DC-27),
--   so the joined context, printed as it is, is a script that the compiler refuses.
--   The export therefore writes every context of the system as a context of its own:
--   it declares its own things without a prefix, it refers to another context with the prefix
--   that it has for that context itself, and the inclusion statements say which context includes which.
--   The compiler reads that export as the system that was compiled.
module Ampersand.Output.ExportSystem
  ( exportScripts,
  )
where

import Ampersand.Basics
import Ampersand.Core.ParseTree
import Ampersand.Core.ShowPStruct (showP)
import Ampersand.Input.Qualify (classifyKey, enforceKey, populationKey, purposeKey, roleRuleKey, traverseNamesWith)
import RIO.Char (isDigit)
import RIO.FilePath (dropExtension, takeExtension, takeFileName, (<.>))
import qualified RIO.List as L
import qualified RIO.NonEmpty as NE
import qualified RIO.Text as T

-- | The scripts that export a compiled context: a file name and its text.
--   The first script is the compiled context and has the given file name.
--   The other scripts stand beside it. There are only others if two contexts of the system have the same name,
--   because one file cannot hold two contexts with the same name.
--
--   A statement goes to the context whose label is the prefix of the name it declares or is about,
--   so the export places it the same way every time, also when it reads its own export.
--   A role rule is the exception: a context that relaxes an invariant of a context it includes
--   assigns the rule to a role itself, and the metadata of the relaxed invariants say which context that is.
exportScripts ::
  -- | the name of the file to write
  FilePath ->
  P_Context ->
  [(FilePath, Text)]
exportScripts outFile pCtx
  | null labels = [(outFile, showP pCtx)]
  | oneFile = [(outFile, T.intercalate "\n\n" (filter (not . T.null) (map header owners) <> frontends owners <> map (showP . block) owners))]
  | otherwise =
      [ (fileOf o, T.intercalate "\n\n" (filter (not . T.null) [header o] <> frontends [o] <> [showP (block o)]))
        | o <- owners
      ]
  where
    metas = ctx_metas pCtx
    -- The label and the name of every context besides the compiled one.
    labels :: [(Text, Text)]
    labels = foreignContexts metas
    labelTexts = map fst labels
    -- The compiled context has the empty label.
    owners = "" : labelTexts
    contextName o
      | o == "" = fullName (ctx_nm pCtx)
      | otherwise = fromMaybe o (L.lookup o labels)
    oneFile = length (L.nub (map contextName owners)) == length owners
    fileOf o
      | o == "" = outFile
      | otherwise = dropExtension outFile <> "." <> T.unpack o <.> ext
    ext = case takeExtension outFile of
      "" -> "adl"
      e -> drop 1 e
    views = foreignLabelViews metas
    databases = contextDatabases metas
    databaseOf o = listToMaybe [db | (l, db, _) <- databases, l == o]
    -- NAMED is written only for a database that does not have the name that the compiler gives it by default:
    -- the name of its context, or, for two contexts with the same name, that name with a number.
    -- The export mentions the inclusions in the order of the system, so the numbers come out the same.
    named o = case databaseOf o of
      Just db | not (isDefault (contextName o) db) -> " NAMED " <> db
      _ -> ""
    isDefault n db = db == n || maybe False (\rest -> not (T.null rest) && T.all isDigit rest) (T.stripPrefix (n <> "_") db)

    -- The inclusion statement of a context, which names the contexts it includes.
    header :: Text -> Text
    header o = case [(t, a) | (i, t, a) <- includedContexts metas, i == o] of
      [] -> ""
      items ->
        "CONTEXT "
          <> contextName o
          <> named o
          <> " INCLUDES "
          <> T.intercalate ", " (map item items)
      where
        item (t, a) =
          contextName t
            <> (if oneFile then "" else " FROM " <> tshow (takeFileName (fileOf t)))
            <> (if a == "" then "" else " AS " <> a)
            <> named t

    -- A front-end stands with the context whose back-end it talks to: the first context on its database.
    frontends :: [Text] -> [Text]
    frontends os =
      [ "FRONTEND " <> nm <> " ON " <> contextName o <> (if null roles then "" else " FOR " <> T.intercalate ", " roles)
        | m <- metas,
          text1ToText (mtName m) == "multicontext.frontend",
          -- One statement each, because a statement without FOR offers every interface,
          -- which 'frontendsOf' does not tell once it has joined the statements about one front-end.
          nm : db : roles <- [T.words (mtVal m)],
          o <- take 1 [o' | o' <- owners, databaseOf o' == Just db],
          o `elem` os
      ]

    -- The context that a name belongs to: the one whose label is its prefix.
    ownerOfName :: Name -> Text
    ownerOfName nm
      | isReservedName nm = ""
      | otherwise = case nameSpaceOf nm of
          h : _ | namePartToText h `elem` labelTexts -> namePartToText h
          _ -> ""

    -- The prefix that the context o writes for the context with label l, if o includes it.
    -- The compiled context calls a context it includes by its label.
    prefixFor :: Text -> Text -> Maybe Text
    prefixFor o l
      | l `notElem` [t | (i, t, _) <- includedContexts metas, i == o] = Nothing
      | o == "" = Just l
      | otherwise = listToMaybe [th | (ow, here, th) <- views, ow == o, here == l]
    -- A context can name the things of the contexts it includes, and not those of a context
    -- that it reaches in more steps. The joined context writes the signature of every reference,
    -- so a reference whose signature has a concept that o cannot name is written without it.
    -- Every context can name the names of Ampersand itself.
    nameable :: Text -> Name -> Bool
    nameable o nm
      | isReservedName nm = True
      | otherwise = case ownerOfName nm of
          l | l == o -> True
          l -> isJust (prefixFor o l)
    withoutForeignSignature o r@(PNamedRel orig nm (Just (P_Sign s t)))
      | not (all (nameable o) [c | PCpt c <- [s, t]]) = PNamedRel orig nm Nothing
      | otherwise = r
    withoutForeignSignature _ r = r
    -- The name that the context o has for a name of the joined context.
    rename :: Text -> Name -> Name
    rename o nm
      | o == "" || isReservedName nm = nm
      | otherwise = case nameSpaceOf nm of
          h : rest
            | namePartToText h == o -> withNameSpace rest (plain nm)
            | Just there <- prefixFor o (namePartToText h),
              Right np <- try2Namepart there ->
                withNameSpace (np : rest) (plain nm)
          _ -> nm
    plain nm = mkName (nameType nm) (localName nm NE.:| [])

    -- The script of the context o.
    block :: Text -> P_Context
    block o =
      runIdentity
        . traverseNamesWith (withoutForeignSignature o) (const (Identity . rename o))
        $ PCtx
          { ctx_nm = if o == "" then ctx_nm pCtx else contextNameOf (contextName o),
            ctx_lbl = if o == "" then ctx_lbl pCtx else Nothing,
            ctx_pos = [],
            ctx_lang = ctx_lang pCtx,
            ctx_markup = ctx_markup pCtx,
            ctx_pats = mine (ownerOfName . pt_nm) (ctx_pats pCtx),
            ctx_rs = mine (ownerOfName . rr_nm) (ctx_rs pCtx),
            ctx_ds = mine (ownerOfName . dec_nm) (ctx_ds pCtx),
            ctx_cs = mine (ownerOfName . cdname) (ctx_cs pCtx),
            ctx_ks = mine (ownerOfName . ix_name) (ctx_ks pCtx),
            ctx_rrules = concatMap roleRules (ctx_rrules pCtx),
            ctx_risas = if o == "" then ctx_risas pCtx else [],
            ctx_reprs = concatMap representations (ctx_reprs pCtx),
            ctx_vs = mine (ownerOfName . vd_nm) (ctx_vs pCtx),
            ctx_gs = mineIn (\g -> everyWriter (classifyKey g) (ownerOfConcept (specific g)) none {ctx_gs = [g]}) (ctx_gs pCtx),
            ctx_ifcs = mine (ownerOfName . ifc_Name) (ctx_ifcs pCtx),
            ctx_ps = mineIn (\p -> everyWriter (purposeKey p) (ownerOfObject (pexObj p)) none {ctx_ps = [p]}) (ctx_ps pCtx),
            ctx_pops = mine (\p -> placed (statedBy (populationKey p) (ownerOfPopulation p)) none {ctx_pops = [p]}) (ctx_pops pCtx),
            ctx_metas = if o == "" then filter (not . isSystemMeta) metas else [],
            ctx_enfs = mine (\e -> placed (statedBy (enforceKey e) (ownerOfTermPrim (penfRel e))) none {ctx_enfs = [e]}) (ctx_enfs pCtx)
          }
      where
        mine :: (a -> Text) -> [a] -> [a]
        mine ownerOf = filter ((== o) . ownerOf)
        mineIn :: (a -> [Text]) -> [a] -> [a]
        mineIn ownersOf = filter ((o `elem`) . ownersOf)
        roleRules rr = case NE.nonEmpty (NE.filter ((o `elem`) . ownersOfRoleRule rr) (mRules rr)) of
          Just rules -> [rr {mRules = rules}]
          Nothing -> []
        -- Only the context that declares a concept states how it is represented.
        representations r = case NE.nonEmpty (NE.filter ((== o) . ownerOfConcept) (reprcpts r)) of
          Just cpts -> [r {reprcpts = cpts}]
          Nothing -> []
    contextNameOf t = case try2Name ContextName t of
      Right (nm, _) -> nm
      Left msg -> fatal ("The name of a context cannot be written: " <> msg)
    -- A statement that declares nothing, such as a population or a classification, goes to the context that wrote it,
    -- which the compiler records ('statedStatements'). If several contexts wrote a statement about the same thing,
    -- the joined context has merged them, and the statement goes to the context of the thing it is about.
    -- In both cases the context has to be able to name everything that the statement mentions;
    -- otherwise the statement goes to the first context that can, such as @CLASSIFY old.A ISA new.A@ to a migration context.
    statedBy :: Text -> Text -> Text
    statedBy key byName = case L.nub [l | (l, k) <- statedStatements metas, k == key] of
      [l] -> l
      _ -> byName
    -- A statement whose key tells it completely, such as a classification, a role rule or a purpose with its text,
    -- goes to every context that wrote it: two contexts that state the same thing each have it.
    everyWriter :: Text -> Text -> P_Context -> [Text]
    everyWriter key byName c =
      case [l | l <- L.nub [l' | (l', k) <- statedStatements metas, k == key], all (nameable l) (namesIn l c)] of
        [] -> [placed byName c]
        ls -> ls
    placed :: Text -> P_Context -> Text
    placed preferred c = fromMaybe preferred (listToMaybe [o | o <- preferred : owners, all (nameable o) (namesIn o c)])
    namesIn o = getConst . traverseNamesWith (withoutForeignSignature o) (\_ nm -> Const [nm])
    none =
      pCtx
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
    -- A relaxed invariant is assigned to a role by the context that relaxes it.
    ownersOfRoleRule rr nm = case [ns | (ns, r) <- relaxedRules metas, r == fullName nm] of
      ns : _ -> [ns]
      [] -> everyWriter (roleRuleKey (NE.toList (mRoles rr)) nm) (ownerOfName nm) none {ctx_rrules = [rr {mRules = nm NE.:| []}]}
    ownerOfConcept c = case c of
      PCpt nm -> ownerOfName nm
      P_ONE -> ""
    ownerOfTermPrim p = case p of
      PNamedR (PNamedRel _ nm _) -> ownerOfName nm
      PFlipped p' -> ownerOfTermPrim p'
      _ -> ""
    ownerOfPopulation p = case p of
      P_RelPopu {p_nmdr = PNamedRel _ nm _} -> ownerOfName nm
      P_CptPopu {p_cpt = c} -> ownerOfConcept c
    ownerOfObject r = case r of
      PRef2ConceptDef nm -> ownerOfName nm
      PRef2Relation (PNamedRel _ nm _) -> ownerOfName nm
      PRef2Rule nm -> ownerOfName nm
      PRef2IdentityDef nm -> ownerOfName nm
      PRef2ViewDef nm -> ownerOfName nm
      PRef2Pattern nm -> ownerOfName nm
      PRef2Interface nm -> ownerOfName nm
      PRef2Enforce nm -> ownerOfName nm
      PRef2Context nm
        | nm == ctx_nm pCtx -> ""
        | otherwise -> fromMaybe "" (listToMaybe [l | (l, n) <- labels, n == fullName nm])
      PRef2Role _ -> ""
    -- The metadata about the system is written again by the compiler when it reads the export.
    isSystemMeta m = "multicontext." `T.isPrefixOf` text1ToText (mtName m)
