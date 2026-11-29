{-# LANGUAGE OverloadedStrings #-}

module Ampersand.Prototype.GenFrontend (doGenFrontend) where

import Ampersand.ADL1
import Ampersand.Basics
import Ampersand.Classes.Relational
import Ampersand.Core.ParseTree (frontendsOf)
-- only import instances

import Ampersand.FSpec (Instances (instanceList))
import Ampersand.FSpec.FSpec
import Ampersand.FSpec.ToFSpec.NormalForms
import Ampersand.Misc.HasClasses
import Ampersand.Prototype.GenAngularFrontend
import Ampersand.Prototype.ProtoUtil
import Ampersand.Types.Config
import RIO.Char
import RIO.Directory
import RIO.FilePath
import qualified RIO.Map as Map
import qualified RIO.Set as Set
import qualified RIO.Text as T
import Text.StringTemplate.GenericStandard ()

doGenFrontend ::
  (HasFSpecGenOpts env, HasRunner env, HasDirPrototype env) =>
  FSpec ->
  RIO env ()
doGenFrontend fSpec = do
  logInfo "Generating Angular frontend... "
  copyTemplates
  feSpec <- buildFESpec fSpec
  let feInterfaces = interfaces feSpec
  mapM_ (genComponent fSpec) feInterfaces -- Angular Component files for each interface
  genSingleFileFromTemplate fSpec feSpec "project.concepts.ts.txt" "project.concepts.ts" -- File with all concept types
  genSingleFileFromTemplate fSpec feSpec "project.views.ts.txt" "project.views.ts" -- File with all view types
  genSingleFileFromTemplate fSpec feSpec "project.module.ts.txt" "project.module.ts" -- Angular Module file
  genSingleFileFromTemplate fSpec feSpec "backend.service.ts.txt" "backend.service.ts" -- BackendService file
  logDebug "Angular frontend module generated"

copyTemplates ::
  (HasFSpecGenOpts env, HasDirPrototype env, HasLogFunc env) =>
  RIO env ()
copyTemplates = do
  env <- ask
  logDebug "Start copy templates"
  let tempDir = dirSource env </> "templates"
      toDir = getTemplateDir env
  absTempDir <- liftIO $ makeAbsolute tempDir -- <-- nieuw
  logDebug . display $ "  From: " <> T.pack absTempDir
  logDebug . display $ "  To:   " <> T.pack toDir
  tempDirExists <- liftIO $ doesDirectoryExist absTempDir
  if tempDirExists
    then do
      logDebug $ "Copying project-specific templates from " <> display (T.pack absTempDir) <> " -> " <> display (T.pack toDir)
      copyDirRecursively absTempDir toDir
    else logDebug $ "No project-specific templates are copied (there is no such directory " <> display (T.pack absTempDir) <> ")"

buildFESpec :: (HasDirPrototype env, HasFSpecGenOpts env) => FSpec -> RIO env FESpec
buildFESpec fSpec = do
  ifcs <- buildInterfaces fSpec
  return
    FESpec
      { interfaces = ifcs,
        concepts = buildConcepts fSpec,
        views = buildViews fSpec
      }

buildConcepts :: FSpec -> [FEConcept]
buildConcepts fSpec = mkFEConcept <$> instanceList fSpec
  where
    mkFEConcept cpt =
      FEConcept
        { cptId = text1ToText $ idWithoutType' cpt,
          cptIdTmp = toTypescriptName . text1ToText $ idWithoutType' cpt,
          typescriptType = typescriptTypeForConcept fSpec cpt
        }

buildViews :: FSpec -> [FEView]
buildViews fSpec = mkFEView <$> instanceList fSpec
  where
    mkFEView viewDef' =
      FEView
        { viewId = toPascal . fullName $ viewDef',
          viewIdTmp = toTypescriptName . toPascal . fullName $ viewDef',
          viewSegments = map buildViewSegment $ segments viewDef',
          viewIsEmpty = null . segments $ viewDef'
        }
    segments = filter (isJust . vsmlabel) . vdats -- filter out ViewSegments that don't have a label

buildViewSegment :: ViewSegment -> FEViewSegment
buildViewSegment viewSegment =
  FEViewSegment
    { segmentLabel = maybe "" text1ToText (vsmlabel viewSegment),
      segmentTypescriptType = case vsmLoad viewSegment of
        ViewExp {} -> "string"
        ViewText {} -> "'" <> (vsgmTxt . vsmLoad $ viewSegment) <> "'"
    }

buildInterfaces :: (HasDirPrototype env, HasFSpecGenOpts env) => FSpec -> RIO env [FEInterface]
buildInterfaces fSpec = do
  frontend <- view forFrontendL
  mapM buildInterface (ofFrontend frontend)
  where
    allIfcs :: [Interface]
    allIfcs = interfaceS fSpec
    -- The interfaces of a front-end (a FRONTEND statement): those for one of its roles, or for a role below one of them,
    -- and those for every role. A front-end without roles offers every interface of its back-end.
    ofFrontend :: Text -> [Interface]
    ofFrontend nm
      | T.null nm = allIfcs
      | otherwise = case [rs | (n, _, rs) <- frontendsOf (metas fSpec), n == nm] of
          [] -> fatal ("The script describes no front-end " <> nm <> " for this back-end.")
          rs : _
            | null rs -> allIfcs
            | otherwise -> filter (\ifc -> null (ifcRoles ifc) || any ((`Set.member` wanted rs) . fullName) (ifcRoles ifc)) allIfcs
    wanted :: [Text] -> Set.Set Text
    wanted rs =
      Set.fromList rs
        <> Set.fromList [fullName r' | r <- Map.keys hierarchy <> concatMap ifcRoles allIfcs, fullName r `elem` rs, r' <- Set.toList (rolesBelow hierarchy r)]
    hierarchy = roleHierarchy (maybe [] ctxRoleIsas (originalContext fSpec))

    buildInterface :: (HasDirPrototype env) => Interface -> RIO env FEInterface
    buildInterface ifc = do
      obj <- buildObject (BxExpr $ ifcObj ifc)
      return
        FEInterface
          { ifcName = text1ToText . fullName1 $ ifc,
            ifcNameKebab = toKebab . safechars . fullName $ ifc,
            ifcNamePascal = toPascal . safechars . fullName $ ifc,
            ifcLabel = label ifc,
            ifcExp = objExp obj,
            isApi = ifcIsAPI ifc,
            isSessionInterface = isSESSION . source . objExp $ obj,
            srcConcept = text1ToText . idWithoutType' . source . objExp $ obj,
            feiRoles = ifcRoles ifc,
            feiObj = obj
          }
      where
        buildObject :: (HasDirPrototype env) => BoxItem -> RIO env FEObject
        buildObject boxItem = case boxItem of
          BxExpr object' -> do
            env <- ask
            let object = substituteReferenceObjectDef fSpec object'
            let feExp = fromExpr . conjNF env $ objExpression object
            let tgt = target feExp
            let mView = maybe (getDefaultViewForConcept fSpec tgt) (lookupView fSpec) (objmView object)
            (aOrB, iExp') <-
              case objmsub object of
                Nothing -> do
                  let tgt' = target feExp
                  mSpecificTemplatePath <-
                    case mView of
                      Just Vd {vdhtml = Just (ViewHtmlTemplateFile fName), vdats = viewSegs} ->
                        return $ Just (fName, mapMaybe (fmap text1ToText . vsmlabel) viewSegs)
                      _ -> do
                        -- no view, or no view with an html template, so we fall back to target-concept template
                        -- TODO: once we can encode all specific templates with views, we will probably want to remove this fallback
                        let templatePath = "Atomic-" <> T.unpack (text1ToText . idWithoutType' $ tgt') <.> ".html"
                        hasSpecificTemplate <- doesTemplateExist templatePath
                        return $ if hasSpecificTemplate then Just (templatePath, []) else Nothing
                  return
                    ( FEAtomic
                        { objMPrimTemplate = mSpecificTemplatePath,
                          viewDef = maybe (getDefaultViewForConcept fSpec tgt') (lookupView fSpec) (objmView object)
                        },
                      feExp
                    )
                Just si ->
                  case si of
                    Box {} -> do
                      subObjs <- mapM buildObject (siObjs si)
                      return
                        ( FEBox
                            { boxHeader = siHeader si,
                              boxSubObjs = subObjs,
                              viewDef = mView
                            },
                          feExp
                        )
                    InterfaceRef {} ->
                      case filter (\rIfc -> name rIfc == siIfcId si) allIfcs of -- Follow interface ref
                        [] -> fatal ("Referenced interface " <> (fullName . siIfcId) si <> " missing")
                        (_ : _ : _) -> fatal ("Multiple relations of referenced interface " <> (fullName . siIfcId) si)
                        [i] ->
                          if siIsLink si
                            then do
                              let templatePath = "View-LINKTO.html"
                              return
                                ( FEAtomic
                                    { objMPrimTemplate = Just (templatePath, []),
                                      viewDef = Nothing
                                    },
                                  feExp
                                )
                            else do
                              refObj <- buildObject (BxExpr $ ifcObj i)
                              let comp = fromExpr $ ECps (toExpr feExp, toExpr $ objExp refObj)
                              -- Dont' normalize, to prevent unexpected effects (if X;Y = I then ((rel;X) ; (Y)) might normalize to rel)
                              return (atomicOrBox refObj, comp)
            -- TODO: in Generics.php interface refs create an implicit box, which may cause problems for the new front-end
            return
              FEObjE
                { objName = maybe "" text1ToText . objPlainName $ object,
                  objLabel = tshow <$> objlbl object,
                  objExp = iExp',
                  objCrudC = crudC . objcrud $ object,
                  objCrudR = crudR . objcrud $ object,
                  objCrudU = crudU . objcrud $ object,
                  objCrudD = crudD . objcrud $ object,
                  objCrud = objcrud object,
                  exprIsUni = isUni . toExpr $ iExp',
                  exprIsTot = isTot . toExpr $ iExp',
                  relIsProp = case femRelation iExp' of
                    Nothing -> False
                    Just dcl -> isProp (EDcD dcl),
                  exprIsIdent = isIdent . toExpr $ iExp',
                  atomicOrBox = aOrB
                }
          BxText {} ->
            return
              FEObjT
                { objName = maybe "" text1ToText . boxPlainName $ boxItem,
                  objTxt = boxtxt boxItem
                }

safechars :: Text -> Text
safechars = T.unwords . T.split (\c -> not (isDigit c || isAlpha c))

typescriptTypeForConcept :: FSpec -> A_Concept -> Text
typescriptTypeForConcept fSpec cpt = case cptTType fSpec cpt of
  Alphanumeric -> "string"
  BigAlphanumeric -> "string"
  HugeAlphanumeric -> "string"
  Password -> "string"
  Binary -> "string"
  BigBinary -> "string"
  HugeBinary -> "string"
  Date -> "string"
  DateTime -> "string"
  Boolean -> "boolean"
  Integer -> "number"
  Float -> "number"
  TypeOfOne -> "'ONE'" -- special concept ONE
  Object -> "Object"
  MultiTable -> "Object"
