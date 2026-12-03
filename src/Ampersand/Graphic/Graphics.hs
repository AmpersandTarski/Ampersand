{-# LANGUAGE FlexibleInstances #-}

module Ampersand.Graphic.Graphics (makePicture, writePicture, Picture (..), PictureTyp (..), imagePathRelativeToDirOutput) where

import Ampersand.ADL1
import Ampersand.Basics hiding (Label)
import qualified Ampersand.Basics.Name as Name
import Ampersand.Classes
import Ampersand.Core.ShowAStruct (showA)
import Ampersand.FSpec.FSpec
import Ampersand.FSpec.Oscillation (OscEdge (..), OscillationCycle (..))
import Ampersand.FSpec.Transformers (nameSpaceFormalAmpersand)
import Ampersand.Graphic.ClassDiag2Dot
import Ampersand.Graphic.ClassDiagram (ClassDiag (..))
import Ampersand.Graphic.Fspec2ClassDiagrams
import Ampersand.Misc.HasClasses
  ( FSpecFormat (Fdocx, Fhtml, Fpdf),
    FocusOfVisual (..),
    HasBlackWhite,
    HasDirOutput (..),
    HasDocumentOpts (fspecFormatL, visualsOutputFormatsL),
    visualsOutputFormat2graphvizOutput,
  )
import Ampersand.Output.PandocAux (outputLang)
import Data.GraphViz as GV
import Data.GraphViz.Attributes.Complete
import Data.GraphViz.Exception
import RIO.Directory (createDirectoryIfMissing, makeAbsolute)
import RIO.FilePath
import qualified RIO.List as L
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set
import qualified RIO.Text as T
import qualified RIO.Text.Lazy as TL

-- import           System.Process (callCommand)

data PictureTyp
  = PTClassificationDiagram -- classification model of the entire script
  | PTConceptualModelOfRulesInPattern !Pattern -- conceptual diagram of the pattern
  | PTConceptualModelOfRelationsInPattern !Pattern -- conceptual diagram of relations and gens within one pattern
  | PTConceptualModelOfConcept !A_Concept -- conceptual diagram comprising all rules in which c is used
  | PTConceptualModelOfRule !Rule -- conceptual diagram of the rule in isolation of any context.
  | PTLogicalDataModelOfContext !Bool -- logical data model of the entire script
  | PTLogicalDataModelOfPattern !Pattern -- logical data model of the pattern
  | PTObjectModelOfContext !Bool -- concepts and their relations, without attributes; entire script
  | PTTechnicalDataModel -- technical data model of the entire script
  | PTOscillationCycle !Int !OscillationCycle -- one risky cycle of automated rules (1-based index keeps file names unique)

data DotContent
  = ClassDiagram ClassDiag
  | ConceptualDg ConceptualStructure
  | OscillationDg OscillationCycle

data Picture = Picture
  { -- | the type of the picture
    pType :: !PictureTyp,
    -- | pictureFileName is used in the filename of the picture.
    --   Each pictureFileName must be unique (within fSpec) to prevent overwriting newly created files.
    --   File names are urlEncoded to cater for the entire alphabet.
    pictureFileName :: !FilePath,
    -- | a switch to indicate whether this should be generated with the --datamodelsOnly command line option.
    forDataModelsOnlySwitch :: !Bool,
    -- | a scale factor, intended to pass on to LaTeX, because Pandoc seems to have a problem with scaling.
    scale :: !Text,
    dotContent :: !DotContent,
    -- | the name of the program to use  ("dot" or "neato" or "fdp" or "Sfdp")
    dotProgName :: !GraphvizCommand,
    -- | a human readable name of this picture
    caption :: !Text,
    visualFocus :: !FocusOfVisual -- the focus of this picture, used to determine whether it should be generated
  }

instance Named PictureTyp where -- for displaying a fatal error
  name pt = case pt of
    PTClassificationDiagram -> mkName' "PTClassificationDiagram"
    PTConceptualModelOfRulesInPattern pat -> name pat
    PTConceptualModelOfRelationsInPattern pat -> name pat
    PTConceptualModelOfConcept c -> name c
    PTConceptualModelOfRule r -> name r
    PTLogicalDataModelOfContext grouped -> mkName' $ "PTLogicalDM_" <> (if grouped then "grouped_by_patterns" else mempty)
    PTLogicalDataModelOfPattern pat -> mkName' $ "PTLogicalDM_" <> tshow (name pat)
    PTObjectModelOfContext grouped -> mkName' $ "PTObjectModel_" <> (if grouped then "grouped_by_patterns" else mempty)
    PTTechnicalDataModel -> mkName' "PTTechnicalDataModel"
    PTOscillationCycle i _ -> mkName' $ "PTOscillationCycle" <> tshow i
    where
      mkName' :: Text -> Name
      mkName' x =
        -- The name of a picture may hold the name of a pattern with its name space, so it is read with its dots.
        withNameSpace nameSpaceFormalAmpersand
          $ case try2Name PatternName x of
            Left msg -> fatal $ "Not a valid Name: " <> x <> " (" <> msg <> ")"
            Right (nm, _) -> nm

-- | Give a class diagram the title that the document uses as the caption of the
--   picture. The text inside the picture then follows the language of the text
--   around it, and both say the same thing.
titled :: Text -> ClassDiag -> ClassDiag
titled txt cd = cd {cdLabel = Just (Name.Label txt)}

makePicture :: (HasDocumentOpts env) => env -> FSpec -> PictureTyp -> Picture
makePicture env fSpec pr =
  case pr of
    PTClassificationDiagram ->
      let cap = case outputLang' of
            English -> "Classification of " <> label fSpec
            Dutch -> "Classificatie van " <> label fSpec
       in Picture
            { pType = PTClassificationDiagram,
              pictureFileName = toBaseFileName "Classification",
              forDataModelsOnlySwitch = False,
              scale = scale',
              dotContent = ClassDiagram . titled cap $ clAnalysis fSpec,
              dotProgName = Dot,
              caption = cap,
              visualFocus = VContext
            }
    PTLogicalDataModelOfContext grouped ->
      let cap = case outputLang' of
            English -> "Logical data model of " <> label fSpec
            Dutch -> "Logisch gegevensmodel van " <> label fSpec
       in Picture
            { pType = PTLogicalDataModelOfContext grouped,
              pictureFileName = toBaseFileName $ "LogicalDataModel" <> if grouped then "_Grouped_By_Pattern" else mempty,
              forDataModelsOnlySwitch = True,
              scale = scale',
              dotContent =
                ClassDiagram
                  . titled cap
                  $ cdAnalysis
                    grouped
                    env
                    fSpec
                    (fromMaybe (fatal "No context found in FSpec") (originalContext fSpec)),
              dotProgName = Dot,
              caption = cap,
              visualFocus = VContext
            }
    PTLogicalDataModelOfPattern pat ->
      let cap = case outputLang' of
            English -> "Logical data model of " <> label pat
            Dutch -> "Logisch gegevensmodel van " <> label pat
       in Picture
            { pType = PTLogicalDataModelOfPattern pat,
              pictureFileName = toBaseFileName $ "LogicalDataModel-" <> (text1ToText . urlEncodedName . name) pat,
              forDataModelsOnlySwitch = False,
              scale = scale',
              dotContent = ClassDiagram . titled cap . cdAnalysis False env fSpec $ pat,
              dotProgName = Dot,
              caption = cap,
              visualFocus = VPattern
            }
    PTObjectModelOfContext grouped ->
      let cap = case outputLang' of
            English -> "Object model of " <> label fSpec
            Dutch -> "Objectmodel van " <> label fSpec
       in Picture
            { pType = PTObjectModelOfContext grouped,
              pictureFileName = toBaseFileName $ "ObjectModel" <> if grouped then "_Grouped_By_Pattern" else mempty,
              forDataModelsOnlySwitch = True,
              scale = scale',
              dotContent =
                ClassDiagram
                  . titled cap
                  $ objectModelAnalysis
                    grouped
                    env
                    fSpec
                    (fromMaybe (fatal "No context found in FSpec") (originalContext fSpec)),
              dotProgName = Dot,
              caption = cap,
              visualFocus = VContext
            }
    PTTechnicalDataModel ->
      let cap = case outputLang' of
            English -> "Technical data model of " <> label fSpec
            Dutch -> "Technisch gegevensmodel van " <> label fSpec
       in Picture
            { pType = PTTechnicalDataModel,
              pictureFileName = toBaseFileName "TechnicalDataModel",
              -- PTTechnicalDataModel is not included in datamodels-only mode by design.
              forDataModelsOnlySwitch = False,
              scale = scale',
              dotContent = ClassDiagram . titled cap $ tdAnalysis fSpec,
              dotProgName = Dot,
              caption = cap,
              visualFocus = VContext
            }
    PTConceptualModelOfConcept cpt ->
      Picture
        { pType = PTConceptualModelOfConcept cpt,
          pictureFileName = toBaseFileName $ "CDConcept" <> (text1ToText . urlEncodedName . name) cpt,
          forDataModelsOnlySwitch = False,
          scale = scale',
          dotContent = ConceptualDg $ conceptualStructure fSpec pr,
          dotProgName = graphVizCmdForConceptualGraph,
          caption =
            case outputLang' of
              English -> "Concept diagram of " <> labelOfConcept cpt
              Dutch -> "Conceptueel diagram van " <> labelOfConcept cpt,
          visualFocus = VConcept
        }
    PTConceptualModelOfRelationsInPattern pat ->
      Picture
        { pType = PTConceptualModelOfRelationsInPattern pat,
          pictureFileName = toBaseFileName $ "RelationsInPattern" <> (text1ToText . urlEncodedName . name) pat,
          forDataModelsOnlySwitch = False,
          scale = scale',
          dotContent = ConceptualDg $ conceptualStructure fSpec pr,
          dotProgName = Dot,
          caption =
            case outputLang' of
              English -> "Concept diagram of relations in " <> label pat
              Dutch -> "Conceptueel diagram van relaties in " <> label pat,
          visualFocus = VRelation
        }
    PTConceptualModelOfRulesInPattern pat ->
      Picture
        { pType = PTConceptualModelOfRulesInPattern pat,
          pictureFileName = toBaseFileName $ "CDPattern" <> (text1ToText . urlEncodedName . name) pat,
          forDataModelsOnlySwitch = False,
          scale = scale',
          dotContent = ConceptualDg $ conceptualStructure fSpec pr,
          dotProgName = Dot,
          caption =
            case outputLang' of
              English -> "Concept diagram of the rules in " <> label pat
              Dutch -> "Conceptueel diagram van regels in " <> label pat,
          visualFocus = VPattern
        }
    PTConceptualModelOfRule rul ->
      Picture
        { pType = PTConceptualModelOfRule rul,
          pictureFileName = toBaseFileName $ "CDRule" <> (text1ToText . urlEncodedName . name) rul,
          forDataModelsOnlySwitch = False,
          scale = scale',
          dotContent = ConceptualDg $ conceptualStructure fSpec pr,
          dotProgName = graphVizCmdForConceptualGraph,
          caption =
            case outputLang' of
              English -> "Concept diagram of rule " <> label rul
              Dutch -> "Conceptueel diagram van regel " <> label rul,
          visualFocus = VRule
        }
    PTOscillationCycle i oc ->
      Picture
        { pType = PTOscillationCycle i oc,
          pictureFileName = toBaseFileName $ "OscillationCycle" <> tshow i,
          forDataModelsOnlySwitch = False,
          scale = scale',
          dotContent = OscillationDg oc,
          dotProgName = Dot,
          caption =
            let rels = T.intercalate ", " (ocCollisions oc)
             in case outputLang' of
                  English -> "Oscillation risk " <> tshow i <> ": opposing inserts and deletes on " <> rels
                  Dutch -> "Oscillatierisico " <> tshow i <> ": elkaar tegenwerkende toevoegingen en verwijderingen op " <> rels,
          visualFocus = VContext
        }
  where
    outputLang' :: Lang
    outputLang' = outputLang env fSpec
    -- \| The text to show for a concept: its LABEL when the script defines one.
    labelOfConcept :: A_Concept -> Text
    labelOfConcept cpt = case conceptLabelInFSpec fSpec cpt of
      Nothing -> fullName cpt
      Just (Name.Label t) -> t
    scale' =
      case pr of
        PTClassificationDiagram -> "1.0"
        PTConceptualModelOfRulesInPattern {} -> "0.7"
        PTConceptualModelOfRelationsInPattern {} -> "0.6"
        PTConceptualModelOfRule {} -> "0.7"
        PTConceptualModelOfConcept {} -> "0.7"
        PTLogicalDataModelOfContext {} -> "1.2"
        PTLogicalDataModelOfPattern {} -> "1.2"
        PTObjectModelOfContext {} -> "1.2"
        PTTechnicalDataModel -> "1.2"
        PTOscillationCycle {} -> "0.7"
    graphVizCmdForConceptualGraph =
      -- Dot gives bad results, but there seems no way to fiddle with the length of edges.
      Neato

-- Sfdp is a bad choice, because it causes a bug in linux. see http://www.graphviz.org/content/sfdp-graphviz-not-built-triangulation-library)

-- | conceptualStructure produces a uniform structure,
--   so the transformation to .dot-format can be done with one function.
conceptualStructure :: FSpec -> PictureTyp -> ConceptualStructure
conceptualStructure fSpec pr =
  case pr of
    --  A conceptual diagram comprising all rules and relations in which c is used
    PTConceptualModelOfConcept c ->
      let cpts' = Set.insert c $ concs rulez `Set.union` concs directRels
          directRels =
            [ r | r <- Set.toList $ vrels fSpec, source r == c || target r == c
            ]
          rulez = [r | r <- toList $ vrules fSpec, c `elem` concs r]
       in CStruct
            { csCpts =
                cpts'
                  <> concs (isaEdges cpts'), -- add all isa edges from the concepts,
              csRels =
                bindedRelationsIn rulez -- the use of "bindedRelationsIn" restricts relations to those actually used in rs
                  `Set.union` Set.fromList directRels,
              csIdgs = isaEdges cpts',
              csFSpec = fSpec
            }
    --  PTConceptualModelOfRulesInPattern makes a picture of at least the relations within pat;
    --  extended with a limited number of more general concepts;
    --  and rels to prevent disconnected concepts, which can be connected given the entire context.
    PTConceptualModelOfRulesInPattern pat ->
      CStruct
        { csCpts = cpts,
          csRels = rels `Set.union` rels' `Set.union` xrels, -- extra rels to connect concepts without rels in this picture, but with rels in the fSpec
          csIdgs = idgs,
          csFSpec = fSpec
        }
      where
        orphans = [c | c <- toList cpts, not (c `elem` concs idgs || c `elem` concs rels)]
        xrels =
          Set.fromList
            [ r | c <- orphans, r <- toList $ vrels fSpec, (c == source r && target r `elem` cpts) || (c == target r && source r `elem` cpts), source r /= target r, decusr r
            ]
        idgs = isaEdges cpts --  all isa edges within the concepts
        cpts = cpts' `Set.union` concs (isaEdges cpts')
        cpts' = concs pat `Set.union` concs (relsDefdIn pat)
        rels' = Set.filter (not . isProp . EDcD) . Set.filter (\rel -> (source rel `elem` cpts) && (target rel `elem` cpts)) . vrels $ fSpec
        rels = Set.filter (not . isProp . EDcD) (bindedRelationsIn pat)

    -- PTConceptualModelOfRelationsInPattern makes a picture of relations and gens within pat only
    PTConceptualModelOfRelationsInPattern pat ->
      CStruct
        { csCpts = cpts,
          csRels =
            Set.filter (not . isProp . EDcD)
              . Set.filter decusr
              $ rels,
          csIdgs = isaEdges cpts,
          csFSpec = fSpec
        }
      where
        cpts = concs pat
        cpts' = cpts `Set.union` concs (isaEdges cpts)
        rels =
          relsDefdIn pat
            `Set.union` bindedRelationsIn (allRules pat)
            `Set.union` Set.fromList [r | r <- Set.toList $ vrels fSpec, source r `elem` cpts' || target r `elem` cpts']
    PTConceptualModelOfRule r ->
      let cpts = concs r
          idgs = isaEdges cpts
       in CStruct
            { csCpts = cpts `Set.union` concs idgs,
              csRels =
                Set.filter (not . isProp . EDcD)
                  . Set.filter decusr
                  $ bindedRelationsIn r,
              csIdgs = idgs, -- involve all isa links from concepts touched by one of the affected rules
              csFSpec = fSpec
            }
    PTClassificationDiagram -> fatal ("No conceptual graph defined for pictureReq " <> fullName pr <> ".")
    PTLogicalDataModelOfContext _ -> fatal ("No conceptual graph defined for pictureReq " <> fullName pr <> ".")
    PTLogicalDataModelOfPattern _ -> fatal ("No conceptual graph defined for pictureReq " <> fullName pr <> ".")
    PTObjectModelOfContext _ -> fatal ("No conceptual graph defined for pictureReq " <> fullName pr <> ".")
    PTTechnicalDataModel -> fatal ("No conceptual graph defined for pictureReq " <> fullName pr <> ".")
    PTOscillationCycle {} -> fatal ("No conceptual graph defined for pictureReq " <> fullName pr <> ".")
  where
    isaEdges cpts = Set.fromList [(s, g) | (s, g) <- gs, (s `elem` cpts && g `elem` cpts) || s `elem` cpts]
    gs = fsisa fSpec

-- write the visual in all the formats requested
writePicture ::
  (HasDirOutput env, HasBlackWhite env, HasDocumentOpts env, HasLogFunc env) =>
  Picture ->
  RIO env ()
writePicture pict = do
  env <- ask
  graphvizIsInstalled <- liftIO isGraphvizInstalled
  unless graphvizIsInstalled $ exitWith GraphVizNotInstalled
  dirOutput <- view dirOutputL
  visualsOutputFormats <- view visualsOutputFormatsL
  let imagePathRelativeToCurrentDir = dirOutput </> imagePathRelativeToDirOutput env pict
  logDebug $ "imagePathRelativeToCurrentDir = " <> display (T.pack imagePathRelativeToCurrentDir)
  liftIO $ createDirectoryIfMissing True (takeDirectory imagePathRelativeToCurrentDir)
  mapM_ (writeDot imagePathRelativeToCurrentDir) (visualsOutputFormat2graphvizOutput <$> Set.toList visualsOutputFormats)
  where
    writeDot ::
      (HasBlackWhite env, HasLogFunc env) =>
      FilePath ->
      GraphvizOutput ->
      RIO env ()
    writeDot fp gvOutput =
      do
        env <- ask
        logDebug $ "Generating " <> displayShow gvOutput <> " using " <> displayShow gvCommand <> "."
        let contents = mkDotGraph env pict
        path <- runGraphvizCommand' gvCommand contents
        absPath <- liftIO . makeAbsolute $ path
        logDebug $ display (T.pack absPath) <> " written."
      where
        gvCommand = dotProgName pict
        runGraphvizCommand' ::
          (PrintDotRepr dg n, HasLogFunc env) =>
          GraphvizCommand ->
          dg n ->
          RIO env FilePath
        runGraphvizCommand' cmd dotGraph =
          liftIO (GV.addExtension (runGraphvizCommand cmd dotGraph) gvOutput . dropExtension $ fp) `catch` handler
          where
            handler :: (HasLogFunc env) => GraphvizException -> RIO env FilePath
            handler e = do
              logWarn
                $ "Graphviz had trouble creating: "
                <> displayShow
                  ( RIO.FilePath.addExtension
                      (dropExtension fp)
                      (defaultExtension gvOutput)
                  )
              logWarn "  It might still be useful, but it isn't guaranteed. "
              -- Run in debug mode to see the error message thrown by Graphviz, but they are gibberish:
              logDebug $ displayShow e
              return fp

mkDotGraph :: (HasBlackWhite env) => env -> Picture -> DotGraph MyDotNode
mkDotGraph env pict =
  case dotContent pict of
    ClassDiagram x -> classdiagram2dot env x
    ConceptualDg x -> conceptual2Dot x
    OscillationDg x -> oscillation2Dot x

-- | Draw one risky cycle of automated rules as a signed triggering graph:
--   rules are nodes; an edge A -> B says that a repair of A can create new
--   violations of B, labelled with the relation written and the sign of the
--   write (@+@ inserts, @-@ deletes/merges). The edges on which the risk rests
--   (negative and not certified convergent) are drawn heavy and dashed, so the
--   eye lands on the opposing write first; benign negative edges are dashed
--   and gray, positive edges plain. The design rationale is documented in
--   @docs/ongoing-research/visualizing-oscillation-cycles.md@.
oscillation2Dot :: OscillationCycle -> DotGraph MyDotNode
oscillation2Dot oc =
  DotGraph
    { strictGraph = False,
      directedGraph = True,
      graphID = Nothing,
      graphStatements =
        DotStmts
          { attrStmts =
              [ GraphAttrs
                  [ BgColor [WC (X11Color White) Nothing],
                    RankDir FromLeft
                  ],
                NodeAttrs
                  [ Shape BoxShape,
                    Style [SItem Rounded []]
                  ]
              ],
            subGraphs = [],
            nodeStmts =
              [ DotNode
                  { nodeID = toMyDotNode r,
                    nodeAttributes = [Label . StrLabel . TL.fromStrict . shorten . nodeText $ r]
                  }
                | r <- NE.toList (ocRules oc)
              ],
            edgeStmts = map edge groupedEdges
          }
    }
  where
    -- An ENFORCE statement generates a rule whose *name* contains the whole
    -- term in AST notation; show the term in Ampersand syntax instead.
    nodeText :: Rule -> Text
    nodeText r = case rrkind r of
      Enforce _ _ -> "ENFORCE: " <> showA (formalExpression r)
      _ -> label r
    shorten :: Text -> Text
    shorten t
      | T.length t <= 60 = t
      | otherwise = T.take 59 t <> "…"
    -- All writes between the same pair of rules merge into one arrow with a
    -- multi-line label, so a dense component stays as readable as possible.
    groupedEdges :: [NE.NonEmpty OscEdge]
    groupedEdges =
      mapMaybe NE.nonEmpty
        . L.groupBy sameNodes
        . L.sortOn key
        $ ocEdges oc
      where
        key e = (fullName (oeFrom e), fullName (oeTo e))
        sameNodes a b = key a == key b
    edge :: NE.NonEmpty OscEdge -> DotEdge MyDotNode
    edge es =
      DotEdge
        { fromNode = toMyDotNode (oeFrom (NE.head es)),
          toNode = toMyDotNode (oeTo (NE.head es)),
          edgeAttributes =
            ( Label
                . StrLabel
                . TL.fromStrict
                . T.intercalate "\n"
                $ [oeRelation e <> (if oeNegative e then " -" else " +") | e <- NE.toList es]
            )
              : styleOf
        }
      where
        styleOf
          | any oeRisky es = [Style [SItem Dashed []], PenWidth 2.5]
          | any oeNegative es = [Style [SItem Dashed []], Color [WC (X11Color Gray) Nothing]]
          | otherwise = []

class ReferableFromPandoc a where
  imagePathRelativeToDirOutput ::
    (HasDocumentOpts env, HasDirOutput env) =>
    env ->
    a ->
    FilePath
  -- ^ the file path to the image file. This must be relative from the path where the
  --   document is written.

instance ReferableFromPandoc Picture where
  imagePathRelativeToDirOutput env p =
    "images" </> pictureFileName p <.> extension
    where
      extension =
        case view fspecFormatL env of
          Fpdf -> "png" -- When Pandoc makes a PDF file, Ampersand delivers the pictures in .png format. .pdf-pictures don't seem to work.
          Fdocx -> "png" -- When Pandoc makes a .docx file, Ampersand delivers the pictures in .pdf format. The .svg format for scalable rendering does not work in Pandoc.
          Fhtml -> "png"
          _ -> "dot"

data ConceptualStructure = CStruct
  { -- | The concepts to draw in the graph
    csCpts :: Set A_Concept,
    -- | The relations, (the edges in the graph)
    csRels :: Set Relation,
    -- | list of Isa relations
    csIdgs :: Set (A_Concept, A_Concept),
    -- | The FSpec for looking up concept labels
    csFSpec :: FSpec
  }

conceptual2Dot :: ConceptualStructure -> DotGraph MyDotNode
conceptual2Dot cs@(CStruct _ rels idgs _fSpec) =
  DotGraph
    { strictGraph = False,
      directedGraph = True,
      graphID = Nothing,
      graphStatements =
        DotStmts
          { attrStmts =
              [ GraphAttrs
                  [ BgColor [WC (X11Color White) Nothing],
                    Landscape False,
                    Mode IpSep,
                    OutputOrder EdgesFirst,
                    Overlap VoronoiOverlap,
                    -- Sep (DVal 0.8),
                    NodeSep 0.5,
                    Rank SameRank,
                    RankDir FromBottom,
                    RankSep [1.0],
                    ReMinCross True
                    {-  Commented out because of an issue: See https://gitlab.com/graphviz/graphviz/issues/1485
                          , Splines Curved
                    -}
                  ],
                NodeAttrs
                  [ Shape BoxShape,
                    BgColor [WC (X11Color LightGray) Nothing],
                    Style
                      [ SItem Rounded [],
                        SItem Filled [],
                        SItem Bold []
                      ]
                  ],
                EdgeAttrs
                  [ Color [WC (X11Color Black) Nothing],
                    edgeLenFactor 1
                  ]
              ],
            subGraphs = [],
            nodeStmts =
              concatMap nodes (allCpts cs)
                <> concatMap nodes rels
                <> concatMap nodes idgs,
            edgeStmts =
              concatMap edges (allCpts cs)
                <> concatMap edges rels
                <> concatMap edges idgs
          }
    }
  where
    nodes :: (HasDotParts a) => a -> [DotNode MyDotNode]
    nodes = dotNodes cs
    edges :: (HasDotParts a) => a -> [DotEdge MyDotNode]
    edges = dotEdges cs

class HasDotParts a where
  dotNodes :: ConceptualStructure -> a -> [DotNode MyDotNode]
  dotEdges :: ConceptualStructure -> a -> [DotEdge MyDotNode]

baseNodeId :: ConceptualStructure -> A_Concept -> Name
baseNodeId x c =
  case lookup c (zip (Set.toList $ allCpts x) [(1 :: Int) ..]) of
    Just i ->
      let txt = "Cpt" <> tshow i
       in case try2Name ConceptName txt of
            Left msg -> fatal $ "Not a valid ConceptName: " <> txt <> " (" <> msg <> ")"
            Right (nm, _) -> nm
    _ -> fatal ("element " <> fullName c <> " not found by nodeLabel.")

allCpts :: ConceptualStructure -> Set A_Concept
allCpts (CStruct cpts' rels idgs _) = cpts' `Set.union` concs rels `Set.union` concs idgs

edgeLenFactor :: Double -> Attribute
edgeLenFactor x = Len (4 * x)

instance HasDotParts A_Concept where
  dotNodes x cpt =
    [ DotNode
        { nodeID = toMyDotNode $ baseNodeId x cpt,
          nodeAttributes =
            [ Label . StrLabel . TL.fromStrict $ case conceptLabel (csFSpec x) cpt of
                Nothing -> localNameOf cpt
                Just (Name.Label t) -> t
            ]
        }
    ]
  dotEdges _ _ = []

instance HasDotParts Relation where
  dotNodes x rel
    | isEndo rel =
        [ DotNode
            { nodeID = toMyDotNode . prependToPlainName (fullName . baseNodeId x . source $ rel) $ name rel,
              nodeAttributes =
                [ Color [WC (X11Color Transparent) Nothing],
                  Shape PlainText,
                  Label
                    . StrLabel
                    . TL.fromStrict
                    . T.intercalate "\n"
                    $ label rel
                    : case Set.toList . properties $ rel of
                      [] -> []
                      ps -> ["[" <> (T.intercalate ", " . map (T.toLower . tshow) $ ps) <> "]"]
                ]
            }
        ]
    | otherwise = []
  dotEdges x rel
    | isEndo rel =
        [ DotEdge
            { fromNode = toMyDotNode . baseNodeId x . source $ rel,
              toNode = toMyDotNode . prependToPlainName (fullName . baseNodeId x . source $ rel) $ name rel,
              edgeAttributes =
                [ Dir NoDir,
                  edgeLenFactor 0.4,
                  Label . StrLabel . fromString $ ""
                ]
            }
        ]
    | otherwise =
        [ DotEdge
            { fromNode = toMyDotNode . baseNodeId x . source $ rel,
              toNode = toMyDotNode . baseNodeId x . target $ rel,
              edgeAttributes =
                [ Label
                    . StrLabel
                    . TL.fromStrict
                    . T.intercalate "\n"
                    $ label rel
                    : case Set.toList . properties $ rel of
                      [] -> []
                      ps -> ["[" <> (T.intercalate ", " . map (T.toLower . tshow) $ ps) <> "]"]
                ]
            }
        ]

instance HasDotParts (A_Concept, A_Concept) where
  dotNodes _ _ = []
  dotEdges x (gen, spc) =
    [ DotEdge
        { fromNode = toMyDotNode $ baseNodeId x gen,
          toNode = toMyDotNode $ baseNodeId x spc,
          edgeAttributes =
            [ edgeLenFactor 0.5,
              Label . StrLabel . fromString $ "",
              Color [WC (X11Color Red) Nothing],
              ArrowHead
                ( AType
                    [ ( ArrMod
                          { arrowFill = OpenArrow,
                            arrowSide = BothSides
                          },
                        Normal
                      )
                    ]
                )
            ]
        }
    ]

{-
crowfootArrowType :: Bool -> Relation -> ArrowType
crowfootArrowType isHead r
   = AType (if isHead
            then getCrowfootShape (isUni bindedExpr) (isTot bindedExpr)
            else getCrowfootShape (isInj bindedExpr) (isSur bindedExpr)
           )
       where
         bindedExpr = EDcD r
         getCrowfootShape :: Bool -> Bool -> [( ArrowModifier , ArrowShape )]
         getCrowfootShape a b =
           case (a,b) of
            (True ,True ) -> [my_tee          ]
            (False,True ) -> [my_crow, my_tee ]
            (True ,False) -> [my_odot, my_tee ]
            (False,False) -> [my_crow, my_odot]

         my_tee :: ( ArrowModifier , ArrowShape )
         my_tee = ( noMod , Tee )
         my_odot :: ( ArrowModifier , ArrowShape )
         my_odot= ( open, DotArrow )
         my_crow :: ( ArrowModifier , ArrowShape )
         my_crow= ( open, Crow )

         noMod :: ArrowModifier
         noMod = ArrMod { arrowFill = FilledArrow
                       , arrowSide = BothSides
                       }
         open :: ArrowModifier
         open  = noMod {arrowFill = OpenArrow}
 -}

-- Copied from Data.GraphViz.Commands, because it is not exported:

-- | A default file extension for each 'GraphvizOutput'.
defaultExtension :: GraphvizOutput -> String
defaultExtension Bmp = "bmp"
defaultExtension Canon = "gv"
defaultExtension DotOutput = "gv"
defaultExtension XDot {} = "gv"
defaultExtension Eps = "eps"
defaultExtension Fig = "fig"
defaultExtension Gd = "gd"
defaultExtension Gd2 = "gd2"
defaultExtension Gif = "gif"
defaultExtension Ico = "ico"
defaultExtension Imap = "map"
defaultExtension Cmapx = "map"
defaultExtension ImapNP = "map"
defaultExtension CmapxNP = "map"
defaultExtension Jpeg = "jpg"
defaultExtension Pdf = "pdf"
defaultExtension Plain = "txt"
defaultExtension PlainExt = "txt"
defaultExtension Png = "png"
defaultExtension Ps = "ps"
defaultExtension Ps2 = "ps"
defaultExtension Svg = "svg"
defaultExtension SvgZ = "svgz"
defaultExtension Tiff = "tif"
defaultExtension Vml = "vml"
defaultExtension VmlZ = "vmlz"
defaultExtension Vrml = "vrml"
defaultExtension WBmp = "wbmp"
defaultExtension WebP = "webp"
