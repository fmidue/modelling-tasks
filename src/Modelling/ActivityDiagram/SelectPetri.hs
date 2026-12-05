{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

module Modelling.ActivityDiagram.SelectPetri (
  SelectPetriInstance(..),
  SelectPetriConfig(..),
  SelectPetriSolution(..),
  defaultSelectPetriConfig,
  checkSelectPetriConfig,
  checkPetriInstance,
  selectPetriAlloy,
  selectPetriNet,
  selectPetriNetWithMatchingNet,
  selectPetriTask,
  selectPetriSyntax,
  selectPetriEvaluation,
  selectPetriSolution,
  selectPetri,
  defaultSelectPetriInstance
  ) where

import Autolib.Hash                     (Hashable)
import Autolib.Reader                   (Reader)
import Autolib.ToDoc                    (ToDoc)
import Capabilities.Alloy               (MonadAlloy, getInstances)
import Capabilities.Cache               (MonadCache)
import Capabilities.Diagrams            (MonadDiagrams)
import Capabilities.Graphviz            (MonadGraphviz)
import Capabilities.PlantUml            (MonadPlantUml)
import Capabilities.WriteFile           (MonadWriteFile)
import qualified Data.Map as M (empty, size, fromList, toList, keys, map, filter)
import qualified Modelling.ActivityDiagram.Datatype as Ad (AdNode(label))
import qualified Modelling.ActivityDiagram.PetriNet as PK (PetriKey (label))

import Modelling.ActivityDiagram.Alloy  (adConfigToAlloy, modulePetriNet)
import Modelling.ActivityDiagram.Auxiliary.PetriValidation (
  validatePetriConfig,
  )
import qualified Modelling.ActivityDiagram.Config as Config (
  AdConfig(activityFinalNodes,flowFinalNodes),
  )
import Modelling.ActivityDiagram.Config (
  AdConfig,
  checkAdConfig,
  defaultAdConfig,
  )
import Modelling.ActivityDiagram.Datatype (
  AdConnection (..),
  AdNode (..),
  UMLActivityDiagram (..),
  isActivityFinalNode,
  isFlowFinalNode,
  isInitialNode,
  )
import Modelling.ActivityDiagram.Instance (parseInstance)
import Modelling.ActivityDiagram.Isomorphism (isPetriIsomorphic)
import Modelling.ActivityDiagram.PetriNet (PetriKey (..), convertToPetriNet)
import Modelling.ActivityDiagram.PlantUMLConverter (
  PlantUmlConfig (..),
  drawAdToFile,
  )
import Modelling.ActivityDiagram.Shuffle (shuffleAdNames, shufflePetri)

import Modelling.Auxiliary.Common (
  TaskGenerationException (NoInstanceAvailable),
  oneOf,
  weightedShuffle,
  )
import Modelling.Auxiliary.Output (
  addPretext,
  )
import Modelling.PetriNet.Diagram (cacheNet, isNetDrawable)
import Modelling.PetriNet.Types (
  checkPetriNodeCount,
  DrawSettings (..),
  Net (mapNet),
  PetriLike (..),
  SimpleNode (..),
  SimplePetriLike,
  )

import Control.Applicative (Alternative ((<|>)))
import Control.Monad (unless, when)
import Control.Monad.Catch              (MonadCatch, MonadThrow, throwM)
import Control.Monad.Extra (loopM, firstJustM, allM)
import Control.Monad.Trans.Class (lift)
import Control.OutputCapable.Blocks (
  ArticleToUse (DefiniteArticle),
  ExtraText,
  GenericOutputCapable (..),
  LangM,
  OutputCapable,
  ($=<<),
  english,
  extra,
  german,
  reRefuseLangM,
  translate,
  translations,
  singleChoice,
  singleChoiceSyntax,
  )
import Control.Monad.Random (
  MonadRandom,
  RandT,
  RandomGen,
  evalRandT,
  mkStdGen
  )
import Data.Bifunctor (second)
import Data.List (find, genericLength)
import Data.Map (Map)
import Data.Maybe (fromJust)
import Data.Graph.Inductive (Gr, mkGraph, lab, level)
import Data.GraphViz.Commands (GraphvizCommand(..))
import Data.String.Interpolate          (i)
import Data.Traversable                 (for)
import GHC.Generics (Generic)
import System.Random.Shuffle (shuffleM)
import Modelling.ActivityDiagram.MatchPetri (
  MatchPetriSolution (..),
  hoveringInformationOnlyPetri,
  mapTypesToLabels,
  )


data SelectPetriInstance = SelectPetriInstance {
  activityDiagram :: UMLActivityDiagram,
  plantUMLConf :: PlantUmlConfig,
  petriDrawConf :: DrawSettings,
  petriNets :: Map Int (Bool, SimplePetriLike PetriKey),
  showSolution :: Bool,
  addTexts :: [ExtraText]
}
  deriving (Eq, Generic, Hashable, Read, Reader, Show, ToDoc)

data SelectPetriConfig = SelectPetriConfig {
  adConfig :: AdConfig,
  -- | generate only activity diagrams with a corresponding Petri net
  -- having a total count of nodes within the given bounds
  countOfPetriNodesBounds :: !(Int, Maybe Int),
  maxInstances :: Maybe Integer,
  hideNodeNames :: Bool,
  hideBranchConditions :: Bool,
  hidePetriNodeLabels :: Bool,
  petriLayout :: [GraphvizCommand],
  -- | Whether highlighting on hover should be enabled
  petriSvgHighlighting :: Bool,
  numberOfWrongAnswers :: Int,
  numberOfModifications :: Int,
  modifyAtMid :: Bool,
  -- | Option to prevent auxiliary PetriNodes from occurring
  auxiliaryPetriNodeAbsent :: Maybe Bool,
  -- | Force presence or absence of new sink transitions for representing finals
  presenceOfSinkTransitionsForFinals :: Maybe Bool,
  -- | Avoid Activity Finals in concurrent flows to reduce confusion
  withActivityFinalInForkBlocks :: !(Maybe Bool),
  printSolution :: Bool,
  extraTexts :: [ExtraText]
}
  deriving (Generic, Read, Reader, Show, ToDoc)

pickRandomLayout :: (MonadRandom m) => SelectPetriConfig -> m GraphvizCommand
pickRandomLayout conf = oneOf (petriLayout conf)

defaultSelectPetriConfig :: SelectPetriConfig
defaultSelectPetriConfig = SelectPetriConfig {
  adConfig = defaultAdConfig
    { Config.activityFinalNodes = 0
    , Config.flowFinalNodes = 2
    },
  countOfPetriNodesBounds = (0, Nothing),
  maxInstances = Just 50,
  hideNodeNames = False,
  hideBranchConditions = False,
  hidePetriNodeLabels = False,
  petriLayout = [Dot],
  petriSvgHighlighting = False,
  numberOfWrongAnswers = 2,
  numberOfModifications = 3,
  modifyAtMid = True,
  auxiliaryPetriNodeAbsent = Nothing,
  presenceOfSinkTransitionsForFinals = Nothing,
  withActivityFinalInForkBlocks = Just False,
  printSolution = True,
  extraTexts = []
}

checkSelectPetriConfig :: SelectPetriConfig -> Maybe String
checkSelectPetriConfig conf =
  checkAdConfig (adConfig conf)
  <|> checkSelectPetriConfig' conf

checkSelectPetriConfig' :: SelectPetriConfig -> Maybe String
checkSelectPetriConfig' SelectPetriConfig {
    adConfig,
    countOfPetriNodesBounds,
    maxInstances,
    petriLayout,
    petriSvgHighlighting,
    numberOfWrongAnswers,
    numberOfModifications,
    auxiliaryPetriNodeAbsent,
    presenceOfSinkTransitionsForFinals,
    withActivityFinalInForkBlocks
  } = validateSelectPetriSpecific numberOfWrongAnswers numberOfModifications
    <|> (if petriSvgHighlighting then Just "petriSvgHighlighting is not really helpful for this task, so currently discouraged" else Nothing)
    <|> validatePetriConfig
          adConfig
          countOfPetriNodesBounds
          maxInstances
          petriLayout
          auxiliaryPetriNodeAbsent
          presenceOfSinkTransitionsForFinals
          withActivityFinalInForkBlocks

-- | Additional validation specific to SelectPetri configurations
validateSelectPetriSpecific
  :: Int  -- numberOfWrongAnswers
  -> Int  -- numberOfModifications
  -> Maybe String
validateSelectPetriSpecific numberOfWrongAnswers numberOfModifications
  | numberOfWrongAnswers < 1
    = Just "The parameter 'numberOfWrongAnswers' must be set to a positive value"
  | numberOfModifications < 1
    = Just "The parameter 'numberOfModifications' must be set to a positive value"
  | otherwise
    = Nothing

selectPetriAlloy :: SelectPetriConfig -> String
selectPetriAlloy SelectPetriConfig {
  adConfig,
  auxiliaryPetriNodeAbsent,
  presenceOfSinkTransitionsForFinals,
  withActivityFinalInForkBlocks
}
  = adConfigToAlloy modules predicates adConfig
  where
    activityFinalsExist = Just (Config.activityFinalNodes adConfig > 0)
    modules = modulePetriNet
    predicates =
          [i|
            #{f auxiliaryPetriNodeAbsent "auxiliaryPetriNodeAbsent"}
            #{f activityFinalsExist "activityFinalsExist"}
            #{f (not <$> presenceOfSinkTransitionsForFinals) "avoidAddingSinksForFinals"}
            #{f (not <$> withActivityFinalInForkBlocks) "noActivityFinalInForkBlocks"}
          |]
    f opt s =
          case opt of
            Just True -> s
            Just False -> [i| not #{s}|]
            Nothing -> ""

checkPetriInstance :: SelectPetriInstance -> SelectPetriConfig -> Maybe String
checkPetriInstance inst SelectPetriConfig {
    numberOfWrongAnswers
  }
  | M.size (M.filter (not . fst) $ petriNets inst) /= numberOfWrongAnswers
    = Just "Number of wrong nets found for given instance is unequal to numberOfWrongAnswers"
  | otherwise
    = Nothing

data SelectPetriSolution = SelectPetriSolution {
  matchingNet :: SimplePetriLike PetriKey,
  wrongNets :: [SimplePetriLike PetriKey]
} deriving (Show)

selectPetriNet
  :: (MonadRandom m)
  => Int
  -> Int
  -> Bool
  -> (Int, Maybe Int)
  -> UMLActivityDiagram
  -> m SelectPetriSolution
selectPetriNet numberOfWrongNets numberOfModifications modifyAtMid countOfPetriNodesBounds ad =
  selectPetriNetWithMatchingNet numberOfWrongNets numberOfModifications modifyAtMid countOfPetriNodesBounds ad (convertToPetriNet ad)

selectPetriNetWithMatchingNet
  :: (MonadRandom m)
  => Int
  -> Int
  -> Bool
  -> (Int, Maybe Int)
  -> UMLActivityDiagram
  -> SimplePetriLike PetriKey
  -> m SelectPetriSolution
selectPetriNetWithMatchingNet numberOfWrongNets numberOfModifications modifyAtMid countOfPetriNodesBounds ad matchingNet = do
  wrongNets <- loopM (\xs -> do
      modAd <- modifyAd ad numberOfModifications modifyAtMid
      let petri = convertToPetriNet modAd
      if not (checkPetriNodeCount countOfPetriNodesBounds petri)
         || any (isPetriIsomorphic petri) (matchingNet:xs)
        then return $ Left xs
      else
        if length (petri:xs) < numberOfWrongNets
          then return $ Left (petri:xs)
        else return $ Right (petri:xs)
    ) []
  return SelectPetriSolution {
    matchingNet = matchingNet,
    wrongNets = wrongNets
  }

modifyAd
  :: (MonadRandom m)
  => UMLActivityDiagram
  -> Int
  -> Bool
  -> m UMLActivityDiagram
modifyAd diag numberOfModifications modifyAtMid = do
  let ns = distToStartNode diag
      filteredNodes = filter (\(x,_) ->
        not (isInitialNode x) &&
        not (isActivityFinalNode x) &&
        not (isFlowFinalNode x)) ns
      weightFunc =
        if modifyAtMid then weightBySquaredDev filteredNodes
        else const (1.0 :: Double)
      weightedNodes = map (second weightFunc) filteredNodes
  shuffledNodes <- weightedShuffle weightedNodes
  let toBeModified = take numberOfModifications $ reverse shuffledNodes
      swappedNodes = map
        (\x -> if x `elem` toBeModified then swapPetriNode x else x)
        $ nodes diag
  return UMLActivityDiagram {nodes=swappedNodes, connections=connections diag}

-- Swap nodes translated to places to nodes translated to transitions and vice versa
swapPetriNode :: AdNode -> AdNode
swapPetriNode node =
  case node of
    AdActionNode {label, name} -> AdObjectNode {label=label, name=name}
    AdObjectNode {label, name} -> AdActionNode {label=label, name=name}
    AdDecisionNode {label} -> AdForkNode {label}
    AdForkNode {label} -> AdDecisionNode {label}
    AdMergeNode {label} -> AdJoinNode {label}
    AdJoinNode {label} -> AdMergeNode {label}
    _ -> node

distToStartNode :: UMLActivityDiagram -> [(AdNode, Int)]
distToStartNode diag =
  let startNode = head $ map Ad.label $ filter isInitialNode $ nodes diag
      grNodes = map (\x -> (Ad.label x, x)) $ nodes diag
      grEdges = map (\x -> (from x, to x, guard x)) $ connections diag
      graph = mkGraph grNodes grEdges :: Gr AdNode String
  in map (\(x,y) -> (fromJust $ lab graph x, y)) $ level startNode graph

weightBySquaredDev :: (Real w) => [(a, w)] -> w -> Double
weightBySquaredDev xs w = square (realToFrac w - avg) + epsilon
  where
    epsilon = 0.1 -- Small constant to avoid 0-weights
    square x = x * x
    avg = realToFrac (sum (map snd xs)) / genericLength xs

selectPetriTask
  :: (
    MonadCache m,
    MonadDiagrams m,
    MonadGraphviz m,
    MonadPlantUml m,
    MonadThrow m,
    MonadWriteFile m,
    OutputCapable m
    )
  => Bool
  -> FilePath
  -> SelectPetriInstance
  -> LangM m
selectPetriTask showInputHelp path task = do
  let mapping = M.map snd $ petriNets task
  paragraph $ translate $ do
    english "Consider the following activity diagram:"
    german "Betrachten Sie folgendes Aktivitätsdiagramm:"
  image $=<< drawAdToFile path (plantUMLConf task) $ activityDiagram task
  let drawSetting = petriDrawConf task
  paragraph $ translate $ do
    english "Consider the following Petri nets:"
    german "Betrachten Sie die folgenden Petrinetze:"
  images show id
    $=<< for
      mapping
      (\c -> cacheNet path (mapNet (show . PK.label) c) drawSetting)
  paragraph $ do
   translate $ do
    english [i|Which of these Petri nets is the translation of the given activity diagram?
    |]
    german [i|Welches dieser Petrinetze ist die Übersetzung des gegebenen Aktivitätsdiagramms?
    |]
   when showInputHelp $ translate $ do
    english [i|
State your answer by giving a number indicating the matching Petri net.|]
    german [i|
Geben Sie Ihre Antwort als Zahl an, welche das passende Petrinetz repräsentiert.|]
   pure ()

  when showInputHelp $ paragraph $ do
    translate $ do
      english [i|For example,|]
      german [i|Zum Beispiel würde|]
    code "2"
    translate $ do
      english [i|would indicate that Petri net 2 is the matching Petri net.|]
      german  [i|bedeuten, dass Petrinetz 2 das passende Petrinetz ist.|]
    pure ()

  when (withSvgHighlighting drawSetting) $ hoveringInformationOnlyPetri True

  extra $ addTexts task

  pure ()

selectPetriSolutionToMap
  :: (MonadRandom m)
  => SelectPetriSolution
  -> m (Map Int (Bool, SimplePetriLike PetriKey))
selectPetriSolutionToMap sol = do
  let xs = (True, matchingNet sol) : map (False, ) (wrongNets sol)
  solution <- shuffleM xs
  return $ M.fromList $ zip [1..] solution

selectPetriSyntax
  :: OutputCapable m
  => SelectPetriInstance
  -> Int
  -> LangM m
selectPetriSyntax task sub = addPretext $ do
  let options = M.keys $ petriNets task
  singleChoiceSyntax False options sub

selectPetriEvaluation
  :: (
    Alternative m,
    MonadCache m,
    MonadDiagrams m,
    MonadGraphviz m,
    MonadPlantUml m,
    MonadThrow m,
    MonadWriteFile m,
    OutputCapable m
    )
  => FilePath
  -> SelectPetriInstance
  -> Int
  -> LangM m
selectPetriEvaluation path task n = do
  let as = translations $ do
        english "Petri net"
        german "Petrinetz"
      solMap = petriNets task
      (solution, _) = head $ M.toList $ M.map snd $ M.filter fst solMap
      maybeSolutionString =
        if showSolution task
        then Just . (DefiniteArticle,) $ show solution
        else Nothing
  reRefuseLangM (singleChoice as maybeSolutionString solution n) $ do
    when (showSolution task) $ do

      when (suppressNodeNames $ plantUMLConf task) $ paragraph $ do
        translate $ do
          english "Equipped with node names, the given activity diagram looks as follows:"
          german "Mit Knotennamen versehen, sieht das gegebene Aktivitätsdiagramm wie folgt aus:"

        let alteredConfig = (plantUMLConf task) { suppressNodeNames = False }
        image $=<< drawAdToFile (path ++ "feedback") alteredConfig
          $ activityDiagram task
        pure ()

      let (_, correctNet) = fromJust $ find fst $ petriNets task
      unless (withPlaceNames $ petriDrawConf task) $ paragraph $ do
        translate $ do
          english "The Petri net (including node labels) obtained by translation looks as follows:"
          german "Das durch Übersetzung erhaltene Petrinetz (inklusive Knotenbeschriftungen) sieht wie folgt aus:"

        let drawSetting = (petriDrawConf task)
              { withPlaceNames = True
              , withTransitionNames = True
              , withSvgHighlighting = True
              }
        image $=<< cacheNet path (mapNet (show . PK.label) correctNet) drawSetting
        pure ()

      paragraph $ translate $ do
        english "The mapping of elements from the activity diagram to nodes from the Petri net is as follows."
        german "Die Zuordnung von Elementen aus dem Aktivitätsdiagramm zu Knoten aus dem Petrinetz ist wie folgt."

      paragraph $ text ""

      let MatchPetriSolution{..} = mapTypesToLabels correctNet

      paragraph $ do
        translate $ do
          english "Action nodes:"
          german "Aktionsknoten:"
        code $ show actionNodes
        pure ()

      paragraph $ do
        translate $ do
          english "Object nodes:"
          german "Objektknoten:"
        code $ show objectNodes
        pure ()

      paragraph $ do
        translate $ do
          english "Decision nodes:"
          german "Verzweigungsknoten:"
        code $ show decisionNodes
        pure ()

      paragraph $ do
        translate $ do
          english "Merge nodes:"
          german "Verbindungsknoten:"
        code $ show mergeNodes
        pure ()

      paragraph $ do
        translate $ do
          english "Forks:"
          german "Gabelungen:"
        code $ show forks
        pure ()

      paragraph $ do
        translate $ do
          english "Joins:"
          german "Vereinigungen:"
        code $ show joins
        pure ()

      paragraph $ do
        translate $ do
          english "Initial nodes:"
          german "Startknoten:"
        code $ show initialNodes
        pure ()

      paragraph $ do
        translate $ do
          english "Activity final nodes:"
          german "Aktivitätsenden:"
        code $ show activityFinalNodes
        pure ()

      paragraph $ do
        translate $ do
          english "Flow final nodes:"
          german "Flussenden:"
        code $ show flowFinalNodes
        pure ()

      paragraph $ do
        translate $ do
          english "Auxiliary places / transitions:"
          german "Hilfsstellen und -transitionen:"
        code $ show auxiliaryPetriNodes
        pure ()

      pure ()

selectPetriSolution
  :: SelectPetriInstance
  -> Int
selectPetriSolution = head . M.keys . M.filter fst . petriNets

selectPetri
  :: (MonadAlloy m, MonadCatch m, MonadDiagrams m, MonadGraphviz m)
  => SelectPetriConfig
  -> Int
  -> Int
  -> m SelectPetriInstance
selectPetri config segment seed = do
  let g = mkStdGen $ (segment +) $ 4 * seed
  evalRandT (getSelectPetriTask config) g

getSelectPetriTask
  :: (MonadAlloy m, MonadCatch m, MonadDiagrams m, MonadGraphviz m, RandomGen g)
  => SelectPetriConfig
  -> RandT g m SelectPetriInstance
getSelectPetriTask config = do
  instances <- lift $ getInstances
    (maxInstances config)
    Nothing
    $ selectPetriAlloy config
  randomInstances <- shuffleM instances >>= mapM (lift . parseInstance)
  layout <- pickRandomLayout config
  let plantUMLConf = PlantUmlConfig {
        suppressNodeNames = hideNodeNames config,
        suppressBranchConditions = hideBranchConditions config
      }
      petriDrawConf = DrawSettings {
        withPlaceNames = not $ hidePetriNodeLabels config,
        withSvgHighlighting = petriSvgHighlighting config,
        withTransitionNames = not $ hidePetriNodeLabels config,
        with1Weights = False,
        withGraphvizCommand = layout
      }
  maybeInstance <- firstJustM (\inst -> do
      ad <- snd <$> shuffleAdNames inst
      let petriNet = convertToPetriNet @PetriLike @SimpleNode ad
      if not (checkPetriNodeCount (countOfPetriNodesBounds config) petriNet)
        then return Nothing
        else do
          sol <- selectPetriNetWithMatchingNet
            (numberOfWrongAnswers config)
            (numberOfModifications config)
            (modifyAtMid config)
            (countOfPetriNodesBounds config)
            ad
            petriNet
          p <- fmap snd $ shufflePetri $ matchingNet sol
          ps <- mapM (fmap snd . shufflePetri) $ wrongNets sol
          petriNets <- selectPetriSolutionToMap
            $ SelectPetriSolution {matchingNet=p, wrongNets=ps}
          let petriInst = SelectPetriInstance {
                activityDiagram=ad,
                plantUMLConf=plantUMLConf,
                petriDrawConf=petriDrawConf,
                petriNets = petriNets,
                showSolution = printSolution config,
                addTexts = extraTexts config
              }
          case checkPetriInstance petriInst config of
            Just _ -> return Nothing
            Nothing -> do
              allDrawable <- lift $ allM
                (\net -> isNetDrawable (mapNet (show . PK.label) net) petriDrawConf)
                (p : ps)
              if not allDrawable
                then return Nothing
                else do
                  let feedbackDrawSettings = petriDrawConf {
                        withPlaceNames = True,
                        withTransitionNames = True
                      }
                  feedbackDrawable <- lift $
                    if hidePetriNodeLabels config
                      then isNetDrawable (mapNet (show . PK.label) p) feedbackDrawSettings
                      else return True
                  if not feedbackDrawable
                    then return Nothing
                    else return $ Just petriInst
    ) randomInstances
  case maybeInstance of
    Just x -> return x
    Nothing -> lift $ throwM NoInstanceAvailable

defaultSelectPetriInstance :: SelectPetriInstance
defaultSelectPetriInstance = SelectPetriInstance {
  activityDiagram = UMLActivityDiagram {
    nodes = [
      AdActionNode {label = 1, name = "A"},
      AdActionNode {label = 2, name = "C"},
      AdActionNode {label = 3, name = "E"},
      AdActionNode {label = 4, name = "D"},
      AdObjectNode {label = 5, name = "B"},
      AdDecisionNode {label = 6},
      AdMergeNode {label = 7},
      AdForkNode {label = 8},
      AdJoinNode {label = 9},
      AdFlowFinalNode {label = 10},
      AdFlowFinalNode {label = 11},
      AdInitialNode {label = 12}
    ],
    connections = [
      AdConnection {from = 1, to = 9, guard = ""},
      AdConnection {from = 2, to = 11, guard = ""},
      AdConnection {from = 3, to = 1, guard = ""},
      AdConnection {from = 4, to = 6, guard = ""},
      AdConnection {from = 5, to = 9, guard = ""},
      AdConnection {from = 6, to = 7, guard = "a"},
      AdConnection {from = 6, to = 10, guard = "b"},
      AdConnection {from = 7, to = 4, guard = ""},
      AdConnection {from = 8, to = 3, guard = ""},
      AdConnection {from = 8, to = 5, guard = ""},
      AdConnection {from = 8, to = 7, guard = ""},
      AdConnection {from = 9, to = 2, guard = ""},
      AdConnection {from = 12, to = 8, guard = ""}
    ]
  },
  plantUMLConf = PlantUmlConfig {
    suppressNodeNames = False,
    suppressBranchConditions = False
  },
  petriDrawConf = DrawSettings {
    withPlaceNames = True,
    withSvgHighlighting = False,
    withTransitionNames = True,
    with1Weights = False,
    withGraphvizCommand = Dot
  },
  petriNets = M.fromList [
    (1,(False, PetriLike {
      allNodes = M.fromList [
        (NormalPetriNode {label = 1, sourceNode = AdForkNode {label = 8}},
        SimpleTransition {
          flowOut = M.fromList [
            (AuxiliaryPetriNode {label = 3},1),
            (AuxiliaryPetriNode {label = 4},1),
            (NormalPetriNode {label = 11, sourceNode = AdObjectNode {label = 5, name = "B"}},1)]}),
        (NormalPetriNode {label = 2, sourceNode = AdJoinNode {label = 7}},
        SimpleTransition {
          flowOut = M.fromList [(AuxiliaryPetriNode {label = 8},1)]}),
        (AuxiliaryPetriNode {label = 3},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(NormalPetriNode {label = 2, sourceNode = AdJoinNode {label = 7}},1)]}),
        (AuxiliaryPetriNode {label = 4},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(NormalPetriNode {label = 15, sourceNode = AdActionNode {label = 3, name = "E"}},1)]}),
        (NormalPetriNode {label = 5, sourceNode = AdDecisionNode {label = 6}},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [
            (NormalPetriNode {label = 2, sourceNode = AdJoinNode {label = 7}},1),
            (FinalPetriNode {label = 12, sourceNode = AdFlowFinalNode {label = 10}},1)]}),
        (NormalPetriNode {label = 6, sourceNode = AdInitialNode {label = 12}},
        SimplePlace {
          initial = 1,
          flowOut = M.fromList [(NormalPetriNode {label = 1, sourceNode = AdForkNode {label = 8}},1)]}),
        (AuxiliaryPetriNode {label = 7},
        SimpleTransition {
          flowOut = M.fromList [(NormalPetriNode {label = 13, sourceNode = AdMergeNode {label = 9}},1)]}),
        (AuxiliaryPetriNode {label = 8},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(NormalPetriNode {label = 16, sourceNode = AdActionNode {label = 4, name = "D"}},1)]}),
        (AuxiliaryPetriNode {label = 9},
        SimpleTransition {
          flowOut = M.fromList [(NormalPetriNode {label = 13, sourceNode = AdMergeNode {label = 9}},1)]}),
        (NormalPetriNode {label = 10, sourceNode = AdActionNode {label = 2, name = "C"}},
        SimpleTransition {
          flowOut = M.empty}),
        (NormalPetriNode {label = 11, sourceNode = AdObjectNode {label = 5, name = "B"}},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(AuxiliaryPetriNode {label = 9},1)]}),
        (FinalPetriNode {label = 12, sourceNode = AdFlowFinalNode {label = 10}},
        SimpleTransition {
          flowOut = M.empty}),
        (NormalPetriNode {label = 13, sourceNode = AdMergeNode {label = 9}},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(NormalPetriNode {label = 10, sourceNode = AdActionNode {label = 2, name = "C"}},1)]}),
        (NormalPetriNode {label = 14, sourceNode = AdObjectNode {label = 1, name = "A"}},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(AuxiliaryPetriNode {label = 7},1)]}),
        (NormalPetriNode {label = 15, sourceNode = AdActionNode {label = 3, name = "E"}},
        SimpleTransition {
          flowOut = M.fromList [(NormalPetriNode {label = 14, sourceNode = AdObjectNode {label = 1, name = "A"}},1)]}),
        (NormalPetriNode {label = 16, sourceNode = AdActionNode {label = 4, name = "D"}},
        SimpleTransition {
          flowOut = M.fromList [(NormalPetriNode {label = 5, sourceNode = AdDecisionNode {label = 6}},1)]})
      ]
    })),
    (2,(False, PetriLike {
      allNodes = M.fromList [
        (NormalPetriNode {label = 1, sourceNode = AdActionNode {label = 5, name = "B"}},
        SimpleTransition {
          flowOut = M.fromList [(AuxiliaryPetriNode {label = 17},1)]}),
        (NormalPetriNode {label = 2, sourceNode = AdObjectNode {label = 4, name = "D"}},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(AuxiliaryPetriNode {label = 18},1)]}),
        (AuxiliaryPetriNode {label = 3},
        SimpleTransition {
          flowOut = M.fromList [(NormalPetriNode {label = 16, sourceNode = AdMergeNode {label = 7}},1)]}),
        (NormalPetriNode {label = 4, sourceNode = AdForkNode {label = 8}},
        SimpleTransition {
          flowOut = M.fromList [
            (NormalPetriNode {label = 13, sourceNode = AdObjectNode {label = 3, name = "E"}},1),
            (AuxiliaryPetriNode {label = 14},1),
            (NormalPetriNode {label = 16, sourceNode = AdMergeNode {label = 7}},1)]}),
        (AuxiliaryPetriNode {label = 5},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(NormalPetriNode {label = 9, sourceNode = AdJoinNode {label = 9}},1)]}),
        (AuxiliaryPetriNode {label = 6},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(NormalPetriNode {label = 11, sourceNode = AdActionNode {label = 2, name = "C"}},1)]}),
        (NormalPetriNode {label = 7, sourceNode = AdInitialNode {label = 12}},
        SimplePlace {
          initial = 1,
          flowOut = M.fromList [(NormalPetriNode {label = 4, sourceNode = AdForkNode {label = 8}},1)]}),
        (NormalPetriNode {label = 8, sourceNode = AdDecisionNode {label = 6}},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [
            (AuxiliaryPetriNode {label = 3},1),
            (FinalPetriNode {label = 10, sourceNode = AdFlowFinalNode {label = 10}},1)]}),
        (NormalPetriNode {label = 9, sourceNode = AdJoinNode {label = 9}},
        SimpleTransition {
          flowOut = M.fromList [(AuxiliaryPetriNode {label = 6},1)]}),
        (FinalPetriNode {label = 10, sourceNode = AdFlowFinalNode {label = 10}},
        SimpleTransition {
          flowOut = M.empty}),
        (NormalPetriNode {label = 11, sourceNode = AdActionNode {label = 2, name = "C"}},
        SimpleTransition {
          flowOut = M.empty}),
        (AuxiliaryPetriNode {label = 12},
        SimpleTransition {
          flowOut = M.fromList [(NormalPetriNode {label = 2, sourceNode = AdObjectNode {label = 4, name = "D"}},1)]}),
        (NormalPetriNode {label = 13, sourceNode = AdObjectNode {label = 3, name = "E"}},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(NormalPetriNode {label = 15, sourceNode = AdActionNode {label = 1, name = "A"}},1)]}),
        (AuxiliaryPetriNode {label = 14},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(NormalPetriNode {label = 1, sourceNode = AdActionNode {label = 5, name = "B"}},1)]}),
        (NormalPetriNode {label = 15, sourceNode = AdActionNode {label = 1, name = "A"}},
        SimpleTransition {
          flowOut = M.fromList [(AuxiliaryPetriNode {label = 5},1)]}),
        (NormalPetriNode {label = 16, sourceNode = AdMergeNode {label = 7}},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(AuxiliaryPetriNode {label = 12},1)]}),
        (AuxiliaryPetriNode {label = 17},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(NormalPetriNode {label = 9, sourceNode = AdJoinNode {label = 9}},1)]}),
        (AuxiliaryPetriNode {label = 18},
        SimpleTransition {
          flowOut = M.fromList [(NormalPetriNode {label = 8, sourceNode = AdDecisionNode {label = 6}},1)]})
      ]
    })),
    (3,(True, PetriLike {
      allNodes = M.fromList [
        (NormalPetriNode {label = 1, sourceNode = AdActionNode {label = 1, name = "A"}},
        SimpleTransition {
          flowOut = M.fromList [(AuxiliaryPetriNode {label = 15},1)]}),
        (NormalPetriNode {label = 2, sourceNode = AdActionNode {label = 3, name = "E"}},
        SimpleTransition {
          flowOut = M.fromList [(AuxiliaryPetriNode {label = 8},1)]}),
        (NormalPetriNode {label = 3, sourceNode = AdObjectNode {label = 5, name = "B"}},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(NormalPetriNode {label = 14, sourceNode = AdJoinNode {label = 9}},1)]}),
        (AuxiliaryPetriNode {label = 4},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(NormalPetriNode {label = 2, sourceNode = AdActionNode {label = 3, name = "E"}},1)]}),
        (NormalPetriNode {label = 5, sourceNode = AdForkNode {label = 8}},
        SimpleTransition {
          flowOut = M.fromList [
            (NormalPetriNode {label = 3, sourceNode = AdObjectNode {label = 5, name = "B"}},1),
            (AuxiliaryPetriNode {label = 4},1),
            (NormalPetriNode {label = 13, sourceNode = AdMergeNode {label = 7}},1)]}),
        (AuxiliaryPetriNode {label = 6},
        SimpleTransition {
          flowOut = M.fromList [(NormalPetriNode {label = 13, sourceNode = AdMergeNode {label = 7}},1)]}),
        (NormalPetriNode {label = 7, sourceNode = AdDecisionNode {label = 6}},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [
            (AuxiliaryPetriNode {label = 6},1),
            (FinalPetriNode {label = 9, sourceNode = AdFlowFinalNode {label = 10}},1)]}),
        (AuxiliaryPetriNode {label = 8},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(NormalPetriNode {label = 1, sourceNode = AdActionNode {label = 1, name = "A"}},1)]}),
        (FinalPetriNode {label = 9, sourceNode = AdFlowFinalNode {label = 10}},
        SimpleTransition {
          flowOut = M.empty}),
        (AuxiliaryPetriNode {label = 10},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(NormalPetriNode {label = 12, sourceNode = AdActionNode {label = 2, name = "C"}},1)]}),
        (NormalPetriNode {label = 11, sourceNode = AdActionNode {label = 4, name = "D"}},
        SimpleTransition {
          flowOut = M.fromList [(NormalPetriNode {label = 7, sourceNode = AdDecisionNode {label = 6}},1)]}),
        (NormalPetriNode {label = 12, sourceNode = AdActionNode {label = 2, name = "C"}},
        SimpleTransition {
          flowOut = M.empty}),
        (NormalPetriNode {label = 13, sourceNode = AdMergeNode {label = 7}},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(NormalPetriNode {label = 11, sourceNode = AdActionNode {label = 4, name = "D"}},1)]}),
        (NormalPetriNode {label = 14, sourceNode = AdJoinNode {label = 9}},
        SimpleTransition {
          flowOut = M.fromList [(AuxiliaryPetriNode {label = 10},1)]}),
        (AuxiliaryPetriNode {label = 15},
        SimplePlace {
          initial = 0,
          flowOut = M.fromList [(NormalPetriNode {label = 14, sourceNode = AdJoinNode {label = 9}},1)]}),
        (NormalPetriNode {label = 16, sourceNode = AdInitialNode {label = 12}},
        SimplePlace {
          initial = 1,
          flowOut = M.fromList [(NormalPetriNode {label = 5, sourceNode = AdForkNode {label = 8}},1)]})
      ]
    }))
  ],
  showSolution = True,
  addTexts = []
}
