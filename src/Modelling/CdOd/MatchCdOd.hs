{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NondecreasingIndentation #-}
{-# LANGUAGE PatternGuards #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}
module Modelling.CdOd.MatchCdOd (
  MatchCdOdConfig (..),
  MatchCdOdInstance (..),
  MatchCdOdTaskTextElement (..),
  OdDistributionConfig (..),
  checkMatchCdOdConfig,
  checkMatchCdOdInstance,
  defaultMatchCdOdConfig,
  defaultMatchCdOdInstance,
  defaultMatchCdOdTaskText,
  getMatchCdOdTask,
  getODInstances,
  matchCdOd,
  matchCdOdEvaluation,
  matchCdOdSyntax,
  matchCdOdTask,
  matchingToSolution,
  matchingShow,
  toMatching,
  takeRandomInstances,
  ) where

import qualified Modelling.CdOd.CdAndChanges.Transform as Changes (transform)

import qualified Data.Bimap                       as BM (fromList, insert)
import qualified Data.Map                         as M (
  empty,
  elems,
  filter,
  foldrWithKey,
  fromAscList,
  fromList,
  insertWith,
  keys,
  lookup,
  size,
  toList,
  traverseWithKey,
  )

import Autolib.Hash                     (Hashable)
import Autolib.Reader                   (Reader)
import Autolib.ToDoc                    (ToDoc)
import Capabilities.Alloy               (MonadAlloy, getInstances)
import Capabilities.Cache               (MonadCache)
import Capabilities.Diagrams            (MonadDiagrams)
import Capabilities.Graphviz            (MonadGraphviz)
import Modelling.Auxiliary.Common (
  Randomise (randomise),
  RandomiseLayout (randomiseLayout),
  RandomiseNames (hasRandomisableNames, randomiseNames),
  )
import Modelling.Auxiliary.Output (
  addPretext,
  directionsAdvice,
  hoveringInformation,
  simplifiedInformation,
  uniform,
  )
import Modelling.Auxiliary.Shuffle.All  (shuffleEverything)
import Modelling.CdOd.CD2Alloy.Transform (
  LinguisticReuse (None),
  combineParts,
  createRunCommand,
  mergeParts,
  transform,
  )
import Modelling.CdOd.CdAndChanges.Instance (
  GenericClassDiagramInstance (..),
  fromInstanceWithNameOverlap,
  nameClassDiagramInstance,
  validChangeClassDiagram,
  )
import Modelling.CdOd.Auxiliary.Util (
  alloyInstanceToOd,
  )
import Modelling.CdOd.Output            (cacheCd, cacheOd)
import Modelling.CdOd.Phrasing          (numberWords)
import Modelling.CdOd.Types (
  Cd,
  CdConstraints (..),
  CdDrawSettings (..),
  CdMutation (..),
  ClassConfig (..),
  ClassDiagram (..),
  LimitedLinking (..),
  Link (..),
  Object (..),
  ObjectConfig (..),
  ObjectDiagram (..),
  ObjectProperties (..),
  Od,
  OmittedDefaultMultiplicities (..),
  Relationship (..),
  RelationshipMutation (ChangeKind),
  allCdMutations,
  allowNothing,
  anonymiseObjects,
  associationNames,
  checkCdConstraints,
  checkCdDrawSettings,
  checkCdMutations,
  checkClassConfigAndObjectProperties,
  checkClassConfigWithProperties,
  checkObjectDiagram,
  checkObjectProperties,
  checkOmittedDefaultMultiplicities,
  classNames,
  defaultCdConstraints,
  defaultOmittedDefaultMultiplicities,
  defaultProperties,
  fromClassDiagram,
  isObjectDiagramRandomisable,
  linkLabels,
  relationshipName,
  renameClassesAndRelationships,
  renameObjectsWithClassesAndLinksInOd,
  shuffleCdNames,
  shuffleClassAndConnectionOrder,
  shuffleObjectAndLinkOrder,
  )
import Modelling.Types (
  Letters (Letters, lettersList),
  showLetters,
  )

import Control.Applicative              (Alternative ((<|>)))
import Control.Exception                (Exception)
import Control.Monad                    ((<=<), unless, when)
import Control.Monad.Catch              (MonadCatch, MonadThrow, throwM)
import Control.Monad.Trans.Class (lift)
#if __GLASGOW_HASKELL__ < 808
import Control.Monad.Fail               (MonadFail)
#endif
import Control.OutputCapable.Blocks (
  ArticleToUse (DefiniteArticle),
  ExtraText,
  GenericOutputCapable (..),
  LangM,
  OutputCapable,
  Rated,
  ($=<<),
  english,
  extra,
  german,
  image,
  multipleChoice,
  paragraph,
  reRefuse,
  translate,
  translations,
  Language (English, German),
  )
import Control.OutputCapable.Blocks.Generic.Type (
  GenericOutput (Code, Paragraph, Special, Translated),
  )
import Control.OutputCapable.Blocks.Type (
  Output,
  SpecialOutput,
  specialToOutputCapable,
  toOutputCapable,
  )
import Control.Monad.Random (
  MonadRandom,
  evalRandT,
  mkStdGen,
  )
import Control.Monad.Trans.Random (RandT)
import System.Random (RandomGen)
import Data.Bifunctor                   (Bifunctor (second))
import Data.Bitraversable               (bimapM)
import Data.Containers.ListUtils        (nubOrd)
import Data.GraphViz                    (DirType (Forward))
import Data.List                        ((\\), intercalate, singleton, sort)
import Data.Map                         (Map)
import Data.Maybe                       (fromJust, isJust, listToMaybe, mapMaybe, fromMaybe)
import Data.Ratio                       ((%))
import Data.String.Interpolate          (iii)
import GHC.Generics                     (Generic)
import Language.Alloy.Call              (AlloyInstance)
import System.Random.Shuffle            (shuffleM)

instance Exception MatchCdOdException

data MatchCdOdException = InvalidMatchCdOdInstance
  deriving Show

data MatchCdOdInstance
  = MatchCdOdInstance {
    cdDrawSettings :: !CdDrawSettings,
    diagrams       :: Map Int Cd,
    hiddenReferenceCd :: Maybe Cd,
    instances      :: Map Char ([Int], Od),
    showSolution   :: !Bool,
    taskText       :: !MatchCdOdTaskText,
    addTexts       :: [ExtraText]
  } deriving (Eq, Generic, Hashable, Read, Reader, Show, ToDoc)

data OdDistributionConfig =
  OdDistributionConfig {
    objectDiagramCount :: Int,
    maxPerJustEachCd :: Int,
    maxSharedBetweenBothCds :: Int,
    maxNoCd :: Int
  } deriving (Eq, Generic, Hashable, Read, Reader, Show, ToDoc)

data MatchCdOdConfig
  = MatchCdOdConfig {
    allowedCdMutations :: ![CdMutation],
    cdConstraints    :: !CdConstraints,
    classConfig      :: ClassConfig,
    maxInstances     :: Maybe Integer,
    odDistribution   :: OdDistributionConfig,
    objectConfig     :: ObjectConfig,
    objectProperties :: ObjectProperties,
    omittedDefaultMultiplicities :: OmittedDefaultMultiplicities,
    printSolution    :: Bool,
    timeout          :: Maybe Int,
    withNonTrivialInheritance :: Maybe Bool,
    extraTexts       :: [ExtraText]
  } deriving (Generic, Read, Reader, Show, ToDoc)

defaultMatchCdOdConfig :: MatchCdOdConfig
defaultMatchCdOdConfig
  = MatchCdOdConfig {
    allowedCdMutations = allCdMutations,
    cdConstraints = defaultCdConstraints,
    classConfig  = ClassConfig {
        classLimits        = (4, 4),
        aggregationLimits  = (1, Just 2),
        associationLimits  = (0, Just 1),
        compositionLimits  = (1, Just 1),
        inheritanceLimits  = (1, Just 2),
        relationshipLimits = (3, Just 4)
      },
    maxInstances     = Just 2000,
    objectConfig = ObjectConfig {
      linkLimits           = (4, Just 10),
      linksPerObjectLimits = (0, Just 4),
      objectLimits         = (2, 4)
      },
    objectProperties = ObjectProperties {
      anonymousObjectProportion = 1 % 3,
      completelyInhabited = Nothing,
      hasLimitedIsolatedObjects = True,
      hasSelfLoops = Nothing,
      usesEveryRelationshipName = Nothing
      },
    odDistribution = OdDistributionConfig {
      objectDiagramCount = 5,
      maxPerJustEachCd = 2,
      maxSharedBetweenBothCds = 2,
      maxNoCd = 2
      },
    omittedDefaultMultiplicities = defaultOmittedDefaultMultiplicities,
    printSolution    = True,
    timeout          = Nothing,
    withNonTrivialInheritance = Just True,
    extraTexts       = []
  }

toMatching :: [Int] -> Map Char [Int] -> Map (Int, Char) Bool
toMatching cds m =
  M.fromList [((cd, od), cd `elem` cdList) | cd <- cds, (od, cdList) <- M.toList m]

-- | Reconstruct grouped letter solutions from a pairwise matching map.
matchingToSolution :: Map (Int, Char) Bool -> [(Int, Letters)]
matchingToSolution =
  M.toList
  . fmap Letters
  . M.foldrWithKey
      (\(cd, od) doesMatch ->
        M.insertWith (++) cd [od | doesMatch])
      M.empty

checkOdDistributionConfig :: Maybe Integer -> OdDistributionConfig -> Maybe String
checkOdDistributionConfig maxInstances OdDistributionConfig {..}
  | objectDiagramCount < 2
  = Just [iii|
    The number of given object diagrams must be at least 2.
    |]
  | objectDiagramCount <= maximumOfDistributions
  = Just [iii|
    'maxPerJustEachCd', 'maxSharedBetweenBothCds' and 'maxNoCd' must each be
    less than 'objectDiagramCount'.
    |]
  | objectDiagramCount > 2 * maxPerJustEachCd + maxSharedBetweenBothCds + maxNoCd
  = Just [iii|
    'objectDiagramCount' must be less than or equal to 2 * 'maxPerJustEachCd' + 'maxSharedBetweenBothCds' + 'maxNoCd'.
    |]
  | any (< 0) [maxPerJustEachCd, maxSharedBetweenBothCds, maxNoCd]
  = Just [iii|
    'maxPerJustEachCd', 'maxSharedBetweenBothCds' and 'maxNoCd' must each be
    greater than or equal to 0.
    |]
  | maybe False
      (fromIntegral maximumOfDistributions >)
      maxInstances
  = Just [iii|
    'maxPerJustEachCd', 'maxSharedBetweenBothCds' and 'maxNoCd' must be less than or equal to 'maxInstances'.
    |]
  | maxPerJustEachCd == 0 && maxSharedBetweenBothCds == 0
  = Just [iii|
    Having no object diagrams that conform to the class diagrams makes no sense.
    'maxPerJustEachCd + maxSharedBetweenBothCds' must be at least 1.
    |]
  | maxPerJustEachCd == 0 && maxNoCd == 0
  = Just [iii|
    Do not expect all object diagrams to conform to both class diagrams.
    'maxPerJustEachCd + maxNoCd' must be at least 1.
    |]
  | otherwise
  = Nothing
  where
    maximumOfDistributions = maximum [maxPerJustEachCd, maxSharedBetweenBothCds, maxNoCd]

checkMatchCdOdConfig :: MatchCdOdConfig -> Maybe String
checkMatchCdOdConfig MatchCdOdConfig {..}
  | Just True <- hasSelfLoops objectProperties
  = Just [iii|
    Enforcing self-loops in all object diagrams is not supported.
    You might want to change 'hasSelfLoops' to 'Nothing' in order
    to have self-loops (by chance) in some (or even all) of the object diagrams.
    |]
  | isJust (usesEveryRelationshipName objectProperties)
  , any
    (`elem` allowedCdMutations)
    [AddRelationship, RemoveRelationship, MutateRelationship ChangeKind]
  = Just [iii|
    Setting 'usesEveryRelationshipName' to anything but 'Nothing' is not
    supported, if relationship names are not forcibly the same across all
    class diagrams, i.e. if 'allowedCdMutations' include any of
    'AddRelationship', 'RemoveRelationship' or 'MutateRelationship ChangeKind'.
    |]
  | isJust (anyCompositionCyclesInvolveInheritances cdConstraints)
  = Just [iii|
    Setting anyCompositionCyclesInvolveInheritances to True or False
    makes no sense for this task type,
    as only valid class diagrams (i.e. without composition cycles)
    are generated.
    |]
  | otherwise
  = checkClassConfigWithProperties classConfig defaultProperties
  <|> checkCdConstraints classConfig allowNothing cdConstraints
  <|> checkCdMutations allowedCdMutations
  <|> checkOdDistributionConfig maxInstances odDistribution
  <|> checkObjectProperties objectProperties
  <|> checkClassConfigAndObjectProperties classConfig objectProperties
  <|> checkOmittedDefaultMultiplicities omittedDefaultMultiplicities

checkMatchCdOdInstance :: MatchCdOdInstance -> Maybe String
checkMatchCdOdInstance MatchCdOdInstance {..}
  | not $ printNames cdDrawSettings
  = Just [iii|printNames has to be set to True for this task type.|]
  | not $ printNavigations cdDrawSettings
  = Just [iii|printNavigations has to be set to True for this task type.|]
  | otherwise
  = foldr ((<>) . checkObjectDiagram . snd) Nothing (M.elems instances)
  <|> checkCdDrawSettings cdDrawSettings

type MatchCdOdTaskText = [SpecialOutput MatchCdOdTaskTextElement]

data MatchCdOdTaskTextElement
  = GivenCds
  | GivenOds
  | DirectionsAdvice Bool
  | SimplifiedInformation Bool
  deriving (Eq, Generic, Hashable, Ord, Read, Reader, Show, ToDoc)

matchCdOdTask
  :: (
    MonadCache m,
    MonadDiagrams m,
    MonadGraphviz m,
    MonadThrow m,
    OutputCapable m
    )
  => Bool
  -> FilePath
  -> MatchCdOdInstance
  -> LangM m
matchCdOdTask showInputHelp path task = do
  specialToOutputCapable (toTaskSpecificText path task) (taskText task)
  when showInputHelp $
    toOutputCapable (inputHelpText hasGivenCds $ M.size $ diagrams task)
  hoveringInformation True
  extra $ addTexts task
  pure ()
  where
    hasGivenCds = Special GivenCds `elem` taskText task

toTaskSpecificText
  :: (
    MonadCache m,
    MonadDiagrams m,
    MonadGraphviz m,
    MonadThrow m,
    OutputCapable m
    )
  => FilePath
  -> MatchCdOdInstance
  -> MatchCdOdTaskTextElement
  -> LangM m
toTaskSpecificText path MatchCdOdInstance {..} = \case
  GivenCds -> images show id
    $=<< (\_ cd -> cacheCd cdDrawSettings mempty Nothing (fromClassDiagram cd) path)
    `M.traverseWithKey` diagrams
  GivenOds -> images singleton snd
    $=<< (\_ (is,o) -> (is,) <$> cacheOd o Nothing Forward True path)
    `M.traverseWithKey` instances
  DirectionsAdvice b -> directionsAdvice b
  SimplifiedInformation b -> simplifiedInformation b

defaultMatchCdOdTaskText
    :: Int
    -> Int
    -> MatchCdOdTaskText
defaultMatchCdOdTaskText diagramCount instanceCount =  [
  Paragraph $ singleton $ Translated $ translations $ do
    let plural     = diagramCount > 1
        numberWord = fromMaybe (show diagramCount) . M.lookup diagramCount . numberWords

    english $ "Consider the following " ++
              if plural
              then [iii|#{numberWord English} (valid) class diagrams:|]
              else "(valid) class diagram:"
    german  $ "Betrachten Sie " ++
              if plural
              then [iii|die folgenden #{numberWord German} (gültigen) Klassendiagramme:|]
              else "das folgende (gültige) Klassendiagramm:",
  Special GivenCds,
  Paragraph $ singleton $ Translated $ translations $ do
    let plural      = instanceCount > 1
        multipleCds = diagramCount > 1
        numberWord  = fromMaybe (show instanceCount) . M.lookup instanceCount . numberWords

    english $
      (if plural
      then [iii|
        Which of the following #{numberWord English} object diagrams
        conform to #{if multipleCds then "which" else "the"}
        class diagram?|]
      else
        if multipleCds
        then "To which class diagram does the following object diagram conform?"
        else "Does the following object diagram conform to the class diagram?") ++
      if multipleCds
      then [iii|
        \nAn object diagram can conform to none, one,
        or multiple of the given class diagrams.|]
      else ""
    german $
      (if plural
      then [iii|
        Welche der folgenden #{numberWord German} Objektdiagramme
        passen zu #{if multipleCds then "welchem" else "dem"}
        Klassendiagramm?|]
      else
        if multipleCds
        then "Zu welchem Klassendiagramm passt das folgende Objektdiagramm?"
        else "Passt das folgende Objektdiagramm zu dem Klassendiagramm?") ++
      if multipleCds
      then [iii|
        \nEin Objektdiagramm kann zu keinem, einem
        oder mehreren der gegebenen Klassendiagramme passen.|]
      else "",
  Special GivenOds,
  Special $ DirectionsAdvice True,
  Special $ SimplifiedInformation True
  ]

inputHelpText :: Bool -> Int -> [Output]
inputHelpText hasGivenCds diagramCount = [
  Paragraph [
    Translated $ translations $ do
      english $ if diagramCount == 1
        then [iii|
        State your answer by giving a list containing a single pair,
        consisting of the number 1 and the letters of all object diagrams
        that conform to the #{entityNameEnConformingToThe}.
        \n
        For example,#{" "}|]
        else [iii|
        State your answer by giving a list of pairs,
        each consisting of a class diagram number and any amount of object diagram letters.
        \n
        Each pair indicates that the mentioned object diagrams conform to the
        respective class diagram.
        \n
        For example,#{" "}|]
      german $ if diagramCount == 1
        then [iii|
        Geben Sie Ihre Antwort in Form einer Liste mit genau einem Paar an,
        das aus der Nummer 1 und den Buchstaben aller Objektdiagramme besteht,
        die zu #{entityNameDeConformingTo} passen.
        \n
        Zum Beispiel drückt#{" "}|]
        else [iii|
        Geben Sie Ihre Antwort in Form einer Liste von Paaren an,
        die jeweils aus einer Klassendiagrammnummer und beliebig vielen
        Objektdiagrammbuchstaben bestehen.
        \n
        Jedes Paar gibt an, dass die genannten Objektdiagramme
        zu dem jeweiligen Klassendiagramm passen.
        \n
        Zum Beispiel drückt#{" "}|],
    Code . uniform . show $ exampleMatching,
    Translated $ translations $ do
      english $ if diagramCount == 1
        then [iii|
        expresses that among the offered choices exactly
        the object diagrams a and b are instances of the #{entityNameEnInstancesOfThe}.
        |]
        else [iii|
        expresses that among the offered choices exactly
        the object diagrams a and b are instances of class diagram 1 and
        that none of the offered object diagrams
        are instances of class diagram 2.
        |]
      german $ if diagramCount == 1
        then [iii|
        aus, dass unter den angebotenen Auswahlmöglichkeiten
        genau die Objektdiagramme a und b Instanzen #{entityNameDeInstances} sind.
        |]
        else [iii|
        aus, dass unter den angebotenen Auswahlmöglichkeiten
        genau die Objektdiagramme a und b Instanzen des Klassendiagramms 1 sind
        und dass keines der angebotenen Objektdiagramme
        Instanz des Klassendiagramms 2 ist.
        |]
    ]
  ]
  where
    exampleMatching =
      matchingShow $ take diagramCount matchCdOdInitial
    (entityNameEnConformingToThe, entityNameEnInstancesOfThe, entityNameDeConformingTo, entityNameDeInstances) =
      if hasGivenCds
      then ("class diagram", "class diagram", "dem Klassendiagramm", "des Klassendiagramms")
      else ("scenario description", "general scenario description", "der Szenariobeschreibung", "der allgemeinen Szenariobeschreibung")

newtype ShowLetters = ShowLetters { showLetters' :: Letters }

instance Show ShowLetters where
  show = showLetters . showLetters'

matchingShow :: [(Int, Letters)] -> [(Int, ShowLetters)]
matchingShow = map (second ShowLetters)

matchCdOdInitial :: [(Int, Letters)]
matchCdOdInitial = [(1, Letters "ab"), (2, Letters "")]

matchCdOdSyntax
  :: (Foldable t, OutputCapable m)
  => MatchCdOdInstance
  -> t (Int, Letters)
  -> LangM m
matchCdOdSyntax task sub = addPretext $ do
  assertion (all (availableCd . fst) sub) $ translate $ do
    english "Referenced class diagrams were provided within task?"
    german [iii|
      Referenzierte Klassendiagramme sind Bestandteil der Aufgabenstellung?
      |]
  assertion (all (all availableOd . lettersList . snd) sub) $ translate $ do
    english "Referenced object diagrams were provided within task?"
    german "Referenzierte Objektdiagramme sind Bestandteil der Aufgabenstellung?"
  pure ()
  where
    availableCd = (`elem` M.keys (diagrams task))
    availableOd = (`elem` M.keys (instances task))

matchCdOdEvaluation
  :: (
    Alternative m,
    Foldable t,
    MonadCache m,
    MonadDiagrams m,
    MonadGraphviz m,
    OutputCapable m
    )
  => FilePath
  -> MatchCdOdInstance
  -> t (Int, Letters)
  -> Rated m
matchCdOdEvaluation path MatchCdOdInstance {..} sub' = do
  let sub = toMatching' sub'
      sol = fst <$> instances
      matching = toMatching (M.keys diagrams) sol
      refOnlyLetters = M.keys $ M.filter null sol
      what = translations $ do
        english "instances"
        german "Instanzen"
      solution =
        if showSolution
        then Just . (DefiniteArticle,) . show . matchingShow
          $ matchingToSolution matching
        else Nothing
  reRefuse (multipleChoice (Just what) solution matching sub) $
    when showSolution $ do
      let hasGivenCds = Special GivenCds `elem` taskText
      unless hasGivenCds $ do
        paragraph $ translate $ do
          english [iii|
            Regarding the scenario description, the following class diagram would have been appropriate:
            |]
          german [iii|
            Bezüglich der Szenariobeschreibung wäre das folgende Klassendiagramm geeignet gewesen:
            |]
        case M.toList diagrams of
          [(1, cd)] -> image $=<< cacheCd cdDrawSettings mempty Nothing (fromClassDiagram cd) path
          _ -> error "There should be exactly one class diagram, corresponding to the scenario description."
        pure ()
      case hiddenReferenceCd of
        Nothing -> pure ()
        Just cd
          | null refOnlyLetters -> pure ()
          | otherwise -> do
              let noMatch = intercalate ", " (map singleton $ sort refOnlyLetters)
              paragraph $ translate $ do
                english $ if hasGivenCds
                  then [iii|
                    Where there was no conformance here (i.e., for #{noMatch}),
                    the following class diagram would have been appropriate:
                    |]
                  else [iii|
                    For the object diagrams that do not conform to the scenario
                    description (i.e., #{noMatch}),
                    the following class diagram would have been appropriate:
                    |]
                german $ if hasGivenCds
                  then [iii|
                    Wo hier keine Passung vorlag (also für #{noMatch}),
                    wäre das folgende Klassendiagramm geeignet gewesen:
                    |]
                  else [iii|
                    Für die Objektdiagramme, die nicht zur Szenariobeschreibung
                    passen (also #{noMatch}),
                    wäre das folgende Klassendiagramm geeignet gewesen:
                    |]
              image $=<< cacheCd cdDrawSettings mempty Nothing (fromClassDiagram cd) path
              pure ()
      pure ()
  where
    toMatching' :: Foldable f => f (Int, Letters) -> [(Int, Char)]
    toMatching' =
      foldr (\(c, ys) xs -> foldr ((:) . (c,)) xs (lettersList ys)) []

matchCdOd
  :: (MonadAlloy m, MonadCatch m, MonadFail m)
  => MatchCdOdConfig
  -> Int
  -> Int
  -> m MatchCdOdInstance
matchCdOd config segment seed = flip evalRandT g $ do
  inst <- getMatchCdOdTask getRandomTask config
  shuffleEverything inst
  where
    g = mkStdGen $ (segment +) $ 4 * seed

getMatchCdOdTask
  :: (MonadCatch m, RandomGen g)
  => (MatchCdOdConfig
    -> RandT g m (Map Int Cd, Cd, Map Char ([Int], AlloyInstance)))
  -> MatchCdOdConfig
  -> RandT g m MatchCdOdInstance
getMatchCdOdTask f config@MatchCdOdConfig {..} = do
  (cds, hiddenReferenceCd, ods) <- f config
  let possibleLinkNames = concatMap
        (mapMaybe relationshipName . relationships)
        cds
  ods' <- mapM (mapM $ toOd possibleLinkNames) ods
  return $ MatchCdOdInstance {
        cdDrawSettings = CdDrawSettings {
          omittedDefaults = omittedDefaultMultiplicities,
          printNames = True,
          printNavigations = True
          },
        diagrams       = cds,
        hiddenReferenceCd = Just hiddenReferenceCd,
        instances      = ods',
        showSolution = printSolution,
        taskText = defaultMatchCdOdTaskText (M.size cds) (M.size ods'),
        addTexts = extraTexts
        }
  where
    toOd possibleLinkNames =
      anonymiseObjects (anonymousObjectProportion objectProperties)
      <=< lift . alloyInstanceToOd Nothing possibleLinkNames

{-|
A 'defaultMatchCdOdInstance' as generated using 'defaultMatchCdOdConfig'.
-}
defaultMatchCdOdInstance :: MatchCdOdInstance
defaultMatchCdOdInstance = MatchCdOdInstance {
  cdDrawSettings = CdDrawSettings {
    omittedDefaults = OmittedDefaultMultiplicities {
      aggregationWholeOmittedDefaultMultiplicity = Just (0, Nothing),
      associationOmittedDefaultMultiplicity = Just (0, Nothing),
      compositionWholeOmittedDefaultMultiplicity = Just (1, Just 1)
      },
    printNames = True,
    printNavigations = True
    },
  diagrams = M.fromList [
    (1, ClassDiagram {
      classNames = ["A", "C", "D", "B"],
      relationships = [
        Aggregation {
          aggregationName = "v",
          aggregationPart = LimitedLinking {
            linking = "D",
            limits = (1, Nothing)
            },
          aggregationWhole = LimitedLinking {
            linking = "C",
            limits = (0, Nothing)
            }
          },
        Association {
          associationName = "z",
          associationFrom = LimitedLinking {
            linking = "B",
            limits = (0, Just 2)
            },
          associationTo = LimitedLinking {
            linking = "A",
            limits = (1, Nothing)
            }
          },
        Aggregation {
          aggregationName = "w",
          aggregationPart = LimitedLinking {
            linking = "C",
            limits = (0, Just 2)
            },
          aggregationWhole = LimitedLinking {
            linking = "A",
            limits = (1, Nothing)
            }
          },
        Inheritance {
          subClass = "B",
          superClass = "C"
          },
        Composition {
          compositionName = "y",
          compositionPart = LimitedLinking {
            linking = "D",
            limits = (0, Just 1)
            },
          compositionWhole = LimitedLinking {
            linking = "A",
            limits = (0, Just 1)
            }
          }
        ]
      }),
    (2, ClassDiagram {
      classNames = ["C", "A", "D", "B"],
      relationships = [
        Inheritance {
          subClass = "C",
          superClass = "A"
          },
        Inheritance {
          subClass = "B",
          superClass = "C"
          },
        Composition {
          compositionName = "y",
          compositionPart = LimitedLinking {
            linking = "D",
            limits = (0, Just 1)
            },
          compositionWhole = LimitedLinking {
            linking = "A",
            limits = (0, Just 1)
            }
          },
        Aggregation {
          aggregationName = "v",
          aggregationPart = LimitedLinking {
            linking = "D",
            limits = (1, Nothing)
            },
          aggregationWhole = LimitedLinking {
            linking = "C",
            limits = (0, Nothing)
            }
          }
        ]
      })
    ],
  hiddenReferenceCd  = Just $ ClassDiagram {
    classNames = ["C", "A", "D", "B"],
    relationships = [
      Aggregation {
        aggregationName = "w",
        aggregationPart = LimitedLinking {
          linking = "C",
          limits = (0, Just 2)
          },
        aggregationWhole = LimitedLinking {
          linking = "A",
          limits = (1, Nothing)
          }
        },
      Inheritance {
        subClass = "B",
        superClass = "C"
        },
      Aggregation {
        aggregationName = "v",
        aggregationPart = LimitedLinking {
          linking = "D",
          limits = (2, Nothing)
          },
        aggregationWhole = LimitedLinking {
          linking = "C",
          limits = (0, Nothing)
          }
        },
      Composition {
        compositionName = "y",
        compositionPart = LimitedLinking {
          linking = "D",
          limits = (0, Just 1)
          },
        compositionWhole = LimitedLinking {
          linking = "A",
          limits = (0, Just 1)
          }
        }
      ]
    },
  instances = M.fromList [
    ('a', ([], ObjectDiagram {
      objects = [
        Object {isAnonymous = False, objectName = "d", objectClass = "D"},
        Object {isAnonymous = True, objectName = "d1", objectClass = "D"},
        Object {isAnonymous = False, objectName = "a", objectClass = "A"},
        Object {isAnonymous = False, objectName = "b", objectClass = "B"}
        ],
      links = [
        Link {linkLabel = "y", linkFrom = "d", linkTo = "a"},
        Link {linkLabel = "v", linkFrom = "d1", linkTo = "b"},
        Link {linkLabel = "v", linkFrom = "d", linkTo = "b"},
        Link {linkLabel = "w", linkFrom = "b", linkTo = "a"}
        ]
      })),
    ('b', ([2], ObjectDiagram {
      objects = [
        Object {isAnonymous = False, objectName = "c1", objectClass = "C"},
        Object {isAnonymous = False, objectName = "c", objectClass = "C"},
        Object {isAnonymous = False, objectName = "d", objectClass = "D"},
        Object {isAnonymous = True, objectName = "c2", objectClass = "C"}
        ],
      links = [
        Link {linkLabel = "y", linkFrom = "d", linkTo = "c2"},
        Link {linkLabel = "v", linkFrom = "d", linkTo = "c1"},
        Link {linkLabel = "v", linkFrom = "d", linkTo = "c"},
        Link {linkLabel = "v", linkFrom = "d", linkTo = "c2"}
        ]
      })),
    ('c', ([2], ObjectDiagram {
      objects = [
        Object {isAnonymous = False, objectName = "c", objectClass = "C"},
        Object {isAnonymous = False, objectName = "d1", objectClass = "D"},
        Object {isAnonymous = False, objectName = "b", objectClass = "B"},
        Object {isAnonymous = True, objectName = "d", objectClass = "D"}
        ],
      links = [
        Link {linkLabel = "v", linkFrom = "d1", linkTo = "b"},
        Link {linkLabel = "v", linkFrom = "d1", linkTo = "c"},
        Link {linkLabel = "v", linkFrom = "d", linkTo = "b"},
        Link {linkLabel = "y", linkFrom = "d1", linkTo = "c"}
        ]
      })),
    ('d', ([], ObjectDiagram {
      objects = [
        Object {isAnonymous = False, objectName = "d", objectClass = "D"},
        Object {isAnonymous = False, objectName = "a", objectClass = "A"},
        Object {isAnonymous = True, objectName = "d1", objectClass = "D"},
        Object {isAnonymous = False, objectName = "b", objectClass = "B"}
        ],
      links = [
        Link {linkLabel = "y", linkFrom = "d1", linkTo = "a"},
        Link {linkLabel = "v", linkFrom = "d1", linkTo = "b"},
        Link {linkLabel = "w", linkFrom = "b", linkTo = "a"},
        Link {linkLabel = "v", linkFrom = "d", linkTo = "b"}
        ]
      })),
    ('e', ([1], ObjectDiagram {
      objects = [
        Object {isAnonymous = False, objectName = "a", objectClass = "A"},
        Object {isAnonymous = True, objectName = "d", objectClass = "D"},
        Object {isAnonymous = False, objectName = "b", objectClass = "B"}
        ],
      links = [
        Link {linkLabel = "y", linkFrom = "d", linkTo = "a"},
        Link {linkLabel = "z", linkFrom = "b", linkTo = "a"},
        Link {linkLabel = "w", linkFrom = "b", linkTo = "a"},
        Link {linkLabel = "v", linkFrom = "d", linkTo = "b"}
        ]
      }))
    ],
  showSolution = True,
  taskText = defaultMatchCdOdTaskText 2 5,
  addTexts = []
  }

classAndNonInheritanceNames :: MatchCdOdInstance -> ([String], [String])
classAndNonInheritanceNames inst =
  let names = nubOrd $ concatMap classNames (diagrams inst)
      nonInheritances = nubOrd $ concatMap associationNames (diagrams inst)
        ++ concatMap (linkLabels . snd) (instances inst)
  in (names, nonInheritances)

instance Randomise MatchCdOdInstance where
  randomise = shuffleInstance

instance RandomiseNames MatchCdOdInstance where
  randomiseNames inst = do
    let (names, nonInheritances) = classAndNonInheritanceNames inst
    names'  <- shuffleM names
    nonInheritances' <- shuffleM nonInheritances
    lift $ renameInstance inst names' nonInheritances'

  hasRandomisableNames MatchCdOdInstance {..} = listToMaybe
    $ mapMaybe (isObjectDiagramRandomisable . snd) $ M.elems instances

instance RandomiseLayout MatchCdOdInstance where
  randomiseLayout = shuffleNodesAndEdges

shuffleNodesAndEdges
  :: MonadRandom m
  => MatchCdOdInstance
  -> m MatchCdOdInstance
shuffleNodesAndEdges MatchCdOdInstance {..} = do
  cds <- mapM shuffleClassAndConnectionOrder diagrams
  hiddenReferenceCd' <- mapM shuffleClassAndConnectionOrder hiddenReferenceCd
  ods <- mapM (mapM shuffleObjectAndLinkOrder) instances
  return MatchCdOdInstance {
    cdDrawSettings = cdDrawSettings,
    diagrams = cds,
    hiddenReferenceCd = hiddenReferenceCd',
    instances = ods,
    showSolution = showSolution,
    taskText = taskText,
    addTexts = addTexts
    }

shuffleInstance
  :: (MonadThrow m, RandomGen g)
  => MatchCdOdInstance
  -> RandT g m MatchCdOdInstance
shuffleInstance MatchCdOdInstance {..} = do
  cds <- shuffleM $ M.toList diagrams
  ods <- shuffleM $ M.toList instances
  let changeId x (y, cd) = ((y, x), (x, cd))
      (idMap, cds') = unzip $ zipWith changeId [1..] cds
      replaceId x (_, od) = (x, od)
      rename = maybe (lift $ throwM InvalidMatchCdOdInstance) return
        . (`lookup` idMap)
  ods' <- mapM (mapM $ bimapM (mapM rename) return)
    $ zipWith replaceId ['a'..] ods
  return $ MatchCdOdInstance {
    cdDrawSettings = cdDrawSettings,
    diagrams = M.fromAscList cds',
    hiddenReferenceCd = hiddenReferenceCd,
    instances = M.fromAscList ods',
    showSolution = showSolution,
    taskText = taskText,
    addTexts = addTexts
    }

renameInstance
  :: MonadThrow m
  => MatchCdOdInstance
  -> [String]
  -> [String]
  -> m MatchCdOdInstance
renameInstance inst@MatchCdOdInstance {..} names' nonInheritances' = do
  let (names, nonInheritances) = classAndNonInheritanceNames inst
      bmNames  = BM.fromList $ zip names names'
      bmNonInheritances = BM.fromList $ zip nonInheritances nonInheritances'
      renameCd = renameClassesAndRelationships bmNames bmNonInheritances
      renameOd = renameObjectsWithClassesAndLinksInOd bmNames bmNonInheritances
      bmNamesForReferenceCd =
        foldr (\k -> BM.insert k k) bmNames (classNames (fromJust hiddenReferenceCd) \\ names)
      bmNonInheritancesForReferenceCd =
        foldr (\k -> BM.insert k k) bmNonInheritances (associationNames (fromJust hiddenReferenceCd) \\ nonInheritances)
      renameReferenceCd =
        renameClassesAndRelationships bmNamesForReferenceCd bmNonInheritancesForReferenceCd
  cds <- renameCd `mapM` diagrams
  hiddenReferenceCd' <- renameReferenceCd `mapM` hiddenReferenceCd
  ods <- mapM renameOd `mapM` instances
  return $ MatchCdOdInstance {
    cdDrawSettings = cdDrawSettings,
    diagrams = cds,
    hiddenReferenceCd = hiddenReferenceCd',
    instances = ods,
    showSolution = showSolution,
    taskText = taskText,
    addTexts = addTexts
    }

getRandomTask
  :: (MonadAlloy m, MonadFail m, RandomGen g, MonadThrow m)
  => MatchCdOdConfig
  -> RandT g m (Map Int Cd, Cd, Map Char ([Int], AlloyInstance))
getRandomTask config = do
  let alloyCode = Changes.transform
        (classConfig config)
        (cdConstraints config)
        (allowedCdMutations config)
        defaultProperties
        (withNonTrivialInheritance config)
  alloyInstances <- lift $ getInstances (maxInstances config) (timeout config) alloyCode
  randomInstances <- shuffleM alloyInstances
  ods <- getODsFor config { timeout = Nothing } randomInstances
  maybe (error "could not find instance") return ods

getODsFor
  :: (MonadAlloy m, MonadFail m, RandomGen g, MonadThrow m)
  => MatchCdOdConfig
  -> [AlloyInstance]
  -> RandT g m (Maybe (Map Int Cd, Cd, Map Char ([Int], AlloyInstance)))
getODsFor _      []       = return Nothing
getODsFor config (cd:cds) = do
  cds' <- lift (instanceChangesAndCds
    <$> (nameClassDiagramInstance <=< fromInstanceWithNameOverlap) cd
    )
  cds'' <- lift $ mapM validChangeClassDiagram cds'
  [cd1', cd2', cd3] <- mapM shuffleClassAndConnectionOrder cds''
    >>= shuffleCdNames
  -- This is a hotfix for issue #721, and there might be a better solution.
  let visibleNames = nubOrd $ mapMaybe relationshipName
        $ relationships cd1' ++ relationships cd2'
      referenceOnlyName = any (`notElem` visibleNames)
        $ mapMaybe relationshipName
        $ relationships cd3
  if referenceOnlyName
  then getODsFor config cds
  else do
  -- The hotfix ends here.
  [cd1, cd2] <- shuffleM [cd1', cd2']
  alloyInstances <- lift $ getODInstances config cd1 cd2 cd3 $ length $ classNames cd1
  maybeRandomInstances <- takeRandomInstances (odDistribution config) alloyInstances
  case maybeRandomInstances of
    Nothing      -> getODsFor config cds
    Just randomInstances -> return $ Just (
      M.fromList [(1, cd1), (2, cd2)],
      cd3,
      M.fromList $ zip ['a' ..] randomInstances
      )

getODInstances
  :: MonadAlloy m
  => MatchCdOdConfig
  -> Cd
  -> Cd
  -> Cd
  -> Int
  -> m (Map [Int] [AlloyInstance])
getODInstances config cd1 cd2 cd3 numClasses = do
  let parts1 = alloyFor cd1 "1"
      parts2 = alloyFor cd2 "2"
      parts1and2 = mergeParts parts1 parts2
      combined1and2 = combineParts parts1and2
      parts3 = alloyFor cd3 "3"
      parts1to3 = mergeParts parts1and2 parts3
      relationships1and2 = relationships cd1 ++ relationships cd2
      relationships1to3 = relationships1and2 ++ relationships cd3
      allRelationshipNames = mapMaybe relationshipName relationships1to3
      alloyFor = alloyForAllRelationships allRelationshipNames
      cd1not2 = runCommand "cd1 and (not cd2)" relationships1and2
      cd2not1 = runCommand "cd2 and (not cd1)" relationships1and2
      cd1and2 = runCommand "cd1 and cd2" relationships1and2
      cdNot1not2 = runCommand
        "(not cd1) and (not cd2) and cd3"
        relationships1to3
  instances1not2 <- getInstances maxIs to (combined1and2 ++ cd1not2)
  instances2not1 <- getInstances maxIs to (combined1and2 ++ cd2not1)
  instances1and2 <- getInstances maxIs to (combined1and2 ++ cd1and2)
  instancesNot1not2 <-
    getInstances maxIs to (combineParts parts1to3 ++ cdNot1not2)
  return $ M.fromList [([1]  , instances1not2),
                       ([2]  , instances2not1),
                       ([1,2], instances1and2),
                       ([]   , instancesNot1not2)]
  where
    alloyForAllRelationships allRelationshipNames cd nr = transform
      None
      cd
      (Just allRelationshipNames)
      []
      (objectConfig config)
      (objectProperties config)
      nr
      ""
    to = timeout config
    maxIs = maxInstances config
    runCommand x = createRunCommand
      x
      Nothing
      numClasses
      (objectConfig config)

takeRandomInstances
  :: (MonadRandom m, MonadFail m)
  => OdDistributionConfig
  -> Map [Int] [a]
  -> m (Maybe [([Int], a)])
takeRandomInstances OdDistributionConfig {..} alloyInstances =
  case takes of
    []  -> return Nothing
    _:_ -> Just <$> do
      randomInstances <- mapM shuffleM alloyInstances
      ts:_    <- shuffleM takes
      shuffleM $ concatMap ($ randomInstances) ts
  where
    -- guarantees 0 < x + z < objectDiagramCount and 0 < y + z < objectDiagramCount
    takes =
      [ [takeL [1] x, takeL [2] y, takeL [1,2] z, takeL [] u]
      | x <- [0 .. min maxPerJustEachCd (length $ fromJust $ M.lookup [1] alloyInstances)]
      , y <- [0 .. min maxPerJustEachCd (length $ fromJust $ M.lookup [2] alloyInstances)]
      , let oneIfEitherIsZero = max 0 (1 - min x y)
      , let objectDiagramCountMinusBoth = objectDiagramCount - x - y
      , z <- [
              max oneIfEitherIsZero (objectDiagramCountMinusBoth - min maxNoCd (length $ fromJust $ M.lookup [] alloyInstances))
              ..
              minimum [maxSharedBetweenBothCds, objectDiagramCountMinusBoth - oneIfEitherIsZero, length $ fromJust $ M.lookup [1,2] alloyInstances]
             ]
      , let u = objectDiagramCountMinusBoth - z
      ]
    takeL k n = take n . fmap (k,) . fromJust . M.lookup k
