-- |

module Modelling.CdOd.RepairCd.Config where

import Modelling.CdOd.RepairCd (
  RepairCdConfig (..),
  )
import Modelling.CdOd.Types (
  AllowedProperties (..),
  ArticlePreference (..),
  ClassConfig (..),
  CdConstraints (..),
  CdDrawSettings (..),
  CdMutation (..),
  ObjectProperties (..),
  OmittedDefaultMultiplicities (..),
  RelationshipMutation (..),
  )

import Data.Ratio                       ((%))

{-|
points: 0.15
average generation time per instance: 5:00h
CPU usage: 600%
-}
task2023_07 :: RepairCdConfig
task2023_07 = RepairCdConfig {
  allowedCdMutations = [
    AddRelationship,
    RemoveRelationship,
    MutateRelationship ChangeKind,
    MutateRelationship ChangeLimit,
    MutateRelationship FlipInheritance,
    MutateRelationship FlipNonInheritance
    ],
  allowedProperties = AllowedProperties {
    compositionCycles = False,
    doubleRelationships = True,
    inheritanceCycles = False,
    invalidInheritanceLimits = False,
    reverseInheritances = False,
    reverseRelationships = False,
    selfInheritances = False,
    selfRelationships = False,
    wrongAssociationLimits = False,
    wrongCompositionLimits = True
    },
  articleToUse = UseDefiniteArticleWherePossible,
  cdConstraints = CdConstraints {
    anyCompositionCyclesInvolveInheritances = Nothing,
    preventWholePartCycles = False,
    preventIsolatedClasses = False,
    onlyCommonMultiplicities = Nothing
    },
  classConfig = ClassConfig {
    classLimits = (5, 5),
    aggregationLimits = (2, Just 3),
    associationLimits = (2, Just 2),
    compositionLimits = (2, Just 2),
    inheritanceLimits = (1, Just 1),
    relationshipLimits = (7, Just 8)
    },
  drawSettings = CdDrawSettings {
    omittedDefaults = OmittedDefaultMultiplicities {
      aggregationWholeOmittedDefaultMultiplicity = Just (0, Nothing),
      associationOmittedDefaultMultiplicity = Just (0, Nothing),
      compositionWholeOmittedDefaultMultiplicity = Nothing
      },
    printNames = True,
    printNavigations = False
    },
  maxInstances = Just 1000,
  objectProperties = ObjectProperties {
    anonymousObjectProportion = 1 % 3,
    completelyInhabited = Just True,
    hasLimitedIsolatedObjects = False,
    hasSelfLoops = Just False,
    usesEveryRelationshipName = Just True
    },
  printExtendedFeedback = True,
  printSolution = True,
  timeout = Nothing,
  useNames = True,
  extraTexts = []
  }

{-|
points: 0.15
attention: invalid configuration! (increase maxInstances!)
-}
task2023_08 :: RepairCdConfig
task2023_08 = RepairCdConfig {
  allowedCdMutations = [
    AddRelationship,
    RemoveRelationship,
    MutateRelationship ChangeKind,
    MutateRelationship ChangeLimit,
    MutateRelationship FlipInheritance,
    MutateRelationship FlipNonInheritance
    ],
  allowedProperties = AllowedProperties {
    compositionCycles = True,
    doubleRelationships = False,
    inheritanceCycles = False,
    invalidInheritanceLimits = False,
    reverseInheritances = False,
    reverseRelationships = True,
    selfInheritances = False,
    selfRelationships = False,
    wrongAssociationLimits = False,
    wrongCompositionLimits = False
    },
  articleToUse = UseDefiniteArticleWherePossible,
  cdConstraints = CdConstraints {
    anyCompositionCyclesInvolveInheritances = Just True,
    preventWholePartCycles = False,
    preventIsolatedClasses = False,
    onlyCommonMultiplicities = Nothing
    },
  classConfig = ClassConfig {
    classLimits = (5, 5),
    aggregationLimits = (2, Just 2),
    associationLimits = (1, Just 1),
    compositionLimits = (2, Just 2),
    inheritanceLimits = (2, Just 2),
    relationshipLimits = (7, Just 7)
    },
  drawSettings = CdDrawSettings {
    omittedDefaults = OmittedDefaultMultiplicities {
      aggregationWholeOmittedDefaultMultiplicity = Just (0, Nothing),
      associationOmittedDefaultMultiplicity = Just (0, Nothing),
      compositionWholeOmittedDefaultMultiplicity = Nothing
      },
    printNames = False,
    printNavigations = True
    },
  maxInstances = Just 1000,
  objectProperties = ObjectProperties {
    anonymousObjectProportion = 0 % 1,
    completelyInhabited = Just True,
    hasLimitedIsolatedObjects = False,
    hasSelfLoops = Just False,
    usesEveryRelationshipName = Just True
    },
  printExtendedFeedback = True,
  printSolution = True,
  timeout = Nothing,
  useNames = False,
  extraTexts = []
  }

{-|
points: 0.15
average generation time per instance: 4:37:39h
CPU usage: 361%
-}
task2024_12 :: RepairCdConfig
task2024_12 = RepairCdConfig {
  allowedCdMutations = [
    AddRelationship,
    MutateRelationship ChangeKind,
    MutateRelationship FlipInheritance,
    MutateRelationship FlipNonInheritance
    ],
  allowedProperties = AllowedProperties {
    compositionCycles = False,
    doubleRelationships = True,
    inheritanceCycles = False,
    invalidInheritanceLimits = False,
    reverseInheritances = False,
    reverseRelationships = False,
    selfInheritances = False,
    selfRelationships = False,
    wrongAssociationLimits = True,
    wrongCompositionLimits = False
    },
  articleToUse = UseDefiniteArticleWherePossible,
  cdConstraints = CdConstraints {
    anyCompositionCyclesInvolveInheritances = Nothing,
    preventWholePartCycles = False,
    preventIsolatedClasses = False,
    onlyCommonMultiplicities = Nothing
    },
  classConfig = ClassConfig {
    classLimits = (5, 5),
    aggregationLimits = (1, Just 2),
    associationLimits = (2, Just 2),
    compositionLimits = (1, Just 2),
    inheritanceLimits = (1, Just 1),
    relationshipLimits = (5, Just 7)
    },
  drawSettings = CdDrawSettings {
    omittedDefaults = OmittedDefaultMultiplicities {
      aggregationWholeOmittedDefaultMultiplicity = Just (0, Nothing),
      associationOmittedDefaultMultiplicity = Just (0, Nothing),
      compositionWholeOmittedDefaultMultiplicity = Nothing
      },
    printNames = True,
    printNavigations = False
    },
  maxInstances = Just 4000,
  objectProperties = ObjectProperties {
    anonymousObjectProportion = 1 % 3,
    completelyInhabited = Just True,
    hasLimitedIsolatedObjects = False,
    hasSelfLoops = Just True, -- set to 'Nothing' in future
    usesEveryRelationshipName = Just True
    },
  printExtendedFeedback = True,
  printSolution = True,
  timeout = Nothing,
  useNames = True,
  extraTexts = []
  }

{-|
points: 0.15
average generation time per instance: 03:54min
CPU usage: 247%
-}
task2024_13 :: RepairCdConfig
task2024_13 = RepairCdConfig {
  allowedCdMutations = [
    MutateRelationship ChangeKind,
    MutateRelationship FlipInheritance,
    MutateRelationship FlipNonInheritance
    ],
  allowedProperties = AllowedProperties {
    compositionCycles = True,
    doubleRelationships = False,
    inheritanceCycles = False,
    invalidInheritanceLimits = False,
    reverseInheritances = False,
    reverseRelationships = False,
    selfInheritances = False,
    selfRelationships = False,
    wrongAssociationLimits = False,
    wrongCompositionLimits = False
    },
  articleToUse = UseDefiniteArticleWherePossible,
  cdConstraints = CdConstraints {
    anyCompositionCyclesInvolveInheritances = Just False,
    preventWholePartCycles = False,
    preventIsolatedClasses = False,
    onlyCommonMultiplicities = Nothing
    },
  classConfig = ClassConfig {
    classLimits = (5, 5),
    aggregationLimits = (2, Just 3),
    associationLimits = (1, Just 2),
    compositionLimits = (2, Just 3),
    inheritanceLimits = (1, Just 1),
    relationshipLimits = (7, Just 7)
    },
  drawSettings = CdDrawSettings {
    omittedDefaults = OmittedDefaultMultiplicities {
      aggregationWholeOmittedDefaultMultiplicity = Nothing,
      associationOmittedDefaultMultiplicity = Nothing,
      compositionWholeOmittedDefaultMultiplicity = Nothing
      },
    printNames = False,
    printNavigations = True
    },
  maxInstances = Just 4000,
  objectProperties = ObjectProperties {
    anonymousObjectProportion = 0 % 1,
    completelyInhabited = Just True,
    hasLimitedIsolatedObjects = False,
    hasSelfLoops = Nothing,
    usesEveryRelationshipName = Just True
    },
  printExtendedFeedback = True,
  printSolution = True,
  timeout = Nothing,
  useNames = False,
  extraTexts = []
  }

{-|
points: 0.08
average generation time per instance: 8:05:42h
CPU usage: 267%
-}
task2024_55 :: RepairCdConfig
task2024_55 = RepairCdConfig {
  allowedCdMutations = [
    AddRelationship,
    MutateRelationship ChangeKind,
    MutateRelationship FlipInheritance,
    MutateRelationship FlipNonInheritance
    ],
  allowedProperties = AllowedProperties {
    compositionCycles = False,
    doubleRelationships = True,
    inheritanceCycles = False,
    invalidInheritanceLimits = False,
    reverseInheritances = False,
    reverseRelationships = False,
    selfInheritances = False,
    selfRelationships = False,
    wrongAssociationLimits = True,
    wrongCompositionLimits = False
    },
  articleToUse = UseDefiniteArticleWherePossible,
  cdConstraints = CdConstraints {
    anyCompositionCyclesInvolveInheritances = Nothing,
    preventWholePartCycles = False,
    preventIsolatedClasses = False,
    onlyCommonMultiplicities = Nothing
    },
  classConfig = ClassConfig {
    classLimits = (5, 5),
    aggregationLimits = (1, Just 2),
    associationLimits = (2, Just 2),
    compositionLimits = (1, Just 2),
    inheritanceLimits = (1, Just 1),
    relationshipLimits = (5, Just 7)
    },
  drawSettings = CdDrawSettings {
    omittedDefaults = OmittedDefaultMultiplicities {
      aggregationWholeOmittedDefaultMultiplicity = Just (0, Nothing),
      associationOmittedDefaultMultiplicity = Just (0, Nothing),
      compositionWholeOmittedDefaultMultiplicity = Nothing
      },
    printNames = True,
    printNavigations = False
    },
  maxInstances = Just 4000,
  objectProperties = ObjectProperties {
    anonymousObjectProportion = 1 % 3,
    completelyInhabited = Just True,
    hasLimitedIsolatedObjects = False,
    hasSelfLoops = Nothing,
    usesEveryRelationshipName = Just True
    },
  printExtendedFeedback = True,
  printSolution = True,
  timeout = Nothing,
  useNames = True,
  extraTexts = []
  }

{-|
points: 0.15
the amount of generated instances: 100
maximum concurrent amount of tasks: 100
average generation time per instance on the cluster (without considering concurrency): 1:48:30h
total run time on the cluster (not including queuing time): 3:12:47h
average CPU usage: 212.11%
average memory usage: 1935.99 MB
used as: RepairCdFormInputCheckboxesUnAvailable-Quiz
-}
task2025_repeat_12 :: RepairCdConfig
task2025_repeat_12 = RepairCdConfig {
  allowedCdMutations = [
    AddRelationship,
    MutateRelationship ChangeKind,
    MutateRelationship FlipInheritance,
    MutateRelationship FlipNonInheritance
    ],
  allowedProperties = AllowedProperties {
    compositionCycles = False,
    doubleRelationships = True,
    inheritanceCycles = False,
    invalidInheritanceLimits = False,
    reverseInheritances = False,
    reverseRelationships = False,
    selfInheritances = False,
    selfRelationships = False,
    wrongAssociationLimits = True,
    wrongCompositionLimits = False
    },
  articleToUse = UseDefiniteArticleWherePossible,
  cdConstraints = CdConstraints {
    anyCompositionCyclesInvolveInheritances = Nothing,
    preventWholePartCycles = False,
    preventIsolatedClasses = False,
    onlyCommonMultiplicities = Nothing
    },
  classConfig = ClassConfig {
    classLimits = (5, 5),
    aggregationLimits = (1, Just 2),
    associationLimits = (2, Just 2),
    compositionLimits = (1, Just 2),
    inheritanceLimits = (1, Just 1),
    relationshipLimits = (5, Just 7)
    },
  drawSettings = CdDrawSettings {
    omittedDefaults = OmittedDefaultMultiplicities {
      aggregationWholeOmittedDefaultMultiplicity = Just (0, Nothing),
      associationOmittedDefaultMultiplicity = Just (0, Nothing),
      compositionWholeOmittedDefaultMultiplicity = Nothing
      },
    printNames = True,
    printNavigations = False
    },
  maxInstances = Just 4000,
  objectProperties = ObjectProperties {
    anonymousObjectProportion = 1 % 3,
    completelyInhabited = Just True,
    hasLimitedIsolatedObjects = False,
    hasSelfLoops = Nothing,
    usesEveryRelationshipName = Just True
    },
  printExtendedFeedback = True,
  printSolution = True,
  timeout = Nothing,
  useNames = True,
  extraTexts = []
  }

{-|
points: 0.15
the amount of generated instances: 100
maximum concurrent amount of tasks: 100
average generation time per instance on the cluster (without considering concurrency): 53:10min
total run time on the cluster (not including queuing time): 2:42:00h
average CPU usage: 157.80%
average memory usage: 1921.89 MB
used as: RepairCdFormInputCheckboxesUnAvailable-Quiz
-}
task2025_repeat_13 :: RepairCdConfig
task2025_repeat_13 = task2024_13

{-|
points: 0.2
the amount of generated instances: 100
maximum concurrent amount of tasks: 100
average generation time per instance on the cluster (without considering concurrency): 5:24min
total run time on the cluster (not including queuing time): 5:54min
average CPU usage: 102.24%
average memory usage: 1816.74 MB
variant 2: semantic variant, repairing a specific relationship in an invalid (composition) cycle
the number of finally assigned instances: 58
concept-injection used LLM generator and evaluator: qwen3.5-397b-a17b
concept-injection used LLM formatter and translator: qwen3.6-35b-a3b
concept acceptance threshold for each dimension: 4/5
concept acceptance threshold for sum of dimensions: 16/20
average attempts of successful concept injection: 2.81
average time cost of successful concept injection: 595.6s
used as: RepairCdFormInputCheckboxesUnAvailable-Quiz
-}
task2026_13 :: RepairCdConfig
task2026_13 = RepairCdConfig
    { allowedCdMutations =
        [ MutateRelationship ChangeKind,
          MutateRelationship FlipInheritance,
          MutateRelationship FlipNonInheritance
        ],
      allowedProperties =
        AllowedProperties
          { compositionCycles = True,
            doubleRelationships = False,
            inheritanceCycles = False,
            invalidInheritanceLimits = False,
            reverseInheritances = False,
            reverseRelationships = False,
            selfInheritances = False,
            selfRelationships = False,
            wrongAssociationLimits = False,
            wrongCompositionLimits = False
          },
      articleToUse = UseDefiniteArticleWherePossible,
      cdConstraints =
        CdConstraints
          { anyCompositionCyclesInvolveInheritances = Just False,
            preventWholePartCycles = False,
            preventIsolatedClasses = True,
            onlyCommonMultiplicities = Just True
          },
      classConfig =
        ClassConfig
          { classLimits = (5, 5),
            aggregationLimits = (1, Just 2),
            associationLimits = (2, Just 3),
            compositionLimits = (2, Just 3),
            inheritanceLimits = (1, Just 1),
            relationshipLimits = (7, Just 7)
          },
      drawSettings =
        CdDrawSettings
          { omittedDefaults =
              OmittedDefaultMultiplicities
                { aggregationWholeOmittedDefaultMultiplicity = Nothing,
                  associationOmittedDefaultMultiplicity = Nothing,
                  compositionWholeOmittedDefaultMultiplicity = Nothing
                },
            printNames = True,
            printNavigations = True
          },
      maxInstances = Just 4000,
      objectProperties =
        ObjectProperties
          { anonymousObjectProportion = 0 % 1,
            completelyInhabited = Just True,
            hasLimitedIsolatedObjects = False,
            hasSelfLoops = Nothing,
            usesEveryRelationshipName = Just True
          },
      printExtendedFeedback = False,
      printSolution = True,
      timeout = Nothing,
      useNames = False,
      extraTexts = []
    }

{-|
points: 0.2
shared same instances and concept injection as task2026_13 (58/100)
variant 3: scenario variant, repairing a specific relationship violating the description
the number of finally assigned instances: 55
used LLM for story generation: qwen3.6-35b-a3b
used LLM for error injection: qwen3.5-397b-a17b
used LLM for scenario checking: qwen3.5-397b-a17b
used as: RepairCdFormInputCheckboxesUnAvailable-Quiz
-}
task2026_14 :: RepairCdConfig
task2026_14 = task2026_13
