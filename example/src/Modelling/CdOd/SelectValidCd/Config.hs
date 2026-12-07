-- |

module Modelling.CdOd.SelectValidCd.Config where

import Modelling.CdOd.RepairCd (
  WeakeningKind (..),
  )
import Modelling.CdOd.SelectValidCd (
  SelectValidCdConfig (..),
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
average generation time per instance: 24:00h
CPU usage: 400%
-}
task2023_05 :: SelectValidCdConfig
task2023_05 = SelectValidCdConfig {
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
    doubleRelationships = True,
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
  basePropertiesOfBaseCdOn = IllegalStructuralWeakening,
  cdConstraints = CdConstraints {
    anyCompositionCyclesInvolveInheritances = Just True,
    preventWholePartCycles = False,
    preventIsolatedClasses = False,
    onlyCommonMultiplicities = Nothing
    },
  classConfig = ClassConfig {
    classLimits = (5, 5),
    aggregationLimits = (1, Just 2),
    associationLimits = (2, Just 2),
    compositionLimits = (2, Just 2),
    inheritanceLimits = (1, Just 2),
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
  maxInstances = Just 4000,
  objectProperties = ObjectProperties {
    anonymousObjectProportion = 1 % 4,
    completelyInhabited = Just True,
    hasLimitedIsolatedObjects = False,
    hasSelfLoops = Just False,
    usesEveryRelationshipName = Just True
    },
  printExtendedFeedback = True,
  printSolution = True,
  shuffleEachCd = True,
  timeout = Nothing,
  extraTexts = []
  }

{-|
points: 0.15
average generation time per instance: 1:30h
CPU usage: 400%
-}
task2023_06 :: SelectValidCdConfig
task2023_06 = SelectValidCdConfig {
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
    invalidInheritanceLimits = True,
    reverseInheritances = False,
    reverseRelationships = False,
    selfInheritances = False,
    selfRelationships = False,
    wrongAssociationLimits = True,
    wrongCompositionLimits = False
    },
  articleToUse = UseDefiniteArticleWherePossible,
  basePropertiesOfBaseCdOn = IllegalStructuralWeakening,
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
    printNavigations = True
    },
  maxInstances = Just 4000,
  objectProperties = ObjectProperties {
    anonymousObjectProportion = 0 % 1,
    completelyInhabited = Just True,
    hasLimitedIsolatedObjects = False,
    hasSelfLoops = Just False,
    usesEveryRelationshipName = Just True
    },
  printExtendedFeedback = True,
  printSolution = True,
  shuffleEachCd = True,
  timeout = Nothing,
  extraTexts = []
  }

{-|
points: 0.15
average generation time per instance: 24:00h
CPU usage: 400%
-}
task2024_06 :: SelectValidCdConfig
task2024_06 = SelectValidCdConfig {
  allowedCdMutations = [
    AddRelationship,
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
    reverseRelationships = True,
    selfInheritances = False,
    selfRelationships = False,
    wrongAssociationLimits = False,
    wrongCompositionLimits = False
    },
  articleToUse = UseDefiniteArticleWherePossible,
  basePropertiesOfBaseCdOn = IllegalStructuralWeakening,
  cdConstraints = CdConstraints {
    anyCompositionCyclesInvolveInheritances = Just True,
    preventWholePartCycles = False,
    preventIsolatedClasses = False,
    onlyCommonMultiplicities = Nothing
    },
  classConfig = ClassConfig {
    classLimits = (5, 5),
    aggregationLimits = (1, Just 2),
    associationLimits = (2, Just 2),
    compositionLimits = (2, Just 2),
    inheritanceLimits = (1, Just 2),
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
  maxInstances = Just 4000,
  objectProperties = ObjectProperties {
    anonymousObjectProportion = 1 % 4,
    completelyInhabited = Just True,
    hasLimitedIsolatedObjects = False,
    hasSelfLoops = Nothing,
    usesEveryRelationshipName = Just True
    },
  printExtendedFeedback = True,
  printSolution = True,
  shuffleEachCd = True,
  timeout = Nothing,
  extraTexts = []
  }

{-|
points: 0.15
average generation time per instance: 3:18min
CPU usage: 278%
-}
task2024_07 :: SelectValidCdConfig
task2024_07 = SelectValidCdConfig {
  allowedCdMutations = [
    AddRelationship,
    RemoveRelationship,
    MutateRelationship ChangeKind,
    MutateRelationship FlipInheritance,
    MutateRelationship FlipNonInheritance
    ],
  allowedProperties = AllowedProperties {
    compositionCycles = False,
    doubleRelationships = True,
    inheritanceCycles = False,
    invalidInheritanceLimits = True,
    reverseInheritances = False,
    reverseRelationships = False,
    selfInheritances = False,
    selfRelationships = False,
    wrongAssociationLimits = False,
    wrongCompositionLimits = False
    },
  articleToUse = UseDefiniteArticleWherePossible,
  basePropertiesOfBaseCdOn = IllegalStructuralWeakening,
  cdConstraints = CdConstraints {
    anyCompositionCyclesInvolveInheritances = Nothing,
    preventWholePartCycles = False,
    preventIsolatedClasses = False,
    onlyCommonMultiplicities = Nothing
    },
  classConfig = ClassConfig {
    classLimits = (5, 5),
    aggregationLimits = (2, Just 2),
    associationLimits = (2, Just 2),
    compositionLimits = (2, Just 2),
    inheritanceLimits = (0, Just 1),
    relationshipLimits = (6, Just 7)
    },
  drawSettings = CdDrawSettings {
    omittedDefaults = OmittedDefaultMultiplicities {
      aggregationWholeOmittedDefaultMultiplicity = Just (0, Nothing),
      associationOmittedDefaultMultiplicity = Just (0, Nothing),
      compositionWholeOmittedDefaultMultiplicity = Nothing
      },
    printNames = True,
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
  shuffleEachCd = True,
  timeout = Nothing,
  extraTexts = []
  }

{-|
points: 0.15
average generation time per instance: 1:30h
CPU usage: 400%
-}
task2024_08 :: SelectValidCdConfig
task2024_08 = SelectValidCdConfig {
  allowedCdMutations = [
    MutateRelationship ChangeKind,
    MutateRelationship ChangeLimit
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
    wrongCompositionLimits = True
    },
  articleToUse = UseDefiniteArticleWherePossible,
  basePropertiesOfBaseCdOn = IllegalStructuralWeakening,
  cdConstraints = CdConstraints {
    anyCompositionCyclesInvolveInheritances = Nothing,
    preventWholePartCycles = False,
    preventIsolatedClasses = False,
    onlyCommonMultiplicities = Nothing
    },
  classConfig = ClassConfig {
    classLimits = (5, 5),
    aggregationLimits = (2, Just 2),
    associationLimits = (2, Just 2),
    compositionLimits = (2, Just 2),
    inheritanceLimits = (1, Just 1),
    relationshipLimits = (7, Just 7)
    },
  drawSettings = CdDrawSettings {
    omittedDefaults = OmittedDefaultMultiplicities {
      aggregationWholeOmittedDefaultMultiplicity = Just (0, Nothing),
      associationOmittedDefaultMultiplicity = Just (0, Nothing),
      compositionWholeOmittedDefaultMultiplicity = Nothing
      },
    printNames = True,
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
  shuffleEachCd = True,
  timeout = Nothing,
  extraTexts = []
  }

{-|
points: 0.08
average generation time per instance: 13:52h
CPU usage: 384%
-}
task2024_51 :: SelectValidCdConfig
task2024_51 = SelectValidCdConfig {
  allowedCdMutations = [
    AddRelationship,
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
    reverseRelationships = True,
    selfInheritances = False,
    selfRelationships = False,
    wrongAssociationLimits = False,
    wrongCompositionLimits = False
    },
  articleToUse = UseDefiniteArticleWherePossible,
  basePropertiesOfBaseCdOn = IllegalStructuralWeakening,
  cdConstraints = CdConstraints {
    anyCompositionCyclesInvolveInheritances = Just True,
    preventWholePartCycles = False,
    preventIsolatedClasses = False,
    onlyCommonMultiplicities = Nothing
    },
  classConfig = ClassConfig {
    classLimits = (5, 5),
    aggregationLimits = (1, Just 2),
    associationLimits = (1, Just 1),
    compositionLimits = (2, Just 2),
    inheritanceLimits = (1, Just 2),
    relationshipLimits = (6, Just 7)
    },
  drawSettings = CdDrawSettings {
    omittedDefaults = OmittedDefaultMultiplicities {
      aggregationWholeOmittedDefaultMultiplicity = Just (0, Nothing),
      associationOmittedDefaultMultiplicity = Just (0, Nothing),
      compositionWholeOmittedDefaultMultiplicity = Nothing
      },
    printNames = False,
    printNavigations = False
    },
  maxInstances = Just 2000,
  objectProperties = ObjectProperties {
    anonymousObjectProportion = 1 % 4,
    completelyInhabited = Just True,
    hasLimitedIsolatedObjects = False,
    hasSelfLoops = Nothing,
    usesEveryRelationshipName = Just True
    },
  printExtendedFeedback = True,
  printSolution = True,
  shuffleEachCd = False,
  timeout = Nothing,
  extraTexts = []
  }

{-|
points: 0.08
average generation time per instance: 11:32min
CPU usage: 317%
-}
task2024_52 :: SelectValidCdConfig
task2024_52 = SelectValidCdConfig {
  allowedCdMutations = [
    MutateRelationship ChangeKind,
    MutateRelationship ChangeLimit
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
  basePropertiesOfBaseCdOn = IllegalStructuralWeakening,
  cdConstraints = CdConstraints {
    anyCompositionCyclesInvolveInheritances = Nothing,
    preventWholePartCycles = False,
    preventIsolatedClasses = False,
    onlyCommonMultiplicities = Nothing
    },
  classConfig = ClassConfig {
    classLimits = (5, 5),
    aggregationLimits = (2, Just 2),
    associationLimits = (2, Just 2),
    compositionLimits = (2, Just 2),
    inheritanceLimits = (1, Just 1),
    relationshipLimits = (7, Just 7)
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
    anonymousObjectProportion = 0 % 1,
    completelyInhabited = Just True,
    hasLimitedIsolatedObjects = False,
    hasSelfLoops = Nothing,
    usesEveryRelationshipName = Just True
    },
  printExtendedFeedback = True,
  printSolution = True,
  shuffleEachCd = False,
  timeout = Nothing,
  extraTexts = []
  }

{-|
points: 0.15
the amount of generated instances: 100
maximum concurrent amount of tasks: 100
average generation time per instance on the cluster (without considering concurrency): 1:45:26h
total run time on the cluster (not including queuing time): 3:36:29h
average CPU usage: 232.17%
average memory usage: 2072.76 MB
used as: SelectValidCdFormInputCheckboxesUnAvailable-Quiz
-}
task2025_repeat_07 :: SelectValidCdConfig
task2025_repeat_07 = task2024_07

{-|
points: 0.15
the amount of generated instances: 100
maximum concurrent amount of tasks: 100
average generation time per instance on the cluster (without considering concurrency): 1:18:25h
total run time on the cluster (not including queuing time): 5:35:31h
average CPU usage: 165.28%
average memory usage: 1995.84 MB
used as: SelectValidCdFormInputCheckboxesUnAvailable-Quiz
-}
task2025_repeat_08 :: SelectValidCdConfig
task2025_repeat_08 = task2024_08

{-|
points: 0.15
the amount of generated instances: 100
maximum concurrent amount of tasks: 100
average generation time per instance on the cluster (without considering concurrency): 1:55:14h
total run time on the cluster (not including queuing time): 8:11:36h
average CPU usage: 161.79%
average memory usage: 1861.84 MB
used as: SelectValidCdFormInputCheckboxesUnAvailable-Quiz
-}
task2025_repeat_10 :: SelectValidCdConfig
task2025_repeat_10 = task2024_06

{-|
points: 0.1
the amount of generated instances: 100
maximum concurrent amount of tasks: 100
average generation time per instance on the cluster (without considering concurrency): 1:51:18h
total run time on the cluster (not including queuing time): 03:36:52h
average CPU usage: 234.29%
average memory usage: 2127.95 MB
used as: SelectValidCdUnAvailable-Quiz
-}
task2025_53 :: SelectValidCdConfig
task2025_53 = task2024_07

{-|
points: 0.1
the amount of generated instances: 100
maximum concurrent amount of tasks: 100
average generation time per instance on the cluster (without considering concurrency): 1:46:11h
total run time on the cluster (not including queuing time): 3:39:12h
average CPU usage: 234.93%
average memory usage: 2088.63 MB
used as: SelectValidCdFormInputCheckboxesUnAvailable-Quiz
-}
task2025_repeat_11 :: SelectValidCdConfig
task2025_repeat_11 = task2025_repeat_07

{-|
points: 0.15
the amount of generated instances: 100
maximum concurrent amount of tasks: 100
average generation time per instance on the cluster (without considering concurrency): 4:48min
total run time on the cluster (not including queuing time): 5:21min
average CPU usage: 107.23%
average memory usage: 1726.68 MB
used as: SelectValidCdFormInputCheckboxesUnAvailable-Quiz
-}
task2026_08 :: SelectValidCdConfig
task2026_08 = task2024_07

{-|
points: 0.15
the amount of generated instances: 100
maximum concurrent amount of tasks: 100
average generation time per instance on the cluster (without considering concurrency): 5:40min
total run time on the cluster (not including queuing time): 8:37min
average CPU usage: 108.01%
average memory usage: 1672.88 MB
used as: SelectValidCdFormInputCheckboxesUnAvailable-Quiz
-}
task2026_09 :: SelectValidCdConfig
task2026_09 = task2024_08

{-|
points: 0.15
the amount of generated instances: 100
maximum concurrent amount of tasks: 100
average generation time per instance on the cluster (without considering concurrency): 7:05min
total run time on the cluster (not including queuing time): 9:45min
average CPU usage: 105.24%
average memory usage: 1778.71 MB
used as: SelectValidCdFormInputCheckboxesUnAvailable-Quiz
-}
task2026_10 :: SelectValidCdConfig
task2026_10 = task2024_06

{-|
points: 0.2
the amount of generated instances: 100
maximum concurrent amount of tasks: 100
average generation time per instance on the cluster (without considering concurrency): 4:48min
total run time on the cluster (not including queuing time): 5:05min
average CPU usage: 108.15%
average memory usage: 1673.01 MB
A variant with concept injection.
the number of finally assigned instances: 17
concept-injection used LLM generator and evaluator: qwen3.5-397b-a17b
concept-injection used LLM formatter and translator: qwen3.6-35b-a3b
concept acceptance threshold for each dimension: 4/5
concept acceptance threshold for sum of dimensions: 18/20
average attempts of successful concept injection: 3.71
average time cost of successful concept injection: 641.7s
used as: SelectValidCdFormInputCheckboxesUnAvailable-Quiz
-}
task2026_12 :: SelectValidCdConfig
task2026_12 = SelectValidCdConfig
    { allowedCdMutations =
        [ AddRelationship,
          RemoveRelationship,
          MutateRelationship ChangeKind,
          MutateRelationship FlipNonInheritance
        ],
      allowedProperties =
        AllowedProperties
          { compositionCycles = False,
            doubleRelationships = True,
            inheritanceCycles = False,
            invalidInheritanceLimits = True,
            reverseInheritances = False,
            reverseRelationships = False,
            selfInheritances = False,
            selfRelationships = False,
            wrongAssociationLimits = False,
            wrongCompositionLimits = False
          },
      articleToUse = UseDefiniteArticleWherePossible,
      basePropertiesOfBaseCdOn = IllegalStructuralWeakening,
      cdConstraints =
        CdConstraints
          { anyCompositionCyclesInvolveInheritances = Nothing,
            preventWholePartCycles = True,
            preventIsolatedClasses = True,
            onlyCommonMultiplicities = Just True
          },
      classConfig =
        ClassConfig
          { classLimits = (5, 5),
            aggregationLimits = (1, Just 1),
            associationLimits = (3, Just 3),
            compositionLimits = (2, Just 2),
            inheritanceLimits = (0, Just 1),
            relationshipLimits = (6, Just 7)
          },
      drawSettings =
        CdDrawSettings
          { omittedDefaults =
              OmittedDefaultMultiplicities
                { aggregationWholeOmittedDefaultMultiplicity = Just (0, Nothing),
                  associationOmittedDefaultMultiplicity = Just (0, Nothing),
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
      printExtendedFeedback = True,
      printSolution = True,
      shuffleEachCd = True,
      timeout = Nothing,
      extraTexts = []
    }
