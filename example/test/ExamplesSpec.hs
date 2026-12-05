-- |

module ExamplesSpec where

import qualified Modelling.Auxiliary.Shuffle.All as All (
  ShuffleInstance (taskInstance),
  )

import Modelling.ActivityDiagram.EnterAS (
  checkEnterASConfig,
  )
import Modelling.ActivityDiagram.EnterAs.Config (
  task2023_35,
  task2023_36,
  task2024_41,
  task2024_42,
  task2024_68,
  task2024_69,
  task2025_44,
  task2025_repeat_55,
  task2025_45,
  task2025_repeat_56,
  task2025_64,
  task2025_repeat_57,
  )
import Modelling.ActivityDiagram.FindAuxiliaryPetriNodes (
  checkFindAuxiliaryPetriNodesConfig,
  )
import Modelling.ActivityDiagram.FindAuxiliaryPetriNodes.Config (
  task2023_41,
  task2023_42,
  task2024_47,
  task2024_48,
  task2024_72,
  task2024_73,
  task2025_50,
  task2025_repeat_64,
  task2025_51,
  task2025_repeat_65,
  task2025_67,
  task2025_repeat_66,
  )
import Modelling.ActivityDiagram.MatchAd (
  checkMatchAdConfig,
  )
import Modelling.ActivityDiagram.MatchAd.Config (
  task2023_31,
  task2023_32,
  task2024_37,
  task2024_38,
  task2024_67,
  task2025_39,
  task2025_repeat_49,
  task2025_40,
  task2025_repeat_50,
  )
import Modelling.ActivityDiagram.MatchPetri (
  checkMatchPetriConfig,
  )
import Modelling.ActivityDiagram.MatchPetri.Config (
  task2023_39,
  task2023_40,
  task2024_45,
  task2024_46,
  task2024_70,
  task2024_71,
  task2025_48,
  task2025_repeat_61,
  task2025_49,
  task2025_repeat_62,
  task2025_66,
  task2025_repeat_63,
  )
import Modelling.ActivityDiagram.SelectAS (
  checkSelectASConfig,
  )
import Modelling.ActivityDiagram.SelectAs.Config (
  task2023_33,
  task2023_34,
  task2024_39,
  task2024_40,
  task2025_41,
  task2025_repeat_51,
  task2025_42,
  task2025_repeat_52,
  task2025_43,
  task2025_repeat_53,
  task2025_63,
  task2025_repeat_54,
  )
import Modelling.ActivityDiagram.SelectPetri (
  checkSelectPetriConfig,
  )
import Modelling.ActivityDiagram.SelectPetri.Config (
  task2023_37,
  task2023_38,
  task2024_43,
  task2024_44,
  task2025_46,
  task2025_repeat_58,
  task2025_47,
  task2025_repeat_59,
  task2025_65,
  task2025_repeat_60,
  )
import Modelling.CdOd.DifferentNames (
  checkDifferentNamesConfig,
  )
import Modelling.CdOd.DifferentNames.Config (
  task2023_12,
  task2023_13,
  task2023_25,
  task2024_15,
  task2024_16,
  task2024_56,
  task2025_repeat_19,
  task2025_repeat_20,
  task2025_14,
  task2025_15,
  task2025_repeat_15,
  task2025_16,
  task2025_repeat_16,
  task2025_21,
  task2025_repeat_17,
  task2025_22,
  task2025_repeat_18,
  task2025_55,
  task2025_repeat_21,
  task2025_57,
  task2025_repeat_22,
  )
import Modelling.CdOd.MatchCdOd (
  checkMatchCdOdConfig,
  )
import Modelling.CdOd.MatchCdOd.Config (
  task2023_14,
  task2023_15,
  task2024_17,
  task2024_18,
  task2024_19,
  task2024_20,
  task2024_57,
  task2024_58,
  task2024_59,
  task2025_17,
  task2025_repeat_23,
  task2025_18,
  task2025_repeat_24,
  task2025_19,
  task2025_repeat_25,
  task2025_20,
  task2025_repeat_26,
  task2025_56,
  task2025_repeat_27,
  )
import Modelling.CdOd.NameCdError (
  checkNameCdErrorConfig,
  checkNameCdErrorInstance,
  )
import Modelling.CdOd.NameCdError.Config (
  task2023_09,
  task2023_10,
  task2024_10,
  task2024_11,
  task2024_54,
  task2025_repeat_04,
  task2025_repeat_05,
  task2025_54,
  task2025_repeat_06,
  task2026_04,
  task2026_05,
  task2026_06,
  task2026_07,
  )
import Modelling.CdOd.NameCdError.Instance (
  task2024_14,
  task2025_repeat_14,
  )
import Modelling.CdOd.RepairCd (
  checkRepairCdConfig,
  )
import Modelling.CdOd.RepairCd.Config (
  task2023_07,
  task2023_08,
  task2024_12,
  task2024_13,
  task2024_55,
  task2025_repeat_12,
  task2025_repeat_13,
  task2026_13,
  task2026_14,
  )
import Modelling.CdOd.SelectValidCd (
  checkSelectValidCdConfig,
  checkSelectValidCdInstance,
  )
import Modelling.CdOd.SelectValidCd.Config (
  task2023_05,
  task2023_06,
  task2024_06,
  task2024_07,
  task2024_08,
  task2024_51,
  task2024_52,
  task2025_repeat_07,
  task2025_repeat_08,
  task2025_repeat_10,
  task2025_53,
  task2025_repeat_11,
  task2026_08,
  task2026_09,
  task2026_10,
  task2026_12,
  )
import Modelling.CdOd.SelectValidCd.Instance (
  task2024_05,
  task2024_06picked,
  task2024_09,
  task2024_53,
  task2025_repeat_09,
  task2026_11,
  )
import Modelling.PetriNet.Concurrency (
  checkFindConcurrencyConfig,
  checkPickConcurrencyConfig,
  )
import Modelling.PetriNet.Conflict (
  checkPickConflictConfig,
  )
import Modelling.PetriNet.ConflictPlaces (
  checkFindConflictPlacesConfig,
  )
import Modelling.PetriNet.MatchToMath (
  checkGraphToMathConfig,
  checkMathConfig,
  )
import Modelling.PetriNet.PetriFindConcurrency.Config (
  task2023_23,
  task2024_32,
  task2024_33,
  task2024_62,
  task2024_63,
  task2025_34,
  task2025_repeat_43,
  task2025_35,
  task2025_repeat_44,
  )
import Modelling.PetriNet.PetriFindConflictPlaces.Config (
  task2023_24,
  task2023_26,
  task2024_34,
  task2024_35,
  task2024_36,
  task2024_64,
  task2024_65,
  task2024_66,
  task2025_36,
  task2025_repeat_45,
  task2025_37,
  task2025_repeat_46,
  task2025_38,
  task2025_repeat_47,
  task2025_62,
  task2025_repeat_48,
  )
import Modelling.PetriNet.PetriGraphToMath.Config (
  task2023_17,
  task2023_18,
  task2024_21,
  task2024_22,
  task2025_23,
  task2025_repeat_28,
  task2025_24,
  task2025_repeat_29,
  )
import Modelling.PetriNet.PetriMathToGraph.Config (
  task2023_19,
  task2023_20,
  task2024_23,
  task2024_24,
  task2025_25,
  task2025_repeat_30,
  task2025_26,
  task2025_repeat_31,
  )
import Modelling.PetriNet.PetriPickConcurrency.Config (
  task2023_21,
  task2024_29,
  task2025_31,
  task2025_repeat_38,
  task2025_60,
  task2025_repeat_39,
  )
import Modelling.PetriNet.PetriPickConflict.Config (
  task2023_22,
  task2023_16,
  task2024_30,
  task2024_31,
  task2025_32,
  task2025_repeat_40,
  task2025_33,
  task2025_repeat_41,
  task2025_61,
  task2025_repeat_42,
  )
import Modelling.PetriNet.Reach.Deadlock (
  checkDeadlockConfig,
  )
import Modelling.PetriNet.PetriDeadlock.Config (
  task2023_29,
  task2023_30,
  task2024_27,
  task2024_28,
  task2024_61,
  task2025_29,
  task2025_repeat_35,
  task2025_30,
  task2025_repeat_36,
  task2025_59,
  task2025_repeat_37,
  )
import Modelling.PetriNet.Reach.Reach (
  checkReachConfig,
  )
import Modelling.PetriNet.PetriReach.Config (
  task2023_27,
  task2023_28,
  task2024_25,
  task2024_26,
  task2024_60,
  task2025_27,
  task2025_repeat_32,
  task2025_28,
  task2025_repeat_33,
  task2025_58,
  task2025_repeat_34,
  )

import Test.Hspec

spec :: Spec
spec =
  describe "check config" $ do
    describe "2023" $ do
      it "task05" $
        checkSelectValidCdConfig task2023_05 `shouldBe` Nothing
      it "task06" $
        checkSelectValidCdConfig task2023_06 `shouldBe` Nothing
      it "task07" $
        checkRepairCdConfig task2023_07 `shouldBe` Nothing
      it "task08" $
        checkRepairCdConfig task2023_08 `shouldBe` Nothing
      it "task09" $
        checkNameCdErrorConfig task2023_09 `shouldBe` Nothing
      it "task10" $
        checkNameCdErrorConfig task2023_10 `shouldBe` Nothing
      it "task12" $
        checkDifferentNamesConfig task2023_12 `shouldBe` Nothing
      it "task13" $
        checkDifferentNamesConfig task2023_13 `shouldBe` Nothing
      it "task14" $
        checkMatchCdOdConfig task2023_14 `shouldBe` Nothing
      it "task15" $
        checkMatchCdOdConfig task2023_15 `shouldBe` Nothing
      it "task16" $
        checkPickConflictConfig task2023_16 `shouldBe` Nothing
      it "task17" $
        checkGraphToMathConfig task2023_17 `shouldBe` Nothing
      it "task18" $
        checkGraphToMathConfig task2023_18 `shouldBe` Nothing
      it "task19" $
        checkMathConfig task2023_19 `shouldBe` Nothing
      it "task20" $
        checkMathConfig task2023_20 `shouldBe` Nothing
      it "task21" $
        checkPickConcurrencyConfig task2023_21 `shouldBe` Nothing
      it "task22" $
        checkPickConflictConfig task2023_22 `shouldBe` Nothing
      it "task23" $
        checkFindConcurrencyConfig task2023_23 `shouldBe` Nothing
      it "task24" $
        checkFindConflictPlacesConfig task2023_24 `shouldBe` Nothing
      it "task25" $
        checkDifferentNamesConfig task2023_25 `shouldBe` Nothing
      it "task26" $
        checkFindConflictPlacesConfig task2023_26 `shouldBe` Nothing
      it "task27" $
        checkReachConfig task2023_27 `shouldBe` Nothing
      it "task28" $
        checkReachConfig task2023_28 `shouldBe` Nothing
      it "task29" $
        checkDeadlockConfig task2023_29 `shouldBe` Nothing
      it "task30" $
        checkDeadlockConfig task2023_30 `shouldBe` Nothing
      it "task31" $
        checkMatchAdConfig task2023_31 `shouldBe` Nothing
      it "task32" $
        checkMatchAdConfig task2023_32 `shouldBe` Nothing
      it "task33" $
        checkSelectASConfig task2023_33 `shouldBe` Nothing
      it "task34" $
        checkSelectASConfig task2023_34 `shouldBe` Nothing
      it "task35" $
        checkEnterASConfig task2023_35 `shouldBe` Nothing
      it "task36" $
        checkEnterASConfig task2023_36 `shouldBe` Nothing
      it "task37" $
        checkSelectPetriConfig task2023_37 `shouldBe` Nothing
      it "task38" $
        checkSelectPetriConfig task2023_38 `shouldBe` Nothing
      it "task39" $
        checkMatchPetriConfig task2023_39 `shouldBe` Nothing
      it "task40" $
        checkMatchPetriConfig task2023_40 `shouldBe` Nothing
      it "task41" $
        checkFindAuxiliaryPetriNodesConfig task2023_41 `shouldBe` Nothing
      it "task42" $
        checkFindAuxiliaryPetriNodesConfig task2023_42 `shouldBe` Nothing
    describe "2024" $ do
      it "task05" $
        checkSelectValidCdInstance task2024_05 `shouldBe` Nothing
      it "task06" $
        checkSelectValidCdConfig task2024_06 `shouldBe` Nothing
      it "task06 picked" $
        checkSelectValidCdInstance (All.taskInstance task2024_06picked)
        `shouldBe` Nothing
      it "task07" $
        checkSelectValidCdConfig task2024_07 `shouldBe` Nothing
      it "task08" $
        checkSelectValidCdConfig task2024_08 `shouldBe` Nothing
      it "task09" $
        checkSelectValidCdInstance (All.taskInstance task2024_09)
        `shouldBe` Nothing
      it "task10" $
        checkNameCdErrorConfig task2024_10 `shouldBe` Nothing
      it "task11" $
        checkNameCdErrorConfig task2024_11 `shouldBe` Nothing
      it "task12" $
        checkRepairCdConfig task2024_12 `shouldBe` Nothing
      it "task13" $
        checkRepairCdConfig task2024_13 `shouldBe` Nothing
      it "task14" $
        checkNameCdErrorInstance True (All.taskInstance task2024_14)
        `shouldBe` Nothing
      it "task15" $
        checkDifferentNamesConfig task2024_15 `shouldBe` Nothing
      it "task16" $
        checkDifferentNamesConfig task2024_16 `shouldBe` Nothing
      it "task17" $
        checkMatchCdOdConfig task2024_17 `shouldBe` Nothing
      it "task18" $
        checkMatchCdOdConfig task2024_18 `shouldBe` Nothing
      it "task19" $
        checkMatchCdOdConfig task2024_19 `shouldBe` Nothing
      it "task20" $
        checkMatchCdOdConfig task2024_20 `shouldBe` Nothing
      it "task21" $
        checkGraphToMathConfig task2024_21 `shouldBe` Nothing
      it "task22" $
        checkGraphToMathConfig task2024_22 `shouldBe` Nothing
      it "task23" $
        checkMathConfig task2024_23 `shouldBe` Nothing
      it "task24" $
        checkMathConfig task2024_24 `shouldBe` Nothing
      it "task25" $
        checkReachConfig task2024_25 `shouldBe` Nothing
      it "task26" $
        checkReachConfig task2024_26 `shouldBe` Nothing
      it "task27" $
        checkDeadlockConfig task2024_27 `shouldBe` Nothing
      it "task28" $
        checkDeadlockConfig task2024_28 `shouldBe` Nothing
      it "task29" $
        checkPickConcurrencyConfig task2024_29 `shouldBe` Nothing
      it "task30" $
        checkPickConflictConfig task2024_30 `shouldBe` Nothing
      it "task31" $
        checkPickConflictConfig task2024_31 `shouldBe` Nothing
      it "task32" $
        checkFindConcurrencyConfig task2024_32 `shouldBe` Nothing
      it "task33" $
        checkFindConcurrencyConfig task2024_33 `shouldBe` Nothing
      it "task34" $
        checkFindConflictPlacesConfig task2024_34 `shouldBe` Nothing
      it "task35" $
        checkFindConflictPlacesConfig task2024_35 `shouldBe` Nothing
      it "task36" $
        checkFindConflictPlacesConfig task2024_36 `shouldBe` Nothing
      it "task37" $
        checkMatchAdConfig task2024_37 `shouldBe` Nothing
      it "task38" $
        checkMatchAdConfig task2024_38 `shouldBe` Nothing
      it "task39" $
        checkSelectASConfig task2024_39 `shouldBe` Nothing
      it "task40" $
        checkSelectASConfig task2024_40 `shouldBe` Nothing
      it "task41" $
        checkEnterASConfig task2024_41 `shouldBe` Nothing
      it "task42" $
        checkEnterASConfig task2024_42 `shouldBe` Nothing
      it "task43" $
        checkSelectPetriConfig task2024_43 `shouldBe` Nothing
      it "task44" $
        checkSelectPetriConfig task2024_44 `shouldBe` Nothing
      it "task45" $
        checkMatchPetriConfig task2024_45 `shouldBe` Nothing
      it "task46" $
        checkMatchPetriConfig task2024_46 `shouldBe` Nothing
      it "task47" $
        checkFindAuxiliaryPetriNodesConfig task2024_47 `shouldBe` Nothing
      it "task48" $
        checkFindAuxiliaryPetriNodesConfig task2024_48 `shouldBe` Nothing
      it "task51" $
        checkSelectValidCdConfig task2024_51 `shouldBe` Nothing
      it "task52" $
        checkSelectValidCdConfig task2024_52 `shouldBe` Nothing
      it "task53" $
        checkSelectValidCdInstance (All.taskInstance task2024_53)
        `shouldBe` Nothing
      it "task54" $
        checkNameCdErrorConfig task2024_54 `shouldBe` Nothing
      it "task55" $
        checkRepairCdConfig task2024_55 `shouldBe` Nothing
      it "task56" $
        checkDifferentNamesConfig task2024_56 `shouldBe` Nothing
      it "task57" $
        checkMatchCdOdConfig task2024_57 `shouldBe` Nothing
      it "task58" $
        checkMatchCdOdConfig task2024_58 `shouldBe` Nothing
      it "task59" $
        checkMatchCdOdConfig task2024_59 `shouldBe` Nothing
      it "task60" $
        checkReachConfig task2024_60 `shouldBe` Nothing
      it "task61" $
        checkDeadlockConfig task2024_61 `shouldBe` Nothing
      it "task62" $
        checkFindConcurrencyConfig task2024_62 `shouldBe` Nothing
      it "task63" $
        checkFindConcurrencyConfig task2024_63 `shouldBe` Nothing
      it "task64" $
        checkFindConflictPlacesConfig task2024_64 `shouldBe` Nothing
      it "task65" $
        checkFindConflictPlacesConfig task2024_65 `shouldBe` Nothing
      it "task66" $
        checkFindConflictPlacesConfig task2024_66 `shouldBe` Nothing
      it "task67" $
        checkMatchAdConfig task2024_67 `shouldBe` Nothing
      it "task68" $
        checkEnterASConfig task2024_68 `shouldBe` Nothing
      it "task69" $
        checkEnterASConfig task2024_69 `shouldBe` Nothing
      it "task70" $
        checkMatchPetriConfig task2024_70 `shouldBe` Nothing
      it "task71" $
        checkMatchPetriConfig task2024_71 `shouldBe` Nothing
      it "task72" $
        checkFindAuxiliaryPetriNodesConfig task2024_72 `shouldBe` Nothing
      it "task73" $
        checkFindAuxiliaryPetriNodesConfig task2024_73 `shouldBe` Nothing
    describe "2025" $ do
      it "task14" $
        checkDifferentNamesConfig task2025_14 `shouldBe` Nothing
      it "task15" $
        checkDifferentNamesConfig task2025_15 `shouldBe` Nothing
      it "task16" $
        checkDifferentNamesConfig task2025_16 `shouldBe` Nothing
      it "task17" $
        checkMatchCdOdConfig task2025_17 `shouldBe` Nothing
      it "task18" $
        checkMatchCdOdConfig task2025_18 `shouldBe` Nothing
      it "task19" $
        checkMatchCdOdConfig task2025_19 `shouldBe` Nothing
      it "task20" $
        checkMatchCdOdConfig task2025_20 `shouldBe` Nothing
      it "task21" $
        checkDifferentNamesConfig task2025_21 `shouldBe` Nothing
      it "task22" $
        checkDifferentNamesConfig task2025_22 `shouldBe` Nothing
      it "task23" $
        checkGraphToMathConfig task2025_23 `shouldBe` Nothing
      it "task24" $
        checkGraphToMathConfig task2025_24 `shouldBe` Nothing
      it "task25" $
        checkMathConfig task2025_25 `shouldBe` Nothing
      it "task26" $
        checkMathConfig task2025_26 `shouldBe` Nothing
      it "task27" $
        checkReachConfig task2025_27 `shouldBe` Nothing
      it "task28" $
        checkReachConfig task2025_28 `shouldBe` Nothing
      it "task29" $
        checkDeadlockConfig task2025_29 `shouldBe` Nothing
      it "task30" $
        checkDeadlockConfig task2025_30 `shouldBe` Nothing
      it "task31" $
        checkPickConcurrencyConfig task2025_31 `shouldBe` Nothing
      it "task32" $
        checkPickConflictConfig task2025_32 `shouldBe` Nothing
      it "task33" $
        checkPickConflictConfig task2025_33 `shouldBe` Nothing
      it "task34" $
        checkFindConcurrencyConfig task2025_34 `shouldBe` Nothing
      it "task35" $
        checkFindConcurrencyConfig task2025_35 `shouldBe` Nothing
      it "task36" $
        checkFindConflictPlacesConfig task2025_36 `shouldBe` Nothing
      it "task37" $
        checkFindConflictPlacesConfig task2025_37 `shouldBe` Nothing
      it "task38" $
        checkFindConflictPlacesConfig task2025_38 `shouldBe` Nothing
      it "task39" $
        checkMatchAdConfig task2025_39 `shouldBe` Nothing
      it "task40" $
        checkMatchAdConfig task2025_40 `shouldBe` Nothing
      it "task41" $
        checkSelectASConfig task2025_41 `shouldBe` Nothing
      it "task42" $
        checkSelectASConfig task2025_42 `shouldBe` Nothing
      it "task43" $
        checkSelectASConfig task2025_43 `shouldBe` Nothing
      it "task44" $
        checkEnterASConfig task2025_44 `shouldBe` Nothing
      it "task45" $
        checkEnterASConfig task2025_45 `shouldBe` Nothing
      it "task46" $
        checkSelectPetriConfig task2025_46 `shouldBe` Nothing
      it "task47" $
        checkSelectPetriConfig task2025_47 `shouldBe` Nothing
      it "task48" $
        checkMatchPetriConfig task2025_48 `shouldBe` Nothing
      it "task49" $
        checkMatchPetriConfig task2025_49 `shouldBe` Nothing
      it "task50" $
        checkFindAuxiliaryPetriNodesConfig task2025_50 `shouldBe` Nothing
      it "task51" $
        checkFindAuxiliaryPetriNodesConfig task2025_51 `shouldBe` Nothing
      it "task53" $
        checkSelectValidCdConfig task2025_53 `shouldBe` Nothing
      it "task54" $
        checkNameCdErrorConfig task2025_54 `shouldBe` Nothing
      it "task55" $
        checkDifferentNamesConfig task2025_55 `shouldBe` Nothing
      it "task56" $
        checkMatchCdOdConfig task2025_56 `shouldBe` Nothing
      it "task57" $
        checkDifferentNamesConfig task2025_57 `shouldBe` Nothing
      it "task58" $
        checkReachConfig task2025_58 `shouldBe` Nothing
      it "task59" $
        checkDeadlockConfig task2025_59 `shouldBe` Nothing
      it "task60" $
        checkPickConcurrencyConfig task2025_60 `shouldBe` Nothing
      it "task61" $
        checkPickConflictConfig task2025_61 `shouldBe` Nothing
      it "task62" $
        checkFindConflictPlacesConfig task2025_62 `shouldBe` Nothing
      it "task63" $
        checkSelectASConfig task2025_63 `shouldBe` Nothing
      it "task64" $
        checkEnterASConfig task2025_64 `shouldBe` Nothing
      it "task65" $
        checkSelectPetriConfig task2025_65 `shouldBe` Nothing
      it "task66" $
        checkMatchPetriConfig task2025_66 `shouldBe` Nothing
      it "task67" $
        checkFindAuxiliaryPetriNodesConfig task2025_67 `shouldBe` Nothing
    describe "2025_repeat" $ do
      it "task04" $
        checkNameCdErrorConfig task2025_repeat_04 `shouldBe` Nothing
      it "task05" $
        checkNameCdErrorConfig task2025_repeat_05 `shouldBe` Nothing
      it "task06" $
        checkNameCdErrorConfig task2025_repeat_06 `shouldBe` Nothing
      it "task07" $
        checkSelectValidCdConfig task2025_repeat_07 `shouldBe` Nothing
      it "task08" $
        checkSelectValidCdConfig task2025_repeat_08 `shouldBe` Nothing
      it "task09" $
        checkSelectValidCdInstance (All.taskInstance task2025_repeat_09)
        `shouldBe` Nothing
      it "task10" $
        checkSelectValidCdConfig task2025_repeat_10 `shouldBe` Nothing
      it "task11" $
        checkSelectValidCdConfig task2025_repeat_11 `shouldBe` Nothing
      it "task12" $
        checkRepairCdConfig task2025_repeat_12 `shouldBe` Nothing
      it "task13" $
        checkRepairCdConfig task2025_repeat_13 `shouldBe` Nothing
      it "task14" $
        checkNameCdErrorInstance True (All.taskInstance task2025_repeat_14)
        `shouldBe` Nothing
      it "task15" $
        checkDifferentNamesConfig task2025_repeat_15 `shouldBe` Nothing
      it "task16" $
        checkDifferentNamesConfig task2025_repeat_16 `shouldBe` Nothing
      it "task17" $
        checkDifferentNamesConfig task2025_repeat_17 `shouldBe` Nothing
      it "task18" $
        checkDifferentNamesConfig task2025_repeat_18 `shouldBe` Nothing
      it "task19" $
        checkDifferentNamesConfig task2025_repeat_19 `shouldBe` Nothing
      it "task20" $
        checkDifferentNamesConfig task2025_repeat_20 `shouldBe` Nothing
      it "task21" $
        checkDifferentNamesConfig task2025_repeat_21 `shouldBe` Nothing
      it "task22" $
        checkDifferentNamesConfig task2025_repeat_22 `shouldBe` Nothing
      it "task23" $
        checkMatchCdOdConfig task2025_repeat_23 `shouldBe` Nothing
      it "task24" $
        checkMatchCdOdConfig task2025_repeat_24 `shouldBe` Nothing
      it "task25" $
        checkMatchCdOdConfig task2025_repeat_25 `shouldBe` Nothing
      it "task26" $
        checkMatchCdOdConfig task2025_repeat_26 `shouldBe` Nothing
      it "task27" $
        checkMatchCdOdConfig task2025_repeat_27 `shouldBe` Nothing
      it "task28" $
        checkGraphToMathConfig task2025_repeat_28 `shouldBe` Nothing
      it "task29" $
        checkGraphToMathConfig task2025_repeat_29 `shouldBe` Nothing
      it "task30" $
        checkMathConfig task2025_repeat_30 `shouldBe` Nothing
      it "task31" $
        checkMathConfig task2025_repeat_31 `shouldBe` Nothing
      it "task32" $
        checkReachConfig task2025_repeat_32 `shouldBe` Nothing
      it "task33" $
        checkReachConfig task2025_repeat_33 `shouldBe` Nothing
      it "task34" $
        checkReachConfig task2025_repeat_34 `shouldBe` Nothing
      it "task35" $
        checkDeadlockConfig task2025_repeat_35 `shouldBe` Nothing
      it "task36" $
        checkDeadlockConfig task2025_repeat_36 `shouldBe` Nothing
      it "task37" $
        checkDeadlockConfig task2025_repeat_37 `shouldBe` Nothing
      it "task38" $
        checkPickConcurrencyConfig task2025_repeat_38 `shouldBe` Nothing
      it "task39" $
        checkPickConcurrencyConfig task2025_repeat_39 `shouldBe` Nothing
      it "task40" $
        checkPickConflictConfig task2025_repeat_40 `shouldBe` Nothing
      it "task41" $
        checkPickConflictConfig task2025_repeat_41 `shouldBe` Nothing
      it "task42" $
        checkPickConflictConfig task2025_repeat_42 `shouldBe` Nothing
      it "task43" $
        checkFindConcurrencyConfig task2025_repeat_43 `shouldBe` Nothing
      it "task44" $
        checkFindConcurrencyConfig task2025_repeat_44 `shouldBe` Nothing
      it "task45" $
        checkFindConflictPlacesConfig task2025_repeat_45 `shouldBe` Nothing
      it "task46" $
        checkFindConflictPlacesConfig task2025_repeat_46 `shouldBe` Nothing
      it "task47" $
        checkFindConflictPlacesConfig task2025_repeat_47 `shouldBe` Nothing
      it "task48" $
        checkFindConflictPlacesConfig task2025_repeat_48 `shouldBe` Nothing
      it "task49" $
        checkMatchAdConfig task2025_repeat_49 `shouldBe` Nothing
      it "task50" $
        checkMatchAdConfig task2025_repeat_50 `shouldBe` Nothing
      it "task51" $
        checkSelectASConfig task2025_repeat_51 `shouldBe` Nothing
      it "task52" $
        checkSelectASConfig task2025_repeat_52 `shouldBe` Nothing
      it "task53" $
        checkSelectASConfig task2025_repeat_53 `shouldBe` Nothing
      it "task54" $
        checkSelectASConfig task2025_repeat_54 `shouldBe` Nothing
      it "task55" $
        checkEnterASConfig task2025_repeat_55 `shouldBe` Nothing
      it "task56" $
        checkEnterASConfig task2025_repeat_56 `shouldBe` Nothing
      it "task57" $
        checkEnterASConfig task2025_repeat_57 `shouldBe` Nothing
      it "task58" $
        checkSelectPetriConfig task2025_repeat_58 `shouldBe` Nothing
      it "task59" $
        checkSelectPetriConfig task2025_repeat_59 `shouldBe` Nothing
      it "task60" $
        checkSelectPetriConfig task2025_repeat_60 `shouldBe` Nothing
      it "task61" $
        checkMatchPetriConfig task2025_repeat_61 `shouldBe` Nothing
      it "task62" $
        checkMatchPetriConfig task2025_repeat_62 `shouldBe` Nothing
      it "task63" $
        checkMatchPetriConfig task2025_repeat_63 `shouldBe` Nothing
      it "task64" $
        checkFindAuxiliaryPetriNodesConfig task2025_repeat_64 `shouldBe` Nothing
      it "task65" $
        checkFindAuxiliaryPetriNodesConfig task2025_repeat_65 `shouldBe` Nothing
      it "task66" $
        checkFindAuxiliaryPetriNodesConfig task2025_repeat_66 `shouldBe` Nothing
    describe "2026" $ do
      it "task04" $
        checkNameCdErrorConfig task2026_04 `shouldBe` Nothing
      it "task05" $
        checkNameCdErrorConfig task2026_05 `shouldBe` Nothing
      it "task06" $
        checkNameCdErrorConfig task2026_06 `shouldBe` Nothing
      it "task07" $
        checkNameCdErrorConfig task2026_07 `shouldBe` Nothing
      it "task08" $
        checkSelectValidCdConfig task2026_08 `shouldBe` Nothing
      it "task09" $
        checkSelectValidCdConfig task2026_09 `shouldBe` Nothing
      it "task10" $
        checkSelectValidCdConfig task2026_10 `shouldBe` Nothing
      it "task11" $
        checkSelectValidCdInstance (All.taskInstance task2026_11)
        `shouldBe` Nothing
      it "task12" $
        checkSelectValidCdConfig task2026_12 `shouldBe` Nothing
      it "task13" $
        checkRepairCdConfig task2026_13 `shouldBe` Nothing
      it "task14" $
        checkRepairCdConfig task2026_14 `shouldBe` Nothing
