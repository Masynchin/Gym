module Domain.Exercise (Exercise, allExercises, allExercisesMap, groupByTarget) where

import Prelude

import Data.Array.NonEmpty (NonEmptyArray)
import Data.Foldable.Extra (groupMaybeMap)
import Data.Map as Map
import Data.Maybe (Maybe)
import Data.Tuple (Tuple(..))
import Domain.ContributionProfile (ContributionProfile)
import Domain.ContributionProfile as CP
import Domain.MuscleGroup (MuscleGroup(..))

-- TODO: differentiate by type: compound or isolation
type Exercise =
  { name :: String
  , perSetContribution :: ContributionProfile
  }

allExercises :: Array Exercise
allExercises =
  [ { name: "Bench Press"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Chest 1.0
          , Tuple FrontDelts 0.25
          , Tuple Triceps 0.5
          ]
    }
  , { name: "Incline Bench Press"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Chest 1.0
          , Tuple FrontDelts 0.25
          , Tuple Triceps 0.5
          ]
    }
  , { name: "Overhead Press"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple FrontDelts 1.0
          , Tuple Triceps 0.25
          , Tuple SideDelts 0.5
          ]
    }
  , { name: "Pull-Up"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Lats 1.0
          , Tuple Biceps 0.5
          , Tuple UpperBack 0.5
          ]
    }
  , { name: "Chin Up"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Lats 1.0
          , Tuple Biceps 0.5
          , Tuple UpperBack 0.25
          , Tuple RearDelts 0.25
          ]
    }
  , { name: "Seated Cable Row"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple UpperBack 0.85
          , Tuple Lats 0.7
          , Tuple RearDelts 0.25
          , Tuple Biceps 0.25
          ]
    }
  , { name: "Barbell Row"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple UpperBack 1.0
          , Tuple Lats 0.75
          , Tuple Biceps 0.25
          , Tuple RearDelts 0.25
          ]
    }
  , { name: "Squat"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Quads 1.0
          , Tuple Glutes 0.75
          , Tuple Hamstrings 0.25
          ]
    }
  , { name: "Romanian Deadlift"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Hamstrings 0.85
          , Tuple Glutes 0.6
          , Tuple LowerBack 0.4
          ]
    }
  , { name: "Stiff Leg Deadlift"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Hamstrings 1.0
          , Tuple Glutes 0.4
          ]
    }
  , { name: "Seated Barbell Wrist Curl"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Forearms 1.0
          ]
    }
  , { name: "Reverse Grip Barbell Wrist Curl"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Forearms 1.0
          ]
    }
  , { name: "Seated Leg Curl"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Hamstrings 1.0
          ]
    }
  , { name: "Lying Leg Curl"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Hamstrings 1.0
          ]
    }
  , { name: "Pendulum Squat"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Quads 1.0
          , Tuple Glutes 0.5
          ]
    }
  , { name: "Leg Extension"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Quads 1.0
          ]
    }
  , { name: "Zottman Curl"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Biceps 1.0
          , Tuple Forearms 0.5
          ]
    }
  , { name: "Seated Chest Press"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Chest 1.0
          , Tuple FrontDelts 0.5
          , Tuple Triceps 0.5
          ]
    }
  , { name: "Bicep Curl Machine"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Biceps 1.0
          , Tuple Forearms 0.25
          ]
    }
  , { name: "Cable Curl"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Biceps 1.0
          , Tuple Forearms 0.25
          ]
    }
  , { name: "Back Extension"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple LowerBack 0.75
          , Tuple Glutes 0.25
          , Tuple Hamstrings 0.25
          ]
    }
  , { name: "Machine Row"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple UpperBack 1.0
          , Tuple Forearms 0.25
          , Tuple RearDelts 0.25
          , Tuple Biceps 0.25
          ]
    }
  , { name: "Skullcrusher"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Triceps 1.0
          ]
    }
  , { name: "Overhead Tricep Extension"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Triceps 1.0
          ]
    }
  -- TODO: fix name to "Straight Bar", problems with width of front
  -- TODO: 1.0 is too much because of better alternatives (overhead)
  -- but <0.9 maybe too low, but 0.9 maybe too high?
  , { name: "Cable Tricep Extension (Bar)"
    , perSetContribution: CP.fromFoldable
        [ Tuple Triceps 0.9
        , Tuple Forearms 0.2
        ]
    }
  , { name: "Cable Tricep Extension (V-Bar)"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Triceps 0.9
          , Tuple Forearms 0.2
          ]
    }
  , { name: "Dumbbell Lateral Raise"
    , perSetContribution: CP.fromFoldable
        [ Tuple SideDelts 1.0
        , Tuple FrontDelts 0.25
        ]
    }
  , { name: "Single Arm Cable Lateral Raise"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple SideDelts 1.0
          ]
    }
  , { name: "Cable Crunch"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Abs 1.0
          ]
    }
  , { name: "Dragon Flag"
    , perSetContribution:
        CP.fromFoldable
          [ Tuple Abs 1.0
          ]
    }
  ]

allExercisesMap :: Map.Map String ContributionProfile
allExercisesMap = Map.fromFoldable $ (Tuple <$> _.name <*> _.perSetContribution) <$> allExercises

groupByTarget :: Array Exercise -> Array (Tuple MuscleGroup (NonEmptyArray Exercise))
groupByTarget =
  groupMaybeMap exerciseTargetMuscle identity
  where
  exerciseTargetMuscle :: Exercise -> Maybe MuscleGroup
  exerciseTargetMuscle = _.perSetContribution >>> CP.targetMuscle
