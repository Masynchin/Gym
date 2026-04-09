module Domain.MuscleGroup
  ( MuscleGroup(..)
  , allMuscles
  , muscleGroupId
  ) where

import Prelude

import Data.Bounded.Generic (genericBottom)
import Data.Enum.Generic (genericSucc)
import Data.Generic.Rep (class Generic)
import Data.Tuple (Tuple(..))
import Data.Unfoldable (unfoldr)

data MuscleGroup
  = Chest
  | FrontDelts
  | SideDelts
  | RearDelts
  | Triceps
  | Biceps
  | Forearms
  | Lats
  | UpperBack
  | LowerBack
  | Quads
  | Hamstrings
  | Glutes
  | Calves
  | Abs

derive instance Eq MuscleGroup
derive instance Ord MuscleGroup
derive instance Generic MuscleGroup _

instance showMuscleGroup :: Show MuscleGroup where
  show = case _ of
    Chest -> "Chest"
    FrontDelts -> "Front delts"
    SideDelts -> "Side delts"
    RearDelts -> "Rear delts"
    Triceps -> "Triceps"
    Biceps -> "Biceps"
    Forearms -> "Forearms"
    Lats -> "Lats"
    UpperBack -> "Upper back"
    LowerBack -> "Lower back"
    Quads -> "Quads"
    Hamstrings -> "Hamstrings"
    Glutes -> "Glutes"
    Calves -> "Calves"
    Abs -> "Abs"

-- https://stackoverflow.com/a/74462900
allMuscles :: Array MuscleGroup
allMuscles = unfoldr (map <$> Tuple <*> genericSucc) genericBottom

muscleGroupId :: MuscleGroup -> String
muscleGroupId = case _ of
  Chest -> "chest"
  FrontDelts -> "front-delts"
  SideDelts -> "side-delts"
  RearDelts -> "rear-delts"
  Triceps -> "triceps"
  Biceps -> "biceps"
  Forearms -> "forearms"
  Lats -> "lats"
  UpperBack -> "upper-back"
  LowerBack -> "lower-back"
  Quads -> "quads"
  Hamstrings -> "hamstrings"
  Glutes -> "glutes"
  Calves -> "calves"
  Abs -> "abs"
