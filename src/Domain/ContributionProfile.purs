module Domain.ContributionProfile
  ( ContributionProfile
  , fromFoldable
  , scale
  , muscleVolume
  , targetMuscle
  , total
  ) where

import Prelude

import Data.Foldable (class Foldable, fold, maximumBy)
import Data.Function (on)
import Data.Map as Map
import Data.Maybe (Maybe)
import Data.Monoid (power)
import Data.Tuple (Tuple, fst, snd)
import Domain.MuscleGroup (MuscleGroup)

type Volume = Number

newtype ContributionProfile = ContributionProfile (Map.Map MuscleGroup Volume)

unwrap :: ContributionProfile -> Map.Map MuscleGroup Volume
unwrap (ContributionProfile profile) = profile

wrap :: Map.Map MuscleGroup Volume -> ContributionProfile
wrap = ContributionProfile

blackbird ∷ ∀ a b c d e. Semigroupoid e ⇒ e b a → (d → e c b) → d → e c a
blackbird = (<<<) <<< (<<<)

infixr 9 blackbird as ...

instance Semigroup ContributionProfile where
  append = wrap ... Map.unionWith (+) `on` unwrap

instance Monoid ContributionProfile where
  mempty = wrap Map.empty

fromFoldable :: forall f. Foldable f => f (Tuple MuscleGroup Volume) -> ContributionProfile
fromFoldable = wrap <<< Map.fromFoldable

total :: forall f. Foldable f => f ContributionProfile -> ContributionProfile
total = fold

scale :: ContributionProfile -> Int -> ContributionProfile
scale = power

muscleVolume :: ContributionProfile -> MuscleGroup -> Maybe Number
muscleVolume = flip Map.lookup <<< unwrap

targetMuscle :: ContributionProfile -> Maybe MuscleGroup
targetMuscle =
  unwrap
    >>> (\v -> Map.toUnfoldable v :: Array _)
    >>> maximumBy (comparing snd)
    >>> map fst
