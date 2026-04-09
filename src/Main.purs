module Main where

import Prelude

import Control.Alt ((<|>))
import Data.Array ((:))
import Data.Array as Array
import Data.Array.NonEmpty.Internal (NonEmptyArray)
import Data.Date (Date, day, month, year)
import Data.Enum (fromEnum)
import Data.Foldable (intercalate)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..), uncurry)
import Domain.ContributionProfile (ContributionProfile)
import Domain.ContributionProfile as CP
import Domain.Exercise (Exercise, allExercises, allExercisesMap)
import Domain.Exercise as E
import Domain.MuscleGroup (MuscleGroup, allMuscles, muscleGroupId)
import Effect (Effect)
import Effect.Now (nowDate)
import Flame (Update)
import Flame as F
import Flame.Html.Attribute as HA
import Flame.Html.Element as HE
import Flame.Types (Html)
import Web.DOM.ParentNode (QuerySelector(..))

-- DOMAIN

type Volume = Number

type ExerciseSets = Map.Map String Int
type TrainingDate = String

-- TODO: use Date for trainingDay instead of String
type Model =
  { trainingDay :: String
  , trainingSets :: Map.Map String ExerciseSets
  }

data Message
  = Increment String
  | Decrement String
  | SetTrainingDay String

-- PURE CALCULATION

selectedDaySets :: Model -> ExerciseSets
selectedDaySets model = fromMaybe Map.empty $ Map.lookup model.trainingDay model.trainingSets

-- TODO: here we apply only Inc/Dec from Message, should be restricted using purescript-variant
applySetForSelectedDay :: Model -> Message -> Model
applySetForSelectedDay model =
  case _ of
    Increment exerciseName -> model { trainingSets = Map.alter (map $ alterSets (_ + 1) exerciseName) model.trainingDay model.trainingSets }
    Decrement exerciseName -> model { trainingSets = Map.alter (map $ alterSets (_ - 1) exerciseName) model.trainingDay model.trainingSets }
    _ -> model -- bullshit

alterSets :: (Int -> Int) -> String -> ExerciseSets -> ExerciseSets
alterSets f = Map.alter (Just <<< max 0 <<< f <<< fromMaybe 0)

totalProfile :: Model -> ContributionProfile
totalProfile model =
  CP.total $ Map.values $ Map.intersectionWith CP.scale allExercisesMap $ selectedDaySets model

-- TODO: include in model and make configurable for each muscle group
targetMin :: Volume
targetMin = 12.0

targetMax :: Volume
targetMax = 20.0

data RangePosition
  = Below
  | Within
  | Above

inRange :: forall a. Ord a => a -> a -> a -> RangePosition
inRange min max v
  | v < min = Below
  | v > max = Above
  | otherwise = Within

classifyVolume :: Volume -> String
classifyVolume v =
  case inRange targetMin targetMax v of
    Below -> "below target"
    Above -> "above target"
    Within -> "within target"

formatVolume :: Volume -> String
formatVolume = show

-- TODO: remove hardcoded targetMax
progressPercent :: Volume -> Number
progressPercent = (_ * 100.0) <<< clamp 0.0 1.0 <<< (_ / targetMax)

-- APP

init :: String -> Model
init trainingDay =
  { trainingDay: trainingDay
  , trainingSets: Map.fromFoldable [ Tuple trainingDay emptyExercises ]
  }

emptyExercises :: ExerciseSets
emptyExercises = allExercises <#> (\e -> Tuple e.name 0) # Map.fromFoldable

update :: Update Model Message
update model = F.noMessages <<< case _ of
  inc@(Increment _) -> applySetForSelectedDay model inc
  dec@(Decrement _) -> applySetForSelectedDay model dec
  SetTrainingDay date -> model { trainingDay = date, trainingSets = Map.alter (_ <|> Just emptyExercises) date model.trainingSets }

-- TODO: sort grouped exercises by muscle group as in `allMuscles`
view :: Model -> Html Message
view model =
  HE.main_
    [ HE.h1_ [ HE.text "Muscle Volume Calculator" ]
    , HE.h2_ [ HE.text "Training day" ]
    , HE.div_ (renderTrainingDay model)
    , HE.h2_ [ HE.text "Exercises" ]
    , HE.div [ HA.style { display: "grid", gridTemplateColumns: "repeat(2, minmax(0, 1fr))", gap: "24px", alignItems: "stretch" } ] (renderMuscleGroupExercises model $ E.groupByTarget $ allExercises)
    , HE.h2_ [ HE.text "Targeted muscles" ]
    , HE.div_ (renderProfile $ totalProfile model)
    ]

-- FIXME: remove hardcoded dates
renderTrainingDay :: Model -> Array (Html Message)
renderTrainingDay model =
  [ HE.label [ HA.for "select-training-day" ] [ HE.text "Choose the training day:" ]
  , HE.input [ HA.onInput SetTrainingDay, HA.type' "date", HA.id "select-training-day", HA.name "select-training-day", HA.value model.trainingDay, HA.min "2026-04-01", HA.max "2026-04-07" ]
  ]

-- TODO: make it as form input, and each sets field its field input
renderMuscleGroupExercises :: Model -> Array (Tuple MuscleGroup (NonEmptyArray Exercise)) -> Array (Html Message)
renderMuscleGroupExercises model =
  map \(Tuple muscleGroup exercises) ->
    HE.section_ $
      HE.h3_ [ HE.text $ show $ muscleGroup ] : (exercises <#> exerciseRow model # Array.fromFoldable)

-- TODO: min-width of 240px degrades on large exercise name.
-- And also on phone-layout. Instead, on tiny width exercise name and its counter
-- can be grouped vertically, instead of been one large row
-- TODO: provide aria-label for button in "Increase/Decrease {exerciseName} sets"
-- TODO: make counter <input type="number"> or role="spinbutton"
-- TODO: make each row in form of role="group" with aria-labelledby, or
-- use <fieldset> with <legend> (each exercise as a labeled numeric input row)
-- TODO: focus on counter after change (preffered), or add a aria-live: polite region
-- that says something like “Bench Press sets increased to 3. Chest total now 6.0 of 20”
-- TODO: `role="heading"` for span of muscle group?
exerciseRow :: Model -> Exercise -> Html Message
exerciseRow model exercise =
  let
    count = fromMaybe 0 $ Map.lookup exercise.name $ selectedDaySets model
  in
    HE.div [ HA.style { display: "flex", alignItems: "center", gap: "12px", margin: "8px 0" } ]
      [ HE.span [ HA.style { minWidth: "240px" } ] [ HE.text exercise.name ]
      , HE.button [ HA.onClick (Decrement exercise.name) ] [ HE.text "-" ]
      , HE.span [ HA.style { minWidth: "40px", textAlign: "center" } ] [ HE.text (show count) ]
      , HE.button [ HA.onClick (Increment exercise.name) ] [ HE.text "+" ]
      , HE.span_ [ HE.text "sets" ]
      ]

-- TODO: move to Contrib
mapProduct :: forall f a b. Functor f => (a -> b) -> f a -> f (Tuple a b)
mapProduct f = map (Tuple <*> f)

renderProfile :: ContributionProfile -> Array (Html Message)
renderProfile profile =
  allMuscles
    # mapProduct (fromMaybe 0.0 <<< CP.muscleVolume profile)
    # Array.concatMap (uncurry renderMuscleRow)

-- TODO: separate muscle group, volume, and description of targeted bounds
-- into each own tag. After that, maybe to style ":" at the of the muscle name
-- as css, for readability
renderMuscleRow :: MuscleGroup -> Volume -> Array (Html Message)
renderMuscleRow muscle volume =
  let
    status = classifyVolume volume
    clampedVolume = clamp 0.0 targetMax volume
    progressId = "muscle-" <> muscleGroupId muscle
  in
    [ HE.label
        [ HA.for progressId
        , HA.style
            { display: "block"
            , marginTop: "12px"

            }
        ]
        [ HE.text (show muscle <> ": " <> formatVolume volume <> " sets (" <> status <> ")") ]

    , HE.progress
        [ HA.id progressId
        , HA.value (show clampedVolume)
        , HA.max (show targetMax)
        , HA.style
            { width: "100%"
            , height: "18px"
            , display: "block"
            }
        ]
        [ HE.text (formatVolume volume <> " / " <> formatVolume targetMax) ]
    ]

-- TODO: move somewhere else
showDate :: Date -> String
showDate date = [ fromEnum (year date), fromEnum (month date), fromEnum (day date) ] <#> showPadded # intercalate "-"

-- TODO: move somewhere else
showPadded :: Int -> String
showPadded n
  | n < 10 = "0" <> show n
  | otherwise = show n

-- TODO: nowDate ignores user timezone, implement it with custom FFI or use it with getTimezoneOffset
-- TODO: save progress in localStorage? (Web.HTML.Window.localStorage, Web.Storage.Storage, Simple.JSON?)
-- TODO: save progress in URL via model -> json -> encoded string?
-- TODO: routing (https://www.reddit.com/r/purescript/comments/lg9igm/comment/gnrcjpt)
main :: Effect Unit
main = do
  currentDate <- nowDate
  let
    app =
      { model: (init $ showDate $ currentDate)
      , subscribe: []
      , update
      , view
      }
  F.mount_ (QuerySelector "body") app
