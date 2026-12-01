-- | The two cars' flows of mass, from the sverdrup-cars model
-- | (`sources/two-cars.json`, dumped from its compiled `Cars.Flow`), as one
-- | flow file holding both cars side by side.
-- |
-- | The view is sverdrup-unfold's: Europe, twenty years, charged from the
-- | grid, everything behind the pump. Every step and item of each car's
-- | balanced flow is here, its identifier prefixed by the car ("petrol: ",
-- | "electric: "). Each transfer is an item holding its load (kilograms of
-- | a substance, or kilowatt-hours of electricity, which has no mass),
-- | rounded to the gram or the watt-hour. A source supplies the mass it
-- | puts out; where things end keeps the mass it takes in; both from the
-- | model's exact numbers, rounded once.
-- |
-- | THE TOLERANCE is the model's rounding: a step with n figures at it
-- | (its wires, and what it declares) can be off by half a gram for each,
-- | so the law's tolerance is the largest such bound over every step. The
-- | model itself balances to one part in a billion (`Cars.Flow.balance`).
-- | Electricity is carried and not conserved by the law: generation makes
-- | it from fuel, which the model does not count as a conversion of mass.
module Subjects.Cars
  ( Dump
  , Car
  , Load(..)
  , Wire
  , readDump
  , fromDump
  , cars
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (maximum, sum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Traversable (traverse)
import Effect (Effect)
import Hylograph.Flow.File (Connection(..), FlowFile(..), GroupIdentifier(..), ItemIdentifier(..), Law(..), Member(..), PortIdentifier(..), Provenance(..), QuantityName(..), SourceIdentifier(..), StepIdentifier(..), UnitName(..), derivedInputs, derivedOutputs)
import Hylograph.Flow.File.Amount (Amount(..))
import Subjects.Common (array, field, figure, hasField, number, optionalString, readJson, rounded, string)

data Load
  = Mass String Number
  | Power Number

type Wire = { writes :: Boolean, item :: String, step :: String, port :: String, load :: Load }

type Car =
  { steps :: Array { id :: String, name :: Maybe String, stage :: String, stageName :: String }
  , items :: Array { id :: String, name :: Maybe String, substance :: String }
  , wires :: Array Wire
  , totals :: { intake :: Number, recovered :: Number, lost :: Number, unknown :: Number, carbonDioxide :: Number, rock :: Number }
  }

type Dump = { commit :: String, view :: String, petrol :: Car, electric :: Car }

readDump :: String -> Effect Dump
readDump path = do
  json <- readJson path
  provenance <- field "provenance" json
  commit <- string "commit" provenance
  view <- string "view" json
  petrol <- field "petrol" json >>= car
  electric <- field "electric" json >>= car
  pure { commit, view, petrol, electric }
  where
  car json = do
    steps <- array "steps" json >>= traverse \s -> do
      id <- string "id" s
      name <- optionalString "name" s
      stage <- string "stage" s
      stageName <- string "stageName" s
      pure { id, name, stage, stageName }
    items <- array "items" json >>= traverse \i -> do
      id <- string "id" i
      name <- optionalString "name" i
      substance <- string "substance" i
      pure { id, name, substance }
    wires <- array "wires" json >>= traverse \w -> do
      load <- field "load" w >>= \l ->
        if hasField "kwh" l then Power <$> number "kwh" l
        else Mass <$> string "substance" l <*> number "kg" l
      let writes = if hasField "writes" w then Just unit else Nothing
      case writes of
        Just _ -> do
          e <- field "writes" w
          item <- string "item" e
          step <- string "step" e
          port <- string "port" e
          pure { writes: true, item, step, port, load }
        Nothing -> do
          e <- field "reads" w
          item <- string "item" e
          step <- string "step" e
          port <- string "port" e
          pure { writes: false, item, step, port, load }
    t <- field "totals" json
    intake <- number "intake" t
    recovered <- number "recovered" t
    lost <- number "lost" t
    unknown <- number "unknown" t
    carbonDioxide <- number "carbonDioxide" t
    rock <- number "rock" t
    pure { steps, items, wires, totals: { intake, recovered, lost, unknown, carbonDioxide, rock } }

mass :: QuantityName
mass = QuantityName "mass"

electricity :: QuantityName
electricity = QuantityName "electricity"

-- | The two cars, by the prefix their identifiers take.
cars :: Dump -> Array { prefix :: String, label :: String, car :: Car }
cars d = [ { prefix: "petrol", label: "the petrol car", car: d.petrol }, { prefix: "electric", label: "the electric car", car: d.electric } ]

kgOf :: Load -> Number
kgOf = case _ of
  Mass _ kg -> kg
  Power _ -> 0.0

fromDump :: Dump -> FlowFile
fromDump d = FlowFile
  { title: "Two cars, twenty years, as flows of mass (sverdrup-cars)"
  , law: ConservesWithin (NonEmptyArray.singleton { quantity: mass, tolerance: Amount (Int.toNumber bound) })
  , notes:
      [ "A petrol car and an electric car of the same size, each a flow of mass in kilograms in and kilograms out at every stage, from the sverdrup-cars model unchanged. View: " <> d.view <> "."
      , "Every transfer is an item holding its load, rounded to the gram (or the watt-hour for electricity, which has no mass and is carried, not conserved). A source supplies the mass it puts out and where things end keep what they take in, from the model's exact numbers rounded once."
      , "The tolerance is the model's rounding: half a gram for each figure at a step, at the step with the most figures (" <> show worstFigures <> ")."
      ]
  , sources:
      [ { id: SourceIdentifier "model", citation: "sverdrup-cars, Cars.Flow.build and balance (commit " <> d.commit <> "); every figure the model uses is sourced in its SOURCES.md", link: Nothing, accessed: Nothing } ]
  , quantities:
      [ { name: mass, unit: UnitName "kg", places: 3, about: Just "kilograms, of every substance" }
      , { name: electricity, unit: UnitName "kWh", places: 3, about: Just "kilowatt-hours of electricity, which has no mass" }
      ]
  , items: cars d >>= \c -> c.car.items <#> \it ->
      { id: ItemIdentifier (named c.prefix it.id)
      , name: it.name
      , count: 1
      , provenance: Made
      , holds: fromMaybe [] (loadOf c.car it.id <#> Array.singleton <<< measureOf)
      , supplies: []
      , keeps: []
      , note: Nothing
      }
  , steps
  , wires
  , groupings: [ byCar, byStage ]
  , run: Nothing
  }
  where
  named prefix id = prefix <> ": " <> id
  loadOf car item = _.load <$> Array.find (\w -> w.item == item && w.writes) car.wires
  measureOf = case _ of
    Mass _ kg -> figure mass (rounded 3 kg)
    Power kwh -> figure electricity (rounded 3 kwh)
  wires = cars d >>= \c -> c.car.wires <#> \w ->
    { connection:
        if w.writes then Writes (StepIdentifier (named c.prefix w.step)) (PortIdentifier (named c.prefix w.port)) (ItemIdentifier (named c.prefix w.item))
        else Reads (ItemIdentifier (named c.prefix w.item)) (StepIdentifier (named c.prefix w.step)) (PortIdentifier (named c.prefix w.port))
    , carries: []
    , note: Nothing
    }
  steps = cars d >>= \c -> c.car.steps <#> \st ->
    let
      id = StepIdentifier (named c.prefix st.id)
      out = sum (Array.filter (\w -> w.writes && w.step == st.id) c.car.wires <#> kgOf <<< _.load)
      in' = sum (Array.filter (\w -> not w.writes && w.step == st.id) c.car.wires <#> kgOf <<< _.load)
    in
      { id
      , name: st.name
      , inputs: derivedInputs wires id
      , outputs: derivedOutputs wires id
      , supplies: if st.stage == "Source" then [ figure mass (rounded 3 out) ] else []
      , keeps: if st.stage == "Sink" then [ figure mass (rounded 3 in') ] else []
      , note: Just ("Stage: " <> st.stageName <> ".")
      }
  -- figures at a step: its mass wires, and one declared figure at a source or a sink
  figuresAt c st = Array.length (Array.filter (\w -> w.step == st.id && isMass w.load) c.car.wires) + (if st.stage == "Source" || st.stage == "Sink" then 1 else 0)
  isMass = case _ of
    Mass _ _ -> true
    Power _ -> false
  worstFigures = fromMaybe 0 (maximum (cars d >>= \c -> c.car.steps <#> figuresAt c))
  -- half a gram each, in grams, rounded up
  bound = (worstFigures + 1) / 2

  stageGroup c stage = case Array.filter (\st -> st.stage == stage) c.car.steps of
    [] -> []
    members -> [ Group (GroupIdentifier (c.prefix <> " / " <> stage)) (stageNameOf c stage) (members <#> \st -> MemberStep (StepIdentifier (named c.prefix st.id))) ]
  stageNameOf c stage = fromMaybe stage (_.stageName <$> Array.find (\st -> st.stage == stage) c.car.steps)
  behindStages = [ "Mining", "FuelSupply", "Shipping", "Refining", "Generation" ]
  carForest c =
    stageGroup c "Source"
      <> (case Array.concatMap (stageGroup c) behindStages of
            [] -> []
            behind -> [ Group (GroupIdentifier (c.prefix <> " / behind the pump")) "behind the pump" behind ])
      <> Array.concatMap (stageGroup c) [ "Making", "Driving", "Scrapping", "Sink" ]
  byCar =
    { name: "by car, then by kind of stage"
    , forest: cars d <#> \c -> Group (GroupIdentifier c.prefix) c.label (carForest c)
    }
  byStage =
    { name: "by kind of stage, both cars together"
    , forest:
        let
          across stage = case cars d >>= \c -> Array.filter (\st -> st.stage == stage) c.car.steps <#> \st -> MemberStep (StepIdentifier (named c.prefix st.id)) of
            [] -> []
            members -> [ Group (GroupIdentifier ("both / " <> stage)) (fromMaybe stage (Array.head (cars d >>= \c -> Array.filter (\st -> st.stage == stage) c.car.steps <#> _.stageName))) members ]
        in
          across "Source"
            <> (case Array.concatMap across behindStages of
                  [] -> []
                  behind -> [ Group (GroupIdentifier "both / behind the pump") "behind the pump" behind ])
            <> Array.concatMap across [ "Making", "Driving", "Scrapping", "Sink" ]
    }
