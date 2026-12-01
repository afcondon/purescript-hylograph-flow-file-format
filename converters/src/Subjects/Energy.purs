-- | Lawrence Livermore's 2024 US energy chart, from sverdrup-unfold's
-- | transcription (`sources/energy-2024.json`, dumped from its
-- | `Unfold.Energy`), as a flow file.
-- |
-- | Every ribbon is an item holding the number printed on it; the boxes
-- | are steps. A box nothing flows into (a source) supplies the total
-- | printed in it; a box nothing flows out of (where the energy ends) keeps
-- | the total printed in it; a box between passes on what it receives, and
-- | its printed total is in its note. Net electricity imports have no box
-- | and no printed total: they supply what their one ribbon carries. No
-- | number is computed from another, and none is changed to balance.
-- |
-- | THE TOLERANCE. Every number on the chart is rounded to 0.01 quads, and
-- | the chart says its totals may not equal the sum of their components.
-- | The law is "within 0.05 quads": five of the chart's last digits. The
-- | largest residual the chart has is 0.02 (Electricity Generation, and
-- | Transportation); a box's rounding could reach half a digit for each
-- | number at it (0.075 at Electricity Generation, with fifteen), so 0.05
-- | is a judgement between what is found and what rounding could make.
module Subjects.Energy
  ( fromDump
  , tolerance
  , Dump
  , Ribbon
  , Box
  , readDump
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Maybe (Maybe(..))
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Exception (throw)
import Hylograph.Flow.File (Connection(..), FlowFile(..), GroupIdentifier(..), ItemIdentifier(..), Law(..), Member(..), PortIdentifier(..), Provenance(..), QuantityName(..), SourceIdentifier(..), StepIdentifier(..), UnitName(..), derivedInputs, derivedOutputs)
import Hylograph.Flow.File.Amount (Amount(..))
import Subjects.Common (array, boolean, figure, field, number, optionalString, readJson, rounded, string)

type Ribbon = { from :: String, to :: String, quads :: Number, printed :: Boolean, sure :: Boolean, place :: String }

type Box = { name :: String, quads :: Number }

type Dump =
  { commit :: String
  , chartTitle :: String
  , pageUrl :: String
  , chartUrl :: String
  , readOn :: String
  , footnote :: String
  , ribbons :: Array Ribbon
  , boxes :: Array Box
  , maps :: Array { name :: String, forest :: Array Member }
  }

readDump :: String -> Effect Dump
readDump path = do
  json <- readJson path
  provenance <- field "provenance" json
  commit <- string "commit" provenance
  chartTitle <- string "chartTitle" json
  pageUrl <- string "pageUrl" json
  chartUrl <- string "chartUrl" json
  readOn <- string "readOn" json
  footnote <- string "footnote" json
  ribbons <- array "ribbons" json >>= traverse \r -> do
    from <- string "from" r
    to <- string "to" r
    quads <- number "quads" r
    printed <- boolean "printed" r
    sure <- boolean "sure" r
    place <- string "where" r
    pure { from, to, quads, printed, sure, place }
  boxes <- array "boxes" json >>= traverse \b -> do
    name <- string "name" b
    quads <- number "quads" b
    pure { name, quads }
  maps <- array "maps" json >>= traverse \m -> do
    name <- string "name" m
    forest <- array "grouping" m >>= traverse member
    pure { name, forest }
  pure { commit, chartTitle, pageUrl, chartUrl, readOn, footnote, ribbons, boxes, maps }

member :: Json -> Effect Member
member json = do
  step <- optionalString "step" json
  item <- optionalString "item" json
  group <- optionalString "group" json
  case step, item, group of
    Just s, _, _ -> pure (MemberStep (StepIdentifier s))
    _, Just i, _ -> pure (MemberItem (ItemIdentifier i))
    _, _, Just g -> do
      name <- string "name" json
      inner <- array "members" json >>= traverse member
      pure (Group (GroupIdentifier g) name inner)
    _, _, _ -> throw "a grouping member that is neither step, item nor group"

energy :: QuantityName
energy = QuantityName "energy"

-- | 0.05 quads, in hundredths.
tolerance :: Amount
tolerance = Amount 5.0

itemOf :: Ribbon -> String
itemOf r = r.from <> " > " <> r.to

fromDump :: Dump -> FlowFile
fromDump d = FlowFile
  { title: "US energy consumption, 2024 (Lawrence Livermore's chart)"
  , law: ConservesWithin (NonEmptyArray.singleton { quantity: energy, tolerance })
  , notes:
      [ d.chartTitle <> ". Every ribbon of the published chart with the number printed on it, every box with the total printed in it, in quads, as sverdrup-unfold transcribed them (its SOURCES.md says where each number is on the chart)."
      , "The chart's footnote: " <> d.footnote
      , "The law's tolerance is five of the chart's last digits (0.05 quads): the largest residual is 0.02, at Electricity Generation and at Transportation, and rounding could reach half a digit for each number at a box."
      ]
  , sources:
      [ { id: SourceIdentifier "llnl", citation: "Lawrence Livermore National Laboratory, " <> d.chartTitle <> " (LLNL-MI-410527); data from DOE/EIA SEDS (2026). Page: " <> d.pageUrl, link: Just d.chartUrl, accessed: Just d.readOn }
      , { id: SourceIdentifier "transcription", citation: "sverdrup-unfold, Unfold.Energy (commit " <> d.commit <> "): the chart read number by number", link: Nothing, accessed: Nothing }
      ]
  , quantities: [ { name: energy, unit: UnitName "quads", places: 2, about: Just "quadrillion Btu" } ]
  , items: d.ribbons <#> \r ->
      { id: ItemIdentifier (itemOf r)
      , name: Nothing
      , count: 1
      , provenance: Made
      , holds: [ figure energy (rounded 2 r.quads) ]
      , supplies: []
      , keeps: []
      , note: Just
          ( (if r.printed then "Where its number is printed: " else "No number printed; drawn as nothing. Where it is drawn: ")
              <> r.place
              <> (if r.sure then "" else " (whose ribbon the number is was told by where it sits)")
          )
      }
  , steps
  , wires
  , groupings: d.maps <#> \m -> { name: m.name, forest: m.forest }
  , run: Nothing
  }
  where
  names = Array.nub (d.ribbons >>= \r -> [ r.from, r.to ])
  wires = d.ribbons >>= \r ->
    let
      item = ItemIdentifier (itemOf r)
    in
      [ { connection: Writes (StepIdentifier r.from) (PortIdentifier (itemOf r)) item, carries: [], note: Nothing }
      , { connection: Reads item (StepIdentifier r.to) (PortIdentifier (itemOf r)), carries: [], note: Nothing }
      ]
  box name = Array.find (\b -> b.name == name) d.boxes
  into name = Array.filter (\r -> r.to == name) d.ribbons
  outOf name = Array.filter (\r -> r.from == name) d.ribbons
  steps = names <#> \name ->
    let
      id = StepIdentifier name
      base = { id, name: Nothing, inputs: derivedInputs wires id, outputs: derivedOutputs wires id, supplies: [], keeps: [], note: Nothing }
    in
      case box name, Array.null (into name), Array.null (outOf name) of
        Just b, true, _ -> base { supplies = [ figure energy (rounded 2 b.quads) ], note = Just "A source: supplies the total printed in its box." }
        Just b, _, true -> base { keeps = [ figure energy (rounded 2 b.quads) ], note = Just "Where the energy ends: keeps the total printed in its box." }
        Just b, _, _ -> base { note = Just ("Passes on what it receives; its box prints " <> show b.quads <> " quads.") }
        Nothing, true, _ -> base { supplies = (outOf name <#> \r -> figure energy (rounded 2 r.quads)), note = Just "No box and no total on the chart: supplies what its one ribbon carries." }
        Nothing, _, _ -> base
