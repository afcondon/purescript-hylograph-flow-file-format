module Test.Main (main) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Set as Set
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Hylograph.Flow.File (FlowFile)
import Hylograph.Flow.File.Text as Text
import Test.Generate as Generate
import Test.Law as Law
import Test.Json as Json

main :: Effect Unit
main = do
  roundTrip
  Json.main
  Law.main
  log "All passed."

-- | Done when 1, the generated half: at least 300 made-up files, every
-- | kind of law, item, step, wire, grouping and run mark among them, each
-- | printed and read back to the same value, and each printing a fixed
-- | point.
roundTrip :: Effect Unit
roundTrip = do
  let files = Generate.cases 400
  for_ (Array.mapWithIndex (\i f -> { i, f }) files) \{ i, f } -> checkOne ("generated case " <> show i) f
  let seen = Array.foldl Set.union Set.empty (files <#> Generate.coverage)
  let missing = Array.filter (\kind -> not (Set.member kind seen)) wanted
  unless (Array.null missing) (throw ("kinds never generated: " <> show missing))
  log ("round trip: " <> show (Array.length files) <> " generated files, each printed and read back to the same value; " <> show (Set.size seen) <> " kinds seen, every one wanted")

checkOne :: String -> FlowFile -> Effect Unit
checkOne label f = do
  let printed = Text.print f
  case Text.parse printed of
    Left e -> throw (label <> ": the printing does not parse, line " <> show e.line <> " column " <> show e.column <> ": " <> e.message <> "\n" <> printed)
    Right back -> do
      unless (back == f) (throw (label <> ": read back to a different value\n" <> printed <> "\n" <> show f <> "\n" <> show back))
      unless (Text.print back == printed) (throw (label <> ": the printing is not a fixed point"))

wanted :: Array String
wanted =
  [ "law: within", "law: exactly", "law: nothing"
  , "item: given", "item: made", "item: count 1", "item: count other", "item: holds", "item: supplies", "item: keeps", "item: named"
  , "step: inputs derived", "step: inputs none", "step: inputs written", "step: outputs derived", "step: outputs none", "step: outputs written", "step: supplies", "step: keeps"
  , "wire: writes", "wire: reads", "wire: port is item", "wire: port of its own", "wire: carries its item's", "wire: carries its own"
  , "member: step", "member: item", "member: group", "member: group named"
  , "run: none", "run: some", "mark: none", "mark: kept", "mark: rebuilt-for-source", "mark: rebuilt-for-prerequisite", "mark: running", "mark: ok", "mark: failed", "mark: skipped"
  , "places: 0", "places: 1", "places: 2", "places: 5"
  , "figure: no source", "figure: cited", "figure: negative", "figure: not negative"
  ]
