module Test.Main (main) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String as String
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
  versionAndWords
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

-- | The version line is required, and only version 1 is read; the law is
-- | said in words for each kind of law.
versionAndWords :: Effect Unit
versionAndWords = do
  let body = "flow \"Two steps\"\nlaw conserves energy within 0.05 quads\n\nquantity energy unit quads places 2\n"
  let refused text = case Text.parse text of
        Left e -> Just e
        Right _ -> Nothing
  case refused body of
    Just e | e.line == 1 && String.contains (String.Pattern "flow-file 1") e.message -> pure unit
    other -> throw ("a file without its version line is refused at line 1: " <> show other)
  case refused ("flow-file 2\n" <> body) of
    Just e | String.contains (String.Pattern "version 2") e.message -> pure unit
    other -> throw ("a file of version 2 is refused, saying so: " <> show other)
  case refused ("\n\nflow-file 1\n" <> body) of
    Nothing -> pure unit
    other -> throw ("blank lines before the version line are allowed: " <> show other)
  case Text.parse ("flow-file 1\n" <> body) of
    Left e -> throw ("version 1 is read: " <> e.message)
    Right file -> do
      unless (String.take 12 (Text.print file) == "flow-file 1\n") (throw "the printing begins with its version")
      unless (Text.lawText file == "conserves energy within 0.05 quads") (throw ("lawText: " <> Text.lawText file))
      let words = Text.lawInWords file
      unless (words == "At every step and every item, the energy that enters (in quads) equals the energy that leaves or comes to rest there, to within 0.05 quads.") (throw ("lawInWords, within: " <> words))
  let exactly = "flow-file 1\nflow \"Money\"\nlaw conserves money exactly\n\nquantity money unit EUR places 2\n"
  case Text.parse exactly of
    Left e -> throw e.message
    Right file -> do
      let words = Text.lawInWords file
      unless (String.contains (String.Pattern "exactly, to the smallest step of the money (0.01 EUR)") words) (throw ("lawInWords, exactly: " <> words))
  let nothing = "flow-file 1\nflow \"A build\"\nlaw conserves nothing\n"
  case Text.parse nothing of
    Left e -> throw e.message
    Right file -> unless (String.contains (String.Pattern "Nothing is conserved") (Text.lawInWords file)) (throw "lawInWords, nothing")
  log "version: a file must begin flow-file 1, and another version is refused by name; the law in words, for each kind"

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
