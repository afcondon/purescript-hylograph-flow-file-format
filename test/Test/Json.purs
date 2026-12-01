-- | The JSON codec and the conversion to `Flow`, on the generated files.
module Test.Json (main) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_)
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Hylograph.Flow.File.Convert (fromFlow, header, toFlow)
import Hylograph.Flow.File.Json as Json
import Test.Generate as Generate

main :: Effect Unit
main = do
  let files = Generate.cases 400
  for_ (Array.mapWithIndex (\i f -> { i, f }) files) \{ i, f } -> do
    case Json.parseJson (Json.printJson f) of
      Left e -> throw ("generated case " <> show i <> ": JSON does not decode: " <> e)
      Right back -> unless (back == f) (throw ("generated case " <> show i <> ": JSON decodes to a different value"))
    case fromFlow (header f) (toFlow f) of
      Left misfit -> throw ("generated case " <> show i <> ": fromFlow refused: " <> show misfit)
      Right back -> unless (back == f) (throw ("generated case " <> show i <> ": fromFlow (toFlow f) is a different value"))
  log ("json and Flow: " <> show (Array.length files) <> " generated files, each through JSON and through Flow and back to the same value")
