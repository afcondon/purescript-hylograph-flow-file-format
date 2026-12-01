-- | Writes the converted subjects: `subjects/energy-2024.flow`,
-- | `subjects/two-cars.flow` and `subjects/journal-2014-02.flow`, from what
-- | is in `sources/`. (The reinsurance event, `subjects/reinsurance-event.flow`,
-- | is written by hand.) Run from the package root: `make subjects`.
module Subjects.Main (main) where

import Prelude

import Data.Either (Either(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Hylograph.Flow.File.Text (print)
import Subjects.Common (writeText)
import Subjects.Converted as Converted

main :: Effect Unit
main = do
  energy <- Converted.energy
  writeText "subjects/energy-2024.flow" (print energy)
  cars <- Converted.cars
  writeText "subjects/two-cars.flow" (print cars)
  journal <- Converted.journal
  case journal of
    Left e -> throw e
    Right file -> writeText "subjects/journal-2014-02.flow" (print file)
  log "wrote subjects/energy-2024.flow, subjects/two-cars.flow, subjects/journal-2014-02.flow"
