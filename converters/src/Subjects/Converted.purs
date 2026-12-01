-- | Each converted subject, as its converter makes it now from `sources/`.
module Subjects.Converted
  ( energy
  , cars
  , journal
  , journalTransactions
  , energyDump
  , carsDump
  ) where

import Prelude

import Data.Either (Either)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Hylograph.Flow.File (FlowFile)
import Subjects.Cars as Cars
import Subjects.Common (readText)
import Subjects.Energy as Energy
import Subjects.Journal as Journal

energyDump :: Effect Energy.Dump
energyDump = Energy.readDump "sources/energy-2024.json"

carsDump :: Effect Cars.Dump
carsDump = Cars.readDump "sources/two-cars.json"

energy :: Effect FlowFile
energy = Energy.fromDump <$> energyDump

cars :: Effect FlowFile
cars = Cars.fromDump <$> carsDump

journalTransactions :: Effect (Either String (Array Journal.Transaction))
journalTransactions = Journal.parseJournal <$> readText "sources/household-2026-03.journal"

journal :: Effect (Either String FlowFile)
journal = journalTransactions <#> map \ts -> Journal.fromJournal
  { title: "One month of a plain-text journal (an invented household, March 2026)"
  , citation: "sources/household-2026-03.journal: one month of a household's journal in hledger's format, invented for this repository (MIT)"
  , link: Nothing
  , notes: [ "Invented: the household, its employer, its client, its bank, its fund and every figure are made up. A salary in euros and an invoice in dollars; rent, groceries, utilities, a card paid off, savings moved, dollars changed into euros, and index fund units bought at a price." ]
  }
  ts
