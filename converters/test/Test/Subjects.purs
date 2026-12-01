-- | Done when 1 to 3 of the flow file's specification
-- | (`docs/kb/plans/flow-file-and-viewer.md`), on the four quantity
-- | subjects. Run from the package root: `make check`.
-- |
-- | 1. Each subject's file reads to a well-made value and prints back to
-- |    the same text, byte for byte; through JSON and through `Flow` too;
-- |    and each converted file is what its converter makes now.
-- | 2. Each file against its source: the energy chart against
-- |    sverdrup-unfold's transcription, figure for figure; the cars against
-- |    the sverdrup-cars model to its rounding (half a gram), and against
-- |    the model's own totals; the journal's accounts against hledger's own
-- |    balance report; the reinsurance event against flow-engines/clamps,
-- |    cent for cent.
-- | 3. Each file passes its own law; a figure changed by more than the
-- |    tolerance fails where it is and nowhere else; the totals are the
-- |    same under every cut of every grouping.
module Test.Subjects (main) where

import Prelude

import Clamps.Illustration (illustration, surveyEvent)
import Clamps.Money (cents)
import Clamps.Programme (Party(..), PotName(..), StepName(..), borne, work)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..))
import Data.Foldable (for_, sum)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (abs)
import Data.Set as Set
import Data.String as String
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Hylograph.Flow (ElementKey(..))
import Hylograph.Flow as Flow
import Hylograph.Flow.File (Connection(..), FlowFile(..), ItemIdentifier(..), Law(..), Measure, PortIdentifier(..), QuantityName(..), StepIdentifier(..), carried, connectionItem, lawQuantities, unFlowFile)
import Hylograph.Flow.File.Amount (Amount(..), absolute, fromDecimal)
import Hylograph.Flow.File.Amount as Amount
import Hylograph.Flow.File.Convert (fromFlow, header, toFlow)
import Hylograph.Flow.File.Json as Json
import Hylograph.Flow.File.Law (Verdict, check, invariance, problems)
import Hylograph.Flow.File.Text as Text
import Subjects.Cars as Cars
import Subjects.Common (readText)
import Subjects.Converted as Converted

type Subject = { path :: String, text :: String, file :: FlowFile }

main :: Effect Unit
main = do
  subjects <- for [ "subjects/energy-2024.flow", "subjects/two-cars.flow", "subjects/journal-2026-03.flow", "subjects/reinsurance-event.flow" ] \path -> do
    text <- readText path
    case Text.parse text of
      Left e -> throw (path <> ": line " <> show e.line <> ", column " <> show e.column <> ": " <> e.message)
      Right file -> pure { path, text, file }
  log "Done when 1: each subject prints and reads back to the same value"
  for_ subjects roundTrip
  converted
  log "Done when 2: each file against its source"
  energyOracle (subjectAt subjects 0)
  carsOracle (subjectAt subjects 1)
  journalOracle (subjectAt subjects 2)
  reinsuranceOracle (subjectAt subjects 3)
  log "Done when 3: the law"
  for_ subjects lawHolds
  for_ subjects perturbed
  for_ subjects invariant
  log "All passed."

subjectAt :: Array Subject -> Int -> Subject
subjectAt subjects i = fromMaybe { path: "", text: "", file: emptyFile } (Array.index subjects i)
  where
  emptyFile = FlowFile { title: "", law: ConservesNothing, notes: [], sources: [], quantities: [], items: [], steps: [], wires: [], groupings: [], run: Nothing }

fail :: forall a. String -> Effect a
fail = throw

-- ---------------------------------------------------------------------------
-- Done when 1
-- ---------------------------------------------------------------------------

roundTrip :: Subject -> Effect Unit
roundTrip s = do
  let printed = Text.print s.file
  unless (printed == s.text) (fail (s.path <> ": the printing differs from the file"))
  case Text.parse printed of
    Right back | back == s.file -> pure unit
    _ -> fail (s.path <> ": the printing does not read back to the same value")
  case Json.parseJson (Json.printJson s.file) of
    Right back | back == s.file -> pure unit
    _ -> fail (s.path <> ": JSON does not read back to the same value")
  case fromFlow (header s.file) (toFlow s.file) of
    Right back | back == s.file -> pure unit
    _ -> fail (s.path <> ": fromFlow (toFlow f) is not f")
  let found = problems s.file
  unless (Array.null found) (fail (s.path <> ": not well made: " <> show found))
  let f = unFlowFile s.file
  log ("  " <> s.path <> ": " <> show (String.length s.text) <> " characters, " <> show (Array.length f.items) <> " items, " <> show (Array.length f.steps) <> " steps, " <> show (Array.length f.wires) <> " wires, " <> show (Array.length f.groupings) <> " groupings; printed back byte for byte, through JSON and Flow to the same value, well made")

converted :: Effect Unit
converted = do
  energy <- Converted.energy
  cars <- Converted.cars
  journal <- Converted.journal
  same "subjects/energy-2024.flow" energy
  same "subjects/two-cars.flow" cars
  case journal of
    Left e -> fail e
    Right j -> same "subjects/journal-2026-03.flow" j
  where
  same path file = do
    text <- readText path
    unless (Text.print file == text) (fail (path <> ": not what its converter makes now (make subjects)"))
    log ("  " <> path <> ": what its converter makes now from sources/")

-- ---------------------------------------------------------------------------
-- Done when 2
-- ---------------------------------------------------------------------------

itemHolds :: FlowFile -> String -> QuantityName -> Maybe Amount
itemHolds (FlowFile f) id q = Array.find (\it -> it.id == ItemIdentifier id) f.items >>= \it -> _.amount <$> Array.find (\m -> m.quantity == q) it.holds

stepFigure :: (_ -> Array Measure) -> FlowFile -> String -> QuantityName -> Amount
stepFigure pick (FlowFile f) id q = fromMaybe Amount.zero (Array.find (\st -> st.id == StepIdentifier id) f.steps >>= \st -> _.amount <$> Array.find (\m -> m.quantity == q) (pick st))

steps :: Amount -> Number
steps (Amount a) = a

energyOracle :: Subject -> Effect Unit
energyOracle s = do
  dump <- Converted.energyDump
  let q = QuantityName "energy"
  for_ dump.ribbons \r -> case itemHolds s.file (r.from <> " > " <> r.to) q of
    Just a | abs (steps a / 100.0 - r.quads) < 1.0e-9 -> pure unit
    found -> fail ("energy: the ribbon " <> r.from <> " > " <> r.to <> " is " <> show found <> " in the file, " <> show r.quads <> " in the transcription")
  for_ dump.boxes \b -> do
    let figure = stepFigure _.supplies s.file b.name q <> stepFigure _.keeps s.file b.name q
    let declared = steps figure /= 0.0
    when (declared && abs (steps figure / 100.0 - b.quads) >= 1.0e-9) (fail ("energy: the box " <> b.name <> " declares " <> show figure <> ", the chart prints " <> show b.quads))
  let f = unFlowFile s.file
  unless (Array.length f.items == Array.length dump.ribbons) (fail "energy: not one item for each ribbon")
  log ("  energy: all " <> show (Array.length dump.ribbons) <> " ribbons and the " <> show (Array.length (Array.filter (\b -> steps (stepFigure _.supplies s.file b.name q <> stepFigure _.keeps s.file b.name q) /= 0.0) dump.boxes)) <> " source and end boxes as the transcription has them, to the printed digit")

carsOracle :: Subject -> Effect Unit
carsOracle s = do
  dump <- Converted.carsDump
  let
    f = unFlowFile s.file
    mass = QuantityName "mass"
    electricity = QuantityName "electricity"
    -- half a step, and a hair for the model's floating point
    near model a = abs (steps a / 1000.0 - model) <= 0.0005 + 1.0e-9
  counts <- for (Cars.cars dump) \c -> do
    let named id = c.prefix <> ": " <> id
    for_ c.car.wires \w -> do
      let
        connection =
          if w.writes then Writes (StepIdentifier (named w.step)) (PortIdentifier (named w.port)) (ItemIdentifier (named w.item))
          else Reads (ItemIdentifier (named w.item)) (StepIdentifier (named w.step)) (PortIdentifier (named w.port))
      case Array.find (\fw -> fw.connection == connection) f.wires of
        Nothing -> fail ("cars: no wire " <> show connection)
        Just fw -> do
          let figures = carried s.file fw
          case w.load of
            Cars.Mass _ kg -> case Array.find (\m -> m.quantity == mass) figures of
              Just m | near kg m.amount -> pure unit
              other -> fail ("cars: " <> show connection <> " carries " <> show other <> ", the model " <> show kg <> " kg")
            Cars.Power kwh -> case Array.find (\m -> m.quantity == electricity) figures of
              Just m | near kwh m.amount -> pure unit
              other -> fail ("cars: " <> show connection <> " carries " <> show other <> ", the model " <> show kwh <> " kWh")
    -- the model's own totals
    let
      sources = Array.filter (\st -> st.stage == "Source") c.car.steps
      supplied = sum (sources <#> \st -> steps (stepFigure _.supplies s.file (named st.id) mass) / 1000.0)
      kept id = steps (stepFigure _.keeps s.file (named id) mass) / 1000.0
      intoAtmosphere substance = sum (c.car.wires # Array.filter (\w -> not w.writes && w.step == "atmosphere") # Array.mapMaybe \w -> case w.load of
        Cars.Mass sub _ | sub == substance -> itemHolds s.file (named w.item) mass <#> \a -> steps a / 1000.0
        _ -> Nothing)
      carbonDioxideWires = Array.length (c.car.wires # Array.filter \w -> not w.writes && w.step == "atmosphere" && case w.load of
        Cars.Mass sub _ -> sub == "carbon dioxide"
        _ -> false)
      within n model found = abs (found - model) <= 0.0005 * Int.toNumber n + 1.0e-9
    unless (within (Array.length sources) c.car.totals.intake supplied) (fail ("cars: " <> c.prefix <> " intake " <> show supplied <> ", the model's " <> show c.car.totals.intake))
    for_ [ Tuple "recovered" c.car.totals.recovered, Tuple "lost" c.car.totals.lost, Tuple "unknown" c.car.totals.unknown, Tuple "waste" c.car.totals.rock ] \(Tuple id model) ->
      when (Array.any (\st -> st.id == id) c.car.steps) (unless (within 1 model (kept id)) (fail ("cars: " <> c.prefix <> " " <> id <> " keeps " <> show (kept id) <> ", the model's total " <> show model)))
    unless (within carbonDioxideWires c.car.totals.carbonDioxide (intoAtmosphere "carbon dioxide")) (fail ("cars: " <> c.prefix <> " carbon dioxide " <> show (intoAtmosphere "carbon dioxide") <> ", the model's " <> show c.car.totals.carbonDioxide))
    pure { wires: Array.length c.car.wires, intake: c.car.totals.intake, supplied }
  unless (Array.length f.wires == sum (counts <#> _.wires)) (fail "cars: the file has wires the model does not")
  log ("  cars: all " <> show (sum (counts <#> _.wires)) <> " of the model's wires, each within half a gram (or watt-hour) of the model; intake " <> String.joinWith " and " (counts <#> \c -> show c.supplied <> " kg (model " <> show c.intake <> ")") <> "; recovered, lost, not known, waste rock and carbon dioxide each to the model's totals")

journalOracle :: Subject -> Effect Unit
journalOracle s = do
  csv <- readText "sources/household-2026-03.balance.csv"
  let
    f = unFlowFile s.file
    rows = Array.drop 1 (Array.filter (_ /= "") (String.split (String.Pattern "\n") csv))
    unquote t = String.replaceAll (String.Pattern "\"") (String.Replacement "") t
  checked <- for rows \row -> case String.split (String.Pattern ",") (unquote row) of
    [ account, balance ] -> case String.split (String.Pattern " ") balance of
      [ number, commodity ] -> do
        let q = QuantityName commodity
        places <- case Array.find (\quantity -> quantity.name == q) f.quantities of
          Just quantity -> pure quantity.places
          Nothing -> fail ("journal: hledger reports " <> commodity <> ", which the file does not have")
        expected <- case decimalOf number >>= fromDecimal places of
          Just a -> pure a
          Nothing -> fail ("journal: hledger's " <> number <> " " <> commodity <> " has more places than the file's " <> show places)
        let found = stepFigure _.keeps s.file account q <> Amount.negate (stepFigure _.supplies s.file account q)
        unless (found == expected) (fail ("journal: " <> account <> " changes by " <> show found <> " in the file, " <> balance <> " in hledger's report"))
        pure (Tuple account commodity)
      _ -> fail ("journal: hledger's balance has more than one commodity: " <> row)
    _ -> fail ("journal: not a row of hledger's report: " <> row)
  -- and no account in the file changes that hledger's report leaves out
  let
    reported = Set.fromFoldable checked
    changing = f.steps >>= \st -> (st.keeps <> st.supplies) <#> \m -> Tuple (unStep st.id) (unQuantity m.quantity)
    accountSteps = Array.filter (\(Tuple id _) -> String.take 1 id /= "#") changing
    extra = Array.filter (\k -> not (Set.member k reported)) accountSteps
  unless (Array.null extra) (fail ("journal: accounts that change in the file and not in hledger's report: " <> show extra))
  log ("  journal: all " <> show (Array.length checked) <> " lines of `hledger balance` (hledger 1.52, run on the same month) equal the file's accounts, to the smallest step of each commodity; none extra")
  where
  unStep (StepIdentifier id) = id
  unQuantity (QuantityName q) = q
  decimalOf t =
    let
      negative = String.take 1 t == "-"
      body = if negative then String.drop 1 t else t
    in
      case String.split (String.Pattern ".") body of
        [ whole ] -> Just { negative, whole, fraction: "" }
        [ whole, fraction ] -> Just { negative, whole, fraction: trimZeros fraction }
        _ -> Nothing
  trimZeros t = case String.stripSuffix (String.Pattern "0") t of
    Just shorter -> trimZeros shorter
    Nothing -> t

reinsuranceOracle :: Subject -> Effect Unit
reinsuranceOracle s = do
  let
    f = unFlowFile s.file
    money = QuantityName "money"
    worked = work illustration surveyEvent
    centsOf a = steps a
    pots = Map.toUnfoldable worked.held :: Array (Tuple PotName _)
  for_ pots \(Tuple (PotName pot) amount) -> case itemHolds s.file pot money of
    Just a | centsOf a == Int.toNumber (cents amount) -> pure unit
    found -> fail ("reinsurance: the pot " <> pot <> " holds " <> show found <> " in the file, " <> show (cents amount) <> " cents in clamps")
  unless (Array.length f.items == Array.length pots) (fail "reinsurance: the file's pots are not clamps' pots")
  -- every clamp reads and writes what clamps' step does
  for_ illustration.steps \st -> do
    let
      StepName name = st.name
      wiresOf = Array.filter (\w -> connectionStepName w.connection == name) f.wires
      reads = wiresOf # Array.mapMaybe \w -> case w.connection of
        Reads (ItemIdentifier i) _ _ -> Just i
        _ -> Nothing
      writes port = wiresOf # Array.mapMaybe \w -> case w.connection of
        Writes _ (PortIdentifier p) (ItemIdentifier i) | p == port -> Just i
        _ -> Nothing
      PotName taken = st.taken
      PotName left = st.left
    unless (reads == (st.reads <#> \(PotName p) -> p)) (fail ("reinsurance: " <> name <> " reads " <> show reads))
    unless (writes "taken" == [ taken ] && writes "left" == [ left ]) (fail ("reinsurance: " <> name <> " writes " <> show (writes "taken") <> " and " <> show (writes "left")))
  -- every party keeps what clamps says it bears
  let parties = Map.toUnfoldable (borne illustration worked) :: Array (Tuple Party _)
  for_ parties \(Tuple (Party party) amount) -> do
    let kept = stepFigure _.keeps s.file party money
    unless (centsOf kept == Int.toNumber (cents amount)) (fail ("reinsurance: " <> party <> " keeps " <> show kept <> ", clamps says it bears " <> show (cents amount) <> " cents"))
  let loss = sum (Map.values surveyEvent <#> cents)
  unless (centsOf (stepFigure _.supplies s.file "the event" money) == Int.toNumber loss) (fail "reinsurance: the event does not supply clamps' loss")
  log ("  reinsurance: all " <> show (Array.length pots) <> " pots, the " <> show (Array.length illustration.steps) <> " clamps' reads and writes, and the " <> show (Array.length parties) <> " parties' shares as flow-engines/clamps works them, cent for cent")
  where
  connectionStepName = case _ of
    Reads _ (StepIdentifier st) _ -> st
    Writes (StepIdentifier st) _ _ -> st

-- ---------------------------------------------------------------------------
-- Done when 3
-- ---------------------------------------------------------------------------

lawHolds :: Subject -> Effect Unit
lawHolds s = do
  let verdict = check s.file
  unless verdict.holds (fail (s.path <> ": does not pass its own law: " <> show verdict.failures))
  log ("  " <> s.path <> ": passes `" <> lawWords s.file <> "`; " <> show (Array.length verdict.balances) <> " balances; worst " <> String.joinWith ", " (verdict.worst <#> \b -> show b.residual <> " steps of " <> show b.quantity <> " at " <> show b.element) <> "; " <> totalsWords verdict)

lawWords :: FlowFile -> String
lawWords file = fromMaybe "" (Array.index (String.split (String.Pattern "\n") (Text.print file)) 1)

totalsWords :: Verdict -> String
totalsWords v = String.joinWith "; " (v.totals <#> \t -> "total " <> show t.quantity <> " supplied " <> show t.supplied <> ", kept " <> show t.kept <> ", residual " <> show t.residual)

-- | Every figure a conserving law reads, changed by more than the
-- | tolerance (and the worst residual already there), one at a time: the
-- | check fails at the elements the figure is part of, and nowhere else. A
-- | step's or an item's own supply or keep: that element. What an item
-- | holds, carried by bare wires: the steps at the ends of its wires. A
-- | figure of a quantity the law does not conserve: nowhere.
perturbed :: Subject -> Effect Unit
perturbed s = do
  let
    f = unFlowFile s.file
    verdict = check s.file
    conserved = lawQuantities f.law
    tolerance q = case f.law of
      ConservesWithin ts -> fromMaybe Amount.zero (_.tolerance <$> Array.find (\t -> t.quantity == q) (NonEmptyArray.toArray ts))
      _ -> Amount.zero
    worstAlready q = fromMaybe Amount.zero (absolute <<< _.residual <$> Array.find (\b -> b.quantity == q) verdict.worst)
    delta q = tolerance q <> worstAlready q <> Amount 1.0
    bump q = map \m -> if m.quantity == q then m { amount = m.amount <> delta q } else m
    stepKey (StepIdentifier id) = StepKey (Flow.StepId id)
    itemKey (ItemIdentifier id) = ItemKey (Flow.ItemId id)
    ends item = Set.fromFoldable (f.wires # Array.filter (\w -> connectionItem w.connection == item && Array.null w.carries) <#> \w -> case w.connection of
      Reads _ st _ -> stepKey st
      Writes st _ _ -> stepKey st)
    failing file = Set.fromFoldable ((check file).failures <#> _.element)
    expectFor q set = if Array.elem q conserved then set else Set.empty
    cases =
      (f.items >>= \it -> it.holds <#> \m -> { what: "holds of " <> show it.id, q: m.quantity, expected: expectFor m.quantity (ends it.id), file: FlowFile f { items = f.items <#> \x -> if x.id == it.id then x { holds = bump m.quantity x.holds } else x } })
        <> (f.items >>= \it -> (it.supplies <> it.keeps) <#> \m -> { what: "figure of " <> show it.id, q: m.quantity, expected: expectFor m.quantity (Set.singleton (itemKey it.id)), file: FlowFile f { items = f.items <#> \x -> if x.id == it.id then x { supplies = bump m.quantity x.supplies, keeps = bump m.quantity x.keeps } else x } })
        <> (f.steps >>= \st -> st.supplies <#> \m -> { what: "supply of " <> show st.id, q: m.quantity, expected: expectFor m.quantity (Set.singleton (stepKey st.id)), file: FlowFile f { steps = f.steps <#> \x -> if x.id == st.id then x { supplies = bump m.quantity x.supplies } else x } })
        <> (f.steps >>= \st -> st.keeps <#> \m -> { what: "keep of " <> show st.id, q: m.quantity, expected: expectFor m.quantity (Set.singleton (stepKey st.id)), file: FlowFile f { steps = f.steps <#> \x -> if x.id == st.id then x { keeps = bump m.quantity x.keeps } else x } })
  for_ cases \c -> do
    let found = failing c.file
    unless (found == c.expected) (fail (s.path <> ": changing the " <> c.what <> " by " <> show (delta c.q) <> " fails at " <> show (Array.fromFoldable found) <> ", not " <> show (Array.fromFoldable c.expected)))
    -- and the file, printed again, differs from the original in that one line
    let
      before = String.split (String.Pattern "\n") s.text
      after = String.split (String.Pattern "\n") (Text.print c.file)
      differing = Array.length (Array.filter identity (Array.zipWith (/=) before after))
    unless (Array.length before == Array.length after && differing == 1) (fail (s.path <> ": changing the " <> c.what <> " changes " <> show differing <> " lines of the printed file"))
  let unconserved = Array.length (Array.filter (\c -> not (Array.elem c.q conserved)) cases)
  log ("  " <> s.path <> ": " <> show (Array.length cases) <> " figures each changed by more than the tolerance; each fails exactly where it is, and changes one line of the printed file" <> (if unconserved > 0 then " (" <> show unconserved <> " of a quantity the law does not conserve, failing nowhere)" else ""))

invariant :: Subject -> Effect Unit
invariant s = do
  let inv = invariance 4096 s.file
  unless inv.holds (fail (s.path <> ": a cut changes the totals: " <> show (inv.groupings <#> _.differing)))
  log ("  " <> s.path <> ": totals the same under " <> String.joinWith "; " (inv.groupings <#> \g -> show g.read <> " cuts of \"" <> g.name <> "\"" <> (if g.complete then " (every cut)" else " (of " <> show g.count <> "; a fixed selection)")))
