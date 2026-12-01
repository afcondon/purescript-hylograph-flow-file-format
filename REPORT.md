# REPORT: the flow file (part A of `docs/kb/plans/flow-file-and-viewer.md`)

Built 2026-12-01 by an agent, on the MBP. Kept current after each step
(the task asked for this file, against power cuts).

## Where things are

| Path | What |
|---|---|
| `src/Hylograph/Flow/File.purs` | the types: `FlowFile`, `Law` (closed: `ConservesWithin`, `ConservesExactly`, `ConservesNothing`), quantities with units and places, sources, `Measure` (a figure, optionally cited), items, steps, wires (`Connection`), groupings (`Member`), run marks (`Mark`, the ranked table's seven) |
| `src/Hylograph/Flow/File/Amount.purs` | exact amounts: a whole number of the quantity's smallest step, in a `Number`, exact below 2^53 |
| `src/Hylograph/Flow/File/Text.purs` | the canonical text form: `print`, `parse` (the format is described in its header) |
| `src/Hylograph/Flow/File/Json.purs` | the JSON codec (codec values, no instances) |
| `src/Hylograph/Flow/File/Convert.purs` | `toFlow`, `fromFlow`, `groupingsOf`, `toGrouping` |
| `src/Hylograph/Flow/File/Law.purs` | the law check: `check`, `throughCut`, `verdictOf`, `invariance`, `cutsOf`, `problems`, `withTallies` |
| `converters/` | package `hylograph-flow-file-subjects`: converters and oracles (`converters/test/Test/Subjects.purs`) |
| `subjects/*.flow` | the four quantity subjects |
| `LICENSE` | MIT, as the hylograph libraries (no spago publish block to mark) |
| `sources/` | what the converters read: two JSON dumps (`scripts/dump-sources.mjs`, from sverdrup-unfold's and sverdrup-cars' compiled output), the journal month, hledger's report on it |

`make test` (core: round trip, JSON, Flow, invariance; ~10 s), `make check`
(Done when 1 to 3 on the subjects; ~40 s), `make subjects`, `make dump`,
`make oracle` (reruns hledger).

## Done when

### 1. Every subject prints and reads back to the same value; and generated flows, at least 300

`make test`:

    round trip: 400 generated files, each printed and read back to the same value; 47 kinds seen, every one wanted
    json and Flow: 400 generated files, each through JSON and through Flow and back to the same value

The 47 kinds: every law; both provenances; every clause both written and
left out (inputs derived / written / `none`; a wire's port its item's or
its own; a group named or not; count 1 or not); both wire directions; a
wire carrying its own figures or its item's; every grouping member; every
run mark and none; a run and none; places 0, 1, 2, 5; figures cited and
not, negative and not. Strings carry quotes, backslashes, new lines, tabs,
non-ASCII and a character outside the BMP; times include `1e+21`, `5e-324`
and the largest double. The test fails if any kind is missing.

`make check`:

    subjects/energy-2024.flow: 16845 characters, 43 items, 17 steps, 86 wires, 2 groupings; printed back byte for byte, through JSON and Flow to the same value, well made
    subjects/two-cars.flow: 63121 characters, 210 items, 32 steps, 420 wires, 2 groupings; (likewise)
    subjects/journal-2026-03.flow: 21968 characters, 62 items, 54 steps, 124 wires, 2 groupings; (likewise)
    subjects/reinsurance-event.flow: 7331 characters, 19 items, 15 steps, 38 wires, 2 groupings; (likewise)
    subjects/energy-2024.flow: what its converter makes now from sources/   (likewise cars, journal)

"Byte for byte" is `print (parse text) == text`: each file is canonical,
so an edit to one figure changes one line (checked under 3).

### 2. Each converter's flow equals what its source says

    energy: all 43 ribbons and the 11 source and end boxes as the transcription has them, to the printed digit
    cars: all 420 of the model's wires, each within half a gram (or watt-hour) of the model; intake 114580.874 kg (model 114580.8733...) and 73385.454 kg (model 73385.4544...); recovered, lost, not known, waste rock and carbon dioxide each to the model's totals
    journal: all 23 lines of `hledger balance` (hledger 1.52, run on the same month) equal the file's accounts, to the smallest step of each commodity; none extra
    reinsurance: all 19 pots, the 8 clamps' reads and writes, and the 6 parties' shares as flow-engines/clamps works them, cent for cent

- Cars: every wire against the model's exact load (to 0.0005 kg or kWh),
  and the model's own `Cars.Flow.totals` against the sources' supplies and
  sinks' keeps.
- Journal: hledger was run, not imitated: `nix run nixpkgs#hledger --`
  (1.52, binary cache) on `sources/household-2026-03.journal`; its CSV is
  committed (`make oracle` reruns it) and the test reads it. Mutation
  check: one hledger figure changed by a cent fails the test.
- Reinsurance: the test runs `Clamps.Programme.work illustration
  surveyEvent` and `borne` itself (clamps by path) and compares every pot,
  every clamp's reads and taken/left writes, every party, the event's
  loss. Mutation check: one pot changed by a cent fails.

### 3. The law check

    energy-2024: passes `law conserves energy within 0.05 quads`; 60 balances; worst 0.02 at Electricity Generation; supplied 94.61, kept 94.61, residual 0
    two-cars: passes `law conserves mass within 0.029 kg`; 242 balances; worst 0.003 kg at electric: scrap; supplied 187966.328, kept 187966.327
    journal-2026-03: passes `law conserves USD, EUR, IDXA exactly`; 348 balances; worst 0
    reinsurance-event: passes `law conserves money exactly`; 34 balances; worst 0; supplied 1000.00, kept 1000.00

    energy-2024: 55 figures each changed by more than the tolerance; each fails exactly where it is, and changes one line of the printed file
    two-cars: 227 figures ... (2 of a quantity the law does not conserve, failing nowhere)
    journal-2026-03: 91 figures ...
    reinsurance-event: 26 figures ...

    energy-2024: totals the same under 6 cuts of "by fuel kind" (every cut); 8 of "by sector" (every cut)
    two-cars: 2225 cuts of "by car, then by kind of stage" (of 157,505: a selection); 1056 of "by kind of stage, both cars together" (every cut)
    journal-2026-03: 3860 cuts of "by account" (every cut); 32 of "by week" (every cut)
    reinsurance-event: 64 cuts of "by party" (every cut); 12 of "by contract" (every cut)

Every figure is perturbed, by the tolerance plus the worst residual
already there plus one step. The expected failing set is stated apart
from the check: a step's own supply or keep fails that step; what an item
holds fails the steps at the ends of its wires; a figure of a quantity the
law does not conserve (the electric car's kWh) fails nowhere.

Every cut is read where a grouping has at most 4,096 (all but the cars'
"by car" grouping); past that the selection is: all open, each group shut alone, each outermost group open
with the rest shut, all shut, and random cuts from a fixed seed up to
4,096. All 157,505 would take about twenty minutes (~8 ms a collapse).
Why it holds for every cut: `collapse` keeps each element's payload in
exactly one place, and a wire inside a closed group adds to one element's
inflow what it adds to another's outflow. Also on 300 well-made random
flows with random partitions: 40,325 cuts, none changing a total.

## Judgement calls

1. **The law is the second line**, after the title. Its words are the
   spec's: `law conserves energy within 0.05 quads`, `law conserves money
   exactly`, `law conserves nothing`. Several quantities may be named
   (`conserves USD, VACHR exactly`): a journal has several commodities.
2. **The balance** at every element, step and item:
   `inflow + supplied = outflow + kept`. Both may declare `supplies` (enters
   the flow there) and `keeps` (comes to rest there). Under
   `ConservesNothing`: every item read is written, or declared `given`.
3. **A figure lives on the item that holds it** (`holds`); a wire with no
   `carries` carries its item's. A transfer (ribbon, pot, posting) is one
   figure on one line, so editing it changes one line (Done when 6). Wires
   may still carry their own figures.
4. **Exact amounts**: a whole number of the quantity's smallest step
   (`places` per quantity). "Exactly" is residual 0; a tolerance is a whole
   number of steps; printing is exactly `places` digits. The parser refuses
   more places than declared, and amounts past 2^53 steps.
5. **Canonical, line-based text**: one declaration a line, clauses in a
   fixed order, identifiers quoted, a clause left out when it says nothing
   (ports that are what the wires name; a wire's port that is its item's
   id; count 1; a group's name equal to its id). Only groupings and the run
   are indented. No comments (they could not round-trip): `note` instead.
6. **The file's own identifier newtypes**, not `ItemId`/`StepId`, which
   include `collapse`'s `GroupStep`/`GroupItem`; `fromFlow` refuses those.
7. **Energy tolerance 0.05 quads**: largest residual 0.02; a box's
   rounding could reach 0.075 (fifteen numbers at Electricity Generation).
   Net Electricity Imports has no box and supplies its ribbon's 0.01
   (circular, said in its note). Intermediate boxes' totals are notes.
8. **Cars**: both cars in one file (`petrol: `, `electric: ` prefixes),
   grouped by car and by kind of stage. Tolerance computed, not chosen: half
   a gram per figure at the busiest step (57 figures: 0.029 kg). Electricity
   is a second quantity, carried, not conserved.
9. **Cars and energy read from compiled output** by `scripts/dump-sources.mjs`:
   both repos depend on `hylograph-flow-render`, which this package must
   not. The dumps record each repo's commit and any stale module (none).
10. **The journal** is invented for this repository (MIT; it replaced
    hledger's GPL-3.0 `bcexample.journal` on Andrew's word, which was
    invented data too): `sources/household-2026-03.journal`, one person's
    March 2026, 30 transactions in EUR, USD and index fund units (IDXA): a
    salary, an invoice paid in dollars, rent, groceries, utilities, a card
    paid off, savings moved, dollars changed into euros (`@@`), and fund
    units bought at a price (`@`). Accounts and transactions are steps,
    postings items; each commodity is its own quantity; **a priced posting
    counts in its own commodity**, and its transaction is an exchange that
    keeps the euros and supplies the units. At cost (`-B`) it is not exact:
    3.215 IDXA @ 93.41 is 300.31315, paid with 300.31; over the month the
    fund at cost is 400.99539, which hledger shows as 401.00 while the
    payments make 400.99. So the oracle is `hledger balance` by commodity.
11. **The reinsurance file is written by hand** (as the spec says) and held
    to clamps run in the test, an oracle independent of any converter.
    Ports `taken` and `left`. Currency `units`: the survey names none.
12. **Run marks** mirror the ranked table's seven in the file's own `Mark`.
    Times are milliseconds from the run's start. No quantity subject has a
    run; the generated files exercise it.

## Findings

About the specification:

- "Fails **at that step and only there**" holds for a step's own figure; a
  transfer's figure is in two steps' balances and fails at both ends. And
  "more than the tolerance" must exceed the tolerance plus the residual
  already there (the energy chart starts 0.02 out at two steps).
- "The total is the same under every cut" holds of **well-made** files;
  ill-made generated files (duplicate ids) broke it. Amounts must stay
  below 2^53 steps (~90 trillion dollars in cents).
- "Conserves money exactly" is not true of a journal at cost; it is
  commodity by commodity (call 10).
- "Every cut" by brute force is unaffordable for a large grouping (the
  cars by car: 157,505).

About `hylograph-flow` (ranked): nothing missing that forced a workaround.

- A closed group's **summary item repeats payloads already in a `Closed`
  group's `items`**; summing payloads over a collapsed flow double-counts
  unless summaries are skipped. Worth a sentence in `Grouping`'s header.
- `collapse` needs a `Semigroup` wire payload, so declarations cannot ride
  on wires through it: `withTallies` keeps element declarations and gives
  wires a `Tally`.
- `groupingProblems` checks repeats only, not that a `Holds`/`Member`
  names something in the flow.

## What the viewer (part C) needs from this API

- `Text.parse` / `Text.print` (`ParseFailure` has line and column);
  `Json.parseJson` for a dropped `.json`.
- `Law.withTallies file`: the flow to draw and to `collapse` (wire payload
  `Tally`; `amountOf quantity` is a ribbon's width). `Convert.groupingsOf`.
- `Law.check file` and `Law.throughCut file forest closed`: `Verdict` with
  `balances`/`failures` keyed by the `ElementKey` of the flow as drawn (a
  closed group's `GroupStep`), so one mark per failing key serves every
  view; `worst` and `totals` for the law panel.
- Editing: change one `Measure` (an item's `holds`, a step's `supplies` /
  `keeps`) and `print`: the file differs in that line only (checked for
  every figure of every subject).
- The build, git and Flight files are C's: `ConservesNothing`, `given`
  items and `run` / `mark ... from ... to ...` are ready and round-trip.
