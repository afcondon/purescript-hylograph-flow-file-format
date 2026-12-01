# REPORT: the flow file (part A of `docs/kb/plans/flow-file-and-viewer.md`)

Kept current after each step, in case the run is cut short.

## Done so far

1. Package skeleton, types (`Hylograph.Flow.File`), exact amounts
   (`.Amount`), text form (`.Text`, printer and parser).
2. Round trip on 400 generated files covering 47 kinds (every law, item,
   step, wire, grouping member, run mark; every clause both written and left
   out). JSON codec (`.Json`) and `toFlow`/`fromFlow` (`.Convert`) round
   trips on the same 400.
3. The law check (`.Law`): per-element balance, totals, worst, the
   nothing-law's unwritten reads; `throughCut` reads the totals from the
   collapsed flow; `invariance` over every cut (or a fixed selection past a
   limit). Holds on 300 well-made generated flows (24,158 cuts).

## Next

Subjects and converters: reinsurance (clamps), energy (sverdrup-unfold),
cars (sverdrup-cars), journal (hledger example).
