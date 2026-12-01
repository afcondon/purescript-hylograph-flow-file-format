// Writes what two neighbouring repositories say, as JSON, for the
// converters to read: Lawrence Livermore's 2024 energy chart as
// sverdrup-unfold transcribed it, and the two cars' flows of mass as the
// sverdrup-cars model builds them. Read from each repository's compiled
// output (its `output/`), so neither is built or edited here: they depend
// on hylograph-flow-render, which this package must not.
//
//   node scripts/dump-sources.mjs            (from the package root)
//
// Each file records the repository's commit and which of the modules read
// have compiled output older than their source (`staleModules`), so a dump
// made from a stale build says so.
import { execSync } from "node:child_process";
import { statSync, writeFileSync } from "node:fs";
import { join, resolve } from "node:path";

const root = resolve(process.cwd());
const work = resolve(root, "..");

function provenance(repo, modules) {
  const dir = join(work, repo);
  const commit = execSync("git rev-parse HEAD", { cwd: dir }).toString().trim();
  const dirty = execSync("git status --porcelain -- src", { cwd: dir }).toString().trim() !== "";
  // a module's compiled output older than its own source
  const stale = modules.filter((m) =>
    statSync(join(dir, "output", m, "index.js")).mtimeMs < statSync(join(dir, "src", ...m.split(".")) + ".purs").mtimeMs);
  return { repository: repo, commit, sourcesChangedSinceCommit: dirty, modulesRead: modules, staleModules: stale };
}

const tag = (value) => value.constructor.name;

// ---------------------------------------------------------------------------
// The energy chart
// ---------------------------------------------------------------------------

{
  const out = join(work, "sverdrup-unfold", "output");
  const Energy = await import(join(out, "Unfold.Energy", "index.js"));
  const grouping = (g) => {
    switch (tag(g)) {
      case "Member": return { step: g.value0.value0 };
      case "Holds": return { item: g.value0.value0 };
      case "Group": return { group: g.value0, name: g.value1, members: g.value2.map(grouping) };
      default: throw new Error("unknown grouping " + tag(g));
    }
  };
  const dump = {
    provenance: provenance("sverdrup-unfold", ["Unfold.Energy", "Unfold.Subject"]),
    module: "Unfold.Energy",
    chartTitle: Energy.chartTitle,
    pageUrl: Energy.pageUrl,
    chartUrl: Energy.chartUrl,
    readOn: Energy.readOn,
    footnote: Energy.footnote,
    titleTotal: Energy.titleTotal,
    ribbons: Energy.ribbons,
    boxes: Energy.boxes,
    maps: Energy.maps.map((m) => ({ name: m.name, grouping: m.grouping.map(grouping) })),
  };
  writeFileSync(join(root, "sources", "energy-2024.json"), JSON.stringify(dump, null, 2) + "\n");
}

// ---------------------------------------------------------------------------
// The two cars
// ---------------------------------------------------------------------------

{
  const out = join(work, "sverdrup-cars", "output");
  const Facts = await import(join(out, "Cars.Facts", "index.js"));
  const Flow = await import(join(out, "Cars.Flow", "index.js"));
  const Model = await import(join(out, "Cars.Model", "index.js"));
  const view = { ...Model.defaultView, reach: Model.BehindThePump.value, charging: Model.GridMix.value };
  const pair = Facts.balancedPair(view);
  if (tag(pair) !== "Just") throw new Error("the model does not balance the cars for this view");
  const car = (balanced) => {
    const flow = Flow.balancedFlow(balanced);
    const id = (x) => x.value0;
    const load = (l) => tag(l) === "Mass"
      ? { substance: Model.substanceName(l.value0), kg: l.value1 }
      : { kwh: l.value0 };
    const totals = Flow.totals(balanced);
    return {
      steps: flow.steps.map((s) => ({ id: id(s.id), name: s.name.value0 ?? null, stage: tag(s.payload), stageName: Flow.stageName(s.payload) })),
      items: flow.items.map((i) => ({ id: id(i.id), name: i.name.value0 ?? null, substance: Model.substanceName(i.payload) })),
      wires: flow.wires.map((w) => tag(w.id) === "Reads"
        ? { reads: { item: id(w.id.value0), step: id(w.id.value1), port: id(w.id.value2) }, load: load(w.payload) }
        : { writes: { step: id(w.id.value0), port: id(w.id.value1), item: id(w.id.value2) }, load: load(w.payload) }),
      totals: { ...totals, intakeBySubstance: totals.intakeBySubstance.map((x) => ({ substance: Model.substanceName(x.substance), kg: x.kg })) },
    };
  };
  const dump = {
    provenance: provenance("sverdrup-cars", ["Cars.Facts", "Cars.Flow", "Cars.Model", "Cars.Data"]),
    view: "Europe, twenty years (the default), charged from the grid (GridMix), everything behind the pump (BehindThePump): as sverdrup-unfold's Unfold.Cars",
    petrol: car(pair.value0.petrol),
    electric: car(pair.value0.electric),
  };
  writeFileSync(join(root, "sources", "two-cars.json"), JSON.stringify(dump, null, 2) + "\n");
}
