# Engine experiments

Ideas from programming-language implementation applied to the mapping language's engine, one at a
time, each stated as a hypothesis, measured, and kept here whether it won or lost (as
fhirpath/EXPERIMENTS.md does for FHIRPath). The first is the Core IR's phase 4
(fhir/docs/core-ir.md): a map run as a map-program on two back ends, behind `FML_ENGINE=ir`.

## The benchmark

**`tests/ir-workloads.rkt`** — what a map run is asked to do, three ways:

- **tutorial**: the FHIR mapping-language tutorial's 37 cases (13 steps, logical models) — small
  maps over small sources, where a run's fixed costs show;
- **matchbox**: matchbox's 17 top-level maps over their FHIR sources;
- **large inputs**, made here at 60 and 600 items: `qr2patient` (a QuestionnaireResponse to a
  Patient, its rules each a `where` over every item: FHIRPath's share), `qr2obs` (the same
  QuestionnaireResponse to an Observation with a component a reading: a list built entry by entry),
  `pat2pat` (a Patient of many names and telecoms copied through groups and the implicit copy).

**`tests/ir-bench.rkt [rounds] [alternations] [arm …]`** (not run by `raco test`): every workload
by every arm, the arms alternated in one process, a measurement CPU time outside collection, the
least of the rounds, each round long enough for the millisecond clock; a case's preparation is
reused as a program that maps resource after resource has it. The arms: `engine` (transform.rkt),
`tree` (the map-program's reference back end, its FHIRPath on `ir-tree` without passes),
`tree/default` (the same with its FHIRPath on the evaluator in force), `closure` (the staged back
end, FHIRPath's passes off), `closure+passes` (FHIRPath's passes in force: what `FML_ENGINE=ir`
runs). `tree/default` against `closure` is what staging alone buys; `closure` against
`closure+passes` what FHIRPath's passes buy inside a map.

**The law.** The engine is the reference. `tests/ir-harness.rkt` runs a map over a source on every
arm through fhir/ir/harness's `differential` and compares the WHOLE outcome: the JSON written, or
the error raised — its message, kind and place (a rule-positioned error is a fhir/diagnostic,
compared as a struct) —, the `current-empty-targets` records `validate-result` reads, what the
map's `log` said, and what the run read of the lazy source and left out (`node-drops`); every
lowered program is verified first.

## Where the time was (before anything was built)

Measured on an instrumented copy of transform.rkt (timers around each part of a run) and with the
sampler; one machine, shared (load about 2):

| workload | a run | FHIRPath | target construction | the prologue | transforms |
|---|---|---|---|---|---|
| tutorial | 15 µs a case | 17% | 8% | 16% (+ `uses-types`, below) | 3% |
| matchbox | 28 µs a case | 39% | 11% | 7% | 2% |
| qr2patient, 600 items | 2.2 ms | 69% (a third of it `fp-items`' own wrapping) | 1% | 0% | 0% |
| qr2obs, 600 items | 17.9 ms | 8% | 60% | 0% | 5% |
| pat2pat, 600 items | 15.2 ms | 1% | 66% | 0% | 2% |

- **The prologue.** Every run resolves the map's imports and registers each `uses` as a type
  (`uses-types`, through fhir/sd/logical): in the sampled tutorial it was 63% of all samples, the
  canonical's `|version` split and logical models' fields rebuilt for every run of the same map.
- **Targets are quadratic.** The engine builds the target as immutable JSON through a chain of
  closures: a write rebuilds every enclosing object and an append copies the list. A list of n
  entries costs n²: qr2obs 0.75 ms at 50 items, 9 ms at 400, 24 ms at 800.
- **FHIRPath** is what a map of filters spends (qr2patient), and a third of that is the engine's
  own wrapping of each expression (the externals table, the handlers, the `.value` retry).
- **Group dispatch, list modes, rule matching, coercion and writing JSON** are each a few percent.

So the hypothesis: a program prepared once per map (imports, types, groups by index, sites), a
target built by mutation, and the per-site work made ready once, should pay on every workload;
FHIRPath's own passes inside a map are worth little where FHIRPath is a small share.

## What was built

- **`fhir/ir/map.rkt`** (the foundation): the body of a `map-program` as data — groups (their
  parameters, parent, `types` flags), rules (sources with their list mode, cardinality, default,
  `where`/`check`/`log`; targets as an element path and a transform or a value; calls by group
  index; nested rules; the simple form), constants, and each FHIRPath expression a Site: its
  FHIRPath IR program and the names it may read that are bound where it stands. Every part keeps
  its origin (the map's node) and a Loc. `verify-map` (errors as values): the structure, every
  index, every reference bound where it stands (FML's scopes are lexical), every Loc well formed,
  every site verified by a procedure the caller gives (FHIRPath's verifier, in its dialect, its
  steps held to the schemas).
- **`ir/lower.rkt`**: the engine's AST to that body, with what the engine resolves at every run
  resolved once (groups of the map and its imports in call order, a parameter's type, a target's
  path, which rules are the simple form, which names are bound).
- **`ir/runtime.rkt`**: the target built in place (a mutable object or list behind a Place; a slot
  is the engine's `tslot` with a place, so the engine's transforms run unchanged), read back as
  exactly the immutable value the engine would hold; a site's ready forms kept per site by which of
  its heads are variables (the engine's `fp-items` made once); the errors at the rule's place.
- **`ir/tree.rkt`** (the reference: a match per form) and **`ir/closure.rkt`** (staged: groups by
  index in a vector, a transform's entry, the type a transform picks a choice key by, the `types`
  group for a pair of types, a target's path and an inline cache per step resolved when the
  program is compiled; compiling never raises — an unknown transform or group fails when it runs,
  with the tree's message).
- **`ir.rkt`**: a map PREPARED once (imports resolved, `uses` registered, lowered, verified,
  compiled per back end) and kept for as long as what it read is what it was: the type registry's
  generation, the maps and resources registered (when the map has imports), and each `uses` that
  no registered type answers resolving to an equal definition.
- **`FML_ENGINE=ir`** (transform.rkt's `run-map`; `FML_IR=tree|closure`, default closure). The
  default is the engine.

## The result

`tests/ir-bench.rkt 25 5`, one machine shared with two other agents' work (load about 3), the
least of 25 rounds, five alternations:

| workload | engine | tree | tree/default | closure | closure+passes |
|---|---|---|---|---|---|
| tutorial (37 cases) | 25.0 µs | 19.6 µs | 20.3 µs | 18.6 µs | 19.2 µs |
| matchbox (17 maps) | 33.5 µs | 27.6 µs | 26.5 µs | 23.9 µs | 25.1 µs |
| qr2patient, 60 items | 193 µs | 219 µs | 203 µs | 148 µs | 148 µs |
| qr2obs, 60 items | 924 µs | 582 µs | 582 µs | 450 µs | 476 µs |
| pat2pat, 60 items | 790 µs | 473 µs | 469 µs | 436 µs | 442 µs |
| qr2patient, 600 items | 1.52 ms | 1.84 ms | 1.59 ms | 1.12 ms | 1.11 ms |
| qr2obs, 600 items | 15.4 ms | 5.5 ms | 5.13 ms | 4.5 ms | 4.25 ms |
| pat2pat, 600 items | 12.8 ms | 4.33 ms | 4.41 ms | 4.11 ms | 4.26 ms |

Run again when the machine had quietened (load 0.6 at the start, 2 by the end): the engine's and
`closure+passes`' figures within 5% of these (the tree arms on qr2patient at 600 items up to 14%
slower), the same order everywhere (`closure+passes`: tutorial 19.8 µs, matchbox 24.8 µs,
qr2patient at 600 items 1.17 ms, qr2obs 4.33 ms, pat2pat 4.29 ms; the engine 25.3 µs, 33.8 µs,
1.54 ms, 15.3 ms, 12.7 ms).

By piece:
- **The preparation kept, and targets by mutation** (engine -> tree): small maps a fifth faster
  (the prologue is gone from every run but the first); a list built entry by entry is linear —
  qr2obs and pat2pat at 600 items three times faster, and the gap grows with the list.
- **Staging** (tree/default -> closure): a fifth to a quarter more where FHIRPath sites and rules
  repeat (qr2patient 1.59 -> 1.12 ms, matchbox 26.5 -> 23.9 µs); little where targets dominate.
- **FHIRPath's passes inside a map** (closure -> closure+passes): level everywhere, within this
  machine's spread. The expressions maps write are short paths and comparisons; the passes win on
  unions, folds and filters over large collections, which maps rarely write.
- **Where it is slower**: a process that alternates maps whose `uses` register types of one name
  (the tutorial's steps each define `TLeft`) prepares again at every change — lowering, verifying
  and compiling a map is about 20 µs more than the engine's prologue (measured cycling the tutorial
  steps: engine 57 µs a case, closure about 78). A map that is run once costs that once.

## Not built, and why

- **Map-level passes.** A rule skipped when the source lacks what its source path reads: the
  source's path IS the read (it records what the lenient node left out), and a rule whose path
  finds nothing already does nothing else, so the question would cost what it saves. Group calls
  with a constant callee are resolved when the program is compiled (the closure back end), not by
  a pass. Dead-variable elimination: no corpus map binds a variable it never uses in a way that
  costs a measurable share.
- **The transforms as catalogue operations.** They stay the engine's own table (`map-op` names
  one, the back ends call the engine's procedure): each reads and writes slots, and every one is a
  few percent at most of any workload.
- **Typing a site by its source's type.** Sites are lowered with no focus type; at run time each
  goes through FHIRPath's entry, which lowers it for the type it meets (as the engine does).

## The default, behind a tier (2026-12-12)

The owner asked for the route to be the default. What stood in the way was measured in "The
result": a preparation costs some tens of microseconds and is thrown away when the type registry
moves, and the route's modules with FHIRPath's IR cost a process 60 to 100 ms to load.

| workload (a case or a run) | engine | route at once | default (tiered) |
|---|---|---|---|
| the tutorial, case after case (each step registers its TLeft anew) | 63.1 µs | 100.8 µs | 63.6 µs |
| matchbox's maps | 63.7 µs | 45.5 µs | 44.6 µs |
| a response of 600 items to a Patient | 1.80 ms | 1.18 ms | 1.21 ms |
| … to an Observation of 600 components | 26.0 ms | 5.5 ms | 6.4 ms |
| a Patient of 200 names and telecoms | 23.5 ms | 6.1 ms | 6.5 ms |
| `raco fml --tck` (CPU) | 885 ms | 988 ms | 895 ms |
| `raco fml <map> --transform <one resource>` (CPU) | 599 ms | 724 ms | 604 ms |

The rule: the engine until a map's runs in one world have visited 1,000 rules and rule bodies,
the map-program from then on; a world ends when the type registry moves between two runs of the
map. A count of work, not of runs: a response of 600 items is past it after one run, a map of
three rules after some hundreds. Tried first and changed: the accounting in a `dynamic-wind` (1.4
µs a run on the tutorial's 60 µs cases; in line, 0.7).

Not built: deciding a map's FIRST run by the size of its source (a single run over 600 items is
four times slower by the engine, once; knowing the size means walking the source first).
