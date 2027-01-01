# CLAUDE.md — fml

Conventions, HTDP design style, and the conformance ratchet table live in the main `fhir` repo's
CLAUDE.md (`~/Projects/fhir`); this file holds only the notes for this package. This repo root IS the
`fml` collection (`(define collection "fml")`): modules are `fml/compile` etc., and imports of the
foundation use collection paths (`fhir/model/node`, never a relative path into another package).
The CLI is `cli.rkt` (`raco fml`); the conformance runner(s) live in `tests/` behind `--tck`.

## FML / StructureMap lang (`#lang fml`, `fml/`)
The FHIR Mapping Language as a lang: `fml/parser/grammar.rkt` is a `#lang brag` port of the
**official `hl7.org/fhir/R5/mapping.g4`** (vendored alongside as `fml/parser/mapping.g4`) — the
PUBLISHED grammar; the parser that runs is `fml/parser/descent.rkt`, written by hand and held to
it by test (since 2026-12-07: the last section of this file). Where the
g4 stubs FHIRPath ("insert reference to FhirPath grammar here"), the repo's FHIRPath cascade is
INLINED with the same rule names — so `fhirpath/parser/ast.rkt`'s `lower` turns embedded expressions
into REAL FHIRPath ASTs at parse time (`fml-fhirpath` carries the AST; nothing re-parses at
runtime). What is read beyond the specified language, and what the specification's two halves disagree on, is
in "The specified language" at the end of this file. `fml/fhirpath-print.rkt` prints ASTs back to canonical text (print∘parse fixpoint-tested) for the
StructureMap emission. Two consumers: `fml/structuremap.rkt` (AST → the StructureMap resource
jsexpr — the canonical compiled form, printed by `#lang fml`'s `main`) and `fml/transform.rkt`
(the executor): a rule matches its source element(s) (where-filtered FHIRPath over typed nodes),
binds `as` vars, then runs comma-chained target ops / `then` dependent group calls / nested rules. Targets build through TSLOTs — closures that mutate the jsexpr under
construction up to the root — whose shape is **registry-driven** (`full-field-specs`: max>1 appends
arrays, max-1 sets scalars, and a `create('T')` on a `value[x]` element picks the `value<T>` key).
`share v` reuses one target element across rules. FML's FHIRPath dialect bridges: rule variables
become `%externals` via a chain-head AST rewrite, and element-model `.value` steps retry stripped.
Conformance (`raco fml --tck` → `fml/tests/run.rkt`): the vendored
`fhir-test-cases/r5/structure-mapping` suite — **6/6 executable JSON tests, 15/15 `.map` parses**;
the 4 CDA/XML-output tests + the one StructureMap-as-JSON input are skipped (XML is out of scope
repo-wide, documented in the vendor SOURCE.txt).

`operations.rkt`: StructureMap/$transform as an operation (fhir/operation) — `(apply-operation
"StructureMap/$transform" content #:srcMap fml-text)`. It executes FML (the R5 definition's `srcMap`);
a StructureMap given only as `source`/`sourceMap` JSON is refused with that explanation.

Transforms beyond the TCK, added for real maps (fhir-examples' screening/intake.fml): the spec's datatype
constructors `c`, `cc`, `qty`, `id`, `cp`, `append` (a `constructors` table in transform.rkt); a choice
SOURCE reads whichever variant is present (`ans.value` -> `valueDecimal`); a choice TARGET takes its key
from the assigned value's type — a primitive variable's own type, a constructor's (`qty` -> Quantity) or
`create('T')` (`tgt.effective = a` -> `effectiveDateTime`); primitives render as their JSON form.
`#lang fml`'s `transform` takes FHIR JSON (or a typed node) and answers FHIR JSON. TCK unchanged: 6/6 +
15/15.

**Second corpus: matchbox + the FML tutorial** (`tests/vendor/matchbox`, ahdis/matchbox's
mapping-language test resources, Apache-2.0; `tests/matchbox-harness.rkt`; `raco fml --tck` runs both
corpora with floors in `tests/run.rkt`): every map parses (43/43); the tutorial's 13 steps run over their
logical models — each step's StructureDefinitions are the data source the map's `uses` resolve in — and
compare to the expected results (**37/37**; an expected OperationOutcome means the run must fail); the
top-level maps run over their sources (17/17; the Java tests assert single values, so no expected
outputs). Two result files are NOT expectations of the reference, and the harness says so with the
evidence from matchbox's test class (`reference-overrides`): step4b.map is never run there (its own
comment: `isInteger()` is not a FHIRPath function — the where is false here), and step6b over source6b
is expected to THROW (`only_one` over two elements — an error here too; the result file is stale).
Lesson: a corpus's result files are not all assertions — read the reference's test before calling a
difference a disagreement. CI also parses the FHIR R3/R4 inter-version maps (FHIR/interversion, 332
maps, no license so not vendored): 332/332.
What the corpus drove in the engine (transform.rkt): types from `uses` — a url the towers lack is resolved
as a StructureDefinition (data source, then packages) and registered through `fhir/sd/logical`
(`uses-types`; a later definition of the same type name replaces the earlier — the tutorial's TLeft per
step; tower types are never replaced); target slots carry the element's type and primitive code, so an
assigned value is COERCED ("12345" -> 12345 into an integer element); implicit copy and `types`/`type+`
group dispatch by the parameters' declared types; multi-source rules (cartesian), `check` (an error naming
the rule), `log` (`current-fml-log`), all five source list modes, `extends`; `where` sees the alias bound
to the candidate and may precede the alias; `cast` errors when the value does not convert; bare
invocation targets (`evaluate(result, resolve()) as observation`, the value becomes a source); `create`
of a resource type sets `resourceType`; `reference(var)` of a built target; `translate` over an embedded
`conceptmap` block (parsed into `fml-conceptmap`, emitted as a contained ConceptMap) or via
`fhir/terminology/service`'s `translate/json` through `current-terminology-resolver`; `uuid`. Grammar:
`conceptmap` anywhere among the declarations, `unmapped for s = provided`, the FHIRPath `is` operator
(only `as` stays out — it is the target alias), the mode words as identifiers, a map with no groups (a
conceptmap library). `raco fml <map> --transform <src> --structures <file|dir>`, `--parse-corpus <dir>`;
`#lang fml`'s `transform` takes `#:structures`.

**The StructureMap as the interchange form; maps as values; check** (the family's ELM analogy made
real). `structuremap.rkt` goes both ways: `structuremap->fml` reads a StructureMap resource into the
AST the engine runs (FHIRPath strings parsed and memoized, typed literal parameters, R4 `equivalence`
and `dependent.variable` understood) — the law `structuremap->fml ∘ fml->structuremap = id` holds on
every corpus map (58/58) up to the FML-only surface (`///` metadata, conceptmap prefixes, `rule-N`
names; `copy(v)` lowers as `v`; a numeric/boolean literal is a copy of a typed value as the reference
writes it; target list modes first/last/single are kept). `transform.rkt`: `register-structure-map!`,
`resolve-structure-map` (registered maps — a required `#lang fml` module registers its own — then
StructureMaps in `current-data-source`, then the packages: `sd-index` now indexes StructureMap and
ConceptMap), `map-imports`; a group is found in the map or any map it imports, transitively.
`registry.rkt`: `(structure-map ref)` — canonical, AST or resource — is a typed procedure (`smap-source`/
`smap-target` from the entry group's parameters and `uses`), `compose-maps` checks the types;
`$transform` takes `source` (canonical) and `sourceMap` (resource) besides `srcMap`. Oracles: the
tutorial run from OUR emitted StructureMaps by canonical (37/37); from the REFERENCE's `map/*.json`
(29/37 — several of those resources predate their .map: stale conditions, a missing rule; named,
floor 29: it was 30 until conditions were read by FHIRPath's singleton evaluation, see the pass of
2026-11-13 below); our StructureMap vs the reference's rule by rule, names/documentation/R4-isms normalised
(21/31; the rest are stale conditions and the reference's synthetic variables).
`check.rkt` (`raco fml check`, `check-map`, `check-map/examples`): rules, sources, targets and groups
remember their positions (the parser keeps where each stood, `attach-loc!`); the
check reports what the two StructureDefinitions decide — an element the type lacks (choice bases
through the schema's `choice-base`, a `raw` leaf is a string), a value whose type cannot go into the
element, a group call's arity or an unknown group, a required target element never assigned (warning,
unless a dependent call receives the whole target) — fail-open on anything unknown; with examples,
each result is validated (fhir-validation on demand) and an issue traced to the rule that wrote the
element (`target-paths`/`trace-target`). The corpora check clean but for three REAL findings (55/58):
`contributor` and `Composition.code` are R4 elements R5 dropped, `identifer` is a typo in syntax.map.
`project.rkt` is what fsh loads on demand (`parse-map-file`, `map-structuremap`, `check-project-map`)
so a project of FSH structures holds its maps; the worked project is fhir-examples/examples/intake-maps.
Quality pass: `schema.rkt` is the ONE reading of the registry's schema for the engine and the checker
(a Ty: type symbol | `(prim code)` | #f; `element-of type elem [forced]` -> `(element key list? ty)` or
#f, choice bases through the schema's `choice-base`, a type without a schema open; `path-type`); the
transform catalogue is DATA — `transforms` maps a name to `(transform run result-type)` via
`define-transform`/`define-constructor`, the result type (what picks a choice target's key) a name or a
procedure of the args, and an unknown transform is reported with the names there are.
A `#lang fml` module registers its StructureMap with `fhir/registry` (the module system as the FHIR
registry), and `resolve-structure-map` looks there after the data source; a rule that fails at run time
(`rule-error`: check, only_one, cast, an unknown group, an unbound variable) raises `exn:fail:diagnostic`
positioned at the rule, which `$transform` returns as an OperationOutcome carrying the line.

**Editor and agent support** (`support.rkt`, through `fhir/lang/support`): diagnostics (parse, then
`check-map`), the maps beside a document as its project, the declarations as an outline (the map with
its url as id, uses aliases, imports, concept maps, groups), hover, go to definition (an `imports`
url leads to the map that declares it), completion of declared names and keywords. The language
server loads it by collection name.

**Workspace support** (`workspace.rkt`): artifacts = each map's StructureMap with `check-map`'s
findings; `run` = every data-source resource of the map's source type (or `over`) transformed and
validated by $validate when fhir-validation is installed; `explain` = one source's result and
`check-map/examples`'s problems traced to rules, against the workspace's profiles. It also provides `guide` (below).

**Documentation for users and agents** (2026-11-08; the family's pattern, cql first — see the main
repo's CLAUDE.md). `guide.md` is the language for agents — cheat sheet, worked example, what the
checker reports, running it (command line, module, by canonical/operation, workspace), logical
models, common problems — provided by `fml/workspace` as `guide` (fhir-mcp's `learn://fml`).
`tests/guide-test.rkt` parses and checks every ```fml block, runs the cheat sheet and the worked
example over the sources the text describes and compares the results it states, and checks the
quoted findings (`subjct`; the unassigned `Observation.code` warning) word for word.
`.claude/skills/fml/SKILL.md` is the workflow without MCP (every command in it was run).
`scribblings/fml.scrbl` is the manual (now current: fml/workspace, the StructureMap round trip;
`smap?` was referenced but undocumented); `tests/docs-test.rkt` renders it and fails on a broken
reference to its own sections or `fml/…` bindings. Found writing them, then fixed: a map did not
check its source's type (`$transform` ran the Observation map over a QuestionnaireResponse).
`run-map` now refuses a source that is not of the entry group's declared source type or a type
derived from it (`check-source-type!`, through fhirpath/types' `fhir-ancestors`; nothing is checked
when the group declares no type the map knows), a diagnostic at the group; `$transform` returns it as
an OperationOutcome and `raco fml --transform` prints it positioned (it printed a stack trace for
any run-time rule error). Every corpus floor holds.


**Checked when it compiles** (2026-11-09): the `#lang fml` reader runs `check-map` on the parsed map
(the R5 types when no FHIR version is registered yet): an error-level finding fails `raco make` at its
rule. A new user's map writing `tgt.gendr` compiled and silently produced `{"gendr": …}`.

**Says what it could not read** (2026-11-09): a source read leniently loses what does not parse (a
date written `01/05/1950`, an R4-only element); `fhir/serialize/lenient`'s `lenient-drops` names those
values by path, and `#lang fml`'s `transform` warns (`#:strict?` raises), `raco fml --transform` warns
on stderr, a workspace run lists them as `unread`. `tests/drops-test.rkt`.

**Names the rule in a pipeline** (2026-11-10): `#lang fml`'s `(transform src #:validate spec)` holds
the result to its base type and the profiles `spec` names (`#t`, a canonical, an SD, an FSH project,
a list) and raises `exn:fail:user` with each problem at the rule that wrote the element, or `no rule of
<group> writes `x`` — `ensure-valid` after the map can only name the element. The reader now puts the
map's text and file into the module (`(fml-map-form ast text source)`): the quoted AST loses its
positions, so the module parses the text again on first validation. `check.rkt`'s `validate-result`
is the one place a result is validated and traced (check-map/examples uses it); `profiles-from`
resolves `--profile` as a JSON file, an FSH project (fsh/project on demand; its definitions
registered) or a canonical; a profile applies to results of its type. `tests/validate-test.rkt`.

**Says why nothing is there** (2026-11-10): when the rule an issue traces to exists but its element is
absent from the result, `validate-result` adds `(the rule here wrote nothing: its source matched nothing
in the input)` — a missing item, a `where` that held for none — beside `(no rule of <group> writes …)`.

**Names what it held the result to** (2026-11-10): `transform #:validate`'s error header is `the map's
Patient is invalid against IntakePatient (<url>) (FHIR R5 (5.0.0)):` — the profiles of the result's type
(else its base type) and the version validation read.

**Says what it could not read, at the rule** (2026-11-10): when the rule an issue traces to wrote nothing
and the lenient read dropped source values, `transform #:validate` says `its source matched nothing the
map could read — <path> ("…") could not be read`; problem paths are relative to the current directory.
guide.md shows a `#lang fml` file and the error Racket gives without the line.

**One error for an invalid result** (2026-11-10): `transform #:validate` raises `exn:fail:operation`
(fhir/operation; its OperationOutcome one issue per problem), as `ensure-valid` does — one handler,
`exn:fail:operation?`, catches both (a new user's documented handler caught nothing). guide.md says so.

**Prints FHIR JSON as FHIR writes it** (2026-11-10): `raco fml --transform` prints with
`fhir/serialize/fhir-json` (`resourceType` first).

**A primitive element takes a primitive** (2026-11-10): `check-primitive-target!` (transform.rkt) refuses an
object assigned to a primitive element, at the rule, naming the part that fits (`(a.value.code)`; an empty
`{}` — a value the lenient read dropped — is said elsewhere); a `#lang fml` module runs its positioned
parse (`located`), so a rule error names its line. Every corpus floor holds. `tests/primitive-target-test.rkt`.

**Names each example** (2026-11-10): `raco fml check --examples` names an example by its file in each
finding and in the summary, which says what the results were held to (`against IntakePatient (url)`,
else the base type and the profiles a result claims); `check-map/examples #:names`.

**Says which part wrote nothing** (2026-11-10): `current-empty-targets` (transform.rkt; a mutable hasheq
when set) records each target whose value expression came out empty, with the source value the rule
read; `transform #:validate` and `check-map/examples` set it, and `validate-result` says `(the rule here
wrote nothing: its source matched, but `(a.value.code)` was empty for {"valueString":"female"})` instead
of "its source matched nothing in the input". guide.md filters gender by its code system, tested.

**Prints indented on request** (2026-11-10): `raco fml <map> --transform <src> --indent`.

**Says when a `where` dropped it** (2026-11-11): `source-matches` records, for the targets of a rule (and
its nested rules) whose source matched items its `where` held for none of, the condition and the first
item; `validate-result` says `its source matched 1 item, but `where (linkId = 'gender')` held for none
(the first: …)` instead of blaming the input.

**Names what the `where` tested** (2026-11-11): `source-matches` keeps every item the source matched;
`validate-result`'s `where-evidence` lists the values the tested field held, with the nearest to the
literal (`held for none (the linkId there: name, gendr — did you mean 'gendr'?)`); the first item only
when the condition compares no field to a literal.


**Says a `where` at its own line** (2026-11-11): the `filtered` record `source-matches` keeps carries the
rule whose `where` held for none; `validate-result` positions the problem there (the fix is there), not
at the nested rule that would have written the element. `tests/validate-test.rkt`.

**Says why a date is unread** (2026-11-12): the lenient-read warning comes from `fhir/serialize/lenient`'s
`drops-message` — a date its month lacks gets the calendar's reason (`is no date: February 1990 has 28
days`), anything else the old wording. `tests/drops-test.rkt`.

**The specified language; the printer** (2026-11-13). The rule: this language is the one the
specification defines, read in full, and what is read beyond it is said.
- **The specification is two documents that disagree**: its text (mapping-language.html) and its
  formal grammar (`parser/mapping.g4`, vendored). The header is `/// url = '…'` and `/// name = '…'`
  metadata lines in the text (SHALL) and `map url = name` in the g4; a url is "double-quoted" in the
  text and `backticked` in the g4; a rule's name "double-quoted" in the text and a bare id in the
  g4; the text writes strings in either quote, the g4 single-quoted only; the metadata lines and the
  short form `src -> tgt: a, b;` are in the text alone. BOTH forms are read; `print.rkt` writes the
  text's (it is what the specification's examples and every published map are written in, and the g4
  stubs FHIRPath as `literal`). An earlier note here called quoted rule names a deviation: they are
  the text's form.
- **Forms the specification has that the engine lacked or dropped silently, now read, run and
  carried by the StructureMap** (`tests/spec-test.rkt`, 48 checks): metadata lines (any element of
  the resource, `name.property` paths, `"""` markdown, a complex element begun with no value —
  `fml-map-metadata`; `structuremap.rkt` `metadata->elements`/`elements->metadata`), the status
  default `draft` (it was `active`), a source's `: type`, `min..max` (fewer or more values is an error
  at the rule) and `default (…)` (`fml-source` gained type/min/max/default), constants (`let name =
  expr;`, lazy, in terms of one another, hidden by a variable — `constant-values`, StructureMap
  `const`; `check.rkt` has them in scope), the short form, `then g(a), h(b) { rules }`, bare `share`
  as a target list mode, backticked element names.
- **`print.rkt`** (`fml->text : fml-map -> string`) writes a map — parsed, or read from a StructureMap
  by `structuremap->fml` — in the specified language only: the metadata header, urls and rule names
  in double quotes, `where`/`check`/`log`/`default` always in parentheses, strings as FHIRPath
  literals, an element name that is a g4 keyword or no plain name in backticks, one declaration and
  one rule to a line. Two things a StructureMap can hold have NO specified syntax (the g4:
  "Syntax for embedded ConceptMaps excluded for now"; a target's `listRuleId`): a map that has one is
  written with the reference implementation's `conceptmap "…" { … }` block under a comment saying
  so, and `share <id>`. `raco fml --decompile <StructureMap.json>`; fhir-mcp's edit (`write … ref=`,
  `describe … as=source`) hands a stored StructureMap with no kept text back with it.
- **What is read beyond the specification is said** (`parser/parse.rkt` `specification-notes`,
  appended by `check-map`: warnings at the form, so the editor, `raco fml check` and the workspace
  show them): `where x`/`check x` without parentheses ("MUST be surrounded by a set of
  parentheses"), `where` before the alias (the R3/R4 inter-version maps), `share <id>`, a
  `conceptmap` block, a `///` line that states no element. `parenthesized?` reads the clause's own
  text (positions kept for where-clause, check-clause, target-list-mode, conceptmap, metadata).
  Our own maps, guide, manual, tests and messages are in the specified form (`where (linkId =
  'gender')`, the metadata header); a message quotes a condition as `` `where (…)` ``.
- **Laws, over the corpora** (`tests/matchbox-harness.rkt` `printed-outcome`; `raco fml --tck`,
  `tests/print-test.rkt`): the printed text parses, means the map (the same StructureMap), printed
  again is the same text, and `specification-notes` finds in it nothing but `share <id>` and
  `conceptmap` — 58/58 corpus maps, 25/25 of matchbox's StructureMap RESOURCES (resource -> text ->
  resource), and the 332 inter-version R4 maps in CI (`--parse-corpus` now writes each back too).
- `support.rkt` reads the map's name and url from the metadata lines as well as from `map`.

**Found writing the manual** (2026-11-13; `tests/run-errors-test.rkt`). A call to a group nothing
defines was a plain `error` at run time (a stack trace from `raco fml --transform`, exit 0, and no
line in `$transform`'s OperationOutcome): `run-call` takes the rule and raises `rule-error`, naming
an import that did not resolve. `unresolved-imports` (transform.rkt) is that list; `check-map` warns
once per unresolved import (`check-imports`) and decides "no group …" whenever every import
resolved — any `imports` line used to switch that check off. A transform the engine does not run
(`escape`, `dateOp`, `pointer`; `transform-names` is the catalogue) is an error of the check at its
rule (`unsupported-transform`); it checked clean and failed when run. `validate-result #:drops`
says a rule wrote nothing because the lenient read dropped its value, for `raco fml check
--examples` as for `transform #:validate` (base.rkt passes its drops instead of rewriting the
message). The fhir-test-cases suite skips 4 tests (an XML expected output, or a map given as
StructureMap JSON): the tool's count, where the note above says "4 + 1".

**The editor checks against the structures** (2026-11-13): `support.rkt`'s `diagnose` loads the R5
types when no FHIR version is registered (as the `#lang fml` reader does). In the language server's
process none is, so `check-map` knew no type and a map writing `tgt.gendr` had no finding in the
editor or from `raco fhir-lsp check` (found running the manual's editor configurations in Neovim).

**Quality, performance and specification pass** (2026-11-13; `tests/alignment-test.rkt`, 75 checks,
each failing without its change). Held to a dump of everything the package produces over its corpora
(each map's StructureMap, text and findings; every tutorial map over every source of its step, from
the FML, from our StructureMap and from the reference's; the matchbox maps over six sources; the
guide's examples — 2,166 lines) and over the 332 inter-version maps (17,360 lines): identical after
each refactoring, every other difference one of the changes below. Tests 234 -> 318.
- **Quality** (no behaviour change). An EmptyReason is data: `empty-value` | `empty-where` structs
  (transform.rkt; it was a tagged list read with `caddr`/`list-ref`), recorded by `note-empty!`;
  `validate-result` is a `match` on it through `unwritten-note`/`nothing-written` (check.rkt; a
  90-line body). One walk shape for the FHIRPath AST (`fp-parts`, `fp-map`: `free-names`,
  `rewrite-vars` and `strip-value-steps` were three copies of the same recursion). `source-matches`
  is its steps (`source-values`, `check-cardinality!`, `in-list-mode`); `translate` its two lookups.
  One definition each: `run-error` (every failure of a run; `rule-error` names the rule),
  `group-param`, `url-leaf` and fhir/canonical's `canonical-url` (five spellings of "the type a url
  names"), `structures-source` and `resource-node` (registry.rkt: base.rkt, cli.rkt twice and
  registry.rkt each built the data source of `--structures`), `loc-of` (parse.rkt), `parameters`
  and `argument` (structuremap.rkt: a transform's and a group invocation's arguments cross the
  same way). `target-paths` is a fold (it `set!` an accumulator); `child-slot!` lost a box; the
  checker computes the unresolved imports once (`cx-unresolved`); unused requires dropped.
- **Defects found on the way**, each real and none reported before:
  a date, dateTime or time literal in a map carried a syntax object (`syntax->datum/locs` took
  `syntax-e` of a struct token): the StructureMap said `@#<syntax …>` and the expression evaluated
  to nothing, silently. On a file with Windows line ends every specification note quoted text from
  some lines up (`` `where then {` ``), and parenthesized conditions were flagged: a position
  counts `\r\n` as one character — all 332 inter-version maps and several tutorial maps are such
  files (`parse-fml` reads positions against the text with `\n` line ends). `(a+1)` did not parse
  (the lexer took `a+` as a name, for the flag `type+`: `type` is a keyword now, usable as a name).
  A parenthesized call — `= (now())`, `= (iif(a, b, c))` — was read as a transform of that name,
  which there is not (`in-parentheses?`, from the datum: parentheses are FHIRPath). `<<any words>>`
  was read as a type mode and dropped; a cardinality `1.5..2` was read (both parse errors now).
  `uuid()` wrote `"parameter": []`, which is not FHIR JSON. A `uses …|version as target` with an
  untyped target parameter found no target type. A group called with the wrong number of
  arguments, a constant defined by itself and an undeterminable target type were plain `error`s.
- **The specification's transforms** (its table is the code system `http://hl7.org/fhir/map-transform`;
  hl7.org was not reachable from this session, the definitions were read from the R5 core
  package): `escape(source, fmt1, fmt2)` between plain, java, xml and json (`escapings`, a table of
  read/write pairs); `pointer(resource)` — `urn:uuid:<id>`, as the reference implementation writes
  it; `cast(source)` with the target element's own type ("Target type can be left as implicit");
  `reference`/`pointer` of a resource being built give it a random id when it has none
  (`resource-identity`; it wrote `Basic/`), of a source without an id an error (it wrote
  `Patient/#f`), of an element an error; `cp(value)` infers the system from the value
  (`contact-system`); `id(…, type)` is a coding of the identifier-type code system (it was
  `type.text`). `dateOp` stays out: the specification says "Parameters to be documented" and the
  reference implementation does not run it.
- **The engine.** A `where`/`check` is read as FHIRPath reads a collection where a Boolean is
  expected (`fp-true?`: one Boolean is its value, one other item is true, nothing or several is
  not): every condition not exactly `true` was false, so matchbox's
  `where $this.resource.ofType(FHIR.Patient)` maps (copyaliasingbug, bundle-resolve, bundleobs) ran
  and wrote nothing. What is created into an element of an abstract type has its own type's shape
  (`narrowed`: a Patient created into `Bundle.entry.resource` had a `name` that did not repeat). An
  expression's value picks a choice element's key as a variable's does (`tgt.deceased = (d - 5
  days)` wrote the key `deceased`; qr2patfordates.map).
- **The StructureMap.** A group invocation's parameters are typed as a transform's (`valueId`, a
  string's own text as `valueString`, `valueInteger`; it wrote FHIRPath text: `"'lit'"`); R4's
  `dependent.variable` is read (the call lost its arguments — this file said it was); the
  reference's form of the simple rule (`source.variable` = `target.variable`, `create` of nothing)
  is read as the simple rule (run as written it copied nothing); an `evaluate` of one string
  literal is that literal (HL7's own supplyrequest-transform example did not print to the same map;
  the eight StructureMaps of the R4/R5 core packages and CRMI now hold the printer's laws,
  `tests/print-test.rkt`).
- **Read beyond the specification, now said** (`specification-notes`): an expression as a transform
  without parentheses (`= a & b`), a rule's name in single quotes, an expression given to a group
  (a StructureMap has no place for it). And a `uses` that names another FHIR version than the
  registered one is a warning at its line (`check-versions`): one tower to a process, so the map
  is checked and run against the registered version's type — it was silent.
- **One floor went down, on purpose**: the tutorial from the reference's stale StructureMaps, 30 ->
  29. `step4b.json`'s condition is the quoted string `'a21.isInteger()'`; it counted as a pass while
  a non-Boolean condition was false. The reference never runs step4b. Everything else: 6/6 + 15/15,
  43/43, 17/17, 37/37 (both ways), 58/58 round trip, 21/31, 55/58, 58/58 + 25/25 printed, 332/332.
- **Performance.** Measured, same machine, best of 3: parsing is what costs (58 corpus maps 252 ms,
  4.3 ms a map, brag's parser; unchanged), a run is 11–130 µs, a check ~0.1 ms after the
  foundation's package index is loaded once (~1 s, when a `uses` or `imports` is not registered).
  `raco fml --tck` 3.9 -> 3.1 s: 82% of it was `parse-fml` — nine checks each parsed the same files
  — and the harness parses a file once (`parse-map-file`). The sampling profiler put a third of a
  run in `regexp-split` under `uses-types`; timed directly `uses-types` is 1 µs a call and replacing
  the regexps changed nothing measurable (kept as the cleanup it is). Left alone: FHIRPath's
  static pass runs on every evaluation (~14% of a run; caching it by type is unsafe while a
  logical model can be registered again under the same name), and the `#lang fml` module's second
  parse for positions (once per process, ~5 ms).
- **Left, named.** How the specification's text encodes the simple form in a StructureMap could
  not be read offline; we read the reference's encoding and still write a source and a target
  with no variable and no transform — writing the reference's is one clause in `rule->jsexpr`.
  Our StructureMap against the reference's stays 21/31: nine are its stale conditions or missing
  rules, one that encoding. A map pinned to another FHIR version needs two towers in one process
  (the foundation registers types by name). The formal grammar wants two parameters to a group;
  one is read (the StructureMap allows it) and not remarked on.

**Held to the validator's StructureMap engine** (2026-11-23; fhir-examples' value experiment H,
part 2: its `value-experiment/PROTOCOL.md`, `reference/map-cases.rkt`, `map-reference.rkt`). The
tutorial's 25 maps over its 18 sources, the sources changed in one way and the maps changed in one
way (a rule removed, a list mode put on a source, a `where` added, a target's value replaced by a
transform of it): 887 pairs run by this engine and by the validator jar's own (as a library, R5,
no terminology server), a third of the maps the sample, the rest only counted. Held-out agreement
88.0% -> 89.8%; the sample 92.5% -> 96.4%. Three defects of this engine, each with a case in
`tests/reference-test.rkt` that fails without its fix:
- **A text that is no number put into a number's element is an error at the rule**
  (`coerce/checked`): `tgt.a21 = append(a, 'x')` gave an integer element the string "12345x", and a
  source string copied into an integer element stayed a string — the tutorial's own step 4 says
  it is an error. `coerce` still answers the value as it stands; the two places a target is set
  check it.
- **The implicit copy is the simple form's** (`run-rule-body` `implicit?`): `src.e as s -> tgt.e as
  t then { }` copied the source value into `tgt.e`. A target that names a variable creates its
  element and no more, as the reference's result shows; `src.x -> tgt.x` (and `src.x as v ->
  tgt.x`) still copy.
- **`check` is tested before the list mode** (`source-matches`): on every element the source
  selects (after `where`), then the list mode picks. It was tested on what the list mode left.
  The specification states no order; the reference's is followed.
The reference's: a map whose FHIRPath names a variable with an underscore (`where
(s_e.exists())`) is not read there. Open: a value that is no integer put into an integer element
and then replaced is an error here at its rule, the last value there (its error comes when the
result is written). 52 of the 606 held-out pairs differ under no class and are unread: eight
sample maps do not stand for seventeen that each teach another feature. Floors unchanged: 6/6 +
15/15, 43/43, 17/17, 37/37 (both ways), 29/37, 58/58, 21/31, 55/58, 58/58 + 25/25.
**Second pass** (the same day; the 55 unread held-out pairs opened, stated first in the protocol).
Fixed, each with a case in `tests/reference-test.rkt`: **`append()` and `truncate()` take texts** —
of a complex value append joined Racket's printed form of the table (`"#hasheq((ab . test))x"` in
the result) and truncate handed the value on; both are a rule error. **A FHIRPath function that
does not exist is said by the check** (`check.rkt` `unknown-function-findings`, `transform.rkt`
`unknown-functions`, through fhirpath's `function-known?`): `fp-items` answers nothing for ANY
FHIRPath error, so `where a.isInteger()` (the tutorial's step 4b) never held and nothing said why;
it is a warning at the clause — a warning, because a corpus map runs that way and an error would
take a floor down; HL7's engine refuses to read such a map. **Named, not fixed**: a `types` group
written for a PRIMITIVE type (`group string(source src : string, target tgt : string) <<type+>>`
with `src.value as v -> tgt.value = v`) is never run: the simple form copies the primitive itself.
What it takes: `run-element-target` dispatching on a primitive source's type name and the slot's
primitive code (`types-group` compares type symbols, which a primitive has none of), `source-values`
answering the value itself for `.value` of a primitive, and a target `.value` on a primitive slot
setting the slot. The reference's: `cast(x, 'integer')` keeps the text (a leading zero stays). Open:
an explicit `tgt.aa = a` beside a `types` group for a's types runs the group here and copies whole
there. Then a fresh set nobody read — matchbox's seventeen top-level maps over FHIR resources,
667 pairs: the same result on 494 (74.1%), 168 of the 173 differences under no class. The mapping
engine is NOT covered by this method yet; those pairs (and the reference run as R4, which these
maps were written for) are the next thing to open. After adding an export to transform.rkt, `raco
setup --no-docs --pkgs fml` before the corpus run: stale compiled dependents fail with
`instantiate-linklet: mismatch`, which a catch-all handler in a harness turns into "error" for
every pair — make such a handler catch `exn:fail?` of the engine only, or check one pair by hand.
**Third and fourth passes: matchbox's own maps, read** (2026-11-23; fhir-examples' protocol
entries of those names, each stated first). Both engines were run again as R4, the version
matchbox wrote its maps for (the reference raises on 105 of the 667 pairs as R4, 137 as R5). The
six sample maps held two causes, neither a wrong result of this engine: `qty(value, unit,
system)`, a form the specification does not have and the reference refuses — read here, and now
a warning of the check (`check.rkt` `unspecified-arguments`) — and `conformsTo()`, which the
reference cannot evaluate as its engine runs a transform ("No validator configured"). Six maps
did not stand for seventeen: 98 of the other eleven maps' 108 differences were under no class.
Opened (the fourth pass), they were four causes. This engine's, each with a case in
`tests/reference-test.rkt`:
- **`translate(…, 'CodeableConcept')` into a choice element** wrote the bare name
  (`item.location`, which is not an element) where the type picks the key
  (`locationCodeableConcept`): `translate`'s result type is its third argument when that is
  Coding or CodeableConcept — 32 pairs.
- **A literal as a transform's first argument** (`copy(true)`, `cast(true, 'string')`,
  `truncate('abc', 2)`) was looked up as a variable's name and gave nothing, silently: copy,
  cast, truncate and translate read their argument with `arg-value` (a name, a literal or an
  expression in parentheses).
- **`cast` answers a value of the type asked for or fails**: `cast(true, 'integer')` handed the
  boolean on. **`truncate` cuts a primitive's text** ("source must be stringy type"): a number
  or a boolean was handed on whole. **`append` joins a boolean as FHIR writes it** (`"truex"`;
  it was Racket's `"#tx"`). One reading of a primitive as text: `primitive-text`.
- **`memberOf()` in a `where`** was "not implemented" in fhirpath, which `fp-items` reads as
  nothing: it is a function there now, and `fp-items` gives an expression that asks a
  terminology question (`asks-terminology?`, remembered per AST) the service over what is in
  context (`make-terminology/resolver` of `current-terminology-resolver`).
The reference's: `resolve()` of a reference to another entry of the same Bundle answers nothing
there, so the variable it fills has no value and the rule raises (61 pairs: bundle-resolve.map);
a text that is no boolean put into a boolean element is `false` there (Java's parseBoolean), an
error here as for a number. After the fixes, as R4: the same result on 561 of the 667 pairs
(523 before), every difference classed, none this engine's (`map-reference-r4-test.rkt` in
fhir-examples holds that). The next unread set is HL7's own structure-mapping tests under the
same changes: 183 of 199 the same, before and after; 14 of the 16 differences are the
`conformsTo()` class, two are under no class. Floors unchanged: 6/6 + 15/15, 43/43, 17/17,
37/37 (both ways), 29/37, 58/58, 21/31, 55/58, 58/58 + 25/25; tests 326 -> 341. Still named,
not fixed: the `types` group for a primitive type (ten of the tutorial set's held-out pairs).

**FHIRPath 3.0.0's new forms** (2026-11-26; fhirpath/CLAUDE.md). fhirpath's parser reads 3.0.0
(Long literals, `sort()` keys with `asc`/`desc`, instance selectors), and a StructureMap's
expressions (JSON, `structuremap->fml`) are read by it, so `fp-parts`/`fp-map` (transform.rkt) walk
the two new nodes (`fp-desc`, `fp-new`): a rule variable inside `Coding { code: v }` is rewritten
like any other. A `.map` text's FHIRPath is this package's own grammar's, which inlines N1's
cascade (FHIR R5's mapping language cites that FHIRPath) and does not read the new forms. Every
corpus floor unchanged.

**A `types` group for a primitive type is used** (2026-11-26; the gap the reference comparison
named). `group string(source src : string, target tgt : string) <<type+>>` is the copy of every
string a rule copies (the tutorial's step 1b): transform.rkt `run-element-target` looks one up by
the primitive's code and the target element's (`primitive-types-group`), not for the primitive's
own `value`, which the group writes (it recursed for ever until that guard); inside it `src.value`
is the primitive (`source-values`) and `tgt.value` its slot (`child-slot!`). The default copy is
unchanged where no such group exists. `tests/reference-test.rkt` has the case; every corpus floor
held, the map comparisons too.

**A map's text is parsed once; an R4 program keeps its own types** (2026-11-28; found timing the
languages from Python, the main repo's CLAUDE.md "The Python client, third pass").
`parse-fml` remembers its answer by text and source name (parser/parse.rkt `parsed`, emptied at
256 texts; an error is not kept): the AST is immutable and its positions and notes are kept by
its identity. A program that applies one map to many resources asked for the parse each time —
through the workspace's `artifacts` (which fhir-api's `transform` checks a map with) brag took
3.5 ms for a map of one rule, all but 0.1 ms of a transform: 5.3 ms -> 0.5 ms from Python.
`$transform` loads R5's types only when the program has loaded no FHIR version
(operations.rkt, as support.rkt does): in an R4 process it loaded R5 beside R4, a quarter of a
second of its first transform. Every corpus floor unchanged; tests 343 -> 350. Not done: a
descent reader for the mapping language (loading brag's tables is 0.3 s of a process's first
map). (Done on 2026-12-07, as the parser itself: the last section.)

**A built module keeps the map, its places and the StructureMap** (2026-11-29; the main repo's
CLAUDE.md, "Modules that keep what their build computed", second part). A `#lang fml` module kept
its AST, but a quoted AST is a copy and the parser keeps a rule's place beside the AST by the
node's identity (fhir/diagnostic `attach-loc!`): so the module kept its TEXT too and parsed it
again at the first transform, only for the places, and the module language loaded the parser, the
checker and the terminology service to start. Measured first: of the 375 ms a program took to
require one map, the grammar's parser, FHIRPath's reader, the terminology service and
`racket/random` were over 200.
- **located.rkt** (new): `positions-of` takes the places out of a parsed map as data — each
  located node's ordinal in one fixed walk (itself, then its parts left to right; pairs, vectors,
  prefab structs) with its loc — and `with-positions` puts them onto any equal copy by the same
  walk. Its test and `tests/kept-module-test.rkt` hold it over the 58 corpus maps (802 places).
- **lang/reader.rkt** emits `(fml-map-form ast positions source structuremap)`; **base.rkt**
  quotes them: `fml` is the AST with its places put back (the map registered by canonical is that
  one too), `structuremap` a literal, and `transform` runs it. The text is no longer in the module.
- **Loaded on first use** (`lazy-require`): the checker (base.rkt: `validate-result`,
  `profiles-from`, at the first `#:validate`); in transform.rkt the terminology service
  (`translate` through a ConceptMap that is no block of the map, `memberOf()`, `%terminologies`)
  and `racket/random` (`uuid()`: it brings the foreign-function library, 170 files); in
  structuremap.rkt FHIRPath's reader (only `structuremap->fml` reads expression TEXT); in
  parser/parse.rkt brag's parser of the grammar (at the first text parsed; since 2026-12-07
  never: the parser is written by hand); in check.rkt the
  parser's `specification-notes` (asked when a map is checked, not when a result is validated).
`tests/kept-module-test.rkt`: a built module loads, and runs a transform, with none of the
mapping-language parser, its grammar, the checker, FHIRPath's reader or the terminology service
declared; `structuremap` is `fml->structuremap` of the text; a `check` that fails at run time is
named at its line (`kept.map:10:`). With `with-positions` attaching nothing, 59 of its checks fail.
Measured, one machine, back to back, best of 10, whole process (Racket alone 87 ms): a program
that requires one map 375 -> 267-296 ms; fhir-examples' intake pipeline (FSH + this + CQL, with
validation) 804 -> 644-726 ms. What a first transform still pays is the FHIR version's types
(~140 ms), and a validated one the validator. Every corpus floor unchanged; tests 350 -> 484.

**The shared rule** (2026-11-29): base.rkt's reader form is `fhir/lang/kept`'s
`define-reader-form`, and `tests/kept-module-test.rkt` builds and inspects its module with that
module's `testing` helpers (the main repo's CLAUDE.md, "Third part"). No behaviour changed.


**FHIR R4, R5 and R6, by the types in force** (2026-12-02; the owner: "Can I get FHIR r6 to work
with mapping language cql and the agent workspace?"). The engine was already driven by the
registered types; what named R5 were the places that LOAD types, and they were six copies.
- `schema.rkt` has the one loader, `ensure-types! [version]`: with a version its types
  (`types-module`: `fhir/r4/schemas`, `fhir/r5/schemas`, `fhir/r6/types`), with none R5's — and
  only when the process has loaded no FHIR version. operations.rkt, support.rkt, lang/reader.rkt,
  registry.rkt and check.rkt call it. Two of those (`check-map/examples`, registry.rkt's
  `resource-node`) used to load R5 WHATEVER was there: a program that had loaded R4 and then
  checked a map's examples had R5's types put over its own (`tests/versions-test.rkt` holds a
  program's version through a check).
- `raco fml <map> --transform <src> --fhir-version 4.0.1|5.0.0|6.0.0`, and `raco fml check …
  --fhir-version` (cli.rkt `in-version`): the types, and the version's core package as the
  definitions a result is validated against (`schema.rkt` `core-package`).
- `check.rkt` `registered-fhir-version` knows the R6 ballot's types (their specification urls name
  the build, not a release), so a `uses …|4.0.1` under R6 gets its warning.
- workspace.rkt loads the workspace's own release (`workspace-types-module`, fhir/lang/workspace).
`tests/versions-test.rkt` runs one map (it writes `medication.concept`) as a command under each
version: valid under R5 and R6, refused under R4 at the rule that wrote it. No published map is
written for R6: it is held by that test and by fhir-mcp's `tests/r6-workspace-test.rkt`. Every
corpus floor unchanged; tests 484 -> 490.



**One table of versions** (2026-12-02; the main repo's CLAUDE.md, "Every version from every
route"). `schema.rkt`'s `types-module`, `core-package` and `ensure-types!` read the foundation's
`fhir/release` (they had their own patterns); `--fhir-version` takes what it reads (`6.0.0-ballot4`,
`6.0.0`, `R6`); `check.rkt`'s `registered-fhir-version` is `release-in-force`.

**A built map run by a program with no FHIR types** (found by fhir-examples' intake pipeline, once its
modules were built before the test ran): the `#lang fml` reader loads R5's types only while a map is
BUILT, and a program that then only required the built map loaded none. `uses-types` registered
`http://hl7.org/fhir/StructureDefinition/Patient` as a logical model of that name, and
`ensure-types!` took a type named Patient for a release's types: the source was read by the logical
model, and `item.answer.value.code` of a coded answer answered nothing (the pipeline's Patient had
no gender). `uses-types` loads a release's types before a `uses` of FHIR's own structures
(`core-structure?`), and `ensure-types!` with no version asks `release-in-force`.
`tests/kept-module-test.rkt` runs the built map in a process of its own (in the test's process the
build has loaded the types, which is what hid it).

**An expression is made ready once, per which of its names are variables** (2026-12-06; fhirpath's
EXPERIMENTS.md, "What the consumers gained"). `fp-items` rewrote the expression at every
evaluation (`rewrite-vars`: a rule variable named bare becomes an `%external`), which made a NEW
AST each time; fhirpath's static check and its compiler are remembered by the AST's identity, so
every evaluation was checked and compiled as an expression never seen — with fhirpath's compiled
evaluator a map run got slower (475 -> 525 µs). `readied` (transform.rkt) keeps a Reading per AST
(an ephemeron table): the names its paths start with (`free-names`), and per WHICH of them are
variables in scope the rewritten expression as a `fhirpath-procedure` (lenient), with the same
without its `.value` steps when it has any (the retry `fp-items` always made). Rewriting and
stripping commute, so the answers are the ones they were. A response of twelve items through four
where-filtered rules: 475 -> 355 µs a run. Every corpus floor unchanged (6/6 + 15/15, 43/43, 17/17,
37/37 both ways, 29/37, 58/58, 21/31, 55/58, 58/58 + 25/25); tests 493.

**A run asks the schema once and gives an expression the variables it names** (2026-12-06;
fhirpath's EXPERIMENTS.md, "Second pass"). Profiled, a map run was no longer FHIRPath's: two fifths
was `full-field-specs` (the foundation's fhir/model/introspect), which rebuilt a type's field list
for every element a rule wrote through `element-of` — it is remembered per type there now, for as
long as the type registry is what it was. A tenth more was `fp-items` making the rule's whole scope
into a table of externals at every evaluation: a Reading (transform.rkt `reading-of`) now also
holds the `names` an expression can read — its path heads and the `%externals` it names
(`extern-names`) — and only the scope's SOURCE variables of those names are given (`named`); which
heads are variables is asked of that table. The engine reads no external by name but
`terminologies`, which is set as before. A target's element path is split at its dots once
(`path-steps`, by the string itself). The same response through the same four rules: 350-385 ->
190-210 µs a run. Every corpus floor unchanged (6/6 + 15/15, 43/43, 17/17, 37/37 both ways, 29/37,
58/58, 21/31, 55/58, 58/58 + 25/25); tests 493.

**The tutorial as data, for any engine** (2026-12-06; fhir-examples' `compare/python`).
`tests/matchbox-harness.rkt` exports `tutorial-material` (each case's name, map text, logical
models, source and expectation: 'skip, 'error or the result) and `judge-tutorial` (an answer
held to an expectation); `run-tutorial` is this engine asked and judged by it. Through the Python
client the tutorial was 5 of 37: the workspace hub had pinned step 1's `TLeft`/`TRight` (the
foundation's registry; fixed there — a logical model's type is never pinned). Natively 37 of 37
before and after; fhircraft's mapper: 11 of 37. Every corpus floor unchanged; tests 493.

**The parser that runs is written by hand; the brag grammar publishes what it reads** (2026-12-07).
The owner, of sql-on-fhir and then of every language: "I want the actual parse to be based on the
hand written one for performance. Antlr and brag are means as ways to publish the grammar and
should be shown as equivalent to the faster parser". This language had no hand-written reader at
all: brag read every map (290 ms for the 58 corpus maps, 5 ms a map) and made every error.
- **`parser/descent.rkt`** (`descend : tokens -> (cons Tree Places) | Refused`) is the parser:
  recursive descent, a function to a rule, each headed by the rule as grammar.rkt writes it. Its
  Tree is brag's datum (rule names as heads, cut tokens out, groups and `@` rules spliced), so
  parse.rkt's lowering, `specification-notes` and fhirpath's `lower` read it unchanged; its Places
  are where the trees of the `placed` rules stood (frule, rule-source, rule-target, where-clause …:
  line, column, position, span, cut tokens included), which is what `attach-loc!`, the notes'
  quoted text, fml/located and the rule-positioned errors live on. One token chooses nearly
  everywhere; three places look further (a function's `(`, a concept map mapping's `:`, the `:`
  after a target that makes the short form) and none goes back. A Refused is the index of the
  first token no map could hold there, the number of tokens when the map ends too soon.
- **`parser/parse.rkt`** tokenizes, descends, lowers. A refusal becomes the diagnostic through the
  foundation's `refusal-diagnostic` (`refusal`): the words brag's error was turned into, at the
  same place. No module requires grammar.rkt but parse.rkt's `grammar-tree` submodule, which is
  the tests' (`brag-answer`: the published grammar's answer in the parser's terms — its tree and
  places, or the token it refuses; brag names the last token both when it cannot stand and when
  more is needed, told apart by one more token put after it).
- **A number's unit is a name or a string, never a keyword** (grammar.rkt: `unit : IDENTIFIER |
  STRING`; it was `identifier | STRING`). fhirpath.g4's unit is the calendar words or a string; the
  port let any name be one, the keywords that are names among them, so a number before `as`, `in`,
  `is`, `check`, `first`, `share`, `div` … read two ways, and brag's choice between the readings
  followed no rule of the grammar (it is whichever of its parallel attempts finishes first:
  `5 div -2` was the division, `5 in -2` the quantity `5 'in'` minus 2). The same change as in
  fhirpath, the same day. BEHAVIOUR — the texts read differently, all with a number directly
  before a keyword or a `backticked` name:
  `where 5 in x;` asks whether 5 is in x (it was the quantity `5 'in'` and a rule named `x`;
  likewise `contains`, `div`, `mod`, `is`); `= 5 as v;` is the value 5 named v (it was `5 'as'`
  and a rule named `v`); `where 5 check x;` checks x; `= 5 first;`, `= 5 last`, `= 5 single`,
  `= 5 share` are list modes (they were units); `= 5 type;` is 5 in a rule named `type`;
  `5 in -2` is `5 in (-2)`; and a keyword or backticked name that could only be a unit is refused
  (`(5 in)`, `= 5 where;`, ``5 `mg` ``): a unit that is no plain name is written as a string,
  `5 'in'`. No corpus map, guide example, printed map or inter-version map holds one.
- **Two forms still read two ways, one reading taken**: a number and the NAME or 'string' after it
  are a quantity with its unit (`= 5 days;`, `= 5 'kg';`), not the number and the rule's name;
  `share` and the name after it are the rule shared with, not the rule's own name. That is what an
  optional part means in the official grammars' own tool (taken when it can be), it loses no map
  (whatever the other reading reads, this one reads), and brag's parser answers the same on every
  such text of the test.
- **Messages**: the same words at the same place for a token that cannot stand (`unexpected
  identifier `oops``, `unexpected `;``). Where the map ends too soon it is now said so, at the
  last token as before: `the map ends after `{`` (it was `unexpected `{``: brag names the last
  token for both, and this language never asked which). Over the 58 corpus maps and 696 copies
  with one token changed or cut short: 126 read as before, 131 of the 628 errors changed to "the
  map ends after …", every place the same, and one message quotes a text with a `"` in it as
  written (brag's had Racket's backslashes).
- **Held** (`tests/descent-test.rkt`, 61 s): the parser brag builds from grammar.rkt gives the
  same tree with the same places, or refuses at the same token, for the 58 corpus maps (1,135
  placed rules), the guide's maps, the 58 as `fml/print` writes them, the 332 inter-version maps
  where `FML_INTERVERSION` names them (run here), 900 generated maps over every form of the
  grammar (664 read, 236 refused), 580 corpus maps with one token removed, doubled, swapped or
  replaced (528 refused, 52 still maps), EVERY sequence of up to two tokens of the 81 kinds after
  twelve beginnings (38,845 asked of both; with `FML_DESCENT_DEPTH=3`, run once: 913,007, in
  twenty minutes), and 2,586 maps ending after a number or `share`. `tests/kept-module-test.rkt`:
  a program that parses a map, and one whose map is refused, has declared neither grammar.rkt
  nor brag's parser. Two slips planted in
  descent.rkt, one at a time: a target's alias and list mode read in the other order (6 of the 8
  groups fail: 2 corpus maps, 2 printed, 48 generated, 9 changed, 4 short sequences, 117 after a
  number); a where-clause placed from the token after `where` (7 fail: 31 corpus maps, 4 of the
  guide's, 252 generated, 24 changed, 1,311 after a number).
- **Measured** (one machine, the two alternated, the least of seven): the 58 corpus maps, text to
  AST, 290 -> 19 ms, of which the lexer is 16 (tokens to tree: 269 ms by brag, 1.2 by hand); a
  process's first map, once fml/parser/parse is loaded (245 ms either way), 78-109 -> 0.3-0.6 ms
  and one with a syntax error 82-104 -> 0.3-0.5 ms (loading brag's grammar was most of it);
  `raco fml --tck` 2.6 -> 1.0 s.
- **Found on the way**: `where 5 in list;` has been a quantity and a rule's name since the
  cascade was inlined, and no test said so. Tried first and taken out: a parser that went back
  at the two-way forms to imitate brag's choices (it gave brag's reading on 258 of 355 two-way
  texts; there is no rule to imitate).
- Left: the lexer is now five sixths of a parse (2.9 µs a token: a `with-handlers` and a rebuilt
  token for each); `brag-lib` stays a dependency (the token struct, and grammar.rkt for the tests).
Every corpus floor unchanged (6/6 + 15/15, 43/43, 17/17, 37/37 both ways, 29/37, 58/58, 21/31,
55/58, 58/58 + 25/25); tests 493 -> 541; `raco test .` 46 -> 93 s (the new test is 61 of them).

**HL7's grammar given to ANTLR; the tokenizer written by hand** (2026-12-07). The brag port was
equal to the official grammar only by reading; now ANTLR itself is asked. And lexing, five sixths
of a parse, is done by hand.
- **The grammar ANTLR is given** (`tests/antlr-grammar.rkt`, made at test time; neither vendored
  file is edited). mapping.g4 (FHIR R5's, `parser/mapping.g4`) is no grammar ANTLR 4.13.2 reads as
  it stands, and it stubs FHIRPath. `mapping-edits`, each a text replaced a stated number of times
  (the test fails when a vendored file changes): the rule `const` is given its missing `;`; `const`,
  `extends` and `rule` (words of the Java ANTLR writes) are named `constant`, `extendsClause`,
  `mapRule`; the parser rule `id`, written with a lexer's character sets, is an IDENTIFIER with no
  underscore (a predicate); DELIMITEDIDENTIFIER is given its missing colon; the stub `fhirPath :
  literal` is `fhirPath : expression`. Then FHIRPath N1's parser rules (`tests/vendor/fhirpath-n1/
  fhirpath.g4`, fetched from hl7.org/fhirpath/N1, SOURCE.txt; N1 is what R5's mapping language
  cites and what this package inlines) are put before mapping.g4's lexical rules, with
  `fhirpath-edits`: four rules renamed where mapping.g4 has a rule of that name (`fpLiteral`,
  `fpInvocation`, `fpParamList`, `fpIdentifier`), `'true' | 'false'` as mapping.g4's BOOL token, a
  number as its INTEGER or NUMBER. FHIRPath's own lexical rules are left out: mapping.g4 carries a
  copy, and `lexical-differences` names how it differs (BOOL, INTEGER, NUMBER, ESC).
- **`tests/antlr-test.rkt`** (run where FML_ANTLR names antlr-4.13.2-complete.jar and java and
  javac are there; the docs workflow fetches the jar pinned by SHA-256; `tests/antlr/Check.java`
  only runs the generated lexer and parser and prints tokens, the first refused token and the
  tree). The language read here is MORE than the g4's, on purpose (the specification's text is read
  too), so the law is: (1) every text ANTLR reads is read here; (2) read by both, nested the same —
  which source, target, condition and dependent belongs to which rule, and every operator of an
  expression with the same operands (`ours-shape`, `official-shape`); (3) a text read here and
  refused by ANTLR is refused at a token that stands, in this parser's reading, in one of 18 named
  forms read beyond the g4 (`classes`, each with the sentence of this file or of
  `specification-notes` that names it; a text under no class fails the test), with an example of
  each; (4) of texts both refuse, this parser never refuses before ANTLR; (5) where the tokenizer
  makes only tokens HL7's lexer has, ANTLR's lexer cuts the text the same way (`as-official`).
  Over 44,781 texts (`tests/grammar-corpus.rkt`: the corpus maps; the corpus and inter-version
  maps RESPELLED as the g4 spells the header and the quotes; the guide's; the printed; generated
  maps; 1,500 maps DERIVED from HL7's two grammars' own rules; each with one token changed; every
  short token sequence after a beginning the g4 has; type tests; character soups): 3,349 read by
  both (16 of them nested otherwise by decision: `share x` and a name, the rule shared with here,
  the rule's own name there); 0 read by ANTLR and refused here; 1,760 read here and refused by
  ANTLR, every one classed — no `map` line 602, double-quoted 762, a keyword as a name 171, a
  condition without parentheses 129, `conceptmap` 32, no group 32, a name with an underscore
  where the g4 has `id` 8, an expression as a transform or argument 10, one parameter 5, the
  declarations in another order 3, and one each of a markdown metadata value, a rule name in
  single quotes, `share` and a name, `where` before the alias, the short form, `<<type +>>`; of
  texts both refuse, 16,727 at the same token, 22,945 further on here (counted by the kind of
  token ANTLR stops at, not classed one by one), 0 earlier. Tokens: of the 38,935 texts that hold
  only tokens HL7's lexer has, ANTLR cuts all the same; text that is no token is met at the same
  place in 2,191. About a minute.
- **Departures from the official grammars, fixed** (each in descent.rkt and grammar.rkt together;
  `tests/descent-test.rkt` at 0 disagreements). Texts READ DIFFERENTLY: `-> tgt.a = 5 kg;` is
  the number 5 in a rule named `kg` (it was the quantity `5 'kg'`): fhirpath.g4's unit is a
  calendar word or a string, so the calendar words are a token kind of their own, CALENDAR (names
  everywhere else), and a unit is CALENDAR | STRING. Texts now REFUSED: a bare non-calendar unit
  inside an expression, `where (a > 5 mg)` (`unexpected identifier `mg``; write `5 'mg'`). Texts
  now READ: `as` is FHIRPath's type cast in a CLOSED expression — in brackets, and where mapping.g4
  has `fhirPath` (`let`, `default (…)`, `where (…)`, `check (…)`, `log (…)`) — while at the top of
  an OPEN one (a transform, a condition without parentheses) it still names the variable
  (grammar.rkt's `open-expr` rules; it was never an operator); what follows a type test and binds
  tighter applies to the test, as fhirpath.g4's one left-recursive rule reads it (`a is T * 2` is
  `(a is T) * 2`, `a is T.f()` is `(a is T).f()`, `a is T[0]`; `type-postfix`, `type-product`,
  `type-sum`, nested as fhirpath.g4 nests them by `nested-type-expr`); a sign before a signed
  expression (`- - a`); `conceptmap`, `prefix`, `unmapped` and `for` as a rule's name (keywords
  here alone). Over the 397 published maps (corpus, inter-version, guide, fhir-examples' two),
  every AST and every note is what it was (`raco fml --tck` the same, but a uuid).
- **The tokenizer** (`parser/lexer.rkt`: `tokenize : string -> (listof Token)`, `tokenize/comments`)
  scans the string, a `substring` a token, and counts places as a port that counts lines does
  (`\r\n` one position and one line end, a tab to the next multiple of 8). A Token is a struct of
  this package's own (`parser/token.rkt`: type, val, offset, line, column, span); no process that
  reads a map declares brag/support or the lexer generator (`tests/kept-module-test.rkt` 6: a map
  read, one refused, one with text that is no token). The br-parser-tools lexer is
  `parser/lexer-rules.rkt`, the published token rules, loaded by tests alone; `tests/lexer-test.rkt`
  holds the two equal — the same tokens (type, value, line, column, position, span) or the same lex
  error at the same place — over 1,641,803 texts: the corpus maps as their files are and with
  `\n`, `\r\n`, `\r` line ends and tabs, the guide's, the printed, the inter-version maps and the
  same with `\r\n` (1,016 texts, 284,484 tokens), 3,058 generated, derived and changed maps, 20,000
  character soups, every string of up to four of 32 kinds of character (1,082,401) and of up to
  five of 11 (177,156), every short sequence of the pieces of a date, a `///` line and an
  external constant (358,172). 0 differ; 47 s.
- **Where ANTLR's lexer cut otherwise, the rules follow it** (texts read differently): `/* a **/
  x /* */` — a comment ends at its first `*/` (the old rule ran to the LAST `*/` it could reach and
  swallowed the rules between: a real defect); a `///` line after the map's head (anything after
  the first other token, or the four of `map url = name`) is a comment, as every `//` line is to
  HL7's lexer — it was a METADATA token there, a parse error; one that reads as metadata is a
  warning of `specification-notes` (`parse.rkt` `comment-notes`); letters and digits are ASCII's
  (`s.é` is refused now, `unrecognized text `é``; Unicode letters were names); white space is space,
  tab, `\r`, `\n` (a form feed is refused now); a `//` comment ends at `\r` too; `% name` with
  spaces or comments after the `%` is an external constant (the g4: two tokens), and so is
  ``%`e x` ``; a 'text' no quote closes ends at its last `\'` (`'C:\'` at the end of a map; it was a
  lex error); `'\uD83D\uDE00'` is one character (half a pair alone is U+FFFD; both were a lex error). What stays cut
  otherwise, named in lexer-rules.rkt's header: a `%constant` is one token, `type+` is `type` and
  `+` (so `(type+1)` is an addition), `` \` `` escapes in a backticked name, "double-quoted" and
  `///` metadata are the text's tokens, and the keyword lists differ (CALENDAR here; `conceptmap`,
  `prefix`, `unmapped`, `for`, `type` here alone).
- **Measured** (one machine, the two alternated, the least of seven runs in a process, three
  alternations; a parse with a new text each time, past `parse-fml`'s cache): tokenizing the 58
  corpus maps 14.2-14.9 -> 0.77-0.83 ms; text to AST 18.6 -> 4.9 ms; the 332 inter-version maps
  tokenized 253 -> 12.8 ms, parsed 358 -> 95 ms; `raco fml --parse-corpus` over them (the slowest
  parsing command), least of six runs, 2.32 -> 1.47 s; `raco fml --tck` 1.05 -> 1.01 s (noise).
  The parse is now lowering and the tree; the tokenizer is a fifth of it.
- **Slips planted and taken out**: in the tokenizer (`5.` read as one number) — lexer-test fails
  all 5 of its cases (1 corpus text, 542 generated, and an exception in the rest); in the parser
  (`type-sum` reading a unary operand) — descent-test fails 2 cases (6 generated maps, 616 after a
  type test) and antlr-test 2 (45 texts ANTLR reads refused, 25 refused before ANTLR).
- Suite 541 -> 578 tests (with FML_INTERVERSION; the ANTLR test adds 10 where FML_ANTLR is set);
  `raco test .` 1 min 26 s -> 2 min 52 s. Every floor where it was (6/6 + 15/15, 43/43, 17/17,
  37/37 both ways, 29/37, 58/58, 21/31, 55/58, 58/58 + 25/25).
- Left: the texts both refuse where this parser goes on further are counted by the kind of the
  token ANTLR stops at (DELIM, a keyword as a name, an operator in an open expression …), not
  each tied to a class; the brag grammar stays a `#lang brag` module, so brag-lib stays a
  dependency (tests only).

**The mapping language through the Core IR** (2026-12-11; the fhir repository's `docs/core-ir.md`,
phase 4; `EXPERIMENTS.md` has the profile and the measurements). Opt-in when built (`FML_ENGINE=ir`
sends `run-map` there; `engine-run-map` is the engine, the old body); the default behind a tier
since 2026-12-12 (the next section).
- **Measured first**: on small maps a run's fixed cost (imports resolved, every `uses` registered
  again at EVERY run: 63% of the tutorial's samples); on a map of filters FHIRPath (69%, a third of
  it `fp-items`' own wrapping); on a map that builds a list, the target (60-66%, quadratic: the
  immutable target is rebuilt at every write, qr2obs 0.75 ms at 50 items, 24 ms at 800).
- **What was built**: `fhir/fhir/ir/map.rkt` (the foundation: a map-program's body as data —
  groups, rules, sources, targets, calls by index, constants, FHIRPath sites with the names bound
  where they stand, origins and Locs — and `verify-map`); `ir/lower.rkt` (the AST to it, what the
  engine resolves per run resolved once); `ir/runtime.rkt` (the target built BY MUTATION behind a
  Place, read as the immutable value the engine holds; a site's ready forms kept per site; errors at
  the rule's place); `ir/tree.rkt` (the reference) and `ir/closure.rkt` (staged; `FML_IR=tree`
  picks the tree); `ir.rkt` (a map prepared once — lowered, verified with each site by FHIRPath's
  verifier, compiled — and kept while the type registry, the registered maps and resources, and
  each unregistered `uses`'s definition are what they were). transform.rkt gained an `internal`
  submodule (its context, slots, transforms, errors and records, uncontracted, for the back ends)
  and `fml-registrations` (a count the preparation compares). The transforms stay the engine's
  table: a map-program names one, the back ends call it.
- **Held**: `tests/ir-test.rkt` (in `raco test`): the corpus (tutorial, matchbox, HL7's
  structure-mapping maps over their sources), each source changed in one way, and 1,499 generated
  maps (`tests/ir-generate.rkt`: every list mode, cardinality, default, where/check/log, every
  transform and one that is none, shares, `types` groups, `extends`, calls right and wrong, nested
  rules, constants, an embedded concept map; logical-model and FHIR worlds; shrinking by lines and
  by the source's elements) — 3,800 cases on four arms (engine, tree, closure, closure+passes),
  the whole outcome compared (result or error with message, kind and place; empty-target records;
  log; what the run read of the lazy source), every program verified: 0 differ. One-off: about
  22,000 generated maps over sixteen seeds (three in five end in a rule's error, compared whole),
  0 differ (it found one: `ir-run-map`'s range contract refused
  a non-object result the engine's `run-map` contract words otherwise); fhir-examples' reference
  pairs (the tutorial's 887, matchbox's 667, HL7's tests' 199) through the same harness, 0 differ,
  and `map-reference.rkt ours` answers identical under both engines (also as R4). `raco fml --tck`
  the same under both engines and both back ends (every floor); `raco test -p fml` 611 under both;
  fsh 985 under both; fhir-examples' map-reference, intake-maps, intake-pipeline,
  family-versions, screening and pipeline tests under both. Mutation analysis was not done (the
  owner stopped it).
- **Measured** (`tests/ir-bench.rkt`, least of 25 rounds, five alternations, a shared machine):
  the tutorial 25 -> 19 µs a case, matchbox 33.5 -> 25 µs, qr2patient at 600 items 1.52 -> 1.11 ms,
  qr2obs at 600 items 15.4 -> 4.25 ms, pat2pat 12.8 -> 4.26 ms (linear now). FHIRPath's passes
  inside a map: level. Slower: a process alternating maps whose `uses` re-register a type of one
  name prepares again at each change (~20 µs more than the engine's prologue).
- **Not built**: map-level passes (none measured to pay: a rule skipped for a source Need would
  read what the source path reads); the transforms as IR catalogue operations; sites typed by their
  source's type (FHIRPath's entry types them at run time, as for the engine).

**The map-program is the default, once a map has earned it** (2026-12-12; the owner: "Now make the
views and maps IR routes the default"; EXPERIMENTS.md, "The default, behind a tier").
`current-map-engine` (transform.rkt) is `'tiered` unless `FML_ENGINE` names `engine` (this
module's own, the reference) or `ir` (the map-program from a map's first run).
- **Measured first**: flipped outright, the route loses where a map is prepared and not run
  enough to earn it — the tutorial, whose steps each define `TLeft` anew, so every preparation is
  thrown away by the next step's (63 -> 101 µs a case), and any short process (`raco fml --tck`
  885 -> 988 ms, one `--transform` 599 -> 724 ms: its modules and FHIRPath's IR are 60 to 100 ms to
  load).
- **The rule** (`tiered-run-map`, `visits`, `spent`, `current-map-compile-after`): a map is run by
  the engine until its runs IN THIS WORLD have visited 1,000 rules and rule bodies
  (`FML_COMPILE_AFTER`), by the map-program from then on. The count is kept by the map's identity
  (`parse-fml` answers one map per text) with the type registry's generation as it was when the
  map's last run ended; when the registry has moved since, the count starts again, because a
  preparation holds only while the registry is what it was. Registering an equal definition again
  does not move it (a map over logical models run again and again is prepared); another step's
  `TLeft` does (the tutorial stays the engine's and prepares nothing). A run that raises is not
  counted. The first run of a map is always the engine's, whatever its size.
- **Held**: the harness's arm `tiered` (tests/ir-harness.rkt: `tiered-run-map` with a budget of
  one rule, each case run twice on fresh sources, the two outcomes one and compared whole with the
  engine's): 2,304 corpus cases and 1,499 generated maps on five arms, 0 differ. `raco test -p fml`
  615 under the default, `FML_ENGINE=engine`, `=ir` and `FML_COMPILE_AFTER=0`; `raco fml --tck`
  every floor, the same output with the budget 0; fsh 985; fhir-mcp 1,545, fhir-api 488 and
  fhir-examples 5,209 under the default and with the budget 0. The standalone `fml` built and run
  with the sources hidden answers the same on both sides of the switch.
- **Measured** (one machine; the family of 2026-12-09 / the engine today / the default / the
  route at once): matchbox's maps 67.4 / 63.7 / 44.6 / 45.5 µs a case; a response of 600 items to a
  Patient 2.31 / 1.80 / 1.21 / 1.18 ms; to an Observation of 600 components 23.2 / 26.0 / 6.4 /
  5.5 ms; a Patient of 200 names and telecoms 19.8 / 23.5 / 6.5 / 6.1 ms; the tutorial 65.9 / 63.1 /
  63.6 / 100.8 µs a case. The tier's own bookkeeping: 0.7 µs a run. Whole commands, CPU, the least
  of fifteen (default / engine / at once): `raco fml --tck` 895 / 885 / 988 ms; one `--transform`
  604 / 599 / 724 ms.
- The harness's arm calls `tiered-run-map` from the `internal` submodule: `run-map`'s contract
  refuses a result that is no object, which a generated map can make and the engine's uncontracted
  entry answers.

**Published maps: a value made on its own; `translate`'s output; a choice's key** (2026-12-13; the
fhir repository's ecosystem plan, phase F: `QuestionnaireResponse/$extract` by a StructureMap, held
to HL7's engine over WHO's immunization guide's 33 published responses and SDC's own maps —
fhir-examples' `ecosystem/forms-extract.rkt`). As first measured all 33 of WHO's cases were refused
here; after these four, 34 of 36 map cases state the same facts as HL7's engine (2,630), and the
two others are WHO's own map writing a Quantity into a Quantity's number, refused here at the
rule ("A primitive element takes a primitive") and written by the reference. `tests/
standalone-target-test.rkt` (5 cases, each on the engine and both back ends of the map-program,
which must answer the same).
- **A value made on its own is a target, and is read as a source** (transform.rkt `standalone`,
  `standalone-type`, `created-type`, `as-source`, `readable`, `element-values`; ir/tree.rkt,
  ir/closure.rkt, ir/runtime.rkt the same). `qr -> create('<a logical model's url>') as model then
  { qr then Fill(qr, model); qr then Write(model, bundle); }` is how every WHO map is written.
  The variable of a target with NO context was bound to the transform's bare JSON, which nothing
  could write into ("target context immz is not a target") and no expression could read (SDC's
  own map: `cc(…) as coding`, then `obs.code = (%coding)` wrote the printed form of a hash
  table into a string). An object such a target makes is now a root slot of its type — the type
  `create` names (an alias, a type, or a structure by its canonical: the `uses` of that url, else
  the definition registered as `uses` registers one), else the transform's own result type
  (`cc` a CodeableConcept). Given to a SOURCE parameter of a group (`call-group`, `call-scope`)
  it is read as it stands, a node of its type; a source that names one of its elements reads it
  the same way; a FHIRPath expression that names the variable is given it as a node (a typed
  target was never an external: `fp-items`, `site-items`). The reference implementation says it
  of its variables: "once source, always source, but target can be treated as source". An
  expression that names a target now reads the target built so far, which costs a read of it
  per evaluation; it answered nothing before.
- **A variable that holds a built value carries its type** (`variable-type-name`): `c(…) as
  coding`, then `obs.value = coding` picks the choice's key from it.
- **`translate`'s output is read in any case** (`translate-output`): WHO writes `'coding'`; by
  its exact spelling alone it was the code, a string written where a Coding was asked for.
- **A choice given a type it does not take is written under that type's key** (schema.rkt
  `element-of`: R4's `Observation.value[x]` and a Coding is `valueCoding`, as the reference
  writes it; a validator then says the element is not there). It was the bare name `value`,
  which is no FHIR key at all.
Every floor where it was (6/6 + 15/15, 43/43, 17/17, 37/37 both ways, 29/37, 58/58, 21/31, 55/58,
58/58 + 25/25; the engine and the map-program 0 differ over the corpus and the generated maps);
tests 615 -> 621.

**FHIR's codes through the generated core sets** (2026-12-14; the fhir repository's CLAUDE.md, "The
spec-driven sweep, over the core"). The modules where this language meets FHIR name a code of a
published code system as `(code:<set> "x")` from `fhir/core/r4/codes` or `fhir/core/r5/codes`
(generated from the core packages), a core extension by `ext:<name>` from `fhir/core/r4/extensions`,
and a set's codes by `code-set-codes` where a list was typed. `tests/spec-driven-test.rkt` holds
them to it, each exception named with its reason; the language's own words (lexer, parser,
printer, editor support) are not held. No answer changed.
Here: the StructureMap's transforms, list modes, group type modes and input modes are R5's sets
(`specified-transforms` in check.rkt is `codes:map-transform`), a ConceptMap's relationship is
R5's and an R4 equivalence is read through R4's set, `id()`'s type system is the identifier-type
set's code system (`code-set-systems`), and `cp()`'s inferred system is a contact point system code.

## A shape nothing defines is said (2027-01-01)
`fml check` warns once, at its `uses` line, for each structure nothing here defines (cli.rkt `missing`): a map
over shapes of one's own was "0 findings" when `--structures` was forgotten. Only the command line says it: a
module or a workspace may be given the definition later. And `$transform` resolves the map's `uses` before it
reads the content (`operations.rkt`), so content in a logical model's shape is read by that model.
