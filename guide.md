# FHIR Mapping Language (FML)

FML converts data from one structure to another: a QuestionnaireResponse into a Patient, a form of
your own design (a logical model) into FHIR resources, one FHIR version into another. A map names its
source and target structures and lists rules, each reading source elements and writing target
elements. It compiles to a StructureMap resource, the standard form, and runs over one source
resource at a time.

This guide is for writing FML here: the language in brief, the ways to run and check a map, and
what to do when something goes wrong. The specification is the reference for the language itself.

## Official references
- FHIR Mapping Language: https://hl7.org/fhir/R5/mapping-language.html
- The StructureMap resource it compiles to: https://hl7.org/fhir/R5/structuremap.html
- The mapping tutorial: https://hl7.org/fhir/R5/mapping-tutorial.html

## Cheat sheet
```fml
/// url = 'http://example.org/StructureMap/qr2patient'
/// name = 'QR2Patient'

uses "http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse" as source
uses "http://hl7.org/fhir/StructureDefinition/Patient" as target

group main(source src : QuestionnaireResponse, target tgt : Patient) {
  src.item as item where (linkId = 'gender') -> tgt.gender = (item.answer.value.code);
  src.item as item where (linkId = 'birth') then {
    item.answer as a -> tgt.birthDate = (a.value);
  };
}
```
A rule reads `source -> target`: `src.item as item` binds each matching element, `where` filters
(FHIRPath, evaluated with the alias bound; a single Boolean is its value, a single item of another
kind holds — `where (item.answer.value.ofType(Coding))` — and nothing, or several items, does not),
`-> tgt.x = v` writes the target. `then { … }` nests
rules; `then g(a, b)` calls another group. A value is a variable, a literal, FHIRPath in
parentheses, or a transform: `create('Type')`, `copy`, `cast(v, 'type')` (`cast(v)` takes the
target element's own type), `evaluate`, `truncate`, `translate`, `uuid`, `escape(v, 'plain',
'json')` (from one kind of escaping to another: `plain`, `java`, `xml`, `json`), `reference(r)`
(`Type/id`) and `pointer(r)` (`urn:uuid:<id>`) of a resource — one the map is building gets a
random id when it has none — and the constructors `c` (Coding), `cc` (CodeableConcept), `qty`
(Quantity), `id` (Identifier; a third argument is its type code), `cp` (ContactPoint; `cp(value)`
takes the system from the value: an e-mail address, a web address, a phone number), `append`. A
choice element reads whichever variant is present (`ans.value`) and writes the variant of the
value's type (`tgt.effective = d` writes `effectiveDateTime` for a dateTime, `tgt.value = (a + 1)`
`valueInteger`). What `create('Patient')` makes in an element that holds any resource
(`Bundle.entry.resource`) is a Patient: its `name` repeats. A string
at the end of a rule names it (in double quotes). The file begins with the map's metadata, one
`/// element = value` line each: `url` and `name` are required, any other element of the
StructureMap may follow (`/// title = 'Intake'`, `/// status = 'active'`; a status not stated is
`draft`). Over the QuestionnaireResponse below, the map gives
`{"resourceType": "Patient", "gender": "female", "birthDate": "1980-02-03"}`:
```json
{"resourceType": "QuestionnaireResponse", "status": "completed",
 "item": [{"linkId": "gender", "answer": [{"valueCoding": {"code": "female"}}]},
          {"linkId": "birth",  "answer": [{"valueDate": "1980-02-03"}]}]}
```
`(item.answer.value.code)` copies the code whatever its code system. To take only FHIR's own gender
codes, filter on the system:
`src.item as item where (linkId = 'gender') then { item.answer as a where (value.system =
'http://hl7.org/fhir/administrative-gender') -> tgt.gender = (a.value.code); };` — a coding from another
system then writes nothing, and validation says so at that rule (`the rule here wrote nothing`).
A form that answers gender as text (`{"valueString": "female"}`) takes the value itself:
`src.item as item where (linkId = 'gender') -> tgt.gender = (item.answer.value);` — the coded rule over a
text answer writes nothing, and the error says `(a.value.code)` was empty for `{"valueString":"female"}`.

## Worked example
A blood-pressure reading from a form, as an Observation with a coded component:
```fml
/// url = 'http://example.org/StructureMap/bp-intake'
/// name = 'BpIntake'

uses "http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse" alias QuestionnaireResponse as source
uses "http://hl7.org/fhir/StructureDefinition/Observation" alias Observation as target

group BpIntake(source src : QuestionnaireResponse, target tgt : Observation) {
  src -> tgt.status = 'final' "status";
  src -> tgt.code = cc('http://loinc.org', '85354-9', 'Blood pressure panel') "code";
  src.subject as s -> tgt.subject = s "subject";
  src.item as item where (linkId = 'systolic') -> tgt.component as c,
      c.code = cc('http://loinc.org', '8480-6', 'Systolic blood pressure') then reading(item, c) "systolic";
}

group reading(source item, target c) {
  item.answer as ans then {
    ans.value as v -> c.value = qty(v, 'mm[Hg]', 'http://unitsofmeasure.org', 'mm[Hg]') "value";
  } "answer";
}
```
It checks clean. Over a response with `subject` `Patient/p1` and a `systolic` item answered
`valueInteger: 120`, the Observation is `final`, coded `85354-9`, for `Patient/p1`, with one component
coded `8480-6` whose `valueQuantity` is 120 mm[Hg].

## Recipe: one text into several elements
A form's free-text name into `family` and `given`: FHIRPath in parentheses computes each part
(`split`, `first`, `last`, `replaceMatches`, `substring`):
```fml
/// url = 'http://example.org/StructureMap/name-split'
/// name = 'NameSplit'

uses "http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse" as source
uses "http://hl7.org/fhir/StructureDefinition/Patient" as target

group main(source src : QuestionnaireResponse, target tgt : Patient) {
  src.item as item where (linkId = 'name') then {
    item.answer as a -> tgt.name as n then {
      a.value as full -> n.family = (full.split(' ').last()),
                         n.given = (full.split(' ').first()) "parts";
    } "name";
  };
}
```
An answer `valueString: "Ann Marie Ng"` gives `"name": [{"family": "Ng", "given": ["Ann"]}]`. An
assignment writes one value: a FHIRPath giving several (`split(' ').take(2)`) writes its first, so a
middle name is a rule of its own (`n.given = (full.split(' ')[1])`).

The rest of the language, as the specification writes it (each of these runs here):
```fml
/// url = 'http://example.org/StructureMap/forms'
/// name = 'Forms'
/// title = 'The other forms of a rule'

uses "http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse" as source
uses "http://hl7.org/fhir/StructureDefinition/Observation" as target

let loinc = 'http://loinc.org';

group main(source src : QuestionnaireResponse, target tgt : Observation) {
  src.status : code 1..1 as s -> tgt.status = 'final' "status";
  src.language default ('en') as l -> tgt.language = l "language";
  src.item first as item where (linkId = 'weight') check (item.answer.exists()) log (item.linkId) ->
    tgt.code = cc(loinc, '29463-7'), tgt.value = qty(item.answer.value, 'kg') "weight";
  src -> tgt: id, implicitRules;
}
```
A source may state its type (`: code`), how many values it must have (`1..1`: fewer or more is an
error at the rule) and a `default (…)` for when it has none; `first`, `not_first`, `last`,
`not_last` and `only_one` pick from a repeating source; `where (…)`, `check (…)` and `log (…)` take
FHIRPath **in parentheses**. `let name = expression;` is a constant every group can read.
`src -> tgt: id, implicitRules;` is the short form of `src.id -> tgt.id; src.implicitRules ->
tgt.implicitRules;`.
An element whose name is a keyword of the language or no plain name is written in backticks
(`` src.`group` ``).

**What is read beyond the specification.** Maps written for the R4 language and the reference
implementation leave the parentheses off (`where linkId = 'x'`), embed a `conceptmap "…" { … }`
block, or name the sharing rule (`share <id>`). They are read and run, and the check says so, a
warning at the form: `` `where linkId = 'x'`: the specification writes the expression in
parentheses — `where (linkId = 'x')` ``. `raco fml --decompile` and the workspace's `write … ref=`
write a StructureMap as text in the specified language only (a concept map the resource contains,
or a `listRuleId`, has no specified syntax and is written in the reference form under a comment).
`qty(value, unit, system)` is read too: the specification's forms are `qty(text)` and
`qty(value, unit, [system, code])` — a system comes with its code — and the reference
implementation refuses three arguments, so the check warns at the rule.

**Conditions that ask about codes.** A `where` may call FHIR's `memberOf('<value set url>')` on a
code, a Coding or a CodeableConcept: it is answered from the value sets in context (the data
source, registered modules, the packages), and holds for none when the value set is not there.

## Checking a map
The check holds a map against its two structures and reports, on the rule's line:
- an element the type does not have (`` `subjct` is not an element of QuestionnaireResponse (did you mean `subject`?)``);
- a value whose type cannot go into the element;
- a group call with the wrong number of arguments, or to a group that does not exist;
- a required target element no rule assigns (a warning: `Observation.code is required (min 1) but
  no rule of main assigns it`);
- a form the specified language does not have (a warning, above).

Given example sources, each is transformed and the result validated against the target (and a
profile), and each problem is traced to the rule that wrote the element. A rule that fails at run
time (a `check` that does not hold, `only_one` over several elements, a `cast` that does not
convert) is reported at its line too.

## Running it
**Command line.** `raco fml` (the standalone build's `fml` takes the same arguments):
```
raco fml map.map                                   # the StructureMap, as JSON
raco fml map.map --transform source.json           # run it over one resource; the target JSON
raco fml map.map --transform source.json --fhir-version 6.0.0   # read and written as FHIR 4.0.1, 5.0.0 (unless said) or 6.0.0
raco fml map.map --transform source.json --structures sds/   # over logical models: their StructureDefinitions
raco fml check map.map --structures sds/ --examples ex/ --profile profile.json   # check; transform and validate
raco fml --decompile StructureMap.json             # a StructureMap resource as the mapping language
```
`--profile` is a StructureDefinition file, an FSH project (a directory or a `.fsh` file: its
profiles, and its other definitions in context), or a canonical the packages define; a profile
applies to the results of its type.
A StructureMap `.json` is read wherever a `.map` is. Errors and findings are at their line, exit 1
on an error; `--format json` gives them as JSON.

**As a module.** A file that starts with `#lang fml` is a Racket module providing `transform`
(FHIR JSON in, FHIR JSON out; `#:structures` for logical models), `structuremap` and the AST.
Requiring it registers its StructureMap, so the map is found by its canonical. A built module
(`raco make`) keeps the parsed map, its rules' places and the StructureMap: loading it parses
nothing, and a rule that fails when the map runs is still named at its line. The file is the map
as written anywhere else, after one line: `#lang fml` then `/// url = '…'`, `/// name = '…'`, `uses …`,
the groups; another module says `(require "intake.fml")` and calls `(transform qr)`.
Without the `#lang fml` line, requiring the file fails with `default-load-handler: expected a
`module' declaration, but found something else`: add the line. `raco fml` reads the file with or
without it.
`(transform qr #:validate "fsh/")` holds the result to its base type and those profiles (`#t`: the
base type and what it claims; a canonical, an FSH project, an SD, or a list of them) and raises
`exn:fail:operation` (fhir/operation, as `ensure-valid` does; its OperationOutcome has one issue per
problem) with each problem at the rule that wrote the element — `ensure-valid` after the map can only name
the element:
```
the map's Patient is invalid against IntakePatient (http://example.org/StructureDefinition/intake-patient) (FHIR R5 (5.0.0)):
  intake.rkt:7:47: fml validate error: Patient.gender: code `…` not in required value set …
  intake.rkt: fml validate error: Patient.birthDate: minimum required = 1, but found 0 (no rule of main writes `birthDate`)
```
When a rule for the element exists but its source matched nothing (the response had no birthDate
item), the problem is at that rule and says `(the rule here wrote nothing: its source matched
nothing in the input)`.

**By canonical, or as an operation.** `(structure-map "http://…/StructureMap/x")` (`fml/registry`)
is the map as a typed procedure, found among the maps registered in the process, the data source,
then the packages; `StructureMap/$transform` is the same as a FHIR operation, with the map as text
(`srcMap`), a canonical (`source`) or a resource (`sourceMap`).

**In a workspace** (fhir-mcp). A `.map` or `.fml` file is a StructureMap, checked against its
structures as it is written. `run` transforms every resource of the map's source type in the data
(or `over` a type or one resource) and validates each result. `explain` transforms one source
resource and traces each problem in the result to the rule that wrote it. Staging a run's results is
how a transform's output is written to the data. The `uses` structures resolve from the towers, the
workspace's FSH (a `Logical:` model, a profile), the data, then the packages.

## Logical models
A `uses` url FHIR does not define (a form of your own) is read as a StructureDefinition from the
data, the workspace or the packages, and registered as a type, so `src.patientId` navigates it.
Give the definitions with `--structures` on the command line or `#:structures` from Racket. A source
instance of a logical model names its type in `resourceType` (`{"resourceType": "TLeft", "a": …}`).

## Common problems
- `` `tgt.gender` is a code, but the rule assigns an object {code, system}: assign its `code`,
  `(a.value.code)` `` — a Coding (an answer's `valueCoding`) assigned to a primitive element; the rule
  says which part of the object fits.
- `` `x` is not an element of T``: the element name is misspelt, or belongs to another version of
  FHIR (the command line reads R5 unless `--fhir-version` says 4.0.1 or 6.0.0; a workspace reads its
  own version: R4's `Composition.code`, `contributor` are gone in R5).
- `fml warning: the source's item[0].answer[0].valueDate ("01/05/1950") not read`: the source holds a
  value that is not valid FHIR (a date written `01/05/1950`), or an element the type lacks in the
  FHIR version read; the
  map never saw it, so whatever it would have written is missing. Fix the source, or convert it in
  the map from a string. `transform #:strict? #t` makes it an error; a workspace run lists it as
  `unread`.
- A target element is missing from the result: its rule's source matched nothing. Transform one
  source and look at which rules wrote what (`explain` in a workspace), or loosen the `where`.
- A required element is reported unassigned: add a rule that writes it, or a dependent group that
  receives the whole target.
- A result fails validation: the problem names the rule that wrote the element (when one did); a
  required element no rule writes is reported without a line.
- `the transform … is not one this engine runs`: the check lists the ones it does. Of the
  specification's transforms only `dateOp` is not run (the specification leaves its parameters "to
  be documented"); date arithmetic is FHIRPath's: `(d + 5 days)`.
- `` `= a.first() & 'x'`: the specification writes an expression in parentheses `` (a warning): a
  value is a literal, a variable, an invocation, or FHIRPath in parentheses. Other warnings of the
  kind: `where x` without parentheses, a rule's name in single quotes, an expression given to a
  group (`then g(a.b, t)`: a StructureMap carries a variable or a literal there — bind it first).
- `uses "…|4.0.1" names FHIR R4: here Patient is FHIR R5's` (a warning): one FHIR version is loaded
  at a time, and the map is checked and run against that version's type of the same name.
- `reference(src): the Patient has no id to refer to`: a source resource is referred to by its own
  id; give it one, or refer to a resource the map creates.
- `imports "…": no StructureMap with that url was found` (a warning): the check cannot see that
  map's groups, so a call to a group this map lacks is not checked; it fails at run time, at its rule.
- `as` after a value or a condition written without parentheses names the variable
  (`= create('X') as x`, `where a.b as v`); inside parentheses, and in `let`, `default (…)`,
  `where (…)`, `check (…)`, `log (…)`, it is FHIRPath's type cast: `where ((v as Quantity).value > 5)`.
- `unexpected identifier `mg``: a number's unit without quotes is a calendar word only (`5 days`);
  write any other unit as a string, `5 'mg'`. After a value, a bare word is the rule's name:
  `-> tgt.a = 5 kg;` is the number 5 in a rule named `kg`.
- `` `/// title = 'x'` stands after the map's head and is read as a comment `` (a warning):
  metadata lines go before the map's `uses`, `imports` and groups; elsewhere `///` is a comment.
- `the source is of type Observation, but group BpIntake takes src : QuestionnaireResponse`: the
  map's entry group declares its source's type, and the resource given is another (a type derived
  from the declared one is accepted: a group taking `Resource` takes any resource).
