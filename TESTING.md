# Testing fml

Every corpus is vendored with its source and license (`tests/vendor/*/SOURCE.txt`) and held to a
floor that only rises. `raco fml --tck` runs them with their reports.

## Results

| Corpus | What it checks | Result |
|---|---|---|
| fhir-test-cases `r5/structure-mapping` | the executable JSON tests run and match; every map parses | 6/6 run, 15/15 parse |
| matchbox's mapping-language tests (ahdis/matchbox) | every map parses; the top-level maps run over their sources | 43/43 parse, 17/17 run |
| the FHIR mapping-language tutorial (13 steps over logical models) | each step's results against the expected ones | 37/37 |
| … run from the StructureMaps this package emits, by canonical | the same results, from the resources rather than the FML | 37/37 |
| … run from the reference's StructureMap resources | the same results, from matchbox's own `map/*.json` | 29/37 |
| every corpus map through its StructureMap and back | FML → StructureMap → FML gives the same map | 58/58 |
| our StructureMap against the reference's, rule by rule | names, documentation and R4-isms normalised | 21/31 |
| every corpus map, and every StructureMap resource matchbox ships, written as the specified language (`fml/print`) | the text parses, means the same StructureMap, is written the same again | 58/58 maps, 25/25 resources |
| HL7's own StructureMap examples (the R4 and R5 core packages and CRMI, when fhir-spec is installed; `tests/print-test.rkt`) | the same laws | 8/8 |
| `check` over every corpus map | no error finding on maps that fit their structures | 55/58 |
| the FHIR R3/R4 inter-version maps (FHIR/interversion, CI only, not vendored) | every map parses | 332/332 |
| The validator's StructureMap engine (fhir-examples `value-experiment/reference/`; `tests/reference-test.rkt` holds what it found) | the tutorial's maps over its sources, and both changed in one small way: 887 pairs run by both engines; a third of the maps read, the rest only counted | the same result on 544 of the 606 held-out pairs (89.8%; 88.0% before the three fixes it led to), 271 of the 281 read (96.4%) |
| The same engine over matchbox's own maps and HL7's mapping tests (fhir-examples, H part 2, third and fourth passes) | matchbox's 17 top-level maps over FHIR resources, both engines as R4 (667 pairs, all read by the fourth pass); HL7's six structure-mapping tests under the same changes (199 pairs, none read) | matchbox: the same result on 561 of 667 (523 before the fixes), every difference left classed, none this engine's; HL7's tests: 183 of 199, 14 of the 16 differences the reference's `conformsTo()` |
| The parser against the published grammar (`tests/descent-test.rkt`) | the parser that runs is written by hand (`parser/descent.rkt`); the brag grammar (`parser/grammar.rkt`, the port of mapping.g4) is what is published. For each text both are asked: the same tree with every rule at the same place, or a refusal at the same token | every text agrees: the 58 corpus maps (1,135 placed rules), the guide's, the 58 as the printer writes them, the 332 inter-version maps (when `FML_INTERVERSION` names them), 900 generated maps (655 read, 245 refused), 580 corpus maps with one token changed, 41,305 short sequences of tokens (every sequence of up to two of the 82 kinds after twelve beginnings), 3,103 maps ending after a number or `share`, 1,778 ending after a type test |
| The tokenizer against the published token rules (`tests/lexer-test.rkt`) | the tokenizer that runs is written by hand (`parser/lexer.rkt`); the token rules (`parser/lexer-rules.rkt`, a lexer generated from them) are what is published. For each text both give the same tokens (type, value, line, column, position, span) or the same lex error at the same place | 1,641,803 texts, 0 differ: the corpus maps as their files are and with `\n`, `\r\n` and `\r` line ends and with tabs, the guide's, the printed, the inter-version maps and the same with `\r\n` (1,016 texts, 284,484 tokens), 3,058 generated, derived and changed maps, 20,000 soups of characters, every string of up to four of 32 kinds of character (1,082,401) and of up to five of 11 (177,156), and every short sequence of the pieces of a date, a `///` line and an external constant (358,172) |
| HL7's own grammar, given to ANTLR (`tests/antlr-test.rkt`, where `FML_ANTLR` names antlr-4.13.2-complete.jar) | mapping.g4 as vendored, repaired where ANTLR cannot read it and with FHIRPath N1's parser rules where its stub is (`tests/antlr-grammar.rkt` makes the file at test time; neither vendored file is edited), and ANTLR's own lexer and parser held to the ones in use. The language read here is a superset of the g4's (the specification's text is read too) | 44,781 texts: every text ANTLR reads is read here (3,349), nested the same way but 16 (`share` and a name: by decision); the 1,760 read here and refused by ANTLR each fall in one of the 18 named forms read beyond the g4; of the texts both refuse, 16,727 at the same token, 22,945 further on here (ANTLR stopping at a form beyond the g4), none earlier; the tokens of the 38,935 texts that hold only tokens HL7's lexer has are cut the same, and text that is no token is met at the same place in 2,191 |
| The specification's forms and transforms (`tests/spec-test.rkt`, `tests/alignment-test.rkt`) | each form the specification gives is read, runs and is carried by the StructureMap; each transform of its table but `dateOp` does what its definition says; what is read beyond it is said | passes |
| The guide (`tests/guide-test.rkt`) | every FML example in guide.md parses and checks clean; the cheat sheet and worked example give the results the text states; the quoted findings are the checker's | passes |
| The manual (`tests/docs-test.rkt`) | scribblings/fml.scrbl renders with no broken reference to its own sections or bindings | passes |

## The misses, named

- **Two tutorial result files are not the reference's expectations**, and the harness says why with
  the evidence from matchbox's test class (`tests/matchbox-harness.rkt`, `reference-overrides`):
  `step4b.map` is never run there, and `step6b` over `source6b` is expected to throw.
- **From the reference's StructureMaps, 29/37**: several of those resources predate their `.map`
  (stale conditions, a missing rule). It was 30 until a condition was read as FHIRPath reads a
  collection where a Boolean is expected (one item that is no Boolean holds): `step4b.json`'s
  condition is a quoted string, `'a21.isInteger()'`, so its rule now copies, as it would in the
  reference; the count had included it while every condition that was not exactly `true` was false
  (which kept matchbox's `where $this.resource.ofType(FHIR.Patient)` maps from writing anything).
  The reference never runs `step4b`.
- **Rule by rule, 21/31**: the rest are the same stale conditions and the reference's synthetic
  variables.
- **`check`, 55/58**: the three findings are real. `contributor` and `Composition.code` are R4
  elements that R5 dropped, and `identifer` is a typo in `syntax.map`.

- **ANTLR and this parser, where they differ.** This package reads the specification's text as
  well as its g4, so ANTLR refuses texts read here. Each such text is told by where ANTLR stops:
  a map with no `map` line (602 texts), a "double-quoted" url, name or string (762), a keyword as a
  name (171), a condition without parentheses (129), an embedded `conceptmap` (32), a map with no
  group (32), a name with an underscore where the g4 writes `id` (8), a transform or argument that
  is an expression (10), a group of one parameter (5), declarations in another order (3), and one
  text each of a markdown metadata value, a rule name in single quotes, `share` and a name,
  `where` before the alias, the short form and `<<type +>>`. Both read `share x` and a name, and
  nest it otherwise, on purpose (16): here `x` is the rule shared with.

## Running them

```sh
raco test .                      # unit tests (FML_INTERVERSION=<dir> adds the inter-version maps)
FML_ANTLR=antlr-4.13.2-complete.jar raco test tests/antlr-test.rkt   # HL7's grammar given to ANTLR
raco fml --tck                   # all the corpora, with the floors
raco fml --parse-corpus dir/     # parse every .map under a directory (the inter-version maps in CI)
```
