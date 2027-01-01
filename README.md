# fml — FHIR Mapping Language

[![CI](https://img.shields.io/github/actions/workflow/status/oloveluck/fml/docs.yml?branch=main&label=CI)](https://github.com/oloveluck/fml/actions/workflows/docs.yml)
[![raco pkg install fml](https://img.shields.io/badge/raco_pkg_install-fml-aa00ff)](https://pkgs.racket-lang.org/package/fml)
[![Documentation](https://img.shields.io/badge/read-documentation-blue)](https://oloveluck.github.io/fml/)
[![MIT License](https://img.shields.io/badge/license-MIT-green)](https://github.com/oloveluck/fml/blob/main/LICENSE)

> One of the [FHIR languages](https://github.com/oloveluck/fhir), a set of small languages for health
> data, built for people and AI agents: say how one shape of health data becomes another.

Health data often arrives in one shape and is needed in another: a filled-in questionnaire that
should become a Patient, a form of your own design that should become an Observation. The
[FHIR Mapping Language](https://hl7.org/fhir/R5/mapping-language.html) is the standard way to write
that conversion down as a *map*: a list of rules, each saying "take this from the source, write
that to the target". This package checks a map against the two shapes, runs it over your data, and
reports a mistake at its line.

```
$ cat qr.json
{"resourceType": "QuestionnaireResponse", "status": "completed",
 "item": [{"linkId": "gender", "answer": [{"valueCoding": {"code": "female"}}]}]}

$ cat qr2pat.map
/// url = 'http://example.org/StructureMap/qr2patient'
/// name = 'QR2Patient'

uses "http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse" as source
uses "http://hl7.org/fhir/StructureDefinition/Patient" as target

group main(source src : QuestionnaireResponse, target tgt : Patient) {
  src.item as item where (linkId = 'gender') -> tgt.gender = (item.answer.value.code) "gender";
}

$ fml qr2pat.map --transform qr.json
{"resourceType":"Patient","gender":"female"}
```

## Install

```bash
curl -fsSL https://raw.githubusercontent.com/oloveluck/fhir/main/install.sh | sh
```

This installs `fml` and the [rest of the FHIR tools](https://github.com/oloveluck/fhir) as native
binaries, for Linux (x86-64) and macOS. For Racket,
`raco pkg install --auto fml` installs it as a package, and the command is `raco fml`.

## Documentation

**[oloveluck.github.io/fml](https://oloveluck.github.io/fml/)**: a first example explained line by
line, writing and checking a map, shapes of your own, maps in a program, and the reference.

- For agents: [guide.md](guide.md), a cheat sheet and recipes, each one tested; and the
  [fml skill](.claude/skills/fml/SKILL.md).
- How well it works, against HL7's test cases and tutorial: [TESTING.md](TESTING.md).
- How it is built: [CLAUDE.md](CLAUDE.md).

License: MIT.
