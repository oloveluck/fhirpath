# fhirpath — FHIRPath

[![CI](https://img.shields.io/github/actions/workflow/status/oloveluck/fhirpath/docs.yml?branch=main&label=CI)](https://github.com/oloveluck/fhirpath/actions/workflows/docs.yml)
[![raco pkg install fhirpath](https://img.shields.io/badge/raco_pkg_install-fhirpath-aa00ff)](https://pkgs.racket-lang.org/package/fhirpath)
[![Documentation](https://img.shields.io/badge/read-documentation-blue)](https://oloveluck.github.io/fhirpath/)
[![MIT License](https://img.shields.io/badge/license-MIT-green)](https://github.com/oloveluck/fhirpath/blob/main/LICENSE)

> One of the [FHIR languages](https://github.com/oloveluck/fhir), a set of small languages for health
> data, built for people and AI agents: ask a question of one record; the other languages build on it.

[FHIRPath](https://hl7.org/fhirpath/) is FHIR's small language for asking a question of one
resource: "the patient's official given names", "is this patient an adult". FHIR itself uses it
wherever a rule has to point inside a resource: the invariants of a profile, search parameters,
mapping rules, the columns of a view. This package evaluates it. You give an expression and a
resource as JSON and get the answer, which is always a list of values; a mistake in the expression
is reported at its place.

```
$ fhirpath "Patient.name.where(use = 'official').given" patient.json
Peter
James
$ fhirpath "Patient.birthDate < today() - 18 years" patient.json
true
```

It reads FHIR R4, R5 and R6 (ballot) resources and understands units of measure (UCUM, through [ucum](https://github.com/oloveluck/ucum)), so
`1 'kg' = 1000 'g'` is true.

## Install

```bash
curl -fsSL https://raw.githubusercontent.com/oloveluck/fhir/main/install.sh | sh
```

This installs `fhirpath` and the [rest of the FHIR tools](https://github.com/oloveluck/fhir) as native
binaries, for Linux (x86-64) and macOS. For Racket,
`raco pkg install --auto fhirpath` installs it as a package, and the command is `raco fhirpath`.

## Documentation

**[oloveluck.github.io/fhirpath](https://oloveluck.github.io/fhirpath/)**: a first example explained
step by step, how to write an expression, where FHIR uses the language, using it from a program, and
the reference.

- For agents: [guide.md](guide.md), a cheat sheet and worked examples, each one tested; and the
  [fhirpath skill](.claude/skills/fhirpath/SKILL.md).
- How well it works (HL7's FHIRPath suites: all 1044 tests for R5, 932 of 934 for R4; all 573 of
  UCUM's): [TESTING.md](TESTING.md).
- How it is built: [CLAUDE.md](CLAUDE.md).

License: MIT.
