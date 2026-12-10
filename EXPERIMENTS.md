# Evaluator experiments

Ideas from programming-language implementation applied to this FHIRPath engine, one at a time,
each stated as a hypothesis, measured, and kept here whether it won or lost. FHIRPath is what the
family reads a resource with — a store's search indexing, the validator's invariants, SQL on FHIR's
columns, the mapping language's conditions and values — so what is measured is the engine's own
cost AND what each of those consumers gains.

## The benchmark

**`tests/bench.rkt`** — three workloads over published material (`tests/material.rkt`), read as
FHIR R4, each the way a consumer runs it:

- **search**: every R4 core and US Core SearchParameter over each US Core example of one of its
  base types, a `|` branch at a time, no static pass (10,413 evaluations): what a store does to
  index a resource;
- **constraints**: every constraint of the example's own StructureDefinition at each element it
  is stated on, with `%resource`, `%rootResource`, `%context` and the lenient static pass (1,878):
  what the validator does;
- **suite**: HL7's R4 FHIRPath suite, each expression over its input, strict (931).

A round runs a workload twenty times (one pass is a few milliseconds, too short to time on a
machine with neighbours) and every round's outcomes are summed into a checksum that must equal the
first round's, so a change that is fast and wrong fails the run. Arms are switched in ONE build:
`FHIRPATH_EVALUATOR=tree` (the tree walker; `=ir-tree` and `=ir-closure` the Core IR's back ends,
ir.rkt), `FHIRPATH_EXPERIMENT_OFF=PROCEDURE` (the bench calls
the old entry points, `fp-eval` over a `make-env` and `eval-fhirpath`), `…=STEP_CACHE`.
This machine's run-to-run spread is ±10–15%; the figures below are from two alternating rounds of
all four arms and a difference under ~10% is not one this machine can show.

**The law.** The tree walker (`walk`, `fp-eval/tree`) is the reference. `tests/evaluator-test.rkt`
(R4) and `tests/evaluator-r5-test.rkt` hold the compiled evaluator, a fresh procedure, the same
procedure a second time and `eval-fhirpath` to it, outcome by outcome (the same items, or the same
error message): HL7's R4 suite strict and lenient (931 each), the search workload (10,413), the
constraints (1,878), expressions over several inputs of mixed types (1,488), HL7's R5 suite strict
and lenient (1,043 each) — 0 differ. A planted slip (the step cache reading only the first member
of a choice) fails it in four of the five R4 groups (32, 32, 675 and 116 outcomes).

## Where the time was

Measured before any change (a scratch micro-benchmark): evaluating `Patient.gender` took about
0.8 µs through `eval-fhirpath`, of which the evaluation itself was about 180 ns. The rest was the
ENTRY: making the environment through a contracted keyword function (244 ns), `eval-fhirpath`'s
own keyword contract and the static pass's verdict looked up again (about 200 ns), and a consumer's
`with-handlers` around the call (about 180 ns). Most published expressions are that short. So the
first hypothesis — that dispatch over the AST dominates — was only partly right: what an expression
paid most for was being asked.

## Results

µs an evaluation, search / constraints / suite:

| arm | search | constraints | suite |
|---|---|---|---|
| tree walker, old entry points | 0.95 | 2.2 | 2.8 |
| compiled, old entry points | 0.83 | 1.87 | 2.8 |
| compiled, `fhirpath-procedure`, no step cache | 0.65 | 1.4 | 2.2 |
| all on | 0.49 | 1.1–1.4 | 2.2–2.7 |

| # | technique | hypothesis | result | kept |
|---|---|---|---|---|
| 1 | **a closure compiler** (`compile-fp`, `compile-node`): the walker's structural recursion with each clause answering a closure, kept per AST node (an ephemeron table, emptied when the type registry changes); literals computed ahead unless computing one raises | the walker matches on the node's struct at every node of every evaluation | search −13%, constraints −15%, suite level (its expressions are run once each: compiling is paid and not earned back) | yes (`FHIRPATH_EVALUATOR=tree` is the reference) |
| 2 | a function's implementation and arity found once per call site (`function-applier`), its arguments' closures found by identity (`call-ev`) | each call looked its name up in the registry and checked its arity | not measured apart from 1 | yes |
| 3 | **a staged entry** (`fhirpath-procedure : ast [check] -> (roots [externals] -> items)`): the argument checks, the static pass's verdict per root type and the compiled form paid when the procedure is made, the environment built with no contract | see "Where the time was" | search −22%, constraints −25%, suite −21% on top of 1 | yes (the bench's `PROCEDURE`) |
| 4 | **an inline cache at each path step** (`navigator` in navigate.rkt): the step asks the node for the field by name; for a node type that lacks the name it keeps a Plan — the resource itself (a type name as a path's head), an error (another resource type), or the choice members to read — one pair replaced whole | a step that finds no field of that name decided again, for every item, whether the name is the type, a choice element or nothing | search −25% on top of 3 (its expressions begin with the type's name and walk choice elements); constraints and suite within noise | yes (`STEP_CACHE`) |

## What the consumers gained

Each measured before and after on one machine, three alternating rounds; "before" is the consumer
as committed with the tree walker, "after" the consumer holding procedures. (Scratch programs,
not committed: the consumer's own material and API, timed in a loop.)

| consumer | what was measured | before | after | |
|---|---|---|---|---|
| fhir-server, index extraction | every search parameter of the R4 core and US Core over US Core's 230 examples | 128–134 µs a resource | 82–92 µs | −34% (with an ASCII fast path for folding strings, which the profile showed beside it) |
| sql-on-fhir, a view | six columns, a `forEachOrNull` and a `where` over 1,946 Observations, reading included | 29–35 µs a resource | 23.5–24.7 µs | −26% |
| fml, a map | a response of twelve items through four where-filtered rules | 465–505 µs a run | 350–385 µs | −25% |
| fhir-validation | US Core's 222 profiled examples against the profiles they claim, invariants on | 1.0–1.1 ms a resource | 1.0–1.1 ms | none |

Two things the consumers showed that the engine's own benchmark could not:

- **The mapping language got slower first.** It rewrote each expression (a rule variable named
  bare becomes an `%external`) into a NEW AST at every evaluation. The static pass's verdicts and
  the compiled forms are remembered by the AST's identity, so every evaluation met an expression
  never seen: checked again, compiled again, run once. With the compiled evaluator alone a map
  run went 475 → 525 µs. fml now keeps, per expression and per which of its heads are variables,
  the rewritten expression made ready (`readied` in fml's transform.rkt). An identity-keyed cache
  is only as good as its callers' habit of handing the same object back.
- **Validation did not move**, and its profile says why: FHIRPath is not among its costs. A sixth
  of a validation is the walk placing its issues (`placed`) and a tenth a scan for contained
  resources (`resources-with-contained`); those are the validator's to fix, not this engine's.

FHIRPath itself was about 15% of index extraction when this began; what is left there is reading
the JSON into typed nodes (a quarter) and building the index rows.

## Second pass (2026-12-06)

Measured first again, on the engine's bench and on the three consumers. Three things showed:
two thirds of the search workload's evaluations select nothing (6,565 of 10,413) and each costs
what one that selects something costs; `children()`/`descendants()` were two fifths of the
constraint workload; and a map run was no longer FHIRPath's (below, "What the profiles said was
not FHIRPath"). The bench now times by this process's CPU time outside garbage collection: on
this machine wall time moved by a third between two runs of one build.

| # | technique | hypothesis | result | kept |
|---|---|---|---|---|
| 5 | **strictness analysis** (`needs.rkt`: `fhirpath-needs`, `need-met?`). A path step and the functions that keep nothing as nothing (`where`, `first`, `ofType`, `extension`, `resolve` …) are strict: an expression built of them alone is empty when the element it starts from is. So what an expression NEEDS of a resource is a set of JSON keys (`birthDate`, `_birthDate`; a choice element's members, narrowed by a type test straight after it: `value.ofType(Quantity)` needs `valueQuantity`), and a resource with none of them is not asked | most search parameters of a type select nothing in a given resource, and proving it costs an evaluation | 9,575 of the 10,413 search branches have a Need; 5,915 of the 6,565 empty evaluations are decided by a few key probes (4,932 before the narrowing by type). Search workload 0.52 → 0.30 µs an evaluation (three alternations, the off arm 0.52–0.90). The law — an expression answers no item in a resource without its Need's keys — is held by the tree walker over those jobs and over each example read again with the keys taken out (3,660): 0 answer something | yes (`NEEDS`) |
| 6 | `children()` in one walk: the type's element names in the definition's order, each asked of the node's fields, stopping when every field has been taken (`node-children`; the old two passes over the names, a filter then a map, are kept as the definition and the module's test holds the two equal over every node of the suite's inputs) | the names of a type were filtered against the node's fields and the survivors looked up again: a resource type has forty names and a node a handful of fields | constraints 1.14 / 1.26 / 1.19 → 0.97 / 1.02 / 1.01 µs (three alternating rounds): −16% | yes |
| 7 | the hot predicate without a contract (`need-met?` is provided plainly) | a contract's wrapper on a question asked for every parameter of every resource | the wrapper cost 0.2 µs a call — a third of what the question saves: the off arm, which only calls it, went 0.52 → 0.73 µs with the contract on | yes |

### What the second pass gave the consumers

| consumer | what was measured | before | after | |
|---|---|---|---|---|
| fhir-server, index extraction | as above; CPU time outside collection, the minimum of 15 rounds, three alternations of the two arms in one build | 89–93 µs a resource | 74–75 µs | −19% (a branch whose Need the resource's JSON does not meet is not run) |
| fml, a map | as above | 350–385 µs a run | 190–210 µs | −43%: not FHIRPath's (next) |
| sql-on-fhir, a view | as above | 24–25 µs a resource | 25–26 µs | none: nothing changed for it; its profile is two fifths the typed read of the JSON and a sixth the regular expression of `getReferenceKey` |
| fsh, a guide compiled | mCODE 4.0.0 and IPS 2.0.1 by `compile-project`, in process, the minimum of three runs, CPU time outside collection, three alternations with the foundation's field-list memo switched off and on in one build | mCODE 961–1,128 ms, IPS 511–572 ms | mCODE 866–914 ms, IPS 376–383 ms | −10 to −15% and −30%: not FHIRPath's either — fsh's `resolve.rkt` asks `full-field-specs` at every path step |
| cql, vcl | — | — | — | none, by construction: neither loads a module this pass changed (cql's benches were up to date after the foundation's change was rebuilt; cql reads data through its own model, and of fhirpath only the decimal, quantity, temporal and value modules) |

### What the profiles said was not FHIRPath

- **A map run** spent two fifths of its time rebuilding the list of a type's fields
  (`full-field-specs`, the foundation's) for every element it wrote; the list is remembered per
  type now, for as long as the type registry is what it was. A tenth more went into turning the
  rule's whole scope into a table of externals at every evaluation; an expression is now given
  only the variables it names (its path heads and `%externals`, read from the AST once).
- **Index extraction** is now a third the typed read of the JSON, a fifth making the rows, and
  the rest lists; FHIRPath's closures are about a tenth.

## Not built, with the reason

- **Paths specialised by the static pass's types** (the field of each step resolved when the
  procedure is made, for the root type the static pass already knows). The step cache gets most
  of it at run time, and an expression is run over inputs the static pass does not see (a
  `forEach` focus, a constraint's element), so the specialised form would need a guard and the
  cache behind it anyway.
- **Search parameters that share a path's first steps evaluated together** (`Observation.code`,
  `Observation.code.coding`, … walk the same nodes). After 3 and 4 an expression of two steps
  costs under half a microsecond; the rows made from its values cost more.
- **The Need used by views and constraints.** A view's column over an absent element is a null
  cell either way and costs half a microsecond to find out; a constraint is evaluated at an
  element that is there. The store is where two evaluations in three are of nothing.
- **A store's parameters indexed by the key they need** (walk the resource's keys and run only the
  parameters filed under them, where each parameter is now asked "is one of your keys here?").
  After 5 the question is a few probes a parameter — about a twentieth of extraction.
- **Fusing `where(…).exists()` and the like** (stop at the first item that holds): it would skip
  an error a later item raises, which the walker reports. The two evaluators must agree.
