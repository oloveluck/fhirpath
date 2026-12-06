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
`FHIRPATH_EVALUATOR=tree` (the tree walker), `FHIRPATH_EXPERIMENT_OFF=PROCEDURE` (the bench calls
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

## Not built, with the reason

- **Paths specialised by the static pass's types** (the field of each step resolved when the
  procedure is made, for the root type the static pass already knows). The step cache gets most
  of it at run time, and an expression is run over inputs the static pass does not see (a
  `forEach` focus, a constraint's element), so the specialised form would need a guard and the
  cache behind it anyway.
- **Search parameters that share a path's first steps evaluated together** (`Observation.code`,
  `Observation.code.coding`, … walk the same nodes). After 3 and 4 an expression of two steps
  costs under half a microsecond; the rows made from its values cost more.
- **Fusing `where(…).exists()` and the like** (stop at the first item that holds): it would skip
  an error a later item raises, which the walker reports. The two evaluators must agree.
