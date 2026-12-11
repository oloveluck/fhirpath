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
  an error a later item raises, which the walker reports. The two evaluators must agree. (Built
  since over the IR, where an effect inference says when the test cannot raise: "Optimization
  passes over the IR", below.)

## Optimization passes over the IR (2026-12-10; docs/core-ir.md phase 2)

The IR's back ends (ir.rkt: `ir-tree`, `ir-closure`) run what the lowering made; this round asks
what passes OVER the IR buy, each kept only if it is correct and pays (or another pass needs it).
CLAUDE.md, "Optimization passes over the IR", says what each does and how it is held correct.

**The benchmark, widened.** Two workloads were added to `tests/bench.rkt`, because the survey's
lesson is that tiny inputs measure fixed costs and hide per-item ones (no MIMIC data is here, so
the long loops are built from US Core):
- **union-search**: the multi-base search expressions WHOLE (`Patient.name | Practitioner.name`)
  over each US Core example of a base type (2,281 evaluations): a consumer that indexes with the
  published expression as it stands;
- **loops**: one Bundle of every US Core example four times (920 entries), with the Bundle's own
  R4 constraints at their elements (1,849 evaluations) and ten idioms a program writes over a
  Bundle (`tests/bench.rkt` `loop-expressions-text`: where/exists/first/empty/count/all/select/ofType).
Arms now run in ONE process, alternated (`BENCH_ARMS=compiled:none,ir-closure:all,ir-closure:fold
…`, `BENCH_ALTERNATIONS`): 25 rounds of 20 passes an arm, five alternations, CPU time outside
collection, the least round reported. The quantum of the clock is about 2% of a round here.

**Measured before building** (how many of the bench's distinct programs each pass would change):
search 492 programs — every one starts with the resource type's name (the `types` pass), nothing
folds or fuses; constraints 183 — 31 `where(…).exists()` and 5 `where(…).empty()`, 31 loop bodies
with an invariant part (every one reading `%resource`), almost nothing closed; suite 910 — 699
with a closed operation; union-search 118 — every one with a branch rooted at another type.

**Results** (least µs an evaluation; compiled is eval.rkt's closure compiler, today's default):

| workload | compiled | ir-closure | + all passes | types | fold | scopes | fuse |
|---|---|---|---|---|---|---|---|
| search | 0.230 | 0.216 | 0.202 | 0.197 | 0.250 | 0.240 | 0.221 |
| constraints | 0.799 | 0.745 | 0.772 | 0.772 | 0.745 | 0.745 | 0.745 |
| suite | 1.611 | 1.557 | 1.074 | 1.557 | 1.074 | 1.557 | 1.557 |
| union-search | 4.033 | 2.652 | 0.964 | 1.381 | 2.762 | 2.477 | 2.696 |
| loops | 9.871 | 9.656 | 9.279 | 9.629 | 9.602 | 9.575 | 9.279 |

(each pass alone on ir-closure; a difference under ~7% is within this machine's spread.) Each
loop idiom over the 920-entry Bundle, alone (400 runs, least of 15):
`entry.resource.ofType(Observation).where(status = 'final').first()` 168 -> 88 µs (`find`);
`entry.exists(resource.ofType(Encounter).status = 'finished')` 170 -> 25 µs (`any`; the compiled
evaluator 355); `entry.where(fullUrl.exists()).exists()` 70 -> 58 µs (the first entry holds, but the
source is still listed whole); the others, which cannot stop early (`count`, `isDistinct`, `select`,
a `where` whose test holds of none), unchanged.
- **types** pays where it applies: every search branch loses its head step (−9%), and a multi-base
  expression's foreign branches become `{}` (−48% alone).
- **fold** pays on the suite (−31%: 650 of its programs hold closed arithmetic and comparisons) and
  nowhere else; it is also what turns `(nav {} …)` of a foreign branch into `{}`.
- **scopes** pays on union-search (−7% alone, a scope per union operand) and lets the others finish
  the job there: all four together −64%.
- **fuse** fuses 36 constraint programs (35 stop early: 262 evaluations), but their loops are short
  (an element's few codings): no measurable change; over long collections it is what changes most
  (2x and 7x above). Kept: it is the one pass whose gain grows with the data.
- **Hoisting loop invariants: not built.** Counted first over every benchmark program after the
  other passes: 0 pure invariant subexpressions in a loop body. The 33 programs with an invariant
  part (dom-3's `%resource.descendants()…` inside `contained.where(…)`, bdl-3/4's `%resource.type`
  inside `entry.all(…)`) all read an external, which may be unbound and raise: computed before a loop
  that runs zero times (dom-3's `contained` nearly always is empty) it would raise where the program
  does not. What it would take: a binding evaluated at its first use (a new IR form, and ir-closure
  binding names), measured on bdl-3/4 over a large Bundle.
- **The Need analysis as an IR pass: not built** (needs.rkt over the AST is what the store uses; the
  passes keep its law: check-needs now also asks the optimized program).

**Defects found on the way** (each now has a test that fails without its fix): the lowering said
`x as Quantity` holds FHIR Quantities where its items may be System quantities (found by guarding
every typed node, not only steps); the types pass, skipping a navigation that could not hold,
silenced the note sql-on-fhir quotes about an R4 element read as R6 (a navigation READS a lazy
node, which records what it left out: a pass skips only what reads nothing; fuse's early exit is
the one place a program reads less, said in CLAUDE.md).

Confirmed after the last changes (the reads rule, `specifier-type`), the same way (compiled / ir-closure /
ir-closure with every pass): search 0.221 / 0.230 / 0.211, constraints 0.799 / 0.799 / 0.772, suite
1.665 / 1.665 / 1.020, union-search 4.296 / 3.047 / 1.008, loops 9.710 / 9.602 / 9.225. So with
the passes the IR's closure back end is level with today's closure compiler on search and
constraints and faster on the rest (suite −39%, union-search −77%, loops −5%, long single loops 2x
to 14x). A proposal, not a change: the owner decides the default evaluator.

**Mutation** (`tests/mutation.rkt --phase2`): 28 mutants of the passes and of what they rely on (a
fold that folds a raising operation, or a clock or a trace; an external taken for a constant; `A and
false` without its guard; a type test decided the wrong way, of a subtype, of several items; a head
naming a datatype ancestor; fusion stopping early through a raising test; empty() without its not;
any index made find; each of FHIRPath's facts made unsound; the types of select and repeat; `&` said
not to raise; `any` as `all`; `find` the last). First run: 22 killed, 6 survived. Each survivor read:
four were killed by tests written for them (a trace or `today()` folded; `{}.ofType(Coding) is
Coding`; `name.Element`; the rules run on ir-closure as well as ir-tree, and a `find` over several
items that hold), two are shown equivalent (the clause keeping a test out of the fold restates the
closed rule's `list?`; the read-back check never rejects a value FHIRPath computes today — probed
over every value kind and its edges). 26 killed of 26 non-equivalent: 100%.

## The IR evaluator as the default; the passes without internal contracts (2026-12-10)

| # | Hypothesis | Benchmark | Result | Kept |
|---|---|---|---|---|
| 1 | with the passes, ir-closure can be the default: level where the closure compiler is fastest, faster elsewhere | every package's suite and whole commands, best of three | every suite passes once one defect of the fold is fixed (a selector taken for a constant); the R4 suite 516 → 494 ms, the R5 suite 673 → 727 ms (its expressions are each run once), `raco fsh check` on mCODE and US Core's and IPS's examples validated level, a process's start the same | yes (owner's decision) |
| 2 | a new expression's passes are mostly contract checking between the foundation's IR modules and fhirpath's passes (the effects table is a procedure asked at every node; `map-children` takes one) | the 1,584 distinct (expression, type) pairs of the suites, search parameters and constraints, lowered and optimized once each | the passes 59 → 16 ms (types 13 → 2, fold 21 → 7, scopes 13 → 2, fuse 13 → 2); a sampling profile had 60% of the time in racket/contract's frames | yes (`unchecked` submodules of fhir/ir/effects, passes and address) |

## A native back end: the ceiling, measured before building (2026-12-10; docs/core-ir.md phase 8)

The plan's phase 8 is a back end that compiles an IR program to machine code: ir-closure's
recursion writing Racket code instead of closures, `eval`ed once (Chez compiles it). What such a
generator can remove is what ir-closure pays for being closures — the call from one node's closure
to its operand's, the arguments passed, the free variables read — and nothing of what the
operations do (navigation, lazy reads, the runtime algebra, allocation in loops). Estimated first,
on tests/bench.rkt's workloads with every pass (the machine shared with two other agents; each
number below from one process):

- **How many closure calls an evaluation makes** (a counting copy of ir/closure.rkt over the
  bench's programs): search 0.8 a job (1.3 an evaluation the store runs), constraints 5.4, the
  suite 2.9, union-search 13.8, loops 31.6 (plus 4.4 loop-body calls).
- **What one call costs that one lambda would not**: eight nested closures of ir-closure's shape
  (`(lambda (coll e) (impl e (c coll e)))`) against the same eight calls written in one `eval`ed
  lambda: 1.1 ns a closure call (21.3 against 12.6 ns, least of five, ten million each).
- **So the expected gain**: search ~1.4 ns of 211 (0.7%), constraints ~6 of 772 (0.8%), the suite
  ~3 of 1,020 (0.3%), union-search ~15 of 1,000 (1.5%), loops ~35 of 9,200 (0.4%) — under this
  machine's spread (~7%).
- **An upper bound**: a sampling profile of ir-closure puts 5–10% of the samples in ir/closure.rkt's
  frames (union-search 22%), but a frame there also carries its operands' and its operations' leaf
  work (a leaf procedure pushes no frame of its own: Racket CS's sampler charges its caller), and
  the loops' allocation, which generated code still does. The time is elsewhere: navigation and
  node reads (search, constraints), equality and values (loops: 77% in value.rkt and equality.rkt),
  the operators (union-search: 15% in operators.rkt).
- **What compiling costs**: `eval` of a generated `(lambda (k …) (lambda (coll e) …))` takes
  0.4 ms for one node, 0.7 for three, 1.3 for ten, 2.8 for forty. At ~1 ns saved a closure call,
  an expression earns back its compilation after 0.4 to 3 million closure calls — for a search
  branch (~1.3 calls an evaluation) half a million evaluations.
- Also measured: generated code that names a struct accessor imported by the namespace it is
  `eval`ed in (a namespace anchor of the generator's module) gets it inlined (5.1 ns for three
  accessor calls and a list, as module code), where an accessor passed as a constant is a call
  (9.9 ns). A generator should name the runtime, and pass only what has no name (an operation's
  implementation, a navigator, a literal's value).

The estimate leaves no room for speed. It is built anyway, small, as an opt-in back end
(`FHIRPATH_EVALUATOR=ir-chez`), because phase 8 is also there to prove the boundary (a back end
that writes code, held by the same harness) and because an estimate is not a measurement: the
generated code is timed against ir-closure on the same bench below, in one process.

### What was built, and what it measured

`ir/chez.rkt` (`ir-chez`; `FHIRPATH_EVALUATOR=ir-chez`, opt-in): ir-closure's recursion as a
generator — a node's clause writes the code (operands in a `let*`, in order, then the operation;
a loop the same `for` form the other back ends run; a lazy operation's operands, a sort's keys and
a selector's elements written once beside the entry as procedures), constants named and passed in,
the runtime named (eval'd in the module's own namespace), the same implementations ir-closure
calls. One `eval` a program; a subexpression of more than `current-split-size` (150) IR nodes is
compiled on its own and called as a constant, so no form reaches PLT_CS_COMPILE_LIMIT (above it
Racket CS interprets).

| workload | ir-closure | ir-chez | compiling one program (ir-chez; ir-closure < 0.01 ms) |
|---|---|---|---|
| search | 0.187 | 0.192 | 0.50 ms (551 programs, the longest 2.7) |
| constraints | 0.745 | 0.719 | 2.2 ms (183, 10.3) |
| suite | 1.128 | 1.289 | 0.39 ms (919, 5.1) |
| union-search | 0.943 | 0.964 | 5.4 ms (118, 40.2) |
| loops | 9.360 | 9.252 | 2.1 ms (21, 4.5) |

(least µs an evaluation, every pass, 25 rounds of 20 passes, five alternations in one process;
the machine shared, load 2–3. Repeated later, the load never below 2.7 while the other agents
worked: search 0.230 / 0.202, constraints 0.692 / 0.745, suite 1.074 / 1.128, union-search 0.921
/ 0.964, loops 9.145 / 9.252 — level everywhere, the suite 5% apart this time.) As estimated: level, within the spread, on four workloads — and
slower on the suite. That one was looked into (scratchpad `perprog.rkt`): each of the suite's 919
programs run alone in a loop is as fast either way (1,075 against 1,085 ms over all), but run one
after another, as the suite runs them, generated code is 11% slower (198 against 178 ms). A
closure back end runs a few dozen code bodies whatever the program; a generator gives every
program code of its own, and a workload of many short programs pays for the spread in the
instruction cache and the branch predictor. Whole commands pay the compiler: `raco fhirpath
--tck r5` 0.63 → 1.47 s, `--tck r4` 0.49 → 1.22 s (nearly every expression run once). With nothing
saved an evaluation, no expression earns its compilation back, so tiering (closures first, code
after N runs) is not built: there is nothing for the second tier to win.

Kept, opt-in, held by the harness (it proves the boundary: a back end that writes code, behind the
same interface, held to the same answers); the default stays ir-closure. Where native code could
pay is where the closure back end leaves work that only whole-program code can remove — an
operation's implementation inlined into its call (the catalogue's procedures are opaque here),
`$this`/`$index` kept in registers instead of an environment a loop allocates for each item, a
navigation step specialised to its field — and each of those is a change to what the operations
are, not to how a program is dispatched.

## The ceiling of generated code (2026-12-10)

ir-chez was level with ir-closure because a closure call is not where the time is. So: how fast
is the best code a generator COULD write? Measured by writing it by hand for twelve expressions
of the bench's workloads and two groups (`tests/ceiling/hand.rkt`; `tests/ceiling/ceiling.rkt
check` holds every version to the walker, and its reads to the default evaluator's; `racket
tests/ceiling/ceiling.rkt` times them; not run by `raco test`).

**The expressions, and why each** (every job of the workload whose expression it is, over US
Core's examples; the loops' Bundle of 920 entries):
- search: `Observation.code` (a token: one field, the commonest branch), `Observation.subject.where(resolve()
  is Patient)` (a reference: a filter calling resolve() and a type test), `Observation.effective`
  (a date: a choice element, every member read), `Observation.component.value as Quantity` (a
  choice inside a loop, then a type), the multi-base Patient expression whole (30 branches, of
  which the types pass leaves one);
- constraints: obs-6 `dataAbsentReason.empty() or value.empty()` (a short-circuiting or),
  obs-7 `value.empty() or component.code.where(coding.intersect(%resource.code.coding)
  .exists()).empty()` (where/exists over a nested path, intersect, an external), que-12
  `(enableWhen.count() > 2) implies enableBehavior.exists()` (implies, at a backbone element),
  `name.matches('[A-Z]([A-Za-z0-9_]){0,254}')` (a regular expression), bdl-3 `entry.all(…
  %resource.type …)` over the Bundle (all(), an external in every test);
- loops: `entry.resource.ofType(Observation).where(status = 'final').first()` (find) and
  `entry.exists(resource.ofType(Encounter).status = 'finished')` (any).
Groups: the 36 search branches of an Observation in one function walking the resource once, and
its 7 root constraints in one function (`contained` read once).

**Exact semantics, and how it is held.** Same answers and same errors (message and kind) as the
walker on every job: 0 differ, every arm and every group slot. Same READS as the default
evaluator (a choice reads all its members; a loop whose source is built whole reads every item's
field even after the answer is known; `exists` tests every item, `any`/`find` stop): each arm run
on a copy of the resource with an unknown key in every JSON object, read afresh, its
`node-drops` the default's — 0 differ. The raw-JSON versions are NOT the same semantics, and the
check shows it: an Observation whose dataAbsentReason is a text (dropped by the lenient read)
is `true` to the walker and `false` to the raw version.

**The steps**: `direct` — the same closures called without the procedure around them (its
static check, its per-type cache, the environment); `a` — push fusion: one loop, no intermediate
list, every operation still the catalogue's procedure; `b` — plus specialization: fields by key
from nodes the types prove, single values unwrapped, string=?/eq? where the type is known, a
loop-invariant computed at its first use and kept, an environment only when an operation needs
one; `c` — a group in one function; `d` — the raw JSON's keys; `cold` — a fresh lenient read of
the resource for every run (as a store meets a resource to index it), then closure or b.

| expression | closure µs | direct | a | b | d | cold: read / closure / b |
|---|---|---|---|---|---|---|
| s1 token | 0.166 | 1.17x | 1.21x | 1.21x | | |
| s2 reference | 0.437 | 1.07x | 1.09x | 1.10x | | |
| s3 date | 0.306 | 1.08x | 1.09x | 1.30x | | |
| s4 component.value as Quantity | 0.984 | 1.02x | 1.00x | 1.70x | | |
| s5 multi-base union | 1.548 | 1.00x | 3.79x | 3.79x | | |
| c1 obs-6 | 0.200 | 1.22x | 1.29x | 1.52x | 1.66x | 0.71 / 0.89 / 0.80 |
| c2 obs-7 | 0.713 | 1.07x | 1.11x | 1.69x | | |
| c3 que-12 | 0.302 | 1.18x | 1.26x | 2.05x | | |
| c4 matches | 0.511 | 1.16x | 1.14x | 1.16x | | |
| c5 bdl-3, 920 entries | 681 | 0.98x | 1.12x | 15.3x | 92x | 0 / 926 / 259 (d 7.4) |
| l1 where(…).first() | 83.8 | 1.00x | 3.07x | 4.60x | | |
| l2 exists(…) | 24.5 | 1.01x | 1.09x | 7.78x | 4.38x | 0.35 / 215 / 183 (d 5.6) |
| g1 36 search branches | 3.49 a resource | | | c 1.49x | | |
| g2 7 constraints | 1.64 a resource | | | c 2.32x | | |

(least µs an evaluation — the loops' and bdl-3's one evaluation is of the whole Bundle — 25 rounds
of ~100 ms, five alternations, every arm of a row in one process; the machine shared, load 3–4.
Repeated at load 2.8–3.0, the lowest the session saw: every factor within 0.1x of these, but g1
1.68x and bdl-3's b 16x.)

**What carries it:**
- **The entry** (closure → direct): 7–22% on one-step expressions — the procedure's check and
  cache and the environment it makes; none on long loops. A leaner entry needs no generator.
- **Fusion** (a): nothing on short paths; 3x on `where(…).first()` over a long list (the source
  lists — 920 resources, then the Observations — are no longer built). And 3.8x on the multi-base
  expression — but that is not fusion: 29 of its 30 branches are `filter` loops over nothing that
  the fold pass leaves in place, each made into a list and united; a pass that folds a loop over
  nothing and a union with `{}` gets it, in the closure back end.
- **Specialization** (b): 1.3–2x on most constraints and choice reads (fields by key, Booleans
  and strings compared directly, no singleton lists), 7.8x on `exists(resource.ofType(Encounter)
  .status = 'finished')` (ofType of a resource type nothing derives from is a type check; `=` of a
  code and a text is string=?), 15x on bdl-3 — and there most of it is ONE idea: `%resource.type
  = 'batch' or …` holds the same in every item, and computed at the first item (its error raised
  there, as it is there) and kept, 920 × 3 generic comparisons become one. That is the loop
  invariant the optimization pass declined to hoist ("it would take a binding evaluated at its
  first use"): it is worth building, as an IR form both back ends run.
- **Groups** (c): 1.5x for the 36 search branches, 2.3x for the 7 constraints (five of them start
  from `contained`, which is read once and answers them when empty). A consumer that runs every
  branch of a type (a store indexing, the validator) gains; it needs an entry that takes a set of
  expressions, not a code generator.
- **Raw JSON** (d): little or worse when the nodes are warm (l2: 4.4x where b is 7.8x — reading a
  key of a JSON object costs more than a field already read), large when they are cold — a
  first read of a resource is most of a cold evaluation (c1: 0.71 of 0.89 µs; l2: the 920
  entries' nodes, 215 µs of which d needs none: 5.6 µs, 33x faster than cold b; bdl-3 35x). But it
  changes the answer whenever a value the lenient read would drop is present (shown above), and
  the unread notes would have nothing to record: to keep the semantics it must check that each
  value it reads is valid FHIR, which is part of what a node read costs.

**What to build, from these numbers**: not machine code. In order of what they pay: (1)
hoisting a loop invariant through a binding evaluated at its first use (bdl-3 15x; any constraint
that compares `%resource` inside a loop over a Bundle); (2) the fold pass reaching loops over
nothing and unions with `{}` (multi-base expressions 3.8x: a store indexes them whole); (3)
specialized operations chosen by the types pass — `=` of a code with a text, ofType of a type
with no subtypes, a Boolean compared to a Boolean — as catalogue variants the closure back end
selects (1.3–8x per-item on loops and constraints); (4) fusion of a source pipeline into a
stopping consumer (`find`, `any`) so the source list is not built (3x on long lists); (5) a
group entry for consumers that run every expression of a type (1.5–2.3x); (6) a lean procedure
entry (up to 1.2x on one-step expressions); (7) raw JSON only for predicates on cold data, and
only with a validity check, measured again with it. Ahead-of-time and tiered native code: no —
each step above is a transformation of the program, which the closure back end runs as well
as Chez runs the same transformation written by hand (ir-chez, above: level).

## The ceiling's recommendations, built (2026-12-11)

The ceiling's list, items (1)–(6), each built as an IR pass, a form or an entry the closure back end
runs, measured before it was kept. Every number here is the least of many rounds, the arms
alternated in one process (or, where the switch is per process, in alternate processes), CPU time
outside collection, on a machine shared with other agents' builds (load 1.0–3.0; the bench's
rounds of ~2 ms make its timer step ~0.05 µs on search, so differences under ~5% there are noise).

**How often each pass changes a program** (distinct expression and root type, scratch count over
the bench's material): empties 0 of 492 search, 100 of 118 union-search, 0 of 183 constraint, 1
of 910 suite programs; variants 37, 24, 1, 6; hoist 0, 0, 31, 1.

| workload, least µs | compiled | phase 2's passes | + empties | + variants | + hoist | all (+ lean entry in every IR arm) |
|---|---|---|---|---|---|---|
| search | 0.192 | 0.192 | 0.221 | 0.226 | 0.216 | 0.221 |
| constraints | 0.825 | 0.825 | 0.825 | 0.825 | 0.852 | 0.745 |
| suite | 1.557 | 0.967 | 1.020 | 1.074 | 1.020 | 0.967 |
| union-search | 4.143 | 0.986 | 0.899 | 1.074 | 0.943 | 0.811 |
| loops | 9.467 | 9.064 | 9.010 | 9.225 | 8.553 | 8.445 |

(the per-alternation leasts of search, constraints and suite overlap across every arm; union-search
and loops move.) The ceiling's cases, closure arm, before -> after: s5 the multi-base union 1.548
-> 0.432 µs (b 0.405); c5 bdl-3 over 920 entries 681 -> 110 µs (b 48); l1 `where(…).first()` 83.8
-> 45.9 µs (b 17); l2 `exists(… = 'finished')` 24.5 -> 26.5 (level: its gap to b, 8x, is `=` and
the field reads, which no variant built here specializes); s4 0.984 -> 0.936, c2 0.713 -> 0.773
(noise).

- **(1) hoist**: alone, loops −6% (9.06 -> 8.55), bdl-3 6.2x; nothing elsewhere. Kept.
- **(2) empties**: alone, union-search −9% (the bench's), the ceiling's s5 3.6x. Kept.
- **(3) variants**: alone, level on the bench (a type test of a few items costs little either way);
  2.5 against 24.5 ns an item measured directly, l2 24 -> 21 µs before the streaming change. Kept
  (no workload slower beyond the timer's step; the traits test holds it).
- **(4) a stopping consumer pulls its source**: l1 1.8x; not a pass (the closure back end compiles
  `any`/`find` over a pipeline of steps and type filters that way). Kept.
- **(5) the group entry**: search groups 1.31x, under the Needs a store applies 1.18x (about 2 µs of
  a resource's ~74 µs of index extraction), constraint groups 0.96x. Built and tested (0 differ, the
  reads too), not wired into a consumer: a store would gain under 3%, the validator nothing.
- **(6) the lean entry**: constraints 0.799 -> 0.719, suite 1.074 -> 0.967, search 0.197 -> 0.187
  (four process pairs, `FHIRPATH_EXPERIMENT_OFF=LEAN_ENTRY`). The ceiling's closure/direct gap on
  one-step expressions 1.16–1.25x -> 1.13–1.21x; of the ~25 ns left, 15 are fhir's contracted
  `type-registry-generation` (0.7 ns uncontracted). Kept.
- Whole commands level: `raco fhirpath --tck r5` 616–648 ms (phase 2's passes: 624–640), `--tck
  r4` 480–494 (473–498), `raco fsh check` on mCODE 2.15–2.20 s (2.18–2.23).

Found by the gates: the hoist's first cut keyed every invariant of a loop alike (a second invariant
answered the first's value; one of 5,000 generated expressions); and generated-test meeting a
second's tick in `now()` between two arms (now asked again).

## Unboxed singletons, no environment for an item, and three library routines (2026-12-11; the fhir repository's docs/ir-optimization-plan.md, M0 to M2)

The plan's first three milestones. Every number: CPU time outside collection, the least of 15
rounds, arms in alternate processes, on a machine about 1.4 times slower than the one the ceiling
was first measured on (and shared: a ratio within a row is what to read).

**M0, measured first.** The ceiling again, against the default as it stood (closure / hand-written
`b`): l2 `entry.exists(resource.ofType(Encounter).status = 'finished')` 37.3 / 4.9 µs (7.6x); c5
bdl-3 161 / 73 (2.2x); l1 `…where(status = 'final').first()` 70.7 / 27.0 (2.6x); the small
constraints 1.5–1.9x; s3 1.5x, s4 1.7x; one-step search paths 1.2x. The ceiling's `a` arm (one
loop, the catalogue's procedures, NO environment for an item) puts the environment at about 13% of
l2: the rest of the gap is a list made at every step and operations that take any value. What the
published expressions call (the optimized programs of the bench, weighted by evaluations): search
is field steps and `as` of a type (10,629 steps and 2,273 casts in 10,413 evaluations; a loop in
427); constraints are `empty` (1,956), `or` (1,546), `=` (1,144), `exists` (598), `not`, `and`,
and one loop in three.

**M1, built** (ir/closure.rkt, "the unboxed mode"; `FHIRPATH_EXPERIMENT_OFF=UNBOXED` compiles as
before). Three of the plan's ideas in one change to the closure back end, none an analysis:
- *A value need not be a list* (plan C; unboxing, with the representation tested where a value is
  used instead of inferred: `pair?`/`null?`). An R is a Coll or ONE item standing for the collection
  of it. A field of one value is answered as the node holds it (`navigator/item`, `item-step`), a
  path of such fields walks item to item, a test answers #t or #f. A list is made only where a
  catalogue implementation is handed one.
- *An item needs no environment* (plan D; escape analysis, decided by the body's form): a loop
  body that reads `$this` alone, binds no name and calls no lazy function (`item-body?`) is
  compiled with the item as its focus and `$this`, and the loop's own Env. Any other body is run as
  before.
- *Operations answered for the shapes that occur* (plan B; specialization, each with the
  catalogue's implementation as its fallback, so it is right for every shape): `empty`, `count`,
  `exists()`, `not`, the truth test, `=`/`!=` of two texts or two Booleans and with a literal
  text, `< > <= >=` of two Integers, `implies`/`and`/`or` of Booleans, `ofType`/`as`/`is` of a known
  type on one item. tests/unboxed-test.rkt holds each to its implementation over the traits
  material in every form a value can take: 154,385 comparisons, 0 differ; and/or read their right
  operand exactly when the implementation does.
The first cut wrapped a test's Truth as a value (`where($index)` kept every item: 1,264 partition
failures and 3 of 5,000 generated expressions, found by the harness at once).

**Three routines the profile of the constraints found** (a third of that workload was ONE
constraint, a Questionnaire's `descendants().linkId.isDistinct()`, and none of its time dispatch):
- `node-children` asked the node for every element its type defines, in order (25 look-ups for a
  node that holds 3 fields): each field held is now placed by its position in the definition
  (`positions`). descendants() of a Questionnaire 45.6 -> 26.7 µs.
- a step's inline cache held ONE type; descendants() hands a step many types in turn, and each
  change asked the registry again (`absent-plan`): a table of plans by type beside the last one
  (a polymorphic inline cache, Hölzle, Chambers & Ungar 1991; plan G's idea where it was needed).
- `distinct=` compared each item with every one kept before it: a collection of texts alone is
  made distinct through a table (two texts are = exactly when they are the same string). The
  Bundle's own constraint over 920 fullUrls was 423,000 comparisons.
That constraint: 126 -> 43 µs. And `type-registry-generation` is asked without its contract (a
submodule of fhir/model/registry: the 15 ns the lean entry had left).
Tried and taken out, each measured at no gain: descendants() without copying its pending list;
walking a node's fields with `in-immutable-hash`.

| workload, least µs an evaluation | before (70439e4) | library routines only | all |
|---|---|---|---|
| search | 0.264 | 0.250 | 0.235 |
| constraints | 1.012 | 0.932 | 0.799 |
| suite | 1.396 | 1.343 | 1.343 |
| union-search | 1.162 | 1.096 | 1.008 |
| loops | 11.73 | 2.02 | 1.59 |

(before and all: the least of three alternations of the two builds, the committed code shadowing
the package through PLTCOLLECTS; the middle column the new build with UNBOXED off; the bench's
checksums the same in all three.) The ceiling's cases after, closure / `b`: l2 17.5 / 5.3 µs (3.3x,
was 7.6x); c5 71.6 / 69.4 (1.03x, was 2.2x); l1 56.5 / 26.3 (2.1x); c1 0.215 / 0.191; c3 0.255 /
0.213; c2 1.17 / 0.66; s3 0.39 / 0.32; s4 1.24 / 0.84; the closure-to-direct gap 1.02–1.05x
(1.13–1.21x). The plan's targets: l2 under a third of its time (not met: 47%); constraints under
0.55 of 0.745 µs, 26% (21%).

**What is left in a tight loop is the closures themselves.** l2 runs seven closures an item
(the loop's consumer, the test, `=`, two steps, the type filter, the focus) for 19 ns an item
against 5: about 13 ns of calls. This is the first workload where dispatch IS most of the gap,
which is the plan's condition for a code generator (K) — for loops over hundreds of items, not for
the one-step expressions that are most of what is published.

**M2, measured and not built.** *Wider fusion* (F): a folding consumer over a loop
(count/empty/first/sum/distinct of a where or select) stands in 0 of the 551 distinct search
programs and 2 of the 183 constraint programs; a loop over a loop in 0 and 1. Under the plan's
5%: not built. *A path as one operation* (E): the lists between steps are gone with the unboxed
mode; what fusing three steps into one closure still saves, measured (`code.coding.code` over the
Observations, the three item steps composed by hand against the procedure): 10–14%, most of it the
procedure's entry that the hand version skips; and a path of three or more steps stands in 10 of
551 search programs. Under 5% of index extraction: not built.

Held: the evaluator harness's 30 arms over R4 and R5, 0 differ (814 checks), also with UNBOXED
off; 90,000 generated expressions over three seeds, 27 arms, 0 differ, 0 step-type or effect
claims broken; `raco test -p fhirpath` 8,672 (navigate's and equality's own tests are most of the
new ones); HL7's R5 1044/1044, R4 932/934, UCUM 573/573; sql-on-fhir 1,895 and 144/144, fml 615
and every floor, fhir-validation 476, fhir-tx 182, vcl 411.

## Native code for loops: measured first, then built (2026-12-11; the plan's K)

The owner: "Yes do these next" — of the plan's last step, machine code for loops alone, "measured
first on the ceiling's two loop cases" (`l1`: `entry.resource.ofType(Observation).where(status =
'final').first()`, `l2`: `entry.exists(resource.ofType(Encounter).status = 'finished')`, each over
a Bundle of 920 entries).

**Measured first: what a generator would write, by hand** (`tests/ceiling/hand.rkt`, the `g`
versions: every unboxed form of ir/closure.rkt pasted where its closure was called, a field read
in line, nothing else changed; `racket tests/ceiling/ceiling.rkt check` holds them to the walker
and to the default evaluator's reads). Against the closures: `l1` 1.06x, `l2` 1.47x. So the
closures were NOT most of the gap to the hand-written floor (2.0x and 3.8x), and the section
above was wrong to say so: it divided `l2`'s time by 920 items, and `l2` has its answer at about
the 165th. Where the time was (`parts.rkt`, scratch: a loop over the Bundle's entries, a part
added at a time, nanoseconds an entry):

| | ns an entry |
|---|---|
| the loop itself | 2.2 |
| + the entry's `resource` read from the node (`fhir-ref`) | 28.8 |
| + `ofType(Encounter)` by the type tester | 54.3 |
| (the same test as `eq?` on the node's type) | 29.9 |

Both are one look-up in a MUTABLE hash table: 21 ns in this Racket CS, hit or miss, whatever the
table's size (it takes the table's lock); an immutable table answers in 10 to 13 ns, `assq` over
one to eight pairs in 3 to 8. And two things only `l2` paid: after `any` had its answer the pushed
source went on handing each of the 755 later entries to a test that no longer looked at it; and
`status = 'finished'` of an entry that is no Encounter — nothing = a text — went to the general
implementation of `=`.

**Built, in the libraries** (each the same answers, held by the harness):
- *A lazy node keeps the fields it has read in a short list* (the foundation's
  `fhir/serialize/from-json` `lenient-reader`: a Seen is an association list up to eight fields, a
  mutable table past that; it was a mutable table made for every node). A field read 28.8 -> 16.3
  ns. A first cut with an immutable table past eight fields was 8% SLOWER on fresh resources asked
  every search parameter (45 names a resource, most absent: adding to an immutable table costs more
  than it saved); with the mutable table there that workload is level (36.5 against 35.7–36.5 µs a
  resource, `cold.rkt`, scratch).
- *The type tests* (types.rkt): `registry-memo` keeps one generation's answers in an immutable
  table with the last key in front of it; a tester keeps the last node type it met; and a type
  nothing is built on (`leaf-node-type`: most resource types) is tested by the node's type alone.
- *A stopping loop over one step is not pushed* (ir/closure.rkt `pushed?`): the step's answer is
  the list the node holds, so there is no list to save and nothing to drain.
- *Nothing = anything is nothing*, answered where it stands.

| µs | before | after |
|---|---|---|
| `l1` (find over 920 entries) | 54.5 | 27.2–29.2 |
| `l2` (any over 920 entries) | 17.9 | 6.2–6.4 |

tests/bench.rkt, the committed code and this alternated (least µs an evaluation): search 0.240 ->
0.230–0.245, constraints 0.799 -> 0.772, suite 1.343 -> 1.343, union-search 1.052 -> 0.986–1.008,
loops 1.614 -> 1.210–1.237 (−24%). The short expressions barely move: they read a resource's root,
which is asked dozens of fields and keeps its table.

**Then the generator** (ir/chez.rkt, rewritten). With the library costs gone the closures are a
larger share of a loop, and the hand-written `g` is 1.19x (`l1`) and 1.49x (`l2`) ahead of them.
`ir-chez` now writes the closure back end's unboxed forms as code — a loop, a step, a test, a
comparison, a type test, each in place, the item a variable — and for everything else (an
operation with no form of its own, a lazy operation, sort, aggregate, a selector, repeat, a
subexpression past `current-split-size`) calls the closure ir-closure makes for that node. One
definition of every operation; no second copy of the boxed generator it replaces.

| µs | closures | generated code | hand `g` | hand floor `b` |
|---|---|---|---|---|
| `l1` | 29.2 | 26.1 (1.12x) | 24.6 | 17.4 |
| `l2` | 6.45 | 4.57 (1.41x) | 4.34 | 3.52 |

Every program compiled (`FHIRPATH_EVALUATOR=ir-chez`), against the closures: search 0.235 ->
0.245, constraints 0.799 -> 0.852, suite 1.396 -> 1.557, union-search 1.074 -> 1.118, loops 1.237
-> 1.210. So it gains on a loop over hundreds of items and on nothing else, as measured for the
first generator. Compiling a program: 3.5 to 6.6 ms on average (the longest 39 ms); for `l2`'s 541
conses, 2 ms in Racket's expander and 3 in its compiler (Chez's own `compile` takes 1.8 ms for the
same text; not used: the code would have to be the VM's own forms).

**The tier is opt-in** (`FHIRPATH_TIER=n`, ir.rkt `tiered`: a program of ir-closure's that holds a
loop is compiled at its n-th evaluation; the closures for good if compiling fails). OFF by default,
by arithmetic: 5 ms buys 1.9 µs an evaluation of `l2` over 920 entries — about 2,700 evaluations
to earn it back, ten times that over a Bundle of 90 — and a store indexing resources evaluates a
few hundred `where(…)` expressions over lists of one or two items, where the code saves nothing
and compiling them all would cost over a second. A process that evaluates the same expressions
over large Bundles for hours is who sets it.

**The consumers** (this code and the code before it, one after the other on one machine): level.
The eCQM views 57 / 54 ms on the engine and 45 / 43 on the IR route, the wide views 77 / 79 and
64 / 64; a CQL patient 234 / 233 µs (Controlling High Blood Pressure) and 163 / 166 (Breast);
validating US Core's examples 1,125 / 1,139 µs on the walker and 671 / 681 on the IR route. What
gained is a FHIRPath loop over many nodes, each asked a field or two.

Held: `raco test -p` of all fourteen packages (fhirpath 8,741; the foundation 484,112; fhir-tx
182; fhir-validation 476; vcl 411; fml 615; sql-on-fhir 1,895; cql 1,526; fsh 985; fhir-server
121,561; fhir-lsp 82; fhir-mcp 1,545; fhir-api 488; fhir-examples 5,209); HL7's R5 1044/1044 and
R4 932/934, also under `FHIRPATH_EVALUATOR=ir-chez`; UCUM 573/573; CQL 1820/1823; SQL on FHIR
144/144; fml's floors; sql-on-fhir, fml and the validator's validate-test with `FHIRPATH_TIER=2`.
A standalone `fhirpath` executable (no Racket on the PATH) runs generated code. And:
ir/chez.rkt's own tests (each form and loop against its closure, also with every
subexpression left to its closure); the evaluator harness, 31 arms (the five generator arms, one
of them `ir-tier`: each program run across the switch, three evaluations that must agree), 0 differ
over R4 and R5; 5,000 generated expressions, 28 arms, 0 differ; tests/unboxed-test.rkt 154,385
comparisons, 0 differ.

## A tier before the IR: walk first, prepare when earned (2026-12-11)
**Hypothesis.** The IR's preparation is paid by every expression and earned back only by those
evaluated a few hundred times; a counter in front of it removes the cost from one-shot commands
and costs steady-state work nothing.

**Measured first** (tests/bench.rkt's programs, each prepared anew; µs an expression):

| | search | constraints |
|---|---|---|
| static check | 2 | — |
| lower | 2 | 5.5 |
| + verify | 6.1 | 21.9 |
| + passes | 14.2 | 82 |
| + closures | 18.3 | 103.8 |
| an evaluation: walker / ir-closure / the old closure compiler | 0.556 / 0.378 / 0.467 | 1.118 / 0.745 / 0.799 |

Break-even: 100 evaluations (search) to 280 (constraints). Whole commands on the IR-at-once
default against the baseline of 2026-12-09: `--tck r5` 739 against 637 ms, `--tck r4` 559 against
489; loading fhirpath/eval 287 against 266 ms (the IR's modules).

**Built.** eval.rkt's `tiered` evaluator (the default): the walker until an AST's walks have
visited 1,000 nodes, then ir-closure; ir.rkt loaded at the first preparation. CLAUDE.md, "Walked
first, prepared when it has earned it", has the design.

**First cut, wrong.** The count was kept per procedure. sql-on-fhir asks for a new procedure of
the same AST at every view evaluation, so no view expression was ever prepared: the eCQM views
2.42 ms against 1.98. Per AST: 1.99.

**Result** (the same machine, alternated; baseline in brackets): `--tck r5` 630 ms (643), `--tck
r4` 467 (471), `raco sql-on-fhir tck` 530 (534), the mapping tutorial 61.7 µs a case (63.1; it was
74); search 0.186-0.190 µs and constraints 0.739-0.762 an evaluation, the loops over a Bundle
36-37.7 / 7.3 / 40.5 / 87.5 µs, index extraction 42.6 µs a resource, the eCQM views 1.99 ms: as
with the IR at once. The budget, swept (0 / 300 / 1,000 / 3,000 nodes): the tutorial 77.1 / 61.9 /
62.8 / 64.2 µs, index extraction 42.7 / 42.2 / 42.6 / 43.9: flat between 300 and 1,000. Kept.

**Not built**: keeping lowered programs between processes. With the tier a process that runs an
expression a few times prepares nothing, and one that runs it for long pays 18 to 104 µs once an
expression: nothing left to save that a cache's own reading would not cost.
