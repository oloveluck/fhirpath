# CLAUDE.md — fhirpath

Conventions, HTDP design style, and the conformance ratchet table live in the main `fhir` repo's
CLAUDE.md (`~/Projects/fhir`); this file holds only the notes for this package. This repo root IS the
`fhirpath` collection (`(define collection "fhirpath")`): modules are `fhirpath/compile` etc., and imports of the
foundation use collection paths (`fhir/model/node`, never a relative path into another package).
The CLI is `cli.rkt` (`raco fhirpath`); the conformance runner(s) live in `tests/` behind `--tck`.

## FHIRPath (`fhirpath/`)
A from-scratch engine in `fhirpath/`, evaluating over the typed `fhir` node model. Layers:
`parser/` (brag precedence-cascade grammar + br-parser-tools lexer + prefab AST), `value.rkt`
(item/collection model + System types + `item->system`), `decimal.rkt` (exact + scale),
`temporal-ops.rkt` (partial Date/Time/DateTime: compare/equal/arith/boundary), `quantity.rkt`
(over the `ucum` package: the unit of a quantity is an expression of that language), `types.rkt` (FHIR ancestry from the registry + System lattice + is/as/ofType),
`navigate.rkt` (schema-driven, value[x] choice, resource-root, `_field` extensions), `equality.rkt`
(= ~ 3-valued + set ops), `operators.rkt`, `functions.rkt` (the full library), `environment.rkt`
(`$this/$index/$total`, `%` externals, defineVariable via a shared mutable scope), `eval.rkt`.

Data-driven conformance harness in `fhirpath/tests/` runs the official HL7 suites:
`raco fhirpath --tck r5` (1044) / `... r4` (934). Current: **R5 1044/1044, R4 932/934** — 100% of
in-scope tests. Each run requires the matching full tower (`run-r5` requires `fhir/r5/schemas`);
`tests/vendor/` has the suite XML + `.g4`, `tests/inputs*/` the JSON resources.
The modules carry their own `module+ test`s. Input loading is **lenient** (`from-json
#:lenient? #t` — unknown/mismatched fields are skipped) so examples from a newer FHIR version than
the tower still load.

Strict-mode semantics: `fhirpath/analyze.rkt` is a conservative static pass (seeded from the input
resource type via `eval-fhirpath #:strict?`) that raises `'semantic` for unknown elements, direct
expanded-choice access (`Observation.valueQuantity` — allowed only under `mode="lenient"`), string
functions on complex types, and order-dependent functions on unordered sources. It only raises when
confident (unknown type ⇒ stop), so it never flags a valid expression it can't fully type. UCUM
product/quotient units, quantity `~` least-precision, defineVariable scope (via `env-clone-vars` at
`|`/projection boundaries), and `resolve()` over `contained` are all implemented.

`%terminologies` is a terminology-service handle: the `terminology/` package is version-neutral
(`make-terminology <core.tgz>`, with `make-r5-terminology` / `make-r4-terminology` conveniences) —
it lazily loads a core package, indexes every CodeSystem/ValueSet/ConceptMap by canonical URL, and
implements `$expand` / `$validate-code` (vs a ValueSet) / `$translate` (ported clean-room from
fhir4s's `TerminologyOps`). Algorithms run on raw jsexpr; only the result nodes go through `from-json`,
so they build against whichever tower the caller registered (R5 core is what the TCK exercises; R4
works identically — the R4 suite just has no `%terminologies` tests, so `run-r4` doesn't wire it). The engine side is a version-neutral `tx-service` struct
(`fhirpath/terminology.rkt`) with three closures; `expand`/`validateVS`/`translate`
(`fhirpath/functions.rkt`) dispatch on it. The service is injected via `eval-fhirpath #:externals`
as `%terminologies` (see `run-r5.rkt`); `env-lookup-external` already checks `#:externals` first, so
no engine-core change was needed. Results are typed nodes (built via `from-json`) that navigate
normally (`.expansion.contains`, `.parameter.where(...)`).

Remaining known failures: 1 R4 `@…+0.1 's'` (a genuine R4-vs-R5 spec conflict — R4 truncates fractional seconds, R5
keeps them; fixing R4 would regress R5); 1 R4 signed-zero `(-0.0034).lowBoundary(1)` = `-0.0`
(`fp-decimal` has no signed zero).

## Package notes
- `fhirpath/print.rkt` (FHIRPath AST -> canonical text, print∘parse fixpoint-tested) moved here
  from `fml/fhirpath-print.rkt`: the store's search-param narrowing and FML's StructureMap
  emission both use it.
- `fhirpath/tests/run-r5.rkt` loads the `%terminologies` backend (`fhir/terminology/service`,
  the fhir-tx package) with `dynamic-require`: the terminology service depends on fhirpath, so a static
  require would make the packages cyclic.

## Editor and agent support (`support.rkt`)
Through `fhir/lang/support`: a document's diagnostics (one expression; a syntax error positioned);
the language server loads it by collection name.

## Workspace support (`workspace.rkt`)
A `.fhirpath` file is one expression: `run` evaluates it over the data source's resources of `over`
(a type or Type/id) or of the type the expression starts with, typed by the workspace's tower (R4 for
4.0.1); `explain` over one resource gives every sub-expression evaluated against the same input (a
path's target, an operator's operands) with its value; function arguments are listed by text.

## Documentation for users and agents
The family's pattern (the main repo's CLAUDE.md): `guide.md` is the language for agents — cheat
sheet, worked examples as a `raco fhirpath` transcript over two resources it shows, running it,
common problems — provided by `fhirpath/workspace` as `guide` (fhir-mcp's `learn://fhirpath`);
`tests/guide-test.rkt` parses every cheat-sheet line and replays the transcript through `cli.rkt`'s
`evaluate`. `.claude/skills/fhirpath/SKILL.md` is the workflow without MCP (every command and snippet
in it was run). `scribblings/fhirpath.scrbl` is the manual; `tests/docs-test.rkt` renders it and fails
on a broken reference to its own sections or `fhirpath/…` bindings. Writing them fixed the command
line's printing: every value that was not a string or boolean printed as a Racket struct
(`#(struct:fp-decimal 152 0)`, `#(struct:moment date 2024 1 1 …)`); it now prints as FHIRPath writes
it (`152`, `@2024-01-01`, `5 'mg'`, `System.Integer`).


## Claude as the user (2026-11-09)
`analyze.rkt` (the static pass `eval-fhirpath` runs by default) enters both operands of an operator:
`activ = true` and `name.where(famly = 'x')` were never checked, the most common shapes an agent
writes. `trace`'s projection argument sees its input's type (the R5 suite's
`name.trace('test', given)` caught it); `repeat`'s argument is not checked, since it runs at every level
it reaches (US Core's sdcqr-2, `repeat(answer | item)`, caught that). Floors unchanged: R5 1044/1044, R4 932/934. A problem's
message names the type and suggests (`no element Patient.activ (did you mean `active`?)`);
`render.rkt` prints values as FHIRPath writes them; the workspace reports the static problem of a
`.fhirpath` file at its position.

## A day the calendar lacks (2026-11-10)
`@1940-02-30` is an error (`calendar-problem` in temporal-ops.rkt, raised by eval's literal), and
`'1940-02-30'.toDate()` is empty: the literal grammar allows day 31 in every month. R5 1044/1044, R4
932/934 unchanged.

## One expression; unions over several types (2026-11-13)
Found writing the manual, each with a test that fails without the fix:
- **Several expressions, or none, are parse diagnostics** (parser/parse.rkt). `parse-fhirpath "1 = 1; 2"`
  raised a plain `exn:fail` (a stack trace at the command line): it is `unexpected `;`: one
  expression is expected, this is 2`, positioned at the first `;` (`separator-loc`, from the token
  stream; the grammar's `fp-program` still reads `;`, for `parse-fhirpath-program`). A text with no
  token (nothing, space, a comment) is `the expression is empty` (it was brag's `unexpected
  no-tokens `#f``), from `parse-fhirpath-program`, so every caller gets it. At the command line both
  exit 1: an argument was given and its text is the problem, so they are reported like any syntax
  error (`--format json` too); no argument at all is the usage, exit 2.
- **A `|` operand rooted at another resource type** (analyze.rkt, eval.rkt). FHIR writes a search
  parameter that serves several types as ONE expression (`Patient.name.given |
  Practitioner.name.given`); over a Patient it was `no element Patient.Practitioner`. The head of a
  union operand (`path-head`: seen through steps, functions, indexers, `as`), when it names a
  resource type, selects the input of that type: the evaluator runs the operand with the head as
  `ofType(<Type>)` (`union-branch`, an AST rewrite in eval's union clause — the rest of the path runs
  over the empty collection, so `Practitioner.name.exists()` is false), and the static pass checks
  the operand against the type it names (`branch-type`: `Practitioner.nmae` in the other branch is
  still `no element Practitioner.nmae`). ONLY in a union: HL7's suite requires `Encounter.name.given`
  over a Patient to be a semantic error (testSimpleWithWrongContext, R4 and R5, strict mode — every
  mode here), so a foreign head anywhere else is the error it was, and so is a name that is neither
  a type nor an element (`no element Patient.activ (did you mean `active`?)`).
  `tests/search-parameters-test.rkt` is the oracle: every R5 core SearchParameter expression against
  each of its bases — 794 of 1980 pairs were refused, 26 are now, all the package's own (`date`
  writes Appointment's branch without its type, `(start | requestedPeriod.start).first()`); R4: 369
  of 1715 before, 1 now (the example parameter `part-agree`, whose base is not its expression's type).
- `tests/cli-test.rkt` runs the three through `raco fhirpath`. Floors unchanged: R5 1044/1044, R4
  932/934, UCUM 573/573.

## Quality, performance and specification pass (2026-11-14)
Held to a dump of what the engine produces over its corpora (every HL7 suite expression: AST, print
fixpoint, value strict and lenient, R5 and R4; every core SearchParameter: the static check per base
and its values over ~390 resources; every core root constraint over every node of those resources;
UCUM validity/canonical/display/suggestion over the functional tests' units): identical after each
refactoring; every other difference is one of the changes below. Tests 299 -> 432; floors unchanged
(R5 1044/1044, R4 932/934, UCUM 573/573, SearchParameters 26 refused).
- **Speed** (same machine, medians; the machine's load rose during the pass, so later numbers are
  pessimistic): the static pass over the 1,980 (search expression, base) pairs x20 630 -> 25 ms;
  58,396 constraint evaluations 2.1 -> 1.1 s; 8,195 search-parameter evaluations 3.9 -> 0.84-1.4 s.
  - `analyze` remembers its verdict per AST (by identity: `parse-fhirpath` answers one AST per text),
    type and mode (`verdict-of`, a weak table cleared when `type-registry-generation` moves): it ran
    on every evaluation and was a quarter to a third of one.
  - `registry-memo` (types.rkt, exported): what depends only on a type, remembered per type for as
    long as the registry is what it was — `fhir-ancestors` and `fhir-ancestors-strict` (one
    `ancestor-chain`; the strict chain was rebuilt per `ofType` item, 15% of search),
    `all-schema-fields`, `choice-members` (navigate.rkt: a table per type; a miss scanned every field),
    `members-of` (analyze.rkt: the elements as hash tables; `resolve` scanned association lists,
    ElementDefinition's ~400 entries, a third of the static pass). `fhir-ancestors`'s range contract
    is `list?` (checking every symbol was a tenth of the pass).
  - A type specifier is read once (`type-spec`: `System.Integer` -> `(System . Integer)`; it was split
    at its dot per item). Literals are read from their lexemes once per literal (`lit->coll`, weak by
    identity; an error literal is not remembered). A variable scope is a box over an immutable hash
    (environment.rkt): opening one at every `|` operand, argument and projected item was a copy of a
    mutable table.
  - Parsing was brag's: lexing the 2,389 distinct expressions takes 45 ms, brag ~3.6 s (98%,
    ~140 µs a token), lowering 4 ms. Done since: see "Read by descent, held to the grammar" below.
    Contract wrappers on fhirpath's own cross-module calls (eval -> navigate/functions/operators/
    types) were then ~40% of evaluation: gone since, see "Contracts at the boundary" below.
- **Regular expressions** (regex.rkt, new): FHIRPath recommends PCRE; Racket's pregexp refuses a
  `]` outside a class and a `{`/`}` that is no repetition, has no named groups, and reads `&`/`\1` in
  a substitution. `translate-pattern` escapes those, drops `(?<name>`/`(?P<name>` keeping the names;
  `regex-replace` applies `$n`/`${name}` itself (`&` is literal: it was the match); `compile-pattern`
  remembers by (pattern, flags) — compiling was 42% of a view with reference keys and a quarter of
  the constraint workload. A bad pattern is `exn:fp` 'execution (it was a raw `pregexp:` exn:fail).
  BEHAVIOUR: FHIR's eld-20 (`(\\[x])?`) compiled on no ElementDefinition: it now holds on all 2,602
  (R5) and 1,719 (R4) of the dump — the validator evaluates it now.
- **Spec alignment** (each with a test that fails without it):
  - `truncate()`/`floor()`/`ceiling()` answer an Integer (N1), not a scale-0 Decimal; a non-singleton
    input is an error; `round(-1)` is an `exn:fp` (it was a contract violation).
  - `toInteger()`/`toDecimal()` (and convertsTo…) read strings by N1's patterns: `'#x10'` was 16
    (Racket's reader), `'1e3'` 1000.
  - A bare unit is a calendar word (the grammar's dateTimePrecision | plural): `5 mg` was read as
    `5 'mg'`; it is a parse error at the word (`check-bare-units!`, parse.rkt, over the tokens:
    NUMBER then IDENTIFIER is always a quantity). 13,584 published expressions: none affected.
  - `print.rkt` writes a calendar duration bare (`5 days`, it was `5 'days'`); this engine reads both
    as the same value, and print∘parse stays a fixpoint. `calendar-word?` (parser/ast.rkt) is the one
    list; quantity.rkt's `calendar-unit?` and operators.rkt use it and `calendar-ucum`.
  - Text no rule lexes is quoted from where it starts (`@@`, `"a"`; a last single-character rule,
    `UNRECOGNIZED`): it quoted what followed the failure (nothing for `@@`); a double quote adds that
    strings take single quotes (eld-11 writes `contains(":")`).
  - Beyond N1 (the current build, STU): `coalesce` (lazy), `lastIndexOf`, `toLong`/`convertsToLong`,
    `sum`/`min`/`max`/`avg` (one type, else an execution error), `yearOf` … `millisecondOf`,
    `timezoneOffsetOf`, `dateOf`, `timeOf`, `repeatAll` (stopped past 100,000 items), the `i`/`m`
    flags of matches/matchesFull/replaceMatches, `combine`'s second argument; the static pass knows
    repeatAll/coalesce/lastIndexOf. FHIR's memberOf/subsumes/subsumedBy/htmlChecks/elementDefinition/
    slice/checkModifiers/weight say they are not implemented and
    what they need (`not-implemented`), instead of "unknown function".
- **Quality**: `member=?`/`distinct=` in equality.rkt (operators.rkt's `dedup` and functions.rkt's
  `dedup=`/`member-of?` were two copies); equality.rkt's `as-dec` is value.rkt's `as-decimal`;
  `primitive-codes` defined once (types.rkt); navigate.rkt lost its dead `valid-member?` and
  `framework-fields`; analyze.rkt lost unused imports.
- **Decided against**: the `as` OPERATOR on several items stays a filter (the current build makes it
  an error; FHIR's search parameters write `Observation.component.value as Quantity`); the signed
  zero (`fp-decimal` would need a sign on exact zero — its struct is used by cql — for one R4 case
  the R5 suite passes by value); double-quoted strings (the current grammar adds `\"` as an escape,
  not a string form). Left: `duration`/`difference` (calendar boundaries and whole periods per
  precision, with the timezone rules), `sort`'s `asc`/`desc` keywords (a grammar change; `-` works),
  the LONGNUMBER literal (`2L`), instance selectors, `pathname`.

## Read by descent, held to the grammar (2026-11-14)
The owner's rule: keep brag "for testing since it helps tie the implementation to the published
antlr grammar". So `parser/grammar.rkt` (brag, from the vendored fhirpath.g4) stays the definition
of FHIRPath text, and `parser/descent.rkt` (`descend-program`) reads it fast:
- **descent.rkt** reads the grammar's precedence cascade by recursive descent, a token at a time,
  straight to the AST (`binary` folds each level's operators to the left; `type-expr`, `unary-expr`,
  `postfix-expr`, `primary`, `literal` are the grammar's rules). It only ever ACCEPTS: on a token it
  does not expect it answers #f (`refuse`), and parse.rkt gives the tokens to brag, whose answer —
  its tree lowered by ast.rkt's `lower`, or its positioned error — is the one returned. Every syntax
  error therefore comes from brag, as before. The grammar reads one form two ways — a NUMBER
  followed by `is`/`as`/`in`/`contains` with nothing that begins an operand after it (`5 is`: a unit
  named `is`, or the start of a type test) — and descent leaves exactly that to brag
  (`unit-keyword-certain?`).
- **parse.rkt**: `parse-fhirpath-program` = descent, else `brag-program` (the old path, unchanged:
  `check-bare-units!` runs on both); `parse-fhirpath-program/brag` is brag alone, provided for tests.
  (Since 2026-12-07 descent is the only parser at run time: the last section of this file.)
- **tests/descent-test.rkt** holds the two to the same Outcome — the same AST, or the same error
  word for word at the same place — over the HL7 suites (1,042 texts), every SearchParameter and
  constraint expression of the R4 and R5 cores, US Core, IPS, mCODE and CRMI (2,327), 3,000
  expressions grown from the grammar's productions (seeded) and 3,000 token soups: 0
  disagreements. It also counts what descent read itself: every text the grammar reads, in the
  suites, the packages and the generated expressions; among the soups all but the `5 is` form. A
  planted bug (`mod`'s operands swapped) fails it in all four groups.
- **Measured** (one machine, back to back): the first parse of the 1,042 suite expressions 1,282 ->
  113 ms (lexing now most of it); `raco fhirpath --tck r5` 4.3 -> 3.0 s, `--tck r4` 2.6 -> 0.8 s.
  Downstream the gain is small: `raco fsh check` on mCODE ~7.0 -> ~6.1 s and one
  `raco fhir-validate` ~3.1 -> ~2.8 s — within run-to-run noise; their time is startup and the
  package indexes, and repeated expressions were already memoised. Floors unchanged (R5 1044/1044,
  R4 932/934, UCUM 573/573); tests 432 -> 454.

## Contracts at the boundary (2026-11-15)
The engine's modules call one another without contracts; callers outside the package (cql, fml,
fsh, sql-on-fhir, fhir-validation, fhir-server) get every contract they had.
- **The profile** (sampler, before any change; `contract-profile` is not installed): on the core
  constraints over every node of 388 resources, 43% of the samples were in racket/contract's own
  frames (arrow wrappers, keyword checking, `or/c`/`listof` range checks), on the search parameters
  40%. They were the wrappers on eval -> navigate/operators/functions/types/value/equality/
  environment calls, and one per call of every `registry-memo` table imported by navigate.rkt and
  analyze.rkt (the memo was provided as `(-> (-> any/c any/c) (-> any/c any/c))`, so the remembered
  function came back wrapped).
- **The change**: each engine module (error, value, decimal, temporal-ops, environment, quantity,
  equality, operators, functions, navigate, types, regex, ucum, analyze) provides with
  `(contract-out #:unprotected-submodule unchecked …)` — one list — and a module with `struct-out`s
  adds them to the same submodule (`(module+ unchecked (provide (struct-out …)))`), so an engine
  module requires `(submod "x.rkt" unchecked)` with the `only-in` list it had. eval.rkt (whose
  `eval-fhirpath`/`fp-eval` are the boundary), print, render, the CLI, workspace and support keep the
  contracted interfaces. `tests/contracts-test.rkt`: a bad argument from outside is still refused,
  blaming the caller (one function per module), every engine module offers `unchecked`, and no
  engine module (or eval.rkt) imports another's contracted interface — a planted
  `(only-in "navigate.rkt" navigate)` in eval.rkt fails it.
- **Then, what the profile showed next** (behaviour-preserving): the foundation's `fhir-has?` then
  `fhir-ref` on every step (two lookups, each through fhir/model/node's contract: a quarter of what
  remained) are one `hash-ref` on `fhir-fields`, the struct's own accessor (navigate.rkt
  `field-values`); `known-type?` (every `is`/`as`/`ofType`) and `resource-type-name?` (every step a
  node does not hold, every union) are remembered by `registry-memo` (the registry's answer changes
  only with its generation); `registry-memo` reads the generation once a call (it was twice, each
  through the foundation's contract). `analyze`'s `resolve` asks `fhir-ancestors` of two different
  types, both memo hits, and the static pass does not show in the profiles; regex.rkt's
  `compile-pattern` cache already covers matches/replaceMatches (its lookup is ~3%; the rest is the
  matching itself). What remains in contract frames (~10%) is the boundary itself (the bench's
  calls of `eval-fhirpath`) and the foundation's `type-registry-generation`.
- **Measured** (one machine, back to back, medians of 3): the constraint workload (58,396
  evaluations x3) 792 -> 356 ms (the unchecked submodules alone: -> ~500); the search parameters
  (8,195 x5) 1,006 -> 379 ms (alone: -> ~494); the HL7 suite's expressions x20 82 -> 44 ms; a
  ViewDefinition of nine columns and a forEach over 3,440 eCQM Encounters read as R4, in process (x3)
  456 -> 383 ms. Whole commands are startup: `raco fhirpath --tck r5` 1.91 -> 1.88 s, `--tck r4`
  0.60 -> 0.58 s, loading fhirpath/eval 0.34 s both, `raco sql-on-fhir run` of that view 1.52 ->
  1.55–1.68 s over three runs of nine (noise: reading the files and from-json are its time). The
  behaviour dump (every suite expression strict and lenient, every SearchParameter's static check and
  values, every root constraint on every node, R5 and R4; UCUM) is identical. Floors unchanged (R5
  1044/1044, R4 932/934, UCUM 573/573, SearchParameters 26 refused); tests 454 -> 457.

## What resolve() did not find (2026-11-17)
`resolve()` answers nothing for a reference whose resource is not in the input (not contained, not
an entry of a root Bundle), which an expression cannot tell from a reference to nothing:
`provider.all(resolve() is Practitioner)` is false of a reference to a Practitioner on a server.
`current-unresolved-references` (functions.rkt, provided by eval.rkt too) is #f, or a box a caller
sets: each reference `resolve-one` looked for and did not find is put in it. The engine's answers
are unchanged; fhir-validation reads the box to leave such an invariant undecided. Floors
unchanged: R5 1044/1044, R4 932/934.

## Held to HL7's Java engine (2026-11-23)
fhir-examples' value experiment H (its `value-experiment/PROTOCOL.md`; `reference/`): 172,527
(resource, expression) pairs — every R4 core and US Core search parameter and invariant over US
Core's 230 examples of 29 resource types, each search expression continued by one of 116 calls of the specification's
functions and operators, and V-profile's changed copies — evaluated by this engine and by the
validator's own engine (validator_cli.jar as a library, through a bridge that only calls and
prints). A fifth of the expressions were the sample whose disagreements were read; the rest only
counted. Held-out agreement 85.5% -> 89.1%; counting a difference that is the reference's own
departure from the specification as none, 95.3% -> 99.1%. What was this engine's, each with a
test that fails without the fix:
- **`toString()` of a complex value is empty, `convertsToString()` of one false** (functions.rkt
  `complex-value?`). It raised `cannot convert complex value to String` — 6,240 pairs. The
  specification lists what converts and gives the rest no answer, as `toInteger()` already did.
  `item->string` still raises for the callers that need a string (`join`, `&`).
- **`children()` and `descendants()` answer in the definition's order** (navigate.rkt
  `node-children`, `defined-names`): what a type inherits (id, meta … extension), then its own
  elements as its definition lists them, an ancestor's first. It was the order of a hash walk,
  which can differ between runs; the specification leaves the order undefined, and the
  definition's is what HL7's engine answers. The first cut listed `CodeableConcept.text` twice
  (`text` is also a resource's inherited field): the comparison caught it before any commit.
- **`type().name` of a nested element is its FHIR type** (types.rkt `named-type`):
  `Location.position.type().name` answered `LocationPosition`, this toolkit's own name for the
  generated type; it is `BackboneElement`.
What is the reference's (a user who moves an expression between the two meets these; the manual's
Limits list them): no `toDate()`, `toTime()` unimplemented, `single()` and `convertsTo…()` of an
empty input raise or answer false where the specification says empty, a division keeps the
operands' digits (`1 / 3` is `0.3`), `type().name` of a FHIR primitive is capitalised (`Code`:
HL7's own suite expects `code`), `convertsToString()` of a complex value is true, and `resolve()`
raises as its command line runs it. Open, left as they were: comparing two complex values with
`<` is an error here and nothing there; a UTC dateTime's text keeps its `Z` here and is
`+00:00` there; `hasExtension()` (no function of the specification; US Core's `item-subject`
search parameter calls it) exists here and not there. 618 held-out pairs differed under no class
and 60 still raised under the `toString()` rule; a second pass opened them (below).
Floors unchanged: R5 1044/1044, R4 932/934, UCUM 573/573, SearchParameters 26 refused.
**Second pass** (the same day; stated in the protocol before any held-out pair was read). One
more defect of this engine: **`hasValue()` of several items answered for the first**
(functions.rkt: FHIR's definition is about "a single value"; of several it is false). The
reference's: `toInteger()`, `toDecimal()`, `toBoolean()`, `toQuantity()`, `toDateTime()` of a
value READ FROM THE RESOURCE answer nothing and their `convertsTo…()` false (it converts
literals and computed values only: `Patient.active.toBoolean()` is empty there); a path rooted
at another type than the resource's answers nothing where HL7's suite requires an error. Open:
`Resource.id` is a System.String here, as its definition says (`hasValue()` false, `is string`
false, `type().name` `String`), and an `id` there — making it one would be the foundation's
framework fields (id as a typed primitive, as language and implicitRules became) and the towers
regenerated; `hasValue()` of a computed Boolean is false here (no FHIR primitive) and true
there; FHIR's dom-3 calls `as()` on several items, an error here as HL7's suite requires. Then
a fresh set nobody read — the same rules over IPS's and mCODE's examples, 142,488 pairs: the
same answer on 89.7%, 99.5% with the reference's departures aside, 66 pairs (0.05%) under no
class, none under a class that is this engine's.

## memberOf(), answered by the terminology service (2026-11-23)
Found by fhir-examples' value experiment H (part 2, fourth pass): matchbox's `memberof.map` tests
`maritalStatus.memberOf(…)` in a `where`, and this engine said "not implemented", which a map's
`where` reads as false. FHIR's `memberOf(valueset)` is now a function (functions.rkt): of ONE
code, string, Coding or CodeableConcept it asks the `tx-service` the caller gave as
`%terminologies` (`validate`, the coding's display left out: membership is of the code); the
answer is true, false, or EMPTY — when the input is empty or several, and when the service
cannot say (`value-set-decidable?`: the value set expands to nothing, as one nothing defines
does, or its expansion is marked `valueset-unclosed`). Without a service it is the error it
was, saying to give one. `tests/memberof-test.rkt` loads fhir-tx by name (it depends on this
package) and stops with a note when it is absent. fml gives the service to an expression that
calls `memberOf()` or names `%terminologies`. `subsumes()`/`subsumedBy()` came after (below). Floors unchanged: R5 1044/1044, R4 932/934; tests 468 -> 479.

## One field asked of a node; what loads at start (2026-11-26)
From the Python client's second pass (the main repo's CLAUDE.md, "The Python client, second
pass"). Behaviour is unchanged: R5 1044/1044, R4 932/934, UCUM 573/573; tests 479.
- **A step asks the node for one field** (navigate.rkt `field-values`: `fhir-ref` with the
  foundation's `no-field`). A lenient node now reads a field at a time, so a path that walks two
  of a resource's elements parses those two; asking for the whole table (`fhir-fields`) read
  them all.
- **`xml` is loaded when the unit table is first read** (ucum.rkt: `lazy-require`; the essence
  file is XML), and **brag's parser of the grammar when a text first needs it** (parser/parse.rkt:
  `g:parse-to-datum` through `lazy-require` — descent reads every text without a mistake in it,
  so a process that only evaluates correct expressions never loads brag's tables: about 45 ms
  of its first answer). `lazy-require` names its module as a runtime path, so a standalone build
  still carries both.

## subsumes() and subsumedBy() (2026-11-26)
From the terminology parity pass (the main repo's CLAUDE.md, "Terminology held to HL7's suite").
FHIR's `subsumes(code)`/`subsumedBy(code)` are functions (functions.rkt `subsumption`): over the
Codings of a Coding or CodeableConcept input and argument, pairs of one code system are asked of
the `%terminologies` service's new `subsumes` closure (`system a b [version] -> outcome | #f`);
true when a pair is `equivalent` or `subsumes` (`subsumed-by`), empty when either side is empty or
a pair cannot be decided and none says true, false otherwise; codings of different systems only
are an execution error ("subsumption is not defined"), as FHIR's definition says. `tx-service`
gained that fourth field as an OPTIONAL constructor argument (terminology.rkt: the struct is
`tx-service*`, `tx-service` a procedure of three or four arguments), so a three-closure handle
still builds and answers `subsumes()` with the same kind of error as no service.
`tests/subsumes-test.rkt` loads fhir-tx by name over a small hierarchy. Floors unchanged: R5
1044/1044, R4 932/934.

## FHIRPath 3.0.0's language (2026-11-26)
hl7.org was reachable from the session for once: FHIRPath 3.0.0 (http://hl7.org/fhirpath/, the
current release) is the language now. Its grammar is vendored as tests/vendor/fhirpath.g4
(SOURCE.txt; it was N1's) and differs from N1 in exactly these, each ported to grammar.rkt (the
definition), descent.rkt (held to it), ast.rkt, eval.rkt, analyze.rkt and print.rkt:
- **Long literals** `42L` (lexer `LONG` -> `long-lit`; an fp-long). Arithmetic followed: a Long
  with an Integer or a Long is a Long, past 64 bits empty, `/` a Decimal (operators.rkt
  `long-arith`); it was Decimal, and unary minus refused a Long.
- **sort() keys with `asc`/`desc`** (`sort-call`, `sort-key`; `desc` lowers to `fp-desc`, `asc` to
  the key itself; keys-cmp reads it, and still `-key`). `sort`, `asc`, `desc` are keywords that
  are also names; one difference of form from the g4: `sort` is a member's name only, not any
  identifier, so no text reads two ways in brag (the g4 relies on ANTLR's order). `5 desc` is
  the old ambiguity (a number with a keyword as its unit), left to brag like `5 is`.
- **Instance selectors** `Type { element: value, … }`, `Type { : }` (`fp-new`; selector.rkt): a
  FHIR type of the tower (unqualified, or `FHIR.`), a primitive from its `value` by the registry's
  constructor, or System.Quantity; a choice element takes the member its value's type names; the
  object is FHIR JSON read by the strict reader, so an element the type lacks, a bad value or
  several values for an element of one is an execution error; an empty value adds nothing; an
  empty input answers empty and several items are an error, as the text says. The static pass
  checks the element values and types the result.
- `\"` as a string escape was already read.
`tests/fhirpath3-test.rkt` holds the specification's own examples of the three; the descent test
generates them too (0 disagreements over every corpus). FHIRPath 3.0.0's test archive is a subset of
the vendored suites (682 of 935) and not well-formed XML, so it is not vendored. fml's walker
(`fp-parts`, `fp-map`) knows the two nodes: a StructureMap's FHIRPath (JSON) is read by this
parser, while a `.map` text's FHIRPath is fml's own grammar's (N1's, as FHIR R5's mapping language
cites it). Floors unchanged: R5 1044/1044, R4 932/934, UCUM 573/573; tests 489 -> 528.

## duration(), difference(), pathname() (2026-11-26)
FHIRPath 3.0.0's Date and Time Interval Functions and `pathname()` (functions.rkt; the
specification's examples in `tests/fhirpath3-test.rkt`). `duration(value, precision)` counts whole
calendar periods from the input to the value (`whole-periods`: a year or month not complete until
the rest of the date and time is reached), `difference(value, precision)` the boundaries crossed
(`boundaries`; weeks start on Sunday: the day number plus one over seven); both negative when the
input is after the value, empty when either side is empty or less precise than asked (a
millisecond needs a fraction), an error for two kinds or a precision the kind does not take; hour
and finer compare instants, zones normalized (`instant-ms`). `pathname([short])` finds each item
by identity from `%rootResource` (`path-to`): every step indexed, a choice element by its base
name (`element-name-of`, navigate.rkt), with `short` no indexer on an element that is no list in
the resource; a value computed, not navigated to, has no path and is left out. temporal-ops.rkt
exports `ymd->jdn` and `frac->ms`. Floors unchanged.

## UCUM's tables read when compiled (2026-11-27)
The first unit a process checked parsed `ucum/ucum-essence.xml` (200 KB) and loaded the XML library:
90 ms of the first validation that met a Quantity. `ucum/essence.rkt` (`essence-of`) reads the
essence into plain data (prefixes, base units, units, names; a code stated twice keeps its last
statement, as the tables filled in document order did), and `ucum.rkt`'s `essence-literal` macro
calls it when ucum.rkt is COMPILED (`register-external-file`, so an edit to the XML recompiles it);
`load-essence!` fills the tables from that datum. Held to: the five tables, dumped by the old module
(beside the new one) and the new, `equal?`; UCUM 573/573; the module's tests. The runtime no longer
reads the XML, so a standalone build need not carry it.

## Where HL7's engine reads an expression otherwise: `reference-notes.rkt` (2026-11-30)
From fhir-examples' value experiment N (a new guide written by an agent, judged by HL7's
validator): a guide's invariants are evaluated, nearly everywhere, by HL7's Java engine, and
where it departs from the specification an expression that is right, and holds here, fails there.
`reference-notes : string -> (listof string)` says so of an expression's text, for whoever writes
the invariant (fsh reports the notes at the rule that applies it). Two rules, each MEASURED
against the validator jar's own engine through fhir-examples' `FhirPathReference.java`, and the
table is short on purpose:
- **`toDate()`, `toTime()`**: the reference has neither (H found it); a constraint that calls one
  is reported as failed for every record.
- **A negative number that `and`, `or`, `xor` or `implies` follows** in the same bracket:
  `value.value >= -0.3 and value.value <= 1.0` is false there for −0.1 (each comparison alone is
  true), `-1 < 1 and true` raises ("left and right operand have incompatible or invalid types
  (integer, boolean)"), `(x >= -0.3) and y` and `y and x >= -0.3` are read rightly. All four
  agents that wrote a range with a negative bound in FSH wrote it the first way.
The rules read the text with its string literals blanked (`without-strings`), not the AST: a
bracket is what the second rule turns on, and the AST does not keep it. Also measured there, and
not rules: a primitive's `value` is its text in the reference (`valueQuantity.value.value > 0`
raises "Unable to compare values of type string and integer"; here it is empty), and a text
function asked of a value that is no text answers nothing there (here an execution error, as
the specification says). fhir-validation now counts both as "not met" for a guide's own
constraint, which is what the reference's validator reports. Tests 528 -> 572 (the module's own).

**A third rule: a backslash that begins no escape** (2026-12-01; fhir-examples' experiment N2, its
rerun). The specification drops a backslash in a string that begins none of its escapes
(`'\.'` is the text `.`, and so it is here); HL7's engine refuses the expression ("Unknown
FHIRPath character escape \."), and its validator then fails the constraint for every record:
one lineage of sixteen wrote `matches('…(\.[0-9]+)?…')` and lost 366 of 605 records with no word
from this toolkit. `escape-notes` / `unknown-escapes` (reference-notes.rkt) read the string
literals of the text; fsh reports the note at the `obeys` rule. Tests 572 -> 578.

## `--r6` (2026-12-02)
`raco fhirpath '<expr>' resource.json --r6` reads the resource by R6's types (`fhir/r6/types`, the
fourth ballot); the engine already evaluated over whichever types a program had loaded, the
command line offered only `--r4` and `--r5` (`version-types`, cli.rkt). `tests/cli-test.rkt` reads
one MedicationRequest element under each of the three (R4's `medicationCodeableConcept`, R5's and
R6's `medication.concept`) and checks the other version's element is no element. HL7 publishes its
FHIRPath suite for R4 and R5: those stay the two versions the suites hold. Tests 572 -> 579.

## A workspace's own release (2026-12-02)
`workspace.rkt` loads the types of the workspace's FHIR release (`workspace-types-module`, the
foundation's fhir/lang/workspace: R4, R5, or R6 for `fhirVersion: 6.0.0-ballot4`); it chose between
R4 and R5. The fhir repository's `fhir-mcp/tests/r6-workspace-test.rkt` asks an R6 workspace a
FHIRPath question.


## `--fhir-version`, as every command takes it (2026-12-02)
`raco fhirpath '<expr>' resource.json --fhir-version 4.0.1|5.0.0|6.0.0-ballot4` (also `6.0.0`, `R4`
…: the foundation's `fhir/release` reads it; `--r4`, `--r5`, `--r6` stay as short forms). A version
the toolkit does not read is one line, exit 2. `evaluate` takes any such text. `tests/cli-test.rkt`.

## Two evaluators, a staged entry, a cache at each step (2026-12-06; `EXPERIMENTS.md`)
The owner: "Using some programming language techniques to make fhirpath more efficient would be
high leverage. Would impact many of the languages that build on it". `EXPERIMENTS.md` is the
research log (hypothesis, benchmark, result, kept or not — as cql's); in short:
- **Measured first**: a short path (`Patient.gender`) cost ~0.8 µs through `eval-fhirpath`, the
  evaluation itself ~180 ns. The rest was the entry: a contracted keyword `make-env` (244 ns),
  `eval-fhirpath`'s keyword contract and the static verdict looked up again (~200 ns), a consumer's
  `with-handlers` (~180 ns). Most published expressions are that short.
- **eval.rkt holds two evaluators, one semantics** (as cql's interp.rkt): `walk` (`fp-eval/tree`)
  is the tree walker and the reference; `compile-fp`/`compile-node` is the same recursion with each
  clause answering a `(coll env -> coll)` closure, kept per AST node in an ephemeron table that is
  emptied when `type-registry-generation` moves. `fp-eval` runs the compiled form
  (`FHIRPATH_EVALUATOR=tree` for a process; `=ir-tree` and `=ir-closure` run every entry through
  the Core IR's back ends instead: "FHIRPath through the Core IR", below). Literals are computed ahead unless computing one
  raises; a call's function and arity are found once (`function-applier` in functions.rkt; an
  invalid call still raises when it RUNS); `union-branch` is applied when a union is compiled.
- **`fhirpath-procedure : ast ['strict|'lenient|#f] -> (roots [externals] -> items)`** is the
  entry for a consumer that asks one expression of many inputs: the compiled form, and the static
  pass's verdict per root type (the last type that passed is one pair; another type asks `analyze`,
  which remembers), are paid when it is made; the environment is built with no contract. It
  answers exactly what `eval-fhirpath` does (the tests hold it to that). `eval-fhirpath` itself is
  the same thing without the keeping.
- **`navigator : name -> (coll -> coll)`** (navigate.rkt) is a path step with an inline cache: it
  asks the node for the field; for a node type that LACKS the name it keeps a Plan — `'self` (the
  name is the type or an ancestor: a path's head), `'foreign` (another resource type: the error),
  or the choice members to read — as one pair replaced whole. Held to `navigate` in its test.
- **Held**: `tests/evaluator-test.rkt` (R4) and `tests/evaluator-r5-test.rkt`, through
  `tests/evaluator-harness.rkt` over `tests/material.rkt`: the walker against the compiled
  evaluator, a fresh procedure, the same procedure again and `eval-fhirpath` — 17,727 outcomes
  (both suites strict and lenient, every R4 core and US Core search parameter and constraint over
  US Core's examples, expressions over several inputs), 0 differ. A planted slip in the step cache
  (the first choice member only) fails four groups. Floors unchanged: R5 1044/1044, R4 932/934,
  UCUM 573/573; tests 579 -> 637.
- **Measured** (`tests/bench.rkt`: search / constraints / suite, µs an evaluation, arms switched in
  one build with `FHIRPATH_EVALUATOR=tree` and `FHIRPATH_EXPERIMENT_OFF=PROCEDURE,STEP_CACHE`):
  walker with the old entry 0.95 / 2.2 / 2.8; compiled 0.83 / 1.87 / 2.8; with the procedure 0.65 /
  1.4 / 2.2; with the step cache 0.49 / 1.1–1.4 / 2.2–2.7. Consumers, each moved onto the
  procedure in its own repository: index extraction 131 -> 87 µs a resource, a view 32 -> 24 µs a
  resource, a map run 475 -> 355 µs, validation unchanged (FHIRPath is not among its costs).
- **The lesson for callers**: the verdicts and the compiled forms are remembered by the AST's
  IDENTITY. A caller that rewrites an expression into a new AST at every evaluation (fml did, to
  turn rule variables into externals) pays the check and the compiler every time — with the
  compiled evaluator alone a map run got 10% SLOWER. Keep the rewritten AST (fml's `readied`).
- eval.rkt still requires the engine's modules through their `unchecked` submodules
  (contracts-test); `fp-eval/tree` and `fp-eval/compiled` are exported for the tests.

## Second pass: what an expression needs; children in one walk (2026-12-06; `EXPERIMENTS.md`)
The owner: "I want to do another pass". Measured first: two thirds of the search workload's
evaluations select nothing, `children()`/`descendants()` were two fifths of the constraint
workload, and the consumers' remaining costs were mostly not FHIRPath's.
- **`needs.rkt`** (`fhirpath/needs`: `fhirpath-needs : ast type -> Need`, `need-met? : Need json ->
  boolean`). Strictness analysis: a path step, an indexer, a type test, a union and the functions
  that keep nothing as nothing (`strict-call?`: first, last, tail, single, distinct, resolve,
  children, descendants, where, select, repeat, extension of a literal, skip/take of a literal,
  ofType/as of a known type) answer nothing of nothing, so an expression built of them alone is
  empty when the element it starts from is. A Need is #f (nothing said: evaluate) or the JSON keys
  one of which the resource must hold: `name`, `_name`; a choice element's members, narrowed by a
  type test straight after it (`of-type`, `member-may-be?`: `value.ofType(Quantity)` needs
  `valueQuantity`, `onset.ofType(Quantity)` needs `onsetAge` — by `fhir-ancestors-strict`, as
  ofType itself decides; a System type narrows nothing). The first step follows navigate.rkt's
  `absent-plan` (now exported with `defined-names`): the type's own name or an ancestor's is the
  resource, another resource type's name has no Need (it raises). The LAW — an expression with a
  Need answers no item, and raises nothing, in a resource whose JSON holds none of the keys — is
  held by the tree walker (`tests/evaluator-harness.rkt` `check-needs`, from evaluator-test.rkt)
  over every search branch and example as published (5,915 decided of 10,413; the floor is 5,800)
  and over each example read again with the Need's keys taken out (3,660): 0 answer something.
  `need-met?` is provided WITHOUT a contract (the wrapper cost 0.2 µs a call, a third of what the
  question saves). `FHIRPATH_EXPERIMENT_OFF=NEEDS` says nothing of any expression.
- **`node-children`** is one walk of the type's names in definition order with an early stop;
  `node-children/definition` is the old form and the module's test holds the two equal over every
  node of `tests/inputs` and constructed ones (fields the type lacks, an empty list, an unknown type).
- **tests/bench.rkt** times by CPU time outside collection (`cpu`: wall time moved by a third
  between two runs of one build) and its search workload skips as a store does.
- Measured (three alternations in one build): search 0.52 -> 0.30 µs an evaluation; constraints
  1.14-1.26 -> 0.97-1.02. fhir-server's index extraction 89-93 -> 74-75 µs a resource. Floors
  unchanged: R5 1044/1044, R4 932/934, UCUM 573/573; tests 637 -> 1,563 (navigate's walk over the
  inputs and the Need's cases are most of them).
- Lessons: (1) a profile of the CONSUMER is where to look once the engine's own bench is flat —
  fml's run was two fifths the foundation's `full-field-specs`, rebuilt for every element written,
  and a tenth its own table of externals (fml's CLAUDE.md); (2) time by CPU on this machine, and
  alternate the arms; a single pair of wall-clock runs showed the skip as a LOSS.


## The parser that runs is written by hand; the brag grammar publishes what it reads (2026-12-07)
The owner, of sql-on-fhir and then of every language: "I want the actual parse to be based on the
hand written one for performance. Antlr and brag are means as ways to publish the grammar and
should be shown as equivalent to the faster parser". descent.rkt only ACCEPTED: a text with a
mistake, and the `5 is` form, went to brag, whose error was the one reported. Now:
- **descent.rkt is the parser** (`descend-program : tokens -> (listof AST) | Refused`): on a token
  no expression could hold where it stands it answers `(refused at)` — the token's index, the
  number of tokens when the text ends too soon — and parse.rkt's `refusal` makes the diagnostic
  from that token with the foundation's `refusal-diagnostic` (the words `exn->diagnostic` made of
  brag's error). It never goes back: one token ahead chooses, and an instance selector's
  `Type.Name {` is looked for ahead. parse.rkt requires no grammar; its `grammar` submodule
  (`brag-program`, `brag-refused-at`, `real-tokens-of`), for the test, is the only place that
  does. `parse-fhirpath-program/brag` is gone.
- **A number's unit is never a word that is an operator** (grammar.rkt: `unit : IDENTIFIER |
  STRING`; it was `identifier | STRING`). The g4's unit is the calendar words or a string; the port
  let ANY name be a unit, keywords too, so `5 is …`, `5 in …`, `x.sort(5 desc)` read two ways, and
  brag's choice between them followed no rule of the grammar (it is whichever of its parallel
  attempts finishes first: in `x.sort(5 is in desc)` it took the type test, in `5 in + 3` the
  unit). BEHAVIOUR, the only texts read differently: `5 is` and `5 desc` alone are refused (they
  were quantities in a unit named `is`, `desc`), `x.sort(5 desc)` sorts by 5 downwards (it sorted
  by the quantity `5 'desc'`), `5 in + 3` is `5 in (+3)`. No published expression holds one (the
  suites and the 2,326 package expressions are read as they were).
- **Messages**: where the text ends too soon is now exact — brag names the last token both when
  it cannot stand and when more is needed, and the old probe (a copy of the last token appended)
  guessed: `x is`, `a |`, `( ( a )` were "unexpected …" and are "the expression ends after …". A
  literal that is no text is quoted as written (`unexpected long `7L``; it was the Racket struct),
  `|` without a backslash.
- **Held** (`tests/descent-test.rkt`): the parser brag builds from grammar.rkt gives the same AST
  or refuses at the same token (`brag-refused-at`: more is needed exactly when SOME token put
  after the last moves brag's error past it or makes a sentence) over 41,684 texts: the HL7
  suites (1,042), the packages' expressions (2,326), 3,000 generated expressions and each with one
  token changed, 3,000 token soups, 7,078 texts of a number and the words that are operators and
  names, every sequence of one or two tokens of the 49 kinds, every sequence of three of 28. And
  in a fresh namespace, reading right and wrong texts leaves grammar.rkt undeclared. Two slips
  planted in descent.rkt (`mod`'s operands swapped; a call with no arguments refused) fail it in
  five groups. The test takes 2.5 minutes (brag is asked up to fifty times of a refused text).
- **Measured** (one machine, three runs): 3,390 short texts, 3,271 of them refused: 1,550-1,990 ms
  -> 150-170 ms; a text that is FHIRPath was already read by descent.
Floors unchanged: R5 1044/1044, R4 932/934, UCUM 573/573; tests 1,563 -> 1,581.

## HL7's grammar given to ANTLR; the tokenizer written by hand (2026-12-07)
The owner's rule again ("Antlr and brag are means as ways to publish the grammar and should be
shown as equivalent to the faster parser"), taken one step further: the brag port was equal to
HL7's own fhirpath.g4 only by reading, and the tokenizer was br-parser-tools' generated lexer.
- **`tests/antlr-test.rkt`** (where `FHIRPATH_ANTLR` names antlr-4.13.2-complete.jar and java and
  javac are there; else it says so and checks nothing; the docs workflow fetches the jar from
  Maven Central, pinned by SHA-256, and runs it): tests/vendor/fhirpath.g4, UNCHANGED (its start
  rule `entireExpression` already ends in EOF), given to the ANTLR tool with `-Werror` (no error,
  no warning); `tests/antlr/Check.java` only runs the generated lexer and parser and prints the
  tokens, the first lex error's character, the first syntax error's token and the tree. In
  Racket: ANTLR's lexer must cut each text into the tokens the tokenizer makes, or stop at the
  same character; its parser must read a text exactly when `descend-program` does, its tree
  turned into this package's AST rule by rule (`antlr->ast`) must BE the AST the parser gives,
  and a refused text must be refused at the same token. Over 156,190 texts (36 s): the same on
  148,165 (12,696 read and nested alike — every suite and package expression among them —,
  66,839 refused at the same token, 68,630 stopped at the same character); 8,025 in three named
  classes and none under no class: `;` (this parser's program form) 3,216; a calendar word as a
  name, which the g4's `identifier` does not list (`Patient.day`), 4,806 (1,947 read here, 2,859
  refused here further on); a `\uXXXX` naming half a surrogate pair, a token of the g4's and no
  character a Racket string holds, 3. The 8,022 texts of the first two classes are asked again
  of a copy of the g4 with exactly those two departures written in (`with-departures`, in a
  temporary directory: `(';' expression)*` before EOF, the two calendar rules added to
  `identifier`): 2,100 read alike, 5,712 refused at the same token, 210 stopped alike, none left.
  No suite or package expression uses a calendar word as a name: the departure is kept because
  it is older than this work and changes nothing published (the owner may drop it).
- **What ANTLR showed, fixed in descent.rkt and grammar.rkt together** (the departures were
  this parser's and brag's; no published text depended on one):
  - after a type test what follows applies to the test: the g4's type test has a TYPE on its
    right, so an invocation, an indexer, a multiplication or an addition after `a is T` takes the
    whole test as its left operand (`a is T.exists()`, `a as T[0]`, `a is T * 2 + 1` is
    `((a is T) * 2) + 1`); a `.name` after a type's name goes on with the name unless a `(`
    follows it (the g4 reads `a is T.x` two ways and ANTLR takes the longer name). grammar.rkt
    `typed-tails`/`typed-first`, ast.rkt `fold-typed`. These texts were refused;
  - a sign's operand may be signed again (`- -a`, `+-1`); it was refused at the second sign;
  - an external constant is the PARSER's: `%` a mark, then an identifier or a STRING, white
    space and comments allowed between (`% x`, `%\n\`us-zip\``); `%div`, `%true` are refused (no
    identifier); a delimited name's escapes are read (`%\`a\nb\`` is `a` newline `b`: it kept
    the backslash);
  - `sort` is a name wherever the g4's identifier stands but a function's name (`x is sort`,
    `sort { … }`, `% sort`): it was a member's name only;
  - the calendar words are tokens of their own and a quantity's unit is one of them or a STRING
    (`unit : calendar-word | STRING`); `check-bare-units!` is gone: the parser refuses `5 mg` at
    `mg` and parse.rkt's `bare-unit` says it as before;
  - lexical (each as ANTLR's lexer cuts it): a name is ASCII letters, digits and `_` (`café`,
    `٣` are no tokens — `٣` was read as the literal `false`); white space is space, tab, `\r`,
    `\n` (`\f` is no token); a `//` comment ends at `\r` too; a string or delimited name that no
    plain quote ends ends at its last escaped one (the g4's `'(ESC | .)*?'` as ANTLR reads it:
    `'a\'` is the string `a\`); `\u` without four hexadecimal digits is `u` (`'C:\users'` reads;
    it was refused); two `\uXXXX` that are a surrogate pair are their one character.
  print.rkt follows: a type test that is an arithmetic operator's right operand or a sign's
  operand keeps its parentheses (`1 + (a is T)` printed bare re-read as `(1 + a) is T`), and an
  external constant's name that is no identifier is printed in backticks (`%a b` was printed).
- **The tokenizer** (`parser/lexer.rkt`, `tokenize : String -> (listof Token)`) scans the string
  a character at a time, `substring` once a token; a Token is `parser/token.rkt`'s `tok` (type,
  value, offset, line, column, span), so reading an expression declares neither brag/support nor
  br-parser-tools. The old lexer is `parser/lexer-rules.rkt`, the published token rules (made to
  follow the g4's as above), loaded by tests alone. **`tests/lexer-test.rkt`**: the same tokens
  (type, value, line, column, position, span; a port's counting — `\r\n` one position, a tab to
  the next multiple of 8) or the same lex error word for word at the same place, over
  `tests/corpus.rkt`'s texts — the parser's corpus, 61 written for the tokenizer, EVERY string of
  up to four characters of a 29-character alphabet (732,540) and 17,401 pieces of tokens run
  together: 806,019 texts, 0 differ, 25 s. And in a fresh namespace, reading right and wrong
  texts leaves lexer-rules.rkt, br-parser-tools/lex and brag/support undeclared.
- **`tests/corpus.rkt`** is the one list of texts the three tests share (descent-test's builders
  moved there, with two groups added: 9,988 texts of a type test and what follows it, 7,091 of a
  number and the words that are operators and names). descent-test: 55,965 texts, 0
  disagreements (it was 41,684).
- **Every text read differently** (the parser at cb8b8d4 against this one, both through
  `parse-fhirpath-program`, over the 804,358 distinct corpus texts): 719,745 the same answer;
  3,417 now read (the forms above: a sign before a sign, what follows a type test, `sort` as a
  name, `%` and a name apart, a text ended by an escaped quote, a `//` comment ended by `\r`,
  `\u` without hex); 10,153 now refused (10,120 hold a character that is not ASCII, 26 a form
  feed, 5 a `//` comment ended by `\r` that now lets a mistake after it be seen, 2 `%div` and
  `%true`); 1 read otherwise (`%\`a\nb\``); 71,042 refused both ways, 65,620 at another place (an
  earlier one: mostly a non-ASCII character or a `%` once a lex error at the `%` and now a
  parse error before it, or a word after a number refused at the word) and 5,422 at the same
  place in other words ("unexpected `hour`" for "unexpected identifier `hour`"; "the expression
  ends after `sort`" where the type name could go on). Not one suite or package expression is
  among the differences.
- **Measured** (one machine, the parser at cb8b8d4 against this one alternately, compiled
  first): the 1,038 distinct suite expressions both read, the least of 15, tokenizing 12.3-16.1
  -> 0.71-0.79 ms and text to AST 19-36 -> 2.3-2.5 ms; the packages' 2,326, 43-47 -> 2.9-3.2 ms
  and 59-68 -> 5.6-6.3 ms. A new process: loading parse.rkt 103-123 -> 55-76 ms, the first parse
  of the suites' 1,986 texts 84-109 -> 7-11 ms and of the packages' 55,361 1.8-2.1 s -> 0.20-0.28
  s. The whole corpus, nine texts in ten wrong: tokenizing 7.4-7.8 -> 3.6-3.7 s, parsing 11.0-12.5
  -> 6.2-6.5 s (what is left there is making each diagnostic).
- Planted slips: `_` no letter in the tokenizer fails lexer-test (5 of its 14 checks, 64,632
  texts differ) and antlr-test (3 of 12, 8,646 texts under no class); a type test's `+` taking a
  unary operand fails descent-test (2 of 19, 106 disagreements) and antlr-test (3 of 12, 106
  nested otherwise). Restored.
Floors: R5 1044/1044, R4 932/934, UCUM 573/573, SearchParameters 26 refused of 1980; tests
1,581 -> 1,655 (`raco test .` 5 min 16 s). Over the changed lowering and printer, unchanged:
fml's `--tck` (every floor of its CLAUDE.md), sql-on-fhir 144/144, fhir-validation's IG
validation (330 clean) and IG FHIRPath (6,082 invariant checks, 2 dom-3 errors; 1,330 search),
fsh's reference-notes test. Left: a diagnostic costs more than a parse (the corpus's time is
refusals); the surrogate class stays (a Racket string has no half of a pair).

## FHIRPath through the Core IR (2026-12-10; the fhir repository's `docs/core-ir.md`, phases 0 and 1)
The owner: the languages should compile, not only be interpreted, with a back end that can be
swapped. The foundation now holds the IR (`fhir/ir/*`: the level `core`, its verifier, a slot pass,
the catalogue of operations with traits, the back-end interface, an Input protocol, fasl, the
differential harness); FHIRPath is the first language through it.
- **`ir/lower.rkt`**: the AST to `core`, then `fhir/ir/address`. An expression is an
  expr-program over FHIRPath's four registers (`$focus`, `$this`, `$index`, `$total`); a path
  step is `(step-field k many?)` or `(step-choice n T keys)` where the focus's type is known (the
  root's, carried through steps, ofType/as, the subject-keeping functions and into loop bodies),
  else `(step-dyn n)`; where/select/all/exists(c)/repeat/repeatAll are `ir-each` forms binding
  `$this`; sort and aggregate their forms; iif/coalesce/defineVariable/trace/and/or lazy calls;
  an eager function `(call fp.<f> s (let () arg) …)` (each argument a scope of its own); a `|`
  operand rewritten by `union-branch`; a type specifier read once into a literal (ofType/is/as
  take it as `(lit T)`, #f when the argument is none); a call the language refuses (no such
  function, a wrong arity, an unknown variable, `desc` outside sort) `(call fp.fail s kind msg)`,
  so it raises when and as the evaluators do. Lowering never raises. The AST carries no
  positions, so every Loc is #f.
- **`ir/catalogue.rkt`**: an entry per function (124, `fp.<name>`, operands subject first: arity
  min+1..max+1), per binary operator (21, `fp.op.<op>`; and/or lazy, implies eager as the
  evaluators have it), and `fp.op.neg/pos/index/is/as`, `fp.is-true` (the truth test every loop
  and `if` asks: no host boolean), `fp.fail`. Traits (propagation, cardinality, causes of raising,
  order, monoids) are tables; a test holds them to needs.rkt's `strict-call?` (its 14 functions
  all propagate an empty subject; the traits say so of 98). Implementations: functions.rkt's own
  procedures, the same for both back ends — eager `(Env Coll …) -> Coll`, lazy `(operands focus
  env ev) -> Coll` with `ev` the back end's evaluator (a node or a closure, opaque to them).
  functions.rkt's type functions read their type through cores (`of-type-core` …) and `sort`'s
  keys through `keys-cmp/dirs`; nothing an implementation sees is a FHIRPath AST.
- **`ir/tree.rkt`** (`ir-tree`, the reference: a match per form) and **`ir/closure.rkt`**
  (`ir-closure`: the same recursion staged — every clause does the program's work when compiling,
  the closure only the data's; kept per IR node, emptied when the registry moves; a variable
  compiled to its register, no name lookup; a named `let` is not supported there and runs on
  ir-tree). `ir/input.rkt` is the `fhir-node` Input protocol (steps made once per Step: navigate's
  `navigator`; a choice step guarded by the node's type, else the dynamic step). `runtime.rkt`
  holds what all four evaluators share (literals, the type operators, the indexer, selectors:
  moved out of eval.rkt unchanged). `ir.rkt` caches a lowered program per AST and type, and a
  back end's direct entry per program; registers both back ends (ir-tree the reference).
- **eval.rkt**: `FHIRPATH_EVALUATOR=ir-tree|ir-closure` routes `fp-eval` (type unknown),
  `eval-fhirpath` and `fhirpath-procedure` (the root's type) through ir.rkt; a procedure keeps its
  entry per root type (a single slot over a hash: an expression of a base type meets many types).
  `fp-eval/ir` and `fhirpath-procedure/evaluator` are exported for the tests. The default is the
  closure compiler, unchanged.
- **Held**: `tests/evaluator-test.rkt` and `-r5-test.rkt` run 11 arms through `fhir/ir/harness`
  (tree compiled procedure procedure-again eval-fhirpath ir-tree ir-closure ir-tree-procedure
  ir-closure-procedure ir-closure-procedure-again ir-closure-sink, the last through
  fhir/ir/backend's generic route), every lowered program verified `#:addressed? #t`: 17,727
  jobs, 0 differ. HL7's suites under each IR back end: R5 1044/1044, R4 932/934, UCUM 573/573.
  where's ternary partition (`check-tlp`: X.where(p), X.where(p.not()), X.where(p.empty()) hold
  X's items once each, in order) over a third of the search collections, five tests, three
  evaluators: 52,065 hold. A planted slip (ir-closure's filter keeping what the test rejects)
  put 1,916 (case, arm) differences in the harness and took R5 to 1036/1044 under ir-closure.
  sql-on-fhir (1,814), fml (579) and the validator's validate-test (204) pass under
  `FHIRPATH_EVALUATOR=ir-closure` as by default.
- **Measured** (`tests/bench.rkt`, which now prints the least round too; 25 rounds, five
  alternations; least µs an evaluation): search compiled 0.211, ir-closure 0.221, ir-tree 0.269;
  constraints 0.745, 0.745, 1.198; suite 1.557, 1.504, 2.041. In one process, alternating six
  times, the search workload 1.72 against 1.70 ms a pass. The first cut was 25% slower on search:
  each call looked its entry up by type through ir.rkt's tables (a per-procedure slot fixed it).
- Floors unchanged: R5 1044/1044, R4 932/934, UCUM 573/573, SearchParameters 26 refused; tests
  1,655 -> 2,167.
- Left for phase 2: the passes (types, choice resolution beyond the root's type, Needs as a pass,
  constant folding, dead branches) each with its differential test; the traits are stated by
  table, not yet checked against each function's behaviour beyond the strict-call? agreement;
  `ir-closure` keeps no named bindings.

## The lowering made correct and safe (2026-12-10; the fhir repository's `docs/core-ir.md`, phase 1b)
The owner: "I want to iterate on improving the quality of the conversion into the intermediate
representation using ideas from pl research where appropriate and high value. Focus on correctness
and safety." An optimizer comes next. This pass is what it will stand on: every fact it may trust
is CHECKED now. No optimization was written.
- **The traits are a specification, tested** (`tests/traits-test.rkt`, QuickCheck style; 8 s).
  For every catalogue entry and every trait it declares, a property over operands drawn from the
  material (150 items of 60 kinds: FHIR nodes, System values, edge literals) and from the
  verifier's literal-operand domain: empty propagation (when the other operands are within their
  cardinality — the foundation now says so: `{} + (1 | 2)` raises), cardinality, the causes of
  raising (each a predicate; a host error is never one), order-insensitivity, monoids (unit,
  absorbing, associativity, commutativity, the fold split anywhere), purity. The first run found
  11,609 violations. Every claim found wrong was NARROWED in `ir/catalogue.rkt` (its tables say
  which and why): propagation false for 23 functions and for `as`; argument cardinality `one`
  had been claimed of every argument (wrong for lazy projections and branches, set operations,
  and six functions that read the first item of several); `=` `!=` `~` `!~` `in` `contains`
  `union` `&` `and` `or` given their real operand shapes; 18 entries order-sensitive that were
  not marked so (those that read the first of several items where the specification asks for an
  error; min max distinct union intersect repeat comparable, which keep the first of equal items
  `0` and `0.0`; `=` `!=` `&` `t[i]`); min and max not commutative; defineVariable not pure (a new
  foundation effect, `binds`). The causes are a named table (`causes`). One defect of the engine:
  `conformsTo('')` crashed the host (`last` of an empty list), fixed in functions.rkt. 0
  violations at 60 samples a property, and at 600. Ten planted wrong traits each fail it.
- **The truth rule, explicit** (fhir/ir/ast): a test — an `ir-if`'s, a filter/all/exists body — is
  `(call fp.is-true c)`, and fp.is-true is called nowhere else. FHIRPath declares it as data
  (`fhirpath-dialect`: its truth op, and the operands that must be literals: a type test's
  specifier, fp.fail's kind and message). `fp.is-true` keeps answering a host boolean (a Truth):
  answering `[true]` would move the coercion into the back end, which the research's rule forbids.
- **A stronger verifier** (fhir/ir/check): `#:dialect` (the truth rule, literal operands),
  `#:backend` (every op implemented; `tree-supports?`/`closure-supports?` answer from it),
  `#:step-check` (fhir/ir/schema-check holds a `step-field` — which now names the type it was
  resolved against, IR version 2 — and a `step-choice` to the registered schemas, worked out
  again, not asked of the lowering). ir.rkt's `lowered` verifies every program it makes and
  refuses one that does not (a fault of the lowering, never of the expression).
- **The erasure law** (translation validation): the harness's arms `ir-tree-erased` and
  `ir-closure-erased` lower with no root type. 13 arms, 20,008 jobs, 0 differ.
- **The types a lowering claims, held to what reaches them** (`check-step-types` in
  tests/evaluator-harness.rkt). The erasure law shows a wrong type costs no answer TODAY: a
  step-field navigates by name whatever it meets, a step-choice is guarded by the item's own type.
  An optimizer that trusts a type would not be so forgiving. So each typed lowering is run by
  ir-tree with a guard before every resolved step, and every item that reaches a step must be a
  node of its type or of a type built on it. 0 violations over the R4 and R5 suites, the search
  parameters, the multi-base expressions, the constraints and the generated expressions (44,873
  guarded steps in the default run; 60,814 to 61,070 in each one-off run of 40,000). Mutants
  that type a result wrongly were claimed equivalent at first; this check kills them.
- **Generated expressions** (`tests/generated-test.rkt`, Csmith style; 5,000 a run, 3 s):
  well-scoped, mostly well-typed ASTs over US Core's examples (paths from the schemas, steps after
  calls, every function at its arity, every literal kind and one that is no date, loops, folds,
  sorts, iif, defineVariable, unions rooted at resource types, operators), printed and parsed back,
  run on 10 arms with no static pass, lenient and strict, typed and erased programs verified; a
  difference is shrunk (fhir/ir/harness `shrink`, delta debugging's greedy half: an AST node
  replaced by a part or a smaller literal, then the resource's elements dropped). Beside them 23
  written expressions for what generation reaches too seldom ($index in a fold, the error rule
  behind a short circuit, a step after a call that changes the type). One-off: 120,000 generated
  over three seeds, 0 differ, 0 unverified.
- **Errors are compared with their kind**: the harness's outcome is the message and, for a
  FHIRPath error, its `exn:fp-kind` ('semantic, 'execution). Callers read the kind; a back end
  that raised the right words with the wrong kind passed before.
- **Totality** (`tests/lower-test.rkt`): every node kind parser/ast.rkt exports (read from its
  exports, so a new kind fails here), literal kind, operator and function has its own clause; the
  9,716 distinct ASTs of tests/corpus.rkt's 112,177 texts, lowered with no type and with three:
  none raises, all verify, twice the same, the same after fasl. The IR printer has no reader (its
  text drops what people need not read), so the round trip is fasl's.
- **Mutation analysis** (`tests/mutation.rkt`, not run by `raco test`; about 40 s a mutant): 45
  mutants of ir/lower.rkt, tree.rkt, closure.rkt, input.rkt and catalogue.rkt, each applied alone
  in a copy that shadows the package through PLTCOLLECTS. Before (the tests/ files as phase 1
  committed them, read with git; this pass's verifier already in ir.rkt): 31 of 45 killed (69%).
  After: 45 of 45; 41 of them by a test of behaviour under tests/, the other four (an ir-if, a
  choice step's guard and its fallback, children() of several items) by ir.rkt's and
  ir/input.rkt's own tests, which run programs. The 14 survivors and what killed each: three that
  give a result a wrong type (select's, aggregate's initial value's, count()'s) —
  first written off as equivalent, then killed by the step-type check once the generator wrote
  steps after calls; an ir-if's branches exchanged (lowering makes no ir-if: ir.rkt now runs
  one); aggregate's initial value read against the outer focus, a step of the focus reading
  $this, a literal that raises answering nothing, $index always 0 in a fold, `and` no longer
  short-circuiting, operands evaluated right to left (generated and written expressions);
  fp.fail raising every error as 'execution (the error's kind now compared); three of
  input.rkt's (its own test over an Extension node and two items).
- **Not done, decided**: source positions (every Loc is still #f). They are possible without
  changing the AST, by a side table of node identity to span kept by parser/descent.rkt (as
  fml/located does), which lowering would read. That touches the parser at every construction
  site, and nothing reads an IR Loc yet (messages must equal the walker's). Write it when a pass
  needs to place an error.
- Gates: R5 1044/1044, R4 932/934, UCUM 573/573 under the default, ir-tree and ir-closure;
  SearchParameters 26 refused of 1,980; sql-on-fhir 1,814, fml 579 and the validator's
  validate-test 204 pass by default and with ir-closure. Speed (tests/bench.rkt 25, seven
  alternations, the least µs an evaluation): ir-closure search 0.221, constraints 0.772, suite
  1.557; the default 0.226, 0.799, 1.665 — level with each other and with phase 1. Tests 2,167 ->
  3,149 (`raco test -p fhirpath`); the foundation's IR 153.
- What the optimizer may rely on: the catalogue's traits as tested (and only those); a program
  that verifies with the dialect, the back end and the step check; a step's type as the type of
  every item that reaches it; error messages AND kinds as the walker's. Left: positions; the
  traits test samples the material, it proves nothing for values it never draws.

## Optimization passes over the IR (2026-12-10; the fhir repository's `docs/core-ir.md`, phase 2)
The owner: "Once this is done I want to do an optimization pass with the pl research ideas." Four
passes over the Core IR, each `core -> core`, run by `ir.rkt`'s `lowered` after the lowering, each
output re-addressed and VERIFIED (`run-passes` refuses a program a pass made that does not verify).
Each relies only on what the correctness pass made checkable, and each was measured before and after.
- **Effect inference** (`fhir/ir/effects`, the foundation; FHIRPath's facts in `ir/effects.rkt`;
  Lucassen & Gifford 1988): per expression, the union of the catalogue's effects (clock data
  terminology trace binds), whether it may raise, and how many items it holds ('none 'one 'opt
  'many). `may-raise` is REFINED: a cause is settled when the operands show it cannot occur — the
  several-items cause when every operand at a 'one/'opt position holds at most one item, a type
  test's no-type cause when its specifier names a known type. A typed program's root focus holds
  one item (`lowered` is asked for a type only for one resource of it). Data on the side, by node
  identity; no behaviour of its own.
- **The catalogue's claims were narrowed to make that possible, each held by tests/traits-test.rkt**:
  `=` and `!=` raise for nothing; `and` `or` `xor` `implies` only for several items, `and`/`or`'s
  second operand is (card 'one 'none); 67 functions answer at most one item (`at-most-one-result`:
  exists empty count not …). The traits test's several-items cause now holds only at a 'one/'opt
  position (it held of an operand anywhere): 0 violations at 600 samples; two planted claims fail it.
- **`ir/types.rkt`**: the type of each node's items, read from the IR by the lowering's own rules
  (the plan's "type annotation"). `check-step-types` now guards EVERY node it types, not only steps:
  it found the lowering claiming FHIR `Quantity` for `x as Quantity`, whose items may be System
  quantities (an unqualified `Quantity` names both); `specifier-type` (lower.rkt) no longer types a
  specifier that is also a System name.
- **types** (`ir/typetest.rkt`): a path's head naming the focus's resource type or an ancestor
  resource type is the focus (`Observation.code` over an Observation); `ofType(T)`/`as T` that hold
  of every item of the subject's type are the subject, those that hold of none are `{}` (subject
  pure and reading nothing); `as(T)` likewise when the subject holds at most one item; `is` true or
  false when it holds exactly one. Over complex types only, by types.rkt's own ancestry.
- **fold** (`ir/fold.rkt`): a CLOSED node (no variable, no external) with no effect is computed when
  the program is made, by ir-tree, and replaced by the literal of its value — unless computing it
  raises (it raises when it runs, in its place) or its value is no literal that reads back as itself.
  Boolean rewrites: `false and B`, `true or B`; `A and false`, `A or true` when A is pure, holds at
  most one item and reads nothing; an if with a closed test.
- **scopes** (`ir/fold.rkt`): `(let () x)` — every eager argument and union operand — removed when x
  binds nothing (no `binds` effect): each scope cost a fresh variable table per evaluation.
- **fuse** (`ir/fuse.rkt`; Wadler's deforestation and the short cut, an ordered collection's fold
  stopped at its absorbing element): `X.where(p).exists()` -> `X.exists(p)`, `.empty()` ->
  `X.exists(p).not()` (exact: every item still tested); then, when the body is pure (in the body's
  context), `exists` -> the new kind `any` (stops at the first true) and `where(p).first()` /
  `where(p)[0]` -> the new kind `find`. `any` and `find` are fhir/ir/ast each kinds (IR version 3),
  in both back ends; a lowering never writes them.
- **Not built, measured**: hoisting loop invariants — in every benchmark program the loop-invariant
  parts read an external (`%resource`), which may raise, so the error rule forbids computing them
  before a loop that may run zero times (0 pure candidates in 1,596 programs); it would take a
  binding evaluated at its first use. The Need analysis as an IR pass (needs.rkt stays the AST's).
- **READS, a lesson**: evaluating a navigation reads a lazy node's fields, and the node records what
  its read left out, which sql-on-fhir's "unread" notes report. A rule that skips a subexpression
  skips it only when it reads nothing (`reads-nothing?`: a variable, an external, a closed node):
  sql-on-fhir's guide test lost the note it quotes when `ofType` of none skipped `medication`.
  `fuse`'s early exit is the one place a program reads LESS (later items are not tested, so not
  read): the answers are the same; a consumer's notes on unread values may name fewer. Said here so
  the owner decides before an IR evaluator is a consumer's default.
- `FHIRPATH_IR_PASSES=all|none|types,fold,…` (default all: it applies to the IR evaluators only),
  `current-ir-passes` (`ir/optimize.rkt`, the pipeline as data: types fold scopes fuse).
- **Held**: the evaluator harness's 7 new arms (every pass on ir-tree and ir-closure, typed and
  erased, and each pass alone on ir-closure): 20 arms, 0 differ over the R4 and R5 material; every
  optimized program verified; `check-step-types` and the new `check-effects` (every node the
  inference says something of run inside a guard that records a raise it said could not happen or
  a card it said was not so) over the unoptimized and the optimized programs: 0; check-needs also by
  the optimized program. tests/optimize-test.rkt: each rewrite rule EXHAUSTIVELY (Alive-style, no
  solver) over {} [true] [false] ['a'] [true,false] and an error per leaf, and loops of up to three
  items each test one of them (259 assignments): 0 differ, the rule fires on pure leaves and not on
  raising ones, and without its guard 2 of 6 (Boolean) or 28 of 259 (loops) differ; the laws over
  1,519 published programs: each pass idempotent, the pipeline deterministic, fasl round trip.
  Generated: 120,000 expressions over three seeds, 17 arms: 0 differ, 0 unverified, 0 step-type or
  effect claims broken. Mutation (`tests/mutation.rkt --phase2`, 28 mutants): 26 killed, 2 shown
  equivalent. Gates with the passes off and on: HL7's R5 1044/1044, R4 932/934, UCUM 573/573 under
  compiled, ir-tree and ir-closure; sql-on-fhir (1,814, 144/144), fml (579) and the validator's
  validate-test (204) under ir-closure with every pass; `raco test -p fhirpath` 3,294;
  `raco test fhir/ir` 189.
- **Measured** (EXPERIMENTS.md has the table): with every pass ir-closure is level with today's
  closure compiler on search and constraints and faster elsewhere (the suite −39%, multi-base search
  expressions −77%, a where/first or exists over a 920-entry Bundle 2x and 14x). Made the default the
  same day (below), after the owner weighed fuse's fewer reads.

## The IR evaluator is the default (2026-12-10)
The owner, having weighed fuse's fewer reads ("I think I don't need the unnecessary warning"): "make
it the default". `fp-eval`, `eval-fhirpath` and `fhirpath-procedure` run ir-closure with every pass
unless `FHIRPATH_EVALUATOR` names another (`compiled` the closure compiler, `tree` the walker,
`ir-tree` the IR's reference back end); eval.rkt's header says so.
- **What running every package with it found**: one defect, of the fold. An instance selector
  (`Coding { code: 'c' }`) holds no variable, so `closed?` took it for a constant and folded it
  against an empty input: every selector answered {} (13 failures in tests/fhirpath3-test.rkt). A
  selector reads its INPUT (of none nothing, of several an error), so it is never closed (fold.rkt;
  fhir/ir/ast says so of `ir-new`). Nothing had run the fhirpath suite with the IR as the default,
  and neither the harness's material (HL7's suites predate 3.0.0) nor the generator held a
  selector. The generator now writes selectors over none, one and several items (`gen-selector`)
  and the written list has fourteen; with the bug put back they find 361 differing expressions, and
  it is a mutant (`fold-selector-closed`, killed). Every package's suite passes with the new
  default: fhirpath 3,294, vcl 404, fml 579, the foundation 483,992, fhir-tx 130, fhir-validation
  437, fsh 985, cql 1,146, sql-on-fhir 1,814, fhir-server 121,561, fhir-lsp 82, fhir-mcp 1,545,
  fhir-api 488, fhir-examples 5,209. The 45 phase-1 mutants re-run after the passes' lowering
  change: 45 killed.
- **What a new expression costs** (measured over the 1,584 distinct expression and type pairs of the
  suites, search parameters and constraints): lowering 3 ms, verifying once 5 ms, the passes 59 ms —
  two thirds of that contract checking between the foundation's IR modules and the passes (the
  effects table is a procedure asked at every node, `map-children` takes one: each was wrapped). The
  foundation's effects, passes and address modules have an `unchecked` submodule, as fhirpath's own
  modules do, and the passes use it: 59 -> 16 ms. Whole commands, best of three, the closure
  compiler against the new default: `raco fhirpath --tck r4` 516 / 494 ms, `--tck r5` 673 / 727 ms
  (nearly every expression run once), `raco fsh check` on mCODE 2,153 / 2,164 ms, US Core's and
  IPS's examples validated 5.7-6.1 s either way, `raco fml --tck` and `raco sql-on-fhir tck` level;
  a process's start the same (460-490 ms).

## A native back end (2026-12-10; the fhir repository's `docs/core-ir.md`, phase 8 brought forward)
The plan's first back end that compiles an IR program to machine code, built for FHIRPath alone to
see whether native code pays before the other languages arrive. It does not, and it is kept opt-in.
- **Measured first** (EXPERIMENTS.md, "A native back end"): a code generator removes only what
  ir-closure pays for being closures. A counting copy of ir/closure.rkt over the bench's programs:
  1.3 closure calls an evaluation (search), 5.4 (constraints), 2.9 (suite), 13.8 (union-search),
  31.6 (loops); a call one lambda would not make costs 1.1 ns; so 0.3–1.5% to win, under this
  machine's spread. The time is in navigation, node reads, equality and values. `eval` of
  generated code costs 0.4–3 ms a program.
- **`ir/chez.rkt`** (`ir-chez`, `FHIRPATH_EVALUATOR=ir-chez`; registered in ir.rkt, routed by
  eval.rkt): ir-closure's recursion writing code — `chez-code : Expr -> (values Code Consts)`, a
  maker `(lambda (k …) (let* (operand …) (lambda (%c0 %e0) body)))` `eval`ed in the module's own
  namespace (a namespace anchor: the runtime it names — env accessors, proj-env, sort, `for` — is
  known to the compiler; struct accessors are inlined, where passed as constants they would be
  calls) and applied to the constants with no name (implementations, navigators, literal values).
  The rules are ir-closure's: writing never raises; operands in order in a `let*`, then the same
  procedure ir-closure calls (`operation-for 'ir-closure`); a loop the same `for` form; a raising
  literal raises when it runs, each time; registers, never names; a lazy operation's operands, a
  sort's keys and a selector's elements written once beside the entry as procedures. A
  subexpression of more than `current-split-size` (150) IR nodes is compiled on its own and called
  as a constant (Racket CS interprets a form above PLT_CS_COMPILE_LIMIT); one Compiled per node and
  split size, emptied when the registry moves.
- **Measured after** (tests/bench.rkt, `BENCH_ARMS=ir-closure:all,ir-chez:all`; `BENCH_COMPILE=1`
  for what compiling costs): level on search, constraints, union-search and loops; 14% SLOWER on
  the suite, whose 919 programs each run once a pass — every program its own code, where closures
  share a few dozen bodies (each program alone in a loop: level; one after another: 11% slower).
  Compiling a program 0.4–5 ms (ir-closure: under 0.01). `raco fhirpath --tck r5` 0.63 → 1.47 s.
  Tiering not built: with nothing saved an evaluation, nothing earns a compilation back.
- **Held**: the harness's chez arms (`chez-arms`: ir-chez, ir-chez-procedure, ir-chez-erased,
  ir-chez-split — every subexpression of more than two nodes its own program —, and opt-arms'
  ir-chez-opt, ir-chez-opt-erased): 26 arms, 0 differ over the R4 and R5 material;
  generated-test.rkt 23 arms, 0 differ (one-off: 102,000 over three seeds, 0 differ, 0 unverified);
  HL7's R5 1044/1044, R4 932/934, UCUM 573/573 under ir-chez; `raco test -p fhirpath` 3,314,
  sql-on-fhir 1,879 and fml 611 under it. Mutation analysis was stopped by the owner (the generator's mutants
  stay written in tests/mutation.rkt, `--chez`, unrun as a whole).
- **Where native code could pay** (not built: each changes what the operations are, not how a
  program is dispatched): an implementation's body inlined into its call (the catalogue's
  procedures are opaque to generated code), `$this`/`$index` in registers instead of the
  environment a loop allocates for every item, a step specialised to its field.

## The ceiling of generated code (2026-12-10; EXPERIMENTS.md, "The ceiling of generated code")
Measured after ir-chez, before building anything more: the best code a generator could write,
written by hand for twelve expressions of the bench and two groups (`tests/ceiling/hand.rkt`;
`racket tests/ceiling/ceiling.rkt check` holds every version to the walker's answers and errors
and to the default evaluator's lazy-node reads — an unknown key in every JSON object, the node's
`node-drops` compared —; `racket tests/ceiling/ceiling.rkt` times them; info.rkt omits the folder).
In steps: the procedure's entry removed (up to 1.2x on one-step expressions), push fusion (3x on
`where(…).first()` over 920 entries, nothing on short paths), type and cardinality specialization
(1.3–2x on constraints, 7.8x on `exists(resource.ofType(Encounter).status = 'finished')`, 15x on
bdl-3, most of it one loop-invariant `%resource.type` comparison computed at the first item and
kept), a group in one function (1.5x for an Observation's 36 search branches, 2.3x for its 7 root
constraints), raw JSON (large on cold data — 33x on the Bundle's entries — but it answers
otherwise when a value the lenient read drops is present). Each gain is a transformation of the
program, which the closure back end can run as well: what to build is a first-use binding for
loop invariants, the fold reaching loops over nothing and unions with `{}` (the multi-base
expression 3.8x), type-specialized catalogue variants, fusion into stopping consumers, a group
entry; not native code, ahead of time or tiered. Found on the way: `fhirpath->string` prints
``text.`div`.exists()`` as `text.div.exists()`, which does not parse (a member named by a keyword
loses its backticks; fixed the next day, below).

## The ceiling's recommendations, built (2026-12-11; EXPERIMENTS.md, "The ceiling's recommendations, built")
Each a transformation the closure back end runs (ir-tree runs it too), measured before it was kept;
the three new passes are in the default pipeline (`pass-order`: types fold empties scopes fuse
variants hoist; `FHIRPATH_IR_PASSES` selects as before).
- **hoist** (`ir/hoist.rkt`; loop-invariant code motion held to the error rule): nothing moves. A
  loop whose body holds an invariant (no variable, no external a defineVariable may name, no
  selector, no resolve/trace, effects at most reading data, something that costs: a navigation, a
  call, a loop) is wrapped in `(lazy-call fp.cells 'hK …)`, one per invariant, and the invariant in
  `(lazy-call fp.once 'hK X)`: X is computed at its first use in a run of the loop, where it raises
  if it raises, and its value kept for the rest of that run (`fp.cells`/`fp.once`, ir/catalogue.rkt:
  a cell in the scope's variable table under a Symbol key, which no program's name can be). The
  first cut gave every invariant of a loop ONE key, so a second answered the first's value: a
  generated expression found it (`'final'.where(({} | {}) or ((@2019-02-29 != {}) implies url))`,
  now among generated-test's written ones). bdl-3 over the 920-entry Bundle 681 -> 110 µs; the
  loops workload −7%; 31 of the 183 constraint programs change.
- **empties** (`ir/fold.rkt` `#:empties?`, a pass after fold): a loop over a literal `{}` is `{}`
  (`exists`/`any` false, `all` true); `{} | X` and `X | {}` are X, or `distinct(X)` when X may hold
  several. The multi-base expression (`Patient.name | Practitioner.name …`, 29 of 30 branches loops
  over nothing after the types pass) 1.55 -> 0.43 µs; union-search −9 to −18%; 100 of its 118
  programs change, no search or constraint program.
- **variants** (`ir/variants.rkt`): `ofType`, `is`, `as` of a complex type named by a literal
  become `fp.ofType/fast`, `fp.op.is/fast`, `fp.op.as/fast` — the base entry under a new id (its
  traits, effects, arity: `variant!`), whose test is made once per specifier and answers per
  node type from a table (types.rkt `item-is-tester`, `item-of-type-tester`, kept per registry
  generation; 2.5 against 24.5 ns an item). tests/traits-test.rkt holds each variant equal to its
  base over the material (0 differ). Bench level; it pays only where a type test runs per item of a
  long list (l2 24 -> 21 µs).
- **A stopping consumer pulls its source** (ir/closure.rkt `push-source`, `compile-stopping`; no
  pass): `any`/`find` over a pipeline of steps and type filters takes items as each stage gives
  them, the first stage's whole source evaluated first and the pipeline DRAINED after the answer
  (every item still read: the reads are the same; only the tests stop). `entry.resource.ofType(
  Observation).where(…).first()` over 920 entries 84 -> 46 µs.
- **A group entry** (`ir/group.rkt` `share-programs`, ir.rkt `group-directs`, eval.rkt
  `fhirpath-procedures[/evaluator]`: `(roots [externals] [only]) -> (vectorof Coll|exn|#f)`): the
  parts at the root context that two or more programs of the set share, pure and invariant, kept
  once a run by `fp.once 'gK`. tests/group-test.rkt (230 search groups, 62,478 answers; 339
  constraint groups, 11,268; reads of the 230; three back ends, all and `only`): 0 differ. Search
  groups 1.31x, with the Needs a store applies 1.18x (~2 µs of ~74 µs a resource), constraints
  0.96x: NOT wired into fhir-server or fhir-validation.
- **The lean entry** (eval.rkt, the IR branch of `fhirpath-procedure/evaluator`): the root's type
  and the registry's generation asked once a call, the static verdict and the back end's entry kept
  together for the last type (a vector replaced whole). Constraints −10%, the suite −10%, search
  −5%. What is left between a procedure and its closure called directly (~15 ns of ~25) is fhir's
  contracted `type-registry-generation` (15 ns against 0.7 for a plain call): a foundation change,
  not made. `FHIRPATH_EXPERIMENT_OFF=LEAN_ENTRY` switches it off.
- **print.rkt**: an element's or function's name that is no identifier or is an operator word is
  printed in backticks (``text.`div`.exists()``; `member-name`). Every keyword word in three
  positions round-trips.
Held: the evaluator harness's 30 arms (new: ir-closure-opt-hoist, ir-tree-opt-hoist,
ir-closure-opt-empties, ir-closure-opt-variants) 0 differ over R4 and R5 with step types and
effects; 100,000 generated expressions over four seeds, 27 arms, 0 differ (generated-test asks a
clock-reading expression up to three times: `copyright.now()` met a second's tick once); HL7's
R5 1044/1044, R4 932/934, UCUM 573/573 under the default, ir-tree, ir-closure and compiled;
`raco test -p fhirpath` 3,422 under the default and under `FHIRPATH_EVALUATOR=compiled`;
sql-on-fhir 1,895 and fml 615. Whole commands level (`raco fhirpath --tck r5` 616-648 against
624-640 ms with phase 2's passes; `raco fsh check` on mCODE 2.15-2.20 s either way). Mutation
analysis was stopped by the owner.

## Compiling into the IR, cheaper (2026-12-11; the fhir repository's docs/core-ir.md, "What compiling into the IR costs")
Measured over the bench's 1,702 distinct (expression, root type) pairs: a new expression cost about
86 µs to lower, pass and verify, 55 of it the verifier, run after each of the seven passes though most
change nothing. The foundation's `map-children` and addressing now hand back an unchanged node as
itself; `run-passes` verifies each program once (ir.rkt passes `#:verified? #t`: `lowered` has
verified the lowering); every pass ends in `with-body` (ir/rewrite.rkt), which hands the program back
when its body is its own instead of addressing it again. 50–53 µs now. The fold pass is the largest
pass only on HL7's suite (constant expressions it computes); on search and constraint expressions it
is 2.5 µs.

## Unboxed singletons in the closure back end; three library routines (2026-12-11; EXPERIMENTS.md, the section of that name)
The first milestones of the fhir repository's `docs/ir-optimization-plan.md`, measured first each time.
- **ir/closure.rkt has an unboxed mode, the default** (`FHIRPATH_EXPERIMENT_OFF=UNBOXED` for the
  old compile). An R is a Coll or ONE item standing for the collection of it (no item is a pair
  or '()): `compile-r : Expr Boolean -> (R Env -> R)`, `r->coll` where a catalogue implementation
  is handed a list. Two contexts: ENV (`$this`, `$index`, `$total` are the environment's) and ITEM
  (the focus is the item and `$this`; the Env is the loop's own, no environment made for an item)
  for a loop body `item-body?` accepts: no `$index`, no lazy call but and/or/once/cells and
  exists() of no criterion, no sort/aggregate/selector. A Truth is never wrapped as a value
  (`truth-call?`: the first cut did, and `where($index)` kept everything).
  `compile-known-call`, `compile-logic`, `compile-truth-of`, `compile-exists` answer for the shapes
  they name and hand every other shape to the catalogue's implementation; tests/unboxed-test.rkt
  (through the `for-test` submodule) holds each to it over tests/traits-test.rkt's items in every
  form: 154,385 comparisons. A new form goes there with its test.
- **navigate.rkt**: `navigator/item` (a step of one item, its answer as the node holds it;
  `navigator` is built on it), `field-raw`; a step's plans are kept by type in a table beside the
  last one; `node-children` places each field held by its position in the definition
  (`positions`), still held to `node-children/definition`. ir/input.rkt: `item-step`.
- **equality.rkt**: `distinct=` of five or more texts goes through a table (`distinct-texts`),
  held to `distinct=/pairwise`, the definition.
- `type-registry-generation` comes from `(submod fhir/model/registry unchecked)`.
- Measured (three alternations with the committed code): search 0.264 -> 0.235 µs, constraints
  1.012 -> 0.799, union-search 1.162 -> 1.008, suite 1.396 -> 1.343, loops 11.73 -> 1.59 (the
  Bundle's own constraint made 423,000 comparisons of its fullUrls).
- Not built, by the plan's own thresholds: wider fusion (2 of 734 published programs), a path
  as one operation (the lists it was to remove are gone; what is left is a closure call a step).
- What is left of the ceiling's loop cases is closure calls (seven an item): the first place a
  code generator would pay. Floors unchanged: R5 1044/1044, R4 932/934, UCUM 573/573; tests
  3,422 -> 8,672.

## Loops: two library look-ups, then machine code as an opt-in tier (2026-12-11; EXPERIMENTS.md, "Native code for loops")
The owner asked for the plan's last step, native code for loops. Measured first, by hand
(tests/ceiling/hand.rkt, the `g` versions: what a generator would write), the closures were not
most of a loop's cost; two look-ups in mutable hash tables were (21 ns each in this Racket CS,
whatever the table's size).
- **The foundation's lazy node** keeps the fields it has read as an association list up to eight
  fields, a mutable table past that (`fhir/serialize/from-json` `lenient-reader`, `seen-ref`,
  `seen-set`): a field read 28.8 -> 16.3 ns; fresh resources asked every search parameter level.
- **types.rkt**: `registry-memo` is an immutable table with the last key in front (a vector
  replaced whole; a function that asks its own memo keeps its answers); `node-tester` keeps the
  last node type it met; `leaf-node-type` — a type no registered type, framework type or primitive
  is built on (`parent-types`) — is tested by the node's type alone. `type-spec` keeps its last
  specifier.
- **ir/closure.rkt**: `stage-of` and `pushed?` are the one statement of what a pushed source's
  stages are (`r-stages` and ir/chez.rkt read them); a stopping loop over ONE step of an unstaged
  value is not pushed (nothing to drain); `=`/`!=` answer nothing for nothing in place. Its
  `for-generator` submodule is what ir/chez.rkt writes code over.
- **ir/chez.rkt, rewritten**: `ir-chez` writes the unboxed forms as code (`gen-r`, `gen-truth`,
  `gen-nav`/`step-of`, `gen-known-call`, `gen-logic`, `gen-loop`/`each-of` — one copy of a loop's
  body —, `gen-stopping`) and calls ir-closure's closure for every other node (`closure-call`,
  also past `current-split-size`, 60 nodes). `loop-program?` says which programs hold a loop it
  writes. The boxed generator it replaces is gone.
- **ir.rkt**: `current-tier-after` (FHIRPATH_TIER=n; #f by default), `tiered`, `tiered-direct`: a
  loop program of ir-closure's is compiled at its n-th evaluation, the closures kept if compiling
  fails. Off by default: compiling costs about 5 ms a program and a loop over 920 entries saves 2
  to 3 µs an evaluation.
- Measured: `l1` 54.5 -> 27.2–29.2 µs on closures, 26.1 as code; `l2` 17.9 -> 6.2–6.4, 4.57 as
  code; the bench's loops workload −24%, the short-expression workloads level to −5%.
- Held: the harness's 31 arms (five of the generator's, `ir-tier` among them) 0 differ over R4
  and R5; generated-test 28 arms, 0 differ; unboxed-test 154,385 comparisons. tests/mutation.rkt's
  generator mutants are rewritten for the new text (`--check`), not run.
- Three of tests/mutation.rkt's older mutants no longer apply to their files (`--check` names
  them: two of ir/input.rkt, one of ir/effects.rkt): left, the analysis being stopped.

## Walked first, prepared when it has earned it (2026-12-11; EXPERIMENTS.md, "A tier before the IR")
The owner, of what to improve next for a fast compiler: make preparing an expression cheap or
avoidable. Preparing one through the Core IR (lower, verify, seven passes, closures) costs 18 µs
for a search expression and 104 µs for a constraint; it saves 0.18 and 0.37 µs an evaluation over
the walker. An expression evaluated a few times never earns that back, and commands that run each
expression once (the HL7 suites, one validation, a map over one resource) had got 3 to 27% slower
when the IR became the default.
- **The default evaluator is `tiered`** (eval.rkt): an expression is run by the tree walker — the
  reference — until its walks have visited `compile-after` nodes (1,000; `FHIRPATH_COMPILE_AFTER`),
  and from then on by ir-closure with every pass. The count is of WORK (`visits`, a node the
  walker enters), so it is the same from run to run, and it is kept per AST (`spent-of`: a box by
  the AST's identity, emptied when the type registry moves), not per procedure: sql-on-fhir makes
  a new `fhirpath-procedure` of the same AST at every `eval-view`, and counted per procedure
  nothing was ever prepared (the eCQM views 2.42 ms against 1.98). `FHIRPATH_EVALUATOR=ir-closure`
  prepares at once, as before today; `tree`, `compiled`, `ir-tree`, `ir-chez` are what they were.
  `fhirpath-procedure/evaluator … #:compile-after n` for a test. A group
  (`fhirpath-procedures`) is prepared at once: it is asked for by a caller that keeps it.
- **ir.rkt is loaded when an expression is first prepared** (`from-ir`: a runtime module path,
  required in this module's own namespace and kept in a variable): a process that prepares
  nothing declares no module of `fhir/ir` or `fhirpath/ir`.
- This tier is not ir.rkt's `current-tier-after` (`FHIRPATH_TIER`, off by default), which takes a
  loop program from closures to machine code. Walker -> closures is the default; closures ->
  code the opt-in.
- **Held**: the evaluator harness has the arm `tiered` — a procedure with a budget of one node
  asked three times (walked, across the switch, prepared), which must agree with itself and then
  with the walker: 32 arms, 0 differ over R4 and R5. Every package's suite under the default.
- **Measured** (one machine; the baseline is the family as of 2026-12-09, before the IR):
  `raco fhirpath --tck r5` 739 -> 630 ms (baseline 643), `--tck r4` 559 -> 467 (471); loading
  fhirpath/eval 287 -> 272 ms (267); the mapping tutorial, whose every case registers its logical
  models again and so prepares afresh, 74 -> 61.7 µs a case (63.1). Unchanged where expressions are
  kept: search 0.19 µs and constraints 0.75 µs an evaluation, the Bundle loops, index extraction
  (42.6 µs a resource), the views. A budget of 0, 300, 1,000 and 3,000 nodes: the tutorial 77.1,
  61.9, 62.8, 64.2 µs; index extraction 42.7, 42.2, 42.6, 43.9.
- What a consumer may see: the walker reads every item a loop tests and a prepared `exists` or
  `first` stops (the fuse pass, weighed by the owner on 2026-12-10), so sql-on-fhir's notes on
  unread values may name more for an expression's first evaluations than for its later ones.

## FHIRPath asked through FHIR's Expression datatype (2026-12-12)
The fhir repository's `docs/ecosystem-alignment-plan.md`, phase B. `expression.rkt` registers this
engine with the foundation's seam (`fhir/expression`) as the evaluator of `text/fhirpath`; the
foundation loads it by name the first time an Expression in that language is asked, so a holder (a
Questionnaire's calculated value, a trigger's condition) names no engine. Prepared: the text parsed
and made a `fhirpath-procedure`, read leniently as a constraint is. Run for a Context
(`fhir/context`): the input is the Context's focus (a typed node, FHIR JSON read leniently by the
types the program has loaded, a list, or nothing); `%name` reads the Context's variables;
`%resource`, `%rootResource` and `%context` are the focus unless given. Truth is one Boolean's
value, one other item true, none or several false. As FHIR JSON each item is `item->fhir-json`
(render.rkt, new: `item->json` with a date as FHIR writes it; fhir-api's `fhirpath` function uses
it too, where it had the same three lines of its own). Not done: a terminology service for
`memberOf()` is not made here (the plan's phase F, with forms). `tests/expression-test.rkt` (27
checks; it requires nothing of this module: the foundation finds it). Over the published guides
(fhir-examples' `ecosystem/`): 189 of 193 FHIRPath expressions prepared; two call `weight()`, which
this engine does not have, one is the guide's own typo, one names a CQL definition.

## `=` of two dates of different precision (2026-12-12)
Found holding cql's `Library/$evaluate` to the reference engine (fhir-examples'
`ecosystem/library-evaluate.rkt`): `@1993-06-14 = @1974-12-25T14:35:45-05:00` answered empty, where a
difference is certain. `moment-equal?` (temporal-ops.rkt) answered empty whenever the two precisions
differed, whatever the values. The specification compares component by component from the year: a
component both have that differs decides (false) before the precision one side lacks is reached
(empty). It asks `moment-compare` now, which already walked the components so for `<` and `>`:
`@2015 = @2014-01` is false, `@2014 = @2014-01` still empty. CQL's `=` reads the same function. Its
module's test has the three cases. Floors unchanged: R5 1044/1044, R4 932/934, CQL's suite 1820/1823;
`raco test -p fhirpath` 8,771.

## weight() (2026-12-13)
From the fhir repository's ecosystem plan, phase F (forms): two of the Structured Data Capture
guide's forms score themselves with `answer.value.weight().sum()`, and the function was "not
implemented". `weight.rkt` is the rule, over FHIR JSON, in the guide's order ("Using
Expressions"): the element's own `itemWeight` (or the older `ordinalValue`) extension; for a
Coding, the form's — an `answerOption` holding that coding with the extension, or a concept of a
value set the form contains, in its compose or in its expansion as the `itemWeight` property (R5's
`contains.property`, and the R4 extension that carries it) —, the form being the `%questionnaire`
the caller gave; then the code system's (`code-system-weight`: the concept's `itemWeight` property
or the extension), the code system found by url in `current-data-source`, the registered
resources, the packages. An item that is no code, or for which nothing states a weight, adds
nothing; a Coding whose code system is not at hand is an execution error, as the guide asks ("it
SHOULD cause the expression to fail"), and so is one the form gives two different weights (which
question a value answers is not known to the function). functions.rkt defines the function;
ir/catalogue.rkt lists it with the terminology functions (its effect and its cause of raising).
Both extensions are read by their definitions in the foundation's generated catalogue of that
guide's extensions (`fhir/questionnaire/sdc/extensions`: `ext:itemWeight`, `ext:ordinalValue`); no
url is a string here. expression.rkt sets
`current-data-source` to the Context's content while an expression runs, so the code system is
read where the caller says definitions are. `tests/weight-test.rkt` (6 cases), weight.rkt's own
(17). Floors unchanged: R5 1044/1044, R4 932/934.

**FHIR's codes through the generated core sets** (2026-12-14; the fhir repository's CLAUDE.md, "The
spec-driven sweep, over the core"). The modules where this language meets FHIR name a code of a
published code system as `(code:<set> "x")` from `fhir/core/r4/codes` or `fhir/core/r5/codes`
(generated from the core packages), a core extension by `ext:<name>` from `fhir/core/r4/extensions`,
and a set's codes by `code-set-codes` where a list was typed. `tests/spec-driven-test.rkt` holds
them to it, each exception named with its reason; the language's own words (lexer, parser,
printer, editor support) are not held. No answer changed.

## UCUM is a package of its own (2026-12-30)
`ucum.rkt`, the essence and UCUM's functional tests are `oloveluck/ucum` (history kept; its CLAUDE.md,
"One reading", has what changed), and this package depends on it: `quantity.rkt` requires `(submod ucum
unchecked)`. What the sections above say of `ucum.rkt` and `raco fhirpath --ucum-tck` is there now
(`raco ucum --tck`). `fhirpath/ucum` is a re-export for rules written against that name.
A quantity whose unit has round brackets now compares: `24 'mg/(kg.d)' = 1 'mg/kg/h'` is true (it was
empty), and one whose unit is no UCUM (`g/12h`) compares only with the same text (quantity.rkt's tests).

## Quantities as UCUM defines them (2026-12-31)
`ucum` holds the specification's rules on prefixes, arbitrary and special units (its CLAUDE.md, "As the
specification says"); `quantity.rkt` compares two quantities by `ucum-amount`, so `37 'Cel' = 98.6
'[degF]'` is true (it was empty) and `1 '[IU]' = 1 'mol'` is empty (it was true). An amount that is a
float (most values of `[pH]` or a decibel) decides no comparison across units: empty, as before; `~`
converts it, since equivalence rounds. Adding temperatures stays empty: a scale has no sum.
