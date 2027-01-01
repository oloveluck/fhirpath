# Testing fhirpath

The official suites are vendored (`tests/vendor`) and each run is held to a floor that only rises. Units
of measure are the [ucum](https://github.com/oloveluck/ucum) package's, and so are UCUM's tests.

## Results

| Suite | What it checks | Result |
|---|---|---|
| HL7 FHIRPath suite, R5 | each expression's answer, or that it is refused | 1044/1044 (3 skipped: their input files are not in the suite) |
| HL7 FHIRPath suite, R4 | the same | 932/934 (1 skipped for the same reason) |
| The guide (`tests/guide-test.rkt`) | every cheat-sheet expression in guide.md parses; its worked examples' transcript is exactly what `raco fhirpath` prints over the guide's two resources | passes |
| The manual (`tests/docs-test.rkt`) | scribblings/fhirpath.scrbl renders with no broken reference to its own sections or bindings | passes |
| FHIR's SearchParameters (`tests/search-parameters-test.rkt`) | every expression of the R5 core package passes the static check for each of its base types (a parameter of several types is a union of paths, each rooted at its type) | 1954/1980 pairs; the 26 are the package's own (`date` writes Appointment's branch without its type) |
| The parser against the published grammar (`tests/descent-test.rkt`) | the parser that runs is written by hand (`parser/descent.rkt`): it reads every text and refuses what is no FHIRPath itself. The brag grammar ported from the vendored fhirpath.g4 (FHIRPath 3.0.0's) publishes what it reads and is loaded by this test alone: the parser brag builds from it must give the same AST, or refuse at the same token — over `tests/corpus.rkt`'s texts: the suites, every SearchParameter and constraint expression of six packages, 3,000 generated expressions and each with one token changed, 3,000 token soups, 7,091 texts of a number and the words that are operators and names, 9,988 of a type test and what follows it, every sequence of one or two tokens of the 65 kinds and every sequence of three of 29 | 55,965 texts, 0 disagreements |
| HL7's own grammar, asked of ANTLR (`tests/antlr-test.rkt`; where `FHIRPATH_ANTLR` names antlr-4.13.2-complete.jar and java is installed — the docs workflow does) | the vendored fhirpath.g4, unchanged, given to the ANTLR tool (no error, no warning); the lexer and parser it generates run over the same corpus, every string of up to three characters of the tokenizer's alphabet, one in twelve of those of four, and pieces of tokens run together (`tests/antlr/Check.java` only calls and prints). ANTLR's lexer must cut each text into the tokens the tokenizer in use makes, or stop at the same character; ANTLR's parser must read a text exactly when the parser in use does, nest it the same way (its tree, turned into this package's AST rule by rule, is the AST the parser gives), and refuse the others at the same token | 156,190 texts: the same on 148,165 (12,696 read and nested alike — every published expression among them —, 66,839 refused at the same token, 68,630 stopped at the same character); 8,025 in three named classes — `;` (this parser's program form) 3,216; a calendar word (`year` … `milliseconds`) as a name, which the g4 keeps for units, 4,806; a `\uXXXX` that names half a surrogate pair, refused here, 3 — and none under no class. The 8,022 of the first two classes, asked again of the grammar with exactly those two departures written into a copy: 2,100 read alike, 5,712 refused at the same token, 210 stopped alike, none left |
| The tokenizer against the published token rules (`tests/lexer-test.rkt`) | the tokenizer that runs is written by hand (`parser/lexer.rkt`); the token rules are published as a lexer generated from them (`parser/lexer-rules.rkt`, br-parser-tools), loaded by this test alone. The two must give the same tokens (type, value, line, column, position, span) or the same lex error, word for word, at the same place — over the parser's corpus, EVERY string of up to four characters of an alphabet with one character of each kind the rules tell apart (29 characters: 732,540 strings), 61 texts written for it and 17,401 of pieces of tokens run together; and reading a text, right or wrong, loads neither the rules' lexer nor br-parser-tools nor brag | 806,019 texts, 0 differ |
| FHIRPath 3.0.0's additions (`tests/fhirpath3-test.rkt`) | Long literals, `sort()` keys with `asc`/`desc`, instance selectors, each by the specification's own examples (its test archive has none of them) | 39/39 |
| HL7's Java engine (fhir-examples `value-experiment/reference/`) | 172,527 pairs of an expression (R4 core and US Core search parameters and invariants, each search expression continued by one of 116 function or operator calls) and a resource (US Core's examples and changed copies), evaluated by both engines; a fifth of the expressions read, the rest only counted | the same answer on 129,564 of the 145,371 held-out pairs (89.1%; 85.5% before the three fixes it led to); 144,123 (99.1%) when a difference that is the reference's own departure from the specification counts as none. A second pass read those pairs (one more fix) and ran a fresh set nobody read — IPS's and mCODE's examples, 142,488 pairs: the same answer on 127,795 (89.7%), 141,834 (99.5%) with the reference's departures aside, 66 under no class |
| Two evaluators, one answer (`tests/evaluator-test.rkt`, `tests/evaluator-r5-test.rkt`) | the tree walker is the reference; the compiled evaluator, `fhirpath-procedure` (fresh, and again with its caches warm) and `eval-fhirpath` must give the same items or the same error: HL7's R4 and R5 suites strict and lenient, every R4 core and US Core search parameter and constraint over US Core's examples, expressions over several inputs of mixed types | 0 of 17,727 outcomes differ |
| What an expression needs of a resource (`needs.rkt`; `tests/evaluator-test.rkt` `check-needs`) | an expression with a Need answers no item, by the tree walker, in a resource whose JSON holds none of the Need's keys: every R4 core and US Core search parameter branch over US Core's examples as published, and each example that does hold a key read again with those keys taken out | 9,575 of 10,413 branches have a Need; 5,915 evaluations decided by it, 3,660 checked with the keys removed; 0 answer something |
| The command line (`tests/cli-test.rkt`) | two expressions and an empty one are one-line syntax errors (exit 1); a search parameter of several types runs over a resource of one of them | passes |

The two R4 misses are known and deliberate:
- `@…+0.1 's'`: R4 truncates fractional seconds in date arithmetic and R5 keeps them. The two
  versions conflict, and matching R4 would break R5.
- `(-0.0034).lowBoundary(1)` expects `-0.0`, a signed zero the decimal type does not carry.

The R5 suite's `%terminologies` tests run against the fhir-tx terminology service when it is
installed; without it the floor is 1041.

## Running them

```sh
raco test .                 # unit tests, in every module
raco fhirpath --tck r5      # the R5 suite (floor 1044)
raco fhirpath --tck r4      # the R4 suite (floor 932)
racket tests/bench.rkt      # what an evaluation costs (EXPERIMENTS.md says how to read it)
```
