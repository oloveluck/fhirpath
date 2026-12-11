#lang racket/base

;;; ir/optimize.rkt — FHIRPath's optimization passes over the Core IR, as DATA ((submod fhir/ir/passes unchecked)), in the
;;; order they run (docs/core-ir.md phase 2; fhirpath's CLAUDE.md, "Optimization passes over the IR"):
;;;   types    type tests the program's types decide, and a path's head naming the focus's type
;;;            (ir/typetest.rkt)
;;;   fold     constant folding, held to the error rule, and the Boolean rewrites with an absorbing
;;;            literal (ir/fold.rkt)
;;;   empties  fold again, with a loop over nothing and a union with nothing (ir/fold.rkt)
;;;   scopes   the scopes that define nothing removed (ir/fold.rkt)
;;;   fuse     a filter fused with what consumes it; a loop stopped at its absorbing element where its
;;;            body is pure (ir/fuse.rkt)
;;;   variants an operation replaced by its catalogue variant where the program says it pays
;;;            (ir/variants.rkt)
;;;   hoist    a loop's invariant kept from its first use in a run of the loop (ir/hoist.rkt)
;;; Every pass asks (submod fhir/ir/effects unchecked) (FHIRPath's facts: ir/effects.rkt) what it may do; each is
;;; core -> core, its output re-addressed and verified by ir.rkt.
;;; FHIRPATH_IR_PASSES selects them for a process: "all", "none", or names ("fold,fuse"); unset: the
;;; default below. `current-ir-passes` is the selection in force (a list of names), so a test can run
;;; each arm in one process.

(require racket/list
         (submod fhir/ir/passes unchecked)
         (only-in "fold.rkt" fold-program empties-program scopes-program)
         (only-in "typetest.rkt" typetest-program)
         (only-in "fuse.rkt" fuse-program)
         (only-in "hoist.rkt" hoist-program)
         (only-in "variants.rkt" variants-program))

(provide pass-order current-ir-passes optimize default-ir-passes)

;; pass-order : (listof (cons Symbol (Program Symbol|#f -> Program)))   the pipeline, in order
(define pass-order
  (list (cons 'types typetest-program)
        (cons 'fold fold-program)
        (cons 'empties empties-program)
        (cons 'scopes scopes-program)
        (cons 'fuse fuse-program)
        (cons 'variants variants-program)
        (cons 'hoist hoist-program)))

;; passes-for : Symbol|#f -> (listof Pass)   the pipeline for a program over this root type
(define (passes-for root)
  (for/list ([p (in-list pass-order)]) (pass (car p) (lambda (prog) ((cdr p) prog root)))))

;; default-ir-passes : the selection when FHIRPATH_IR_PASSES is not set: every pass. Decided from the
;; measurements (EXPERIMENTS.md, "Optimization passes over the IR"): with them ir-closure is as fast as
;; without on every workload or faster, and every gate holds with them on and off
(define default-ir-passes "all")

;; current-ir-passes : (parameter (listof Symbol))   the names of the passes in force
(define current-ir-passes
  (make-parameter (pass-names (select-passes (passes-for #f) (or (getenv "FHIRPATH_IR_PASSES") default-ir-passes)))))

;; optimize : Program Symbol|#f [(listof Symbol)] [#:verify (Program -> (listof Problem))] -> Program
;; the program through the passes named (in the pipeline's order), each program a pass makes verified
;; once (#:verified? #t: the input was)
(define (optimize p root [names (current-ir-passes)] #:verify [verify (lambda (_) '())] #:verified? [verified? #f])
  (run-passes (filter (lambda (ps) (memq (pass-name ps) names)) (passes-for root)) p #:verify verify #:verified? verified?))
