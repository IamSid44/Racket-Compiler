#! /usr/bin/env racket
#lang racket

(require "utilities.rkt")
(require racket/list)
(require "interp-Lvar.rkt")
(require "interp-Lif.rkt")
(require "interp-Lwhile.rkt")
(require "interp-Lvec.rkt")
(require "interp-Lfun.rkt")
(require "interp-Cvar.rkt")
(require "interp.rkt")
(require "type-check-Lfun.rkt")
(require "compiler.rkt")

; (AST-output-syntax 'concrete-syntax)

;; all the files in the tests/ directory with extension ".rkt".
(define all-tests
  (map (lambda (p) (car (string-split (path->string p) ".")))
       (filter (lambda (p)
                 (string=? (cadr (string-split (path->string p) ".")) "rkt"))
               (directory-list (build-path (current-directory) "tests")))))

(define (tests-for r)
  (map (lambda (p)
         (caddr (string-split p "_")))
       (filter
        (lambda (p)
          (string=? r (car (string-split p "_"))))
        all-tests)))

;; The following tests the intermediate-language outputs of the passes.
(interp-tests "var" #f compiler-passes interp_Lvar "var_test" (tests-for "var"))
(interp-tests "cond" #f compiler-passes interp-Lwhile "cond_test" (tests-for "cond"))
(interp-tests "tuple" #f compiler-passes interp-Lvec "tuple_test" (tests-for "tuple"))
(interp-tests "lfun" type-check-Lfun compiler-passes interp-Lfun "lfun_test" (tests-for "lfun"))

;; Uncomment the following when all the passes are complete to
;; test the final x86 code.
(compiler-tests "var" #f compiler-passes "var_test" (tests-for "var"))
(compiler-tests "cond" #f compiler-passes "cond_test" (tests-for "cond"))
(compiler-tests "tuple" #f compiler-passes "tuple_test" (tests-for "tuple"))
(compiler-tests "lfun" #f compiler-passes "lfun_test" (tests-for "lfun"))

; (debug-level 1)
; (interp-tests "lfun" type-check-Lfun compiler-passes interp-Lfun "lfun_test" (list "2"))