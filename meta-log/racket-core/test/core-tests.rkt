#lang racket/base

;; Unit tests for core algorithms

(require racket/unit
         racket/match
         "../src/core/m-expression.rkt"
         "../src/core/s-expression.rkt"
         "../src/core/prolog-engine.rkt"
         "../src/core/combinators.rkt")

;; Simple test framework (rackunit may not be available)
(define (test-case name test-func)
  (printf "Testing: ~a... " name)
  (with-handlers ([exn:fail? (lambda (e)
                              (printf "FAILED: ~a\n" (exn-message e))
                              #f)])
    (test-func)
    (printf "PASSED\n")
    #t))

(define (run-tests)
  (printf "\n=== Core Algorithm Tests ===\n\n")
  (test-case "Parse simple M-expression"
    (lambda ()
      ;; Test with a simpler M-expression format
      (let ((m-expr (parse-m-expr "f(x)")))
        (unless (m-expr? m-expr)
          (error "M-expression parse failed")))))
  
  (test-case "Create S-expression"
    (lambda ()
      (let ((s-expr (make-s-expr "number" 42)))
        (unless (s-expr? s-expr)
          (error "S-expression creation failed"))
        (unless (equal? (s-expr-data s-expr) 42)
          (error "S-expression data mismatch")))))
  
  (printf "\nAll core tests completed!\n"))

(module+ main
  (run-tests))

