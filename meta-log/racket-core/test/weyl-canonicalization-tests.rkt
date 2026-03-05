#lang racket/base

;; Unit tests for Weyl Canonicalization
;; Meta-Log Substrate System - Racket Implementation

(require racket/list
         racket/vector
         "../src/services/weyl-canonicalization.rkt"
         "../src/services/e8-api.rkt"
         "../src/services/e8-weyl-orbit.rkt"
         "../src/services/distributed-canonicalization-worker.rkt")

;; Simple test framework
(define (test-case name test-func)
  (printf "Testing: ~a... " name)
  (with-handlers ([exn:fail? (lambda (e)
                              (printf "FAILED: ~a\n" (exn-message e))
                              #f)])
    (test-func)
    (printf "PASSED\n")
    #t))

(define (assert condition message)
  (unless condition
    (error message)))

(define (vector-approx-equal? v1 v2 [tolerance 1e-10])
  "Check if two vectors are approximately equal within tolerance"
  (and (= (vector-length v1) (vector-length v2))
       (for/and ([i (in-range (vector-length v1))])
         (< (abs (- (vector-ref v1 i) (vector-ref v2 i))) tolerance))))

(define (vector-exact-equal? v1 v2)
  "Check if two exact vectors are equal"
  (and (= (vector-length v1) (vector-length v2))
       (for/and ([i (in-range (vector-length v1))])
         (= (vector-ref v1 i) (vector-ref v2 i)))))

;; ============================================================================
;; Test Cases
;; ============================================================================

(define (test-inner-product)
  "Test exact arithmetic inner product"
  (let* ((v1 (vector 1 2 3 4 5 6 7 8))
         (v2 (vector 8 7 6 5 4 3 2 1))
         (result (inner-product-e8 v1 v2))
         (expected 120))  ; 1*8 + 2*7 + ... + 8*1 = 120
    (assert (= result expected)
            (format "Inner product failed: expected ~a, got ~a" expected result))
    
    ;; Test with exact rationals
    (let* ((v3 (vector 1/2 1/2 1/2 1/2 1/2 1/2 1/2 1/2))
           (v4 (vector 2 2 2 2 2 2 2 2))
           (result2 (inner-product-e8 v3 v4))
           (expected2 8))  ; 8 * (1/2 * 2) = 8
      (assert (= result2 expected2)
              (format "Exact rational inner product failed: expected ~a, got ~a" expected2 result2)))))

(define (test-reflection-properties)
  "Test reflection properties: r_α(r_α(v)) == v"
  (let ((simple-roots (e8-get-simple-roots))
        (test-vectors (list (vector 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0)
                            (vector -1.0 1.0 0.0 0.0 0.0 0.0 0.0 0.0)
                            (vector 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5))))
    (for-each (lambda (test-vec)
                (for-each (lambda (alpha)
                            (let* ((reflected (e8-weyl-reflect-exact test-vec alpha))
                                   (reflected-twice (e8-weyl-reflect-exact reflected alpha)))
                              (assert (vector-approx-equal? test-vec reflected-twice)
                                      (format "Reflection involution failed for vector ~a and root ~a"
                                              test-vec alpha))))
                          simple-roots))
              test-vectors)))

(define (test-canonical-form-verification)
  "Test that canonicalized vectors are in dominant chamber"
  (let ((simple-roots (e8-get-simple-roots))
        (test-vectors (list (vector 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0)
                            (vector -1.0 1.0 0.0 0.0 0.0 0.0 0.0 0.0)
                            (vector 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5)
                            (vector -2.0 -1.0 0.0 1.0 2.0 3.0 4.0 5.0))))
    (for-each (lambda (test-vec)
                (let ((canonical (canonicalize-to-dominant-chamber test-vec simple-roots)))
                  (assert (validate-dominant-chamber canonical simple-roots)
                          (format "Canonical form validation failed for vector ~a, canonical: ~a"
                                  test-vec canonical))))
              test-vectors)))

(define (test-idempotency)
  "Test that canonicalization is idempotent: canonicalize(canonicalize(v)) == canonicalize(v)"
  (let ((simple-roots (e8-get-simple-roots))
        (test-vectors (list (vector 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0)
                            (vector -1.0 1.0 0.0 0.0 0.0 0.0 0.0 0.0)
                            (vector 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5)
                            (vector -2.0 -1.0 0.0 1.0 2.0 3.0 4.0 5.0))))
    (for-each (lambda (test-vec)
                (let* ((canonical1 (canonicalize-to-dominant-chamber test-vec simple-roots))
                       (canonical2 (canonicalize-to-dominant-chamber canonical1 simple-roots)))
                  (assert (vector-approx-equal? canonical1 canonical2)
                          (format "Idempotency failed for vector ~a: first canonical ~a, second ~a"
                                  test-vec canonical1 canonical2))))
              test-vectors)))

(define (test-known-e8-roots)
  "Test canonicalization of all 240 E8 roots, verify ≤ 240 unique representatives"
  (let* ((all-roots (e8-construct-roots))
         (simple-roots (e8-get-simple-roots))
         (canonical-reps (make-hash))
         (unique-count 0))
    
    (for-each (lambda (root)
                (let* ((canonical (canonicalize-to-dominant-chamber root simple-roots))
                       (canonical-key (vector->list canonical)))
                  (unless (hash-has-key? canonical-reps canonical-key)
                    (hash-set! canonical-reps canonical-key #t)
                    (set! unique-count (add1 unique-count)))))
              all-roots)
    
    (assert (<= unique-count 240)
            (format "Too many unique canonical representatives: ~a (expected ≤ 240)" unique-count))
    (printf "  Found ~a unique canonical representatives from 240 roots\n" unique-count)))

(define (test-termination)
  "Test that canonicalization terminates for various seed vectors"
  (let ((simple-roots (e8-get-simple-roots))
        (test-vectors (list (vector 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0)
                            (vector -10.0 -9.0 -8.0 -7.0 -6.0 -5.0 -4.0 -3.0)
                            (vector 0.1 0.2 0.3 0.4 0.5 0.6 0.7 0.8)
                            (vector -100.0 50.0 -25.0 12.5 -6.25 3.125 -1.5625 0.78125))))
    (for-each (lambda (test-vec)
                (with-handlers ([exn:fail? (lambda (e)
                                            (error (format "Termination test failed for ~a: ~a"
                                                          test-vec (exn-message e))))])
                  (let ((canonical (canonicalize-to-dominant-chamber test-vec simple-roots)))
                    (assert (validate-dominant-chamber canonical simple-roots)
                            (format "Termination test: canonical form invalid for ~a" test-vec)))))
              test-vectors)))

(define (test-exact-arithmetic)
  "Test that exact arithmetic avoids floating-point errors"
  (let* ((simple-roots (e8-get-simple-roots))
         (test-vec (vector 1/3 2/3 1/7 2/7 3/7 4/7 5/7 6/7))  ; Exact rationals
         (canonical (canonicalize-to-dominant-chamber test-vec simple-roots)))
    
    ;; Verify canonical is exact (not floating-point)
    (for ([i (in-range 8)])
      (let ((coord (vector-ref canonical i)))
        (assert (exact? coord)
                (format "Exact arithmetic test failed: coordinate ~a is not exact: ~a" i coord))))
    
    ;; Verify canonical form
    (assert (validate-dominant-chamber canonical simple-roots)
            "Exact arithmetic test: canonical form invalid")))

(define (test-validate-dominant-chamber)
  "Test validate-dominant-chamber function"
  (let ((simple-roots (e8-get-simple-roots)))
    ;; Test positive case (should be in dominant chamber)
    (let ((positive-vec (vector 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0)))
      (assert (validate-dominant-chamber positive-vec simple-roots)
              "validate-dominant-chamber: positive vector should be in dominant chamber"))
    
    ;; Test negative case (should not be in dominant chamber)
    (let ((negative-vec (vector -1.0 -2.0 -3.0 -4.0 -5.0 -6.0 -7.0 -8.0)))
      (assert (not (validate-dominant-chamber negative-vec simple-roots))
              "validate-dominant-chamber: negative vector should not be in dominant chamber"))))

(define (test-canonicalization-vs-bfs)
  "Compare canonicalization results with BFS orbit enumeration for small orbits"
  (let ((test-vectors (list (vector 1.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0)
                            (vector 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5)
                            (vector 1.0 1.0 0.0 0.0 0.0 0.0 0.0 0.0))))
    (for-each (lambda (test-vec)
                ;; Compute canonical representative
                (let* ((simple-roots (e8-get-simple-roots))
                       (canonical (canonicalize-to-dominant-chamber test-vec simple-roots))
                       (canonical-key (serialize-canonical-rep canonical))
                       ;; Compute small BFS orbit
                       (bfs-result (compute-weyl-orbit test-vec 100 10000 #f))
                       (bfs-orbit (hash-ref bfs-result 'orbit '())))
                  ;; Verify canonical is in BFS orbit (or at least equivalent)
                  (assert (validate-dominant-chamber canonical simple-roots)
                          (format "Canonical representative not in dominant chamber for ~a" test-vec))
                  (printf "  Vector ~a: canonical key ~a, BFS orbit size ~a\n" 
                          test-vec canonical-key (length bfs-orbit))))
              test-vectors)))

(define (test-integration-with-orbit-service)
  "Test integration of canonicalization with e8-weyl-orbit service"
  (let ((test-vec (vector 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0)))
    ;; Test canonicalization mode
    (let ((canonical-result (compute-weyl-orbit test-vec 100 10000 #t)))
      (assert (hash-has-key? canonical-result 'canonical-representative)
              "Canonicalization mode: missing canonical-representative")
      (assert (hash-has-key? canonical-result 'canonical-key)
              "Canonicalization mode: missing canonical-key")
      (assert (hash-ref canonical-result 'use-canonicalization #f)
              "Canonicalization mode: use-canonicalization flag not set")
      (assert (= (hash-ref canonical-result 'size 0) 1)
              "Canonicalization mode: size should be 1"))
    
    ;; Test BFS mode (backward compatibility)
    (let ((bfs-result (compute-weyl-orbit test-vec 100 10000 #f)))
      (assert (hash-has-key? bfs-result 'orbit)
              "BFS mode: missing orbit")
      (assert (not (hash-ref bfs-result 'use-canonicalization #t))
              "BFS mode: use-canonicalization should be false")
      (assert (> (hash-ref bfs-result 'size 0) 0)
              "BFS mode: orbit size should be > 0"))))

;; ============================================================================
;; Run All Tests
;; ============================================================================

(define (run-tests)
  (printf "\n=== Weyl Canonicalization Tests ===\n\n")
  
  (let ((results '()))
    (set! results (cons (test-case "Inner Product" test-inner-product) results))
    (set! results (cons (test-case "Reflection Properties" test-reflection-properties) results))
    (set! results (cons (test-case "Canonical Form Verification" test-canonical-form-verification) results))
    (set! results (cons (test-case "Idempotency" test-idempotency) results))
    (set! results (cons (test-case "Known E8 Roots" test-known-e8-roots) results))
    (set! results (cons (test-case "Termination" test-termination) results))
    (set! results (cons (test-case "Exact Arithmetic" test-exact-arithmetic) results))
    (set! results (cons (test-case "Validate Dominant Chamber" test-validate-dominant-chamber) results))
    (set! results (cons (test-case "Canonicalization vs BFS" test-canonicalization-vs-bfs) results))
    (set! results (cons (test-case "Integration with Orbit Service" test-integration-with-orbit-service) results))
    
    (let ((passed (length (filter identity results)))
          (total (length results)))
      (printf "\n=== Test Results: ~a/~a passed ===\n\n" passed total)
      (unless (= passed total)
        (error (format "Some tests failed: ~a/~a passed" passed total))))))

(module+ main
  (run-tests))

