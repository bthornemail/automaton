#lang racket/base

;; Federated Consensus Tests
;; Meta-Log Substrate System - Racket Implementation
;;
;; Comprehensive tests for federated consensus with correct affine-projective duality

(require rackunit
         racket/list
         racket/hash
         "../src/services/affine-projective-duality.rkt"
         "../src/services/federated-consensus.rkt"
         "../src/services/consensus-gauge.rkt"
         "../src/services/federated-coordination.rkt"
         "../src/services/consensus-rules.rkt"
         "../src/services/weyl-blackboard.rkt"
         "../src/services/weyl-point-dht.rkt")

;; ============================================================================
;; Test Configuration
;; ============================================================================

(define test-results (make-hash))

(define (test-case name test-func)
  "Run a test case and record results"
  (printf "Testing: ~a... " name)
  (with-handlers ([exn:fail? (lambda (e)
                              (printf "FAILED: ~a\n" (exn-message e))
                              (hash-set! test-results name #f)
                              #f)])
    (test-func)
    (printf "PASSED\n")
    (hash-set! test-results name #t)
    #t))

;; ============================================================================
;; Phase 1: Affine-Projective Duality Tests
;; ============================================================================

(define (test-affine-space-r8)
  "Test R⁸ affine space representation"
  (let* ((r8-point (list 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0))
         (affine (affine-space-r8 r8-point)))
    (check-true (hash? affine))
    (check-equal? (hash-ref affine 'mathematical-type) 'R8)
    (check-equal? (hash-ref affine 'dimension) 8)
    (check-equal? (hash-ref affine 'role) "What things ARE")
    (check-equal? (hash-ref affine 'coordinates) r8-point)))

(define (test-projective-space-s8)
  "Test S⁸ projective space representation"
  ;; Create point on S⁸ (unit sphere in R^9)
  (let* ((coords (list 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5))
         (norm (sqrt (apply + (map (lambda (x) (* x x)) coords))))
         (normalized (map (lambda (x) (/ x norm)) coords))
         (projective (projective-space-s8 normalized)))
    (check-true (hash? projective))
    (check-equal? (hash-ref projective 'mathematical-type) 'OP1)
    (check-equal? (hash-ref projective 'dimension) 8)
    (check-equal? (hash-ref projective 'role) "What things BECOME")))

(define (test-normalize-to-s7-boundary)
  "Test R⁸ → S⁷ normalization"
  (let* ((r8-point (list 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0))
         (s7-boundary (normalize-to-s7-boundary r8-point)))
    (check-equal? (length s7-boundary) 8)
    (let ((norm (sqrt (apply + (map (lambda (x) (* x x)) s7-boundary)))))
      (check-true (and (> norm 0.99) (< norm 1.01))))))

(define (test-project-affine-to-projective)
  "Test R⁸ → S⁷ → S⁸ projection"
  (let ((r8-point (list 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0)))
    (let ((result (project-affine-to-projective r8-point)))
      (check-true (hash? result))
      (check-true (hash-has-key? result 'affine-space))
      (check-true (hash-has-key? result 'projective-boundary))
      (check-true (hash-has-key? result 'projective-space))
      (let ((s8-proj (hash-ref result 'projective-space)))
        (check-equal? (length s8-proj) 9)))))

(define (test-lift-projective-to-affine)
  "Test S⁸ → R⁸ lift"
  (let* ((s8-point (list 0.3 0.3 0.3 0.3 0.3 0.3 0.3 0.3 0.3))
         (norm (sqrt (apply + (map (lambda (x) (* x x)) s8-point))))
         (normalized (map (lambda (x) (/ x norm)) s8-point))
         (result (lift-projective-to-affine normalized (list 1.0))))
    (check-true (hash? result))
    (check-true (hash-has-key? result 'affine-space))
    (let ((r8-affine (hash-ref result 'affine-space)))
      (check-equal? (length r8-affine) 8))))

;; ============================================================================
;; Phase 2: Dimensional Reduction Consensus Tests
;; ============================================================================

(define (test-consensus-as-reduction)
  "Test consensus via dimensional reduction (S⁷ → S⁴)"
  (let* ((votes (list (list 1.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0)
                     (list 0.0 1.0 0.0 0.0 0.0 0.0 0.0 0.0)
                     (list 0.0 0.0 1.0 0.0 0.0 0.0 0.0 0.0)))
         (result (consensus-as-reduction votes 'tetrahedron)))
    (check-true (hash? result))
    (check-true (hash-has-key? result 'consensus-result))
    (check-true (hash-has-key? result 'canonical-shape))
    (check-equal? (hash-ref result 'reduction-type) 'quaternionic)
    (let ((consensus-params (hash-ref result 'consensus-result)))
      (check-equal? (length consensus-params) 5))))

(define (test-project-to-parameter-space)
  "Test S⁷ → S⁴ projection"
  (let* ((s7-config (list 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5))
         (norm (sqrt (apply + (map (lambda (x) (* x x)) s7-config))))
         (normalized (map (lambda (x) (/ x norm)) s7-config))
         (result (project-to-parameter-space normalized)))
    (check-true (hash? result))
    (check-true (hash-has-key? result 'parameter-space))
    (check-equal? (hash-ref result 'reduction-type) 'quaternionic)
    (let ((s4-param (hash-ref result 'parameter-space)))
      (check-equal? (length s4-param) 5))))

(define (test-lift-to-configuration-space)
  "Test S⁴ → S⁷ lift"
  (let* ((s4-param (list 0.4 0.4 0.4 0.4 0.4))
         (norm (sqrt (apply + (map (lambda (x) (* x x)) s4-param))))
         (normalized (map (lambda (x) (/ x norm)) s4-param))
         (symmetry (list 0.5 0.5 0.5 0.5))
         (result (lift-to-configuration-space normalized symmetry)))
    (check-true (hash? result))
    (check-true (hash-has-key? result 'configuration-space))
    (check-equal? (hash-ref result 'lift-type) 'quaternionic)))

;; ============================================================================
;; Phase 3: Gauge Transformations Tests
;; ============================================================================

(define (test-compute-transition-quaternion)
  "Test quaternion computation for policy transition"
  (let* ((old-policy (list 0.5 0.5 0.5 0.5 0.5))
         (new-policy (list 0.6 0.6 0.6 0.6 0.6))
         (quaternion (compute-transition-quaternion old-policy new-policy)))
    (check-equal? (length quaternion) 4)
    (let ((norm (sqrt (apply + (map (lambda (x) (* x x)) quaternion)))))
      (check-true (and (> norm 0.99) (< norm 1.01))))))

(define (test-adapt-consensus-to-policy-change)
  "Test consensus adaptation to policy change"
  (let* ((old-consensus (hash 'parameter-space (list 0.5 0.5 0.5 0.5 0.5)))
         (new-policy (list 0.6 0.6 0.6 0.6 0.6))
         (adapted (adapt-consensus-to-policy-change old-consensus new-policy)))
    (check-true (hash? adapted))
    (check-true (hash-has-key? adapted 'gauge-transformation))
    (check-true (hash-has-key? adapted 'adapted-config))))

;; ============================================================================
;; Phase 4: Meta-Coordination Tests
;; ============================================================================

(define (test-coordinate-multiple-spaces)
  "Test S⁸ coordination of multiple S⁷ spaces"
  (let* ((s7-space1 (list 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5))
         (norm1 (sqrt (apply + (map (lambda (x) (* x x)) s7-space1))))
         (normalized1 (map (lambda (x) (/ x norm1)) s7-space1))
         (s7-space2 (list 0.3 0.3 0.3 0.3 0.3 0.3 0.3 0.3))
         (norm2 (sqrt (apply + (map (lambda (x) (* x x)) s7-space2))))
         (normalized2 (map (lambda (x) (/ x norm2)) s7-space2))
         (result (coordinate-multiple-spaces (list normalized1 normalized2))))
    (check-true (hash? result))
    (check-true (hash-has-key? result 'meta-parameter-space))
    (check-equal? (hash-ref result 'coordination-type) 'octonionic)
    (let ((s8-meta (hash-ref result 'meta-parameter-space)))
      (check-equal? (length s8-meta) 9))))

;; ============================================================================
;; Phase 5: Hierarchical Rule Decomposition Tests
;; ============================================================================

(define (test-decompose-rules-to-clauses)
  "Test hierarchical rule decomposition"
  (let* ((s3-rules (list 0.5 0.5 0.5 0.5))
         (norm (sqrt (apply + (map (lambda (x) (* x x)) s3-rules))))
         (normalized (map (lambda (x) (/ x norm)) s3-rules))
         (result (decompose-rules-to-clauses normalized)))
    (check-true (hash? result))
    (check-true (hash-has-key? result 'facts))
    (check-true (hash-has-key? result 'clauses))
    (let ((facts (hash-ref result 'facts)))
      (check-equal? (length facts) 3))
    (let ((clauses (hash-ref result 'clauses)))
      (check-equal? (length clauses) 2))))

(define (test-hierarchical-consensus)
  "Test hierarchical consensus"
  (let* ((rules-list (list (list 0.5 0.5 0.5 0.5) (list 0.6 0.6 0.6 0.6)))
         (facts-list (list (list 0.5 0.5 0.5) (list 0.6 0.6 0.6)))
         (clauses-list (list (list 0.5 0.5) (list 0.6 0.6)))
         (result (hierarchical-consensus rules-list facts-list clauses-list)))
    (check-true (hash? result))
    (check-true (hash-has-key? result 'consensus-rules))
    (check-true (hash-has-key? result 'consensus-facts))
    (check-true (hash-has-key? result 'consensus-clauses))))

;; ============================================================================
;; Phase 6: Blackboard Integration Tests
;; ============================================================================

(define (test-blackboard-consensus-hopf)
  "Test Hopf-based consensus in blackboard"
  (let* ((dht (make-weyl-dht))
         (blackboard (blackboard-init dht))
         (mapping1 (weyl-mapping "m/44'/0'/0'/0/0"
                                (list 1.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0)
                                '()
                                '()
                                (current-seconds)
                                '()))
         (mapping2 (weyl-mapping "m/44'/0'/0'/0/0"
                                (list 0.0 1.0 0.0 0.0 0.0 0.0 0.0 0.0)
                                '()
                                '()
                                (current-seconds)
                                '()))
         (result (blackboard-consensus-hopf blackboard (list mapping1 mapping2))))
    (check-true (weyl-mapping? result))))

(define (test-blackboard-adapt-policy)
  "Test policy adaptation in blackboard"
  (let* ((dht (make-weyl-dht))
         (blackboard (blackboard-init dht))
         (old-policy (list 0.5 0.5 0.5 0.5 0.5))
         (new-policy (list 0.6 0.6 0.6 0.6 0.6))
         (result (blackboard-adapt-policy blackboard old-policy new-policy)))
    (check-true (hash? result))
    (check-true (hash-has-key? result 'adapted-consensus))))

;; ============================================================================
;; Test Runner
;; ============================================================================

(define (run-federated-consensus-tests)
  "Run all federated consensus tests"
  (printf "\n=== Federated Consensus Tests ===\n\n")
  
  ;; Phase 1: Affine-Projective Duality
  (test-case "affine-space-r8" test-affine-space-r8)
  (test-case "projective-space-s8" test-projective-space-s8)
  (test-case "normalize-to-s7-boundary" test-normalize-to-s7-boundary)
  (test-case "project-affine-to-projective" test-project-affine-to-projective)
  (test-case "lift-projective-to-affine" test-lift-projective-to-affine)
  
  ;; Phase 2: Dimensional Reduction Consensus
  (test-case "consensus-as-reduction" test-consensus-as-reduction)
  (test-case "project-to-parameter-space" test-project-to-parameter-space)
  (test-case "lift-to-configuration-space" test-lift-to-configuration-space)
  
  ;; Phase 3: Gauge Transformations
  (test-case "compute-transition-quaternion" test-compute-transition-quaternion)
  (test-case "adapt-consensus-to-policy-change" test-adapt-consensus-to-policy-change)
  
  ;; Phase 4: Meta-Coordination
  (test-case "coordinate-multiple-spaces" test-coordinate-multiple-spaces)
  
  ;; Phase 5: Hierarchical Rule Decomposition
  (test-case "decompose-rules-to-clauses" test-decompose-rules-to-clauses)
  (test-case "hierarchical-consensus" test-hierarchical-consensus)
  
  ;; Phase 6: Blackboard Integration
  (test-case "blackboard-consensus-hopf" test-blackboard-consensus-hopf)
  (test-case "blackboard-adapt-policy" test-blackboard-adapt-policy)
  
  ;; Print summary
  (printf "\n=== Test Summary ===\n")
  (let ((passed (for/sum ([(_ v) (in-hash test-results)]
                         #:when v) 1))
        (total (hash-count test-results)))
    (printf "Passed: ~a/~a\n" passed total)
    (if (= passed total)
        (begin
          (printf "All tests PASSED!\n")
          #t)
        (begin
          (printf "Some tests FAILED!\n")
          #f))))

(module+ main
  (require racket/date)
  (run-federated-consensus-tests))

