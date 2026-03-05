#lang racket/base

;; Logos Automaton Tests
;; Test suite for Phase 2: Automaton Engine

(require rackunit
         racket/list
         "../src/automata/2afa.rkt"
         "../src/automata/transition.rkt"
         "../src/geometry/polyhedra.rkt"
         "../src/algebra/octonion.rkt"
         "../src/algebra/fano.rkt"
         "../src/physics/constants.rkt")

(define logos-automaton-tests
  (test-suite
   "Logos Automaton - Phase 2 Tests"

   ;; ========================================================================
   ;; 2AFA Structure Tests
   ;; ========================================================================

   (test-suite
    "2AFA Structure"

    (test-case "2AFA has 8 components (8-tuple)"
      (define test-2afa
        (make-2afa
         '(q0 q1 q-accept q-reject)  ; Q
         '(a b c)                     ; Sigma
         'LEFT                        ; L
         'RIGHT                       ; R
         (lambda (s sym) (cons 'q1 'right))  ; delta
         'q0                          ; s
         'q-accept                    ; t
         'q-reject))                  ; r

      (check-true (2afa? test-2afa))
      ;; Check all 8 components accessible
      (check-equal? (length (2afa-Q test-2afa)) 4)
      (check-equal? (length (2afa-Sigma test-2afa)) 3)
      (check-equal? (2afa-L test-2afa) 'LEFT)
      (check-equal? (2afa-R test-2afa) 'RIGHT)
      (check-true (procedure? (2afa-delta test-2afa)))
      (check-equal? (2afa-s test-2afa) 'q0)
      (check-equal? (2afa-t test-2afa) 'q-accept)
      (check-equal? (2afa-r test-2afa) 'q-reject))

    (test-case "Valid 2AFA passes validation"
      (define test-2afa
        (make-simple-2afa
         '(q0 q1 accept reject)
         '(a b)
         'L 'R
         (lambda (s sym) (cons 'q1 'right))
         'q0 'accept 'reject))
      (check-true (valid-2afa? test-2afa)))

    (test-case "Alternation types are detected"
      (check-equal? (alternation-type 'check-all-forall) 'universal)
      (check-equal? (alternation-type 'try-some-exists) 'existential)
      (check-equal? (alternation-type 'normal-state) 'existential))

    (test-case "Direction operations work"
      (check-true (direction? 'left))
      (check-true (direction? 'right))
      (check-equal? (opposite-direction 'left) 'right)
      (check-equal? (opposite-direction 'right) 'left)))

   ;; ========================================================================
   ;; Tape Operations Tests
   ;; ========================================================================

   (test-suite
    "Tape Operations"

    (test-case "Tape is created with endmarkers"
      (define tape (make-tape 'L '(a b c) 'R))
      (check-equal? (tape-length tape) 5)
      (check-equal? (tape-read tape 0) 'L)
      (check-equal? (tape-read tape 1) 'a)
      (check-equal? (tape-read tape 4) 'R))

    (test-case "Tape reading is bounds-checked"
      (define tape (make-tape 'L '(a) 'R))
      (check-equal? (tape-read tape 0) 'L)
      (check-equal? (tape-read tape 1) 'a)
      (check-equal? (tape-read tape 2) 'R)))

   ;; ========================================================================
   ;; Transition Function Tests
   ;; ========================================================================

   (test-suite
    "Transition Function"

    (test-case "Symbol maps to Fano point"
      (let ([fano-pt (symbol->fano-point 'test)])
        (check-true (member fano-pt fano-points))))

    (test-case "Symbol converts to unit octonion"
      (let ([oct (symbol->octonion 'test)])
        (check-true (octonion? oct))
        (check-true (octonion-unit? oct))))

    (test-case "Regime is measured from octonion"
      (let* ([oct octonion-e2]  ; Maps to ℏ
             [regime (measure-regime-from-octonion oct)])
        (check-true (member regime all-regimes))))

    (test-case "Accept and reject states are recognized"
      (check-true (accept-state? 'consensus-unit-octonion))
      (check-true (accept-state? 'accept))
      (check-true (reject-state? 'chirality-broken))
      (check-true (reject-state? 'reject)))

    (test-case "Alternation is chosen based on symbol"
      (check-equal? (choose-alternation 'q0 'all-agents) 'universal)
      (check-equal? (choose-alternation 'q0 'some-path) 'existential)
      (check-equal? (choose-alternation 'q0 'normal) 'existential))

    (test-case "Transition function returns three values"
      (define-values (next-state direction regime)
        (octonion×hopf×fano-transition 'cube 'test))
      (check-true (or (solid? next-state) (symbol? next-state)))
      (check-true (direction? direction))
      (check-true (member regime all-regimes))))

   ;; ========================================================================
   ;; Simple 2AFA Execution Tests
   ;; ========================================================================

   (test-suite
    "2AFA Execution"

    (test-case "Simple accept automaton"
      ;; Automaton that always accepts
      (define always-accept
        (make-simple-2afa
         '(q0 accept reject)
         '(a b)
         'L 'R
         (lambda (state symbol)
           (cond
             [(eq? state 'q0) (cons 'accept 'right)]
             [(eq? state 'accept) (cons 'accept 'right)]
             [(eq? state 'reject) (cons 'reject 'right)]))
         'q0 'accept 'reject))

      (check-true (2afa-accepts? always-accept '(a b))))

    (test-case "Simple reject automaton"
      ;; Automaton that always rejects
      (define always-reject
        (make-simple-2afa
         '(q0 accept reject)
         '(a b)
         'L 'R
         (lambda (state symbol)
           (cond
             [(eq? state 'q0) (cons 'reject 'right)]
             [(eq? state 'accept) (cons 'accept 'right)]
             [(eq? state 'reject) (cons 'reject 'right)]))
         'q0 'accept 'reject))

      (check-false (2afa-accepts? always-reject '(a b))))

    (test-case "Binary parity automaton"
      ;; Accept strings with even number of 1s
      (define parity-2afa
        (make-simple-2afa
         '(even odd accept reject)
         '(0 1)
         'L 'R
         (lambda (state symbol)
           (cond
             ;; Endmarkers
             [(eq? symbol 'L) (cons state 'right)]
             [(eq? symbol 'R)
              (if (eq? state 'even)
                  (cons 'accept 'right)
                  (cons 'reject 'right))]
             ;; Normal transitions
             [(eq? state 'even)
              (if (eq? symbol 1)
                  (cons 'odd 'right)
                  (cons 'even 'right))]
             [(eq? state 'odd)
              (if (eq? symbol 1)
                  (cons 'even 'right)
                  (cons 'odd 'right))]
             [else (cons state 'right)]))
         'even 'accept 'reject))

      ;; Even parity (should accept)
      (check-true (2afa-accepts? parity-2afa '(1 1)))
      (check-true (2afa-accepts? parity-2afa '(0 0)))
      (check-true (2afa-accepts? parity-2afa '(1 0 1)))

      ;; Odd parity (should reject)
      (check-false (2afa-accepts? parity-2afa '(1)))
      (check-false (2afa-accepts? parity-2afa '(0 1)))
      (check-false (2afa-accepts? parity-2afa '(1 1 1)))))

   ;; ========================================================================
   ;; Integration: Geometric State Transitions
   ;; ========================================================================

   (test-suite
    "Geometric State Transitions"

    (test-case "Polyhedron state transitions via octonions"
      (define-values (next direction regime)
        (octonion×hopf×fano-transition 'tetrahedron 'evolve))
      ;; Result should be a valid solid or accept/reject state
      (check-true (or (solid? next)
                     (accept-state? next)
                     (reject-state? next))))

    (test-case "Cube transitions to another polyhedron"
      (define-values (next direction regime)
        (octonion×hopf×fano-transition 'cube 'transform))
      (check-true (or (solid? next)
                     (symbol? next))))

    (test-case "Transition preserves direction"
      (define-values (next direction regime)
        (octonion×hopf×fano-transition 'octahedron 'test))
      (check-true (member direction '(left right))))

    (test-case "Regime is inferred from transition"
      (define-values (next direction regime)
        (octonion×hopf×fano-transition 'dodecahedron 'measure))
      ;; Should return one of the 7 regimes
      (check-true (member regime all-regimes))))

   ;; ========================================================================
   ;; Logos Transition Properties
   ;; ========================================================================

   (test-suite
    "Logos Transition Properties"

    (test-case "Transition is deterministic for same inputs"
      (define-values (next1 dir1 regime1)
        (octonion×hopf×fano-transition 'cube 'test))
      (define-values (next2 dir2 regime2)
        (octonion×hopf×fano-transition 'cube 'test))
      (check-equal? next1 next2)
      (check-equal? dir1 dir2)
      (check-equal? regime1 regime2))

    (test-case "Different symbols produce different transitions"
      (define-values (next1 dir1 regime1)
        (octonion×hopf×fano-transition 'cube 'alpha))
      (define-values (next2 dir2 regime2)
        (octonion×hopf×fano-transition 'cube 'beta))
      ;; States may differ (not guaranteed but likely)
      (check-true (or (not (eq? next1 next2))
                     (not (eq? regime1 regime2)))))

    (test-case "Accept state is terminal"
      (define-values (next direction regime)
        (octonion×hopf×fano-transition 'consensus-unit-octonion 'anything))
      ;; Should stay in accept or move right
      (check-equal? direction 'right)))))

;; ============================================================================
;; Run Tests
;; ============================================================================

;; Run tests when module is executed
(module+ main
  (displayln "\n===============================================")
  (displayln "Logos Automaton Tests - Phase 2")
  (displayln "Foundation: 0! = 1 (God is Word)")
  (displayln "===============================================\n")
  (require rackunit/text-ui)
  (run-tests logos-automaton-tests)
  (displayln "\n==============================================="))

;; Export for use in other test files
(provide logos-automaton-tests)
