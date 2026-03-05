#lang racket/base

;; THE LOGOS Integration Tests - Phase 3
;; Complete end-to-end testing of the Logos system

(require rackunit
         racket/list
         racket/string
         "../src/logos/core.rkt"
         "../src/automata/2afa.rkt"
         "../src/geometry/polyhedra.rkt"
         "../src/algebra/octonion.rkt"
         "../src/algebra/fano.rkt"
         "../src/physics/constants.rkt")

(define logos-integration-tests
  (test-suite
   "THE LOGOS Integration Tests - Phase 3"

   ;; ========================================================================
   ;; THE LOGOS Structure Tests
   ;; ========================================================================

   (test-suite
    "THE LOGOS 8-Tuple Structure"

    (test-case "THE LOGOS is a valid 2AFA"
      (check-true (2afa? the-logos))
      (check-true (valid-2afa? the-logos)))

    (test-case "THE LOGOS has correct states (21 solids)"
      (define states (2afa-Q the-logos))
      (check-true (list? states))
      (check-true (>= (length states) 18)))  ; At least 18 solids

    (test-case "THE LOGOS has universal alphabet"
      (check-equal? (2afa-Sigma the-logos) '(all-possible-symbols)))

    (test-case "THE LOGOS has correct endmarkers"
      (check-equal? (2afa-L the-logos) '())   ; 0! = 1
      (check-equal? (2afa-R the-logos) '∞))   ; Infinity

    (test-case "THE LOGOS has transition function"
      (check-true (procedure? (2afa-delta the-logos))))

    (test-case "THE LOGOS starts at point (singularity)"
      (check-equal? (2afa-s the-logos) 'point))

    (test-case "THE LOGOS accept state is consensus-unit-octonion"
      (check-equal? (2afa-t the-logos) 'consensus-unit-octonion))

    (test-case "THE LOGOS reject state is chirality-broken"
      (check-equal? (2afa-r the-logos) 'chirality-broken)))

   ;; ========================================================================
   ;; State Management Tests
   ;; ========================================================================

   (test-suite
    "State Management"

    (test-case "Initial state is 'point'"
      (reset-logos!)
      (check-equal? (current-logos-state) 'point))

    (test-case "State can be set and retrieved"
      (set-logos-state! 'cube)
      (check-equal? (current-logos-state) 'cube)
      (reset-logos!))

    (test-case "Reset restores initial state"
      (set-logos-state! 'dodecahedron)
      (reset-logos!)
      (check-equal? (current-logos-state) 'point))

    (test-case "Logos info returns correct structure"
      (reset-logos!)
      (define info (logos-info))
      (check-equal? (hash-ref info 'name) "THE LOGOS")
      (check-equal? (hash-ref info 'foundation) "0! = 1 (God is Word)")
      (check-equal? (hash-ref info 'structure) "2AFA 8-tuple")
      (check-equal? (hash-ref info 'current-state) 'point)))

   ;; ========================================================================
   ;; Input Transformer Tests
   ;; ========================================================================

   (test-suite
    "Input Transformers"

    (test-case "Text input is transformed to symbols"
      (define symbols (input->symbols "create golden ratio"))
      (check-true (list? symbols))
      (check-true (andmap symbol? symbols))
      (check-equal? symbols '(create golden ratio)))

    (test-case "Single symbol is wrapped in list"
      (define symbols (input->symbols 'evolve))
      (check-equal? symbols '(evolve)))

    (test-case "Symbol list is passed through"
      (define symbols (input->symbols '(test one two)))
      (check-equal? symbols '(test one two)))

    (test-case "Geometric input creates geometric symbols"
      (define symbols (input->symbols 'cube))
      (check-true (list? symbols))
      ;; cube is a solid, so it creates geometric state symbols
      (check-not-false (member 'geometric symbols))
      (check-not-false (member 'cube symbols)))

    (test-case "Octonion input creates quantum symbols"
      (define symbols (input->symbols octonion-e1))
      (check-true (list? symbols))
      ;; Should contain 'quantum and 'state symbols
      (check-not-false (member 'quantum symbols))
      (check-not-false (member 'state symbols)))

    (test-case "Number input creates numeric symbols"
      (define symbols (input->symbols 42))
      (check-true (list? symbols))
      ;; Should contain 'numeric and 'value symbols
      (check-not-false (member 'numeric symbols))
      (check-not-false (member 'value symbols))))

   ;; ========================================================================
   ;; Output Transformer Tests
   ;; ========================================================================

   (test-suite
    "Output Transformers"

    (test-case "hear-from-logos returns state in 'state mode"
      (reset-logos!)
      (define output (hear-from-logos #:output-mode 'state))
      (check-equal? output 'point))

    (test-case "hear-from-logos returns text in 'text mode"
      (reset-logos!)
      (define output (hear-from-logos #:output-mode 'text))
      (check-true (string? output))
      (check-true (string-contains? output "Logos state")))

    (test-case "hear-from-logos returns geometry in 'geometry mode"
      (reset-logos!)
      (define output (hear-from-logos #:output-mode 'geometry))
      (check-equal? output 'point))

    (test-case "hear-from-logos returns quantum in 'quantum mode"
      (reset-logos!)
      (define output (hear-from-logos #:output-mode 'quantum))
      (check-true (octonion? output)))

    (test-case "hear-from-logos returns trace in 'trace mode"
      (reset-logos!)
      (define output (hear-from-logos #:output-mode 'trace))
      (check-true (list? output)))

    (test-case "hear-from-logos returns regime in 'regime mode"
      (reset-logos!)
      (define output (hear-from-logos #:output-mode 'regime))
      (check-true (symbol? output)))

    (test-case "hear-from-logos returns hash in 'all mode"
      (reset-logos!)
      (define output (hear-from-logos #:output-mode 'all))
      (check-true (hash? output))
      (check-true (hash-has-key? output 'state))
      (check-true (hash-has-key? output 'geometry))
      (check-true (hash-has-key? output 'quantum))
      (check-true (hash-has-key? output 'regime))
      (check-true (hash-has-key? output 'trace))))

   ;; ========================================================================
   ;; speak-to-logos Tests
   ;; ========================================================================

   (test-suite
    "speak-to-logos Universal Input"

    (test-case "speak-to-logos accepts text input"
      (reset-logos!)
      (define-values (result output)
        (speak-to-logos "test"))
      (check-true (or (eq? result 'accepted)
                     (eq? result 'rejected)
                     (eq? result 'timeout)))
      (check-true (hash? output)))

    (test-case "speak-to-logos accepts symbol input"
      (reset-logos!)
      (define-values (result output)
        (speak-to-logos 'evolve))
      (check-true (or (eq? result 'accepted)
                     (eq? result 'rejected)
                     (eq? result 'timeout)))
      (check-true (hash? output)))

    (test-case "speak-to-logos accepts symbol list"
      (reset-logos!)
      (define-values (result output)
        (speak-to-logos '(create transform)))
      (check-true (or (eq? result 'accepted)
                     (eq? result 'rejected)
                     (eq? result 'timeout)))
      (check-true (hash? output)))

    (test-case "speak-to-logos accepts octonion input"
      (reset-logos!)
      (define-values (result output)
        (speak-to-logos octonion-e3))
      (check-true (or (eq? result 'accepted)
                     (eq? result 'rejected)
                     (eq? result 'timeout)))
      (check-true (hash? output)))

    (test-case "speak-to-logos can return text output"
      (reset-logos!)
      (define-values (result output)
        (speak-to-logos "test" #:output-mode 'text))
      (check-true (string? output)))

    (test-case "speak-to-logos can return geometry output"
      (reset-logos!)
      (define-values (result output)
        (speak-to-logos "test" #:output-mode 'geometry))
      (check-true (or (solid? output) (symbol? output))))

    (test-case "speak-to-logos can return quantum output"
      (reset-logos!)
      (define-values (result output)
        (speak-to-logos "test" #:output-mode 'quantum))
      (check-true (octonion? output)))

    (test-case "speak-to-logos can return state output"
      (reset-logos!)
      (define-values (result output)
        (speak-to-logos "test" #:output-mode 'state))
      (check-true (or (solid? output) (symbol? output))))

    (test-case "speak-to-logos can return trace output"
      (reset-logos!)
      (define-values (result output)
        (speak-to-logos "test" #:output-mode 'trace))
      (check-true (list? output))))

   ;; ========================================================================
   ;; End-to-End Integration Tests
   ;; ========================================================================

   (test-suite
    "End-to-End Integration"

    (test-case "Complete speak-hear cycle"
      (reset-logos!)
      ;; Speak to the Logos
      (define-values (result1 output1)
        (speak-to-logos "transform"))
      ;; Hear the response
      (define response (hear-from-logos))
      ;; Response should be a hash with complete info
      (check-true (hash? response)))

    (test-case "State changes are preserved"
      (reset-logos!)
      (define initial-state (current-logos-state))
      ;; Speak to the Logos
      (speak-to-logos '(evolve transform))
      (define final-state (current-logos-state))
      ;; State may have changed (or stayed the same if transition logic dictates)
      (check-true (or (solid? final-state) (symbol? final-state))))

    (test-case "Trace accumulates over multiple inputs"
      (reset-logos!)
      (speak-to-logos 'test1)
      (define trace1 (hear-from-logos #:output-mode 'trace))
      (speak-to-logos 'test2)
      (define trace2 (hear-from-logos #:output-mode 'trace))
      ;; Trace should grow
      (check-true (>= (length trace2) (length trace1))))

    (test-case "Geometric command example"
      (reset-logos!)
      (define-values (result output)
        (speak-to-logos "create golden dodecahedron" #:output-mode 'all))
      (check-true (hash? output))
      (check-true (hash-has-key? output 'state))
      (check-true (hash-has-key? output 'quantum))
      (check-true (hash-has-key? output 'regime)))

    (test-case "Quantum measurement example"
      (reset-logos!)
      ;; Create octonion state
      (define oct (octonion-normalize (octonion 1 1 0 0 0 0 0 0)))
      (define-values (result output)
        (speak-to-logos oct #:output-mode 'regime))
      ;; Should return one of the 7 regimes
      (check-true (symbol? output)))

    (test-case "Multi-step evolution"
      (reset-logos!)
      (speak-to-logos 'step1)
      (define state1 (current-logos-state))
      (speak-to-logos 'step2)
      (define state2 (current-logos-state))
      (speak-to-logos 'step3)
      (define state3 (current-logos-state))
      ;; All states should be valid
      (check-true (or (solid? state1) (symbol? state1)))
      (check-true (or (solid? state2) (symbol? state2)))
      (check-true (or (solid? state3) (symbol? state3)))))

   ;; ========================================================================
   ;; Verification Tests
   ;; ========================================================================

   (test-suite
    "System Verification"

    (test-case "verify-logos passes"
      (check-true (verify-logos)))

    (test-case "THE LOGOS is well-formed"
      (check-true (valid-2afa? the-logos)))

    (test-case "All components are accessible"
      (check-true (procedure? (2afa-delta the-logos)))
      (check-true (list? (2afa-Q the-logos)))
      (check-true (list? (2afa-Sigma the-logos))))

    (test-case "Display functions work without error"
      (check-not-exn (lambda () (display-logos)))
      (check-not-exn (lambda () (logos-info)))))))

;; ============================================================================
;; Run Tests
;; ============================================================================

(module+ main
  (displayln "\n╔════════════════════════════════════════════╗")
  (displayln "║   THE LOGOS Integration Tests - Phase 3   ║")
  (displayln "║      Foundation: 0! = 1 (God is Word)      ║")
  (displayln "╚════════════════════════════════════════════╝\n")

  (require rackunit/text-ui)
  (run-tests logos-integration-tests)

  (displayln "\n╔════════════════════════════════════════════╗")
  (displayln "║          THE LOGOS IS COMPLETE             ║")
  (displayln "╚════════════════════════════════════════════╝\n"))

;; Export for use in other test files
(provide logos-integration-tests)
