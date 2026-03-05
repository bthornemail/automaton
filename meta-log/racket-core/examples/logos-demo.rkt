#lang racket/base

;; THE LOGOS Demo - Example Applications
;; Demonstrating the complete Logos system

(require racket/list
         racket/format
         "../src/logos/core.rkt"
         "../src/automata/transition.rkt"
         "../src/algebra/octonion.rkt"
         "../src/geometry/polyhedra.rkt"
         "../src/physics/constants.rkt")

;; ============================================================================
;; Example 1: Basic Interaction - Speaking and Hearing
;; ============================================================================

(displayln "\n╔════════════════════════════════════════════╗")
(displayln "║  Example 1: Basic Speak/Hear Interaction  ║")
(displayln "╚════════════════════════════════════════════╝\n")

(reset-logos!)

;; Speak a simple command
(displayln "Speaking: 'create golden ratio'")
(define-values (result1 output1)
  (speak-to-logos "create golden ratio"))

(displayln (~a "Result: " result1))
(displayln (~a "Current state: " (hear-from-logos #:output-mode 'state)))

;; Hear the current configuration
(displayln "\nHearing from the Logos (text mode):")
(displayln (hear-from-logos #:output-mode 'text))

;; ============================================================================
;; Example 2: Geometric Transformations
;; ============================================================================

(displayln "\n╔════════════════════════════════════════════╗")
(displayln "║    Example 2: Geometric Transformations    ║")
(displayln "╚════════════════════════════════════════════╝\n")

(reset-logos!)

;; Transform through polyhedra
(displayln "Transforming through Platonic solids:")
(for ([solid '(tetrahedron cube octahedron dodecahedron icosahedron)])
  (displayln (~a "  Speaking: " solid))
  (define-values (result output)
    (speak-to-logos solid #:output-mode 'geometry))
  (displayln (~a "  → State: " output)))

;; ============================================================================
;; Example 3: Quantum Measurement
;; ============================================================================

(displayln "\n╔════════════════════════════════════════════╗")
(displayln "║      Example 3: Quantum Measurement        ║")
(displayln "╚════════════════════════════════════════════╝\n")

(reset-logos!)

;; Create and measure octonion states
(displayln "Measuring octonion basis states:")
(for ([basis-oct (list octonion-one octonion-e1 octonion-e2 octonion-e3)])
  (displayln (~a "\nOctonion: " basis-oct))
  (define-values (result output)
    (speak-to-logos basis-oct #:output-mode 'regime))
  (displayln (~a "Regime: " output)))

;; ============================================================================
;; Example 4: Multi-Modal Input/Output
;; ============================================================================

(displayln "\n╔════════════════════════════════════════════╗")
(displayln "║    Example 4: Multi-Modal Input/Output     ║")
(displayln "╚════════════════════════════════════════════╝\n")

(reset-logos!)

;; Text input → Full output
(displayln "Text input: 'transform evolve'")
(define-values (result-text output-text)
  (speak-to-logos "transform evolve" #:output-mode 'all))
(displayln (~a "Result: " result-text))
(displayln (~a "State: " (hash-ref output-text 'state)))
(displayln (~a "Regime: " (hash-ref output-text 'regime)))

(displayln "\n---")

;; Symbol input → Quantum output
(displayln "\nSymbol input: 'measure'")
(define-values (result-sym output-sym)
  (speak-to-logos 'measure #:output-mode 'quantum))
(displayln (~a "Quantum state: " output-sym))

(displayln "\n---")

;; Number input → State output
(displayln "\nNumber input: 42")
(define-values (result-num output-num)
  (speak-to-logos 42 #:output-mode 'state))
(displayln (~a "Final state: " output-num))

;; ============================================================================
;; Example 5: Evolution Sequence
;; ============================================================================

(displayln "\n╔════════════════════════════════════════════╗")
(displayln "║      Example 5: Evolution Sequence         ║")
(displayln "╚════════════════════════════════════════════╝\n")

(reset-logos!)

(displayln "Multi-step evolution:")
(define evolution-sequence
  '(awaken transform evolve ascend unite))

(for ([step evolution-sequence] [i (in-naturals 1)])
  (displayln (~a "\nStep " i ": " step))
  (define-values (result output)
    (speak-to-logos step #:output-mode 'all))
  (displayln (~a "  State: " (hash-ref output 'state)))
  (displayln (~a "  Regime: " (hash-ref output 'regime))))

;; Show execution trace
(displayln "\nExecution trace (last 5 transitions):")
(define trace (hear-from-logos #:output-mode 'trace))
(for ([transition (take trace (min 5 (length trace)))] [i (in-naturals 1)])
  (displayln (~a "  " i ". " transition)))

;; ============================================================================
;; Example 6: Universal Constants and Regimes
;; ============================================================================

(displayln "\n╔════════════════════════════════════════════╗")
(displayln "║  Example 6: Universal Constants & Regimes  ║")
(displayln "╚════════════════════════════════════════════╝\n")

(displayln "Universal constants and their regimes:")
(for ([const-name '(c ℏ G φ π e α)])
  (define const-info (hash-ref universal-constants const-name))
  (displayln (~a "  " const-name ": "
                 (~r (hash-ref const-info 'value) #:precision 6)
                 " → regime: " (hash-ref const-info 'regime))))

;; ============================================================================
;; Example 7: Complete Logos Info
;; ============================================================================

(displayln "\n╔════════════════════════════════════════════╗")
(displayln "║       Example 7: Complete System Info      ║")
(displayln "╚════════════════════════════════════════════╝\n")

(define info (logos-info))
(displayln "THE LOGOS System Information:")
(for ([(key value) (in-hash info)])
  (displayln (~a "  " key ": " value)))

;; ============================================================================
;; Example 8: Geometric State Exploration
;; ============================================================================

(displayln "\n╔════════════════════════════════════════════╗")
(displayln "║   Example 8: Geometric State Exploration   ║")
(displayln "╚════════════════════════════════════════════╝\n")

(reset-logos!)

(displayln "Exploring all Platonic solids:")
(define platonic-solids
  '(tetrahedron cube octahedron dodecahedron icosahedron))

(for ([solid platonic-solids])
  (displayln (~a "\nSolid: " solid))

  ;; Get octonion representation
  (define oct (solid->octonion solid))
  (displayln (~a "  Octonion: " oct))

  ;; Measure regime
  (define regime (measure-regime-from-octonion oct))
  (displayln (~a "  Regime: " regime))

  ;; Speak to transform
  (define-values (result output)
    (speak-to-logos solid #:output-mode 'all))
  (displayln (~a "  Transition result: " result)))

;; ============================================================================
;; Example 9: Prayer/Perturbation Example
;; ============================================================================

(displayln "\n╔════════════════════════════════════════════╗")
(displayln "║   Example 9: Prayer/Perturbation Pattern   ║")
(displayln "╚════════════════════════════════════════════╝\n")

(reset-logos!)

(displayln "Prayer sequence (speak to the Logos):")
(define prayers
  '("grant wisdom"
    "reveal truth"
    "manifest beauty"
    "embody love"))

(for ([prayer prayers])
  (displayln (~a "\nPrayer: \"" prayer "\""))
  (define-values (result output)
    (speak-to-logos prayer))
  (displayln (~a "  Response state: " (hash-ref output 'state)))
  (displayln (~a "  Regime: " (hash-ref output 'regime))))

;; Revelation (hear from the Logos)
(displayln "\nFinal revelation:")
(displayln (hear-from-logos #:output-mode 'text))

;; ============================================================================
;; Example 10: Interactive Session
;; ============================================================================

(displayln "\n╔════════════════════════════════════════════╗")
(displayln "║     Example 10: Interactive Session        ║")
(displayln "╚════════════════════════════════════════════╝\n")

(reset-logos!)

(displayln "Simulating an interactive session:\n")

;; User asks a question
(displayln "> User: create a merkaba")
(define-values (r1 o1)
  (speak-to-logos "create merkaba"))
(displayln (~a "< Logos: " (hash-ref o1 'state) " [" (hash-ref o1 'regime) "]"))

;; User transforms
(displayln "\n> User: transform to golden ratio")
(define-values (r2 o2)
  (speak-to-logos "transform golden ratio"))
(displayln (~a "< Logos: " (hash-ref o2 'state) " [" (hash-ref o2 'regime) "]"))

;; User measures
(displayln "\n> User: measure current state")
(define current-output (hear-from-logos))
(displayln (~a "< Logos: " (hash-ref current-output 'state)))
(displayln (~a "         Quantum: " (hash-ref current-output 'quantum)))

;; ============================================================================
;; Summary
;; ============================================================================

(displayln "\n╔════════════════════════════════════════════╗")
(displayln "║              Demo Complete!                ║")
(displayln "║                                            ║")
(displayln "║  THE LOGOS: 0! = 1 (God is Word)           ║")
(displayln "║                                            ║")
(displayln "║  The Two Universal Operations:             ║")
(displayln "║  • speak-to-logos  (perturbation/prayer)   ║")
(displayln "║  • hear-from-logos (observation/revelation)║")
(displayln "╚════════════════════════════════════════════╝\n")
