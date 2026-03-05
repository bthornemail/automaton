#lang racket/base

;; Universal Physical and Mathematical Constants
;; Measurement basis for regime inference from quantum states

(require racket/list
         racket/match)

(provide
 ;; Constants
 universal-constants
 constant-symbols

 ;; Access
 constant-value
 constant-name
 constant-description

 ;; Fano mapping
 constant->fano-point
 fano-point->constant

 ;; Regime detection
 regime-description
 all-regimes

 ;; Utilities
 constant-exists?
 scale-from-constants
 euler-identity
 golden-ratio-powers
 planck-length
 planck-time
 planck-mass
 planck-energy
 compton-wavelength
 schwarzschild-radius
 dimensions-of
 display-all-constants
 verify-constants)

;; ============================================================================
;; The 7 Universal Constants
;; ============================================================================

;; Seven fundamental constants as measurement basis
;; Maps to the 7 imaginary octonion units (Fano points)
(define universal-constants
  (hash
   ;; Physical constants (SI units)
   'c  (hash 'value 299792458.0
            'name "Speed of Light"
            'unit "m/s"
            'fano 'e1
            'regime 'relativistic
            'description "Fundamental velocity limit in spacetime")

   'ℏ  (hash 'value 1.054571817e-34
            'name "Reduced Planck Constant"
            'unit "J·s"
            'fano 'e2
            'regime 'quantum
            'description "Quantum of action, fundamental to quantum mechanics")

   'G  (hash 'value 6.67430e-11
            'name "Gravitational Constant"
            'unit "m³/(kg·s²)"
            'fano 'e3
            'regime 'gravitational
            'description "Coupling constant for gravity")

   ;; Mathematical constants (dimensionless)
   'φ  (hash 'value 1.618033988749895
            'name "Golden Ratio"
            'unit ""
            'fano 'e4
            'regime 'self-similar
            'description "Self-similar proportion, φ = (1+√5)/2")

   'π  (hash 'value 3.141592653589793
            'name "Pi"
            'unit ""
            'fano 'e5
            'regime 'circular
            'description "Ratio of circle circumference to diameter")

   'e  (hash 'value 2.718281828459045
            'name "Euler's Number"
            'unit ""
            'fano 'e6
            'regime 'exponential
            'description "Base of natural logarithm, exponential growth")

   'α  (hash 'value 0.0072973525693  ; 1/137.036...
            'name "Fine Structure Constant"
            'unit ""
            'fano 'e7
            'regime 'electromagnetic
            'description "Coupling constant for electromagnetic interaction")))

(define constant-symbols '(c ℏ G φ π e α))

;; ============================================================================
;; Accessors
;; ============================================================================

(define (constant-value sym)
  "Get the numerical value of a constant"
  (hash-ref (hash-ref universal-constants sym) 'value))

(define (constant-name sym)
  "Get the full name of a constant"
  (hash-ref (hash-ref universal-constants sym) 'name))

(define (constant-description sym)
  "Get the description of a constant"
  (hash-ref (hash-ref universal-constants sym) 'description))

(define (constant-exists? sym)
  "Check if a constant symbol is defined"
  (hash-has-key? universal-constants sym))

;; ============================================================================
;; Fano Plane Mapping
;; ============================================================================

(define (constant->fano-point const-sym)
  "Map constant to its corresponding Fano point (octonion basis)"
  (hash-ref (hash-ref universal-constants const-sym) 'fano))

(define (fano-point->constant fano-sym)
  "Map Fano point back to constant symbol"
  (for/first ([(const-sym data) (in-hash universal-constants)]
              #:when (eq? (hash-ref data 'fano) fano-sym))
    const-sym))

;; ============================================================================
;; Physical Regimes
;; ============================================================================

(define (regime-description regime-sym)
  "Get description of physical regime"
  (match regime-sym
    ['relativistic
     "Velocities approach speed of light; special/general relativity effects"]
    ['quantum
     "Actions comparable to ℏ; quantum mechanical effects dominate"]
    ['gravitational
     "Spacetime curvature significant; general relativistic gravity"]
    ['self-similar
     "Scale-invariant, fractal, or golden-ratio proportions"]
    ['circular
     "Rotational or spherical symmetry; periodic phenomena"]
    ['exponential
     "Exponential growth/decay; thermodynamic, population dynamics"]
    ['electromagnetic
     "Electromagnetic interactions; QED coupling strength"]
    [else "Unknown regime"]))

(define all-regimes
  '(relativistic quantum gravitational self-similar
    circular exponential electromagnetic))

;; ============================================================================
;; Natural Scales from Constants
;; ============================================================================

;; Derived scales from universal constants

(define (planck-length)
  "Planck length: ℓₚ = √(ℏG/c³) ≈ 1.616 × 10⁻³⁵ m"
  (let ([hbar (constant-value 'ℏ)]
        [G (constant-value 'G)]
        [c (constant-value 'c)])
    (sqrt (/ (* hbar G) (expt c 3)))))

(define (planck-time)
  "Planck time: tₚ = √(ℏG/c⁵) ≈ 5.391 × 10⁻⁴⁴ s"
  (let ([hbar (constant-value 'ℏ)]
        [G (constant-value 'G)]
        [c (constant-value 'c)])
    (sqrt (/ (* hbar G) (expt c 5)))))

(define (planck-mass)
  "Planck mass: mₚ = √(ℏc/G) ≈ 2.176 × 10⁻⁸ kg"
  (let ([hbar (constant-value 'ℏ)]
        [G (constant-value 'G)]
        [c (constant-value 'c)])
    (sqrt (/ (* hbar c) G))))

(define (planck-energy)
  "Planck energy: Eₚ = mₚc² ≈ 1.956 × 10⁹ J"
  (* (planck-mass) (expt (constant-value 'c) 2)))

(define (compton-wavelength mass)
  "Compton wavelength: λ = ℏ/(mc)"
  (let ([hbar (constant-value 'ℏ)]
        [c (constant-value 'c)])
    (/ hbar (* mass c))))

(define (schwarzschild-radius mass)
  "Schwarzschild radius: rₛ = 2GM/c²"
  (let ([G (constant-value 'G)]
        [c (constant-value 'c)])
    (/ (* 2 G mass) (expt c 2))))

(define (scale-from-constants const-list)
  "Compute characteristic scale from combination of constants"
  ;; Returns a dimensional analysis result
  ;; For now, just multiply the values
  (apply * (map constant-value const-list)))

;; ============================================================================
;; Regime Inference from Measurements
;; ============================================================================

;; These functions will be used by the quantum module
;; to infer physical regime from quantum state measurements

(provide
 ;; Regime inference (to be used by quantum module)
 infer-regime-from-projection
 constant-basis-kets
 dominant-regime)

(define (constant-basis-kets)
  "Return list of (constant-symbol . fano-point) pairs for basis"
  (for/list ([sym constant-symbols])
    (cons sym (constant->fano-point sym))))

(define (infer-regime-from-projection projections)
  "Given projection amplitudes onto constant basis, return dominant regime

   projections: hash of constant-symbol -> amplitude
   Returns: regime symbol"
  (let* ([max-const
          (argmax (lambda (sym) (abs (hash-ref projections sym 0)))
                  constant-symbols)]
         [regime (hash-ref (hash-ref universal-constants max-const) 'regime)])
    regime))

(define (dominant-regime projection-hash)
  "Get the dominant regime from projection hash"
  (infer-regime-from-projection projection-hash))

;; ============================================================================
;; Special Constant Relationships
;; ============================================================================

(define (golden-ratio-powers n)
  "Compute φⁿ for Fibonacci-related calculations"
  (expt (constant-value 'φ) n))

(define (euler-identity)
  "Verify Euler's identity: e^(iπ) = -1
   Returns #t if holds within numerical tolerance"
  (let* ([e-val (constant-value 'e)]
         [pi-val (constant-value 'π)]
         [result (+ (exp (* 0+1i pi-val)) 1)])
    (< (magnitude result) 1e-10)))

;; ============================================================================
;; Dimensional Analysis
;; ============================================================================

(define dimension-table
  (hash
   'c  '(L T-1)           ; length/time
   'ℏ  '(M L2 T-1)        ; mass·length²/time (action)
   'G  '(L3 M-1 T-2)      ; length³/(mass·time²)
   'φ  '()                ; dimensionless
   'π  '()                ; dimensionless
   'e  '()                ; dimensionless
   'α  '()))              ; dimensionless

(define (dimensions-of const-sym)
  "Return dimensional formula for constant"
  (hash-ref dimension-table const-sym))

;; ============================================================================
;; Display Utilities
;; ============================================================================

(define (display-all-constants)
  "Pretty-print all universal constants"
  (displayln "\n=== Universal Constants ===\n")
  (for ([sym constant-symbols])
    (let ([data (hash-ref universal-constants sym)])
      (printf "~a (~a)\n" (hash-ref data 'name) sym)
      (printf "  Value:  ~a ~a\n" (hash-ref data 'value) (hash-ref data 'unit))
      (printf "  Fano:   ~a\n" (hash-ref data 'fano))
      (printf "  Regime: ~a\n" (hash-ref data 'regime))
      (printf "  ~a\n\n" (hash-ref data 'description)))))

;; ============================================================================
;; Verification
;; ============================================================================

(define (verify-constants)
  "Verify constant mappings and derived quantities"
  (displayln "Verifying universal constants...")

  ;; Check 1-to-1 mapping to Fano points
  (let ([fano-points (map constant->fano-point constant-symbols)])
    (unless (= (length fano-points) (length (remove-duplicates fano-points)))
      (error 'verify "Constants do not map uniquely to Fano points")))

  ;; Check bidirectional mapping
  (for ([sym constant-symbols])
    (let* ([fano (constant->fano-point sym)]
           [back (fano-point->constant fano)])
      (unless (eq? sym back)
        (error 'verify "Bidirectional mapping failed for ~a" sym))))

  ;; Check Planck scales
  (let ([lp (planck-length)])
    (unless (and (> lp 1e-36) (< lp 1e-34))
      (error 'verify "Planck length out of expected range: ~a" lp)))

  (displayln "✓ All constant mappings verified!"))

;; Uncomment to verify and display on load:
;; (verify-constants)
;; (display-all-constants)
