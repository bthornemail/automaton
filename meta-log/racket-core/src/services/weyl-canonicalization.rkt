#lang racket/base

;; Weyl Canonicalization Service
;; Meta-Log Substrate System - Racket Implementation
;;
;; Implements canonicalization to dominant chamber for E8 Weyl group
;; Replaces expensive BFS orbit enumeration with efficient O(k·r) canonicalization

(require racket/list
         racket/vector
         racket/match)

;; Import simple roots and reflection from e8-api
(require (only-in "e8-api.rkt"
                  e8-get-simple-roots
                  e8-weyl-reflect))

(provide
 inner-product-e8
 canonicalize-to-dominant-chamber
 validate-dominant-chamber
 e8-weyl-reflect-exact
 vector-to-exact
 exact-to-vector)

;; ============================================================================
;; Exact Arithmetic Utilities
;; ============================================================================

;; Convert floating-point vector to exact rational vector
(define (vector-to-exact v)
  "Convert floating-point vector to exact rational vector.
V: Vector of 8 coordinates (may be floats or exact numbers)
Returns: Vector of exact rationals"
  (let ((result (make-vector 8)))
    (for ([i (in-range 8)])
      (let ((x (vector-ref v i)))
        (vector-set! result i 
                    (if (exact? x)
                        x
                        (inexact->exact x)))))  ; Convert to exact if needed
    result))

;; Convert exact rational vector to floating-point vector (for compatibility)
(define (exact-to-vector v)
  "Convert exact rational vector to floating-point vector.
V: Vector of 8 coordinates (exact rationals)
Returns: Vector of floating-point numbers"
  (let ((result (make-vector 8)))
    (for ([i (in-range 8)])
      (vector-set! result i (exact->inexact (vector-ref v i))))
    result))

;; ============================================================================
;; Exact Arithmetic Inner Product
;; ============================================================================

;; Exact arithmetic inner product for E8 vectors
(define (inner-product-e8 v w)
  "Compute exact inner product of two E8 vectors.
V, W: Vectors or lists of 8 coordinates
Returns: Exact rational/integer inner product
Uses exact arithmetic to avoid floating-point errors"
  (let* ((v-vec (if (vector? v) v (list->vector v)))
         (w-vec (if (vector? w) w (list->vector w)))
         (v-exact (vector-to-exact v-vec))
         (w-exact (vector-to-exact w-vec)))
    (for/sum ([i (in-range 8)])
      (* (vector-ref v-exact i)
         (vector-ref w-exact i)))))

;; ============================================================================
;; Exact Arithmetic Reflection
;; ============================================================================

;; Weyl group reflection with exact arithmetic: s_α(v) = v - 2(v·α)/(α·α) α
(define (e8-weyl-reflect-exact v alpha)
  "Reflect vector v through hyperplane perpendicular to root alpha using exact arithmetic.
V: Vector of 8 coordinates
ALPHA: Simple root vector
Returns: Reflected vector using exact arithmetic
Formula: r_α(v) = v - 2(v·α)/(α·α) * α"
  (let* ((v-exact (vector-to-exact v))
         (alpha-exact (vector-to-exact alpha))
         (v-dot-alpha (inner-product-e8 v-exact alpha-exact))
         (alpha-norm-sq (inner-product-e8 alpha-exact alpha-exact))
         (factor (/ (* 2 v-dot-alpha) alpha-norm-sq))
         (result (make-vector 8)))
    (for ([i (in-range 8)])
      (vector-set! result i 
                  (- (vector-ref v-exact i) 
                     (* factor (vector-ref alpha-exact i)))))
    result))

;; ============================================================================
;; Dominant Chamber Validation
;; ============================================================================

;; Validate that a vector is in the dominant chamber
(define (validate-dominant-chamber v simple-roots)
  "Verify that vector v is in the dominant chamber.
V: Vector of 8 coordinates
SIMPLE-ROOTS: List of simple root vectors
Returns: Boolean (true if ⟨v, α_i⟩ ≥ 0 for all simple roots α_i)"
  (let ((v-exact (vector-to-exact v)))
    (andmap (lambda (alpha)
              (>= (inner-product-e8 v-exact alpha) 0))
            simple-roots)))

;; ============================================================================
;; Canonicalization Algorithm
;; ============================================================================

;; Canonicalize vector to dominant chamber
(define (canonicalize-to-dominant-chamber v [simple-roots #f] [max-iterations 1000])
  "Map E8 point to unique canonical representative in dominant chamber.
V: Vector or list of 8 coordinates
SIMPLE-ROOTS: Optional list of simple roots (defaults to e8-get-simple-roots)
MAX-ITERATIONS: Safety limit to prevent infinite loops (default 1000)
Returns: Canonical representative vector in dominant chamber

Algorithm: Apply simple reflections until ⟨v, α_i⟩ ≥ 0 for all simple roots.
Terminates when all inner products are nonnegative.
Complexity: O(k·r) where k=8 (rank), r=average reflections per vector."
  (let* ((simple-roots-list (or simple-roots (e8-get-simple-roots)))
         (current (vector-to-exact (if (vector? v) v (list->vector v))))
         (iterations 0))
    
    (let loop ((current current)
               (iterations iterations))
      (if (>= iterations max-iterations)
          (error (format "canonicalize-to-dominant-chamber: exceeded max iterations (~a)" max-iterations))
          (let ((changed #f)
                (result current))
            ;; Check each simple root
            (for-each (lambda (alpha)
                       (let ((inner-prod (inner-product-e8 result alpha)))
                         (when (< inner-prod 0)
                           (set! result (e8-weyl-reflect-exact result alpha))
                           (set! changed #t))))
                     simple-roots-list)
            
            (if changed
                (loop result (add1 iterations))
                result))))))

