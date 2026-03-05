#lang racket/base

;; Octonion Algebra - 8-dimensional normed division algebra
;; The maximal composition algebra (Hurwitz theorem)
;; Multiplication via Fano plane structure

(require racket/list
         racket/match
         "fano.rkt")

(provide
 ;; Constructor
 make-octonion
 octonion

 ;; Predicates
 octonion?

 ;; Accessors
 octonion-a0 octonion-a1 octonion-a2 octonion-a3
 octonion-a4 octonion-a5 octonion-a6 octonion-a7
 octonion-real
 octonion-imag
 octonion-components

 ;; Operations
 octonion-add
 octonion-subtract
 octonion-multiply
 octonion-scale
 octonion-conjugate
 octonion-norm
 octonion-norm-squared
 octonion-normalize
 octonion-inverse

 ;; Conversions
 octonion->list
 list->octonion
 octonion->vector
 vector->octonion

 ;; Special octonions
 octonion-zero
 octonion-one
 octonion-e1 octonion-e2 octonion-e3 octonion-e4
 octonion-e5 octonion-e6 octonion-e7

 ;; Utilities
 octonion-unit?
 octonion-pure?
 octonion=?)

;; ============================================================================
;; Octonion Structure
;; ============================================================================

;; An octonion: q = a0 + a1*e1 + a2*e2 + ... + a7*e7
;; where a0, ..., a7 are real numbers
;; and e1, ..., e7 are the imaginary octonion units (Fano points)
(struct octonion (a0 a1 a2 a3 a4 a5 a6 a7) #:transparent)

;; Constructor alias
(define make-octonion octonion)

;; ============================================================================
;; Accessors
;; ============================================================================

(define (octonion-real q)
  "Return the real part (scalar component)"
  (octonion-a0 q))

(define (octonion-imag q)
  "Return the imaginary parts as a list"
  (list (octonion-a1 q) (octonion-a2 q) (octonion-a3 q) (octonion-a4 q)
        (octonion-a5 q) (octonion-a6 q) (octonion-a7 q)))

(define (octonion-components q)
  "Return all components as a list"
  (list (octonion-a0 q) (octonion-a1 q) (octonion-a2 q) (octonion-a3 q)
        (octonion-a4 q) (octonion-a5 q) (octonion-a6 q) (octonion-a7 q)))

;; ============================================================================
;; Special Octonions
;; ============================================================================

(define octonion-zero
  (octonion 0 0 0 0 0 0 0 0))

(define octonion-one
  (octonion 1 0 0 0 0 0 0 0))

(define octonion-e1 (octonion 0 1 0 0 0 0 0 0))
(define octonion-e2 (octonion 0 0 1 0 0 0 0 0))
(define octonion-e3 (octonion 0 0 0 1 0 0 0 0))
(define octonion-e4 (octonion 0 0 0 0 1 0 0 0))
(define octonion-e5 (octonion 0 0 0 0 0 1 0 0))
(define octonion-e6 (octonion 0 0 0 0 0 0 1 0))
(define octonion-e7 (octonion 0 0 0 0 0 0 0 1))

;; ============================================================================
;; Basic Operations
;; ============================================================================

(define (octonion-add q1 q2)
  "Add two octonions componentwise"
  (octonion
   (+ (octonion-a0 q1) (octonion-a0 q2))
   (+ (octonion-a1 q1) (octonion-a1 q2))
   (+ (octonion-a2 q1) (octonion-a2 q2))
   (+ (octonion-a3 q1) (octonion-a3 q2))
   (+ (octonion-a4 q1) (octonion-a4 q2))
   (+ (octonion-a5 q1) (octonion-a5 q2))
   (+ (octonion-a6 q1) (octonion-a6 q2))
   (+ (octonion-a7 q1) (octonion-a7 q2))))

(define (octonion-subtract q1 q2)
  "Subtract two octonions componentwise"
  (octonion
   (- (octonion-a0 q1) (octonion-a0 q2))
   (- (octonion-a1 q1) (octonion-a1 q2))
   (- (octonion-a2 q1) (octonion-a2 q2))
   (- (octonion-a3 q1) (octonion-a3 q2))
   (- (octonion-a4 q1) (octonion-a4 q2))
   (- (octonion-a5 q1) (octonion-a5 q2))
   (- (octonion-a6 q1) (octonion-a6 q2))
   (- (octonion-a7 q1) (octonion-a7 q2))))

(define (octonion-scale q scalar)
  "Multiply octonion by scalar"
  (octonion
   (* scalar (octonion-a0 q))
   (* scalar (octonion-a1 q))
   (* scalar (octonion-a2 q))
   (* scalar (octonion-a3 q))
   (* scalar (octonion-a4 q))
   (* scalar (octonion-a5 q))
   (* scalar (octonion-a6 q))
   (* scalar (octonion-a7 q))))

(define (octonion-conjugate q)
  "Return the conjugate: a0 - a1*e1 - ... - a7*e7"
  (octonion
   (octonion-a0 q)
   (- (octonion-a1 q))
   (- (octonion-a2 q))
   (- (octonion-a3 q))
   (- (octonion-a4 q))
   (- (octonion-a5 q))
   (- (octonion-a6 q))
   (- (octonion-a7 q))))

(define (octonion-norm-squared q)
  "Return ||q||² = a0² + a1² + ... + a7²"
  (+ (* (octonion-a0 q) (octonion-a0 q))
     (* (octonion-a1 q) (octonion-a1 q))
     (* (octonion-a2 q) (octonion-a2 q))
     (* (octonion-a3 q) (octonion-a3 q))
     (* (octonion-a4 q) (octonion-a4 q))
     (* (octonion-a5 q) (octonion-a5 q))
     (* (octonion-a6 q) (octonion-a6 q))
     (* (octonion-a7 q) (octonion-a7 q))))

(define (octonion-norm q)
  "Return ||q|| = sqrt(a0² + a1² + ... + a7²)"
  (sqrt (octonion-norm-squared q)))

(define (octonion-normalize q)
  "Return unit octonion q/||q||"
  (let ([n (octonion-norm q)])
    (if (< n 1e-10)
        octonion-one  ; Default to 1 for zero octonion
        (octonion-scale q (/ 1.0 n)))))

(define (octonion-inverse q)
  "Return multiplicative inverse q⁻¹ = q*/||q||²"
  (let ([norm-sq (octonion-norm-squared q)])
    (if (< norm-sq 1e-10)
        (error 'octonion-inverse "Cannot invert zero octonion")
        (octonion-scale (octonion-conjugate q) (/ 1.0 norm-sq)))))

;; ============================================================================
;; Octonion Multiplication (via Fano Plane)
;; ============================================================================

;; Helper: Multiply basis elements using Fano plane
(define (multiply-basis ei ej)
  "Multiply two basis elements (symbols) using Fano plane rules"
  (cond
    ;; Real unit (identity)
    [(eq? ei 'e0) (list 1 ej)]   ; e0 * ej = ej
    [(eq? ej 'e0) (list 1 ei)]   ; ei * e0 = ei

    ;; Same basis element: ei² = -1
    [(eq? ei ej) (list -1 'e0)]

    ;; Different basis elements: use Fano multiplication
    [else
     (let ([result (fano-multiply ei ej)])
       (match result
         ['neg-1 (list -1 'e0)]
         [(list 'neg basis) (list -1 basis)]
         [basis (list 1 basis)]))]))

;; Full octonion multiplication
(define (octonion-multiply q1 q2)
  "Multiply two octonions using Fano plane rules

   (a0 + Σai*ei) * (b0 + Σbi*ei) = c0 + Σci*ei

   This is non-associative but alternative:
   (xy)y = x(yy) and x(yx) = (xx)y"

  (let ([a0 (octonion-a0 q1)] [a1 (octonion-a1 q1)]
        [a2 (octonion-a2 q1)] [a3 (octonion-a3 q1)]
        [a4 (octonion-a4 q1)] [a5 (octonion-a5 q1)]
        [a6 (octonion-a6 q1)] [a7 (octonion-a7 q1)]
        [b0 (octonion-a0 q2)] [b1 (octonion-a1 q2)]
        [b2 (octonion-a2 q2)] [b3 (octonion-a3 q2)]
        [b4 (octonion-a4 q2)] [b5 (octonion-a5 q2)]
        [b6 (octonion-a6 q2)] [b7 (octonion-a7 q2)])

    ;; Initialize result components
    (define c (make-vector 8 0))

    ;; Real * Real
    (vector-set! c 0 (+ (vector-ref c 0) (* a0 b0)))

    ;; Real * Imaginary and Imaginary * Real
    (for ([i (in-range 1 8)])
      (let ([ai (list-ref (list a1 a2 a3 a4 a5 a6 a7) (- i 1))]
            [bi (list-ref (list b1 b2 b3 b4 b5 b6 b7) (- i 1))])
        (vector-set! c i (+ (vector-ref c i) (* a0 bi)))
        (vector-set! c i (+ (vector-ref c i) (* ai b0)))))

    ;; Imaginary * Imaginary (using Fano plane)
    (define basis-syms '(e1 e2 e3 e4 e5 e6 e7))
    (define coeffs (list a1 a2 a3 a4 a5 a6 a7))

    (for* ([i (in-range 7)]
           [j (in-range 7)])
      (let* ([ei (list-ref basis-syms i)]
             [ej (list-ref basis-syms j)]
             [ai (list-ref coeffs i)]
             [bj (list-ref coeffs j)]
             [product-val (* ai bj)])
        (when (not (zero? product-val))
          (let* ([basis-product (multiply-basis ei ej)]
                 [sign (car basis-product)]
                 [result-basis (cadr basis-product)])
            (if (eq? result-basis 'e0)
                ;; Contributes to real part
                (vector-set! c 0 (+ (vector-ref c 0) (* sign product-val)))
                ;; Contributes to imaginary part
                (let ([idx (index-of basis-syms result-basis)])
                  (when idx
                    (vector-set! c (+ idx 1)
                                (+ (vector-ref c (+ idx 1))
                                   (* sign product-val))))))))))

    ;; Return result octonion
    (octonion
     (vector-ref c 0) (vector-ref c 1) (vector-ref c 2) (vector-ref c 3)
     (vector-ref c 4) (vector-ref c 5) (vector-ref c 6) (vector-ref c 7))))

;; ============================================================================
;; Conversions
;; ============================================================================

(define (octonion->list q)
  "Convert octonion to list of 8 components"
  (octonion-components q))

(define (list->octonion lst)
  "Convert list of 8 components to octonion"
  (unless (= (length lst) 8)
    (error 'list->octonion "Expected 8 components, got ~a" (length lst)))
  (apply octonion lst))

(define (octonion->vector q)
  "Convert octonion to vector of 8 components"
  (list->vector (octonion->list q)))

(define (vector->octonion vec)
  "Convert vector of 8 components to octonion"
  (unless (= (vector-length vec) 8)
    (error 'vector->octonion "Expected 8 components, got ~a" (vector-length vec)))
  (list->octonion (vector->list vec)))

;; ============================================================================
;; Predicates
;; ============================================================================

(define (octonion-unit? q [tolerance 1e-6])
  "Check if octonion has unit norm"
  (let ([norm (octonion-norm q)])
    (< (abs (- norm 1.0)) tolerance)))

(define (octonion-pure? q [tolerance 1e-10])
  "Check if octonion is pure imaginary (real part = 0)"
  (< (abs (octonion-a0 q)) tolerance))

(define (octonion=? q1 q2 [tolerance 1e-10])
  "Check if two octonions are equal (componentwise)"
  (let ([diff (octonion-subtract q1 q2)])
    (< (octonion-norm diff) tolerance)))

;; ============================================================================
;; Verification
;; ============================================================================

(define (verify-octonion-algebra)
  "Verify octonion algebra properties"
  (displayln "Verifying octonion algebra properties...")

  ;; Property 1: Normed division algebra
  (for* ([i (in-range 8)]
         [j (in-range 8)])
    (let* ([basis (list octonion-one octonion-e1 octonion-e2 octonion-e3
                       octonion-e4 octonion-e5 octonion-e6 octonion-e7)]
           [ei (list-ref basis i)]
           [ej (list-ref basis j)]
           [product (octonion-multiply ei ej)]
           [norm-product (octonion-norm product)]
           [norm-ei (octonion-norm ei)]
           [norm-ej (octonion-norm ej)])
      ;; ||ei * ej|| = ||ei|| * ||ej|| (for unit basis elements)
      (unless (< (abs (- norm-product (* norm-ei norm-ej))) 1e-6)
        (error 'verify "Norm not multiplicative for basis ~a * ~a" i j))))

  ;; Property 2: Alternative algebra (weaker than associative)
  ;; (xy)y = x(yy) for all x,y
  (for ([test (in-range 5)])
    (let* ([x (octonion (random) (random) (random) (random)
                       (random) (random) (random) (random))]
           [y (octonion (random) (random) (random) (random)
                       (random) (random) (random) (random))]
           [xy (octonion-multiply x y)]
           [xy-y (octonion-multiply xy y)]
           [yy (octonion-multiply y y)]
           [x-yy (octonion-multiply x yy)])
      (unless (octonion=? xy-y x-yy 1e-6)
        (error 'verify "Alternative property failed: (xy)y ≠ x(yy)"))))

  (displayln "✓ All octonion algebra properties verified!"))

;; Uncomment to verify on load:
;; (verify-octonion-algebra)
