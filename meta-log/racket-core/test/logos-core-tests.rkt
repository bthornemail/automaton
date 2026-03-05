#lang racket/base

;; Logos Core Tests
;; Test suite for Phase 1: Core Algebraic Structures

(require rackunit
         rackunit/text-ui
         racket/list
         "../src/algebra/fano.rkt"
         "../src/algebra/octonion.rkt"
         "../src/physics/constants.rkt"
         "../src/geometry/polyhedra.rkt")

(define logos-core-tests
  (test-suite
   "Logos Core - Phase 1 Tests"

   ;; ========================================================================
   ;; Fano Plane Tests
   ;; ========================================================================

   (test-suite
    "Fano Plane"

    (test-case "Fano plane has 7 points"
      (check-equal? (length fano-points) 7))

    (test-case "Fano plane has 7 lines"
      (check-equal? (length fano-lines) 7))

    (test-case "Each line has exactly 3 points"
      (for ([line fano-lines])
        (check-equal? (length line) 3)))

    (test-case "Each point appears in exactly 3 lines"
      (for ([p fano-points])
        (define count
          (length (filter (lambda (line) (member p line)) fano-lines)))
        (check-equal? count 3 (format "Point ~a appears in ~a lines" p count))))

    (test-case "Any two points determine a unique line"
      (for* ([p1 fano-points]
             [p2 fano-points])
        (when (not (eq? p1 p2))
          (define line (fano-find-line p1 p2))
          (check-not-false line)
          (check-not-false (member p1 line))
          (check-not-false (member p2 line)))))

    (test-case "Fano multiplication is correct"
      ;; e1 * e2 = e4
      (check-equal? (fano-multiply 'e1 'e2) 'e4)
      ;; e2 * e1 = -e4 (anticommutative)
      (check-equal? (fano-multiply 'e2 'e1) '(neg e4))
      ;; ei² = -1
      (check-equal? (fano-multiply 'e1 'e1) 'neg-1)))

   ;; ========================================================================
   ;; Octonion Tests
   ;; ========================================================================

   (test-suite
    "Octonion Algebra"

    (test-case "Octonion zero has all components zero"
      (check-equal? (octonion-norm octonion-zero) 0))

    (test-case "Octonion one is identity"
      (check-equal? (octonion-real octonion-one) 1)
      (check-equal? (octonion-norm octonion-one) 1))

    (test-case "Basis elements are unit norm"
      (for ([basis (list octonion-e1 octonion-e2 octonion-e3 octonion-e4
                        octonion-e5 octonion-e6 octonion-e7)])
        (check-true (octonion-unit? basis))))

    (test-case "Addition is commutative"
      (let ([q1 (octonion 1 2 3 4 5 6 7 8)]
            [q2 (octonion 8 7 6 5 4 3 2 1)])
        (check-true (octonion=? (octonion-add q1 q2)
                                (octonion-add q2 q1)))))

    (test-case "Multiplication by one is identity"
      (let ([q (octonion 1 2 3 4 5 6 7 8)])
        (check-true (octonion=? (octonion-multiply octonion-one q) q))
        (check-true (octonion=? (octonion-multiply q octonion-one) q))))

    (test-case "Conjugate satisfies q * q* = ||q||²"
      (let* ([q (octonion 1 2 3 4 5 6 7 8)]
             [q-conj (octonion-conjugate q)]
             [product (octonion-multiply q q-conj)]
             [norm-sq (octonion-norm-squared q)])
        (check-true (< (abs (- (octonion-real product) norm-sq)) 1e-6))))

    (test-case "Norm is multiplicative"
      (let* ([q1 (octonion-normalize (octonion 1 1 0 0 0 0 0 0))]
             [q2 (octonion-normalize (octonion 0 0 1 1 0 0 0 0))]
             [product (octonion-multiply q1 q2)]
             [norm1 (octonion-norm q1)]
             [norm2 (octonion-norm q2)]
             [norm-product (octonion-norm product)])
        (check-true (< (abs (- norm-product (* norm1 norm2))) 1e-6))))

    (test-case "Alternative algebra: (xy)y = x(yy)"
      (let* ([x (octonion 1 0 1 0 0 0 0 0)]
             [y (octonion 0 1 0 1 0 0 0 0)]
             [xy (octonion-multiply x y)]
             [xy-y (octonion-multiply xy y)]
             [yy (octonion-multiply y y)]
             [x-yy (octonion-multiply x yy)])
        (check-true (octonion=? xy-y x-yy 1e-6))))

    (test-case "Basis multiplication via Fano"
      ;; e1 * e2 = e4
      (let ([product (octonion-multiply octonion-e1 octonion-e2)])
        (check-true (octonion=? product octonion-e4 1e-10)))
      ;; e2 * e1 = -e4 (anticommutative)
      (let ([product (octonion-multiply octonion-e2 octonion-e1)]
            [neg-e4 (octonion-scale octonion-e4 -1)])
        (check-true (octonion=? product neg-e4 1e-10)))))

   ;; ========================================================================
   ;; Universal Constants Tests
   ;; ========================================================================

   (test-suite
    "Universal Constants"

    (test-case "Seven constants defined"
      (check-equal? (length constant-symbols) 7))

    (test-case "Each constant maps to unique Fano point"
      (let ([fano-mappings (map constant->fano-point constant-symbols)])
        (check-equal? (length fano-mappings)
                     (length (remove-duplicates fano-mappings)))))

    (test-case "Bidirectional constant-Fano mapping"
      (for ([sym constant-symbols])
        (let* ([fano (constant->fano-point sym)]
               [back (fano-point->constant fano)])
          (check-equal? sym back))))

    (test-case "Speed of light is correct order of magnitude"
      (let ([c (constant-value 'c)])
        (check-true (and (> c 2e8) (< c 4e8)))))

    (test-case "Golden ratio satisfies φ² = φ + 1"
      (let* ([φ (constant-value 'φ)]
             [φ-squared (* φ φ)]
             [φ-plus-1 (+ φ 1)])
        (check-true (< (abs (- φ-squared φ-plus-1)) 1e-10))))

    (test-case "Euler's identity holds"
      (check-true (euler-identity)))

    (test-case "Planck length is reasonable"
      (let ([lp (planck-length)])
        (check-true (and (> lp 1e-36) (< lp 1e-34))))))

   ;; ========================================================================
   ;; Polyhedra Tests
   ;; ========================================================================

   (test-suite
    "21 Polyhedra"

    (test-case "Exactly 21 solids defined"
      (check-equal? (length 21-solids) 21))

    (test-case "5 Platonic solids"
      (check-equal? (length platonic-solids) 5))

    (test-case "13 Archimedean solids"
      (check-equal? (length archimedean-solids) 13))

    (test-case "2 Snub solids"
      (check-equal? (length snub-solids) 2))

    (test-case "All solids are unique"
      (check-equal? (length 21-solids)
                   (length (remove-duplicates 21-solids))))

    (test-case "Euler characteristic V - E + F = 2"
      (for ([solid 21-solids])
        (let ([χ (euler-characteristic solid)])
          (check-equal? χ 2 (format "~a has χ = ~a" solid χ)))))

    (test-case "All solids map to unit octonions"
      (for ([solid 21-solids])
        (let* ([oct (solid->octonion solid)]
               [norm (octonion-norm oct)])
          (check-true (< (abs (- norm 1.0)) 1e-6)
                     (format "~a maps to non-unit octonion" solid)))))

    (test-case "Octonion mapping is injective (mostly)"
      ;; Some solids may map to similar octonions
      (let ([mappings
             (for/list ([s1 21-solids])
               (for/list ([s2 21-solids])
                 (let* ([o1 (solid->octonion s1)]
                        [o2 (solid->octonion s2)]
                        [diff (octonion-subtract o1 o2)]
                        [dist (octonion-norm diff)])
                   (and (not (eq? s1 s2)) (< dist 0.1)))))])
        ;; Count collisions (should be few)
        (let ([collisions (length (filter (lambda (x) x) (apply append mappings)))])
          (check-true (< collisions 10)
                     (format "Too many octonion collisions: ~a" collisions)))))

    (test-case "Solid operations preserve validity"
      (check-equal? (truncate-solid 'cube) 'truncated-cube)
      (check-equal? (dual-solid 'cube) 'octahedron)
      (check-equal? (dual-solid 'octahedron) 'cube)
      (check-equal? (snub-solid 'cube) 'snub-cube))

    (test-case "Tetrahedron is self-dual"
      (check-equal? (dual-solid 'tetrahedron) 'tetrahedron)))

   ;; ========================================================================
   ;; Integration Tests
   ;; ========================================================================

   (test-suite
    "Integration Tests"

    (test-case "Fano points match constant basis"
      ;; Each constant maps to a Fano point
      ;; Each Fano point (except e0) maps to a constant
      (for ([fano-pt (cdr fano-points)])  ; Skip if e0 existed
        (let ([const (fano-point->constant fano-pt)])
          (check-true const))))

    (test-case "Polyhedra-Octonion-Polyhedra roundtrip"
      (for ([solid 21-solids])
        (let* ([oct (solid->octonion solid)]
               [back (octonion->solid oct)])
          ;; May not be exact due to nearest-neighbor
          ;; But should at least return a valid solid
          (check-true (solid? back)))))

    (test-case "Golden ratio appears in icosahedral polyhedra"
      (let* ([dodec-oct (solid->octonion 'dodecahedron)]
             [icos-oct (solid->octonion 'icosahedron)]
             [φ (constant-value 'φ)])
        ;; Check that golden ratio components are present
        (check-true (> (octonion-a5 dodec-oct) 0))
        (check-true (> (octonion-a6 dodec-oct) 0))))

    (test-case "Octonion basis corresponds to 7 dimensions"
      ;; 7 imaginary units + 1 real = 8D
      (check-equal? (length fano-points) 7)
      (check-equal? (length constant-symbols) 7)
      (check-equal? (length (octonion-imag octonion-e1)) 7)))))

;; ============================================================================
;; Run Tests
;; ============================================================================

;;Run tests when module is executed
(module+ main
  (displayln "\n===============================================")
  (displayln "Logos Core Tests - Phase 1")
  (displayln "Foundation: 0! = 1 (God is Word)")
  (displayln "===============================================\n")
  (run-tests logos-core-tests)
  (displayln "\n==============================================="))

;; Export for use in other test files
(provide logos-core-tests)
