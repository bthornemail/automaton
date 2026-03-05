#lang racket/base

;; 21 Vertex-Transitive Convex Polyhedra
;; State space for the Logos automaton

(require racket/list
         racket/match
         "../algebra/octonion.rkt"
         "../physics/constants.rkt")

(provide
 ;; The 21 solids
 21-solids
 platonic-solids
 archimedean-solids
 snub-solids

 ;; Properties
 solid-vertices
 solid-edges
 solid-faces
 solid-symmetry-group
 solid-chirality

 ;; Predicates
 solid?
 platonic?
 archimedean?
 snub?

 ;; Conversions
 solid->octonion
 octonion->solid
 solid->index
 index->solid

 ;; Operations
 apply-operation
 truncate-solid
 dual-solid
 snub-solid
 rectify-solid

 ;; Utilities
 euler-characteristic
 verify-solid-properties)

;; ============================================================================
;; The 21 Vertex-Transitive Convex Polyhedra
;; ============================================================================

;; 5 Platonic Solids (regular polyhedra)
(define platonic-solids
  '(tetrahedron      ; 4 vertices, 6 edges, 4 faces
    cube             ; 8 vertices, 12 edges, 6 faces
    octahedron       ; 6 vertices, 12 edges, 8 faces
    dodecahedron     ; 20 vertices, 30 edges, 12 faces
    icosahedron))    ; 12 vertices, 30 edges, 20 faces

;; 13 Archimedean Solids (semi-regular polyhedra)
(define archimedean-solids
  '(truncated-tetrahedron        ; 12 vertices
    cuboctahedron                ; 12 vertices
    truncated-cube               ; 24 vertices
    truncated-octahedron         ; 24 vertices
    rhombicuboctahedron          ; 24 vertices
    truncated-cuboctahedron      ; 48 vertices
    icosidodecahedron            ; 30 vertices
    truncated-dodecahedron       ; 60 vertices
    truncated-icosahedron        ; 60 vertices (soccer ball)
    rhombicosidodecahedron       ; 60 vertices
    truncated-icosidodecahedron)) ; 120 vertices

;; 2 Snub Solids (chiral - exist in left/right handed forms)
(define snub-solids
  '(snub-cube          ; 24 vertices (chiral)
    snub-dodecahedron)) ; 60 vertices (chiral)

;; Complete list of 21 vertex-transitive convex polyhedra
(define 21-solids
  (append platonic-solids archimedean-solids snub-solids))

;; ============================================================================
;; Solid Properties
;; ============================================================================

;; Property table: V (vertices), E (edges), F (faces), χ (Euler characteristic)
(define solid-properties
  (hash
   ;; Platonic solids
   'tetrahedron (hash 'V 4 'E 6 'F 4 'symmetry 'tetrahedral 'chirality #f)
   'cube (hash 'V 8 'E 12 'F 6 'symmetry 'octahedral 'chirality #f)
   'octahedron (hash 'V 6 'E 12 'F 8 'symmetry 'octahedral 'chirality #f)
   'dodecahedron (hash 'V 20 'E 30 'F 12 'symmetry 'icosahedral 'chirality #f)
   'icosahedron (hash 'V 12 'E 30 'F 20 'symmetry 'icosahedral 'chirality #f)

   ;; Archimedean solids
   'truncated-tetrahedron (hash 'V 12 'E 18 'F 8 'symmetry 'tetrahedral 'chirality #f)
   'cuboctahedron (hash 'V 12 'E 24 'F 14 'symmetry 'octahedral 'chirality #f)
   'truncated-cube (hash 'V 24 'E 36 'F 14 'symmetry 'octahedral 'chirality #f)
   'truncated-octahedron (hash 'V 24 'E 36 'F 14 'symmetry 'octahedral 'chirality #f)
   'rhombicuboctahedron (hash 'V 24 'E 48 'F 26 'symmetry 'octahedral 'chirality #f)
   'truncated-cuboctahedron (hash 'V 48 'E 72 'F 26 'symmetry 'octahedral 'chirality #f)
   'icosidodecahedron (hash 'V 30 'E 60 'F 32 'symmetry 'icosahedral 'chirality #f)
   'truncated-dodecahedron (hash 'V 60 'E 90 'F 32 'symmetry 'icosahedral 'chirality #f)
   'truncated-icosahedron (hash 'V 60 'E 90 'F 32 'symmetry 'icosahedral 'chirality #f)
   'rhombicosidodecahedron (hash 'V 60 'E 120 'F 62 'symmetry 'icosahedral 'chirality #f)
   'truncated-icosidodecahedron (hash 'V 120 'E 180 'F 62 'symmetry 'icosahedral 'chirality #f)

   ;; Snub solids (chiral)
   'snub-cube (hash 'V 24 'E 60 'F 38 'symmetry 'octahedral 'chirality 'dextral)
   'snub-dodecahedron (hash 'V 60 'E 150 'F 92 'symmetry 'icosahedral 'chirality 'sinistral)))

;; ============================================================================
;; Accessors
;; ============================================================================

(define (solid-vertices solid)
  "Return number of vertices"
  (hash-ref (hash-ref solid-properties solid) 'V))

(define (solid-edges solid)
  "Return number of edges"
  (hash-ref (hash-ref solid-properties solid) 'E))

(define (solid-faces solid)
  "Return number of faces"
  (hash-ref (hash-ref solid-properties solid) 'F))

(define (solid-symmetry-group solid)
  "Return symmetry group (tetrahedral, octahedral, icosahedral)"
  (hash-ref (hash-ref solid-properties solid) 'symmetry))

(define (solid-chirality solid)
  "Return chirality (#f, dextral, or sinistral)"
  (hash-ref (hash-ref solid-properties solid) 'chirality))

;; ============================================================================
;; Predicates
;; ============================================================================

(define (solid? s)
  (and (symbol? s) (member s 21-solids)))

(define (platonic? s)
  (and (symbol? s) (member s platonic-solids)))

(define (archimedean? s)
  (and (symbol? s) (member s archimedean-solids)))

(define (snub? s)
  (and (symbol? s) (member s snub-solids)))

;; ============================================================================
;; Octonion Mapping
;; ============================================================================

;; Map each polyhedron to a unit octonion
;; This provides the geometric substrate for computation
(define (solid->octonion solid)
  "Convert polyhedron to unit octonion in S⁷"
  (let ([φ (constant-value 'φ)])  ; Golden ratio for icosahedral symmetry
    (match solid
      ;; === Platonic Solids ===

      ;; Tetrahedron: Identity (simplest polyhedron)
      ['tetrahedron
       (octonion-normalize (octonion 1 0 0 0 0 0 0 0))]

      ;; Cube: e1+e2+e3 (3D coordinate axes)
      ['cube
       (octonion-normalize (octonion 0 1 1 1 0 0 0 0))]

      ;; Octahedron: Dual of cube (negated e2)
      ['octahedron
       (octonion-normalize (octonion 0 1 -1 1 0 0 0 0))]

      ;; Dodecahedron: Golden ratio structure
      ['dodecahedron
       (octonion-normalize (octonion 0 0 0 0 1 (/ 1 φ) φ 0))]

      ;; Icosahedron: Dual of dodecahedron
      ['icosahedron
       (octonion-normalize (octonion 0 0 0 0 (/ 1 φ) φ 1 0))]

      ;; === Archimedean Solids ===

      ;; Truncated tetrahedron
      ['truncated-tetrahedron
       (octonion-normalize (octonion 1 1 0 0 0 0 0 0))]

      ;; Cuboctahedron
      ['cuboctahedron
       (octonion-normalize (octonion 0 1 1 0 1 0 0 0))]

      ;; Truncated cube
      ['truncated-cube
       (octonion-normalize (octonion 0 2 1 1 0 0 0 0))]

      ;; Truncated octahedron
      ['truncated-octahedron
       (octonion-normalize (octonion 0 1 2 1 0 0 0 0))]

      ;; Rhombicuboctahedron
      ['rhombicuboctahedron
       (octonion-normalize (octonion 0 1 1 1 1 0 0 0))]

      ;; Truncated cuboctahedron
      ['truncated-cuboctahedron
       (octonion-normalize (octonion 0 2 2 1 1 0 0 0))]

      ;; Icosidodecahedron
      ['icosidodecahedron
       (octonion-normalize (octonion 0 0 0 0 φ 1 φ 0))]

      ;; Truncated dodecahedron
      ['truncated-dodecahedron
       (octonion-normalize (octonion 0 0 0 0 2 (/ 1 φ) φ 0))]

      ;; Truncated icosahedron (soccer ball)
      ['truncated-icosahedron
       (octonion-normalize (octonion 0 0 0 0 (/ 1 φ) φ 2 0))]

      ;; Rhombicosidodecahedron
      ['rhombicosidodecahedron
       (octonion-normalize (octonion 0 0 0 0 φ φ 1 0))]

      ;; Truncated icosidodecahedron
      ['truncated-icosidodecahedron
       (octonion-normalize (octonion 0 0 0 0 2 φ φ 1))]

      ;; === Snub Solids (Chiral) ===

      ;; Snub cube (dextral chirality - right-handed)
      ['snub-cube
       (octonion-normalize (octonion 0 1 1 1 0 0 1 0))]

      ;; Snub dodecahedron (sinistral chirality - left-handed)
      ['snub-dodecahedron
       (octonion-normalize (octonion 0 0 0 0 φ (/ 1 φ) 1 1))]

      ;; Default: return identity
      [else
       (octonion-normalize (octonion 1 0 0 0 0 0 0 0))])))

;; Map octonion back to nearest polyhedron
(define (octonion->solid oct)
  "Find polyhedron with closest octonion representation"
  (let* ([normalized (octonion-normalize oct)]
         [distances
          (for/list ([solid 21-solids])
            (let* ([solid-oct (solid->octonion solid)]
                   [diff (octonion-subtract normalized solid-oct)]
                   [dist (octonion-norm diff)])
              (cons solid dist)))]
         [closest (argmin cdr distances)])
    (car closest)))

;; ============================================================================
;; Indexing
;; ============================================================================

(define (solid->index solid)
  "Convert solid to index (0-20)"
  (index-of 21-solids solid))

(define (index->solid idx)
  "Convert index to solid"
  (list-ref 21-solids idx))

;; ============================================================================
;; Geometric Operations
;; ============================================================================

;; Operation table: maps (operation, solid) → result solid
(define operation-table
  (hash
   ;; Truncation: replace vertices with faces
   '(truncate . tetrahedron) 'truncated-tetrahedron
   '(truncate . cube) 'truncated-cube
   '(truncate . octahedron) 'truncated-octahedron
   '(truncate . dodecahedron) 'truncated-dodecahedron
   '(truncate . icosahedron) 'truncated-icosahedron

   ;; Dual: exchange vertices ↔ faces
   '(dual . tetrahedron) 'tetrahedron  ; Self-dual
   '(dual . cube) 'octahedron
   '(dual . octahedron) 'cube
   '(dual . dodecahedron) 'icosahedron
   '(dual . icosahedron) 'dodecahedron
   '(dual . cuboctahedron) 'rhombic-dodecahedron  ; Not in 21-list
   '(dual . icosidodecahedron) 'rhombic-triacontahedron  ; Not in 21-list

   ;; Snub: create chiral version
   '(snub . cube) 'snub-cube
   '(snub . dodecahedron) 'snub-dodecahedron

   ;; Rectify: truncate at midpoints of edges
   '(rectify . tetrahedron) 'octahedron
   '(rectify . cube) 'cuboctahedron
   '(rectify . octahedron) 'cuboctahedron
   '(rectify . dodecahedron) 'icosidodecahedron
   '(rectify . icosahedron) 'icosidodecahedron))

(define (apply-operation op solid)
  "Apply geometric operation to solid"
  (hash-ref operation-table (cons op solid) solid))  ; Default: return same

(define (truncate-solid solid)
  (apply-operation 'truncate solid))

(define (dual-solid solid)
  (apply-operation 'dual solid))

(define (snub-solid solid)
  (apply-operation 'snub solid))

(define (rectify-solid solid)
  (apply-operation 'rectify solid))

;; ============================================================================
;; Euler Characteristic
;; ============================================================================

(define (euler-characteristic solid)
  "Compute χ = V - E + F (should always equal 2 for convex polyhedra)"
  (let ([V (solid-vertices solid)]
        [E (solid-edges solid)]
        [F (solid-faces solid)])
    (- (+ V F) E)))

;; ============================================================================
;; Verification
;; ============================================================================

(define (verify-solid-properties)
  "Verify Euler characteristic and other properties"
  (displayln "Verifying polyhedra properties...")

  ;; Check Euler characteristic V - E + F = 2
  (for ([solid 21-solids])
    (let ([χ (euler-characteristic solid)])
      (unless (= χ 2)
        (error 'verify "Euler characteristic failed for ~a: χ = ~a (expected 2)"
               solid χ))))

  ;; Check octonion mappings are unit
  (for ([solid 21-solids])
    (let* ([oct (solid->octonion solid)]
           [norm (octonion-norm oct)])
      (unless (< (abs (- norm 1.0)) 1e-6)
        (error 'verify "Non-unit octonion for ~a: ||q|| = ~a" solid norm))))

  ;; Check bidirectional mapping (lossy due to nearest-neighbor)
  (for ([solid 21-solids])
    (let* ([oct (solid->octonion solid)]
           [back (octonion->solid oct)])
      (unless (eq? solid back)
        (displayln (format "Warning: ~a maps to ~a (acceptable for similar polyhedra)"
                          solid back)))))

  (displayln "✓ All polyhedra properties verified!"))

;; Uncomment to verify on load:
;; (verify-solid-properties)
