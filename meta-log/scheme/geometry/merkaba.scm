;;; geometry/merkaba.scm --- Merkaba Pointer Operations
;;; Meta-Log Substrate System - R5RS Scheme Implementation
;;; Copyright (C) 2025 Meta-Log Research Group

;;; Commentary:
;;; Implements Merkaba pointer operations (lightcone tetrahedra).
;;; Merkaba represents dual tetrahedra forming a star tetrahedron in 3D space.

;;; Code:

;; Load substrate modules
(load "../substrate/runtime.scm")

;; Helper: Make list
(define (make-list n value)
  "Create list of n elements with value."
  (let loop ((i 0) (result '()))
    (if (>= i n)
        (reverse result)
        (loop (+ i 1) (cons value result)))))

;; Merkaba Structure: Dual tetrahedra (upward and downward)
;; Each tetrahedron has 4 vertices in 3D space

;; Create upward tetrahedron
(define (make-upward-tetrahedron center size)
  "Create upward-pointing tetrahedron.
CENTER: center point (x y z)
SIZE: edge length
Returns list of 4 vertices."
  (let* ((x (if (> (length center) 0) (list-ref center 0) 0.0))
         (y (if (> (length center) 1) (list-ref center 1) 0.0))
         (z (if (> (length center) 2) (list-ref center 2) 0.0))
         (h (* size 0.8165))  ; Height of tetrahedron
         (r (* size 0.5774))  ; Radius of circumscribed sphere
         (v0 (list x y (+ z h)))  ; Top vertex
         (v1 (list (+ x r) (- y r) z))  ; Base vertex 1
         (v2 (list (- x r) (- y r) z))  ; Base vertex 2
         (v3 (list x (+ y (* 2 r)) z)))  ; Base vertex 3
    (list v0 v1 v2 v3)))

;; Create downward tetrahedron
(define (make-downward-tetrahedron center size)
  "Create downward-pointing tetrahedron.
CENTER: center point (x y z)
SIZE: edge length
Returns list of 4 vertices."
  (let* ((x (if (> (length center) 0) (list-ref center 0) 0.0))
         (y (if (> (length center) 1) (list-ref center 1) 0.0))
         (z (if (> (length center) 2) (list-ref center 2) 0.0))
         (h (* size 0.8165))
         (r (* size 0.5774))
         (v0 (list x y (- z h)))  ; Bottom vertex
         (v1 (list (+ x r) (+ y r) z))  ; Top vertex 1
         (v2 (list (- x r) (+ y r) z))  ; Top vertex 2
         (v3 (list x (- y (* 2 r)) z)))  ; Top vertex 3
    (list v0 v1 v2 v3)))

;; Create complete Merkaba (dual tetrahedra)
(define (make-merkaba center size)
  "Create complete Merkaba (upward + downward tetrahedra).
CENTER: center point (x y z)
SIZE: edge length
Returns (upward-tetra downward-tetra)."
  (list (make-upward-tetrahedron center size)
        (make-downward-tetrahedron center size)))

;; Compute lightcone from Merkaba
(define (merkaba-lightcone merkaba time)
  "Compute lightcone from Merkaba structure.
MERKABA: Merkaba structure (upward downward)
TIME: time parameter
Returns lightcone vertices (expanded tetrahedra)."
  (if (and (list? merkaba) (>= (length merkaba) 2))
      (let* ((upward (list-ref merkaba 0))
             (downward (list-ref merkaba 1))
             (expansion (* time 0.1))  ; Expansion factor
             (expanded-upward (map (lambda (v)
                                   (list (+ (list-ref v 0) expansion)
                                        (+ (list-ref v 1) expansion)
                                        (+ (list-ref v 2) expansion)))
                                 upward))
             (expanded-downward (map (lambda (v)
                                     (list (- (list-ref v 0) expansion)
                                          (- (list-ref v 1) expansion)
                                          (- (list-ref v 2) expansion)))
                                   downward)))
        (list expanded-upward expanded-downward))
      merkaba))

;; Functions are exported by default in R5RS

