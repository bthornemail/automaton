#lang racket/base

;; Fano Plane - The 7-point projective plane PG(2,2)
;; Encodes octonion multiplication table
;; Foundation: 0! = 1 (God is Word)

(require racket/list
         racket/match)

(provide
 ;; Constants
 fano-points
 fano-lines

 ;; Core operations
 fano-multiply
 fano-on-line?
 fano-find-line
 fano-third-point
 fano-cyclic-order?
 fano-orientation

 ;; Utilities
 fano-point?
 fano-line?
 fano-all-products)

;; ============================================================================
;; The 7 Points of the Fano Plane
;; ============================================================================

;; The seven imaginary octonion units
(define fano-points '(e1 e2 e3 e4 e5 e6 e7))

;; ============================================================================
;; The 7 Lines of the Fano Plane
;; ============================================================================

;; Each line contains exactly 3 points
;; For points {ei, ej, ek} on a line: ei · ej = ±ek (sign depends on order)
(define fano-lines
  '((e1 e2 e4)  ; Line 1: e1·e2 = e4
    (e2 e3 e5)  ; Line 2: e2·e3 = e5
    (e3 e4 e6)  ; Line 3: e3·e4 = e6
    (e4 e5 e7)  ; Line 4: e4·e5 = e7
    (e5 e6 e1)  ; Line 5: e5·e6 = e1
    (e6 e7 e2)  ; Line 6: e6·e7 = e2
    (e7 e1 e3))) ; Line 7: e7·e1 = e3 (circular closure)

;; ============================================================================
;; Predicates
;; ============================================================================

(define (fano-point? p)
  (and (symbol? p) (member p fano-points)))

(define (fano-line? line)
  (and (list? line)
       (= (length line) 3)
       (andmap fano-point? line)))

;; ============================================================================
;; Core Operations
;; ============================================================================

;; Check if two points lie on the same line
(define (fano-on-line? ei ej)
  (findf (lambda (line)
           (and (member ei line)
                (member ej line)))
         fano-lines))

;; Find the line containing two points
(define (fano-find-line ei ej)
  (findf (lambda (line)
           (and (member ei line)
                (member ej line)))
         fano-lines))

;; Get the third point on a line given two points
(define (fano-third-point line ei ej)
  (cond
    [(not (and (member ei line) (member ej line)))
     (error 'fano-third-point "Points not on line: ~a ~a ~a" line ei ej)]
    [else
     (car (filter (lambda (p)
                    (and (not (eq? p ei))
                         (not (eq? p ej))))
                  line))]))

;; Check if three points are in cyclic order on a line
;; Cyclic order: (a b c) where a→b→c→a following the line orientation
(define (fano-cyclic-order? ei ej ek line)
  (let ([idx-i (index-of line ei)]
        [idx-j (index-of line ej)]
        [idx-k (index-of line ek)])
    (cond
      [(not (and idx-i idx-j idx-k))
       (error 'fano-cyclic-order? "Not all points on line")]
      [else
       ;; Check if j comes after i and k comes after j (mod 3)
       (= (modulo (+ idx-i 1) 3) idx-j)])))

;; Determine orientation (+1 for cyclic, -1 for anticyclic)
(define (fano-orientation line ei ej)
  (let ([idx-i (index-of line ei)]
        [idx-j (index-of line ej)])
    (cond
      [(not (and idx-i idx-j))
       (error 'fano-orientation "Points not on line")]
      ;; Cyclic: j = (i + 1) mod 3
      [(= (modulo (+ idx-i 1) 3) idx-j) +1]
      ;; Anticyclic: i = (j + 1) mod 3
      [(= (modulo (+ idx-j 1) 3) idx-i) -1]
      [else 0]))) ; Should not happen for distinct points

;; ============================================================================
;; Fano Multiplication
;; ============================================================================

;; Multiply two Fano points according to octonion rules
;; Returns either:
;;   - A symbol (ei) for positive result
;;   - (neg ei) for negative result
;;   - 'neg-1 for ei² = -1
(define (fano-multiply ei ej)
  (cond
    ;; Identity cases
    [(eq? ei 'e0) ej]  ; e0 is real unit (identity)
    [(eq? ej 'e0) ei]

    ;; Same point: ei² = -1
    [(eq? ei ej) 'neg-1]

    ;; Different points: check if on same line
    [else
     (let ([line (fano-find-line ei ej)])
       (if line
           (let* ([ek (fano-third-point line ei ej)]
                  [orientation (fano-orientation line ei ej)])
             (if (= orientation +1)
                 ek              ; Positive: ei·ej = ek
                 (list 'neg ek))) ; Negative: ei·ej = -ek
           ;; Not on same line - should not happen in valid Fano plane
           (error 'fano-multiply "Points not on same line: ~a ~a" ei ej)))]))

;; ============================================================================
;; Utilities
;; ============================================================================

;; Generate all multiplication products for verification
(define (fano-all-products)
  (for*/list ([ei (in-list fano-points)]
              [ej (in-list fano-points)])
    (list ei '· ej '= (fano-multiply ei ej))))

;; ============================================================================
;; Verification
;; ============================================================================

;; Verify Fano plane properties
(define (verify-fano-plane)
  (displayln "Verifying Fano Plane properties...")

  ;; Property 1: Each point appears in exactly 3 lines
  (for ([p (in-list fano-points)])
    (define lines-containing-p
      (filter (lambda (line) (member p line)) fano-lines))
    (unless (= (length lines-containing-p) 3)
      (error 'verify "Point ~a appears in ~a lines (expected 3)"
             p (length lines-containing-p))))

  ;; Property 2: Any two points determine a unique line
  (for* ([p1 (in-list fano-points)]
         [p2 (in-list fano-points)])
    (when (not (eq? p1 p2))
      (define lines (filter (lambda (line)
                             (and (member p1 line)
                                  (member p2 line)))
                           fano-lines))
      (unless (= (length lines) 1)
        (error 'verify "Points ~a and ~a determine ~a lines (expected 1)"
               p1 p2 (length lines)))))

  ;; Property 3: Any two lines intersect at exactly one point
  (for* ([line1 (in-list fano-lines)]
         [line2 (in-list fano-lines)])
    (when (not (equal? line1 line2))
      (define intersection
        (filter (lambda (p) (and (member p line1) (member p line2)))
                fano-points))
      (unless (= (length intersection) 1)
        (error 'verify "Lines ~a and ~a intersect at ~a points (expected 1)"
               line1 line2 (length intersection)))))

  (displayln "✓ All Fano plane properties verified!"))

;; ============================================================================
;; Module initialization
;; ============================================================================

;; Uncomment to verify on load:
;; (verify-fano-plane)
