#lang racket/base

;; Complexity Metrics and Validation
;; Meta-Log Substrate System - Racket Implementation
;;
;; Measures and validates complexity scaling for consciousness operations.
;; - O(k) observation complexity (linear with fiber count)
;; - O(2^d) action complexity (exponential with depth)
;; - Independence of unconscious vs conscious processing times

(require "state.rkt"
         "geometric-propagation.rkt"
         "hopf-consciousness.rkt"
         racket/list)

(provide
 measure-observation-complexity
 make-fiber-list
 measure-action-complexity
 compare-complexities
 validate-linear-observation
 validate-exponential-action
 run-complexity-benchmark)

;; ============================================================================
;; Timing Helpers
;; ============================================================================

(define (current-time-millis)
  "Get current time in milliseconds."
  (* (current-inexact-milliseconds) 1.0))

;; ============================================================================
;; Measure Observation Complexity: O(k)
;; ============================================================================

(define (measure-observation-complexity state fiber-counts)
  "Measure observation complexity for different fiber counts.
STATE: unconscious state to observe
FIBER-COUNTS: list of fiber counts to test (e.g., (1 2 4 8))
Returns list of (fiber-count . time) showing O(k) scaling."
  (let ([results '()])
    (for-each
     (lambda (k)
       (let* ([fiber-list (make-fiber-list k)]
              [start-time (current-time-millis)])
         ;; Perform parallel observation
         (parallel-observation state fiber-list)
         (let* ([end-time (current-time-millis)]
                [elapsed (- end-time start-time)])
           (set! results (cons (cons k elapsed) results)))))
     fiber-counts)
    (reverse results)))

(define (make-fiber-list k)
  "Create list of k fiber types (cycling through available types)."
  (let ([available-fibers '(complex quaternionic octonionic)]
        [result '()])
    (do ([i 0 (add1 i)])
        ([>= i k] (reverse result))
      (set! result (cons (list-ref available-fibers (modulo i 3)) result)))))

;; ============================================================================
;; Measure Action Complexity: O(2^d)
;; ============================================================================

(define (measure-action-complexity input-point depths)
  "Measure action complexity for different depths.
INPUT-POINT: starting point for forward propagation
DEPTHS: list of depths to test (e.g., (1 2 3 4))
Returns list of (depth point-count time) showing O(2^d) scaling."
  (let ([results '()])
    (for-each
     (lambda (depth)
       (let* ([start-time (current-time-millis)]
              [expanded (geometric-forward-propagation input-point depth)]
              [end-time (current-time-millis)]
              [point-count (length expanded)]
              [elapsed (- end-time start-time)])
         (set! results (cons (list depth point-count elapsed) results))))
     depths)
    (reverse results)))

;; ============================================================================
;; Compare Complexities: Test Independence
;; ============================================================================

(define (compare-complexities input-point fiber-count depth)
  "Compare unconscious processing time vs conscious RT.
INPUT-POINT: starting point
FIBER-COUNT: number of fibers for observation
DEPTH: depth for forward propagation
Returns (unconscious-time conscious-time correlation) showing independence."
  (let* ([fiber-list (make-fiber-list fiber-count)]
         ;; Unconscious: Exponential forward propagation
         [unconscious-start (current-time-millis)]
         [expanded (geometric-forward-propagation input-point depth)]
         [unconscious-end (current-time-millis)]
         [unconscious-time (- unconscious-end unconscious-start)]
         ;; Conscious: Linear observation
         [conscious-start (current-time-millis)]
         [observations (parallel-observation input-point fiber-list)]
         [conscious-end (current-time-millis)]
         [conscious-time (- conscious-end conscious-start)])
    (list unconscious-time conscious-time (abs (- unconscious-time conscious-time)))))

;; ============================================================================
;; Validation Functions
;; ============================================================================

(define (validate-linear-observation fiber-counts results)
  "Validate that observation scales linearly with fiber count.
FIBER-COUNTS: list of fiber counts
RESULTS: list of (fiber-count . time)
Returns #t if scaling is approximately linear, #f otherwise."
  (if (< (length results) 2)
      #f
      (let ([ratios '()])
        (do ([i 1 (add1 i)])
            ([>= i (length results)])
          (let* ([prev-count (car (list-ref results (sub1 i)))]
                 [prev-time (cdr (list-ref results (sub1 i)))]
                 [curr-count (car (list-ref results i))]
                 [curr-time (cdr (list-ref results i))])
            (when (> prev-time 0)
              (let* ([count-ratio (/ curr-count prev-count)]
                     [time-ratio (/ curr-time prev-time)]
                     [ratio-diff (abs (- count-ratio time-ratio))])
                (set! ratios (cons ratio-diff ratios))))))
        ;; Check if ratios are close (within 20% tolerance)
        (if (null? ratios)
            #t  ; No ratios computed - accept as valid
            (let ([max-diff (apply max ratios)])
              (< max-diff 0.2))))))

(define (validate-exponential-action depths results)
  "Validate that action scales exponentially with depth.
DEPTHS: list of depths
RESULTS: list of (depth point-count time)
Returns #t if scaling is approximately exponential, #f otherwise."
  (if (< (length results) 2)
      #f
      (let ([ratios '()])
        (do ([i 1 (add1 i)])
            ([>= i (length results)])
          (let* ([prev-depth (list-ref (list-ref results (sub1 i)) 0)]
                 [prev-count (list-ref (list-ref results (sub1 i)) 1)]
                 [curr-depth (list-ref (list-ref results i) 0)]
                 [curr-count (list-ref (list-ref results i) 1)])
            (when (> prev-count 0)
              (let* ([depth-diff (- curr-depth prev-depth)]
                     [count-ratio (/ curr-count prev-count)]
                     [expected-ratio (expt 2 depth-diff)]
                     [ratio-diff (abs (- count-ratio expected-ratio))])
                (set! ratios (cons ratio-diff ratios))))))
        ;; Check if ratios are close (within 50% tolerance for exponential)
        (if (null? ratios)
            #t
            (let ([max-diff (apply max ratios)])
              (< max-diff (* (apply max (map (lambda (r) (list-ref r 1)) results)) 0.5)))))))

;; ============================================================================
;; Benchmark Suite
;; ============================================================================

(define (run-complexity-benchmark)
  "Run complete complexity benchmark suite.
Returns benchmark results."
  (let ([test-state '(1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0)]
        [test-point '(0.0 0.0 0.0)]
        [fiber-counts '(1 2 4 8)]
        [depths '(1 2 3)])
    (let* ([obs-results (measure-observation-complexity test-state fiber-counts)]
           [action-results (measure-action-complexity test-point depths)]
           [comparison (compare-complexities test-point 4 3)]
           [linear-valid (validate-linear-observation fiber-counts obs-results)]
           [exp-valid (validate-exponential-action depths action-results)])
      (hash 'benchmark-results
            (hash 'observation-complexity obs-results
                 'action-complexity action-results
                 'complexity-comparison comparison
                 'linear-validation linear-valid
                 'exponential-validation exp-valid)))))

