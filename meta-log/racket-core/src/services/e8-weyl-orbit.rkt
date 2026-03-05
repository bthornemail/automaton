#lang racket/base

;; E8 Weyl Orbit Computation
;; Meta-Log Substrate System - Racket Implementation
;;
;; Computes Weyl group orbit of E8 lattice points
;; Orbit = {w(v) : w ∈ W(E8)} where W(E8) is the Weyl group

(require racket/list
         racket/vector
         racket/hash
         racket/match
         racket/file
         racket/string
         json)

;; Import only needed functions from e8-api to avoid circular dependency
(require (only-in "../services/e8-api.rkt"
                  e8-get-simple-roots
                  e8-weyl-reflect))

;; Import canonicalization functions (optional, only used when use-canonicalization is true)
(require (only-in "weyl-canonicalization.rkt"
                  canonicalize-to-dominant-chamber
                  validate-dominant-chamber))
(require (only-in "distributed-canonicalization-worker.rkt"
                  serialize-canonical-rep))

(provide
 compute-weyl-orbit
 apply-weyl-generators
 save-checkpoint
 load-checkpoint
 weyl-orbit-status)

;; ============================================================================
;; Weyl Generators
;; ============================================================================

;; Get all 8 simple roots (Weyl generators)
(define (get-weyl-generators)
  "Get all 8 Weyl generators (simple roots) for E8"
  (e8-get-simple-roots))

;; Apply all Weyl generators to a point
(define (apply-weyl-generators point)
  "Apply all 8 Weyl generators to a point, returning list of reflected points.
POINT: Vector of 8 coordinates
Returns: List of 8 vectors (reflected points)"
  (let ((generators (get-weyl-generators))
        (results '()))
    (for-each (lambda (alpha)
                (let ((reflected (e8-weyl-reflect point alpha)))
                  (set! results (cons reflected results))))
              generators)
    (reverse results)))

;; ============================================================================
;; Weyl Orbit Computation
;; ============================================================================

;; Point hash for set membership (normalize coordinates for comparison)
(define (point-hash point)
  "Create hash key for point (for set membership).
POINT: Vector or list of 8 coordinates
Returns: String hash key"
  (let ((coords (if (vector? point)
                    (vector->list point)
                    point)))
    (string-join (map (lambda (c) (format "~a" (exact->inexact (round (* c 1000))))) coords) ",")))

;; Compute Weyl orbit with checkpointing
(define (compute-weyl-orbit start-point [max-size 100] [checkpoint-interval 10000] [use-canonicalization #f])
  "Compute Weyl group orbit of an E8 point.
START-POINT: Vector or list of 8 coordinates
MAX-SIZE: Maximum orbit size (default 100)
CHECKPOINT-INTERVAL: Save checkpoint every N points (default 10000)
USE-CANONICALIZATION: Boolean, if true use canonicalization instead of BFS (default #f)
Returns: Hash with orbit points (or canonical rep if use-canonicalization), size, and metadata

When use-canonicalization is true:
  - Computes canonical representative in dominant chamber
  - Returns canonical rep instead of full orbit
  - Much faster (O(k·r) vs O(|orbit|)) for large orbits
  - Enables efficient deduplication

When use-canonicalization is false (default):
  - Uses BFS to enumerate full orbit
  - Returns complete orbit list
  - Backward compatible with existing code"
  (if use-canonicalization
      ;; Canonicalization mode
      (let* ((start-vec (if (vector? start-point)
                           start-point
                           (list->vector start-point)))
             (simple-roots (e8-get-simple-roots))
             (start-time (current-seconds))
             (canonical-rep (canonicalize-to-dominant-chamber start-vec simple-roots))
             (canonical-key (serialize-canonical-rep canonical-rep))
             (end-time (current-seconds))
             (computation-time (- end-time start-time)))
        (hash 'canonical-representative (vector->list canonical-rep)
              'canonical-key canonical-key
              'size 1  ; Single canonical rep represents entire orbit
              'max-size max-size
              'checkpoints 0
              'computation-time computation-time
              'start-point (vector->list start-vec)
              'use-canonicalization #t))
      ;; BFS mode (original implementation)
      (let* ((start-vec (if (vector? start-point)
                            start-point
                            (list->vector start-point)))
             (visited (make-hash))
             (orbit '())
             (queue (list start-vec))
             (checkpoint-count 0)
             (start-time (current-seconds)))
        
        ;; Mark start point as visited
        (hash-set! visited (point-hash start-vec) #t)
        (set! orbit (cons (vector->list start-vec) orbit))
        
        ;; BFS expansion
        (let loop ()
          (when (and (not (null? queue))
                     (< (length orbit) max-size))
            (let ((current (car queue)))
              (set! queue (cdr queue))
              
              ;; Apply all Weyl generators
              (let ((neighbors (apply-weyl-generators current)))
                (for-each (lambda (neighbor)
                           (let ((neighbor-hash (point-hash neighbor)))
                             (unless (hash-has-key? visited neighbor-hash)
                               (hash-set! visited neighbor-hash #t)
                               (set! orbit (cons (vector->list neighbor) orbit))
                               (when (< (length orbit) max-size)
                                 (set! queue (cons neighbor queue)))
                               
                               ;; Checkpoint
                               (when (and (> checkpoint-interval 0)
                                          (= (modulo (length orbit) checkpoint-interval) 0))
                                 (save-checkpoint orbit checkpoint-count)
                                 (set! checkpoint-count (add1 checkpoint-count))))))
                         neighbors)))
            
            (loop)))
        
        (let* ((end-time (current-seconds))
               (computation-time (- end-time start-time)))
          (hash 'orbit orbit
                'size (length orbit)
                'max-size max-size
                'checkpoints checkpoint-count
                'computation-time computation-time
                'start-point (vector->list start-vec)
                'use-canonicalization #f)))))

;; ============================================================================
;; Checkpoint Management
;; ============================================================================

;; Checkpoint storage directory
(define checkpoint-dir "./e8-checkpoints")

;; Ensure checkpoint directory exists
(define (ensure-checkpoint-dir)
  (unless (directory-exists? checkpoint-dir)
    (make-directory checkpoint-dir)))

;; Save checkpoint
(define (save-checkpoint orbit checkpoint-id)
  "Save orbit checkpoint to disk.
ORBIT: List of orbit points
CHECKPOINT-ID: Integer checkpoint identifier
Returns: Path to saved checkpoint file"
  (ensure-checkpoint-dir)
  (let ((checkpoint-file (build-path checkpoint-dir (format "checkpoint-~a.json" checkpoint-id))))
    (with-output-to-file checkpoint-file
      (lambda ()
        (write-json (hash 'orbit orbit
                         'checkpoint-id checkpoint-id
                         'size (length orbit)
                         'timestamp (current-seconds)))))
    checkpoint-file))

;; Load checkpoint
(define (load-checkpoint checkpoint-id)
  "Load orbit checkpoint from disk.
CHECKPOINT-ID: Integer checkpoint identifier
Returns: Hash with orbit data or #f if not found"
  (let ((checkpoint-file (build-path checkpoint-dir (format "checkpoint-~a.json" checkpoint-id))))
    (if (file-exists? checkpoint-file)
        (with-input-from-file checkpoint-file
          (lambda ()
            (read-json)))
        #f)))

;; Get Weyl orbit computation status
(define (weyl-orbit-status)
  "Get status of Weyl orbit computation system.
Returns: Hash with status information"
  (let ((checkpoints (if (directory-exists? checkpoint-dir)
                         (length (directory-list checkpoint-dir))
                         0)))
    (hash 'status "ready"
          'checkpoints checkpoints
          'checkpoint-dir checkpoint-dir)))

