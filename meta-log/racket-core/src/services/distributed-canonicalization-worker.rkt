#lang racket/base

;; Distributed Canonicalization Worker
;; Meta-Log Substrate System - Racket Implementation
;;
;; Implements distributed canonicalization workers for E8 Weyl point mapping
;; Uses map/reduce pattern: canonicalize seeds → hash partition → deduplicate

(require racket/list
         racket/vector
         racket/hash
         racket/string
         racket/file
         json
         openssl/sha1)

;; Import canonicalization functions
(require "weyl-canonicalization.rkt"
         "e8-api.rkt")

(provide
 canonicalize-seed-batch
 hash-partition-by-canonical-rep
 process-seed-range
 serialize-canonical-rep
 save-canonical-checkpoint
 load-canonical-checkpoint)

;; ============================================================================
;; Serialization
;; ============================================================================

;; Serialize canonical representative to deterministic string for deduplication
(define (serialize-canonical-rep canonical-rep)
  "Serialize canonical representative to deterministic string.
CANONICAL-REP: Vector of 8 coordinates (exact rationals or floats)
Returns: Deterministic string representation for use as hash key"
  (let ((coords (if (vector? canonical-rep)
                    (vector->list canonical-rep)
                    canonical-rep)))
    ;; Convert to exact rationals, then serialize
    (let ((exact-coords (map (lambda (c) 
                               (if (exact? c) c (inexact->exact c))) 
                             coords)))
      (string-join (map (lambda (c) 
                         (format "~a" c)) 
                       exact-coords) 
                   ","))))

;; ============================================================================
;; Hash Partitioning
;; ============================================================================

;; Hash partition canonical representative to worker ID
(define (hash-partition-by-canonical-rep canonical-rep num-workers)
  "Partition canonical representative to reducer worker using hash.
CANONICAL-REP: Vector of 8 coordinates
NUM-WORKERS: Number of reducer workers
Returns: Worker ID (0 to num-workers-1) for reducer assignment
Uses: h = hash(canonical-rep) mod N"
  (let* ((serialized (serialize-canonical-rep canonical-rep))
         (hash-bytes (sha256 (string->bytes/utf-8 serialized)))
         (hash-int (for/fold ([acc 0])
                            ([i (in-range (min 8 (bytes-length hash-bytes)))])
                    (+ (* acc 256) (bytes-ref hash-bytes i))))
         (worker-id (modulo hash-int num-workers)))
    worker-id))

;; ============================================================================
;; Batch Canonicalization
;; ============================================================================

;; Canonicalize a batch of seeds and group by canonical representative
(define (canonicalize-seed-batch seeds simple-roots)
  "Canonicalize batch of seeds and group by canonical representative.
SEEDS: List of seed vectors (vectors or lists of 8 coordinates)
SIMPLE-ROOTS: List of simple root vectors
Returns: Hash map canonical-rep-key → list-of-seeds
Groups seeds that map to the same canonical representative"
  (let ((canonical-map (make-hash)))
    (for-each (lambda (seed)
                (let* ((canonical (canonicalize-to-dominant-chamber seed simple-roots))
                       (canonical-key (serialize-canonical-rep canonical)))
                  (if (hash-has-key? canonical-map canonical-key)
                      (let ((existing-seeds (hash-ref canonical-map canonical-key)))
                        (hash-set! canonical-map canonical-key (cons seed existing-seeds)))
                      (hash-set! canonical-map canonical-key (list seed)))))
              seeds)
    canonical-map))

;; ============================================================================
;; Seed Range Processing
;; ============================================================================

;; Checkpoint storage directory for canonicalization
(define canonical-checkpoint-dir "./e8-canonical-checkpoints")

;; Ensure checkpoint directory exists
(define (ensure-canonical-checkpoint-dir)
  (unless (directory-exists? canonical-checkpoint-dir)
    (make-directory canonical-checkpoint-dir)))

;; Save canonicalization checkpoint
(define (save-canonical-checkpoint canonical-reps checkpoint-id [metadata (hash)])
  "Save canonical representatives checkpoint to disk.
CANONICAL-REPS: Hash map canonical-rep-key → list-of-seeds
CHECKPOINT-ID: Integer checkpoint identifier
METADATA: Optional hash with additional metadata
Returns: Path to saved checkpoint file"
  (ensure-canonical-checkpoint-dir)
  (let ((checkpoint-file (build-path canonical-checkpoint-dir 
                                     (format "canonical-checkpoint-~a.json" checkpoint-id))))
    (with-output-to-file checkpoint-file
      (lambda ()
        (let ((canonical-list (hash-map canonical-reps 
                                        (lambda (key seeds)
                                          (hash 'canonical-rep key
                                                'seeds seeds)))))
          (write-json (hash 'canonical-reps canonical-list
                           'checkpoint-id checkpoint-id
                           'unique-count (hash-count canonical-reps)
                           'timestamp (current-seconds)
                           'metadata metadata)))))
    checkpoint-file))

;; Load canonicalization checkpoint
(define (load-canonical-checkpoint checkpoint-id)
  "Load canonical representatives checkpoint from disk.
CHECKPOINT-ID: Integer checkpoint identifier
Returns: Hash map canonical-rep-key → list-of-seeds or #f if not found"
  (let ((checkpoint-file (build-path canonical-checkpoint-dir 
                                     (format "canonical-checkpoint-~a.json" checkpoint-id))))
    (if (file-exists? checkpoint-file)
        (with-input-from-file checkpoint-file
          (lambda ()
            (let* ((data (read-json))
                   (canonical-list (hash-ref data 'canonical-reps '()))
                   (canonical-map (make-hash)))
              (for-each (lambda (entry)
                         (let ((key (hash-ref entry 'canonical-rep))
                               (seeds (hash-ref entry 'seeds '())))
                           (hash-set! canonical-map key seeds)))
                       canonical-list)
              canonical-map)))
        #f)))

;; Process seed range: iterate seeds, canonicalize, emit to reducer
(define (process-seed-range seed-range simple-roots [checkpoint-interval 10000])
  "Process seed range: iterate seeds, canonicalize, emit canonical reps.
SEED-RANGE: Hash with seed range specification:
  - 'bounds: List of coordinate bounds (e.g., '((min-x max-x) ...))
  - 'start-index: Optional starting index for resuming
  - 'max-seeds: Optional maximum number of seeds to process
SIMPLE-ROOTS: List of simple root vectors
CHECKPOINT-INTERVAL: Save checkpoint every N seeds (default 10000)
Returns: Hash with results:
  - 'canonical-reps: Hash map canonical-rep-key → list-of-seeds
  - 'seeds-processed: Number of seeds processed
  - 'unique-canonical-reps: Number of unique canonical representatives
  - 'checkpoints: List of checkpoint IDs created"
  (let* ((bounds (hash-ref seed-range 'bounds #f))
         (start-index (hash-ref seed-range 'start-index 0))
         (max-seeds (hash-ref seed-range 'max-seeds #f))
         (canonical-map (make-hash))
         (seeds-processed 0)
         (checkpoint-count 0)
         (checkpoint-ids '()))
    
    (unless bounds
      (error "process-seed-range: missing 'bounds in seed-range"))
    
    ;; Generate seeds from bounds
    ;; For simplicity, assume bounds is a list of (min max) pairs for each coordinate
    ;; In production, this would be more sophisticated (e.g., Hilbert curve iteration)
    (let ((seed-generator (generate-seeds-from-bounds bounds start-index max-seeds)))
      (let loop ((seed (seed-generator)))
        (when seed
          (let* ((canonical (canonicalize-to-dominant-chamber seed simple-roots))
                 (canonical-key (serialize-canonical-rep canonical)))
            (if (hash-has-key? canonical-map canonical-key)
                (let ((existing-seeds (hash-ref canonical-map canonical-key)))
                  (hash-set! canonical-map canonical-key (cons seed existing-seeds)))
                (hash-set! canonical-map canonical-key (list seed)))
            
            (set! seeds-processed (add1 seeds-processed))
            
            ;; Checkpoint
            (when (and (> checkpoint-interval 0)
                      (= (modulo seeds-processed checkpoint-interval) 0))
              (let ((checkpoint-id checkpoint-count))
                (save-canonical-checkpoint canonical-map checkpoint-id)
                (set! checkpoint-ids (cons checkpoint-id checkpoint-ids))
                (set! checkpoint-count (add1 checkpoint-count))))
            
            (loop (seed-generator))))))
    
    (hash 'canonical-reps canonical-map
          'seeds-processed seeds-processed
          'unique-canonical-reps (hash-count canonical-map)
          'checkpoints (reverse checkpoint-ids))))

;; Generate seeds from bounds (simplified implementation)
;; In production, this would use more sophisticated iteration (e.g., Hilbert curve)
(define (generate-seeds-from-bounds bounds start-index [max-seeds #f])
  "Generate seed vectors from coordinate bounds.
BOUNDS: List of (min max) pairs for each coordinate
START-INDEX: Starting index for resuming
MAX-SEEDS: Optional maximum number of seeds to generate
Returns: Generator function that yields seed vectors or #f when done"
  (let ((current-index start-index)
        (seeds-generated 0)
        (bounds-list (if (list? bounds) bounds (make-list 8 (list -10.0 10.0)))))  ; Default bounds
    (lambda ()
      (if (and (or (not max-seeds) (< seeds-generated max-seeds))
               (< current-index 1000000))  ; Safety limit
          (let ((seed (make-vector 8)))
            ;; Simple iteration: convert index to coordinates
            ;; In production, use proper coordinate iteration (e.g., grid or Hilbert curve)
            (for ([i (in-range 8)])
              (let* ((bound-pair (if (< i (length bounds-list))
                                     (list-ref bounds-list i)
                                     (list -10.0 10.0)))  ; Default if not enough bounds
                     (min-val (car bound-pair))
                     (max-val (cadr bound-pair))
                     (coord (+ min-val (* (- max-val min-val) 
                                         (/ (modulo (+ current-index i) 100) 100.0)))))
                (vector-set! seed i coord)))
            (set! current-index (add1 current-index))
            (set! seeds-generated (add1 seeds-generated))
            seed)
          #f))))

