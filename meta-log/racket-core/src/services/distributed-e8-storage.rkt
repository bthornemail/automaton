#lang racket/base

;; Distributed E8 Storage
;; Meta-Log Substrate System - Racket Implementation
;;
;; Handles result aggregation and storage

(require json
         racket/file
         racket/port
         racket/hash
         racket/list
         racket/string
         "weyl-point-dht.rkt"
         "weyl-blackboard.rkt")

(provide
 aggregate-results
 save-result-batch
 load-result-batch
 merge-orbit-results)

;; ============================================================================
;; Result Aggregation
;; ============================================================================

;; Aggregate results from multiple workers
(define (aggregate-results storage-path task-results)
  "Aggregate E8 orbit results from multiple workers into unified dataset.
STORAGE-PATH: String path to storage directory
TASK-RESULTS: List of hash results from workers
Returns: Integer total unique points"
  (let ((all-points (make-hash))
        (total-count 0))
    
    ;; Merge all orbit points (deduplicate)
    (for-each (lambda (result)
                (let ((points (hash-ref result 'orbit_points '())))
                  (for-each (lambda (point)
                              (let ((point-key (point-to-key point)))
                                (unless (hash-has-key? all-points point-key)
                                  (hash-set! all-points point-key point)
                                  (set! total-count (add1 total-count)))))
                            points)))
              task-results)
    
    ;; Save aggregated result
    (let ((output-file (build-path storage-path "aggregated-orbit.json")))
      (with-output-to-file output-file
        (lambda ()
          (write-json (hash 'total_points total-count
                           'points (hash-values all-points)
                           'timestamp (current-seconds))))))
    
    total-count))

;; Convert point to key for deduplication
(define (point-to-key point)
  "Convert point to hash key for deduplication.
POINT: List or vector of 8 coordinates
Returns: String key"
  (let ((coords (if (vector? point)
                    (vector->list point)
                    point)))
    (string-join (map (lambda (c) (format "~a" (exact->inexact (round (* c 1000))))) coords) ",")))

;; Save result batch
(define (save-result-batch orbit-data storage-path)
  "Save batch of orbit data to storage.
ORBIT-DATA: List of orbit points
STORAGE-PATH: String path to storage directory
Returns: Path to saved file"
  (let ((batch-file (build-path storage-path (format "batch-~a.json" (current-seconds)))))
    (with-output-to-file batch-file
      (lambda ()
        (write-json (hash 'points orbit-data
                         'count (length orbit-data)
                         'timestamp (current-seconds)))))
    batch-file))

;; Load result batch
(define (load-result-batch batch-file)
  "Load result batch from storage.
BATCH-FILE: Path to batch file
Returns: Hash with batch data or #f"
  (if (file-exists? batch-file)
      (with-input-from-file batch-file
        (lambda ()
          (read-json)))
      #f))

;; Merge orbit results
(define (merge-orbit-results results)
  "Merge and deduplicate multiple orbit results.
RESULTS: List of hash results
Returns: Hash with merged orbit"
  (let ((all-points (make-hash))
        (total-count 0))
    
    (for-each (lambda (result)
                (let ((points (hash-ref result 'orbit_points '())))
                  (for-each (lambda (point)
                              (let ((point-key (point-to-key point)))
                                (unless (hash-has-key? all-points point-key)
                                  (hash-set! all-points point-key point)
                                  (set! total-count (add1 total-count)))))
                            points)))
              results)
    
    (hash 'total_points total-count
          'points (hash-values all-points)
          'timestamp (current-seconds))))

