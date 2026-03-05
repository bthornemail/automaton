#lang racket/base

;; Provenance Chain Protocol (PCP)
;; Meta-Log Substrate System - Racket Implementation

(require "runtime.rkt")

(provide
 make-provenance-record
 provenance-record?
 provenance-record-id
 provenance-record-timestamp
 provenance-record-operation
 provenance-record-inputs
 provenance-record-outputs
 provenance-record-cost-metrics
 provenance-record-previous-hash
 provenance-record-hash
 add-provenance-record
 get-provenance-by-hash
 get-provenance-chain)

;; Provenance Record Structure
(struct provenance-record (id timestamp operation inputs outputs cost-metrics previous-hash hash) #:transparent)

;; Create provenance record
(define (make-provenance-record operation inputs outputs previous-hash cost-metrics)
  (let* ((id (generate-uuid))
         (timestamp (current-timestamp))
         (record-data (list id timestamp operation inputs outputs cost-metrics previous-hash))
         (hash (content-hash record-data '())))
    (provenance-record id timestamp operation inputs outputs cost-metrics previous-hash hash)))

;; Provenance chain storage
(define provenance-chain (make-hash))

;; Add provenance record
(define (add-provenance-record record)
  (hash-set! provenance-chain (provenance-record-hash record) record)
  (provenance-record-hash record))

;; Get provenance by hash
(define (get-provenance-by-hash hash)
  (hash-ref provenance-chain hash #f))

;; Get provenance chain for memory object
(define (get-provenance-chain memory-uri)
  (let ((mem-obj (substrate-get-memory memory-uri)))
    (if mem-obj
        (build-provenance-chain (memory-object-uri mem-obj) '())
        '())))

;; Build provenance chain backwards
(define (build-provenance-chain current-hash chain)
  (let ((record (get-provenance-record-by-output-hash current-hash)))
    (if (not record)
        chain
        (let ((prev-hash (provenance-record-previous-hash record)))
          (if (or (not prev-hash) (member prev-hash chain))
              (cons record chain)
              (build-provenance-chain prev-hash (cons record chain)))))))

;; Find provenance record by output hash
(define (get-provenance-record-by-output-hash hash)
  (for/or ([(key val) (in-hash provenance-chain)])
    (if (any-output-matches? (provenance-record-outputs val) hash)
        val
        #f)))

;; Check if any output matches hash
(define (any-output-matches? outputs hash)
  (for/or ([output outputs])
    (equal? (list-ref output 1) hash)))  ; output is (id hash role)

