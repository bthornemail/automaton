#lang racket/base

;; Canonical Binary Substrate (CBS)
;; Meta-Log Substrate System - Racket Implementation

(require "runtime.rkt")

(provide
 make-cbs
 cbs?
 cbs-bytes
 cbs-meta
 cbs-constraints
 cbs-hash
 binary-xor
 binary-rotate
 binary-slice
 binary-concat)

;; CBS Structure
(struct cbs (id bytes meta constraints hash) #:transparent)

;; Create CBS object
(define (make-cbs bytes meta)
  (let* ((id (generate-uuid))
         (length-bytes (if (bytes? bytes)
                          (bytes-length bytes)
                          (length bytes)))
         (encoding (hash-ref meta 'encoding "raw"))
         (reversible (hash-ref meta 'reversible #t))
         (meta-full (hash-set* meta
                              'encoding encoding
                              'length length-bytes
                              'created-at (current-timestamp)
                              'version 1))
         (constraints (hash 'exec "none"
                           'max-len length-bytes
                           'reversible reversible))
         (hash (content-hash bytes meta-full)))
    (cbs id bytes meta-full constraints hash)))

;; Binary Transformations

;; XOR transform
(define (binary-xor cbs-obj mask)
  (let* ((bytes (cbs-bytes cbs-obj))
         (meta (cbs-meta cbs-obj))
         (mask-bytes (if (bytes? mask) mask (list->bytes mask)))
         (mask-len (bytes-length mask-bytes))
         (result (make-bytes (bytes-length bytes))))
    (for ([i (in-range (bytes-length bytes))])
      (bytes-set! result i
                   (bitwise-xor (bytes-ref bytes i)
                                (bytes-ref mask-bytes (modulo i mask-len)))))
    (make-cbs result
              (hash-set* meta
                         'transform "xor"
                         'transform-history (cons "xor"
                                                 (hash-ref meta 'transform-history '()))))))

;; Rotate bits
(define (binary-rotate cbs-obj n-bits direction)
  (let* ((bytes (cbs-bytes cbs-obj))
         (meta (cbs-meta cbs-obj))
         (n-bits-mod (modulo n-bits 8))
         (result (make-bytes (bytes-length bytes))))
    (for ([i (in-range (bytes-length bytes))])
      (let ((byte-val (bytes-ref bytes i)))
        (bytes-set! result i
                    (if (eq? direction 'left)
                        (bitwise-ior (arithmetic-shift byte-val n-bits-mod)
                                     (arithmetic-shift byte-val (- n-bits-mod 8)))
                        (bitwise-ior (arithmetic-shift byte-val (- n-bits-mod))
                                     (arithmetic-shift byte-val (- 8 n-bits-mod)))))))
    (make-cbs result
              (hash-set* meta
                         'transform "rotate"
                         'transform-history (cons (format "rotate-~a-~a" direction n-bits)
                                                 (hash-ref meta 'transform-history '()))))))

;; Slice bytes
(define (binary-slice cbs-obj start end)
  (let* ((bytes (cbs-bytes cbs-obj))
         (meta (cbs-meta cbs-obj))
         (sliced (subbytes bytes start end)))
    (make-cbs sliced
              (hash-set* meta
                         'transform "slice"
                         'slice-start start
                         'slice-end end))))

;; Concatenate CBS objects
(define (binary-concat cbs1 cbs2)
  (let* ((bytes1 (cbs-bytes cbs1))
         (bytes2 (cbs-bytes cbs2))
         (meta (cbs-meta cbs1))
         (combined (bytes-append bytes1 bytes2)))
    (make-cbs combined
              (hash-set* meta
                         'transform "concat"
                         'transform-history (cons "concat"
                                                 (hash-ref meta 'transform-history '()))))))

