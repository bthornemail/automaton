#lang racket/base

;; Content Addressing
;; Meta-Log Substrate System - Racket Implementation

(require racket/string
         "runtime.rkt")

(provide
 content-address
 resolve-content-address
 mlss-uri?)

;; Content addressing URI format: mlss://sha3-256/<hash>
(define (content-address hash)
  (string-append "mlss://sha3-256/" hash))

;; Resolve content address to memory object
(define (resolve-content-address uri)
  (if (mlss-uri? uri)
      (substrate-get-memory uri)
      #f))

;; Check if URI is mlss:// format
(define (mlss-uri? uri)
  (string-prefix? uri "mlss://"))

