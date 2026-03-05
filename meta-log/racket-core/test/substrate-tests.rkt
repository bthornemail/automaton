#lang racket/base

;; Unit tests for substrate modules

(require "../src/substrate/runtime.rkt"
         "../src/substrate/binary.rkt")

;; Simple test framework
(define (test-case name test-func)
  (printf "Testing: ~a... " name)
  (with-handlers ([exn:fail? (lambda (e)
                              (printf "FAILED: ~a\n" (exn-message e))
                              #f)])
    (test-func)
    (printf "PASSED\n")
    #t))

(define (run-tests)
  (printf "\n=== Substrate Tests ===\n\n")
  (test-case "Create memory object"
    (lambda ()
      (let ((mem-obj (substrate-create-memory (string->bytes/utf-8 "test data") (hash 'type "test"))))
        (unless (memory-object? mem-obj)
          (error "Memory object creation failed"))
        (unless (bytes? (memory-object-data mem-obj))
          (error "Memory object data type mismatch")))))
  
  (test-case "Store and retrieve memory"
    (lambda ()
      (let* ((mem-obj (substrate-create-memory (string->bytes/utf-8 "test") (hash)))
             (uri (memory-object-uri mem-obj))
             (retrieved (substrate-get-memory uri)))
        (unless (memory-object? retrieved)
          (error "Memory retrieval failed"))
        (unless (bytes? (memory-object-data retrieved))
          (error "Retrieved data type mismatch")))))
  
  (test-case "Create CBS object"
    (lambda ()
      (let ((cbs (make-cbs #"test bytes" (hash 'encoding "raw"))))
        (unless (cbs? cbs)
          (error "CBS creation failed"))
        (unless (equal? (cbs-bytes cbs) #"test bytes")
          (error "CBS bytes mismatch")))))
  
  (printf "\nAll substrate tests completed!\n"))

(module+ main
  (run-tests))

