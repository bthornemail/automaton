#lang racket/base

;; Integration tests for RPC server

(require json
         "../src/rpc/server.rkt"
         "../src/rpc/protocol.rkt")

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
  (printf "\n=== RPC Integration Tests ===\n\n")
  (test-case "Parse valid RPC request"
    (lambda ()
      (let ((json-str "{\"jsonrpc\":\"2.0\",\"method\":\"compute-h1\",\"params\":{\"source\":\"(define x 1)\"},\"id\":1}"))
        (let ((req (parse-rpc-request json-str)))
          (unless (rpc-request? req)
            (error "RPC request parsing failed"))
          (unless (equal? (rpc-request-method req) "compute-h1")
            (error "Method mismatch"))))))
  
  (test-case "Create RPC response"
    (lambda ()
      (let ((resp (make-rpc-response (hash 'result 42) 1)))
        (unless (rpc-response? resp)
          (error "RPC response creation failed"))
        (unless (equal? (rpc-response-id resp) 1)
          (error "Response ID mismatch")))))
  
  (test-case "Handle invalid method"
    (lambda ()
      (let ((req (make-rpc-request "invalid-method" (hash) 1)))
        (let ((resp (handle-rpc-request req)))
          (unless (rpc-response? resp)
            (error "Response creation failed"))
          (unless (rpc-response-error resp)
            (error "Expected error response"))))))
  
  (printf "\nAll RPC integration tests completed!\n"))

(module+ main
  (run-tests))

