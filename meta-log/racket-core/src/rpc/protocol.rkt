#lang racket/base

;; RPC Protocol Definitions
;; JSON-RPC 2.0 protocol for Emacs integration

(require json)

(provide
 rpc-request?
 rpc-response?
 make-rpc-request
 make-rpc-response
 rpc-error?
 make-rpc-error
 parse-rpc-request
 rpc-request-method
 rpc-request-params
 rpc-request-id
 rpc-response-result
 rpc-response-error
 rpc-response-id
 rpc-response->json)

;; RPC Request Structure
(struct rpc-request (jsonrpc method params id) #:transparent)

;; RPC Response Structure
(struct rpc-response (jsonrpc result error id) #:transparent)

;; RPC Error Structure
(struct rpc-error (code message data) #:transparent)

;; Create RPC request
(define (make-rpc-request method params [id #f])
  (rpc-request "2.0" method params id))

;; Create RPC response
(define (make-rpc-response result [id #f])
  (rpc-response "2.0" result #f id))

;; Create RPC error response
(define (make-rpc-error code message [data #f] [id #f])
  (rpc-response "2.0" #f (rpc-error code message data) id))

;; Parse RPC request from JSON
(define (parse-rpc-request json-str)
  (let ((data (string->jsexpr json-str)))
    (make-rpc-request (hash-ref data 'method)
                     (hash-ref data 'params (hash))
                     (hash-ref data 'id #f))))

;; Convert RPC response to JSON
(define (rpc-response->json response)
  (let ((result (hash 'jsonrpc "2.0"
                     'id (rpc-response-id response))))
    (if (rpc-response-error response)
        (hash-set* result
                  'error (hash 'code (rpc-error-code (rpc-response-error response))
                              'message (rpc-error-message (rpc-response-error response))
                              'data (rpc-error-data (rpc-response-error response))))
        (hash-set result 'result (rpc-response-result response)))))

