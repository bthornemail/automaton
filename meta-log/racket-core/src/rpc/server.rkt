#lang racket/base

;; RPC Server for Emacs Integration
;; JSON-RPC 2.0 server

(require racket/tcp
         racket/date
         json
         "protocol.rkt"
         "../api.rkt")

(provide
 start-rpc-server
 handle-rpc-request)

;; Method registry
(define method-handlers (make-hash))

;; Register method handler
(define (register-method method handler)
  (hash-set! method-handlers method handler))

;; Logging helper
(define (log-message level message [data #f])
  (let ((timestamp (date->string (current-date) #t)))
    (printf "[~a] [~a] ~a" timestamp level message)
    (when data
      (printf " ~a" data))
    (printf "\n")
    (flush-output)))

;; Validate RPC parameters
(define (validate-params params required-keys)
  (for ([key required-keys])
    (unless (hash-has-key? params key)
      (error (format "Missing required parameter: ~a" key)))))

;; Handle RPC request with enhanced error handling and logging
(define (handle-rpc-request request)
  (let ((method (rpc-request-method request))
        (params (rpc-request-params request))
        (id (rpc-request-id request)))
    (log-message "INFO" (format "RPC request: ~a" method) params)
    (let ((handler (hash-ref method-handlers method #f)))
      (if handler
          (with-handlers ([exn:fail:contract? (lambda (e)
                                                (log-message "ERROR" (format "Contract violation in ~a" method) (exn-message e))
                                                (make-rpc-error -32602
                                                               "Invalid params"
                                                               (exn-message e)
                                                               id))]
                          [exn:fail? (lambda (e)
                                       (log-message "ERROR" (format "Error in ~a" method) (exn-message e))
                                       (make-rpc-error -32000
                                                      (exn-message e)
                                                      (format "~a" e)
                                                      id))])
            (let ((result (handler params)))
              (log-message "INFO" (format "RPC success: ~a" method))
              (make-rpc-response result id)))
          (begin
            (log-message "WARN" (format "Method not found: ~a" method))
          (make-rpc-error -32601
                         "Method not found"
                         #f
                           id))))))

;; Register core methods with input validation
(register-method "compute-h1"
                 (lambda (params)
                   (validate-params params '(source))
                   (let ((source (hash-ref params 'source)))
                     (unless (string? source)
                       (error "source must be a string"))
                     (compute-h1-from-source source))))

(register-method "compute-h1-detailed"
                 (lambda (params)
                   (validate-params params '(source))
                   (let ((source (hash-ref params 'source)))
                     (unless (string? source)
                       (error "source must be a string"))
                     (compute-h1-from-source-detailed source))))

(register-method "prolog-query"
                 (lambda (params)
                   (validate-params params '(query))
                   (let ((query (hash-ref params 'query)))
                     (unless (string? query)
                       (error "query must be a string"))
                     (query-prolog query))))

(register-method "datalog-query"
                 (lambda (params)
                   (validate-params params '(query))
                   (let ((query (hash-ref params 'query)))
                     (unless (string? query)
                       (error "query must be a string"))
                     (datalog-fixpoint)
                     (query-prolog query))))

(register-method "m-expr-eval"
                 (lambda (params)
                   (validate-params params '(expr))
                   (let ((expr (hash-ref params 'expr)))
                     (unless (string? expr)
                       (error "expr must be a string"))
                     (let ((m-expr (parse-m-expr expr)))
                       (compile-m->s m-expr)))))

;; Start RPC server with logging
(define (start-rpc-server port)
  (define listener (tcp-listen port 5 #t))
  (log-message "INFO" (format "Starting RPC server on port ~a" port))
  (printf "RPC server listening on port ~a\n" port)
  
  (let loop ()
    (define-values (in out) (tcp-accept listener))
    (thread
     (lambda ()
       (with-handlers ([exn:fail? (lambda (e)
                                   (log-message "ERROR" "Connection error" (exn-message e))
                                   (fprintf out "~a\n" (jsexpr->string
                                                       (hash 'error (exn-message e))))
                                   (close-output-port out))])
         (let ((line (read-line in)))
           (if (eof-object? line)
               (begin
                 (log-message "INFO" "Client disconnected")
                 (close-input-port in))
               (begin
                 (log-message "DEBUG" "Received request" (substring line 0 (min 100 (string-length line))))
                 (let* ((rpc-req (parse-rpc-request line))
                        (rpc-resp (handle-rpc-request rpc-req)))
                   (fprintf out "~a\n" (jsexpr->string (rpc-response->json rpc-resp)))
                 (flush-output out)
                   (close-output-port out))))))))
    (loop)))

