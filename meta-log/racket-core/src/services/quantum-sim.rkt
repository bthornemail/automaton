#lang racket/base

;; Quantum Simulation Service
;; Wrapper service for quantum.rkt module

(require web-server/servlet
         web-server/servlet-env
         web-server/http
         json
         racket/match
         "../physics/quantum.rkt")

(provide
 start-quantum-sim)

;; Helper to create JSON response
(define (json-response data [code 200])
  (response/full
   code
   #"OK"
   (current-seconds)
   #"application/json"
   (list (make-header #"Content-Type" #"application/json"))
   (list (string->bytes/utf-8 (jsexpr->string data)))))

;; HTTP API dispatcher
(define (quantum-sim-dispatcher req)
  (let ((path (map path/param-path (url-path (request-uri req)))))
    (match path
      [(list "quantum" "info")
       (json-response (hash 'service "quantum-sim"
                           'version "1.0.0"
                           'note "This service wraps the quantum.rkt module. Use quantum.rkt directly for quantum operations."))]
      [_
       (json-response (hash 'error "Not found" 'path path) 404)])))

;; Start API server
(define (start-quantum-sim [port 8004])
  (serve/servlet quantum-sim-dispatcher
                 #:port port
                 #:servlet-regexp #rx""
                 #:launch-browser? #f))


