#lang racket/base

;; Meta-Log Racket Core - Main Entry Point
;; Provides RPC server for Emacs integration

(require racket/tcp
         json
         "api.rkt"
         "rpc/server.rkt")

(module+ main
  (define port-str (or (getenv "META_LOG_RPC_PORT") "8765"))
  (define port-num (string->number port-str))
  
  (if (not port-num)
      (error "Invalid port number" port-str)
      (begin
        (printf "Starting Meta-Log Racket Core RPC server on port ~a...\n" port-num)
        (start-rpc-server port-num))))


