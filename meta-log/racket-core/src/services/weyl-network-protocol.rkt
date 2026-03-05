#lang racket/base

;; Weyl Network Protocol
;; Meta-Log Substrate System - Racket Implementation
;;
;; Network protocol for sharing Weyl points across distributed nodes
;; Uses JSON-RPC 2.0 for message format, TCP/IP for transport

(require racket/tcp
         racket/match
         json
         racket/list
         racket/string
         "weyl-point-dht.rkt")

(provide
 make-network-node
 send-find-node
 send-find-value
 send-store
 send-ping
 handle-message
 start-network-server)

;; ============================================================================
;; Protocol Messages
;; ============================================================================

;; Message types
(define FIND_NODE "FIND_NODE")
(define FIND_VALUE "FIND_VALUE")
(define STORE "STORE")
(define PING "PING")
(define PONG "PONG")

;; Network Node structure
(struct network-node
  (node-id
   dht
   connections
   message-handlers)
  #:transparent)

;; ============================================================================
;; Message Serialization
;; ============================================================================

;; Serialize message to JSON-RPC 2.0 format
(define (serialize-message msg-type params [id #f])
  (hash 'jsonrpc "2.0"
        'method msg-type
        'params params
        'id (or id (random 1000000))))

;; Deserialize JSON-RPC 2.0 message
(define (deserialize-message json-str)
  (string->jsexpr json-str))

;; ============================================================================
;; Network Operations
;; ============================================================================

;; Generate node ID (helper - must be defined before use)
(define (generate-node-id)
  (let ((bytes (make-bytes 32)))
    (for ([i (in-range 32)])
      (bytes-set! bytes i (random 256)))
    bytes))

;; Create network node
(define (make-network-node [node-id #f] [dht #f])
  "Create a new network node.
NODE-ID: Optional 256-bit node identifier
DHT: Optional weyl-dht-node instance
Returns: network-node struct"
  (let* ((node-id-val (or node-id (generate-node-id)))
         (dht-instance (or dht (make-weyl-dht node-id-val)))
         (connections (make-hash))
         (handlers (make-hash)))
    (network-node node-id-val dht-instance connections handlers)))

;; Send FIND_NODE message
(define (send-find-node node target-key)
  "Send FIND_NODE message to find DHT node closest to key.
NODE: network-node instance
TARGET-KEY: 256-bit key (bytes)
Returns: Hash with closest nodes"
  (hash 'message-type FIND_NODE
        'target-key target-key
        'timestamp (current-seconds)))

;; Send FIND_VALUE message
(define (send-find-value node dht-key)
  "Send FIND_VALUE message to find Weyl point mapping.
NODE: network-node instance
DHT-KEY: 256-bit key (bytes)
Returns: Hash with Weyl point mapping or #f"
  (let ((result (dht-query (network-node-dht node) dht-key)))
    (if result
        (hash 'message-type FIND_VALUE
              'found #t
              'value result)
        (hash 'message-type FIND_VALUE
              'found #f))))

;; Send STORE message
(define (send-store node bip32-path e8-point [weyl-orbit #f])
  "Send STORE message to store Weyl point mapping.
NODE: network-node instance
BIP32-PATH: String BIP32 path
E8-POINT: Vector or list of 8 coordinates
WEYL-ORBIT: Optional Weyl orbit
Returns: Hash with storage result"
  (let ((result (dht-store (network-node-dht node) bip32-path e8-point weyl-orbit)))
    (hash 'message-type STORE
          'status "stored"
          'result result)))

;; Send PING message
(define (send-ping node)
  "Send PING message for node health check.
NODE: network-node instance
Returns: Hash with PONG response"
  (hash 'message-type PING
        'timestamp (current-seconds)))

;; Handle incoming message
(define (handle-message node message)
  "Handle incoming network message.
NODE: network-node instance
MESSAGE: Hash with message data
Returns: Hash with response"
  (let ((msg-type (hash-ref message 'method #f)))
    (match msg-type
      ["FIND_NODE"
       (let* ((msg-params (hash-ref message 'params (hash)))
              (target-key (hash-ref msg-params 'target-key #f)))
         (if target-key
             (hash 'jsonrpc "2.0"
                   'result (hash 'nodes (list (network-node-node-id node)))
                   'id (hash-ref message 'id #f))
             (hash 'jsonrpc "2.0"
                   'error (hash 'code -32602 'message "Invalid params")
                   'id (hash-ref message 'id #f))))]
      
      ["FIND_VALUE"
       (let* ((msg-params (hash-ref message 'params (hash)))
              (dht-key (hash-ref msg-params 'dht-key #f)))
         (if dht-key
             (let ((result (send-find-value node dht-key)))
               (hash 'jsonrpc "2.0"
                     'result result
                     'id (hash-ref message 'id #f)))
             (hash 'jsonrpc "2.0"
                   'error (hash 'code -32602 'message "Invalid params")
                   'id (hash-ref message 'id #f))))]
      
      ["STORE"
       (let* ((msg-params (hash-ref message 'params (hash)))
              (bip32-path (hash-ref msg-params 'bip32-path #f))
              (e8-point (hash-ref msg-params 'e8-point #f)))
         (if (and bip32-path e8-point)
             (let ((result (send-store node bip32-path e8-point)))
               (hash 'jsonrpc "2.0"
                     'result result
                     'id (hash-ref message 'id #f)))
             (hash 'jsonrpc "2.0"
                   'error (hash 'code -32602 'message "Invalid params")
                   'id (hash-ref message 'id #f))))]
      
      ["PING"
       (hash 'jsonrpc "2.0"
             'result (hash 'message-type PONG
                          'timestamp (current-seconds))
             'id (hash-ref message 'id #f))]
      
      [_
       (hash 'jsonrpc "2.0"
             'error (hash 'code -32601 'message "Method not found")
             'id (hash-ref message 'id #f))])))


;; Start network server
(define (start-network-server node [port 9000])
  "Start network server for Weyl point protocol.
NODE: network-node instance
PORT: TCP port (default 9000)
Returns: Thread running the server"
  (thread
   (lambda ()
     (let ((listener (tcp-listen port 5 #t)))
       (let loop ()
         (let-values ([(in out) (tcp-accept listener)])
           (thread
            (lambda ()
              (let ((line (read-line in)))
                (if (eof-object? line)
                    (begin
                      (close-input-port in)
                      (close-output-port out))
                    (let* ((message (deserialize-message line))
                           (response (handle-message node message))
                           (response-json (jsexpr->string response)))
                      (display response-json out)
                      (newline out)
                      (flush-output out)
                      (close-input-port in)
                      (close-output-port out))))))
           (loop)))))))

