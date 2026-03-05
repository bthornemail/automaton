#lang racket/base

;; Multi-Protocol Worker for Distributed E8
;; Meta-Log Substrate System - Racket Implementation
;;
;; Worker with multi-protocol discovery and fallback support

(require racket/hash
         racket/match
         "distributed-e8-worker.rkt"
         "ble-discovery.rkt"
         "ipv6-discovery.rkt"
         "websocket-discovery.rkt"
         "wifi-mesh.rkt")

(provide
 start-multi-protocol-worker
 discover-coordinator-multi-protocol
 multi-protocol-worker-config?
 multi-protocol-worker-config
 multi-protocol-worker-config-node-id
 multi-protocol-worker-config-coordinator-addr
 multi-protocol-worker-config-use-ble
 multi-protocol-worker-config-use-ipv6
 multi-protocol-worker-config-use-websocket
 multi-protocol-worker-config-use-wifi-mesh
 multi-protocol-worker-config-fallback-order)

;; ============================================================================
;; Data Structures
;; ============================================================================

;; Multi-Protocol Worker Configuration
(struct multi-protocol-worker-config
  (node-id
   coordinator-addr
   use-ble
   use-ipv6
   use-websocket
   use-wifi-mesh
   fallback-order)  ; Order to try protocols: '(ble ipv6 websocket udp wifi)
  #:transparent)

;; ============================================================================
;; Multi-Protocol Operations
;; ============================================================================

;; Discover Coordinator Using Multiple Protocols
(define (discover-coordinator-multi-protocol config)
  "Try multiple protocols to discover coordinator.
CONFIG: multi-protocol-worker-config instance
Returns: Hash with coordinator info or #f"
  (let ((fallback-order (multi-protocol-worker-config-fallback-order config)))
    (let loop ([protocols fallback-order])
      (if (null? protocols)
          #f
          (let* ((protocol (car protocols))
                 (coordinator (try-protocol-discovery protocol config)))
            (if coordinator
                coordinator
                (loop (cdr protocols))))))))

;; Try Protocol-Specific Discovery
(define (try-protocol-discovery protocol config)
  "Try to discover coordinator using specific protocol.
PROTOCOL: Symbol protocol identifier
CONFIG: multi-protocol-worker-config instance
Returns: Hash with coordinator info or #f"
  (case protocol
    [(ble)
     (if (multi-protocol-worker-config-use-ble config)
         (let* ((ble-available-fn (dynamic-require "services/ble-discovery.rkt" 'ble-available?))
                (available (ble-available-fn)))
           (if available
               (let ((results (ble-scan-coordinator 5)))
                 (if (not (null? results))
                     (car results)
                     #f))
               #f))
         #f)]
    [(ipv6)
     (if (multi-protocol-worker-config-use-ipv6 config)
         (let ((link-local (ipv6-link-local-address)))
           (if link-local
               (hash 'address link-local
                     'tcp_port 8800
                     'udp_port 9800
                     'method "IPv6")
               #f))
         #f)]
    [(websocket)
     (if (multi-protocol-worker-config-use-websocket config)
         (let* ((coord-addr (multi-protocol-worker-config-coordinator-addr config))
                (coord-url (format "ws://~a:3800/e8-discovery" coord-addr))
                (result (websocket-connect-to-coordinator coord-url)))
           (if (equal? (hash-ref result 'status) "connected")
               (hash 'address coord-addr
                     'tcp_port 8800
                     'ws_port 3800
                     'method "WebSocket")
               #f))
         #f)]
    [(udp)
     ;; UDP discovery (always available as fallback)
     (let ((coord-addr (multi-protocol-worker-config-coordinator-addr config)))
       (hash 'address coord-addr
             'tcp_port 8800
             'udp_port 9800
             'method "UDP"))]
    [(wifi-mesh)
     (if (multi-protocol-worker-config-use-wifi-mesh config)
         (let ((mesh-config (wifi-mesh-config "E8-Mesh" "password123" 6 'mesh #t)))
           (let ((result (wifi-mesh-connect mesh-config)))
             (if (equal? (hash-ref result 'status) "connected")
                 (hash 'address (multi-protocol-worker-config-coordinator-addr config)
                       'tcp_port 8800
                       'method "WiFi-Mesh")
                 #f)))
         #f)]
    [else #f]))

;; Start Multi-Protocol Worker
(define (start-multi-protocol-worker config)
  "Start worker with multi-protocol support.
CONFIG: multi-protocol-worker-config instance
Returns: Thread running worker"
  ;; Discover coordinator using multiple protocols
  (let ((coordinator (discover-coordinator-multi-protocol config)))
    (if coordinator
        (begin
          ;; Start protocol-specific connections
          (when (multi-protocol-worker-config-use-ble config)
            (ble-announce-worker (multi-protocol-worker-config-node-id config)
                                (hash 'e8_compute #t)
                                (hash-ref coordinator 'address)))
          
          (when (multi-protocol-worker-config-use-ipv6 config)
            (ipv6-multicast-announce (hash 'node_id (multi-protocol-worker-config-node-id config)
                                          'address (ipv6-link-local-address))))
          
          ;; Start main worker loop with discovered coordinator
          (let ((worker-cfg (worker-config (multi-protocol-worker-config-node-id config)
                                          (hash-ref coordinator 'address)
                                          9800  ; UDP port
                                          8800  ; TCP port
                                          1000000  ; max orbit size
                                          100000)))  ; checkpoint interval
            (start-worker worker-cfg)))
        (error "Could not discover coordinator via any protocol"))))

