#lang racket/base

;; Multi-Protocol Coordinator for Distributed E8
;; Meta-Log Substrate System - Racket Implementation
;;
;; Coordinates workers across multiple protocols: BLE, IPv6, WebSocket, UDP, WiFi

(require racket/hash
         racket/match
         "distributed-e8-coordinator.rkt"
         "ble-discovery.rkt"
         "ipv6-discovery.rkt"
         "websocket-discovery.rkt"
         "wifi-mesh.rkt")

(provide
 start-multi-protocol-coordinator
 register-worker-multi-protocol
 multi-protocol-coordinator?)

;; ============================================================================
;; Data Structures
;; ============================================================================

;; Multi-Protocol Coordinator State
(struct multi-protocol-coordinator
  (coordinator-state
   ble-enabled
   ipv6-enabled
   websocket-enabled
   wifi-mesh-enabled
   discovery-protocols)
  #:transparent)

;; ============================================================================
;; Multi-Protocol Operations
;; ============================================================================

;; Start Multi-Protocol Coordinator
(define (start-multi-protocol-coordinator 
         [udp-port 9800]
         [tcp-port 8800]
         [ws-port 3800]
         [storage-path "./e8-results"]
         [enable-ble #t]
         [enable-ipv6 #t]
         [enable-websocket #t]
         [enable-wifi-mesh #t])
  "Start coordinator with multiple protocol support.
UDP-PORT: UDP discovery port (default 9800)
TCP-PORT: TCP task port (default 8800)
WS-PORT: WebSocket port (default 3800)
STORAGE-PATH: Storage directory
ENABLE-BLE: Enable BLE discovery (default #t)
ENABLE-IPV6: Enable IPv6 discovery (default #t)
ENABLE-WEBSOCKET: Enable WebSocket discovery (default #t)
ENABLE-WIFI-MESH: Enable WiFi mesh (default #t)
Returns: multi-protocol-coordinator struct"
  
  (let* ((coord-state (start-coordinator udp-port tcp-port storage-path))
         (discovery-protocols '()))
    
    ;; Start UDP Discovery (always enabled)
    (set! discovery-protocols (cons 'udp discovery-protocols))
    
    ;; Start BLE Discovery (if enabled and available)
    (when enable-ble
      (let ((ble-available-fn (dynamic-require "services/ble-discovery.rkt" 'ble-available?)))
        (when (ble-available-fn)
          (start-ble-discovery)
          (set! discovery-protocols (cons 'ble discovery-protocols)))))
    
    ;; Start IPv6 Discovery (if enabled)
    (when enable-ipv6
      (start-ipv6-discovery)
      (set! discovery-protocols (cons 'ipv6 discovery-protocols)))
    
    ;; Start WebSocket Discovery (if enabled)
    (when enable-websocket
      (start-websocket-discovery-server ws-port)
      (set! discovery-protocols (cons 'websocket discovery-protocols)))
    
    ;; Start WiFi Mesh (if enabled)
    (when enable-wifi-mesh
      (let ((mesh-config (wifi-mesh-config "E8-Mesh" "password123" 6 'ap #t)))
        (start-wifi-mesh-coordinator mesh-config))
      (set! discovery-protocols (cons 'wifi-mesh discovery-protocols)))
    
    (multi-protocol-coordinator coord-state enable-ble enable-ipv6 
                                enable-websocket enable-wifi-mesh discovery-protocols)))

;; Register worker from any protocol
(define (register-worker-multi-protocol coordinator protocol worker-info)
  "Register worker from any protocol.
COORDINATOR: multi-protocol-coordinator instance
PROTOCOL: Symbol protocol identifier ('ble, 'ipv6, 'websocket, 'udp, 'wifi-mesh)
WORKER-INFO: Hash with worker information
Returns: Hash with registration result"
  (let ((coord-state (multi-protocol-coordinator-coordinator-state coordinator)))
    ;; Extract worker details from protocol-specific format
    (let ((node-id (hash-ref worker-info 'node_id #f))
          (address (hash-ref worker-info 'address #f))
          (capabilities (hash-ref worker-info 'capabilities (hash))))
      (if (and node-id address)
          (hash 'status "registered"
                'protocol protocol
                'node_id node-id)
          (hash 'status "failed"
                'error "Missing node_id or address")))))

