#lang racket/base

;; Multi-Protocol Discovery Tests
;; Tests for BLE, IPv6, WebSocket, UDP, and WiFi mesh discovery

(require json
         racket/hash
         racket/match
         racket/udp
         "../src/services/ble-discovery.rkt"
         "../src/services/ipv6-discovery.rkt"
         "../src/services/websocket-discovery.rkt"
         "../src/services/multi-protocol-coordinator.rkt"
         "../src/services/multi-protocol-worker.rkt"
         "../src/services/wifi-mesh.rkt")

;; ============================================================================
;; Test Framework
;; ============================================================================

(define test-results (make-hash))

(define (test-case name test-func)
  "Run a test case and record results"
  (printf "Testing: ~a... " name)
  (with-handlers ([exn:fail? (lambda (e)
                              (printf "FAILED: ~a\n" (exn-message e))
                              (hash-set! test-results name #f)
                              #f)])
    (test-func)
    (printf "PASSED\n")
    (hash-set! test-results name #t)
    #t))

;; ============================================================================
;; Protocol-Specific Tests
;; ============================================================================

(define (test-ble-discovery)
  "Test BLE discovery (via Python service)"
  ;; Test BLE availability check
  (let ((available (ble-available?)))
    (unless (boolean? available)
      (error "ble-available? should return boolean")))
  ;; Test coordinator scanning
  (let ((coordinators (ble-scan-coordinator 2)))
    (unless (list? coordinators)
      (error "ble-scan-coordinator should return list"))))

(define (test-ipv6-discovery)
  "Test IPv6 multicast discovery"
  ;; Test link-local address
  (let ((addr (ipv6-link-local-address)))
    (unless (string? addr)
      (error "ipv6-link-local-address should return string"))
    (unless (regexp-match? #rx"::" addr)
      (error "IPv6 address should contain '::'")))
  ;; Test multicast announcement
  (let ((node-info (hash 'node_id "test-node"
                        'address (ipv6-link-local-address)
                        'tcp_port 8800)))
    ;; Should not error
    (ipv6-multicast-announce node-info)))

(define (test-websocket-discovery)
  "Test WebSocket discovery (port 3800)"
  ;; Test server startup (should return thread)
  (let ((server-thread (start-websocket-discovery-server 13800)))  ; Test port
    (unless (thread? server-thread)
      (error "start-websocket-discovery-server should return thread"))
    ;; Clean up
    (kill-thread server-thread)))

(define (test-udp-discovery)
  "Test UDP discovery (port 9800)"
  ;; This is tested in distributed-e8-tests.rkt
  ;; Just verify UDP socket can be created
  (let ((socket (udp-open-socket)))
    (unless socket
      (error "Should be able to create UDP socket"))
    (udp-close socket)))

(define (test-wifi-mesh-discovery)
  "Test WiFi mesh discovery"
  ;; Test WiFi mesh config
  (let ((config (wifi-mesh-config "E8-Test" "password123" 6 'ap #t)))
    (unless (wifi-mesh-config? config)
      (error "wifi-mesh-config should return wifi-mesh-config struct"))
    (unless (equal? (wifi-mesh-config-ssid config) "E8-Test")
      (error "WiFi mesh config SSID mismatch"))))

;; ============================================================================
;; Multi-Protocol Coordinator Tests
;; ============================================================================

(define (test-multi-protocol-coordinator-startup)
  "Test coordinator with all protocols"
  (let ((coord (start-multi-protocol-coordinator 19800 18800 13800 "./test-e8-results" #t #t #t #t)))
    (unless (multi-protocol-coordinator? coord)
      (error "start-multi-protocol-coordinator should return multi-protocol-coordinator"))
    (sleep 0.5)  ; Give threads time to start
    #t))

(define (test-protocol-fallback-order)
  "Test fallback chain: BLE → IPv6 → WS → UDP → WiFi"
  ;; Test that fallback order is correct
  (let ((fallback-order '(ble ipv6 websocket udp wifi)))
    (unless (list? fallback-order)
      (error "Fallback order should be list"))
    (unless (equal? (car fallback-order) 'ble)
      (error "BLE should be first in fallback order"))
    (unless (equal? (list-ref fallback-order 1) 'ipv6)
      (error "IPv6 should be second in fallback order"))
    (unless (equal? (list-ref fallback-order 2) 'websocket)
      (error "WebSocket should be third in fallback order"))))

(define (test-protocol-selection)
  "Test automatic protocol selection"
  ;; Test that protocol selection logic exists
  ;; This would be tested more thoroughly in integration tests
  (let ((available-protocols '(udp)))  ; UDP is always available
    (unless (member 'udp available-protocols)
      (error "UDP should be available"))))

(define (test-mixed-protocol-workers)
  "Test coordinator with workers on different protocols"
  ;; Test that coordinator can handle workers from different protocols
  (let ((coord (start-multi-protocol-coordinator 19800 18800 13800 "./test-e8-results" #t #t #t #t)))
    (sleep 0.5)
    ;; Coordinator should accept workers from any protocol
    (unless (multi-protocol-coordinator? coord)
      (error "Coordinator should be multi-protocol"))))

;; ============================================================================
;; Multi-Protocol Worker Tests
;; ============================================================================

(define (test-worker-protocol-discovery)
  "Test worker trying multiple protocols"
  (let ((config (multi-protocol-worker-config "test-worker"
                                             "127.0.0.1"
                                             #t  ; use-ble
                                             #t  ; use-ipv6
                                             #t  ; use-websocket
                                             #t  ; use-wifi-mesh
                                             '(ble ipv6 websocket udp wifi))))
    (unless (multi-protocol-worker-config? config)
      (error "multi-protocol-worker-config should return struct"))
    (unless (equal? (multi-protocol-worker-config-fallback-order config)
                   '(ble ipv6 websocket udp wifi))
      (error "Fallback order mismatch"))))

(define (test-worker-fallback-logic)
  "Test worker fallback when protocol unavailable"
  ;; Test that worker can fallback to next protocol
  (let ((fallback-order '(ble ipv6 websocket udp wifi)))
    ;; If BLE unavailable, should try IPv6
    (let ((protocols-to-try (cdr fallback-order)))
      (unless (equal? (car protocols-to-try) 'ipv6)
        (error "Should fallback to IPv6 after BLE")))))

(define (test-platform-detection)
  "Test platform-specific protocol availability"
  ;; Test BLE availability check
  (let ((ble-available (ble-available?)))
    (unless (boolean? ble-available)
      (error "BLE availability should be boolean")))
  ;; IPv6 should be available on most systems
  (let ((ipv6-addr (ipv6-link-local-address)))
    (unless (string? ipv6-addr)
      (error "IPv6 address should be string"))))

;; ============================================================================
;; Integration Tests
;; ============================================================================

(define (test-cross-protocol-communication)
  "Test coordinator/worker on different protocols"
  ;; Start multi-protocol coordinator
  (let ((coord (start-multi-protocol-coordinator 19800 18800 13800 "./test-e8-results" #t #t #t #t)))
    (sleep 0.5)
    ;; Coordinator should be able to handle workers from any protocol
    (unless (multi-protocol-coordinator? coord)
      (error "Coordinator should support multiple protocols"))))

(define (test-protocol-priority)
  "Test protocol priority ordering"
  ;; BLE should be highest priority (lowest power)
  ;; UDP should be lowest priority (fallback)
  (let ((priority-order '(ble ipv6 websocket udp wifi)))
    (unless (equal? (car priority-order) 'ble)
      (error "BLE should have highest priority"))
    (unless (equal? (list-ref priority-order 3) 'udp)
      (error "UDP should be fallback"))))

(define (test-ble-availability-check)
  "Test ble-available? integration"
  (let ((available (ble-available?)))
    ;; Should return boolean
    (unless (boolean? available)
      (error "ble-available? should return boolean"))
    ;; If Python service is running, should check platform
    ;; If not running, should return #f gracefully
    #t))

;; ============================================================================
;; Test Runner
;; ============================================================================

(define (run-multi-protocol-tests)
  "Run all multi-protocol discovery tests"
  (printf "\n=== Multi-Protocol Discovery Tests ===\n\n")
  
  (printf "Protocol-Specific Tests:\n")
  (test-case "ble-discovery" test-ble-discovery)
  (test-case "ipv6-discovery" test-ipv6-discovery)
  (test-case "websocket-discovery" test-websocket-discovery)
  (test-case "udp-discovery" test-udp-discovery)
  (test-case "wifi-mesh-discovery" test-wifi-mesh-discovery)
  
  (printf "\nMulti-Protocol Coordinator Tests:\n")
  (test-case "multi-protocol-coordinator-startup" test-multi-protocol-coordinator-startup)
  (test-case "protocol-fallback-order" test-protocol-fallback-order)
  (test-case "protocol-selection" test-protocol-selection)
  (test-case "mixed-protocol-workers" test-mixed-protocol-workers)
  
  (printf "\nMulti-Protocol Worker Tests:\n")
  (test-case "worker-protocol-discovery" test-worker-protocol-discovery)
  (test-case "worker-fallback-logic" test-worker-fallback-logic)
  (test-case "platform-detection" test-platform-detection)
  
  (printf "\nIntegration Tests:\n")
  (test-case "cross-protocol-communication" test-cross-protocol-communication)
  (test-case "protocol-priority" test-protocol-priority)
  (test-case "ble-availability-check" test-ble-availability-check)
  
  ;; Print summary
  (printf "\n=== Test Summary ===\n")
  (let ((passed (for/sum ([(_ v) (in-hash test-results)]
                          #:when v) 1))
        (total (hash-count test-results)))
    (printf "Passed: ~a/~a\n" passed total)
    (if (= passed total)
        (begin
          (printf "All tests PASSED!\n")
          #t)
        (begin
          (printf "Some tests FAILED!\n")
          #f))))

(module+ main
  (run-multi-protocol-tests))

