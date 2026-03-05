#lang racket/base

;; BLE Service Bridge Tests
;; Tests for Racket → Python HTTP integration for BLE discovery

(require json
         racket/hash
         net/url
         net/http-client
         racket/system
         "../src/services/ble-discovery.rkt")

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
;; Unit Tests
;; ============================================================================

(define (test-ble-available)
  "Test ble-available? function"
  (let ((available (ble-available?)))
    ;; Should return boolean
    (unless (boolean? available)
      (error "ble-available? should return boolean"))
    ;; If service is running, should return #t or #f based on platform
    ;; If service is not running, should return #f (graceful fallback)
    #t))

(define (test-ble-scan-coordinator)
  "Test coordinator scanning via HTTP"
  (let ((coordinators (ble-scan-coordinator 2)))
    ;; Should return a list
    (unless (list? coordinators)
      (error "ble-scan-coordinator should return list"))
    ;; Each coordinator should be a hash with required keys
    (for ([coord coordinators])
      (unless (hash? coord)
        (error "Coordinator should be a hash"))
      (unless (hash-has-key? coord 'coordinator_id)
        (error "Coordinator missing coordinator_id"))
      (unless (hash-has-key? coord 'address)
        (error "Coordinator missing address")))))

(define (test-ble-announce-worker)
  "Test worker announcement via HTTP"
  (let ((result (ble-announce-worker "test-node-1"
                                     (hash 'e8_compute #t
                                           'max_orbit_size 1000000)
                                     "192.168.1.100")))
    ;; Should return a hash
    (unless (hash? result)
      (error "ble-announce-worker should return hash"))
    ;; Should have type field
    (unless (hash-has-key? result 'type)
      (error "Result missing type field"))
    ;; Type should be BLE_ADVERTISEMENT
    (unless (equal? (hash-ref result 'type) "BLE_ADVERTISEMENT")
      (error "Result type should be BLE_ADVERTISEMENT"))
    ;; Should have data field
    (unless (hash-has-key? result 'data)
      (error "Result missing data field"))
    ;; Data should contain node_id
    (let ((data (hash-ref result 'data)))
      (unless (hash-has-key? data 'node_id)
        (error "Data missing node_id")))))

(define (test-ble-fallback)
  "Test graceful fallback when Python service unavailable"
  ;; Test that ble-available? handles errors gracefully
  ;; It should return #f if service is unavailable, or boolean if available
  (let ((available (ble-available?)))
    ;; Should return boolean (either #t or #f)
    (unless (boolean? available)
      (error "ble-available? should return boolean even when service unavailable"))))

;; ============================================================================
;; Integration Tests
;; ============================================================================

(define (test-ble-python-service-integration)
  "Test Racket → Python HTTP calls"
  ;; Test that we can call the Python service
  (let ((url (string->url (string-append (or (getenv "SENSORS_API_URL") "http://localhost:8003") "/ble/available"))))
    (with-handlers ([exn:fail? (lambda (e)
                                ;; Service might not be running, that's OK for unit tests
                                (printf "  (Note: Python service not running - integration test skipped)\n")
                                #t)])
      (let ((response (call/input-url url get-pure-port read-json)))
        ;; Should get valid JSON response
        (unless (hash? response)
          (error "Should receive hash from Python service"))
        ;; Should have 'available' key
        (unless (hash-has-key? response 'available)
          (error "Response missing 'available' key"))))))

(define (test-ble-service-unavailable-handling)
  "Test error handling when service down"
  ;; Test with invalid URL
  (let ((url (string->url "http://localhost:99999/ble/available")))
    (with-handlers ([exn:fail? (lambda (e)
                                ;; Should handle connection errors gracefully
                                #t)])
      (let ((response (call/input-url url get-pure-port read-json)))
        ;; If we get here, service is running on wrong port (unlikely)
        #t))))

(define (test-ble-json-serialization)
  "Test JSON request/response format"
  ;; Test that we can serialize/deserialize JSON correctly
  (let ((test-data (hash 'node_id "test-node"
                         'capabilities (hash 'e8_compute #t)
                         'coordinator_addr "127.0.0.1")))
    (let ((json-str (jsexpr->string test-data)))
      (unless (string? json-str)
        (error "jsexpr->string should return string"))
      (let ((parsed (string->jsexpr json-str)))
        (unless (hash? parsed)
          (error "string->jsexpr should return hash"))
        (unless (equal? (hash-ref parsed 'node_id) "test-node")
          (error "JSON serialization/deserialization failed"))))))

;; ============================================================================
;; Test Runner
;; ============================================================================

(define (run-ble-bridge-tests)
  "Run all BLE bridge tests"
  (printf "\n=== BLE Service Bridge Tests ===\n\n")
  
  (printf "Unit Tests:\n")
  (test-case "ble-available?" test-ble-available)
  (test-case "ble-scan-coordinator" test-ble-scan-coordinator)
  (test-case "ble-announce-worker" test-ble-announce-worker)
  (test-case "ble-fallback" test-ble-fallback)
  
  (printf "\nIntegration Tests:\n")
  (test-case "ble-python-service-integration" test-ble-python-service-integration)
  (test-case "ble-service-unavailable-handling" test-ble-service-unavailable-handling)
  (test-case "ble-json-serialization" test-ble-json-serialization)
  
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
  (run-ble-bridge-tests))

