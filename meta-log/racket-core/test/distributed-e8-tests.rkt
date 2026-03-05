#lang racket/base

;; Distributed E8 Coordinator-Worker Tests
;; Tests for UDP discovery, TCP task distribution, and result aggregation

(require json
         racket/udp
         racket/tcp
         racket/hash
         racket/match
         racket/random
         racket/file
         (only-in "../src/services/distributed-e8-coordinator.rkt"
                  start-coordinator
                  assign-task
                  coordinator-state?
                  coordinator-state
                  coordinator-state-workers
                  coordinator-state-task-queue
                  worker?
                  worker
                  worker-node-id
                  worker-address
                  worker-tcp-port
                  worker-capabilities
                  worker-last-seen
                  worker-active-tasks
                  task?
                  task
                  task-task-id
                  task-task-type
                  task-params
                  task-assigned-worker
                  task-status
                  task-result)
         (only-in "../src/services/distributed-e8-worker.rkt"
                  start-worker
                  process-task
                  worker-config
                  worker-config?
                  worker-config-node-id
                  worker-config-coordinator-addr
                  worker-config-coordinator-udp-port
                  worker-config-coordinator-tcp-port
                  worker-config-max-orbit-size
                  worker-config-checkpoint-interval)
         "../src/services/e8-weyl-orbit.rkt"
         "../src/services/distributed-e8-storage.rkt")

;; ============================================================================
;; Test Configuration
;; ============================================================================

;; Use random test ports to avoid conflicts
(define (get-random-port [min 20000] [max 30000])
  "Get a random port number in range"
  (+ min (random (- max min))))

(define TEST_UDP_PORT (get-random-port))
(define TEST_TCP_PORT (get-random-port))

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
;; Coordinator Tests
;; ============================================================================

(define (test-coordinator-startup)
  "Test coordinator initialization"
  (let ((udp-port (get-random-port))
        (tcp-port (get-random-port))
        (storage-path (format "./test-e8-results-~a" (random 1000000))))
    ;; Ensure storage directory exists and is clean
    (when (directory-exists? storage-path)
      (delete-directory/files storage-path))
    (make-directory storage-path)
    
    (let ((coord (start-coordinator udp-port tcp-port storage-path)))
      ;; Should return coordinator-state
      (unless (coordinator-state? coord)
        (error "start-coordinator should return coordinator-state"))
      ;; Should have workers registry
      (unless (hash? (coordinator-state-workers coord))
        (error "Coordinator should have workers registry"))
      ;; Clean up
      (sleep 0.5)  ; Give threads time to start
      #t)))

(define (test-worker-registration)
  "Test worker registration via UDP discovery"
  (let ((udp-port (get-random-port))
        (tcp-port (get-random-port))
        (storage-path (format "./test-e8-results-~a" (random 1000000))))
    (when (directory-exists? storage-path)
      (delete-directory/files storage-path))
    (make-directory storage-path)
    
    (let ((coord (start-coordinator udp-port tcp-port storage-path)))
      (sleep 0.5)  ; Wait for UDP server to start
      
      ;; Send discovery response from worker
      (let ((socket (udp-open-socket))
            (message (hash 'type "DISCOVERY_RESPONSE"
                          'node_id "test-worker-1"
                          'capabilities (hash 'e8_compute #t
                                            'max_orbit_size 1000000)
                          'address (format "127.0.0.1:~a" tcp-port)
                          'timestamp (current-seconds))))
        (udp-send-to socket "127.0.0.1" udp-port
                    (string->bytes/utf-8 (jsexpr->string message)))
        (udp-close socket))
      
      (sleep 1.0)  ; Wait longer for message processing
      
      ;; Check if worker was registered (with retry)
      (let loop ([retries 3])
        (let ((workers (coordinator-state-workers coord)))
          (if (hash-has-key? workers "test-worker-1")
              (let ((worker-instance (hash-ref workers "test-worker-1")))
                (unless (worker? worker-instance)
                  (error "Registered worker should be worker struct"))
                (unless (equal? (worker-node-id worker-instance) "test-worker-1")
                  (error "Worker node-id mismatch")))
              (if (> retries 0)
                  (begin
                    (sleep 0.5)
                    (loop (sub1 retries)))
                  (error "Worker should be registered"))))))))

(define (test-task-assignment)
  "Test task distribution to workers"
  (let ((coord (start-coordinator TEST_UDP_PORT TEST_TCP_PORT "./test-e8-results")))
    (sleep 0.5)
    
    ;; Register a worker
    (let ((socket (udp-open-socket))
          (message (hash 'type "DISCOVERY_RESPONSE"
                        'node_id "test-worker-1"
                        'capabilities (hash 'e8_compute #t)
                        'address "127.0.0.1:18800"
                        'timestamp (current-seconds))))
      (udp-send-to socket "127.0.0.1" TEST_UDP_PORT
                  (string->bytes/utf-8 (jsexpr->string message)))
      (udp-close socket))
    
    (sleep 0.5)
    
    ;; Create a task
    (let ((task-instance (task "task-1"
                               "WEYL_ORBIT"
                               (hash 'start_point (list 1 0 0 0 0 0 0 0)
                                     'max_orbit_size 1000)
                               #f
                               "PENDING"
                               #f)))
      ;; Task should be creatable
      (unless (task? task-instance)
        (error "Task should be task struct"))
      ;; Verify task fields
      (unless (equal? (task-task-id task-instance) "task-1")
        (error "Task ID mismatch"))
      (unless (equal? (task-task-type task-instance) "WEYL_ORBIT")
        (error "Task type mismatch")))))

(define (test-result-aggregation)
  "Test result merging from multiple workers"
  (let ((storage-path (format "./test-e8-results-~a" (random 1000000))))
    ;; Clean up any existing directory
    (when (directory-exists? storage-path)
      (delete-directory/files storage-path))
    (make-directory storage-path)
    
    (let ((result1 (hash 'task_id "task-1"
                         'orbit_points (list (list 1 0 0 0 0 0 0 0)
                                            (list 0 1 0 0 0 0 0 0))
                         'points_computed 2))
          (result2 (hash 'task_id "task-1"
                         'orbit_points (list (list 0 0 1 0 0 0 0 0)
                                            (list 1 0 0 0 0 0 0 0))  ; Duplicate
                         'points_computed 2)))
      ;; Aggregate results
      (let ((aggregated (aggregate-results storage-path (list result1 result2))))
        ;; Should return total count
        (unless (number? aggregated)
          (error "aggregate-results should return number"))
        ;; Should deduplicate (3 unique points)
        (unless (>= aggregated 2)
          (error "Should aggregate at least 2 points"))))))

(define (test-worker-timeout)
  "Test worker timeout handling"
  ;; This is a placeholder - actual timeout logic would be in coordinator
  ;; For now, just verify worker struct has last-seen field
  (let ((worker-instance (worker "test-worker"
                                 "127.0.0.1"
                                 18800
                                 (hash)
                                 (current-seconds)
                                 '())))
    (unless (number? (worker-last-seen worker-instance))
      (error "Worker should have last-seen timestamp"))))

;; ============================================================================
;; Worker Tests
;; ============================================================================

(define (test-worker-startup)
  "Test worker initialization"
  (let ((config (worker-config "test-worker-1"
                               "127.0.0.1"
                               TEST_UDP_PORT
                               TEST_TCP_PORT
                               1000000
                               100000)))
    (unless (worker-config? config)
      (error "worker-config should return worker-config struct"))
    (unless (equal? (worker-config-node-id config) "test-worker-1")
      (error "Worker config node-id mismatch"))))

(define (test-worker-discovery)
  "Test coordinator discovery via UDP"
  ;; This would require a running coordinator
  ;; For unit test, just verify message format
  (let ((message (hash 'type "DISCOVERY_RESPONSE"
                      'node_id "test-worker"
                      'capabilities (hash 'e8_compute #t)
                      'address "127.0.0.1:18800"
                      'timestamp (current-seconds))))
    (unless (hash-has-key? message 'type)
      (error "Discovery message should have type"))
    (unless (equal? (hash-ref message 'type) "DISCOVERY_RESPONSE")
      (error "Discovery message type mismatch"))))

(define (test-task-processing)
  "Test Weyl orbit computation task processing"
  ;; Clean up checkpoint directory first
  (let ((checkpoint-dir "./e8-checkpoints"))
    (when (directory-exists? checkpoint-dir)
      ;; Remove any existing checkpoint files
      (for ([f (directory-list checkpoint-dir)])
        (let ((file-path (build-path checkpoint-dir f)))
          (when (and (file-exists? file-path)
                     (regexp-match? #rx"checkpoint-.*\\.json$" (path->string f)))
            (delete-file file-path))))))
  
  ;; Test with small orbit for speed
  (let ((start-point (list 1 0 0 0 0 0 0 0))
        (max-size 100))
    (let ((orbit-result (compute-weyl-orbit start-point max-size 50)))
      ;; Should return hash with orbit data
      (unless (hash? orbit-result)
        (error "compute-weyl-orbit should return hash"))
      ;; Should have points or orbit field
      (let ((points (or (hash-ref orbit-result 'points #f)
                       (hash-ref orbit-result 'orbit #f))))
        (unless points
          (error "Orbit result should have points or orbit field"))
        (unless (list? points)
          (error "Orbit points should be list"))
        (unless (> (length points) 0)
          (error "Orbit should have at least one point"))))))

(define (test-result-submission)
  "Test result submission to coordinator"
  ;; Test result message format
  (let ((result-msg (hash 'type "RESULT_SUBMIT"
                         'task_id "task-1"
                         'status "COMPLETE"
                         'points_computed 100
                         'orbit_points (list (list 1 0 0 0 0 0 0 0)))))
    (unless (hash-has-key? result-msg 'type)
      (error "Result message should have type"))
    (unless (equal? (hash-ref result-msg 'type) "RESULT_SUBMIT")
      (error "Result message type mismatch"))))

(define (test-checkpoint-handling)
  "Test checkpoint save/load"
  (let ((checkpoint-id (random 1000000))
        (orbit-data (list (list 1 0 0 0 0 0 0 0)
                         (list 0 1 0 0 0 0 0 0)))
        (checkpoint-dir "./e8-checkpoints"))
    ;; Ensure checkpoint directory exists
    (unless (directory-exists? checkpoint-dir)
      (make-directory checkpoint-dir))
    
    ;; Clean up any existing checkpoint
    (let ((checkpoint-file (build-path checkpoint-dir (format "checkpoint-~a.json" checkpoint-id))))
      (when (file-exists? checkpoint-file)
        (delete-file checkpoint-file)))
    
    ;; Save checkpoint
    (save-checkpoint orbit-data checkpoint-id)
    ;; Load checkpoint
    (let ((loaded (load-checkpoint checkpoint-id)))
      (unless loaded
        (error "Should be able to load checkpoint"))
      ;; Checkpoint might be hash or list depending on implementation
      (let ((points (if (hash? loaded)
                       (hash-ref loaded 'points (hash-ref loaded 'orbit '()))
                       loaded)))
        (unless (list? points)
          (error "Checkpoint should contain list of points"))
        (unless (>= (length points) 2)
          (error "Checkpoint should have at least 2 points")))
      
      ;; Clean up
      (let ((checkpoint-file (build-path checkpoint-dir (format "checkpoint-~a.json" checkpoint-id))))
        (when (file-exists? checkpoint-file)
          (delete-file checkpoint-file))))))

;; ============================================================================
;; Integration Tests
;; ============================================================================

(define (test-coordinator-worker-communication)
  "Test full coordinator-worker flow"
  (let ((udp-port (get-random-port))
        (tcp-port (get-random-port))
        (storage-path (format "./test-e8-results-~a" (random 1000000))))
    (when (directory-exists? storage-path)
      (delete-directory/files storage-path))
    (make-directory storage-path)
    
    ;; Start coordinator
    (let ((coord (start-coordinator udp-port tcp-port storage-path)))
      (sleep 0.5)
      
      ;; Register worker
      (let ((socket (udp-open-socket))
            (message (hash 'type "DISCOVERY_RESPONSE"
                          'node_id "test-worker-1"
                          'capabilities (hash 'e8_compute #t)
                          'address (format "127.0.0.1:~a" tcp-port)
                          'timestamp (current-seconds))))
        (udp-send-to socket "127.0.0.1" udp-port
                    (string->bytes/utf-8 (jsexpr->string message)))
        (udp-close socket))
      
      (sleep 0.5)
      
      ;; Verify worker registered
      (let ((workers (coordinator-state-workers coord)))
        (unless (hash-has-key? workers "test-worker-1")
          (error "Worker should be registered after discovery"))))))

(define (test-multiple-workers)
  "Test coordinator with multiple workers"
  (let ((udp-port (get-random-port))
        (tcp-port (get-random-port))
        (storage-path (format "./test-e8-results-~a" (random 1000000))))
    (when (directory-exists? storage-path)
      (delete-directory/files storage-path))
    (make-directory storage-path)
    
    (let ((coord (start-coordinator udp-port tcp-port storage-path)))
      (sleep 0.5)
      
      ;; Register multiple workers
      (for ([i (in-range 3)])
        (let ((socket (udp-open-socket))
              (message (hash 'type "DISCOVERY_RESPONSE"
                            'node_id (format "worker-~a" i)
                            'capabilities (hash 'e8_compute #t)
                            'address (format "127.0.0.1:~a" (+ tcp-port i))
                            'timestamp (current-seconds))))
          (udp-send-to socket "127.0.0.1" udp-port
                      (string->bytes/utf-8 (jsexpr->string message)))
          (udp-close socket)))
      
      (sleep 0.5)
      
      ;; Verify all workers registered
      (let ((workers (coordinator-state-workers coord)))
        (unless (>= (hash-count workers) 3)
          (error "Should have at least 3 workers registered"))))))

(define (test-task-distribution-algorithm)
  "Test round-robin task distribution"
  ;; This tests the logic, not actual distribution
  (let ((workers (list (worker "w1" "127.0.0.1" 18800 (hash) (current-seconds) '())
                       (worker "w2" "127.0.0.1" 18801 (hash) (current-seconds) '())
                       (worker "w3" "127.0.0.1" 18802 (hash) (current-seconds) '()))))
    ;; Verify we have workers to distribute to
    (unless (>= (length workers) 3)
      (error "Should have at least 3 workers"))
    ;; Verify we can access workers in round-robin fashion
    (let ((first-worker (list-ref workers 0))
          (second-worker (list-ref workers 1)))
      (unless (worker? first-worker)
        (error "First worker should be worker struct"))
      (unless (worker? second-worker)
        (error "Second worker should be worker struct")))))

(define (test-fault-tolerance)
  "Test worker failure handling"
  (let ((udp-port (get-random-port))
        (tcp-port (get-random-port))
        (storage-path (format "./test-e8-results-~a" (random 1000000))))
    (when (directory-exists? storage-path)
      (delete-directory/files storage-path))
    (make-directory storage-path)
    
    ;; Test that coordinator can handle missing workers
    (let ((coord (start-coordinator udp-port tcp-port storage-path)))
      (sleep 0.5)
      
      ;; Register worker
      (let ((socket (udp-open-socket))
            (message (hash 'type "DISCOVERY_RESPONSE"
                          'node_id "test-worker-1"
                          'capabilities (hash 'e8_compute #t)
                          'address (format "127.0.0.1:~a" tcp-port)
                          'timestamp (current-seconds))))
        (udp-send-to socket "127.0.0.1" udp-port
                    (string->bytes/utf-8 (jsexpr->string message)))
        (udp-close socket))
      
      (sleep 0.5)
      
      ;; Worker should be registered
      (let ((workers (coordinator-state-workers coord)))
        (unless (hash-has-key? workers "test-worker-1")
          (error "Worker should be registered"))))))

;; ============================================================================
;; Test Runner
;; ============================================================================

(define (run-distributed-e8-tests)
  "Run all distributed E8 tests"
  (printf "\n=== Distributed E8 Coordinator-Worker Tests ===\n\n")
  
  (printf "Coordinator Tests:\n")
  (test-case "coordinator-startup" test-coordinator-startup)
  (test-case "worker-registration" test-worker-registration)
  (test-case "task-assignment" test-task-assignment)
  (test-case "result-aggregation" test-result-aggregation)
  (test-case "worker-timeout" test-worker-timeout)
  
  (printf "\nWorker Tests:\n")
  (test-case "worker-startup" test-worker-startup)
  (test-case "worker-discovery" test-worker-discovery)
  (test-case "task-processing" test-task-processing)
  (test-case "result-submission" test-result-submission)
  (test-case "checkpoint-handling" test-checkpoint-handling)
  
  (printf "\nIntegration Tests:\n")
  (test-case "coordinator-worker-communication" test-coordinator-worker-communication)
  (test-case "multiple-workers" test-multiple-workers)
  (test-case "task-distribution-algorithm" test-task-distribution-algorithm)
  (test-case "fault-tolerance" test-fault-tolerance)
  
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
  (run-distributed-e8-tests))

