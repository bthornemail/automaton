#lang racket/base

;; Distributed E8 Worker
;; Meta-Log Substrate System - Racket Implementation
;;
;; Connects to coordinator, receives tasks, computes E8 orbits

(require racket/udp
         racket/tcp
         json
         racket/match
         racket/string
         "e8-weyl-orbit.rkt"
         "weyl-point-dht.rkt"
         "distributed-canonicalization-worker.rkt")

(provide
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

;; ============================================================================
;; Data Structures
;; ============================================================================

;; Worker configuration
(struct worker-config
  (node-id
   coordinator-addr
   coordinator-udp-port
   coordinator-tcp-port
   max-orbit-size
   checkpoint-interval)
  #:transparent)

;; ============================================================================
;; Worker Operations
;; ============================================================================

;; Start worker
(define (start-worker config)
  "Start worker that connects to coordinator and processes tasks.
CONFIG: worker-config struct"
  
  ;; UDP Discovery Client
  (thread
   (lambda ()
     (discovery-client-loop config)))
  
  ;; TCP Task Client
  (thread
   (lambda ()
     (task-client-loop config))))

;; Discovery client (announces worker to coordinator)
(define (discovery-client-loop config)
  (let ((socket (udp-open-socket))
        (coord-addr (worker-config-coordinator-addr config))
        (coord-port (worker-config-coordinator-udp-port config))
        (node-id (worker-config-node-id config)))
    
    ;; Send discovery response every 5 seconds
    (let loop ()
      (let ((message (hash 'type "DISCOVERY_RESPONSE"
                          'node_id node-id
                          'capabilities (hash 'e8_compute #t
                                            'max_orbit_size (worker-config-max-orbit-size config)
                                            'platform (detect-platform))
                          'address (format "~a:~a" (get-local-ip) (get-available-port))
                          'timestamp (current-seconds))))
        (udp-send-to socket coord-addr coord-port
                    (string->bytes/utf-8 (jsexpr->string message))))
      (sleep 5)
      (loop))))

;; Task client (receives and processes tasks)
(define (task-client-loop config)
  (let ((coord-addr (worker-config-coordinator-addr config))
        (coord-port (worker-config-coordinator-tcp-port config)))
    
    (let loop ()
      (with-handlers ([exn:fail? (lambda (e) (begin (sleep 5) (loop)))])
        (let-values ([(in out) (tcp-connect coord-addr coord-port)])
          ;; Request task
          (write-json (hash 'type "TASK_REQUEST") out)
          (flush-output out)
          
          ;; Receive task assignment
          (let ((task-msg (read-json in)))
            (match (hash-ref task-msg 'type #f)
              ["TASK_ASSIGN"
               ;; Process task
               (process-task config task-msg)
               ;; Submit result
               (submit-result config (hash-ref task-msg 'task_id) task-msg out)]
              ["NO_TASK"
               (void)]
              [_
               (void)]))
          
          (close-input-port in)
          (close-output-port out))
        (sleep 1)
        (loop)))))

;; Process E8 Weyl orbit computation task
(define (process-task config task-msg)
  "Compute E8 Weyl orbit or canonicalization for assigned task.
CONFIG: worker-config struct
TASK-MSG: Hash with task data
Returns: Hash with computed orbit or canonical rep"
  (let* ((task-id (hash-ref task-msg 'task_id))
         (task-type (hash-ref task-msg 'task_type "WEYL_ORBIT"))
         (params (hash-ref task-msg 'params (hash)))
         (start-point (hash-ref params 'start_point #f))
         (max-size (hash-ref params 'max_orbit_size (worker-config-max-orbit-size config)))
         (checkpoint-int (hash-ref params 'checkpoint_interval (worker-config-checkpoint-interval config)))
         (use-canonicalization (hash-ref params 'use_canonicalization #f)))
    
    (match task-type
      ["CANONICALIZATION"
       ;; Canonicalization task
       (let ((seed-range (hash-ref params 'seed_range #f)))
         (if seed-range
             ;; Process seed range
             (let* ((simple-roots (e8-get-simple-roots))
                    (result (process-seed-range seed-range simple-roots checkpoint-int)))
               (hash-set! result 'task_type "CANONICALIZATION"))
             ;; Single point canonicalization
             (if start-point
                 (let ((orbit-result (compute-weyl-orbit start-point max-size checkpoint-int #t)))
                   (hash-set! orbit-result 'task_type "CANONICALIZATION"))
                 (hash 'error "Missing start_point or seed_range"))))]
      ["WEYL_ORBIT"
       ;; Traditional BFS orbit computation
       (if start-point
           (let ((orbit-result (compute-weyl-orbit start-point max-size checkpoint-int use-canonicalization)))
             (hash-set! orbit-result 'task_type "WEYL_ORBIT"))
           (hash 'error "Missing start_point"))]
      [_
       ;; Default: try traditional orbit computation
       (if start-point
           (let ((orbit-result (compute-weyl-orbit start-point max-size checkpoint-int use-canonicalization)))
             orbit-result)
           (hash 'error "Missing start_point"))])))

;; Submit result to coordinator
(define (submit-result config task-id task-msg out-port)
  "Submit computed result to coordinator.
CONFIG: worker-config struct
TASK-ID: String task identifier
TASK-MSG: Hash with original task data
OUT-PORT: Output port to coordinator"
  (let* ((params (hash-ref task-msg 'params (hash)))
         (task-type (hash-ref task-msg 'task_type "WEYL_ORBIT"))
         (bip32-path (hash-ref params 'bip32_path #f))
         (start-point (hash-ref params 'start_point #f))
         (orbit-result (process-task config task-msg))
         (result-task-type (hash-ref orbit-result 'task_type task-type)))
    
    (match result-task-type
      ["CANONICALIZATION"
       ;; Submit canonicalization result
       (let ((canonical-reps (hash-ref orbit-result 'canonical-reps #f))
             (canonical-rep (hash-ref orbit-result 'canonical-representative #f))
             (canonical-key (hash-ref orbit-result 'canonical-key #f)))
         (let ((result-msg (hash 'type "TASK_RESULT"
                                'task_id task-id
                                'task_type "CANONICALIZATION"
                                'status "COMPLETE"
                                'canonical_reps (if canonical-reps 
                                                   (hash-map canonical-reps 
                                                             (lambda (key seeds)
                                                               (hash 'canonical-rep key
                                                                     'seeds seeds)))
                                                   '())
                                'canonical_representative canonical-rep
                                'canonical_key canonical-key
                                'seeds_processed (hash-ref orbit-result 'seeds-processed 0)
                                'unique_canonical_reps (hash-ref orbit-result 'unique-canonical-reps 
                                                                 (if canonical-key 1 0)))))
           (write-json result-msg out-port)
           (flush-output out-port)))]
      [_
       ;; Submit traditional orbit result
       (let ((orbit-points (hash-ref orbit-result 'orbit '())))
         (let ((result-msg (hash 'type "TASK_RESULT"
                                'task_id task-id
                                'task_type "WEYL_ORBIT"
                                'status "COMPLETE"
                                'bip32_path bip32-path
                                'e8_point start-point
                                'orbit_points orbit-points
                                'points_computed (hash-ref orbit-result 'size 0)
                                'use_canonicalization (hash-ref orbit-result 'use-canonicalization #f))))
           (write-json result-msg out-port)
           (flush-output out-port)))])))

;; Platform detection
(define (detect-platform)
  "Detect current platform.
Returns: String platform identifier"
  (cond
    [(file-exists? "/data/data/com.termux") "termux"]
    [(file-exists? "/usr/bin/apt") "linux"]
    [(file-exists? "/usr/bin/brew") "macos"]
    [else "unknown"]))

;; Get local IP address (simplified)
(define (get-local-ip)
  "Get local IP address.
Returns: String IP address"
  "127.0.0.1")  ; Simplified - would query network interfaces in production

;; Get available port (simplified)
(define (get-available-port)
  "Get available TCP port.
Returns: Integer port number"
  8800)  ; Simplified - would find available port in production

