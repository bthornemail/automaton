#lang racket/base

;; Distributed E8 Coordinator
;; Meta-Log Substrate System - Racket Implementation
;;
;; Manages worker discovery, task distribution, and result aggregation
;; Uses UDP for discovery (port 9800) and TCP for tasks (port 8800)

(require racket/udp
         racket/tcp
         json
         racket/hash
         racket/match
         racket/string
         "e8-weyl-orbit.rkt"
         "weyl-point-dht.rkt"
         "weyl-blackboard.rkt"
         "distributed-canonicalization-worker.rkt")

;; Import weyl-mapping struct
(require (only-in "weyl-blackboard.rkt" weyl-mapping))

(provide
 start-coordinator
 assign-task
 aggregate-results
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

;; ============================================================================
;; Data Structures
;; ============================================================================

;; Worker structure
(struct worker
  (node-id
   address
   tcp-port
   capabilities
   last-seen
   active-tasks)
  #:transparent)

;; Task structure
(struct task
  (task-id
   task-type
   params
   assigned-worker
   status
   result)
  #:transparent)

;; Coordinator state
(struct coordinator-state
  (workers
   task-queue
   completed-tasks
   storage-path
   dht
   blackboard)
  #:transparent)

;; ============================================================================
;; Coordinator Operations
;; ============================================================================

;; Start coordinator
(define (start-coordinator [udp-port 9800] [tcp-port 8800] [storage-path "./e8-results"])
  "Start coordinator server.
UDP-PORT: Discovery port (default 9800)
TCP-PORT: Task server port (default 8800)
STORAGE-PATH: Where to store aggregated results"
  
  ;; Initialize DHT and blackboard
  (let* ((dht-instance (make-weyl-dht))
         (blackboard-instance (blackboard-init dht-instance))
         (workers-registry (make-hash))
         (task-queue '())
         (completed-tasks (make-hash)))
    
    ;; Ensure storage directory exists
    (unless (directory-exists? storage-path)
      (make-directory storage-path))
    
    ;; UDP Discovery Server
    (thread
     (lambda ()
       (let ((udp-socket (udp-open-socket)))
         (udp-bind! udp-socket #f udp-port)
         (discovery-loop udp-socket workers-registry))))
    
    ;; TCP Task Server
    (thread
     (lambda ()
       (let ((listener (tcp-listen tcp-port 10 #t)))
         (task-server-loop listener workers-registry task-queue completed-tasks dht-instance blackboard-instance))))
    
    (coordinator-state workers-registry task-queue completed-tasks storage-path dht-instance blackboard-instance)))

;; Discovery loop (UDP)
(define (discovery-loop socket workers-registry)
  (let loop ()
    (let-values ([(data addr port) (udp-receive! socket)])
      (let ((message (string->jsexpr (bytes->string/utf-8 data))))
        (handle-discovery-message socket message addr port workers-registry))
      (loop))))

;; Handle discovery messages
(define (handle-discovery-message socket message addr port workers-registry)
  (match (hash-ref message 'type #f)
    ["DISCOVERY_REQUEST"
     ;; Worker requesting coordinator info
     (send-discovery-response socket addr port)]
    ["DISCOVERY_RESPONSE"
     ;; Worker announcing itself
     (register-worker-from-discovery message addr port workers-registry)]
    [_
     (void)]))

;; Send discovery response
(define (send-discovery-response socket addr port)
  (let ((response (hash 'type "DISCOVERY_RESPONSE"
                        'coordinator_id "coord-1"
                        'tcp_port 8800
                        'udp_port 9800
                        'timestamp (current-seconds))))
    (udp-send-to socket addr port
                (string->bytes/utf-8 (jsexpr->string response)))))

;; Register worker from discovery message
(define (register-worker-from-discovery message addr port workers-registry)
  (let* ((node-id (hash-ref message 'node_id #f))
         (capabilities (hash-ref message 'capabilities (hash)))
         (tcp-port (hash-ref message 'address #f)))
    (when node-id
      (let ((worker-instance (worker node-id
                                     (format "~a" addr)
                                     (if (string? tcp-port)
                                         (let ((parts (string-split tcp-port ":")))
                                           (if (> (length parts) 1)
                                               (string->number (list-ref parts 1))
                                               8800))
                                         8800)
                                     capabilities
                                     (current-seconds)
                                     '())))
        (hash-set! workers-registry node-id worker-instance)))))

;; Task server loop (TCP)
(define (task-server-loop listener workers-registry task-queue completed-tasks dht blackboard)
  (let loop ()
    (let-values ([(in out) (tcp-accept listener)])
      (thread
       (lambda ()
         (handle-task-connection in out workers-registry task-queue completed-tasks dht blackboard)))
      (loop))))

;; Handle task connection
(define (handle-task-connection in out workers-registry task-queue completed-tasks dht blackboard)
  (let ((message (read-json in)))
    (match (hash-ref message 'type #f)
      ["TASK_RESULT"
       ;; Worker submitting result
       (let ((task-id (hash-ref message 'task_id #f))
             (result-data (hash-ref message 'result #f)))
         (when (and task-id result-data)
           (hash-set! completed-tasks task-id result-data)
           (aggregate-results dht blackboard task-id result-data)))
       (write-json (hash 'status "received") out)
       (flush-output out)]
      ["TASK_REQUEST"
       ;; Worker requesting task
       (let ((task (if (null? task-queue)
                      #f
                      (car task-queue))))
         (if task
             (begin
               (write-json (hash 'type "TASK_ASSIGN"
                                'task_id (task-task-id task)
                                'task_type (task-task-type task)
                                'params (task-params task)) out)
               (flush-output out))
             (begin
               (write-json (hash 'type "NO_TASK") out)
               (flush-output out))))]
      [_
       (write-json (hash 'error "Unknown message type") out)
       (flush-output out)]))
  (close-input-port in)
  (close-output-port out))

;; Assign task to worker
(define (assign-task coordinator task-id task-type params)
  "Create and queue a task.
COORDINATOR: coordinator-state instance
TASK-ID: String task identifier
TASK-TYPE: String task type (e.g., 'WEYL_ORBIT')
PARAMS: Hash with task parameters
Returns: task struct"
  (let ((new-task (task task-id task-type params #f "pending" #f)))
    ;; Add to queue (in real implementation, would update coordinator-state)
    new-task))

;; Aggregate results
(define (aggregate-results dht blackboard task-id result-data)
  "Aggregate results from workers.
DHT: weyl-dht-node instance
BLACKBOARD: blackboard-state instance
TASK-ID: String task identifier
RESULT-DATA: Hash with result data"
  (let ((task-type (hash-ref result-data 'task_type #f)))
    (match task-type
      ["CANONICALIZATION"
       ;; Handle canonicalization results
       (let ((canonical-reps (hash-ref result-data 'canonical_reps #f))
             (seeds-processed (hash-ref result-data 'seeds_processed 0))
             (unique-count (hash-ref result-data 'unique_canonical_reps 0)))
         ;; Store canonical representatives (could store in DHT or separate storage)
         (when canonical-reps
           ;; In production, would store canonical reps for deduplication
           (void)))]
      ["WEYL_ORBIT"
       ;; Handle traditional BFS orbit results
       (let ((orbit-points (hash-ref result-data 'orbit_points '()))
             (bip32-path (hash-ref result-data 'bip32_path #f))
             (e8-point (hash-ref result-data 'e8_point #f)))
         (when (and bip32-path e8-point)
           ;; Store in DHT
           (dht-store dht bip32-path e8-point orbit-points)
           ;; Publish to blackboard
           (let ((mapping (weyl-mapping bip32-path
                                       e8-point
                                       orbit-points
                                       '()
                                       (current-seconds)
                                       '())))
             (blackboard-publish blackboard mapping))))]
      [_
       ;; Default: try to handle as orbit result for backward compatibility
       (let ((orbit-points (hash-ref result-data 'orbit_points '()))
             (bip32-path (hash-ref result-data 'bip32_path #f))
             (e8-point (hash-ref result-data 'e8_point #f)))
         (when (and bip32-path e8-point)
           (dht-store dht bip32-path e8-point orbit-points)))))))

