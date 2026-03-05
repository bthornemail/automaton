#lang racket/base

;; Configuration Management System
;; Meta-Log Substrate System - Racket Implementation
;;
;; Handles JSON configuration files, environment variable overrides, and defaults

(require json
         racket/file
         racket/path
         racket/hash
         racket/match)

(provide
 load-config
 get-config-value
 config?
 coordinator-config?
 worker-config?
 default-coordinator-config
 default-worker-config
 find-config-file)

;; ============================================================================
;; Configuration Data Structures
;; ============================================================================

;; Configuration is a hash table
(define (config? x) (hash? x))

;; Coordinator configuration structure
(define (coordinator-config? x)
  (and (config? x)
       (hash-has-key? x 'ports)
       (hash-has-key? x 'storage)))

;; Worker configuration structure
(define (worker-config? x)
  (and (config? x)
       (hash-has-key? x 'coordinator)))

;; ============================================================================
;; Default Configurations
;; ============================================================================

(define (default-coordinator-config)
  "Default coordinator configuration"
  (hash 'ports (hash 'udp 9800
                    'tcp 8800
                    'websocket 3800)
        'storage (hash 'path "./e8-results")
        'protocols (hash 'ble #t
                       'ipv6 #t
                       'websocket #t
                       'wifi_mesh #t)
        'logging (hash 'level "info"
                      'file "./logs/coordinator.log")
        'canonicalization (hash 'seed_range_size 1000
                               'total_seeds 1000000
                               'checkpoint_interval 100000)))

(define (default-worker-config)
  "Default worker configuration"
  (hash 'node_id (format "worker-~a" (random 1000000))
        'coordinator (hash 'address ""
                          'udp_port 9800
                          'tcp_port 8800)
        'resources (hash 'max_orbit_size 1000000
                       'checkpoint_interval 100000)
        'canonicalization (hash 'enabled #t
                               'seed_range_size 1000
                               'checkpoint_interval 50000)
        'discovery (hash 'use_udp #t
                        'use_ipv6 #t
                        'use_ble #f
                        'use_websocket #f)))

;; ============================================================================
;; Environment Variable Reading
;; ============================================================================

(define (get-env-var name [default #f])
  "Get environment variable value or default"
  (let ((value (getenv name)))
    (if value value default)))

(define (get-env-var-int name [default 0])
  "Get environment variable as integer"
  (let ((value (getenv name)))
    (if value
        (let ((int-val (string->number value)))
          (if int-val int-val default))
        default)))

(define (get-env-var-bool name [default #f])
  "Get environment variable as boolean"
  (let ((value (getenv name)))
    (if value
        (let ((lower (string-downcase value)))
          (or (equal? lower "true")
              (equal? lower "1")
              (equal? lower "yes")))
        default)))

;; ============================================================================
;; Config File Location Detection
;; ============================================================================

(define (find-config-file config-name)
  "Find config file in search path.
CONFIG-NAME: Name of config file (e.g., 'coordinator-config.json')
Returns: Path to config file or #f if not found"
  (let ((search-paths (list
                       (build-path (current-directory) "config" config-name)
                       (build-path (current-directory) config-name)
                       (build-path (find-system-path 'home-dir) ".meta-log" config-name)
                       (build-path "/etc/meta-log" config-name))))
    (let loop ([paths search-paths])
      (if (null? paths)
          #f
          (let ((path (car paths)))
            (if (file-exists? path)
                path
                (loop (cdr paths))))))))

;; ============================================================================
;; Configuration Loading
;; ============================================================================

(define (load-config config-type)
  "Load configuration from file and environment variables.
CONFIG-TYPE: 'coordinator or 'worker
Returns: Configuration hash"
  (let* ((config-name (case config-type
                       [(coordinator) "coordinator-config.json"]
                       [(worker) "worker-config.json"]
                       [else (error "Unknown config type" config-type)]))
         (default-config (case config-type
                          [(coordinator) (default-coordinator-config)]
                          [(worker) (default-worker-config)]
                          [else (error "Unknown config type" config-type)]))
         (config-file (or (get-env-var "META_LOG_CONFIG_FILE")
                         (find-config-file config-name)))
         (file-config (if (and config-file (file-exists? config-file))
                         (with-input-from-file config-file
                           (lambda () (read-json)))
                         (hash))))
    
    ;; Merge: default -> file -> environment
    (let ((merged (merge-config default-config file-config config-type)))
      (apply-env-overrides merged config-type))))

(define (merge-config default file config-type)
  "Merge default and file configurations"
  (let ((merged (hash-copy default)))
    (for ([key (hash-keys file)])
      (let ((default-val (hash-ref default key #f))
            (file-val (hash-ref file key)))
        (if (hash? default-val)
            ;; Nested hash - merge recursively
            (hash-set! merged key (merge-config default-val file-val config-type))
            ;; Simple value - replace
            (hash-set! merged key file-val))))
    merged))

(define (apply-env-overrides config config-type)
  "Apply environment variable overrides to configuration"
  (let ((result (hash-copy config)))
    (case config-type
      [(coordinator)
       ;; Port overrides
       (let ((udp-port (get-env-var-int "META_LOG_UDP_PORT")))
         (when (> udp-port 0)
           (hash-set! result 'ports (hash-set (hash-ref result 'ports) 'udp udp-port))))
       (let ((tcp-port (get-env-var-int "META_LOG_TCP_PORT")))
         (when (> tcp-port 0)
           (hash-set! result 'ports (hash-set (hash-ref result 'ports) 'tcp tcp-port))))
       (let ((ws-port (get-env-var-int "META_LOG_WS_PORT")))
         (when (> ws-port 0)
           (hash-set! result 'ports (hash-set (hash-ref result 'ports) 'websocket ws-port))))
       
       ;; Storage override
       (let ((storage-path (get-env-var "META_LOG_STORAGE_PATH")))
         (when storage-path
           (hash-set! result 'storage (hash-set (hash-ref result 'storage) 'path storage-path))))
       
       ;; Protocol overrides
       (let ((enable-ble (get-env-var-bool "META_LOG_ENABLE_BLE")))
         (when (not (eq? enable-ble #f))
           (hash-set! result 'protocols (hash-set (hash-ref result 'protocols) 'ble enable-ble))))
       (let ((enable-ipv6 (get-env-var-bool "META_LOG_ENABLE_IPV6")))
         (when (not (eq? enable-ipv6 #f))
           (hash-set! result 'protocols (hash-set (hash-ref result 'protocols) 'ipv6 enable-ipv6))))
       (let ((enable-ws (get-env-var-bool "META_LOG_ENABLE_WEBSOCKET")))
         (when (not (eq? enable-ws #f))
           (hash-set! result 'protocols (hash-set (hash-ref result 'protocols) 'websocket enable-ws))))
       (let ((enable-wifi (get-env-var-bool "META_LOG_ENABLE_WIFI_MESH")))
         (when (not (eq? enable-wifi #f))
           (hash-set! result 'protocols (hash-set (hash-ref result 'protocols) 'wifi_mesh enable-wifi))))]
      
      [(worker)
       ;; Node ID override
       (let ((node-id (get-env-var "META_LOG_NODE_ID")))
         (when node-id
           (hash-set! result 'node_id node-id)))
       
       ;; Coordinator overrides
       (let ((coord-addr (get-env-var "META_LOG_COORDINATOR_ADDR")))
         (when coord-addr
           (hash-set! result 'coordinator 
                      (hash-set (hash-ref result 'coordinator) 'address coord-addr))))
       (let ((coord-udp-port (get-env-var-int "META_LOG_COORDINATOR_UDP_PORT")))
         (when (> coord-udp-port 0)
           (hash-set! result 'coordinator 
                      (hash-set (hash-ref result 'coordinator) 'udp_port coord-udp-port))))
       (let ((coord-tcp-port (get-env-var-int "META_LOG_COORDINATOR_TCP_PORT")))
         (when (> coord-tcp-port 0)
           (hash-set! result 'coordinator 
                      (hash-set (hash-ref result 'coordinator) 'tcp_port coord-tcp-port))))
       
       ;; Resource overrides
       (let ((max-orbit (get-env-var-int "META_LOG_MAX_ORBIT_SIZE")))
         (when (> max-orbit 0)
           (hash-set! result 'resources 
                      (hash-set (hash-ref result 'resources) 'max_orbit_size max-orbit))))
       (let ((checkpoint-int (get-env-var-int "META_LOG_CHECKPOINT_INTERVAL")))
         (when (> checkpoint-int 0)
           (hash-set! result 'resources 
                      (hash-set (hash-ref result 'resources) 'checkpoint_interval checkpoint-int))))])
    
    result))

;; ============================================================================
;; Configuration Value Access
;; ============================================================================

(define (get-config-value config path [default #f])
  "Get configuration value by path.
CONFIG: Configuration hash
PATH: List of keys (e.g., '(ports udp) for config['ports']['udp'])
DEFAULT: Default value if not found
Returns: Configuration value or default"
  (let loop ([config config] [keys path])
    (if (null? keys)
        config
        (let ((key (car keys)))
          (if (hash? config)
              (let ((value (hash-ref config key #f)))
                (if value
                    (loop value (cdr keys))
                    default))
              default)))))

;; ============================================================================
;; Configuration Validation
;; ============================================================================

(define (validate-config config config-type)
  "Validate configuration structure.
CONFIG: Configuration hash
CONFIG-TYPE: 'coordinator or 'worker
Returns: #t if valid, raises error if invalid"
  (case config-type
    [(coordinator)
     (unless (coordinator-config? config)
       (error "Invalid coordinator configuration"))
     ;; Validate ports are positive integers
     (let ((udp-port (get-config-value config '(ports udp)))
           (tcp-port (get-config-value config '(ports tcp)))
           (ws-port (get-config-value config '(ports websocket))))
       (unless (and (integer? udp-port) (> udp-port 0))
         (error "Invalid UDP port" udp-port))
       (unless (and (integer? tcp-port) (> tcp-port 0))
         (error "Invalid TCP port" tcp-port))
       (unless (and (integer? ws-port) (> ws-port 0))
         (error "Invalid WebSocket port" ws-port)))]
    
    [(worker)
     (unless (worker-config? config)
       (error "Invalid worker configuration"))
     ;; Validate resources are positive integers
     (let ((max-orbit (get-config-value config '(resources max_orbit_size)))
           (checkpoint-int (get-config-value config '(resources checkpoint_interval))))
       (unless (and (integer? max-orbit) (> max-orbit 0))
         (error "Invalid max_orbit_size" max-orbit))
       (unless (and (integer? checkpoint-int) (> checkpoint-int 0))
         (error "Invalid checkpoint_interval" checkpoint-int)))])
  
  #t)

