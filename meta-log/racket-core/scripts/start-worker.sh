#!/bin/bash
# Start Meta-Log Distributed E8 Worker
# Usage: ./start-worker.sh [--background] [--config <file>] [--coordinator <addr>]

set -e

# Get script directory
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
RACKET_CORE_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
cd "$RACKET_CORE_DIR"

# Default values
BACKGROUND=false
CONFIG_FILE=""
COORDINATOR_ADDR=""
LOG_DIR="./logs"

# Parse arguments
while [[ $# -gt 0 ]]; do
    case $1 in
        --background)
            BACKGROUND=true
            shift
            ;;
        --config)
            CONFIG_FILE="$2"
            export META_LOG_CONFIG_FILE="$CONFIG_FILE"
            shift 2
            ;;
        --coordinator)
            COORDINATOR_ADDR="$2"
            export META_LOG_COORDINATOR_ADDR="$COORDINATOR_ADDR"
            shift 2
            ;;
        *)
            echo "Unknown option: $1"
            echo "Usage: $0 [--background] [--config <file>] [--coordinator <addr>]"
            exit 1
            ;;
    esac
done

# Create necessary directories
mkdir -p "$LOG_DIR"

# Check if Racket is available
if ! command -v racket &> /dev/null; then
    echo "Error: racket not found. Please install Racket."
    exit 1
fi

# Set default environment variables if not set
export META_LOG_COORDINATOR_ADDR=${META_LOG_COORDINATOR_ADDR:-""}
export META_LOG_COORDINATOR_UDP_PORT=${META_LOG_COORDINATOR_UDP_PORT:-9800}
export META_LOG_COORDINATOR_TCP_PORT=${META_LOG_COORDINATOR_TCP_PORT:-8800}
export META_LOG_NODE_ID=${META_LOG_NODE_ID:-""}
export META_LOG_MAX_ORBIT_SIZE=${META_LOG_MAX_ORBIT_SIZE:-1000000}
export META_LOG_CHECKPOINT_INTERVAL=${META_LOG_CHECKPOINT_INTERVAL:-100000}

# Generate node ID if not set
if [ -z "$META_LOG_NODE_ID" ]; then
    NODE_ID="worker-$(hostname)-$$"
    export META_LOG_NODE_ID="$NODE_ID"
fi

# Create Racket script to start worker
WORKER_SCRIPT=$(cat <<'EOF'
#lang racket/base

(require "src/config/config.rkt"
         "src/services/distributed-e8-worker.rkt"
         racket/file
         racket/string)

;; Load configuration
(let* ((config (load-config 'worker))
       (node-id (get-config-value config '(node_id) (format "worker-~a" (random 1000000))))
       (coord-addr (get-config-value config '(coordinator address) ""))
       (coord-udp-port (get-config-value config '(coordinator udp_port) 9800))
       (coord-tcp-port (get-config-value config '(coordinator tcp_port) 8800))
       (max-orbit-size (get-config-value config '(resources max_orbit_size) 1000000))
       (checkpoint-interval (get-config-value config '(resources checkpoint_interval) 100000)))
  
  ;; If coordinator address is empty, try to discover
  (let ((final-addr (if (or (string=? coord-addr "") (string=? coord-addr "0.0.0.0"))
                       (begin
                         (printf "Coordinator address not specified, attempting discovery...\n")
                         ;; For now, use localhost - in production would use discovery
                         "127.0.0.1")
                       coord-addr)))
    
    (printf "Starting Meta-Log Worker...\n")
    (printf "  Node ID: ~a\n" node-id)
    (printf "  Coordinator: ~a:~a (UDP), ~a (TCP)\n" final-addr coord-udp-port coord-tcp-port)
    (printf "  Max Orbit Size: ~a\n" max-orbit-size)
    (printf "  Checkpoint Interval: ~a\n" checkpoint-interval)
    (printf "\n")
    
    ;; Create worker config
    (let ((worker-cfg (worker-config node-id
                                     final-addr
                                     coord-udp-port
                                     coord-tcp-port
                                     max-orbit-size
                                     checkpoint-interval)))
      (start-worker worker-cfg)
      
      (printf "Worker started successfully!\n")
      (printf "Press Ctrl+C to stop.\n")
      (printf "\n")
      
      ;; Keep running
      (let loop ()
        (sleep 1)
        (loop)))))
EOF
)

# Write script to temporary file
TEMP_SCRIPT=$(mktemp)
echo "$WORKER_SCRIPT" > "$TEMP_SCRIPT"

# Start worker
if [ "$BACKGROUND" = true ]; then
    echo "Starting worker in background mode..."
    LOG_FILE="$LOG_DIR/worker-$META_LOG_NODE_ID.log"
    echo "Logs will be written to: $LOG_FILE"
    nohup racket "$TEMP_SCRIPT" > "$LOG_FILE" 2>&1 &
    WORKER_PID=$!
    echo $WORKER_PID > "$LOG_DIR/worker-$META_LOG_NODE_ID.pid"
    echo "Worker started with PID: $WORKER_PID"
    echo "To stop: kill $WORKER_PID"
else
    echo "Starting worker in foreground mode..."
    echo "Press Ctrl+C to stop."
    echo ""
    racket "$TEMP_SCRIPT"
fi

# Clean up temp script
rm -f "$TEMP_SCRIPT"

