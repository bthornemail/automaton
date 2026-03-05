#!/bin/bash
# Start Meta-Log Distributed E8 Coordinator
# Usage: ./start-coordinator.sh [--background] [--config <file>]

set -e

# Get script directory
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
RACKET_CORE_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
cd "$RACKET_CORE_DIR"

# Default values
BACKGROUND=false
CONFIG_FILE=""
LOG_DIR="./logs"
STORAGE_DIR="./e8-results"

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
        *)
            echo "Unknown option: $1"
            echo "Usage: $0 [--background] [--config <file>]"
            exit 1
            ;;
    esac
done

# Create necessary directories
mkdir -p "$LOG_DIR"
mkdir -p "$STORAGE_DIR"

# Check if Racket is available
if ! command -v racket &> /dev/null; then
    echo "Error: racket not found. Please install Racket."
    exit 1
fi

# Check if ports are available
UDP_PORT=${META_LOG_UDP_PORT:-9800}
TCP_PORT=${META_LOG_TCP_PORT:-8800}
WS_PORT=${META_LOG_WS_PORT:-3800}

check_port() {
    local port=$1
    local protocol=$2
    if lsof -Pi :$port -sTCP:LISTEN -t >/dev/null 2>&1; then
        echo "Warning: Port $port ($protocol) is already in use"
        return 1
    fi
    return 0
}

check_port $UDP_PORT "UDP" || exit 1
check_port $TCP_PORT "TCP" || exit 1
check_port $WS_PORT "WebSocket" || exit 1

# Set default environment variables if not set
export META_LOG_UDP_PORT=${META_LOG_UDP_PORT:-9800}
export META_LOG_TCP_PORT=${META_LOG_TCP_PORT:-8800}
export META_LOG_WS_PORT=${META_LOG_WS_PORT:-3800}
export META_LOG_STORAGE_PATH=${META_LOG_STORAGE_PATH:-$STORAGE_DIR}
export META_LOG_ENABLE_BLE=${META_LOG_ENABLE_BLE:-true}
export META_LOG_ENABLE_IPV6=${META_LOG_ENABLE_IPV6:-true}
export META_LOG_ENABLE_WEBSOCKET=${META_LOG_ENABLE_WEBSOCKET:-true}
export META_LOG_ENABLE_WIFI_MESH=${META_LOG_ENABLE_WIFI_MESH:-true}

# Create Racket script to start coordinator
COORDINATOR_SCRIPT=$(cat <<'EOF'
#lang racket/base

(require "src/config/config.rkt"
         "src/services/multi-protocol-coordinator.rkt"
         racket/file)

;; Load configuration
(let* ((config (load-config 'coordinator))
       (udp-port (get-config-value config '(ports udp) 9800))
       (tcp-port (get-config-value config '(ports tcp) 8800))
       (ws-port (get-config-value config '(ports websocket) 3800))
       (storage-path (get-config-value config '(storage path) "./e8-results"))
       (enable-ble (get-config-value config '(protocols ble) #t))
       (enable-ipv6 (get-config-value config '(protocols ipv6) #t))
       (enable-websocket (get-config-value config '(protocols websocket) #t))
       (enable-wifi-mesh (get-config-value config '(protocols wifi_mesh) #t)))
  
  ;; Ensure storage directory exists
  (unless (directory-exists? storage-path)
    (make-directory* storage-path))
  
  ;; Start coordinator
  (printf "Starting Meta-Log Coordinator...\n")
  (printf "  UDP Port: ~a\n" udp-port)
  (printf "  TCP Port: ~a\n" tcp-port)
  (printf "  WebSocket Port: ~a\n" ws-port)
  (printf "  Storage Path: ~a\n" storage-path)
  (printf "  BLE: ~a\n" enable-ble)
  (printf "  IPv6: ~a\n" enable-ipv6)
  (printf "  WebSocket: ~a\n" enable-websocket)
  (printf "  WiFi Mesh: ~a\n" enable-wifi-mesh)
  (printf "\n")
  
  (let ((coordinator (start-multi-protocol-coordinator
                      udp-port
                      tcp-port
                      ws-port
                      storage-path
                      enable-ble
                      enable-ipv6
                      enable-websocket
                      enable-wifi-mesh)))
    (printf "Coordinator started successfully!\n")
    (printf "Press Ctrl+C to stop.\n")
    (printf "\n")
    
    ;; Keep running
    (let loop ()
      (sleep 1)
      (loop))))
EOF
)

# Write script to temporary file
TEMP_SCRIPT=$(mktemp)
echo "$COORDINATOR_SCRIPT" > "$TEMP_SCRIPT"

# Start coordinator
if [ "$BACKGROUND" = true ]; then
    echo "Starting coordinator in background mode..."
    echo "Logs will be written to: $LOG_DIR/coordinator.log"
    nohup racket "$TEMP_SCRIPT" > "$LOG_DIR/coordinator.log" 2>&1 &
    COORDINATOR_PID=$!
    echo $COORDINATOR_PID > "$LOG_DIR/coordinator.pid"
    echo "Coordinator started with PID: $COORDINATOR_PID"
    echo "To stop: kill $COORDINATOR_PID"
    echo "Or use: ./scripts/check-status.sh --stop"
else
    echo "Starting coordinator in foreground mode..."
    echo "Press Ctrl+C to stop."
    echo ""
    racket "$TEMP_SCRIPT"
fi

# Clean up temp script
rm -f "$TEMP_SCRIPT"

