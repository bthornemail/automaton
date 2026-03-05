#!/bin/bash
# Check Meta-Log System Status
# Usage: ./check-status.sh [--stop] [--coordinator] [--worker <node-id>]

set -e

# Get script directory
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
RACKET_CORE_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
cd "$RACKET_CORE_DIR"

LOG_DIR="./logs"
STORAGE_DIR="./e8-results"

# Default values
ACTION="status"
TARGET="all"

# Parse arguments
while [[ $# -gt 0 ]]; do
    case $1 in
        --stop)
            ACTION="stop"
            shift
            ;;
        --coordinator)
            TARGET="coordinator"
            shift
            ;;
        --worker)
            TARGET="worker"
            WORKER_ID="$2"
            shift 2
            ;;
        *)
            echo "Unknown option: $1"
            echo "Usage: $0 [--stop] [--coordinator] [--worker <node-id>]"
            exit 1
            ;;
    esac
done

# Check if coordinator is running
check_coordinator() {
    local PID_FILE="$LOG_DIR/coordinator.pid"
    
    if [ ! -f "$PID_FILE" ]; then
        echo "❌ Coordinator: Not running (no PID file)"
        return 1
    fi
    
    local PID=$(cat "$PID_FILE" 2>/dev/null || echo "")
    if [ -z "$PID" ]; then
        echo "❌ Coordinator: Not running (invalid PID file)"
        return 1
    fi
    
    if ! kill -0 "$PID" 2>/dev/null; then
        echo "❌ Coordinator: Not running (process $PID not found)"
        rm -f "$PID_FILE"
        return 1
    fi
    
    echo "✅ Coordinator: Running (PID: $PID)"
    
    # Check ports
    local UDP_PORT=${META_LOG_UDP_PORT:-9800}
    local TCP_PORT=${META_LOG_TCP_PORT:-8800}
    local WS_PORT=${META_LOG_WS_PORT:-3800}
    
    if lsof -Pi :$UDP_PORT -sTCP:LISTEN -t >/dev/null 2>&1; then
        echo "   ✅ UDP port $UDP_PORT: Listening"
    else
        echo "   ❌ UDP port $UDP_PORT: Not listening"
    fi
    
    if lsof -Pi :$TCP_PORT -sTCP:LISTEN -t >/dev/null 2>&1; then
        echo "   ✅ TCP port $TCP_PORT: Listening"
    else
        echo "   ❌ TCP port $TCP_PORT: Not listening"
    fi
    
    if lsof -Pi :$WS_PORT -sTCP:LISTEN -t >/dev/null 2>&1; then
        echo "   ✅ WebSocket port $WS_PORT: Listening"
    else
        echo "   ❌ WebSocket port $WS_PORT: Not listening"
    fi
    
    # Check storage
    if [ -d "$STORAGE_DIR" ]; then
        local STORAGE_SIZE=$(du -sh "$STORAGE_DIR" 2>/dev/null | cut -f1 || echo "unknown")
        echo "   📁 Storage: $STORAGE_DIR ($STORAGE_SIZE)"
    else
        echo "   ⚠️  Storage: $STORAGE_DIR (not found)"
    fi
    
    # Check logs
    if [ -f "$LOG_DIR/coordinator.log" ]; then
        local LOG_SIZE=$(du -sh "$LOG_DIR/coordinator.log" 2>/dev/null | cut -f1 || echo "unknown")
        echo "   📝 Logs: $LOG_DIR/coordinator.log ($LOG_SIZE)"
    fi
    
    return 0
}

# Check workers
check_workers() {
    local WORKER_PIDS=$(find "$LOG_DIR" -name "worker-*.pid" 2>/dev/null || true)
    
    if [ -z "$WORKER_PIDS" ]; then
        echo "❌ Workers: None running"
        return 1
    fi
    
    local COUNT=0
    local RUNNING=0
    
    for PID_FILE in $WORKER_PIDS; do
        COUNT=$((COUNT + 1))
        local NODE_ID=$(basename "$PID_FILE" .pid | sed 's/^worker-//')
        local PID=$(cat "$PID_FILE" 2>/dev/null || echo "")
        
        if [ -n "$PID" ] && kill -0 "$PID" 2>/dev/null; then
            RUNNING=$((RUNNING + 1))
            echo "✅ Worker $NODE_ID: Running (PID: $PID)"
        else
            echo "❌ Worker $NODE_ID: Not running"
            rm -f "$PID_FILE"
        fi
    done
    
    echo "   Total workers: $COUNT (running: $RUNNING)"
    return 0
}

# Stop coordinator
stop_coordinator() {
    local PID_FILE="$LOG_DIR/coordinator.pid"
    
    if [ ! -f "$PID_FILE" ]; then
        echo "Coordinator is not running"
        return 1
    fi
    
    local PID=$(cat "$PID_FILE")
    if [ -z "$PID" ]; then
        echo "Invalid PID file"
        rm -f "$PID_FILE"
        return 1
    fi
    
    if kill -0 "$PID" 2>/dev/null; then
        echo "Stopping coordinator (PID: $PID)..."
        kill "$PID"
        sleep 2
        if kill -0 "$PID" 2>/dev/null; then
            echo "Force stopping..."
            kill -9 "$PID"
        fi
        rm -f "$PID_FILE"
        echo "✅ Coordinator stopped"
    else
        echo "Coordinator process not found"
        rm -f "$PID_FILE"
    fi
}

# Stop worker
stop_worker() {
    local NODE_ID="$1"
    local PID_FILE="$LOG_DIR/worker-$NODE_ID.pid"
    
    if [ ! -f "$PID_FILE" ]; then
        echo "Worker $NODE_ID is not running"
        return 1
    fi
    
    local PID=$(cat "$PID_FILE")
    if [ -z "$PID" ]; then
        echo "Invalid PID file"
        rm -f "$PID_FILE"
        return 1
    fi
    
    if kill -0 "$PID" 2>/dev/null; then
        echo "Stopping worker $NODE_ID (PID: $PID)..."
        kill "$PID"
        sleep 2
        if kill -0 "$PID" 2>/dev/null; then
            echo "Force stopping..."
            kill -9 "$PID"
        fi
        rm -f "$PID_FILE"
        echo "✅ Worker $NODE_ID stopped"
    else
        echo "Worker process not found"
        rm -f "$PID_FILE"
    fi
}

# Network connectivity test
test_connectivity() {
    local COORDINATOR_ADDR=${META_LOG_COORDINATOR_ADDR:-"127.0.0.1"}
    local UDP_PORT=${META_LOG_COORDINATOR_UDP_PORT:-9800}
    local TCP_PORT=${META_LOG_COORDINATOR_TCP_PORT:-8800}
    
    echo ""
    echo "Network Connectivity Test:"
    echo "  Coordinator: $COORDINATOR_ADDR"
    
    # Test TCP connection
    if timeout 2 bash -c "echo > /dev/tcp/$COORDINATOR_ADDR/$TCP_PORT" 2>/dev/null; then
        echo "  ✅ TCP port $TCP_PORT: Reachable"
    else
        echo "  ❌ TCP port $TCP_PORT: Not reachable"
    fi
    
    # Test UDP (basic check)
    if command -v nc &> /dev/null; then
        echo "  ⚠️  UDP port $UDP_PORT: (UDP test requires specialized tools)"
    fi
}

# Main execution
case "$ACTION" in
    status)
        echo "=========================================="
        echo "Meta-Log System Status"
        echo "=========================================="
        echo ""
        
        case "$TARGET" in
            coordinator)
                check_coordinator
                ;;
            worker)
                if [ -n "$WORKER_ID" ]; then
                    check_workers | grep "$WORKER_ID" || echo "Worker $WORKER_ID not found"
                else
                    check_workers
                fi
                ;;
            all)
                check_coordinator
                echo ""
                check_workers
                test_connectivity
                ;;
        esac
        ;;
    stop)
        case "$TARGET" in
            coordinator)
                stop_coordinator
                ;;
            worker)
                if [ -n "$WORKER_ID" ]; then
                    stop_worker "$WORKER_ID"
                else
                    echo "Error: --worker requires node-id"
                    exit 1
                fi
                ;;
            all)
                stop_coordinator
                echo ""
                # Stop all workers
                for PID_FILE in $(find "$LOG_DIR" -name "worker-*.pid" 2>/dev/null); do
                    NODE_ID=$(basename "$PID_FILE" .pid | sed 's/^worker-//')
                    stop_worker "$NODE_ID"
                done
                ;;
        esac
        ;;
esac

echo ""

