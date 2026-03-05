#!/bin/bash
# Start Meta-Log Racket Core RPC Server
# Usage: ./start-server.sh [port]

cd "$(dirname "$0")"

# Default port is 8765, or use META_LOG_RPC_PORT environment variable
PORT=${META_LOG_RPC_PORT:-8765}

# If port is provided as argument, use it
if [ -n "$1" ]; then
    PORT="$1"
fi

export META_LOG_RPC_PORT="$PORT"

echo "Starting Meta-Log Racket Core RPC server on port $PORT..."
racket src/main.rkt


