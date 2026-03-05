#!/bin/bash
# Run all tests for racket-core

cd "$(dirname "$0")/.."

echo "Running Racket Core Tests"
echo "========================"
echo ""

# Check if rackunit is installed
if ! racket -e "(require rackunit)" 2>/dev/null; then
    echo "Installing rackunit package..."
    raco pkg install --auto rackunit
fi

echo "Running core algorithm tests..."
racket test/core-tests.rkt

echo ""
echo "Running substrate tests..."
racket test/substrate-tests.rkt

echo ""
echo "Running RPC integration tests..."
racket test/rpc-integration-tests.rkt

echo ""
echo "All tests completed!"

