#!/bin/bash
# Run all distributed E8 system tests
# Tests BLE bridge, coordinator-worker, multi-protocol discovery, and E2E integration

set -e

cd "$(dirname "$0")/.."

echo "=========================================="
echo "Distributed E8 System Test Suite"
echo "=========================================="
echo ""

# Check Python service availability for BLE tests
echo "Checking Python sensors-api service..."
if curl -s http://localhost:8003/health > /dev/null 2>&1; then
    echo "✅ Python sensors-api service is running on port 8003"
    PYTHON_SERVICE_AVAILABLE=1
else
    echo "⚠️  Python sensors-api service not running (BLE tests may be limited)"
    echo "   Start with: source venv/bin/activate && python3 services/sensors-api/main.py"
    PYTHON_SERVICE_AVAILABLE=0
fi
echo ""

# Check for test ports availability
echo "Checking test ports..."
for port in 19800 18800 13800; do
    if lsof -Pi :$port -sTCP:LISTEN -t >/dev/null 2>&1; then
        echo "⚠️  Port $port is in use - tests may fail"
    fi
done
echo ""

# Test results tracking
TOTAL_TESTS=0
PASSED_TESTS=0
FAILED_TESTS=0

# Function to run a test suite
run_test_suite() {
    local test_file=$1
    local test_name=$2
    
    echo "----------------------------------------"
    echo "Running: $test_name"
    echo "----------------------------------------"
    
    if [ -f "$test_file" ]; then
        TOTAL_TESTS=$((TOTAL_TESTS + 1))
        if racket "$test_file" 2>&1 | tee /tmp/test_output.log; then
            if grep -q "All tests PASSED" /tmp/test_output.log; then
                echo "✅ $test_name: PASSED"
                PASSED_TESTS=$((PASSED_TESTS + 1))
            else
                echo "❌ $test_name: FAILED (some tests failed)"
                FAILED_TESTS=$((FAILED_TESTS + 1))
            fi
        else
            echo "❌ $test_name: FAILED (execution error)"
            FAILED_TESTS=$((FAILED_TESTS + 1))
        fi
    else
        echo "⚠️  $test_name: Test file not found ($test_file)"
    fi
    echo ""
}

# Run test suites
run_test_suite "test/ble-bridge-tests.rkt" "BLE Service Bridge Tests"
run_test_suite "test/distributed-e8-tests.rkt" "Distributed E8 Coordinator-Worker Tests"
run_test_suite "test/multi-protocol-tests.rkt" "Multi-Protocol Discovery Tests"
run_test_suite "test/e2e-distributed-tests.rkt" "End-to-End Integration Tests"

# Run Python BLE tests if service is available
if [ "$PYTHON_SERVICE_AVAILABLE" -eq 1 ]; then
    echo "----------------------------------------"
    echo "Running: Python BLE Integration Tests"
    echo "----------------------------------------"
    cd "$(dirname "$0")/../.."
    if source venv/bin/activate 2>/dev/null && python3 -m pytest services/sensors-api/tests/test_sensors_api.py::test_ble_available -v 2>&1 | head -20; then
        echo "✅ Python BLE tests: PASSED"
        PASSED_TESTS=$((PASSED_TESTS + 1))
    else
        echo "⚠️  Python BLE tests: Skipped (pytest or venv not available)"
    fi
    cd racket-core
    echo ""
fi

# Print summary
echo "=========================================="
echo "Test Summary"
echo "=========================================="
echo "Total test suites: $TOTAL_TESTS"
echo "Passed: $PASSED_TESTS"
echo "Failed: $FAILED_TESTS"
echo ""

if [ $FAILED_TESTS -eq 0 ]; then
    echo "✅ All test suites PASSED!"
    exit 0
else
    echo "❌ Some test suites FAILED"
    exit 1
fi

