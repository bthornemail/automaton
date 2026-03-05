"""
Tests for Sensors API service.
"""

import pytest
import sys
from pathlib import Path
from httpx import ASGITransport, AsyncClient

# Add parent directory to path
sys.path.insert(0, str(Path(__file__).parent.parent))
from main import app

@pytest.fixture
def client():
    """Create async test client"""
    transport = ASGITransport(app=app)
    return AsyncClient(transport=transport, base_url="http://test")

@pytest.mark.asyncio
async def test_health_check(client):
    """Test health check endpoint"""
    response = await client.get("/health")
    assert response.status_code == 200
    data = response.json()
    assert data["status"] == "healthy"
    assert data["service"] == "sensors-api"

@pytest.mark.asyncio
async def test_get_current_position(client):
    """Test GPS current position endpoint"""
    response = await client.get("/gps/current")
    assert response.status_code == 200
    data = response.json()
    assert "latitude" in data
    assert "longitude" in data
    assert "altitude" in data
    assert "accuracy" in data
    assert "timestamp" in data

@pytest.mark.asyncio
async def test_scan_networks(client):
    """Test WiFi network scanning"""
    response = await client.get("/wifi/networks")
    assert response.status_code == 200
    data = response.json()
    assert isinstance(data, list)
    if len(data) > 0:
        network = data[0]
        assert "ssid" in network
        assert "bssid" in network
        assert "signal_strength" in network
        assert "channel" in network
        assert "frequency" in network
        assert "security" in network

@pytest.mark.asyncio
async def test_get_connected_network(client):
    """Test get connected WiFi network"""
    response = await client.get("/wifi/connected")
    assert response.status_code == 200
    data = response.json()
    assert "ssid" in data
    assert "bssid" in data
    assert "signal_strength" in data

@pytest.mark.asyncio
async def test_scan_ble_devices(client):
    """Test BLE device scanning"""
    response = await client.get("/ble/devices")
    assert response.status_code == 200
    data = response.json()
    assert isinstance(data, list)
    if len(data) > 0:
        device = data[0]
        assert "device_id" in device
        assert "name" in device
        assert "rssi" in device
        assert "services" in device

@pytest.mark.asyncio
async def test_read_ble_characteristic(client):
    """Test reading BLE characteristic"""
    response = await client.get("/ble/device/device-1/characteristic/service-uuid/char-uuid")
    assert response.status_code == 200
    data = response.json()
    assert "value" in data
    assert isinstance(data["value"], list)

@pytest.mark.asyncio
async def test_read_accelerometer(client):
    """Test accelerometer reading"""
    response = await client.get("/motion/accelerometer")
    assert response.status_code == 200
    data = response.json()
    assert "x" in data
    assert "y" in data
    assert "z" in data
    assert "sensor_type" in data
    assert data["sensor_type"] == "accelerometer"
    assert "timestamp" in data

@pytest.mark.asyncio
async def test_read_gyroscope(client):
    """Test gyroscope reading"""
    response = await client.get("/motion/gyroscope")
    assert response.status_code == 200
    data = response.json()
    assert "x" in data
    assert "y" in data
    assert "z" in data
    assert "sensor_type" in data
    assert data["sensor_type"] == "gyroscope"

@pytest.mark.asyncio
async def test_read_magnetometer(client):
    """Test magnetometer reading"""
    response = await client.get("/motion/magnetometer")
    assert response.status_code == 200
    data = response.json()
    assert "x" in data
    assert "y" in data
    assert "z" in data
    assert "sensor_type" in data
    assert data["sensor_type"] == "magnetometer"

# ============================================================================
# BLE Integration Tests
# ============================================================================

@pytest.mark.asyncio
async def test_ble_available(client):
    """Test BLE availability endpoint"""
    response = await client.get("/ble/available")
    assert response.status_code == 200
    data = response.json()
    assert "available" in data
    assert isinstance(data["available"], bool)
    assert "platform" in data
    assert "reason" in data

@pytest.mark.asyncio
async def test_ble_scan_coordinator(client):
    """Test BLE coordinator scanning endpoint"""
    response = await client.get("/ble/scan-coordinator?timeout=2")
    assert response.status_code == 200
    data = response.json()
    assert "coordinators" in data
    assert isinstance(data["coordinators"], list)
    # If coordinators found, verify structure
    if len(data["coordinators"]) > 0:
        coord = data["coordinators"][0]
        assert "coordinator_id" in coord
        assert "address" in coord
        assert "tcp_port" in coord
        assert "udp_port" in coord

@pytest.mark.asyncio
async def test_ble_announce_worker(client):
    """Test BLE worker announcement endpoint (JSON body)"""
    request_data = {
        "node_id": "test-node-1",
        "capabilities": {"e8_compute": True, "max_orbit_size": 1000000},
        "coordinator_addr": "192.168.1.100"
    }
    response = await client.post("/ble/announce-worker", json=request_data)
    assert response.status_code == 200
    data = response.json()
    assert "type" in data
    assert data["type"] == "BLE_ADVERTISEMENT"
    assert "service_uuid" in data
    assert "data" in data
    # Verify data structure
    assert "node_id" in data["data"]
    assert "capabilities" in data["data"]
    assert "coordinator" in data["data"]
    assert "timestamp" in data["data"]

@pytest.mark.asyncio
async def test_ble_announce_worker_invalid_request(client):
    """Test BLE worker announcement with invalid request"""
    # Missing required fields
    request_data = {"node_id": "test-node"}
    response = await client.post("/ble/announce-worker", json=request_data)
    assert response.status_code == 422  # Validation error

@pytest.mark.asyncio
async def test_ble_json_format(client):
    """Test JSON request/response format for BLE endpoints"""
    # Test announce worker with full data
    request_data = {
        "node_id": "test-node-2",
        "capabilities": {
            "e8_compute": True,
            "max_orbit_size": 500000,
            "platform": "linux"
        },
        "coordinator_addr": "127.0.0.1"
    }
    response = await client.post("/ble/announce-worker", json=request_data)
    assert response.status_code == 200
    data = response.json()
    # Verify JSON structure
    assert isinstance(data, dict)
    assert "type" in data
    assert "data" in data
    assert isinstance(data["data"], dict)
    assert data["data"]["node_id"] == "test-node-2"

@pytest.mark.asyncio
async def test_ble_error_handling(client):
    """Test error handling for BLE endpoints"""
    # Test with invalid timeout (should still work, just use default)
    response = await client.get("/ble/scan-coordinator?timeout=-1")
    # Should not error, just use default timeout
    assert response.status_code == 200

@pytest.mark.asyncio
async def test_ble_rack_integration_format(client):
    """Test that BLE endpoints match Racket HTTP client expectations"""
    # Test available endpoint
    response = await client.get("/ble/available")
    assert response.status_code == 200
    data = response.json()
    # Racket expects 'available' boolean
    assert "available" in data
    assert isinstance(data["available"], bool)
    
    # Test scan coordinator
    response = await client.get("/ble/scan-coordinator")
    assert response.status_code == 200
    data = response.json()
    # Racket expects 'coordinators' list
    assert "coordinators" in data
    assert isinstance(data["coordinators"], list)
    
    # Test announce worker
    request_data = {
        "node_id": "rack-node",
        "capabilities": {},
        "coordinator_addr": "localhost"
    }
    response = await client.post("/ble/announce-worker", json=request_data)
    assert response.status_code == 200
    data = response.json()
    # Racket expects 'type' and 'data' fields
    assert "type" in data
    assert "data" in data

if __name__ == "__main__":
    pytest.main([__file__, "-v"])

