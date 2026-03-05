#!/usr/bin/env python3
"""
Sensors API Service
FastAPI service for sensor access (GPS, WiFi, BLE, motion sensors)
"""

from fastapi import FastAPI, WebSocket, WebSocketDisconnect, HTTPException
from fastapi.middleware.cors import CORSMiddleware
from pydantic import BaseModel
from typing import List, Optional, Dict, Any
import json
import time
import asyncio
import platform

# Try to import bleak, but make it optional
try:
    from bleak import BleakScanner, BleakClient, BleakGATTCharacteristic
    from bleak.backends.characteristic import BleakGATTCharacteristic
    BLEAK_AVAILABLE = True
except ImportError:
    BLEAK_AVAILABLE = False
    print("⚠ bleak not available - BLE features will be limited")

app = FastAPI(title="Sensors API", version="1.0.0")

# CORS middleware for browser access
app.add_middleware(
    CORSMiddleware,
    allow_origins=["*"],
    allow_credentials=True,
    allow_methods=["*"],
    allow_headers=["*"],
)

# Sensor Data Models
class GPSReading(BaseModel):
    latitude: float
    longitude: float
    altitude: Optional[float] = 0.0
    accuracy: Optional[float] = 10.0
    timestamp: float

class WiFiNetwork(BaseModel):
    ssid: str
    bssid: str
    signal_strength: float  # dBm
    channel: int
    frequency: int  # MHz
    security: str

class BLEDevice(BaseModel):
    device_id: str
    name: str
    rssi: int
    services: List[str]
    characteristics: Dict[str, Any]

class MotionReading(BaseModel):
    x: float
    y: float
    z: float
    sensor_type: str  # 'accelerometer', 'gyroscope', 'magnetometer'
    timestamp: float

# GPS Endpoints
@app.get("/gps/current", response_model=GPSReading)
async def get_current_position():
    """Get current GPS position.
    In real implementation, would use:
    - Browser: navigator.geolocation.getCurrentPosition()
    - Python: gpsd or system GPS API
    """
    # Placeholder: return mock GPS reading
    return GPSReading(
        latitude=37.7749,
        longitude=-122.4194,
        altitude=0.0,
        accuracy=10.0,
        timestamp=time.time()
    )

@app.websocket("/gps/watch")
async def watch_gps_position(websocket: WebSocket):
    """WebSocket stream for GPS position updates."""
    await websocket.accept()
    try:
        while True:
            # In real implementation, would read from GPS
            position = GPSReading(
                latitude=37.7749,
                longitude=-122.4194,
                altitude=0.0,
                accuracy=10.0,
                timestamp=time.time()
            )
            await websocket.send_json(position.dict())
            await asyncio.sleep(1.0)  # Update every second
    except WebSocketDisconnect:
        pass

# WiFi Endpoints
@app.get("/wifi/networks", response_model=List[WiFiNetwork])
async def scan_networks():
    """Scan for available WiFi networks.
    In real implementation, would use:
    - Python: wifi library or system commands (iwlist, nmcli)
    """
    # Placeholder: return mock WiFi networks
    return [
        WiFiNetwork(
            ssid="Network1",
            bssid="00:11:22:33:44:55",
            signal_strength=-45.0,
            channel=6,
            frequency=2437,
            security="WPA2"
        ),
        WiFiNetwork(
            ssid="Network2",
            bssid="00:11:22:33:44:56",
            signal_strength=-60.0,
            channel=11,
            frequency=2462,
            security="WPA3"
        )
    ]

@app.get("/wifi/connected")
async def get_connected_network():
    """Get information about currently connected WiFi network."""
    return WiFiNetwork(
        ssid="ConnectedNetwork",
        bssid="00:11:22:33:44:57",
        signal_strength=-50.0,
        channel=6,
        frequency=2437,
        security="WPA2"
    )

# BLE Service UUID for E8 Distributed Network
E8_DISTRIBUTED_SERVICE_UUID = "0000e8d0-0000-1000-8000-00805f9b34fb"
E8_NODE_ID_CHAR_UUID = "0000e8d1-0000-1000-8000-00805f9b34fb"
E8_TASK_STATUS_CHAR_UUID = "0000e8d2-0000-1000-8000-00805f9b34fb"
E8_COORDINATOR_CHAR_UUID = "0000e8d3-0000-1000-8000-00805f9b34fb"

# BLE Endpoints
@app.get("/ble/devices", response_model=List[BLEDevice])
async def scan_ble_devices():
    """Scan for BLE devices using bleak."""
    if not BLEAK_AVAILABLE:
        # Return mock devices if bleak not available
        return [
            BLEDevice(
                device_id="device-1",
                name="BLE Device 1",
                rssi=-70,
                services=["service-uuid-1"],
                characteristics={}
            )
        ]
    
    try:
        devices = await BleakScanner.discover(timeout=5.0)
        result = []
        for device in devices:
            result.append(BLEDevice(
                device_id=device.address,
                name=device.name or "Unknown",
                rssi=device.rssi if hasattr(device, 'rssi') else -100,
                services=[],
                characteristics={}
            ))
        return result
    except Exception as e:
        # Fallback to mock on error
        return [
            BLEDevice(
                device_id="mock-device",
                name="Mock BLE Device",
                rssi=-70,
                services=[E8_DISTRIBUTED_SERVICE_UUID],
                characteristics={}
            )
        ]

@app.get("/ble/scan-coordinator")
async def scan_coordinator(timeout: int = 5):
    """Scan for E8 coordinator via BLE.
    Looks for devices advertising E8_DISTRIBUTED_SERVICE_UUID.
    """
    if not BLEAK_AVAILABLE:
        return {"coordinators": []}
    
    try:
        devices = await BleakScanner.discover(timeout=timeout)
        coordinators = []
        for device in devices:
            # Check if device advertises E8 service
            if device.metadata and E8_DISTRIBUTED_SERVICE_UUID.lower() in str(device.metadata.get("uuids", [])).lower():
                coordinators.append({
                    "coordinator_id": device.address,
                    "address": device.address,
                    "name": device.name or "E8 Coordinator",
                    "rssi": device.rssi if hasattr(device, 'rssi') else -100,
                    "tcp_port": 8800,
                    "udp_port": 9800
                })
        return {"coordinators": coordinators}
    except Exception as e:
        return {"coordinators": [], "error": str(e)}

class AnnounceWorkerRequest(BaseModel):
    node_id: str
    capabilities: Dict[str, Any]
    coordinator_addr: str

@app.post("/ble/announce-worker")
async def announce_worker(request: AnnounceWorkerRequest):
    """Announce worker via BLE GATT service.
    In production, would set up BLE GATT server.
    """
    return {
        "type": "BLE_ADVERTISEMENT",
        "service_uuid": E8_DISTRIBUTED_SERVICE_UUID,
        "data": {
            "node_id": request.node_id,
            "capabilities": request.capabilities,
            "coordinator": request.coordinator_addr,
            "timestamp": time.time()
        }
    }

@app.get("/ble/available")
async def ble_available():
    """Check if BLE is available on this platform."""
    if not BLEAK_AVAILABLE:
        return {"available": False, "reason": "bleak not installed"}
    
    system = platform.system().lower()
    if system == "linux":
        import os
        available = os.path.exists("/sys/class/bluetooth")
        return {"available": available, "platform": "linux", "reason": "BlueZ check"}
    elif system == "darwin":
        return {"available": True, "platform": "macos", "reason": "CoreBluetooth available"}
    elif system == "windows":
        return {"available": True, "platform": "windows", "reason": "Windows 10+ BLE APIs"}
    else:
        return {"available": False, "platform": system, "reason": "Unknown platform"}

@app.get("/ble/device/{device_id}/characteristic/{service_uuid}/{characteristic_uuid}")
async def read_ble_characteristic(device_id: str, service_uuid: str, characteristic_uuid: str):
    """Read BLE characteristic value."""
    # Placeholder: return mock characteristic value
    return {"value": [0x01, 0x02, 0x03, 0x04]}

@app.websocket("/ble/device/{device_id}/watch/{service_uuid}/{characteristic_uuid}")
async def watch_ble_characteristic(websocket: WebSocket, device_id: str, service_uuid: str, characteristic_uuid: str):
    """WebSocket stream for BLE characteristic updates."""
    await websocket.accept()
    try:
        while True:
            # In real implementation, would read from BLE device
            value = {"value": [0x01, 0x02, 0x03, 0x04], "timestamp": time.time()}
            await websocket.send_json(value)
            await asyncio.sleep(0.1)  # Update every 100ms
    except WebSocketDisconnect:
        pass

# Motion Sensor Endpoints
@app.get("/motion/accelerometer")
async def read_accelerometer():
    """Read accelerometer values (acceleration in m/s²).
    In real implementation, would use:
    - Browser: DeviceMotionEvent.acceleration (via JavaScript bridge)
    - Python: sensor libraries or system APIs
    """
    return MotionReading(
        x=0.0,
        y=0.0,
        z=9.8,
        sensor_type="accelerometer",
        timestamp=time.time()
    )

@app.get("/motion/gyroscope")
async def read_gyroscope():
    """Read gyroscope values (angular velocity in rad/s)."""
    return MotionReading(
        x=0.0,
        y=0.0,
        z=0.0,
        sensor_type="gyroscope",
        timestamp=time.time()
    )

@app.get("/motion/magnetometer")
async def read_magnetometer():
    """Read magnetometer values (magnetic field in μT)."""
    return MotionReading(
        x=0.0,
        y=0.0,
        z=0.0,
        sensor_type="magnetometer",
        timestamp=time.time()
    )

@app.websocket("/motion/stream")
async def stream_motion_sensors(websocket: WebSocket):
    """WebSocket stream for real-time motion sensor data."""
    await websocket.accept()
    try:
        while True:
            # Stream all motion sensors
            data = {
                "accelerometer": {
                    "x": 0.0,
                    "y": 0.0,
                    "z": 9.8,
                    "timestamp": time.time()
                },
                "gyroscope": {
                    "x": 0.0,
                    "y": 0.0,
                    "z": 0.0,
                    "timestamp": time.time()
                },
                "magnetometer": {
                    "x": 0.0,
                    "y": 0.0,
                    "z": 0.0,
                    "timestamp": time.time()
                }
            }
            await websocket.send_json(data)
            await asyncio.sleep(0.1)  # Update every 100ms
    except WebSocketDisconnect:
        pass

# Health Check
@app.get("/health")
async def health_check():
    """Health check endpoint."""
    return {"status": "healthy", "service": "sensors-api"}

if __name__ == "__main__":
    import uvicorn
    uvicorn.run(app, host="0.0.0.0", port=8003)

