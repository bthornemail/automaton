"""
Tests for Quantum Simulation API service.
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
    assert data["status"] == "ok"
    assert data["service"] == "quantum-sim"

@pytest.mark.asyncio
async def test_simulate_circuit(client):
    """Test quantum circuit simulation"""
    response = await client.post(
        "/quantum/simulate",
        json={
            "qubits": 2,
            "gates": [],
            "initial_state": None
        }
    )
    if response.status_code != 200:
        print(f"Error response: {response.text}")
    assert response.status_code == 200
    data = response.json()
    assert "final_state" in data
    assert "probabilities" in data
    assert "execution_time_ms" in data
    assert len(data["final_state"]) == 4  # 2^2 = 4 states
    assert len(data["probabilities"]) == 4

@pytest.mark.asyncio
async def test_simulate_circuit_single_qubit(client):
    """Test single qubit circuit simulation"""
    response = await client.post(
        "/quantum/simulate",
        json={
            "qubits": 1,
            "gates": [],
            "initial_state": None
        }
    )
    assert response.status_code == 200
    data = response.json()
    assert len(data["final_state"]) == 2  # 2^1 = 2 states
    assert len(data["probabilities"]) == 2

@pytest.mark.asyncio
async def test_entangle_qubits(client):
    """Test qubit entanglement"""
    response = await client.post(
        "/quantum/entangle",
        json={
            "qubit1_uri": "mlss://sha3-256/qubit1",
            "qubit2_uri": "mlss://sha3-256/qubit2",
            "entanglement_type": "bell"
        }
    )
    assert response.status_code == 200
    data = response.json()
    assert "entangled_state_uri" in data
    assert "entanglement_measure" in data
    assert "bell_state_type" in data
    assert data["bell_state_type"] == "bell"

@pytest.mark.asyncio
async def test_entangle_qubits_different_type(client):
    """Test entanglement with different type"""
    response = await client.post(
        "/quantum/entangle",
        json={
            "qubit1_uri": "mlss://sha3-256/qubit1",
            "qubit2_uri": "mlss://sha3-256/qubit2",
            "entanglement_type": "ghz"
        }
    )
    assert response.status_code == 200
    data = response.json()
    assert data["bell_state_type"] == "ghz"

if __name__ == "__main__":
    pytest.main([__file__, "-v"])

