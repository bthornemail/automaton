"""
Tests for Vision API service.
"""

import pytest
import sys
import base64
import numpy as np
from pathlib import Path
from PIL import Image
from io import BytesIO
from httpx import ASGITransport, AsyncClient

# Add parent directory to path
sys.path.insert(0, str(Path(__file__).parent.parent))
from main import app

@pytest.fixture
def client():
    """Create async test client"""
    transport = ASGITransport(app=app)
    return AsyncClient(transport=transport, base_url="http://test")

def create_test_image_base64() -> str:
    """Create a simple test image and return as base64"""
    # Create a simple 100x100 RGB image
    img = Image.new('RGB', (100, 100), color='red')
    buffer = BytesIO()
    img.save(buffer, format='PNG')
    img_bytes = buffer.getvalue()
    return base64.b64encode(img_bytes).decode('utf-8')

@pytest.mark.asyncio
async def test_health_check(client):
    """Test health check endpoint"""
    response = await client.get("/health")
    assert response.status_code == 200
    data = response.json()
    assert data["status"] == "ok"
    assert data["service"] == "vision-api"

@pytest.mark.asyncio
async def test_extract_sift(client):
    """Test SIFT feature extraction"""
    image_data = create_test_image_base64()
    response = await client.post(
        "/vision/extract-sift",
        json={
            "image_uri": "",
            "image_data": image_data,
            "params": {}
        }
    )
    if response.status_code != 200:
        print(f"Error response: {response.text}")
    assert response.status_code == 200
    data = response.json()
    assert "features" in data
    assert "count" in data
    assert "method" in data
    assert data["method"] == "sift"
    assert isinstance(data["features"], list)

@pytest.mark.asyncio
async def test_extract_sift_no_image(client):
    """Test SIFT extraction with no image data"""
    response = await client.post(
        "/vision/extract-sift",
        json={
            "image_uri": "invalid",
            "params": {}
        }
    )
    assert response.status_code == 400

@pytest.mark.asyncio
async def test_extract_orb(client):
    """Test ORB feature extraction"""
    image_data = create_test_image_base64()
    response = await client.post(
        "/vision/extract-orb",
        json={
            "image_uri": "",
            "image_data": image_data,
            "params": {}
        }
    )
    assert response.status_code == 200
    data = response.json()
    assert "features" in data
    assert "count" in data
    assert "method" in data
    assert data["method"] == "orb"
    assert isinstance(data["features"], list)

@pytest.mark.asyncio
async def test_extract_orb_no_image(client):
    """Test ORB extraction with no image data"""
    response = await client.post(
        "/vision/extract-orb",
        json={
            "image_uri": "invalid",
            "params": {}
        }
    )
    assert response.status_code == 400

@pytest.mark.asyncio
async def test_match_features(client):
    """Test feature matching"""
    # Create two feature sets
    features1 = [
        {
            "x": 10.0,
            "y": 20.0,
            "scale": 1.0,
            "orientation": 0.0,
            "descriptor": [1.0] * 128  # SIFT descriptor size
        }
    ]
    features2 = [
        {
            "x": 15.0,
            "y": 25.0,
            "scale": 1.0,
            "orientation": 0.0,
            "descriptor": [1.0] * 128
        }
    ]
    
    response = await client.post(
        "/vision/match-features",
        json={
            "features1_uri": "",
            "features2_uri": "",
            "features1_data": features1,
            "features2_data": features2,
            "threshold": 0.7
        }
    )
    assert response.status_code == 200
    data = response.json()
    assert "matches" in data
    assert "match_count" in data
    assert isinstance(data["matches"], list)

@pytest.mark.asyncio
async def test_match_features_no_data(client):
    """Test feature matching with no feature data"""
    response = await client.post(
        "/vision/match-features",
        json={
            "features1_uri": "invalid",
            "features2_uri": "invalid",
            "threshold": 0.7
        }
    )
    assert response.status_code == 400

if __name__ == "__main__":
    pytest.main([__file__, "-v"])

