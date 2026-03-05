#!/usr/bin/env python3
"""
Vision API Service - FastAPI service for heavy computer vision operations
Meta-Log Substrate System
Copyright (C) 2025 Meta-Log Research Group
"""

from fastapi import FastAPI, HTTPException
from fastapi.middleware.cors import CORSMiddleware
from pydantic import BaseModel
from typing import List, Optional, Dict, Any
import numpy as np
import cv2
import base64
import io
from PIL import Image
import httpx
import os

app = FastAPI(title="Meta-Log Vision API", version="0.1.0")

# CORS middleware
app.add_middleware(
    CORSMiddleware,
    allow_origins=["*"],
    allow_credentials=True,
    allow_methods=["*"],
    allow_headers=["*"],
)

# Request/Response Models
class ImageRequest(BaseModel):
    image_uri: str
    image_data: Optional[str] = None  # base64 encoded image

class FeatureExtractionRequest(BaseModel):
    image_uri: str
    image_data: Optional[str] = None
    params: Optional[Dict[str, Any]] = {}

class FeatureMatchRequest(BaseModel):
    features1_uri: str
    features2_uri: str
    features1_data: Optional[List[Dict]] = None
    features2_data: Optional[List[Dict]] = None
    threshold: float = 0.7

class FeaturePoint(BaseModel):
    x: float
    y: float
    scale: float
    orientation: float
    descriptor: List[float]

class FeatureExtractionResponse(BaseModel):
    features: List[FeaturePoint]
    count: int
    method: str

class FeatureMatch(BaseModel):
    feature1_idx: int
    feature2_idx: int
    distance: float
    confidence: float

class FeatureMatchResponse(BaseModel):
    matches: List[FeatureMatch]
    match_count: int

def load_image_from_data(image_data: str) -> np.ndarray:
    """Load image from base64 encoded data."""
    if image_data:
        image_bytes = base64.b64decode(image_data)
        image = Image.open(io.BytesIO(image_bytes))
        return np.array(image)
    return None

def load_image_from_uri(image_uri: str) -> Optional[np.ndarray]:
    """Load image from substrate URI (mlss://sha3-256/{hash}).
    
    Fetches CBS object from substrate-api service and extracts image bytes.
    """
    try:
        # Parse mlss:// URI
        if not image_uri.startswith("mlss://"):
            raise ValueError(f"Invalid URI format: {image_uri}")
        
        # Extract hash from URI (mlss://sha3-256/{hash})
        parts = image_uri.split("/")
        if len(parts) < 4 or parts[0] != "mlss:" or parts[1] != "" or parts[2] != "sha3-256":
            raise ValueError(f"Invalid mlss:// URI format: {image_uri}")
        
        hash_value = parts[3]
        
        # Get substrate API URL from environment or use default
        substrate_api_url = os.getenv("SUBSTRATE_API_URL", "http://localhost:8001")
        
        # Fetch CBS content from substrate-api
        with httpx.Client(timeout=10.0) as client:
            response = client.get(f"{substrate_api_url}/api/v1/substrate/content/{hash_value}")
            
            if response.status_code == 404:
                return None  # Content not found
            response.raise_for_status()
            
            data = response.json()
            cbs_bytes_b64 = data.get("bytes")
            if not cbs_bytes_b64:
                return None
            
            # Decode base64 bytes
            # The bytes stored in CBS are the raw image data (element 2 of CBS list)
            image_bytes = base64.b64decode(cbs_bytes_b64)
            
            # Try to load as image directly
            # CBS stores raw image bytes in the bytes field
            try:
                image = Image.open(io.BytesIO(image_bytes))
                return np.array(image)
            except Exception as img_error:
                # If image loading fails, log and return None
                print(f"Failed to decode image from bytes: {img_error}")
                return None
                
    except httpx.HTTPError as e:
        print(f"HTTP error fetching image from URI: {e}")
        return None
    except Exception as e:
        print(f"Error loading image from URI {image_uri}: {e}")
        return None

# SIFT Feature Extraction
@app.post("/vision/extract-sift", response_model=FeatureExtractionResponse)
async def extract_sift(request: FeatureExtractionRequest):
    """
    Extract SIFT features from image.
    """
    try:
        # Load image
        image = None
        if request.image_data:
            image = load_image_from_data(request.image_data)
        elif request.image_uri:
            image = load_image_from_uri(request.image_uri)
        
        if image is None:
            raise HTTPException(status_code=400, detail="No image data provided")
        
        # Convert to grayscale if needed
        if len(image.shape) == 3:
            gray = cv2.cvtColor(image, cv2.COLOR_RGB2GRAY)
        else:
            gray = image
        
        # Create SIFT detector
        sift = cv2.SIFT_create()
        
        # Detect keypoints and compute descriptors
        keypoints, descriptors = sift.detectAndCompute(gray, None)
        
        # Convert to response format
        features = []
        if descriptors is not None and len(keypoints) > 0:
            for kp, desc in zip(keypoints, descriptors):
                features.append(FeaturePoint(
                    x=float(kp.pt[0]),
                    y=float(kp.pt[1]),
                    scale=float(kp.size),
                    orientation=float(kp.angle),
                    descriptor=desc.tolist()
                ))
        
        return FeatureExtractionResponse(
            features=features,
            count=len(features),
            method="sift"
        )
    except Exception as e:
        raise HTTPException(status_code=500, detail=str(e))

# ORB Feature Extraction
@app.post("/vision/extract-orb", response_model=FeatureExtractionResponse)
async def extract_orb(request: FeatureExtractionRequest):
    """
    Extract ORB features from image.
    """
    try:
        # Load image
        image = None
        if request.image_data:
            image = load_image_from_data(request.image_data)
        elif request.image_uri:
            image = load_image_from_uri(request.image_uri)
        
        if image is None:
            raise HTTPException(status_code=400, detail="No image data provided")
        
        # Convert to grayscale if needed
        if len(image.shape) == 3:
            gray = cv2.cvtColor(image, cv2.COLOR_RGB2GRAY)
        else:
            gray = image
        
        # Create ORB detector
        orb = cv2.ORB_create()
        
        # Detect keypoints and compute descriptors
        keypoints, descriptors = orb.detectAndCompute(gray, None)
        
        # Convert to response format
        features = []
        if descriptors is not None and len(keypoints) > 0:
            for kp, desc in zip(keypoints, descriptors):
                features.append(FeaturePoint(
                    x=float(kp.pt[0]),
                    y=float(kp.pt[1]),
                    scale=float(kp.size),
                    orientation=float(kp.angle),
                    descriptor=desc.tolist()
                ))
        
        return FeatureExtractionResponse(
            features=features,
            count=len(features),
            method="orb"
        )
    except Exception as e:
        raise HTTPException(status_code=500, detail=str(e))

# Feature Matching
@app.post("/vision/match-features", response_model=FeatureMatchResponse)
async def match_features(request: FeatureMatchRequest):
    """
    Match features between two feature sets.
    """
    try:
        # Load feature descriptors
        features1 = request.features1_data or []
        features2 = request.features2_data or []
        
        if not features1 or not features2:
            raise HTTPException(status_code=400, detail="Feature data required")
        
        # Extract descriptors
        desc1 = np.array([f["descriptor"] for f in features1], dtype=np.float32)
        desc2 = np.array([f["descriptor"] for f in features2], dtype=np.float32)
        
        # Use FLANN matcher for SIFT, brute force for ORB
        if len(desc1) > 0 and len(desc2) > 0:
            # Try FLANN first (for SIFT)
            try:
                FLANN_INDEX_KDTREE = 1
                index_params = dict(algorithm=FLANN_INDEX_KDTREE, trees=5)
                search_params = dict(checks=50)
                flann = cv2.FlannBasedMatcher(index_params, search_params)
                matches = flann.knnMatch(desc1, desc2, k=2)
            except:
                # Fallback to brute force
                bf = cv2.BFMatcher(cv2.NORM_HAMMING, crossCheck=True)
                matches = bf.match(desc1, desc2)
                matches = [[m] for m in matches]
            
            # Apply ratio test and threshold
            good_matches = []
            for match_group in matches:
                if len(match_group) == 2:
                    m, n = match_group
                    if m.distance < request.threshold * n.distance:
                        good_matches.append(FeatureMatch(
                            feature1_idx=int(m.queryIdx),
                            feature2_idx=int(m.trainIdx),
                            distance=float(m.distance),
                            confidence=1.0 - (m.distance / (n.distance + 1e-6))
                        ))
                elif len(match_group) == 1:
                    m = match_group[0]
                    if m.distance < request.threshold * 100:  # Threshold for single match
                        good_matches.append(FeatureMatch(
                            feature1_idx=int(m.queryIdx),
                            feature2_idx=int(m.trainIdx),
                            distance=float(m.distance),
                            confidence=1.0 - (m.distance / 100.0)
                        ))
        else:
            good_matches = []
        
        return FeatureMatchResponse(
            matches=good_matches,
            match_count=len(good_matches)
        )
    except Exception as e:
        raise HTTPException(status_code=500, detail=str(e))

# Health check
@app.get("/health")
async def health():
    return {"status": "ok", "service": "vision-api"}

if __name__ == "__main__":
    import uvicorn
    uvicorn.run(app, host="0.0.0.0", port=8002)

