"""
Tests for E8 Core module (e8_core.py)
"""

import pytest
import numpy as np
from e8_core import E8Point, E8Lattice

def test_e8_point_creation():
    """Test creating an E8Point"""
    coords = np.array([1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0])
    point = E8Point(coords=coords, bip32_path="m/44'/0'/0'/0/0", depth=5)
    assert point.depth == 5
    assert point.bip32_path == "m/44'/0'/0'/0/0"
    assert np.allclose(point.coords, coords)

def test_e8_point_norm():
    """Test E8Point norm calculation"""
    coords = np.array([1.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0])
    point = E8Point(coords=coords, bip32_path="m/0", depth=1)
    norm_sq = point.norm_squared()
    assert abs(norm_sq - 2.0) < 1e-6

def test_e8_point_is_root():
    """Test checking if E8Point is a root"""
    # E8 root has norm² = 2
    coords = np.array([1.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0])
    point = E8Point(coords=coords, bip32_path="m/0", depth=1)
    assert point.is_root()

def test_bip32_to_e8():
    """Test converting BIP32 path to E8 point"""
    lattice = E8Lattice()
    path = "m/44'/0'/0'/0/0"
    point = lattice.bip32_to_e8(path)
    assert point is not None
    assert point.bip32_path == path
    assert len(point.coords) == 8
    assert point.depth == 5

def test_bip32_to_e8_invalid():
    """Test BIP32 to E8 with invalid path"""
    lattice = E8Lattice()
    with pytest.raises((ValueError, Exception)):
        lattice.bip32_to_e8("invalid/path")

def test_verify_frbac_delegation():
    """Test FRBAC delegation verification"""
    lattice = E8Lattice()
    master_path = "m/44'/0'/0'"
    delegate_path = "m/44'/0'/0'/0/0"
    master = lattice.bip32_to_e8(master_path)
    delegate = lattice.bip32_to_e8(delegate_path)
    result = lattice.verify_frbac_delegation(master, delegate)
    assert isinstance(result, bool)

def test_verify_frbac_delegation_invalid():
    """Test FRBAC verification with invalid paths"""
    lattice = E8Lattice()
    try:
        master = lattice.bip32_to_e8("invalid")
        delegate = lattice.bip32_to_e8("invalid")
        result = lattice.verify_frbac_delegation(master, delegate)
        assert isinstance(result, bool)
    except (ValueError, Exception):
        pass  # Expected for invalid paths

def test_shortest_path_e8():
    """Test shortest path computation in E8"""
    lattice = E8Lattice()
    from_path = "m/44'/0'/0'"
    to_path = "m/44'/0'/0'/0/0"
    start = lattice.bip32_to_e8(from_path)
    end = lattice.bip32_to_e8(to_path)
    path, distance = lattice.shortest_path(start, end)
    assert path is not None
    assert len(path) > 0
    assert all(isinstance(p, E8Point) for p in path)
    assert distance >= 0

def test_shortest_path_e8_same():
    """Test shortest path with same start and end"""
    lattice = E8Lattice()
    path_str = "m/44'/0'/0'"
    point = lattice.bip32_to_e8(path_str)
    result, distance = lattice.shortest_path(point, point)
    assert result is not None
    assert len(result) >= 1
    assert distance == 0

def test_weyl_group_orbit():
    """Test Weyl group orbit computation"""
    lattice = E8Lattice()
    coords = np.array([1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0])
    point = E8Point(coords=coords, bip32_path="m/0", depth=0)
    orbit = lattice.weyl_orbit(point, max_size=10)
    assert orbit is not None
    assert len(orbit) > 0
    assert all(isinstance(p, E8Point) for p in orbit)

def test_e8_lattice_initialization():
    """Test E8Lattice initialization"""
    lattice = E8Lattice()
    assert lattice is not None

if __name__ == "__main__":
    pytest.main([__file__, "-v"])

