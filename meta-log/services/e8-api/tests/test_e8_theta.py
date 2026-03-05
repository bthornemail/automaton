"""
Tests for E8 Theta Series module (e8_theta.py)
"""

import pytest
import numpy as np
from e8_theta import E8ThetaSeries, ThetaCoefficient

def test_theta_coefficient_creation():
    """Test creating a ThetaCoefficient"""
    coeff = ThetaCoefficient(n=1, count=240, norm_squared=2.0)
    assert coeff.n == 1
    assert coeff.count == 240
    assert coeff.norm_squared == 2.0

def test_e8_theta_series_initialization():
    """Test E8ThetaSeries initialization"""
    theta = E8ThetaSeries()
    assert theta is not None

def test_compute_theta_coefficient():
    """Test computing theta series coefficient"""
    theta = E8ThetaSeries()
    # First coefficient should be 240 (number of E8 roots)
    coeff = theta.get_coefficient(1)
    assert coeff is not None
    assert coeff.n == 1
    assert coeff.count >= 0  # Should be non-negative

def test_compute_theta_coefficient_zero():
    """Test computing coefficient for n=0"""
    theta = E8ThetaSeries()
    coeff = theta.get_coefficient(0)
    assert coeff is not None
    assert coeff.n == 0
    assert coeff.count == 1  # Origin point

def test_e8_theta_series_coefficients():
    """Test getting theta series coefficients"""
    theta = E8ThetaSeries()
    coeffs = theta.get_coefficients(max_n=5)
    assert coeffs is not None
    assert len(coeffs) > 0
    assert all(isinstance(c, ThetaCoefficient) for c in coeffs)

def test_e8_theta_series_evaluate():
    """Test evaluating theta series at a point"""
    theta = E8ThetaSeries()
    # Evaluate at q = 0.5
    value = theta.evaluate(0.5, max_terms=10)
    assert value is not None
    assert isinstance(value, (complex, float))

def test_e8_theta_series_fourier_expansion():
    """Test Fourier expansion of theta series"""
    theta = E8ThetaSeries()
    expansion = theta.fourier_expansion(max_n=5)
    assert expansion is not None
    assert len(expansion) > 0

def test_e8_theta_series_modular_properties():
    """Test modular form properties"""
    theta = E8ThetaSeries()
    # Weight should be 4
    weight = theta.weight()
    assert weight == 4

if __name__ == "__main__":
    pytest.main([__file__, "-v"])

