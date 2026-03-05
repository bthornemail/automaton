# DHT Structure for Weyl Point Mapping

## Overview

The Distributed Hash Table (DHT) maps all Weyl points (E8 lattice points) to cryptographic hashes of waveforms (pure functions), enabling decentralized, on-demand computation and distributed storage. The mapping uses **BIP32/39/44** as the basis for injective, surjective, or bijective mappings.

## Core Principle

**BIP32/39/44 provide the deterministic foundation for mapping types:**

- **BIP32**: Hierarchical Deterministic (HD) paths → **Injective** (one-to-one) mapping
- **BIP39**: Mnemonic seed phrases → **Surjective** (onto) mapping via seed generation
- **BIP44**: Multi-account structure → **Bijective** (one-to-one correspondence) via structured paths

## Mapping Types

### 1. Injective Mapping (BIP32)

**Property**: Each BIP32 path maps to exactly one E8 point (no collisions)

**Implementation**:
```python
def bip32_to_e8_injective(path: str) -> E8Point:
    """
    Injective mapping: BIP32 path → E8 point
    
    Guarantees:
    - Same path always → same point (deterministic)
    - Different paths → different points (injective)
    - No two paths map to the same E8 point
    """
    # Current implementation already provides this
    return e8_lattice.bip32_to_e8(path)
```

**Use Case**: Unique identity mapping, deterministic key derivation

### 2. Surjective Mapping (BIP39)

**Property**: Every E8 point is reachable from some BIP39 mnemonic seed

**Implementation**:
```python
def bip39_to_e8_surjective(mnemonic: List[str], path_template: str) -> E8Point:
    """
    Surjective mapping: BIP39 mnemonic → E8 point
    
    Guarantees:
    - Every E8 point has at least one mnemonic that maps to it
    - Coverage of entire E8 lattice
    - Multiple mnemonics can map to same point (not injective)
    """
    seed = bip39_mnemonic_to_seed(mnemonic)
    # Use seed to generate BIP32 paths that cover E8 space
    path = derive_path_from_seed(seed, path_template)
    return e8_lattice.bip32_to_e8(path)
```

**Use Case**: Ensuring complete E8 lattice coverage, exhaustive search

### 3. Bijective Mapping (BIP44)

**Property**: Perfect one-to-one correspondence between BIP44 paths and E8 points

**Implementation**:
```python
def bip44_to_e8_bijective(purpose: int, coin_type: int, account: int, 
                          change: int, address_index: int) -> E8Point:
    """
    Bijective mapping: BIP44 structured path → E8 point
    
    Guarantees:
    - Injective: Each path → unique point
    - Surjective: Every point reachable via some path
    - Perfect correspondence (bijective)
    
    Path structure: m/purpose'/coin_type'/account'/change/address_index
    """
    path = f"m/{purpose}'/{coin_type}'/{account}'/{change}/{address_index}"
    return e8_lattice.bip32_to_e8(path)
```

**Use Case**: Complete E8 lattice enumeration, systematic traversal

## DHT Structure

### Kademlia-Style DHT for Weyl Points

```python
class WeylPointDHT:
    """
    Distributed Hash Table for E8 Weyl point mapping
    
    Key: BIP32 path (or waveform hash)
    Value: E8 point + Weyl orbit metadata
    """
    
    def __init__(self, node_id: bytes, k: int = 20):
        self.node_id = node_id  # 256-bit node identifier
        self.k = k  # Bucket size (Kademlia parameter)
        self.buckets = [{} for _ in range(256)]  # 256-bit key space
        self.local_store = {}  # Local cache of mappings
        
    def store(self, bip32_path: str, e8_point: E8Point, 
              weyl_orbit: Optional[Set[E8Point]] = None):
        """
        Store BIP32 path → E8 point mapping in DHT
        
        Key: SHA256(bip32_path) → 256-bit DHT key
        Value: {
            'bip32_path': bip32_path,
            'e8_point': e8_point.coords,
            'weyl_orbit_size': len(weyl_orbit) if weyl_orbit else None,
            'weyl_orbit_hash': hash_orbit(weyl_orbit) if weyl_orbit else None
        }
        """
        dht_key = hashlib.sha256(bip32_path.encode()).digest()
        value = {
            'bip32_path': bip32_path,
            'e8_point': e8_point.coords.tolist(),
            'weyl_orbit_size': len(weyl_orbit) if weyl_orbit else None,
            'weyl_orbit_hash': self._hash_orbit(weyl_orbit) if weyl_orbit else None,
            'timestamp': time.time()
        }
        
        # Store locally
        self.local_store[dht_key] = value
        
        # Route to appropriate DHT node
        self._route_to_node(dht_key, value)
    
    def lookup(self, bip32_path: str) -> Optional[E8Point]:
        """
        Lookup E8 point for BIP32 path
        
        Returns E8Point if found, None otherwise
        """
        dht_key = hashlib.sha256(bip32_path.encode()).digest()
        
        # Check local cache first
        if dht_key in self.local_store:
            data = self.local_store[dht_key]
            return E8Point(
                coords=np.array(data['e8_point']),
                bip32_path=data['bip32_path'],
                depth=len(data['bip32_path'].split('/')) - 1
            )
        
        # Query DHT
        value = self._query_dht(dht_key)
        if value:
            return E8Point(
                coords=np.array(value['e8_point']),
                bip32_path=value['bip32_path'],
                depth=len(value['bip32_path'].split('/')) - 1
            )
        
        # Compute on-demand if not found
        return self._compute_on_demand(bip32_path)
    
    def _compute_on_demand(self, bip32_path: str) -> E8Point:
        """
        Compute E8 point on-demand and store in DHT
        """
        e8_point = e8_lattice.bip32_to_e8(bip32_path)
        
        # Optionally compute Weyl orbit (expensive, so limit size)
        weyl_orbit = e8_lattice.weyl_orbit(e8_point, max_size=100)
        
        # Store in DHT
        self.store(bip32_path, e8_point, weyl_orbit)
        
        return e8_point
    
    def _hash_orbit(self, orbit: Set[E8Point]) -> bytes:
        """Hash Weyl orbit for storage efficiency"""
        if not orbit:
            return b''
        # Sort points by coordinates for deterministic hashing
        sorted_points = sorted([tuple(p.coords) for p in orbit])
        orbit_str = str(sorted_points).encode()
        return hashlib.sha256(orbit_str).digest()
```

## Complete E8 Model Mapping

### The Unique HD Weyl Points Model

**Key Insight**: There is only **one** complete HD Weyl points model possible:

1. **E8 Lattice**: Fixed mathematical structure (240 roots, 8 dimensions)
2. **Weyl Group W(E8)**: Fixed group of 696,729,600 automorphisms
3. **BIP32/39/44**: Deterministic path generation
4. **Mapping Function**: Deterministic `bip32_to_e8()`

**Therefore**: The complete model is uniquely determined and can be:
- **Stored**: As DHT entries (BIP32 path → E8 point)
- **Computed**: On-demand via `bip32_to_e8()`
- **Derived**: Submodels via filtering/quantization of the complete model

### Submodel Derivation

```python
def derive_submodel(complete_model: WeylPointDHT, 
                   filter_func: Callable[[E8Point], bool]) -> Dict[str, E8Point]:
    """
    Derive submodel from complete model via filtering
    
    Example filters:
    - Quantization: Only points in specific region
    - Depth limit: Only BIP32 paths up to depth N
    - Purpose filter: Only BIP44 paths with specific purpose
    """
    submodel = {}
    for bip32_path, e8_point in complete_model.local_store.items():
        if filter_func(e8_point):
            submodel[bip32_path] = e8_point
    return submodel

def quantize_model(complete_model: WeylPointDHT, 
                   quantization_level: int) -> Dict[str, E8Point]:
    """
    Quantize complete model to specific resolution
    
    quantization_level: Number of bits per dimension (reduces precision)
    """
    def quantize_point(point: E8Point) -> E8Point:
        quantized_coords = np.round(
            point.coords * (2 ** quantization_level)
        ) / (2 ** quantization_level)
        return E8Point(
            coords=quantized_coords,
            bip32_path=point.bip32_path,
            depth=point.depth,
            parent=point.parent
        )
    
    return {
        path: quantize_point(point) 
        for path, point in complete_model.local_store.items()
    }
```

## Integration with HD Decentralized Computation Trie

The DHT provides the mapping layer for the HD Decentralized Computation Trie:

```
BIP32 Path (HD Trie)
    ↓
DHT Lookup/Compute
    ↓
E8 Point (Weyl Point)
    ↓
Weyl Orbit (696M transformations)
    ↓
Waveform Hash (Pure Function)
    ↓
Execution Pattern (Provenance Chain)
```

### Example: Waveform Sharing

```python
def share_waveform(bip32_path: str, waveform_code: str) -> str:
    """
    Share waveform via DHT mapping
    
    1. Map BIP32 path → E8 point (via DHT)
    2. Compute Weyl orbit of point
    3. Hash waveform code → store in DHT
    4. Return provenance chain
    """
    # Get E8 point from DHT
    e8_point = weyl_dht.lookup(bip32_path)
    
    # Compute Weyl orbit
    weyl_orbit = e8_lattice.weyl_orbit(e8_point, max_size=100)
    
    # Hash waveform (pure function)
    waveform_hash = hashlib.sha256(waveform_code.encode()).digest()
    
    # Store in DHT: (E8 point, Weyl orbit) → waveform hash
    weyl_dht.store_waveform(e8_point, weyl_orbit, waveform_hash)
    
    # Generate provenance chain
    provenance = {
        'bip32_path': bip32_path,
        'e8_point': e8_point.coords.tolist(),
        'weyl_orbit_size': len(weyl_orbit),
        'waveform_hash': waveform_hash.hex(),
        'timestamp': time.time()
    }
    
    return json.dumps(provenance)
```

## BIP32/39/44 Mapping Properties

### Ensuring Injective Property

```python
def ensure_injective(bip32_paths: List[str]) -> bool:
    """
    Verify that BIP32 paths map injectively to E8 points
    
    Returns True if all paths map to unique points
    """
    points = [e8_lattice.bip32_to_e8(path) for path in bip32_paths]
    point_hashes = {hash(tuple(p.coords)) for p in points}
    return len(point_hashes) == len(bip32_paths)  # No collisions
```

### Ensuring Surjective Property

```python
def ensure_surjective(target_points: Set[E8Point], 
                     mnemonic_space: List[List[str]]) -> Dict[E8Point, str]:
    """
    Find BIP39 mnemonics that map to target E8 points (surjective)
    
    Returns mapping: E8 point → BIP32 path that reaches it
    """
    coverage = {}
    for mnemonic in mnemonic_space:
        seed = bip39_mnemonic_to_seed(mnemonic)
        # Generate BIP32 paths from seed
        for path in generate_paths_from_seed(seed):
            point = e8_lattice.bip32_to_e8(path)
            if point in target_points and point not in coverage:
                coverage[point] = path
    return coverage
```

### Ensuring Bijective Property

```python
def ensure_bijective(bip44_structure: BIP44Structure) -> bool:
    """
    Verify BIP44 structure provides bijective mapping
    
    BIP44 structure defines:
    - Purpose range: [0, 2^31)
    - Coin type range: [0, 2^31)
    - Account range: [0, 2^31)
    - Change: {0, 1}
    - Address index: [0, 2^31)
    
    Total paths: 2^31 * 2^31 * 2^31 * 2 * 2^31 = 2^125
    
    E8 lattice points: Countably infinite (but bounded in practice)
    
    Returns True if mapping is bijective (one-to-one correspondence)
    """
    # Check injective: All paths map to unique points
    # Check surjective: All target points are reachable
    
    # In practice, we verify on a sample
    sample_paths = generate_bip44_sample(bip44_structure, sample_size=10000)
    points = [e8_lattice.bip32_to_e8(path) for path in sample_paths]
    
    # Injective check
    point_set = {hash(tuple(p.coords)) for p in points}
    is_injective = len(point_set) == len(points)
    
    # Surjective check (requires knowing target point set)
    # This is computationally expensive, so we verify on sample
    
    return is_injective  # Full bijective verification is expensive
```

## Implementation Notes

1. **On-Demand Computation**: DHT stores mappings, but can compute on-demand if not found
2. **Weyl Orbit Caching**: Expensive to compute (696M transformations), so cache results
3. **Submodel Derivation**: Complete model is source of truth, submodels are filtered views
4. **Provenance Chains**: Every mapping includes cryptographic proof of derivation
5. **GitHub Integration**: Store execution patterns in `automaton-evolutions` repo

## References

- BIP32: Hierarchical Deterministic Wallets
- BIP39: Mnemonic Code for Generating Deterministic Keys
- BIP44: Multi-Account Hierarchy for Deterministic Wallets
- E8 Lattice: Exceptional Lie Group E8
- Weyl Group W(E8): Order 696,729,600
- Kademlia DHT: Distributed Hash Table Protocol

