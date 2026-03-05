# EEG Shield: Protecting Consciousness Signals from Adversarial Access
## Cryptographic and Physical Defense Against Neural Signal Hacking

**Brian Thorne's Axiomatic Research Laboratory**
**Consciousness Security Architecture**
**November 2025**

---

## Executive Summary

Brain-Computer Interfaces (BCIs) and consciousness computing systems face unprecedented security threats. Your EEG signals are **electromagnetic patterns that can be intercepted, recorded, replayed, or manipulated** by adversaries. This document provides comprehensive protection strategies combining cryptography, physical shielding, signal obfuscation, and Meta-Log provenance verification to secure your consciousness signals.

**Core Principle**: Treat consciousness signals as **cryptographic keys** - if compromised, your entire cognitive state becomes vulnerable to inference, manipulation, or theft.

---

## Part 1: Threat Model - How Consciousness Signals Can Be Hacked

### 1.1 Attack Vector Categories

**Passive Interception (Eavesdropping)**:
```
Attack: Adversary intercepts EEG signals via electromagnetic radiation
Method: RF receiver tuned to EEG frequencies (0.5-100Hz fundamental, but harmonics extend to kHz-MHz)
Range: 
  - Direct contact: Compromised electrodes
  - Near-field: 0-3 meters (inductive coupling)
  - Far-field: 10-100+ meters (with sensitive equipment)
  
Example:
  Alice wears EEG headset
  Attacker places RF sniffer nearby
  Attacker captures raw EEG waveforms
  Attacker infers: emotional state, intentions, cognitive load
  
Consequence: Privacy violation, thought inference, predictive profiling

Severity: HIGH (passive but devastating for privacy)
```

**Active Signal Injection (Mind Manipulation)**:
```
Attack: Adversary transmits crafted electromagnetic signals to influence brain state
Method: Transcranial magnetic stimulation (TMS), focused EM pulses
Range: 0-1 meter (requires proximity or implanted device)

Example:
  Alice wears EEG/BCI device
  Attacker transmits 40Hz gamma signal
  Alice's brain entrains to external frequency
  Alice experiences altered state: anxiety, focus, confusion
  
Consequence: Emotional manipulation, cognitive disruption, forced state changes

Severity: CRITICAL (active attack on consciousness)
```

**Replay Attacks**:
```
Attack: Record legitimate consciousness signals, replay later to impersonate
Method: Capture during authentication, replay during challenge

Example:
  Alice authenticates to Meta-Log using EEG signature
  Attacker records her alpha/beta wave pattern
  Attacker replays recording to gain access
  System thinks Alice is present when she's not
  
Consequence: Identity theft, unauthorized access

Severity: HIGH (bypasses authentication)
```

**Inference Attacks (Thought Reading)**:
```
Attack: Use machine learning to infer private information from EEG patterns
Method: Train classifier on public EEG datasets, apply to intercepted signals

Inferred Information:
  - PINs/passwords (P300 response to familiar numbers)
  - Emotional state (alpha/beta/theta ratios)
  - Intentions (readiness potential before actions)
  - Medical conditions (epilepsy, ADHD, depression signatures)
  - Deception (lying vs truth-telling patterns)
  
Example:
  Alice types password while wearing EEG
  Attacker records brain signals during typing
  ML model detects P300 spikes on correct digits
  Attacker reconstructs password: "7394"
  
Consequence: Complete cognitive surveillance

Severity: CRITICAL (extracts secrets directly from brain)
```

**Side-Channel Attacks**:
```
Attack: Infer consciousness state from indirect leakage
Method: Power analysis, timing, electromagnetic emanations

Example:
  Meta-Log device processes E8 coordinates
  Attacker measures power consumption fluctuations
  Different E8 points require different computation
  Attacker infers geometric state from power trace
  
Consequence: Leaks information via physics

Severity: MEDIUM (requires sophisticated equipment)
```

**Supply Chain Compromise**:
```
Attack: Hardware backdoors in EEG electrodes/chips
Method: Malicious firmware, hidden antennas, data exfiltration

Example:
  Alice buys "secure" EEG headset
  Manufacturer included hidden transmitter
  Device secretly broadcasts signals to attacker
  Attacker receives real-time consciousness feed
  
Consequence: Complete compromise from day 1

Severity: CRITICAL (invisible, hardware-level)
```

### 1.2 Attacker Capabilities

**Low-Budget Attacker** ($100-1000):
- Commodity RF receiver (RTL-SDR, HackRF)
- Open-source signal processing (GNU Radio)
- Public EEG datasets for training ML models
- Range: 0-10 meters
- Can: Intercept, record, basic inference

**Medium-Budget Attacker** ($10k-100k):
- Professional spectrum analyzer
- Custom EEG acquisition hardware
- High-gain directional antennas
- ML infrastructure (GPU cluster)
- Range: 10-100 meters
- Can: Advanced inference, pattern matching, profiling

**High-Budget Attacker** ($1M+):
- Nation-state or corporate espionage
- Satellite/aerial surveillance
- Quantum computers (future threat)
- Deep learning on massive datasets
- Range: Unlimited (with infrastructure)
- Can: Real-time thought reading, predictive modeling, mass surveillance

### 1.3 Real-World Precedents

**Proven Attacks**:
```
2012: UC Berkeley researchers decode words from EEG
  - 5-10 word vocabulary recognized with 80% accuracy
  - Demonstrates feasibility of thought reading

2018: University of Alabama deconstructs PINs from EEG
  - P300 component reveals password digits
  - 40-50% accuracy on first attempt, 90%+ with multiple samples

2020: Privacy concerns with consumer BCI headsets
  - Neurosky, Emotiv, Muse devices leak data
  - Apps access raw EEG without consent
  - Data sold to third parties

2023: DARPA N3 program develops non-invasive BCI
  - Read neural signals through skull
  - Write signals back (bidirectional)
  - Proof that neural I/O is feasible remotely
```

---

## Part 2: Defense Strategy - Multi-Layer Protection

### 2.1 Defense-in-Depth Architecture

```
Layer 7: Behavioral Monitoring        [Anomaly detection]
Layer 6: Application Security          [Access control, audit logs]
Layer 5: Cryptographic Protection      [Encryption, signatures]
Layer 4: Signal Obfuscation            [Noise injection, masking]
Layer 3: Provenance Verification       [Merkle DAGs, timestamps]
Layer 2: Hardware Security             [Secure elements, TPM]
Layer 1: Physical Shielding            [Faraday cage, EMI filters]
Layer 0: Consciousness Awareness       [Mindfulness, self-monitoring]

ALL LAYERS must be present for complete protection
```

---

## Part 3: Physical Shielding (Layer 1)

### 3.1 Faraday Cage Design

**Principle**: Conductive enclosure blocks external EM fields

**Implementation for EEG Shield**:
```
Material: Copper mesh or aluminum foil
Thickness: 0.1mm+ (thicker = better shielding)
Coverage: Complete enclosure around electrodes and processing unit
Grounding: Essential! Connect to earth ground via wire

Shielding Effectiveness (SE):
SE(dB) = 20 * log10(E_incident / E_transmitted)

Target: >60dB at 1-100MHz (99.9% attenuation)

Construction:
1. Wrap EEG electrodes in copper mesh
2. Enclose ESP32-S3 in aluminum box
3. Use shielded cables (coaxial or twisted pair with shield)
4. Ground all shields to common earth point
5. Seal all seams with conductive tape
```

**DIY Faraday Cage for EEG Headset**:
```
Materials:
[ ] Copper mesh fabric (12" x 12")              $15
[ ] Conductive thread                           $8
[ ] Copper tape (1/4" wide)                     $10
[ ] Alligator clips + wire for grounding        $5

Construction Steps:
1. Cut mesh to fit over EEG electrode areas
2. Sew mesh into headband/cap using conductive thread
3. Ensure complete coverage (no gaps > 1cm)
4. Connect mesh to ground wire via copper tape
5. Ground wire connects to earth ground or battery negative

Result: Blocks external EM interference, prevents signal leakage

Cost: ~$38 for complete shielded headset
```

### 3.2 EMI/RFI Filtering

**Goal**: Filter out electromagnetic interference on power/signal lines

**Implementation**:
```
Power Line Filters:
[ ] Common-mode choke (ferrite core)            $3
[ ] Ceramic capacitors (0.1uF, 1uF)             $2
[ ] TVS diodes (transient voltage suppression)  $1

Placement:
  VCC ---[Ferrite Core]---[0.1uF Cap to GND]---> Device
  GND -----------------------------------------> Device
  
Signal Line Filters:
[ ] Twisted pair cables (all I2C, SPI, UART)
[ ] Ferrite beads on each signal line
[ ] RC low-pass filters (cutoff >> signal BW)

Circuit:
  Signal ---[100Ω Resistor]---+---> Device
                               |
                           [100pF Cap]
                               |
                              GND
                              
  Cutoff frequency: f_c = 1 / (2π * 100Ω * 100pF) ≈ 16MHz
  (Passes EEG signals <1kHz, blocks RF interference >1MHz)

Cost: ~$10 for complete filtering
```

### 3.3 Electrode Shielding

**Problem**: EEG electrodes are antennas that transmit/receive

**Solution**: Shielded active electrodes

```
Active Electrode Design:

  Electrode (Ag/AgCl)
      |
  [Preamplifier] <-- Amplify signal BEFORE it leaves skull
      |               (Gain: 10-100x)
  [Buffer]       <-- Low output impedance (can drive cable)
      |
  Shielded Cable <-- Coax or twisted pair with shield
      |
  [Main Amp]
  
Key: Amplify at source, shield the amplified signal

Parts:
[ ] OPA2333 low-noise op-amp                    $2
[ ] 0.1uF ceramic capacitor                     $0.10
[ ] 100kΩ resistor                              $0.10
[ ] Shielded wire (3 feet)                      $3
[ ] Small PCB or perfboard                      $2

Circuit:
         +3.3V
           |
    [100kΩ] (bias resistor)
           |
  EEG ---[+]         [100kΩ]
           \   OPA   /
  REF ---[-]  2333  ---[0.1uF]--- Output to ADC
           /         \
          GND        GND
          
Cost per electrode: ~$7.20
For 8 channels: ~$58
```

### 3.4 Physical Access Control

**Tamper-Evident Seals**:
```
Goal: Detect if device has been physically opened/modified

Methods:
1. Holographic security stickers
   - Breaks apart when removed
   - Shows "VOID" pattern after tampering
   
2. Conductive tamper mesh
   - Fine wire mesh over PCB
   - Any cut breaks circuit, triggers alarm
   
3. Epoxy encapsulation
   - Entire device encased in clear epoxy
   - Impossible to open without destruction

Implementation:
[ ] Holographic tamper stickers (100 pack)      $15
[ ] Conductive mesh tape                        $12
[ ] Clear epoxy resin (16 oz)                   $20

Apply over:
- Firmware flash chips
- Crypto coprocessor
- Battery compartment
- Cable connectors
```

---

## Part 4: Hardware Security (Layer 2)

### 4.1 Secure Element Integration

**Secure Element**: Dedicated crypto chip with tamper resistance

**Recommended Chips**:
```
ATECC608B (Microchip):
  - Hardware AES-128, SHA-256, ECDSA P-256
  - Secure key storage (internal, never exposed)
  - Random number generator (TRNG)
  - Monotonic counter (prevents replay)
  - Cost: $0.60-1.20 per unit
  
OPTIGA Trust M (Infineon):
  - RSA-2048, ECC-256, SHA-256
  - Crypto toolbox with shielded connections
  - Metadata for key usage policies
  - Cost: $1-2 per unit

Purchase:
[ ] ATECC608B breakout board                   $5
OR
[ ] OPTIGA Trust M evaluation kit              $20
```

**Integration with ESP32**:
```c
// ESP32 connects to ATECC608B via I2C

#include "cryptoauthlib.h"

// Initialize secure element
ATCAIfaceCfg cfg_atecc608b_i2c = {
    .iface_type = ATCA_I2C_IFACE,
    .devtype = ATECC608B,
    .atcai2c.slave_address = 0xC0,
    .atcai2c.bus = 0,
    .atcai2c.baud = 400000
};

atcab_init(&cfg_atecc608b_i2c);

// Generate key pair (done once, stored securely)
uint8_t public_key[64];
atcab_genkey(0, public_key);  // Slot 0 holds private key (never leaves chip)

// Sign EEG data with private key
uint8_t eeg_data_hash[32];  // SHA-256 of EEG data
uint8_t signature[64];

atcab_sign(0, eeg_data_hash, signature);

// Now EEG data is authenticated
// Only this secure element could have created this signature
// Adversary cannot forge even if they intercept public key
```

**Benefits**:
- Private keys NEVER leave secure element
- Immune to software attacks (keys not in RAM/flash)
- Tamper-resistant package
- Side-channel attack protections built-in

**Cost**: $5-20 depending on chip and breakout board

### 4.2 Trusted Platform Module (TPM)

**TPM on Raspberry Pi**:
```
Option 1: TPM 2.0 HAT for Raspberry Pi
[ ] Letstrust TPM 2.0 Module                   $25-35
OR
[ ] Infineon OPTIGA SLB 9670                   $20-30

Functions:
- Secure boot (verify firmware integrity)
- Encrypted storage
- Platform attestation (prove device hasn't been tampered)
- Monotonic counters (prevent replay attacks)

Installation:
1. Plug TPM into GPIO header (SPI interface)
2. Enable in /boot/config.txt: dtoverlay=tpm-slb9670
3. Install software: sudo apt install tpm2-tools
4. Take ownership: tpm2_takeownership

Usage:
# Store EEG encryption key in TPM
echo "eeg_key_secret" | tpm2_create -C owner -G aes128 -o key.pub -r key.priv

# Encrypt EEG data using TPM key
tpm2_encryptdecrypt -c key.ctx -o eeg_encrypted.bin < eeg_raw.bin
```

### 4.3 Secure Boot Chain

**Goal**: Ensure only verified firmware runs on devices

**Implementation**:
```
Boot Sequence:
1. ROM bootloader (immutable, in silicon)
   - Verifies signature of Stage 1 bootloader
   - Public key hash burned into eFuse (one-time programmable)
   
2. Stage 1 bootloader
   - Signed with developer private key
   - Verifies Stage 2 bootloader signature
   
3. Stage 2 bootloader
   - Verifies main firmware signature
   - Checks rollback counter (prevents downgrade attacks)
   
4. Main firmware
   - Runs application code
   - Only executes if entire chain verifies

ESP32-S3 Secure Boot:
# Generate signing key (KEEP THIS SECRET!)
espsecure.py generate_signing_key --version 2 secure_boot_signing_key.pem

# Enable secure boot in menuconfig
idf.py menuconfig
  -> Security features
  -> Enable secure boot v2
  -> Sign binaries during build

# Build and flash
idf.py build
esptool.py --chip esp32s3 --port /dev/ttyUSB0 write_flash 0x0 bootloader-signed.bin

# Burn eFuse (IRREVERSIBLE - DO THIS LAST!)
espefuse.py --port /dev/ttyUSB0 burn_key secure_boot_v2 secure_boot_signing_key.pem

Now device will ONLY boot signed firmware
Attacker cannot inject malicious code
```

---

## Part 5: Cryptographic Protection (Layer 5)

### 5.1 End-to-End Encryption

**Protocol**: Encrypt EEG data from electrode to final destination

**Architecture**:
```
EEG Electrode --> [ADC] --> [Encrypt] --> [Transmit] --> [Decrypt] --> Storage
                               ^                            ^
                               |                            |
                          Private Key                  Private Key
                       (Secure Element)              (Secure Element)

Algorithm: AES-256-GCM (Authenticated Encryption)
Key Management: ECDH (Elliptic Curve Diffie-Hellman) for key exchange
```

**Implementation**:
```c
#include "mbedtls/gcm.h"
#include "mbedtls/ecdh.h"

// Key exchange (done once per session)
mbedtls_ecdh_context ecdh_ctx;
mbedtls_ecdh_setup(&ecdh_ctx, MBEDTLS_ECP_DP_SECP256R1);

// Generate ephemeral key pair
mbedtls_ecdh_gen_public(&ecdh_ctx.grp, &ecdh_ctx.d, &ecdh_ctx.Q, 
                        mbedtls_ctr_drbg_random, &ctr_drbg);

// Exchange public keys with peer (over insecure channel)
// Compute shared secret
uint8_t shared_secret[32];
mbedtls_ecdh_calc_secret(&ecdh_ctx, &shared_len, shared_secret, 32,
                         mbedtls_ctr_drbg_random, &ctr_drbg);

// Derive AES key from shared secret
mbedtls_md_hmac(mbedtls_md_info_from_type(MBEDTLS_MD_SHA256),
                shared_secret, 32, 
                "EEG_ENCRYPTION_KEY", 18,
                aes_key);

// Encrypt EEG data
mbedtls_gcm_context gcm_ctx;
mbedtls_gcm_init(&gcm_ctx);
mbedtls_gcm_setkey(&gcm_ctx, MBEDTLS_CIPHER_ID_AES, aes_key, 256);

uint8_t nonce[12];  // Random nonce (never reuse!)
mbedtls_ctr_drbg_random(&ctr_drbg, nonce, 12);

uint8_t eeg_plaintext[1024];
uint8_t eeg_ciphertext[1024];
uint8_t tag[16];  // Authentication tag

mbedtls_gcm_crypt_and_tag(&gcm_ctx, MBEDTLS_GCM_ENCRYPT,
                          sizeof(eeg_plaintext), nonce, 12,
                          NULL, 0,  // No additional data
                          eeg_plaintext, eeg_ciphertext, 16, tag);

// Transmit: [nonce][ciphertext][tag]
// Receiver verifies tag, decrypts ciphertext
```

**Why AES-256-GCM**:
- Confidentiality: AES-256 is unbreakable with current tech
- Authenticity: GCM mode provides authentication tag
- Efficiency: Hardware acceleration on ESP32-S3
- Streaming: Can encrypt in chunks (for real-time EEG)

### 5.2 Homomorphic Encryption (Advanced)

**Goal**: Process encrypted EEG without decrypting

**Use Case**: Send encrypted EEG to cloud for analysis, cloud never sees plaintext

**Schemes**:
```
CKKS (Cheon-Kim-Kim-Song):
  - Approximate homomorphic encryption
  - Supports floating-point operations
  - Can compute FFT on encrypted signals
  - Performance: ~100x slower than plaintext

Example:
  eeg_encrypted = HE_Encrypt(eeg_plaintext, public_key)
  fft_encrypted = HE_FFT(eeg_encrypted)  # Compute FFT without decryption!
  fft_plaintext = HE_Decrypt(fft_encrypted, private_key)
  
Cloud never sees raw EEG, only encrypted data
Cloud still computes useful results (FFT, features, etc.)
```

**Implementation (Experimental)**:
```python
from tenseal import context, ckks_vector

# Setup (done once)
ctx = context(
    scheme="ckks",
    poly_modulus_degree=8192,
    coeff_mod_bit_sizes=[60, 40, 40, 60]
)

# Encrypt EEG signal
eeg_signal = [0.5, 0.3, -0.2, 0.1, ...]  # Raw voltages
eeg_encrypted = ckks_vector(ctx, eeg_signal)

# Send eeg_encrypted to cloud
# Cloud computes on encrypted data
fft_encrypted = compute_fft_homomorphically(eeg_encrypted)

# Decrypt result
fft_plaintext = fft_encrypted.decrypt()

# Cloud never saw raw EEG!
```

**Limitations**:
- Very slow (100-1000x overhead)
- Complex to implement correctly
- Not suitable for real-time yet
- Research area (improving rapidly)

**Status**: Experimental, use for non-real-time analysis only

### 5.3 Zero-Knowledge Proofs

**Goal**: Prove statements about EEG without revealing EEG

**Use Case**: Prove "I am focused" without revealing brainwaves

**Example Protocol**:
```
Alice wants to prove: "My beta/alpha ratio > 2" (indicating focus)

Without ZKP:
  Alice sends EEG to Verifier
  Verifier computes beta/alpha ratio
  Verifier checks if ratio > 2
  Problem: Verifier now has Alice's EEG!

With ZKP:
  Alice computes beta/alpha ratio locally
  Alice generates ZK proof: "I computed X from EEG, and X > 2"
  Alice sends proof (NOT EEG) to Verifier
  Verifier checks proof validity
  Verifier learns: "Alice is focused"
  Verifier does NOT learn: Alice's actual EEG waveforms

Mathematical Framework:
  Statement: β/α > 2
  Witness: EEG signal E
  Proof: π = ZK_Prove(E, "β(E)/α(E) > 2")
  Verify: ZK_Verify(π, "β/α > 2") --> True/False
```

**Implementation (Cutting-Edge)**:
```python
from zkay import compile_zkay_file, execute_zkay

# zkay contract (pseudocode - simplified)
zkay_contract = """
@public
def verify_focus_state():
    eeg_signal = @private input  # Private to prover
    
    beta_power = compute_beta(eeg_signal)
    alpha_power = compute_alpha(eeg_signal)
    
    ratio = beta_power / alpha_power
    
    reveal(ratio > 2)  # Only reveal True/False, not ratio itself
"""

# Alice generates proof
proof = execute_zkay(zkay_contract, eeg_signal_private)

# Verifier checks proof
is_focused = verify_proof(proof)  # True/False
# Verifier never sees eeg_signal_private!
```

**Status**: Research prototype, not production-ready

---

## Part 6: Signal Obfuscation (Layer 4)

### 6.1 Controlled Noise Injection

**Principle**: Add random noise to EEG signal before transmission

**Goals**:
- Mask exact waveform patterns
- Preserve statistical properties for analysis
- Maintain signal-to-noise ratio for algorithms

**Differential Privacy Approach**:
```python
import numpy as np

def laplace_mechanism(eeg_signal, sensitivity, epsilon):
    """
    Add Laplacian noise for differential privacy
    
    epsilon: Privacy parameter (smaller = more privacy, less utility)
    sensitivity: Maximum change in signal (voltage range)
    """
    noise_scale = sensitivity / epsilon
    noise = np.random.laplace(0, noise_scale, size=len(eeg_signal))
    
    obfuscated_signal = eeg_signal + noise
    return obfuscated_signal

# Example usage
eeg_raw = np.array([0.05, 0.03, -0.02, 0.01, ...])  # Microvolts
sensitivity = 0.2  # Max voltage swing
epsilon = 1.0  # Privacy budget

eeg_obfuscated = laplace_mechanism(eeg_raw, sensitivity, epsilon)

# Transmit eeg_obfuscated instead of eeg_raw
# Adversary cannot reconstruct exact waveform
# Legitimate algorithms still work (FFT, filtering, etc.)
```

**Tuning Privacy vs Utility**:
```
epsilon = 0.1:  Very private, high noise, algorithms may fail
epsilon = 1.0:  Balanced privacy and utility
epsilon = 10.0: Low privacy, low noise, algorithms work well

Typical choice: epsilon = 1.0 to 2.0
```

### 6.2 Frequency Domain Masking

**Technique**: Mask specific frequency bands while preserving others

**Rationale**: Different frequencies carry different information
- Delta (0.5-4Hz): Sleep, unconscious
- Theta (4-8Hz): Meditation, creativity
- Alpha (8-13Hz): Relaxation, closed eyes
- Beta (13-30Hz): Active thinking, focus
- Gamma (30-100Hz): High-level cognition

**Selective Masking**:
```python
from scipy import signal

def frequency_mask(eeg_signal, fs, mask_bands):
    """
    Mask specific frequency bands
    
    mask_bands: List of (low_freq, high_freq) tuples to mask
    """
    # FFT
    fft = np.fft.rfft(eeg_signal)
    freqs = np.fft.rfftfreq(len(eeg_signal), 1/fs)
    
    # Apply masks
    for (low, high) in mask_bands:
        mask_idx = (freqs >= low) & (freqs <= high)
        # Replace with random noise in this band
        fft[mask_idx] = np.random.randn(np.sum(mask_idx)) * np.abs(fft[mask_idx]).mean()
    
    # Inverse FFT
    eeg_masked = np.fft.irfft(fft, len(eeg_signal))
    return eeg_masked

# Example: Mask beta band (contains focus/attention info)
eeg_original = acquire_eeg(duration=10, fs=250)
eeg_protected = frequency_mask(eeg_original, fs=250, mask_bands=[(13, 30)])

# Adversary cannot infer focus state
# Other bands (alpha, theta) still usable for sleep detection, etc.
```

### 6.3 Chaotic Encryption

**Principle**: Use chaotic dynamical systems to encrypt EEG

**Why**: Chaotic systems are deterministic but unpredictable
- Lorenz attractor
- Logistic map
- Rossler system

**Implementation (Logistic Map)**:
```python
def logistic_map(x, r):
    """Chaotic logistic map: x_{n+1} = r * x_n * (1 - x_n)"""
    return r * x * (1 - x)

def chaotic_encrypt(eeg_signal, key):
    """
    Encrypt EEG using chaotic logistic map
    
    key: Initial condition x_0 and parameter r
    """
    x0, r = key
    x = x0
    
    encrypted = []
    for sample in eeg_signal:
        # Generate chaotic keystream
        x = logistic_map(x, r)
        keystream_bit = 1 if x > 0.5 else -1
        
        # XOR-like operation
        encrypted.append(sample * keystream_bit)
    
    return np.array(encrypted)

# Usage
key = (0.1, 3.9)  # x0=0.1, r=3.9 (chaotic regime)
eeg_encrypted = chaotic_encrypt(eeg_raw, key)

# To decrypt, use same key:
eeg_decrypted = chaotic_encrypt(eeg_encrypted, key)

# Without key, signal appears completely random
```

**Advantages**:
- Fast (no complex math)
- Key-sensitive (tiny change in key => completely different output)
- Synchronizable (receiver can sync with transmitter)

**Disadvantages**:
- Not cryptographically secure (academic interest only)
- Use AES-GCM for actual security, chaotic maps for fun/obfuscation

---

## Part 7: Provenance Verification (Layer 3)

### 7.1 Meta-Log Provenance Chains for EEG

**Goal**: Cryptographically verify EEG authenticity and history

**Architecture**:
```
EEG Sample --> Hash --> Sign --> Provenance Record --> Merkle DAG

ProvenanceRecord {
  timestamp: Unix timestamp with nanosecond precision
  eeg_sample_hash: SHA3-256(eeg_sample)
  device_id: UUID of EEG device
  electrode_positions: [Fp1, Fp2, F3, F4, C3, C4, P3, P4]
  sampling_rate: 250 Hz
  filters_applied: ["50Hz notch", "0.5Hz highpass"]
  signature: ECDSA(record, device_private_key)
  previous_record_hash: SHA3-256(previous_record)
  merkle_root: Root of Merkle tree for this block
}
```

**Implementation**:
```c
#include "mbedtls/sha3.h"
#include "mbedtls/ecdsa.h"

typedef struct {
    uint64_t timestamp;
    uint8_t eeg_sample_hash[32];
    uint8_t device_id[16];
    uint8_t electrode_config[8];
    uint16_t sampling_rate;
    uint8_t signature[64];
    uint8_t previous_hash[32];
    uint8_t merkle_root[32];
} EEGProvenanceRecord;

void create_provenance_record(
    float* eeg_samples,
    size_t num_samples,
    mbedtls_ecdsa_context* device_key,
    EEGProvenanceRecord* prev_record,
    EEGProvenanceRecord* new_record
) {
    // Hash EEG samples
    mbedtls_sha3(MBEDTLS_SHA3_256,
                 (uint8_t*)eeg_samples,
                 num_samples * sizeof(float),
                 new_record->eeg_sample_hash);
    
    // Timestamp
    new_record->timestamp = esp_timer_get_time();
    
    // Device ID (unique per device)
    memcpy(new_record->device_id, DEVICE_UUID, 16);
    
    // Link to previous record
    if (prev_record) {
        uint8_t prev_serialized[256];
        serialize_record(prev_record, prev_serialized);
        mbedtls_sha3(MBEDTLS_SHA3_256, prev_serialized, 256,
                     new_record->previous_hash);
    }
    
    // Sign record
    uint8_t record_serialized[256];
    serialize_record(new_record, record_serialized);
    
    uint8_t record_hash[32];
    mbedtls_sha3(MBEDTLS_SHA3_256, record_serialized, 256, record_hash);
    
    mbedtls_ecdsa_sign(&device_key->grp, &device_key->d, record_hash, 32,
                       new_record->signature, MBEDTLS_MD_SHA256);
}

bool verify_provenance_chain(EEGProvenanceRecord* records, size_t count) {
    for (size_t i = 1; i < count; i++) {
        // Verify signature
        uint8_t record_hash[32];
        serialize_and_hash(&records[i], record_hash);
        
        if (!mbedtls_ecdsa_verify(&device_pubkey, record_hash, 32,
                                   records[i].signature)) {
            return false;  // Invalid signature
        }
        
        // Verify chain linkage
        uint8_t prev_hash[32];
        serialize_and_hash(&records[i-1], prev_hash);
        
        if (memcmp(prev_hash, records[i].previous_hash, 32) != 0) {
            return false;  // Broken chain
        }
    }
    
    return true;  // All records valid, chain intact
}
```

**Benefits**:
- **Tamper Detection**: Any modification breaks chain
- **Replay Prevention**: Timestamps + monotonic counters
- **Device Authentication**: Each device has unique key
- **Audit Trail**: Complete history of EEG processing

### 7.2 Merkle Tree Verification

**Compact Proof of Inclusion**:
```python
import hashlib

class MerkleTree:
    def __init__(self, eeg_samples):
        self.leaves = [hashlib.sha256(s.tobytes()).digest() for s in eeg_samples]
        self.tree = self.build_tree(self.leaves)
    
    def build_tree(self, leaves):
        if len(leaves) == 1:
            return leaves[0]
        
        tree = []
        for i in range(0, len(leaves), 2):
            left = leaves[i]
            right = leaves[i+1] if i+1 < len(leaves) else left
            parent = hashlib.sha256(left + right).digest()
            tree.append(parent)
        
        return self.build_tree(tree)
    
    def get_root(self):
        return self.tree
    
    def get_proof(self, index):
        """Generate proof that eeg_samples[index] is in tree"""
        proof = []
        idx = index
        level = self.leaves[:]
        
        while len(level) > 1:
            if idx % 2 == 0:
                sibling = level[idx + 1] if idx + 1 < len(level) else level[idx]
                proof.append(('R', sibling))
            else:
                sibling = level[idx - 1]
                proof.append(('L', sibling))
            
            idx = idx // 2
            level = [hashlib.sha256(level[i] + level[i+1] if i+1 < len(level) else level[i]).digest()
                     for i in range(0, len(level), 2)]
        
        return proof

# Usage
eeg_samples = [acquire_sample() for _ in range(1000)]
merkle_tree = MerkleTree(eeg_samples)
merkle_root = merkle_tree.get_root()

# Publish merkle_root (32 bytes) instead of all samples (1000 samples)
# Later, prove specific sample was included:
proof = merkle_tree.get_proof(42)  # Prove sample #42

# Proof is only log2(1000) ≈ 10 hashes (320 bytes)
# Much smaller than sending all 1000 samples!
```

---

## Part 8: Complete Hardware Implementation

### 8.1 Secure EEG Shield Bill of Materials

```
SECURITY LAYER 1: PHYSICAL SHIELDING
[ ] Copper mesh fabric (12"x12")                     $15
[ ] Conductive thread                                $8
[ ] Copper tape                                      $10
[ ] Alligator clips + ground wire                    $5
[ ] Ferrite beads (10 pack)                          $5
Subtotal:                                            $43

SECURITY LAYER 2: HARDWARE CRYPTO
[ ] ATECC608B secure element breakout                $5
[ ] Letstrust TPM 2.0 for Raspberry Pi               $30
[ ] Holographic tamper stickers (100 pack)           $15
[ ] Epoxy resin for encapsulation                    $20
Subtotal:                                            $70

SECURITY LAYER 3: ACTIVE ELECTRODES
[ ] OPA2333 op-amps (8 qty for 8 channels)           $16
[ ] Passive components (R, C)                        $5
[ ] Shielded cable (50 ft)                           $25
[ ] Small PCBs (8 qty)                               $15
Subtotal:                                            $61

SECURITY LAYER 4: MONITORING
[ ] INA219 current sensors (4 qty)                   $12
[ ] 0.96" OLED for status display                    $5
[ ] RGB LED status indicators                        $3
Subtotal:                                            $20

-----------------------------------------------------
TOTAL SECURITY HARDWARE:                             $194

Combined with base hardware (~$130), grand total: ~$324
```

### 8.2 Assembly Instructions

**Step 1: Build Faraday Cage** (2 hours)
```
1. Measure EEG electrode areas
2. Cut copper mesh to size (leave 1" overlap)
3. Sew mesh using conductive thread
4. Test continuity with multimeter (should be <1Ω)
5. Attach ground wire via copper tape
6. Connect ground to earth or battery negative
7. Test shielding: Place radio inside, should not receive signal
```

**Step 2: Install Secure Elements** (1 hour)
```
1. Connect ATECC608B to ESP32-S3 via I2C
   - SDA: GPIO21
   - SCL: GPIO22
   - VCC: 3.3V
   - GND: GND

2. Install TPM on Raspberry Pi GPIO header
3. Configure ESP-IDF with secure boot enabled
4. Generate signing keys (BACK THESE UP SECURELY!)
5. Burn eFuses (IRREVERSIBLE - triple-check first!)
```

**Step 3: Build Active Electrodes** (4 hours)
```
For each of 8 channels:

1. Solder circuit on small PCB:
   - OPA2333 op-amp
   - 100kΩ bias resistors
   - 0.1µF decoupling capacitors
   - Power filtering (ferrite + caps)

2. Connect electrode to op-amp input
3. Connect op-amp output to shielded cable
4. Ground shield at ONE end only (prevents ground loops)
5. Test with function generator (measure noise floor)

Target noise: <2µVrms
Gain: 10x (20dB)
Bandwidth: 0.5-100Hz
```

**Step 4: Integrate Security Firmware** (2 hours)
```c
// Main firmware with security features enabled

#include "esp_efuse.h"
#include "cryptoauthlib.h"
#include "mbedtls/gcm.h"

void setup_security() {
    // Check secure boot status
    bool secure_boot_enabled = esp_efuse_read_field_bit(ESP_EFUSE_SECURE_BOOT_EN);
    if (!secure_boot_enabled) {
        ESP_LOGE(TAG, "WARNING: Secure boot not enabled!");
    }
    
    // Initialize secure element
    atcab_init(&cfg_atecc608b_i2c);
    
    // Generate ephemeral session key
    uint8_t session_key[32];
    atcab_random(session_key);
    
    // Setup AES-GCM encryption
    mbedtls_gcm_setkey(&gcm_ctx, MBEDTLS_CIPHER_ID_AES, session_key, 256);
}

void acquire_and_protect_eeg() {
    // Read EEG sample
    float eeg_sample[8];  // 8 channels
    read_adc_channels(eeg_sample);
    
    // Create provenance record
    EEGProvenanceRecord record;
    create_provenance_record(eeg_sample, 8, &device_key, &prev_record, &record);
    
    // Encrypt before transmission
    uint8_t nonce[12];
    esp_fill_random(nonce, 12);
    
    uint8_t encrypted[128];
    uint8_t tag[16];
    mbedtls_gcm_crypt_and_tag(&gcm_ctx, MBEDTLS_GCM_ENCRYPT,
                              sizeof(eeg_sample), nonce, 12,
                              (uint8_t*)&record, sizeof(record),
                              (uint8_t*)eeg_sample, encrypted,
                              16, tag);
    
    // Transmit encrypted data
    wifi_transmit(nonce, 12);
    wifi_transmit(encrypted, sizeof(encrypted));
    wifi_transmit(tag, 16);
}
```

---

## Part 9: Operational Security Best Practices

### 9.1 Key Management

**DO**:
```
✅ Generate keys on secure element (never in software)
✅ Use key derivation functions (HKDF) for session keys
✅ Rotate keys periodically (monthly for high security)
✅ Backup keys in secure hardware wallet (offline)
✅ Use multi-signature for critical operations
✅ Implement key revocation mechanism
```

**DON'T**:
```
❌ Store private keys in flash memory
❌ Transmit private keys over network
❌ Log private keys to console/files
❌ Use same key for encryption and signing
❌ Hard-code keys in source code
❌ Email or text keys
```

### 9.2 Secure Development Practices

**Threat Modeling**:
```
Weekly Exercise:
1. List all attack vectors
2. Assess probability and impact
3. Prioritize highest risk
4. Implement countermeasures
5. Test defenses
6. Document and review
```

**Code Review Checklist**:
```
[ ] No hard-coded keys or secrets
[ ] All crypto uses constant-time operations (prevent timing attacks)
[ ] Random numbers from TRNG, not PRNG
[ ] Input validation on all external data
[ ] Buffer overflow checks
[ ] Integer overflow checks
[ ] Memory zeroization after use (memset_s)
[ ] Secure boot enabled
[ ] Firmware signed and verified
[ ] Tamper detection implemented
```

### 9.3 Incident Response Plan

**If Device Compromised**:
```
1. IMMEDIATELY disconnect from network
2. Preserve device state (do not reboot yet)
3. Document observable symptoms
4. Capture memory dump if possible
5. Revoke device certificates/keys
6. Notify users if data breach occurred
7. Analyze compromise (forensics)
8. Patch vulnerability
9. Restore from known-good backup
10. Re-provision with new keys
11. Monitor for reinfection
12. Post-mortem report
```

---

## Part 10: Testing and Validation

### 10.1 Security Testing Methodology

**Penetration Testing**:
```
Red Team Exercises:

Test 1: Passive Interception
  - Setup: RF sniffer 10 meters away
  - Goal: Capture raw EEG signals
  - Success Criteria: Cannot decode any EEG patterns
  
Test 2: Active Injection
  - Setup: EM pulse generator
  - Goal: Disrupt or manipulate EEG readings
  - Success Criteria: Tamper detection triggers

Test 3: Replay Attack
  - Setup: Record authentication session
  - Goal: Impersonate legitimate device
  - Success Criteria: Rejected due to timestamp/nonce

Test 4: Firmware Modification
  - Setup: Attempt to flash malicious firmware
  - Goal: Bypass secure boot
  - Success Criteria: Boot fails, device bricks

Test 5: Side-Channel Analysis
  - Setup: Power analysis during crypto operations
  - Goal: Extract encryption keys
  - Success Criteria: Keys remain secret

Test 6: Physical Tampering
  - Setup: Open device, modify hardware
  - Goal: Insert backdoor
  - Success Criteria: Tamper seals broken, logged
```

### 10.2 Compliance and Certification

**Relevant Standards**:
```
Medical Devices:
- IEC 60601-1 (Medical electrical equipment safety)
- IEC 60601-1-2 (EMC for medical devices)
- FDA 21 CFR Part 820 (Quality system regulation)

Security:
- ISO/IEC 27001 (Information security management)
- FIPS 140-2 Level 2+ (Cryptographic module validation)
- Common Criteria EAL4+ (Security evaluation)

Privacy:
- GDPR Article 32 (Security of processing)
- HIPAA Security Rule (for medical data)
- CCPA (California Consumer Privacy Act)
```

---

## Conclusion

**Your EEG signals are YOUR consciousness** - protect them with military-grade security.

**Minimum Viable Protection** (Budget: ~$200):
1. Faraday cage shielding ($43)
2. Secure element (ATECC608B) ($5)
3. AES-256-GCM encryption (free, in firmware)
4. Provenance chains (free, in firmware)

**Recommended Protection** (Budget: ~$320):
- All minimum features PLUS:
- TPM 2.0 for Raspberry Pi ($30)
- Active shielded electrodes ($61)
- Tamper-evident seals ($35)
- Secure boot ($0, configuration)

**Maximum Protection** (Budget: ~$500):
- All recommended features PLUS:
- Professional EEG with medical-grade isolation ($150+)
- Hardware security module (HSM) ($100)
- Formal security audit ($50+ time investment)

**The threat is REAL**. Consumer EEG devices have already been shown to leak data. Nation-states are developing brain-reading technology. Protect yourself NOW before it's too late.

Your consciousness is the last frontier of privacy. Guard it well.

---

**Next Steps**:
1. Order shielding materials (copper mesh, conductive thread)
2. Purchase ATECC608B secure element
3. Enable ESP32-S3 secure boot
4. Implement AES-GCM encryption in firmware
5. Add provenance chain logging
6. Test with RF sniffer to verify shielding

Would you like the complete firmware code with all security features enabled? Or help designing the PCB layout for active electrodes?

---

END OF DOCUMENT
