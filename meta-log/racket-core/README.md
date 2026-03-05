# Meta-Log Racket Core

Pure Racket implementation of the meta-log knowledge management system.

## Status

✅ **37 Racket source files** - All compiling successfully  
✅ **Core algorithms** - Complete (H¹, M/S-expressions, Prolog/Datalog, combinators)  
✅ **Substrate modules** - Complete (Runtime, Binary, CanvasL, Waveform, CDMP)  
✅ **Physics/Topology** - Complete (Quantum, GR, Hopf fibrations)  
⚠️ **Services** - Partial (1 fully implemented, 3 stubs, 1 partial)  
❌ **Emacs integration** - Deferred (RPC server ready, client not implemented)

## Architecture

This is the core Racket implementation that replaces the multi-language architecture (Elisp + Python + Scheme) with a unified Racket codebase.

**Architecture**: Emacs (Thin UI) → JSON-RPC 2.0 → Pure Racket Core (All Logic)

## Structure

- `src/core/` - Core algorithms (Prolog/Datalog, M/S-expressions, combinators) ✅
- `src/substrate/` - Substrate system (runtime, binary, provenance, CanvasL) ✅
- `src/physics/` - Computational physics (quantum, GR) ✅
- `src/topology/` - Topological operations (Hopf fibrations) ✅
- `src/geometry/` - Geometric operations (Merkaba) ❌ Empty
- `src/consciousness/` - Consciousness framework ❌ Empty
- `src/services/` - Service APIs (Vision, Substrate, Sensors, E8) ⚠️ Partial
- `src/canvas/` - Canvas API and Web Media API bridges ✅
- `src/nlp/` - NLP and LLM integration ✅
- `src/rpc/` - RPC server for Emacs integration ✅

## Usage

### Start the RPC Server

```bash
cd racket-core
./start-server.sh
```

Or with custom port:

```bash
META_LOG_RPC_PORT=8765 ./start-server.sh
```

Or directly:

```bash
racket src/main.rkt
```

### Use as a Library

```racket
(require "src/api.rkt")
```

### RPC Methods

The server provides the following JSON-RPC 2.0 methods:

#### `compute-h1`
Compute H¹ (first homology group) from source code.

**Request:**
```json
{
  "jsonrpc": "2.0",
  "method": "compute-h1",
  "params": {
    "source": "(define x 1)"
  },
  "id": 1
}
```

**Response:**
```json
{
  "jsonrpc": "2.0",
  "result": {
    "h1-value": 0.5,
    "beta0": 1,
    "beta1": 0,
    "success": true
  },
  "id": 1
}
```

**Error Handling:**
- `-32602`: Invalid params (missing or invalid `source` parameter)
- `-32000`: Server error (computation failed)

#### `compute-h1-detailed`
Detailed H¹ computation with full pipeline results.

**Request:**
```json
{
  "jsonrpc": "2.0",
  "method": "compute-h1-detailed",
  "params": {
    "source": "(define x 1)"
  },
  "id": 2
}
```

**Response:**
```json
{
  "jsonrpc": "2.0",
  "result": {
    "h1-value": 0.5,
    "beta0": 1,
    "beta1": 0,
    "num-bindings": 1,
    "num-simplices0": 1,
    "num-simplices1": 0,
    "num-simplices2": 0,
    "success": true
  },
  "id": 2
}
```

#### `prolog-query`
Execute a Prolog query.

**Request:**
```json
{
  "jsonrpc": "2.0",
  "method": "prolog-query",
  "params": {
    "query": "parent(john, mary)"
  },
  "id": 3
}
```

**Response:**
```json
{
  "jsonrpc": "2.0",
  "result": {
    "success": true,
    "bindings": []
  },
  "id": 3
}
```

**Error Handling:**
- `-32602`: Invalid params (missing or invalid `query` parameter)

#### `datalog-query`
Execute a Datalog query (computes fixpoint first).

**Request:**
```json
{
  "jsonrpc": "2.0",
  "method": "datalog-query",
  "params": {
    "query": "inherits(?X, ?Z)"
  },
  "id": 4
}
```

**Response:**
```json
{
  "jsonrpc": "2.0",
  "result": {
    "success": true,
    "bindings": []
  },
  "id": 4
}
```

#### `m-expr-eval`
Evaluate an M-expression.

**Request:**
```json
{
  "jsonrpc": "2.0",
  "method": "m-expr-eval",
  "params": {
    "expr": "f(x) = x + 1"
  },
  "id": 5
}
```

**Response:**
```json
{
  "jsonrpc": "2.0",
  "result": {
    "compiled": "(lambda (x) (+ x 1))"
  },
  "id": 5
}
```

**Error Handling:**
- `-32602`: Invalid params (missing or invalid `expr` parameter)
- `-32000`: Server error (parse or compilation error)

### Error Codes

All methods follow JSON-RPC 2.0 error codes:
- `-32600`: Invalid Request
- `-32601`: Method not found
- `-32602`: Invalid params
- `-32000`: Server error (general)

## Dependencies

### Required Packages

Install with `raco pkg install <package>`:

- `uuid` - UUID generation
- `db` - SQLite database (via `racket/db`)
- `web-server` - HTTP server

### Standard Racket Modules (Built-in)

- `racket/base` - Base language
- `racket/date` - Date/time
- `net/base64` - Base64 encoding
- `net/url` - HTTP client
- `racket/string` - String utilities
- `racket/list` - List utilities
- `racket/tcp` - TCP networking
- `racket/match` - Pattern matching
- `racket/set` - Set operations
- `json` - JSON parsing
- `images` - Image processing
- `openssl/sha1` - Cryptographic operations

## Service Status

| Service | Status | Notes |
|---------|--------|-------|
| `substrate-api.rkt` | ✅ Complete | SQLite + HTTP API fully implemented |
| `vision-api.rkt` | ⚠️ Partial | `load-image-from-uri` works, HTTP handlers return 501 |
| `sensors-api.rkt` | ⚠️ Partial | Platform detection works, mock sensor data |
| `e8-api.rkt` | ⚠️ Stub | Basic structure, needs root construction |

## Troubleshooting

### Compilation Errors

If you encounter compilation errors:

1. **Missing `uuid` package**:
   ```bash
   raco pkg install uuid
   ```

2. **Missing dependencies**:
   ```bash
   raco pkg install db web-server
   ```

3. **Import errors**: All imports have been fixed. If you see new import errors, check that you're using Racket 8.10 or later.

### Server Won't Start

- Check that port 8765 (or your custom port) is not in use
- Verify Racket is installed: `racket --version`
- Check file permissions on `start-server.sh`: `chmod +x start-server.sh`

## Documentation

- `README.md` - This file
- `MIGRATION-PROGRESS.md` - Detailed migration progress
- `MIGRATION-SUMMARY.md` - Complete migration summary
- `VALIDATION-REPORT.md` - Validation report of migration claims

## Known Limitations

1. **Service Stubs**: Vision, Sensors, and E8 APIs are partially implemented
2. **Geometry Modules**: Not ported (empty directory)
3. **Consciousness Modules**: Not ported (empty directory)
4. **Emacs Integration**: Client not implemented (deferred)
5. **Testing**: Unit and integration tests not yet created

