# Multi-Device Deployment Guide

## Overview

This guide covers deploying the Meta-Log distributed E8 system with federated consensus and Weyl canonicalization across multiple devices. The system uses a coordinator-worker architecture with multi-protocol discovery (UDP, IPv6, BLE, WiFi, WebSocket).

## Architecture

```
┌─────────────────────────────────────────────────────────┐
│                    Coordinator Node                       │
│  (Laptop or Linode VM - Central Task Dispatcher)         │
│  - UDP Discovery Server (port 9800)                      │
│  - TCP Task Server (port 8800)                           │
│  - WebSocket Server (port 3800)                          │
│  - Task Queue & Distribution                              │
│  - Result Aggregation & Storage                          │
└─────────────────────────────────────────────────────────┘
                    ↕ Multi-Protocol Discovery
                    ↕ TCP Task/Result
┌──────────────┐  ┌──────────────┐  ┌──────────────┐
│ Worker Node 1│  │ Worker Node 2│  │ Worker Node N│
│ (Termux)     │  │ (Linux)      │  │ (macOS)      │
│ - UDP Client │  │ - IPv6       │  │ - BLE        │
│ - TCP Worker │  │ - TCP Worker │  │ - TCP Worker │
│ - E8 Compute│  │ - E8 Compute│  │ - E8 Compute│
└──────────────┘  └──────────────┘  └──────────────┘
```

## Prerequisites and Dependencies

### System Requirements

**Coordinator (Laptop/Linode VM)**:
- Linux, macOS, or Windows with WSL
- Racket 8.x or later
- 2GB+ RAM
- Network access (ports 9800/UDP, 8800/TCP, 3800/WebSocket)

**Worker (Any Device)**:
- Linux, macOS, Windows, or Termux (Android)
- Racket 8.x or later
- 512MB+ RAM
- Network access to coordinator

### Installation

1. **Install Racket**:
   ```bash
   # Linux (Ubuntu/Debian)
   sudo apt-get install racket
   
   # macOS
   brew install racket
   
   # Termux (Android)
   pkg install racket
   ```

2. **Clone Repository**:
   ```bash
   git clone <repository-url>
   cd meta-log/racket-core
   ```

3. **Verify Installation**:
   ```bash
   racket -e "(require \"src/services/distributed-e8-coordinator.rkt\")"
   ```

## Coordinator Setup

### Quick Start

1. **Create Configuration** (optional):
   ```bash
   cp config/coordinator-config.json.example config/coordinator-config.json
   # Edit config/coordinator-config.json as needed
   ```

2. **Start Coordinator**:
   ```bash
   ./scripts/start-coordinator.sh
   ```

   Or with custom ports:
   ```bash
   META_LOG_UDP_PORT=9800 META_LOG_TCP_PORT=8800 ./scripts/start-coordinator.sh
   ```

3. **Verify Coordinator is Running**:
   ```bash
   ./scripts/check-status.sh
   ```

### Configuration Options

**Environment Variables**:
- `META_LOG_UDP_PORT`: UDP discovery port (default: 9800)
- `META_LOG_TCP_PORT`: TCP task port (default: 8800)
- `META_LOG_WS_PORT`: WebSocket port (default: 3800)
- `META_LOG_STORAGE_PATH`: Storage directory (default: ./e8-results)
- `META_LOG_ENABLE_BLE`: Enable BLE discovery (default: true)
- `META_LOG_ENABLE_IPV6`: Enable IPv6 discovery (default: true)
- `META_LOG_ENABLE_WEBSOCKET`: Enable WebSocket (default: true)
- `META_LOG_ENABLE_WIFI_MESH`: Enable WiFi mesh (default: true)
- `META_LOG_CONFIG_FILE`: Path to config file (optional)

**Config File** (`config/coordinator-config.json`):
```json
{
  "ports": {
    "udp": 9800,
    "tcp": 8800,
    "websocket": 3800
  },
  "storage": {
    "path": "./e8-results"
  },
  "protocols": {
    "ble": true,
    "ipv6": true,
    "websocket": true,
    "wifi_mesh": true
  },
  "logging": {
    "level": "info",
    "file": "./logs/coordinator.log"
  }
}
```

### Background Mode

Run coordinator in background:
```bash
./scripts/start-coordinator.sh --background
```

Logs will be written to `./logs/coordinator.log`.

## Worker Setup

### Quick Start

1. **Create Configuration** (optional):
   ```bash
   cp config/worker-config.json.example config/worker-config.json
   # Edit config/worker-config.json with coordinator address
   ```

2. **Start Worker**:
   ```bash
   ./scripts/start-worker.sh
   ```

   Or with coordinator address:
   ```bash
   META_LOG_COORDINATOR_ADDR=192.168.1.100 ./scripts/start-worker.sh
   ```

### Coordinator Discovery

Workers automatically discover coordinators using multiple protocols:

1. **UDP Broadcast** (default, always enabled)
   - Workers broadcast discovery requests
   - Coordinator responds with its address

2. **IPv6 Multicast** (if enabled)
   - Uses link-local multicast group `ff02::e8d0`
   - Works in mesh networks

3. **BLE** (if available)
   - Low-power discovery for mobile devices
   - Useful in Termux/Android environments

4. **WebSocket** (if enabled)
   - HTTP-based discovery
   - Works through firewalls/proxies

### Configuration Options

**Environment Variables**:
- `META_LOG_COORDINATOR_ADDR`: Coordinator IP address (optional, auto-discovered)
- `META_LOG_COORDINATOR_UDP_PORT`: Coordinator UDP port (default: 9800)
- `META_LOG_COORDINATOR_TCP_PORT`: Coordinator TCP port (default: 8800)
- `META_LOG_NODE_ID`: Unique worker node ID (default: auto-generated)
- `META_LOG_MAX_ORBIT_SIZE`: Maximum orbit size (default: 1000000)
- `META_LOG_CHECKPOINT_INTERVAL`: Checkpoint interval (default: 100000)
- `META_LOG_CONFIG_FILE`: Path to config file (optional)

**Config File** (`config/worker-config.json`):
```json
{
  "node_id": "worker-1",
  "coordinator": {
    "address": "192.168.1.100",
    "udp_port": 9800,
    "tcp_port": 8800
  },
  "resources": {
    "max_orbit_size": 1000000,
    "checkpoint_interval": 100000
  },
  "canonicalization": {
    "enabled": true,
    "seed_range_size": 1000
  },
  "discovery": {
    "use_udp": true,
    "use_ipv6": true,
    "use_ble": false,
    "use_websocket": false
  }
}
```

### Termux-Specific Setup

On Termux (Android), additional setup may be required:

1. **Network Permissions**:
   ```bash
   termux-setup-storage
   ```

2. **Start Worker**:
   ```bash
   cd ~/meta-log/racket-core
   ./scripts/start-worker.sh
   ```

3. **Resource Limits** (for mobile devices):
   ```bash
   META_LOG_MAX_ORBIT_SIZE=500000 \
   META_LOG_CHECKPOINT_INTERVAL=50000 \
   ./scripts/start-worker.sh
   ```

## Network Configuration

### Port Requirements

**Coordinator**:
- **UDP 9800**: Discovery (must be open)
- **TCP 8800**: Task distribution (must be open)
- **WebSocket 3800**: WebSocket discovery (optional)

**Worker**:
- **UDP**: Ephemeral ports (outbound only)
- **TCP**: Ephemeral ports (outbound only)

### Firewall Configuration

**Linux (iptables)**:
```bash
# Coordinator
sudo iptables -A INPUT -p udp --dport 9800 -j ACCEPT
sudo iptables -A INPUT -p tcp --dport 8800 -j ACCEPT
sudo iptables -A INPUT -p tcp --dport 3800 -j ACCEPT
```

**macOS (pfctl)**:
```bash
# Edit /etc/pf.conf
pass in proto udp to port 9800
pass in proto tcp to port 8800
pass in proto tcp to port 3800
```

**Windows Firewall**:
- Allow UDP port 9800
- Allow TCP ports 8800 and 3800

### Network Discovery

**Local Network**:
- Workers and coordinator must be on same network segment
- UDP broadcast works within subnet
- IPv6 multicast works in link-local scope

**Cross-Network**:
- Specify coordinator address explicitly
- Use WebSocket discovery (works through NAT/firewalls)
- Consider VPN for secure connections

## Canonicalization Task Configuration

### Seed Range Distribution

For large-scale canonicalization, distribute seed ranges across workers:

**Coordinator Configuration**:
```json
{
  "canonicalization": {
    "seed_range_size": 1000,
    "total_seeds": 1000000,
    "checkpoint_interval": 100000
  }
}
```

**Worker Configuration**:
```json
{
  "canonicalization": {
    "enabled": true,
    "seed_range_size": 1000,
    "checkpoint_interval": 50000
  }
}
```

### Task Types

The system supports two task types:

1. **WEYL_ORBIT**: Full BFS orbit enumeration
   - Use for small orbits (< 1M points)
   - Returns complete orbit

2. **CANONICALIZATION**: Canonical representative computation
   - Use for large orbits (E₈ group: 696M+ elements)
   - Returns canonical representative only
   - 100x+ faster than BFS

## Monitoring and Status Checking

### Check Coordinator Status

```bash
./scripts/check-status.sh
```

Output includes:
- Coordinator health
- Active workers count
- Task queue status
- Storage usage
- Network connectivity

### Check Worker Status

Workers report status via coordinator. Use coordinator status check to see all workers.

### Log Files

**Coordinator**:
- `./logs/coordinator.log` (if background mode)

**Worker**:
- `./logs/worker-<node-id>.log` (if background mode)

## Troubleshooting

### Coordinator Won't Start

**Port Already in Use**:
```bash
# Check if port is in use
lsof -i :9800
lsof -i :8800

# Kill process or change port
META_LOG_UDP_PORT=9801 META_LOG_TCP_PORT=8801 ./scripts/start-coordinator.sh
```

**Permission Denied**:
```bash
# Check permissions
ls -la scripts/start-coordinator.sh
chmod +x scripts/start-coordinator.sh
```

### Worker Can't Find Coordinator

**Discovery Failed**:
1. Check coordinator is running: `./scripts/check-status.sh`
2. Verify network connectivity: `ping <coordinator-ip>`
3. Check firewall rules
4. Try explicit coordinator address:
   ```bash
   META_LOG_COORDINATOR_ADDR=192.168.1.100 ./scripts/start-worker.sh
   ```

**UDP Broadcast Not Working**:
- Use IPv6 multicast if available
- Or specify coordinator address explicitly

### Tasks Not Processing

**Worker Not Receiving Tasks**:
1. Check worker is registered: `./scripts/check-status.sh`
2. Verify worker capabilities match task requirements
3. Check worker logs for errors

**Task Queue Full**:
- Add more workers
- Increase worker resource limits
- Use canonicalization instead of full BFS

### Network Issues

**IPv6 Not Working**:
- Disable IPv6: `META_LOG_ENABLE_IPV6=false`
- Use UDP broadcast or explicit coordinator address

**BLE Not Available**:
- BLE requires platform support (Linux with BlueZ, macOS, Android)
- System will gracefully degrade to UDP/IPv6

**WebSocket Connection Failed**:
- Check coordinator WebSocket port (3800) is open
- Verify firewall rules
- Check proxy settings if behind proxy

## Health Check Procedures

### Coordinator Health Check

```bash
# Check if coordinator is responding
curl http://localhost:3800/health

# Or use status script
./scripts/check-status.sh
```

### Worker Health Check

Workers automatically report health to coordinator. Check coordinator status to see worker health.

### Network Connectivity Test

```bash
# Test UDP discovery
nc -u <coordinator-ip> 9800

# Test TCP connection
nc <coordinator-ip> 8800
```

## Common Errors and Solutions

### Error: "Port already in use"
**Solution**: Change port or kill existing process

### Error: "Cannot connect to coordinator"
**Solution**: 
- Verify coordinator is running
- Check network connectivity
- Verify firewall rules
- Try explicit coordinator address

### Error: "Discovery failed"
**Solution**:
- Check network configuration
- Try different discovery protocol
- Use explicit coordinator address

### Error: "Task processing failed"
**Solution**:
- Check worker logs
- Verify worker has sufficient resources
- Check task parameters

### Error: "Storage path not writable"
**Solution**:
- Check directory permissions
- Create directory if missing
- Use absolute path

## Advanced Configuration

### Multi-Protocol Coordinator

Enable all protocols:
```bash
META_LOG_ENABLE_BLE=true \
META_LOG_ENABLE_IPV6=true \
META_LOG_ENABLE_WEBSOCKET=true \
META_LOG_ENABLE_WIFI_MESH=true \
./scripts/start-coordinator.sh
```

### Custom Storage Path

```bash
META_LOG_STORAGE_PATH=/data/e8-results ./scripts/start-coordinator.sh
```

### Resource Limits

**Worker with Limited Resources**:
```bash
META_LOG_MAX_ORBIT_SIZE=500000 \
META_LOG_CHECKPOINT_INTERVAL=50000 \
./scripts/start-worker.sh
```

### Logging Configuration

**Verbose Logging**:
```bash
META_LOG_LOG_LEVEL=debug ./scripts/start-coordinator.sh
```

## Production Deployment

### Coordinator on Linode VM

1. **Create VM** (Ubuntu 22.04, 2GB RAM minimum)

2. **Install Dependencies**:
   ```bash
   sudo apt-get update
   sudo apt-get install racket
   ```

3. **Deploy Code**:
   ```bash
   git clone <repository-url>
   cd meta-log/racket-core
   ```

4. **Configure Firewall**:
   ```bash
   sudo ufw allow 9800/udp
   sudo ufw allow 8800/tcp
   sudo ufw allow 3800/tcp
   ```

5. **Start Coordinator** (background):
   ```bash
   ./scripts/start-coordinator.sh --background
   ```

6. **Set Up Systemd Service** (optional):
   ```bash
   sudo cp scripts/meta-log-coordinator.service /etc/systemd/system/
   sudo systemctl enable meta-log-coordinator
   sudo systemctl start meta-log-coordinator
   ```

### Workers on Multiple Devices

Follow worker setup instructions for each device type (Termux, Linux, macOS).

## Next Steps

1. **Test Local Deployment**: Coordinator + worker on same machine
2. **Test Multi-Device**: Coordinator on laptop, worker on separate device
3. **Scale Up**: Add more workers as needed
4. **Monitor**: Use status scripts to monitor system health
5. **Optimize**: Adjust resource limits and task distribution

## Support

For issues or questions:
- Check logs: `./logs/coordinator.log` and `./logs/worker-*.log`
- Run status check: `./scripts/check-status.sh`
- Review this guide's troubleshooting section
- Check repository issues and documentation

