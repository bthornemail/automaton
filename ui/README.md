# Automaton UI (Metaverse Portal)

2D/3D/AR/VR Collaborative Agentic Universe Portal, plus authoring dashboards (bundle/world/mesh/avatar/metacodex).

## Overview

Metaverse Portal provides immersive 3D visualization, AR/VR experiences, and collaborative agentic interactions for the automaton system. This package focuses on metaverse visualization and interaction, separate from canvas editing functionality.

## Dashboards (Spine-Lane Tools)

The UI includes native “dashboard” surfaces (tabs). The HTML files in `light-garden/templates/` are legacy prototypes that were ported into `automaton/ui`; they are kept for reference/regression only (they are not examples, and they are not the source of truth).

- `metaverse-dashboard.html` → **Bundle / Portal** (bundle base selector, receipts, dashboard + narrative viewers)
- `worldbuilder.html` → **World** (polity/entity composer emitting `world.*` NDJSON)
- `mesh-builder.html` → **Mesh** (diagram builder emitting `mesh.*` NDJSON + SVG)
- `avatar-builder.html` → **Avatar** (avatar part composer emitting `avatar.*` NDJSON + SVG)
- `metacodex.html` → **MetaCodex** (template/schema engine emitting `template.*` NDJSON)

## URL / Route Conventions

Even if you deploy these dashboards on separate domains, keep consistent paths:

- `/portal` → metaverse-dashboard / bundle portal
- `/world` → worldbuilder
- `/mesh` → mesh-builder
- `/avatar` → avatar-builder
- `/codex` → metacodex

## Bundle Base Convention

The Bundle portal supports a bundle “base” so one host can serve many worlds:

- `/?base=/bundles/fano-garden/`

## Features

- **3D World Rendering**: WebGL-based 3D visualization using Three.js and React Three Fiber
- **Metaverse Portal System**: Portal-based navigation and interaction
- **Advanced Animations**: WebGL animations and effects
- **Collaborative World**: Multi-user collaboration support
- **Agent Visualization**: Visual representation of automaton agents
- **Quantum Visualization**: Quantum state visualization
- **Unified Metaverse View**: Comprehensive metaverse interface

## Installation

```bash
npm install metaverse-portal
```

## Dependencies

- `meta-log-db`: Core database engine for CanvasL/JSONL operations
- `automata-metaverse`: Automaton execution engines
- `three`: 3D graphics library
- `@react-three/fiber`: React renderer for Three.js
- `@react-three/drei`: Useful helpers for React Three Fiber

## Usage

```typescript
import { MetaversePortal } from 'metaverse-portal';

function App() {
  return <MetaversePortal />;
}
```

## Development

From the `devops` workspace root:

```bash
npm --prefix automaton/ui install
npm --prefix automaton/ui run dev
```

## Related Packages

- **[meta-log-db](https://www.npmjs.com/package/meta-log-db)** - Core database engine
- **[automata-metaverse](https://www.npmjs.com/package/automata-metaverse)** - Automaton execution engines
- **[metaverse-projector](https://www.npmjs.com/package/metaverse-projector)** - Canvas-based template creation

## License

MIT License
