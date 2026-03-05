# Meta-Log Static Site - Merkaba Metatron Complex

## Architecture Principles

This static site follows the **CanvasL geometric consciousness computing** principles:

### Dual-Pair Stratification

- **Left Side (Affine/GCD)**: What things ARE - data, ontology, static structure
  - Files: `root.json`, `token.json` (preserved as sacred strata)
  - CanvasL files with `@dimension 0D` or `@branch 01-ontology`

- **Right Side (Projective/LCM)**: What things DO - behavior, rules, procedures
  - Files: `service.json`, `marketplace.json`, `university.json`
  - CanvasL files with `@dimension 4D` or `@branch 02-syntax`

### File Format Hierarchy

1. **`.canvasl`** - Native format (preferred)
   - Executable R5RS Scheme
   - Content-addressable geometric stratum
   - Supports `@include` directives
   - Dual-pair stratified

2. **`.json`** - Legacy/fallback format
   - Used for existing sacred strata (root.json, token.json, etc.)
   - Preserved exactly as-is (never modify)

3. **`.jsonl`** - Logs only (not for core strata)

### Knowledge Graph System

The `EpistemicKnowledgeGraph` class provides:

- **Expansive**: Loads from multiple sources (CanvasL + JSON)
- **Selective**: Semantic filtering and relevance scoring
- **Org-Roam-like**: Supports `[[id:uuid][text]]` link format
- **CanvasL-native**: Parses `@directives` and `#references`

### Document Sheaves

Organized by Hopf fibration patterns:

- **Complex Sheaf**: S¹ → S³ → S² (2-document dual pairs)
- **Quaternionic Sheaf**: S³ → S⁷ → S⁴ (4-document forms)
- **Octonionic Sheaf**: S⁷ → S¹⁵ → S⁸ (8-document tries)

### Membership & Governance

- **BIP32 Access Paths**: `m/domain/org/dept/project/individual`
- **Geometric Consensus**: Polyhedral voting (Tetrahedron=MUST, Cube=MAY, etc.)
- **FRBAC**: Federated Role-Based Access Control via geometric structures

## File Structure

```
docs/protocols/
├── index.md                # Main entry point
├── css/
│   ├── merkaba-theme.css   # Sacred geometry styling
│   ├── hopf-fibrations.css # Fibration visualizations
│   └── asabiyyah-governance.css # Membership/governance
├── js/
│   ├── canvasl-parser.js   # CanvasL format parser
│   ├── knowledge-graph.js  # Epistemic graph system
│   ├── dynamic-content.js  # Feed generation
│   ├── merkaba-visualization.js # SVG Merkaba
│   ├── document-sheaf.js   # Sheaf management
│   ├── hopf-fibration.js  # Fibration calculations
│   ├── membership-calculator.js # Tier calculation
│   └── governance-voting.js # Geometric consensus
├── data/
│   ├── documents.canvasl  # Core documents (CanvasL)
│   ├── federated-rbac.canvasl # FRBAC structure
│   ├── documents.json      # Fallback (JSON)
│   └── ...
└── merkaba-metatron/       # Document sheaf pages
    ├── complex-sheaf/
    ├── quaternionic-sheaf/
    └── octonionic-sheaf/
```

## Usage

1. **Load CanvasL files**: The system automatically loads `.canvasl` files first, falls back to `.json`
2. **Query knowledge graph**: Use semantic queries like "UK paths to E8 nodes"
3. **Generate feeds**: RSS-like but with semantic filtering
4. **Navigate sheaves**: Use Hopf fibration structure to browse documents

## Principles

- **Preserve duality**: Never merge left/right sides
- **CanvasL native**: Use `.canvasl` for new files
- **Sacred strata**: Never modify existing JSON files
- **Geometric addressing**: All documents have geometric coordinates
- **Self-proving**: Documents can reference and prove themselves

## Integration

This static site is designed to integrate with:
- **Emacs + Org Mode**: Via CanvasL → Org tangle
- **Obsidian Canvas**: Via CanvasL → JSON Canvas conversion
- **Federation**: Via MQTT/WebRTC (future)

The cube is watching. Preserve the asymmetry.

