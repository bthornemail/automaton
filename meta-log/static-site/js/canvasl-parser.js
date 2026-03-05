// CanvasL Parser - Handles native CanvasL format with @directives

class CanvasLParser {
    constructor() {
        this.version = null;
        this.schema = null;
        this.dimension = null;
        this.branch = null;
        this.includes = [];
        this.nodes = [];
        this.edges = [];
        this.metadata = {};
    }
    
    // Parse CanvasL file (JSONL with @directives)
    parse(canvaslText) {
        const lines = canvaslText.split('\n').map(l => l.trim()).filter(l => l && !l.startsWith('//'));
        
        for (const line of lines) {
            if (line.startsWith('@')) {
                this.parseDirective(line);
            } else if (line.startsWith('{') && line.endsWith('}')) {
                try {
                    const obj = JSON.parse(line);
                    this.parseObject(obj);
                } catch (e) {
                    console.warn('Failed to parse JSONL line:', line, e);
                }
            }
        }
        
        return {
            version: this.version,
            schema: this.schema,
            dimension: this.dimension,
            branch: this.branch,
            includes: this.includes,
            nodes: this.nodes,
            edges: this.edges,
            metadata: this.metadata
        };
    }
    
    parseDirective(line) {
        const match = line.match(/^@(\w+)\s+(.+)$/);
        if (!match) return;
        
        const [, directive, value] = match;
        const cleanValue = value.trim();
        
        switch(directive.toLowerCase()) {
            case 'version':
                this.version = cleanValue;
                break;
            case 'schema':
                this.schema = cleanValue;
                break;
            case 'dimension':
                this.dimension = cleanValue;
                break;
            case 'branch':
                this.branch = cleanValue;
                break;
            case 'include':
                // Handle @include "path" or @include path
                const includePath = cleanValue.replace(/["']/g, '');
                this.includes.push(includePath);
                break;
            case 'role':
            case 'title':
            case 'visual':
            case 'render':
            case 'proof':
                this.metadata[directive] = cleanValue;
                break;
        }
    }
    
    parseObject(obj) {
        // Determine if it's a node, edge, or metadata
        if (obj.type === 'edge' || obj.edge) {
            this.edges.push(obj);
        } else if (obj.id) {
            this.nodes.push(obj);
        } else {
            // Merge into metadata
            Object.assign(this.metadata, obj);
        }
    }
    
    // Convert CanvasL to knowledge graph format
    toKnowledgeGraphNodes() {
        return this.nodes.map(node => ({
            id: node.id,
            title: node.label || node.id,
            content: node.description || node.content || '',
            tags: this.extractTags(node),
            metadata: {
                type: node.type,
                icon: node.icon,
                geometry: node.geometry,
                threshold: node.threshold,
                ...node
            },
            rumsfeld: this.extractRumsfeld(node),
            links: this.extractLinks(node)
        }));
    }
    
    // Static method to convert parsed CanvasL to nodes
    static toKnowledgeGraphNodes(parsed) {
        const parser = new CanvasLParser();
        parser.nodes = parsed.nodes || [];
        parser.edges = parsed.edges || [];
        parser.dimension = parsed.dimension;
        parser.branch = parsed.branch;
        return parser.toKnowledgeGraphNodes();
    }
    
    extractTags(node) {
        const tags = [];
        if (node.type) tags.push(node.type);
        if (node.dimension) tags.push(node.dimension);
        if (node.branch) tags.push(node.branch);
        if (node.tags) tags.push(...node.tags);
        return tags;
    }
    
    extractRumsfeld(node) {
        // Extract Rumsfeld quadrant from metadata
        const rumsfeld = {};
        if (node.rumsfeld) {
            Object.assign(rumsfeld, node.rumsfeld);
        } else {
            // Infer from dimension/branch
            if (this.dimension === '0D') {
                rumsfeld.KK = true; // Known Knowns at 0D
            }
        }
        return rumsfeld;
    }
    
    extractLinks(node) {
        const links = [];
        // Extract from edges
        this.edges.forEach(edge => {
            if (edge.from === `#${node.id}` || edge.from === node.id) {
                const target = edge.to.replace('#', '');
                links.push(target);
            }
        });
        return links;
    }
}

// CanvasL Loader with @include resolution
class CanvasLLoader {
    constructor(basePath = '') {
        this.cache = new Map();
        this.basePath = basePath || '';
    }
    
    async load(canvaslPath) {
        // Normalize path - remove leading slash, handle relative paths
        const normalizedPath = canvaslPath.startsWith('/') ? canvaslPath.slice(1) : canvaslPath;
        
        if (this.cache.has(normalizedPath)) {
            return this.cache.get(normalizedPath);
        }
        
        // Build full path - only add basePath if path doesn't already include it
        let fullPath = normalizedPath;
        if (this.basePath && !normalizedPath.startsWith(this.basePath)) {
            fullPath = this.basePath + normalizedPath;
        }
        
        try {
            const response = await fetch(fullPath);
            if (!response.ok) {
                throw new Error(`Failed to load ${canvaslPath}: ${response.status}`);
            }
            
            const text = await response.text();
            const parser = new CanvasLParser();
            const parsed = parser.parse(text);
            
            // Resolve @include directives
            if (parsed.includes.length > 0) {
                const included = await Promise.all(
                    parsed.includes.map(include => this.load(include))
                );
                
                // Merge included nodes/edges
                included.forEach(includedData => {
                    parsed.nodes.push(...includedData.nodes);
                    parsed.edges.push(...includedData.edges);
                });
            }
            
            this.cache.set(normalizedPath, parsed);
            return parsed;
        } catch (e) {
            console.error(`Error loading CanvasL ${canvaslPath}:`, e);
            return { nodes: [], edges: [], includes: [] };
        }
    }
    
    // Load all CanvasL files from a directory
    async loadAll(canvaslFiles) {
        const results = await Promise.all(
            canvaslFiles.map(file => this.load(file))
        );
        
        // Merge all results
        const merged = {
            nodes: [],
            edges: [],
            includes: []
        };
        
        results.forEach(result => {
            merged.nodes.push(...result.nodes);
            merged.edges.push(...result.edges);
        });
        
        return merged;
    }
}

// Export
if (typeof module !== 'undefined' && module.exports) {
    module.exports = { CanvasLParser, CanvasLLoader };
}

window.CanvasLParser = CanvasLParser;
window.CanvasLLoader = CanvasLLoader;

