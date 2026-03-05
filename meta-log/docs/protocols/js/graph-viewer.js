// Graph Viewer - Full graph visualization of CanvasL data
// Maps BIP32 paths to geometric structures and shows execution delegation paths

class GraphViewer {
    constructor() {
        this.nodes = new Map();
        this.edges = [];
        this.loader = typeof CanvasLLoader !== 'undefined' ? new CanvasLLoader('') : null;
        this.filters = {
            geometricType: null,
            bip32Path: null,
            executionPattern: null
        };
    }
    
    async loadGraph() {
        const files = [
            'data/categories.canvasl',
            'data/federated-rbac.canvasl',
            'data/documents.canvasl',
            'data/research-papers.canvasl',
            'data/wiki-entries.canvasl'
        ];
        
        for (const file of files) {
            try {
                if (this.loader) {
                    const parsed = await this.loader.load(file);
                    this.processCanvasLData(parsed, file);
                } else {
                    const response = await fetch(file);
                    const text = await response.text();
                    const parser = new CanvasLParser();
                    const parsed = parser.parse(text);
                    this.processCanvasLData(parsed, file);
                }
            } catch (e) {
                console.warn(`Failed to load ${file}:`, e);
            }
        }
        
        return { nodes: Array.from(this.nodes.values()), edges: this.edges };
    }
    
    processCanvasLData(parsed, sourceFile) {
        // Process nodes
        if (parsed.nodes) {
            parsed.nodes.forEach(node => {
                const nodeId = node.id || node.label || `node-${this.nodes.size}`;
                const geometricType = this.detectGeometricType(node);
                const bip32Path = node.bip32 || node.bip32Path || null;
                
                if (!this.nodes.has(nodeId)) {
                    this.nodes.set(nodeId, {
                        id: nodeId,
                        label: node.label || node.name || nodeId,
                        type: node.type || 'unknown',
                        geometricType: geometricType,
                        bip32Path: bip32Path,
                        sourceFile: sourceFile,
                        x: node.x || Math.random() * 800,
                        y: node.y || Math.random() * 600,
                        icon: node.icon || '⚛️',
                        ...node
                    });
                }
            });
        }
        
        // Process edges
        if (parsed.edges) {
            parsed.edges.forEach(edge => {
                const fromId = this.extractNodeId(edge.from || edge.edge?.split(' → ')[0] || edge.edge?.split(' → ')[0]);
                const toId = this.extractNodeId(edge.to || edge.edge?.split(' → ')[1] || edge.label);
                
                if (fromId && toId) {
                    this.edges.push({
                        from: fromId,
                        to: toId,
                        label: edge.label || edge.type || 'relation',
                        type: edge.type || 'edge',
                        bip32Path: edge.bip32Path || null,
                        ...edge
                    });
                }
            });
        }
    }
    
    extractNodeId(str) {
        if (!str) return null;
        // Handle "#NodeId" format
        if (str.startsWith('#')) return str.slice(1);
        // Handle "NodeId → OtherId" format
        if (str.includes(' → ')) return str.split(' → ')[0].replace('#', '');
        return str;
    }
    
    detectGeometricType(node) {
        // Detect geometric type from node properties
        if (node.vertices) {
            const v = node.vertices;
            if (v === 4 && node.encoding === '{3,3}') return 'Tetrahedron';
            if (v === 8 && node.encoding === '{4,3}') return 'Cube';
            if (v === 6 && node.encoding === '{3,4}') return 'Octahedron';
            if (v === 20) return 'Dodecahedron';
            if (v === 12 && node.encoding === '{3,5}') return 'Icosahedron';
            if (v === 24 && node.encoding === '{3,4,3}') return '24-cell';
            if (v === 5) return '5-cell';
            if (v === 16) return '8-cell';
            if (v === 8 && node.encoding === '{3,3,4}') return '16-cell';
        }
        return 'Point';
    }
    
    filterGraph(filters) {
        this.filters = { ...this.filters, ...filters };
        
        let filteredNodes = Array.from(this.nodes.values());
        let filteredEdges = this.edges;
        
        // Filter by geometric type
        if (this.filters.geometricType) {
            filteredNodes = filteredNodes.filter(n => 
                n.geometricType === this.filters.geometricType
            );
            const nodeIds = new Set(filteredNodes.map(n => n.id));
            filteredEdges = filteredEdges.filter(e => 
                nodeIds.has(e.from) && nodeIds.has(e.to)
            );
        }
        
        // Filter by BIP32 path
        if (this.filters.bip32Path) {
            filteredNodes = filteredNodes.filter(n => 
                n.bip32Path && n.bip32Path.includes(this.filters.bip32Path)
            );
            const nodeIds = new Set(filteredNodes.map(n => n.id));
            filteredEdges = filteredEdges.filter(e => 
                nodeIds.has(e.from) || nodeIds.has(e.to) ||
                (e.bip32Path && e.bip32Path.includes(this.filters.bip32Path))
            );
        }
        
        // Filter by execution pattern
        if (this.filters.executionPattern) {
            filteredNodes = filteredNodes.filter(n => 
                n.type === 'execution-pattern' || 
                n.label.toLowerCase().includes(this.filters.executionPattern.toLowerCase())
            );
            const nodeIds = new Set(filteredNodes.map(n => n.id));
            filteredEdges = filteredEdges.filter(e => 
                nodeIds.has(e.from) || nodeIds.has(e.to)
            );
        }
        
        return { nodes: filteredNodes, edges: filteredEdges };
    }
    
    render(containerId) {
        const container = document.getElementById(containerId);
        if (!container) {
            console.error(`Container ${containerId} not found`);
            return;
        }
        
        // Create SVG canvas
        const svg = document.createElementNS('http://www.w3.org/2000/svg', 'svg');
        svg.setAttribute('width', '100%');
        svg.setAttribute('height', '800');
        svg.setAttribute('viewBox', '0 0 1000 800');
        svg.style.border = '1px solid #ccc';
        svg.style.background = '#f9f9f9';
        
        container.innerHTML = '';
        container.appendChild(svg);
        
        // Render graph
        this.renderGraph(svg);
    }
    
    renderGraph(svg) {
        const { nodes, edges } = this.filterGraph(this.filters);
        
        // Clear existing content
        svg.innerHTML = '';
        
        // Define markers for arrows
        const defs = document.createElementNS('http://www.w3.org/2000/svg', 'defs');
        const marker = document.createElementNS('http://www.w3.org/2000/svg', 'marker');
        marker.setAttribute('id', 'arrowhead');
        marker.setAttribute('markerWidth', '10');
        marker.setAttribute('markerHeight', '10');
        marker.setAttribute('refX', '9');
        marker.setAttribute('refY', '3');
        marker.setAttribute('orient', 'auto');
        const polygon = document.createElementNS('http://www.w3.org/2000/svg', 'polygon');
        polygon.setAttribute('points', '0 0, 10 3, 0 6');
        polygon.setAttribute('fill', '#666');
        marker.appendChild(polygon);
        defs.appendChild(marker);
        svg.appendChild(defs);
        
        // Render edges first (so they appear behind nodes)
        edges.forEach(edge => {
            const fromNode = nodes.find(n => n.id === edge.from);
            const toNode = nodes.find(n => n.id === edge.to);
            
            if (fromNode && toNode) {
                const line = document.createElementNS('http://www.w3.org/2000/svg', 'line');
                line.setAttribute('x1', fromNode.x);
                line.setAttribute('y1', fromNode.y);
                line.setAttribute('x2', toNode.x);
                line.setAttribute('y2', toNode.y);
                line.setAttribute('stroke', '#999');
                line.setAttribute('stroke-width', '2');
                line.setAttribute('marker-end', 'url(#arrowhead)');
                line.setAttribute('class', 'graph-edge');
                line.setAttribute('data-label', edge.label);
                
                // Add tooltip
                line.addEventListener('mouseenter', (e) => {
                    this.showTooltip(e, edge.label);
                });
                
                svg.appendChild(line);
            }
        });
        
        // Render nodes
        nodes.forEach(node => {
            const group = document.createElementNS('http://www.w3.org/2000/svg', 'g');
            group.setAttribute('transform', `translate(${node.x}, ${node.y})`);
            group.setAttribute('class', `graph-node ${node.geometricType.toLowerCase()}`);
            
            // Create circle for node
            const circle = document.createElementNS('http://www.w3.org/2000/svg', 'circle');
            circle.setAttribute('r', '20');
            circle.setAttribute('fill', this.getColorForGeometricType(node.geometricType));
            circle.setAttribute('stroke', '#333');
            circle.setAttribute('stroke-width', '2');
            circle.setAttribute('class', 'node-circle');
            
            // Add text label
            const text = document.createElementNS('http://www.w3.org/2000/svg', 'text');
            text.setAttribute('x', '0');
            text.setAttribute('y', '35');
            text.setAttribute('text-anchor', 'middle');
            text.setAttribute('font-size', '12');
            text.setAttribute('fill', '#333');
            text.textContent = node.label.length > 15 ? node.label.substring(0, 15) + '...' : node.label;
            
            // Add icon
            const iconText = document.createElementNS('http://www.w3.org/2000/svg', 'text');
            iconText.setAttribute('x', '0');
            iconText.setAttribute('y', '5');
            iconText.setAttribute('text-anchor', 'middle');
            iconText.setAttribute('font-size', '16');
            iconText.textContent = node.icon || '⚛️';
            
            group.appendChild(circle);
            group.appendChild(iconText);
            group.appendChild(text);
            
            // Add click handler
            group.addEventListener('click', () => {
                this.showNodeDetails(node);
            });
            
            // Add tooltip
            group.addEventListener('mouseenter', (e) => {
                this.showTooltip(e, `${node.label}\nType: ${node.geometricType}\n${node.bip32Path ? 'BIP32: ' + node.bip32Path : ''}`);
            });
            
            svg.appendChild(group);
        });
    }
    
    getColorForGeometricType(type) {
        const colors = {
            'Tetrahedron': '#ff6b6b',
            'Cube': '#4ecdc4',
            'Octahedron': '#45b7d1',
            'Dodecahedron': '#f9ca24',
            'Icosahedron': '#6c5ce7',
            '24-cell': '#a29bfe',
            '5-cell': '#fd79a8',
            '8-cell': '#00b894',
            '16-cell': '#00cec9',
            'Point': '#95a5a6'
        };
        return colors[type] || '#bdc3c7';
    }
    
    showTooltip(event, text) {
        // Remove existing tooltip
        const existing = document.querySelector('.graph-tooltip');
        if (existing) existing.remove();
        
        const tooltip = document.createElement('div');
        tooltip.className = 'graph-tooltip';
        tooltip.textContent = text;
        tooltip.style.position = 'absolute';
        tooltip.style.background = 'rgba(0, 0, 0, 0.8)';
        tooltip.style.color = 'white';
        tooltip.style.padding = '8px';
        tooltip.style.borderRadius = '4px';
        tooltip.style.pointerEvents = 'none';
        tooltip.style.zIndex = '1000';
        tooltip.style.whiteSpace = 'pre-line';
        tooltip.style.fontSize = '12px';
        
        document.body.appendChild(tooltip);
        
        const updatePosition = (e) => {
            tooltip.style.left = (e.clientX + 10) + 'px';
            tooltip.style.top = (e.clientY + 10) + 'px';
        };
        
        updatePosition(event);
        
        const removeTooltip = () => {
            tooltip.remove();
            document.removeEventListener('mousemove', updatePosition);
            document.removeEventListener('mouseleave', removeTooltip);
        };
        
        document.addEventListener('mousemove', updatePosition);
        document.addEventListener('mouseleave', removeTooltip);
    }
    
    showNodeDetails(node) {
        const details = document.getElementById('node-details');
        if (details) {
            details.innerHTML = `
                <h3>${node.label}</h3>
                <p><strong>Type:</strong> ${node.type}</p>
                <p><strong>Geometric Type:</strong> ${node.geometricType}</p>
                ${node.bip32Path ? `<p><strong>BIP32 Path:</strong> <code>${node.bip32Path}</code></p>` : ''}
                ${node.sourceFile ? `<p><strong>Source:</strong> ${node.sourceFile}</p>` : ''}
                ${node.description ? `<p><strong>Description:</strong> ${node.description}</p>` : ''}
            `;
            details.style.display = 'block';
        }
    }
}

// Export for use in other scripts
if (typeof module !== 'undefined' && module.exports) {
    module.exports = GraphViewer;
}

