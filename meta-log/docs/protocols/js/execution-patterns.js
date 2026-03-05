// Execution Patterns - Display known execution blocks with BIP32 delegation
// Shows known blocks (not random like blockchain) and result resolution

class ExecutionPatterns {
    constructor() {
        this.patterns = [];
        this.loader = typeof CanvasLLoader !== 'undefined' ? new CanvasLLoader('') : null;
    }
    
    async loadPatterns() {
        // Load from CanvasL files and any stored patterns
        const files = [
            'data/documents.canvasl',
            'data/federated-rbac.canvasl'
        ];
        
        const patterns = [];
        
        for (const file of files) {
            try {
                if (this.loader) {
                    const parsed = await this.loader.load(file);
                    const extracted = this.extractExecutionPatterns(parsed, file);
                    patterns.push(...extracted);
                } else {
                    const response = await fetch(file);
                    const text = await response.text();
                    const parser = new CanvasLParser();
                    const parsed = parser.parse(text);
                    const extracted = this.extractExecutionPatterns(parsed, file);
                    patterns.push(...extracted);
                }
            } catch (e) {
                console.warn(`Failed to load patterns from ${file}:`, e);
            }
        }
        
        // Load from localStorage if available
        const storedPatterns = this.loadStoredPatterns();
        patterns.push(...storedPatterns);
        
        this.patterns = patterns;
        return patterns;
    }
    
    extractExecutionPatterns(parsed, sourceFile) {
        const patterns = [];
        
        // Look for nodes that represent execution patterns
        if (parsed.nodes) {
            parsed.nodes.forEach(node => {
                if (node.type === 'execution-pattern' || 
                    node.type === 'executable' ||
                    node.type === 'geometric-structure' ||
                    (node.bip32Path && node.bip32Path.startsWith('m/'))) {
                    
                    patterns.push({
                        patternId: node.id || `pattern-${patterns.length}`,
                        name: node.label || node.name || node.id,
                        description: node.description || node.content || '',
                        bip32Path: node.bip32Path || node.bip32 || null,
                        geometricType: this.detectGeometricType(node),
                        executionBlocks: this.extractExecutionBlocks(node),
                        delegationPaths: this.extractDelegationPaths(node, parsed),
                        sourceFile: sourceFile,
                        githubRepo: node.githubRepo || null,
                        provenanceChain: node.provenanceChain || null,
                        forumThreadId: node.forumThreadId || null,
                        icon: node.icon || '⚙️'
                    });
                }
            });
        }
        
        return patterns;
    }
    
    detectGeometricType(node) {
        if (node.vertices) {
            const v = node.vertices;
            if (v === 4 && node.encoding === '{3,3}') return 'Tetrahedron'; // MUST
            if (v === 8 && node.encoding === '{4,3}') return 'Cube'; // MAY
            if (v === 6 && node.encoding === '{3,4}') return 'Octahedron'; // SHOULD
            if (v === 20) return 'Dodecahedron'; // MUST_NOT
            if (v === 12 && node.encoding === '{3,5}') return 'Icosahedron'; // RECOMMENDED
        }
        return 'Point';
    }
    
    extractExecutionBlocks(node) {
        // Extract execution blocks from node properties
        const blocks = [];
        
        if (node.executionBlocks) {
            return Array.isArray(node.executionBlocks) ? node.executionBlocks : [node.executionBlocks];
        }
        
        if (node.r5rsCall) {
            blocks.push({ type: 'r5rs', code: node.r5rsCall });
        }
        
        if (node.typescript) {
            blocks.push({ type: 'typescript', code: node.typescript });
        }
        
        if (node.executable) {
            blocks.push({ type: 'executable', name: node.executable });
        }
        
        return blocks;
    }
    
    extractDelegationPaths(node, parsed) {
        const paths = [];
        
        if (node.bip32Path) {
            paths.push(node.bip32Path);
        }
        
        // Find edges that connect to this node
        if (parsed.edges) {
            parsed.edges.forEach(edge => {
                const fromId = this.extractNodeId(edge.from || edge.edge?.split(' → ')[0]);
                const toId = this.extractNodeId(edge.to || edge.edge?.split(' → ')[1]);
                
                if ((fromId === node.id || toId === node.id) && edge.bip32Path) {
                    paths.push(edge.bip32Path);
                }
            });
        }
        
        return [...new Set(paths)]; // Remove duplicates
    }
    
    extractNodeId(str) {
        if (!str) return null;
        if (str.startsWith('#')) return str.slice(1);
        if (str.includes(' → ')) return str.split(' → ')[0].replace('#', '');
        return str;
    }
    
    getResolutionMethod(pattern) {
        // Determine result resolution method based on geometric type
        const methods = {
            'Tetrahedron': 'Unanimous consensus (4/4) - All execution blocks must agree',
            'Cube': 'Majority consensus (4/8) - Simple majority required',
            'Octahedron': 'Supermajority consensus (5/6) - Strong recommendation',
            'Dodecahedron': 'Near-unanimous consensus (18/20) - Strong prohibition',
            'Icosahedron': 'Supermajority consensus (10/12) - Strong recommendation',
            'Point': 'Single execution - No consensus needed'
        };
        
        return methods[pattern.geometricType] || 'Default resolution';
    }
    
    loadStoredPatterns() {
        try {
            const stored = localStorage.getItem('execution-patterns');
            return stored ? JSON.parse(stored) : [];
        } catch (e) {
            console.warn('Failed to load stored patterns:', e);
            return [];
        }
    }
    
    savePattern(pattern) {
        this.patterns.push(pattern);
        try {
            localStorage.setItem('execution-patterns', JSON.stringify(this.patterns.filter(p => p.sourceFile === 'local')));
        } catch (e) {
            console.warn('Failed to save pattern:', e);
        }
    }
    
    render(containerId) {
        const container = document.getElementById(containerId);
        if (!container) {
            console.error(`Container ${containerId} not found`);
            return;
        }
        
        if (this.patterns.length === 0) {
            container.innerHTML = '<p>No execution patterns found. Share a pattern to get started!</p>';
            return;
        }
        
        const html = this.patterns.map(pattern => this.renderPattern(pattern)).join('');
        container.innerHTML = html;
    }
    
    renderPattern(pattern) {
        const resolutionMethod = this.getResolutionMethod(pattern);
        
        return `
            <div class="pattern-card">
                <div class="pattern-header">
                    <span class="pattern-icon">${pattern.icon}</span>
                    <h3>${pattern.name}</h3>
                    <span class="geometric-badge ${pattern.geometricType.toLowerCase()}">${pattern.geometricType}</span>
                </div>
                
                ${pattern.description ? `<p class="pattern-description">${pattern.description}</p>` : ''}
                
                <div class="pattern-details">
                    ${pattern.bip32Path ? `
                        <div class="detail-item">
                            <strong>BIP32 Path:</strong>
                            <code>${pattern.bip32Path}</code>
                        </div>
                    ` : ''}
                    
                    <div class="detail-item">
                        <strong>Resolution Method:</strong>
                        ${resolutionMethod}
                    </div>
                    
                    ${pattern.executionBlocks.length > 0 ? `
                        <div class="detail-item">
                            <strong>Execution Blocks:</strong>
                            <ul>
                                ${pattern.executionBlocks.map(block => 
                                    `<li>${typeof block === 'string' ? block : block.name || block.type}</li>`
                                ).join('')}
                            </ul>
                        </div>
                    ` : ''}
                    
                    ${pattern.delegationPaths.length > 0 ? `
                        <div class="detail-item">
                            <strong>Delegation Paths:</strong>
                            <ul>
                                ${pattern.delegationPaths.map(path => `<li><code>${path}</code></li>`).join('')}
                            </ul>
                        </div>
                    ` : ''}
                    
                    ${pattern.githubRepo ? `
                        <div class="detail-item">
                            <strong>GitHub:</strong>
                            <a href="https://github.com/${pattern.githubRepo}" target="_blank">${pattern.githubRepo}</a>
                        </div>
                    ` : ''}
                    
                    ${pattern.provenanceChain ? `
                        <div class="detail-item">
                            <strong>Provenance Chain:</strong>
                            <code class="provenance-hash">${pattern.provenanceChain.substring(0, 16)}...</code>
                        </div>
                    ` : ''}
                </div>
                
                <div class="pattern-actions">
                    ${pattern.forumThreadId ? `
                        <a href="forum.html#thread-${pattern.forumThreadId}" class="btn btn-secondary">View Discussion</a>
                    ` : ''}
                    <a href="graph-viewer.html?pattern=${encodeURIComponent(pattern.patternId)}" class="btn btn-primary">View in Graph</a>
                </div>
            </div>
        `;
    }
}

// Export for use in other scripts
if (typeof module !== 'undefined' && module.exports) {
    module.exports = ExecutionPatterns;
}

