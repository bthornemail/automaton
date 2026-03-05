// Waveform Sharing - GitHub integration with automaton-evolutions submodule
// Generates provenance chains and integrates patterns into the graph

class WaveformSharing {
    constructor() {
        this.githubRepo = 'bthornemail/automaton-evolutions';
        this.submodulePath = 'automaton-evolutions';
        this.submoduleBranch = 'meta-log';
        this.patterns = [];
    }
    
    async generateProvenanceChain(patternData) {
        // Generate Merkle DAG provenance chain
        // In a real implementation, this would use a proper Merkle tree library
        const data = JSON.stringify(patternData);
        const hash = await this.sha256(data);
        
        // Create provenance record
        const provenance = {
            input: patternData.input || [],
            operation: {
                type: patternData.operationType || 'execution-pattern',
                operator: patternData.operator || 'user',
                params: patternData.params || {}
            },
            output: patternData.output || [],
            cost_metrics: {
                computational: patternData.computationalCost || 0,
                memory: patternData.memoryCost || 0,
                entropy: patternData.entropy || 0
            },
            previous_hash: patternData.previousHash || null,
            record_hash: hash,
            timestamp: new Date().toISOString()
        };
        
        return provenance;
    }
    
    async sha256(message) {
        // Simple SHA-256 hash (in production, use crypto.subtle)
        const msgBuffer = new TextEncoder().encode(message);
        const hashBuffer = await crypto.subtle.digest('SHA-256', msgBuffer);
        const hashArray = Array.from(new Uint8Array(hashBuffer));
        const hashHex = hashArray.map(b => b.toString(16).padStart(2, '0')).join('');
        return hashHex;
    }
    
    async extractExecutionPattern(code, fileType) {
        // Extract execution pattern from code/CanvasL file
        const pattern = {
            name: '',
            description: '',
            executionBlocks: [],
            bip32Path: null,
            geometricType: 'Point'
        };
        
        if (fileType === 'canvasl') {
            // Parse CanvasL file
            const parser = new CanvasLParser();
            const parsed = parser.parse(code);
            
            if (parsed.nodes && parsed.nodes.length > 0) {
                const node = parsed.nodes[0];
                pattern.name = node.label || node.name || node.id;
                pattern.description = node.description || node.content || '';
                pattern.bip32Path = node.bip32Path || node.bip32 || null;
                pattern.geometricType = this.detectGeometricType(node);
                
                if (node.r5rsCall) {
                    pattern.executionBlocks.push({ type: 'r5rs', code: node.r5rsCall });
                }
                if (node.typescript) {
                    pattern.executionBlocks.push({ type: 'typescript', code: node.typescript });
                }
            }
        } else {
            // Extract from code (simple heuristic)
            pattern.name = this.extractNameFromCode(code);
            pattern.description = 'Execution pattern extracted from code';
            pattern.executionBlocks.push({ type: fileType, code: code });
        }
        
        return pattern;
    }
    
    extractNameFromCode(code) {
        // Try to extract function/class name
        const functionMatch = code.match(/(?:function|def|class)\s+(\w+)/);
        if (functionMatch) return functionMatch[1];
        
        const exportMatch = code.match(/export\s+(?:const|function|class)\s+(\w+)/);
        if (exportMatch) return exportMatch[1];
        
        return 'Unnamed Pattern';
    }
    
    detectGeometricType(node) {
        if (node.vertices) {
            const v = node.vertices;
            if (v === 4 && node.encoding === '{3,3}') return 'Tetrahedron';
            if (v === 8 && node.encoding === '{4,3}') return 'Cube';
            if (v === 6 && node.encoding === '{3,4}') return 'Octahedron';
        }
        return 'Point';
    }
    
    async createGitHubBranch(branchName, patternData) {
        // Instructions for creating a branch in the public repo
        // In a real implementation, this would use GitHub API
        const instructions = {
            repo: this.githubRepo,
            branch: branchName,
            submodulePath: this.submodulePath,
            steps: [
                `1. Fork or clone ${this.githubRepo}`,
                `2. Create a new branch: git checkout -b ${branchName}`,
                `3. Add your pattern files to the branch`,
                `4. Commit and push: git push origin ${branchName}`,
                `5. Create a pull request to merge into ${this.submoduleBranch} branch`
            ],
            apiUrl: `https://api.github.com/repos/${this.githubRepo}/git/refs/heads/${this.submoduleBranch}`
        };
        
        return instructions;
    }
    
    async submitPattern(patternData) {
        // Generate provenance chain
        const provenance = await this.generateProvenanceChain(patternData);
        
        // Create execution pattern object
        const executionPattern = {
            patternId: `pattern-${Date.now()}`,
            name: patternData.name,
            description: patternData.description,
            githubRepo: patternData.githubRepo || this.githubRepo,
            githubBranch: patternData.githubBranch || `pattern-${Date.now()}`,
            provenanceChain: provenance.record_hash,
            provenance: provenance,
            bip32Path: patternData.bip32Path,
            geometricType: patternData.geometricType || 'Point',
            executionBlocks: patternData.executionBlocks || [],
            delegationPaths: patternData.delegationPaths || [],
            sourceFile: 'user-submitted',
            timestamp: new Date().toISOString()
        };
        
        // Save to localStorage (in production, this would go to a backend)
        this.savePattern(executionPattern);
        
        // Get GitHub branch creation instructions
        const gitInstructions = await this.createGitHubBranch(
            executionPattern.githubBranch,
            patternData
        );
        
        return {
            pattern: executionPattern,
            gitInstructions: gitInstructions,
            nextSteps: [
                'Pattern saved locally',
                'Create branch in GitHub repo',
                'Pattern will be integrated into graph',
                'Forum thread will be created automatically'
            ]
        };
    }
    
    savePattern(pattern) {
        try {
            const stored = localStorage.getItem('execution-patterns');
            const patterns = stored ? JSON.parse(stored) : [];
            patterns.push(pattern);
            localStorage.setItem('execution-patterns', JSON.stringify(patterns));
            this.patterns.push(pattern);
        } catch (e) {
            console.error('Failed to save pattern:', e);
        }
    }
    
    async loadExistingEvolutions() {
        // Load existing evolutions from submodule (if accessible)
        // In a real implementation, this would fetch from GitHub API
        try {
            // Try to load from local submodule if available
            const response = await fetch(`/${this.submodulePath}/files/index.json`);
            if (response.ok) {
                const data = await response.json();
                return data.evolutions || [];
            }
        } catch (e) {
            console.warn('Could not load evolutions from submodule:', e);
        }
        
        // Fallback: return empty array
        return [];
    }
    
    renderSubmissionForm(containerId) {
        const container = document.getElementById(containerId);
        if (!container) return;
        
        container.innerHTML = `
            <form id="pattern-submission-form">
                <div class="form-group">
                    <label for="pattern-name">Pattern Name *</label>
                    <input type="text" id="pattern-name" required>
                </div>
                
                <div class="form-group">
                    <label for="pattern-description">Description</label>
                    <textarea id="pattern-description" rows="4"></textarea>
                </div>
                
                <div class="form-group">
                    <label for="pattern-code">Code / CanvasL Content *</label>
                    <textarea id="pattern-code" rows="10" required placeholder="Paste your code or CanvasL content here"></textarea>
                </div>
                
                <div class="form-group">
                    <label for="pattern-file-type">File Type</label>
                    <select id="pattern-file-type">
                        <option value="canvasl">CanvasL</option>
                        <option value="javascript">JavaScript</option>
                        <option value="typescript">TypeScript</option>
                        <option value="scheme">Scheme/R5RS</option>
                        <option value="python">Python</option>
                    </select>
                </div>
                
                <div class="form-group">
                    <label for="pattern-bip32">BIP32 Path (optional)</label>
                    <input type="text" id="pattern-bip32" placeholder="m/44'/0'/0'/0/0">
                </div>
                
                <div class="form-group">
                    <label for="pattern-geometric">Geometric Type</label>
                    <select id="pattern-geometric">
                        <option value="Point">Point</option>
                        <option value="Tetrahedron">Tetrahedron (MUST)</option>
                        <option value="Cube">Cube (MAY)</option>
                        <option value="Octahedron">Octahedron (SHOULD)</option>
                        <option value="Dodecahedron">Dodecahedron (MUST_NOT)</option>
                        <option value="Icosahedron">Icosahedron (RECOMMENDED)</option>
                    </select>
                </div>
                
                <div class="form-group">
                    <label for="pattern-github-repo">GitHub Repo (optional, defaults to ${this.githubRepo})</label>
                    <input type="text" id="pattern-github-repo" placeholder="${this.githubRepo}">
                </div>
                
                <button type="submit" class="btn btn-primary">Submit Pattern</button>
            </form>
            
            <div id="submission-result" style="display: none; margin-top: 20px;"></div>
        `;
        
        // Setup form handler
        document.getElementById('pattern-submission-form').addEventListener('submit', async (e) => {
            e.preventDefault();
            await this.handleSubmission();
        });
    }
    
    async handleSubmission() {
        const form = document.getElementById('pattern-submission-form');
        const resultDiv = document.getElementById('submission-result');
        
        const patternData = {
            name: document.getElementById('pattern-name').value,
            description: document.getElementById('pattern-description').value,
            code: document.getElementById('pattern-code').value,
            fileType: document.getElementById('pattern-file-type').value,
            bip32Path: document.getElementById('pattern-bip32').value || null,
            geometricType: document.getElementById('pattern-geometric').value,
            githubRepo: document.getElementById('pattern-github-repo').value || this.githubRepo
        };
        
        try {
            // Extract execution pattern
            const extracted = await this.extractExecutionPattern(patternData.code, patternData.fileType);
            
            // Merge extracted data with form data
            const finalPattern = {
                ...extracted,
                name: patternData.name || extracted.name,
                description: patternData.description || extracted.description,
                bip32Path: patternData.bip32Path || extracted.bip32Path,
                geometricType: patternData.geometricType || extracted.geometricType,
                githubRepo: patternData.githubRepo
            };
            
            // Submit pattern
            const result = await this.submitPattern(finalPattern);
            
            // Show result
            resultDiv.style.display = 'block';
            resultDiv.innerHTML = `
                <div class="success-message">
                    <h3>Pattern Submitted Successfully!</h3>
                    <p><strong>Pattern ID:</strong> ${result.pattern.patternId}</p>
                    <p><strong>Provenance Chain:</strong> <code>${result.pattern.provenanceChain.substring(0, 32)}...</code></p>
                    
                    <h4>Next Steps:</h4>
                    <ol>
                        ${result.nextSteps.map(step => `<li>${step}</li>`).join('')}
                    </ol>
                    
                    <h4>GitHub Branch Instructions:</h4>
                    <p>Repo: <code>${result.gitInstructions.repo}</code></p>
                    <p>Branch: <code>${result.gitInstructions.branch}</code></p>
                    <ol>
                        ${result.gitInstructions.steps.map(step => `<li>${step}</li>`).join('')}
                    </ol>
                    
                    <p><a href="execution-patterns.html" class="btn btn-primary">View All Patterns</a></p>
                </div>
            `;
            
            form.reset();
        } catch (e) {
            resultDiv.style.display = 'block';
            resultDiv.innerHTML = `
                <div class="error-message">
                    <h3>Error Submitting Pattern</h3>
                    <p>${e.message}</p>
                </div>
            `;
        }
    }
}

// Export for use in other scripts
if (typeof module !== 'undefined' && module.exports) {
    module.exports = WaveformSharing;
}

