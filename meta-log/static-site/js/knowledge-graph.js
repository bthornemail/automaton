// Epistemic Knowledge Graph - Org-Roam-like in Pure JavaScript

class EpistemicKnowledgeGraph {
    constructor() {
        this.nodes = new Map(); // id -> node
        this.edges = new Map(); // id -> Set of connected node IDs
        this.tags = new Map(); // tag -> Set of node IDs
        this.contentIndex = new Map(); // searchable content
        this.lastSync = null;
    }
    
    // Generate unique ID (like Org-Roam's UUID)
    generateId() {
        return 'node-' + Date.now() + '-' + Math.random().toString(36).substr(2, 9);
    }
    
    // Ingest a document (like Org-Roam's auto-sync)
    ingestDocument(doc) {
        const node = {
            id: doc.id || this.generateId(),
            title: doc.title,
            content: doc.content || '',
            tags: doc.tags || [],
            metadata: doc.metadata || {},
            timestamp: doc.timestamp ? new Date(doc.timestamp) : new Date(),
            rumsfeld: doc.rumsfeld || {}, // KK, KU, UK, UU
            links: doc.links || [] // [[id:...][...]] style links
        };
        
        // Add to graph
        this.nodes.set(node.id, node);
        this.edges.set(node.id, new Set());
        
        // Index by tags
        node.tags.forEach(tag => {
            if (!this.tags.has(tag)) {
                this.tags.set(tag, new Set());
            }
            this.tags.get(tag).add(node.id);
        });
        
        // Extract links and create edges
        this.extractLinks(node);
        
        // Index content for search
        this.indexContent(node);
        
        this.lastSync = new Date();
        return node.id;
    }
    
    // Extract [[id:uuid][text]] style links (Org-Roam format)
    // Also supports CanvasL edge format and #references
    extractLinks(node) {
        const links = node.links || [];
        
        // Extract from content: [[id:uuid][text]]
        const linkRegex = /\[\[id:([^\]]+)\]\[([^\]]+)\]\]/g;
        let match;
        
        while ((match = linkRegex.exec(node.content)) !== null) {
            const targetId = match[1];
            links.push(targetId);
        }
        
        // Extract #references (CanvasL style)
        const refRegex = /#(\w+)/g;
        while ((match = refRegex.exec(node.content)) !== null) {
            const targetId = match[1];
            if (targetId !== node.id) { // Don't self-link
                links.push(targetId);
            }
        }
        
        // Create bidirectional edges
        links.forEach(targetId => {
            if (!this.edges.has(node.id)) {
                this.edges.set(node.id, new Set());
            }
            this.edges.get(node.id).add(targetId);
            
            if (!this.edges.has(targetId)) {
                this.edges.set(targetId, new Set());
            }
            this.edges.get(targetId).add(node.id);
        });
    }
    
    // Index content for semantic search
    indexContent(node) {
        const text = (node.title + ' ' + node.content).toLowerCase();
        const words = text.split(/\s+/).filter(w => w.length > 3);
        
        words.forEach(word => {
            if (!this.contentIndex.has(word)) {
                this.contentIndex.set(word, new Set());
            }
            this.contentIndex.get(word).add(node.id);
        });
    }
    
    // Query like Org-Roam: "find all UK paths to E8 nodes"
    query(queryString) {
        // Parse query: "UK paths to E8" -> { rumsfeld: 'UK', tags: ['E8'], path: true }
        const parsed = this.parseQuery(queryString);
        
        // Start with tag filter
        let candidates = new Set();
        if (parsed.tags.length > 0) {
            parsed.tags.forEach(tag => {
                const tagged = this.tags.get(tag) || new Set();
                tagged.forEach(id => candidates.add(id));
            });
        } else {
            // No tags = all nodes
            this.nodes.forEach((_, id) => candidates.add(id));
        }
        
        // Filter by Rumsfeld quadrant
        if (parsed.rumsfeld) {
            candidates = new Set([...candidates].filter(id => {
                const node = this.nodes.get(id);
                return node.rumsfeld && node.rumsfeld[parsed.rumsfeld];
            }));
        }
        
        // If path query, find connected nodes
        if (parsed.path) {
            candidates = this.findPaths(candidates, parsed.pathTarget);
        }
        
        // Semantic search if query text provided
        if (parsed.text) {
            candidates = this.semanticSearch(candidates, parsed.text);
        }
        
        return Array.from(candidates).map(id => this.nodes.get(id));
    }
    
    // Parse query string into structured query
    parseQuery(queryString) {
        const query = {
            text: queryString,
            tags: [],
            rumsfeld: null,
            path: false,
            pathTarget: null
        };
        
        // Extract Rumsfeld quadrants
        const rumsfeldMatch = queryString.match(/\b(KK|KU|UK|UU)\b/i);
        if (rumsfeldMatch) {
            query.rumsfeld = rumsfeldMatch[1].toUpperCase();
        }
        
        // Extract tags (words that might be tags)
        const tagCandidates = queryString.match(/\b(E8|Hopf|Merkaba|Quaternion|Octonion|Geometric|Consciousness)\b/gi);
        if (tagCandidates) {
            query.tags = tagCandidates.map(t => t.toLowerCase());
        }
        
        // Check for path queries
        if (queryString.toLowerCase().includes('path')) {
            query.path = true;
        }
        
        return query;
    }
    
    // Find paths between nodes
    findPaths(candidates, targetTag) {
        const result = new Set();
        
        candidates.forEach(startId => {
            const visited = new Set();
            const queue = [{ id: startId, depth: 0 }];
            
            while (queue.length > 0) {
                const { id, depth } = queue.shift();
                if (visited.has(id) || depth > 3) continue;
                visited.add(id);
                
                const node = this.nodes.get(id);
                if (node && targetTag && node.tags.includes(targetTag)) {
                    result.add(startId);
                    break;
                }
                
                const connections = this.edges.get(id) || new Set();
                connections.forEach(connectedId => {
                    if (!visited.has(connectedId)) {
                        queue.push({ id: connectedId, depth: depth + 1 });
                    }
                });
            }
        });
        
        return result;
    }
    
    // Generate RSS-like feed but with semantic filtering
    generateFeed(options = {}) {
        const {
            tags = [],
            rumsfeld = null,
            limit = 20,
            sortBy = 'timestamp',
            semanticQuery = null
        } = options;
        
        // Start with all nodes
        let results = Array.from(this.nodes.values());
        
        // Filter by tags
        if (tags.length > 0) {
            results = results.filter(node => 
                tags.some(tag => node.tags.includes(tag))
            );
        }
        
        // Filter by Rumsfeld quadrant
        if (rumsfeld) {
            results = results.filter(node => 
                node.rumsfeld && node.rumsfeld[rumsfeld]
            );
        }
        
        // Semantic filtering (expansive but selective)
        if (semanticQuery) {
            results = this.semanticFilter(results, semanticQuery);
        }
        
        // Sort
        results.sort((a, b) => {
            if (sortBy === 'timestamp') {
                return b.timestamp - a.timestamp;
            } else if (sortBy === 'relevance' && semanticQuery) {
                return this.relevanceScore(b, semanticQuery) - 
                       this.relevanceScore(a, semanticQuery);
            }
            return 0;
        });
        
        // Limit
        return results.slice(0, limit);
    }
    
    // Semantic search (expansive: finds related content)
    semanticSearch(candidates, query) {
        const queryTerms = query.toLowerCase().split(/\s+/);
        const scored = new Map();
        
        candidates.forEach(id => {
            const node = this.nodes.get(id);
            const score = this.relevanceScore(node, query);
            if (score > 0) {
                scored.set(id, score);
            }
        });
        
        // Return top results (selective)
        return Array.from(scored.entries())
            .sort((a, b) => b[1] - a[1])
            .slice(0, 20)
            .map(([id]) => id);
    }
    
    // Filter results by semantic relevance
    semanticFilter(results, query) {
        const scored = results.map(node => ({
            node,
            score: this.relevanceScore(node, query)
        }));
        
        return scored
            .filter(item => item.score > 0)
            .sort((a, b) => b.score - a.score)
            .map(item => item.node);
    }
    
    // Calculate relevance score
    relevanceScore(node, query) {
        const queryTerms = query.toLowerCase().split(/\s+/);
        let score = 0;
        
        // Title match (high weight)
        queryTerms.forEach(term => {
            if (node.title.toLowerCase().includes(term)) {
                score += 10;
            }
        });
        
        // Content match
        queryTerms.forEach(term => {
            const matches = (node.content.toLowerCase().match(new RegExp(term, 'g')) || []).length;
            score += matches;
        });
        
        // Tag match
        queryTerms.forEach(term => {
            if (node.tags.some(tag => tag.toLowerCase().includes(term))) {
                score += 5;
            }
        });
        
        return score;
    }
    
    // Generate graph visualization (like Org-Roam's graph export)
    generateGraph(centerNodeId, depth = 2) {
        const visited = new Set();
        const graph = { nodes: [], edges: [] };
        
        const traverse = (nodeId, currentDepth) => {
            if (currentDepth > depth || visited.has(nodeId)) return;
            
            visited.add(nodeId);
            const node = this.nodes.get(nodeId);
            if (!node) return;
            
            graph.nodes.push({
                id: nodeId,
                label: node.title,
                tags: node.tags,
                rumsfeld: node.rumsfeld
            });
            
            const connections = this.edges.get(nodeId) || new Set();
            connections.forEach(targetId => {
                if (!visited.has(targetId)) {
                    graph.edges.push({
                        source: nodeId,
                        target: targetId
                    });
                    traverse(targetId, currentDepth + 1);
                }
            });
        };
        
        traverse(centerNodeId, 0);
        return graph;
    }
    
    // Get node by ID
    getNode(id) {
        return this.nodes.get(id);
    }
    
    // Get connected nodes
    getConnected(nodeId) {
        const connections = this.edges.get(nodeId) || new Set();
        return Array.from(connections).map(id => this.nodes.get(id)).filter(n => n);
    }
}

// Feed Generator (RSS-like but semantic)
class EpistemicFeedGenerator {
    constructor(graph) {
        this.graph = graph;
    }
    
    // Generate feed with semantic filtering
    generate(options) {
        const items = this.graph.generateFeed(options);
        
        return {
            title: options.title || 'Epistemic Feed',
            description: options.description || 'Dynamically generated content',
            items: items.map(node => ({
                id: node.id,
                title: node.title,
                content: this.summarize(node),
                link: `#node-${node.id}`,
                timestamp: node.timestamp,
                tags: node.tags,
                rumsfeld: node.rumsfeld,
                related: this.findRelated(node.id, 3)
            }))
        };
    }
    
    // Find related nodes (expansive)
    findRelated(nodeId, count = 5) {
        const node = this.graph.nodes.get(nodeId);
        if (!node) return [];
        
        // Get connected nodes
        const connections = this.graph.edges.get(nodeId) || new Set();
        const related = Array.from(connections)
            .map(id => this.graph.nodes.get(id))
            .filter(n => n)
            .slice(0, count);
        
        return related.map(n => ({
            id: n.id,
            title: n.title,
            tags: n.tags
        }));
    }
    
    // Summarize content (selective - only relevant parts)
    summarize(node) {
        // Extract first paragraph or key sentences
        const sentences = node.content.split(/[.!?]+/).filter(s => s.trim().length > 0);
        if (sentences.length === 0) {
            return node.title;
        }
        return sentences.slice(0, 3).join('. ').trim() + '.';
    }
}

// Dynamic Content Renderer
class DynamicContentRenderer {
    constructor(graph, containerId) {
        this.graph = graph;
        this.container = document.getElementById(containerId);
        this.feedGenerator = new EpistemicFeedGenerator(graph);
        this.lastQuery = '';
        this.lastOptions = {};
    }
    
    // Render feed dynamically
    renderFeed(query, options = {}) {
        this.lastQuery = query;
        this.lastOptions = options;
        
        const feed = this.feedGenerator.generate({
            semanticQuery: query,
            ...options
        });
        
        const html = `
            <div class="epistemic-feed">
                <h2>${feed.title}</h2>
                <p>${feed.description}</p>
                <div class="feed-items">
                    ${feed.items.map(item => this.renderItem(item)).join('')}
                </div>
            </div>
        `;
        
        if (this.container) {
            this.container.innerHTML = html;
        }
        
        return feed;
    }
    
    renderItem(item) {
        return `
            <article class="feed-item" data-node-id="${item.id}">
                <h3><a href="${item.link}">${item.title}</a></h3>
                <p class="summary">${item.content}</p>
                <div class="metadata">
                    <span class="tags">${item.tags.map(t => `<span class="tag">${t}</span>`).join('')}</span>
                    <span class="rumsfeld">
                        ${Object.entries(item.rumsfeld || {}).map(([q, v]) => 
                            v ? `<span class="quadrant ${q.toLowerCase()}">${q}</span>` : ''
                        ).join('')}
                    </span>
                </div>
                ${item.related.length > 0 ? `
                    <div class="related">
                        <strong>Related:</strong>
                        ${item.related.map(r => `<a href="#node-${r.id}">${r.title}</a>`).join(', ')}
                    </div>
                ` : ''}
            </article>
        `;
    }
    
    // Auto-update feed (like RSS refresh)
    startAutoUpdate(interval = 30000) {
        setInterval(() => {
            // Re-query and update
            const currentQuery = this.lastQuery || '';
            this.renderFeed(currentQuery, this.lastOptions || {});
        }, interval);
    }
}

// Export for use in other scripts
if (typeof module !== 'undefined' && module.exports) {
    module.exports = { EpistemicKnowledgeGraph, EpistemicFeedGenerator, DynamicContentRenderer };
}

