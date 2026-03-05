// Dynamic Content Loader - Expansive yet Selective Feed System

// Global knowledge graph instance
let globalKnowledgeGraph = null;

// Load documents from multiple sources (expansive)
// Supports both CanvasL (.canvasl) and JSON formats
async function loadDocuments() {
    if (!globalKnowledgeGraph) {
        globalKnowledgeGraph = new EpistemicKnowledgeGraph();
    }
    
    // CanvasL sources (native format - preferred)
    const canvaslSources = [
        'data/documents.canvasl',
        'data/research-papers.canvasl',
        'data/wiki-entries.canvasl',
        'data/categories.canvasl',
        'data/federated-rbac.canvasl'
    ];
    
    // JSON sources (fallback/legacy)
    const jsonSources = [
        'data/documents.json',
        'data/research-papers.json',
        'data/wiki-entries.json'
    ];
    
    // Don't set basePath - paths are already relative from root
    const loader = new CanvasLLoader('');
    
    // Try CanvasL first (native format)
    for (const source of canvaslSources) {
        try {
            const parsed = await loader.load(source);
            const nodes = CanvasLParser.toKnowledgeGraphNodes(parsed);
            nodes.forEach(node => globalKnowledgeGraph.ingestDocument(node));
        } catch (e) {
            // CanvasL not found, try JSON fallback
            console.log(`CanvasL ${source} not found, trying JSON fallback`);
        }
    }
    
    // Fallback to JSON if CanvasL not available
    for (const source of jsonSources) {
        try {
            const response = await fetch(source);
            if (response.ok) {
                const docs = await response.json();
                if (Array.isArray(docs)) {
                    docs.forEach(doc => globalKnowledgeGraph.ingestDocument(doc));
                }
            }
        } catch (e) {
            console.log(`Source ${source} not found`);
        }
    }
    
    // If no documents loaded, create sample data
    if (globalKnowledgeGraph.nodes.size === 0) {
        createSampleDocuments();
    }
}

// Create sample documents for demonstration
function createSampleDocuments() {
    const sampleDocs = [
        {
            id: 'e8-lattice',
            title: 'E8 Lattice Structure',
            content: 'The E8 lattice contains 240 roots organized in the exceptional Lie algebra structure. This forms the base space for the Merkaba Metatron complex.',
            tags: ['E8', 'geometric', 'lattice'],
            rumsfeld: { KK: true, KU: false, UK: false, UU: false },
            links: ['hopf-fibrations']
        },
        {
            id: 'hopf-fibrations',
            title: 'Hopf Fibrations as Epistemic Bundles',
            content: 'The three classical Hopf fibrations provide a natural topological framework for Rumsfeld epistemic quadrants. S¹ → S³ → S², S³ → S⁷ → S⁴, and S⁷ → S¹⁵ → S⁸.',
            tags: ['Hopf', 'topology', 'epistemic'],
            rumsfeld: { KK: true, KU: true, UK: true, UU: false },
            links: ['e8-lattice', 'merkaba-structure']
        },
        {
            id: 'merkaba-structure',
            title: 'Merkaba Lightcone Dynamics',
            content: 'The Merkaba consists of two counter-rotating tetrahedra forming a pointer system for navigating documents in E8 space.',
            tags: ['Merkaba', 'geometric', 'consciousness'],
            rumsfeld: { KK: true, KU: false, UK: true, UU: true },
            links: ['hopf-fibrations']
        },
        {
            id: 'quaternion-forms',
            title: 'Quaternionic Document Forms',
            content: 'Each quaternion form consists of 4 documents: w + xi + yj + zk. These form the S³ fiber in the quaternionic Hopf fibration.',
            tags: ['quaternion', 'sheaf', 'S3'],
            rumsfeld: { KK: true, KU: true, UK: false, UU: false },
            links: ['hopf-fibrations']
        },
        {
            id: 'octonion-tries',
            title: 'Octonion Message Tries',
            content: 'Octonion message tries consist of 7-8 document components in a non-associative structure. These form the S⁷ fiber in the octonionic Hopf fibration.',
            tags: ['octonion', 'sheaf', 'S7'],
            rumsfeld: { KK: false, KU: true, UK: true, UU: true },
            links: ['hopf-fibrations', 'quaternion-forms']
        },
        {
            id: 'geometric-consensus',
            title: 'Geometric Consensus Voting',
            content: 'Polyhedral voting system where each shape represents a consensus level: Tetrahedron (MUST), Cube (MAY), Octahedron (SHOULD).',
            tags: ['governance', 'consensus', 'geometric'],
            rumsfeld: { KK: true, KU: false, UK: false, UU: false },
            links: []
        },
        {
            id: 'asabiyyah-governance',
            title: 'Asabiyyah Social Solidarity',
            content: 'Asabiyyah is social solidarity and group cohesion - the bonds that hold a community together. Forms the foundation of membership governance.',
            tags: ['governance', 'asabiyyah', 'membership'],
            rumsfeld: { KK: true, KU: true, UK: false, UU: false },
            links: ['geometric-consensus']
        },
        {
            id: 'bip32-access',
            title: 'BIP32 Federated Access Paths',
            content: 'Membership tiers grant access via BIP32 derivation paths: m/domain/org/dept/project/individual. Maps to geometric structures.',
            tags: ['BIP32', 'federation', 'access-control'],
            rumsfeld: { KK: true, KU: false, UK: false, UU: false },
            links: ['asabiyyah-governance']
        }
    ];
    
    sampleDocs.forEach(doc => {
        globalKnowledgeGraph.ingestDocument(doc);
    });
}

// Initialize dynamic content system
document.addEventListener('DOMContentLoaded', async () => {
    // Initialize knowledge graph
    globalKnowledgeGraph = new EpistemicKnowledgeGraph();
    
    // Load CanvasL parser first
    if (typeof CanvasLParser === 'undefined') {
        console.warn('CanvasL parser not loaded - falling back to JSON only');
    }
    
    // Load documents from multiple sources (expansive)
    // Supports CanvasL (native) and JSON (fallback)
    await loadDocuments();
    
    // Generate feeds on pages
    const feedContainers = document.querySelectorAll('[data-feed-query]');
    feedContainers.forEach(container => {
        const query = container.dataset.feedQuery || '';
        const limit = parseInt(container.dataset.limit || '10');
        const renderer = new DynamicContentRenderer(globalKnowledgeGraph, container.id);
        
        renderer.renderFeed(query, {
            limit: limit,
            sortBy: 'relevance'
        });
        
        // Auto-update if requested
        if (container.dataset.autoUpdate === 'true') {
            renderer.startAutoUpdate(30000); // 30 seconds
        }
    });
    
    // Query interface (if exists)
    const queryInput = document.getElementById('epistemic-query');
    const queryButton = document.getElementById('epistemic-query-button');
    const queryResults = document.getElementById('epistemic-query-results');
    
    if (queryInput && queryButton && queryResults) {
        queryButton.addEventListener('click', () => {
            const query = queryInput.value;
            const results = globalKnowledgeGraph.query(query);
            
            queryResults.innerHTML = `
                <h3>Query Results: "${query}"</h3>
                <p>Found ${results.length} nodes</p>
                <ul>
                    ${results.map(node => `
                        <li>
                            <strong>${node.title}</strong>
                            <br>Tags: ${node.tags.join(', ')}
                            <br>Rumsfeld: ${Object.entries(node.rumsfeld || {}).filter(([_, v]) => v).map(([q]) => q).join(', ')}
                        </li>
                    `).join('')}
                </ul>
            `;
        });
    }
});

// Export for global access
window.EpistemicKnowledgeGraph = EpistemicKnowledgeGraph;
window.EpistemicFeedGenerator = EpistemicFeedGenerator;
window.DynamicContentRenderer = DynamicContentRenderer;
window.loadDocuments = loadDocuments;

