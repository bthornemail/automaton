// Membership Categories - Category-Based Access Points System

class MembershipCategories {
    constructor() {
        this.categories = [];
        this.accessPoints = new Map();
        // Don't set basePath - paths are already relative from root
        this.loader = typeof CanvasLLoader !== 'undefined' ? new CanvasLLoader('') : null;
    }
    
    async loadCategories() {
        try {
            if (this.loader) {
                const parsed = await this.loader.load('data/categories.canvasl');
                this.categories = parsed.nodes.filter(n => n.type === 'economic-category');
            } else {
                // Fallback: try direct fetch
                const response = await fetch('data/categories.canvasl');
                if (response.ok) {
                    const text = await response.text();
                    const parser = new CanvasLParser();
                    const parsed = parser.parse(text);
                    this.categories = parsed.nodes.filter(n => n.type === 'economic-category');
                } else {
                    throw new Error('Failed to load categories');
                }
            }
            this.buildAccessPoints();
        } catch (e) {
            console.warn('Failed to load categories from CanvasL, using sample data:', e);
            this.loadSampleCategories();
        }
    }
    
    buildAccessPoints() {
        // Map each category to Hopf fibration access points
        this.categories.forEach(category => {
            const accessPoints = this.createAccessPointsForCategory(category);
            this.accessPoints.set(category.id, accessPoints);
        });
    }
    
    createAccessPointsForCategory(category) {
        // Create access points organized by Hopf patterns
        const subcategories = category.subcategories || [];
        const categoryName = category.id.replace('category/', '');
        
        return {
            // Complex Sheaf (S¹ → S³ → S²): Basic documents (2 documents)
            complex: {
                documents: this.createDocumentsForCategory(category.id, 'complex', 2),
                examples: this.createExamplesForCategory(categoryName, 'basic'),
                tier: 'vertex', // Free tier
                description: 'Basic documents and introductory examples'
            },
            
            // Quaternionic Sheaf (S³ → S⁷ → S⁴): Intermediate resources (4 documents)
            quaternionic: {
                documents: this.createDocumentsForCategory(category.id, 'quaternionic', 4),
                examples: this.createExamplesForCategory(categoryName, 'intermediate'),
                demos: this.createDemosForCategory(categoryName),
                tier: 'face', // Paid tier
                description: 'Intermediate resources with interactive demos'
            },
            
            // Octonionic Sheaf (S⁷ → S¹⁵ → S⁸): Advanced resources (8 documents)
            octonionic: {
                documents: this.createDocumentsForCategory(category.id, 'octonionic', 8),
                examples: this.createExamplesForCategory(categoryName, 'advanced'),
                demos: this.createDemosForCategory(categoryName, 'advanced'),
                useCases: this.createUseCasesForCategory(categoryName),
                forum: this.createForumForCategory(category.id),
                tier: 'icosahedron', // Premium tier
                description: 'Advanced resources, use cases, and forum access'
            },
            
            subcategories: subcategories
        };
    }
    
    createDocumentsForCategory(categoryId, sheafType, count) {
        const docs = [];
        const categoryName = categoryId.replace('category/', '');
        for (let i = 0; i < count; i++) {
            docs.push({
                id: `${categoryId}-${sheafType}-doc-${i + 1}`,
                title: `${sheafType.charAt(0).toUpperCase() + sheafType.slice(1)} Document ${i + 1}: ${categoryName}`,
                path: `merkaba-metatron/${sheafType}-sheaf/documents/${categoryName}/${i + 1}.html`,
                type: sheafType,
                category: categoryName
            });
        }
        return docs;
    }
    
    createExamplesForCategory(categoryName, level) {
        return [
            {
                id: `${categoryName}-example-${level}`,
                title: `${level.charAt(0).toUpperCase() + level.slice(1)} Example: ${categoryName} Implementation`,
                description: `Real-world example of ${categoryName} implementation at ${level} level`,
                path: `examples/${categoryName}/${level}/example.html`,
                level: level
            }
        ];
    }
    
    createDemosForCategory(categoryName, level = 'intermediate') {
        return [
            {
                id: `${categoryName}-demo-${level}`,
                title: `Interactive Demo: ${categoryName}`,
                description: `Live demonstration of ${categoryName} capabilities using geometric consciousness computing`,
                path: `demos/${categoryName}/demo.html`,
                level: level
            }
        ];
    }
    
    createUseCasesForCategory(categoryName) {
        // Multi-level societal validation
        return {
            individual: [
                { 
                    title: `Personal ${categoryName} Application`, 
                    description: `How individuals can use ${categoryName} for personal benefit and consciousness development`,
                    impact: 'Personal growth and skill development'
                }
            ],
            community: [
                { 
                    title: `${categoryName} Community Impact`, 
                    description: `How ${categoryName} benefits local communities and enables resource sharing`,
                    impact: 'Community coordination and resource optimization'
                }
            ],
            enterprise: [
                { 
                    title: `${categoryName} Business Application`, 
                    description: `Enterprise use cases for ${categoryName} in business operations`,
                    impact: 'Business process optimization and team coordination'
                }
            ],
            societal: [
                { 
                    title: `${categoryName} Societal Transformation`, 
                    description: `Broader societal impact of ${categoryName} applications`,
                    impact: 'Infrastructure development and public service optimization'
                }
            ]
        };
    }
    
    createForumForCategory(categoryId) {
        const categoryName = categoryId.replace('category/', '');
        return {
            id: `forum-${categoryId}`,
            name: `${categoryName} Discussion Forum`,
            threads: [],
            path: `forum/${categoryName}/index.html`,
            description: `Community forum for ${categoryName} examples, demos, and use cases`
        };
    }
    
    renderCategoryGrid(container) {
        if (this.categories.length === 0) {
            container.innerHTML = '<p>Loading categories...</p>';
            return;
        }
        
        const html = this.categories.map(category => {
            const accessPoints = this.accessPoints.get(category.id);
            const subcategoryCount = (category.subcategories || []).length;
            const categoryName = category.id.replace('category/', '');
            
            return `
                <div class="category-card" data-category-id="${category.id}">
                    <h3>${categoryName}</h3>
                    <p class="subcategory-count">${subcategoryCount} subcategories available</p>
                    
                    <div class="hopf-pattern-indicator">
                        <span>Hopf Pattern:</span>
                        <span class="pattern">S¹→S³→S² | S³→S⁷→S⁴ | S⁷→S¹⁵→S⁸</span>
                    </div>
                    
                    <div class="category-access-points">
                        <h4>Access Points:</h4>
                        ${this.renderAccessPoints(accessPoints)}
                    </div>
                    
                    <a href="category/${categoryName.toLowerCase().replace(/\s+/g, '-')}.html" class="btn btn-primary" style="margin-top: 1rem; display: inline-block;">
                        Explore Category →
                    </a>
                </div>
            `;
        }).join('');
        
        container.innerHTML = html;
    }
    
    renderAccessPoints(accessPoints) {
        if (!accessPoints) return '<p>No access points available</p>';
        
        const points = [];
        
        // Complex sheaf (basic)
        const complexCount = accessPoints.complex.documents.length + accessPoints.complex.examples.length;
        points.push({
            name: 'Basic Documents (Complex Sheaf)',
            count: complexCount,
            tier: accessPoints.complex.tier,
            description: accessPoints.complex.description
        });
        
        // Quaternionic sheaf (intermediate)
        const quatCount = accessPoints.quaternionic.documents.length + 
                         accessPoints.quaternionic.examples.length + 
                         accessPoints.quaternionic.demos.length;
        points.push({
            name: 'Intermediate Resources (Quaternionic)',
            count: quatCount,
            tier: accessPoints.quaternionic.tier,
            description: accessPoints.quaternionic.description
        });
        
        // Octonionic sheaf (advanced)
        const octCount = accessPoints.octonionic.documents.length + 
                        accessPoints.octonionic.examples.length + 
                        accessPoints.octonionic.demos.length + 
                        Object.values(accessPoints.octonionic.useCases).flat().length;
        points.push({
            name: 'Advanced Resources + Forum (Octonionic)',
            count: octCount,
            tier: accessPoints.octonionic.tier,
            description: accessPoints.octonionic.description
        });
        
        return points.map(point => `
            <div class="access-point" title="${point.description}">
                <span class="point-name">${point.name} (${point.count} items)</span>
                <span class="tier-badge">${point.tier}</span>
            </div>
        `).join('');
    }
    
    loadSampleCategories() {
        // Fallback sample data based on actual categories
        this.categories = [
            {
                id: 'category/Home Services',
                type: 'economic-category',
                subcategories: ['Plumbing', 'Electrical', 'Roofing', 'HVAC', 'Home Cleaning', 'Lawn Care', 'Landscaping']
            },
            {
                id: 'category/Auto & Mechanical Services',
                type: 'economic-category',
                subcategories: ['Auto Repair', 'Mobile Mechanic', 'Brake Services', 'Tire Services', 'Roadside Assistance']
            },
            {
                id: 'category/Small Business Services',
                type: 'economic-category',
                subcategories: ['IT & Tech Support', 'Graphic & Web Design', 'Digital Marketing', 'Bookkeeping', 'Legal Services']
            },
            {
                id: 'category/Transportation & Logistics',
                type: 'economic-category',
                subcategories: ['Local Courier', 'Package Delivery', 'Ride Share', 'Moving Services', 'Freight Transport']
            }
        ];
        this.buildAccessPoints();
    }
    
    // Get access points for a specific category
    getAccessPoints(categoryId) {
        return this.accessPoints.get(categoryId);
    }
    
    // Get all categories
    getAllCategories() {
        return this.categories;
    }
}

// Initialize on page load
if (typeof window !== 'undefined') {
    window.MembershipCategories = MembershipCategories;
}

// Auto-initialize if DOM is ready
if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', async () => {
        if (document.getElementById('category-grid')) {
            const categories = new MembershipCategories();
            await categories.loadCategories();
            categories.renderCategoryGrid(document.getElementById('category-grid'));
            window.membershipCategories = categories;
        }
    });
} else {
    // DOM already ready
    if (document.getElementById('category-grid')) {
        (async () => {
            const categories = new MembershipCategories();
            await categories.loadCategories();
            categories.renderCategoryGrid(document.getElementById('category-grid'));
            window.membershipCategories = categories;
        })();
    }
}

