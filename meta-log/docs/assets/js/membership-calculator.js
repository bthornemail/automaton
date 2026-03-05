// Membership Contribution Calculator

class MembershipCalculator {
    constructor() {
        this.tiers = {
            'vertex': { min: 0, max: 99, geometry: 'vertex', bip32: 'm/0/0/0/0/0' },
            'edge': { min: 100, max: 499, geometry: 'edge', bip32: 'm/0/0/0/0/1' },
            'face': { min: 500, max: 999, geometry: 'face', bip32: 'm/0/0/0/1/0' },
            'tetrahedron': { min: 1000, max: 4999, geometry: 'tetrahedron', bip32: 'm/0/0/1/0/0' },
            'cube': { min: 5000, max: 9999, geometry: 'cube', bip32: 'm/0/1/0/0/0' },
            'icosahedron': { min: 10000, max: Infinity, geometry: 'icosahedron', bip32: 'm/1/0/0/0/0' }
        };
    }
    
    calculateTier(amount) {
        for (const [tierName, tier] of Object.entries(this.tiers)) {
            if (amount >= tier.min && amount <= tier.max) {
                return {
                    tier: tierName,
                    geometry: tier.geometry,
                    bip32Path: tier.bip32,
                    accessLevel: this.getAccessLevel(tierName)
                };
            }
        }
        return null;
    }
    
    getAccessLevel(tier) {
        const levels = {
            'vertex': 1,
            'edge': 2,
            'face': 3,
            'tetrahedron': 4,
            'cube': 5,
            'icosahedron': 6
        };
        return levels[tier] || 0;
    }
    
    getAccessDocuments(tier) {
        const accessMap = {
            'vertex': ['root.json'],
            'edge': ['root.json', 'service.json'],
            'face': ['root.json', 'service.json', 'token.json'],
            'tetrahedron': ['root.json', 'service.json', 'token.json', 'marketplace.json'],
            'cube': ['root.json', 'service.json', 'token.json', 'marketplace.json', 'categories.canvasl'],
            'icosahedron': ['root.json', 'service.json', 'token.json', 'marketplace.json', 'categories.canvasl', 'federated-rbac.canvasl', 'university.json']
        };
        return accessMap[tier] || [];
    }
    
    formatBIP32Path(path) {
        return `m/${path.split('/').slice(1).join('/')}`;
    }
}

// Initialize calculator
const membershipCalculator = new MembershipCalculator();

// Form handler
document.addEventListener('DOMContentLoaded', () => {
    const amountInput = document.getElementById('contribution-amount');
    const tierDisplay = document.getElementById('tier-display');
    const pathDisplay = document.getElementById('bip32-path');
    const accessDisplay = document.getElementById('access-documents');
    
    if (amountInput && tierDisplay) {
        amountInput.addEventListener('input', (e) => {
            const amount = parseFloat(e.target.value) || 0;
            const result = membershipCalculator.calculateTier(amount);
            
            if (result) {
                tierDisplay.textContent = result.tier.charAt(0).toUpperCase() + result.tier.slice(1);
                tierDisplay.className = `tier-${result.geometry}`;
                
                if (pathDisplay) {
                    pathDisplay.textContent = result.bip32Path;
                }
                
                if (accessDisplay) {
                    const docs = membershipCalculator.getAccessDocuments(result.tier);
                    accessDisplay.innerHTML = docs.map(doc => 
                        `<li><span class="doc-icon">📄</span><span class="doc-name">${doc}</span><span class="access-badge">Access Granted</span></li>`
                    ).join('');
                }
            }
        });
    }
});

