// Geometric Consensus Voting UI

class GeometricConsensus {
    constructor() {
        this.votes = {
            'tetrahedron': 0,  // MUST (required)
            'cube': 0,         // MAY (optional)
            'octahedron': 0,   // SHOULD (recommended)
            'dodecahedron': 0, // CONSIDER (suggested)
            'icosahedron': 0   // AVOID (discouraged)
        };
        this.thresholds = {
            'tetrahedron': 0.75,  // 75% required
            'cube': 0.50,         // 50% required
            'octahedron': 0.60,   // 60% required
            'dodecahedron': 0.40, // 40% required
            'icosahedron': 0.25   // 25% required
        };
    }
    
    vote(option, voterId) {
        if (this.votes.hasOwnProperty(option)) {
            this.votes[option]++;
            this.updateDisplay();
            return true;
        }
        return false;
    }
    
    getConsensus() {
        const totalVotes = Object.values(this.votes).reduce((a, b) => a + b, 0);
        if (totalVotes === 0) return null;
        
        const results = {};
        for (const [option, count] of Object.entries(this.votes)) {
            const percentage = count / totalVotes;
            const threshold = this.thresholds[option];
            results[option] = {
                count: count,
                percentage: percentage,
                threshold: threshold,
                passed: percentage >= threshold
            };
        }
        
        return results;
    }
    
    updateDisplay() {
        const results = this.getConsensus();
        if (!results) return;
        
        // Update vote counts
        for (const [option, data] of Object.entries(results)) {
            const element = document.getElementById(`vote-${option}`);
            if (element) {
                const countEl = element.querySelector('.vote-count');
                const progressEl = element.querySelector('.vote-progress');
                
                if (countEl) {
                    countEl.textContent = `${data.count} votes (${(data.percentage * 100).toFixed(1)}%)`;
                }
                
                if (progressEl) {
                    progressEl.style.width = `${data.percentage * 100}%`;
                    progressEl.classList.toggle('passed', data.passed);
                }
            }
        }
        
        // Update threshold indicator
        const thresholdEl = document.getElementById('consensus-threshold');
        if (thresholdEl) {
            const highestOption = Object.entries(results)
                .sort((a, b) => b[1].percentage - a[1].percentage)[0];
            
            if (highestOption[1].passed) {
                thresholdEl.textContent = `Consensus reached: ${highestOption[0]} (${(highestOption[1].percentage * 100).toFixed(1)}%)`;
                thresholdEl.className = 'threshold-indicator passed';
            } else {
                thresholdEl.textContent = `Consensus pending: ${highestOption[0]} needs ${((highestOption[1].threshold - highestOption[1].percentage) * 100).toFixed(1)}% more`;
                thresholdEl.className = 'threshold-indicator pending';
            }
        }
    }
}

// Initialize voting system
let consensusSystem = null;

document.addEventListener('DOMContentLoaded', () => {
    consensusSystem = new GeometricConsensus();
    
    // Attach vote handlers
    const voteOptions = document.querySelectorAll('.vote-option');
    voteOptions.forEach(option => {
        option.addEventListener('click', () => {
            const optionType = option.dataset.option;
            if (optionType && consensusSystem) {
                consensusSystem.vote(optionType, 'user-' + Date.now());
                option.classList.add('selected');
                
                // Remove selection from others
                voteOptions.forEach(opt => {
                    if (opt !== option) {
                        opt.classList.remove('selected');
                    }
                });
            }
        });
    });
});

