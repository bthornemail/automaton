// Collaboration Forum - Execution pattern threads with geometric consensus voting
// Removed tier-based access, focuses on pattern discussion and validation

class CollaborationForum {
    constructor() {
        this.threads = new Map();
        this.patternThreads = new Map(); // Map patternId -> threadId
        this.consensusVotes = new Map(); // Map threadId -> votes
    }
    
    createThread(patternId, title, content, authorId) {
        const thread = {
            id: 'thread-' + Date.now() + '-' + Math.random().toString(36).substr(2, 9),
            patternId: patternId,
            title: title,
            content: content,
            author: authorId,
            timestamp: Date.now(),
            replies: [],
            consensusType: null, // Will be set based on votes
            votes: {
                tetrahedron: 0, // MUST (4/4)
                cube: 0,        // MAY (4/8)
                octahedron: 0,  // SHOULD (5/6)
                dodecahedron: 0, // MUST_NOT (18/20)
                icosahedron: 0   // RECOMMENDED (10/12)
            }
        };
        
        this.threads.set(thread.id, thread);
        
        // Link pattern to thread
        if (patternId) {
            this.patternThreads.set(patternId, thread.id);
        }
        
        return thread;
    }
    
    // Auto-create thread for execution pattern
    createPatternThread(pattern) {
        const thread = this.createThread(
            pattern.patternId,
            `Discussion: ${pattern.name}`,
            `Execution pattern: ${pattern.name}\n\n${pattern.description || ''}\n\nBIP32 Path: ${pattern.bip32Path || 'N/A'}\nGeometric Type: ${pattern.geometricType}`,
            'system'
        );
        
        // Initialize consensus votes
        this.consensusVotes.set(thread.id, []);
        
        return thread;
    }
    
    addReply(threadId, content, authorId) {
        const thread = this.threads.get(threadId);
        if (thread) {
            const reply = {
                id: 'reply-' + Date.now(),
                content: content,
                author: authorId,
                timestamp: Date.now()
            };
            thread.replies.push(reply);
            return reply;
        }
        return null;
    }
    
    voteOnPattern(threadId, geometricType, authorId) {
        // Geometric consensus voting
        const validTypes = ['tetrahedron', 'cube', 'octahedron', 'dodecahedron', 'icosahedron'];
        if (!validTypes.includes(geometricType.toLowerCase())) {
            throw new Error(`Invalid geometric type: ${geometricType}`);
        }
        
        const thread = this.threads.get(threadId);
        if (!thread) {
            throw new Error(`Thread not found: ${threadId}`);
        }
        
        // Check if user already voted
        const votes = this.consensusVotes.get(threadId) || [];
        const existingVote = votes.find(v => v.author === authorId);
        
        if (existingVote) {
            // Update existing vote
            const oldType = existingVote.geometricType;
            thread.votes[oldType] = Math.max(0, thread.votes[oldType] - 1);
            existingVote.geometricType = geometricType;
        } else {
            // Add new vote
            votes.push({
                author: authorId,
                geometricType: geometricType,
                timestamp: Date.now()
            });
        }
        
        // Update vote counts
        thread.votes[geometricType] = (thread.votes[geometricType] || 0) + 1;
        this.consensusVotes.set(threadId, votes);
        
        // Determine consensus type
        thread.consensusType = this.determineConsensus(thread.votes);
        
        return {
            votes: thread.votes,
            consensusType: thread.consensusType,
            consensusMet: this.checkConsensusThreshold(thread.consensusType, thread.votes)
        };
    }
    
    determineConsensus(votes) {
        // Determine which geometric type has the most votes
        let maxVotes = 0;
        let consensusType = null;
        
        for (const [type, count] of Object.entries(votes)) {
            if (count > maxVotes) {
                maxVotes = count;
                consensusType = type;
            }
        }
        
        return consensusType;
    }
    
    checkConsensusThreshold(consensusType, votes) {
        if (!consensusType) return false;
        
        const thresholds = {
            tetrahedron: 4,    // MUST: 4/4 unanimous
            cube: 4,           // MAY: 4/8 majority
            octahedron: 5,     // SHOULD: 5/6 supermajority
            dodecahedron: 18,  // MUST_NOT: 18/20 near-unanimous
            icosahedron: 10    // RECOMMENDED: 10/12 supermajority
        };
        
        const threshold = thresholds[consensusType] || 0;
        const currentVotes = votes[consensusType] || 0;
        
        return currentVotes >= threshold;
    }
    
    getConsensusLabel(consensusType) {
        const labels = {
            tetrahedron: 'MUST (Unanimous - 4/4)',
            cube: 'MAY (Majority - 4/8)',
            octahedron: 'SHOULD (Supermajority - 5/6)',
            dodecahedron: 'MUST_NOT (Near-unanimous - 18/20)',
            icosahedron: 'RECOMMENDED (Supermajority - 10/12)'
        };
        return labels[consensusType] || 'No consensus';
    }
    
    verifyProvenanceChain(threadId, provenanceHash) {
        // Verify provenance chain (simplified - in production would verify Merkle DAG)
        const thread = this.threads.get(threadId);
        if (!thread) return false;
        
        // In a real implementation, this would verify the Merkle DAG
        // For now, just check if it's a valid hash format
        return /^[a-f0-9]{64}$/i.test(provenanceHash);
    }
    
    renderForum(container) {
        const html = `
            <div class="forum-interface">
                <div class="forum-header">
                    <h3>Collaboration Forum</h3>
                    <p>Discuss and validate execution patterns with geometric consensus voting</p>
                </div>
                <div class="forum-stats">
                    <span>${this.threads.size} Threads</span>
                    <span>${Array.from(this.threads.values()).reduce((sum, t) => sum + t.replies.length, 0)} Replies</span>
                    <span>${Array.from(this.consensusVotes.values()).flat().length} Votes</span>
                </div>
                <div class="forum-threads" id="forum-threads">
                    ${this.renderThreads()}
                </div>
            </div>
        `;
        container.innerHTML = html;
        
        // Attach event listeners
        this.attachForumListeners();
    }
    
    attachForumListeners() {
        // Attach reply handlers
        document.querySelectorAll('.reply-btn').forEach(btn => {
            btn.addEventListener('click', (e) => {
                const threadId = e.target.dataset.threadId;
                const content = prompt('Enter your reply:');
                if (content) {
                    const authorId = this.getCurrentAuthorId();
                    this.addReply(threadId, content, authorId);
                    this.renderForum(document.getElementById('forum-container') || 
                                   document.querySelector('.forum-interface')?.parentElement);
                }
            });
        });
        
        // Attach vote handlers
        document.querySelectorAll('.vote-btn').forEach(btn => {
            btn.addEventListener('click', (e) => {
                const threadId = e.target.dataset.threadId;
                const geometricType = e.target.dataset.geometricType;
                const authorId = this.getCurrentAuthorId();
                
                try {
                    const result = this.voteOnPattern(threadId, geometricType, authorId);
                    alert(`Vote recorded! Consensus: ${this.getConsensusLabel(result.consensusType)}\nThreshold met: ${result.consensusMet ? 'Yes' : 'No'}`);
                    this.renderForum(document.getElementById('forum-container') || 
                                   document.querySelector('.forum-interface')?.parentElement);
                } catch (error) {
                    alert(`Error: ${error.message}`);
                }
            });
        });
    }
    
    renderThreads() {
        if (this.threads.size === 0) {
            return `
                <div class="empty-forum">
                    <p>No threads yet. Execution pattern threads will be created automatically when patterns are shared.</p>
                </div>
            `;
        }
        
        return Array.from(this.threads.values())
            .sort((a, b) => b.timestamp - a.timestamp)
            .map(thread => this.renderThread(thread))
            .join('');
    }
    
    renderThread(thread) {
        const consensusInfo = thread.consensusType ? 
            `<div class="consensus-info">
                <strong>Current Consensus:</strong> ${this.getConsensusLabel(thread.consensusType)}
                ${this.checkConsensusThreshold(thread.consensusType, thread.votes) ? 
                    '<span class="consensus-met">✓ Threshold Met</span>' : 
                    '<span class="consensus-pending">Threshold not met</span>'}
            </div>` : '';
        
        const voteButtons = `
            <div class="vote-buttons">
                <button class="vote-btn btn btn-small" data-thread-id="${thread.id}" data-geometric-type="tetrahedron">
                    MUST (Tetrahedron)
                </button>
                <button class="vote-btn btn btn-small" data-thread-id="${thread.id}" data-geometric-type="cube">
                    MAY (Cube)
                </button>
                <button class="vote-btn btn btn-small" data-thread-id="${thread.id}" data-geometric-type="octahedron">
                    SHOULD (Octahedron)
                </button>
                <button class="vote-btn btn btn-small" data-thread-id="${thread.id}" data-geometric-type="dodecahedron">
                    MUST_NOT (Dodecahedron)
                </button>
                <button class="vote-btn btn btn-small" data-thread-id="${thread.id}" data-geometric-type="icosahedron">
                    RECOMMENDED (Icosahedron)
                </button>
            </div>
        `;
        
        return `
            <div class="forum-thread" data-thread-id="${thread.id}">
                <div class="thread-header">
                    <h4>${this.escapeHtml(thread.title)}</h4>
                    ${thread.patternId ? `<span class="thread-pattern">Pattern: ${thread.patternId}</span>` : ''}
                </div>
                <p class="thread-content">${this.escapeHtml(thread.content)}</p>
                <div class="thread-meta">
                    <span>By: ${this.escapeHtml(thread.author)}</span>
                    <span>${new Date(thread.timestamp).toLocaleString()}</span>
                </div>
                ${consensusInfo}
                ${voteButtons}
                <div class="vote-counts">
                    ${Object.entries(thread.votes).map(([type, count]) => 
                        count > 0 ? `<span class="vote-count ${type}">${type}: ${count}</span>` : ''
                    ).join('')}
                </div>
                ${this.renderReplies(thread)}
                <div class="thread-actions">
                    <button class="reply-btn btn btn-secondary btn-small" data-thread-id="${thread.id}">
                        Reply
                    </button>
                </div>
            </div>
        `;
    }
    
    renderReplies(thread) {
        if (!thread.replies || thread.replies.length === 0) {
            return '';
        }
        
        return `
            <div class="thread-section">
                <h5>💬 Replies (${thread.replies.length})</h5>
                ${thread.replies.map(reply => `
                    <div class="reply-item">
                        <p>${this.escapeHtml(reply.content)}</p>
                        <span class="reply-meta">By ${this.escapeHtml(reply.author)} • ${new Date(reply.timestamp).toLocaleString()}</span>
                    </div>
                `).join('')}
            </div>
        `;
    }
    
    escapeHtml(text) {
        if (!text) return '';
        const div = document.createElement('div');
        div.textContent = text;
        return div.innerHTML;
    }
    
    getCurrentAuthorId() {
        let authorId = localStorage.getItem('authorId');
        if (!authorId) {
            authorId = 'user-' + Date.now() + '-' + Math.random().toString(36).substr(2, 9);
            localStorage.setItem('authorId', authorId);
        }
        return authorId;
    }
}

// Export
if (typeof window !== 'undefined') {
    window.CollaborationForum = CollaborationForum;
}

