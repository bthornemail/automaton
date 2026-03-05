// Membership Forum - Community Examples, Demos, and Use Cases

class MembershipForum {
    constructor() {
        this.threads = new Map();
        this.categories = new Map();
        this.examples = new Map();
        this.demos = new Map();
        this.useCases = new Map();
    }
    
    createThread(categoryId, title, content, authorId) {
        const thread = {
            id: 'thread-' + Date.now() + '-' + Math.random().toString(36).substr(2, 9),
            categoryId: categoryId,
            title: title,
            content: content,
            author: authorId,
            timestamp: Date.now(),
            replies: [],
            examples: [],
            demos: [],
            useCases: {}
        };
        
        this.threads.set(thread.id, thread);
        
        // Add to category
        if (!this.categories.has(categoryId)) {
            this.categories.set(categoryId, []);
        }
        this.categories.get(categoryId).push(thread.id);
        
        return thread;
    }
    
    addExample(threadId, example) {
        const thread = this.threads.get(threadId);
        if (thread) {
            const exampleObj = {
                ...example,
                id: 'example-' + Date.now(),
                timestamp: Date.now(),
                threadId: threadId
            };
            thread.examples.push(exampleObj);
            this.examples.set(exampleObj.id, exampleObj);
            return exampleObj;
        }
        return null;
    }
    
    addDemo(threadId, demo) {
        const thread = this.threads.get(threadId);
        if (thread) {
            const demoObj = {
                ...demo,
                id: 'demo-' + Date.now(),
                timestamp: Date.now(),
                threadId: threadId
            };
            thread.demos.push(demoObj);
            this.demos.set(demoObj.id, demoObj);
            return demoObj;
        }
        return null;
    }
    
    addUseCase(threadId, level, useCase) {
        const thread = this.threads.get(threadId);
        if (thread) {
            if (!thread.useCases[level]) {
                thread.useCases[level] = [];
            }
            const useCaseObj = {
                ...useCase,
                id: 'usecase-' + Date.now(),
                level: level,
                timestamp: Date.now(),
                threadId: threadId
            };
            thread.useCases[level].push(useCaseObj);
            
            // Also store in global useCases map
            if (!this.useCases.has(level)) {
                this.useCases.set(level, []);
            }
            this.useCases.get(level).push(useCaseObj);
            
            return useCaseObj;
        }
        return null;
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
    
    renderForum(container) {
        const html = `
            <div class="forum-interface">
                <div class="forum-header">
                    <h3>Community Forum</h3>
                    <button id="new-thread-btn" class="btn btn-primary">New Thread</button>
                </div>
                <div class="forum-stats">
                    <span>${this.threads.size} Threads</span>
                    <span>${this.examples.size} Examples</span>
                    <span>${this.demos.size} Demos</span>
                    <span>${Array.from(this.useCases.values()).flat().length} Use Cases</span>
                </div>
                <div class="forum-threads" id="forum-threads">
                    ${this.renderThreads()}
                </div>
                <div id="new-thread-form" class="new-thread-form" style="display: none;">
                    <h4>Create New Thread</h4>
                    <input type="text" id="thread-title" placeholder="Thread Title" class="form-input">
                    <textarea id="thread-content" placeholder="Thread Content" class="form-textarea"></textarea>
                    <select id="thread-category" class="form-select">
                        <option value="">Select Category</option>
                        <option value="category/Home Services">Home Services</option>
                        <option value="category/Auto & Mechanical Services">Auto & Mechanical Services</option>
                        <option value="category/Small Business Services">Small Business Services</option>
                        <option value="category/Transportation & Logistics">Transportation & Logistics</option>
                    </select>
                    <button id="submit-thread-btn" class="btn btn-primary">Submit</button>
                    <button id="cancel-thread-btn" class="btn btn-secondary">Cancel</button>
                </div>
            </div>
        `;
        container.innerHTML = html;
        
        // Attach event listeners
        this.attachForumListeners();
    }
    
    attachForumListeners() {
        const newThreadBtn = document.getElementById('new-thread-btn');
        const submitBtn = document.getElementById('submit-thread-btn');
        const cancelBtn = document.getElementById('cancel-thread-btn');
        const form = document.getElementById('new-thread-form');
        
        if (newThreadBtn) {
            newThreadBtn.addEventListener('click', () => {
                if (form) form.style.display = form.style.display === 'none' ? 'block' : 'none';
            });
        }
        
        if (submitBtn) {
            submitBtn.addEventListener('click', () => {
                const title = document.getElementById('thread-title')?.value;
                const content = document.getElementById('thread-content')?.value;
                const category = document.getElementById('thread-category')?.value;
                const authorId = this.getCurrentAuthorId();
                
                if (title && content && category) {
                    this.createThread(category, title, content, authorId);
                    this.renderForum(document.getElementById('forum-container') || 
                                   document.querySelector('.forum-interface')?.parentElement);
                    if (form) form.style.display = 'none';
                } else {
                    alert('Please fill in all fields');
                }
            });
        }
        
        if (cancelBtn) {
            cancelBtn.addEventListener('click', () => {
                if (form) form.style.display = 'none';
            });
        }
    }
    
    renderThreads() {
        if (this.threads.size === 0) {
            return `
                <div class="empty-forum">
                    <p>No threads yet. Be the first to start a discussion!</p>
                    <p>Share examples, demos, and use cases to help validate funding at multiple societal levels.</p>
                </div>
            `;
        }
        
        return Array.from(this.threads.values())
            .sort((a, b) => b.timestamp - a.timestamp)
            .map(thread => `
            <div class="forum-thread" data-thread-id="${thread.id}">
                <div class="thread-header">
                    <h4>${this.escapeHtml(thread.title)}</h4>
                    <span class="thread-category">${thread.categoryId.replace('category/', '')}</span>
                </div>
                <p class="thread-content">${this.escapeHtml(thread.content)}</p>
                <div class="thread-meta">
                    <span>By: ${this.escapeHtml(thread.author)}</span>
                    <span>${new Date(thread.timestamp).toLocaleString()}</span>
                </div>
                ${this.renderThreadContent(thread)}
                <div class="thread-actions">
                    <button class="btn btn-secondary btn-small" onclick="window.membershipForum?.addExample('${thread.id}', {title: prompt('Example title:'), description: prompt('Example description:')})">
                        Add Example
                    </button>
                    <button class="btn btn-secondary btn-small" onclick="window.membershipForum?.addUseCase('${thread.id}', prompt('Level (individual/community/enterprise/societal):'), {title: prompt('Use case title:'), description: prompt('Use case description:'), impact: prompt('Impact:')})">
                        Add Use Case
                    </button>
                </div>
            </div>
        `).join('');
    }
    
    renderThreadContent(thread) {
        let html = '';
        
        if (thread.examples && thread.examples.length > 0) {
            html += `
                <div class="thread-section">
                    <h5>📚 Examples (${thread.examples.length})</h5>
                    ${thread.examples.map(ex => `
                        <div class="example-item">
                            <strong>${this.escapeHtml(ex.title || 'Untitled Example')}</strong>
                            <p>${this.escapeHtml(ex.description || '')}</p>
                            ${ex.path ? `<a href="${ex.path}" target="_blank">View Example →</a>` : ''}
                        </div>
                    `).join('')}
                </div>
            `;
        }
        
        if (thread.demos && thread.demos.length > 0) {
            html += `
                <div class="thread-section">
                    <h5>🎮 Demos (${thread.demos.length})</h5>
                    ${thread.demos.map(demo => `
                        <div class="demo-item">
                            <strong>${this.escapeHtml(demo.title || 'Untitled Demo')}</strong>
                            <p>${this.escapeHtml(demo.description || '')}</p>
                            ${demo.path ? `<a href="${demo.path}" target="_blank">Try Demo →</a>` : ''}
                        </div>
                    `).join('')}
                </div>
            `;
        }
        
        if (thread.useCases && Object.keys(thread.useCases).length > 0) {
            html += `
                <div class="thread-section">
                    <h5>💡 Use Cases by Level</h5>
                    ${Object.entries(thread.useCases).map(([level, cases]) => `
                        <div class="usecase-level">
                            <strong>${level.charAt(0).toUpperCase() + level.slice(1)} Level (${cases.length}):</strong>
                            ${cases.map(uc => `
                                <div class="usecase-item">
                                    <strong>${this.escapeHtml(uc.title || 'Untitled Use Case')}</strong>
                                    <p>${this.escapeHtml(uc.description || '')}</p>
                                    ${uc.impact ? `<p class="impact"><strong>Impact:</strong> ${this.escapeHtml(uc.impact)}</p>` : ''}
                                </div>
                            `).join('')}
                        </div>
                    `).join('')}
                </div>
            `;
        }
        
        if (thread.replies && thread.replies.length > 0) {
            html += `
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
        
        return html;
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
    
    // Initialize with sample data for demonstration
    initializeSampleData() {
        const sampleThread = this.createThread(
            'category/Home Services',
            'Home Services Use Cases - Multi-Level Validation',
            'This thread demonstrates how home services applications validate funding at multiple societal levels.',
            'system'
        );
        
        this.addUseCase(sampleThread.id, 'individual', {
            title: 'Personal Home Maintenance',
            description: 'Individuals use the system to coordinate home maintenance tasks',
            impact: 'Personal time savings and skill development'
        });
        
        this.addUseCase(sampleThread.id, 'community', {
            title: 'Neighborhood Service Networks',
            description: 'Communities coordinate shared resources and local service providers',
            impact: 'Community resource optimization and local economic growth'
        });
        
        this.addUseCase(sampleThread.id, 'enterprise', {
            title: 'Property Management Systems',
            description: 'Property management companies optimize maintenance scheduling',
            impact: 'Business efficiency and cost reduction'
        });
        
        this.addUseCase(sampleThread.id, 'societal', {
            title: 'Public Housing Maintenance',
            description: 'Municipal systems coordinate public housing maintenance',
            impact: 'Infrastructure optimization and public service improvement'
        });
    }
}

// Export
if (typeof window !== 'undefined') {
    window.MembershipForum = MembershipForum;
}

// Auto-initialize with sample data if forum container exists
if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', () => {
        if (document.getElementById('forum-container')) {
            const forum = new MembershipForum();
            forum.initializeSampleData();
            forum.renderForum(document.getElementById('forum-container'));
            window.membershipForum = forum;
        }
    });
} else {
    if (document.getElementById('forum-container')) {
        const forum = new MembershipForum();
        forum.initializeSampleData();
        forum.renderForum(document.getElementById('forum-container'));
        window.membershipForum = forum;
    }
}

