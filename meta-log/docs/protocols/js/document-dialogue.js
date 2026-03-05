// Document Dialogue System - Branching Documents via Octonion Messaging

class DocumentDialogue {
    constructor(messagingSystem) {
        this.messaging = messagingSystem;
        this.dialogues = new Map(); // dialogueId -> Dialogue object
    }
    
    // Create new dialogue from document
    createDialogueFromDocument(documentId, initialMessage, authorId) {
        const dialogue = this.messaging.createDialogue(
            initialMessage.content,
            initialMessage.context,
            authorId
        );
        
        // Store dialogue metadata
        this.dialogues.set(dialogue.id, {
            id: dialogue.id,
            documentId: documentId,
            root: dialogue,
            messages: [dialogue],
            participants: new Set([authorId]),
            createdAt: Date.now()
        });
        
        return dialogue;
    }
    
    // Add response to dialogue
    respondToMessage(messageId, response, authorId) {
        const parent = this.messaging.blackboard.get(messageId);
        if (!parent) throw new Error('Parent message not found');
        
        // Create branch from parent
        const responseMsg = this.messaging.branchDocument(
            messageId,
            response.content,
            response.context,
            authorId
        );
        
        // Update dialogue
        const dialogueId = parent.fiber.dialogue;
        const dialogue = this.dialogues.get(dialogueId);
        if (dialogue) {
            dialogue.messages.push(responseMsg);
            dialogue.participants.add(authorId);
        }
        
        return responseMsg;
    }
    
    // Get dialogue thread
    getDialogueThread(dialogueId) {
        const dialogue = this.dialogues.get(dialogueId);
        if (!dialogue) return null;
        
        // Get all messages in dialogue
        const messages = this.messaging.getDialogue(dialogueId);
        
        return {
            ...dialogue,
            messages: messages,
            branchTree: this.messaging.getBranchTree(dialogue.root.id)
        };
    }
    
    // Render dialogue as tree
    renderDialogueTree(dialogueId, container) {
        const thread = this.getDialogueThread(dialogueId);
        if (!thread) return;
        
        const html = this.renderBranchTree(thread.branchTree, 0);
        container.innerHTML = html;
    }
    
    renderBranchTree(branch, depth) {
        const indent = '  '.repeat(depth);
        const message = branch.message;
        
        let html = `
            <div class="dialogue-message" data-depth="${depth}" data-message-id="${message.id}">
                <div class="message-header">
                    <span class="author">${message.fiber.author}</span>
                    <span class="timestamp">${new Date(message.fiber.timestamp).toLocaleString()}</span>
                </div>
                <div class="message-content">
                    <div class="content-left">${this.escapeHtml(message.fiber.content)}</div>
                    <div class="content-right">${this.escapeHtml(message.fiber.context)}</div>
                </div>
                <button class="respond-btn" data-parent-id="${message.id}">Respond</button>
            </div>
        `;
        
        // Render branches
        if (branch.branches.length > 0) {
            html += '<div class="dialogue-branches">';
            branch.branches.forEach(subBranch => {
                html += this.renderBranchTree(subBranch, depth + 1);
            });
            html += '</div>';
        }
        
        return html;
    }
    
    escapeHtml(text) {
        const div = document.createElement('div');
        div.textContent = text;
        return div.innerHTML;
    }
    
    // Subscribe to dialogue updates
    subscribeToDialogue(dialogueId, callback) {
        return this.messaging.subscribe(`dialogue.${dialogueId}.message`, callback);
    }
}

// UI Integration
class DialogueUI {
    constructor(dialogueSystem) {
        this.dialogue = dialogueSystem;
        this.currentDialogueId = null;
    }
    
    // Initialize dialogue interface
    init(containerId) {
        const container = document.getElementById(containerId);
        if (!container) return;
        
        // Create dialogue interface
        container.innerHTML = `
            <div class="dialogue-container">
                <div class="dialogue-header">
                    <h3>Document Dialogue</h3>
                    <button id="new-dialogue-btn">New Dialogue</button>
                </div>
                <div class="dialogue-thread" id="dialogue-thread"></div>
                <div class="dialogue-input">
                    <textarea id="dialogue-content" placeholder="Content (left/affine)"></textarea>
                    <textarea id="dialogue-context" placeholder="Context (right/projective)"></textarea>
                    <button id="send-message-btn">Send</button>
                </div>
            </div>
        `;
        
        // Attach event listeners
        this.attachListeners();
    }
    
    attachListeners() {
        const newDialogueBtn = document.getElementById('new-dialogue-btn');
        const sendBtn = document.getElementById('send-message-btn');
        const respondBtns = document.querySelectorAll('.respond-btn');
        
        if (newDialogueBtn) {
            newDialogueBtn.addEventListener('click', () => this.createNewDialogue());
        }
        
        if (sendBtn) {
            sendBtn.addEventListener('click', () => this.sendMessage());
        }
        
        // Dynamic respond buttons
        document.addEventListener('click', (e) => {
            if (e.target.classList.contains('respond-btn')) {
                const parentId = e.target.dataset.parentId;
                this.respondToMessage(parentId);
            }
        });
    }
    
    createNewDialogue() {
        const content = document.getElementById('dialogue-content')?.value || '';
        const context = document.getElementById('dialogue-context')?.value || '';
        const authorId = this.getCurrentAuthorId();
        
        if (!content || !context) {
            alert('Please provide both content and context');
            return;
        }
        
        const dialogue = this.dialogue.createDialogueFromDocument(
            'current-document',
            { content, context },
            authorId
        );
        
        this.currentDialogueId = dialogue.id;
        this.displayDialogue(dialogue.id);
    }
    
    sendMessage() {
        if (!this.currentDialogueId) {
            this.createNewDialogue();
            return;
        }
        
        const content = document.getElementById('dialogue-content')?.value || '';
        const context = document.getElementById('dialogue-context')?.value || '';
        const authorId = this.getCurrentAuthorId();
        
        if (!content || !context) {
            alert('Please provide both content and context');
            return;
        }
        
        // Get root message
        const dialogue = this.dialogue.dialogues.get(this.currentDialogueId);
        if (!dialogue) return;
        
        const rootId = dialogue.root.id;
        this.dialogue.respondToMessage(rootId, { content, context }, authorId);
        
        // Refresh display
        this.displayDialogue(this.currentDialogueId);
        
        // Clear inputs
        document.getElementById('dialogue-content').value = '';
        document.getElementById('dialogue-context').value = '';
    }
    
    respondToMessage(parentId) {
        const content = prompt('Enter response content (left/affine):');
        const context = prompt('Enter response context (right/projective):');
        const authorId = this.getCurrentAuthorId();
        
        if (!content || !context) return;
        
        this.dialogue.respondToMessage(parentId, { content, context }, authorId);
        this.displayDialogue(this.currentDialogueId);
    }
    
    displayDialogue(dialogueId) {
        const threadContainer = document.getElementById('dialogue-thread');
        if (!threadContainer) return;
        
        this.dialogue.renderDialogueTree(dialogueId, threadContainer);
        this.currentDialogueId = dialogueId;
        
        // Subscribe to updates
        this.dialogue.subscribeToDialogue(dialogueId, (message) => {
            this.displayDialogue(dialogueId);
        });
    }
    
    getCurrentAuthorId() {
        // Get from localStorage or generate
        let authorId = localStorage.getItem('authorId');
        if (!authorId) {
            authorId = 'author-' + Date.now();
            localStorage.setItem('authorId', authorId);
        }
        return authorId;
    }
}

// Export
if (typeof module !== 'undefined' && module.exports) {
    module.exports = { DocumentDialogue, DialogueUI };
}

window.DocumentDialogue = DocumentDialogue;
window.DialogueUI = DialogueUI;

