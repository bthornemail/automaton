// Octonionic Hopf Fibration: Federated Message Pub/Sub System
// S⁷ → S¹⁵ → S⁸: Blackboard Architecture for Document Branching & Dialogues

class OctonionMessagingSystem {
    constructor() {
        // S⁷ Fiber: 7 message components (non-associative structure)
        this.fiberS7 = {
            content: null,      // Document content (left side - affine)
            context: null,      // Document context (right side - projective)
            author: null,       // BIP32 identity
            timestamp: null,    // Provenance timestamp
            branch: null,       // Branch identifier
            dialogue: null,    // Dialogue thread ID
            signature: null    // Cryptographic signature
        };
        
        // S¹⁵ Total Space: 15 parallel message bundles
        this.totalS15 = new Map(); // messageId -> bundle
        
        // S⁸ Base Space: 8 E8 coordinate channels for routing
        this.baseS8 = {
            x: 0, y: 0, z: 0, w: 0,
            v: 0, u: 0, t: 0, s: 0
        };
        
        // Pub/Sub subscribers (federated)
        this.subscribers = new Map(); // topic -> Set of callbacks
        this.blackboard = new Map();  // messageId -> message
        
        // Quaternion row (left/right duality)
        this.quaternionRow = {
            left: new Map(),   // Affine side (content)
            right: new Map()   // Projective side (context)
        };
    }
    
    // Create message from quaternion row (left/right duality)
    createMessage(content, context, authorId) {
        // Left side (affine): Content
        const leftComponent = {
            type: 'content',
            data: content,
            side: 'affine',
            quaternion: { w: 1, x: 0, y: 0, z: 0 } // Real component
        };
        
        // Right side (projective): Context
        const rightComponent = {
            type: 'context',
            data: context,
            side: 'projective',
            quaternion: { w: 0, x: 1, y: 0, z: 0 } // i component
        };
        
        // Store in quaternion row
        const messageId = this.generateMessageId();
        this.quaternionRow.left.set(messageId, leftComponent);
        this.quaternionRow.right.set(messageId, rightComponent);
        
        // Create S⁷ fiber (7 components)
        const fiber = {
            content: content,
            context: context,
            author: authorId,
            timestamp: Date.now(),
            branch: null,      // Will be set when branching
            dialogue: null,    // Will be set when creating dialogue
            signature: this.signMessage(messageId, authorId)
        };
        
        // Project to S⁸ base space (E8 coordinates for routing)
        const baseCoords = this.projectToS8(fiber);
        
        // Create complete message bundle
        const message = {
            id: messageId,
            fiber: fiber,
            baseCoords: baseCoords,
            quaternionRow: {
                left: leftComponent,
                right: rightComponent
            }
        };
        
        // Store in blackboard
        this.blackboard.set(messageId, message);
        
        // Publish to subscribers
        this.publish('message.created', message);
        
        return message;
    }
    
    // Branch document (create new dialogue thread)
    branchDocument(parentMessageId, newContent, newContext, authorId) {
        const parent = this.blackboard.get(parentMessageId);
        if (!parent) throw new Error('Parent message not found');
        
        // Create branch message
        const branchMessage = this.createMessage(newContent, newContext, authorId);
        
        // Set branch relationship
        branchMessage.fiber.branch = parentMessageId;
        branchMessage.fiber.dialogue = parent.fiber.dialogue || parentMessageId;
        
        // Inherit quaternion row structure from parent
        branchMessage.quaternionRow = {
            left: { ...parent.quaternionRow.left, branch: parentMessageId },
            right: { ...parent.quaternionRow.right, branch: parentMessageId }
        };
        
        // Publish branch event
        this.publish('document.branched', {
            parent: parent,
            branch: branchMessage
        });
        
        return branchMessage;
    }
    
    // Create dialogue thread (multiple branches)
    createDialogue(initialContent, initialContext, authorId) {
        const rootMessage = this.createMessage(initialContent, initialContext, authorId);
        rootMessage.fiber.dialogue = rootMessage.id;
        
        // Publish dialogue creation
        this.publish('dialogue.created', {
            dialogueId: rootMessage.id,
            root: rootMessage
        });
        
        return rootMessage;
    }
    
    // Add message to dialogue thread
    addToDialogue(dialogueId, content, context, authorId) {
        const dialogueRoot = this.blackboard.get(dialogueId);
        if (!dialogueRoot) throw new Error('Dialogue not found');
        
        const message = this.createMessage(content, context, authorId);
        message.fiber.dialogue = dialogueId;
        message.fiber.branch = dialogueId; // Branch from root
        
        // Publish to dialogue subscribers
        this.publish(`dialogue.${dialogueId}.message`, message);
        
        return message;
    }
    
    // Project S⁷ fiber to S⁸ base space (E8 routing coordinates)
    projectToS8(fiber) {
        // Use content/context to compute E8 coordinates
        const contentHash = this.hash(fiber.content);
        const contextHash = this.hash(fiber.context);
        
        // Map to 8D E8 coordinates
        return {
            x: this.extractCoord(contentHash, 0),
            y: this.extractCoord(contentHash, 1),
            z: this.extractCoord(contentHash, 2),
            w: this.extractCoord(contentHash, 3),
            v: this.extractCoord(contextHash, 0),
            u: this.extractCoord(contextHash, 1),
            t: this.extractCoord(contextHash, 2),
            s: this.extractCoord(contextHash, 3)
        };
    }
    
    // Pub/Sub system
    subscribe(topic, callback) {
        if (!this.subscribers.has(topic)) {
            this.subscribers.set(topic, new Set());
        }
        this.subscribers.get(topic).add(callback);
        
        // Return unsubscribe function
        return () => {
            const callbacks = this.subscribers.get(topic);
            if (callbacks) {
                callbacks.delete(callback);
            }
        };
    }
    
    publish(topic, data) {
        const callbacks = this.subscribers.get(topic);
        if (callbacks) {
            callbacks.forEach(callback => {
                try {
                    callback(data);
                } catch (e) {
                    console.error('Subscriber error:', e);
                }
            });
        }
        
        // Also publish to wildcard subscribers
        const wildcardCallbacks = this.subscribers.get('*');
        if (wildcardCallbacks) {
            wildcardCallbacks.forEach(callback => {
                try {
                    callback({ topic, data });
                } catch (e) {
                    console.error('Wildcard subscriber error:', e);
                }
            });
        }
    }
    
    // Query messages by E8 coordinates (geometric routing)
    queryByCoordinates(coords, radius = 0.1) {
        const results = [];
        
        for (const [id, message] of this.blackboard.entries()) {
            const distance = this.e8Distance(message.baseCoords, coords);
            if (distance <= radius) {
                results.push({ message, distance });
            }
        }
        
        return results.sort((a, b) => a.distance - b.distance);
    }
    
    // Get dialogue thread
    getDialogue(dialogueId) {
        const messages = [];
        for (const [id, message] of this.blackboard.entries()) {
            if (message.fiber.dialogue === dialogueId) {
                messages.push(message);
            }
        }
        return messages.sort((a, b) => a.fiber.timestamp - b.fiber.timestamp);
    }
    
    // Get branch tree
    getBranchTree(rootId) {
        const tree = { message: null, branches: [] };
        const root = this.blackboard.get(rootId);
        if (!root) return tree;
        
        tree.message = root;
        
        // Find all branches
        for (const [id, message] of this.blackboard.entries()) {
            if (message.fiber.branch === rootId) {
                tree.branches.push(this.getBranchTree(id));
            }
        }
        
        return tree;
    }
    
    // Helper methods
    generateMessageId() {
        return 'msg-' + Date.now() + '-' + Math.random().toString(36).substr(2, 9);
    }
    
    hash(str) {
        // Simple hash for demo (use SHA-256 in production)
        let hash = 0;
        for (let i = 0; i < str.length; i++) {
            const char = str.charCodeAt(i);
            hash = ((hash << 5) - hash) + char;
            hash = hash & hash; // Convert to 32bit integer
        }
        return Math.abs(hash);
    }
    
    extractCoord(hash, index) {
        // Extract coordinate from hash
        const str = hash.toString();
        const digit = parseInt(str[index % str.length] || '0', 10);
        return (digit / 10) - 0.5; // Normalize to [-0.5, 0.5]
    }
    
    e8Distance(a, b) {
        // Euclidean distance in 8D
        const dx = a.x - b.x;
        const dy = a.y - b.y;
        const dz = a.z - b.z;
        const dw = a.w - b.w;
        const dv = a.v - b.v;
        const du = a.u - b.u;
        const dt = a.t - b.t;
        const ds = a.s - b.s;
        
        return Math.sqrt(dx*dx + dy*dy + dz*dz + dw*dw + dv*dv + du*du + dt*dt + ds*ds);
    }
    
    signMessage(messageId, authorId) {
        // Placeholder for cryptographic signature
        return `sig-${authorId}-${messageId}`;
    }
}

// Blackboard Architecture Integration
class BlackboardArchitecture {
    constructor(messagingSystem) {
        this.messaging = messagingSystem;
        this.blackboard = new Map(); // Shared knowledge base
        this.agents = new Map();     // Federated agents
    }
    
    // Register agent (federated node)
    registerAgent(agentId, capabilities) {
        this.agents.set(agentId, {
            id: agentId,
            capabilities: capabilities,
            subscriptions: new Set()
        });
        
        // Subscribe to relevant topics
        this.messaging.subscribe('*', (event) => {
            if (this.shouldAgentReceive(agentId, event)) {
                this.notifyAgent(agentId, event);
            }
        });
    }
    
    // Post to blackboard (publishes to all subscribers)
    post(message) {
        const msg = this.messaging.createMessage(
            message.content,
            message.context,
            message.author
        );
        
        // Store in blackboard
        this.blackboard.set(msg.id, msg);
        
        return msg;
    }
    
    // Query blackboard
    query(queryFn) {
        const results = [];
        for (const [id, message] of this.blackboard.entries()) {
            if (queryFn(message)) {
                results.push(message);
            }
        }
        return results;
    }
    
    shouldAgentReceive(agentId, event) {
        const agent = this.agents.get(agentId);
        if (!agent) return false;
        
        // Simple capability matching (can be enhanced)
        return true; // For now, all agents receive all events
    }
    
    notifyAgent(agentId, event) {
        const agent = this.agents.get(agentId);
        if (agent && agent.onMessage) {
            agent.onMessage(event);
        }
    }
}

// Export
if (typeof module !== 'undefined' && module.exports) {
    module.exports = { OctonionMessagingSystem, BlackboardArchitecture };
}

window.OctonionMessagingSystem = OctonionMessagingSystem;
window.BlackboardArchitecture = BlackboardArchitecture;

