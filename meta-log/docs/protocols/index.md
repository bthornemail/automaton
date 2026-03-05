---
layout: protocols
title: "Meta-Log Substrate System - Merkaba Metatron Complex"
description: "Geometric Consciousness Computing - Collaborative execution patterns create value for everyone"
permalink: /protocols/
extra_css:
  - asabiyyah-governance
  - dialogue
extra_js:
  - merkaba-visualization
  - dynamic-content
  - octonion-messaging
  - document-dialogue
scripts: |
  // Initialize octonion messaging system
  document.addEventListener('DOMContentLoaded', async () => {
      const messaging = new OctonionMessagingSystem();
      const dialogue = new DocumentDialogue(messaging);
      const dialogueUI = new DialogueUI(dialogue);

      // Initialize dialogue UI
      dialogueUI.init('dialogue-container');

      // Make available globally
      window.octonionMessaging = messaging;
      window.documentDialogue = dialogue;
      window.dialogueUI = dialogueUI;

      // Load graph statistics
      try {
          const loader = new CanvasLLoader('');
          const files = [
              'assets/data/categories.canvasl',
              'assets/data/federated-rbac.canvasl',
              'assets/data/documents.canvasl'
          ];

          let totalNodes = 0;
          for (const file of files) {
              try {
                  const parsed = await loader.load(file);
                  totalNodes += parsed.nodes ? parsed.nodes.length : 0;
              } catch (e) {
                  console.warn(`Failed to load ${file}:`, e);
              }
          }

          document.getElementById('home-stat-nodes').textContent = totalNodes;
          document.getElementById('home-stat-patterns').textContent = '0';
          document.getElementById('home-stat-collaborators').textContent = '1+';
      } catch (e) {
          console.error('Failed to load statistics:', e);
      }
  });
---

<section class="hero">
    <h1>Geometric Consciousness Computing</h1>
    <p class="subtitle">Collaborative execution patterns create value for everyone</p>
    <div class="hero-stats">
        <div class="stat">
            <span class="stat-value" id="home-stat-patterns">-</span>
            <span class="stat-label">Execution Patterns</span>
        </div>
        <div class="stat">
            <span class="stat-value" id="home-stat-nodes">-</span>
            <span class="stat-label">Graph Nodes</span>
        </div>
        <div class="stat">
            <span class="stat-value" id="home-stat-collaborators">-</span>
            <span class="stat-label">Collaborators</span>
        </div>
    </div>
    <div class="merkaba-preview">
        <div id="merkaba-visualization"></div>
    </div>
</section>

<section class="features">
    <div class="feature-card">
        <h2>Document Sheaves</h2>
        <p>Organized by Hopf fibration patterns: Complex, Quaternionic, and Octonionic structures</p>
        <a href="{{ site.baseurl }}/protocols/merkaba-metatron/">Explore →</a>
    </div>
    <div class="feature-card">
        <h2>Federated Membership</h2>
        <p>Asabiyyah governance with BIP32 access paths and geometric consensus</p>
        <a href="{{ site.baseurl }}/protocols/membership/">Join →</a>
    </div>
    <div class="feature-card">
        <h2>Collaboration</h2>
        <p>Share execution patterns, build the graph, improve the system for everyone</p>
        <a href="{{ site.baseurl }}/protocols/collaboration/">Collaborate →</a>
    </div>
</section>

<section class="architecture">
    <h2>Architecture Overview</h2>
    <div class="architecture-diagram">
        <div class="layer">
            <h3>Base Space: Metatron's Cube</h3>
            <p>E8 substrate with 240 document roots</p>
        </div>
        <div class="layer">
            <h3>Complex Sheaf: S¹ → S³ → S²</h3>
            <p>2-document dual pairs in circular chains</p>
        </div>
        <div class="layer">
            <h3>Quaternionic Sheaf: S³ → S⁷ → S⁴</h3>
            <p>4-document quaternion forms in parallel</p>
        </div>
        <div class="layer">
            <h3>Octonionic Sheaf: S⁷ → S¹⁵ → S⁸</h3>
            <p>8-document octonion message tries</p>
        </div>
    </div>
</section>

<section class="architecture">
    <h2>Recent Execution Patterns</h2>
    <p class="subtitle">HD Decentralized Computation Trie - Pure functions organized by BIP32 paths</p>
    <div id="recent-patterns">
        <p>Loading recent patterns...</p>
    </div>
</section>

<section class="architecture">
    <h2>Dynamic Content Feed</h2>
    <div id="dynamic-feed"
         data-feed-query="geometric consciousness E8 Hopf"
         data-limit="5"
         data-auto-update="true">
        <!-- Content generated dynamically -->
    </div>
</section>

<section class="architecture">
    <h2>Octonion Messaging - Document Dialogues</h2>
    <p>Federated pub/sub system for branching documents and creating dialogues via S⁷ → S¹⁵ → S⁸ Hopf fibration</p>
    <div id="dialogue-container"></div>
</section>
