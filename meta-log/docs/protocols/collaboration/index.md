---
layout: protocols
title: "Collaboration - Graph Mapping & Execution Patterns"
description: "Pure functions organized by BIP32 paths - Share patterns, build the trie, improve for everyone"
permalink: /protocols/collaboration/
extra_css:
  - asabiyyah-governance
extra_js:
  - canvasl-parser
scripts: |
  // Load graph statistics
  document.addEventListener('DOMContentLoaded', async () => {
      try {
          const loader = new CanvasLLoader('{{ site.baseurl }}/assets/data/');
          const files = [
              'categories.canvasl',
              'federated-rbac.canvasl',
              'documents.canvasl',
              'research-papers.canvasl',
              'wiki-entries.canvasl'
          ];
          
          let totalNodes = 0;
          let totalEdges = 0;
          
          for (const file of files) {
              try {
                  const parsed = await loader.load(file);
                  totalNodes += parsed.nodes ? parsed.nodes.length : 0;
                  totalEdges += parsed.edges ? parsed.edges.length : 0;
              } catch (e) {
                  console.warn(\`Failed to load \${file}:\`, e);
              }
          }
          
          document.getElementById('stat-nodes').textContent = totalNodes;
          document.getElementById('stat-edges').textContent = totalEdges;
          document.getElementById('stat-patterns').textContent = 'Loading...';
          document.getElementById('stat-evolutions').textContent = 'Loading...';
      } catch (e) {
          console.error('Failed to load statistics:', e);
      }
  });
---

<section class="hero">
    <h1>HD Decentralized Computation Trie</h1>
    <p class="subtitle">Pure functions organized by BIP32 paths - Share patterns, build the trie, improve for everyone</p>
</section>

<section class="collaboration-overview">
    <h2>How Collaboration Creates Value</h2>
    <p>When you share an execution pattern, you automatically create value for everyone:</p>

    <div class="value-flow">
        <div class="flow-step">
            <div class="step-number">1</div>
            <h3>Share Pattern</h3>
            <p>Submit your execution pattern via GitHub + provenance chain</p>
        </div>
        <div class="flow-arrow">→</div>
        <div class="flow-step">
            <div class="step-number">2</div>
            <h3>Graph Updates</h3>
            <p>Pattern gets added to the full graph mapping (new nodes/edges)</p>
        </div>
        <div class="flow-arrow">→</div>
        <div class="flow-step">
            <div class="step-number">3</div>
            <h3>Forum Discussion</h3>
            <p>Thread auto-created for validation and improvement</p>
        </div>
        <div class="flow-arrow">→</div>
        <div class="flow-step">
            <div class="step-number">4</div>
            <h3>System Improves</h3>
            <p>Pattern becomes available to all, others can build on it</p>
        </div>
    </div>
</section>

<section class="collaboration-features">
    <h2>Collaboration Tools</h2>

    <div class="feature-grid">
        <div class="feature-card">
            <h3>Graph Viewer</h3>
            <p>Explore the full graph mapping of all relationships</p>
            <ul>
                <li>Geometric structures (Tetrahedron, Cube, Octahedron)</li>
                <li>BIP32 delegation paths</li>
                <li>Execution pattern connections</li>
            </ul>
            <a href="{{ site.baseurl }}/protocols/collaboration/graph-viewer" class="btn btn-primary">View Graph →</a>
        </div>

        <div class="feature-card">
            <h3>Execution Patterns</h3>
            <p>Browse known execution blocks and delegation paths</p>
            <ul>
                <li>Known blocks (not random like blockchain)</li>
                <li>BIP32 delegation paths</li>
                <li>Result resolution methods</li>
            </ul>
            <a href="{{ site.baseurl }}/protocols/collaboration/execution-patterns" class="btn btn-primary">Browse Patterns →</a>
        </div>

        <div class="feature-card">
            <h3>Waveform Sharing</h3>
            <p>Share execution patterns via GitHub + provenance chains</p>
            <ul>
                <li>Branch from <code>bthornemail/automaton-evolutions</code></li>
                <li>Generate provenance chains (Merkle DAG)</li>
                <li>Automatic graph integration</li>
            </ul>
            <a href="{{ site.baseurl }}/protocols/collaboration/waveform-sharing" class="btn btn-primary">Share Pattern →</a>
        </div>

        <div class="feature-card">
            <h3>Forum</h3>
            <p>Discuss and validate execution patterns</p>
            <ul>
                <li>Threads per execution pattern</li>
                <li>Geometric consensus voting</li>
                <li>Provenance chain verification</li>
            </ul>
            <a href="{{ site.baseurl }}/protocols/collaboration/forum" class="btn btn-primary">Join Discussion →</a>
        </div>
    </div>
</section>

<section class="graph-stats">
    <h2>System Statistics</h2>
    <div id="graph-statistics">
        <div class="stat-item">
            <div class="stat-value" id="stat-nodes">-</div>
            <div class="stat-label">Graph Nodes</div>
        </div>
        <div class="stat-item">
            <div class="stat-value" id="stat-edges">-</div>
            <div class="stat-label">Graph Edges</div>
        </div>
        <div class="stat-item">
            <div class="stat-value" id="stat-patterns">-</div>
            <div class="stat-label">Execution Patterns</div>
        </div>
        <div class="stat-item">
            <div class="stat-value" id="stat-evolutions">-</div>
            <div class="stat-label">Evolutions Shared</div>
        </div>
    </div>
</section>
