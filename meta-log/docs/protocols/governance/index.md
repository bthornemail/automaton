---
layout: protocols
title: "Governance - Geometric Consensus"
description: "Polyhedral voting system for decentralized decision-making"
permalink: /protocols/governance/
extra_css:
  - asabiyyah-governance
extra_js:
  - governance-voting
---

<section class="hero">
    <h1>Geometric Consensus Governance</h1>
    <p class="subtitle">Polyhedral voting system for decentralized decision-making</p>
</section>

<section class="governance-overview">
    <h2>Governance System</h2>
    <p>Our governance uses geometric consensus voting where each polyhedron represents a consensus level:</p>

    <div class="polyhedral-vote">
        <div class="vote-option" data-option="tetrahedron">
            <div class="vote-shape tetrahedron"></div>
            <h3>Tetrahedron</h3>
            <p>MUST (Required)</p>
            <p class="threshold">Threshold: 75%</p>
        </div>

        <div class="vote-option" data-option="cube">
            <div class="vote-shape cube"></div>
            <h3>Cube</h3>
            <p>MAY (Optional)</p>
            <p class="threshold">Threshold: 50%</p>
        </div>

        <div class="vote-option" data-option="octahedron">
            <div class="vote-shape octahedron"></div>
            <h3>Octahedron</h3>
            <p>SHOULD (Recommended)</p>
            <p class="threshold">Threshold: 60%</p>
        </div>

        <div class="vote-option" data-option="dodecahedron">
            <div class="vote-shape dodecahedron"></div>
            <h3>Dodecahedron</h3>
            <p>CONSIDER (Suggested)</p>
            <p class="threshold">Threshold: 40%</p>
        </div>

        <div class="vote-option" data-option="icosahedron">
            <div class="vote-shape icosahedron"></div>
            <h3>Icosahedron</h3>
            <p>AVOID (Discouraged)</p>
            <p class="threshold">Threshold: 25%</p>
        </div>
    </div>
</section>

<section class="consensus-voting">
    <h2>Active Proposals</h2>
    <div id="proposals-container">
        <p>No active proposals at this time.</p>
    </div>
</section>

<section class="asabiyyah-section">
    <h2>Asabiyyah Governance</h2>
    <p>Social solidarity and group cohesion form the foundation of our membership governance system.</p>
    <a href="{{ site.baseurl }}/protocols/governance/asabiyyah" class="btn btn-primary">Learn About Asabiyyah →</a>
</section>
