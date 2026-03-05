---
layout: protocols
title: "Join Membership"
description: "Unlock Access to Geometric Consciousness Computing Resources"
permalink: /protocols/membership/join/
extra_css:
  - asabiyyah-governance
extra_js:
  - membership-calculator
scripts: |
  document.addEventListener('DOMContentLoaded', () => {
      const submitBtn = document.getElementById('submit-membership');
      if (submitBtn) {
          submitBtn.addEventListener('click', () => {
              const name = document.getElementById('member-name')?.value;
              const email = document.getElementById('member-email')?.value;
              const amount = parseFloat(document.getElementById('contribution-amount')?.value || 0);
              const interests = Array.from(document.querySelectorAll('input[type="checkbox"]:checked'))
                  .map(cb => cb.value);

              if (!name || !email) {
                  alert('Please fill in name and email');
                  return;
              }

              const tier = membershipCalculator.calculateTier(amount);
              if (tier) {
                  alert(`Thank you ${name}! Your ${tier.tier} membership is being processed. You will receive access details at ${email}.`);
                  // In production, this would submit to backend
              }
          });
      }
  });
---

<section class="hero">
    <h1>Join Meta-Log Membership</h1>
    <p class="subtitle">Unlock Access to Geometric Consciousness Computing Resources</p>
</section>

<section class="membership-form-section">
    <div class="membership-form">
        <h2>Calculate Your Membership Tier</h2>
        <p>Enter your contribution amount to see your tier and access level</p>

        <div class="form-group">
            <label for="contribution-amount">Contribution Amount ($)</label>
            <input type="number" id="contribution-amount" min="0" step="1" placeholder="Enter amount">
        </div>

        <div id="tier-display" class="tier-display"></div>
        <div id="bip32-path" class="bip32-path"></div>
        <div id="access-documents" class="access-documents">
            <h3>Access Documents</h3>
            <ul class="document-access-list"></ul>
        </div>

        <div class="form-group">
            <label for="member-name">Name</label>
            <input type="text" id="member-name" placeholder="Your name">
        </div>

        <div class="form-group">
            <label for="member-email">Email</label>
            <input type="email" id="member-email" placeholder="your@email.com">
        </div>

        <div class="form-group">
            <label for="member-interests">Category Interests (select all that apply)</label>
            <div class="checkbox-group">
                <label><input type="checkbox" value="Home Services"> Home Services</label>
                <label><input type="checkbox" value="Auto & Mechanical Services"> Auto & Mechanical Services</label>
                <label><input type="checkbox" value="Small Business Services"> Small Business Services</label>
                <label><input type="checkbox" value="Transportation & Logistics"> Transportation & Logistics</label>
            </div>
        </div>

        <button id="submit-membership" class="btn btn-primary btn-large">Join Membership</button>
    </div>
</section>
