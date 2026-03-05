// Merkaba Visualization using SVG (no Three.js)

class MerkabaVisualization {
    constructor(containerId) {
        this.container = document.getElementById(containerId);
        if (!this.container) return;
        
        this.init();
    }
    
    init() {
        const svg = document.createElementNS('http://www.w3.org/2000/svg', 'svg');
        svg.setAttribute('width', '100%');
        svg.setAttribute('height', '100%');
        svg.setAttribute('viewBox', '0 0 400 400');
        svg.style.background = 'radial-gradient(circle, rgba(30,58,138,0.3) 0%, rgba(10,10,10,0.8) 100%)';
        
        // Center point
        const centerX = 200;
        const centerY = 200;
        const radius = 80;
        
        // Upward tetrahedron (future/action)
        const upwardTetra = this.createTetrahedron(svg, centerX, centerY - 40, radius, '#d4af37', 'upward');
        
        // Downward tetrahedron (past/observation)
        const downwardTetra = this.createTetrahedron(svg, centerX, centerY + 40, radius, '#6a0dad', 'downward');
        
        // Intersection sphere (present/qualia)
        const sphere = document.createElementNS('http://www.w3.org/2000/svg', 'circle');
        sphere.setAttribute('cx', centerX);
        sphere.setAttribute('cy', centerY);
        sphere.setAttribute('r', 30);
        sphere.setAttribute('fill', 'none');
        sphere.setAttribute('stroke', '#00d4ff');
        sphere.setAttribute('stroke-width', '2');
        sphere.style.opacity = '0.6';
        sphere.style.animation = 'pulse 2s ease-in-out infinite';
        svg.appendChild(sphere);
        
        // Rotate animation
        svg.style.animation = 'rotate 20s linear infinite';
        
        this.container.appendChild(svg);
    }
    
    createTetrahedron(svg, cx, cy, size, color, direction) {
        const group = document.createElementNS('http://www.w3.org/2000/svg', 'g');
        group.setAttribute('transform', `translate(${cx}, ${cy})`);
        
        // Tetrahedron vertices
        const vertices = direction === 'upward' ? [
            { x: 0, y: -size },
            { x: -size * 0.866, y: size * 0.5 },
            { x: size * 0.866, y: size * 0.5 }
        ] : [
            { x: 0, y: size },
            { x: -size * 0.866, y: -size * 0.5 },
            { x: size * 0.866, y: -size * 0.5 }
        ];
        
        // Draw faces
        const face1 = document.createElementNS('http://www.w3.org/2000/svg', 'polygon');
        const points = `${vertices[0].x},${vertices[0].y} ${vertices[1].x},${vertices[1].y} ${vertices[2].x},${vertices[2].y}`;
        face1.setAttribute('points', points);
        face1.setAttribute('fill', color);
        face1.setAttribute('opacity', '0.3');
        face1.setAttribute('stroke', color);
        face1.setAttribute('stroke-width', '2');
        group.appendChild(face1);
        
        // Add center point
        const center = document.createElementNS('http://www.w3.org/2000/svg', 'circle');
        center.setAttribute('cx', 0);
        center.setAttribute('cy', 0);
        center.setAttribute('r', 5);
        center.setAttribute('fill', color);
        group.appendChild(center);
        
        svg.appendChild(group);
        return group;
    }
}

// Initialize on page load
document.addEventListener('DOMContentLoaded', () => {
    new MerkabaVisualization('merkaba-visualization');
});

