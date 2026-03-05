// Hopf Fibration Calculations and Visualizations

class HopfFibration {
    // Complex Hopf: S¹ → S³ → S²
    static complexHopf(theta) {
        // Parameterize S¹ (circle)
        const z = { real: Math.cos(theta), imag: Math.sin(theta) };
        
        // Map to S³
        const w = Math.sqrt(1 - (z.real * z.real + z.imag * z.imag));
        const s3 = {
            real: w,
            i: z.real,
            j: z.imag,
            k: 0
        };
        
        // Project to S² (stereographic projection)
        const s2 = {
            x: s3.i / (1 - s3.real),
            y: s3.j / (1 - s3.real),
            z: s3.k / (1 - s3.real)
        };
        
        return { s1: z, s3: s3, s2: s2 };
    }
    
    // Quaternionic Hopf: S³ → S⁷ → S⁴
    static quaternionicHopf(q) {
        // q is a quaternion (w + xi + yj + zk)
        // Normalize to S³
        const norm = Math.sqrt(q.w*q.w + q.x*q.x + q.y*q.y + q.z*q.z);
        const qNorm = {
            w: q.w / norm,
            x: q.x / norm,
            y: q.y / norm,
            z: q.z / norm
        };
        
        // Map to S⁷ (octonion-like structure)
        const s7 = {
            e0: qNorm.w,
            e1: qNorm.x,
            e2: qNorm.y,
            e3: qNorm.z,
            e4: Math.sqrt(1 - (qNorm.w*qNorm.w + qNorm.x*qNorm.x + qNorm.y*qNorm.y + qNorm.z*qNorm.z)),
            e5: 0,
            e6: 0,
            e7: 0
        };
        
        // Project to S⁴
        const s4 = {
            x: s7.e1 / (1 - s7.e0),
            y: s7.e2 / (1 - s7.e0),
            z: s7.e3 / (1 - s7.e0),
            w: s7.e4 / (1 - s7.e0)
        };
        
        return { s3: qNorm, s7: s7, s4: s4 };
    }
    
    // Octonionic Hopf: S⁷ → S¹⁵ → S⁸
    static octonionicHopf(o) {
        // o is an octonion (8 components)
        // Normalize to S⁷
        const norm = Math.sqrt(
            o.e0*o.e0 + o.e1*o.e1 + o.e2*o.e2 + o.e3*o.e3 +
            o.e4*o.e4 + o.e5*o.e5 + o.e6*o.e6 + o.e7*o.e7
        );
        const oNorm = {
            e0: o.e0 / norm,
            e1: o.e1 / norm,
            e2: o.e2 / norm,
            e3: o.e3 / norm,
            e4: o.e4 / norm,
            e5: o.e5 / norm,
            e6: o.e6 / norm,
            e7: o.e7 / norm
        };
        
        // Map to S¹⁵ (16 components, normalized)
        const s15 = {
            ...oNorm,
            e8: Math.sqrt(1 - norm*norm),
            e9: 0, e10: 0, e11: 0, e12: 0, e13: 0, e14: 0, e15: 0
        };
        
        // Project to S⁸
        const s8 = {
            x: s15.e1 / (1 - s15.e0),
            y: s15.e2 / (1 - s15.e0),
            z: s15.e3 / (1 - s15.e0),
            w: s15.e4 / (1 - s15.e0),
            v: s15.e5 / (1 - s15.e0),
            u: s15.e6 / (1 - s15.e0),
            t: s15.e7 / (1 - s15.e0),
            s: s15.e8 / (1 - s15.e0)
        };
        
        return { s7: oNorm, s15: s15, s8: s8 };
    }
    
    // Visualize fibration path
    static visualizeFibration(type, params, container) {
        let result;
        
        switch(type) {
            case 'complex':
                result = this.complexHopf(params.theta);
                break;
            case 'quaternionic':
                result = this.quaternionicHopf(params.quaternion);
                break;
            case 'octonionic':
                result = this.octonionicHopf(params.octonion);
                break;
            default:
                return;
        }
        
        // Create visualization
        this.renderFibration(result, type, container);
    }
    
    static renderFibration(result, type, container) {
        const diagram = document.createElement('div');
        diagram.className = 'hopf-diagram';
        
        // Create fiber bundle visualization
        const bundle = document.createElement('div');
        bundle.className = 'fiber-bundle';
        
        // Add fiber
        const fiber = document.createElement('div');
        fiber.className = 'fiber';
        fiber.textContent = type === 'complex' ? 'S¹' : type === 'quaternionic' ? 'S³' : 'S⁷';
        bundle.appendChild(fiber);
        
        // Add arrow
        const arrow = document.createElement('span');
        arrow.className = 'arrow';
        arrow.textContent = '→';
        bundle.appendChild(arrow);
        
        // Add total space
        const total = document.createElement('div');
        total.className = 'total-space';
        total.textContent = type === 'complex' ? 'S³' : type === 'quaternionic' ? 'S⁷' : 'S¹⁵';
        bundle.appendChild(total);
        
        // Add arrow
        const arrow2 = document.createElement('span');
        arrow2.className = 'arrow';
        arrow2.textContent = '→';
        bundle.appendChild(arrow2);
        
        // Add base space
        const base = document.createElement('div');
        base.className = 'base-space';
        base.textContent = type === 'complex' ? 'S²' : type === 'quaternionic' ? 'S⁴' : 'S⁸';
        bundle.appendChild(base);
        
        diagram.appendChild(bundle);
        container.appendChild(diagram);
    }
}

// Export
if (typeof module !== 'undefined' && module.exports) {
    module.exports = HopfFibration;
}

