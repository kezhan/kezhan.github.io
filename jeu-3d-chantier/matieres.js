/* Le grand chantier : la matière commune à tous les modèles.
 * Une seule matière pour tout : la couleur vient des sommets, et leur canal alpha porte un code
 * (voir outils/atelier.py) : mat ou brillant, métal, lumière, brique, béton, bois. Une pièce = un appel de dessin. */
import * as T from '../jeu-3d-globe/moteur/three.min.js';

export function matiereTout(options = {}) {
  const m = new T.MeshStandardMaterial(Object.assign({vertexColors: true, roughness: 1, metalness: 1}, options));
  m.onBeforeCompile = sh => {
    sh.vertexShader = sh.vertexShader.replace('#include <common>', '#include <common>\nvarying vec3 vLoc; varying vec3 vNloc;')
      .replace('#include <begin_vertex>', '#include <begin_vertex>\n vLoc = position; vNloc = normal;');
    sh.fragmentShader = sh.fragmentShader.replace('#include <common>', `#include <common>
      varying vec3 vLoc; varying vec3 vNloc;
      float has(vec3 p){ p = fract(p * vec3(.1031, .1030, .0973)); p += dot(p, p.yxz + 33.33); return fract((p.x + p.y) * p.z); }
      float grain(vec3 p){ vec3 i = floor(p), f = fract(p); f = f * f * (3. - 2. * f);
        return mix(mix(mix(has(i), has(i + vec3(1,0,0)), f.x), mix(has(i + vec3(0,1,0)), has(i + vec3(1,1,0)), f.x), f.y),
                   mix(mix(has(i + vec3(0,0,1)), has(i + vec3(1,0,1)), f.x), mix(has(i + vec3(0,1,1)), has(i + vec3(1,1,1)), f.x), f.y), f.z); }`)
      .replace('#include <color_fragment>', `
        float code = floor(vColor.a * 255. + .5); vec3 teinte = vColor.rgb; float rug = .8, met = 0., lum = 0.;
        if (code > 254.5) lum = 1.;
        else if (code > 127.5) { met = .85; rug = (code - 128.) / 124.; teinte *= .93 + .14 * grain(vLoc * 9.); }
        else if (code > 123.5) {
          vec2 q = abs(vNloc.x) > .7 ? vLoc.zy : abs(vNloc.y) > .7 ? vLoc.xz : vLoc.xy; q /= vec2(.46, .19);
          float rang = floor(q.y); q.x += mod(rang, 2.) * .5; vec2 fq = fract(q), w = fwidth(q) * .7;
          vec2 bord = smoothstep(vec2(.035, .08) - w, vec2(.035, .08) + w, fq) * smoothstep(vec2(.035, .08) - w, vec2(.035, .08) + w, 1. - fq);
          float t = has(vec3(floor(q.x), rang, 3.)); float br = bord.x * bord.y;
          teinte = mix(vec3(.62, .53, .42), teinte * (.72 + .5 * t), br); rug = .88; }
        else if (code > 121.5) { float g = grain(vLoc * 26.) * .5 + grain(vLoc * 5.) * .5; teinte *= .86 + .28 * g; rug = .9; }
        else if (code > 119.5) { vec3 l = vLoc * vec3(3., 34., 34.); if (abs(vNloc.x) > .8) l = vLoc * 30.; float g = grain(l); teinte *= .8 + .36 * g; rug = .72; }
        else { rug = code / 119.; teinte *= .965 + .07 * grain(vLoc * 7.); }
        diffuseColor.rgb *= teinte;`)
      .replace('#include <roughnessmap_fragment>', 'float roughnessFactor = max(rug, .06);')
      .replace('#include <metalnessmap_fragment>', 'float metalnessFactor = met;')
      .replace('#include <emissivemap_fragment>', '#include <emissivemap_fragment>\n totalEmissiveRadiance += teinte * lum * 1.1;');
  };
  return m;
}

/* un petit ciel fabriqué pour les reflets : haut bleu, horizon doré, sol ocre, et un soleil doux */
export function cielReflets(rendu) {
  const sc = new T.Scene();
  sc.add(new T.Mesh(new T.SphereGeometry(50, 32, 20), new T.ShaderMaterial({side: T.BackSide,
    vertexShader: 'varying vec3 vP; void main(){ vP = position; gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.); }',
    fragmentShader: `varying vec3 vP; void main(){ vec3 d = normalize(vP); float h = d.y;
      vec3 c = mix(vec3(1.05, .93, .78), vec3(.32, .55, .95), smoothstep(-.02, .55, h));
      c = mix(vec3(.5, .37, .24), c, smoothstep(-.12, .03, h));
      float s = max(0., dot(d, normalize(vec3(-.55, .62, .56)))); c += vec3(1., .86, .62) * (pow(s, 90.) * 14. + pow(s, 8.) * .7);
      gl_FragColor = vec4(c, 1.); }`})));
  const p = new T.PMREMGenerator(rendu), t = p.fromScene(sc, 0.02).texture; p.dispose(); return t;
}

/* les positions du fichier sont sur 16 bits, à l'échelle du nœud « ~ » : on les remet en mètres, une fois par forme */
export function preparer(scene) {
  const fait = new Map(), noeuds = [];
  scene.traverse(o => { if (o.isMesh) noeuds.push(o); });
  for (const o of noeuds) {
    const cle = o.geometry.uuid + o.scale.x; let g = fait.get(cle);
    if (!g) {
      const p = o.geometry.attributes.position, n = p.count, f = new Float32Array(n * 3), e = o.scale.x, c = o.position;
      for (let i = 0; i < n; i++) { f[i * 3] = p.getX(i) * e + c.x; f[i * 3 + 1] = p.getY(i) * e + c.y; f[i * 3 + 2] = p.getZ(i) * e + c.z; }
      g = new T.BufferGeometry(); g.setAttribute('position', new T.BufferAttribute(f, 3));
      for (const k of ['normal', 'color']) g.setAttribute(k, o.geometry.attributes[k]);
      g.setIndex(o.geometry.index); g.computeBoundingSphere(); g.computeBoundingBox(); fait.set(cle, g);
    }
    o.geometry = g; o.scale.set(1, 1, 1); o.position.set(0, 0, 0); o.updateMatrix();
  }
  return scene;
}
