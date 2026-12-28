// Les secrets de la pyramide — les matières : des textures dessinées ici au chargement (aucune image à télécharger),
// et la remise en mètres des modèles GLB (écrits serrés par outils/atelier.py).
import * as THREE from '../jeu-3d-chateau/lib/three-gltf.min.js';

export function alea(g) { let s = g >>> 0; return () => { s = (s * 1664525 + 1013904223) >>> 0; return s / 4294967296; }; }
export function toile(l, h, f) { const c = document.createElement('canvas'); c.width = l; c.height = h; f(c.getContext('2d'), l, h); return c; }
export function texture(c, metres = 0, srgb = true) {
  const x = new THREE.CanvasTexture(c);
  if (metres) { x.wrapS = x.wrapT = THREE.RepeatWrapping; x.repeat.set(1 / metres, 1 / metres); }
  if (srgb) x.colorSpace = THREE.SRGBColorSpace;
  x.anisotropy = 4; return x;
}
const gris = (v, a = 1) => `rgba(${Math.min(255, v) | 0},${Math.min(255, v * .985) | 0},${Math.min(255, v * .95) | 0},${a})`;
function taches(x, t, r, n, base, ecart, a = .5, smin = 8, smax = 40) {
  for (let i = 0; i < n; i++) {
    const u = r() * t, v = r() * t, s = smin + r() * (smax - smin), c = base + (r() - .5) * 2 * ecart;
    for (const [dx, dy] of [[0, 0], [t, 0], [0, t], [-t, 0], [0, -t], [t, t], [-t, -t], [t, -t], [-t, t]]) {
      if (u + dx + s < 0 || u + dx - s > t || v + dy + s < 0 || v + dy - s > t) continue;
      const g = x.createRadialGradient(u + dx, v + dy, 0, u + dx, v + dy, s);
      g.addColorStop(0, gris(c, a)); g.addColorStop(1, gris(c, 0)); x.fillStyle = g; x.fillRect(u + dx - s, v + dy - s, s * 2, s * 2);
    }
  }
}
function grain(x, t, r, n, a) { for (let i = 0; i < n; i++) { const v = r() < .5 ? 0 : 255; x.fillStyle = `rgba(${v},${v},${v},${r() * a})`; const s = 1 + r() * 2; x.fillRect(r() * t, r() * t, s, s); } }

// une maçonnerie de blocs : rangs et joints ; rend la couleur et le relief
function appareil(seme, rangs, wmin, wmax, base, ecart, joint, metres, grains = 2600) {
  const T = 512, r = alea(seme), haut = toile(T, T, x => { x.fillStyle = '#000'; x.fillRect(0, 0, T, T); }), hx = haut.getContext('2d');
  const c = toile(T, T, x => {
    x.fillStyle = gris(base * .66); x.fillRect(0, 0, T, T);
    const h = T / rangs;
    for (let j = 0; j < rangs; j++) {
      const l = []; let tot = 0; while (tot < T - wmin * .6) { const w = wmin + r() * (wmax - wmin); l.push(w); tot += w; }
      const k = T / tot; let u = r() * 40;
      for (let w of l) {
        w *= k; const v = base - ecart + r() * ecart * 2, ch = r() * 8 - 3;
        for (const dx of [0, T]) {
          const a = u - dx; if (a > T || a + w < 0) continue;
          x.fillStyle = `rgb(${v + ch | 0},${v | 0},${v - ch - 4 | 0})`; x.fillRect(a + joint / 2, j * h + joint / 2, w - joint, h - joint);
          const g = x.createLinearGradient(0, j * h, 0, j * h + h); g.addColorStop(0, 'rgba(0,0,0,.1)'); g.addColorStop(.3, 'rgba(0,0,0,0)'); g.addColorStop(1, 'rgba(255,255,255,.12)');
          x.fillStyle = g; x.fillRect(a + joint / 2, j * h + joint / 2, w - joint, h - joint);
          hx.fillStyle = gris(200 + r() * 55); hx.fillRect(a + joint, j * h + joint, w - joint * 2, h - joint * 2);
        }
        u += w;
      }
    }
    x.globalAlpha = .7; taches(x, T, r, 70, base - 12, 26, .28, 14, 70); x.globalAlpha = 1; grain(x, T, r, grains, .1);
  });
  grain(hx, T, r, 3000, .2);
  return { map: texture(c, metres), bumpMap: texture(haut, metres, false) };
}
const TEX = {};
export function faitTextures() {
  TEX.calcaire = appareil(7, 8, 70, 140, 232, 16, 3, 6);
  TEX.parement = appareil(9, 6, 110, 190, 246, 5, 2, 15, 1200);          // le parement poli : de grands blocs presque sans joints
  { const x = TEX.parement.map.image.getContext('2d'); x.fillStyle = 'rgba(250,244,230,.55)'; x.fillRect(0, 0, 512, 512); }
  TEX.pierre = (() => {
    const T = 256, r = alea(31), h = toile(T, T, x => { x.fillStyle = gris(128); x.fillRect(0, 0, T, T); taches(x, T, r, 260, 128, 110, .5, 5, 26); grain(x, T, r, 2500, .4); });
    const c = toile(T, T, x => { x.fillStyle = gris(232); x.fillRect(0, 0, T, T); taches(x, T, r, 120, 228, 28, .4, 6, 40); grain(x, T, r, 2600, .12); });
    return { map: texture(c, 1.6), bumpMap: texture(h, 1.6, false) };
  })();
  TEX.brique = (() => {          // un enduit de limon et de paille, avec quelques briques qui affleurent
    const T = 512, r = alea(19), b = appareil(23, 16, 60, 76, 205, 16, 4, 3), c = b.map.image, x = c.getContext('2d');
    x.globalAlpha = .82; x.fillStyle = gris(226); x.beginPath();
    for (let j = 0; j < T; j += 8) for (let i = 0; i < T; i += 8) { const v = Math.sin(i * 6.2832 / T * 2 + 1) + Math.sin(j * 6.2832 / T * 3) + Math.sin((i + j) * 6.2832 / T * 2); if (v > -.9) x.rect(i, j, 8, 8); }
    x.fill(); x.globalAlpha = 1; taches(x, T, r, 130, 222, 24, .4, 10, 46);
    for (let i = 0; i < 700; i++) { x.strokeStyle = r() < .5 ? 'rgba(255,240,190,.35)' : 'rgba(90,60,30,.22)'; const u = r() * T, v = r() * T, a = r() * 6.3; x.beginPath(); x.moveTo(u, v); x.lineTo(u + Math.cos(a) * 9, v + Math.sin(a) * 9); x.stroke(); }
    return { map: b.map };
  })();
  TEX.bois = { map: texture(toile(256, 256, (x, t) => {
    const r = alea(11), n = 8, h = t / n;
    for (let j = 0; j < n; j++) {
      x.fillStyle = gris(208 + r() * 44); x.fillRect(0, j * h, t, h);
      for (let i = 0; i < 30; i++) { x.fillStyle = gris(110 + r() * 60, .22); x.fillRect(r() * t, j * h + r() * h, 30 + r() * 120, 1); }
      x.fillStyle = 'rgba(0,0,0,.45)'; x.fillRect(0, j * h, t, 2);
    }
  }), 2) };
  TEX.natte = { map: texture(toile(128, 128, (x, t) => {
    const n = 8, h = t / n, r = alea(4);
    for (let j = 0; j < n; j++) for (let i = 0; i < n; i++) {
      const g = (i + j) % 2 ? x.createLinearGradient(i * h, 0, i * h + h, 0) : x.createLinearGradient(0, j * h, 0, j * h + h);
      const v = 200 + r() * 40; g.addColorStop(0, gris(v * .62)); g.addColorStop(.5, gris(v)); g.addColorStop(1, gris(v * .62)); x.fillStyle = g; x.fillRect(i * h, j * h, h, h);
    }
  }), .5) };
  TEX.granit = { map: texture(toile(256, 256, (x, t) => { const r = alea(8); x.fillStyle = gris(205); x.fillRect(0, 0, t, t); for (let i = 0; i < 5200; i++) { x.fillStyle = gris([90, 150, 255, 235][r() * 4 | 0], .5); const s = 1 + r() * 3; x.fillRect(r() * t, r() * t, s, s); } }), 1.2) };
  TEX.coupe = TEX.calcaire;
}

const recettes = {
  perso: { roughness: .82 }, uni: { roughness: .88 },
  calcaire: () => ({ ...TEX.calcaire, bumpScale: 2.2, roughness: .9 }), coupe: () => ({ ...TEX.calcaire, bumpScale: 2, roughness: .95 }),
  brique: () => ({ ...TEX.brique, roughness: 1 }), bois: () => ({ ...TEX.bois, roughness: .82 }), natte: () => ({ ...TEX.natte, roughness: 1 }),
  statue: { roughness: .38, metalness: .25 }, granit: () => ({ ...TEX.granit, roughness: .5 }), or: { roughness: .34, metalness: .75 }, feuille: { roughness: .8, side: THREE.DoubleSide },
  paroi: { roughness: 1, emissive: 0x9a5212, emissiveIntensity: .9 },
  parement: () => ({ ...TEX.parement, bumpScale: .2, roughness: .62 }), pierre: () => ({ ...TEX.pierre, bumpScale: 2.5, roughness: .95 }),
  toile: { roughness: 1, side: THREE.DoubleSide }
};
const cache = {};
export function matiere(nom, zone = '') {
  const cle = nom + '|' + zone; if (cache[cle]) return cache[cle];
  let m;
  if (nom === 'feu') m = new THREE.MeshBasicMaterial({ color: new THREE.Color(3, 2.1, 1.1) });
  else if (nom === 'sombre') m = new THREE.MeshBasicMaterial({ vertexColors: true });
  else { const r = recettes[nom] || recettes.uni; m = new THREE.MeshStandardMaterial({ vertexColors: true, ...(typeof r === 'function' ? r() : r) }); }
  m.name = nom; return cache[cle] = m;
}

// un nœud du GLB -> un groupe en mètres, avec les matières du jeu
export function prepare(n) {
  n.updateMatrix(); const g = new THREE.Group(); g.name = n.name;
  const e = n.scale.x, t = n.position, l = n.isMesh ? [n] : n.children;
  for (const m of l) {
    const v = m.geometry, p = v.attributes.position, f = new Float32Array(p.count * 3);
    for (let i = 0; i < p.count; i++) { f[i * 3] = p.getX(i) * e + t.x; f[i * 3 + 1] = p.getY(i) * e + t.y; f[i * 3 + 2] = p.getZ(i) * e + t.z; }
    const w = new THREE.BufferGeometry(); w.setAttribute('position', new THREE.BufferAttribute(f, 3)); w.setAttribute('normal', v.attributes.normal); w.setAttribute('color', v.attributes.color); w.setIndex(v.index);
    if (v.attributes.uv) { const u = v.attributes.uv, a = new Float32Array(u.count * 2); for (let i = 0; i < u.count * 2; i++) a[i] = u.array[i] / 256; w.setAttribute('uv', new THREE.BufferAttribute(a, 2)); }
    w.computeBoundingSphere(); w.computeBoundingBox();
    const o = new THREE.Mesh(w, matiere(m.material.name)); o.name = n.name;
    const plat = ['feu', 'sombre'].includes(m.material.name); o.castShadow = !plat; o.receiveShadow = !plat;
    g.add(o);
  }
  return g;
}
