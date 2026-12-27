/* Le personnage du joueur en 3D, articulé : page des joueurs et Sentier des calculs.
 *   import { creer } from '../joueurs/perso3d.js';
 *   const p = await creer({ perso: 'chat', couleur: '#2f8fd0', tenue: { tete: 'casquette' } });  scene.add(p.objet);  p.vetir(tenue, couleur);  p.jouer('saute');  p.temps(dt);
 * Les formes viennent de modeles/*.glb (voir outils/modeles.py) ; les yeux, le nez et la bouche sont posés ici, pour cligner et sourire. */
import * as THREE from '../ile-des-jeux/lib/three.module.min.js';
import { GLTFLoader } from '../ile-des-jeux/lib/GLTFLoader.js';
const ICI = new URL('.', import.meta.url).href, memo = {};
export { THREE };
export function charger(nom) { return memo[nom] || (memo[nom] = new GLTFLoader().loadAsync(ICI + 'modeles/' + nom + '.glb').catch(e => { delete memo[nom]; throw e; })); }
const DUR = { noeud: ['noeud_t', 'noeud_f'], echarpe: ['echarpe_t'], medaille: ['medaille_t', 'medaille_f'], cape: ['cape_t', 'cape_col_t', 'cape_f'], ailes: ['ailes_f'], casquette: ['casquette_t', 'casquette_f'], magicien: ['magicien_t', 'magicien_f'], couronne: ['couronne_f'] };
const matiere = o => new THREE.MeshPhysicalMaterial(Object.assign({ vertexColors: true, roughness: 0.62, metalness: 0, sheen: 0.55, sheenRoughness: 0.55, sheenColor: new THREE.Color('#ffffff') }, o));
const noir = new THREE.MeshPhysicalMaterial({ color: '#15151f', roughness: 0.12, clearcoat: 1, clearcoatRoughness: 0.05 }), blanc = new THREE.MeshPhysicalMaterial({ color: '#ffffff', roughness: 0.25, clearcoat: 0.6 }), lueur = new THREE.MeshBasicMaterial({ color: '#ffffff' });
const trait = new THREE.MeshStandardMaterial({ color: '#2a1a1c', roughness: 0.6 }), boule = new THREE.SphereGeometry(1, 28, 20);
function fil(pts, r, m) { const v = pts.map(p => new THREE.Vector3(...p)), g = new THREE.Group(), c = new THREE.CatmullRomCurve3(v); g.add(new THREE.Mesh(new THREE.TubeGeometry(c, 28, r, 8), m)); [v[0], v[v.length - 1]].forEach(p => { const b = new THREE.Mesh(boule, m); b.position.copy(p); b.scale.setScalar(r); g.add(b); }); return g; }
function ombres(o, oui) { o.traverse(x => { if (x.isMesh) { x.castShadow = oui; x.receiveShadow = oui; } }); }

export async function creer(j, options = {}) {
  const modele = await charger(j.perso), e = modele.scene.userData, peau = matiere(), objet = new THREE.Group(), axe = new THREE.Group(), P = {};
  objet.add(axe);
  modele.scene.children.forEach(n => { const c = n.clone(true); c.traverse(x => { if (x.isMesh) x.material = peau; }); P[n.name] = c; c.userData.base = c.position.clone(); axe.add(c); });
  const T = P.tete, yeux = [], joie = new THREE.Group(), face = new THREE.Group(); T.add(face, joie);
  e.yeux.forEach((y, i) => {
    const g = new THREE.Group(), n = new THREE.Vector3(...y.n), r = y.r; g.position.set(...y.p); g.quaternion.setFromUnitVectors(new THREE.Vector3(0, 0, 1), n);
    if (e.blanc) { const b = new THREE.Mesh(boule, blanc); b.scale.set(r * 1.25, r * 1.25, r * 0.7); g.add(b); }
    const o = new THREE.Mesh(boule, noir); o.scale.set(r * (e.blanc ? 0.72 : 0.86), r * (e.blanc ? 0.8 : 1.05), r * 0.5); o.position.z = e.blanc ? r * 0.42 : 0; g.add(o);
    [[-0.3, 0.38, 0.25], [0.26, -0.34, 0.12]].forEach(v => { const l = new THREE.Mesh(boule, lueur); l.scale.set(r * v[2], r * v[2], r * 0.08); l.position.set(r * v[0], r * v[1], (e.blanc ? r * 0.42 : 0) + r * 0.46); g.add(l); });
    yeux.push(g); face.add(g); joie.add(fil(e.joie[i], 0.017, j.perso === 'panda' ? blanc : trait));
  });
  joie.visible = false;
  (e.bouche || []).forEach(l => T.add(fil(l, 0.0125, trait)));
  if (e.nez) { const m = new THREE.Mesh(boule, new THREE.MeshPhysicalMaterial({ color: e.nez.c, roughness: 0.25, clearcoat: 0.8 })); m.position.set(...e.nez.p); m.scale.set(e.nez.r, e.nez.r * 0.74, e.nez.r * 0.72); T.add(m); }
  if (e.dents) { const m = new THREE.Mesh(new THREE.BoxGeometry(0.075, 0.075, 0.03), blanc); m.position.set(...e.dents); T.add(m); }
  (e.moustaches || []).forEach((p, i) => { const s = p[0] < 0 ? -1 : 1, bas = i % 2; T.add(fil([p, [p[0] + s * 0.17, p[1] + (bas ? -0.03 : 0.02), p[2] - 0.02], [p[0] + s * 0.33, p[1] + (bas ? -0.09 : 0.02), p[2] - 0.12]], 0.0065, blanc)); });

  /* ---------- les habits ---------- */
  let portes = [], fois = 0;
  async function vetir(tenue, couleur) {
    const ids = Object.values(tenue || {}), moi = ++fois, lus = {};
    await Promise.all(ids.filter(id => DUR[id]).map(id => charger('habit-' + id).then(h => { lus[id] = h; }, () => { })));      // un habit illisible n'empêche pas de jouer
    if (moi !== fois) return;
    portes.forEach(o => o.parent && o.parent.remove(o)); portes = [];
    ids.forEach(id => {
      if (id === 'lunettes') {
        const g = new THREE.Group(), m = new THREE.MeshPhysicalMaterial({ color: '#20243c', roughness: 0.3, clearcoat: 1 }), v = new THREE.MeshPhysicalMaterial({ color: '#dff2ff', transparent: true, opacity: 0.22, roughness: 0.05, clearcoat: 1, depthWrite: false }), a = e.yeux.map(y => new THREE.Vector3(...y.p)), R = Math.min(0.165, Math.abs(a[0].x - a[1].x) / 2 - 0.028), z = Math.max(a[0].z, a[1].z) + (e.blanc ? 0.12 : 0.075);
        a.forEach(p => { const t = new THREE.Mesh(new THREE.TorusGeometry(R, 0.021, 12, 40), m), w = new THREE.Mesh(new THREE.CircleGeometry(R, 32), v), s = Math.sign(p.x); [t, w].forEach(o => { o.position.set(p.x, p.y - 0.005, z - 0.03); o.rotation.y = s * 0.22; g.add(o); });
          g.add(fil([[p.x + s * R * 0.97, p.y + 0.03, z - 0.075], [s * 0.49, p.y + 0.04, z - 0.25], [s * 0.52, p.y + 0.03, z - 0.44]], 0.017, m)); });
        g.add(fil([[a[0].x + R * 0.95, a[0].y + 0.02, z - 0.005], [0, a[0].y + 0.055, z + 0.02], [a[1].x - R * 0.95, a[0].y + 0.02, z - 0.005]], 0.017, m)); T.add(g); portes.push(g); return;
      }
      if (lus[id]) DUR[id].forEach(n => {
        const o = lus[id].scene.getObjectByName(n).clone(true), or = /^(couronne|medaille)_f$/.test(n), tete = /^(casquette|magicien|couronne)/.test(n);
        const m = matiere(/_t$/.test(n) ? { color: couleur || '#e2543b' } : or ? { roughness: 0.28, metalness: 0.35, sheen: 0 } : n === 'ailes_f' ? { emissive: '#9fc4ea', emissiveIntensity: 0.12 } : {}); if (n === 'cape_t') m.side = THREE.DoubleSide;
        o.traverse(x => { if (x.isMesh) x.material = m; });
        if (tete) { const c = e.chapeau; o.position.set(c[0], c[1] + (/^casquette/.test(n) ? (e.blanc ? 0.26 : 0.075) : /^magicien/.test(n) ? 0.05 : 0), c[2]); if (e.blanc && /^casquette/.test(n)) o.position.z -= 0.16; if (c[3] !== 1) o.scale.setScalar(c[3]); T.add(o); } else { o.position.set(0, 0, 0); P.corps.add(o); }
        portes.push(o);
      });
    });
    ombres(objet, options.ombres !== false);
  }
  await vetir(j.tenue, j.couleur);

  /* ---------- les gestes ---------- */
  let t = Math.random() * 9, geste = 'attend', tg = 0, fin = null, clin = 2, content = 0; const calme = options.calme || false, s = Math.sin;
  const DUREE = { saute: 0.95, salue: 1.7, triste: 1.5, danse: 2.6 };
  function jouer(g, apres) { geste = g; tg = 0; fin = apres || null; if (g === 'saute' || g === 'danse' || g === 'salue') content = DUREE[g] + 0.5; }
  function temps(dt) {
    dt = Math.min(dt, 0.05); t += dt; tg += dt; clin -= dt; content -= dt; if (clin < -0.14) clin = 1.8 + Math.random() * 3.5;
    let y = 0, ec = 1 + (calme ? 0 : s(t * 2.3) * 0.012), bG = 0.10 + s(t * 2.3) * 0.03, bD = -bG, bGx = 0, bDx = 0, jG = 0, jD = 0, tx = s(t * 1.1) * 0.03, tz = s(t * 0.7) * 0.03, ty = s(t * 0.45) * 0.10, ry = 0, rz = 0, ferme = clin < 0;
    if (geste === 'marche') { const a = s(tg * 11); jG = a * 0.8; jD = -a * 0.8; bGx = -a * 0.7; bDx = a * 0.7; y = Math.abs(s(tg * 11)) * 0.06; rz = s(tg * 11) * 0.05; tx = 0; ty = 0; }
    else if (geste === 'vol') { const m = Math.min(1, tg * 6); bG = 0.1 + 1.9 * m; bD = -bG; jG = 0.55 * m; jD = -0.35 * m; ec = 1 + 0.07 * m; tx = -0.12 * m; }
    else if (geste === 'saute') { const k = tg / DUREE.saute, h = k < 0.22 ? 0 : k < 0.8 ? s((k - 0.22) / 0.58 * Math.PI) : 0; y = h * 0.55; ec = k < 0.22 ? 1 - s(k / 0.22 * Math.PI) * 0.16 : k < 0.8 ? 1 + 0.08 * Math.cos((k - 0.22) / 0.58 * Math.PI) : 1 - s((k - 0.8) / 0.2 * Math.PI) * 0.12; bG = 0.1 + 2.2 * h; bD = -bG; jG = h * 0.4; jD = -h * 0.4; }
    else if (geste === 'salue') { const m = Math.min(1, tg * 5, (DUREE.salue - tg) * 5); bD = -bG * (1 - m) - m * (2.45 + s(tg * 12) * 0.28); tz = 0.12 * m; ty = 0; }
    else if (geste === 'danse') { const a = s(tg * 8); y = Math.abs(a) * 0.12; rz = a * 0.10; ry = s(tg * 4) * 0.5; bG = 1.6 + a * 0.6; bD = -1.6 + a * 0.6; tz = -a * 0.12; }
    else if (geste === 'triste') { const m = Math.min(1, tg * 4, (DUREE.triste - tg) * 4); tx = 0.34 * m; tz = s(tg * 7) * 0.07 * m; ty = 0; ec = 1 - 0.05 * m; bG = 0.02; bD = -0.02; bGx = bDx = -0.12 * m; }
    axe.position.y = y; axe.rotation.set(0, ry, rz); axe.scale.set(1 / Math.sqrt(ec), ec, 1 / Math.sqrt(ec));
    T.rotation.set(tx, ty, tz); P.brasG.rotation.set(bGx, 0, -bG); P.brasD.rotation.set(bDx, 0, -bD); P.jambeG.rotation.x = jG; P.jambeD.rotation.x = jD;
    joie.visible = content > 0; face.visible = !joie.visible; yeux.forEach(g => { g.scale.y = ferme ? 0.12 : 1; });
    if (DUREE[geste] && tg >= DUREE[geste]) { const f = fin; geste = 'attend'; fin = null; if (f) f(); }
  }
  temps(0);
  return { objet, parties: P, vetir, jouer, temps, geste: () => geste, habits: () => portes.length };
}

// lumière douce de studio, sans image à télécharger : un ciel clair, un sol chaud, deux grandes lampes
export function studio(rendu, haut = '#dcecff', bas = '#e9cfae') {
  const s = new THREE.Scene(), g = new THREE.SphereGeometry(10, 32, 16), c = new Float32Array(g.attributes.position.count * 3), a = new THREE.Color(haut), b = new THREE.Color(bas), x = new THREE.Color();
  for (let i = 0; i < c.length / 3; i++) { x.lerpColors(b, a, THREE.MathUtils.smoothstep(g.attributes.position.getY(i), -4, 5)); c.set([x.r, x.g, x.b], i * 3); }
  g.setAttribute('color', new THREE.BufferAttribute(c, 3)); s.add(new THREE.Mesh(g, new THREE.MeshBasicMaterial({ vertexColors: true, side: THREE.BackSide })));
  [[-5, 5, 5, 3.2, 9], [6, 3, 2, 2.2, 4]].forEach(v => { const m = new THREE.Mesh(new THREE.PlaneGeometry(v[3], v[3]), new THREE.MeshBasicMaterial({ color: new THREE.Color(v[4], v[4], v[4]), side: THREE.DoubleSide })); m.position.set(v[0], v[1], v[2]); m.lookAt(0, 0, 0); s.add(m); });
  const p = new THREE.PMREMGenerator(rendu), t = p.fromScene(s, 0.03).texture; p.dispose(); return t;
}
// l'ombre douce juste sous les pieds
export function tache(r) {
  const n = 64, d = new Uint8Array(n * n * 4); for (let i = 0; i < n * n; i++) { const x = (i % n + 0.5) / n * 2 - 1, y = (Math.floor(i / n) + 0.5) / n * 2 - 1, k = Math.max(0, 1 - Math.hypot(x, y)); d.set([24, 28, 60, 255 * 0.5 * k * k * (3 - 2 * k)], i * 4); }
  const t = new THREE.DataTexture(d, n, n); t.magFilter = t.minFilter = THREE.LinearFilter; t.colorSpace = THREE.SRGBColorSpace; t.needsUpdate = true;
  const m = new THREE.Mesh(new THREE.PlaneGeometry(r * 2, r * 1.7), new THREE.MeshBasicMaterial({ map: t, transparent: true, depthWrite: false })); m.rotation.x = -Math.PI / 2; m.position.y = 0.006; m.renderOrder = -1; return m;
}
export function nouveauRendu(toile, plus = {}) {
  const r = new THREE.WebGLRenderer(Object.assign({ canvas: toile, antialias: true, alpha: true }, plus)); r.outputColorSpace = THREE.SRGBColorSpace; r.toneMapping = THREE.NeutralToneMapping; r.toneMappingExposure = 1.0; return r;
}
// la petite scène de portrait : une lampe qui fait l'ombre, une lampe de contour, un sol qui ne montre que l'ombre
export function scenePortrait(rendu, avecSol = true) {
  const s = new THREE.Scene(); s.environment = studio(rendu); s.environmentIntensity = 0.62;
  const l = new THREE.DirectionalLight('#fff3df', 2.1); l.position.set(-2.4, 4.6, 3.6); l.target.position.set(0, 0.8, 0); s.add(l, l.target); const f = new THREE.DirectionalLight('#bcd4ff', 1.1); f.position.set(2.5, 3, -3.5); s.add(f);
  if (avecSol) { rendu.shadowMap.enabled = true; rendu.shadowMap.type = THREE.PCFSoftShadowMap; l.castShadow = true; l.shadow.mapSize.set(1024, 1024); l.shadow.radius = 5; l.shadow.bias = -0.0006; l.shadow.normalBias = 0.008; Object.assign(l.shadow.camera, { left: -1.6, right: 1.6, top: 2.2, bottom: -1.4, near: 1, far: 11 });
    const sol = new THREE.Mesh(new THREE.CircleGeometry(4, 48), new THREE.ShadowMaterial({ opacity: 0.22 })); sol.rotation.x = -Math.PI / 2; sol.receiveShadow = true; s.add(sol, tache(0.62)); }
  return s;
}
