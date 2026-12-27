/* Les cubes de l'architecte : le monde en 3D (three.js, rangé dans lib/).
 *
 * Une île, une place ronde, au milieu le plateau de construction posé sur sa table, autour la ville qui grandit.
 * Ce fichier dessine et écoute les doigts ; il ne sait rien des défis : jeu.js lui dit quoi montrer
 * (`preparer`, `montrerModele`, `placerChoix`, `montrerPatrons`...) et reçoit ce que fait l'enfant (`sur.*`).
 *
 * Gestes sur le plateau : on appuie sur une case ou sur un cube, un cube fantôme montre où le cube va tomber,
 * on peut glisser pour changer de colonne, on lâche pour poser. Un geste vif, ou un geste commencé à côté du
 * plateau, fait tourner la vue. La souris survole : le fantôme la suit.
 *
 * Le décor (grue, arbres, personnages, objets) vient de modeles/decor.glb, modélisé par outils/decor_blender.py.
 */
import * as T from './lib/three.min.js';
import { cherche } from './chargeur.js';

export const COULEURS = [0xe2483c, 0xf7be28, 0x3a86e8, 0x3cb06e, 0xf48cb0, 0x8c64dc];
export const PALETTE = COULEURS.map(c => '#' + c.toString(16).padStart(6, '0'));
const SOL = -0.75;                         // le sol de la place ; le dessus du plateau est à y = 0
const TAU = Math.PI * 2, borne = (v, a, b) => Math.max(a, Math.min(b, v));
const doux = t => t * t * (3 - 2 * t), sortie = t => 1 - Math.pow(1 - t, 3);
const rebond = t => { const s = 1.70158 * 1.4; t -= 1; return t * t * ((s + 1) * t + s) + 1; };

export function webglPossible() {
  try { const c = document.createElement('canvas'); return !!c.getContext('webgl2'); } catch (e) { return false; }
}

function hasard(graine) { let a = graine >>> 0; return () => { a |= 0; a = a + 0x6D2B79F5 | 0; let t = Math.imul(a ^ a >>> 15, 1 | a); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }; }

function toile(w, h, dessin) {
  const c = document.createElement('canvas'); c.width = w; c.height = h; dessin(c.getContext('2d'), w, h);
  const t = new T.CanvasTexture(c); t.colorSpace = T.SRGBColorSpace; t.anisotropy = 4; return t;
}

export function creerMonde(canvas, options) {
  const calme = !!options.calme, qualiteFixe = options.qualite === 'haute';
  const rendu = new T.WebGLRenderer({ canvas, antialias: options.lisse !== false, powerPreference: 'high-performance' });
  rendu.toneMapping = T.NeutralToneMapping; rendu.toneMappingExposure = 1.0;
  rendu.shadowMap.enabled = true; rendu.shadowMap.type = T.PCFShadowMap;
  // les ombres ne sont recalculées que lorsqu'un objet qui en porte a bougé (`ombreSale`) : au repos, une seule passe de dessin
  rendu.shadowMap.autoUpdate = false; rendu.shadowMap.needsUpdate = true;
  let ombreSale = true, aRendre = 3;
  /* pas plus de pixels que nécessaire : 2 par point d'écran au plus, et jamais plus de 2,8 millions à dessiner */
  const ratioVoulu = (w, hh) => Math.max(1, Math.min(window.devicePixelRatio || 1, 2, Math.sqrt(2.8e6 / Math.max(1, w * hh))));
  let ratio = ratioVoulu(window.innerWidth, window.innerHeight), ratioMax = 2;
  const scene = new T.Scene();
  scene.background = toile(4, 256, (g, w, h) => { const d = g.createLinearGradient(0, 0, 0, h); d.addColorStop(0, '#4aa8f0'); d.addColorStop(.55, '#a8dcff'); d.addColorStop(1, '#eef9ff'); g.fillStyle = d; g.fillRect(0, 0, w, h); });
  scene.fog = new T.Fog(0xd4ecff, 110, 320);
  let reflets = null;
  function faireReflets() {                 // les reflets doux du ciel ; à refaire si la carte graphique a perdu la mémoire
    const pm = new T.PMREMGenerator(rendu), piece = new T.RoomEnvironment(); if (reflets) reflets.dispose();
    reflets = pm.fromScene(piece, 0.04); pm.dispose(); piece.traverse(o => { if (o.geometry) o.geometry.dispose(); if (o.material) o.material.dispose(); });
    return reflets.texture;
  }
  scene.environment = faireReflets(); scene.environmentIntensity = 0.4;
  const camera = new T.PerspectiveCamera(32, 1, 0.5, 300);

  const ciel = new T.HemisphereLight(0xe4f1ff, 0xa9c98f, 0.95); scene.add(ciel);
  const soleil = new T.DirectionalLight(0xfff0d2, 2.3); soleil.position.set(-11, 19, 7); soleil.castShadow = true;
  Object.assign(soleil.shadow.camera, { left: -22, right: 22, top: 22, bottom: -22, near: 1, far: 60 });
  soleil.shadow.mapSize.set(2048, 2048); soleil.shadow.bias = -0.0005; soleil.shadow.normalBias = 0.04; soleil.shadow.radius = 2.5;
  scene.add(soleil);

  const sur = {};                           // ce que jeu.js écoute : pose, retire, plein, touche, tourne
  const M = { sur, ips: 60, pret: false, calme };

  /* ───────── petites animations ───────── */
  const anims = [];
  function anime(duree, fn, o = {}) {
    if (calme && !o.garde) duree = Math.min(duree, 0.01);
    const a = { t: -(o.delai && !(calme && !o.garde) ? o.delai : 0), d: Math.max(duree, 0.001), fn, fin: o.fin, groupe: o.groupe, sansOmbre: !!o.sansOmbre };
    anims.push(a); return a;
  }
  const stopper = groupe => { for (let i = anims.length - 1; i >= 0; i--) if (anims[i].groupe === groupe) anims.splice(i, 1); };

  /* ───────── matières partagées ───────── */
  const geoCube = new T.RoundedBoxGeometry(0.98, 0.98, 0.98, 2, 0.085);   // 300 triangles : à l'écran, les arêtes restent aussi rondes qu'avec 588
  const matCube = COULEURS.map(c => new T.MeshStandardMaterial({ color: c, roughness: 0.32, metalness: 0.02 }));
  const matFixe = new T.MeshStandardMaterial({ color: 0xf4efe6, roughness: 0.45 });
  const matFantome = new T.MeshStandardMaterial({ color: 0xffffff, transparent: true, opacity: 0.5, roughness: 0.4, depthWrite: false });
  const matManque = new T.MeshStandardMaterial({ color: 0x4fd08a, transparent: true, opacity: 0.55, emissive: 0x1f8a52, emissiveIntensity: 0.6, depthWrite: false });
  // « en trop » : rouge ET barré d'une croix, pour qui distingue mal le rouge du vert
  const croix = document.createElement('canvas'); croix.width = croix.height = 64;
  { const g = croix.getContext('2d'); g.fillStyle = '#ff3b30'; g.fillRect(0, 0, 64, 64); g.strokeStyle = '#fff'; g.lineWidth = 11; g.lineCap = 'round'; g.beginPath(); g.moveTo(15, 15); g.lineTo(49, 49); g.moveTo(49, 15); g.lineTo(15, 49); g.stroke(); }
  const texCroix = new T.CanvasTexture(croix); texCroix.colorSpace = T.SRGBColorSpace;
  const matTrop = new T.MeshBasicMaterial({ map: texCroix, transparent: true, opacity: 0.45, depthWrite: false });
  const matBois = new T.MeshStandardMaterial({ color: 0xc98f55, roughness: 0.6 });
  const matBoisF = new T.MeshStandardMaterial({ color: 0x8a5a34, roughness: 0.7 });
  const matSolide = { cube: 0xe2483c, boule: 0x3a86e8, cylindre: 0x3cb06e, cone: 0xf7be28, pyramide: 0x8c64dc };
  const ombres = o => { o.traverse(m => { if (m.isMesh) { m.castShadow = true; m.receiveShadow = true; } }); return o; };

  /* ───────── l'île, la place, la route ───────── */
  const decor = new T.Group(); scene.add(decor);
  (function ile() {
    const herbe = new T.Mesh(new T.CylinderGeometry(24.5, 23, 2.4, 72), [new T.MeshLambertMaterial({ color: 0x9b7a55 }), new T.MeshLambertMaterial({ color: 0x8fd070 }), new T.MeshLambertMaterial({ color: 0x9b7a55 })]);
    herbe.position.y = SOL - 1.2; herbe.receiveShadow = true; decor.add(herbe);
    // le sol couvre presque tout l'écran : une matière simple (Lambert) y coûte bien moins cher par pixel
    const disque = (r0, r1, coul, y) => { const m = new T.Mesh(r0 ? new T.RingGeometry(r0, r1, 72) : new T.CircleGeometry(r1, 72), new T.MeshLambertMaterial({ color: coul })); m.rotation.x = -Math.PI / 2; m.position.y = SOL + y; m.receiveShadow = true; decor.add(m); return m; };
    const pave = toile(512, 512, (g, w) => {
      g.fillStyle = '#f3e7cf'; g.fillRect(0, 0, w, w); g.strokeStyle = 'rgba(190,160,110,.35)'; g.lineWidth = 3;
      for (let r = 30; r < 256; r += 30) { g.beginPath(); g.arc(256, 256, r, 0, TAU); g.stroke(); const n = Math.round(r / 8); for (let i = 0; i < n; i++) { const a = i * TAU / n + r; g.beginPath(); g.moveTo(256 + Math.cos(a) * r, 256 + Math.sin(a) * r); g.lineTo(256 + Math.cos(a) * (r + 30), 256 + Math.sin(a) * (r + 30)); g.stroke(); } }
    });
    disque(0, 6.7, 0xffffff, 0.012, 0.85).material.map = pave;
    disque(6.7, 7.0, 0xd9b77e, 0.014); disque(7.3, 8.8, 0x8f96a3, 0.012, 0.95); disque(7.98, 8.12, 0xf4f1e4, 0.016);
    const mer = new T.Mesh(new T.CircleGeometry(260, 48), new T.MeshLambertMaterial({ color: 0x58b4ea }));
    mer.rotation.x = -Math.PI / 2; mer.position.y = SOL - 2.2; decor.add(mer);
  })();

  /* ───────── les modèles Blender ───────── */
  const gabarits = {};
  const modele = nom => (gabarits[nom] ? ombres(gabarits[nom].clone(true)) : null);
  /* semer un modèle en beaucoup d'exemplaires : un seul appel de dessin par matière */
  function semer(nom, places) {
    const g = gabarits[nom]; if (!g || !places.length) return;
    const m4 = new T.Matrix4(), q = new T.Quaternion(), e = new T.Vector3(), p = new T.Vector3(), haut = new T.Vector3(0, 1, 0);
    g.updateMatrixWorld(true);
    g.traverse(piece => {
      if (!piece.isMesh) return;
      const im = new T.InstancedMesh(piece.geometry, piece.material, places.length); im.castShadow = true; im.receiveShadow = true;
      places.forEach((pl, i) => { q.setFromAxisAngle(haut, pl.r || 0); e.setScalar(pl.s || 1); p.set(pl.x, SOL, pl.z); m4.compose(p, q, e).multiply(piece.matrixWorld); im.setMatrixAt(i, m4); });
      decor.add(im);
    });
  }
  const PARCELLES = [];                     // 30 terrains, dix par série : un premier cercle, un second, puis les places entre les deux
  for (let i = 0; i < 20; i++) { const prem = i < 10, a = (prem ? i * 36 + 18 : (i - 10) * 36) * Math.PI / 180, r = prem ? 12.2 : 18.2; PARCELLES.push({ x: Math.sin(a) * r, z: Math.cos(a) * r, a, bloc: prem ? 0.95 : 1.05 }); }
  for (let i = 0; i < 10; i++) { const a = (i * 36 + 18) * Math.PI / 180; PARCELLES.push({ x: Math.sin(a) * 18.4, z: Math.cos(a) * 18.4, a, bloc: 1.05 }); }
  let grue = null, nuages = [], voitures = [], ciels = null;
  function planter() {
    const al = hasard(7), arbres = { arbre_rond: [], arbre_sapin: [], buisson: [] };
    for (let i = 0; i < 46; i++) {
      const a = al() * TAU, r = i < 14 ? 15 + al() * 0.6 : 21 + al() * 2.6, nom = al() < 0.55 ? 'arbre_rond' : 'arbre_sapin';
      if (i < 14 && PARCELLES.some(p => Math.hypot(p.x - Math.sin(a) * r, p.z - Math.cos(a) * r) < 3.4)) continue;
      arbres[nom].push({ x: Math.sin(a) * r, z: Math.cos(a) * r, r: al() * TAU, s: 0.9 + al() * 0.7 });
    }
    for (let i = 0; i < 26; i++) { const a = al() * TAU, r = 9.3 + al() * 0.5 + (i % 2) * 11; arbres.buisson.push({ x: Math.sin(a) * r, z: Math.cos(a) * r, r: al() * TAU, s: 0.8 + al() * 0.8 }); }
    Object.keys(arbres).forEach(n => semer(n, arbres[n]));
    semer('lampadaire', Array.from({ length: 8 }, (_, i) => ({ x: Math.sin(i * TAU / 8 + .39) * 7.0, z: Math.cos(i * TAU / 8 + .39) * 7.0, s: 0.8 })));
    semer('banc', Array.from({ length: 5 }, (_, i) => { const a = i * TAU / 5 + 0.9; return { x: Math.sin(a) * 9.4, z: Math.cos(a) * 9.4, r: a + Math.PI }; }));
    const terrain = new T.InstancedMesh(new T.CylinderGeometry(2.7, 2.8, 0.06, 28), new T.MeshLambertMaterial({ color: 0xe6d3a8 }), PARCELLES.length), m4 = new T.Matrix4();
    PARCELLES.forEach((p, i) => { m4.makeTranslation(p.x, SOL + 0.03, p.z); terrain.setMatrixAt(i, m4); }); terrain.receiveShadow = true; decor.add(terrain);
    // les neuf nuages : un seul appel de dessin (on ne déplace que leurs matrices)
    const gn = gabarits.nuage; let pn = null; if (gn) { gn.updateMatrixWorld(true); gn.traverse(m => { if (m.isMesh && !pn) pn = m; }); }
    if (pn) {
      ciels = new T.InstancedMesh(pn.geometry, pn.material, 9); ciels.frustumCulled = false; ciels.userData.base = pn.matrixWorld.clone(); decor.add(ciels);
      for (let i = 0; i < 9; i++) { const a = i * TAU / 9 + al(); nuages.push({ a, r: 38 + al() * 20, v: 0.006 + al() * 0.01, y: 1 + al() * 7, s: 1.6 + al() * 1.8 }); }
    }
    // les voitures roulent tout le temps : leur ombre est une simple tache sous elles, pour ne pas recalculer toutes les ombres à chaque image
    const tache = new T.CircleGeometry(1, 20), matTache = new T.MeshBasicMaterial({ color: 0x1d2340, transparent: true, opacity: 0.2, depthWrite: false });
    ['voiture_a', 'voiture_b'].forEach((nom, i) => {
      const v = modele(nom); if (!v) return; v.traverse(m => { m.castShadow = false; });
      const b = new T.Box3().setFromObject(v), o = new T.Mesh(tache, matTache); o.rotation.x = -Math.PI / 2; o.position.set((b.min.x + b.max.x) / 2, 0.024, (b.min.z + b.max.z) / 2); o.scale.set((b.max.x - b.min.x) * 0.56, (b.max.z - b.min.z) * 0.56, 1); v.add(o);
      v.userData = { a: i * 3.3, v: 0.16 + i * 0.05 }; voitures.push(v); decor.add(v);
    });
    const mat = modele('grue_mat'), fleche = modele('grue_fleche'), crochet = modele('grue_crochet');
    if (mat && fleche && crochet) {
      grue = new T.Group(); grue.position.set(-6.9, SOL, -6.9); grue.scale.setScalar(1.35);
      const haut = new T.Group(); haut.position.y = 7.3; haut.add(fleche); haut.add(crochet); crochet.position.x = 4;
      grue.add(mat, haut); grue.userData = { haut, crochet, angle: -0.8, vise: -0.8, portee: 4, taille: 1 }; decor.add(grue);
    }
    const aide = modele('perso_aide_b'); if (aide) { aide.position.set(-4.7, SOL, -5.6); aide.rotation.y = 0.8; decor.add(aide); }
    placerNuages(0); roule(0); ombreSale = true; aRendre = 3;
  }
  const mN = new T.Matrix4(), qN = new T.Quaternion(), pN = new T.Vector3(), eN = new T.Vector3();
  function placerNuages(dt) {
    if (!ciels) return;
    nuages.forEach((n, i) => { n.a += n.v * dt; pN.set(Math.sin(n.a) * n.r, n.y, Math.cos(n.a) * n.r); eN.setScalar(n.s); mN.compose(pN, qN, eN).multiply(ciels.userData.base); ciels.setMatrixAt(i, mN); });
    ciels.instanceMatrix.needsUpdate = true;
  }
  function roule(dt) { voitures.forEach(v => { v.userData.a += v.userData.v * dt; const a = v.userData.a; v.position.set(Math.sin(a) * 8.05, SOL, Math.cos(a) * 8.05); v.rotation.y = a; }); }

  /* Allège un modèle à son arrivée, sans toucher au fichier : Blender exporte chaque matière en double face (deux fois plus
   * de surface à dessiner pour des objets fermés) et une pièce par couleur. Ici : une seule face, et toutes les pièces de
   * couleur unie fondues en une seule, la couleur rangée dans les sommets. Restent à part le métal et ce qui brille. */
  const matUnies = {};
  function alleger(o) {
    const unies = [], autres = [];
    o.traverse(m => { if (!m.isMesh) return; const k = m.material; k.side = T.FrontSide; (k.metalness > 0.5 || (k.emissive && k.emissive.getHex() !== 0) ? autres : unies).push(m); });
    if (unies.length < 2 || unies.some(m => m.children.length || m.parent !== o)) return o;
    let poids = 0, rugueux = 0;
    const geos = unies.map(m => { const g = m.geometry.clone(); m.updateMatrix(); g.applyMatrix4(m.matrix); Object.keys(g.attributes).forEach(n => { if (n !== 'position' && n !== 'normal') g.deleteAttribute(n); }); teinte(g, m.material.color); const n = g.index ? g.index.count : g.attributes.position.count; poids += n; rugueux += n * m.material.roughness; return g; });
    const geo = T.mergeGeometries(geos); geos.forEach(g => g.dispose()); if (!geo) return o;
    const r = (Math.round(rugueux / poids * 10) / 10).toFixed(1); if (!matUnies[r]) { matUnies[r] = new T.MeshStandardMaterial({ vertexColors: true, roughness: +r, metalness: 0 }); matUnies[r].name = 'uni_' + r; }
    unies.forEach(m => { o.remove(m); m.geometry.dispose(); }); const fondu = new T.Mesh(geo, matUnies[r]); fondu.name = o.name + '_uni'; o.add(fondu); return o;
  }
  M.charger = () => new Promise(fini => {
    cherche('modeles/decor.suite.glb.gz').then(b => new T.GLTFLoader().parseAsync(b, '')).then(g => {
      try { g.scene.children.slice().forEach(o => { gabarits[o.name] = alleger(o); }); planter(); M.decorCharge = true; } catch (e) { M.decorCharge = false; }
      fini(M.decorCharge);
    }, () => { M.decorCharge = false; fini(false); });
  });

  /* ───────── la ville ───────── */
  const ville = new T.Group(); scene.add(ville);
  const TONS = [0xffd9a0, 0xffb9aa, 0xa8d8ff, 0xbfe8b4, 0xe3c8ff, 0xfff0a8, 0xffc8de, 0xa9e8e0], TOITS = [0xd8443a, 0x3a7bd5, 0x2f9e6e, 0xe07a2f, 0x8c5fd0];
  const matVitre = new T.MeshStandardMaterial({ color: 0x9fdcff, roughness: 0.12, metalness: 0.5, emissive: 0x2a5f8a, emissiveIntensity: 0.35 });
  const matMur = new T.MeshStandardMaterial({ vertexColors: true, roughness: 0.8 }), matToit = new T.MeshStandardMaterial({ vertexColors: true, roughness: 0.6, flatShading: true });
  const teinte = (g, c, k = 1) => { const n = g.attributes.position.count, t = new Float32Array(n * 3); for (let i = 0; i < n; i++) { t[i * 3] = c.r * k; t[i * 3 + 1] = c.g * k; t[i * 3 + 2] = c.b * k; } g.setAttribute('color', new T.BufferAttribute(t, 3)); return g; };
  function batir(h, rang) {
    const D = h.length, W = h[0].length, murs = [], vitres = [], toits = [], ton = new T.Color(TONS[rang % TONS.length]), rouge = new T.Color(TOITS[rang % TOITS.length]), g = new T.Group();
    let porte = null;
    for (let z = 0; z < D; z++) for (let x = 0; x < W; x++) for (let y = 0; y < h[z][x]; y++) {
      const cx = x - (W - 1) / 2, cz = z - (D - 1) / 2;
      murs.push(teinte(new T.BoxGeometry(1, 1, 1).translate(cx, y + 0.5, cz), ton, y % 2 ? 0.9 : 1));
      [[1, 0], [-1, 0], [0, 1], [0, -1]].forEach(d => {
        const v = (h[z + d[1]] || [])[x + d[0]] || 0; if (v > y) return;
        const f = new T.BoxGeometry(d[0] ? 0.05 : 0.4, 0.42, d[0] ? 0.4 : 0.05).translate(cx + d[0] * 0.5, y + 0.56, cz + d[1] * 0.5); vitres.push(f);
        if (y === 0 && d[1] === 1 && (!porte || Math.abs(cx) < Math.abs(porte.x))) porte = { x: cx, z: cz + 0.5, i: vitres.length - 1 };
      });
      if (y === h[z][x] - 1) toits.push(teinte(new T.ConeGeometry(0.76, 0.62, 4).rotateY(Math.PI / 4).translate(cx, y + 1.31, cz), rouge));
    }
    if (!murs.length) return g;
    if (porte) { vitres.splice(porte.i, 1)[0].dispose(); const p = modele('porte'); if (p) { p.position.set(porte.x, 0, porte.z); g.add(p); } }
    const fondu = (liste, mat) => { const geo = T.mergeGeometries(liste); liste.forEach(k => k.dispose()); geo.userData.jetable = true; return new T.Mesh(geo, mat); };
    const m1 = fondu(murs, matMur), m3 = fondu(toits, matToit);
    g.add(m1, m3); if (vitres.length) g.add(fondu(vitres, matVitre));
    let haut = { v: 0 }; h.forEach((r, z) => r.forEach((v, x) => { if (v > haut.v) haut = { v, x: x - (W - 1) / 2, z: z - (D - 1) / 2 }; }));
    const d = modele('drapeau'); if (d && rang % 3 === 0) { d.position.set(haut.x, haut.v + 0.55, haut.z); d.scale.setScalar(0.8); g.add(d); }
    g.userData.toit = m3; return ombres(g);
  }
  /* Les bâtiments posés sont fondus ensemble : toute la ville se dessine en quelques appels (un par matière) au lieu d'une
   * douzaine par bâtiment. Seul le bâtiment qui s'envole du plateau est dessiné à part, le temps de son vol. */
  const batiments = {}, fondus = new T.Group(); ville.add(fondus); let villeSale = false;
  const jeter = o => o.traverse(m => { if (m.geometry && m.geometry.userData.jetable) m.geometry.dispose(); });
  function fondreVille() {
    villeSale = false; while (fondus.children.length) fondus.children.pop().geometry.dispose();
    const lots = new Map();
    Object.keys(batiments).forEach(k => {
      const b = batiments[k]; if (!b.pose) return; b.g.updateMatrixWorld(true);
      b.g.traverse(m => { if (!m.isMesh) return; const geo = m.geometry.clone().applyMatrix4(m.matrixWorld); ['uv', 'uv1'].forEach(n => geo.deleteAttribute(n)); if (!lots.has(m.material)) lots.set(m.material, []); lots.get(m.material).push(geo); });
    });
    lots.forEach((liste, mat) => { const geo = T.mergeGeometries(liste); liste.forEach(k => k.dispose()); if (!geo) return; const m = new T.Mesh(geo, mat); m.castShadow = m.receiveShadow = true; fondus.add(m); });
    ombreSale = true;
  }
  function oter(parcelle) { const b = batiments[parcelle]; if (!b) return; ville.remove(b.g); jeter(b.g); delete batiments[parcelle]; villeSale = true; }
  /* un bâtiment sur sa parcelle ; `vol` : il part du plateau et s'envole jusqu'à son terrain */
  M.batiment = function (parcelle, h, vol) {
    oter(parcelle);
    const p = PARCELLES[parcelle % PARCELLES.length], g = batir(h, parcelle), b = { g, pose: !vol }; batiments[parcelle] = b; villeSale = true;
    const fin = new T.Vector3(p.x, SOL, p.z), tour = p.a + Math.PI, bloc = Math.min(1.55, 4.7 / Math.max(h.length, h[0].length));
    if (!vol) { g.position.copy(fin); g.rotation.y = tour; g.scale.setScalar(bloc); return; }
    const toit = g.userData.toit, depart = new T.Vector3(vol.x || 0, 0.02, 0); toit.scale.y = 0.01; g.position.copy(depart); cubes.visible = false; ville.add(g);
    const pose = () => { if (batiments[parcelle] !== b) return; b.pose = true; ville.remove(g); villeSale = true; };
    anime(1.5, t => {
      const k = doux(t); g.position.lerpVectors(depart, fin, k); g.position.y += Math.sin(t * Math.PI) * 7;
      g.rotation.y = tour * k; g.scale.setScalar(1 + (bloc - 1) * k);
    }, { delai: 0.15, fin: () => { if (batiments[parcelle] !== b) return; anime(0.5, t => { toit.scale.y = rebond(t); }, { fin: pose }); poussiere(fin.x, SOL + 0.05, fin.z, 3); sur.son && sur.son('batiment'); } });
    viserGrue(p.x * 0.5, p.z * 0.5);
  };
  M.viderVille = () => { Object.keys(batiments).forEach(oter); };

  /* ───────── le plateau ───────── */
  const table = new T.Group(), cubes = new T.Group(), aides = new T.Group(), choses = new T.Group();
  scene.add(table, cubes, aides, choses);
  /* Les cubes du plateau restent des objets (on les touche, on les anime, on leur colle un numéro), mais ils sont rangés sur
   * un calque que la caméra ne dessine pas : à chaque image, leurs places sont recopiées dans un lot par couleur, et
   * 200 cubes se dessinent en 7 appels au lieu de 200. */
  const CALQUE_CUBES = 1, MAXI = 216;
  const lots = matCube.concat([matFixe]).map(mat => { const im = new T.InstancedMesh(geoCube, mat, MAXI); im.count = 0; im.castShadow = im.receiveShadow = true; im.frustumCulled = false; scene.add(im); return im; });
  function recopierCubes() {
    let change = false; const n = lots.map(() => 0);
    if (cubes.visible) for (const c of cubes.children) {
      const k = c.userData.fixe ? 6 : c.userData.coul % 6, im = lots[k], t = im.instanceMatrix.array, o = n[k] * 16; if (n[k] >= MAXI) continue;
      c.updateMatrix(); const e = c.matrix.elements;
      for (let i = 0; i < 16; i++) if (t[o + i] !== e[i]) { t[o + i] = e[i]; im.userData.sale = true; }
      n[k]++;
    }
    lots.forEach((im, k) => { if (im.count !== n[k]) { im.count = n[k]; im.userData.sale = true; } if (im.userData.sale) { im.userData.sale = false; im.instanceMatrix.needsUpdate = true; change = true; } });
    return change;
  }
  let cfg = { W: 3, D: 3, hmax: 3, libreDepuis: 0 }, h = [[0]], piles = [], histoire = [], mode = 'regarder', gomme = false, couleur = 0, ecart = 0;
  let cibles = [], dessusPlateau = null, centreX = 0, rayon = 5;
  const cx = x => x - (cfg.W - 1) / 2, cz = z => z - (cfg.D - 1) / 2;
  function vider(g) { while (g.children.length) { const o = g.children.pop(); o.traverse(m => { [].concat(m.material || []).forEach(k => { if (k.userData.jetable) { if (k.map) k.map.dispose(); k.dispose(); } }); if (m.geometry && m.geometry.userData.jetable) m.geometry.dispose(); }); } }
  function socle(W, D, grille, depuis) {
    const g = new T.Group(), base = new T.Mesh(new T.RoundedBoxGeometry(W + 0.7, 0.5, D + 0.7, 3, 0.14), matBois); base.geometry.userData.jetable = true;
    base.position.y = -0.252; g.add(base);
    const pied = new T.Mesh(new T.CylinderGeometry(Math.hypot(W, D) / 2 + 0.25, Math.hypot(W, D) / 2 + 0.45, 0.26, 48), matBoisF); pied.geometry.userData.jetable = true; pied.position.y = SOL + 0.13; g.add(pied);
    const px = 96, tex = toile(W * px, D * px, (c, w, hh) => {
      c.fillStyle = '#fbf3df'; c.fillRect(0, 0, w, hh);
      for (let z = 0; z < D; z++) for (let x = 0; x < W; x++) {
        if (!grille) continue;
        c.fillStyle = x < depuis ? '#e9e4d8' : ((x + z) % 2 ? '#f6ead0' : '#fff8e6'); c.fillRect(x * px, z * px, px, px);
        c.strokeStyle = 'rgba(160,120,70,.45)'; c.lineWidth = 3; c.strokeRect(x * px + 1.5, z * px + 1.5, px - 3, px - 3);
        c.fillStyle = 'rgba(160,120,70,.35)'; c.beginPath(); c.arc(x * px + px / 2, z * px + px / 2, 5, 0, TAU); c.fill();
      }
    });
    const mat = new T.MeshStandardMaterial({ map: tex, roughness: 0.7 }); mat.userData.jetable = true;
    const dessus = new T.Mesh(new T.PlaneGeometry(W, D), mat); dessus.geometry.userData.jetable = true; dessus.rotation.x = -Math.PI / 2; dessus.position.y = 0.003; g.add(dessus);
    ombres(g); dessus.castShadow = false; g.userData.dessus = dessus; return g;
  }
  function ecriteau(texte, coul) {
    const tex = toile(256, 96, (c, w, hh) => { c.fillStyle = coul; c.beginPath(); c.roundRect(4, 4, w - 8, hh - 8, 30); c.fill(); c.fillStyle = '#fff'; c.font = '800 54px "Baloo 2", system-ui, sans-serif'; c.textAlign = 'center'; c.textBaseline = 'middle'; c.fillText(texte, w / 2, hh / 2 + 4); });
    const mat = new T.MeshBasicMaterial({ map: tex, transparent: true }); mat.userData.jetable = true;
    const m = new T.Mesh(new T.PlaneGeometry(1.9, 0.72), mat); m.geometry.userData.jetable = true; m.rotation.x = -Math.PI / 2; m.position.y = SOL + 0.03; return m;
  }

  /* Prépare le plateau d'un défi. o : { W, D, hmax, libreDepuis, grille, mode, temoins } */
  M.preparer = function (o) {
    cfg = Object.assign({ hmax: 3, libreDepuis: 0, grille: true }, o); mode = o.mode || 'regarder'; gomme = false; ecart = 0; M.gele = false;
    stopper('defi'); vider(table); vider(cubes); vider(aides); vider(choses); cubes.visible = true; fantome.visible = false; faisceau.visible = false; viseur.visible = false;
    h = Array.from({ length: cfg.D }, () => new Array(cfg.W).fill(0)); piles = h.map(r => r.map(() => [])); histoire = [];
    const s = socle(cfg.W, cfg.D, cfg.grille, cfg.libreDepuis); table.add(s); dessusPlateau = s.userData.dessus;
    centreX = 0; rayonCible = 1; rayon = cfg.grille ? Math.max(cfg.W, cfg.D) * 0.6 + 1.3 : Math.hypot(cfg.W, cfg.D) / 2 + 0.5;   // sans grille : la table ronde entière tient à l'écran
    if (!vue.titre) { vue.azC = Math.round((vue.azC - 0.62) / TAU) * TAU + 0.62; vue.elC = 0.78; vue.zoomC = 1; }
    if (o.temoins) {                       // l'architecte regarde de face, son aide regarde de côté
      const a = modele('perso_architecte'), b = modele('perso_aide_a'), dz = cfg.D / 2 + 2.3, dx = cfg.W / 2 + 2.3;
      if (a) { a.position.set(0, SOL, dz + 0.9); a.rotation.y = Math.PI; table.add(a); }
      if (b) { b.position.set(dx + 0.9, SOL, 0); b.rotation.y = -Math.PI / 2; table.add(b); }
      const f = ecriteau('FACE', '#3a86e8'); f.position.z = dz - 0.35; table.add(f);
      const c = ecriteau('CÔTÉ', '#f08a24'); c.position.x = dx - 0.35; c.rotation.z = Math.PI / 2; table.add(c);
      rayon += 1.3;
    }
    refaireCibles(); cadrer(); viserGrue(0, 0);
  };
  function refaireCibles() {
    cibles = [];
    if (mode === 'construire') { cibles.push(dessusPlateau); cubes.children.forEach(c => cibles.push(c)); }
    else { cubes.children.forEach(c => { if (c.userData.touchable) cibles.push(c); }); choses.children.forEach(c => { if (c.userData.choix !== undefined) cibles.push(c); }); }
  }
  M.mode = m => { mode = m; refaireCibles(); if (m !== 'construire') { fantome.visible = faisceau.visible = viseur.visible = false; } };
  M.hauteurs = () => h.map(r => r.slice());
  M.couleurs = () => piles.map(r => r.map(p => p.map(c => c.userData.coul)));
  M.gomme = v => { gomme = v; fantome.visible = faisceau.visible = viseur.visible = false; };
  M.couleur = i => { couleur = i; };
  M.peutAnnuler = () => histoire.length > 0;

  function placer(c) { const u = c.userData; c.position.set(cx(u.x) * (1 + 0.75 * ecart), 0.5 + u.y * (1 + 0.6 * ecart), cz(u.z) * (1 + 0.75 * ecart)); }
  /* Pose un cube en haut de la colonne. o : { fixe, sansAnim, coul, touchable, muet } */
  M.poser = function (x, z, o = {}) {
    if (h[z][x] >= cfg.hmax) return false;
    const coul = o.coul !== undefined ? o.coul : couleur, c = new T.Mesh(geoCube, o.fixe ? matFixe : matCube[coul % matCube.length]);
    c.layers.set(CALQUE_CUBES); c.userData = { x, z, y: h[z][x], coul, fixe: !!o.fixe, touchable: !!o.touchable };
    placer(c); cubes.add(c); piles[z][x].push(c); h[z][x]++; effacerDifference();
    if (!o.fixe && !o.sansHistoire) histoire.push({ pose: true, x, z, coul });
    if (!o.sansAnim) {
      const y1 = c.position.y;
      if (calme) { c.scale.setScalar(0.6); anime(0.15, t => c.scale.setScalar(0.6 + 0.4 * t), { garde: true }); }
      else {
        c.position.y = y1 + 2.6;
        anime(0.26, t => { c.position.y = y1 + 2.6 * (1 - t * t); }, { fin: () => {
          if (!c.parent) return;            // déjà repris (annulé pendant sa chute)
          poussiere(c.position.x, y1 - 0.48, c.position.z, 1); if (!o.muet && sur.son) sur.son('pose', c.userData.y);
          anime(0.22, t => { const s = Math.sin(t * Math.PI) * 0.14; c.scale.set(1 + s, 1 - s, 1 + s); c.position.y = y1 - s * 0.5; });
        } });
      }
      viserGrue(c.position.x, c.position.z);
    }
    if (calme && !o.sansAnim && !o.muet && sur.son) sur.son('pose', c.userData.y);
    refaireCibles(); return true;
  };
  M.retirer = function (x, z, o = {}) {
    const p = piles[z][x], c = p[p.length - 1]; if (!c || c.userData.fixe) return false;
    p.pop(); h[z][x]--; effacerDifference(); if (!o.sansHistoire) histoire.push({ pose: false, x, z, coul: c.userData.coul });
    const i = cibles.indexOf(c); if (i >= 0) cibles.splice(i, 1);
    if (o.sansAnim) cubes.remove(c);
    else anime(0.18, t => { c.scale.setScalar(1 - t); c.position.y += 0.03; }, { fin: () => cubes.remove(c) });
    if (!o.muet && sur.son) sur.son('retire'); return true;
  };
  M.annuler = function () {
    const a = histoire.pop(); if (!a) return false;
    if (a.pose) M.retirer(a.x, a.z, { sansHistoire: true }); else M.poser(a.x, a.z, { coul: a.coul, sansHistoire: true });
    return true;
  };
  M.toutEffacer = function () { for (let z = 0; z < cfg.D; z++) for (let x = 0; x < cfg.W; x++) while (M.retirer(x, z, { sansAnim: true, muet: true, sansHistoire: true })); histoire = []; };

  /* ───────── le fantôme : où le cube va tomber ───────── */
  const fantome = new T.Mesh(geoCube, matFantome), arete = new T.LineSegments(new T.EdgesGeometry(new T.BoxGeometry(1, 1, 1)), new T.LineBasicMaterial({ color: 0xffffff }));
  fantome.add(arete); fantome.visible = false; fantome.renderOrder = 5; scene.add(fantome);
  const faisceau = new T.Mesh(new T.CylinderGeometry(0.07, 0.07, 1, 8), new T.MeshBasicMaterial({ color: 0xffffff, transparent: true, opacity: 0.55, depthWrite: false })); faisceau.visible = false; scene.add(faisceau);
  const viseur = new T.Mesh(new T.RingGeometry(0.3, 0.46, 4, 1, Math.PI / 4), new T.MeshBasicMaterial({ color: 0xffffff, transparent: true, opacity: 0.9, depthTest: false })); viseur.rotation.x = -Math.PI / 2; viseur.visible = false; viseur.renderOrder = 6; scene.add(viseur);
  let colVisee = null;
  function montrerFantome(col) {
    colVisee = null; fantome.visible = faisceau.visible = viseur.visible = false;
    if (!col || mode !== 'construire') return;
    const n = h[col.z][col.x];
    if (gomme) {
      const c = piles[col.z][col.x][n - 1]; if (!c || c.userData.fixe) return;
      fantome.material = matTrop; fantome.position.copy(c.position); fantome.scale.setScalar(1.08); fantome.visible = true; colVisee = col; return;
    }
    if (col.x < cfg.libreDepuis) return;
    if (n >= cfg.hmax) { if (sur.plein) sur.plein(); return; }
    matFantome.color.setHex(COULEURS[couleur]); fantome.material = matFantome; fantome.scale.setScalar(1);
    fantome.position.set(cx(col.x), n + 0.5, cz(col.z)); fantome.visible = true;
    faisceau.position.set(cx(col.x), n + 1 + 1.6, cz(col.z)); faisceau.scale.y = 3.2; faisceau.visible = true;
    viseur.position.set(cx(col.x), n + 0.012, cz(col.z)); viseur.visible = true; colVisee = col;
  }

  /* ───────── viser avec le doigt ───────── */
  const rayonV = new T.Raycaster(), souris = new T.Vector2(); rayonV.layers.enable(CALQUE_CUBES);
  function viser(e) {
    const r = canvas.getBoundingClientRect(); souris.set((e.clientX - r.left) / r.width * 2 - 1, -(e.clientY - r.top) / r.height * 2 + 1);
    rayonV.setFromCamera(souris, camera);
    if (mode === 'construire') return { col: viserGrille(rayonV.ray) };
    const t = rayonV.intersectObjects(cibles, true)[0]; if (!t) return {};
    let o = t.object; while (o && o.userData.choix === undefined && !o.userData.touchable) o = o.parent;
    return o ? { objet: o } : {};
  }
  /* Le rayon du doigt contre la carte des hauteurs : on calcule avec les colonnes elles-mêmes, pas avec les cubes
   * dessinés (un cube qui tombe encore ou qui rebondit ne trompe pas la visée). */
  function viserGrille(r) {
    let mieux = Infinity, col = null; const o = r.origin, d = r.direction;
    const essai = (x, z, haut) => {
      const min = [x - cfg.W / 2, haut ? 0 : -0.001, z - cfg.D / 2], max = [min[0] + 1, haut, min[2] + 1]; let t0 = 0, t1 = Infinity, axe = 1, signe = 1;
      for (let a = 0; a < 3; a++) {
        const oa = a === 0 ? o.x : a === 1 ? o.y : o.z, da = a === 0 ? d.x : a === 1 ? d.y : d.z;
        if (Math.abs(da) < 1e-9) { if (oa < min[a] || oa > max[a]) return; continue; }
        let ta = (min[a] - oa) / da, tb = (max[a] - oa) / da, sg = -1; if (ta > tb) { const k = ta; ta = tb; tb = k; sg = 1; }
        if (ta > t0) { t0 = ta; axe = a; signe = sg; } t1 = Math.min(t1, tb); if (t0 > t1) return;
      }
      if (t0 < mieux) { mieux = t0; col = { x, z, axe, signe }; }
    };
    for (let z = 0; z < cfg.D; z++) for (let x = 0; x < cfg.W; x++) essai(x, z, h[z][x]);
    if (!col) return null;
    let x = col.x, z = col.z;
    if (!gomme && col.axe !== 1 && h[z][x] > 0) {      // on touche le côté d'un cube : le cube ira dans la colonne voisine
      const dx = col.axe === 0 ? col.signe : 0, dz = col.axe === 2 ? col.signe : 0;
      if (x + dx >= Math.max(0, cfg.libreDepuis) && x + dx < cfg.W && z + dz >= 0 && z + dz < cfg.D) { x += dx; z += dz; }
    }
    return { x, z };
  }
  let geste = null;
  canvas.addEventListener('pointerdown', e => {
    if (geste) { if (geste.type === 'pose') montrerFantome(null); geste.type = 'tourne'; return; }   // un deuxième doigt : on tourne, on ne pose rien
    try { canvas.setPointerCapture(e.pointerId); } catch (err) { /* pointeur synthétique */ }
    const v = viser(e); geste = { id: e.pointerId, x0: e.clientX, y0: e.clientY, x: e.clientX, y: e.clientY, t0: performance.now(), bouge: 0, type: 'tourne', vise: v, droit: e.button === 2 };
    if (M.gele) { /* défi réussi : on peut encore tourner autour pour admirer, plus rien poser ni toucher */ }
    else if (mode === 'construire' && v.col) { geste.type = 'pose'; if (!geste.droit) montrerFantome(v.col); }
    else if (v.objet) geste.type = 'tape';
    if (sur.geste) sur.geste();
  });
  canvas.addEventListener('pointermove', e => {
    if (!geste) { if (e.pointerType === 'mouse' && mode === 'construire' && !M.gele) montrerFantome(viser(e).col); return; }
    if (e.pointerId !== geste.id) return;
    const dx = e.clientX - geste.x, dy = e.clientY - geste.y; geste.x = e.clientX; geste.y = e.clientY;
    geste.bouge = Math.max(geste.bouge, Math.hypot(e.clientX - geste.x0, e.clientY - geste.y0));
    if (geste.type === 'pose') {
      if (performance.now() - geste.t0 < 220 && geste.bouge > 36) { geste.type = 'tourne'; montrerFantome(null); }
      else if (!geste.droit) montrerFantome(viser(e).col);
    }
    if (geste.type === 'tape' && geste.bouge > 12) geste.type = 'tourne';
    if (geste.type === 'tourne') { vue.azC -= dx * 0.008; vue.elC = borne(vue.elC + dy * 0.006, 0.5, 1.3); if (geste.bouge > 12 && sur.tourne) sur.tourne(); }
  });
  function finGeste(e, annule) {
    if (!geste || e.pointerId !== geste.id) return;
    const g = geste; geste = null;
    if (annule || (M.gele && g.type !== 'tourne')) { montrerFantome(null); return; }
    if (g.type === 'pose') {
      const total = () => h.reduce((t, r) => t + r.reduce((u, v) => u + v, 0), 0), nb = total();
      if (g.droit) { const c = g.vise.col; if (c) M.retirer(c.x, c.z); }
      else if (colVisee) { const c = colVisee; if (gomme) M.retirer(c.x, c.z); else if (M.poser(c.x, c.z)) { if (sur.pose) sur.pose(c); } }
      if (sur.change && total() !== nb) sur.change();     // rien n'a changé (tour déjà pleine…) : on laisse le message affiché
      if (e.pointerType === 'mouse') montrerFantome(viser(e).col); else montrerFantome(null);
    } else if (g.type === 'tape' && g.vise.objet && sur.touche) sur.touche(g.vise.objet.userData, g.vise.objet);
  }
  canvas.addEventListener('pointerup', e => finGeste(e, false));
  canvas.addEventListener('pointercancel', e => finGeste(e, true));
  canvas.addEventListener('pointerleave', e => { if (!geste && e.pointerType === 'mouse') montrerFantome(null); });
  canvas.addEventListener('contextmenu', e => e.preventDefault());
  canvas.addEventListener('wheel', e => { e.preventDefault(); vue.zoomC = borne(vue.zoomC * (e.deltaY > 0 ? 1.08 : 0.93), 0.7, 1.5); }, { passive: false });

  /* ───────── la différence avec le modèle ───────── */
  let difference = [];
  function effacerDifference() { difference.forEach(o => aides.remove(o)); difference = []; stopper('difference'); }
  M.effacerDifference = effacerDifference;
  /* montre en vert ce qui manque, en rouge ce qui est en trop */
  M.difference = function (cible) {
    effacerDifference();
    for (let z = 0; z < cfg.D; z++) for (let x = 0; x < cfg.W; x++) {
      for (let y = h[z][x]; y < cible[z][x]; y++) { const m = new T.Mesh(geoCube, matManque); m.position.set(cx(x), y + 0.5, cz(z)); m.scale.setScalar(0.9); aides.add(m); difference.push(m); }
      for (let y = cible[z][x]; y < h[z][x]; y++) { const m = new T.Mesh(geoCube, matTrop); m.position.set(cx(x), y + 0.5, cz(z)); m.scale.setScalar(1.08); m.userData.trop = true; aides.add(m); difference.push(m); }
    }
    let t0 = 0; anime(600, () => { t0 += 0.016; const s = 0.5 + 0.5 * Math.sin(t0 * 5); matManque.opacity = 0.35 + 0.35 * s; matTrop.opacity = 0.5 + 0.3 * s; }, { groupe: 'difference', garde: true, sansOmbre: true });
  };

  /* ───────── le modèle à recopier, ou le solide à retrouver, sur sa petite table ───────── */
  function tablette(W, D, x) { const g = new T.Group(), s = socle(W, D, false, 0); s.scale.set(1, 1, 1); g.add(s); g.position.x = x; table.add(g); return g; }
  M.montrerModele = function (m, coul) {
    const D = m.length, W = m[0].length, x0 = -(cfg.W / 2 + 1.6 + W / 2), g = tablette(W, D, x0);
    m.forEach((r, z) => r.forEach((n, x) => { for (let y = 0; y < n; y++) { const c = new T.Mesh(geoCube, matCube[(coul + y) % 6]); c.position.set(x - (W - 1) / 2, y + 0.5, z - (D - 1) / 2); c.castShadow = c.receiveShadow = true; g.add(c); } }));
    const gauche = x0 - W / 2 - 0.6, droite = cfg.W / 2 + 0.6; centreX = (gauche + droite) / 2; rayon = Math.max((droite - gauche) / 2 + 0.3, cfg.D * 0.6 + 1.3); cadrer();
  };
  const geoSolide = {
    cube: () => new T.RoundedBoxGeometry(1.1, 1.1, 1.1, 3, 0.06).translate(0, 0.55, 0), boule: () => new T.SphereGeometry(0.62, 40, 24).translate(0, 0.62, 0),
    cylindre: () => new T.CylinderGeometry(0.5, 0.5, 1.2, 48).translate(0, 0.6, 0), cone: () => new T.ConeGeometry(0.58, 1.3, 48).translate(0, 0.65, 0),
    pyramide: () => new T.ConeGeometry(0.82, 1.2, 4).rotateY(Math.PI / 4).translate(0, 0.6, 0)
  };
  function solide(type, coul, fantomatique) {
    const mat = fantomatique ? new T.MeshStandardMaterial({ color: 0xffffff, transparent: true, opacity: 0.6, emissive: 0xffffff, emissiveIntensity: 0.25, depthWrite: false })
      : new T.MeshStandardMaterial({ color: coul, roughness: 0.3, flatShading: type === 'pyramide' });
    const m = new T.Mesh(geoSolide[type](), mat); m.geometry.userData.jetable = true; m.castShadow = !fantomatique; m.receiveShadow = !fantomatique; return m;
  }
  M.montrerSolide = function (type) {
    const x0 = -(cfg.W / 2 + 2.3), g = tablette(1.6, 1.6, x0), s = solide(type, 0xfff3d0); s.material.metalness = 0.35; s.material.color.setHex(0xffd466); g.add(s);
    anime(600, () => { s.rotation.y += 0.012; }, { groupe: 'defi' });
    const gauche = x0 - 1.4, droite = cfg.W / 2 + 0.6; centreX = (gauche + droite) / 2; rayon = (droite - gauche) / 2 + 0.3; cadrer();
  };
  /* les choix à toucher : des solides ('cube', 'boule'...) ou des objets du décor ('obj_ballon'...) */
  M.placerChoix = function (liste) {
    const places = liste.length === 3 ? [[-1.25, 0.95], [1.25, 0.95], [0, -1.0]] : [[-1.1, 1.05], [1.1, 1.05], [-1.1, -1.05], [1.1, -1.05]], teintes = [0xe2483c, 0x3a86e8, 0x3cb06e, 0x8c64dc];
    liste.forEach((nom, i) => {
      const g = new T.Group(); let o;
      if (geoSolide[nom]) o = solide(nom, teintes[i]); else o = modele(nom) || solide(options.objets[nom].solide, teintes[i]);
      g.add(o); g.position.set(places[i][0], 0, places[i][1]); g.userData = { choix: i, nom }; choses.add(g);
      if (!calme) { g.scale.setScalar(0.01); anime(0.5, t => g.scale.setScalar(Math.max(0.01, rebond(t))), { delai: 0.15 + i * 0.12 }); }
    });
    refaireCibles();
  };
  const repos = g => g.userData.repos || (g.userData.repos = g.position.clone());      // un deuxième appui pendant l'animation ne décale pas l'objet
  M.secouer = function (g) { const x = repos(g).x; anime(0.45, t => { g.position.x = x + Math.sin(t * Math.PI * 5) * 0.09 * (1 - t); g.rotation.z = Math.sin(t * Math.PI * 5) * 0.06 * (1 - t); }, { garde: true, fin: () => { g.position.x = x; g.rotation.z = 0; } }); };
  M.sauter = function (g) { const y = repos(g).y; anime(0.9, t => { g.position.y = y + Math.abs(Math.sin(t * Math.PI * 2)) * 0.5 * (1 - t); g.rotation.y = t * TAU; }, { fin: () => { g.position.y = y; g.rotation.y = 0; } }); };
  /* « ça, c'est un cône » : le solide apparaît en transparence sur l'objet touché */
  M.revelerForme = function (g, type) {
    const f = solide(type, 0, true); f.scale.setScalar(1.12); g.add(f);
    anime(2.6, t => { f.material.opacity = 0.65 * Math.sin(Math.min(1, t * 1.15) * Math.PI); }, { garde: true, fin: () => g.remove(f) });
  };

  /* ───────── compter : toucher un cube lui met un numéro ───────── */
  const numeros = {};
  function numero(n) {
    if (!numeros[n]) numeros[n] = toile(128, 128, (c, w) => { c.fillStyle = '#fff'; c.beginPath(); c.arc(64, 64, 56, 0, TAU); c.fill(); c.lineWidth = 8; c.strokeStyle = '#1d2340'; c.stroke(); c.fillStyle = '#1d2340'; c.font = '800 84px "Baloo 2", system-ui, sans-serif'; c.textAlign = 'center'; c.textBaseline = 'middle'; c.fillText(String(n), 64, 70); });
    const s = new T.Sprite(new T.SpriteMaterial({ map: numeros[n], depthTest: false })); s.scale.setScalar(0.62); s.renderOrder = 9; return s;
  }
  M.marquer = function (c, n) { if (c.userData.marque) c.remove(c.userData.marque); c.userData.marque = null; if (n) { const s = numero(n); c.add(s); c.userData.marque = s; anime(0.3, t => { placer(c); c.position.y += Math.sin(t * Math.PI) * 0.18; }, { fin: () => placer(c) }); } };
  M.cubes = () => cubes.children.slice();
  /* écarter les cubes pour voir ceux qui étaient cachés */
  M.eclater = function (v) { const de = ecart; anime(0.9, t => { ecart = de + (v - de) * doux(t); cubes.children.forEach(placer); }, { garde: true }); rayonCible = v ? 1.45 : 1; };
  let rayonCible = 1;

  /* le grand cube peint : chaque petit cube se range selon son nombre de faces peintes ; ceux qu'on cherche gardent leur couleur, les autres blanchissent et rapetissent */
  M.trier = function (choisi) {
    cubes.children.forEach(c => { const u = c.userData, oui = choisi(u.x, u.y, u.z); u.fixe = !oui; if (oui) u.coul = 1; const s = c.scale.x; anime(0.6, t => c.scale.setScalar(oui ? 1 + Math.sin(t * Math.PI) * 0.15 : s + (0.45 - s) * doux(t)), { garde: true, groupe: 'defi' }); });
  };
  /* la boîte de verre à remplir : douze baguettes et des parois à peine visibles */
  M.montrerBoite = function () {
    const W = cfg.W, D = cfg.D, H = cfg.hmax, g = new T.Group(), mat = new T.MeshStandardMaterial({ color: 0x3a86e8, roughness: 0.4 }), verre = new T.MeshBasicMaterial({ color: 0x9fdcff, transparent: true, opacity: 0.14, depthWrite: false, side: T.DoubleSide }); mat.userData.jetable = verre.userData.jetable = true;
    const piece = (w, hh, d, x, y, z, m) => { const b = new T.Mesh(new T.BoxGeometry(w, hh, d), m); b.geometry.userData.jetable = true; b.position.set(x, y, z); g.add(b); }, e = 0.07;
    [-1, 1].forEach(a => [-1, 1].forEach(b => { piece(W + e, e, e, 0, a < 0 ? 0 : H, b * D / 2, mat); piece(e, H, e, a * W / 2, H / 2, b * D / 2, mat); piece(e, e, D + e, a * W / 2, b < 0 ? 0 : H, 0, mat); }));
    piece(W, H, D, 0, H / 2, 0, verre); aides.add(g);
  };
  /* remplit tout ce qui manque, une couche après l'autre ; rend le temps qu'il faut (en secondes) */
  M.remplir = function (coul) {
    let n = 0; const pas = calme ? 0 : 0.06;
    for (let y = 0; y < cfg.hmax; y++) for (let z = 0; z < cfg.D; z++) for (let x = 0; x < cfg.W; x++) if (h[z][x] <= y) { anime(0.01, () => {}, { delai: n++ * pas + y * 0.35, groupe: 'defi', fin: () => M.poser(x, z, { coul: (coul + y) % 6, sansHistoire: true, muet: n > 12 && x !== 0 }) }); }
    return n * pas + (cfg.hmax - 1) * 0.35 + 0.5;
  };

  /* ───────── le mur et l'ombre ───────── */
  let mur = null;
  M.montrerMur = function (lampe) {
    const cote = lampe === 'cote', L = (cote ? cfg.D : cfg.W) + 1.6, H = cfg.hmax + 1.9, g = new T.Group();
    const m = new T.Mesh(new T.BoxGeometry(L, H, 0.3), new T.MeshStandardMaterial({ color: 0xfffaf0, roughness: 0.9 })); m.geometry.userData.jetable = true; m.position.set(0, SOL + H / 2, -0.15); m.receiveShadow = m.castShadow = true; g.add(m);
    const q = numero('?'); q.scale.setScalar(1.5); q.position.set(0, 1.9, 0.3); g.add(q);
    if (cote) { g.rotation.y = Math.PI / 2; g.position.x = -(cfg.W / 2 + 1.5); } else g.position.z = -(cfg.D / 2 + 1.5);
    const p = modele('projecteur'); if (p) { p.scale.setScalar(1.5); if (cote) { p.position.set(cfg.W / 2 + 2.7, SOL, 0); p.rotation.y = Math.PI / 2; } else p.position.set(0, SOL, cfg.D / 2 + 2.7); table.add(p); }
    table.add(g); mur = { g, q, cote }; rayon += 1.6; cadrer();
  };
  M.revelerOmbre = function () {
    if (!mur) return; mur.g.remove(mur.q);
    const n = mur.cote ? cfg.D : cfg.W, mat = new T.MeshBasicMaterial({ color: 0x27304f, transparent: true, opacity: 0.8 });
    const bas = new T.Mesh(new T.PlaneGeometry(n + 0.7, -SOL), mat); bas.position.set(0, SOL / 2, 0.012); mur.g.add(bas);
    for (let i = 0; i < n; i++) {
      // la hauteur de l'ombre à cet endroit du mur : la plus haute colonne de la rangée que la lumière traverse
      const haut = mur.cote ? Math.max(...h[i]) : Math.max(...h.map(r => r[i])); if (!haut) continue;
      const b = new T.Mesh(new T.PlaneGeometry(1, 1), mat); b.geometry.translate(0, 0.5, 0); b.scale.y = 0.01;
      b.position.set(mur.cote ? -(i - (n - 1) / 2) : i - (n - 1) / 2, 0, 0.012); mur.g.add(b);
      anime(0.7, t => { b.scale.y = Math.max(0.01, haut * sortie(t)); }, { delai: 0.1 * i, garde: true });
    }
  };

  /* ───────── le miroir ───────── */
  M.montrerMiroir = function () {
    const g = new T.Group(), H = cfg.hmax + 0.9;
    const verre = new T.Mesh(new T.BoxGeometry(0.05, H, cfg.D + 0.3), new T.MeshStandardMaterial({ color: 0xbfe9ff, transparent: true, opacity: 0.4, roughness: 0.05, metalness: 0.9, depthWrite: false }));
    verre.geometry.userData.jetable = true; verre.position.y = H / 2; g.add(verre);
    const cadre = (w, hh, d, x, y, z) => { const b = new T.Mesh(new T.BoxGeometry(w, hh, d), matBoisF); b.geometry.userData.jetable = true; b.position.set(x, y, z); b.castShadow = true; g.add(b); };
    cadre(0.16, 0.16, cfg.D + 0.6, 0, H + 0.08, 0); cadre(0.16, H + 0.16, 0.16, 0, H / 2, cfg.D / 2 + 0.22); cadre(0.16, H + 0.16, 0.16, 0, H / 2, -cfg.D / 2 - 0.22);
    table.add(g);
  };

  /* ───────── les patrons qui se plient ───────── */
  let patrons = [];
  /* les six signes du dé, dessinés dans un carré de 100 (les mêmes tracés que sur les boutons) */
  function signe(trace, coul) {
    const tex = toile(192, 192, c => { c.fillStyle = '#fffdf6'; c.fillRect(0, 0, 192, 192); c.strokeStyle = PALETTE[coul]; c.lineWidth = 16; c.strokeRect(0, 0, 192, 192); c.scale(1.92, 1.92); c.fillStyle = '#1d2340'; c.fill(new Path2D(trace)); });
    const m = new T.MeshStandardMaterial({ map: tex, roughness: 0.55 }); m.userData.jetable = true; return m;
  }
  /* liste : [{ pli (résultat de plier()), coul, signes: un tracé par carré (le dé) }] */
  M.montrerPatrons = function (liste) {
    patrons = []; const n = liste.length, pas = cfg.W / n, ech = n === 3 ? 0.72 : 1;
    liste.forEach((it, i) => {
      const c = it.pli.carres, xs = c.map(p => p[0]), zs = c.map(p => p[1]), mx = (Math.min(...xs) + Math.max(...xs)) / 2, mz = (Math.min(...zs) + Math.max(...zs)) / 2;
      const racine = new T.Group(); racine.position.set(-cfg.W / 2 + pas * (i + 0.5), 0.04, 0); racine.scale.setScalar(ech); racine.userData = { choix: i };
      const mat = new T.MeshStandardMaterial({ color: COULEURS[it.coul], roughness: 0.55 }), dos = new T.MeshStandardMaterial({ color: new T.Color(COULEURS[it.coul]).multiplyScalar(0.72), roughness: 0.6 });
      // une plaque invisible sous le patron : on peut le toucher n'importe où, même dans un creux
      const plaque = new T.Mesh(new T.PlaneGeometry(Math.max(...xs) - Math.min(...xs) + 1.5, Math.max(...zs) - Math.min(...zs) + 1.5), new T.MeshBasicMaterial({ visible: false })); plaque.geometry.userData.jetable = true; plaque.rotation.x = -Math.PI / 2; racine.add(plaque);
      const faces = [], pivots = [], dessins = it.signes ? it.signes.map(t => signe(t, it.coul)) : null;
      const face = k => { const g = new T.Group(), m = new T.Mesh(new T.BoxGeometry(0.95, 0.045, 0.95), it.signes ? [dos, dos, dessins[k], dessins[k], dos, dos] : [dos, dos, mat, dos, dos, dos]); m.geometry.userData.jetable = true; m.castShadow = m.receiveShadow = true; g.add(m); faces[k] = g; g.userData.mesh = m; return g; };
      it.pli.arbre.forEach(a => {
        const g = face(a.i);
        if (a.parent < 0) { g.position.set(c[a.i][0] - mx, 0, c[a.i][1] - mz); racine.add(g); return; }
        const piv = new T.Group(); piv.position.set(a.dir[0] * 0.5, 0, a.dir[1] * 0.5); g.position.set(a.dir[0] * 0.5, 0, a.dir[1] * 0.5); piv.add(g); faces[a.parent].add(piv);
        pivots.push({ piv, dir: a.dir, niveau: a.niveau });
      });
      choses.add(racine); patrons.push({ racine, pivots, faces, pli: it.pli, mat, plie: 0 });
      if (!calme) { racine.scale.setScalar(0.01); anime(0.5, t => racine.scale.setScalar(Math.max(0.01, ech * rebond(t))), { delai: 0.1 + i * 0.15 }); }
    });
    refaireCibles();
  };
  function angles(p, T0) {                 // T0 de 0 (à plat) à 1 (plié) ; les carrés du bord se plient les derniers
    const prof = Math.max(...p.pivots.map(q => q.niveau));
    p.pivots.forEach(q => {
      const a = doux(borne(T0 * (prof + 1) - (q.niveau - 1) * 0.9, 0, 1)) * Math.PI / 2;
      if (q.dir[0]) q.piv.rotation.z = a * q.dir[0]; else q.piv.rotation.x = -a * q.dir[1];
    });
    p.plie = T0;
  }
  /* plie le patron i ; rend une promesse tenue quand l'animation est finie */
  M.plier = (i, vers = 1) => new Promise(fini => {
    const p = patrons[i]; if (!p) { fini(); return; } const de = p.plie; if (sur.son && vers) sur.son('plie');
    anime(1.1 + 0.5 * Math.max(...p.pivots.map(q => q.niveau)), t => angles(p, de + (vers - de) * t), { garde: true, fin: fini, groupe: 'defi' });
  });
  /* montre en rouge les carrés qui se recouvrent (le patron ne ferme pas le cube) */
  M.montrerDoublons = function (i) {
    const p = patrons[i], rouge = new T.MeshStandardMaterial({ color: 0xff3b30, emissive: 0xff3b30, emissiveIntensity: 0.5, roughness: 0.5 });
    p.pli.doublons.forEach(k => { const m = p.faces[k].userData.mesh, avant = m.material; m.material = rouge; anime(1.5, () => {}, { garde: true, fin: () => { m.material = avant; } }); });
  };
  M.dorer = (i, faces) => faces.forEach(k => patrons[i].faces[k].userData.mesh.material[2].color.setHex(0xffd24a));   // les deux faces opposées du dé
  M.tournerPatron = function (i) { const r = patrons[i].racine; anime(1.6, t => { r.rotation.y = doux(t) * TAU; r.position.y = 0.04 + Math.sin(t * Math.PI) * 0.7; }, { fin: () => { r.rotation.y = 0; r.position.y = 0.04; } }); };
  M.etatPatron = i => ({ plie: patrons[i].plie, monde: patrons[i].faces.map(f => { const v = new T.Vector3(); f.userData.mesh.getWorldPosition(v); return [v.x, v.y, v.z]; }), echelle: patrons[i].racine.scale.x });

  /* ───────── poussière et confettis ───────── */
  const matPouss = new T.MeshBasicMaterial({ color: 0xffffff, transparent: true, opacity: 0.6, depthWrite: false });
  function poussiere(x, y, z, taille) {
    if (calme) return; const m = new T.Mesh(new T.RingGeometry(0.34, 0.5, 20), matPouss.clone()); m.rotation.x = -Math.PI / 2; m.position.set(x, y + 0.03, z); scene.add(m);
    anime(0.4, t => { m.scale.setScalar(taille * (1 + t * 1.2)); m.material.opacity = 0.6 * (1 - t); }, { fin: () => { scene.remove(m); m.geometry.dispose(); m.material.dispose(); } });
  }
  const NC = 150, confettis = new T.InstancedMesh(new T.PlaneGeometry(0.2, 0.12), new T.MeshBasicMaterial({ side: T.DoubleSide }), NC), grains = [];
  confettis.visible = false; confettis.frustumCulled = false; scene.add(confettis);
  for (let i = 0; i < NC; i++) { grains.push({ p: new T.Vector3(), v: new T.Vector3(), r: new T.Euler(), w: new T.Vector3() }); confettis.setColorAt(i, new T.Color(COULEURS[i % 6])); }
  let fete = 0; const m4 = new T.Matrix4(), q4 = new T.Quaternion(), un = new T.Vector3(1, 1, 1);
  M.fete = function (x = 0) {
    if (calme) return; fete = 2.6; confettis.visible = true;
    grains.forEach(g => { g.p.set(x + (Math.random() - 0.5) * 1.5, 2.2 + Math.random(), (Math.random() - 0.5) * 1.5); g.v.set((Math.random() - 0.5) * 7, 5 + Math.random() * 6, (Math.random() - 0.5) * 7); g.w.set(Math.random() * 9, Math.random() * 9, Math.random() * 9); });
  };
  function tomberConfettis(dt) {
    fete -= dt; if (fete <= 0) { confettis.visible = false; return; }
    grains.forEach((g, i) => { g.v.y -= 12 * dt; g.v.multiplyScalar(1 - 1.4 * dt); g.p.addScaledVector(g.v, dt); g.r.x += g.w.x * dt; g.r.y += g.w.y * dt; g.r.z += g.w.z * dt; q4.setFromEuler(g.r); m4.compose(g.p, q4, un); confettis.setMatrixAt(i, m4); });
    confettis.instanceMatrix.needsUpdate = true;
  }

  /* ───────── la grue suit le chantier ───────── */
  function viserGrue(x, z) { if (!grue) return; const u = grue.userData, dx = x - grue.position.x, dz = z - grue.position.z; u.vise = Math.atan2(-dz, dx); const loin = cfg.hmax > 4 ? Math.max(1.4, (Math.hypot(grue.position.x, grue.position.z) - Math.max(cfg.W, cfg.D) * 0.71 - 0.5) / grue.scale.x) : 5.9; u.portee = borne(Math.hypot(dx, dz) / grue.scale.x, 1.4, Math.min(5.9, loin)); }   // au-dessus des tours hautes du chantier libre, le crochet reste hors du plateau

  /* ───────── la caméra ───────── */
  const vue = { az: 0.62, el: 0.78, azC: 0.62, elC: 0.78, dist: 40, distC: 40, zoom: 1, zoomC: 1, cible: new T.Vector3(0, 1.5, 0), cibleC: new T.Vector3(0, 1.5, 0), titre: true };
  let libre = { x: 0, y: 0, w: 1, h: 1 }, taille = { w: 1, h: 1 };
  function cadrer() {
    const t = Math.tan(camera.fov * Math.PI / 360), fh = Math.max(0.08, libre.h / taille.h), fw = Math.max(0.08, libre.w / taille.w) * camera.aspect;   // jamais zéro : la caméra partirait à l'infini
    if (vue.titre) { vue.cibleC.set(0, 2.2, 0); vue.distC = 21 / (t * Math.min(fh, fw)); }
    else { vue.cibleC.set(centreX, 0.7 + cfg.hmax * 0.18, 0); vue.distC = (rayon * rayonCible + 0.4) / (t * Math.min(fh, fw * 0.92)); }
  }
  /* la place libre à l'écran (en pixels CSS), hors panneaux : le plateau s'y centre */
  M.cadre = function (r) { libre = r; redimensionner(); };
  M.titre = function (v) { vue.titre = v; if (v) vue.elC = 0.5; else { vue.elC = 0.78; vue.azC = Math.round((vue.azC - 0.62) / TAU) * TAU + 0.62; } cadrer(); };
  M.tourner = function (sens) { vue.azC += sens * Math.PI / 4; if (sur.son) sur.son('tourne'); };
  M.regarder = function (az, el) { const tours = Math.round((vue.azC - az) / TAU) * TAU; vue.azC = az + tours; if (el) vue.elC = el; };
  M.vue = vue;
  function redimensionner() {
    const w = canvas.clientWidth || window.innerWidth, hh = canvas.clientHeight || window.innerHeight; taille = { w, h: hh };
    ratio = Math.min(ratioVoulu(w, hh), ratioMax);
    rendu.setPixelRatio(ratio); rendu.setSize(w, hh, false); camera.aspect = w / hh;
    camera.setViewOffset(w, hh, w / 2 - (libre.x + libre.w / 2), hh / 2 - (libre.y + libre.h / 2), w, hh); camera.updateProjectionMatrix(); cadrer(); aRendre = 3;
  }
  window.addEventListener('resize', redimensionner);

  /* ───────── la qualité se règle toute seule ─────────
   * Cran 0 : tout. 1 : moins de pixels. 2 : un pixel par point, ombres plus petites. 3 : plus d'ombres, et le décor
   * (voitures, nuages) ne bouge plus pendant un défi : rien n'est redessiné tant que l'enfant ne fait rien.
   * 4 : plus de reflets. On mesure le temps entre deux images dessinées de suite ; si baisser d'un cran ne change rien
   * alors que l'appareil tourne à 30 images par seconde, c'est son écran qui est bridé (mode économie d'énergie) :
   * on remet tout et on n'y touche plus. */
  let etage = 0, verrou = qualiteFixe, cumul = 0, images = 0, lent = 0, avant = 0, essaisVains = 0, attente = 1.5;
  function regler(n) {
    etage = n; M.etage = n;
    ratioMax = n >= 2 ? 1 : n === 1 ? 1.25 : 2;
    const cote = n >= 2 ? 1024 : 2048;
    if (soleil.shadow.mapSize.x !== cote) { soleil.shadow.mapSize.set(cote, cote); if (soleil.shadow.map) { soleil.shadow.map.dispose(); soleil.shadow.map = null; } }
    const ombresOui = n < 3;
    if (rendu.shadowMap.enabled !== ombresOui) { rendu.shadowMap.enabled = ombresOui; scene.traverse(o => { if (o.material) [].concat(o.material).forEach(m => { m.needsUpdate = true; }); }); }
    scene.environment = n >= 4 ? null : reflets.texture; ciel.intensity = n >= 4 ? 1.5 : 0.95;          // sans reflets, la lumière du ciel compense
    ombreSale = true; redimensionner();
  }
  function qualite(dt) {
    if (attente > 0) { attente -= dt; return; }
    cumul += dt; images++;
    if (cumul < 1) return; const moyenne = cumul / images; M.ips = Math.round(1 / moyenne); cumul = 0; images = 0;
    if (verrou) return;
    if (avant) {                             // on vient de baisser d'un cran : est-ce que cela a servi ?
      if (moyenne > avant * 0.93 && avant < 0.04) { if (++essaisVains >= 2) { verrou = true; M.bride = true; regler(0); return; } } else essaisVains = 0;
      avant = 0;
    }
    lent = moyenne > 0.027 ? lent + 1 : 0;
    if (lent >= 2 && etage < 4) { lent = 0; avant = moyenne; attente = 0.6; regler(etage + 1); }
  }
  M.regler = n => { verrou = true; regler(n); };       // pour les essais : impose un cran

  /* ───────── la boucle ─────────
   * On ne dessine que s'il y a quelque chose à voir bouger. Pendant un défi, quand l'enfant ne fait rien, seul le décor
   * bouge (voitures, nuages) : 30 images par seconde suffisent. Si le décor est figé (mouvements réduits, ou appareil
   * lent), on ne dessine plus rien jusqu'au prochain geste. */
  let dernier = 0, actif = true, perdu = false, tic = 0, dessinee = false, tRendu = 0, grueOmbre = { a: 9, x: 9 };
  function image(maintenant) {
    if (!actif || perdu) return; requestAnimationFrame(image);
    const dt = Math.min(0.25, (maintenant - dernier) / 1000 || 0.016); dernier = maintenant; tic += dt;
    if (dessinee) qualite(dt);              // le temps depuis une image dessinée : c'est lui qui dit si l'appareil suit
    let anime0 = anims.length > 0;
    for (let i = anims.length - 1; i >= 0; i--) { const a = anims[i]; a.t += dt; if (a.t < 0) continue; if (!a.sansOmbre) ombreSale = true; const t = Math.min(1, a.t / a.d); a.fn(t); if (t >= 1) { anims.splice(anims.indexOf(a), 1); if (a.fin) a.fin(); } }
    const ambiant = !calme && (vue.titre || etage < 3);
    if (ambiant) { placerNuages(dt); roule(dt); if (vue.titre && !geste) vue.azC += dt * 0.05; }
    if (grue) {
      const u = grue.userData; let d = u.vise + (ambiant ? Math.sin(tic * 0.4) * 0.05 : 0) - u.angle; d = Math.atan2(Math.sin(d), Math.cos(d)); u.angle += d * Math.min(1, dt * 1.6); u.haut.rotation.y = u.angle; u.crochet.position.x += (u.portee - u.crochet.position.x) * Math.min(1, dt * 1.6);
      if (Math.abs(d) > 0.02 || Math.abs(u.portee - u.crochet.position.x) > 0.02) anime0 = true;
      if (Math.abs(u.angle - grueOmbre.a) > 0.006 || Math.abs(u.crochet.position.x - grueOmbre.x) > 0.02) { grueOmbre = { a: u.angle, x: u.crochet.position.x }; ombreSale = true; }
      // pendant un défi, la grue ne doit jamais se trouver entre l'œil et le plateau : quand la vue passe derrière elle, elle rentre dans le sol
      let e = vue.az - Math.atan2(grue.position.x - vue.cible.x, grue.position.z - vue.cible.z); e = Math.atan2(Math.sin(e), Math.cos(e));
      const veut = !vue.titre && Math.abs(e) < 0.72 ? 0 : 1;
      if (u.taille !== veut) { u.taille = calme ? veut : borne(u.taille + (veut > u.taille ? 1 : -1) * dt * 5, 0, 1); grue.visible = u.taille > 0.01; grue.scale.set(1.35, 1.35 * Math.max(0.01, doux(u.taille)), 1.35); ombreSale = true; anime0 = true; }
    }
    if (fete > 0) { tomberConfettis(dt); anime0 = true; }
    if (fantome.visible && !gomme && !calme) { const s = 1 + Math.sin(tic * 6) * 0.03; fantome.scale.setScalar(s); anime0 = true; }
    const k = calme ? 1 : Math.min(1, dt * 7), k2 = calme ? 1 : Math.min(1, dt * 3.5);
    cadrer();
    const bouge = Math.abs(vue.azC - vue.az) + Math.abs(vue.elC - vue.el) + Math.abs(vue.zoomC - vue.zoom) > 2e-4 || Math.abs(vue.distC - vue.dist) > 2e-3 || vue.cible.distanceToSquared(vue.cibleC) > 1e-6;
    vue.az += (vue.azC - vue.az) * k; vue.el += (vue.elC - vue.el) * k; vue.zoom += (vue.zoomC - vue.zoom) * k;
    vue.dist += (vue.distC - vue.dist) * k2; vue.cible.lerp(vue.cibleC, k2);
    if (villeSale) { fondreVille(); aRendre = Math.max(aRendre, 1); }
    if (recopierCubes()) { ombreSale = true; aRendre = Math.max(aRendre, 1); }
    dessinee = false;
    if (!(anime0 || bouge || geste || aRendre > 0 || (ambiant && maintenant - tRendu >= 30))) return;
    M.raison = anime0 ? 'animation' : bouge ? 'vue' : geste ? 'geste' : aRendre > 0 ? 'demande' : 'décor';   // pourquoi cette image est dessinée (pour les essais)
    if (aRendre > 0) aRendre--;
    const d = vue.dist * vue.zoom, ce = Math.cos(vue.el);
    camera.position.set(vue.cible.x + Math.sin(vue.az) * ce * d, vue.cible.y + Math.sin(vue.el) * d, vue.cible.z + Math.cos(vue.az) * ce * d); camera.lookAt(vue.cible);
    if (ombreSale) { ombreSale = false; rendu.shadowMap.needsUpdate = true; }
    rendu.render(scene, camera); M.images = (M.images || 0) + 1; tRendu = maintenant;
    dessinee = anime0 || bouge || !!geste || aRendre > 0;     // une image du décor seul, espacée exprès, ne dit rien de la vitesse de l'appareil
  }
  document.addEventListener('visibilitychange', () => { const v = !document.hidden; if (v && !actif) { actif = true; dernier = performance.now(); dessinee = false; aRendre = 3; if (!perdu) requestAnimationFrame(image); } else if (!v) actif = false; M.actif = actif; });
  /* la carte graphique peut reprendre sa mémoire (onglet resté longtemps derrière, tablette qui manque de place) : on attend
   * qu'elle la rende, on refait ce qui a été perdu ; jeu.js prévient l'enfant si cela dure */
  canvas.addEventListener('webglcontextlost', e => { e.preventDefault(); perdu = true; M.perdu = true; if (sur.perdu) sur.perdu(); });
  canvas.addEventListener('webglcontextrestored', () => {
    perdu = false; M.perdu = false;
    try { const env = faireReflets(); if (etage < 4) scene.environment = env; } catch (e) { scene.environment = null; }
    ombreSale = true; aRendre = 3; dernier = performance.now(); dessinee = false; if (actif) requestAnimationFrame(image); if (sur.retrouve) sur.retrouve();
  });
  M.actif = true; M.rendu = rendu; M.scene = scene; M.camera = camera;
  /* où tombe à l'écran un point du monde (pour les essais et les bulles d'aide) */
  M.ecran = function (x, y, z) { const v = new T.Vector3(x, y, z).project(camera), r = canvas.getBoundingClientRect(); return { x: r.left + (v.x + 1) / 2 * r.width, y: r.top + (1 - v.y) / 2 * r.height }; };
  M.ecranCase = (x, z) => M.ecran(cx(x), h[z][x] + (h[z][x] ? 0 : 0.01), cz(z));
  M.ecranChoix = i => { const g = choses.children[i]; const v = new T.Vector3(); g.getWorldPosition(v); return M.ecran(v.x, v.y + 0.5 * g.scale.y, v.z); };
  M.ecranCube = c => M.ecran(c.position.x, c.position.y + 0.3, c.position.z);
  M.choses = () => choses.children.slice(); M.grueVisible = () => !!grue && grue.visible; M.nbBatiments = () => Object.keys(batiments).length;   // pour les essais
  // tout ce que jeu.js demande au monde peut changer l'image : on redessine
  Object.keys(M).forEach(k => { if (typeof M[k] === 'function') { const f = M[k]; M[k] = function (...a) { aRendre = Math.max(aRendre, 2); ombreSale = true; return f.apply(M, a); }; } });
  ['pointerdown', 'pointermove', 'pointerup', 'pointercancel', 'pointerleave', 'wheel'].forEach(n => canvas.addEventListener(n, () => { aRendre = Math.max(aRendre, 2); }));
  redimensionner(); requestAnimationFrame(image); M.pret = true;
  return M;
}
