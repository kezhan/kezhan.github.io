/* Le personnage du joueur en 3D, articulé : page des joueurs et Sentier des calculs.
 *   import { creer } from '../joueurs/perso3d.js';
 *   p.mine('effort', 0.4) : une expression, pour un moment (calme, doux, concentre, effort, joie, surprise, triste) ;  p.regarder(x, y, durée) : de -1 à 1, à sa gauche ou à sa droite, en bas ou en haut.
 *   p.jouer('pense') : la main au menton, jusqu'au geste suivant ;  p.jouer('sursaute') : un petit bond d'étonnement ;  p.appuyer(1.6) : des expressions plus marquées ;  p.mine('rire') : la joie, les yeux fermés ;  p.humeur() : l'expression du moment.
 *   const p = await creer({ perso: 'chat', couleur: '#2f8fd0', tenue: { tete: 'casquette' } });  scene.add(p.objet);  p.vetir(tenue, couleur);  p.jouer('saute');  p.temps(dt);
 * Les formes viennent de modeles/*.glb (voir outils/modeles.py) ; les yeux, les sourcils, le nez et la bouche sont posés ici, pour cligner, regarder et changer d'expression ; les oreilles suivent avec du retard. */
import * as THREE from '../ile-des-jeux/lib/three.module.min.js';
import { GLTFLoader } from '../ile-des-jeux/lib/GLTFLoader.js';
const ICI = new URL('.', import.meta.url).href, memo = {};
export { THREE };
export function charger(nom) { return memo[nom] || (memo[nom] = new GLTFLoader().loadAsync(ICI + 'modeles/' + nom + '.glb').catch(e => { delete memo[nom]; throw e; })); }
const DUR = { noeud: ['noeud_t', 'noeud_f'], echarpe: ['echarpe_t'], medaille: ['medaille_t', 'medaille_f'], cape: ['cape_t', 'cape_col_t', 'cape_f'], ailes: ['ailes_f'], casquette: ['casquette_t', 'casquette_f'], magicien: ['magicien_t', 'magicien_f'], couronne: ['couronne_f'] };
const matiere = o => new THREE.MeshPhysicalMaterial(Object.assign({ vertexColors: true, roughness: 0.62, metalness: 0, sheen: 0.55, sheenRoughness: 0.55, sheenColor: new THREE.Color('#ffffff') }, o));
const etoffe = (n, couleur) => { const m = matiere(/_t$/.test(n) ? { color: couleur || '#e2543b' } : /^(couronne|medaille)_f$/.test(n) ? { roughness: 0.28, metalness: 0.35, sheen: 0 } : n === 'ailes_f' ? { emissive: '#9fc4ea', emissiveIntensity: 0.12 } : {}); if (n === 'cape_t') m.side = THREE.DoubleSide; return m; };
// un habit seul, prêt à poser sur un autre corps (corps3d.js)
export async function habit(id, couleur) { const h = await charger('habit-' + id), g = new THREE.Group(); DUR[id].forEach(n => { const o = h.scene.getObjectByName(n).clone(true), m = etoffe(n, couleur); o.position.set(0, 0, 0); o.traverse(x => { if (x.isMesh) x.material = m; }); g.add(o); }); return g; }
const noir = new THREE.MeshPhysicalMaterial({ color: '#15151f', roughness: 0.12, clearcoat: 1, clearcoatRoughness: 0.05 }), blanc = new THREE.MeshPhysicalMaterial({ color: '#ffffff', roughness: 0.25, clearcoat: 0.6 }), lueur = new THREE.MeshBasicMaterial({ color: '#ffffff' });
const trait = new THREE.MeshStandardMaterial({ color: '#2a1a1c', roughness: 0.6 }), boule = new THREE.SphereGeometry(1, 28, 20);
function fil(pts, r, m) { const v = pts.map(p => new THREE.Vector3(...p)), g = new THREE.Group(), c = new THREE.CatmullRomCurve3(v); g.add(new THREE.Mesh(new THREE.TubeGeometry(c, 28, r, 8), m)); [v[0], v[v.length - 1]].forEach(p => { const b = new THREE.Mesh(boule, m); b.position.copy(p); b.scale.setScalar(r); g.add(b); }); return g; }
const dedans = new THREE.MeshStandardMaterial({ color: '#6d2028', roughness: 0.7 }), langue = new THREE.MeshStandardMaterial({ color: '#f07f86', roughness: 0.5 });
// une expression : hauteur des sourcils, leur pente (froncés vers le nez : +), la bouche ouverte, les coins de la bouche (1 : en haut, -1 : en bas), la taille des yeux
const MINES = { calme: [0, 0, 0, 1, 1], doux: [0.35, -0.25, 0, 1, 1.03], concentre: [-0.35, 0.75, 0, 0.75, 0.9], effort: [-0.55, 1, 0.75, 0.6, 0.84], joie: [0.7, -0.3, 0.8, 1, 1.04], surprise: [1, -0.25, 1, 0.4, 1.14], triste: [0.15, -1, 0, -0.9, 0.95] }; MINES.rire = MINES.joie;
// les points de la tête où se posent les sourcils et la bouche ouverte, cherchés une fois par animal ; et l'endroit où commencent les oreilles
const reliefs = {};
function relief(nom, tete, e) {
  if (reliefs[nom]) return reliefs[nom]; const q = tete.clone(true); q.position.set(0, 0, 0); q.updateMatrixWorld(true); const r = new THREE.Raycaster(), V = (x, y, z) => new THREE.Vector3(x, y, z);
  q.traverse(x => { if (x.isMesh) x.material = new THREE.MeshBasicMaterial({ side: THREE.DoubleSide }); });
  const devant = (x, y) => { r.set(V(x, y, 3), V(0, 0, -1)); const t = r.intersectObject(q, true)[0]; return t ? t.point.z : null; }, haut = x => { r.set(V(x, 3, 0), V(0, -1, 0)); const t = r.intersectObject(q, true)[0]; return t ? t.point.y : 0; };
  const sourcils = e.yeux.map(y => { const [x, h] = y.p, s = Math.sign(x), R = y.r, l = e.blanc ? 0.62 : 0.8, p = [-1, -0.4, 0.4, 1].map(k => { const a = x * (e.blanc ? 1 : 1.1) + s * k * R * l, b = h + R * (e.blanc ? 1.62 : 1.72) - k * k * R * 0.22 - (k > 0 ? k * R * 0.1 : 0), z = e.blanc ? null : devant(a, b); return [a, b, z === null ? y.p[2] + R * 0.5 : z + 0.004]; }), c = [0, 1, 2].map(i => (p[1][i] + p[2][i]) / 2); return { s, c, p: p.map(a => a.map((v, i) => v - c[i])) }; });
  let bouche = null; const L = (e.bouche || []).flat(); if (L.length) { const bas = Math.min(...L.map(p => p[1])), large = Math.max(...L.map(p => p[0])), l = Math.min(0.17, Math.max(0.086, large * 0.72)), h = 0.112, y = bas + (large > 0.25 ? 0.004 : 0.016);
    // le relief du menton, sur une petite grille : la bouche ouverte l'épouse
    const Z = [0, 1, 2, 3, 4, 5, 6].map(a => [0, 1, 2, 3, 4, 5, 6, 7, 8].map(b => devant((b / 4 - 1) * l, y - a / 6 * h))); let zd = L[0][2]; Z.forEach(r => r.forEach((z, b) => { if (z === null) r[b] = zd; else zd = z; }));
    const prof = (a, b) => { const u = (a / l + 1) * 4, v = -b / h * 6, U = Math.max(0, Math.min(7, Math.floor(u))), W = Math.max(0, Math.min(5, Math.floor(v))), p = Math.max(0, Math.min(1, u - U)), q = Math.max(0, Math.min(1, v - W)); return (Z[W][U] * (1 - p) + Z[W][U + 1] * p) * (1 - q) + (Z[W + 1][U] * (1 - p) + Z[W + 1][U + 1] * p) * q; };
    const forme = (bord, plus) => { const N = 32, P = [], F = [], I = [], c = bord.reduce((s, p) => [s[0] + p[0] / bord.length, s[1] + p[1] / bord.length], [0, 0]); for (let r = 0; r <= 5; r++) for (let i = 0; i < N; i++) { const a = c[0] + (bord[i][0] - c[0]) * r / 5, b = c[1] + (bord[i][1] - c[1]) * r / 5; P.push(a, b, prof(a, b) + plus * (r === 5 ? 0.3 : 1)); F.push(a * 0.85, b * 0.2, prof(a * 0.85, b * 0.2) + plus * (r === 5 ? 0.3 : 1)); if (r < 5) { const k = (i + 1) % N, A = r * N; I.push(A + i, A + N + i, A + k, A + k, A + N + i, A + N + k); } } const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.Float32BufferAttribute(P, 3)); g.morphAttributes.position = [new THREE.Float32BufferAttribute(F, 3)]; g.setIndex(I); g.computeVertexNormals(); return g; };      // la même forme, presque fermée : entre les deux, la bouche s'ouvre sans quitter le museau
    const tour = Array.from({ length: 32 }, (_, i) => { const a = i / 32 * Math.PI * 2, s = Math.sin(a); return [Math.cos(a) * l, s > 0 ? s * 0.006 : s * h * 0.96]; }), rose = Array.from({ length: 32 }, (_, i) => { const a = i / 32 * Math.PI * 2; return [Math.cos(a) * l * 0.55, -h * 0.68 + Math.sin(a) * h * 0.235]; }); const moue = [-1, -0.75, -0.5, -0.25, 0, 0.25, 0.5, 0.75, 1].map(k => { const a = k * Math.min(0.13, l * 0.8), b = bas + 0.012 - k * k * 0.05, z = devant(a, b); return [a, b, (z === null ? zd : z) + 0.012]; }); bouche = { y, moue, creux: forme(tour, 0.015), langue: forme(rose, 0.02) }; }
  const b = new THREE.Box3().setFromObject(q), y0 = haut(0), oreilles = !e.blanc && b.max.y - y0 > 0.1 ? [y0, b.max.y] : null;
  return reliefs[nom] = { sourcils, bouche, oreilles };
}
function ombres(o, oui) { o.traverse(x => { if (x.isMesh) { x.castShadow = oui; x.receiveShadow = oui; } }); }

export async function creer(j, options = {}) {
  const modele = await charger(j.perso), e = modele.scene.userData, peau = matiere(), objet = new THREE.Group(), axe = new THREE.Group(), P = {};
  objet.add(axe);
  modele.scene.children.forEach(n => { const c = n.clone(true); c.traverse(x => { if (x.isMesh) x.material = peau; }); P[n.name] = c; c.userData.base = c.position.clone(); axe.add(c); });
  const T = P.tete, W = relief(j.perso, T, e), oreilles = W.oreilles && { value: new THREE.Vector3() };
  if (oreilles) { const m = matiere(), [y0, y1] = W.oreilles, f = v => v.toFixed(3); m.onBeforeCompile = s => { s.uniforms.uOreilles = oreilles; s.vertexShader = 'uniform vec3 uOreilles;\n' + s.vertexShader.replace('#include <begin_vertex>', '#include <begin_vertex>\n float kO = smoothstep(' + f(y0 - 0.03) + ', ' + f(y1) + ', position.y) * smoothstep(0.03, 0.14, abs(position.x)); transformed += uOreilles * kO * (0.35 + 0.65 * kO);'); }; m.customProgramCacheKey = () => 'oreilles-' + j.perso; T.traverse(x => { if (x.isMesh) x.material = m; }); }
  const yeux = [], iris = [], joie = new THREE.Group(), face = new THREE.Group(); T.add(face, joie);
  e.yeux.forEach((y, i) => {
    const g = new THREE.Group(), n = new THREE.Vector3(...y.n), r = y.r; g.position.set(...y.p); g.quaternion.setFromUnitVectors(new THREE.Vector3(0, 0, 1), n);
    const I = new THREE.Group(); I.userData.r = r * (e.blanc ? 0.24 : 0.17); I.userData.l = []; iris.push(I); g.add(I); if (e.blanc) { const b = new THREE.Mesh(boule, blanc); b.scale.set(r * 1.25, r * 1.25, r * 0.7); g.add(b); }
    const o = new THREE.Mesh(boule, noir); o.scale.set(r * (e.blanc ? 0.72 : 0.86), r * (e.blanc ? 0.8 : 1.05), r * 0.5); o.position.z = e.blanc ? r * 0.42 : 0; I.add(o);
    [[-0.3, 0.38, 0.25], [0.26, -0.34, 0.12]].forEach(v => { const l = new THREE.Mesh(boule, lueur); l.scale.set(r * v[2], r * v[2], r * 0.08); l.position.set(r * v[0], r * v[1], (e.blanc ? r * 0.42 : 0) + r * 0.46); l.userData.x = l.position.x; l.userData.y = l.position.y; I.userData.l.push(l); I.add(l); });
    yeux.push(g); face.add(g); joie.add(fil(e.joie[i], 0.017, j.perso === 'panda' ? blanc : trait));
  });
  joie.visible = false;
  const sourcils = W.sourcils.map(q => { const g = new THREE.Group(); g.position.set(...q.c); g.userData = q; g.add(fil(q.p, 0.0145, trait)); T.add(g); return g; });
  // la bouche : un trait, dont les coins montent ou descendent, et une bouche ouverte juste dessous
  const levres = new THREE.Group(), ouverte = new THREE.Group(), B = W.bouche, yb = B ? (e.bouche[0][0][1] + B.y) / 2 : 0; T.add(levres, ouverte); (e.bouche || []).forEach(l => { const f = fil(l, 0.0125, trait); f.position.y = -yb; levres.add(f); }); levres.position.y = yb;
  if (B) { ouverte.position.y = B.y; ouverte.add(new THREE.Mesh(B.creux, dedans), new THREE.Mesh(B.langue, langue)); }
  ouverte.visible = false; const moue = new THREE.Group(); if (B) moue.add(fil(B.moue, 0.0135, trait)); moue.visible = false; T.add(moue);      // la moue de la tristesse, posée sur le museau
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
        const o = lus[id].scene.getObjectByName(n).clone(true), tete = /^(casquette|magicien|couronne)/.test(n);
        const m = etoffe(n, couleur);
        o.traverse(x => { if (x.isMesh) x.material = m; });
        if (tete) { const c = e.chapeau; o.position.set(c[0], c[1] + (/^casquette/.test(n) ? (e.blanc ? 0.26 : 0.075) : /^magicien/.test(n) ? 0.05 : 0), c[2]); if (e.blanc && /^casquette/.test(n)) o.position.z -= 0.16; if (c[3] !== 1) o.scale.setScalar(c[3]); T.add(o); } else { o.position.set(0, 0, 0); P.corps.add(o); }
        portes.push(o);
      });
    });
    ombres(objet, options.ombres !== false);
  }
  await vetir(j.tenue, j.couleur);

  /* ---------- les gestes ---------- */
  const M = MINES.calme.slice(), regard = [0, 0], cible = [0, 0], tip = new THREE.Vector3(), lent = new THREE.Vector3(), elan = new THREE.Vector3(), q0 = new THREE.Quaternion(); let humeur = 'calme', reste = 0, fond = 'calme', force = 1, guette = 1.5, neuf = true; const sage = matchMedia('(prefers-reduced-motion: reduce)').matches;
  // une expression pour un moment ; sans durée, elle reste (le fond)
  function mine(n, d) { if (!MINES[n]) return; clin = Math.max(clin, 1); if (d) { humeur = n; reste = d; } else { fond = n; if (reste <= 0) humeur = n; } }
  function regarder(x, y, d = 1.5) { cible[0] = Math.max(-1, Math.min(1, x)); cible[1] = Math.max(-1, Math.min(1, y)); guette = d; }
  function visage(dt) {
    reste -= dt; if (reste <= 0) humeur = fond; const m = MINES[geste === 'triste' ? 'triste' : content > 0 ? 'joie' : humeur], k = 1 - Math.exp(-dt * 13), v = 1 - Math.exp(-dt * 22); for (let i = 0; i < 5; i++) M[i] += (m[i] - M[i]) * k;
    // le regard : il saute d'un point à l'autre, comme un vrai, et revient souvent devant
    guette -= dt; if (guette < 0) { const loin = !sage && Math.random() < 0.5; cible[0] = loin ? Math.random() * 1.6 - 0.8 : 0; cible[1] = loin ? Math.random() * 0.9 - 0.35 : 0; guette = loin ? 0.5 + Math.random() * 0.9 : 1.6 + Math.random() * 2.6; }
    regard[0] += (cible[0] - regard[0]) * v; regard[1] += (cible[1] - regard[1]) * v; iris.forEach(I => { const r = I.userData.r; I.position.set(regard[0] * r, regard[1] * r, 0); I.userData.l.forEach(l => { l.position.x = l.userData.x - regard[0] * r * 0.45; l.position.y = l.userData.y - regard[1] * r * 0.45; }); });
    sourcils.forEach(g => { const q = g.userData, w = pense * (q.s > 0 ? 1 : 0), m1 = M[1] * force * (1 - pense * (q.s > 0 ? 1.1 : 0.5)); g.position.y = q.c[1] + (M[0] * force + w * 1.25) * 0.04 + regard[1] * 0.008; g.position.x = q.c[0] - q.s * Math.max(0, m1) * 0.018; g.position.z = q.c[2] + Math.max(0, -M[0] - w) * 0.022 + Math.abs(m1) * 0.012; g.rotation.z = q.s * m1 * 0.42; });
    levres.scale.y = Math.max(0.12, M[3]); moue.visible = !!B && M[3] < -0.1; levres.visible = !moue.visible; const o = M[2]; ouverte.visible = o > 0.06; ouverte.children.forEach(x => { x.morphTargetInfluences[0] = Math.max(0, Math.min(1, (1 - o) / 0.8)); });
    // les oreilles restent un peu en arrière quand la tête bouge, puis se balancent
    if (!oreilles) return; tip.set(0, W.oreilles[1], 0); T.localToWorld(tip); if (neuf || dt <= 0 || tip.distanceTo(lent) > 0.7) { lent.copy(tip); elan.set(0, 0, 0); neuf = false; oreilles.value.set(0, 0, 0); return; }
    const n = Math.ceil(dt / 0.008), h = dt / n; for (let i = 0; i < n; i++) { elan.addScaledVector(tip, 420 * h).addScaledVector(lent, -420 * h).multiplyScalar(1 - 13 * h); lent.addScaledVector(elan, h); } T.getWorldQuaternion(q0).invert(); oreilles.value.copy(lent).sub(tip).applyQuaternion(q0).multiplyScalar(sage ? 0 : 0.8).clampLength(0, 0.17); oreilles.value.y *= 0.4;
  }
  let t = Math.random() * 9, geste = 'attend', tg = 0, fin = null, clin = 2, content = 0; const calme = options.calme || false, s = Math.sin;
  const DUREE = { sursaute: 0.7, saute: 0.95, salue: 1.7, triste: 1.5, danse: 2.6 };
  let pense = 0;      // la main monte au menton, et redescend quand il fait autre chose
  function jouer(g, apres) { geste = g; tg = 0; fin = apres || null; content = g === 'saute' || g === 'danse' || g === 'salue' ? DUREE[g] + 0.5 : 0; }
  function temps(dt) {
    dt = Math.min(dt, 0.05); t += dt; tg += dt; clin -= dt; content -= dt; if (clin < -0.14) clin = 1.8 + Math.random() * 3.5;
    let y = 0, ec = 1 + (calme ? 0 : s(t * 2.3) * 0.012), bG = 0.10 + s(t * 2.3) * 0.03, bD = -bG, bGx = 0, bDx = 0, jG = 0, jD = 0, tx = s(t * 1.1) * 0.03, tz = s(t * 0.7) * 0.03, ty = s(t * 0.45) * 0.10, ry = 0, rz = 0, ferme = clin < 0;
    if (geste === 'marche') { const a = s(tg * 11); jG = a * 0.8; jD = -a * 0.8; bGx = -a * 0.7; bDx = a * 0.7; y = Math.abs(s(tg * 11)) * 0.06; rz = s(tg * 11) * 0.05; tx = 0; ty = 0; }
    else if (geste === 'vol') { const m = Math.min(1, tg * 6); bG = 0.1 + 1.9 * m; bD = -bG; jG = 0.55 * m; jD = -0.35 * m; ec = 1 + 0.07 * m; tx = -0.12 * m; }
    else if (geste === 'saute') { const k = tg / DUREE.saute, h = k < 0.22 ? 0 : k < 0.8 ? s((k - 0.22) / 0.58 * Math.PI) : 0; y = h * 0.55; ec = k < 0.22 ? 1 - s(k / 0.22 * Math.PI) * 0.16 : k < 0.8 ? 1 + 0.08 * Math.cos((k - 0.22) / 0.58 * Math.PI) : 1 - s((k - 0.8) / 0.2 * Math.PI) * 0.12; bG = 0.1 + 2.2 * h; bD = -bG; jG = h * 0.4; jD = -h * 0.4; }
    else if (geste === 'salue') { const m = Math.min(1, tg * 5, (DUREE.salue - tg) * 5); bD = -bG * (1 - m) - m * (2.45 + s(tg * 12) * 0.28); tz = 0.12 * m; ty = 0; }
    else if (geste === 'danse') { const a = s(tg * 8); y = Math.abs(a) * 0.12; rz = a * 0.10; ry = s(tg * 4) * 0.5; bG = 1.6 + a * 0.6; bD = -1.6 + a * 0.6; tz = -a * 0.12; }
    else if (geste === 'triste') { const m = Math.min(1, tg * 4, (DUREE.triste - tg) * 4); tx = 0.34 * m; tz = s(tg * 7) * 0.07 * m; ty = 0; ec = 1 - 0.05 * m; bG = 0.02; bD = -0.02; bGx = bDx = -0.12 * m; }
    else if (geste === 'sursaute') { const k = tg / DUREE.sursaute, h = s(Math.min(1, k * 1.6) * Math.PI); y = h * 0.16; ec = 1 + 0.06 * s(k * Math.PI * 2) * (1 - k); bG = 0.1 + 0.95 * s(Math.min(1, k * 1.15) * Math.PI); bD = -bG; tx = -0.1 * h; ty = tz = 0; }
    const vp = geste === 'pense' ? 1 : 0; pense = dt > 0 ? pense + (vp - pense) * (1 - Math.exp(-dt * 7)) : pense; if (pense > 0.01) { const q = pense; bDx = bDx * (1 - q) - 2.05 * q; bD = bD * (1 - q) + 0.62 * q; tz = tz * (1 - q) + (0.13 + s(t * 0.9) * 0.02) * q; tx = tx * (1 - q) + 0.05 * q; ty *= 1 - q * 0.7; }
    axe.position.y = y; axe.rotation.set(0, ry, rz); axe.scale.set(1 / Math.sqrt(ec), ec, 1 / Math.sqrt(ec));
    T.rotation.set(tx, ty, tz); P.brasG.rotation.set(bGx, 0, -bG); P.brasD.rotation.set(bDx, 0, -bD); P.jambeG.rotation.x = jG; P.jambeD.rotation.x = jD;
    joie.visible = content > 0 || humeur === 'rire' && geste !== 'triste'; face.visible = !joie.visible; yeux.forEach(g => { g.scale.y = ferme ? 0.12 : 1 + (M[4] - 1) * (1 + (force - 1) * 1.6); }); visage(dt);
    if (DUREE[geste] && tg >= DUREE[geste]) { const f = fin; geste = 'attend'; fin = null; if (f) f(); }
  }
  temps(0);
  return { objet, parties: P, vetir, jouer, temps, mine, regarder, geste: () => geste, habits: () => portes.length, humeur: () => geste === 'triste' ? 'triste' : content > 0 || humeur === 'rire' ? 'joie' : humeur, appuyer: f => { force = f; } };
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
