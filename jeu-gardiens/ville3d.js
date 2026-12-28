/* Les gardiens de la planète : la ville en 3D, sur son île.
 *   const v = await ouvrir({ cadre, zone, calme, joueur, mission, perdue });
 *   v.etat({ faits: ['rues', …], suivante: 'energie', numero: 2, nouveau: 'rues' });  v.marche(true);  v.fermer();
 * On tourne l'île en glissant le doigt, le personnage va où l'on touche, la bulle jaune ouvre la mission suivante.
 * Tout est dessiné ici, sans modèle à télécharger (sauf le personnage du joueur). L'état de la ville vient de jeu.js, comme pour le dessin plat. */
import { THREE as T, tache, nouveauRendu } from '../joueurs/perso3d.js';
import { entier } from '../joueurs/entier3d.js';
import { mergeGeometries } from '../ile-des-jeux/lib/BufferGeometryUtils.js';

const PI = Math.PI, V = (x, y, z) => new T.Vector3(x, y, z), borne = (x, a, b) => Math.max(a, Math.min(b, x));
const lisse = x => { x = borne(x, 0, 1); return x * x * (3 - 2 * x); }, rebond = x => { x = borne(x, 0, 1); const c = 1.9; return 1 + (c + 1) * Math.pow(x - 1, 3) + c * Math.pow(x - 1, 2); };
let graine = 7; const alea = () => { graine = (graine * 16807) % 2147483647; return graine / 2147483647; };

/* ---------- Les formes ---------- */
function peint(g, couleur) {
  g = g.index ? g.toNonIndexed() : g; Object.keys(g.attributes).forEach(k => { if (k !== 'position' && k !== 'normal') g.deleteAttribute(k); });
  const c = new T.Color(couleur), n = g.attributes.position.count, t = new Float32Array(n * 3); for (let i = 0; i < n; i++) t.set([c.r, c.g, c.b], i * 3);
  g.setAttribute('color', new T.BufferAttribute(t, 3)); return g;
}
const pose = (g, x, y, z, ry = 0, rx = 0, rz = 0) => { g.applyMatrix4(new T.Matrix4().compose(V(x, y, z), new T.Quaternion().setFromEuler(new T.Euler(rx, ry, rz)), V(1, 1, 1))); return g; };
function boite(l, h, p, c, x = 0, y = 0, z = 0, r = 0.05, ry = 0) {      // une boîte aux arêtes adoucies, posée sur sa base
  r = Math.min(r, l / 2.2, p / 2.2, h / 2.2); const s = new T.Shape(), a = l / 2 - r, b = p / 2 - r;
  s.moveTo(-a, -b); s.lineTo(a, -b); s.lineTo(a, b); s.lineTo(-a, b); s.closePath();
  const g = new T.ExtrudeGeometry(s, { depth: h - 2 * r, bevelThickness: r, bevelSize: r, bevelSegments: 2, curveSegments: 3 }); g.rotateX(-PI / 2); g.translate(0, r, 0);
  return peint(pose(g, x, y, z, ry), c);
}
const bille = (r, c, x, y, z, ey = 1, ex = 1, ez = 1, n = 14) => { const g = new T.SphereGeometry(r, n, Math.round(n * 0.7)); g.scale(ex, ey, ez); return peint(pose(g, x, y, z), c); };
const tube = (r1, r2, h, c, x, y, z, n = 14, rx = 0, rz = 0, ry = 0) => peint(pose(new T.CylinderGeometry(r1, r2, h, n), x, y, z, ry, rx, rz), c);
const cone = (r, h, c, x, y, z, n = 14, ry = 0) => peint(pose(new T.ConeGeometry(r, h, n), x, y, z, ry), c);
function toit(l, h, p, c, x, y, z) { const s = new T.Shape(); s.moveTo(-l / 2, 0); s.lineTo(l / 2, 0); s.lineTo(0, h); s.closePath(); const g = new T.ExtrudeGeometry(s, { depth: p - 0.08, bevelThickness: 0.04, bevelSize: 0.05, bevelSegments: 2 }); g.translate(x, y, z - p / 2 + 0.04); return peint(g, c); }
function ruban(pts, large, y, c, ferme) {                                   // une bande posée au sol, le long d'une ligne
  const p = [], n = pts.length, q = [];
  for (let i = 0; i < n; i++) { const a = pts[ferme ? (i + n - 1) % n : Math.max(0, i - 1)], b = pts[ferme ? (i + 1) % n : Math.min(n - 1, i + 1)], d = V(b.x - a.x, 0, b.z - a.z).normalize(), w = (typeof large === 'function' ? large(i / (n - 1)) : large) / 2; q.push([V(pts[i].x - d.z * w, y, pts[i].z + d.x * w), V(pts[i].x + d.z * w, y, pts[i].z - d.x * w)]); }
  for (let i = 0; i < (ferme ? n : n - 1); i++) { const a = q[i], b = q[(i + 1) % n]; [a[0], b[0], a[1], a[1], b[0], b[1]].forEach(v => p.push(v.x, v.y, v.z)); }
  const g = new T.BufferGeometry(); g.setAttribute('position', new T.Float32BufferAttribute(p, 3)); g.computeVertexNormals();
  if (g.attributes.normal.getY(0) < 0) { for (let i = 0; i < p.length; i += 9) for (let k = 0; k < 3; k++) { const t = p[i + 3 + k]; p[i + 3 + k] = p[i + 6 + k]; p[i + 6 + k] = t; } g.setAttribute('position', new T.Float32BufferAttribute(p, 3)); g.computeVertexNormals(); }
  return peint(g, c);
}

/* ---------- Le plan de l'île ---------- */
const bord = a => 10.5 + 0.35 * Math.sin(3 * a + 0.4) + 0.22 * Math.sin(5 * a + 1);
const ROUTE = { x: -1.5, z: 0, a: 5.95, b: 4.55, l: 1.3 }, surRoute = a => V(ROUTE.x + Math.cos(a) * ROUTE.a, 0, ROUTE.z + Math.sin(a) * ROUTE.b);
const COURS = new T.CatmullRomCurve3([[4.3, -8.9], [5.9, -6.6], [6.7, -3.2], [6.75, 0], [6.6, 3], [5.9, 6], [5.2, 8.2]].map(p => V(p[0], 0, p[1])));
{ const f = COURS.getPoint(1), a = Math.atan2(f.z, f.x); COURS.points.push(V(Math.cos(a) * (bord(a) + 0.02), 0, Math.sin(a) * (bord(a) + 0.02))); COURS.updateArcLengths(); }
const RIV = COURS.getPoints(60), rivX = z => { let m = RIV[0]; RIV.forEach(p => { if (Math.abs(p.z - z) < Math.abs(m.z - z)) m = p; }); return m.x; };
const PARC = { x: -4.6, z: 7 }, MARE = { x: -5.5, z: 7.1, a: 1.25, b: 0.85 }, USINE = { x: -4.9, z: -7.1 };
export const LIEUX = { rues: [0.6, 1.3, 4.9], energie: [USINE.x, 3.6, USINE.z], riviere: [6.7, 1.2, 3.4], arbres: [9, 2.1, -3.2], facades: [-1.2, 5.6, -1.4], parc: [PARC.x, 1.6, PARC.z], transport: [-4.5, 1.3, 3.95], vie: [2.2, 3.4, 7.3] };
const M_ = { rue: '#6d7682', trottoir: '#d9cfb8', herbe: '#7cc15a', herbe2: '#8fce68', terre: '#a9764a', roche: '#8b6a55' };

export async function ouvrir(o) {
  const toile = document.createElement('canvas'); toile.id = 'ville3d'; const rendu = nouveauRendu(toile, { powerPreference: 'high-performance' });
  rendu.shadowMap.enabled = true; rendu.shadowMap.type = T.PCFSoftShadowMap; rendu.shadowMap.autoUpdate = false;
  const scene = new T.Scene(), cam = new T.PerspectiveCamera(30, 1, 4, 90);
  const soleil = new T.DirectionalLight('#fff0d2', 2.5); soleil.position.set(-9, 17, 9); soleil.castShadow = true; soleil.shadow.mapSize.set(2048, 2048); soleil.shadow.bias = -0.0004; soleil.shadow.normalBias = 0.03; Object.assign(soleil.shadow.camera, { left: -13, right: 13, top: 13, bottom: -13, near: 4, far: 42 });
  scene.add(soleil, new T.HemisphereLight('#dff1ff', '#b99a72', 1.7));

  /* Une seule matière : ses couleurs passent du gris au vif avec la ville */
  const vie = { value: 0 };
  const grisable = m => { m.onBeforeCompile = s => { s.uniforms.uVie = vie; s.fragmentShader = 'uniform float uVie;\n' + s.fragmentShader.replace('#include <color_fragment>', '#include <color_fragment>\n float gris = dot(diffuseColor.rgb, vec3(.3, .59, .11)); diffuseColor.rgb = mix(vec3(gris) * vec3(.80, .78, .75), diffuseColor.rgb, uVie);'); }; return m; };
  const mat = grisable(new T.MeshStandardMaterial({ vertexColors: true, roughness: 0.82 })), vif = new T.MeshStandardMaterial({ vertexColors: true, roughness: 0.7 });
  const objet = (l, m = mat, ombre = true) => { const k = new T.Mesh(mergeGeometries(l), m); k.castShadow = ombre; k.receiveShadow = true; return k; };

  /* Ce qui arrive (si) et ce qui part (sans) à chaque mission réussie */
  const choses = [], etats = {}; let bouge = false;
  function chose(quand, sens, x, y, z, l, retard = 0, m = mat, ombre = true) { const g = new T.Group(); g.position.set(x, y, z); if (l) g.add(objet(l, m, ombre)); scene.add(g); choses.push({ g, quand, sens, retard, v: -1 }); return g; }

  /* ---------- Le sol ---------- */
  (function sol() {
    const s = new T.Shape(), n = 90, l = []; for (let i = 0; i <= n; i++) { const a = i / n * 2 * PI, r = bord(a) - 0.16; s[i ? 'lineTo' : 'moveTo'](Math.cos(a) * r, -Math.sin(a) * r); }
    const g = new T.ExtrudeGeometry(s, { depth: 0.34, bevelThickness: 0.16, bevelSize: 0.16, bevelSegments: 4 }); g.rotateX(-PI / 2); g.translate(0, -0.5, 0); l.push(peint(g, M_.herbe));
    const p = [], etages = [[0.4, -0.5, 0], [0.15, -1.15, 0], [-0.7, -1.9, 1], [-2.6, -3.1, 1], [-5.6, -4.3, 1], [-9.9, -5.2, 1]];        // la terre, puis la roche, de plus en plus étroites
    const pt = (e, i) => { const a = i / 48 * 2 * PI, r = Math.max(0.1, bord(a) - 0.25 + etages[e][0] + (e ? 0.28 * Math.sin(i * 2.7 + e * 1.9) : -0.4)); return V(Math.cos(a) * r, etages[e][1] + (e > 1 ? 0.35 * Math.sin(i * 1.9 + e) : 0), Math.sin(a) * r); };
    [0, 1].forEach(partie => { const q = []; for (let e = 0; e < etages.length - 1; e++) if ((e > 0 ? 1 : 0) === partie) for (let i = 0; i < 48; i++) { const a = pt(e, i), b = pt(e, (i + 1) % 48), c = pt(e + 1, i), d = pt(e + 1, (i + 1) % 48); [a, b, c, b, d, c].forEach(v => q.push(v.x, v.y, v.z)); } const h = new T.BufferGeometry(); h.setAttribute('position', new T.Float32BufferAttribute(q, 3)); h.computeVertexNormals(); l.push(peint(h, partie ? M_.roche : M_.terre)); });
    [[1.4, -8.3, 2.1, 0.5], [3.6, -8.6, 1.7, 0.62], [-8.2, -3.9, 1.6, 0.42], [9, -0.9, 1.2, 0.3], [-1.4, -8.8, 1.3, 0.45]].forEach(c => l.push(bille(c[2], M_.herbe2, c[0], -0.12, c[1], c[3], 1, 0.8, 26)));
    const tour = []; for (let i = 0; i < 80; i++) tour.push(surRoute(i / 80 * 2 * PI));
    l.push(ruban(tour, ROUTE.l + 0.6, 0.02, M_.trottoir, true), ruban(tour, ROUTE.l, 0.045, M_.rue, true));
    for (let i = 0; i < 34; i++) { const a = i / 34 * 2 * PI, q = surRoute(a), t = Math.atan2(Math.cos(a) * ROUTE.b, -Math.sin(a) * ROUTE.a); l.push(peint(pose(new T.BoxGeometry(0.42, 0.012, 0.07), q.x, 0.055, q.z, -t), '#f4efe0')); }
    l.push(peint(pose(new T.CircleGeometry(1, 48).scale(ROUTE.a - 0.94, ROUTE.b - 0.94, 1), ROUTE.x, 0.025, ROUTE.z, 0, -PI / 2), '#e4dac2'));
    l.push(ruban(RIV, 2.1, 0.02, '#e3cf9c'));
    [[4.1, -9.1, 0.5], [4.9, -8.8, 0.42], [3.6, -8.4, 0.34], [7.7, -4.6, 0.3], [5.4, 5, 0.26], [7.4, 6, 0.36], [5.6, -4.4, 0.24]].forEach(c => l.push(bille(c[2], '#a7a6a0', c[0], 0.08, c[1], 0.75, 1, 1, 8)));
    // le sentier du parc et ses dalles
    for (let i = 0; i < 9; i++) l.push(tube(0.24, 0.26, 0.05, '#e6dcc4', -2.4 + i * 0.62, 0.02, 5.75 + Math.sin(i * 0.7) * 0.28, 9));
    // le pont de bois : une arche de planches et ses rambardes
    for (let i = 0; i < 13; i++) { const u = i / 12, x = 5.35 + u * 2.8, y = 0.06 + Math.sin(u * PI) * 0.42; l.push(peint(pose(new T.BoxGeometry(0.25, 0.07, 1.05), x, y, 0, 0, 0, Math.cos(u * PI) * 0.42), i % 2 ? '#b98150' : '#a8713f')); if (i % 3 === 0) [-0.5, 0.5].forEach(z => l.push(tube(0.045, 0.045, 0.5, '#8a5a32', x, y + 0.25, z, 8))); if (i < 12) [-0.5, 0.5].forEach(z => { const u2 = (i + 1) / 12, y2 = 0.06 + Math.sin(u2 * PI) * 0.42; l.push(peint(pose(new T.BoxGeometry(0.28, 0.06, 0.06), x + 0.117, (y + y2) / 2 + 0.48, z, 0, 0, Math.atan2(y2 - y, 0.233)), '#8a5a32')); }); }
    scene.add(objet(l));
  })();

  /* ---------- La rivière et sa cascade ---------- */
  const eau = new T.MeshPhysicalMaterial({ color: '#7d6b45', roughness: 0.18, clearcoat: 0.8, clearcoatRoughness: 0.2 }), SALE = new T.Color('#7b6c49'), CLAIRE = new T.Color('#3fb3e6');
  const lit = new T.Mesh(ruban(RIV, u => 1.45 + 0.12 * Math.sin(u * 19), 0.05, '#ffffff'), eau); lit.receiveShadow = true; scene.add(lit);
  const fin = RIV[RIV.length - 1], af = Math.atan2(fin.z, fin.x), dehors = V(Math.cos(af), 0, Math.sin(af)), cote = V(-dehors.z, 0, dehors.x);
  const chute = u => V(fin.x, 0.05, fin.z).addScaledVector(dehors, 0.34 * Math.sin(Math.min(1, u * 3) * PI / 2) + 0.12 * u).setY(0.05 - 4.6 * Math.pow(u, 1.35));
  (function cascade() { const p = []; for (let i = 0; i < 16; i++) { const a = chute(i / 16), b = chute((i + 1) / 16), w = 0.72, q = [a.clone().addScaledVector(cote, w), a.clone().addScaledVector(cote, -w), b.clone().addScaledVector(cote, w), b.clone().addScaledVector(cote, -w)]; [q[0], q[1], q[2], q[1], q[3], q[2]].forEach(v => p.push(v.x, v.y, v.z)); } const g = new T.BufferGeometry(); g.setAttribute('position', new T.Float32BufferAttribute(p, 3)); g.computeVertexNormals(); const m = eau.clone(); m.side = T.DoubleSide; lit.userData.cascade = m; scene.add(new T.Mesh(g, m)); })();
  const NE = 34, ecumeM = new T.MeshBasicMaterial({ color: '#ffffff', transparent: true, opacity: 0.55, depthWrite: false }), ecume = new T.InstancedMesh(new T.SphereGeometry(1, 8, 6), ecumeM, NE); ecume.frustumCulled = false; scene.add(ecume);
  const ecumes = Array.from({ length: NE }, (_, i) => ({ u: i / NE, d: (alea() - 0.5) * 1.05, l: 0.10 + alea() * 0.13, chute: i % 2 }));
  // déchets qui flottent, poissons et canards
  const flotte = chose('riviere', -1, 0, 0, 0); const radeaux = [[0.2, '#e2543b'], [0.36, '#f4f0e6'], [0.52, '#5fa8d8'], [0.68, '#c9a26a'], [0.85, '#e8c53d']].map((d, i) => { const p = COURS.getPoint(d[0]), g = new T.Group(); g.add(objet(i % 2 ? [boite(0.3, 0.22, 0.2, d[1], 0, 0, 0, 0.03), boite(0.1, 0.06, 0.1, '#7a4c2c', 0.05, 0.2, 0, 0.02)] : [tube(0.09, 0.09, 0.34, d[1], 0, 0.08, 0, 10, 0, PI / 2), tube(0.045, 0.045, 0.1, '#ffffff', 0.21, 0.08, 0, 8, 0, PI / 2)])); g.children[0].castShadow = false; g.position.set(p.x + (i % 2 ? 0.25 : -0.25), 0.06, p.z); flotte.add(g); return g; });
  const canards = [0.42, 0.47, 0.51].map((u, i) => { const p = COURS.getPoint(u), g = chose('riviere', 1, p.x + 0.1, 0.05, p.z, [bille(0.2, i ? '#ffe07a' : '#ffffff', 0, 0.12, 0, 0.75, 0.8, 1.2), bille(0.12, i ? '#ffe07a' : '#2f8a57', 0, 0.36, 0.17), cone(0.05, 0.13, '#f49a35', 0, 0.35, 0.33, 8).rotateX(0), bille(0.018, '#20242c', 0.07, 0.39, 0.26, 1, 1, 1, 6), bille(0.018, '#20242c', -0.07, 0.39, 0.26, 1, 1, 1, 6)], 0.5 + i * 0.15, vif, false); g.children[0].scale.setScalar(i ? 0.62 : 1.05); return g; });
  const poissons = [0.3, 0.6, 0.76].map((u, i) => { const p = COURS.getPoint(u), g = chose('riviere', 1, p.x, 0, p.z, [bille(0.16, '#ff9a4a', 0, 0, 0, 0.75, 0.45, 1.3), cone(0.13, 0.18, '#ff7b3a', 0, 0, 0, 4).applyMatrix4(new T.Matrix4().makeRotationX(PI / 2)).translate(0, 0, -0.26)], 0.3, vif, false); g.children[0].visible = false; g.userData = { d: i * 1.9, m: g.children[0] }; return g; });

  /* ---------- Les immeubles et les maisons ---------- */
  const fleurs = ['#ff6f8d', '#ffd24a', '#ffffff', '#b98cf0', '#ff914d'];
  function fenetres(l, larg, haut, prof, cols, etages, bas, x, z, c = '#bfe6f7') {
    const pas = larg / cols, dy = (haut - bas) / etages;
    for (let e = 0; e < etages; e++) for (let i = 0; i < cols; i++) [1, -1].forEach(s => { const fx = x - larg / 2 + pas * (i + 0.5), fy = bas + dy * e + dy * 0.2; l.push(boite(pas * 0.62, dy * 0.6, 0.06, '#fffaf0', fx, fy, z + s * (prof / 2 + 0.005), 0.015), boite(pas * 0.46, dy * 0.46, 0.07, c, fx, fy + dy * 0.07, z + s * (prof / 2 + 0.012), 0.01)); });
    const nz = Math.max(1, Math.round(prof / pas)), pz = prof / nz;
    for (let e = 0; e < etages; e++) for (let i = 0; i < nz; i++) [1, -1].forEach(s => { const fz = z - prof / 2 + pz * (i + 0.5), fy = bas + dy * e + dy * 0.2; l.push(boite(0.06, dy * 0.6, pz * 0.55, '#fffaf0', x + s * (larg / 2 + 0.005), fy, fz, 0.015), boite(0.07, dy * 0.46, pz * 0.4, c, x + s * (larg / 2 + 0.012), fy + dy * 0.07, fz, 0.01)); });
  }
  const buisson = (l, x, y, z, r, c = '#4fa84d') => l.push(bille(r, c, x, y, z, 0.85, 1, 1, 9)), fleur = (l, x, y, z, i, r = 0.055) => l.push(bille(r, fleurs[i % 5], x, y, z, 0.8, 1, 1, 7));
  [[-4.55, 2.5, 1.45, '#f0a45c', 3], [-2.95, 3.7, 1.45, '#ea7a66', 4], [-1.25, 4.5, 1.6, '#6fb3e0', 5], [0.45, 3.3, 1.45, '#a78be0', 4], [1.95, 2.3, 1.2, '#f2c14e', 2]].forEach((b, i) => {
    const [x, h, w, c, e] = b, z = -1.5, p = 1.5, l = [boite(w, h, p, c, x, 0, z, 0.06), boite(w + 0.12, 0.14, p + 0.12, '#fff3dc', x, h - 0.05, z, 0.04), boite(w + 0.08, 0.16, p + 0.08, '#8d8378', x, 0, z, 0.03), boite(0.34, 0.56, 0.08, '#6b4a36', x, 0.02, z + p / 2, 0.02), boite(0.6, 0.07, 0.3, '#fff3dc', x, 0.62, z + p / 2 + 0.08, 0.02)];
    fenetres(l, w - 0.12, h - 0.1, p, 3, e, 0.72, x, z); scene.add(objet(l));
    if (i === 2) { const m = [tube(0.03, 0.03, 0.9, '#7c8791', x, h + 0.5, z, 8), bille(0.06, '#ff5a4a', x, h + 0.98, z)]; scene.add(objet(m)); }
    const t = [boite(w - 0.2, 0.12, p - 0.2, '#6dbb52', 0, 0, 0, 0.04)]; for (let k = 0; k < 6; k++) { const fx = (alea() - 0.5) * (w - 0.5), fz = (alea() - 0.5) * (p - 0.5); buisson(t, fx, 0.2, fz, 0.14 + alea() * 0.09, k % 2 ? '#4fa84d' : '#63b95a'); fleur(t, fx + 0.1, 0.34, fz + 0.09, k + i); }
    for (let k = 0; k < 9; k++) { const u = k / 8; buisson(t, w / 2 - 0.12 - alea() * 0.14, 0.05 - u * h * 0.62, p / 2 + 0.02, 0.13 - u * 0.05, k % 2 ? '#58ad50' : '#438f45'); if (k % 3 === 1) fleur(t, w / 2 - 0.16, 0.05 - u * h * 0.62, p / 2 + 0.14, k + i, 0.045); }
    chose('facades', 1, x, h + 0.08, z, t, i * 0.13);
  });
  [[-4.2, 1.15, '#fbe3b5', '#d9603f'], [-2.35, 1.3, '#cfe8c9', '#8c5fc0'], [-0.4, 1.45, '#ffd3cf', '#3f8fd4'], [1.5, 1.15, '#fff0cc', '#3fa66a']].forEach((b, i) => {
    const [x, h, c, tc] = b, z = 1.55, w = i === 2 ? 1.6 : 1.4, p = 1.25, l = [boite(w, h, p, c, x, 0, z, 0.05), toit(w + 0.24, 0.8, p + 0.24, tc, x, h, z), peint(pose(new T.BoxGeometry(0.2, 0.55, 0.2), x + 0.42, h + 0.55, z - 0.25), '#b8694e'), boite(0.32, 0.6, 0.08, '#7b4a2e', x, 0, z + p / 2, 0.03), bille(0.025, '#ffcf4a', x + 0.09, 0.3, z + p / 2 + 0.05, 1, 1, 1, 6), boite(w + 0.08, 0.1, p + 0.08, '#9d9184', x, 0, z, 0.02)];
    [-1, 1].forEach(s => { [1, -1].forEach(f => l.push(boite(0.34, 0.36, 0.05, '#ffffff', x + s * 0.44, 0.42, z + f * (p / 2 + 0.005), 0.015), boite(0.26, 0.28, 0.06, '#bfe6f7', x + s * 0.44, 0.46, z + f * (p / 2 + 0.012), 0.01))); l.push(boite(0.05, 0.36, 0.36, '#ffffff', x + s * (w / 2 + 0.005), 0.42, z, 0.015), boite(0.06, 0.28, 0.28, '#bfe6f7', x + s * (w / 2 + 0.012), 0.46, z, 0.01)); });
    l.push(tube(0.15, 0.15, 0.05, '#ffffff', x, h + 0.3, z + p / 2 + 0.1, 18, PI / 2), tube(0.11, 0.11, 0.06, '#bfe6f7', x, h + 0.3, z + p / 2 + 0.11, 18, PI / 2)); scene.add(objet(l));
    const t = []; [-1, 1].forEach(s => { t.push(boite(0.42, 0.1, 0.14, '#a8683c', s * 0.44, 0.31, 0.08, 0.02)); for (let k = 0; k < 4; k++) { fleur(t, s * 0.44 - 0.15 + k * 0.1, 0.46, 0.1, k + i, 0.06); buisson(t, s * 0.44 - 0.12 + k * 0.08, 0.41, 0.1, 0.05); } buisson(t, s * 0.52, 0.12, 0.2, 0.17); fleur(t, s * 0.45, 0.24, 0.32, i + 2); fleur(t, s * 0.6, 0.27, 0.28, i + 3); });
    chose('facades', 1, x, 0, z + p / 2, t, 0.6 + i * 0.12);
  });

  /* ---------- L'usine, puis le vent et le soleil ---------- */
  (function usine() {
    const l = [boite(2.6, 1.25, 1.7, '#c98f6b', 0, 0, 0, 0.05), boite(2.72, 0.12, 1.82, '#8c7467', 0, 1.2, 0, 0.03)];
    [-0.85, 0, 0.85].forEach(x => { const s = new T.Shape(); s.moveTo(-0.42, 0); s.lineTo(0.42, 0); s.lineTo(0.42, 0.5); s.closePath(); const g = new T.ExtrudeGeometry(s, { depth: 1.6, bevelEnabled: false }); l.push(peint(g.translate(x, 1.3, -0.8), '#7fa3b8')); l.push(boite(0.5, 0.42, 0.06, '#bfe6f7', x, 0.55, 0.85, 0.02)); });
    l.push(boite(0.6, 0.7, 0.08, '#6a4c3c', 0, 0, 0.86, 0.02)); [[-1.9, 3.1], [-1.35, 2.6]].forEach(c => { l.push(tube(0.2, 0.3, c[1], '#d9d2c8', c[0], c[1] / 2, -0.35, 16), tube(0.225, 0.235, 0.3, '#e2543b', c[0], c[1] - 0.35, -0.35, 16), tube(0.21, 0.21, 0.1, '#6b6460', c[0], c[1], -0.35, 16)); });
    const m = objet(l); m.position.set(USINE.x, 0, USINE.z); m.rotation.y = 0.22; scene.add(m);
    for (let i = 0; i < 6; i++) { const g = chose('energie', 1, USINE.x + 1.95 + (i % 3) * 0.95, 0, USINE.z + 0.85 + Math.floor(i / 3) * 0.85 - (i % 3) * 0.12, [boite(0.82, 0.05, 0.56, '#dfe7ee', 0, 0.3, 0, 0.015), boite(0.76, 0.03, 0.5, '#2c5fb0', 0, 0.335, 0, 0.01), tube(0.03, 0.03, 0.34, '#8a949c', 0, 0.16, 0, 8)], 0.1 * i, vif); g.children[0].rotation.x = 0.35; }
  })();
  const pales = [];
  [[1.4, 0.92, -8.4, 1.15], [3.7, 0.9, -8.8, 0.95], [-8.4, 0.55, -4.1, 1]].forEach((e, i) => {
    const g = chose('energie', 1, e[0], e[1] - 0.12, e[2], [tube(0.055, 0.12, 3.1, '#ffffff', 0, 1.55, 0, 14), boite(0.2, 0.2, 0.46, '#f2f5f7', 0, 3.0, 0.06, 0.05)], 0.5 + i * 0.2, vif); g.userData.taille = e[3];
    const r = new T.Group(), b = []; for (let k = 0; k < 3; k++) { const p = bille(0.5, k ? '#ffffff' : '#ffffff', 0, 0.78, 0, 1.5, 0.15, 0.06, 12); p.rotateZ(k * 2 * PI / 3); b.push(p); } b.push(bille(0.11, '#e2543b', 0, 0, 0.05)); const m = objet(b, vif, false); r.add(m); r.position.set(0, 3.1, 0.36); g.add(r); pales.push(r);
  });
  const NF = 16, fumeeM = new T.MeshLambertMaterial({ color: '#8d8d92', transparent: true, opacity: 0.72 }), fumee = new T.InstancedMesh(new T.IcosahedronGeometry(1, 2), fumeeM, NF); fumee.frustumCulled = false; scene.add(fumee);

  /* ---------- Les rues : poubelles qui débordent, puis des bacs de tri, des lampadaires et des bancs ---------- */
  [[0.1, 5.75], [-3.4, 5.7], [-7.9, -2.1], [3.9, 4.3], [-4.7, -4.95], [1.8, -5.0]].forEach((p, i) => {
    const l = [bille(0.3, '#3a4048', 0, 0.22, 0, 0.9), bille(0.24, '#4b525c', 0.36, 0.18, 0.08, 0.9), bille(0.2, '#2f353c', 0.12, 0.17, 0.32, 0.9), cone(0.07, 0.12, '#2f353c', 0, 0.52, 0, 8), boite(0.3, 0.24, 0.26, '#b98b58', -0.34, 0, 0.2, 0.02, 0.5), tube(0.06, 0.06, 0.24, '#d95a4a', 0.52, 0.06, 0.36, 9, 0, PI / 2, 0.6), boite(0.18, 0.02, 0.14, '#efe9da', -0.2, 0.01, 0.55, 0.005, 1)];
    chose('rues', -1, p[0], 0.02, p[1], l, i * 0.08);
    const b = []; ['#3fa66a', '#f2c233', '#8a5a32'].forEach((c, k) => b.push(boite(0.27, 0.42, 0.27, c, (k - 1) * 0.33, 0, 0, 0.03), boite(0.3, 0.07, 0.3, new T.Color(c).multiplyScalar(0.72), (k - 1) * 0.33, 0.4, 0, 0.025), boite(0.14, 0.03, 0.05, '#ffffff', (k - 1) * 0.33, 0.26, 0.13, 0.005)));
    const g = chose('rues', 1, p[0], 0.02, p[1], b, 0.4 + i * 0.1, vif); g.rotation.y = p[1] < 0 ? PI : 0;
  });
  [0.35, 1.25, 2.2, 3.1, 4.05, 5.3].forEach((a, i) => { const p = surRoute(a), d = V(p.x - ROUTE.x, 0, p.z).normalize(); const x = p.x - d.x * 0.92, z = p.z - d.z * 0.92; chose('rues', 1, x, 0.02, z, [tube(0.035, 0.05, 1.15, '#2f5148', 0, 0.57, 0, 9), bille(0.13, '#fff1b8', 0, 1.22, 0), tube(0.15, 0.05, 0.07, '#2f5148', 0, 1.36, 0, 12)], 0.7 + i * 0.07, vif); });

  /* ---------- Les arbres ---------- */
  const bois = [], place = (x, z) => { if (Math.hypot(x, z) > bord(Math.atan2(z, x)) - 0.65) return false; const e = (Math.pow((x - ROUTE.x) / (ROUTE.a + 1.25), 2) + Math.pow(z / (ROUTE.b + 1.25), 2)); if (e < 1) return false; if (Math.abs(x - rivX(z)) < 1.55) return false; if (Math.hypot(x - MARE.x, z - MARE.z) < 2.6 || Math.hypot(x - USINE.x - 0.4, z - USINE.z) < 3.1) return false; if (z > 6.3 && x < 3.4) return false; if (Math.abs(z) < 1.2 && x > 5) return false; return bois.every(b => Math.hypot(b.x - x, b.z - z) > 1.0); };
  for (let i = 0; i < 1500 && bois.length < 34; i++) { const x = (alea() - 0.5) * 21, z = (alea() - 0.5) * 21; if (place(x, z)) bois.push({ x, z, t: 0.72 + alea() * 0.5, s: Math.floor(alea() * 3), r: alea() * 6, d: alea() * 1.1 }); }
  const especes = [
    [tube(0.08, 0.12, 0.6, '#8a5a35', 0, 0.3, 0, 8), bille(0.5, '#4ea64c', 0, 0.98, 0, 1, 1, 1, 11), bille(0.36, '#5fb757', 0.27, 0.84, 0.16, 1, 1, 1, 9), bille(0.33, '#449743', -0.27, 0.86, -0.1, 1, 1, 1, 9), bille(0.3, '#74c564', 0.04, 1.33, 0.08, 1, 1, 1, 9)],
    [tube(0.07, 0.1, 0.4, '#7a4e30', 0, 0.2, 0, 8), cone(0.52, 0.8, '#2f8a57', 0, 0.75, 0, 10), cone(0.42, 0.7, '#389a62', 0, 1.15, 0, 10), cone(0.29, 0.58, '#46ab6f', 0, 1.55, 0, 10)],
    [tube(0.07, 0.1, 0.6, '#80553a', 0, 0.3, 0, 8), bille(0.46, '#f6a7bf', 0, 0.98, 0, 1, 1, 1, 11), bille(0.32, '#ffc3d3', 0.26, 0.9, 0.1, 1, 1, 1, 9), bille(0.3, '#ef8fae', -0.25, 0.88, 0, 1, 1, 1, 9), bille(0.25, '#ffd9e3', 0.02, 1.32, 0.06, 1, 1, 1, 9)]
  ].map((l, s) => { const li = bois.filter(b => b.s === s), m = new T.InstancedMesh(mergeGeometries(l), mat, li.length); m.castShadow = m.receiveShadow = true; m.frustumCulled = false; scene.add(m); return { m, li, v: -1 }; });
  bois.forEach((b, i) => { if (i % 3 === 0) chose('arbres', -1, b.x, 0, b.z, [tube(0.12, 0.15, 0.2, '#8a6a4c', 0, 0.1, 0, 9), tube(0.11, 0.11, 0.02, '#cfae82', 0, 0.21, 0, 9)], b.d * 0.5); });

  /* ---------- Le parc ---------- */
  chose('parc', -1, MARE.x, 0.01, MARE.z, [tube(1.2, 1.25, 0.04, '#8b6f4d', 0, 0.02, 0, 22), peint(pose(new T.TorusGeometry(0.34, 0.13, 9, 20), 0.2, 0.17, 0.1, 0, PI / 2), '#33373c'), peint(pose(new T.TorusGeometry(0.3, 0.12, 9, 20), -0.6, 0.3, -0.2, 0.7, 0.3), '#3d4248'), boite(0.4, 0.3, 0.3, '#a57f55', 0.85, 0, -0.3, 0.02, 0.4), tube(0.03, 0.05, 0.5, '#6d5a45', -0.2, 0.25, 0.6, 6, 0.2, 0.4)]);
  const mare = chose('parc', 1, MARE.x, 0.01, MARE.z, (() => { const l = []; for (let i = 0; i < 17; i++) { const a = i / 17 * 2 * PI; l.push(bille(0.17 + alea() * 0.06, i % 2 ? '#c4bfb2' : '#aca89d', Math.cos(a) * 1.4, 0.05, Math.sin(a) * 1.0, 0.7, 1, 1, 8)); if (i % 4 === 0) for (let k = 0; k < 3; k++) l.push(tube(0.02, 0.025, 0.6, '#5aa14b', Math.cos(a) * 1.5 + k * 0.08, 0.3, Math.sin(a) * 1.1, 6), tube(0.045, 0.045, 0.16, '#7a4e30', Math.cos(a) * 1.5 + k * 0.08, 0.6 - k * 0.05, Math.sin(a) * 1.1, 7)); } [[0.4, 0.2], [-0.5, -0.25], [-0.2, 0.42]].forEach((p, i) => { l.push(tube(0.2, 0.2, 0.02, '#62b657', p[0], 0.075, p[1], 14)); if (i < 2) l.push(bille(0.08, '#ff9fc0', p[0], 0.12, p[1], 0.8)); }); return l; })(), 0.1, vif);
  { const bleu = new T.Mesh(new T.CircleGeometry(1, 40), new T.MeshPhysicalMaterial({ color: '#48b7e4', roughness: 0.12, clearcoat: 1 })); bleu.scale.set(1.38, 0.98, 1); bleu.rotation.x = -PI / 2; bleu.position.y = 0.06; bleu.receiveShadow = true; mare.add(bleu); }
  chose('parc', 1, -2.6, 0.01, 7.6, [boite(0.1, 1.15, 0.1, '#e2543b', -0.5, 0, 0.25, 0.02), boite(0.1, 1.15, 0.1, '#e2543b', -0.5, 0, -0.25, 0.02), boite(0.5, 0.07, 0.6, '#ffcf4a', -0.45, 0.85, 0, 0.02), peint(pose(new T.BoxGeometry(1.35, 0.06, 0.46), 0.35, 0.45, 0, 0, 0, -0.68), '#4fb0dc'), peint(pose(new T.BoxGeometry(1.35, 0.16, 0.05), 0.35, 0.5, 0.24, 0, 0, -0.68), '#3f8fd4'), peint(pose(new T.BoxGeometry(1.35, 0.16, 0.05), 0.35, 0.5, -0.24, 0, 0, -0.68), '#3f8fd4'), ...[0.2, 0.42, 0.64].map(y => tube(0.025, 0.025, 0.5, '#fffaf0', -0.7, y, 0, 7, PI / 2)), toit(0.8, 0.35, 0.8, '#3fa66a', -0.5, 1.15, 0)], 0.35, vif);
  chose('parc', 1, 0.9, 0.01, 7.4, [boite(0.95, 0.07, 0.32, '#c98a50', 0, 0.26, 0, 0.02), peint(pose(new T.BoxGeometry(0.95, 0.24, 0.05), 0, 0.52, -0.17, 0, -0.15), '#c98a50'), boite(0.07, 0.28, 0.3, '#3d5049', -0.36, 0, 0, 0.01), boite(0.07, 0.28, 0.3, '#3d5049', 0.36, 0, 0, 0.01)], 0.5, vif);
  (function massif() { for (let k = 0; k < 6; k++) { const l = []; for (let i = 0; i < 9; i++) { const x = (alea() - 0.5) * 1.1, z = (alea() - 0.5) * 0.8, h = 0.18 + alea() * 0.12; l.push(tube(0.012, 0.012, h, '#4a9a48', x, h / 2, z, 5)); fleur(l, x, h + 0.02, z, i + k, 0.07); l.push(bille(0.028, '#ffcf4a', x, h + 0.065, z, 1, 1, 1, 6)); } chose('parc', 1, [-7.6, -3.7, -1.2, 2.3, 3.2, -4.3][k], 0.01, [5.6, 8.9, 8.8, 8.3, 6.7, 5.95][k], l, 0.3 + k * 0.12, vif); } })();

  /* ---------- Les voitures qui fument, puis le bus et les vélos ---------- */
  const ligne = [], roues = (l, xs, z, r) => xs.forEach(x => [z, -z].forEach(s => l.push(tube(r, r, 0.08, '#2c3138', x, r, s, 12, PI / 2), tube(r * 0.45, r * 0.45, 0.09, '#d5dce2', x, r, s, 10, PI / 2))));
  const engin = (quand, sens, l, a, v, m, plus) => { const g = chose(quand, sens, 0, 0, 0, l, 0, m); g.traverse(x => { x.castShadow = false; }); const om = tache(plus.ombre);      // les ombres du soleil ne sont refaites que quand la ville change : ce qui roule a la sienne
     g.add(om); om.position.y = 0.02; const x = Object.assign({ g, a, v, v0: v }, plus); ligne.push(x); return x; };
  ['#d95a4a', '#5b8fc9', '#e0b23e', '#7d8791', '#7aa35a'].forEach((c, i) => { const l = [boite(0.98, 0.26, 0.5, c, 0, 0.12, 0, 0.07), boite(0.54, 0.24, 0.44, c, -0.04, 0.34, 0, 0.07), boite(0.46, 0.15, 0.46, '#bfe0ee', -0.04, 0.38, 0, 0.03), boite(0.03, 0.06, 0.1, '#fff3b0', 0.48, 0.24, 0.16, 0.01), boite(0.03, 0.06, 0.1, '#fff3b0', 0.48, 0.24, -0.16, 0.01)]; roues(l, [-0.3, 0.3], 0.24, 0.12); engin('transport', -1, l, i * 1.2566, 0.62, mat, { ombre: 0.62, long: 1.0, pot: true }); });
  { const l = [boite(1.75, 0.68, 0.58, '#3fa66a', 0, 0.14, 0, 0.09), boite(1.77, 0.14, 0.6, '#2c7d4e', 0, 0.16, 0, 0.03)]; for (let i = 0; i < 5; i++) l.push(boite(0.26, 0.26, 0.61, '#dff3fc', -0.66 + i * 0.33, 0.44, 0, 0.02)); l.push(boite(0.05, 0.3, 0.46, '#dff3fc', 0.86, 0.42, 0, 0.02), boite(0.8, 0.07, 0.36, '#2c5fb0', -0.1, 0.81, 0, 0.02)); roues(l, [-0.52, 0.52], 0.28, 0.14); engin('transport', 1, l, 0.4, 0.72, vif, { ombre: 1.0, long: 1.8 }); }
  [['#f0705a', 2.3], ['#ffcf4a', 2.75], ['#4fb0dc', 4.6]].forEach(c => { const l = [-0.24, 0.24].map(x => peint(pose(new T.TorusGeometry(0.17, 0.025, 7, 20), x, 0.19, 0), '#2c3138')); l.push(tube(0.02, 0.02, 0.5, c[0], 0, 0.34, 0, 7, 0, PI / 2), tube(0.02, 0.02, 0.3, c[0], 0.2, 0.33, 0, 7), tube(0.018, 0.018, 0.26, '#2c3138', 0.2, 0.5, 0, 7, PI / 2), bille(0.12, c[0], -0.06, 0.62, 0, 1.45), bille(0.115, '#f2c7a2', 0.0, 0.9, 0), bille(0.125, '#fffaf0', -0.01, 0.95, 0, 0.75), tube(0.03, 0.03, 0.3, c[0], 0.08, 0.64, 0.11, 7, 0, 1.15), tube(0.03, 0.03, 0.3, c[0], 0.08, 0.64, -0.11, 7, 0, 1.15), tube(0.035, 0.035, 0.32, '#39506e', 0.02, 0.38, 0.07, 7, 0, 0.35), tube(0.035, 0.035, 0.32, '#39506e', 0.0, 0.38, -0.07, 7, 0, -0.1)); engin('transport', 1, l, c[1], 0.6, vif, { ombre: 0.42, long: 0.7, cote: 0.32 }); });
  const NP = 10, potM = new T.MeshLambertMaterial({ color: '#6a6866', transparent: true, opacity: 0.6 }), pots = new T.InstancedMesh(new T.IcosahedronGeometry(1, 1), potM, NP); pots.frustumCulled = false; scene.add(pots);

  /* ---------- Les oiseaux, les papillons, l'arc-en-ciel ---------- */
  const oiseaux = [0, 1, 2, 3, 4].map(i => { const g = chose('vie', 1, 0, 0, 0, [bille(0.1, i % 2 ? '#4a5e78' : '#ffffff', 0, 0, 0, 0.8, 0.8, 1.7, 10), cone(0.04, 0.1, '#f49a35', 0, 0, 0, 7).applyMatrix4(new T.Matrix4().makeRotationX(PI / 2)).translate(0, 0, 0.2)], 0.1 * i, vif, false); g.userData.ailes = [1, -1].map(s => { const a = new T.Group(), m = new T.Mesh(new T.SphereGeometry(0.2, 10, 6).scale(1, 0.1, 0.45).translate(0.17 * s, 0, 0), new T.MeshStandardMaterial({ color: i % 2 ? '#5d7391' : '#eef4fa', roughness: 0.8 })); a.add(m); g.add(a); return a; }); return g; });
  const papillons = ['#ff8a5b', '#b98cf0', '#ffd24a', '#5fc4f0', '#ff7fa8'].map((c, i) => { const g = chose('vie', 1, 0, 0, 0, [tube(0.014, 0.014, 0.17, '#39332f', 0, 0, 0, 6, PI / 2)], 0.3 + i * 0.1, vif, false), m = new T.MeshStandardMaterial({ color: c, side: T.DoubleSide, roughness: 0.7 }); g.userData = { x: [-6.4, -3.2, 1.6, 8.7, 3][i], z: [5.9, 7.8, 8, 2.6, 7.2][i], ailes: [1, -1].map(s => { const a = new T.Group(), k = new T.Mesh(new T.CircleGeometry(0.11, 14).scale(1, 1.25, 1).rotateX(-PI / 2).translate(0.11 * s, 0, 0), m); a.add(k); g.add(a); return a; }) }; return g; });
  const arc = new T.Group(); ['#ef5b50', '#f79a3e', '#ffd84d', '#64c06a', '#4fa9e2', '#9a7ad8'].forEach((c, i) => arc.add(new T.Mesh(new T.TorusGeometry(8.6 - i * 0.2, 0.1, 8, 70, PI), new T.MeshBasicMaterial({ color: c, transparent: true, opacity: 0, depthWrite: false })))); arc.position.set(-0.5, -0.4, -7.6); scene.add(arc);
  const nuageM = grisable(new T.MeshStandardMaterial({ vertexColors: true, roughness: 1, emissive: '#8fa3b4', emissiveIntensity: 0.35 }));
  const nuages = [[-7, 7.4, -5, 1], [5.5, 8, -6, 0.8], [1, 6.6, -11, 1.25]].map(n => { const m = new T.Mesh(mergeGeometries([[0, 0, 0.7], [0.75, -0.1, 0.52], [-0.75, -0.12, 0.5], [0.3, 0.3, 0.5], [-0.35, 0.2, 0.46]].map(b => bille(b[2], '#ffffff', b[0], b[1], 0, 0.8, 1, 0.9, 12))), nuageM); m.position.set(n[0], n[1], n[2]); m.scale.setScalar(n[3]); m.userData.x = n[0]; scene.add(m); return m; });

  /* ---------- Le personnage : il va où l'on touche ---------- */
  const heros = new T.Group(), HAUT = 0.56; heros.position.set(1.7, 0, 6.3); heros.scale.setScalar(HAUT); scene.add(heros); let perso = null;
  entier({ perso: o.joueur && o.joueur.perso || 'renard', couleur: o.joueur && o.joueur.couleur, tenue: o.joueur && o.joueur.tenue }, { ombres: false, calme: o.calme, maille: 2 }).then(p => { perso = p; p.allure(2.7 / HAUT); heros.add(p.objet, tache(0.75)); p.jouer('salue'); }).catch(() => { /* sans personnage, la ville reste */ });
  let but = null, file = [], bloque = 0; const repere = new T.Mesh(new T.RingGeometry(0.26, 0.36, 32), new T.MeshBasicMaterial({ color: '#ffcf4a', transparent: true, depthWrite: false })); repere.rotation.x = -PI / 2; repere.visible = false; scene.add(repere);
  const surPont = (x, z) => x > 5.3 && x < 8.2 && Math.abs(z) < 0.62, OBST = [[ROUTE.x, -0.05, 4.35, 2.75], [USINE.x - 0.25, USINE.z, 2.1, 1.35], [MARE.x, MARE.z, 1.75, 1.35], [-2.55, 7.6, 1.0, 0.6]];
  function libre(p) {      // ramène un point hors de l'eau, des murs et du vide ; vrai si le point a dû bouger
    let b = false; const a = Math.atan2(p.z, p.x), r = Math.hypot(p.x, p.z), R = bord(a) - 0.55; if (r > R) { p.x *= R / r; p.z *= R / r; b = true; }
    OBST.forEach(e => { const dx = (p.x - e[0]) / e[2], dz = (p.z - e[1]) / e[3], d = Math.hypot(dx, dz); if (d < 1) { const k = 1 / (d || 0.01); p.x = e[0] + (dx || 0.01) * e[2] * k; p.z = e[1] + dz * e[3] * k; b = true; } });
    if (!surPont(p.x, p.z)) { const x = rivX(p.z), d = p.x - x; if (Math.abs(d) < 1.05) { p.x = x + (d < 0 ? -1.05 : 1.05); b = true; } } return b;
  }
  function aller(x, z) {
    const p = V(x, 0, z); if (!surPont(x, z)) libre(p); const rive = q => q.x > rivX(q.z), h = heros.position; file = [];
    if (rive(p) !== rive(h) && !surPont(x, z)) { const g = V(5.1, 0, 0), d = V(8.35, 0, 0); file = rive(h) ? [d, g] : [g, d]; } file.push(p); but = file.shift(); bloque = 0;
    repere.position.set(p.x, 0.08, p.z); repere.visible = true; if (perso) perso.jouer('marche');
  }
  function marcheHeros(dt) {
    if (perso) perso.temps(dt); const h = heros.position;
    if (but) {
      const d = V(but.x - h.x, 0, but.z - h.z), l = d.length();
      if (l < 0.09) { but = file.shift() || null; if (!but) { repere.visible = false; if (perso) perso.jouer('saute'); } }
      else {
        const pas = Math.min(l, 2.7 * dt), q = h.clone().addScaledVector(d.normalize(), pas), avant = h.clone(); q.y = 0;
        if (libre(q) && l > 0.3) {      // un obstacle : on le longe du côté le plus court
          const e = OBST.map(k => [Math.hypot((q.x - k[0]) / k[2], (q.z - k[1]) / k[3]), k]).sort((a, b) => a[0] - b[0])[0][1], n = V((avant.x - e[0]) / (e[2] * e[2]), 0, (avant.z - e[1]) / (e[3] * e[3])).normalize(); let t = V(-n.z, 0, n.x);
          if (!bloque) heros.userData.sens = t.dot(d) >= 0 ? 1 : -1; bloque += dt; if (Math.hypot((q.x - e[0]) / e[2], (q.z - e[1]) / e[3]) < 1.1) { q.copy(avant).addScaledVector(t, heros.userData.sens * 2.7 * dt); libre(q); }
        }
        const v = V(q.x - avant.x, 0, q.z - avant.z); if (v.lengthSq() > 1e-7) { const a = Math.atan2(v.x, v.z); let e = a - heros.rotation.y; e = Math.atan2(Math.sin(e), Math.cos(e)); heros.rotation.y += e * Math.min(1, dt * 11); }
        h.x = q.x; h.z = q.z; if (bloque > 9) { but = null; file = []; repere.visible = false; if (perso) perso.jouer('attend'); }
      }
    }
    h.y = surPont(h.x, h.z) ? 0.1 + Math.sin(borne((h.x - 5.35) / 2.8, 0, 1) * PI) * 0.42 : 0.03;
  }

  /* ---------- La bulle de la mission suivante ---------- */
  const dessinBulle = document.createElement('canvas'); dessinBulle.width = dessinBulle.height = 192; const imgBulle = new T.CanvasTexture(dessinBulle); imgBulle.colorSpace = T.SRGBColorSpace;
  const bulle = new T.Sprite(new T.SpriteMaterial({ map: imgBulle, depthTest: false, transparent: true, toneMapped: false })); bulle.renderOrder = 9; bulle.center.set(0.5, 0.04); bulle.visible = false; scene.add(bulle);
  function ecrisBulle(n) { const c = dessinBulle.getContext('2d'); c.clearRect(0, 0, 192, 192); c.lineWidth = 11; c.strokeStyle = '#1d3a36'; c.fillStyle = '#ffcf4a'; c.lineJoin = 'round'; c.beginPath(); c.arc(96, 80, 68, PI * 0.68, PI * 0.32); c.lineTo(96, 184); c.closePath(); c.fill(); c.stroke(); c.fillStyle = '#1d3a36'; c.font = '800 92px "Baloo 2", system-ui, sans-serif'; c.textAlign = 'center'; c.textBaseline = 'middle'; c.fillText(String(n), 96, 86); imgBulle.needsUpdate = true; }

  /* ---------- La caméra ---------- */
  let pris = 0, ang = 0.18, vise = 0.18, haut = 0.56, vHaut = 0.56, dist = 40, foyer = null, tFoyer = 0, repos = 0, L = 0, H = 0, ratio = Math.min(devicePixelRatio || 1, 1.75); const centre = V(0, 0.4, 0), voulu = V(0, 0.4, 0);
  function cadrer(force) {
    const w = o.cadre.clientWidth, h = o.cadre.clientHeight, p = o.haut ? Math.min(o.haut(), h * 0.4) : 0; if (!w || !h || !force && w === L && h === H && p === pris) return; const taille = force || w !== L || h !== H; L = w; H = h; pris = p;
    cam.setViewOffset(w, h, 0, -p / 2, w, h); if (!taille) return;      // la ville se centre sous les panneaux du haut
    rendu.setPixelRatio(ratio); rendu.setSize(w, h, false); cam.aspect = w / h; cam.updateProjectionMatrix();
  }
  const recul = () => { const v = Math.tan(cam.fov * PI / 360); return Math.max((cam.aspect < 1 ? 9.4 : 11.2) / (v * cam.aspect), 7.6 / v * H / (H - pris)); };
  function placer(dt) {
    const k = o.calme ? 1 : Math.min(1, dt * 7), k2 = o.calme ? 1 : Math.min(1, dt * 2.6); ang += (vise - ang) * k; haut += (vHaut - haut) * k;
    if (foyer && (tFoyer -= dt) <= 0) foyer = null; voulu.set(0, 0.4, 0); let d = recul(); if (foyer) { const loin = foyer[2] < 0; voulu.set(foyer[0] * (loin ? 0.55 : 0.75), loin ? 1.6 : 0.6, foyer[2] * (loin ? 0.6 : 0.75)); d *= loin ? 0.78 : 0.64; }
    centre.lerp(voulu, k2); dist += (d - dist) * k2; const a = ang + (doigt || foyer || o.calme ? 0 : Math.sin(repos * 0.22) * 0.12);
    cam.position.set(centre.x + Math.sin(a) * Math.cos(haut) * dist, centre.y + Math.sin(haut) * dist, centre.z + Math.cos(a) * Math.cos(haut) * dist); cam.lookAt(centre);
  }

  /* ---------- Le doigt ---------- */
  let doigt = null; const rayon = new T.Raycaster(), plan = new T.Plane(V(0, 1, 0), -0.03), ecran = p => { const q = p.clone().project(cam), r = toile.getBoundingClientRect(); return { x: r.left + (q.x + 1) / 2 * r.width, y: r.top + (1 - q.y) / 2 * r.height }; };
  const bulleEcran = () => { const p = ecran(bulle.position); return { x: p.x, y: p.y - bulle.scale.y * 0.55 * pixels(bulle.position) }; }, pixels = p => H / (2 * Math.tan(cam.fov * PI / 360) * cam.position.distanceTo(p));
  const bas = ev => { if (ev.target !== o.zone || doigt) return; doigt = { id: ev.pointerId, x: ev.clientX, y: ev.clientY, a: vise, h: vHaut, loin: 0 }; try { o.zone.setPointerCapture(ev.pointerId); } catch (e) { /* rien */ } };
  const glisse = ev => { if (!doigt || ev.pointerId !== doigt.id) return; const dx = ev.clientX - doigt.x, dy = ev.clientY - doigt.y; doigt.loin = Math.max(doigt.loin, Math.hypot(dx, dy)); if (doigt.loin > 10) { vise = doigt.a - dx * 0.0075; vHaut = borne(doigt.h + dy * 0.004, 0.3, 1.1); foyer = null; } };
  const leve = ev => {
    if (!doigt || ev.pointerId !== doigt.id) return; const court = doigt.loin <= 10; doigt = null; if (!court || ev.type !== 'pointerup') return;
    if (bulle.visible) { const b = bulleEcran(); if (Math.hypot(ev.clientX - b.x, ev.clientY - b.y) < Math.max(34, bulle.scale.y * 0.5 * pixels(bulle.position))) { o.mission(); return; } }
    const h = ecran(heros.position.clone().setY(0.6)); if (perso && !but && Math.hypot(ev.clientX - h.x, ev.clientY - h.y) < 30) { perso.jouer('danse'); return; }
    const r = toile.getBoundingClientRect(), p = V(0, 0, 0); rayon.setFromCamera(new T.Vector2((ev.clientX - r.left) / r.width * 2 - 1, 1 - (ev.clientY - r.top) / r.height * 2), cam);
    if (rayon.ray.intersectPlane(plan, p) && Math.hypot(p.x, p.z) < 13) aller(p.x, p.z);
  };
  const ecoutes = [['pointerdown', bas], ['pointermove', glisse], ['pointerup', leve], ['pointercancel', leve]]; ecoutes.forEach(e => o.zone.addEventListener(e[0], e[1]));

  /* ---------- Le mouvement de la ville ---------- */
  let t = 0, but_ = { faits: [], n: 8 }; const x4 = new T.Matrix4(), q0 = new T.Quaternion(), P = V(0, 0, 0), E = V(1, 1, 1), couleurs = () => { eau.color.lerpColors(SALE, CLAIRE, lisse(etats.riviere || 0)); lit.userData.cascade.color.copy(eau.color); };
  function animer(dt) {
    t += dt; repos += dt; const m = o.calme ? 0 : 1;
    let change = false; Object.keys(LIEUX).forEach(k => { const c = but_.faits.includes(k) ? 1 : 0, a = etats[k] === undefined ? c : etats[k], pas = dt / 2.4; etats[k] = o.calme ? c : c > a ? Math.min(c, a + pas) : Math.max(c, a - pas); if (etats[k] !== c) change = true; });
    const tv = but_.faits.length / 8; vie.value += (0.14 + 0.86 * tv - vie.value) * (o.calme ? 1 : Math.min(1, dt * 1.6));
    choses.forEach(c => { const e = etats[c.quand], v = c.sens > 0 ? (e >= 1 ? 1 : rebond((e * 2.4 - c.retard) / 0.9)) : (e <= 0 ? 1 : 1 - lisse((e * 2.4 - c.retard) / 0.6)); if (v !== c.v) { c.v = v; c.g.visible = v > 0.01; c.g.scale.setScalar(Math.max(0.001, v) * (c.g.userData.taille || 1)); bouge = true; } });
    especes.forEach(s => { const e = etats.arbres; if (e === s.v) return; s.v = e; bouge = true; s.li.forEach((b, i) => { const v = Math.max(0.0001, (e >= 1 ? 1 : rebond((e * 2.4 - b.d) / 1.1)) * b.t); x4.compose(P.set(b.x, 0, b.z), q0.setFromAxisAngle(V(0, 1, 0), b.r), E.set(v, v, v)); s.m.setMatrixAt(i, x4); }); s.m.instanceMatrix.needsUpdate = true; });
    couleurs(); const claire = etats.riviere; ecumeM.opacity = 0.25 + 0.45 * claire;
    ecumes.forEach((e, i) => { e.u = (e.u + dt * m * (e.chute ? 0.5 : 0.045)) % 1; const p = e.chute ? chute(e.u) : COURS.getPoint(e.u), l = e.l * (e.chute ? 1 : Math.sin(e.u * PI)), w = e.chute ? e.d * 1.1 : e.d; if (e.chute) p.addScaledVector(cote, w).addScaledVector(dehors, 0.05); else { p.x += w * 0.9; p.y = 0.058; } x4.compose(p, q0.identity(), e.chute ? E.set(l * 0.5, l * 2.2, l * 0.5) : E.set(l * 0.4, 0.012, l * 1.7)); ecume.setMatrixAt(i, x4); }); ecume.instanceMatrix.needsUpdate = true;
    radeaux.forEach((r, i) => { r.position.y = 0.05 + Math.sin(t * 1.7 + i) * 0.03 * m; r.rotation.set(0, i + t * 0.2 * m, Math.sin(t * 1.3 + i) * 0.12 * m); });
    canards.forEach((c, i) => { const u = 0.45 + Math.sin(t * 0.16 * m) * 0.12 + (i ? -0.035 * i * (Math.cos(t * 0.16) >= 0 ? 1 : -1) : 0), p = COURS.getPoint(u), d = COURS.getTangent(u), s = Math.cos(t * 0.16 * m) >= 0 ? 1 : -1; c.position.set(p.x, 0.04 + Math.sin(t * 2.4 + i) * 0.015 * m, p.z); c.rotation.y = Math.atan2(d.x * s, d.z * s); });
    poissons.forEach(g => { const k = (t * m + g.userData.d) % 5.7, u = k / 1.1, f = g.userData.m; f.visible = u < 1; if (u < 1) { f.position.set(0, Math.sin(u * PI) * 0.85, (u - 0.5) * 1.3); f.rotation.x = (u - 0.5) * 2.4; } });
    const en = etats.energie; pales.forEach((p, i) => { p.rotation.z -= dt * m * en * (1.5 - i * 0.2); });
    fumee.visible = en < 0.98; if (fumee.visible) { for (let i = 0; i < NF; i++) { const u = (t * 0.16 * m + i / NF * 2 + (m ? 0 : 0.3)) % 1, c = i % 2, a = 0.22, cx = c ? -1.35 : -1.9, z = -0.35, X = USINE.x + cx * Math.cos(a) + z * Math.sin(a), Z = USINE.z - cx * Math.sin(a) + z * Math.cos(a), r = (0.16 + u * 0.62) * (1 - Math.pow(u, 5)) * (1 - en); x4.compose(P.set(X - u * u * 2.4, (c ? 2.7 : 3.2) + u * 3.1, Z + Math.sin(i * 3 + u * 4) * 0.25), q0.identity(), E.set(r, r * 0.92, r)); fumee.setMatrixAt(i, x4); } fumee.instanceMatrix.needsUpdate = true; }
    ligne.forEach(c => {
      if (!c.g.visible) return; const p = surRoute(c.a), tx = -Math.sin(c.a) * ROUTE.a, tz = Math.cos(c.a) * ROUTE.b, n = Math.hypot(tx, tz), d = V(tx / n, 0, tz / n);
      // on s'arrête pour laisser passer le personnage, et on garde ses distances
      const h = V(heros.position.x - p.x, 0, heros.position.z - p.z), av = h.dot(d), co = Math.abs(h.x * d.z - h.z * d.x); let stop = av > 0 && av < c.long / 2 + 1.1 && co < 0.85;
      ligne.forEach(z => { if (z === c || !z.g.visible) return; let e = (z.a - c.a) % (2 * PI); if (e < 0) e += 2 * PI; if (e * n < (c.long + z.long) / 2 + 0.35) stop = true; });
      c.v += ((stop ? 0 : c.v0) - c.v) * Math.min(1, dt * (stop ? 9 : 2)); c.a = (c.a + c.v * dt * m / n) % (2 * PI); const q = surRoute(c.a), k = c.cote || 0; c.g.position.set(q.x + d.z * k, 0.05, q.z - d.x * k); c.g.rotation.y = Math.atan2(-d.z, d.x);
    });
    pots.visible = etats.transport < 0.98; if (pots.visible) { let i = 0; ligne.filter(c => c.pot).forEach(c => { for (let k = 0; k < 2; k++, i++) { const u = (t * 0.8 * m + k * 0.5 + c.a * 0.3) % 1, r = (0.06 + u * 0.13) * (1 - u * u * u) * (1 - etats.transport), y = c.g.rotation.y; x4.compose(P.set(c.g.position.x - Math.cos(y) * (0.55 + u * 0.5), 0.17 + u * 0.3, c.g.position.z + Math.sin(y) * (0.55 + u * 0.5)), q0.identity(), E.set(r, r, r)); pots.setMatrixAt(i, x4); } }); pots.instanceMatrix.needsUpdate = true; }
    oiseaux.forEach((g, i) => { const a = t * 0.24 * m + i * 0.16 + (i > 2 ? 2.6 : 0.4), r = 7.2 + (i % 3) * 0.5; g.position.set(Math.cos(a) * r, 5.3 + Math.sin(t * 0.9 + i) * 0.25 * m + (i % 2) * 0.35, Math.sin(a) * r); g.rotation.y = -a; const b = Math.sin(t * 9 + i * 1.7) * 0.6 * m; g.userData.ailes[0].rotation.z = b; g.userData.ailes[1].rotation.z = -b; });
    papillons.forEach((g, i) => { const u = g.userData; g.position.set(u.x + Math.sin(t * 0.7 * m + i) * 0.9, 0.7 + Math.sin(t * 1.9 * m + i * 2) * 0.22, u.z + Math.cos(t * 0.53 * m + i) * 0.6); g.rotation.y = t * 0.5 * m + i; const b = 0.25 + Math.abs(Math.sin(t * 8 * m + i)) * 1.0; u.ailes[0].rotation.z = b; u.ailes[1].rotation.z = -b; });
    arc.visible = etats.vie > 0.02; arc.children.forEach(c => { c.material.opacity = 0.62 * lisse(etats.vie); });
    nuages.forEach((n, i) => { n.position.x = n.userData.x + Math.sin(t * 0.05 * m + i * 2) * 1.8; });
    if (bulle.visible) { const b = LIEUX[but_.suivante], h = 58 / pixels(bulle.position.set(b[0], b[1], b[2])); bulle.scale.set(h, h, 1); bulle.position.y += (m ? Math.abs(Math.sin(t * 2.4)) : 0) * h * 0.16;
      // toujours à l'écran et sous les panneaux, même quand l'île tourne
      cam.updateMatrixWorld(); const p = bulle.position.clone().project(cam), px = (p.x + 1) / 2 * L, py = (1 - p.y) / 2 * H, x = borne(px, 40, L - 40), y = borne(py, pris + 74, H - 12); if (x !== px || y !== py) bulle.position.copy(P.set(x / L * 2 - 1, 1 - y / H * 2, p.z).unproject(cam)); }
    if (repere.visible) { const s = 1 + Math.sin(t * 6) * 0.12 * m; repere.scale.set(s, s, 1); }
    marcheHeros(dt); if (bouge || change) { rendu.shadowMap.needsUpdate = true; bouge = false; }
  }

  /* ---------- La boucle, qui s'allège si l'appareil peine ---------- */
  let raf = 0, avant = 0, joue = false, lent = 0, comptes = 0; const mesure = { images: 0, ms: 0 };
  function boucle(n) {
    raf = requestAnimationFrame(boucle); const brut = n - avant, dt = borne(brut / 1000, 0, 0.05); avant = n; cadrer(); if (!L) return;
    placer(dt); animer(dt); rendu.render(scene, cam); mesure.images++; mesure.ms = brut;
    if (++comptes > 20 && brut < 400) { lent = lent * 0.95 + brut * 0.05; if (lent > 30 && comptes > 90 && ratio > 0.8) { ratio = Math.max(0.8, ratio * 0.8); comptes = 0; lent = 0; cadrer(true); } }
  }
  function marche(oui) { if (oui === joue) return; joue = oui; if (oui) { avant = performance.now(); raf = requestAnimationFrame(boucle); } else { cancelAnimationFrame(raf); doigt = null; } }
  // l'île présente le lieu du bon côté ; sur un écran étroit, elle tourne davantage
  function tourneVers(l) { let a = Math.atan2(l[0], l[2]); if (Math.abs(a) > PI / 2) a -= Math.sign(a) * PI; if (cam.aspect >= 1) a = 0.18 + a * 0.35; vise = Math.round((vise - a) / (2 * PI)) * 2 * PI + a; }
  toile.addEventListener('webglcontextlost', e => { e.preventDefault(); o.perdue(); });
  o.cadre.appendChild(toile); let premier = true;
  return {
    etat(e) {
      if (premier || o.calme) { Object.keys(LIEUX).forEach(k => { etats[k] = e.faits.includes(k) && k !== e.nouveau ? 1 : 0; }); if (premier) vie.value = 0.14 + 0.86 * (e.faits.length - (e.nouveau ? 1 : 0)) / 8; premier = false; }
      if (e.suivante && !e.nouveau && !foyer) tourneVers(LIEUX[e.suivante]);
      but_ = e; bulle.visible = !!e.suivante; if (e.suivante) ecrisBulle(e.numero);
      if (e.nouveau) { etats[e.nouveau] = 0; foyer = LIEUX[e.nouveau]; tFoyer = 4.2; tourneVers(foyer); vHaut = foyer[2] < 0 ? 0.74 : 0.56; if (perso) perso.jouer('danse'); }
    },
    marche, fermer() { marche(false); ecoutes.forEach(e => o.zone.removeEventListener(e[0], e[1])); toile.remove(); rendu.dispose(); rendu.forceContextLoss(); },
    pourEssai: { mesure, heros: () => heros.position.toArray(), marche: () => !!but, bulle: bulleEcran, ecran: (x, z) => ecran(V(x, 0.03, z)), infos: () => rendu.info.render, ratio: () => ratio, angle: () => vise, aller, depart: (x, z) => heros.position.set(x, 0, z) }
  };
}
