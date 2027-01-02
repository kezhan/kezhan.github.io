// Le grand safari — le monde en 3D : une piste en anneau qui traverse quatre milieux, la jeep, les animaux.
// Les modèles viennent de Blender (outils/*.py -> modeles/*.glb) ; le sol, lui, est calculé ici (une fonction de hauteur).
// Les animaux ont un squelette : la marche, la tête qui se tourne vers la jeep, la queue, les oreilles sont jouées ici, os par os.
import * as THREE from '../jeu-3d-chateau/lib/three-gltf.min.js';
import { MILIEUX, ANIMAUX } from './donnees.js';
import { cherche, repos, petiteImage } from './chargeur.js';
import { creeNature } from '../joueurs/nature3d.js';
import { creePas } from '../joueurs/pas3d.js';
import { creeBetes } from './betes.js';

export { THREE };
const V3 = THREE.Vector3, Q4 = THREE.Quaternion;
const TAU = Math.PI * 2;
export const RT = 48;                                   // le rayon de la piste
const EAU = -0.38;                                      // le niveau de l'eau
const borne = (x, a, b) => Math.max(a, Math.min(b, x));
const doux = t => { t = borne(t, 0, 1); return t * t * (3 - 2 * t); };
const mel = (a, b, t) => a + (b - a) * t;
const calme = matchMedia('(prefers-reduced-motion: reduce)').matches;
const N = creeNature(THREE, { calme });                 // ciel, brume, herbe, arbres, eau, air : voir ../joueurs/nature3d.js

// ------------------------------------------------------------------ hasard reproductible, bruit
function graine(s) { return () => { s |= 0; s = s + 0x6D2B79F5 | 0; let t = Math.imul(s ^ s >>> 15, 1 | s); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }; }
function h2(i, j) { let n = Math.imul(i, 374761393) + Math.imul(j, 668265263) | 0; n = Math.imul(n ^ n >>> 13, 1274126177); return ((n ^ n >>> 16) >>> 0) / 4294967296; }
function bruit(x, y) {
  const i = Math.floor(x), j = Math.floor(y), u = doux(x - i), v = doux(y - j);
  return mel(mel(h2(i, j), h2(i + 1, j), u), mel(h2(i, j + 1), h2(i + 1, j + 1), u), v);
}

// ------------------------------------------------------------------ la géographie
// Le milieu k est centré sur l'angle k × 90°. poids(angle) dit de combien on est dans chacun (les bords se fondent).
const P4 = [0, 0, 0, 0];
function poids(th, sortie = P4) {
  let s = 0;
  for (let k = 0; k < 4; k++) {
    let d = Math.abs(((th - k * Math.PI / 2) % TAU + TAU + Math.PI) % TAU - Math.PI);
    sortie[k] = doux((Math.PI / 4 + .1 - d) / .2); s += sortie[k];
  }
  for (let k = 0; k < 4; k++) sortie[k] /= s || 1;
  return sortie;
}
export function lieu(k, dr, s, sortie = new V3()) {          // un point d'un milieu : dr mètres hors de la piste, s mètres le long
  const th = k * Math.PI / 2 + s / RT, r = RT + dr;
  return sortie.set(r * Math.cos(th), 0, r * Math.sin(th));
}
// les points d'eau : la mare de la savane, le bras de rivière de la jungle, le trou du phoque, l'oasis
const MARES = [[0, 29, -1, 6.5, 1.5], [1, 14.3, 9.0, 5.5, 1.5], [2, 10.5, -5.5, 3.3, 1.4], [3, 22, -9, 5.5, 1.4]].map(([k, dr, s, R, p]) => { const c = lieu(k, dr, s); return { x: c.x, z: c.z, R, p, k }; });
const W = [0, 0, 0, 0];
export function hauteur(x, z) {
  const r = Math.hypot(x, z), th = Math.atan2(z, x), w = poids(th, W), d = r - RT, ad = Math.abs(d);
  const n1 = bruit(x * .045 + 20, z * .045 + 20), n2 = bruit(x * .14 + 7, z * .14 + 3);
  const bord = doux((r - 96) / 44), centre = doux((RT - 13 - r) / 24);
  const hs = .85 + (n1 - .5) * 1.8 + (n2 - .5) * .5 + bord * (.6 + n1 * 4.5) + centre * (4 + n1 * 7);
  const hj = 1.3 + (n1 - .5) * 2.4 + (n2 - .5) * .9 + bord * (5 + n1 * 8) + centre * (6 + n1 * 8);
  const hb = (n2 - .5) * .4 + .2 - doux((d - 23) / 9) * 3.2 + centre * (5 + n2 * 9) + doux((-d - 14) / 10) * n1 * 3;
  const dune = Math.sin(x * .105 + Math.sin(z * .06) * 2.2) * .5 + .5;
  const hd = dune * dune * 3.6 * doux((ad - 9) / 14) + .6 + (n1 - .5) * 1.4 + bord * (2 + dune * 7) + centre * (5 + dune * 6);
  let h = w[0] * hs + w[1] * hj + w[2] * hb + w[3] * hd;
  h *= doux((ad - 2.4) / 5.5);                               // la piste est plate
  // la clairière où vivent les animaux est presque plate : aucune bosse ne cache un animal couché (le caïman, la vipère, le phoque)
  const sa = Math.abs(((th + Math.PI / 4) % (Math.PI / 2) + Math.PI / 2) % (Math.PI / 2) - Math.PI / 4) * RT;
  h = mel(h, h * .3 + .12, doux((20 - sa) / 5) * doux((d + 1) / 3) * doux((24 - d) / 7));
  for (const m of MARES) { const q = Math.hypot(x - m.x, z - m.z); if (q < m.R * 1.5) h = mel(h, -m.p, doux(1.25 - q / m.R)); }
  return h;
}

// Chaque milieu a son sol, sa lumière et son heure : la savane en fin d'après-midi, la jungle sous les rais de lumière, la banquise au soleil rasant, le désert au matin.
// soleil : [azimut, hauteur] en radians ; l'azimut se compte depuis le regard (0 : en face de nous ; PI/2 : sur le côté).
const TEINTES = [
  { sol: ['#cbb070', '#bd9c5a', '#a9a058', '#94914e'], piste: '#bd8a5e', fond: '#6e5a34', hemi: ['#e8ecf6', '#b8a070'], soleil: '#ffd49a', force: [1.75, 3.5], az: [1.28, .43], brume: [26, 150], air: '#ffe2a4',
    heure: { haut: '#4b8fd6', bas: '#f4dcae', lueur: '#ffbc66', nuage: '#ffe9c8', ombre: '#c09a94', nuages: .46, relief: [[.062, '#a98a86'], [.03, '#9c8350']], eau: '#2f5a58', reflet: '#7a6a3a' } },
  { sol: ['#5a8240', '#66743c', '#4a783a', '#786844'], piste: '#8a6a4a', fond: '#3a4a2a', hemi: ['#e4f4e0', '#6a8458'], soleil: '#fff0c0', force: [1.75, 2.8], az: [.95, .95], brume: [16, 112], air: '#f4ffd0',
    heure: { haut: '#6fb4d8', bas: '#b4d2b0', lueur: '#e6ecb4', nuage: '#f8fff0', ombre: '#a8c0b0', nuages: .5, relief: [[.2, '#6f9a78'], [.11, '#4a7a50']], eau: '#2c5444', reflet: '#2f5a34' } },
  { sol: ['#f0f5fb', '#dfeaf5', '#f8fbff', '#cfdfee'], piste: '#c4d6e6', fond: '#7ab0cc', hemi: ['#e8f0ff', '#c4d6ea'], soleil: '#ffe6cc', force: [2.1, 2.5], az: [1.15, .36], brume: [34, 165], air: '#ffffff',
    heure: { haut: '#4f94d4', bas: '#e6e4ee', lueur: '#ffd2ae', nuage: '#ffffff', ombre: '#b4bcd6', nuages: .42, relief: [[.05, '#a8bcd8'], [.022, '#c4d6ea']], eau: '#0f4a68', reflet: '#a8c4d8' } },
  { sol: ['#e4b87c', '#dba868', '#ecc68c', '#d29a5c'], piste: '#c4946a', fond: '#a07848', hemi: ['#eef0f8', '#d8b080'], soleil: '#ffe6bc', force: [1.65, 3.2], az: [1.75, .58], brume: [34, 160], air: '#ffe0b0',
    heure: { haut: '#2f78cc', bas: '#f8deb0', lueur: '#ffd890', nuage: '#fff6e6', ombre: '#d8bca0', nuages: .2, relief: [[.075, '#c89a80'], [.036, '#c88c54']], eau: '#1f6470', reflet: '#8a7a3c' } }
].map(t => ({ ...t, solC: t.sol.map(c => new THREE.Color(c)), pisteC: new THREE.Color(t.piste), fondC: new THREE.Color(t.fond), soleilC: new THREE.Color(t.soleil), hemiC: t.hemi.map(c => new THREE.Color(c)) }));

// ------------------------------------------------------------------ le rendu
export const M = {
  pret: false, rendu: null, scene: null, cam: null, toile: null,
  betes: {}, jeep: null, niveau: 0, ips: 0,
  theta: 0, lieuIci: 0, enRoute: false, perdu: false, surArrivee: null, surImage: null, surPerte: null, surRetour: null,
  releve: null                                            // un relevé vu du ciel (releves.js) : il prend l'appareil et la lumière, et les animaux vivants se cachent
};
let soleil, hemi, halo;
const airs = {};                                         // poussière, insectes, neige, pluie, rais : chacun dans son milieu
const ombreurs = [], groupes = [0, 1, 2, 3].map(() => new THREE.Group()), herbes = [0, 1, 2, 3].map(() => new THREE.Group());      // les herbes à part : elles ne cachent personne, et la caméra ne les évite pas
const matDecor = N.habille(new THREE.MeshLambertMaterial({ vertexColors: true }));
const B = creeBetes(THREE, N, { calme });                 // la peau, les yeux et les poils des animaux : voir betes.js
const matSol = N.habille(new THREE.MeshLambertMaterial({ vertexColors: true }), { grain: true, sorte: true });

export function creeRendu(toile) {
  M.toile = toile;
  const r = M.rendu = new THREE.WebGLRenderer({ canvas: toile, antialias: true, powerPreference: 'high-performance' });
  r.setPixelRatio(Math.min(window.devicePixelRatio || 1, 1.75));
  r.shadowMap.enabled = true; r.shadowMap.type = THREE.PCFShadowMap;
  r.toneMapping = THREE.NeutralToneMapping; r.toneMappingExposure = 1.12;      // les couleurs restent franches, les blancs ne brûlent pas
  M.scene = new THREE.Scene();
  M.scene.fog = new THREE.Fog(0xf2dba4, 26, 150);      // sa couleur vient du ciel (nature3d.js) ; ses distances, de chaque milieu
  M.cam = new THREE.PerspectiveCamera(46, 1, .5, 420);
  hemi = new THREE.HemisphereLight(0xffffff, 0x998866, 1.5); M.scene.add(hemi);
  soleil = new THREE.DirectionalLight(0xffffff, 2.4); soleil.castShadow = true;
  soleil.shadow.mapSize.set(1024, 1024); soleil.shadow.bias = -.0008; soleil.shadow.normalBias = .06; soleil.shadow.autoUpdate = false;      // l'ombre se refait une image sur deux : c'est invisible, et deux fois moins de travail
  const c = soleil.shadow.camera; c.left = c.bottom = -29; c.right = c.top = 29; c.near = 1; c.far = 170; c.updateProjectionMatrix();
  M.scene.add(soleil, soleil.target);
  taille();
  window.addEventListener('resize', taille);
  // la carte graphique peut lâcher (onglet longtemps caché, mémoire…) : on s'arrête proprement ; three.js recharge tout à son retour
  toile.addEventListener('webglcontextlost', ev => { ev.preventDefault(); M.perdu = true; marche(false); M.surPerte && M.surPerte(); });
  toile.addEventListener('webglcontextrestored', () => { M.perdu = false; qualite(M.niveau); M.surRetour && M.surRetour(); });
}
export function taille() {
  const w = window.innerWidth, h = window.innerHeight, a = w / h;
  M.rendu.setSize(w, h, false);
  M.cam.aspect = a;
  // en hauteur (tablette debout, téléphone) on ouvre davantage l'angle, pour voir autant de paysage sur les côtés
  M.cam.fov = borne(2 * Math.atan(Math.tan(THREE.MathUtils.degToRad(31)) / a) * 180 / Math.PI, 44, a < .6 ? 84 : 74);
  M.cam.updateProjectionMatrix();
  vue.dyMis = 9; affut.fait = false;
}

// ------------------------------------------------------------------ le sol, la piste, l'eau, le ciel
const solR = [0, 9, 17, 24, 30, 34, 37, 39.5, 41.5, 43, 44.5, 45.6, 46.6, 49.4, 50.4, 51.5, 53, 54.5, 56, 58, 60, 62, 64, 66, 68, 70, 72.5, 75, 78, 82, 86, 91, 97, 104, 112, 121, 132, 145, 160];
const solNA = 168; let solPos = null;
/** La hauteur du sol tel qu'on le voit, facette par facette : les pieds des animaux s'y posent sans s'y enfoncer. */
export function solVu(x, z) {
  const r = Math.hypot(x, z); let a = Math.atan2(z, x) / TAU * solNA; if (a < 0) a += solNA; let i = 0; while (i < solR.length - 2 && solR[i + 1] < r) i++; const j0 = Math.min(solNA - 1, Math.floor(a));
  const dans = (I, j) => { const L1 = solNA + 1, A = I * L1 + j, B_ = A + L1, C = B_ + 1, D = A + 1, T = (I + j) & 1 ? [[A, D, B_], [D, C, B_]] : [[A, C, B_], [A, D, C]];
    for (const [p, q, s] of T) { const px = solPos[p * 3], pz = solPos[p * 3 + 2], ux = solPos[q * 3] - px, uz = solPos[q * 3 + 2] - pz, vx = solPos[s * 3] - px, vz = solPos[s * 3 + 2] - pz, n = ux * vz - vx * uz; if (Math.abs(n) < 1e-9) continue; const e = ((x - px) * vz - vx * (z - pz)) / n, f = (ux * (z - pz) - (x - px) * uz) / n; if (e >= -1e-4 && f >= -1e-4 && e + f <= 1.0001) return solPos[p * 3 + 1] * (1 - e - f) + solPos[q * 3 + 1] * e + solPos[s * 3 + 1] * f; }
    return null; };
  for (const I of [i, i + 1]) if (I < solR.length - 1) { const y = dans(I, j0); if (y !== null) return y; }      // une corde passe un peu en dedans du cercle : l'anneau d'à côté, au besoin
  return hauteur(x, z);
}
function fabriqueSol() {
  const R = solR, NA = solNA, pos = [], col = [], k = new THREE.Color(), c2 = new THREE.Color(), w = [0, 0, 0, 0];
  const pt = (i, j) => { const a = TAU * j / NA, r = R[i]; const x = r * Math.cos(a), z = r * Math.sin(a); return [x, hauteur(x, z), z]; };
  const coul = (x, y, z, alea) => {
    poids(Math.atan2(z, x), w); k.setRGB(0, 0, 0);
    const n = bruit(x * .09, z * .09), n3 = bruit(x * .05 + 40, z * .05 + 11), n4 = bruit(x * .028 + 3, z * .028 + 70);
    for (let m = 0; m < 4; m++) {
      if (!w[m]) continue;
      const T = TEINTES[m]; c2.copy(T.solC[0]).lerp(T.solC[1], doux(n * 1.6 - .3)).lerp(T.solC[2], doux(n3 * 2.2 - .7) * .5).lerp(T.solC[3], doux(n4 * 2.4 - 1.05) * .55).multiplyScalar(.965 + alea * .07);
      if (y < EAU + .25) c2.lerp(T.fondC, doux((EAU + .25 - y) / .7));                 // les berges et le fond
      if (m === 2 && y > 2.5) c2.lerp(T.solC[3], .6);
      if (m === 3) c2.lerp(T.solC[3], doux(y / 6) * .5);
      k.r += c2.r * w[m]; k.g += c2.g * w[m]; k.b += c2.b * w[m];
    }
    return k;
  };
  const sorte = [];
  for (let i = 0; i < R.length; i++) for (let j = 0; j <= NA; j++) {
    const q = pt(i, j % NA), k3 = coul(q[0], q[1], q[2], h2(i, j % NA)); pos.push(...q); col.push(k3.r, k3.g, k3.b); sorte.push(w[3], q[1] > EAU ? w[2] : 0, w[1]);
  }
  solPos = pos; const ix = [], L1 = NA + 1;
  for (let i = 0; i < R.length - 1; i++) for (let j = 0; j < NA; j++) {
    const a = i * L1 + j, b = a + L1, c = b + 1, d = a + 1;
    if ((i + j) & 1) ix.push(a, d, b, d, c, b); else ix.push(a, c, b, a, d, c);
  }
  const g = new THREE.BufferGeometry();
  g.setAttribute('position', new THREE.Float32BufferAttribute(pos, 3));
  g.setAttribute('color', new THREE.Float32BufferAttribute(col, 3)); g.setAttribute('sorte', new THREE.Float32BufferAttribute(sorte, 3));
  g.setIndex(ix); g.computeVertexNormals();
  { const n = g.attributes.normal; for (let i = 0; i < R.length; i++) { const a = i * L1, b = a + NA, x = n.getX(a) + n.getX(b), y = n.getY(a) + n.getY(b), z = n.getZ(a) + n.getZ(b), l = Math.hypot(x, y, z); n.setXYZ(a, x / l, y / l, z / l); n.setXYZ(b, x / l, y / l, z / l); } }      // la couture du tour
  const sol = new THREE.Mesh(g, matSol); sol.receiveShadow = true; sol.name = 'sol';
  M.scene.add(sol);

  // la piste : un ruban posé sur le sol, avec ses deux ornières
  const NP = 240, L = [-2.5, -1.5, -.9, 0, .9, 1.5, 2.5], T = [.0, .45, .0, .25, .0, .45, .0];
  const pp = [], pc = [], pi = [];
  for (let j = 0; j <= NP; j++) {
    const a = TAU * j / NP; poids(a, w);
    k.setRGB(0, 0, 0); for (let m = 0; m < 4; m++) { k.r += TEINTES[m].pisteC.r * w[m]; k.g += TEINTES[m].pisteC.g * w[m]; k.b += TEINTES[m].pisteC.b * w[m]; }
    for (let i = 0; i < L.length; i++) {
      const r = RT + L[i]; pp.push(r * Math.cos(a), i === 0 || i === 6 ? -.02 : .05, r * Math.sin(a));
      const f = 1 - T[i] * .32 + (h2(j, i) - .5) * .06; pc.push(k.r * f, k.g * f, k.b * f);
    }
    if (j < NP) for (let i = 0; i < L.length - 1; i++) { const o = j * 7 + i; pi.push(o, o + 7, o + 1, o + 1, o + 7, o + 8); }
  }
  const gp = new THREE.BufferGeometry();
  gp.setAttribute('position', new THREE.Float32BufferAttribute(pp, 3)); gp.setAttribute('color', new THREE.Float32BufferAttribute(pc, 3)); gp.setIndex(pi);
  gp.computeVertexNormals();
  const piste = new THREE.Mesh(gp, N.habille(new THREE.MeshLambertMaterial({ vertexColors: true }), { grain: true })); piste.receiveShadow = true;
  M.scene.add(piste);

  // l'eau : la mare, le bras de rivière, l'oasis, et la mer autour de la banquise ; la profondeur vient du sol, les bords sont doux
  const fond = (x, z) => EAU - hauteur(x, z);
  for (const m of MARES) if (m.k !== 2) { const c = new THREE.RingGeometry(.01, m.R * 1.4, 44, 10).rotateX(-Math.PI / 2).translate(m.x, 0, m.z), e = N.eau(c, fond, { vague: .7 }); e.position.y = EAU; groupes[m.k].add(e); e.raycast = () => {}; }
  const mer = N.eau(new THREE.RingGeometry(RT + 6, 172, 70, 26, Math.PI * .72, Math.PI * .56).rotateX(-Math.PI / 2), fond, { vague: 1.3 }); mer.position.y = EAU; mer.raycast = () => {}; groupes[2].add(mer);

  M.scene.add(N.ciel(380));
  // l'air de chaque milieu
  for (const [n, o] of Object.entries({ poussiere: N.air('poussiere'), insectes: N.air('insectes', { base: .3 }), pollen: N.air('pollen'), lucioles: N.air('lucioles', { n: 22 }), neige: N.air('neige'), pluie: N.pluie() })) { airs[n] = o; M.scene.add(o); }
  const al = graine(8), rs = []; for (let i = 0; i < 14; i++) { const p = lieu(1, 6 + al() * 26, (i + al() - 7) * 3.6); rs.push({ x: p.x, y: hauteur(p.x, p.z), z: p.z, l: .7 + al() * 1.5, h: 17 + al() * 6 }); }
  airs.rais = N.rais(rs, { force: .15 }); M.scene.add(airs.rais);
  const vols = N.oiseaux(9, { R: 46, haut: 24 }); lieu(0, 58, 6, vols.position); vols.name = 'vol'; groupes[0].add(vols);

  // le halo qui montre un animal quand on aide l'enfant
  halo = new THREE.Mesh(new THREE.RingGeometry(.82, 1, 40).rotateX(-Math.PI / 2), new THREE.MeshBasicMaterial({ color: 0xffe14a, transparent: true, opacity: .9, depthWrite: false, fog: false, toneMapped: false }));
  halo.visible = false; halo.renderOrder = 3; M.scene.add(halo);
}

// ------------------------------------------------------------------ le décor semé (instances)
/** Un bloc de glace : une boule taillée par des plans, comme une vraie cassure. Blanc dessus, bleu profond au ras de l'eau et dans les creux. */
function bloc(g, haut, plat) {
  const al = graine(g), P = []; for (let i = 0; i < 11; i++) { const a = al() * TAU, y = al() * 1.1 - .25, n = new V3(Math.cos(a), y, Math.sin(a)).normalize(); P.push([n, .62 + al() * .4]); }
  P.push([new V3((al() - .5) * .3, 1, (al() - .5) * .3).normalize(), plat]);
  const q = new THREE.IcosahedronGeometry(1, 3), p = q.attributes.position, v = new V3(), c = new Float32Array(p.count * 3), a = new THREE.Color('#ffffff'), b = new THREE.Color('#6fb2d6'), k = new THREE.Color();
  for (let i = 0; i < p.count; i++) { v.fromBufferAttribute(p, i).normalize(); let r = 1.25; for (const [n, d] of P) { const e = v.dot(n); if (e > .05) r = Math.min(r, d / e); } v.multiplyScalar(r); p.setXYZ(i, v.x * 2.6, v.y * haut + haut * .18, v.z * 2.1); }
  q.computeVertexNormals(); const n = q.attributes.normal;
  for (let i = 0; i < p.count; i += 3) { const y = (p.getY(i) + p.getY(i + 1) + p.getY(i + 2)) / 3 / haut, t = borne(y * .9 + .25 + n.getY(i) * .35, 0, 1); k.copy(b).lerp(a, t); for (let j = 0; j < 3; j++) c.set([k.r, k.g, k.b], (i + j) * 3); }
  q.setAttribute('color', new THREE.BufferAttribute(c, 3)); return q;
}
function seme(pieces) {
  const al = graine(21), o = new THREE.Object3D(), k = new THREE.Color();
  const libre = (dr, s, gros, haut) => {
    if (Math.abs(dr) < (gros ? 6.5 : 3.6)) return false;                       // pas sur la piste
    if (gros && dr > 0 && dr < 30 && Math.abs(s) < 17) return false;           // la clairière des animaux reste dégagée
    if (dr > 0 && dr < 15 && Math.abs(s) < 11 && gros === 0 && haut) return false;  // ni un buisson devant les animaux
    if (dr < 0 && dr > -26 && Math.abs(s) < (gros ? 15 : 10)) return false;    // et le point de vue de l'appareil photo aussi
    return true;
  };
  const pl = N.plantes, glace = [bloc(3, 3.4, .72), bloc(8, 5.2, .9), bloc(5, 1.0, .6)], rocher = pieces.rocher.geometry;
  //    milieu, pièce, nombre, [dr min, dr max], [échelle], teintes, gros ?, dans l'eau ?
  const PLAN = [
    [0, pl.acacia(1), 8, [-34, 62], [.85, 1.35], ['#ffffff', '#f4ecd0', '#e8f0c8'], 1],
    [0, pl.acacia(5), 8, [-34, 70], [.7, 1.2], ['#ffffff', '#f4e8c0'], 1],
    [0, pl.buisson({ c: '#9aa050', cas: 2, r: .95, n: 26, t: .75 }), 34, [-26, 60], [.7, 1.6], ['#ffffff', '#f0dca8', '#d8e0a0'], 0],
    [0, pieces.termitiere.geometry, 6, [-20, 36], [.8, 1.3], ['#ffffff'], 1],
    [0, rocher, 9, [-24, 44], [.6, 1.5], ['#e8d8b8', '#d8c8a8'], 1],
    [1, pl.feuillu({ g: 12, haut: 13, r: 3.6, contreforts: 5, boules: 6, n: 20, t: 2.3, lianes: 5, c: '#4a8a34' }), 16, [-36, 62], [.8, 1.25], ['#ffffff', '#e8ffd8', '#d0e8b8'], 1],
    [1, pl.feuillu({ g: 31, haut: 10, r: 3, boules: 5, n: 18, t: 2, lianes: 3, c: '#3a7a3a' }), 16, [-36, 58], [.8, 1.3], ['#ffffff', '#f0ffd0', '#c8e8c0'], 1],
    [1, pl.palmier({ haut: 7, c: '#5a9a3c' }), 15, [-30, 48], [.8, 1.25], ['#ffffff', '#e8ffd8'], 1],
    [1, pl.fougereArbre({}), 12, [-24, 38], [.8, 1.2], ['#ffffff', '#e0ffd0'], 1],
    [1, pl.grandesFeuilles({}), 90, [-22, 40], [.7, 1.6], ['#ffffff', '#e8ffc8', '#c8f0c8'], 0],
    [1, pl.fougere({}), 190, [-22, 38], [.7, 1.5], ['#ffffff', '#e0ffc8', '#c8e8b8'], 0],
    [1, rocher, 7, [-20, 36], [.5, 1.1], ['#a8b890', '#98a888'], 1],
    [2, glace[0], 9, [30, 90], [1.2, 2.6], ['#ffffff', '#eef6ff'], 1, 1],
    [2, glace[1], 7, [40, 96], [1.2, 2.8], ['#ffffff', '#f4faff'], 1, 1],
    [2, glace[0], 6, [-40, -20], [.7, 1.2], ['#ffffff'], 1],
    [2, glace[2], 34, [-22, 26], [.2, .55], ['#ffffff', '#eef6ff', '#e0f0ff'], 0],
    [2, glace[2], 26, [24, 60], [.5, 1.5], ['#ffffff', '#eef6ff'], 0, 1],
    [3, pl.palmier({ g: 3, haut: 6.2, penche: .35, n: 16, long: 2.5, c: '#7a9444', bois: '#9a7850', dattes: 1 }), 7, [-30, 44], [.8, 1.15], ['#ffffff', '#f8f0d0'], 1],
    [3, pl.buisson({ g: 5, c: '#8f9458', cas: 2, r: .7, n: 20, t: .6 }), 36, [-22, 46], [.7, 1.5], ['#ffffff', '#f0e0b0', '#e0d8a0'], 0],
    [3, rocher, 14, [-26, 50], [.5, 1.7], ['#f0c890', '#e8b878', '#d8a868'], 1]
  ];
  for (const [m, geo, n, drs, ech, teintes, gros, mer] of PLAN) {
    const L = [], pose = (x, z, y, e, rot) => L.push({ x, y, z, e, r: rot, c: teintes[Math.floor(al() * teintes.length)] });
    let essais = 0;
    if (m === 3 && n === 7) {                              // l'oasis : des palmiers dattiers autour de l'eau
      const ma = MARES[3];
      for (let i = 0; i < 6; i++) { const a = i * 1.05 + .4, x = ma.x + Math.cos(a) * (ma.R + 1.6), z = ma.z + Math.sin(a) * (ma.R + 1.6); pose(x, z, hauteur(x, z) - .1, .8 + al() * .4, al() * TAU); }
    }
    const veut = L.length + n;
    while (L.length < veut && essais++ < 4000) {
      const dr = mel(drs[0], drs[1], al()), s = (al() - .5) * 2 * RT * Math.PI / 4 * (1 + Math.max(0, dr) / RT) * .98;
      if (!libre(dr, s, gros, m !== 2)) continue;
      const p = lieu(m, dr, s * RT / (RT + dr)), y = hauteur(p.x, p.z);
      if (mer ? y > EAU - .6 : y < EAU + .12) continue;
      if (ANIMAUX.some(a => a.milieu === m && Math.hypot(a.dr - dr, a.s - s) < (a.tour ? a.tour[0] : 1.5) + (gros ? 3 : 1.6))) continue;
      pose(p.x, p.z, mer ? EAU : y - (gros ? .12 : .03), mel(ech[0], ech[1], al()), al() * TAU);
    }
    if (geo.attributes.souple) { (gros ? groupes : herbes)[m].add(N.seme(geo, L, { ombre: !!gros || m === 0, allege: !gros, nom: gros ? 'arbre' : 'feuilles' })); continue; }
    const im = new THREE.InstancedMesh(geo, matDecor, L.length); im.name = 'bloc';
    L.forEach((p, i) => { o.position.set(p.x, p.y, p.z); o.rotation.set(0, p.r, 0); o.scale.setScalar(p.e); o.updateMatrix(); im.setMatrixAt(i, o.matrix); im.setColorAt(i, k.set(p.c)); });
    im.castShadow = !!gros && !mer; im.receiveShadow = true; im.computeBoundingSphere(); groupes[m].add(im);
  }
  semeHerbes(al);
  // qui peut porter une ombre dans la clairière : seulement les arbres et les blocs assez près de la jeep (voir « le soleil suit la jeep »). Chaque lot garde ses places d'origine ; ceux qui portent une ombre sont rangés en tête, et l'ombre ne dessine que ceux-là
  { const mt = new THREE.Matrix4(); for (const g of groupes) for (const im of g.children) if (im.isInstancedMesh && im.castShadow) {
    const pts = []; let e = 0; for (let i = 0; i < im.count; i++) { im.getMatrixAt(i, mt); pts.push(mt.elements[12], mt.elements[14]); e = Math.max(e, Math.hypot(mt.elements[4], mt.elements[5], mt.elements[6])); } im.geometry.computeBoundingBox();
    const o = { im, pts, h: im.geometry.boundingBox.max.y * e + 1, n: im.count, tous: im.count, M0: im.instanceMatrix.array.slice(), C0: im.instanceColor ? im.instanceColor.array.slice() : null, ordre: Array.from({ length: im.count }, (x, i) => i), porte: new Uint8Array(im.count) };
    im.onBeforeShadow = () => { im.count = o.n; }; im.onAfterShadow = () => { im.count = o.tous; }; ombreurs.push(o); } }
  for (const g of [...groupes, ...herbes]) M.scene.add(g);
}
/** Les herbes, par milliers : hautes et dorées dans la savane, rases et vertes dans la jungle, rares et dures dans le désert. Plus basses là où vivent les animaux. */
function semeHerbes(al) {
  const petits = ANIMAUX.filter(a => a.serpent || a.bas || a.couche || a.ech > 2);
  const LOTS = [
    [0, { brins: 6, haut: .66, large: .042, ecart: .36, penche: .5, c: ['#b8a468', '#f6e4a8'], g: 3 }, 3800, [-20, 26], 1, ['#ffffff', '#ffe8b8', '#e8e0a0', '#f8d8a0']],
    [0, { brins: 7, haut: 1.05, large: .055, ecart: .45, penche: .5, c: ['#a8985a', '#f8e6b0'], g: 9 }, 1700, [6, 62], 2, ['#ffffff', '#ffe4b0', '#e4dc98']],
    [1, { brins: 6, haut: .34, large: .04, ecart: .4, c: ['#4a7a38', '#9ad060'], g: 5, penche: .8 }, 2400, [-18, 30], 1, ['#ffffff', '#e0ffb8', '#c0e0a0']],
    [3, { brins: 8, haut: .6, large: .018, ecart: .16, c: ['#8a7a40', '#dcc684'], g: 7, penche: .6 }, 240, [-18, 40], 3, ['#ffffff', '#f0e0a8']]
  ];
  for (const [m, forme, n, drs, sorte, teintes] of LOTS) {
    const L = []; let essais = 0;
    while (L.length < n && essais++ < n * 8) {
      const dr = mel(drs[0], drs[1], al()), s = (al() - .5) * 2 * RT * Math.PI / 4 * (1 + Math.max(0, dr) / RT); if (Math.abs(dr) < 2.7 + al() * .7) continue;
      const p = lieu(m, dr, s * RT / (RT + dr)), touffe = bruit(p.x * .16 + 9, p.z * .16 + 4); if (al() > doux((touffe - (sorte === 3 ? .55 : .3)) * 3.2)) continue;
      const y = hauteur(p.x, p.z); if (y < EAU + .06) continue;
      if (petits.some(a => a.milieu === m && Math.hypot(a.dr - dr, a.s - s) < (a.tour ? a.tour[0] : 1.2) + .5)) continue;
      const clair = Math.abs(s) < 15 && dr > -14 && dr < 21, e = (sorte === 2 && clair ? .55 : clair && dr > 0 ? .72 : 1) * (.7 + al() * .6);
      L.push({ loin: sorte !== 3 && (sorte === 2 || Math.abs(dr) > 7 && Math.hypot(dr + 10, s) > 16), x: p.x, y: y - .02, z: p.z, e, r: al() * TAU, c: teintes[Math.floor(al() * teintes.length)] });
    }
    // de loin (l'appareil se tient en dedans de la piste, à l'affût), un brin n'est qu'un trait : un triangle suffit. Au bord de la piste, tous restent entiers.
    const loin = L.filter(p => p.loin), pres = L.filter(p => !p.loin); if (loin.length) herbes[m].add(N.seme(N.plantes.herbe({ ...forme, large: forme.large * .85, loin: true }), loin, { allege: true, nom: 'herbe' })); if (pres.length) herbes[m].add(N.seme(N.plantes.herbe(forme), pres, { allege: true, nom: 'herbe' }));
  }
}

// ------------------------------------------------------------------ les animaux
const qa = new Q4(), qb = new Q4(), eu = new THREE.Euler(), va = new V3(), vb = new V3();
const BROUTE = { zebre: -.72, dromadaire: -.5, girafe: -.12, renard: -.45, fennec: -.45, ours: -.35, jaguar: -.3 };      // jusqu'où la tête descend, à chaque os du cou
const dansPeu = new THREE.Matrix4(), HAUT_ = new V3(0, 1, 0);
const PAS = .37, APPUI = .62;                            // l'ouverture du pas (radians), la part du temps où un pied reste posé
class Bete {
  constructor(def, gltf) {
    this.def = def; this.id = def.id;
    this.g = new THREE.Group(); this.g.name = def.id;
    const racine = gltf.scene;
    racine.updateMatrixWorld(true);
    this.os = {};
    racine.traverse(o => {
      if (o.isSkinnedMesh) { o.castShadow = true; o.receiveShadow = false; o.frustumCulled = false; this.peau = o; }
      if (o.isBone) {
        const p = new Q4(); o.parent.getWorldQuaternion(p);
        this.os[o.name] = { o, repos: o.quaternion.clone(), p, pi: p.clone().invert(), y0: o.position.y };
      }
    });
    this.vif = B.habille(def.id, this.peau, Object.fromEntries(Object.entries(this.os).map(([n, b]) => [n, b.o])), racine);      // ses yeux, sa peau, ses poils
    this.noms = Object.keys(this.os);
    this.arm = this.peau.parent; this.armY = this.arm.position.y;
    this.cou = this.noms.filter(n => /^cou\d/.test(n)).sort();
    this.queue = this.noms.filter(n => /^queue\d/.test(n)).sort();
    this.trompe = this.noms.filter(n => /^trompe\d/.test(n)).sort();
    this.anneaux = this.noms.filter(n => /^c\d/.test(n)).sort();
    this.g.add(racine);
    this.g.scale.setScalar(def.ech);
    racine.updateMatrixWorld(true); const b = new THREE.Box3().setFromObject(this.peau);
    this.haut = (b.max.y - Math.min(0, b.min.y)) * def.ech; this.long = (b.max.x - b.min.x) * def.ech;
    this.rayon = Math.max(this.haut, this.long * .6) * .5;
    // sa place : le centre de son petit circuit, la tangente et la normale à la piste à cet endroit
    this.c = lieu(def.milieu, def.dr, def.s);
    const th = Math.atan2(this.c.z, this.c.x);
    this.N = new V3(Math.cos(th), 0, Math.sin(th)); this.T = new V3(-Math.sin(th), 0, Math.cos(th));
    if (def.tour) this.ovale = [def.tour[0], def.tour[1] * (def.bas ? 1.7 : 1.3)];           // des virages assez larges pour un corps long
    this.phi = h2(def.id.length, def.id.charCodeAt(0)) * TAU; this.pas = 0; this.allure = 0; this.veut = 1;
    this.chrono = 3 + h2(def.id.charCodeAt(1), 3) * 5; this.t0 = h2(def.id.charCodeAt(0), 9) * 50;
    this.regard = 0; this.saut = 0; this.cap = 0; this.geste = 0; this.baisse = 0; this.tangue = 0; this.penche = 0;
    this.cligne = 2 + h2(def.id.charCodeAt(1), 5) * 4; this.paup = 0; this.coup = 1; this.mire = { x: 0, y: 0, bx: 0, by: 0, t: 0 }; this.leve = 0; this.guet = { quoi: 'guette', t: 4, a: 0, but: 0, tourne: 0, dort: 0, arc: 0 };
    // les pieds : l'allure des quadrupèdes va arrière gauche, avant gauche, arrière droite, avant droite ; chez le singe, c'est l'avant opposé qui suit ; chez la girafe et le dromadaire, les deux pattes d'un même côté vont presque ensemble
    const dec = def.id === 'capucin' ? .25 : def.id === 'girafe' || def.id === 'dromadaire' ? -.14 : -.25; this.bond = 0; this.duree = 1;
    if (this.os.haut_arG) { this.L = this.os.haut_arG.o.getWorldPosition(va).y; this.pieds = creePas(THREE, this.g, this.peau, { decale: (av, dr) => dr * .5 + av * dec, appui: APPUI, ecarte: !!def.bas, roule: /zebre|girafe/.test(def.id) ? av => (av ? 1.25 : .8) * (def.id === 'girafe' ? .7 : 1) : def.id.startsWith('ele') ? av => av ? .75 : .3 : av => av ? .8 : .5, souple: /zebre|girafe|dromadaire/.test(def.id) ? 1 : def.bas || /^our|^ele/.test(def.id) ? .3 : .55 }); this.g.rotation.order = 'YZX';; }
    if (def.couche) { this.g.rotation.order = 'YZX'; const y = n => this.os[n].o.getWorldPosition(new THREE.Vector3()), B = y('bassin'), D = y('dos'), P = y('poitrine'); this.dosA = B.distanceTo(D) / D.distanceTo(P); }
    this.place(0);
    groupes[def.milieu].add(this.g);
  }
  tourne(nom, rx, ry, rz) {          // tourne un os autour des axes du modèle (x vers l'avant, y vers le haut, z vers la droite)
    const b = this.os[nom]; if (!b) return;
    qa.setFromEuler(eu.set(rx, ry, rz, 'YZX'));
    b.o.quaternion.copy(b.pi).multiply(qa).multiply(b.p).multiply(b.repos);
  }
  lieuA(phi, r) { const [a, b] = this.ovale, s = Math.sin(phi), c = Math.cos(phi); return r.set(this.c.x + this.T.x * a * c + this.N.x * b * s, 0, this.c.z + this.T.z * a * c + this.N.z * b * s); }
  capA(phi) { const [a, b] = this.ovale, s = Math.sin(phi), c = Math.cos(phi); return Math.atan2(this.T.z * a * s - this.N.z * b * c, -this.T.x * a * s + this.N.x * b * c); }
  /** De combien il avance sur son ovale en un mètre de marche : un animal long ralentit dans les virages serrés, sinon ses pattes ne suivraient pas. */
  tournant(phi) { const [a, b] = this.ovale, h = Math.hypot(a * Math.sin(phi), b * Math.cos(phi)); return 1 / (h * (1 + .45 * this.long * a * b / (h * h * h))); }
  bientot(t) {                       // où sera le corps dans t secondes : c'est là que le pied ira se poser
    let phi = this.phi; for (let i = 0; i < 4; i++) phi += this.v * t / 4 * this.tournant(phi);
    return dansPeu.compose(this.lieuA(phi, vb).setY(this.g.position.y), qb.setFromEuler(eu.set(this.penche, this.capA(phi), this.tangue, 'YZX')), this.g.scale);
  }
  place(dt) {
    const d = this.def, g = this.g;
    if (d.tour) {
      const lent = d.vit * (calme ? .6 : 1), v = lent * this.allure; this.v = v;
      this.phi += v * dt * this.tournant(this.phi);
      // un pas complet dure le temps que le corps passe au-dessus d'un pied posé, divisé par la part du temps où il est posé
      if (this.pieds) { this.duree = 2 * this.L * Math.sin(d.bas ? .28 : PAS * (d.id === 'fennec' || d.id === 'capucin' ? .65 : .85)) / (APPUI * lent); this.pas += TAU * dt / this.duree * Math.min(1, this.allure * 8); } else this.pas += v * dt / (d.pas * d.ech || 1) * 2.4;
      this.lieuA(this.phi, g.position); g.position.y = solVu(g.position.x, g.position.z); this.cap = this.capA(this.phi);
    } else {
      this.cap = Math.atan2(this.N.z, -this.N.x) + (d.perche ? .5 : .9);      // tourné vers la piste, un peu de profil
      g.position.set(this.c.x, solVu(this.c.x, this.c.z), this.c.z); if (d.couche) this.rampe(dt);
      if (d.perche) g.position.y += 2.12 - .04;
    }
    g.rotation.y = this.cap;
    if ((d.tour && !d.serpent) || d.couche) {        // sur une pente, le corps s'incline avec le sol : personne ne marche le ventre dans l'herbe
      const c = Math.cos(this.cap), s = Math.sin(this.cap), p = g.position, l = this.long * (d.bas ? .13 : .3), w = this.long * (d.bas ? .06 : d.couche ? .1 : .18), av = d.bas ? this.long * .08 : 0, k = dt ? Math.min(1, dt * 4) : 1, y = (a, b) => solVu(p.x + c * a + s * b, p.z - s * a + c * b);
      const y1 = y(av + l, 0), y2 = y(av - l, 0), y3 = y(av, w), y4 = y(av, -w); this.tangue += (borne(Math.atan2(y1 - y2, 2 * l), -.3, .3) - this.tangue) * k; this.penche += (borne(Math.atan2(y4 - y3, 2 * w), -.3, .3) - this.penche) * k; g.rotation.z = this.tangue; g.rotation.x = this.penche; p.y = p.y * .4 + (y1 + y2 + y3 + y4) * .15; if (av) p.y = (y1 + y2 + y3 + y4) / 4 - Math.sin(this.tangue) * av;
    }
    this.bond = 0; if (this.saut > 0) { this.saut = Math.max(0, this.saut - dt * 2.2); this.bond = Math.sin(this.saut * Math.PI) * .35 * Math.min(2, this.haut); g.position.y += this.bond; }
  }
  /** Le phoque annelé sur la glace : il somnole, se redresse pour guetter, avance un peu en chenille (le dos s'arque, le ventre glisse, les deux nageoires ensemble), en rond autour de sa place. */
  rampe(dt) {
    const G = this.guet, R = .75, vers = (n, b, v) => { G[n] = (G[n] || 0) + (b - (G[n] || 0)) * Math.min(1, dt * v); }; G.t -= dt; const pris = this.fige > 0;
    if (pris && G.quoi !== 'guette') { G.quoi = 'guette'; G.t = 3; } if (calme && G.quoi === 'avance') { G.quoi = 'guette'; G.t = 5; }
    if (G.t < 0 && !pris) { const x = Math.random(); if (G.quoi === 'guette') { G.quoi = calme ? 'dort' : x < .5 ? 'avance' : 'dort'; G.t = G.quoi === 'avance' ? 3 + Math.floor(Math.random() * 3) * 1.1 : 6 + Math.random() * 5; } else { G.quoi = 'guette'; G.t = 5 + Math.random() * 4; } G.vu = 0; }
    vers('haut', G.quoi === 'guette' ? 1 : G.quoi === 'avance' ? .45 : 0, 2.2); vers('dort', G.quoi === 'dort' ? 1 : 0, G.quoi === 'dort' ? .9 : 5); vers('elan', G.quoi === 'avance' ? 1 : 0, 3);
    G.vu = (G.vu || 0) - dt; if (G.vu < 0) { G.vu = 1.1 + Math.random() * 1.6; G.but = pris ? 0 : (Math.random() - .5) * 1.7; } vers('cote', G.quoi === 'guette' ? G.but : 0, 2.6);      // il regarde d'un côté, s'arrête, puis de l'autre
    G.a = ((G.a || 0) + dt / 1.1 * Math.min(1, G.elan * 3)) % 1; const u = G.a * TAU; G.arc = (.5 - .5 * Math.cos(u)) * G.elan; G.rame = Math.sin(u) * G.elan;
    this.v = Math.max(0, Math.sin(u - Math.PI * .9)) * .95 * G.elan; G.tour_ = (G.tour_ || 0) + this.v * dt / R; const c0 = this.cap, c = c0 + G.tour_, g = this.g;      // l'arc se referme : l'avant glisse
    g.position.x += R * (Math.sin(c) - Math.sin(c0)); g.position.z += R * (Math.cos(c) - Math.cos(c0)); g.position.y = solVu(g.position.x, g.position.z); this.cap = c;
  }
  anime(dt, t, oeil) {
    const d = this.def; t += this.t0; this.vif.vu(this.haut / Math.max(1, M.cam.position.distanceTo(this.g.position)));
    // marcher un moment, s'arrêter pour regarder, repartir
    this.chrono -= dt;
    if (this.chrono < 0) { this.veut = this.veut ? 0 : 1; this.chrono = this.veut ? 6 + Math.random() * 6 : 3 + Math.random() * 4; }
    if (this.fige > 0) { this.fige -= dt; this.veut = 0; this.chrono = Math.max(this.chrono, .5); }
    this.allure += (this.veut - this.allure) * Math.min(1, dt * 2.5);
    this.place(dt);
    const m = this.allure, ph = this.pas;
    // les pattes (deux os par patte). L'allure des quadrupèdes : arrière gauche, avant gauche, arrière droite, avant droite ; chez les singes, c'est l'avant opposé qui suit ;
    // chez la girafe et le dromadaire, les deux pattes d'un même côté vont presque ensemble.
    if (this.os.haut_arG) {
      this.tourne('dos', Math.sin(ph) * .025 * m, Math.sin(ph) * .03 * m, 0);
      this.arm.position.y = this.armY - this.pieds.pose(dt, { ph: ph / TAU, T: this.duree, m, devant: s => this.bientot(s), sol: (x, z) => solVu(x, z) + this.bond });
    }
    // il respire, plus vite quand il est petit
    const dort = this.guet.dort; this.vif.souffle((Math.sin(t * (this.haut > 2 ? 1.3 : 2.4) * (1 - dort * .45)) * .5 + .5) * this.haut / d.ech * (calme ? .008 : .016 + .008 * dort));
    // il cligne des yeux, à son rythme, et son regard se pose ici puis là
    this.cligne -= dt; if (this.cligne < 0) { this.cligne = Math.random() < .2 ? .35 : 2 + Math.random() * 5; this.paup = 1; }
    this.paup = Math.max(0, this.paup - dt / (this.haut > 2 ? .34 : .2)); if (!d.serpent) this.vif.paupiere(Math.max(Math.sin(this.paup * Math.PI), dort));
    const o = this.mire; o.t -= dt; if (o.t < 0) { o.t = .7 + Math.random() * 2.4; o.bx = (Math.random() - .5) * .34; o.by = (Math.random() - .5) * .14; } o.x += (o.bx - o.x) * Math.min(1, dt * 14); o.y += (o.by - o.y) * Math.min(1, dt * 14); this.vif.regard(o.x, o.y);
    // à l'arrêt : il broute, il secoue la tête, il écoute
    if (m < .15 && this.veut === 0 && !(this.fige > 0) && !calme) { if (!this.geste) this.geste = BROUTE[d.id] && Math.random() < .65 ? 1 : 2; } else this.geste = 0;
    this.baisse += ((this.geste === 1 ? BROUTE[d.id] : 0) - this.baisse) * Math.min(1, dt * 1.8);
    const secoue = this.geste === 2 ? Math.max(0, Math.sin(t * .9) - .8) * 5 * Math.sin(t * 17) * .16 : 0;
    // la tête et le cou se tournent vers la jeep quand elle est là
    va.copy(oeil); this.g.worldToLocal(va);
    let vise = Math.atan2(-va.z, va.x); if (Math.abs(vise) > 2.0 || va.length() * d.ech > 45) vise = 0;
    vise = borne(vise, -1.15, 1.15) * (1 - m * .6) + Math.sin(t * .5) * .12;
    this.regard += (vise - this.regard) * Math.min(1, dt * 1.6);
    const nc = this.cou.length, part = this.regard / (nc + 1.4), hoche = Math.sin(2 * ph - 1) * .05 * m + Math.sin(t * .9) * .025;
    this.cou.forEach((n, i) => this.tourne(n, 0, part * (d.serpent ? 0 : 1), hoche * .4 + this.baisse));
    if (!d.serpent) this.tourne('tete', Math.sin(t * .7) * .04 + secoue, part * 1.4 + secoue, hoche + this.baisse * .35 + (this.baisse < -.1 ? Math.sin(t * 5) * .04 : 0));
    // la queue se balance
    const qb_ = this.queue.length;
    this.queue.forEach((n, i) => this.tourne(n, 0, Math.sin(t * (d.id === 'lion' || d.id === 'jaguar' ? 1.4 : 2.2) - i * .8) * (.12 + .1 * i / qb_) + Math.sin(ph - i * .6) * .08 * m, Math.sin(t * .8 - i) * .04));
    // les oreilles, la trompe, les ailes, les nageoires
    if (this.os.oreilleG) {
      if (d.id.startsWith('ele')) {        // de grands éventails : quelques battements, une pause, jamais tout à fait ensemble ; elles s'ouvrent quand il s'arrête pour écouter
        const e = (doux(Math.sin(t * .37) * 1.6 + .5)) * (calme ? .35 : 1), bat = x => .12 + .10 * (1 - m) + (Math.sin(t * 2.6 + x) * .5 + .5) * .42 * e;
        this.tourne('oreilleG', Math.sin(t * 2.6 - .9) * .06 * e, bat(0), 0); this.tourne('oreilleD', -Math.sin(t * 2.6 - .6) * .06 * e, -bat(.35), 0);
      } else {                             // chacune écoute de son côté
        const o1 = Math.max(0, Math.sin(t * 1.9) - .75) * 2, o2 = Math.max(0, Math.sin(t * 1.37 + 2) - .75) * 2; this.tourne('oreilleG', 0, o1 * .8, -o1 * .22); this.tourne('oreilleD', 0, -o2 * .8, -o2 * .22);
      }
    }
    if (this.trompe.length) {              // la trompe : elle se balance au pas ; à l'arrêt, elle se lève pour sentir l'air, ou se replie vers la bouche
      this.leve += ((m < .2 && !calme ? Math.max(0, Math.sin(t * .42)) : 0) - this.leve) * Math.min(1, dt * 1.6); const bou = Math.sin(t * .21) < -.1, L = this.leve;
      this.trompe.forEach((n, i) => this.tourne(n, 0, Math.sin(t * .9 - i * .6) * .10 + Math.sin(ph - i * .5) * .05 * m, Math.sin(t * .7 - i * .9) * .07 * (i + 1) / 2 + Math.sin(2 * ph - i * .8) * .035 * m + L * (bou ? [.42, .30, -.75, -1.25] : [.30, .42, .55, .42])[i]));
    }
    if (this.os.aileG) { const k = Math.max(0, Math.sin(t * .8) - .82) * 5 * Math.abs(Math.sin(t * 14)); this.tourne('aileG', -k, 0, 0); this.tourne('aileD', k, 0, 0); this.tourne('bassin', 0, 0, Math.sin(t * 1.7) * .05); }
    if (this.os.nageoireG) {
      const G = this.guet, a = G.arc, r = G.dort, k = G.rame; this.tourne('nageoireG', .10 * k, 0, k * .35); this.tourne('nageoireD', -.10 * k, 0, k * .35);
      const l = a * .29, q = -Math.asin(borne(this.dosA * Math.sin(l), -.6, .6));      // le dos s'arque, mais la poitrine et la queue restent sur la glace
      this.tourne('bassin', 0, 0, l); this.tourne('dos', 0, G.cote * .25, q - l + G.haut * .02); this.tourne('poitrine', 0, G.cote * .2, -q + G.haut * .12);
      this.tourne('cou1', 0, G.cote * .5, .10 + G.haut * .30 - r * .42 + a * .10 + Math.sin(t * .8) * .03); this.tourne('tete', Math.sin(t * .6) * .05 * (1 - r), G.cote * .55 + part * .5 * (1 - r), -G.haut * .22 - r * .16 - a * .06);
      this.tourne('queue1', 0, Math.sin(t * 1.1) * .10 * (1 - r), -l - Math.max(0, Math.sin(t * .5) - .7) * .5);
    }
    // le serpent ondule de la queue à la tête
    if (d.serpent) {
      const L = this.anneaux.concat(this.cou);
      const k = 10 / L.length, de = 1.05 * k;      // plus il a d'os, moins chacun plie : la même onde, en plus rond
      L.forEach((n, i) => this.tourne(n, 0, Math.sin(t * 2.2 - i * de) * .5 * k * (i < L.length - 1 ? 1 : .5), 0));
      this.tourne('bassin', 0, Math.sin(t * 2.2 + de) * .5 * k, 0);
      this.tourne('tete', 0, -Math.sin(t * 2.2 - L.length * de) * .35, 0);
    }
  }
  centre(sortie) { return sortie.copy(this.g.position).setY(this.g.position.y + this.haut * (this.def.bas || this.def.couche || this.def.serpent ? .5 : .55)); }
}

// ------------------------------------------------------------------ la jeep, la caméra
const jeep = { g: new THREE.Group(), roues: [], sens: 1, de: 0, a: 0, T: 0, t: 0, vit: 0, cahot: 0 };
const vue = { pos: new V3(), cible: new V3(), bp: new V3(), bc: new V3(), lacet: 0, hausse: 0, blacet: 0, bhausse: 0, zoom: null, dy: 0, dyMis: 0, bouge: true };
export const ARRET = -4.4;                                 // la jeep s'arrête un peu avant le milieu de la clairière, pour ne rien cacher
function surPiste(th, dr, y, sortie) { const r = RT + dr; return sortie.set(r * Math.cos(th), y, r * Math.sin(th)); }
function placeJeep() {
  const th = M.theta; surPiste(th, 0, .47, jeep.g.position);
  jeep.g.rotation.y = -th - (jeep.sens > 0 ? Math.PI / 2 : -Math.PI / 2);
  jeep.g.rotation.z = Math.sin(jeep.cahot * 1.7) * .012 * jeep.vit; jeep.g.position.y += Math.abs(Math.sin(jeep.cahot)) * .03 * jeep.vit;
}
export function allerA(k, direct) {
  const but = k * Math.PI / 2 + ARRET / RT;
  let d = ((but - M.theta) % TAU + TAU + Math.PI) % TAU - Math.PI;
  if (Math.abs(d) < .01) { M.lieuIci = k; M.surArrivee && M.surArrivee(k, false); return; }
  if (Math.abs(Math.abs(d) - Math.PI) < .02) d = Math.PI;      // à l'opposé : on fait le tour par l'avant
  jeep.de = M.theta; jeep.a = d; jeep.t = 0; jeep.but = k;
  jeep.T = direct ? .001 : calme || M.vite ? 1.0 : 3.2 + 2.6 * Math.abs(d) / (Math.PI / 2);
  jeep.sens = d > 0 ? 1 : -1; M.enRoute = true; vue.zoom = null;
  vue.blacet = vue.bhausse = 0;
}
function avance(dt) {
  if (!M.enRoute) { jeep.vit += (0 - jeep.vit) * Math.min(1, dt * 4); return; }
  jeep.t += dt; const u = Math.min(1, jeep.t / jeep.T), e = u * u * (3 - 2 * u);
  const avant = M.theta; M.theta = jeep.de + jeep.a * e;
  const v = Math.abs(M.theta - avant) * RT / Math.max(dt, .001);
  jeep.vit += (Math.min(1, v / 9) - jeep.vit) * Math.min(1, dt * 5); jeep.cahot += dt * 9 * jeep.vit;
  for (const r of jeep.roues) r.rotation.z -= v * dt / .42;
  if (u >= 1) { if (jeep.T < .01) vue.saut = true; M.enRoute = false; M.theta = ((M.theta % TAU) + TAU) % TAU; M.lieuIci = jeep.but; M.surArrivee && M.surArrivee(jeep.but, true); }
}
const _s = new THREE.Vector3(), _q = new THREE.Vector3();
function devant(b, v) {                                         // b est-il entre l'appareil et la vedette v ?
  _s.copy(v.g.position).sub(M.cam.position); const L = _s.length(); _s.divideScalar(L || 1);
  const t = _q.copy(b.g.position).sub(M.cam.position).dot(_s);
  if (t > L + 1) return false;
  if (t < 7 && _q.distanceTo(_s.clone().multiplyScalar(t)) < 7) return true;      // ni collé à l'objectif
  return _q.addScaledVector(_s, -t).length() < b.rayon * 1.3 + v.rayon + 1.2;
}
// La zone libre de l'écran : la bande entre la consigne (en haut) et les boutons (en bas), en fractions de la hauteur.
// Le paysage se cadre dedans : l'animal dont on parle n'est jamais sous un bouton.
const zone = { h: .12, b: .88, vh: .12, vb: .88 };
export function zoneLibre(haut, bas) { haut = borne(haut, 0, .6); bas = borne(bas, haut + .25, 1); if (Math.abs(haut - zone.vh) + Math.abs(bas - zone.vb) > .004) { zone.vh = haut; zone.vb = bas; affut.fait = false; } }
// L'affût : d'où l'appareil regarde la clairière. Le recul est le plus petit qui montre toute la clairière (et la jeep)
// dans la largeur de l'écran et dans la hauteur de la zone libre : les animaux sont aussi grands que possible.
const affut = { fait: false, R: 12, H: 5.5, tang: 0 };
const rayon = new THREE.Raycaster(), vc = new V3();
const ANGLES = [[.62, .78], [.25, .97], [.88, .47], [-.2, .98], [.98, .15]];   // (vers l'avant, vers la piste) : de trois quarts face d'abord
function calculeAffut() {
  const v = THREE.MathUtils.degToRad(M.cam.fov), tv = Math.tan(v / 2), th = tv * M.cam.aspect, F = zone.vb - zone.vh;
  // du pied du plus proche à la tête de la girafe (ou un peu de ciel, quand on regarde de haut)
  const bande = (R, H) => [-Math.atan(H / (R + 4.6)), Math.max(Math.atan((6.3 - H) / (R + 20)), -.07)];
  let R = Math.max(9.3 / th - 6.5, 13.2 / th - 18, 6.9 / th, 7), H = 0, bh = [0, 0];
  for (let i = 0; i < 40; i++) {
    H = 3.4 + R * .17; bh = bande(R, H);
    if (Math.tan((bh[1] - bh[0]) / 2) <= tv * F * .96) break;
    R += .5;
  }
  // sur un écran en hauteur il reste de la place : l'appareil monte, la clairière s'étale de haut en bas au lieu de laisser l'écran vide
  const veut = Math.min(2 * Math.atan(tv * F * .8), .62);
  for (let i = 0; i < 30 && bh[1] - bh[0] < veut; i++) { H += .4; bh = bande(R, H); }
  affut.R = R; affut.H = H; affut.tang = Math.tan((bh[0] + bh[1]) / 2); affut.fait = true;
}
function cadre(dt, direct) {
  if (M.releve) { M.releve.cadre(dt); vue.bouge = false; return; }
  const th = M.theta, k = M.lieuIci;
  if (!affut.fait) calculeAffut();
  const F = zone.vb - zone.vh;
  if (vue.zoom && !M.enRoute) {                                // on s'approche d'un animal (la vedette d'une question)
    const b = M.betes[vue.zoom]; b.centre(vue.bc); b.fige = Math.max(b.fige || 0, .4);
    const tv = Math.tan(THREE.MathUtils.degToRad(M.cam.fov / 2));
    const dist = Math.max(b.haut * .66 / (tv * F * .8), b.long * .56 / (tv * M.cam.aspect * .8), 4.5);
    // de trois quarts face, du côté de la piste : on voit sa tête, et le paysage derrière lui
    va.set(Math.cos(b.cap), 0, -Math.sin(b.cap)); vb.set(Math.sin(b.cap), 0, Math.cos(b.cap));
    if (vb.dot(b.N) > 0) vb.negate();
    const pose = ([f, l]) => { vue.bp.copy(vue.bc).addScaledVector(va, dist * f).addScaledVector(vb, dist * l); vue.bp.y = Math.max(hauteur(vue.bp.x, vue.bp.z) + 1.3, vue.bc.y + dist * .16); };
    const cle = vue.zoom + ' ' + innerWidth + ' ' + innerHeight + ' ' + k;
    if (vue.zcle !== cle) {                                    // une fois par gros plan : si un arbre ou la jeep bouche la vue, on tourne un peu autour de l'animal
      vue.zcle = cle; vue.zk = ANGLES[0];
      const obstacles = [M.jeep, ...groupes[b.def.milieu].children.filter(o => o.isInstancedMesh || o.isMesh)];
      for (const a of ANGLES) {
        pose(a); vc.copy(vue.bc).sub(vue.bp); const d = vc.length();
        rayon.set(vue.bp, vc.divideScalar(d)); rayon.far = d - b.rayon * .5;
        if (!rayon.intersectObjects(obstacles, true).length) { vue.zk = a; break; }
      }
    }
    pose(vue.zk);
  } else if (M.enRoute) {                                      // en route : derrière la jeep, un peu vers l'intérieur
    const s = jeep.sens;
    surPiste(th - s * 12.5 / RT, -3.2, 5.2, vue.bp); surPiste(th + s * 9 / RT, 5, 1.2, vue.bc);
  } else {                                                     // à l'affût : de l'intérieur de l'anneau, on regarde la clairière
    const c = k * Math.PI / 2;
    surPiste(c, -affut.R, affut.H, vue.bp);
    surPiste(c, 10, 0, va).sub(vue.bp); va.y = 0; va.normalize();   // le regard tourne autour de l'appareil quand le doigt glisse
    const ca = Math.cos(vue.lacet), sa = Math.sin(vue.lacet);
    vue.bc.set(vue.bp.x + (va.x * ca - va.z * sa) * 20, affut.H + (affut.tang + vue.hausse * .7) * 20, vue.bp.z + (va.x * sa + va.z * ca) * 20);
  }
  vue.lacet += (vue.blacet - vue.lacet) * Math.min(1, dt * 8); vue.hausse += (vue.bhausse - vue.hausse) * Math.min(1, dt * 8);
  if (vue.saut) { direct = true; vue.saut = false; }
  const f = direct ? 1 : Math.min(1, dt * (M.enRoute ? 2.6 : 2.2));
  vue.pos.lerp(vue.bp, f); vue.cible.lerp(vue.bc, f);
  const sol = hauteur(vue.pos.x, vue.pos.z) + 1.2; if (vue.pos.y < sol) vue.pos.y = sol;
  M.cam.position.copy(vue.pos); M.cam.lookAt(vue.cible);
  // le centre de l'image glisse au milieu de la zone libre (en route, on reste au milieu de l'écran)
  const veut = M.enRoute ? 0 : (zone.vh + zone.vb) / 2 - .5;
  vue.dy += (veut - vue.dy) * (direct ? 1 : Math.min(1, dt * 4));
  if (Math.abs(vue.dy - vue.dyMis) > .0008) { vue.dyMis = vue.dy; const w = window.innerWidth, h = window.innerHeight; M.cam.setViewOffset(w, h, 0, -vue.dy * h, w, h); }
  vue.bouge = vue.pos.distanceToSquared(vue.bp) + vue.cible.distanceToSquared(vue.bc) > .0004 || Math.abs(veut - vue.dy) > .001;
}
export function regarde(dx, dy) { vue.blacet = borne(vue.blacet + dx, -.6, .6); vue.bhausse = borne(vue.bhausse + dy, -.25, .4); }
export function zoomSur(id) { vue.zoom = id && M.betes[id] ? id : null; if (!id) { vue.blacet = vue.bhausse = 0; } }

// l'ambiance suit le chemin : ciel, brume, lumière, neige
const proche = [true, false, false, false]; let liste = [];
const amb = { c4: new THREE.Color(), c5: new THREE.Color(), c6: new THREE.Color(), w: [0, 0, 0, 0], averse: 0 };
const dirSoleil = new V3();
function ambiance() {
  const w = poids(M.theta, amb.w); let f0 = 0, f1 = 0, az = 0, ht = 0, b0 = 0, b1 = 0; const L = [];
  for (const c of [amb.c4, amb.c5, amb.c6]) c.setRGB(0, 0, 0);
  const plus = (c, s, k) => { c.r += s.r * k; c.g += s.g * k; c.b += s.b * k; };
  for (let m = 0; m < 4; m++) {
    const T = TEINTES[m], k = w[m]; if (!k) continue;
    L.push([T.heure, k]); plus(amb.c4, T.soleilC, k); plus(amb.c5, T.hemiC[0], k); plus(amb.c6, T.hemiC[1], k);
    f0 += T.force[0] * k; f1 += T.force[1] * k; az += T.az[0] * k; ht += T.az[1] * k; b0 += T.brume[0] * k; b1 += T.brume[1] * k;
  }
  N.heure(L);
  // une averse passe de temps en temps sur la jungle : il y pleut souvent
  const av = amb.averse = w[1] * doux((Math.sin(temps * .085 - 1.9) - .55) / .2) * (calme ? 0 : 1);
  dirSoleil.set(Math.cos(M.theta + az) * Math.cos(ht), Math.sin(ht), Math.sin(M.theta + az) * Math.cos(ht)); N.U.nSoleil.value.copy(dirSoleil);
  soleil.color.copy(amb.c4); hemi.color.copy(amb.c5); hemi.groundColor.copy(amb.c6);
  hemi.intensity = f0; soleil.intensity = f1 * (1 - av * .55);
  M.scene.fog.near = b0; M.scene.fog.far = b1 * (1 - av * .3);
  airs.poussiere.userData.force(w[0] * .8 + w[3] * .7); airs.insectes.userData.force(w[0] * .7); airs.pollen.userData.force(w[1] * (1 - av)); airs.lucioles.userData.force(w[1] * .7); airs.neige.userData.force(w[2]); airs.pluie.userData.force(av); airs.rais.userData.force(w[1] * (1 - av * .8));
  // on ne dessine que les milieux proches
  for (let m = 0; m < 4; m++) {
    const d = Math.abs(((M.theta - m * Math.PI / 2) % TAU + TAU + Math.PI) % TAU - Math.PI);
    groupes[m].visible = d < 1.75; proche[m] = herbes[m].visible = d < 1.0;
  }
  const vedette = vue.zoom && !M.enRoute ? M.betes[vue.zoom] : null;   // pendant un gros plan, personne ne passe devant la vedette
  for (const b of liste) b.g.visible = proche[b.def.milieu] && !(vedette && b !== vedette && devant(b, vedette));
  // le soleil suit la jeep : l'ombre couvre la clairière
  surPiste(M.theta, 8, 0, soleil.target.position);
  soleil.position.copy(soleil.target.position).addScaledVector(dirSoleil, 74);
  // l'ombre ne couvre qu'un carré de 29 m de côté autour de ce point, vu du soleil : un arbre qui, vu du soleil, reste hors de ce carré (son pied et sa cime, plus 7 m de branches) n'est pas redessiné pour elle
  { const t = soleil.target.position, d = dirSoleil, c = Math.hypot(d.x, d.z) || 1, ax = d.z / c, az = -d.x / c, bx = -d.y * d.x / c, by = c, bz = -d.y * d.z / c, B = 36;
    for (const o of ombreurs) { const { im, pts, h, porte, ordre } = o; let n = 0, range = true;
      for (let i = 0; i < o.tous; i++) { const dx = pts[i * 2] - t.x, dz = pts[i * 2 + 1] - t.z, u = dx * ax + dz * az, v0 = dx * bx + dz * bz - 6 * by, v1 = v0 + (h + 6) * by; n += porte[i] = M.releve || Math.abs(u) < B && Math.min(v0, v1) < B && Math.max(v0, v1) > -B ? 1 : 0; }
      for (let k = 0; k < o.tous; k++) if (porte[ordre[k]] !== (k < n ? 1 : 0)) { range = false; break; }
      if (!range) { ordre.sort((a, b) => porte[b] - porte[a] || a - b); const A = im.instanceMatrix.array, C = im.instanceColor && im.instanceColor.array; ordre.forEach((a, k) => { A.set(o.M0.subarray(a * 16, a * 16 + 16), k * 16); if (C) C.set(o.C0.subarray(a * 3, a * 3 + 3), k * 3); }); im.instanceMatrix.needsUpdate = true; if (C) im.instanceColor.needsUpdate = true; }
      o.n = n; im.castShadow = n > 0; } }
  if (M.releve) lumiereReleve(M.releve);
}
// Pendant un relevé : pas de brume (on voit de haut), pas d'herbes ni de bêtes vivantes, et au besoin une autre heure.
function lumiereReleve(R) {
  M.scene.fog.near = 900; M.scene.fog.far = 1000;
  for (const a of Object.values(airs)) a.visible = false;
  for (let m = 0; m < 4; m++) { herbes[m].visible = false; groupes[m].visible = m === R.k; }
  for (const o of groupes[R.k].children) { if (o.name === 'bloc') o.visible = !R.sansBlocs; if (o.name === 'vol') o.visible = false; }
  for (const b of liste) b.g.visible = R.garde === b.id;
  const l = R.lumiere; if (!l) return;
  if (l.az) { dirSoleil.set(Math.cos(l.az[0]) * Math.cos(l.az[1]), Math.sin(l.az[1]), Math.sin(l.az[0]) * Math.cos(l.az[1])); N.U.nSoleil.value.copy(dirSoleil); soleil.position.copy(soleil.target.position).addScaledVector(dirSoleil, 74); }
  if (l.force) { hemi.intensity = l.force[0]; soleil.intensity = l.force[1]; } if (l.teinte) { soleil.color.set(l.teinte); hemi.color.set(l.teinte); }
}
/** Ouvre un relevé (voir releves.js), ou le ferme avec null : le paysage redevient comme avant. */
export function releve(R) {
  const avant = M.releve; M.releve = R; M.jeep.visible = !R; halo.visible = false;
  for (const a of Object.values(airs)) a.visible = true;
  if (avant) for (const o of groupes[avant.k].children) if (/^(bloc|vol)$/.test(o.name)) o.visible = true;
  if (R) { M.enRoute = false; M.theta = R.k * Math.PI / 2 + ARRET / RT; M.lieuIci = R.k; vue.zoom = null; placeJeep(); }
  else if (avant) { M.cam.up.set(0, 1, 0); vue.dyMis = 9; vue.saut = true; affut.fait = false; }
  soleil.shadow.needsUpdate = true;
}

// ------------------------------------------------------------------ chargement
// les modèles sont dans modeles/*.entree.glb.gz et *.suite.glb.gz (faits par outils-jeux/partager-glb.js)
async function charge(noms, partie, suivi) {
  const k = {}, l = new THREE.GLTFLoader();
  return Promise.all(noms.map(async n => l.parseAsync(await cherche('modeles/' + n + '.' + partie + '.glb.gz', v => { k[n] = v; suivi(noms.reduce((s, q) => s + (k[q] || 0), 0) / noms.length); }), '')));
}
const DEPART = ANIMAUX.filter(a => a.milieu === 0), AILLEURS = ANIMAUX.filter(a => a.milieu !== 0), fichier = a => a.modele || a.id;
/** Tout le parcours et les animaux de la savane, où la jeep attend : ce que montre l'entrée. */
export async function construit(suivi) {
  const arrive = charge(['decor', ...DEPART.map(fichier)], 'entree', v => suivi(v * .9)); arrive.catch(() => {});
  fabriqueSol();
  const [decor, ...modeles] = await arrive;
  const pieces = {};
  decor.scene.updateMatrixWorld(true);
  decor.scene.traverse(o => { if (o.isMesh) { o.geometry.applyMatrix4(o.matrixWorld); pieces[o.name] = o; } });
  seme(pieces);
  // la jeep : sa caisse et quatre roues
  const caisse = new THREE.Mesh(pieces.jeep.geometry, matDecor); caisse.castShadow = true; caisse.position.y = -.47;
  jeep.g.add(caisse);
  for (const [x, z] of [[1.12, .88], [1.12, -.88], [-1.08, .88], [-1.08, -.88]]) {
    const r = new THREE.Mesh(pieces.roue.geometry, matDecor); r.position.set(x, -.05, z); r.castShadow = true; jeep.g.add(r); jeep.roues.push(r);
  }
  jeep.g.name = 'jeep'; M.jeep = jeep.g; M.scene.add(jeep.g);
  // le perchoir du toucan
  const tc = ANIMAUX.find(a => a.perche), pp = lieu(tc.milieu, tc.dr, tc.s);
  const th = Math.atan2(pp.z, pp.x), pied = pp.clone().addScaledVector(new V3(-Math.sin(th), 0, Math.cos(th)), 1.2);
  const per = N.seme(N.plantes.perchoir(), [{ x: pied.x, y: hauteur(pied.x, pied.z) - .05, z: pied.z, r: -th + Math.PI / 2 }], { ombre: true, nom: 'perchoir' });
  groupes[tc.milieu].add(per);
  DEPART.forEach((a, i) => { M.betes[a.id] = new Bete(a, modeles[i]); });
  liste = Object.values(M.betes);
  M.theta = ARRET / RT; M.lieuIci = 0;
  placeJeep(); ambiance(); cadre(0, true);
  soleil.shadow.needsUpdate = true; M.rendu.compile(M.scene, M.cam);
  suivi(1); M.pret = true;
}
// Quand la qualité change, les matières se préparent d'avance, à côté : sinon l'image se fige quand la jeep arrive devant un animal.
function prepare(o) { M.rendu.compileAsync(o, M.cam, M.scene).catch(() => {}); }
/** Les animaux des autres milieux : ils arrivent pendant que l'enfant choisit son âge et sa mission. Rend les portraits de tous. */
export async function construitSuite(suivi) {
  const modeles = await charge(AILLEURS.map(fichier), 'suite', v => suivi(v * .8));
  for (const [i, a] of AILLEURS.entries()) { await repos(); if (!M.betes[a.id]) M.betes[a.id] = new Bete(a, modeles[i]); }
  liste = Object.values(M.betes); const sortie = {}; let n = 0;
  for (const a of ANIMAUX) { await repos(); Object.assign(sortie, portraits(a.id)); suivi(.8 + ++n / ANIMAUX.length * .2); }     // un à la fois : le doigt reste servi
  M.complet = true; return sortie;
}

// ------------------------------------------------------------------ portraits et photos
// Un portrait : l'animal seul, de trois quarts, sur le fond de son milieu. Il sert aux réponses en images et à l'album.
function portraits(id, cote = 220) {
  const r = M.rendu, sc = new THREE.Scene(), cam = new THREE.PerspectiveCamera(30, 1, .1, 200), sortie = {};
  r.shadowMap.enabled = false;
  sc.fog = new THREE.Fog(0xffffff, 900, 1000);                  // une brume qui ne se voit pas : ainsi l'animal garde la même matière que dans le paysage, rien à préparer deux fois
  sc.add(new THREE.HemisphereLight(0xffffff, 0xb0a080, 1.9)); const l = new THREE.DirectionalLight(0xffffff, 2.2); l.position.set(-3, 8, 6); sc.add(l);
  for (const b of [M.betes[id]]) {
    const parent = b.g.parent, p0 = b.g.position.clone(), r0 = b.g.rotation.y, vu = b.g.visible, os = b.noms.map(n => b.os[n].o.quaternion.clone());
    b.g.visible = true; b.vif.vu(1);
    sc.add(b.g); b.g.position.set(0, 0, 0); b.g.rotation.set(0, 0, 0); b.g.updateMatrixWorld(true);
    for (const n of b.noms) b.os[n].o.quaternion.copy(b.os[n].repos);
    if (b.def.serpent) { const L = ['bassin'].concat(b.anneaux, b.cou); L.forEach((n, i) => b.tourne(n, 0, Math.sin(i * 1.05) * .5, 0)); }
    // l'appareil se cale sur l'animal tel qu'il pose, museau et queue compris
    b.g.updateMatrixWorld(true); b.peau.skeleton.update(); const po = b.peau.geometry.attributes.position, L = [], bo = new THREE.Box3();
    for (let i = 0; i < po.count; i += 4) { const q = new V3().fromBufferAttribute(po, i); b.peau.applyBoneTransform(i, q); bo.expandByPoint(q.applyMatrix4(b.peau.matrixWorld)); L.push(q); }
    const c = bo.getCenter(new V3()), tan = Math.tan(THREE.MathUtils.degToRad(15)), vise = new V3(.62, .22, .76).normalize(); let R = bo.getSize(new V3()).length() / tan;
    for (let k = 0; k < 4; k++) {
      cam.position.copy(c).addScaledVector(vise, R); cam.lookAt(c); cam.near = .1; cam.far = R * 4; cam.updateProjectionMatrix(); cam.updateMatrixWorld(true);
      let x0 = 9, x1 = -9, y0 = 9, y1 = -9; for (const q of L) { va.copy(q).project(cam); x0 = Math.min(x0, va.x); x1 = Math.max(x1, va.x); y0 = Math.min(y0, va.y); y1 = Math.max(y1, va.y); }
      c.addScaledVector(vb.setFromMatrixColumn(cam.matrixWorld, 0), (x0 + x1) / 2 * R * tan).addScaledVector(vb.setFromMatrixColumn(cam.matrixWorld, 1), (y0 + y1) / 2 * R * tan); R *= Math.max(x1 - x0, y1 - y0) / 1.8;
    }
    cam.position.copy(c).addScaledVector(vise, R); cam.lookAt(c);
    sc.background = new THREE.Color(MILIEUX[b.def.milieu].coul).lerp(new THREE.Color(0xffffff), .62);
    sortie[b.id] = petiteImage(r, cote, cote, () => r.render(sc, cam), 'image/jpeg', .82);
    parent.add(b.g); b.g.position.copy(p0); b.g.rotation.y = r0; b.g.visible = vu; b.noms.forEach((n, i) => b.os[n].o.quaternion.copy(os[i]));
  }
  r.shadowMap.enabled = M.niveau < 2;
  if (tourne) r.render(M.scene, M.cam);                        // le portrait est resté dans un coin de la toile : on remet le paysage avant qu'elle ne se montre
  return sortie;
}
// La photo : ce que l'on voit autour de l'animal, au moment du clic.
export function photo(id, L = 360, H = 270) {
  const b = M.betes[id]; if (!b) return '';
  M.rendu.render(M.scene, M.cam);
  const e = ecran(id), t = M.toile, kx = t.width / innerWidth, ky = t.height / innerHeight;
  let h = Math.max(e.r * 2.7, 110), w = h * L / H;
  if (w > innerWidth) { w = innerWidth; h = w * H / L; }
  const x = borne(e.x - w / 2, 0, innerWidth - w), y = borne(e.y - h / 2, 0, innerHeight - h);
  const k2 = document.createElement('canvas'); k2.width = L; k2.height = H;
  try { k2.getContext('2d').drawImage(t, x * kx, y * ky, w * kx, h * ky, 0, 0, L, H); return k2.toDataURL('image/jpeg', .85); } catch (err) { return ''; }
}
// où est un animal à l'écran (centre et rayon, en pixels CSS)
export function ecran(id) {
  const b = M.betes[id]; b.centre(va); const d = va.distanceTo(M.cam.position);
  vb.copy(va).project(M.cam);
  const r = b.rayon / (d * Math.tan(THREE.MathUtils.degToRad(M.cam.fov / 2))) * innerHeight / 2;
  return { x: (vb.x + 1) / 2 * innerWidth, y: (1 - vb.y) / 2 * innerHeight, r, devant: vb.z < 1 && vb.z > -1, d };
}
export function animalSous(x, y, marge = 26) {
  let mieux = null, score = 1;
  for (const b of Object.values(M.betes)) {
    if (!b.g.visible || b.def.milieu !== M.lieuIci) continue;
    const e = ecran(b.id); if (!e.devant) continue;
    const s = Math.hypot(x - e.x, y - e.y) / (e.r + marge);
    if (s < score) { score = s; mieux = b.id; }
  }
  return mieux;
}
// pour les essais (outils/jouer.mjs) : ce qui cache un animal à l'appareil — un arbre, la jeep, une dune — ou null si on le voit bien
export function masque(id) {
  const b = M.betes[id]; b.centre(va); vb.copy(va).sub(M.cam.position); const d = vb.length();
  rayon.set(M.cam.position, vb.divideScalar(d)); rayon.far = d - b.rayon * .6;
  const t = rayon.intersectObjects([M.scene.getObjectByName('sol'), M.jeep, ...groupes[b.def.milieu].children.filter(o => o.isInstancedMesh || o.isMesh)], true)[0];
  return t ? (t.object.name || t.object.parent.name || 'décor') + ' à ' + t.distance.toFixed(1) + ' m' : null;
}
export function montre(id) { halo.userData.id = id || null; halo.visible = !!id; }
export function saute(id) { const b = M.betes[id]; if (b) { b.saut = 1; b.fige = 2.5; } }

// ------------------------------------------------------------------ la boucle
let nOmbre = 0, tourne = false, dernier = 0, temps = 0, nImg = 0, tIps = 0, lent = 0, pas = 1, tic = 0, ips0 = 0, raf = 0;
export function qualite(n) {              // 0 : tout ; 1 : moins de points ; 2 : sans ombres ; 3 : matières simples, image plus petite ; 4 : encore plus petite
  M.niveau = n = borne(n, 0, 4);
  const dpr = Math.min(window.devicePixelRatio || 1, 1.75);
  M.rendu.setPixelRatio([dpr, Math.min(dpr, 1.25), 1, .7, .55][n]);
  M.rendu.shadowMap.enabled = n < 2; soleil.castShadow = n < 2; N.detail([1, .6, .35, 0, 0][n]);
  for (const x of [matSol, matDecor, N.matFeuille(), N.matHerbe()]) x.needsUpdate = true;
  B.detail(n);
  taille();
  if (M.complet) for (const b of liste) prepare(b.g);
}
// derrière un menu ou l'album, une image sur deux ou trois suffit : la tablette chauffe moins
export function rythme(n) { pas = borne(n | 0, 1, 4); }
function image(t) {
  if (!tourne) return;
  raf = requestAnimationFrame(image);
  nImg++;
  if (t - tIps > 1000) {                                      // on compte les images ; si l'appareil peine, on allège
    M.ips = Math.round(nImg * 1000 / (t - tIps)); nImg = 0; tIps = t;
    if (M.ips < 40 && !M.figeQualite) {
      if (++lent >= 2 && M.niveau < 4) {
        // un écran bridé à 30 images par seconde n'ira pas plus vite sans ombres : dans ce cas on rend tout et on n'y touche plus
        if (M.niveau === 2 && ips0 >= 26 && Math.abs(M.ips - ips0) <= 3) { qualite(0); M.figeQualite = true; }
        else { if (!M.niveau) ips0 = M.ips; qualite(M.niveau + 1); }
        lent = -1;
      }
    } else lent = 0;
  }
  if (pas > 1 && ++tic % pas) return;
  const dt = Math.min(.05 * pas, (t - dernier) / 1000 || .016); dernier = t; temps += dt;
  avance(dt); placeJeep(); ambiance();
  for (const b of liste) if (b.g.visible) { b.anime(dt, temps, jeep.g.position); if (M.releve && M.releve.tient) M.releve.tient(b); }
  cadre(dt, false);
  if (halo.visible) {
    const b = M.betes[halo.userData.id]; halo.position.copy(b.g.position); halo.position.y += .12;
    const s = Math.max(1.6, b.rayon * 1.5) * (1 + Math.sin(temps * 5) * .1); halo.scale.set(s, 1, s);
  }
  if (!M.releve) N.pas(liste.filter(b => b.g.visible).map(b => ({ x: b.g.position.x, y: b.g.position.y, z: b.g.position.z, r: Math.max(.7, b.long * .5) })));
  N.image(dt, M.cam);
  soleil.shadow.needsUpdate = ++nOmbre % 2 === 0 || M.enRoute || vue.bouge;
  M.rendu.render(M.scene, M.cam);
  M.surImage && M.surImage(dt, temps);
}
export function marche(oui) {
  if (oui && !tourne && !M.perdu) { tourne = true; dernier = performance.now(); tIps = dernier; nImg = 0; lent = 0; raf = requestAnimationFrame(image); }
  if (!oui) { tourne = false; cancelAnimationFrame(raf); }      // jamais deux boucles à la fois
}
export const etatJeep = () => jeep.vit;
/** Ce qu'on entend ici : la part de chaque milieu, et la pluie. */
export const etatAir = () => ({ milieux: amb.w, averse: amb.averse });
