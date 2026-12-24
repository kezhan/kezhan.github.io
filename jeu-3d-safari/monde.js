// Le grand safari — le monde en 3D : une piste en anneau qui traverse quatre milieux, la jeep, les animaux.
// Les modèles viennent de Blender (outils/*.py -> modeles/*.glb) ; le sol, lui, est calculé ici (une fonction de hauteur).
// Les animaux ont un squelette : la marche, la tête qui se tourne vers la jeep, la queue, les oreilles sont jouées ici, os par os.
import * as THREE from './lib/three-gltf.min.js';
import { MILIEUX, ANIMAUX } from './donnees.js';
import { cherche, repos } from './chargeur.js';

export { THREE };
const V3 = THREE.Vector3, Q4 = THREE.Quaternion;
const TAU = Math.PI * 2;
export const RT = 48;                                   // le rayon de la piste
const EAU = -0.38;                                      // le niveau de l'eau
const borne = (x, a, b) => Math.max(a, Math.min(b, x));
const doux = t => { t = borne(t, 0, 1); return t * t * (3 - 2 * t); };
const mel = (a, b, t) => a + (b - a) * t;
const calme = matchMedia('(prefers-reduced-motion: reduce)').matches;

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
  const hs = .85 + (n1 - .5) * 1.8 + (n2 - .5) * .5 + bord * (7 + n1 * 12) + centre * (4 + n1 * 7);
  const hj = 1.3 + (n1 - .5) * 2.4 + (n2 - .5) * .9 + bord * (12 + n1 * 14) + centre * (6 + n1 * 8);
  const hb = (n2 - .5) * .4 + .2 - doux((d - 23) / 9) * 3.2 + centre * (5 + n2 * 9) + doux((-d - 14) / 10) * n1 * 3;
  const dune = Math.sin(x * .105 + Math.sin(z * .06) * 2.2) * .5 + .5;
  const hd = dune * dune * 3.6 * doux((ad - 9) / 14) + .6 + (n1 - .5) * 1.4 + bord * (9 + dune * 9) + centre * (5 + dune * 6);
  let h = w[0] * hs + w[1] * hj + w[2] * hb + w[3] * hd;
  h *= doux((ad - 2.4) / 5.5);                               // la piste est plate
  // la clairière où vivent les animaux est presque plate : aucune bosse ne cache un animal couché (le caïman, la vipère, le phoque)
  const sa = Math.abs(((th + Math.PI / 4) % (Math.PI / 2) + Math.PI / 2) % (Math.PI / 2) - Math.PI / 4) * RT;
  h = mel(h, h * .3 + .12, doux((20 - sa) / 5) * doux((d + 1) / 3) * doux((24 - d) / 7));
  for (const m of MARES) { const q = Math.hypot(x - m.x, z - m.z); if (q < m.R * 1.5) h = mel(h, -m.p, doux(1.25 - q / m.R)); }
  return h;
}

// les couleurs de chaque milieu (sRGB)
const TEINTES = [
  { sol: ['#d9b95c', '#c9a148', '#bfa456', '#a8a04a'], piste: '#b98450', fond: '#8a7a3c', ciel: ['#4a9be8', '#f6dfa6'], brume: '#f2dba4', soleil: '#fff0c8', hemi: ['#fff6da', '#b09a5a'], force: [1.5, 2.5] },
  { sol: ['#3f8a3a', '#2f7430', '#4a7a34', '#5a6a38'], piste: '#6f5236', fond: '#2a5a2c', ciel: ['#3f9ad8', '#c8ecc0'], brume: '#bfe4b8', soleil: '#f4ffd8', hemi: ['#e4ffd8', '#3a6a34'], force: [1.45, 2.0] },
  { sol: ['#f4f9fd', '#e4f0f8', '#fbfdff', '#d8eaf6'], piste: '#cfe2f0', fond: '#8ec0dc', ciel: ['#5aa8e6', '#eaf6ff'], brume: '#e6f3fc', soleil: '#ffffff', hemi: ['#ffffff', '#b8d4ea'], force: [1.15, 1.9] },
  { sol: ['#ecc47c', '#e2b468', '#f2cf8c', '#dba85c'], piste: '#cf9c5a', fond: '#b8905a', ciel: ['#3f95ea', '#fbe2b0'], brume: '#f8ddb0', soleil: '#fff2d0', hemi: ['#fff4dc', '#d8a860'], force: [1.5, 2.6] }
].map(t => ({ ...t, solC: t.sol.map(c => new THREE.Color(c)), pisteC: new THREE.Color(t.piste), fondC: new THREE.Color(t.fond),
  cielC: t.ciel.map(c => new THREE.Color(c)), brumeC: new THREE.Color(t.brume), soleilC: new THREE.Color(t.soleil), hemiC: t.hemi.map(c => new THREE.Color(c)) }));

// ------------------------------------------------------------------ le rendu
export const M = {
  pret: false, rendu: null, scene: null, cam: null, toile: null,
  betes: {}, jeep: null, niveau: 0, ips: 0,
  theta: 0, lieuIci: 0, enRoute: false, perdu: false, surArrivee: null, surImage: null, surPerte: null, surRetour: null
};
let soleil, hemi, ciel, eau, neige, halo, nuages;
const groupes = [0, 1, 2, 3].map(() => new THREE.Group());
const matDecor = new THREE.MeshLambertMaterial({ vertexColors: true });
const matBete = new THREE.MeshLambertMaterial({ vertexColors: true });
const matSol = new THREE.MeshLambertMaterial({ vertexColors: true, flatShading: true });

export function creeRendu(toile) {
  M.toile = toile;
  const r = M.rendu = new THREE.WebGLRenderer({ canvas: toile, antialias: true, powerPreference: 'high-performance' });
  r.setPixelRatio(Math.min(window.devicePixelRatio || 1, 1.75));
  r.shadowMap.enabled = true; r.shadowMap.type = THREE.PCFShadowMap;
  M.scene = new THREE.Scene();
  M.scene.fog = new THREE.Fog(0xf2dba4, 55, 175);
  M.cam = new THREE.PerspectiveCamera(46, 1, .5, 420);
  hemi = new THREE.HemisphereLight(0xffffff, 0x998866, 1.5); M.scene.add(hemi);
  soleil = new THREE.DirectionalLight(0xffffff, 2.4); soleil.castShadow = true;
  soleil.shadow.mapSize.set(1024, 1024); soleil.shadow.bias = -.0008; soleil.shadow.normalBias = .06;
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
function fabriqueSol() {
  const R = [0, 9, 17, 24, 30, 34, 37, 39.5, 41.5, 43, 44.5, 45.6, 46.6, 49.4, 50.4, 51.5, 53, 54.5, 56, 58, 60, 62, 64, 66, 68, 70, 72.5, 75, 78, 82, 86, 91, 97, 104, 112, 121, 132, 145, 160];
  const NA = 168, pos = [], col = [], k = new THREE.Color(), c2 = new THREE.Color(), w = [0, 0, 0, 0];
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
  const tri = (a, b, c, alea) => {
    const cx = (a[0] + b[0] + c[0]) / 3, cy = (a[1] + b[1] + c[1]) / 3, cz = (a[2] + b[2] + c[2]) / 3;
    const q = coul(cx, cy, cz, alea);
    pos.push(...a, ...b, ...c); for (let i = 0; i < 3; i++) col.push(q.r, q.g, q.b);
  };
  for (let i = 0; i < R.length - 1; i++) {
    for (let j = 0; j < NA; j++) {
      const a = pt(i, j), b = pt(i + 1, j), c = pt(i + 1, j + 1), d = pt(i, j + 1);
      if (i === 0) { tri(a, c, b, h2(i, j)); continue; }
      if ((i + j) & 1) { tri(a, d, b, h2(i, j)); tri(d, c, b, h2(j, i + 99)); } else { tri(a, c, b, h2(i, j)); tri(a, d, c, h2(j, i + 99)); }
    }
  }
  const g = new THREE.BufferGeometry();
  g.setAttribute('position', new THREE.Float32BufferAttribute(pos, 3));
  g.setAttribute('color', new THREE.Float32BufferAttribute(col, 3));
  g.computeVertexNormals();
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
  const piste = new THREE.Mesh(gp, new THREE.MeshLambertMaterial({ vertexColors: true })); piste.receiveShadow = true;
  M.scene.add(piste);

  eau = new THREE.Mesh(new THREE.CircleGeometry(170, 40).rotateX(-Math.PI / 2), new THREE.MeshLambertMaterial({ color: 0x3f9fd0, transparent: true, opacity: .82 }));
  eau.position.y = EAU; eau.receiveShadow = true; M.scene.add(eau);

  // le ciel : un dégradé dont les deux couleurs suivent le milieu traversé
  ciel = new THREE.Mesh(new THREE.SphereGeometry(380, 24, 12), new THREE.ShaderMaterial({
    side: THREE.BackSide, depthWrite: false, fog: false,
    uniforms: { haut: { value: new THREE.Color() }, bas: { value: new THREE.Color() } },
    vertexShader: 'varying float h; void main(){ h = normalize(position).y; gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.0); }',
    fragmentShader: 'uniform vec3 haut; uniform vec3 bas; varying float h; void main(){ float t = pow(clamp(h * 1.15 + .04, 0.0, 1.0), .55); gl_FragColor = vec4(mix(bas, haut, t), 1.0);\n#include <colorspace_fragment>\n}'
  }));
  ciel.renderOrder = -2; ciel.frustumCulled = false; M.scene.add(ciel);

  // quelques nuages
  const gn = new THREE.IcosahedronGeometry(1, 1), al = graine(5);
  nuages = new THREE.InstancedMesh(gn, new THREE.MeshLambertMaterial({ color: 0xffffff, flatShading: true, fog: false, transparent: true, opacity: .92 }), 44);
  const o = new THREE.Object3D(); let n = 0;
  for (let c = 0; c < 11; c++) {
    const a = al() * TAU, r = 120 + al() * 110, y = 55 + al() * 40;
    for (let b = 0; b < 4; b++) {
      o.position.set(r * Math.cos(a) + (b - 1.5) * 9, y + (b % 2) * 3, r * Math.sin(a) + (al() - .5) * 8);
      o.scale.set(9 + al() * 6, 4 + al() * 3, 7 + al() * 4); o.rotation.y = a; o.updateMatrix(); nuages.setMatrixAt(n++, o.matrix);
    }
  }
  nuages.frustumCulled = false; M.scene.add(nuages);

  // la neige qui tombe sur la banquise
  const NN = calme ? 0 : 260, np = new Float32Array(NN * 3);
  for (let i = 0; i < NN; i++) { np[i * 3] = (al() - .5) * 70; np[i * 3 + 1] = al() * 26; np[i * 3 + 2] = (al() - .5) * 70; }
  const gg = new THREE.BufferGeometry(); gg.setAttribute('position', new THREE.BufferAttribute(np, 3));
  const cf = document.createElement('canvas'); cf.width = cf.height = 32;        // un flocon rond et doux, pas un carré
  const xf = cf.getContext('2d'), df = xf.createRadialGradient(16, 16, 0, 16, 16, 16);
  df.addColorStop(0, 'rgba(255,255,255,1)'); df.addColorStop(.45, 'rgba(255,255,255,.9)'); df.addColorStop(1, 'rgba(255,255,255,0)');
  xf.fillStyle = df; xf.fillRect(0, 0, 32, 32);
  neige = new THREE.Points(gg, new THREE.PointsMaterial({ color: 0xffffff, size: .3, map: new THREE.CanvasTexture(cf), transparent: true, opacity: 0, depthWrite: false }));
  neige.frustumCulled = false; M.scene.add(neige);

  // le halo qui montre un animal quand on aide l'enfant
  halo = new THREE.Mesh(new THREE.RingGeometry(.82, 1, 40).rotateX(-Math.PI / 2), new THREE.MeshBasicMaterial({ color: 0xffe14a, transparent: true, opacity: .9, depthWrite: false, fog: false }));
  halo.visible = false; halo.renderOrder = 3; M.scene.add(halo);
}

// ------------------------------------------------------------------ le décor semé (instances)
function seme(pieces) {
  const al = graine(21), o = new THREE.Object3D(), k = new THREE.Color();
  const libre = (dr, s, gros) => {
    if (Math.abs(dr) < (gros ? 6.5 : 3.6)) return false;                       // pas sur la piste
    if (gros && dr > 0 && dr < 30 && Math.abs(s) < 17) return false;           // la clairière des animaux reste dégagée
    if (dr < 0 && dr > -26 && Math.abs(s) < (gros ? 15 : 10)) return false;    // et le point de vue de l'appareil photo aussi
    return true;
  };
  //    milieu, pièce, nombre, [dr min, dr max], [échelle], teintes, gros ?, dans l'eau ?
  const PLAN = [
    [0, 'acacia', 13, [-34, 60], [.8, 1.25], ['#ffffff', '#f4f0d0', '#e0f0c0'], 1],
    [0, 'touffe', 150, [-22, 40], [.8, 1.7], ['#ffffff', '#e8e0a0', '#f8e8b0', '#c8d890'], 0],
    [0, 'termitiere', 5, [-20, 36], [.8, 1.3], ['#ffffff'], 1],
    [0, 'rocher', 7, [-24, 44], [.6, 1.4], ['#e8d8b8', '#d8c8a8'], 1],
    [1, 'arbre', 40, [-36, 62], [.7, 1.2], ['#ffffff', '#e0ffd8', '#d8f0c0', '#f0ffe0'], 1],
    [1, 'palmier', 14, [-30, 50], [.8, 1.3], ['#ffffff', '#e8ffd8'], 1],
    [1, 'fougere', 80, [-24, 40], [.7, 1.6], ['#ffffff', '#d8ffc8', '#c8f0d8'], 0],
    [1, 'rocher', 6, [-20, 36], [.5, 1.1], ['#a8c898', '#98b888'], 1],
    [2, 'iceberg', 11, [30, 78], [.9, 2.2], ['#ffffff', '#f0f8ff'], 1, 1],
    [2, 'iceberg', 6, [-40, -20], [.7, 1.3], ['#ffffff'], 1],
    [2, 'glacon', 30, [-22, 24], [.5, 1.5], ['#ffffff', '#f0f8ff', '#e8f4ff'], 0],
    [3, 'dattier', 7, [-30, 44], [.8, 1.15], ['#ffffff', '#f8f0d0'], 1],
    [3, 'buisson', 34, [-22, 40], [.7, 1.5], ['#ffffff', '#f0e0b0', '#e0d8a0'], 0],
    [3, 'rocher', 12, [-26, 46], [.5, 1.6], ['#f0c890', '#e8b878', '#d8a868'], 1],
    [3, 'touffe', 26, [-18, 30], [.6, 1.1], ['#e8c880', '#d8b870'], 0]
  ];
  for (const [m, nom, n, drs, ech, teintes, gros, mer] of PLAN) {
    const src = pieces[nom]; if (!src) continue;
    const im = new THREE.InstancedMesh(src.geometry, matDecor, n + (nom === 'dattier' ? 6 : 0)); im.name = nom;
    let c = 0, essais = 0;
    const pose = (x, z, y, e, rot) => {
      o.position.set(x, y, z); o.rotation.set(0, rot, 0); o.scale.setScalar(e); o.updateMatrix();
      im.setMatrixAt(c, o.matrix); im.setColorAt(c, k.set(teintes[Math.floor(al() * teintes.length)])); c++;
    };
    if (nom === 'dattier') {                               // l'oasis : des palmiers dattiers autour de l'eau
      const ma = MARES[3];
      for (let i = 0; i < 6; i++) { const a = i * 1.05 + .4, x = ma.x + Math.cos(a) * (ma.R + 1.6), z = ma.z + Math.sin(a) * (ma.R + 1.6); pose(x, z, hauteur(x, z) - .1, .8 + al() * .4, al() * TAU); }
    }
    while (c < im.count && essais++ < 4000) {
      const dr = mel(drs[0], drs[1], al()), s = (al() - .5) * 2 * RT * Math.PI / 4 * (1 + Math.max(0, dr) / RT) * .98;
      if (!libre(dr, s, gros)) continue;
      const p = lieu(m, dr, s * RT / (RT + dr)), y = hauteur(p.x, p.z);
      if (mer ? y > EAU - .6 : y < EAU + .12) continue;
      if (ANIMAUX.some(a => a.milieu === m && Math.hypot(a.dr - dr, a.s - s) < (a.tour ? a.tour[0] : 1.5) + (gros ? 3 : 1.6))) continue;
      pose(p.x, p.z, mer ? EAU : y - (gros ? .12 : .03), mel(ech[0], ech[1], al()), al() * TAU);
    }
    im.count = c; im.instanceMatrix.needsUpdate = true; im.instanceColor.needsUpdate = true;
    im.castShadow = gros && nom !== 'iceberg'; im.receiveShadow = true;
    im.computeBoundingSphere();
    groupes[m].add(im);
  }
  for (const g of groupes) M.scene.add(g);
}

// ------------------------------------------------------------------ les animaux
const qa = new Q4(), qb = new Q4(), eu = new THREE.Euler(), va = new V3(), vb = new V3();
class Bete {
  constructor(def, gltf) {
    this.def = def; this.id = def.id;
    this.g = new THREE.Group(); this.g.name = def.id;
    const racine = gltf.scene;
    racine.updateMatrixWorld(true);
    this.os = {};
    racine.traverse(o => {
      if (o.isSkinnedMesh) { o.material = matBete; o.castShadow = true; o.receiveShadow = false; o.frustumCulled = false; this.peau = o; }
      if (o.isBone) {
        const p = new Q4(); o.parent.getWorldQuaternion(p);
        this.os[o.name] = { o, repos: o.quaternion.clone(), p, pi: p.clone().invert(), y0: o.position.y };
      }
    });
    this.noms = Object.keys(this.os);
    this.arm = this.peau.parent; this.armY = this.arm.position.y;
    this.cou = this.noms.filter(n => /^cou\d/.test(n)).sort();
    this.queue = this.noms.filter(n => /^queue\d/.test(n)).sort();
    this.trompe = this.noms.filter(n => /^trompe\d/.test(n)).sort();
    this.anneaux = this.noms.filter(n => /^c\d/.test(n)).sort();
    this.g.add(racine);
    this.g.scale.setScalar(def.ech);
    const b = new THREE.Box3().setFromObject(racine);
    this.haut = (b.max.y - Math.min(0, b.min.y)) * def.ech; this.long = (b.max.x - b.min.x) * def.ech;
    this.rayon = Math.max(this.haut, this.long * .6) * .5;
    // sa place : le centre de son petit circuit, la tangente et la normale à la piste à cet endroit
    this.c = lieu(def.milieu, def.dr, def.s);
    const th = Math.atan2(this.c.z, this.c.x);
    this.N = new V3(Math.cos(th), 0, Math.sin(th)); this.T = new V3(-Math.sin(th), 0, Math.cos(th));
    this.phi = h2(def.id.length, def.id.charCodeAt(0)) * TAU; this.pas = 0; this.allure = 0; this.veut = 1;
    this.chrono = 3 + h2(def.id.charCodeAt(1), 3) * 5; this.t0 = h2(def.id.charCodeAt(0), 9) * 50;
    this.regard = 0; this.saut = 0; this.cap = 0;
    this.place(0);
    groupes[def.milieu].add(this.g);
  }
  tourne(nom, rx, ry, rz) {          // tourne un os autour des axes du modèle (x vers l'avant, y vers le haut, z vers la droite)
    const b = this.os[nom]; if (!b) return;
    qa.setFromEuler(eu.set(rx, ry, rz, 'YZX'));
    b.o.quaternion.copy(b.pi).multiply(qa).multiply(b.p).multiply(b.repos);
  }
  place(dt) {
    const d = this.def, g = this.g;
    if (d.tour) {
      const [a, b] = d.tour, s = Math.sin(this.phi), c = Math.cos(this.phi);
      const v = d.vit * this.allure * (calme ? .6 : 1);
      this.phi += v * dt / Math.hypot(a * s, b * c);
      this.pas += v * dt / (d.pas * d.ech || 1) * 2.4;
      const x = this.c.x + this.T.x * a * c + this.N.x * b * s, z = this.c.z + this.T.z * a * c + this.N.z * b * s;
      const dx = -this.T.x * a * s + this.N.x * b * c, dz = -this.T.z * a * s + this.N.z * b * c;
      g.position.set(x, hauteur(x, z), z);
      this.cap = Math.atan2(-dz, dx);
    } else {
      g.position.set(this.c.x, hauteur(this.c.x, this.c.z), this.c.z);
      this.cap = Math.atan2(this.N.z, -this.N.x) + (d.perche ? .5 : .9);      // tourné vers la piste, un peu de profil
      if (d.perche) g.position.y += 2.12 - .04;
    }
    g.rotation.y = this.cap;
    if (this.saut > 0) { this.saut = Math.max(0, this.saut - dt * 2.2); g.position.y += Math.sin(this.saut * Math.PI) * .35 * Math.min(2, this.haut); }
  }
  anime(dt, t, oeil) {
    const d = this.def; t += this.t0;
    // marcher un moment, s'arrêter pour regarder, repartir
    this.chrono -= dt;
    if (this.chrono < 0) { this.veut = this.veut ? 0 : 1; this.chrono = this.veut ? 6 + Math.random() * 6 : 3 + Math.random() * 4; }
    if (this.fige > 0) { this.fige -= dt; this.veut = 0; this.chrono = Math.max(this.chrono, .5); }
    this.allure += (this.veut - this.allure) * Math.min(1, dt * 2.5);
    this.place(dt);
    const m = this.allure, ph = this.pas;
    // les pattes (deux os par patte) : celles d'un même côté se suivent d'un quart de tour
    if (this.os.haut_arG) {
      const A = .42 * m * (d.bas ? .7 : 1);
      for (const av of [0, 1]) for (const dr of [0, 1]) {
        const p = ph + dr * Math.PI + (av ? Math.PI / 2 : 0), s = Math.sin(p), lever = Math.pow(Math.max(0, Math.cos(p)), 1.5);
        const h = -A * s, b = (av ? -1 : 1) * 1.5 * A * lever, n = (av ? '_av' : '_ar') + (dr ? 'D' : 'G');
        this.tourne('haut' + n, 0, 0, -(h - (av ? .3 : .25) * b)); this.tourne('bas' + n, 0, 0, -b);
      }
      this.arm.position.y = this.armY - Math.cos(2 * ph) * .012 * m * this.haut / d.ech;
    }
    // la tête et le cou se tournent vers la jeep quand elle est là
    va.copy(oeil); this.g.worldToLocal(va);
    let vise = Math.atan2(-va.z, va.x); if (Math.abs(vise) > 2.0 || va.length() * d.ech > 45) vise = 0;
    vise = borne(vise, -1.15, 1.15) * (1 - m * .6) + Math.sin(t * .5) * .12;
    this.regard += (vise - this.regard) * Math.min(1, dt * 1.6);
    const nc = this.cou.length, part = this.regard / (nc + 1.4), hoche = Math.sin(2 * ph - 1) * .05 * m + Math.sin(t * .9) * .025;
    this.cou.forEach((n, i) => this.tourne(n, 0, part * (d.serpent ? 0 : 1), hoche * .4));
    if (!d.serpent) this.tourne('tete', Math.sin(t * .7) * .04, part * 1.4, hoche + (this.broute || 0));
    // la queue se balance
    const qb_ = this.queue.length;
    this.queue.forEach((n, i) => this.tourne(n, 0, Math.sin(t * (d.id === 'lion' || d.id === 'jaguar' ? 1.4 : 2.2) - i * .8) * (.12 + .1 * i / qb_) + Math.sin(ph - i * .6) * .08 * m, Math.sin(t * .8 - i) * .04));
    // les oreilles, la trompe, les ailes, les nageoires
    if (this.os.oreilleG) {
      const ele = d.id.startsWith('ele'), k = ele ? Math.sin(t * 1.3) * .28 + .1 : Math.max(0, Math.sin(t * 2.3) - .8) * 1.2;
      this.tourne('oreilleG', 0, ele ? k : 0, ele ? 0 : -k * .5); this.tourne('oreilleD', 0, ele ? -k : 0, ele ? 0 : k * .5);
    }
    this.trompe.forEach((n, i) => this.tourne(n, 0, Math.sin(t * .9 - i * .5) * .1, Math.sin(t * .7 - i * .9) * .12 * (i + 1) / 2));
    if (this.os.aileG) { const k = Math.max(0, Math.sin(t * .8) - .82) * 5 * Math.abs(Math.sin(t * 14)); this.tourne('aileG', -k, 0, 0); this.tourne('aileD', k, 0, 0); this.tourne('bassin', 0, 0, Math.sin(t * 1.7) * .05); }
    if (this.os.nageoireG) {
      const k = Math.sin(t * 1.6) * .25; this.tourne('nageoireG', k, 0, 0); this.tourne('nageoireD', -k, 0, 0);
      this.tourne('cou1', 0, part, .12 + Math.sin(t * .8) * .1); this.tourne('queue1', 0, Math.sin(t * 1.6) * .2, 0);
    }
    // le serpent ondule de la queue à la tête
    if (d.serpent) {
      const L = this.anneaux.concat(this.cou);
      L.forEach((n, i) => this.tourne(n, 0, Math.sin(t * 2.2 - i * 1.05) * .5 * (i < L.length - 1 ? 1 : .5), 0));
      this.tourne('bassin', 0, Math.sin(t * 2.2 + 1.05) * .5, 0);
      this.tourne('tete', 0, -Math.sin(t * 2.2 - L.length * 1.05) * .35, 0);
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
const amb = { c1: new THREE.Color(), c2: new THREE.Color(), c3: new THREE.Color(), c4: new THREE.Color(), c5: new THREE.Color(), c6: new THREE.Color(), w: [0, 0, 0, 0] };
function ambiance() {
  const w = poids(M.theta, amb.w); let f0 = 0, f1 = 0;
  for (const c of [amb.c1, amb.c2, amb.c3, amb.c4, amb.c5, amb.c6]) c.setRGB(0, 0, 0);
  const plus = (c, s, k) => { c.r += s.r * k; c.g += s.g * k; c.b += s.b * k; };
  for (let m = 0; m < 4; m++) {
    const T = TEINTES[m], k = w[m]; if (!k) continue;
    plus(amb.c1, T.cielC[0], k); plus(amb.c2, T.cielC[1], k); plus(amb.c3, T.brumeC, k); plus(amb.c4, T.soleilC, k); plus(amb.c5, T.hemiC[0], k); plus(amb.c6, T.hemiC[1], k);
    f0 += T.force[0] * k; f1 += T.force[1] * k;
  }
  ciel.material.uniforms.haut.value.copy(amb.c1); ciel.material.uniforms.bas.value.copy(amb.c2);
  M.scene.fog.color.copy(amb.c3); soleil.color.copy(amb.c4); hemi.color.copy(amb.c5); hemi.groundColor.copy(amb.c6);
  hemi.intensity = f0; soleil.intensity = f1;
  M.scene.fog.near = 50 - w[1] * 18; M.scene.fog.far = 185 - w[1] * 55;
  neige.material.opacity = w[2] * .9; neige.visible = w[2] > .02;
  // on ne dessine que les milieux proches
  for (let m = 0; m < 4; m++) {
    const d = Math.abs(((M.theta - m * Math.PI / 2) % TAU + TAU + Math.PI) % TAU - Math.PI);
    groupes[m].visible = d < 1.75; proche[m] = d < 1.0;
  }
  const vedette = vue.zoom && !M.enRoute ? M.betes[vue.zoom] : null;   // pendant un gros plan, personne ne passe devant la vedette
  for (const b of liste) b.g.visible = proche[b.def.milieu] && !(vedette && b !== vedette && devant(b, vedette));
  // le soleil suit la jeep : l'ombre couvre la clairière
  surPiste(M.theta, 8, 0, soleil.target.position);
  va.set(Math.cos(M.theta + .75), 0, Math.sin(M.theta + .75));
  soleil.position.copy(soleil.target.position).addScaledVector(va, -52).setY(50);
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
  const per = new THREE.Mesh(pieces.perchoir.geometry, matDecor); per.castShadow = true;
  const th = Math.atan2(pp.z, pp.x);
  per.rotation.y = -th + Math.PI / 2; per.position.copy(pp).addScaledVector(new V3(-Math.sin(th), 0, Math.cos(th)), 1.2); per.position.y = hauteur(per.position.x, per.position.z) - .05;
  groupes[tc.milieu].add(per);
  DEPART.forEach((a, i) => { M.betes[a.id] = new Bete(a, modeles[i]); });
  liste = Object.values(M.betes);
  M.theta = ARRET / RT; M.lieuIci = 0;
  placeJeep(); ambiance(); cadre(0, true);
  M.rendu.compile(M.scene, M.cam);
  suivi(1); M.pret = true;
}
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
  const tr = r.getPixelRatio(), sz = r.getSize(new THREE.Vector2());
  r.setPixelRatio(1); r.setSize(cote, cote, false); r.shadowMap.enabled = false;
  sc.add(new THREE.HemisphereLight(0xffffff, 0xb0a080, 1.9)); const l = new THREE.DirectionalLight(0xffffff, 2.2); l.position.set(-3, 8, 6); sc.add(l);
  const k2 = document.createElement('canvas'); k2.width = k2.height = cote; const x2 = k2.getContext('2d');
  for (const b of [M.betes[id]]) {
    const parent = b.g.parent, p0 = b.g.position.clone(), r0 = b.g.rotation.y, vu = b.g.visible, os = b.noms.map(n => b.os[n].o.quaternion.clone());
    b.g.visible = true;
    sc.add(b.g); b.g.position.set(0, 0, 0); b.g.rotation.y = 0; b.g.updateMatrixWorld(true);
    for (const n of b.noms) b.os[n].o.quaternion.copy(b.os[n].repos);
    if (b.def.serpent) { const L = ['bassin'].concat(b.anneaux, b.cou); L.forEach((n, i) => b.tourne(n, 0, Math.sin(i * 1.05) * .5, 0)); }
    const bo = new THREE.Box3().setFromObject(b.g), c = bo.getCenter(new V3()), d = bo.getSize(new V3());
    const R = Math.max(d.y * .56, Math.hypot(d.x, d.z) * .42) / Math.tan(THREE.MathUtils.degToRad(15));
    cam.position.set(c.x + R * .62, c.y + R * .22, c.z + R * .76); cam.lookAt(c); cam.far = R * 4; cam.updateProjectionMatrix();
    sc.background = new THREE.Color(MILIEUX[b.def.milieu].coul).lerp(new THREE.Color(0xffffff), .62);
    r.render(sc, cam);
    x2.drawImage(r.domElement, 0, 0, cote, cote);
    sortie[b.id] = k2.toDataURL('image/jpeg', .82);
    parent.add(b.g); b.g.position.copy(p0); b.g.rotation.y = r0; b.g.visible = vu; b.noms.forEach((n, i) => b.os[n].o.quaternion.copy(os[i]));
  }
  r.setPixelRatio(tr); r.setSize(sz.x, sz.y, false); r.shadowMap.enabled = M.niveau < 2;
  if (tourne) r.render(M.scene, M.cam);                        // la toile vient de changer de taille : on remet le paysage avant qu'elle ne se montre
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
let tourne = false, dernier = 0, temps = 0, nImg = 0, tIps = 0, lent = 0, pas = 1, tic = 0, ips0 = 0, raf = 0;
export function qualite(n) {              // 0 : tout ; 1 : moins de points ; 2 : sans ombres ; 3 : image plus petite
  M.niveau = n = borne(n, 0, 3);
  const dpr = Math.min(window.devicePixelRatio || 1, 1.75);
  M.rendu.setPixelRatio([dpr, Math.min(dpr, 1.25), 1, .7][n]);
  M.rendu.shadowMap.enabled = n < 2; soleil.castShadow = n < 2;
  matSol.needsUpdate = matDecor.needsUpdate = matBete.needsUpdate = true;
  taille();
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
      if (++lent >= 2 && M.niveau < 3) {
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
  for (const b of liste) if (b.g.visible) b.anime(dt, temps, jeep.g.position);
  cadre(dt, false);
  if (neige.visible) {
    const p = neige.geometry.attributes.position;
    for (let i = 0; i < p.count; i++) { let y = p.getY(i) - dt * (1.6 + (i % 5) * .3); if (y < 0) y += 26; p.setY(i, y); p.setX(i, p.getX(i) + Math.sin(temps + i) * dt * .4); }
    p.needsUpdate = true; neige.position.set(M.cam.position.x, 0, M.cam.position.z);
  }
  if (halo.visible) {
    const b = M.betes[halo.userData.id]; halo.position.copy(b.g.position); halo.position.y += .12;
    const s = Math.max(1.6, b.rayon * 1.5) * (1 + Math.sin(temps * 5) * .1); halo.scale.set(s, 1, s);
  }
  eau.position.y = EAU + Math.sin(temps * .8) * .03;
  nuages.rotation.y = temps * .004;
  M.rendu.render(M.scene, M.cam);
  M.surImage && M.surImage(dt, temps);
}
export function marche(oui) {
  if (oui && !tourne && !M.perdu) { tourne = true; dernier = performance.now(); tIps = dernier; nImg = 0; lent = 0; raf = requestAnimationFrame(image); }
  if (!oui) { tourne = false; cancelAnimationFrame(raf); }      // jamais deux boucles à la fois
}
export const etatJeep = () => jeep.vit;
