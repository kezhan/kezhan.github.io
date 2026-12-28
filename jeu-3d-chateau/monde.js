// Le château fort — le monde en 3D : le rendu, la lumière, les matières (dessinées ici, sans aucune image à
// charger), le château et son pays (modeles/chateau.glb, fabriqué par outils/chateau.py), l'eau, les drapeaux,
// la fumée, les nuages. Le jeu (jeu.js) pilote ce monde ; il ne sait rien de three.js en dehors de ce fichier.
// Repère : x vers l'est, y vers le haut, z vers le sud (la porte du château regarde +z).
import * as THREE from './lib/three-gltf.min.js';
import { cherche, ajuste } from './chargeur.js';

export { THREE };
export const V3 = THREE.Vector3;
export const calme = matchMedia('(prefers-reduced-motion: reduce)').matches;
const Q = new URLSearchParams(location.search);
const borne = (x, a, b) => Math.max(a, Math.min(b, x));
const doux = t => { t = borne(t, 0, 1); return t * t * (3 - 2 * t); };

export const M = {
  rendu: null, scene: null, cam: null, chateau: null, zones: {}, pieces: {}, temps: 0, qualite: 0,
  ombreSale: 3, pont: 0, herse: 0, eau: null, surImage: []
};

// ------------------------------------------------------------------ les textures, dessinées au chargement
function alea(g) { let s = g >>> 0; return () => { s = (s * 1664525 + 1013904223) >>> 0; return s / 4294967296; }; }
function toile(t, f) {
  const c = document.createElement('canvas'); c.width = c.height = t;
  f(c.getContext('2d'), t); return c;
}
function texture(c, metres, aniso = 4) {
  const x = new THREE.CanvasTexture(c);
  x.wrapS = x.wrapT = THREE.RepeatWrapping; x.repeat.set(1 / metres, 1 / metres);
  x.colorSpace = THREE.SRGBColorSpace; x.anisotropy = aniso;
  return x;
}
function grain(x, t, r, n, a = .06) {
  for (let i = 0; i < n; i++) {
    const v = r() < .5 ? 0 : 255;
    x.fillStyle = `rgba(${v},${v},${v},${r() * a})`;
    const s = 1 + r() * 3; x.fillRect(r() * t, r() * t, s, s);
  }
}
const gris = (v, a = 1) => `rgba(${v | 0},${v | 0},${(v * .97) | 0},${a})`;

function texPierre() {       // un appareil de pierres de taille : 8 assises de 50 cm sur 4 m
  const haut = toile(512, (x, t) => { x.fillStyle = '#000'; x.fillRect(0, 0, t, t); });
  const hx = haut.getContext('2d');
  const c = toile(512, (x, t) => {
    const r = alea(7);
    x.fillStyle = gris(150); x.fillRect(0, 0, t, t);
    const rangs = 8, h = t / rangs;
    for (let j = 0; j < rangs; j++) {
      let u = -r() * 60;
      while (u < t) {
        const w = 62 + r() * 62, v = 216 + r() * 38, ch = r() * 12 - 6;
        for (const dx of [0, t]) {
          x.fillStyle = `rgb(${v + ch | 0},${v | 0},${v - ch * 1.4 | 0})`;
          x.fillRect(u + 2 - dx + t * (u + w > t && dx ? 0 : 0), j * h + 2, w - 4, h - 4);
          hx.fillStyle = gris(215 + r() * 40); hx.fillRect(u + 3 - dx, j * h + 3, w - 6, h - 6);
          const g = x.createLinearGradient(0, j * h, 0, j * h + h);
          g.addColorStop(0, 'rgba(255,255,255,.10)'); g.addColorStop(.75, 'rgba(0,0,0,0)'); g.addColorStop(1, 'rgba(0,0,0,.14)');
          x.fillStyle = g; x.fillRect(u + 2 - dx, j * h + 2, w - 4, h - 4);
        }
        u += w;
      }
    }
    grain(x, t, r, 2600, .07);
  });
  return { map: texture(c, 4), bump: texture(haut, 4) };
}
function texEcailles(seme, rangs, larg, clair) {   // ardoises ou tuiles : des rangs décalés, chaque rang ombre le suivant
  return texture(toile(256, (x, t) => {
    const r = alea(seme), h = t / rangs;
    x.fillStyle = gris(120); x.fillRect(0, 0, t, t);
    for (let j = 0; j < rangs; j++) {
      const n = Math.round(t / larg), w = t / n, dec = (j % 2) * w / 2;
      for (let i = -1; i <= n; i++) {
        const v = clair - 30 + r() * 45;
        x.fillStyle = gris(v); x.fillRect(i * w + dec + 1, j * h, w - 2, h);
      }
      const g = x.createLinearGradient(0, j * h, 0, j * h + h);     // v monte vers le faîte : le bas de l'image est le bas du toit
      g.addColorStop(0, 'rgba(0,0,0,.42)'); g.addColorStop(.22, 'rgba(0,0,0,0)'); g.addColorStop(1, 'rgba(255,255,255,.10)');
      x.fillStyle = g; x.fillRect(0, j * h, t, h);
    }
    grain(x, t, r, 900, .06);
  }), 2);
}
function texChaume() {
  return texture(toile(256, (x, t) => {
    const r = alea(31);
    x.fillStyle = gris(215); x.fillRect(0, 0, t, t);
    for (let i = 0; i < 1500; i++) {
      const v = 150 + r() * 105; x.fillStyle = gris(v, .55);
      x.fillRect(r() * t, r() * t, 1 + r() * 1.5, 14 + r() * 40);
    }
    for (let j = 0; j < 3; j++) {
      const g = x.createLinearGradient(0, j * t / 3, 0, (j + 1) * t / 3);
      g.addColorStop(0, 'rgba(0,0,0,.3)'); g.addColorStop(.3, 'rgba(0,0,0,0)');
      x.fillStyle = g; x.fillRect(0, j * t / 3, t, t / 3);
    }
  }), 2.4);
}
function texBois() {          // des planches de 25 cm
  return texture(toile(256, (x, t) => {
    const r = alea(11), n = 8, h = t / n;
    for (let j = 0; j < n; j++) {
      const v = 205 + r() * 45; x.fillStyle = gris(v); x.fillRect(0, j * h, t, h);
      for (let i = 0; i < 26; i++) { x.fillStyle = gris(120 + r() * 60, .22); x.fillRect(r() * t, j * h + r() * h, 30 + r() * 120, 1); }
      x.fillStyle = 'rgba(0,0,0,.5)'; x.fillRect(0, j * h, t, 2);
      x.fillStyle = 'rgba(255,255,255,.12)'; x.fillRect(0, j * h + 2, t, 1);
      const u = r() * t; x.fillStyle = 'rgba(0,0,0,.55)'; x.fillRect(u, j * h + 1, 2, h);
    }
  }), 2);
}
function texBruit(seme, base, ecart, taches, metres) {
  return texture(toile(256, (x, t) => {
    const r = alea(seme);
    x.fillStyle = gris(base); x.fillRect(0, 0, t, t);
    for (let i = 0; i < taches; i++) {
      const u = r() * t, v = r() * t, s = 8 + r() * 34, c = base + (r() - .5) * 2 * ecart;
      for (const [dx, dy] of [[0, 0], [t, 0], [0, t], [t, t], [-t, 0], [0, -t]]) {
        const g = x.createRadialGradient(u + dx, v + dy, 0, u + dx, v + dy, s);
        g.addColorStop(0, gris(c, .5)); g.addColorStop(1, gris(c, 0));
        x.fillStyle = g; x.fillRect(u + dx - s, v + dy - s, s * 2, s * 2);
      }
    }
    grain(x, t, r, 2200, .08);
  }), metres);
}
function texHerbe() {
  return texture(toile(256, (x, t) => {
    const r = alea(5);
    x.fillStyle = gris(222); x.fillRect(0, 0, t, t);
    for (let i = 0; i < 260; i++) {
      const u = r() * t, v = r() * t, s = 6 + r() * 26, c = 222 + (r() - .5) * 60;
      for (const [dx, dy] of [[0, 0], [t, 0], [0, t], [t, t], [-t, 0], [0, -t]]) {
        const g = x.createRadialGradient(u + dx, v + dy, 0, u + dx, v + dy, s);
        g.addColorStop(0, gris(c, .45)); g.addColorStop(1, gris(c, 0));
        x.fillStyle = g; x.fillRect(u + dx - s, v + dy - s, s * 2, s * 2);
      }
    }
    for (let i = 0; i < 3200; i++) { x.fillStyle = gris(r() < .5 ? 255 : 150, .16); x.fillRect(r() * t, r() * t, 1, 2 + r() * 3); }
  }), 7);
}
function texSillons(seme, metres, contraste) {
  return texture(toile(128, (x, t) => {
    const r = alea(seme), n = 8, w = t / n;
    for (let i = 0; i < n; i++) {
      const g = x.createLinearGradient(i * w, 0, (i + 1) * w, 0);
      g.addColorStop(0, gris(255 - contraste)); g.addColorStop(.5, gris(255)); g.addColorStop(1, gris(255 - contraste));
      x.fillStyle = g; x.fillRect(i * w, 0, w, t);
    }
    grain(x, t, r, 1500, .12);
  }), metres);
}
function texOndes() {         // une carte de normales pour les rides de l'eau
  const t = 128, c = document.createElement('canvas'); c.width = c.height = t;
  const x = c.getContext('2d'), im = x.createImageData(t, t), r = alea(3);
  const ondes = [];
  for (let i = 0; i < 9; i++) ondes.push([Math.round(r() * 4 + 1) * (r() < .5 ? -1 : 1), Math.round(r() * 4 + 1), r() * 6.28, .5 + r() * .6]);
  for (let j = 0; j < t; j++) for (let i = 0; i < t; i++) {
    let dx = 0, dy = 0;
    for (const [a, b, p, k] of ondes) { const cs = Math.cos((a * i + b * j) / t * 6.2832 + p) * k; dx += cs * a; dy += cs * b; }
    const n = new V3(-dx * .05, -dy * .05, 1).normalize(), o = (j * t + i) * 4;
    im.data[o] = (n.x * .5 + .5) * 255; im.data[o + 1] = (n.y * .5 + .5) * 255; im.data[o + 2] = (n.z * .5 + .5) * 255; im.data[o + 3] = 255;
  }
  x.putImageData(im, 0, 0);
  const tx = new THREE.CanvasTexture(c); tx.wrapS = tx.wrapT = THREE.RepeatWrapping; tx.repeat.set(1 / 13, 1 / 13);
  return tx;
}

// ------------------------------------------------------------------ les matières
const TEX = {};
const recettes = {
  pierre: () => ({ map: TEX.pierre.map, bumpMap: TEX.pierre.bump, bumpScale: 1.6, roughness: .93 }),
  ardoise: () => ({ map: TEX.ardoise, roughness: .55, metalness: .12 }),
  tuile: () => ({ map: TEX.tuile, roughness: .85 }),
  chaume: () => ({ map: TEX.chaume, roughness: 1 }),
  bois: () => ({ map: TEX.bois, roughness: .86 }),
  crepi: () => ({ map: TEX.crepi, roughness: .95 }),
  herbe: () => ({ map: TEX.herbe, roughness: 1 }),
  terre: () => ({ map: TEX.terre, roughness: 1, polygonOffset: true, polygonOffsetFactor: -2, polygonOffsetUnits: -2 }),
  ble: () => ({ map: TEX.ble, roughness: 1 }),
  labour: () => ({ map: TEX.labour, roughness: 1, polygonOffset: true, polygonOffsetFactor: -2, polygonOffsetUnits: -2 }),
  fer: () => ({ roughness: .42, metalness: .55 }),
  uni: () => ({ roughness: .86 }),
  tissu: () => ({ roughness: .95 }),
  peau: () => ({ roughness: .7 }),
  feuillage: () => ({ roughness: .95 }),
  bois_uni: () => ({ roughness: .9 }),
  pierre_uni: () => ({ roughness: .95 }),
  toile: () => ({ roughness: 1, side: THREE.DoubleSide }),
  eau_calme: () => ({ roughness: .12, metalness: .2 }),
  feu: () => ({ emissive: 0xff6a1a, emissiveIntensity: 2.2, roughness: 1 })
};
const cache = {};
export function matiere(nom, zone = '') {
  const cle = nom + '|' + zone;
  if (cache[cle]) return cache[cle];
  let m;
  if (nom === 'sombre') m = new THREE.MeshBasicMaterial({ vertexColors: true });
  else if (nom === 'eau') {
    m = new THREE.MeshStandardMaterial({ color: 0x3f8196, roughness: .2, metalness: .3, normalMap: TEX.ondes, normalScale: new THREE.Vector2(.22, .22), transparent: true, opacity: .88 });
  } else m = new THREE.MeshStandardMaterial(Object.assign({ vertexColors: true }, (recettes[nom] || recettes.uni)()));
  m.name = nom; m.userData.zone = zone;
  return cache[cle] = m;
}

// ------------------------------------------------------------------ les zones du château
const ZONE = [
  [/^(tour_|tourjeu_|toit_(so|se|ne|no)$)/, 'tour'], [/^(chatelet|toit_g)/, 'chatelet'], [/^rempart/, 'rempart'], [/^hourds/, 'hourds'],
  [/^herse/, 'herse'], [/^pont/, 'pont'], [/^(donjon|toit_donjon)/, 'donjon'], [/^logis/, 'logis'], [/^puits/, 'puits'], [/^forge/, 'forge'],
  [/^ecurie/, 'ecurie'], [/^cour/, 'cour'], [/^eau/, 'douves'], [/^village/, 'village'], [/^champs/, 'champs'], [/^fondations/, 'fondations'], [/^siege/, 'siege']
];
const zoneDe = nom => { for (const [re, z] of ZONE) if (re.test(nom)) return z; return ''; };

export function habille(racine, zone, ombre = true) {
  racine.traverse(o => {
    if (!o.isMesh) return;
    o.material = matiere(o.material.name, zone);
    const nom = o.material.name;
    o.castShadow = ombre && !['sombre', 'eau', 'terre', 'labour', 'herbe', 'feu', 'eau_calme'].includes(nom);
    o.receiveShadow = nom !== 'sombre' && nom !== 'feu';
    if (zone) o.userData.zone = zone;
  });
}

// ------------------------------------------------------------------ le ciel, la lumière
let hemi, soleil, appoint, ciel, nuages, fumee, drapeaux = [], chaines = [];

function fabriqueCiel() {
  const g = new THREE.SphereGeometry(900, 32, 16), p = g.attributes.position, c = new Float32Array(p.count * 3);
  const haut = new THREE.Color('#3b86d6'), bas = new THREE.Color('#cfe6f7'), sol = new THREE.Color('#9fbf86'), dore = new THREE.Color('#ffe9c4'), k = new THREE.Color();
  const vs = new V3(-.55, .5, .62).normalize(), d = new V3();
  for (let i = 0; i < p.count; i++) {
    d.set(p.getX(i), p.getY(i), p.getZ(i)).normalize();
    if (d.y >= 0) k.copy(bas).lerp(haut, Math.pow(d.y, .5)); else k.copy(bas).lerp(sol, borne(-d.y * 8, 0, 1));
    const s = Math.pow(borne(d.dot(vs), 0, 1), 6);
    k.lerp(dore, s * .55);
    c.set([k.r, k.g, k.b], i * 3);
  }
  g.setAttribute('color', new THREE.BufferAttribute(c, 3));
  ciel = new THREE.Mesh(g, new THREE.MeshBasicMaterial({ vertexColors: true, side: THREE.BackSide, fog: false, depthWrite: false }));
  ciel.renderOrder = -2; ciel.frustumCulled = false;
  M.scene.add(ciel);
}
function fabriqueNuages() {
  const r = alea(42), geo = new THREE.IcosahedronGeometry(1, 2);
  const mat = new THREE.MeshLambertMaterial({ color: 0xffffff, emissive: 0xbfd0e6, emissiveIntensity: .55, fog: false });
  const boules = [];
  for (let n = 0; n < 11; n++) {
    const a = r() * 6.283, d = 260 + r() * 330, y = 105 + r() * 70, e = 16 + r() * 16;
    for (let k = 0; k < 6; k++) boules.push({ a, d, y, dx: (k - 2.5) * e * .62 + (r() - .5) * 6, dy: (r() - .3) * e * .28, dz: (r() - .5) * e * .5, sx: e * (.7 + r() * .5), sy: e * (.38 + r() * .2) });
  }
  nuages = new THREE.InstancedMesh(geo, mat, boules.length);
  nuages.userData.b = boules; nuages.frustumCulled = false; nuages.renderOrder = -1;
  M.scene.add(nuages); bougeNuages(0);
}
const mtx = new THREE.Matrix4(), qd = new THREE.Quaternion(), ech = new V3(), pos = new V3();
function bougeNuages(t) {
  nuages.userData.b.forEach((b, i) => {
    const a = b.a + t * .0035;
    pos.set(Math.sin(a) * b.d + b.dx * Math.cos(a), b.y + b.dy, Math.cos(a) * b.d - b.dx * Math.sin(a) + b.dz);
    ech.set(b.sx, b.sy, b.sx * .8);
    nuages.setMatrixAt(i, mtx.compose(pos, qd, ech));
  });
  nuages.instanceMatrix.needsUpdate = true;
}

function pointDoux() {
  const c = document.createElement('canvas'); c.width = c.height = 64;
  const x = c.getContext('2d'), g = x.createRadialGradient(32, 32, 0, 32, 32, 32);
  g.addColorStop(0, 'rgba(255,255,255,1)'); g.addColorStop(.4, 'rgba(255,255,255,.55)'); g.addColorStop(1, 'rgba(255,255,255,0)');
  x.fillStyle = g; x.fillRect(0, 0, 64, 64);
  return new THREE.CanvasTexture(c);
}
let texPoint;
function fabriqueFumee() {
  const sources = [new V3(-17.8, 7.6, 9), new V3(-10.9, 6.5, 50.5), new V3(14.3, 7.1, 65.7)];
  const N = sources.length * 12, g = new THREE.BufferGeometry();
  g.setAttribute('position', new THREE.BufferAttribute(new Float32Array(N * 3), 3));
  g.setAttribute('vie', new THREE.BufferAttribute(new Float32Array(N), 1));
  const mat = new THREE.ShaderMaterial({
    transparent: true, depthWrite: false, uniforms: { carte: { value: texPoint }, echelle: { value: 1 } },
    vertexShader: 'attribute float vie; varying float v; uniform float echelle; void main(){ v = vie; vec4 p = modelViewMatrix * vec4(position, 1.0); gl_PointSize = echelle * (1.2 + vie * 3.2) / -p.z; gl_Position = projectionMatrix * p; }',
    fragmentShader: 'uniform sampler2D carte; varying float v; void main(){ float a = texture2D(carte, gl_PointCoord).a * (1.0 - v) * min(1.0, v * 5.0) * 0.5; gl_FragColor = vec4(vec3(0.93, 0.92, 0.9), a); }'
  });
  fumee = new THREE.Points(g, mat);
  fumee.userData = { sources, N }; fumee.frustumCulled = false; fumee.renderOrder = 2;
  M.scene.add(fumee); M.fumee = fumee;
}
function bougeFumee(t) {
  const { sources, N } = fumee.userData, p = fumee.geometry.attributes.position.array, v = fumee.geometry.attributes.vie.array;
  for (let i = 0; i < N; i++) {
    const s = sources[i % sources.length], ph = ((t * .07 + i * .0773) % 1 + 1) % 1, h = ph * 10;
    p[i * 3] = s.x + h * .5 + Math.sin(i * 12.9 + t * .5) * ph * 1.2; p[i * 3 + 1] = s.y + h; p[i * 3 + 2] = s.z + Math.cos(i * 7.3 + t * .4) * ph * 1.2 - h * .2;
    v[i] = ph;
  }
  fumee.geometry.attributes.position.needsUpdate = fumee.geometry.attributes.vie.needsUpdate = true;
  fumee.material.uniforms.echelle.value = M.rendu.domElement.height * 1.1;
}

let texDrapeau;
function fabriqueDrapeau(x, y, z) {      // les couleurs du seigneur (inventées) : rouge, au chevron d'or
  if (!texDrapeau) {
    texDrapeau = new THREE.CanvasTexture(toile(128, (c, t) => {
      c.fillStyle = '#b3262b'; c.fillRect(0, 0, t, t);
      c.strokeStyle = '#e8b93c'; c.lineWidth = 20; c.lineJoin = 'miter';
      c.beginPath(); c.moveTo(-10, 104); c.lineTo(64, 36); c.lineTo(138, 104); c.stroke();
    }));
    texDrapeau.colorSpace = THREE.SRGBColorSpace;
  }
  const g = new THREE.PlaneGeometry(3.0, 1.8, 12, 4);
  g.translate(1.5, 0, 0);
  g.userData.x0 = Float32Array.from(g.attributes.position.array);
  const m = new THREE.Mesh(g, new THREE.MeshStandardMaterial({ map: texDrapeau, side: THREE.DoubleSide, roughness: .9 }));
  m.position.set(x, y, z); m.castShadow = true; m.rotation.y = .5;
  M.chateau.add(m); drapeaux.push(m);
  return m;
}
function bougeDrapeaux(t) {
  for (const [n, m] of drapeaux.entries()) {
    const p = m.geometry.attributes.position, x0 = m.geometry.userData.x0;
    for (let i = 0; i < p.count; i++) {
      const x = x0[i * 3], y = x0[i * 3 + 1], w = x / 3;
      p.setZ(i, Math.sin(x * 2.1 - t * 5.2 + n) * .28 * w + Math.sin(x * 4.3 - t * 7.1 + y) * .08 * w);
      p.setY(i, y - w * w * .22 + Math.sin(x * 1.7 - t * 4 + n) * .06 * w);
    }
    p.needsUpdate = true; m.geometry.computeVertexNormals();
  }
}

// ------------------------------------------------------------------ le pont-levis, sa herse, ses chaînes
const PONT_LEVE = -1.42;
export function posePont(k) {        // 0 = baissé, 1 = levé
  M.pont = k; M.pieces.pont.rotation.x = PONT_LEVE * k; M.ombreSale = 2; tendChaines();
}
export function poseHerse(k) {       // 0 = baissée (fermée), 1 = levée (ouverte)
  M.herse = k; M.pieces.herse.position.y = 5.15 * k; M.ombreSale = 2;
}
const va = new V3(), vb = new V3(), haut = new V3(0, 1, 0);
function tendChaines() {
  M.pieces.pont.updateMatrixWorld();
  chaines.forEach((c, i) => {
    const sx = i ? 1 : -1;
    va.set(sx * 1.55, 6.25, 23.45);
    vb.set(sx * 1.9, .3, 5.55).applyMatrix4(M.pieces.pont.matrix);
    c.position.copy(va).add(vb).multiplyScalar(.5);
    const d = vb.clone().sub(va), l = d.length();
    c.scale.set(1, l, 1); c.quaternion.setFromUnitVectors(haut, d.normalize());
    c.visible = l > .8;
  });
}

// ------------------------------------------------------------------ la mise en place
export function creeRendu(toile_) {
  const r = new THREE.WebGLRenderer({ canvas: toile_, antialias: true, powerPreference: 'high-performance', preserveDrawingBuffer: Q.has('photo') });
  r.shadowMap.enabled = true; r.shadowMap.type = THREE.PCFShadowMap; r.shadowMap.autoUpdate = false;
  r.toneMapping = THREE.ACESFilmicToneMapping; r.toneMappingExposure = 1.02;
  M.rendu = r;
  M.scene = new THREE.Scene();
  M.scene.fog = new THREE.Fog(0xcfe6f7, 190, 760);
  M.cam = new THREE.PerspectiveCamera(34, 1, 1, 2000);
  hemi = new THREE.HemisphereLight(0xcfe4ff, 0x8a8f62, 1.05); M.scene.add(hemi);
  soleil = new THREE.DirectionalLight(0xfff0d2, 3.3); soleil.castShadow = true;
  soleil.position.set(-95, 120, 105); soleil.target.position.set(0, 0, 18);
  const o = soleil.shadow; o.bias = -.0004; o.normalBias = .12; o.radius = 3;
  const c = o.camera; c.left = -78; c.right = 78; c.top = 66; c.bottom = -70; c.near = 20; c.far = 420; c.updateProjectionMatrix();
  M.scene.add(soleil, soleil.target);
  appoint = new THREE.DirectionalLight(0xa9c8ff, .5); appoint.position.set(80, 60, -90); M.scene.add(appoint);
  regleQualite(Q.has('q') ? +Q.get('q') : 0);
  return r;
}
export function regleQualite(n) {
  M.qualite = n;
  const pr = Q.has('pr') ? +Q.get('pr') : Math.min(window.devicePixelRatio || 1, [1.5, 1.25, 1][n]);
  M.rendu.setPixelRatio(pr);
  const t = [2048, 1024, 512][n];
  if (soleil.shadow.mapSize.x !== t) { soleil.shadow.mapSize.set(t, t); if (soleil.shadow.map) { soleil.shadow.map.dispose(); soleil.shadow.map = null; } }
  if (nuages) nuages.visible = n < 2;
  M.ombreSale = 3;
  taille();
}
export function taille() {
  const w = window.innerWidth, h = window.innerHeight;
  ajuste(M.rendu, w, h); M.cam.aspect = w / h;
  M.cam.fov = w < h ? 46 : 34;            // écran debout : on ouvre l'angle pour garder le château entier
  M.cam.updateProjectionMatrix();
}

export async function construis(avance) {
  TEX.pierre = texPierre(); TEX.ardoise = texEcailles(21, 7, 30, 215); TEX.tuile = texEcailles(22, 6, 22, 222);
  TEX.chaume = texChaume(); TEX.bois = texBois(); TEX.crepi = texBruit(13, 232, 16, 120, 3); TEX.herbe = texHerbe();
  TEX.terre = texBruit(14, 225, 26, 200, 5); TEX.ble = texSillons(15, 1.6, 46); TEX.labour = texSillons(16, 2.4, 60); TEX.ondes = texOndes();
  texPoint = pointDoux();
  fabriqueCiel(); fabriqueNuages();
  const g = await new THREE.GLTFLoader().parseAsync(await cherche('modeles/chateau.entree.glb.gz', avance), '');
  const racine = g.scene; M.chateau = racine;
  const protos = {}, plants = {};
  for (const o of [...racine.children]) {
    const mi = /^I_(.+)_\d+$/.exec(o.name);
    if (mi) { (plants[mi[1]] = plants[mi[1]] || []).push(o); racine.remove(o); continue; }
    if (/^(arbre_|sapin|buisson|rocher)/.test(o.name)) { protos[o.name] = o; racine.remove(o); continue; }
    const z = zoneDe(o.name);
    habille(o, z);
    M.pieces[o.name] = o;
    if (z) (M.zones[z] = M.zones[z] || []).push(o);
  }
  // les arbres : un seul maillage par modèle, planté des dizaines de fois
  for (const nom in plants) {
    const proto = protos[nom]; if (!proto) continue;
    habille(proto, '');
    proto.traverse(m => {
      if (!m.isMesh) return;
      const im = new THREE.InstancedMesh(m.geometry, m.material, plants[nom].length);
      plants[nom].forEach((p, i) => { p.updateMatrix(); im.setMatrixAt(i, p.matrix); });
      im.castShadow = true; im.receiveShadow = true; im.frustumCulled = false; im.raycast = () => {};
      racine.add(im);
    });
  }
  M.eau = M.pieces.eau; M.eau.renderOrder = 1;
  M.pieces.siege.visible = false; M.pieces.fondations.visible = false;
  M.scene.add(racine);
  // les chaînes du pont-levis
  const gc = new THREE.CylinderGeometry(.055, .055, 1, 5), mc = matiere('fer');
  for (let i = 0; i < 2; i++) { const c = new THREE.Mesh(gc, mc); c.castShadow = true; racine.add(c); chaines.push(c); }
  posePont(0); poseHerse(1);
  fabriqueDrapeau(-20, 25.25 - 1.0, -20); fabriqueDrapeau(20, 25.25 - 1.0, -20); fabriqueDrapeau(-10.9, 37.05 - 1.05, -11.9);
  M.drapeaux = drapeaux; M.chaines = chaines;
  fabriqueFumee();
  // un reflet de ciel pour l'eau et le métal
  try {
    const pm = new THREE.PMREMGenerator(M.rendu), sc = new THREE.Scene();
    sc.add(ciel.clone());
    M.scene.environment = pm.fromScene(sc, 0, 1, 1500).texture; M.scene.environmentIntensity = .38;
    pm.dispose();
  } catch (e) {}
}

// ------------------------------------------------------------------ faire briller une zone
const lueurs = new Map();
// le soir tombe (0 = plein jour, 1 = crépuscule)
const JOUR = new THREE.Color(0xfff0d2), SOIR = new THREE.Color(0xff9a52);
export function soir(k) {
  M.soir = k;
  soleil.intensity = 3.3 * (1 - .62 * k); soleil.color.copy(JOUR).lerp(SOIR, k);
  hemi.intensity = 1.05 * (1 - .45 * k); appoint.intensity = .5 * (1 - .3 * k);
  M.rendu.toneMappingExposure = 1.02 * (1 - .3 * k);
}
export function brille(zone, force = 1, couleur = 0xffd35a) {
  lueurs.set(zone, { force, couleur: new THREE.Color(couleur) });
}
export function eteins(zone) {
  const quoi = zone ? [zone] : [...lueurs.keys()];
  for (const z of quoi) {
    lueurs.delete(z);
    for (const k in cache) if (cache[k].userData.zone === z && cache[k].emissive && cache[k].name !== 'feu') { cache[k].emissive.setRGB(0, 0, 0); }
  }
}
function bougeLueurs(t) {
  for (const [z, l] of lueurs) {
    const k = (.16 + .14 * Math.sin(t * 5.5)) * l.force;
    for (const c in cache) { const m = cache[c]; if (m.userData.zone === z && m.emissive && m.name !== 'feu') { m.emissive.copy(l.couleur); m.emissiveIntensity = k; } }
  }
}

// ------------------------------------------------------------------ chaque image
export function image(dt) {
  M.temps += dt;
  const t = M.temps;
  if (!calme) {
    bougeDrapeaux(t); bougeFumee(t);
    if (nuages.visible) bougeNuages(t);
    TEX.ondes.offset.set(t * .012, t * .02);
    const f = matiere('feu'); f.emissiveIntensity = 2 + .7 * Math.sin(t * 9) * Math.sin(t * 5.3);
  }
  bougeLueurs(t);
  for (const f of M.surImage) f(dt, t);
  if (M.ombreSale > 0) { M.rendu.shadowMap.needsUpdate = true; M.ombreSale--; }
  M.rendu.render(M.scene, M.cam);
}

// ------------------------------------------------------------------ toucher : quelle zone est sous le doigt ?
const rayon = new THREE.Raycaster();
export function vise(x, y, cibles) {
  rayon.setFromCamera(new THREE.Vector2(x / innerWidth * 2 - 1, -(y / innerHeight) * 2 + 1), M.cam);
  const h = rayon.intersectObjects(cibles || [M.chateau], true).filter(i => { for (let o = i.object; o; o = o.parent) if (!o.visible) return false; return true; });
  if (!h.length) return null;
  const i = h[0];
  let o = i.object, zone = '', perso = null;
  for (; o; o = o.parent) { if (!zone && o.userData.zone) zone = o.userData.zone; if (!perso && o.userData.perso) perso = o.userData.perso; }
  if (!zone && i.object.material && i.object.material.name === 'herbe' && Math.abs(i.point.x) < 18.8 && Math.abs(i.point.z) < 18.8) zone = 'cour';
  return { zone, perso, point: i.point, objet: i.object };
}
export function ecran(p) {
  const v = p.clone().project(M.cam);
  return { x: (v.x + 1) / 2 * innerWidth, y: (1 - v.y) / 2 * innerHeight, devant: v.z < 1 };
}
