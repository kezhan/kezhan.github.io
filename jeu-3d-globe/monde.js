/* Le globe des explorateurs : la Terre en 3D.
 *
 * Une sphère dont le relief est poussé vers le haut (textures/relief.png), éclairée par un Soleil fixe :
 * faire tourner le globe, c'est faire tourner la Terre, et le jour et la nuit se déplacent comme en vrai.
 * Par-dessus : les nuages, le halo de l'air, un petit avion qui vole d'un lieu à l'autre, des voiliers,
 * les animaux, et tout ce que le jeu fait briller (contours des pays, fleuves, équateur, anneau d'aide).
 */
import * as T from './moteur/three.min.js';
import { PAYS, FLEUVES } from './terre.js';

const RAD = Math.PI / 180;
export const HAUT = 0.04;            // hauteur du plus haut relief, en rayons de Terre (très exagérée, pour qu'on la voie)
const AZIMUT = 66;                   // en degrés : le Soleil est à droite de la caméra, la nuit se voit sur le bord gauche
const INCLINAISON = 23.4;            // l'axe de la Terre est penché de 23,4 degrés

/** Du couple latitude/longitude (en degrés) vers un point de la sphère. */
export function vers(lat, lon, r = 1, v = new T.Vector3()) {
  const a = lat * RAD, o = lon * RAD;
  return v.set(Math.cos(a) * Math.cos(o) * r, Math.sin(a) * r, -Math.cos(a) * Math.sin(o) * r);
}
export function latLon(v) {
  const r = v.length() || 1;
  return {lat: Math.asin(Math.max(-1, Math.min(1, v.y / r))) / RAD, lon: Math.atan2(-v.z, v.x) / RAD};
}
/** Écart en degrés entre deux lieux, le long de la sphère. */
export function ecart(lat1, lon1, lat2, lon2) {
  const a = vers(lat1, lon1), b = vers(lat2, lon2);
  return Math.acos(Math.max(-1, Math.min(1, a.dot(b)))) / RAD;
}

export function webglPossible() {
  try { const c = document.createElement('canvas'); return !!(window.WebGL2RenderingContext && c.getContext('webgl2')); }
  catch (e) { return false; }
}

const doux = t => t * t * (3 - 2 * t);

/* ---------------------------------------------------------------- les matières ---- */
const SOMMET_TERRE = `
uniform sampler2D tRelief; uniform float uHaut;
varying vec2 vUv; varying vec3 vPos;
void main() {
  vUv = uv; vPos = normalize(position);
  float h = texture2D(tRelief, uv).r;
  gl_Position = projectionMatrix * modelViewMatrix * vec4(position * (1.0 + h * uHaut), 1.0);
}`;
const PEAU_TERRE = `
uniform sampler2D tTerre, tRelief, tNuages, tLumieres;
uniform vec3 uSoleil, uOeil; uniform float uDecal, uSimple;
varying vec2 vUv; varying vec3 vPos;
void main() {
  vec3 n = normalize(vPos);
  vec3 V = normalize(uOeil - vPos);
  float h = texture2D(tRelief, vUv).r;
  vec3 est = normalize(cross(vec3(0.0, 1.0, 0.0), n) + vec3(1e-5, 0.0, 0.0)), nord = cross(n, est);
  float cl = max(0.25, length(n.xz));
  vec3 nb = n; float nu = 0.0;
  float d = dot(n, uSoleil);
  if (uSimple < 0.5) {
    vec2 e = vec2(1.0 / 1024.0, 1.0 / 512.0);
    float hx = texture2D(tRelief, vUv + vec2(e.x, 0.0)).r - texture2D(tRelief, vUv - vec2(e.x, 0.0)).r;
    float hy = texture2D(tRelief, vUv + vec2(0.0, e.y)).r - texture2D(tRelief, vUv - vec2(0.0, e.y)).r;
    nb = normalize(n - 2.4 * (hx / cl * est + hy * nord));
    vec3 st = uSoleil - n * d;                       // l'ombre des nuages tombe du côté opposé au Soleil
    vec2 duv = vec2(dot(st, est) / cl / 6.2832, dot(st, nord) / 3.1416) * 0.014;
    nu = texture2D(tNuages, vUv + duv - vec2(uDecal, 0.0)).r;
  }
  float jour = smoothstep(-0.12, 0.16, d);
  float diff = clamp((dot(nb, uSoleil) + 0.12) / 1.12, 0.0, 1.0);
  float ombre = 1.0 - 0.5 * nu;
  vec3 c = texture2D(tTerre, vUv).rgb;
  float mer = 1.0 - smoothstep(0.0, 0.05, h);
  vec3 H = normalize(uSoleil + V);
  float nh = max(dot(n, H), 0.0);
  float reflet = (pow(nh, 90.0) * 0.7 + pow(nh, 14.0) * 0.12) * mer;
  vec3 chaud = mix(vec3(1.0, 0.5, 0.26), vec3(1.0, 0.97, 0.92), smoothstep(-0.02, 0.38, d));
  vec3 jourC = c * (vec3(0.19, 0.23, 0.32) + diff * ombre * chaud * 1.3) + reflet * chaud * ombre;
  float lum = texture2D(tLumieres, vUv).r;
  vec3 nuitC = c * vec3(0.06, 0.1, 0.22) + vec3(1.0, 0.76, 0.4) * lum * 1.2;
  vec3 col = mix(nuitC, jourC, jour);
  float bord = pow(1.0 - max(dot(n, V), 0.0), 2.6);
  col += vec3(0.22, 0.5, 1.0) * bord * (0.16 + 0.62 * jour);
  gl_FragColor = vec4(col, 1.0);
  #include <colorspace_fragment>
}`;
const SOMMET_SIMPLE = `
varying vec2 vUv; varying vec3 vPos; varying vec3 vN; varying vec3 vM;
void main() {
  vUv = uv; vPos = normalize(position);
  vN = normalize(normalMatrix * normal); vM = normalize(mat3(modelMatrix) * normal);
  gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.0);
}`;
const PEAU_NUAGES = `
uniform sampler2D tNuages; uniform vec3 uSoleil; uniform float uOpacite;
varying vec2 vUv; varying vec3 vPos;
void main() {
  float a = texture2D(tNuages, vUv).r;
  float d = dot(normalize(vPos), uSoleil);
  float jour = smoothstep(-0.2, 0.25, d);
  vec3 col = mix(vec3(0.10, 0.14, 0.27), mix(vec3(1.0, 0.72, 0.5), vec3(1.0), smoothstep(0.0, 0.4, d)), jour);
  gl_FragColor = vec4(col, a * uOpacite * (0.55 + 0.45 * jour));
  #include <colorspace_fragment>
}`;
const PEAU_AIR = `
uniform vec3 uSoleilMonde;
varying vec3 vN; varying vec3 vM;
void main() {
  float i = pow(clamp(-vN.z / 0.5, 0.0, 1.0), 3.2);
  float cote = smoothstep(-0.55, 0.6, dot(vM, uSoleilMonde));
  gl_FragColor = vec4(vec3(0.3, 0.58, 1.0) * i * (0.22 + 0.9 * cote), 1.0);
  #include <colorspace_fragment>
}`;

/* ---------------------------------------------------------------- les petits modèles ---- */
const BOULE = new T.SphereGeometry(0.5, 22, 16), PETITE_BOULE = new T.SphereGeometry(0.5, 12, 8), TUBE = new T.CylinderGeometry(0.5, 0.5, 1, 14), CONE = new T.ConeGeometry(0.5, 1, 14);
const mat = (c, r = 0.72) => new T.MeshStandardMaterial({color: c, roughness: r, metalness: 0});
function piece(g, geo, m, p, s, rot) {
  if (geo === BOULE && Math.max(s[0], s[1], s[2]) <= 0.14) geo = PETITE_BOULE;       // un œil, une truffe : inutile d'y mettre 700 triangles
  const o = new T.Mesh(geo, m); o.position.set(p[0], p[1], p[2]); o.scale.set(s[0], s[1], s[2]);
  if (rot) o.rotation.set(rot[0], rot[1], rot[2]);
  g.add(o); return o;
}
function yeux(g, x, y, z, t = 0.05) { const noir = mat(0x10141c, 0.3); piece(g, BOULE, noir, [x, y, z], [t, t, t]); piece(g, BOULE, noir, [-x, y, z], [t, t, t]); }

/** Fondre toutes les pièces d'un modèle en un seul maillage (la couleur passe dans les sommets) : la carte
 *  graphique le dessine en une fois au lieu de vingt. sauf : un sous-groupe qui doit rester mobile (l'hélice). */
function fondre(g, o = {}) {
  g.updateMatrixWorld(true);
  const pos = [], nor = [], col = [], idx = [], v = new T.Vector3(), mn = new T.Matrix3(), garder = [];
  g.traverse(m => {
    if (!m.isMesh) return;
    for (let p = m; p && p !== g; p = p.parent) if (p === o.sauf) return;
    const geo = m.geometry, P = geo.attributes.position, N = geo.attributes.normal, base = pos.length / 3, c = m.material.color;
    mn.getNormalMatrix(m.matrixWorld);
    for (let i = 0; i < P.count; i++) {
      v.fromBufferAttribute(P, i).applyMatrix4(m.matrixWorld); pos.push(v.x, v.y, v.z);
      v.fromBufferAttribute(N, i).applyMatrix3(mn).normalize(); nor.push(v.x, v.y, v.z);
      col.push(c.r, c.g, c.b);
    }
    if (geo.index) for (let i = 0; i < geo.index.count; i++) idx.push(base + geo.index.getX(i)); else for (let i = 0; i < P.count; i++) idx.push(base + i);
  });
  if (o.sauf) garder.push(o.sauf);
  const geo = new T.BufferGeometry();
  geo.setAttribute('position', new T.Float32BufferAttribute(pos, 3)); geo.setAttribute('normal', new T.Float32BufferAttribute(nor, 3)); geo.setAttribute('color', new T.Float32BufferAttribute(col, 3));
  geo.setIndex(idx); geo.computeBoundingSphere();
  const r = new T.Group();
  r.add(new T.Mesh(geo, new T.MeshStandardMaterial({vertexColors: true, roughness: o.rugueux || 0.66, metalness: 0, side: o.deuxFaces ? T.DoubleSide : T.FrontSide})));
  garder.forEach(x => r.add(x));
  r.userData = g.userData;
  return r;
}

function faireAnimal(id) {
  const g = new T.Group(), corps = new T.Group(); g.add(corps);
  if (id === 'manchot') {
    const noir = mat(0x1b2230), blanc = mat(0xfdfdf8), orange = mat(0xff9a2e), jaune = mat(0xffd23c);
    piece(corps, BOULE, noir, [0, 0.42, 0], [0.58, 0.82, 0.5]);
    piece(corps, BOULE, blanc, [0, 0.39, 0.075], [0.46, 0.7, 0.42]);
    piece(corps, BOULE, noir, [0, 0.87, 0], [0.4, 0.38, 0.4]);
    piece(corps, BOULE, jaune, [0, 0.71, 0.1], [0.34, 0.13, 0.28]);
    piece(corps, BOULE, blanc, [0.095, 0.86, 0.11], [0.17, 0.2, 0.17]); piece(corps, BOULE, blanc, [-0.095, 0.86, 0.11], [0.17, 0.2, 0.17]);
    piece(corps, CONE, orange, [0, 0.83, 0.25], [0.1, 0.2, 0.09], [Math.PI / 2, 0, 0]);
    yeux(corps, 0.095, 0.9, 0.185, 0.05);
    piece(corps, BOULE, noir, [0.31, 0.45, 0], [0.1, 0.5, 0.26], [0, 0, 0.3]); piece(corps, BOULE, noir, [-0.31, 0.45, 0], [0.1, 0.5, 0.26], [0, 0, -0.3]);
    piece(corps, BOULE, orange, [0.12, 0.03, 0.1], [0.2, 0.07, 0.28]); piece(corps, BOULE, orange, [-0.12, 0.03, 0.1], [0.2, 0.07, 0.28]);
  } else if (id === 'ours') {
    const b = mat(0xf7f3e6), noir = mat(0x1b1b22, 0.4);
    piece(corps, BOULE, b, [0, 0.47, 0.02], [0.5, 0.48, 0.86]);
    piece(corps, BOULE, b, [0, 0.5, -0.24], [0.54, 0.54, 0.5]);
    piece(corps, BOULE, b, [0, 0.62, 0.5], [0.36, 0.34, 0.38]);
    piece(corps, BOULE, b, [0, 0.56, 0.69], [0.2, 0.17, 0.22]);
    piece(corps, BOULE, noir, [0, 0.59, 0.8], [0.08, 0.065, 0.06]);
    piece(corps, BOULE, b, [0.14, 0.79, 0.44], [0.11, 0.11, 0.07]); piece(corps, BOULE, b, [-0.14, 0.79, 0.44], [0.11, 0.11, 0.07]);
    yeux(corps, 0.1, 0.68, 0.65, 0.045);
    for (const [x, z] of [[0.17, 0.27], [-0.17, 0.27], [0.18, -0.3], [-0.18, -0.3]]) { piece(corps, TUBE, b, [x, 0.17, z], [0.18, 0.34, 0.18]); piece(corps, BOULE, b, [x, 0.03, z + 0.03], [0.2, 0.09, 0.24]); }
    piece(corps, BOULE, b, [0, 0.52, -0.5], [0.1, 0.1, 0.1]);
    corps.rotation.y = -0.85;
  } else if (id === 'lion') {
    const f = mat(0xe2a64e), cr = mat(0xf2d9a2), cri = mat(0x8a4b1c), noir = mat(0x3a2414, 0.4);
    piece(corps, BOULE, f, [0, 0.5, 0], [0.4, 0.42, 0.86]);
    piece(corps, BOULE, cri, [0, 0.72, 0.32], [0.6, 0.62, 0.34]);
    piece(corps, BOULE, cri, [0, 0.6, 0.22], [0.5, 0.55, 0.4]);
    piece(corps, BOULE, f, [0, 0.74, 0.44], [0.36, 0.36, 0.32]);
    piece(corps, BOULE, cr, [0, 0.67, 0.58], [0.21, 0.16, 0.16]);
    piece(corps, BOULE, noir, [0, 0.71, 0.66], [0.08, 0.06, 0.05]);
    piece(corps, BOULE, f, [0.16, 0.93, 0.4], [0.11, 0.11, 0.06]); piece(corps, BOULE, f, [-0.16, 0.93, 0.4], [0.11, 0.11, 0.06]);
    yeux(corps, 0.09, 0.8, 0.58, 0.045);
    for (const [x, z] of [[0.13, 0.27], [-0.13, 0.27], [0.13, -0.3], [-0.13, -0.3]]) { piece(corps, TUBE, f, [x, 0.17, z], [0.13, 0.34, 0.13]); piece(corps, BOULE, f, [x, 0.03, z + 0.03], [0.15, 0.08, 0.2]); }
    piece(corps, TUBE, f, [0, 0.62, -0.52], [0.05, 0.42, 0.05], [-0.9, 0, 0]);
    piece(corps, BOULE, cri, [0, 0.77, -0.7], [0.12, 0.12, 0.12]);
    corps.rotation.y = -0.8;
  } else {   // kangourou
    const f = mat(0xcb8a52), cl = mat(0xecd0a6), noir = mat(0x3a2414, 0.4);
    piece(corps, BOULE, f, [0, 0.56, 0], [0.38, 0.66, 0.44], [0.32, 0, 0]);
    piece(corps, BOULE, cl, [0, 0.52, 0.09], [0.28, 0.5, 0.32], [0.32, 0, 0]);
    piece(corps, BOULE, f, [0, 1.0, 0.2], [0.21, 0.21, 0.27]);
    piece(corps, BOULE, f, [0, 0.97, 0.36], [0.13, 0.12, 0.17]);
    piece(corps, BOULE, noir, [0, 0.98, 0.45], [0.06, 0.05, 0.04]);
    piece(corps, BOULE, f, [0.08, 1.2, 0.13], [0.075, 0.26, 0.05], [0, 0, -0.18]); piece(corps, BOULE, f, [-0.08, 1.2, 0.13], [0.075, 0.26, 0.05], [0, 0, 0.18]);
    yeux(corps, 0.085, 1.04, 0.28, 0.04);
    piece(corps, TUBE, f, [0.13, 0.7, 0.24], [0.06, 0.24, 0.06], [-0.9, 0, 0]); piece(corps, TUBE, f, [-0.13, 0.7, 0.24], [0.06, 0.24, 0.06], [-0.9, 0, 0]);
    piece(corps, BOULE, f, [0.18, 0.3, -0.02], [0.17, 0.4, 0.36]); piece(corps, BOULE, f, [-0.18, 0.3, -0.02], [0.17, 0.4, 0.36]);
    piece(corps, BOULE, f, [0.18, 0.04, 0.17], [0.12, 0.08, 0.44]); piece(corps, BOULE, f, [-0.18, 0.04, 0.17], [0.12, 0.08, 0.44]);
    piece(corps, BOULE, f, [0, 0.13, -0.44], [0.15, 0.15, 0.66], [0.12, 0, 0]);
    piece(corps, BOULE, f, [0, 0.5, 0.25], [0.13, 0.13, 0.13]);                       // le petit, dans la poche
    piece(corps, BOULE, f, [0.04, 0.6, 0.25], [0.04, 0.12, 0.03]); piece(corps, BOULE, f, [-0.04, 0.6, 0.25], [0.04, 0.12, 0.03]);
    yeux(corps, 0.04, 0.52, 0.31, 0.025);
    corps.rotation.y = -1.0; corps.scale.setScalar(0.9);
  }
  return fondre(g);
}

function faireAvion() {
  const g = new T.Group(), rouge = mat(0xe8463c, 0.45), blanc = mat(0xfff7ea, 0.5), verre = mat(0x3aa0e8, 0.15), noir = mat(0x2a2f3a, 0.5);
  piece(g, BOULE, blanc, [0, 0, 0], [0.26, 0.26, 1.0]);
  piece(g, BOULE, rouge, [0, 0, 0.36], [0.22, 0.22, 0.36]);
  piece(g, BOULE, verre, [0, 0.1, 0.1], [0.17, 0.15, 0.3]);
  piece(g, BOULE, rouge, [0, -0.02, 0.06], [1.2, 0.05, 0.3]);
  piece(g, BOULE, rouge, [0, 0.02, -0.42], [0.46, 0.04, 0.17]);
  piece(g, BOULE, rouge, [0, 0.14, -0.42], [0.04, 0.28, 0.2]);
  piece(g, CONE, noir, [0, 0, 0.57], [0.09, 0.1, 0.09], [Math.PI / 2, 0, 0]);
  const helice = new T.Group(); helice.position.set(0, 0, 0.58); g.add(helice);
  piece(helice, BOULE, noir, [0, 0, 0], [0.5, 0.05, 0.02]);
  const disque = new T.Mesh(new T.CircleGeometry(0.26, 24), new T.MeshBasicMaterial({color: 0xffffff, transparent: true, opacity: 0.16, side: T.DoubleSide, depthWrite: false}));
  helice.add(disque);
  g.userData.helice = helice;
  return fondre(g, {sauf: helice, rugueux: 0.5});
}
function faireBateau(couleur) {
  const g = new T.Group(), coque = mat(couleur, 0.5), bois = mat(0x8a5a2b), toile = new T.MeshStandardMaterial({color: 0xffffff, roughness: 0.8, side: T.DoubleSide});
  piece(g, BOULE, coque, [0, 0.02, 0], [0.34, 0.3, 1.0]);
  piece(g, BOULE, mat(0xfff7ea), [0, 0.13, 0], [0.3, 0.06, 0.92]);
  piece(g, TUBE, bois, [0, 0.55, 0.05], [0.03, 0.9, 0.03]);
  const tri = (pts) => { const geo = new T.BufferGeometry(); geo.setAttribute('position', new T.Float32BufferAttribute(pts, 3)); geo.computeVertexNormals(); const m = new T.Mesh(geo, toile); g.add(m); };
  tri([0.012, 0.2, 0.02, 0.012, 0.98, 0.05, 0.012, 0.2, -0.46]);
  tri([0.012, 0.22, 0.1, 0.012, 0.86, 0.06, 0.012, 0.2, 0.48]);
  return fondre(g, {deuxFaces: true, rugueux: 0.6});
}

/* ---------------------------------------------------------------- le monde ---- */
export function creerMonde(toile, opt = {}) {
  const calme = !!opt.calme;
  const rendu = new T.WebGLRenderer({canvas: toile, antialias: true, alpha: false, powerPreference: 'high-performance'});
  rendu.outputColorSpace = T.SRGBColorSpace;
  rendu.setClearColor(0x040a1c, 1);
  let ratio = Math.min(window.devicePixelRatio || 1, 2);
  if (opt.qualite === 2) ratio = 0.6;
  rendu.setPixelRatio(ratio);

  const scene = new T.Scene();
  const camera = new T.PerspectiveCamera(30, 1, 0.1, 200);
  const axe = new T.Group(), terre = new T.Group();       // axe : on penche la vue ; terre : elle tourne sur elle-même
  scene.add(axe); axe.add(terre);

  // lumières pour les petits modèles (la Terre, elle, calcule sa lumière toute seule)
  const lampe = new T.DirectionalLight(0xfff2dc, 2.6), ciel = new T.HemisphereLight(0xcfe2ff, 0x2a3a66, 1.5);
  scene.add(lampe, ciel);

  // les étoiles
  {
    const n = 1400, pos = new Float32Array(n * 3), col = new Float32Array(n * 3), v = new T.Vector3();
    let g = 12345; const alea = () => (g = (g * 1103515245 + 12345) & 0x7fffffff) / 0x7fffffff;
    for (let i = 0; i < n; i++) {
      v.set(alea() * 2 - 1, alea() * 2 - 1, alea() * 2 - 1); if (v.lengthSq() < 0.02) v.set(1, 0, 0); v.normalize().multiplyScalar(60);
      pos.set([v.x, v.y, v.z], i * 3);
      const e = 0.35 + 0.65 * Math.pow(alea(), 3), t = alea();
      col.set([e * (0.8 + 0.2 * t), e * 0.9, e * (1 - 0.25 * t)], i * 3);
    }
    const geo = new T.BufferGeometry(); geo.setAttribute('position', new T.BufferAttribute(pos, 3)); geo.setAttribute('color', new T.BufferAttribute(col, 3));
    const etoiles = new T.Points(geo, new T.PointsMaterial({size: 2.2, sizeAttenuation: false, vertexColors: true, transparent: true, opacity: 0.95, depthWrite: false}));
    scene.add(etoiles); scene.userData.etoiles = etoiles;
  }

  const soleilAxe = new T.Vector3(), soleilMonde = new T.Vector3(), soleilLocal = new T.Vector3(), oeilLocal = new T.Vector3();
  const uTerre = {tTerre: {value: null}, tRelief: {value: null}, tNuages: {value: null}, tLumieres: {value: null}, uHaut: {value: HAUT},
                  uSoleil: {value: soleilLocal}, uOeil: {value: oeilLocal}, uDecal: {value: 0}, uSimple: {value: opt.qualite === 2 ? 1 : 0}};
  const uNuages = {tNuages: {value: null}, uSoleil: {value: new T.Vector3()}, uOpacite: {value: 0.8}};
  const uAir = {uSoleilMonde: {value: soleilMonde}};
  let globe = null, nuages = null, air = null;
  let lieux = null, lieuxL = 0, lieuxH = 0, reliefD = null, reliefL = 0, reliefH = 0;

  /* -- la vue -- */
  const vue = {leve: 0, leveCible: 0, lat: 18, lon: 8, zoom: 1, vLat: 0, vLon: 0, anim: null, rayonPx: 200, cx: 0, cy: 0, dist: 6, balade: false, tenu: false};
  let largeur = 1, hauteur = 1, temps = 0, declinaison = 0, declCible = 0, azimut = AZIMUT, azCible = AZIMUT;

  function taille() {
    largeur = toile.clientWidth || innerWidth; hauteur = toile.clientHeight || innerHeight;
    rendu.setPixelRatio(ratio); rendu.setSize(largeur, hauteur, false);
    camera.aspect = largeur / hauteur;
    const portrait = hauteur > largeur * 1.15;
    // le globe occupe ce que l'écran laisse libre sous la carte de mission
    const base = portrait ? Math.min(largeur * 0.445, hauteur * 0.27) : Math.min(hauteur * 0.33, largeur * 0.3);
    vue.rayonBase = base; vue.decalY = portrait ? hauteur * 0.03 : hauteur * 0.065;     // assez bas pour que l'ours du pôle Nord ne passe pas sous la carte
    cadrer();
  }
  function cadrer() {
    vue.rayonPx = vue.rayonBase * vue.zoom;
    const tg = Math.tan(camera.fov * RAD / 2);
    vue.dist = Math.sqrt(1 + Math.pow((hauteur / 2) / (vue.rayonPx * tg), 2));
    camera.position.set(0, 0, vue.dist);
    const decal = vue.decalY * (1 - 0.35 * (vue.zoom - 1)) - vue.leve * hauteur * 0.13;      // une question ouverte en bas : le globe remonte
    axe.position.y = -decal / vue.rayonPx;
    camera.updateProjectionMatrix(); camera.updateMatrixWorld();
    vue.cx = largeur / 2; vue.cy = hauteur / 2 + decal;
  }
  function poserVue() {
    vue.lat = Math.max(-78, Math.min(78, vue.lat));
    vue.lon = ((vue.lon + 540) % 360) - 180;
    axe.rotation.x = vue.lat * RAD;
    terre.rotation.y = -Math.PI / 2 - vue.lon * RAD;
    axe.updateMatrixWorld(true);
    const d = declinaison * RAD;
    soleilAxe.set(Math.cos(d) * Math.sin(azimut * RAD), Math.sin(d), Math.cos(d) * Math.cos(azimut * RAD));
    soleilMonde.copy(soleilAxe).applyAxisAngle(X, axe.rotation.x);
    soleilLocal.copy(soleilAxe).applyAxisAngle(Y, -terre.rotation.y);
    oeilLocal.copy(camera.position); terre.worldToLocal(oeilLocal);
    lampe.position.copy(soleilMonde).multiplyScalar(10);
    if (nuages) { uTerre.uDecal.value = nuages.rotation.y / (2 * Math.PI); uNuages.uSoleil.value.copy(soleilLocal).applyAxisAngle(Y, -nuages.rotation.y); }
  }
  const X = new T.Vector3(1, 0, 0), Y = new T.Vector3(0, 1, 0);

  /** Tourner le globe pour amener un lieu au centre. Renvoie une promesse tenue à l'arrivée. */
  function voir(lat, lon, duree = 1.4, zoom) {
    return new Promise(fini => {
      const la = Math.max(-72, Math.min(72, lat));
      if (calme || duree <= 0.02) { vue.lat = la; vue.lon = lon; if (zoom) { vue.zoom = zoom; cadrer(); } vue.vLat = vue.vLon = 0; vue.anim = null; poserVue(); fini(); return; }
      const dLon = ((lon - vue.lon + 540) % 360) - 180;
      if (vue.anim) vue.anim.fini();
      vue.anim = {t: 0, duree, lat0: vue.lat, lon0: vue.lon, dLat: la - vue.lat, dLon, z0: vue.zoom, z1: zoom || vue.zoom, fini};
      vue.vLat = vue.vLon = 0;
    });
  }
  function glisser(dx, dy, quand) {
    if (vue.anim) { vue.anim.fini(); vue.anim = null; }
    const k = 1 / vue.rayonPx / RAD;
    const dLon = -dx * k / Math.max(0.45, Math.cos(vue.lat * RAD)), dLat = dy * k;
    vue.lon += dLon; vue.lat += dLat; vue.tenu = true;
    // l'élan : la vraie vitesse du doigt (en degrés par seconde), lissée sur les derniers mouvements
    const t = quand || performance.now(), ecoule = Math.max(4, Math.min(100, t - tGlisse)) / 1000; tGlisse = t;    // l'heure du doigt, pas celle de l'image
    vue.vLon += (Math.max(-400, Math.min(400, dLon / ecoule)) - vue.vLon) * 0.5; vue.vLat += (Math.max(-400, Math.min(400, dLat / ecoule)) - vue.vLat) * 0.5;
    poserVue();
  }
  let tGlisse = 0;
  /** Le doigt se lève. S'il s'était arrêté avant, le globe reste où il est ; sinon il continue un peu sur sa lancée. */
  function lacher(quand) { vue.tenu = false; if (calme || (quand || performance.now()) - tGlisse > 90) vue.vLat = vue.vLon = 0; }
  function zoomer(f) { vue.zoom = Math.max(1, Math.min(2.3, vue.zoom * f)); cadrer(); poserVue(); }

  /* -- où tombe le doigt -- */
  const rayon = new T.Raycaster(), souris = new T.Vector2(), sphere = new T.Sphere(new T.Vector3(), 1.006), touche = new T.Vector3(), tmp = new T.Vector3(), tmp2 = new T.Vector3(), tmp3 = new T.Vector3();
  function viser(x, y) {
    // d'abord les animaux : ils sont gros exprès
    let mieux = null, dm = Infinity;
    for (const a of animaux) {
      if (!a.objet.visible || !a.devant) continue;
      const d = Math.hypot(x - a.ex, y - a.ey), r = Math.max(46, a.taillePx * 0.62);
      if (d < r && d < dm) { dm = d; mieux = a; }
    }
    souris.set(x / largeur * 2 - 1, -(y / hauteur) * 2 + 1);
    rayon.setFromCamera(souris, camera);
    sphere.center.copy(axe.position);
    const p = rayon.ray.intersectSphere(sphere, touche);
    if (!p) return {dehors: true, animal: mieux ? mieux.id : null};
    terre.worldToLocal(tmp.copy(p));
    const ll = latLon(tmp);
    return {lat: ll.lat, lon: ll.lon, animal: mieux ? mieux.id : null, code: lieu(ll.lat, ll.lon), jour: ensoleille(ll.lat, ll.lon)};
  }
  function lieu(lat, lon) {
    if (!lieux) return 0;
    const x = Math.min(lieuxL - 1, Math.max(0, Math.floor((lon + 180) / 360 * lieuxL))), y = Math.min(lieuxH - 1, Math.max(0, Math.floor((90 - lat) / 180 * lieuxH)));
    return Math.round(lieux[y * lieuxL + x] / 10);
  }
  function altitude(lat, lon) {
    if (!reliefD) return 0;
    let m = 0;
    for (let j = -1; j <= 1; j++) for (let i = -1; i <= 1; i++) {
      const x = ((Math.floor((lon + 180) / 360 * reliefL) + i) % reliefL + reliefL) % reliefL, y = Math.min(reliefH - 1, Math.max(0, Math.floor((90 - lat) / 180 * reliefH) + j));
      m = Math.max(m, reliefD[y * reliefL + x]);
    }
    return m / 255;
  }
  /** > 0 : il fait jour à cet endroit ; < 0 : il fait nuit. */
  function ensoleille(lat, lon) { return vers(lat, lon, 1, tmp2).dot(soleilLocal); }
  /** Où un lieu apparaît à l'écran, et s'il est du côté visible. */
  function ecran(lat, lon, alt = 1.02) {
    vers(lat, lon, alt, tmp); terre.localToWorld(tmp);
    const n = tmp2.copy(tmp).sub(axe.position).normalize(), versOeil = tmp3.subVectors(camera.position, tmp).normalize().dot(n);
    tmp.project(camera);
    return {x: (tmp.x + 1) / 2 * largeur, y: (1 - tmp.y) / 2 * hauteur, devant: versOeil > 0.1, face: versOeil};
  }
  /** Un endroit visible où il fait nuit (ou jour) en ce moment : pour montrer du doigt. */
  function pointDuCote(nuit) {
    const a = (nuit ? -52 : 26) * RAD;
    tmp.set(Math.sin(a), 0, Math.cos(a)).applyAxisAngle(Y, -terre.rotation.y);
    return latLon(tmp);
  }

  /* -- les rubans qui brillent : contours, fleuves, équateur, sillage de l'avion -- */
  function ruban(points, large, couleur, o = {}) {
    // on resserre les points (un tous les 1,2 degré au plus) pour que le ruban épouse la sphère
    const P = [], a = new T.Vector3(), b = new T.Vector3();
    const n = points.length - (o.ferme ? 0 : 1);
    for (let i = 0; i < n; i++) {
      const p = points[i], q = points[(i + 1) % points.length];
      vers(p[0], p[1], 1, a); vers(q[0], q[1], 1, b);
      const ang = a.angleTo(b), pas = Math.max(1, Math.ceil(ang / (1.2 * RAD)));
      for (let k = 0; k < pas; k++) P.push(new T.Vector3().copy(a).lerp(b, k / pas).normalize());
      if (i === n - 1 && !o.ferme) P.push(b.clone());
    }
    const N = P.length, pos = new Float32Array((N + (o.ferme ? 1 : 0)) * 6), idx = [];
    const tg = new T.Vector3(), cote = new T.Vector3();
    const M = N + (o.ferme ? 1 : 0);
    for (let i = 0; i < M; i++) {
      const c = P[i % N], av = P[o.ferme ? (i + 1) % N : Math.min(N - 1, i + 1)], ar = P[o.ferme ? (i - 1 + N) % N : Math.max(0, i - 1)];
      tg.subVectors(av, ar); cote.crossVectors(tg, c).normalize().multiplyScalar(large / 2);
      const ll = latLon(c);
      const r = o.alt != null ? (typeof o.alt === 'function' ? o.alt(i / (M - 1)) : o.alt) : 1 + altitude(ll.lat, ll.lon) * HAUT + 0.007;
      pos.set([c.x * r + cote.x, c.y * r + cote.y, c.z * r + cote.z, c.x * r - cote.x, c.y * r - cote.y, c.z * r - cote.z], i * 6);
      if (i < M - 1 && !(o.tirets && (i % 4) >= 2)) idx.push(i * 2, i * 2 + 1, i * 2 + 2, i * 2 + 1, i * 2 + 3, i * 2 + 2);
    }
    const geo = new T.BufferGeometry(); geo.setAttribute('position', new T.BufferAttribute(pos, 3)); geo.setIndex(idx);
    const m = new T.Mesh(geo, new T.MeshBasicMaterial({color: couleur, transparent: true, opacity: o.opacite == null ? 1 : o.opacite, side: T.DoubleSide, depthWrite: false}));
    m.renderOrder = 3; m.userData.nb = idx.length;
    return m;
  }
  const brillants = {};            // nom -> {objets, bat}
  function eteindre(nom) {
    const b = brillants[nom]; if (!b) return;
    b.objets.forEach(o => { terre.remove(o); o.geometry.dispose(); o.material.dispose(); });
    delete brillants[nom]; version++;
  }
  function toutEteindre() { Object.keys(brillants).forEach(eteindre); }
  function allumer(nom, objets, bat) { version++; eteindre(nom); objets.forEach(o => terre.add(o)); brillants[nom] = {objets, bat: !!bat, op: objets.map(o => o.material.opacity)}; }
  function contour(id, o = {}) {
    const anneaux = PAYS[id]; if (!anneaux) return;
    const objs = anneaux.map(a => { const pts = []; for (let i = 0; i < a.length - 2; i += 2) pts.push([a[i + 1], a[i]]); return ruban(pts, o.large || 0.012, o.couleur || 0xffe14d, {ferme: true}); });
    allumer('pays-' + id, objs, o.bat);
  }
  function fleuves(liste, o = {}) {
    Object.keys(FLEUVES).forEach(id => eteindre('fleuve-' + id));
    (liste || []).forEach(id => allumer('fleuve-' + id, [ruban(FLEUVES[id], o.large || 0.02, o.couleur || 0x7fe3ff, {})], o.bat));
  }
  /** Le quadrillage : un trait tous les 30 degrés, l'équateur en rouge, le méridien de Greenwich en jaune. */
  function grille() {
    const alt = 1 + HAUT * 0.75, o = {alt, opacite: 0.5}, l = [];
    for (let lon = -180; lon < 180; lon += 30) if (lon) l.push(ruban([[84, lon], [45, lon], [0, lon], [-45, lon], [-84, lon]], 0.006, 0xffffff, o));
    for (const lat of [-60, -30, 30, 60]) { const p = []; for (let x = -180; x < 180; x += 3) p.push([lat, x]); l.push(ruban(p, 0.006, 0xffffff, {alt, opacite: 0.5, ferme: true})); }
    allumer('grille', l, false); equateur(true); allumer('greenwich', [ruban([[84, 0], [45, 0], [0, 0], [-45, 0], [-84, 0]], 0.013, 0xffd23c, {alt})], false);
  }
  /** Les tropiques (orange) et les cercles polaires (bleu). */
  function lignes() {
    allumer('lignes', [[INCLINAISON, 0xffa63c], [-INCLINAISON, 0xffa63c], [90 - INCLINAISON, 0x7fe3ff], [INCLINAISON - 90, 0x7fe3ff]].map(q => { const p = []; for (let x = -180; x < 180; x += 3) p.push([q[0], x]); return ruban(p, 0.011, q[1], {alt: 1 + HAUT * 0.75, ferme: true}); }), false);
  }
  /** Deux routes d'une ville à l'autre : la plus courte sur la boule (vert), et celle qui serait droite sur une carte plate (orange). */
  function routes(a, b) {
    const plat = []; for (let i = 0; i <= 40; i++) plat.push([a[0] + (b[0] - a[0]) * i / 40, a[1] + (b[1] - a[1]) * i / 40]);
    allumer('routes', [ruban([a, b], 0.02, 0x5bf08a, {alt: 1.05}), ruban(plat, 0.02, 0xffa63c, {alt: 1.05})], false);
  }
  /** L'heure du Soleil à une longitude (0 à 24) : midi en face de lui, une heure de plus tous les 15 degrés vers l'est. */
  function heure(lon) { return (((12 + (lon - vue.lon - azimut) / 15) % 24) + 24) % 24; }
  function equateur(oui) {
    if (!oui) { eteindre('equateur'); return; }
    const pts = []; for (let l = -180; l < 180; l += 3) pts.push([0, l]);
    allumer('equateur', [ruban(pts, 0.013, 0xff5a4d, {ferme: true, alt: 1 + HAUT * 0.75})], false);
  }

  /* -- l'anneau d'aide et les épingles -- */
  const anneauAide = new T.Group();
  {
    const m = new T.MeshBasicMaterial({color: 0xffd23c, transparent: true, opacity: 0.95, side: T.DoubleSide, depthWrite: false});
    anneauAide.add(new T.Mesh(new T.RingGeometry(0.86, 1, 56), m), new T.Mesh(new T.RingGeometry(0.5, 0.56, 56), m.clone()));
    anneauAide.visible = false; anneauAide.renderOrder = 5; terre.add(anneauAide);
  }
  let anneauT = 0.12;
  function anneau(lat, lon, t = 0.13) {
    if (lat == null) { anneauAide.visible = false; return; }
    vers(lat, lon, 1.062, anneauAide.position);
    anneauAide.quaternion.setFromUnitVectors(tmp.set(0, 0, 1), tmp2.copy(anneauAide.position).normalize());
    anneauT = t; anneauAide.visible = true;
  }
  const epingles = [];
  const matTige = mat(0xfff7ea, 0.4), matTete = new T.MeshStandardMaterial({color: 0xffc93c, roughness: 0.3, emissive: 0x7a4a00, emissiveIntensity: 0.5});
  function epingle(lat, lon, couleur) {
    const g = new T.Group(), h = altitude(lat, lon) * HAUT;
    piece(g, TUBE, matTige, [0, 0.03, 0], [0.007, 0.06, 0.007]);
    const tete = couleur ? matTete.clone() : matTete; if (couleur) { tete.color.set(couleur); tete.emissive.set(couleur).multiplyScalar(0.3); }
    piece(g, BOULE, tete, [0, 0.07, 0], [0.034, 0.034, 0.034]);
    vers(lat, lon, 1 + h, g.position); g.quaternion.setFromUnitVectors(Y, tmp.copy(g.position).normalize());
    g.userData.t = 0; terre.add(g); epingles.push(g); return g;
  }
  function oterEpingles() { epingles.forEach(g => terre.remove(g)); epingles.length = 0; }

  /* -- l'avion -- */
  const avion = faireAvion(); avion.scale.setScalar(0.2); terre.add(avion);
  const ombreAvion = new T.Mesh(new T.CircleGeometry(0.05, 20), new T.MeshBasicMaterial({color: 0x000814, transparent: true, opacity: 0.28, depthWrite: false}));
  ombreAvion.renderOrder = 2; terre.add(ombreAvion);
  const vol = {base: vers(46, 2), de: new T.Vector3(), a: new T.Vector3(), t: 1, duree: 1, angle: 0, fini: null, phase: 0, sillage: null, pos: vers(46, 2), tg: new T.Vector3(0, 0, 1)};
  function poserAvion(lat, lon) { vers(lat, lon, 1, vol.base); vol.t = 1; }
  function voler(lat, lon) {
    return new Promise(fini => {
      if (vol.fini) vol.fini();
      vol.de.copy(vol.pos).normalize(); vers(lat, lon, 1, vol.a);
      vol.angle = vol.de.angleTo(vol.a);
      if (vol.angle < 0.03) { vol.base.copy(vol.a); fini(); return; }
      vol.duree = calme ? 0.25 : 1.3 + vol.angle * 1.15; vol.t = 0; vol.fini = fini;
      if (vol.sillage) { terre.remove(vol.sillage); vol.sillage.geometry.dispose(); }
      const pts = [], n = Math.max(8, Math.ceil(vol.angle / (2 * RAD)));
      for (let i = 0; i <= n; i++) { const ll = latLon(arc(i / n, tmp)); pts.push([ll.lat, ll.lon]); }
      vol.sillage = ruban(pts, 0.012, 0xffffff, {alt: t => hauteurVol(t), tirets: true, opacite: 0.85});
      vol.sillage.geometry.setDrawRange(0, 0); vol.sillage.userData.age = 0; terre.add(vol.sillage);
    });
  }
  const hauteurVol = t => 1.085 + 0.1 * Math.sin(Math.PI * t) * Math.min(1, vol.angle / 1.2);
  function arc(t, v) {   // le plus court chemin sur la sphère
    const s = Math.sin(vol.angle) || 1;
    return v.copy(vol.de).multiplyScalar(Math.sin((1 - t) * vol.angle) / s).addScaledVector(vol.a, Math.sin(t * vol.angle) / s).normalize();
  }
  const mAvion = new T.Matrix4(), ax = new T.Vector3(), ay = new T.Vector3(), az = new T.Vector3(), qRoulis = new T.Quaternion();
  function majAvion(dt) {
    let alt, roulis = 0;
    if (vol.t < 1) {
      vol.t = Math.min(1, vol.t + dt / vol.duree);
      const e = doux(vol.t);
      arc(e, vol.pos); arc(Math.min(1, e + 0.01), tmp); vol.tg.subVectors(tmp, vol.pos).normalize();
      if (e > 0.985) vol.tg.subVectors(vol.pos, arc(e - 0.01, tmp)).normalize();
      alt = hauteurVol(e);
      if (vol.sillage) vol.sillage.geometry.setDrawRange(0, Math.floor(vol.sillage.userData.nb * e / 6) * 6);
      if (vol.t >= 1) { vol.base.copy(vol.a); vol.phase = 0; const f = vol.fini; vol.fini = null; if (f) f(); }
    } else {
      // en attendant, il tourne en rond au-dessus de son lieu
      if (!calme) vol.phase += dt * 0.9;
      ay.copy(vol.base); ax.crossVectors(Y, ay); if (ax.lengthSq() < 1e-4) ax.set(1, 0, 0); ax.normalize(); az.crossVectors(ax, ay);
      const r = 0.045;
      vol.pos.copy(vol.base).addScaledVector(ax, Math.cos(vol.phase) * r).addScaledVector(az, Math.sin(vol.phase) * r).normalize();
      vol.tg.copy(ax).multiplyScalar(-Math.sin(vol.phase)).addScaledVector(az, Math.cos(vol.phase)).normalize();
      alt = 1.085; roulis = calme ? 0 : -0.45;
    }
    if (vol.sillage && vol.t >= 1) {
      vol.sillage.userData.age += dt; vol.sillage.material.opacity = Math.max(0, 0.85 * (1 - vol.sillage.userData.age / 5));
      if (vol.sillage.userData.age > 5) { terre.remove(vol.sillage); vol.sillage.geometry.dispose(); vol.sillage = null; }
    }
    ay.copy(vol.pos); az.copy(vol.tg).addScaledVector(ay, -vol.tg.dot(ay)).normalize(); ax.crossVectors(ay, az);
    mAvion.makeBasis(ax, ay, az); avion.quaternion.setFromRotationMatrix(mAvion);
    if (roulis) avion.quaternion.multiply(qRoulis.setFromAxisAngle(tmp.set(0, 0, 1), roulis));
    avion.position.copy(vol.pos).multiplyScalar(alt);
    avion.userData.helice.rotation.z += dt * (calme ? 0 : 38);
    const ll = latLon(vol.pos);
    ombreAvion.position.copy(vol.pos).multiplyScalar(1 + altitude(ll.lat, ll.lon) * HAUT + 0.006);
    ombreAvion.quaternion.setFromUnitVectors(tmp.set(0, 0, 1), vol.pos);
    ombreAvion.material.opacity = 0.28 * Math.max(0, Math.min(1, ensoleille(ll.lat, ll.lon) * 4));
  }

  /* -- les voiliers : chacun fait sa ronde au milieu d'un océan -- */
  const bateaux = [[26, -46, 7, 0xe8463c], [-22, 78, 8, 0x2f9e6e], [2, -140, 10, 0xffc93c], [-34, -18, 6, 0x3aa0e8]].map(([lat, lon, r, c], i) => {
    const o = faireBateau(c); o.scale.setScalar(0.09); terre.add(o);
    return {o, centre: vers(lat, lon), r: r * RAD, phase: i * 1.7, v: 0.05 + 0.01 * i};
  });
  function majBateaux(dt) {
    for (const b of bateaux) {
      if (!calme) b.phase += dt * b.v;
      ay.copy(b.centre); ax.crossVectors(Y, ay).normalize(); az.crossVectors(ax, ay);
      tmp.copy(b.centre).multiplyScalar(Math.cos(b.r)).addScaledVector(ax, Math.cos(b.phase) * Math.sin(b.r)).addScaledVector(az, Math.sin(b.phase) * Math.sin(b.r)).normalize();
      tmp2.copy(ax).multiplyScalar(-Math.sin(b.phase)).addScaledVector(az, Math.cos(b.phase)).normalize();
      const haut = tmp.clone(), av = tmp2.clone().addScaledVector(haut, -tmp2.dot(haut)).normalize(), co = new T.Vector3().crossVectors(haut, av);
      mAvion.makeBasis(co, haut, av); b.o.quaternion.setFromRotationMatrix(mAvion);
      b.o.rotateZ(calme ? 0 : Math.sin(temps * 1.3 + b.phase * 9) * 0.08);
      b.o.position.copy(haut).multiplyScalar(1.004 + (calme ? 0 : Math.sin(temps * 1.7 + b.phase * 5) * 0.0015));
    }
  }

  /* -- les animaux : des figurines qui regardent toujours l'enfant -- */
  const animaux = [];
  function poserAnimaux(liste, grandeur = 0.2) {
    animaux.forEach(a => { scene.remove(a.objet); a.objet.children[0].geometry.dispose(); a.objet.children[0].material.dispose(); }); animaux.length = 0; version++;
    (liste || []).forEach((d, i) => {
      const objet = faireAnimal(d.id); objet.scale.setScalar(grandeur); scene.add(objet);
      animaux.push({id: d.id, lat: d.lat, lon: d.lon, objet, ancre: vers(d.lat, d.lon, 1 + altitude(d.lat, d.lon) * HAUT + 0.004), ex: 0, ey: 0, devant: false, taillePx: 80, saut: 0, phase: i * 1.3, grandeur});
    });
  }
  function sauter(id) { const a = animaux.find(x => x.id === id); if (a) a.saut = 1; }
  function majAnimaux(dt) {
    for (const a of animaux) {
      tmp.copy(a.ancre); terre.localToWorld(tmp);
      const n = tmp2.copy(tmp).sub(axe.position).normalize();
      const face = n.dot(az.subVectors(camera.position, tmp).normalize());
      a.devant = face > 0.04;
      a.objet.visible = face > 0;
      a.saut = Math.max(0, a.saut - dt * 1.1);
      const bond = calme ? 0 : Math.abs(Math.sin(temps * 2.2 + a.phase)) * 0.012 + Math.abs(Math.sin(a.saut * Math.PI * 3)) * a.saut * 0.07;
      // la figurine est debout face à l'enfant : on l'avance juste assez pour que le globe ne la cache pas
      const rx = tmp.x - axe.position.x, ry = tmp.y - axe.position.y + a.grandeur * 1.15, rz = tmp.z - axe.position.z;
      const devant = Math.max(0, Math.sqrt(Math.max(0, 1.07 * 1.07 - rx * rx - ry * ry)) - rz) + 0.02;
      a.objet.position.copy(tmp).addScaledVector(camera.up, bond); a.objet.position.z += devant;
      a.objet.quaternion.copy(camera.quaternion);
      a.objet.rotateY((calme ? 0 : Math.sin(temps * 1.1 + a.phase) * 0.22) + a.saut * Math.PI * 2);
      tmp.addScaledVector(camera.up, a.grandeur * 0.5).project(camera);
      a.ex = (tmp.x + 1) / 2 * largeur; a.ey = (1 - tmp.y) / 2 * hauteur; a.taillePx = a.grandeur * vue.rayonPx * 1.15;
    }
  }
  /** Un portrait de figurine, pour la carte de mission. */
  function portrait(id) {
    const L = 256, H2 = 192, sc = new T.Scene(), cam = new T.PerspectiveCamera(30, L / H2, 0.1, 20);
    const o = faireAnimal(id); sc.add(o, new T.HemisphereLight(0xffffff, 0x8aa0c8, 1.7));
    const l = new T.DirectionalLight(0xfff2dc, 2.4); l.position.set(3, 4, 5); sc.add(l);
    cam.position.set(0, 0.62, 2.5); cam.lookAt(0, 0.56, 0);
    // on dessine sur la toile elle-même, réduite un instant, puis on la recopie : pas de relecture lente de la carte graphique
    rendu.setPixelRatio(1); rendu.setSize(L, H2, false); rendu.setClearColor(0x9fd8ff, 1); rendu.render(sc, cam);
    const c = document.createElement('canvas'); c.width = L; c.height = H2;
    let img = '';
    try { c.getContext('2d').drawImage(toile, 0, 0, L, H2, 0, 0, L, H2); img = c.toDataURL('image/jpeg', 0.85); } catch (err) { img = ''; }
    rendu.setClearColor(0x040a1c, 1); taille();
    o.children[0].geometry.dispose(); o.children[0].material.dispose();
    return img;
  }
  /** Une photo du globe tel qu'on le voit (pour les cartes de l'accueil). */
  function photo(l = 320, h = 240) {
    rendre(true);
    const c = document.createElement('canvas'); c.width = l; c.height = h;
    const k = rendu.getPixelRatio(), cote = vue.rayonPx * 2.5 * k, e = cote * h / l;
    try { c.getContext('2d').drawImage(toile, vue.cx * k - cote / 2, vue.cy * k - e / 2, cote, e, 0, 0, l, h); return c.toDataURL('image/jpeg', 0.85); } catch (err) { return ''; }
  }

  /* -- chargement -- */
  function charger(avance) {
    const tl = new T.TextureLoader();
    const noms = ['terre.jpg', 'relief.png', 'nuages.jpg', 'lumieres.jpg'];
    let faits = 0; const un = () => { faits++; if (avance) avance(faits / 5); };
    const img = src => new Promise((ok, non) => { const i = new Image(); i.onload = () => ok(i); i.onerror = non; i.src = src; });
    return Promise.all([...noms.map(n => tl.loadAsync('textures/' + n).then(t => { un(); return t; })), img('textures/lieux.png').then(i => { un(); return i; })]).then(([tTerre, tRelief, tNu, tLum, iLieux]) => {
      const aniso = Math.min(8, rendu.capabilities.getMaxAnisotropy());
      tTerre.colorSpace = T.SRGBColorSpace; tTerre.anisotropy = aniso;
      [tTerre, tRelief, tNu, tLum].forEach(t => { t.wrapS = T.RepeatWrapping; t.needsUpdate = true; });
      const lire = (image) => { const c = document.createElement('canvas'); c.width = image.width; c.height = image.height; const x = c.getContext('2d', {willReadFrequently: true}); x.drawImage(image, 0, 0); const d = x.getImageData(0, 0, c.width, c.height).data, r = new Uint8Array(c.width * c.height); for (let i = 0; i < r.length; i++) r[i] = d[i * 4]; return r; };
      lieux = lire(iLieux); lieuxL = iLieux.width; lieuxH = iLieux.height;
      reliefD = lire(tRelief.image); reliefL = tRelief.image.width; reliefH = tRelief.image.height;
      uTerre.tTerre.value = tTerre; uTerre.tRelief.value = tRelief; uTerre.tNuages.value = tNu; uTerre.tLumieres.value = tLum; uNuages.tNuages.value = tNu;
      globe = new T.Mesh(new T.SphereGeometry(1, 288, 144), new T.ShaderMaterial({uniforms: uTerre, vertexShader: SOMMET_TERRE, fragmentShader: PEAU_TERRE}));
      terre.add(globe);
      nuages = new T.Mesh(new T.SphereGeometry(1.052, 96, 48), new T.ShaderMaterial({uniforms: uNuages, vertexShader: SOMMET_SIMPLE, fragmentShader: PEAU_NUAGES, transparent: true, depthWrite: false}));
      nuages.renderOrder = 4; terre.add(nuages);
      air = new T.Mesh(new T.SphereGeometry(1.17, 64, 32), new T.ShaderMaterial({uniforms: uAir, vertexShader: SOMMET_SIMPLE, fragmentShader: PEAU_AIR, side: T.BackSide, transparent: true, blending: T.AdditiveBlending, depthWrite: false}));
      axe.add(air);
      taille(); poserVue();
      rendu.compile(scene, camera);
    });
  }

  /* -- à chaque image -- */
  function maj(dt) {
    temps += dt;
    if (vue.anim) {
      const a = vue.anim; a.t = Math.min(1, a.t + dt / a.duree);
      const e = doux(a.t);
      vue.lat = a.lat0 + a.dLat * e; vue.lon = a.lon0 + a.dLon * e;
      if (a.z1 !== a.z0) { vue.zoom = a.z0 + (a.z1 - a.z0) * e; cadrer(); }
      if (a.t >= 1) { vue.anim = null; a.fini(); }
    } else if (!vue.tenu) {
      if (Math.abs(vue.vLon) + Math.abs(vue.vLat) > 0.02) {       // l'élan : le globe continue un peu sur sa lancée
        vue.lon += vue.vLon * dt; vue.lat += vue.vLat * dt;
        const f = Math.exp(-dt * 3.2); vue.vLon *= f; vue.vLat *= f;
      } else if (vue.balade && !calme) vue.lon -= dt * 5;          // la Terre tourne vers l'est
    }
    if (vue.leve !== vue.leveCible) { const p = dt * (calme ? 100 : 2.5); vue.leve = Math.abs(vue.leveCible - vue.leve) <= p ? vue.leveCible : vue.leve + Math.sign(vue.leveCible - vue.leve) * p; cadrer(); }
    if (declinaison !== declCible) { const p = Math.sign(declCible - declinaison) * dt * (calme ? 1000 : 26); declinaison = Math.abs(declCible - declinaison) <= Math.abs(p) ? declCible : declinaison + p; }
    if (azimut !== azCible) { const p = dt * (calme ? 1000 : 30); azimut = Math.abs(azCible - azimut) <= p ? azCible : azimut + Math.sign(azCible - azimut) * p; }
    if (nuages && !calme) nuages.rotation.y += dt * 0.006;
    poserVue();
    majAvion(dt); majBateaux(dt); majAnimaux(dt);
    for (const nom in brillants) { const b = brillants[nom]; if (b.bat) b.objets.forEach((o, i) => { o.material.opacity = b.op[i] * (calme ? 1 : 0.6 + 0.4 * Math.sin(temps * 5)); }); }
    if (anneauAide.visible) { const s = anneauT * (calme ? 1 : 1 + 0.14 * Math.sin(temps * 5)); anneauAide.scale.setScalar(s); anneauAide.children[1].rotation.z = temps; }
    for (const g of epingles) { if (g.userData.t < 1) { g.userData.t = Math.min(1, g.userData.t + dt * 3); const e = g.userData.t; g.scale.setScalar(calme ? 1 : e * (1 + 0.6 * Math.sin(e * Math.PI))); } }
  }
  /* En mouvement réduit, rien ne bouge tout seul : on ne redessine que si quelque chose a changé. */
  let version = 0, derniereImage = '', rendues = 0;
  function rendre(force) {
    if (calme && !force) {
      let anim = 0; for (const g of epingles) anim += g.userData.t; for (const a of animaux) anim += a.saut;
      const sig = [vue.lat, vue.lon, vue.zoom, vue.leve, declinaison, azimut, vol.t, terre.children.length, scene.children.length, anneauAide.visible, anneauAide.position.x, anneauAide.position.y, anim, largeur, hauteur, ratio, uTerre.uSimple.value, version].join();
      if (sig === derniereImage) return;
      derniereImage = sig;
    }
    rendues++;
    rendu.render(scene, camera);
  }

  /* -- si l'appareil peine, on allège : moins de points à l'écran, puis un éclairage plus simple -- */
  let ips = 60, cumul = 0, images = 0, lent = 0;
  function mesure(dtReel) {
    cumul += dtReel; images++;
    if (cumul < 1.5) return;
    ips = images / cumul; cumul = 0; images = 0;
    if (opt.qualite != null) return;
    if (ips >= 33) { lent = 0; return; }
    if (++lent < 2) return;                    // un seul passage lent (une voix qui démarre, un autre onglet) ne compte pas
    lent = 0;
    if (ratio > 0.62) { ratio = Math.max(0.6, ratio * (ips < 20 ? 0.62 : 0.8)); taille(); }
    else if (uTerre.uSimple.value === 0) uTerre.uSimple.value = 1;
  }

  return {charger, maj, rendre, taille, mesure, voir, glisser, lacher, zoomer, viser, lieu, ecran, ensoleille, pointDuCote, altitude,
          contour, fleuves, equateur, eteindre, toutEteindre, anneau, epingle, oterEpingles, voler, poserAvion, poserAnimaux, sauter, portrait, photo,
          saison(nom) { declCible = nom === 'juin' ? INCLINAISON : nom === 'decembre' ? -INCLINAISON : 0; },
          /** Le Soleil se met tout à fait sur le côté : une moitié du globe est dans la nuit (missions du jour et de la nuit). */
          soleil(derriere) { azCible = typeof derriere === 'number' ? derriere : derriere ? 88 : AZIMUT; }, grille, lignes, routes, heure, get azimut() { return azimut; },
          nuages(op) { uNuages.uOpacite.value = op; },
          lever(oui) { vue.leveCible = oui ? 1 : 0; },
          get vue() { return vue; }, get ips() { return ips; }, get ratio() { return ratio; }, get simple() { return uTerre.uSimple.value; },
          get declinaison() { return declinaison; }, get rendues() { return rendues; }, get enVol() { return vol.t < 1; }, get enMouvement() { return !!vue.anim; },
          set balade(v) { vue.balade = v; }, animaux, camera, rendu};
}
