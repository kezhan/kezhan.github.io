// Les secrets de la pyramide — le monde en 3D : le rendu, la lumière, la vallée du Nil, le chantier, la pyramide
// coupée, l'atelier du scribe, le tombeau, le labyrinthe et le carré de fouille. Le jeu (jeu.js) pilote ce monde.
// Repère : x vers l'est, y vers le haut, z vers le sud, en mètres (les pyramides sont réduites environ quatre fois).
import * as THREE from '../jeu-3d-chateau/lib/three-gltf.min.js';
import { alea, toile, texture, faitTextures, matiere, prepare } from './matieres.js';
import { murTombeau, murAtelier, plafond } from './peintures.js';
import { cherche, repos } from './chargeur.js';

export { THREE };
export const V3 = THREE.Vector3;
export const calme = matchMedia('(prefers-reduced-motion: reduce)').matches;
const Q = new URLSearchParams(location.search);
export const borne = (x, a, b) => Math.max(a, Math.min(b, x));
export const doux = t => { t = borne(t, 0, 1); return t * t * (3 - 2 * t); };
const pas = (a, b, x) => doux((x - a) / (b - a));

export const M = { rendu: null, scene: null, cam: null, lieux: {}, lieu: '', temps: 0, qualite: 0, ombreSale: 3, proto: {}, nil: { eau: 0, limon: 0, saison: 1 }, surImage: null, apresImage: null, appels: 0 };

// ------------------------------------------------------------------ le relief de la vallée
export const axeNil = z => 62 + 7 * Math.sin(z * .018) + 3 * Math.sin(z * .041 + 1);
const DEMI = 16;                                        // demi-largeur du fleuve
export const VILLAGE = [22, 33], BUTTE = 10.5;
function bruit2(x, z) { const i = Math.floor(x), j = Math.floor(z), f = x - i, g = z - j, h = (a, b) => { const n = Math.sin(a * 127.1 + b * 311.7) * 43758.5453; return n - Math.floor(n); }; const u = f * f * (3 - 2 * f), v = g * g * (3 - 2 * g); return (h(i, j) * (1 - u) + h(i + 1, j) * u) * (1 - v) + (h(i, j + 1) * (1 - u) + h(i + 1, j + 1) * u) * v; }
const bordDesert = z => 5 + 4 * Math.sin(z * .03) + 2 * Math.sin(z * .083);
export function hauteur(x, z) {
  const d = Math.abs(x - axeNil(z)), plaine = .55 + .12 * bruit2(x * .12, z * .12);
  let h = d < DEMI ? -2.4 : -2.4 + (plaine + 2.4) * pas(DEMI, DEMI + 5, d);
  if (d >= DEMI) {
    const k = pas(0, 16, bordDesert(z) - x);             // la marche vers le désert, à l'ouest
    if (k > 0) {
      const loin = pas(105, 190, Math.hypot(x + 45, (z - 15) * .9)), dunes = (bruit2(x * .035 + 9, z * .05) * 9 + bruit2(x * .09, z * .11 + 4) * 2.2) * loin + bruit2(x * .11, z * .11) * .7 * pas(6, 20, bordDesert(z) - x);
      h += k * (4.6 + dunes - .3);
    }
    const e = pas(24, 62, x - axeNil(z) - DEMI);          // les collines de l'est
    if (x > axeNil(z)) h += e * (5 + 13 * bruit2(x * .03, z * .035 + 7));
  }
  const b = Math.hypot(x - VILLAGE[0], z - VILLAGE[1]);
  if (b < BUTTE + 5) h = Math.max(h, .5 + 1.55 * (1 - pas(BUTTE - 2, BUTTE + 5, b)));
  const p = Math.hypot((x - axeNil(z) + DEMI + 3.2) / 5.2, (z - 5) / 11);        // une petite plage, pour les animaux
  if (p < 1.4 && d >= DEMI - 6 && x < axeNil(z)) h = h + (Math.max(h, .3) - h) * (1 - pas(.45, 1.15, p));
  return h;
}
export const PLAGE = z => axeNil(z) - DEMI - 2.6;

// ------------------------------------------------------------------ la mise en place du rendu
let hemi, soleil, lampes = [], ciel, sable, eau, poussiere, rayonLum, envDehors, envDedans;
export function creeRendu(canvas) {
  const r = new THREE.WebGLRenderer({ canvas, antialias: true, powerPreference: 'high-performance', preserveDrawingBuffer: Q.has('photo') });
  r.shadowMap.enabled = true; r.shadowMap.type = THREE.PCFShadowMap; r.shadowMap.autoUpdate = false;
  r.toneMapping = THREE.ACESFilmicToneMapping; r.info.autoReset = false; M.rendu = r;
  M.scene = new THREE.Scene(); M.scene.fog = new THREE.Fog(0xf3d9a8, 120, 420);
  M.cam = new THREE.PerspectiveCamera(32, 1, .3, 1200);
  hemi = new THREE.HemisphereLight(0xcfe2ff, 0xc79a5c, 1); M.scene.add(hemi);
  soleil = new THREE.DirectionalLight(0xffdca0, 3.4); soleil.castShadow = true; soleil.shadow.radius = 3; M.scene.add(soleil, soleil.target);
  for (let i = 0; i < 2; i++) { const l = new THREE.PointLight(0xff9a40, 0, 14, 1.6); l.visible = false; lampes.push(l); M.scene.add(l); } M.lum = lampes;
  return r;
}
export function regleQualite(n) {
  M.qualite = n; const pr = Q.has('pr') ? +Q.get('pr') : Math.min(window.devicePixelRatio || 1, [1.6, 1.25, 1, .75][n]); M.rendu.setPixelRatio(pr);
  const t = [2048, 1536, 1024, 512][n], o = soleil.shadow; if (o.mapSize.x !== t) { o.mapSize.set(t, t); if (o.map) { o.map.dispose(); o.map = null; } }
  for (const l of M.allege || []) l.count = Math.ceil(l.userData.n * [1, .85, .6, .4][n]);
  if (poussiere) poussiere.geometry.setDrawRange(0, [260, 200, 130, 70][n]);
  M.ombreSale = 3; taille();
}
export function taille() { const w = innerWidth, h = innerHeight; M.rendu.setSize(w, h, false); M.cam.aspect = w / h; M.cam.updateProjectionMatrix(); vue.sale = true; }

// ------------------------------------------------------------------ la caméra : une vue cadre une boule dans la place laissée libre par l'interface
export const vue = { c: new V3(), az: .8, el: .3, r: 60, dist: 100, decx: 0, decy: 0, uaz: 0, uel: 0, uz: 1, laz: .6, lel: [.05, 1.2], marge: { h: 0, b: 0, g: 0, d: 0 }, vol: null, sale: true };
const doucem = { h: 0, b: 0, g: 0, d: 0 };
export function margeNette() { Object.assign(doucem, vue.marge); }
function place(dt = 1) {
  const q = calme ? 1 : 1 - Math.exp(-dt * 7); for (const k in doucem) doucem[k] += (vue.marge[k] - doucem[k]) * q;
  const W = innerWidth, H = innerHeight, m = doucem, lw = Math.max(120, W - m.g - m.d), lh = Math.max(110, H - m.h - m.b);
  const t = Math.tan(M.cam.fov * Math.PI / 360), tv = t * lh / H, th = t * (W / H) * lw / W, k = Math.min(tv, th);
  vue.dist = vue.r / Math.sin(Math.atan(k)) * vue.uz;
  const az = vue.az + vue.uaz, el = borne(vue.el + vue.uel, vue.lel[0], vue.lel[1]), c = vue.c;
  M.cam.position.set(c.x + vue.dist * Math.cos(el) * Math.sin(az), c.y + vue.dist * Math.sin(el), c.z + vue.dist * Math.cos(el) * Math.cos(az));
  if (M.lieu === 'dehors') M.cam.position.y = Math.max(M.cam.position.y, hauteur(M.cam.position.x, M.cam.position.z) + .9, 1.2);
  M.cam.lookAt(c); M.cam.near = Math.max(.1, vue.dist * .02); M.cam.far = Math.max(60, vue.dist * 3 + 700);
  M.cam.setViewOffset(W, H, W / 2 - (m.g + lw / 2), H / 2 - (m.h + lh / 2), W, H); M.cam.updateMatrixWorld();
}
export function regarde(v, duree = 1.6) {                 // v : { c: [x, y, z], az, el, r, laz (débattement), lel }
  const de = { c: vue.c.clone(), az: vue.az + vue.uaz, el: vue.el + vue.uel, r: vue.r * vue.uz }, a = { c: new V3(...v.c), az: v.az, el: v.el, r: v.r };
  vue.laz = v.laz ?? .6; vue.lel = v.lel || [Math.max(.04, v.el - .3), Math.min(1.5, v.el + .5)];
  vue.uaz = vue.uel = 0; vue.uz = 1; if (Math.abs(a.az - de.az) > Math.PI) de.az += Math.sign(a.az - de.az) * 6.28318;
  if (calme) duree = 0;
  if (!duree) { vue.vol = null; vue.c.copy(a.c); vue.az = a.az; vue.el = a.el; vue.r = a.r; margeNette(); place(); return Promise.resolve(); }
  if (vue.vol) vue.vol.fin();
  return new Promise(fin => { vue.vol = { t: 0, d: duree, de, a, fin }; });
}
function vole(dt) {
  const v = vue.vol; if (!v) return; v.t += dt; const k = doux(v.t / v.d);
  vue.c.lerpVectors(v.de.c, v.a.c, k); vue.az = v.de.az + (v.a.az - v.de.az) * k; vue.el = v.de.el + (v.a.el - v.de.el) * k;
  vue.r = Math.exp(Math.log(v.de.r) * (1 - k) + Math.log(v.a.r) * k);
  if (v.t >= v.d) { vue.vol = null; v.fin(); }
}
export function tourne(dx, dy) { vue.uaz = borne(vue.uaz - dx, -vue.laz, vue.laz); vue.uel = borne(vue.uel + dy, vue.lel[0] - vue.el, vue.lel[1] - vue.el); }
export function zoome(k) { vue.uz = borne(vue.uz * k, .6, 1.35); }
export function ecran(p) { const v = p.clone().project(M.cam); return { x: (v.x + 1) / 2 * innerWidth, y: (1 - v.y) / 2 * innerHeight, devant: v.z < 1 }; }
const lance = new THREE.Raycaster();
export function rayon(x, y) { lance.setFromCamera(new THREE.Vector2(x / innerWidth * 2 - 1, 1 - y / innerHeight * 2), M.cam); return lance.ray; }
export function surPlan(x, y, haut) { return rayon(x, y).intersectPlane(new THREE.Plane(new V3(0, 1, 0), -haut), new V3()); }

// ------------------------------------------------------------------ outils de construction
const mtx = new THREE.Matrix4(), qt = new THREE.Quaternion(), eu = new THREE.Euler();
export const pose = (x, y, z, ry = 0, s = 1, rx = 0, rz = 0) => new THREE.Matrix4().compose(new V3(x, y, z), new THREE.Quaternion().setFromEuler(new THREE.Euler(rx, ry, rz, 'YXZ')), typeof s === 'number' ? new V3(s, s, s) : new V3(...s));
export function seme(g, proto, mats, couleurs) {          // un modèle planté de nombreuses fois : un appel de dessin par matière
  const l = []; const boule = new THREE.Sphere();
  for (const m of proto.children) {
    const i = new THREE.InstancedMesh(m.geometry, m.material, mats.length); mats.forEach((a, k) => { i.setMatrixAt(k, a); if (couleurs) i.setColorAt(k, couleurs[k]); });
    i.castShadow = m.castShadow; i.receiveShadow = m.receiveShadow; i.userData.n = mats.length; i.computeBoundingSphere(); g.add(i); l.push(i);
  }
  return l;
}
export function pose1(g, nom, x, y, z, ry = 0, s = 1) {   // un exemplaire
  const o = M.proto[nom].clone(); o.position.set(x, y, z); o.rotation.y = ry; o.scale.setScalar(s); g.add(o); return o;
}
export function boite(l, h, p, mat, uv = 1) {              // une boîte aux coordonnées de texture en mètres, posée sur y = 0
  const g = new THREE.BoxGeometry(l, h, p); g.translate(0, h / 2, 0); metres(g, uv); blanc(g, { bois: [.5, .3, .15], brique: [.82, .64, .43] }[mat]); const m = new THREE.Mesh(g, typeof mat === 'string' ? matiere(mat) : mat); m.castShadow = m.receiveShadow = true; return m;
}
export function metres(g, k = 1) { const p = g.attributes.position, n = g.attributes.normal, u = g.attributes.uv; for (let i = 0; i < p.count; i++) { const a = Math.abs(n.getX(i)), b = Math.abs(n.getY(i)), c = Math.abs(n.getZ(i)); b > a && b > c ? u.setXY(i, p.getX(i) * k, p.getZ(i) * k) : a > c ? u.setXY(i, p.getZ(i) * k, p.getY(i) * k) : u.setXY(i, p.getX(i) * k, p.getY(i) * k); } return g; }
export function blanc(g, c = [1, 1, 1]) { const n = g.attributes.position.count, a = new Float32Array(n * 3); for (let i = 0; i < n; i++) a.set(c, i * 3); g.setAttribute('color', new THREE.BufferAttribute(a, 3)); return g; }

// ------------------------------------------------------------------ le ciel, le sable, l'eau
const SOL = new V3(-.62, .5, .6).normalize();             // le soleil de fin d'après-midi, au sud-ouest
const COUL = { zenith: new THREE.Color('#4f97d6'), milieu: new THREE.Color('#a9d0e8'), horizon: new THREE.Color('#fbe2b2') };
function fabriqueCiel() {
  const m = new THREE.ShaderMaterial({ side: THREE.BackSide, depthWrite: false, fog: false, uniforms: { sol: { value: SOL }, z: { value: COUL.zenith }, mi: { value: COUL.milieu }, h: { value: COUL.horizon } },
    vertexShader: 'varying vec3 d; void main(){ d = position; vec4 p = projectionMatrix * vec4(mat3(modelViewMatrix) * position, 1.0); gl_Position = p.xyww; }',
    fragmentShader: `varying vec3 d; uniform vec3 sol, z, mi, h;
      float al(vec2 p){ return fract(sin(dot(p, vec2(127.1, 311.7))) * 43758.5453); }
      float br(vec2 p){ vec2 i = floor(p), f = fract(p); f = f * f * (3.0 - 2.0 * f); return mix(mix(al(i), al(i + vec2(1, 0)), f.x), mix(al(i + vec2(0, 1)), al(i + vec2(1, 1)), f.x), f.y); }
      void main(){ vec3 n = normalize(d); float y = max(n.y, 0.0); vec3 c = mix(h, mi, smoothstep(-0.02, 0.13, y)); c = mix(c, z, smoothstep(0.06, 0.45, y));
        float s = max(dot(n, sol), 0.0); c += vec3(1.0, 0.72, 0.36) * (pow(s, 7.0) * 0.28 + pow(s, 700.0) * 5.0);
        vec2 q = n.xz / (y + 0.16); float w = br(q * vec2(1.1, 3.4) + 3.0) * 0.6 + br(q * vec2(3.0, 9.0)) * 0.3 + br(q * vec2(7.0, 19.0)) * 0.1; c = mix(c, vec3(1.0, 0.95, 0.86), smoothstep(0.56, 0.86, w) * smoothstep(0.03, 0.22, y) * 0.5);
        gl_FragColor = vec4(c, 1.0); #include <colorspace_fragment>
      }`.replace('#include', '\n#include').replace('<colorspace_fragment>', '<colorspace_fragment>\n') });
  ciel = new THREE.Mesh(new THREE.SphereGeometry(10, 32, 20), m); ciel.frustumCulled = false; ciel.renderOrder = -5; ciel.raycast = () => {}; return ciel;
}
function texSable() {                                      // rvb : le relief des rides du sable (carte de normales) ; a part : un bruit
  const t = 256, r = alea(5), h = new Float32Array(t * t), T = 6.28318 / t;
  const ph = [r() * 6, r() * 6, r() * 6];
  for (let j = 0; j < t; j++) for (let i = 0; i < t; i++) { const w = Math.sin(i * T * 2 + ph[0]) * 9 + Math.sin(j * T * 3 + ph[1]) * 5 + Math.sin((i + j) * T * 2 + ph[2]) * 6, a = (j + w) * T * 14; h[j * t + i] = Math.sin(a) * .5 + Math.sin(a * 2 + 1) * .12 + (r() - .5) * .5; }
  const c = toile(t, t, x => { const d = x.createImageData(t, t); for (let j = 0; j < t; j++) for (let i = 0; i < t; i++) { const g = (a, b) => h[((b + t) % t) * t + (a + t) % t], n = new V3((g(i - 1, j) - g(i + 1, j)) * .55, (g(i, j - 1) - g(i, j + 1)) * .55, 1).normalize(), k = (j * t + i) * 4; d.data[k] = n.x * 127 + 128; d.data[k + 1] = n.y * 127 + 128; d.data[k + 2] = 128 + h[j * t + i] * 90; d.data[k + 3] = 255; } x.putImageData(d, 0, 0); });
  const x = new THREE.CanvasTexture(c); x.wrapS = x.wrapT = THREE.RepeatWrapping; x.anisotropy = 4; return x;
}
const uni = { rides: { value: null }, uEau: { value: 0 }, uSaison: { value: 1 }, uTemps: { value: 0 }, uLimon: { value: 0 } };
function matSable(plaine) {                                // le sol du dehors : sable, champs, berges ; ou seulement du sable
  const m = new THREE.MeshStandardMaterial({ roughness: 1, color: 0xffffff });
  m.onBeforeCompile = s => {
    Object.assign(s.uniforms, uni);
    s.vertexShader = s.vertexShader.replace('#include <common>', '#include <common>\n' + (plaine ? 'attribute float champ; varying float vChamp;' : '') + ' varying vec3 vMonde;').replace('#include <begin_vertex>', '#include <begin_vertex>\n vMonde = (modelMatrix * vec4(position, 1.0)).xyz;' + (plaine ? ' vChamp = champ;' : ''));
    s.fragmentShader = s.fragmentShader.replace('#include <common>', `#include <common>
      varying vec3 vMonde; ${plaine ? 'varying float vChamp;' : ''} uniform sampler2D rides; uniform float uEau, uSaison;
      float alea2(vec2 p){ return fract(sin(dot(p, vec2(12.9898, 78.233))) * 43758.5453); }`)
      .replace('#include <color_fragment>', `
      vec2 w = vMonde.xz; float loin = length(vViewPosition); float g1 = texture2D(rides, w * 0.31).b - 0.5, g2 = texture2D(rides, w * 0.021 + 0.3).b - 0.5, g3 = texture2D(rides, w * 0.0063).b - 0.5;
      vec3 c = mix(vec3(0.60, 0.36, 0.155), vec3(0.76, 0.51, 0.26), clamp(0.5 + g2 * 1.1 + g3 * 1.2, 0.0, 1.0)) * (1.0 + g1 * 0.22); float sab = 1.0;
      ${plaine ? `
      float pl = smoothstep(0.35, 0.65, vChamp + g2 * 0.5); sab = 1.0 - pl;
      vec2 q = vec2(w.x + w.y * 0.12 + sin(w.y * 0.05) * 1.5, w.y - w.x * 0.1) / vec2(7.5, 12.0), id = floor(q), f = fract(q); float al = alea2(id);
      float bord = min(min(f.x, 1.0 - f.x) * 7.5, min(f.y, 1.0 - f.y) * 12.0);
      float sais = clamp(uSaison + (al - 0.5) * 0.24 * step(0.5, uSaison), 0.0, 2.0);
      vec3 limon = vec3(0.115, 0.07, 0.036) * (0.85 + 0.5 * al), vert = mix(vec3(0.13, 0.27, 0.045), vec3(0.27, 0.40, 0.075), al), dore = mix(vec3(0.72, 0.46, 0.11), vec3(0.83, 0.58, 0.2), al);
      vec3 ch = sais < 1.0 ? mix(limon, vert, sais) : mix(vert, dore, sais - 1.0);
      float sil = sin((mod(id.x + id.y, 2.0) < 0.5 ? w.x : w.y) * 6.0) * exp(-loin * 0.018) * smoothstep(0.35, 0.6, vMonde.y); ch *= 1.0 + sil * 0.17 + g1 * 0.3;
      vec3 talus = mix(vec3(0.19, 0.125, 0.06), vec3(0.23, 0.27, 0.075), clamp(uSaison, 0.0, 1.0) * 0.8); ch = mix(talus * (1.0 + g1 * 0.4), ch, smoothstep(0.22, 0.42, bord)); 
      ch = mix(vec3(0.05, 0.12, 0.12), ch, smoothstep(0.05, 0.12, min(f.x, 1.0 - f.x) * 7.5));
      float mur = smoothstep(0.55, 0.95, vChamp); vec3 herbe = vec3(0.23, 0.3, 0.09) * (1.0 + g1 * 0.5 + g2 * 0.6); c = mix(c, mix(herbe, ch, mur), pl);
      float mouille = 1.0 - smoothstep(uEau + 0.1, uEau + 0.75, vMonde.y); c = mix(c, c * vec3(0.42, 0.36, 0.3), mouille * step(-9.0, uEau));` : ''}
      diffuseColor.rgb *= c;`)
      .replace('#include <normal_fragment_maps>', `
      { vec2 r1 = texture2D(rides, vMonde.xz * 0.16).rg - 0.5; float k = sab * 0.9 * exp(-length(vViewPosition) * 0.012); vec3 nm = normalize((viewMatrix * vec4(r1.x * k, 0.0, r1.y * k, 0.0)).xyz + normal); normal = nm; }`);
  };
  m.customProgramCacheKey = () => 'sable' + plaine; m.name = 'sable'; return m;
}
function fabriqueSol() {
  const nx = 150, nz = 132, g = new THREE.BufferGeometry(), P = [], C = [], I = [], serre = (t, a, b, m, k) => { const s = t * 2 - 1, u = Math.sign(s) * (Math.abs(s) * (1 - k) + Math.abs(s) ** 3 * k); return u < 0 ? m + (m - a) * u : m + (b - m) * u; };
  for (let j = 0; j <= nz; j++) for (let i = 0; i <= nx; i++) {
    const x = serre(i / nx, -330, 260, 18, .62), z = serre(j / nz, -330, 250, 28, .62); P.push(x, hauteur(x, z), z);
    const d = Math.abs(x - axeNil(z)) - DEMI, o = bordDesert(z) - x, e = x - axeNil(z) - DEMI, v = Math.hypot(x - VILLAGE[0], z - VILLAGE[1]);
    C.push(d < 0 ? .6 : borne(Math.min(d / 5, (4 - o) / 5, (27 - e) / 6, (v - BUTTE + 1) / 5), 0, 1));
  }
  for (let j = 0; j < nz; j++) for (let i = 0; i < nx; i++) { const a = j * (nx + 1) + i, b = a + nx + 1; I.push(a, b, a + 1, a + 1, b, b + 1); }
  g.setAttribute('position', new THREE.Float32BufferAttribute(P, 3)); g.setAttribute('champ', new THREE.Float32BufferAttribute(C, 1)); g.setIndex(I); g.computeVertexNormals();
  sable = new THREE.Mesh(g, matSable(true)); sable.receiveShadow = true; return sable;
}
function fabriqueEau() {
  const nx = 96, nz = 90, P = [], H = [], I = [], x0 = 2, x1 = 122;
  for (let j = 0; j <= nz; j++) for (let i = 0; i <= nx; i++) { const x = x0 + (x1 - x0) * i / nx, s = j / nz * 2 - 1, z = 10 + 240 * Math.sign(s) * (Math.abs(s) * .5 + Math.abs(s) ** 3 * .5); P.push(x, 0, z); H.push(hauteur(x, z)); }
  for (let j = 0; j < nz; j++) for (let i = 0; i < nx; i++) { const a = j * (nx + 1) + i, b = a + nx + 1; I.push(a, b, a + 1, a + 1, b, b + 1); }
  const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.Float32BufferAttribute(P, 3)); g.setAttribute('fond', new THREE.Float32BufferAttribute(H, 1)); g.setIndex(I);
  const m = new THREE.ShaderMaterial({ transparent: true, depthWrite: false, uniforms: { ...uni, sol: { value: SOL }, z: { value: COUL.zenith }, h: { value: COUL.horizon }, mi: { value: COUL.milieu }, fc: { value: M.scene.fog.color }, fn: { value: 0 }, ff: { value: 1 } },
    vertexShader: 'attribute float fond; varying vec3 w; varying float p; uniform float uEau; void main(){ vec4 q = modelMatrix * vec4(position, 1.0); w = q.xyz; p = uEau - fond; gl_Position = projectionMatrix * viewMatrix * q; }',
    fragmentShader: `varying vec3 w; varying float p; uniform sampler2D rides; uniform float uTemps, uLimon, fn, ff; uniform vec3 sol, z, h, mi, fc;
      void main(){ if (p < 0.0) discard; float d = distance(cameraPosition, w);
        vec2 a = texture2D(rides, w.xz * vec2(0.05, 0.035) + vec2(uTemps * 0.012, -uTemps * 0.03)).rg - 0.5, b = texture2D(rides, w.zx * vec2(0.13, 0.11) + vec2(uTemps * 0.03, uTemps * 0.017)).rg - 0.5, e = texture2D(rides, w.xz * 0.011 - uTemps * 0.004).rg - 0.5;
        float k = 0.55 / (1.0 + d * 0.009); vec3 n = normalize(vec3((a.x + b.x * 0.8 + e.x) * k, 1.0, (a.y + b.y * 0.8 + e.y) * k)); vec3 v = normalize(cameraPosition - w), r = reflect(-v, n); r.y = abs(r.y);
        float f = 0.03 + 0.97 * pow(1.0 - max(dot(n, v), 0.0), 5.0); f = min(f, 0.72);
        vec3 ci = mix(mix(h, mi, smoothstep(0.0, 0.16, r.y)), z, smoothstep(0.1, 0.62, r.y)); float pr = smoothstep(0.0, 2.2, p);
        vec3 cl = mix(vec3(0.2, 0.36, 0.27), vec3(0.028, 0.15, 0.19), pr); cl = mix(cl, mix(vec3(0.34, 0.2, 0.085), vec3(0.26, 0.15, 0.065), pr), uLimon * 0.95); f *= 1.0 - 0.55 * uLimon;
        vec3 c = mix(cl, ci, f); c += vec3(1.0, 0.8, 0.5) * pow(max(dot(r, sol), 0.0), 220.0) * 2.2 + vec3(1.0, 0.85, 0.6) * pow(max(dot(r, normalize(sol + vec3(0.0, -0.2, 0.0))), 0.0), 24.0) * 0.1;
        float ec = smoothstep(0.16, 0.0, abs(p - 0.1 - 0.05 * sin(w.z * 0.9 + uTemps * 1.3))) * 0.35; c = mix(c, vec3(0.95, 0.92, 0.82), ec);
        float al = clamp(smoothstep(0.0, 0.7, p) * 0.94 + f * 0.4 + ec, 0.0, 0.97); c = mix(c, fc, smoothstep(fn, ff, d));
        gl_FragColor = vec4(c, al);
        #include <tonemapping_fragment>
        #include <colorspace_fragment>
      }` });
  eau = new THREE.Mesh(g, m); eau.renderOrder = 2; eau.raycast = () => {}; return eau;
}
// le niveau de l'eau, le limon et la saison des champs (0 : terre noire, 1 : pousses vertes, 2 : blé mûr)
export function nil(o) { Object.assign(M.nil, o); uni.uEau.value = M.nil.eau; uni.uLimon.value = M.nil.limon; uni.uSaison.value = M.nil.saison; eau.position.y = M.nil.eau; if (M.boeufs) { const sec = M.nil.eau < .3; M.boeufs.forEach(b => { b.visible = sec; }); M.betes.ibis.visible = sec; M.betes.crocodile.position.y = Math.max(M.betes.crocodile.userData.y ??= M.betes.crocodile.position.y, M.nil.eau - .3); M.betes.hippopotame.position.y = -.75 + M.nil.eau; M.lotus.forEach(l => { l.position.y = M.nil.eau; }); } if (M.ble) { const s = M.nil.saison; M.ble.visible = s > .12 && M.nil.eau < .5; M.ble.material.color.setRGB(...(s < 1 ? [.3, .52, .1] : [.3 + .72 * (s - 1), .52 + .16 * (s - 1), .1 + .1 * (s - 1)])); M.ble.material.userData.h.value = borne(s, .05, 1.3); } }

// ------------------------------------------------------------------ la vallée du Nil et le chantier
export const LIEUX = { pyramide: [-82, -42], chantier: [-64, 44], sphinx: [-27, -14], piste: 92 };
function dehors() {
  const g = new THREE.Group(), r = alea(17); g.add(fabriqueCiel(), fabriqueSol(), fabriqueEau());
  const h = hauteur, blanc3 = () => new THREE.Color().setScalar(.88 + r() * .2);
  { const [x, z] = LIEUX.pyramide; const o = pose1(g, 'pyramide', x, 4.6, z); M.pyramide = o; }
  { const [x, z] = LIEUX.sphinx; M.sphinx = pose1(g, 'sphinx', x, h(x, z) + .25, z, Math.PI / 2, 1.05); }
  // la pyramide en chantier : des rangs de blocs, un par un
  const [cx, cz] = LIEUX.chantier, y0 = 4.7, H = 1.35, B = 2.1, mats = [], cs = [], N = 24, rangs = 8;
  const bloc = (x, y, z, s, q) => { mats.push(pose(x, y, z, (r() - .5) * .05 + (q || 0), [s * (.95 + r() * .04), H * .985, s * (.95 + r() * .04)])); const k = .86 + r() * .2; cs.push(new THREE.Color(.93 * k, .78 * k, .53 * k)); };
  for (let k = 0; k < rangs; k++) { const n = N - k * 2 + 0, a = (n - 1) / 2 * B - k * .0; const dem = a; for (let i = 0; i < n; i++) { const u = -dem + i * B; for (const [x, z] of [[u, -dem], [u, dem], ...(i && i < n - 1 ? [[-dem, u], [dem, u]] : [])]) bloc(cx + x, y0 + k * H, cz + z, B); } }
  const nh = N - rangs * 2; for (let i = 0; i < nh + 2; i++) for (let j = 0; j < nh + 2; j++) if ((i + j * 3) % 4 && r() < .32 + .5 * (j < 3)) bloc(cx + (i - (nh + 1) / 2) * B, y0 + rangs * H, cz + (j - (nh + 1) / 2) * B, B);
  for (let i = 0; i < 26; i++) bloc(cx + 32 + r() * 9, h(cx + 36, cz) - .1 + 0, cz - 18 + r() * 30, 1.5 + r() * .6, r() * 3);       // des blocs qui attendent
  const col = seme(g, M.proto.bloc, mats, cs);
  const plat = boite((N - rangs * 2 + 2) * B - .2, .3, (N - rangs * 2 + 2) * B - .2, 'pierre'); plat.position.set(cx, y0 + rangs * H - .32, cz); plat.geometry.attributes.color.array.forEach((_, i, a) => { a[i] = [.8, .62, .38][i % 3]; }); g.add(plat);
  // la rampe : une hypothèse parmi d'autres, faite de briques et de débris de taille
  const hr = rangs * H - .1, L = 37, zr = cz + (N / 2) * B - 9, ramp = rampe(hr, L + 9, 8.5, 5.6); ramp.position.set(cx - 4, y0 - .25, zr); g.add(ramp); M.rampe = { x: cx - 4, z0: zr + L + 9, z1: zr, h: hr, y: y0 };
  const tir = [], tr1 = [], blo = [], pentes = Math.atan2(hr, L + 9), surRampe = (u, dx) => [cx - 4 + dx, y0 - .2 + hr * (1 - u), zr + (L + 9) * u];
  for (const u of [.32, .74]) { const [x, y, z] = surRampe(u, 0); tr1.push(pose(x, y, z, Math.PI, 1.25, -pentes)); blo.push(pose(x, y + .4 * Math.cos(pentes), z, Math.PI, [1.6, 1.5, 2.4], -pentes)); for (let k = 0; k < 5; k++) for (const s of [-1, 1]) { const [a, b, c] = surRampe(u - .085 - k * .038, s * .85); tir.push(pose(a, b, c, Math.PI, 1.3)); } }
  seme(g, M.proto.tireur, tir); seme(g, M.proto.traineau, tr1); seme(g, M.proto.bloc, blo, blo.map(() => new THREE.Color(.95, .8, .55)));
  // les maisons : le village des paysans sur sa butte, et la ville des bâtisseurs près du chantier
  const m1 = [], m2 = [], vil = (x, z, ry, t) => (t ? m2 : m1).push(pose(x, h(x, z) + .02, z, ry, 1.12));
  const [vx, vz] = VILLAGE; vil(vx + 5.4, vz + 1, 1.2, 0); vil(vx - 1.5, vz - 5.2, .9, 1); vil(vx - 5.6, vz + 3.4, 1.35, 0); vil(vx + 1.2, vz + 7, 1.05, 1);
  M.ville = [-17, 58]; const [wx, wz] = M.ville; vil(wx - 6, wz - 7.5, .55, 1); vil(wx + 2.5, wz - 9, .75, 0); vil(wx - 9, wz + 1.5, 1.05, 0); vil(wx - 16, wz - 9, .8, 0); vil(wx - 4, wz - 17, .7, 1);
  seme(g, M.proto.maison1, m1); seme(g, M.proto.maison2, m2); M.four = pose1(g, 'four', wx + 1.5, h(wx, wz), wz + 1.5, .7, 1.25);
  const pe = (n, l) => seme(g, M.proto[n], l.map(([x, z, ry, s = 1.3]) => pose(x, h(x, z), z, ry, s)));
  pe('boulangere', [[wx - 1.4, wz + 2.6, .7], [vx + 1.5, vz + .5, 1.4], [vx + 8.8, vz - 3, .4]]);
  pe('porteur', [[wx + 5.5, wz - 3, 2.2], [wx - 11, wz + 7, -.8], [vx + 9, vz - 9, .9], [vx - 9.5, vz - 3, -1.2], [-30, 84, -1.2], [cx + 30, cz + 20, .4]]);
  M.boeufs = pe('boeuf', [[30, 9, 1.9, 1.05], [33, 13.5, 1.5, 1.0], [18, 14, .6, 1.0]]);
  // les palmiers, les papyrus, les lotus
  const pal = [], libre = (x, z) => Math.hypot(x - vx, z - vz) > 5 && Math.hypot(x - wx, z - wz) > 12;
  for (let i = 0; i < 34; i++) { const z = -150 + r() * 260, x = axeNil(z) - DEMI - 6.5 - r() * 2.6; if ((Math.abs(z - 2) > 15 || r() < .25) && libre(x, z)) pal.push([x, z]); }
  for (let i = 0; i < 30; i++) { const a = r() * 6.28, d = 8.5 + r() * 5; const x = vx + Math.cos(a) * d, z = vz + Math.sin(a) * d; if (i < 11 && Math.sin(a + .6) < .55) pal.push([x, z]); else if (i >= 11) { const z2 = -140 + r() * 250; pal.push([bordDesert(z2) + 2 + r() * 3, z2]); } }
  for (let i = 0; i < 26; i++) { const z = -150 + r() * 260; pal.push([axeNil(z) + DEMI + 6 + r() * 14, z]); }
  pal.sort(() => r() - .5); const lp = seme(g, M.proto.palmier, pal.map(([x, z]) => pose(x, h(x, z) - .1, z, r() * 6.28, .85 + r() * .5)));
  const pap = [], lot = []; for (let i = 0; i < 170; i++) { const z = -120 + r() * 210, s = r() < .72 ? -1 : 1, x = axeNil(z) + s * (DEMI + .4 + r() * 2.3); if (Math.abs(z - 5) < 11 && s < 0 && (r() < .86 || Math.abs(z - 5) < 8)) continue; pap.push(pose(x, h(x, z), z, r() * 6.28, .8 + r() * .6)); }
  for (let i = 0; i < 70; i++) { const z = -90 + r() * 170, s = r() < .75 ? -1 : 1, x = axeNil(z) + s * (DEMI - 1.2 - r() * 3.4); if (Math.abs(z - 9) < 6 && s < 0) continue; lot.push(pose(x, .02, z, r() * 6.28, 1 + r() * .8)); }
  const lpa = seme(g, M.proto.papyrus, pap), llo = seme(g, M.proto.lotus, lot); llo.forEach(m => { m.castShadow = false; }); M.lotus = llo; M.papyrus = lpa;
  M.allege = [...lp, ...lpa]; M.allege.forEach(m => { m.userData.n = m.count; });
  // le blé : des touffes dans les champs proches
  { const m = M.proto.ble.children[0], l = []; for (let i = 0; i < 2600; i++) { const z = -34 + r() * 74, x = 12 + r() * 30, d = Math.abs(x - axeNil(z)) - DEMI; if (d < 7 || Math.hypot(x - vx, z - vz) < BUTTE + 3.5 || x < bordDesert(z) + 4) continue; l.push(pose(x, h(x, z) - .02, z, r() * 6, 1 + r() * .35)); }
    const mt = new THREE.MeshStandardMaterial({ vertexColors: true, side: THREE.DoubleSide, roughness: .9 }); mt.userData.h = { value: 1 };
    mt.onBeforeCompile = s => { s.uniforms.uH = mt.userData.h; s.uniforms.uTemps = uni.uTemps; s.vertexShader = s.vertexShader.replace('#include <common>', '#include <common>\n uniform float uH, uTemps;').replace('#include <begin_vertex>', '#include <begin_vertex>\n transformed.y *= uH; transformed.x += sin(uTemps * 1.7 + instanceMatrix[3][0] * 0.35 + instanceMatrix[3][2] * 0.2) * 0.09 * position.y * uH;'); };
    { const gb = new THREE.Group(), or = new THREE.MeshStandardMaterial({ color: 0xf0b030, emissive: 0x5a3c08, side: THREE.DoubleSide, roughness: .9 }); for (let i = 0; i < 9; i++) { const q = new THREE.Mesh(m.geometry, or), a = i * 2.4, d = i ? .1 + .02 * i : 0; q.position.set(Math.cos(a) * d, 0, Math.sin(a) * d); q.rotation.y = a; q.scale.set(1.5, 1, 1.5); gb.add(q); } M.proto.gerbe = gb; }      // une touffe dorée, pour les images des boutons
    M.ble = new THREE.InstancedMesh(m.geometry, mt, l.length); l.forEach((a, i) => M.ble.setMatrixAt(i, a)); M.ble.receiveShadow = true; M.ble.frustumCulled = false; M.ble.userData.n = l.length; g.add(M.ble); M.allege.push(M.ble); }
  // les bateaux
  M.bateau = pose1(g, 'bateau', axeNil(10) + 1, .05, 10, 0, 1.15); M.barque = pose1(g, 'barque', axeNil(-18) - 4, .0, -18, .4, 1.3);
  // les animaux, sur la berge
  const bete = (n, x, z, ry, e, y = h(x, z)) => pose1(g, n, x, y, z, ry, e);
  M.betes = { crocodile: bete('crocodile', PLAGE(.5) - .2, .5, .75, 1.5), hippopotame: bete('hippopotame', PLAGE(6) + 4.6, 7, .9, 1.35, -.75), ibis: bete('ibis', PLAGE(10) - .4, 10.4, 2.5, 1.7) };
  // le pharaon et sa suite, devant le sphinx
  { const [x, z] = [-7.5, -4]; M.pharaon = pose1(g, 'pharaon', x, h(x, z), z, 1.1, 1.75); }
  // la piste des traîneaux
  const pz = LIEUX.piste, eq = new THREE.Group(); M.equipe = eq; eq.position.set(-14, h(-14, pz), pz); g.add(eq);
  { const t = M.proto.traineau.clone(); t.rotation.y = -Math.PI / 2; t.scale.setScalar(1.25); eq.add(t); const b = new THREE.Mesh(M.proto.bloc.children[0].geometry, matiere('pierre')); b.scale.set(2.5, 1.55, 1.7); b.position.set(.25, .4, 0); b.castShadow = b.receiveShadow = true; b.material = b.material.clone(); b.material.color.set(0xe8c894); eq.add(b);
    M.tireurs = seme(eq, M.proto.tireur, Array.from({ length: 20 }, (_, i) => pose(-4.6 - (i >> 1) * 1.35, 0, i % 2 ? .75 : -.75, -Math.PI / 2, 1.3))); M.tireurs.forEach(m => { m.frustumCulled = false; });
    const v = M.proto.verseur.clone(); v.scale.setScalar(1.3); v.position.set(-3.1, .32, -1.15); v.rotation.y = -Math.PI / 2; v.visible = false; eq.add(v); M.verseur = v; }
  // une bande de sable de la piste, dont la couleur dit si elle est sèche, humide ou boueuse
  { const pg = new THREE.PlaneGeometry(56, 5.5, 60, 6); pg.rotateX(-Math.PI / 2); const p = pg.attributes.position; for (let i = 0; i < p.count; i++) p.setY(i, h(p.getX(i) - 34, p.getZ(i) + pz) + .06); pg.computeVertexNormals();
    const c = toile(256, 32, x => { x.fillStyle = '#fff'; x.fillRect(0, 0, 256, 32); const l = x.createLinearGradient(0, 0, 0, 32); l.addColorStop(0, '#000'); l.addColorStop(.3, 'rgba(0,0,0,0)'); l.addColorStop(.7, 'rgba(0,0,0,0)'); l.addColorStop(1, '#000'); x.fillStyle = l; x.fillRect(0, 0, 256, 32); const e = x.createLinearGradient(0, 0, 256, 0); e.addColorStop(0, '#000'); e.addColorStop(.14, 'rgba(0,0,0,0)'); e.addColorStop(.86, 'rgba(0,0,0,0)'); e.addColorStop(1, '#000'); x.fillStyle = e; x.fillRect(0, 0, 256, 32); });
    M.piste = new THREE.Mesh(pg, new THREE.MeshStandardMaterial({ color: 0x6b4522, transparent: true, opacity: 0, roughness: 1, alphaMap: texture(c, 0, false), depthWrite: false, polygonOffset: true, polygonOffsetFactor: -2 })); M.piste.position.set(-34, 0, pz); M.piste.receiveShadow = true; M.piste.renderOrder = 1; g.add(M.piste); }
  // des oiseaux au loin
  { const b = new THREE.BufferGeometry(); b.setAttribute('position', new THREE.Float32BufferAttribute([0, 0, .5, 0, 0, -.4, 1.5, .2, 0, 0, 0, .5, 0, 0, -.4, -1.5, .2, 0], 3)); b.computeVertexNormals(); M.oiseaux = new THREE.InstancedMesh(b, new THREE.MeshBasicMaterial({ color: 0xfaf3e4, side: THREE.DoubleSide }), 14); M.oiseaux.frustumCulled = false; g.add(M.oiseaux); bougeOiseaux(0); }
  return g;
}
export function rampe(h, L, w0, w1) {                             // un long coin, qui descend de z = 0 (haut h) à z = L (niveau du sol)
  const g = new THREE.Group(), geo = new THREE.BufferGeometry(), P = [], U = [], f = (a, b, c, d, uv) => { P.push(...a, ...b, ...c, ...a, ...c, ...d); const q = uv; U.push(...q[0], ...q[1], ...q[2], ...q[0], ...q[2], ...q[3]); };
  const n = 12; for (let i = 0; i < n; i++) { const a = i / n, b = (i + 1) / n, ha = h * (1 - a), hb = h * (1 - b), za = L * a, zb = L * b; for (const s of [-1, 1]) { const A = [s * w1 / 2, ha, za], B = [s * w1 / 2, hb, zb], C = [s * (w1 / 2 + hb * .16), 0, zb], D = [s * (w1 / 2 + ha * .16), 0, za], q = [[za, ha], [zb, hb], [zb, 0], [za, 0]]; s > 0 ? f(A, D, C, B, [q[0], q[3], q[2], q[1]]) : f(A, B, C, D, q); } }
  geo.setAttribute('position', new THREE.Float32BufferAttribute(P, 3)); geo.setAttribute('uv', new THREE.Float32BufferAttribute(U, 2)); geo.computeVertexNormals(); blanc(geo, [.78, .55, .33]); const m = new THREE.Mesh(geo, matiere('brique')); m.castShadow = m.receiveShadow = true;
  const d = new THREE.PlaneGeometry(w1, Math.hypot(h, L), 1, 1); d.rotateX(-Math.PI / 2 + Math.atan2(h, L)); d.translate(0, h / 2, L / 2); metres(d); blanc(d, [.9, .68, .42]); const e = new THREE.Mesh(d, matiere('pierre')); e.receiveShadow = true; g.add(m, e); return g;
}
function bougeOiseaux(t) { for (let i = 0; i < 14; i++) { const a = t * .06 + (i < 9 ? .35 * Math.abs(i - 4) * .06 : 2 + i * .05), R = 60 + (i < 9 ? Math.abs(i - 4) * 2.4 : i * 2), b = Math.sin(t * 5 + i) * .5; M.oiseaux.setMatrixAt(i, mtx.compose(new V3(10 + Math.cos(a) * R, 34 + (i % 3) + (i > 8 ? 6 : 0), -20 - Math.sin(a) * R * .8), qt.setFromEuler(eu.set(0, a, 0)), new V3(1, 1 + b * 6, 1).multiplyScalar(1.1))); } M.oiseaux.instanceMatrix.needsUpdate = true; }

// ------------------------------------------------------------------ la pyramide coupée
function lieuCoupe() {
  const g = new THREE.Group(); g.add(ciel2(), solNu(9.0 * -1, 220)); const o = pose1(g, 'coupe', 0, 0, 0); M.coupe = o;
  // la seconde moitié, qui s'écarte pour montrer l'intérieur
  const p = M.proto.pyramide.clone(); const k = 40 / 56; p.scale.set(k * 1.004, 25.46 / 35.7 * 1.004, k * 1.004); const plan = new THREE.Plane(new V3(0, 0, 1), 0);
  p.traverse(m => { if (m.isMesh) { m.material = m.material.clone(); m.material.clippingPlanes = [plan]; m.material.clipShadows = true; } }); const cv = new THREE.Group(); cv.add(p); { const b = boite(54, 9, 21, 'pierre'); teinte(b, [.6, .36, .16]); b.position.set(0, -9.02, 10.52); const t = boite(54, .05, 21, 'uni'); teinte(t, [.76, .5, .22]); t.position.set(0, -.045, 10.52); cv.add(b, t); } g.add(cv); M.couvercle = cv; M.planCoupe = plan; M.rendu.localClippingEnabled = true;
  M.coupe.traverse(m => { if (!m.isMesh) return; if (m.material.name === 'coupe') { m.material = m.material.clone(); m.material.color.setRGB(.66, .6, .56); } if (m.material.name === 'paroi') { m.material = m.material.clone(); m.material.emissive.set(0xff9a2e); m.material.emissiveIntensity = 1.25; } });
  const pal = [[-24, 4], [25, 3], [-25.5, -8], [24, -13], [22.5, -4]].map(([x, z], i) => pose(x, 0, z - 6, i * 2, .55)); seme(g, M.proto.palmier, pal);
  const p1 = M.proto.porteur.clone(); p1.scale.setScalar(.62); p1.position.set(23, 0, -2); p1.rotation.y = .3; g.add(p1);
  return g;
}
export function ciel2() { const c = ciel.clone(); c.frustumCulled = false; return c; }
export function solNu(y, R) { const n = 40, g = new THREE.PlaneGeometry(R * 2, R * 2, n, n); g.rotateX(-Math.PI / 2); const p = g.attributes.position; for (let i = 0; i < p.count; i++) { const x = p.getX(i), z = p.getZ(i), d = Math.hypot(x, z); p.setY(i, bruit2(x * .03 + 3, z * .04) * 9 * pas(R * .3, R * .8, d)); } g.computeVertexNormals(); const m = new THREE.Mesh(g, matSable(false)); m.position.y = y; m.receiveShadow = true; return m; }

// ------------------------------------------------------------------ l'atelier du scribe
export function plan(l, h, tex, x, y, z, ry, dbl) { const g = new THREE.PlaneGeometry(l, h), m = new THREE.Mesh(g, new THREE.MeshStandardMaterial({ map: tex, roughness: .95, side: dbl ? THREE.DoubleSide : THREE.FrontSide })); m.position.set(x, y, z); m.rotation.y = ry; m.receiveShadow = true; return m; }
export const FEUILLE = { l: 2.3, h: 1.35, y: .632, z: 0 };
function atelier() {
  const g = new THREE.Group(), L = 9, P = 6.4, H = 3.5;
  const sol = boite(L + .8, .3, P + .8, 'pierre'); sol.position.y = -.3; teinte(sol, [.74, .5, .3]); g.add(sol);
  g.add(plan(L, H, texture(murAtelier(1400, 544, 5)), 0, H / 2, -P / 2, 0), plan(P, H, texture(murAtelier(1000, 544, 9)), L / 2, H / 2, 0, -Math.PI / 2));
  // le mur de gauche a une fenêtre : le soleil entre et dessine un carré de lumière
  const fz = -.9, fl = 1.25, fy = 2.05, fh = .85, tg = texture(murAtelier(1000, 544, 9));
  for (const [z0, z1, y0, y1] of [[-P / 2, fz - fl / 2, 0, H], [fz + fl / 2, P / 2, 0, H], [fz - fl / 2, fz + fl / 2, 0, fy], [fz - fl / 2, fz + fl / 2, fy + fh, H]]) {
    const w = plan(z1 - z0, y1 - y0, tg, -L / 2, (y0 + y1) / 2, (z0 + z1) / 2, Math.PI / 2), u = w.geometry.attributes.uv; for (let i = 0; i < 4; i++) { const a = u.getX(i) ? z0 : z1, b = u.getY(i) ? y1 : y0; u.setXY(i, .5 - a / P, b / H); } g.add(w);
    const ep = boite(.4, y1 - y0, z1 - z0, 'brique'); ep.position.set(-L / 2 - .21, y0, (z0 + z1) / 2); g.add(ep);
  }
  for (const [x, z, l, p] of [[0, -P / 2 - .21, L + .8, .4], [L / 2 + .21, 0, .4, P]]) { const e = boite(l, H, p, 'brique'); e.position.set(x, 0, z); g.add(e); }
  for (let i = 0; i < 7; i++) { const b = boite(.13, .13, 1.4, 'bois'); b.position.set(-L / 2 + .7 + i * 1.27, H - .05, -P / 2 + .5); g.add(b); }
  const nat = boite(4.8, .03, 3.4, 'natte'); teinte(nat, [.9, .68, .36]); nat.position.set(0, 0, .15); g.add(nat);
  M.table = pose1(g, 'table', 0, 0, 0); pose1(g, 'etagere', 1.0, 0, -2.75, 0, 1.12); pose1(g, 'vases', 3.65, 0, -2.35, .4, 1.1); pose1(g, 'coffre', 3.65, 0, -.5, -1.2, 1.1);
  M.scribe = pose1(g, 'scribe', -3.05, .02, -.6, 1.0, 1.25); M.chat = pose1(g, 'chat', 2.75, .02, 1.7, -.5, 1.15);
  const lam = pose1(g, 'lampe', -2.4, 0, -2.6, 0, 1.25); M.feuilleTex = toile(1380, 810, x => {}); const ft = texture(M.feuilleTex); ft.generateMipmaps = false; ft.minFilter = THREE.LinearFilter;
  const f = new THREE.Mesh(new THREE.PlaneGeometry(FEUILLE.l, FEUILLE.h), new THREE.MeshStandardMaterial({ map: ft, roughness: .95 })); f.rotation.x = -Math.PI / 2; f.position.set(0, FEUILLE.y, FEUILLE.z); f.receiveShadow = true; g.add(f); M.feuille = f; peintFeuille(null);
  M.petits = {}; for (const [n, x, z, ry] of [['palette', -1.42, .1, 1.35], ['calame', -1.32, .62, .5], ['godet', 1.4, -.55, 0], ['papyrus_roule', 1.42, .45, 1.2]]) M.petits[n] = pose1(g, n, x, .62, z, ry, n === 'godet' ? 1 : .95);
  return g;
}
export const teinte = (m, c) => { blanc(m.geometry, c); return m; };
export function peintFeuille(dessin) {                     // la grande feuille de papyrus, sur la table du scribe
  const c = M.feuilleTex, x = c.getContext('2d'), l = c.width, h = c.height, r = alea(77); x.fillStyle = '#ead7a4'; x.fillRect(0, 0, l, h);
  for (let i = 0; i < 90; i++) { x.fillStyle = `rgba(${r() < .5 ? '150,115,55' : '255,246,214'},${.05 + r() * .09})`; x.fillRect(0, r() * h, l, 2 + r() * 9); x.fillRect(r() * l, 0, 2 + r() * 9, h); }
  x.strokeStyle = 'rgba(130,90,40,.35)'; x.lineWidth = 10; x.strokeRect(0, 0, l, h); if (dessin) dessin(x, l, h);
  if (M.feuille) M.feuille.material.map.needsUpdate = true;
}

// ------------------------------------------------------------------ le tombeau
export const DIEUX = { horus: [-3.35, -1.95, .55], bastet: [-3.65, .75, 1.0], thot: [-1.25, -2.75, .12], osiris: [1.25, -2.75, -.12], anubis: [3.45, -1.9, -.65], sobek: [3.7, .75, -1.0] };
function tombeau() {
  const g = new THREE.Group(), L = 9.4, P = 7.2, H = 3.9;
  const sol = boite(L + .6, .3, P + .6, 'calcaire'); sol.position.y = -.3; teinte(sol, [.62, .47, .3]); g.add(sol);
  g.add(plan(L, H, texture(murTombeau(1600, 664, 'barque', 2)), 0, H / 2, -P / 2, 0), plan(P, H, texture(murTombeau(1226, 664, 'dieux', 0)), -L / 2, H / 2, 0, Math.PI / 2), plan(P, H, texture(murTombeau(1226, 664, 'champs', 4)), L / 2, H / 2, 0, -Math.PI / 2));
  const tp = texture(plafond(), 0); tp.wrapS = tp.wrapT = THREE.RepeatWrapping; tp.repeat.set(3, 1.1); const pl = plan(L, 2.6, tp, 0, H, -P / 2 + 1.3, 0); pl.rotation.x = Math.PI / 2; pl.castShadow = false; g.add(pl);
  for (const [x, z, l, p] of [[0, -P / 2 - .31, L + 1.2, .6], [L / 2 + .31, 0, .6, P], [-L / 2 - .31, 0, .6, P]]) { const e = boite(l, H, p, 'pierre'); teinte(e, [.5, .36, .22]); e.position.set(x, 0, z); g.add(e); }
  M.sarcophage = pose1(g, 'sarcophage', 0, 0, -.35, 0, .92); M.statues = {};
  for (const n in DIEUX) { const [x, z, ry] = DIEUX[n], s = boite(1.05, .42, 1.05, 'calcaire'); teinte(s, [.8, .64, .42]); s.position.set(x, 0, z); s.rotation.y = ry; if (n !== 'anubis') g.add(s); const o = pose1(g, n, x, n === 'anubis' ? 0 : .42, z, ry, n === 'anubis' ? 1.05 : ['horus', 'bastet'].includes(n) ? .92 : 1); o.userData.dieu = n; o.userData.socle = s; M.statues[n] = o; }
  M.lampes = [pose1(g, 'lampe', -2.35, 0, -2.2, 0, 1.2), pose1(g, 'lampe', 2.35, 0, -2.2, 0, 1.2)];
  pose1(g, 'coffre', -2.3, 0, 1.95, .5, .9); pose1(g, 'vases', 2.35, 0, 2.05, -.3, .95); return g;
}
// la poussière dorée qui danse dans un rai de lumière
function fabriquePoussiere() {
  const n = 260, p = new Float32Array(n * 3), r = alea(6); for (let i = 0; i < n * 3; i++) p[i] = r();
  const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.BufferAttribute(p, 3));
  const c = toile(32, 32, x => { const d = x.createRadialGradient(16, 16, 0, 16, 16, 16); d.addColorStop(0, '#fff'); d.addColorStop(.4, 'rgba(255,255,255,.5)'); d.addColorStop(1, 'rgba(255,255,255,0)'); x.fillStyle = d; x.fillRect(0, 0, 32, 32); });
  const m = new THREE.ShaderMaterial({ transparent: true, depthWrite: false, blending: THREE.AdditiveBlending, uniforms: { carte: { value: texture(c) }, t: uni.uTemps, a: { value: new V3() }, b: { value: new V3() }, ra: { value: 1 }, rb: { value: 1 }, e: { value: 600 } },
    vertexShader: `uniform vec3 a, b; uniform float t, ra, rb, e; varying float v; void main(){ float k = fract(position.x + t * 0.008 * (0.5 + position.y)); vec3 d = normalize(b - a), u = normalize(cross(d, vec3(0.0, 0.0, 1.0))), w = cross(d, u);
      float an = position.y * 6.283 + sin(t * 0.13 + position.z * 9.0) * 0.5, q = sqrt(position.z) * mix(ra, rb, k); vec3 p = mix(a, b, k) + (u * cos(an) + w * sin(an)) * q; v = (0.45 + 0.55 * sin(t * 0.9 + position.z * 40.0)) * smoothstep(0.0, 0.1, k) * smoothstep(1.0, 0.85, k); vec4 m = viewMatrix * vec4(p, 1.0); gl_PointSize = e * (0.012 + 0.016 * position.z) / -m.z; gl_Position = projectionMatrix * m; }`,
    fragmentShader: 'uniform sampler2D carte; varying float v; void main(){ gl_FragColor = vec4(1.0, 0.82, 0.5, texture2D(carte, gl_PointCoord).a * v * 0.75); }' });
  poussiere = new THREE.Points(g, m); poussiere.frustumCulled = false; poussiere.renderOrder = 6; poussiere.raycast = () => {};
  const rm = new THREE.ShaderMaterial({ transparent: true, depthWrite: false, side: THREE.DoubleSide, blending: THREE.AdditiveBlending, uniforms: { f: { value: .2 }, t: uni.uTemps }, vertexShader: 'varying vec2 u; varying vec3 n, w; void main(){ u = uv; n = normalize(normalMatrix * normal); vec4 p = modelViewMatrix * vec4(position, 1.0); w = normalize(-p.xyz); gl_Position = projectionMatrix * p; }',
    fragmentShader: 'varying vec2 u; varying vec3 n, w; uniform float f, t; void main(){ float b = pow(abs(dot(normalize(n), w)), 1.6); float s = 0.8 + 0.2 * sin(u.x * 50.0 + t * 0.2) * sin(u.x * 23.0 - t * 0.13); gl_FragColor = vec4(1.0, 0.8, 0.46, f * b * s * smoothstep(0.0, 0.55, u.y) * smoothstep(1.0, 0.93, u.y)); }' });
  rayonLum = new THREE.Mesh(new THREE.CylinderGeometry(1, 1, 1, 28, 1, true), rm); rayonLum.frustumCulled = false; rayonLum.renderOrder = 5; rayonLum.raycast = () => {}; M.scene.add(poussiere, rayonLum);
}
function rai(a, b, ra, rb, f) {                            // un rai de lumière de a vers b
  const on = !!a; poussiere.visible = rayonLum.visible = on; if (!on) return; const A = new V3(...a), B = new V3(...b), u = poussiere.material.uniforms; u.a.value.copy(A); u.b.value.copy(B); u.ra.value = ra; u.rb.value = rb; rayonLum.material.uniforms.f.value = f;
  rayonLum.geometry.dispose(); rayonLum.geometry = new THREE.CylinderGeometry(ra, rb, A.distanceTo(B), 28, 1, true); rayonLum.position.copy(A).add(B).multiplyScalar(.5); rayonLum.quaternion.setFromUnitVectors(new V3(0, 1, 0), A.clone().sub(B).normalize());
}

// ------------------------------------------------------------------ le labyrinthe : une grille « #.# », vue de haut
function mursTex() { return texture(toile(512, 256, (x, l, h) => { const c = murTombeau(1024, 512, 'dieux', 1); x.drawImage(c, 0, 40, 1024, 400, 0, 0, l, h); })); }
let texLaby;
export function labyrinthe(plan_) {                       // '#' un mur ; tout le reste est un couloir. Rend la position d'une case.
  const g = M.lieux.laby; if (M.murs) { g.remove(M.murs); M.murs.traverse(o => { if (o.geometry) o.geometry.dispose(); }); }
  const w = plan_[0].length, h = plan_.length, G = new THREE.Group(), o = (i, j) => new V3((i - (w - 1) / 2) * 1, 0, (j - (h - 1) / 2) * 1), Hm = .85; M.murs = G; texLaby = texLaby || mursTex();
  const P = [], N = [], U = [], T = [], TN = [], TU = [], mur = (i, j) => i < 0 || j < 0 || i >= w || j >= h || plan_[j][i] === '#', q = (L, a, b, c, d) => L.push(...a, ...b, ...c, ...a, ...c, ...d);
  for (let j = 0; j < h; j++) for (let i = 0; i < w; i++) {
    if (plan_[j][i] !== '#') continue; const c = o(i, j), x0 = c.x - .5, x1 = c.x + .5, z0 = c.z - .5, z1 = c.z + .5;
    q(T, [x0, Hm, z1], [x1, Hm, z1], [x1, Hm, z0], [x0, Hm, z0]); for (let k = 0; k < 6; k++) TN.push(0, 1, 0); q(TU, [x0, z1], [x1, z1], [x1, z0], [x0, z0]);
    const f = (a, b, n) => { q(P, [a[0], 0, a[1]], [b[0], 0, b[1]], [b[0], Hm, b[1]], [a[0], Hm, a[1]]); for (let k = 0; k < 6; k++) N.push(...n); const s = (i * 3 + j * 5) % 4 / 4; q(U, [s, 0], [s + .25, 0], [s + .25, 1], [s, 1]); };
    if (!mur(i, j + 1) || j === h - 1) f([x0, z1], [x1, z1], [0, 0, 1]); if (!mur(i, j - 1) || !j) f([x1, z0], [x0, z0], [0, 0, -1]); if (!mur(i + 1, j) || i === w - 1) f([x1, z1], [x1, z0], [1, 0, 0]); if (!mur(i - 1, j) || !i) f([x0, z0], [x0, z1], [-1, 0, 0]);
  }
  const mk = (p, n, u, m) => { const b = new THREE.BufferGeometry(); b.setAttribute('position', new THREE.Float32BufferAttribute(p, 3)); b.setAttribute('normal', new THREE.Float32BufferAttribute(n, 3)); b.setAttribute('uv', new THREE.Float32BufferAttribute(u, 2)); blanc(b, [.98, .8, .55]); const e = new THREE.Mesh(b, m); e.castShadow = e.receiveShadow = true; G.add(e); };
  mk(P, N, U, new THREE.MeshStandardMaterial({ map: texLaby, roughness: .95 })); mk(T, TN, TU, matiere('pierre'));
  const s = boite(w + 1.2, .3, h + 1.2, 'calcaire'); teinte(s, [.4, .26, .15]); s.position.y = -.3; G.add(s); g.add(G); M.ombreSale = 3;
  return { w, h, case: o };
}

// ------------------------------------------------------------------ la fouille : un carré de sable qu'on balaie au pinceau
export const CARRE = { cote: 4, n: 72, prof: .42 };
function fouille() {
  const g = new THREE.Group(); const s = solNu(0, 160); { const p = s.geometry.attributes.position; for (let i = 0; i < p.count; i++) if (Math.hypot(p.getX(i), p.getZ(i)) < 14) p.setY(i, -1.2); s.geometry.computeVertexNormals(); }
  g.add(ciel2(), s);
  const { cote: C, n, prof } = CARRE, b = C / 2;
  // le tour du carré, le fond de terre et les parois
  { const G = new THREE.BufferGeometry(), P = [], add = (x0, z0, x1, z1) => { const k = 14; for (let i = 0; i < k; i++) for (let j = 0; j < k; j++) { const p = (a, c) => { const x = x0 + (x1 - x0) * a / k, z = z0 + (z1 - z0) * c / k, d = Math.max(Math.abs(x), Math.abs(z)) - b; return [x, Math.max(0, .1 * Math.sin(Math.min(1, d * 1.4) * 3.14)) - pas(8, 15, d) * 1.3, z]; }, A = p(i, j), B = p(i, j + 1), D = p(i + 1, j + 1), E = p(i + 1, j); P.push(...A, ...B, ...D, ...A, ...D, ...E); } }; const R = 17;
    add(-R, -R, R, -b); add(-R, b, R, R); add(-R, -b, -b, b); add(b, -b, R, b); G.setAttribute('position', new THREE.Float32BufferAttribute(P, 3)); G.computeVertexNormals(); const m = new THREE.Mesh(G, matSable(false)); m.receiveShadow = true; g.add(m); }
  for (const [x, z, l, p] of [[0, -b - .04, C + .16, .08], [0, b + .04, C + .16, .08], [-b - .04, 0, .08, C], [b + .04, 0, .08, C]]) { const m = boite(l, prof + .13, p, 'bois'); m.position.set(x, -prof - .05, z); g.add(m); }
  const fond = boite(C, .1, C, 'pierre'); teinte(fond, [.5, .33, .19]); fond.position.y = -prof - .1; fond.castShadow = false; g.add(fond);
  const sg = new THREE.PlaneGeometry(C, C, n, n); sg.rotateX(-Math.PI / 2); const sm = matSable(false); M.sableFouille = new THREE.Mesh(sg, sm); M.sableFouille.receiveShadow = M.sableFouille.castShadow = true; M.sableFouille.frustumCulled = false; g.add(M.sableFouille);
  // les ficelles du quadrillage
  const f = new THREE.InstancedMesh(new THREE.CylinderGeometry(.013, .013, C + .2, 5), new THREE.MeshStandardMaterial({ color: 0xf6f0e0 }), 6); let k = 0;
  for (const t of [-1, 0, 1]) { f.setMatrixAt(k++, pose(t * C / 4, .1, 0, 0, 1, Math.PI / 2)); f.setMatrixAt(k++, pose(0, .1, t * C / 4, 0, 1, 0, Math.PI / 2)); } f.castShadow = true; f.computeBoundingSphere(); g.add(f); M.ficelles = f;
  const pq = new THREE.InstancedMesh(new THREE.CylinderGeometry(.03, .02, .42, 6), matiere('uni'), 12); blanc(pq.geometry, [.45, .25, .12]); k = 0; for (const t of [-1, 0, 1]) for (const s2 of [-1, 1]) { pq.setMatrixAt(k++, pose(t * C / 4, .05, s2 * (b + .1))); pq.setMatrixAt(k++, pose(s2 * (b + .1), .05, t * C / 4)); } pq.castShadow = true; pq.computeBoundingSphere(); g.add(pq);
  M.archeo = pose1(g, 'archeologue', -3.0, .06, -1.5, 1.0, 1.0); pose1(g, 'vases', 3.3, .04, -2.4, -.6, .8); pose1(g, 'coffre', 3.4, .04, -.6, -1.3, .75);
  M.pinceau = pose1(g, 'pinceau', 0, .1, 0, 0, 1.0); M.pinceau.visible = false;
  // au loin, les pyramides comme on les voit aujourd'hui, sans leur parement lisse
  const py = [], pc = []; for (const [x, z, s, a] of [[-46, -92, 1, 0], [2, -112, .85, 0]]) for (let i = 0; i < 13; i++) { py.push(pose(x, -2.5 + i * 2.35 * s, z, a, [(46 - i * 3.5) * s, 2.4 * s, (46 - i * 3.5) * s])); pc.push(new THREE.Color(.92, .74, .48)); } seme(g, M.proto.bloc, py, pc);
  return g;
}
export function sableNeuf() { const p = M.sableFouille.geometry.attributes.position; for (let i = 0; i < p.count; i++) { const x = p.getX(i), z = p.getZ(i); p.setY(i, -.035 + bruit2(x * 2 + 5, z * 2) * .05); } p.needsUpdate = true; M.sableFouille.geometry.computeVertexNormals(); M.ombreSale = 2; }
export function balaie(x, z, R = .38, force = .1) {       // rend la quantité de sable enlevée
  const { cote: C, n, prof } = CARRE, p = M.sableFouille.geometry.attributes.position, a = p.array, pasG = C / n, i0 = Math.max(0, Math.floor((x - R + C / 2) / pasG)), i1 = Math.min(n, Math.ceil((x + R + C / 2) / pasG)), j0 = Math.max(0, Math.floor((z - R + C / 2) / pasG)), j1 = Math.min(n, Math.ceil((z + R + C / 2) / pasG)); let q = 0;
  for (let j = j0; j <= j1; j++) for (let i = i0; i <= i1; i++) { const k = (j * (n + 1) + i) * 3, d = Math.hypot(a[k] - x, a[k + 2] - z) / R; if (d > 1) continue; const b = Math.min(1, Math.min(i, j, n - i, n - j) / 2), v = Math.max(-(prof - .01) * b, a[k + 1] - force * (1 - d * d) * b); q += a[k + 1] - v; a[k + 1] = v; }
  if (q > 0) { p.needsUpdate = true; M.sableFouille.geometry.computeVertexNormals(); M.ombreSale = 2; } return q;
}
export function profondeur(x, z, R = .16) { const { cote: C, n } = CARRE, a = M.sableFouille.geometry.attributes.position.array; let s = 0, k = 0; for (let j = 0; j <= n; j++) for (let i = 0; i <= n; i++) { const q = (j * (n + 1) + i) * 3; if (Math.hypot(a[q] - x, a[q + 2] - z) < R) { s += a[q + 1]; k++; } } return k ? -s / k : 0; }

// ------------------------------------------------------------------ entrer dans un lieu : la lumière, la brume, le soleil et son cadre d'ombre
const AMB = {
  dehors: { fond: 0xf3d9a8, brume: [170, 760], hemi: [0xd6e6ff, 0xc99a5e, .72], sol: [0xffcf8a, 4.4], dir: SOL, ombre: 78, cible: [-12, 0, 20], expo: 1.0, env: .22 },
  coupe: { fond: 0xf3d9a8, brume: [110, 330], hemi: [0xd6e6ff, 0xc99a5e, .8], sol: [0xffdba4, 3.7], dir: new V3(-.5, .62, .85), ombre: 40, cible: [0, 0, -4], expo: 1.0, env: .35 },
  atelier: { fond: 0x5a3a24, brume: [40, 90], hemi: [0xffe9c8, 0x9a6a40, 1.25], sol: [0xffdc9c, 5.2], dir: new V3(-.8, .62, .16), ombre: 7, cible: [0, .5, 0], expo: 1.0, env: .22, lampes: [[-2.4, 1.95, -2.35, 5]], rai: [[-4.5, 2.5, -.9], [.2, -.6, -1.75], .5, .85, .3] },
  tombeau: { fond: 0x120a06, brume: [18, 46], hemi: [0xffc98a, 0x4a2c18, .5], sol: [0xffc27c, 1.15], dir: new V3(.45, .95, .75), ombre: 7, cible: [0, .5, 0], expo: 1.12, env: .1, lampes: [[-2.35, 1.95, -1.9, 9.5], [2.35, 1.95, -1.9, 9.5]], rai: [[2.9, 4.6, 2.7], [-.3, .4, -.6], .45, 1.1, .13] },
  laby: { fond: 0x120a06, brume: [40, 90], hemi: [0xffcf98, 0x54341e, .72], sol: [0xffc88a, 1.5], dir: new V3(-.45, 1, .5), ombre: 8, cible: [0, 0, 0], expo: 1.05, env: .12, lampes: [[0, 1, 0, 5]] },
  place: { fond: 0xf3d9a8, brume: [60, 260], hemi: [0xd6e6ff, 0xc99a5e, .72], sol: [0xffd79c, 4.2], dir: new V3(-.55, .62, .65), ombre: 13, cible: [0, 0, 0], expo: 1.0, env: .35 },
  musee: { fond: 0x1c2733, brume: [30, 60], hemi: [0xe8eef8, 0x6a5a48, 1.0], sol: [0xfff0d4, 2.6], dir: new V3(-.35, .8, .8), ombre: 5, cible: [0, 1, 0], expo: 1.0, env: .3 },
  fouille: { fond: 0xf3d9a8, brume: [60, 230], hemi: [0xd6e6ff, 0xc99a5e, .72], sol: [0xffd79c, 4.2], dir: new V3(-.6, .62, .55), ombre: 5.5, cible: [0, 0, 0], expo: 1.0, env: .35 }
};
export function va(nom) {
  if (M.lieu === nom) return; M.lieu = nom; for (const k in M.lieux) M.lieux[k].visible = k === nom;
  const a = AMB[nom], s = M.scene; s.background = new THREE.Color(a.fond); s.fog.color.set(a.fond); [s.fog.near, s.fog.far] = a.brume; hemi.color.set(a.hemi[0]); hemi.groundColor.set(a.hemi[1]); hemi.intensity = a.hemi[2];
  soleil.color.set(a.sol[0]); soleil.intensity = a.sol[1]; ombreVers(a.cible, a.ombre, a.dir); M.rendu.toneMappingExposure = a.expo; s.environmentIntensity = a.env;
  lampes.forEach((l, i) => { const d = (a.lampes || [])[i]; l.visible = !!d; if (d) { l.position.set(d[0], d[1], d[2]); l.userData.i = l.intensity = d[3]; } }); M.lum = lampes;
  rai(...(a.rai || [null])); if (nom === 'dehors' || nom === 'fouille') { eau.material.uniforms.fn.value = a.brume[0]; eau.material.uniforms.ff.value = a.brume[1]; }
}
export function ombreVers(c, R, dir) {                    // le cadre de l'ombre suit ce qu'on regarde : plus il est petit, plus l'ombre est fine
  const d = dir || soleil.userData.dir; soleil.userData.dir = d; soleil.target.position.set(...c); soleil.position.set(...c).addScaledVector(d, R * 3 + 10); soleil.target.updateMatrixWorld();
  const o = soleil.shadow, k = o.camera; k.left = k.bottom = -R; k.right = k.top = R; k.near = .5; k.far = R * 6 + 20; k.updateProjectionMatrix(); o.bias = -.0004; o.normalBias = Math.min(.12, R * .0035); M.ombreSale = 3;
}

// les modèles d'une partie (modeles/*.PARTIE.glb.gz, faits par outils-jeux/partager-glb.js) ; poids : en ko, pour la jauge
async function modeles(partie, poids, avance) {
  const c = new THREE.GLTFLoader(), noms = Object.keys(poids), f = {}, tot = noms.reduce((s, n) => s + poids[n], 0);
  const l = await Promise.all(noms.map(async n => { const o = await cherche('modeles/' + n + '.' + partie + '.glb.gz', k => { f[n] = k; avance(noms.reduce((s, q) => s + (f[q] || 0) * poids[q], 0) / tot); }); return (await c.parseAsync(o, '')).scene; }));
  for (const g of l) for (const o of [...g.children]) M.proto[o.name] = prepare(o);
}
function ajoute(nom, g) { M.lieux[nom] = g; g.visible = false; M.scene.add(g); }
/** La vallée du Nil : tout ce que montre l'entrée. */
export async function construis(avance) {
  const arrive = modeles('entree', { decor: 185, vivants: 330 }, k => avance(k * .85)); arrive.catch(() => {});
  faitTextures(); uni.rides.value = texSable(); await arrive;
  ajoute('dehors', dehors()); avance(.95); fabriquePoussiere();
  { const pm = new THREE.PMREMGenerator(M.rendu), s = new THREE.Scene(); s.add(ciel.clone()); M.scene.environment = pm.fromScene(s, 0, 1, 100).texture; pm.dispose(); }
  nil({}); avance(1);
}
/** Les autres lieux et leurs objets : ils arrivent pendant que l'enfant choisit son âge. Un lieu à la fois, pour ne pas retarder le doigt. */
export async function construisSuite(avance) {
  await modeles('suite', { decor: 3, vivants: 119, objets: 391 }, k => avance(k * .8));
  let n = 0; for (const [nom, f] of [['coupe', lieuCoupe], ['atelier', atelier], ['tombeau', tombeau], ['laby', () => new THREE.Group()], ['fouille', fouille]]) { await repos(); if (!M.lieux[nom]) ajoute(nom, f()); avance(.8 + ++n * .04); }
  sableNeuf(); M.complet = true;
}

// ------------------------------------------------------------------ chaque image
export function image(dt) {
  M.temps += dt; const t = M.temps;
  if (!calme) {
    uni.uTemps.value = t; if (M.lieu === 'dehors') { bougeOiseaux(t); const b = M.bateau; if (!M.pilote) { b.position.y = .05 + M.nil.eau + Math.sin(t * .9) * .06; b.rotation.z = Math.sin(t * .7) * .018; b.position.z = -30 + ((t * .5 + 40) % 64); b.position.x = axeNil(b.position.z) + 1; } M.barque.position.y = M.nil.eau + Math.sin(t + 2) * .05; const i = M.betes.ibis; i.rotation.x = Math.max(0, Math.sin(t * .8)) * .22; }
    lampes.forEach((l, i) => { if (l.visible) l.intensity = l.userData.i * (1 + .09 * Math.sin(t * 9 + i * 2) + .06 * Math.sin(t * 17.3 + i)); });
  }
  if (poussiere.visible) poussiere.material.uniforms.e.value = M.rendu.domElement.height;
  vole(dt); place(dt); if (M.surImage) M.surImage(dt, t);
  if (M.ombreSale > 0) { M.rendu.shadowMap.needsUpdate = true; M.ombreSale--; }
  M.rendu.info.reset(); M.rendu.render(M.scene, M.cam); M.appels = M.rendu.info.render.calls; M.triangles = M.rendu.info.render.triangles;
  if (M.apresImage) M.apresImage();
}
