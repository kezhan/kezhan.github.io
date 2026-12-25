/* La grande plongée : le monde en 3D (three.js).
 *
 * Une tranche d'océan vue de côté : un récif de corail à gauche, un grand tombant, puis le large
 * jusqu'à la plaine des abysses. Le sous-marin se déplace dans le plan z = 0 ; les animaux vivent
 * juste derrière. Plus on descend, plus la brume fonce, plus la lumière baisse et vire au bleu.
 *
 * Les modèles viennent de modeles/*.glb (fabriqués par outils/modeles.py dans Blender) :
 * couleurs par sommet, pas de texture, une animation « nage » par animal.
 * Ce fichier dessine ; les règles du jeu sont dans jeu.js.
 */
import * as T from './moteur/three.min.js';
import { cherche } from './chargeur.js';
import { ANIMAUX, FOND, profondeur } from './donnees.js';

const TAU = Math.PI * 2;
const mel = (a, b, t) => a + (b - a) * t;
const borne = (v, a, b) => Math.max(a, Math.min(b, v));
const lisse = (a, b, x) => { const t = borne((x - a) / (b - a), 0, 1); return t * t * (3 - 2 * t); };

function hasard(graine) {   // toujours le même récif d'une visite à l'autre
  let a = graine >>> 0;
  return () => { a |= 0; a = a + 0x6D2B79F5 | 0; let t = Math.imul(a ^ a >>> 15, 1 | a); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; };
}

/* ---- le relief ------------------------------------------------------------------------ */
const PROFIL = [[-90, -12], [-9, -12], [-3, -40], [5, -62], [12, -100], [25, -112], [31, -150], [44, FOND + 2], [110, FOND + 2]];
function profilSol(x) {
  for (let k = 1; k < PROFIL.length; k++) {
    if (x <= PROFIL[k][0]) { const a = PROFIL[k - 1], b = PROFIL[k]; return mel(a[1], b[1], lisse(a[0], b[0], x) * 0.6 + 0.4 * borne((x - a[0]) / (b[0] - a[0]), 0, 1)); }
  }
  return FOND + 2;
}
export function sol(x, z) {
  const xd = x + 5 * Math.sin(z * 0.13) + 2.5 * Math.sin(z * 0.31 + 1.7);
  let y = profilSol(xd);
  y += 0.8 * Math.sin(x * 0.35 + z * 0.2) * Math.sin(z * 0.4 - x * 0.13) + 0.45 * Math.sin(x * 0.9 + 1) * Math.sin(z * 0.8 + 2);
  if (z < -16) y += (-16 - z) * 0.28;
  if (z > 5) y -= (z - 5) * (z - 5) * 0.4;
  return Math.min(y, -2.5);
}
export const LIMITES = {x0: -62, x1: 86, haut: -1.3};

/* ---- l'ambiance selon la hauteur : brume, densité, soleil, ciel, teinte de la lumière -- */
const AMBIANCE = [
  [0, 0x3fc3e3, 0.0105, 1.0, 1.0, [1, 1, 1]],
  [-14, 0x21a0d0, 0.0125, 0.85, 0.92, [0.84, 0.96, 1]],
  [-45, 0x0d5c9b, 0.016, 0.42, 0.55, [0.34, 0.68, 1]],
  [-68, 0x062c5e, 0.019, 0.12, 0.24, [0.14, 0.42, 1]],
  [-90, 0x020a22, 0.022, 0.0, 0.1, [0.14, 0.34, 1]],
  [-135, 0x01030b, 0.023, 0.0, 0.075, [0.16, 0.34, 1]],
  [-170, 0x000106, 0.024, 0.0, 0.07, [0.16, 0.34, 1]]
];
const _c1 = new T.Color(), _c2 = new T.Color();
function ambiance(y, s) {
  let k = 1;
  while (k < AMBIANCE.length - 1 && y < AMBIANCE[k][0]) k++;
  const a = AMBIANCE[k - 1], b = AMBIANCE[k], t = borne((y - a[0]) / (b[0] - a[0]), 0, 1);
  s.brume.copy(_c1.setHex(a[1])).lerp(_c2.setHex(b[1]), t);
  s.densite = mel(a[2], b[2], t); s.soleil = mel(a[3], b[3], t); s.ciel = mel(a[4], b[4], t);
  s.teinte.setRGB(mel(a[5][0], b[5][0], t), mel(a[5][1], b[5][1], t), mel(a[5][2], b[5][2], t));
  return s;
}

/* ---- des matières qui vivent sous l'eau : reflets du soleil, lueur de contour, ondulation */
const U = {uTemps: {value: 0}, uCaust: {value: 1}, uRim: {value: new T.Color()}};
function habille(mat, opt = {}) {
  mat.onBeforeCompile = sh => {
    Object.assign(sh.uniforms, U);
    let bouge = '';
    if (opt.ondule) bouge = `
      { float ph = 0.0;
      #ifdef USE_INSTANCING
        ph = instanceMatrix[3].x * 0.7 + instanceMatrix[3].z * 0.9;
      #endif
        float h = max(transformed.y, 0.0);
        transformed.x += sin(uTemps * 1.4 + ph + h * 1.3) * h * ${opt.ondule.toFixed(3)};
        transformed.z += cos(uTemps * 1.1 + ph * 1.7 + h) * h * ${(opt.ondule * 0.6).toFixed(3)}; }`;
    if (opt.fretille) bouge = `
      { float ph = 0.0;
      #ifdef USE_INSTANCING
        ph = instanceMatrix[3].x * 3.1 + instanceMatrix[3].y * 5.3;
      #endif
        transformed.z += sin(uTemps * 9.0 + ph - transformed.x * 3.0) * 0.13 * (1.0 - transformed.x); }`;
    sh.vertexShader = sh.vertexShader
      .replace('#include <common>', '#include <common>\nuniform float uTemps;\nvarying vec3 vMonde;')
      .replace('#include <begin_vertex>', '#include <begin_vertex>\n' + bouge)
      .replace('#include <project_vertex>', `#include <project_vertex>
        vec4 pMonde = vec4(transformed, 1.0);
      #ifdef USE_INSTANCING
        pMonde = instanceMatrix * pMonde;
      #endif
        vMonde = (modelMatrix * pMonde).xyz;`);
    sh.fragmentShader = sh.fragmentShader
      .replace('#include <common>', '#include <common>\nuniform float uTemps;\nuniform float uCaust;\nuniform vec3 uRim;\nvarying vec3 vMonde;')
      .replace('#include <opaque_fragment>', `
        { if (uCaust > 0.002) {   // sous 600 m, ou en qualité réduite : pas de reflets, donc rien à calculer
            vec2 p = vMonde.xz * 0.42 + vMonde.y * 0.17;
            vec2 q = p + 0.5 * vec2(sin(p.y * 1.3 + uTemps * 0.9), sin(p.x * 1.1 - uTemps * 0.7));
            float c = pow(0.5 + 0.5 * sin(q.x * 2.1 + sin(q.y * 1.7 + uTemps * 0.6) * 1.5), 4.0)
                    + pow(0.5 + 0.5 * sin(q.y * 2.3 + sin(q.x * 1.9 - uTemps * 0.5) * 1.5), 4.0);
            outgoingLight *= 1.0 + uCaust * (c * 0.8 - 0.25);
          }
          float bord = pow(1.0 - abs(dot(normalize(normal), normalize(vViewPosition))), 3.0);
          outgoingLight += uRim * bord; }
        #include <opaque_fragment>`);
  };
  mat.customProgramCacheKey = () => 'ocean' + (opt.ondule || 0) + (opt.fretille ? 'f' : '');
  return mat;
}

function textureLueur() {
  const c = document.createElement('canvas'); c.width = c.height = 64;
  const g = c.getContext('2d'), d = g.createRadialGradient(32, 32, 0, 32, 32, 32);
  d.addColorStop(0, 'rgba(255,255,255,1)'); d.addColorStop(0.25, 'rgba(255,255,255,.55)'); d.addColorStop(1, 'rgba(255,255,255,0)');
  g.fillStyle = d; g.fillRect(0, 0, 64, 64);
  const t = new T.CanvasTexture(c); t.colorSpace = T.SRGBColorSpace; return t;
}

export function webglPossible() {
  try { const c = document.createElement('canvas'); return !!(window.WebGLRenderingContext && (c.getContext('webgl2') || c.getContext('webgl'))); }
  catch (e) { return false; }
}

export function creerMonde(toile, opt = {}) {
  const calme = !!opt.calme;
  const rendu = new T.WebGLRenderer({canvas: toile, antialias: true, powerPreference: 'high-performance'});
  const ratioPlein = Math.min(window.devicePixelRatio || 1, 1.5);   // au-delà, on ne voit pas la différence et la tablette chauffe
  let ratio = ratioPlein;
  rendu.setPixelRatio(ratio);
  const scene = new T.Scene();
  const amb = {brume: new T.Color(), teinte: new T.Color(), densite: 0.01, soleil: 1, ciel: 1};
  scene.fog = new T.FogExp2(0x3fc3e3, 0.01);
  scene.background = scene.fog.color;
  const camera = new T.PerspectiveCamera(45, 1, 0.5, 260);
  const camPhoto = new T.PerspectiveCamera(35, 1, 0.3, 200);

  const ciel = new T.HemisphereLight(0xffffff, 0x3a6a8a, 2.2); scene.add(ciel);
  const soleil = new T.DirectionalLight(0xffffff, 2.4); soleil.position.set(-0.3, 1, 0.45); scene.add(soleil);

  /* ---- matières partagées ---- */
  const mats = {
    peau: habille(new T.MeshLambertMaterial({vertexColors: true, side: T.DoubleSide})),
    lueur: new T.MeshBasicMaterial({vertexColors: true, side: T.DoubleSide}),
    meduse: habille(new T.MeshLambertMaterial({vertexColors: true, side: T.DoubleSide, transparent: true, opacity: 0.78, depthWrite: false,
                                               emissive: 0x6a2a5e, emissiveIntensity: 0.35})),
    verre: new T.MeshLambertMaterial({color: 0xbfeaff, transparent: true, opacity: 0.32, depthWrite: false, emissive: 0x2a5a70}),
    roche: habille(new T.MeshLambertMaterial({vertexColors: true, flatShading: true})),
    corail: habille(new T.MeshLambertMaterial({vertexColors: true, side: T.DoubleSide})),
    plante: habille(new T.MeshLambertMaterial({vertexColors: true, side: T.DoubleSide}), {ondule: 0.075}),
    souple: habille(new T.MeshLambertMaterial({vertexColors: true, side: T.DoubleSide}), {ondule: 0.16}),
    banc: habille(new T.MeshLambertMaterial({vertexColors: true, side: T.DoubleSide}), {fretille: true}),
    sol: habille(new T.MeshLambertMaterial({vertexColors: true, flatShading: true}))
  };
  const texLueur = textureLueur();
  const halo = (couleur, taille, opacite = 0.9) => {
    const s = new T.Sprite(new T.SpriteMaterial({map: texLueur, color: couleur, blending: T.AdditiveBlending, depthWrite: false, fog: false, transparent: true, opacity: opacite}));
    s.scale.setScalar(taille); return s;
  };

  /* ---- le fond ---- */
  (function relief() {
    const x0 = -84, x1 = 112, z0 = -58, z1 = 13, nx = 132, nz = 26;
    const pos = [], col = [], idx = [];
    const sable = new T.Color(0xedd59a), sable2 = new T.Color(0xd6bd80), roc = new T.Color(0x7c7f88), roc2 = new T.Color(0x555a66), vase = new T.Color(0x4a4e5c), c = new T.Color();
    const rnd = hasard(11);
    for (let j = 0; j <= nz; j++) for (let i = 0; i <= nx; i++) {
      const x = mel(x0, x1, i / nx) + (rnd() - 0.5) * 0.7, z = mel(z0, z1, j / nz) + (rnd() - 0.5) * 1.2;
      const y = sol(x, z) + (rnd() - 0.5) * 0.5;
      pos.push(x, y, z);
      const pente = Math.abs(sol(x + 0.8, z) - sol(x - 0.8, z)) / 1.6;
      c.copy(sable).lerp(sable2, rnd());
      c.lerp(_c1.copy(roc).lerp(roc2, rnd()), lisse(0.5, 1.6, pente + rnd() * 0.3));
      c.lerp(vase, lisse(-120, -160, y));
      col.push(c.r, c.g, c.b);
    }
    for (let j = 0; j < nz; j++) for (let i = 0; i < nx; i++) {
      const a = j * (nx + 1) + i, b = a + 1, d = a + nx + 1, e = d + 1;
      if ((i + j) % 2) idx.push(a, d, b, b, d, e); else idx.push(a, d, e, a, e, b);
    }
    const g = new T.BufferGeometry();
    g.setAttribute('position', new T.Float32BufferAttribute(pos, 3));
    g.setAttribute('color', new T.Float32BufferAttribute(col, 3));
    g.setIndex(idx); g.computeVertexNormals();
    const m = new T.Mesh(g, mats.sol); m.frustumCulled = false; m.renderOrder = 2; scene.add(m);   // dessiné après le décor : ses pixels cachés ne coûtent rien
  })();

  /* ---- la surface vue d'en dessous, et les rayons du soleil ---- */
  const uEau = {t: U.uTemps, brume: {value: new T.Vector3()}, dens: {value: 0.01}, force: {value: 1}};
  const surface = new T.Mesh(new T.PlaneGeometry(420, 200), new T.ShaderMaterial({
    uniforms: uEau, side: T.DoubleSide,
    vertexShader: 'varying vec3 vP; void main(){ vec4 w = modelMatrix * vec4(position,1.0); vP = w.xyz; gl_Position = projectionMatrix * viewMatrix * w; }',
    fragmentShader: `uniform float t; uniform vec3 brume; uniform float dens; varying vec3 vP;
      void main(){
        vec2 p = vP.xz * 0.5;
        vec2 q = p + 0.6 * vec2(sin(p.y * 1.3 + t), sin(p.x * 1.1 - t * 0.8));
        float c = pow(0.5 + 0.5 * sin(q.x * 2.1 + sin(q.y * 1.7 + t * 0.6) * 1.5), 3.0) + pow(0.5 + 0.5 * sin(q.y * 2.3 + sin(q.x * 1.9 - t * 0.5) * 1.5), 3.0);
        vec3 col = mix(vec3(0.13, 0.58, 0.84), vec3(0.86, 0.97, 1.0), clamp(c * 0.5, 0.0, 1.0));
        float d = distance(vP, cameraPosition);
        float f = 1.0 - exp(-dens * dens * d * d * 0.35);
        gl_FragColor = vec4(mix(col, brume, f), 1.0);
      }`}));
  surface.rotation.x = Math.PI / 2; surface.renderOrder = 3; scene.add(surface);

  const NR = 18;
  const rayons = new T.InstancedMesh(new T.PlaneGeometry(1, 1), new T.ShaderMaterial({
    uniforms: uEau, transparent: true, depthWrite: false, blending: T.AdditiveBlending, side: T.DoubleSide,
    vertexShader: `uniform float t; varying vec2 vU; varying float vF;
      void main(){ vU = uv; vF = 0.62 + 0.38 * sin(t * 0.55 + instanceMatrix[3].x * 0.37);
        gl_Position = projectionMatrix * viewMatrix * modelMatrix * instanceMatrix * vec4(position, 1.0); }`,
    fragmentShader: `uniform float force; varying vec2 vU; varying float vF;
      void main(){ float a = pow(vU.y, 1.6) * smoothstep(0.0, 0.5, vU.x) * smoothstep(1.0, 0.5, vU.x);
        gl_FragColor = vec4(vec3(0.75, 0.95, 1.0) * a * vF * force * 0.2, 1.0); }`}), NR * 3);
  (function () {
    const rnd = hasard(5), m = new T.Matrix4(), q = new T.Quaternion(), e = new T.Euler(), p = new T.Vector3(), s = new T.Vector3();
    for (let k = 0; k < NR; k++) {
      const x = rnd() * 44, z = -34 + rnd() * 38, l = 2 + rnd() * 5, h = 34 + rnd() * 22, incl = 0.18 + rnd() * 0.14;
      for (let r = 0; r < 3; r++) {
        e.set(0, 0, incl); q.setFromEuler(e); p.set(x + (r - 1) * 44 + Math.sin(incl) * h * 0.5, 1 - h * 0.5 * Math.cos(incl), z); s.set(l, h, 1);
        rayons.setMatrixAt(k * 3 + r, m.compose(p, q, s));
      }
    }
    rayons.frustumCulled = false; rayons.renderOrder = 5;
  })();
  scene.add(rayons);

  /* ---- la neige marine et le plancton : des points qui suivent la caméra ---- */
  const NP = calme ? 260 : 620;
  const uPts = {t: U.uTemps, eclat: {value: 1}, lueur: {value: 0}, px: {value: 1}};
  const points = (function () {
    const g = new T.BufferGeometry(), a = new Float32Array(NP * 4), rnd = hasard(3);
    for (let i = 0; i < NP * 4; i++) a[i] = rnd();
    g.setAttribute('position', new T.BufferAttribute(new Float32Array(NP * 3), 3));
    g.setAttribute('graine', new T.BufferAttribute(a, 4));
    const m = new T.Points(g, new T.ShaderMaterial({
      uniforms: uPts, transparent: true, depthWrite: false, blending: T.AdditiveBlending,
      vertexShader: `uniform float t; uniform float eclat; uniform float lueur; uniform float px; attribute vec4 graine; varying float vA; varying float vG;
        void main(){ vec3 boite = vec3(64.0, 38.0, 44.0);
          vec3 p = graine.xyz * boite;
          p.y -= t * (0.22 + graine.w * 0.3); p.x += sin(t * 0.3 + graine.w * 40.0) * 0.6;
          vec3 c = vec3(cameraPosition.x, cameraPosition.y, -6.0);
          p = mod(p - c + boite * 0.5, boite) - boite * 0.5 + c;
          vec4 mv = viewMatrix * vec4(p, 1.0);
          gl_Position = projectionMatrix * mv;
          gl_PointSize = px * (2.2 + graine.w * 4.5) * 14.0 / -mv.z;
          vG = step(0.72, fract(graine.w * 7.3)) * lueur * (0.5 + 0.5 * sin(t * (0.8 + graine.w * 2.5) + graine.w * 50.0));
          vA = smoothstep(62.0, 22.0, -mv.z) * (0.18 + 0.3 * graine.w) * eclat; }`,
      fragmentShader: `varying float vA; varying float vG;
        void main(){ float d = length(gl_PointCoord - 0.5); float a = smoothstep(0.5, 0.08, d);
          gl_FragColor = vec4(mix(vec3(0.85, 0.97, 1.0) * vA, vec3(0.35, 1.0, 0.95), step(0.01, vG)) * a * max(vA, vG * 0.9), 1.0); }`}));
    m.frustumCulled = false; m.renderOrder = 6; return m;
  })();
  scene.add(points);

  /* ---- les bulles ---- */
  const NB = 110;
  const bulles = (function () {
    const g = new T.BufferGeometry();
    g.setAttribute('position', new T.BufferAttribute(new Float32Array(NB * 3).fill(999), 3));
    g.setAttribute('gros', new T.BufferAttribute(new Float32Array(NB), 1));
    const m = new T.Points(g, new T.ShaderMaterial({
      uniforms: uPts, transparent: true, depthWrite: false,
      vertexShader: `uniform float px; attribute float gros; void main(){ vec4 mv = viewMatrix * vec4(position, 1.0); gl_Position = projectionMatrix * mv; gl_PointSize = px * gros * 300.0 / -mv.z; }`,
      fragmentShader: `uniform float eclat; void main(){ vec2 u = gl_PointCoord - 0.5; float d = length(u);
        float a = smoothstep(0.5, 0.44, d) * (0.16 + 0.84 * smoothstep(0.28, 0.47, d)) + smoothstep(0.13, 0.04, length(u - vec2(-0.16, -0.16)));
        gl_FragColor = vec4(vec3(0.92, 0.99, 1.0) * (0.3 + 0.7 * eclat), a * 0.85); }`}));
    m.frustumCulled = false; m.renderOrder = 7; return m;
  })();
  scene.add(bulles);
  const etatBulles = Array.from({length: NB}, () => ({vie: 0, x: 0, y: 999, z: 0, v: 1, g: 0, ph: 0}));
  let prochaineBulle = 0;
  function bulle(x, y, z, gros) {
    const b = etatBulles[prochaineBulle]; prochaineBulle = (prochaineBulle + 1) % NB;
    b.vie = 2.2 + Math.random() * 1.8; b.x = x; b.y = y; b.z = z; b.v = 1.6 + Math.random() * 1.6; b.g = gros * (0.6 + Math.random() * 0.8); b.ph = Math.random() * 9;
  }
  const SOURCES = [[-47, -3], [-33, -5.5], [-17, -1.5], [-58, -6]];   // des filets de bulles montent du récif
  function majBulles(dt, t) {
    const p = bulles.geometry.attributes.position, g = bulles.geometry.attributes.gros;
    for (let i = 0; i < NB; i++) {
      const b = etatBulles[i];
      if (b.vie > 0) {
        b.vie -= dt; b.y += b.v * dt; b.x += Math.sin(t * 3 + b.ph) * 0.4 * dt;
        if (b.y > -0.2 || b.vie <= 0) { b.vie = 0; b.y = 999; }
      }
      p.setXYZ(i, b.x, b.y, b.z); g.setX(i, b.g);
    }
    p.needsUpdate = true; g.needsUpdate = true;
  }

  /* ---- le sous-marin ---- */
  const sub = {x: -36, y: -4, vx: 0, vy: 0, cap: 0, sens: 1, tangage: 0, groupe: new T.Group(), helice: null, vitesse: 0, phare: false, lampe: 0};
  sub.groupe.rotation.order = 'YZX';
  scene.add(sub.groupe);
  const lampe = new T.SpotLight(0xfff3d6, 0, 52, 0.62, 0.6, 1.0);
  lampe.position.set(1.4, -0.7, 0); lampe.target.position.set(14, -2.0, 0);
  const veilleuse = new T.PointLight(0xffe9c0, 0, 16, 1.2); scene.add(veilleuse);   // elle éclaire toujours le côté que l'on voit
  const faisceau = new T.Mesh(new T.ConeGeometry(4.2, 16, 20, 1, true), new T.ShaderMaterial({
    uniforms: {force: {value: 0}}, transparent: true, depthWrite: false, blending: T.AdditiveBlending, side: T.DoubleSide,
    vertexShader: 'varying float vH; varying vec3 vN; varying vec3 vV; void main(){ vH = uv.y; vN = normalize(normalMatrix * normal); vec4 mv = modelViewMatrix * vec4(position,1.0); vV = normalize(-mv.xyz); gl_Position = projectionMatrix * mv; }',
    fragmentShader: 'uniform float force; varying float vH; varying vec3 vN; varying vec3 vV; void main(){ float a = pow(vH, 2.2) * pow(abs(dot(vN, vV)), 1.4); gl_FragColor = vec4(vec3(1.0, 0.95, 0.78) * a * force * 0.5, 1.0); }'}));
  faisceau.geometry.translate(0, -8, 0); faisceau.rotation.z = Math.PI / 2 - 0.11; faisceau.position.set(1.35, -0.72, 0); faisceau.renderOrder = 8; faisceau.visible = false;
  const haloPhare = halo(0xfff0c0, 2.2, 0); haloPhare.position.set(1.45, -0.72, 0);
  sub.groupe.add(lampe, lampe.target, faisceau, haloPhare);

  /* ---- chargement des modèles ---- */
  const gabarits = {};        // nom -> {scene, anims}
  const regions = {recif: [], tombant: [], abysses: []};
  const animaux = [];         // toutes les bêtes, copies comprises
  const bancs = [];
  const melangeurs = [];
  const _v = new T.Vector3(), _v2 = new T.Vector3(), _m = new T.Matrix4(), _q = new T.Quaternion(), _e = new T.Euler(), _s = new T.Vector3();

  function matiereDe(mesh, defaut) {
    const nom = mesh.material && mesh.material.name;
    mesh.material = nom === 'lueur' ? mats.lueur : nom === 'verre' ? mats.verre : defaut;
  }
  function instance(nom, defaut = mats.peau) {
    const g = gabarits[nom];
    const o = T.clonerSquelette(g.scene);
    o.traverse(m => { if (m.isMesh) { matiereDe(m, defaut); m.frustumCulled = false; } });
    let mel_ = null;
    if (g.anims.length) { mel_ = new T.AnimationMixer(o); mel_.clipAction(g.anims[0]).play(); }
    return {objet: o, melangeur: mel_, duree: g.anims.length ? g.anims[0].duration : 1};
  }

  function charger(progres) {
    const noms = ['sousmarin', 'decor', 'poisson'].concat(ANIMAUX.map(a => a.id));
    const chargeur = new T.GLTFLoader();
    let faits = 0;
    return Promise.all(noms.map(async n => {
      const g = await chargeur.parseAsync(await cherche('modeles/' + n + '.entree.glb.gz'), '');
      gabarits[n] = {scene: g.scene, anims: g.animations}; progres && progres(++faits / noms.length);
    })).then(() => {
      construire();
      // tous les programmes sont fabriqués maintenant, pendant l'écran de chargement, et pas au premier animal croisé
      try { rendu.compile(scene, camera); } catch (e) { /* tant pis : ils se feront en route */ }
    });
  }

  function construire() {
    // le sous-marin
    const s = instance('sousmarin');
    s.objet.scale.setScalar(1.15);
    sub.helice = s.objet.getObjectByName('helice');
    sub.groupe.add(s.objet);

    // le décor, semé une fois pour toutes
    const pieces = {};
    gabarits.decor.scene.traverse(m => { if (m.isMesh) pieces[m.name] = m.geometry; });
    const rnd = hasard(2024);
    const semis = {};
    // trois régions, pour ne dessiner que le décor qui peut se voir : le récif, le tombant, les abysses
    const seme = (nom, x, y, z, ech, teinte) => { const cle = nom + '|' + (y > -24 && x < -3 ? 'recif' : y < -140 ? 'abysses' : 'tombant'); (semis[cle] = semis[cle] || []).push([x, y, z, ech, rnd() * TAU, teinte]); };
    const libre = (x, z, h) => !(h > 1.4 && z > -1.6 && z < 2.2);
    const recif = (nom, n, e0, e1, haut, zmin = -30, zmax = 3.4) => {
      for (let i = 0; i < n; i++) {
        const x = -66 + rnd() * 57, z = zmin + Math.pow(rnd(), 0.8) * (zmax - zmin), e = e0 + rnd() * (e1 - e0);
        if (!libre(x, z, haut * e)) { continue; }
        // tout au fond du récif, noyé dans la brume, une pièce sur deux suffit (ces triangles servent au premier plan) ;
        // on tire quand même son angle, pour que le reste du récif ne change pas de place
        if (z < -22 && i % 2) { rnd(); continue; }
        seme(nom, x, sol(x, z) - 0.12 * e, z, e);
      }
    };
    recif('rocher1', 12, 0.8, 2.4, 0.75); recif('rocher2', 12, 0.8, 2.6, 0.75); recif('rocher3', 10, 0.7, 2.2, 0.75);
    recif('corail_branche', 46, 0.8, 1.7, 1.5); recif('corail_boule', 34, 0.7, 1.9, 0.75); recif('corail_eventail', 30, 0.9, 1.8, 1.7);
    recif('corail_tubes', 30, 0.8, 1.5, 1.2); recif('corail_table', 20, 0.8, 1.6, 0.7); recif('anemone', 16, 0.8, 1.3, 0.9);
    recif('algue', 60, 0.7, 1.5, 3); recif('herbe', 90, 0.8, 1.6, 1); recif('etoile', 18, 0.6, 1.0, 0.2, -12, 3.4);
    for (let i = 0; i < 150; i++) {   // le tombant : des rochers, des gorgones et des éponges accrochés à la paroi
      const x = -9 + rnd() * 42, z = -26 + rnd() * 30, y = sol(x, z);
      const sombre = mel(1, 0.55, lisse(-30, -120, y));
      const nom = y > -75 && rnd() < 0.42 ? (rnd() < 0.6 ? 'corail_eventail' : 'corail_tubes') : 'rocher' + (1 + Math.floor(rnd() * 3));
      const e = nom[0] === 'r' ? 1.2 + rnd() * 3.2 : 1 + rnd() * 1.2;
      if (libre(x, z, e)) seme(nom, x, y - 0.2 * e, z, e, sombre);
    }
    for (let i = 0; i < 44; i++) {   // la plaine des abysses
      const x = 38 + rnd() * 70, z = -30 + rnd() * 33, y = sol(x, z);
      const r = rnd();
      if (r < 0.5) seme('rocher' + (1 + Math.floor(rnd() * 3)), x, y - 0.2, z, 0.6 + rnd() * 1.8, 0.6);
      else if (r < 0.88) seme('plume', x, y - 0.05, z, 0.8 + rnd() * 0.9);
      else seme('etoile', x, y + 0.02, z, 0.7 + rnd() * 0.5);
    }
    // les rochers qui portent l'anémone du poisson-clown et la pieuvre
    const cl = ANIMAUX.find(a => a.id === 'clown'), pv = ANIMAUX.find(a => a.id === 'pieuvre');
    seme('rocher2', cl.x, cl.y - 3.9, cl.z - 0.4, 3.4); seme('anemone', cl.x, cl.y - 1.45, cl.z, 1.9);
    seme('rocher1', pv.x, pv.y - 2.35, pv.z, 3.3);
    // le bord avant du récif, plus bas que le sous-marin : un écran en hauteur le montre, autant qu'il soit habité
    // (rien de haut ici : cela passerait devant le sous-marin)
    const devant = ['rocher1', 'rocher2', 'rocher3', 'corail_boule', 'corail_boule', 'corail_table', 'corail_tubes', 'herbe', 'herbe', 'herbe', 'etoile'];
    for (let i = 0; i < 46; i++) {
      const x = -70 + rnd() * 57, z = 4.3 + Math.pow(rnd(), 1.3) * 5.2, nom = devant[Math.floor(rnd() * devant.length)];
      const e = nom[0] === 'r' ? 0.7 + rnd() * 1.1 : nom === 'herbe' ? 0.9 + rnd() * 0.8 : 0.65 + rnd() * 0.45;
      seme(nom, x, sol(x, z) - (nom === 'etoile' ? -0.03 : 0.15 * e), z, e);
    }
    const matDe = n => n.startsWith('rocher') ? mats.roche : (n === 'algue' || n === 'plume') ? mats.plante : (n === 'anemone' || n === 'herbe') ? mats.souple : mats.corail;
    const blanc = new T.Color();
    for (const cle in semis) {
      const [nom, region] = cle.split('|');
      const liste = semis[cle], im = new T.InstancedMesh(pieces[nom], matDe(nom), liste.length);
      regions[region].push(im);
      liste.forEach((d, i) => {
        _q.setFromEuler(_e.set(0, d[4], 0)); _s.setScalar(d[3]);
        im.setMatrixAt(i, _m.compose(_v.set(d[0], d[1], d[2]), _q, _s));
        im.setColorAt(i, blanc.setScalar(d[5] === undefined ? 1 : d[5]));
      });
      im.frustumCulled = false; im.renderOrder = 1; scene.add(im);
    }

    // les animaux
    for (const a of ANIMAUX) {
      const places = [[0, 0, 0]].concat(a.copies || []);
      places.forEach((d, k) => {
        const ins = instance(a.id, a.id === 'meduse' ? mats.meduse : mats.peau);
        const pivot = new T.Group(); pivot.rotation.order = 'YZX';
        ins.objet.scale.setScalar(a.t / 2);
        pivot.add(ins.objet); scene.add(pivot);
        if (ins.melangeur) { ins.melangeur.timeScale = 0.9 + 0.25 * ((k * 7 + a.id.length) % 5) / 5; ins.melangeur.setTime(k * 0.37 * ins.duree); }
        if (a.lueur) {
          const os = a.os && ins.objet.getObjectByName(a.os);
          const h = halo(a.lueur, os ? 1.5 : 1.4, os ? 0.95 : 0.5);
          (os || ins.objet).add(h);
          if (os) h.scale.setScalar(1.5 / (a.t / 2));
        }
        animaux.push({id: a.id, def: a, pivot, melangeur: ins.melangeur, rayon: Math.max(1.3, a.t * 0.5), pos: pivot.position,
                      cx: a.x, cy: a.y + d[1], cz: a.z + d[2], phase: (a.x * 0.37) % TAU - d[0] / Math.max(a.rx || 1, 1), sens: 1, k, vu: true});
      });
    }

    // les bancs de petits poissons
    const geoP = gabarits.poisson.scene.getObjectByProperty('isMesh', true).geometry;
    [[-46, -6.5, -7, 30, 0xffd84a, 5, 1], [-20, -8.5, -9, 30, 0x7fd9ff, 5, 1.3], [-58, -5.5, -5, 22, 0xff9fb0, 4, 0.9],
     [8, -17, -10, 34, 0xd6ecf7, 7, 1.1], [44, -40, -13, 46, 0xcfe2f2, 9, 1]].forEach((b, n) => {
      const im = new T.InstancedMesh(geoP, mats.banc, b[3]);
      im.frustumCulled = false; scene.add(im);
      const c = new T.Color(b[4]), c2 = new T.Color(), r2 = hasard(40 + n);
      const membres = [];
      for (let i = 0; i < b[3]; i++) {
        membres.push({a: r2() * TAU, r: 0.6 + r2() * b[5], h: (r2() - 0.5) * b[5] * 0.7, v: 0.35 + r2() * 0.3, e: 0.26 + r2() * 0.12});
        im.setColorAt(i, c2.copy(c).multiplyScalar(0.8 + r2() * 0.4));
      }
      bancs.push({im, membres, x: b[0], y: b[1], z: b[2], ph: n * 1.7, k: b[6]});
    });
  }

  /* ---- la vie ---- */
  let temps = 0;
  function majAnimaux(dt) {
    for (const a of animaux) {
      const d = a.def;
      if (d.nage === 'ronde') {
        const w = d.v / Math.max(d.rx, 1.5);
        const ang = a.phase + temps * w;
        const x = a.cx + d.rx * Math.cos(ang), z = a.cz + d.rz * Math.sin(ang), y = a.cy + d.ry * Math.sin(ang * 2 + a.k);
        const dx = -d.rx * Math.sin(ang), dz = d.rz * Math.cos(ang), dy = 2 * d.ry * Math.cos(ang * 2 + a.k);
        a.pos.set(x, y, z);
        a.pivot.rotation.y = Math.atan2(-dz, dx);
        a.pivot.rotation.z = Math.atan2(dy, Math.hypot(dx, dz)) * 0.7;
        a.sens = dx >= 0 ? 1 : -1;
      } else if (d.nage === 'derive') {
        const ph = a.k * 2.1 + a.cx;
        a.pos.set(a.cx + Math.sin(temps * 0.17 + ph) * 1.6, a.cy + Math.sin(temps * 0.4 + ph) * 0.8, a.cz);
        a.pivot.rotation.z = Math.sin(temps * 0.4 + ph + 1) * 0.16;
        a.pivot.rotation.y = d.id === 'dumbo' ? -1.0 + Math.sin(temps * 0.2) * 0.5 : temps * 0.1 + ph;
      } else {
        a.pos.set(a.cx, a.cy, a.cz);
        a.pivot.rotation.y = -1.05;
      }
      const loin = Math.abs(a.pos.x - camera.position.x) > 34 + a.rayon * 2 || Math.abs(a.pos.y - camera.position.y) > 22 + a.rayon;
      a.vu = !loin; a.pivot.visible = a.vu;
      if (a.vu && a.melangeur) a.melangeur.update(dt);
    }
    for (const b of bancs) {
      const cx = b.x + Math.sin(temps * 0.11 * b.k + b.ph) * 7, cy = b.y + Math.sin(temps * 0.17 + b.ph) * 1.2, cz = b.z + Math.cos(temps * 0.09 + b.ph) * 2.5;
      const loin = Math.abs(cx - camera.position.x) > 50 || Math.abs(cy - camera.position.y) > 30;
      b.im.visible = !loin;
      if (loin) continue;
      for (let i = 0; i < b.membres.length; i++) {
        const f = b.membres[i], an = f.a + temps * f.v;
        _v.set(cx + Math.cos(an) * f.r, cy + f.h + Math.sin(an * 2 + i) * 0.3, cz + Math.sin(an) * f.r * 0.45);
        _q.setFromEuler(_e.set(0, Math.atan2(-Math.cos(an) * 0.45, -Math.sin(an)), 0));
        b.im.setMatrixAt(i, _m.compose(_v, _q, _s.setScalar(f.e)));
      }
      b.im.instanceMatrix.needsUpdate = true;
    }
  }

  /* ---- pilotage ---- */
  const but = {actif: false, x: 0, y: 0, animal: null};
  const touches = {x: 0, y: 0};
  function allerVers(x, y) { but.actif = true; but.animal = null; but.x = x; but.y = y; }
  function suivre(a) { but.actif = true; but.animal = a; }
  function arreter() { but.actif = false; but.animal = null; }
  function plancher(x) { return Math.max(sol(x, 0), sol(x + 1.2, 0), sol(x - 1.2, 0)) + 1.7; }

  function majSub(dt) {
    let ax = 0, ay = 0;
    const vmax = 12.5;
    if (touches.x || touches.y) { arreter(); ax = touches.x * vmax; ay = touches.y * vmax; }
    else if (but.actif) {
      let tx = but.x, ty = but.y;
      if (but.animal) {   // on se place à côté de l'animal, pas dessus
        const a = but.animal, cote = sub.x <= a.pos.x ? -1 : 1, recul = a.rayon + 3.2;
        tx = a.pos.x + cote * recul; ty = a.pos.y + 0.4;
      }
      const dx = tx - sub.x, dy = ty - sub.y, dist = Math.hypot(dx, dy);
      if (dist < 0.15 && !but.animal) but.actif = false;
      else { const v = Math.min(vmax, dist * 2.2); ax = dx / (dist || 1) * v; ay = dy / (dist || 1) * v; }
    }
    const k = 1 - Math.exp(-dt * 3.2);
    sub.vx += (ax - sub.vx) * k; sub.vy += (ay - sub.vy) * k;
    sub.x = borne(sub.x + sub.vx * dt, LIMITES.x0, LIMITES.x1);
    sub.y = sub.y + sub.vy * dt;
    const bas = plancher(sub.x);
    if (sub.y < bas) { sub.y += (bas - sub.y) * Math.min(1, dt * 8); if (sub.vy < 0) sub.vy *= 0.5; }
    if (sub.y > LIMITES.haut) { sub.y = LIMITES.haut; if (sub.vy > 0) sub.vy = 0; }
    sub.vitesse = Math.hypot(sub.vx, sub.vy);
    if (Math.abs(sub.vx) > 0.6) sub.sens = sub.vx > 0 ? 1 : -1;
    const capVoulu = sub.sens > 0 ? 0 : -Math.PI;
    sub.cap += (capVoulu - sub.cap) * (1 - Math.exp(-dt * 5));
    sub.tangage += (borne(sub.vy * 0.045, -0.4, 0.4) - sub.tangage) * (1 - Math.exp(-dt * 4));
    const g = sub.groupe;
    g.position.set(sub.x, sub.y + (calme ? 0 : Math.sin(temps * 1.3) * 0.12), 0);
    g.rotation.y = sub.cap; g.rotation.z = sub.tangage;
    g.rotation.x = calme ? 0 : Math.sin(temps * 0.9) * 0.04;
    if (sub.helice) sub.helice.rotation.x -= dt * (4 + sub.vitesse * 3.5);
    // les bulles de l'hélice
    if (!calme || sub.vitesse > 2) {
      sub.bulles = (sub.bulles || 0) + dt * (1.5 + sub.vitesse * 1.6);
      while (sub.bulles > 1) {
        sub.bulles -= 1;
        _v.set(-1.9, 0.1, 0).applyEuler(g.rotation).add(g.position);
        bulle(_v.x + (Math.random() - 0.5) * 0.4, _v.y + (Math.random() - 0.5) * 0.4, _v.z + (Math.random() - 0.5) * 0.5, 0.11);
      }
    }
  }

  /* ---- la caméra ---- */
  let recul = 19, largeur = 1, hauteurPx = 1, decalMax = 0, decal = -1;
  const visee = new T.Vector3(sub.x, sub.y, 0);
  function majCamera(dt, sec) {
    const k = sec ? 1 : 1 - Math.exp(-dt * (calme ? 6 : 3));
    visee.x += (sub.x + sub.vx * 0.25 - visee.x) * k;
    visee.y += (borne(sub.y + sub.vy * 0.12, FOND + 7.5, -5.2) - visee.y) * k;
    const bx = calme ? 0 : Math.sin(temps * 0.23) * 0.5, by = calme ? 0 : Math.sin(temps * 0.31) * 0.25;
    camera.position.set(visee.x + bx, visee.y + 1.4 + by, recul);
    camera.lookAt(visee.x, visee.y, 0);
    // écran en hauteur : près du récif et près du fond des abysses, on décale l'image vers le bas (comme un objectif à
    // décentrement) pour montrer l'eau au-dessus plutôt que la pente de sable vide du premier plan
    const d = Math.round(decalMax * Math.max(lisse(-34, -8, visee.y), lisse(FOND + 34, FOND + 10, visee.y)) * 500) / 500;
    if (d !== decal) {
      decal = d;
      if (d > 0) camera.setViewOffset(largeur, hauteurPx, 0, -d * hauteurPx / 2, largeur, hauteurPx); else camera.clearViewOffset();
    }
  }

  let images = 0;   // images dessinées depuis le début
  function taille() {
    const w = toile.clientWidth || window.innerWidth, h = toile.clientHeight || window.innerHeight;
    largeur = w; hauteurPx = h;
    rendu.setPixelRatio(ratio);
    rendu.setSize(w, h, false);
    camera.aspect = w / h;
    // écran étroit : on recule pour garder de la largeur, mais pas autant qu'il faudrait (tout deviendrait minuscule)
    recul = 19 * Math.pow(Math.max(1, 1.28 / camera.aspect), 0.8);
    // où tombe, en demi-hauteurs d'écran sous le centre, le bord avant du récif ? S'il est trop haut, on décalera l'image.
    const bord = 8.2 / (recul - 3.4) / Math.tan(camera.fov * Math.PI / 360);
    decalMax = borne(0.86 - bord, 0, 0.4); decal = -1;
    camera.clearViewOffset();
    camera.updateProjectionMatrix();
    uPts.px.value = h / 700 * ratio;
    majCamera(0, true);
    // changer la taille de la toile l'efface : on la redessine tout de suite, sinon l'écran reste vide (un éclair bleu)
    // jusqu'à l'image suivante, ce qui se voit quand la qualité s'ajuste sur un appareil lent
    if (images) { rendu.render(scene, camera); }
  }

  /* ---- une image ---- */
  let lueurLampe = 0;
  function maj(dt) {
    temps += dt;
    U.uTemps.value = temps;
    majSub(dt);
    majCamera(dt);
    ambiance(camera.position.y - 1.4, amb);
    scene.fog.color.copy(amb.brume); scene.fog.density = amb.densite;
    amb.brume.getRGB(_c1, T.SRGBColorSpace); uEau.brume.value.set(_c1.r, _c1.g, _c1.b); uEau.dens.value = amb.densite;
    uEau.force.value = amb.soleil * amb.soleil;
    ciel.intensity = 1.55 * amb.ciel; ciel.color.copy(amb.teinte); ciel.groundColor.copy(amb.teinte).multiplyScalar(0.42);
    soleil.intensity = 1.7 * amb.soleil; soleil.color.copy(amb.teinte);
    U.uCaust.value = leger ? 0 : amb.soleil * amb.soleil * 0.6;
    U.uRim.value.copy(amb.brume).multiplyScalar(0.55 + 0.6 * amb.soleil);
    uPts.eclat.value = 0.12 + 0.88 * amb.ciel; uPts.lueur.value = 1 - lisse(0.1, 0.5, amb.ciel);
    rayons.visible = amb.soleil > 0.03 && !leger; rayons.position.x = Math.round(camera.position.x / 44) * 44;
    surface.position.x = camera.position.x; surface.visible = camera.position.y > -75;
    // le phare
    lueurLampe += ((sub.phare ? 1 : 0) - lueurLampe) * (1 - Math.exp(-dt * 6));
    const sombre = 1 - amb.ciel;
    lampe.intensity = lueurLampe * (22 + 68 * sombre);
    lampe.target.position.z = -4.5 * Math.cos(sub.cap);   // le faisceau éclaire un peu vers le fond, là où nagent les animaux
    faisceau.visible = lueurLampe > 0.02; faisceau.material.uniforms.force.value = lueurLampe * (0.25 + 0.75 * sombre);
    haloPhare.material.opacity = lueurLampe * (0.35 + 0.6 * sombre);
    veilleuse.intensity = 4 + 24 * sombre; veilleuse.position.set(sub.x, sub.groupe.position.y + 1.1, 3.4);
    const cx = camera.position.x, cy = camera.position.y;
    // ce que la caméra peut voir sur les côtés, jusqu'au fond du décor (z = -30), avec une marge pour les grosses pièces
    // (avant, le tombant surgissait d'un coup en plein écran quand on longeait la surface vers la droite)
    const cote = (recul + 26) * Math.tan(camera.fov * Math.PI / 360) * camera.aspect + 4;
    const vr = cx - cote < -3 && cy > -52, vt = cx + cote > -11 && cx - cote < 36, va = cy < -128 && cx + cote > 36;
    for (const o of regions.recif) o.visible = vr;
    for (const o of regions.tombant) o.visible = vt;
    for (const o of regions.abysses) o.visible = va;
    majAnimaux(dt);
    for (const s of SOURCES) if (Math.abs(s[0] - camera.position.x) < 40 && Math.random() < dt * 5) bulle(s[0] + (Math.random() - 0.5) * 0.5, sol(s[0], s[1]) + 0.3, s[1], 0.09);
    majBulles(dt, temps);
  }
  // (le compteur « images » est déclaré plus haut, avant taille())
  function rendre() { rendu.render(scene, camera); images++; }

  /* ---- viser avec le doigt ---- */
  const rayon = new T.Raycaster(), plan = new T.Plane(new T.Vector3(0, 0, 1), 0), souris = new T.Vector2();
  function viser(px, py) {
    const r = toile.getBoundingClientRect();
    souris.set((px - r.left) / r.width * 2 - 1, -((py - r.top) / r.height) * 2 + 1);
    let mieux = null, score = Infinity;
    for (const a of animaux) {
      if (!a.vu) continue;
      _v.copy(a.pos).project(camera);
      if (_v.z > 1) continue;
      const ex = (_v.x - souris.x) * r.width / 2, ey = (_v.y - souris.y) * r.height / 2;
      const dist = camera.position.distanceTo(a.pos);
      const rpx = a.rayon / (dist * Math.tan(camera.fov * Math.PI / 360)) * r.height / 2;
      const d = Math.hypot(ex, ey * (a.rayon > 4 ? 2.6 : 1.5)), marge = Math.max(46, rpx * 1.05);   // les géants sont longs et fins
      if (d < marge && d / marge < score) { score = d / marge; mieux = a; }
    }
    rayon.setFromCamera(souris, camera);
    const p = rayon.ray.intersectPlane(plan, _v2);
    return {animal: mieux, x: p ? p.x : sub.x, y: p ? p.y : sub.y};
  }
  function ecran(pos) {   // position du monde -> pixels, et si c'est devant
    _v.copy(pos).project(camera);
    return {x: (_v.x + 1) / 2 * largeur, y: (1 - _v.y) / 2 * hauteurPx, dedans: Math.abs(_v.x) < 0.8 && _v.y < 0.62 && _v.y > -0.8};
  }

  /* ---- photographier : on dessine une vue serrée, on la copie, on redessine la vraie ---- */
  const cliche = document.createElement('canvas');
  function copie(w, h) {
    const W = toile.width, H = toile.height, ch = Math.min(H, W * h / w), cw = ch * w / h;
    cliche.width = w; cliche.height = h;
    cliche.getContext('2d').drawImage(toile, (W - cw) / 2, (H - ch) / 2, cw, ch, 0, 0, w, h);
    return cliche.toDataURL('image/jpeg', 0.74);
  }
  function photo(a, w = 320, h = 240) {
    const W = toile.width, H = toile.height, ch = Math.min(H, W * h / w);
    camPhoto.aspect = W / H; camPhoto.updateProjectionMatrix();
    const L = a.def.t * (a.def.nage === 'ronde' ? 1.0 : 1.15);
    const d = L / (0.62 * ch / H);
    _v.set(0.3 * a.sens, 0.12, 1).normalize().multiplyScalar(d).add(a.pos);
    camPhoto.position.copy(_v); camPhoto.lookAt(a.pos);
    // le flash : la veilleuse du sous-marin, déplacée le temps du cliché. On n'ajoute ni ne retire aucune lumière
    // (three.js refabriquerait tous ses programmes : la première photo figeait l'image une demi-seconde).
    const coque = sub.groupe.children.filter(o => !o.isLight && o !== lampe.target && o.visible);
    coque.forEach(o => { o.visible = false; });
    const vi = veilleuse.intensity, vd = veilleuse.distance, vc = veilleuse.decay;
    veilleuse.position.copy(_v); veilleuse.intensity = 2.6 * (1 - amb.ciel * 0.85); veilleuse.distance = 0; veilleuse.decay = 0; veilleuse.color.setHex(0xffffff);
    const dens = scene.fog.density; scene.fog.density = dens * 0.45;
    rendu.render(scene, camPhoto);
    const url = copie(w, h);
    scene.fog.density = dens; coque.forEach(o => { o.visible = true; });
    veilleuse.intensity = vi; veilleuse.distance = vd; veilleuse.decay = vc; veilleuse.color.setHex(0xffe9c0);
    veilleuse.position.set(sub.x, sub.groupe.position.y + 1.1, 3.4);
    rendu.render(scene, camera);
    return url;
  }

  /* ---- les portraits des animaux, pour les consignes en images et le carnet ---- */
  function portraits(w = 200, h = 150) {
    const studio = new T.Scene(), res = {};
    studio.add(new T.HemisphereLight(0xffffff, 0x4a7a9a, 2.6));
    const dl = new T.DirectionalLight(0xffffff, 2.2); dl.position.set(-0.4, 1, 0.8); studio.add(dl);
    // même nombre de lumières et même brume que la mer (éteintes) : les programmes déjà fabriqués resservent
    studio.add(new T.PointLight(0, 0), new T.SpotLight(0, 0)); studio.fog = new T.FogExp2(0, 0);
    const caust = U.uCaust.value, rim = U.uRim.value.clone();
    U.uCaust.value = 0; U.uRim.value.setRGB(0.1, 0.16, 0.2);
    const W = toile.width, H = toile.height, ch = Math.min(H, W * h / w);
    camPhoto.aspect = W / H; camPhoto.updateProjectionMatrix();
    for (const a of ANIMAUX) {
      const ins = instance(a.id, a.id === 'meduse' ? mats.meduse : mats.peau);
      if (ins.melangeur) ins.melangeur.setTime(ins.duree * 0.22);
      studio.add(ins.objet);
      studio.background = new T.Color(a.y > -45 ? 0x2aa7d6 : a.y > -90 ? 0x12508c : 0x0a1a44);
      const droit = a.nage !== 'ronde';
      if (a.id === 'pieuvre' || a.id === 'dumbo') ins.objet.rotation.y = -0.9;
      // la baudroie (avec sa canne) et le calmar (avec ses tentacules) dépassent : on recule un peu pour ne rien couper
      const large = a.id === 'baudroie' ? 1.22 : a.id === 'calmar' ? 1.2 : 1;
      const d = (droit ? 2.0 : 1.5) * large / (0.5 * ch / H);
      camPhoto.position.set(0.32, droit ? 0.25 : 0.14, 1).normalize().multiplyScalar(d);
      const cible = a.id === 'meduse' ? -0.25 : a.id === 'dumbo' ? 0.1 : a.id === 'pieuvre' ? 0.25 : 0;
      const cx = a.id === 'baudroie' ? 0.1 : a.id === 'calmar' ? -0.22 : 0, haut = a.id === 'baudroie' ? 0.12 : 0;
      camPhoto.position.x += cx; camPhoto.position.y += cible + haut; camPhoto.lookAt(cx, cible + haut, 0);
      rendu.render(studio, camPhoto);
      res[a.id] = copie(w, h);
      studio.remove(ins.objet);
      ins.objet.traverse(o => { if (o.isSkinnedMesh) o.skeleton.dispose(); });   // sinon douze textures d'os restent en mémoire
    }
    U.uCaust.value = caust; U.uRim.value.copy(rim);
    return res;
  }

  /* ---- qualité adaptée : si la tablette peine, on dessine moins de pixels, puis moins d'effets ----
   * Niveau 0 : tout. Ensuite, dans l'ordre : moins de pixels tant qu'on reste au-dessus d'un pixel d'écran (cela ne se
   * voit pas), puis sans reflets du soleil, sans rayons et avec moitié moins de plancton, puis moins de pixels encore.
   * On juge sur des fenêtres d'une seconde et demie de temps réel, et il en faut deux mauvaises de suite : un à-coup
   * (un onglet qui se réveille, un programme fabriqué) ne suffit pas. Le seuil est sous 30 images par seconde, pour ne
   * pas punir les appareils bridés à 30 (mode économie d'énergie). Une seule remontée est tentée, après un long calme. */
  const PALIERS = [{ratio: ratioPlein, leger: false}];
  for (let r = ratioPlein; r > 1.001;) { r = Math.max(1, r * 0.8); PALIERS.push({ratio: r, leger: false}); }
  PALIERS.push({ratio: Math.min(1, ratioPlein), leger: true}, {ratio: 0.8, leger: true}, {ratio: 0.62, leger: true});
  let niveau = 0, leger = false, adapte = opt.adapte !== false;
  function qualite(n, force) {   // force : un nombre de pixels imposé (pour les mesures)
    niveau = borne(n, 0, PALIERS.length - 1);
    leger = PALIERS[niveau].leger; ratio = force || PALIERS[niveau].ratio;
    adapte = !force && opt.adapte !== false;
    points.geometry.setDrawRange(0, leger ? NP >> 1 : NP);
    taille();
  }
  let debutMesure = 0, dernierAppel = 0, compte = 0, ips = 60, lentes = 0, bonnes = 0, remontees = 0;
  function mesure() {   // en temps réel, pas en temps de jeu ; appelée à chaque image dessinée à plein régime
    const n = performance.now(), trou = n - dernierAppel > 400;
    dernierAppel = n;
    if (!debutMesure || trou) { debutMesure = n; compte = 0; lentes = 0; return; }   // après une pause, on repart de zéro
    compte++;
    if (n - debutMesure < 1500) return;
    ips = compte * 1000 / (n - debutMesure); debutMesure = n; compte = 0;
    if (!adapte) return;
    if (ips < 26) {
      bonnes = 0;
      if (++lentes >= 2 && niveau < PALIERS.length - 1) { lentes = 0; qualite(niveau + 1); }
    } else {
      lentes = 0;
      if (ips > 50 && niveau > 0 && remontees < 1 && ++bonnes >= 14) { bonnes = 0; remontees++; qualite(niveau - 1); }
    }
  }

  taille();
  return {charger, maj, rendre, taille, viser, ecran, photo, portraits, mesure, qualite, allerVers, suivre, arreter, touches, sub, animaux, camera, amb,
          placer(x, y) { sub.x = x; sub.y = y; sub.vx = sub.vy = 0; sub.groupe.position.set(x, y, 0); arreter(); visee.set(x, borne(y, FOND + 7.5, -5.2), 0); majCamera(0, true); },
          solSous() { return sol(sub.x, 0); },
          get but() { return but; }, get ips() { return ips; }, get ratio() { return ratio; }, get niveau() { return niveau; }, get temps() { return temps; },
          get images() { return images; },
          phare(on) { sub.phare = on; }, scene, rendu};
}
