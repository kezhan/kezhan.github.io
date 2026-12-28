// Le voyage dans le corps — le jeu.
// Trois « mondes » dans la même scène : le corps (une peau de verre, les organes, le squelette, les vaisseaux),
// le bras (deux os, deux muscles qui tirent) et le tunnel (l'intérieur d'un vaisseau sanguin, que l'on pilote).
// Les modèles viennent de Blender (outils/modeles.py -> modeles/*.glb), three.js les dessine (lib/).
// Une mission est une suite d'étapes (donnees.js) : toucher, taper, suivre un trajet, choisir, piloter, faire tirer un muscle.
import * as THREE from '../jeu-3d-chateau/lib/three-gltf.min.js';
import { CIBLES, COUCHES, MISSIONS, IMAGES } from './donnees.js';
import { M9, MESURES } from './donnees9.js';
import { REPERES } from './modeles/reperes.js';
import { cherche, repos } from './chargeur.js';

const $ = id => document.getElementById(id);
const Q = new URLSearchParams(location.search);
const calme = matchMedia('(prefers-reduced-motion: reduce)').matches || Q.has('calme');
const V3 = THREE.Vector3;
const borne = (x, a, b) => Math.max(a, Math.min(b, x));
const doux = t => { t = borne(t, 0, 1); return t * t * (3 - 2 * t); };
const hasard = (a, b) => a + Math.random() * (b - a);
const v3 = a => new V3(a[0], a[1], a[2]);
// typographie française : l'espace devant ? ! : ; et » (ou après «) ne doit pas passer à la ligne
const typo = t => t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (?=\d|os\b|bulles)/g, '$1\u00a0');

// ------------------------------------------------------------------ sons et voix
const Son = {
  ctx: null, actif: true,
  pret() {
    if (!this.ctx) { try { this.ctx = new (window.AudioContext || window.webkitAudioContext)(); } catch (e) { return null; } }
    if (this.ctx.state === 'suspended') this.ctx.resume();
    return this.ctx;
  },
  note(f, d = .2, type = 'sine', vol = .16, quand = 0, f2 = 0) {
    if (!this.actif) return;
    const c = this.pret(); if (!c) return;
    const t = c.currentTime + quand, o = c.createOscillator(), g = c.createGain();
    o.type = type; o.frequency.setValueAtTime(f, t);
    if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + d);
    g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(vol, t + .012); g.gain.exponentialRampToValueAtTime(.0008, t + d);
    o.connect(g).connect(c.destination); o.start(t); o.stop(t + d + .03);
  },
  bruit(d = .12, freq = 2400, vol = .1, q = .8, quand = 0) {
    if (!this.actif) return;
    const c = this.pret(); if (!c) return;
    const n = Math.floor(c.sampleRate * d), b = c.createBuffer(1, n, c.sampleRate), x = b.getChannelData(0);
    for (let i = 0; i < n; i++) x[i] = (Math.random() * 2 - 1) * Math.sin(Math.PI * i / n);
    const s = c.createBufferSource(), fl = c.createBiquadFilter(), g = c.createGain();
    s.buffer = b; fl.type = 'bandpass'; fl.frequency.value = freq; fl.Q.value = q; g.gain.value = vol;
    s.connect(fl).connect(g).connect(c.destination); s.start(c.currentTime + quand);
  },
  coeur() { this.note(70, .16, 'sine', .5, 0, 42); this.note(140, .08, 'triangle', .1); this.note(88, .13, 'sine', .4, .22, 50); this.note(170, .06, 'triangle', .07, .22); },
  souffle() { this.bruit(.9, 700, .16, .6); this.bruit(.9, 420, .1, .5, 1.0); },
  idee() { [784, 988, 1175, 1568].forEach((f, i) => this.note(f, .3, 'sine', .08, i * .06)); },
  bulle() { this.note(520, .12, 'sine', .14, 0, 1300); },
  gloup() { this.note(320, .16, 'sine', .2, 0, 110); this.note(180, .12, 'sine', .14, .12, 90); },
  croc() { this.bruit(.07, 1800, .25, 1.5); this.bruit(.06, 1400, .18, 1.5, .1); },
  glisse() { this.note(260, .5, 'sine', .07, 0, 420); },
  muscle() { this.note(110, .5, 'triangle', .12, 0, 220); },
  oups() { this.note(330, .22, 'sine', .1, 0, 250); },
  oui() { [523, 659, 784].forEach((f, i) => this.note(f, .22, 'triangle', .13, i * .09)); },
  bravo() { [523, 659, 784, 1047, 1319].forEach((f, i) => this.note(f, .34, 'triangle', .14, i * .11)); },
  toc() { this.note(660, .07, 'sine', .08); }
};
let dernierDit = '';
function dire(t, force) {
  if (!Son.actif || !('speechSynthesis' in window) || !(force || etat.age === 4)) return;
  try {
    speechSynthesis.cancel();
    const u = new SpeechSynthesisUtterance(t.replace(/[«»]/g, '').replace(/CO₂/g, 'C O deux').replace(/O₂/g, 'O deux'));
    u.lang = 'fr-FR'; u.rate = .95;
    const v = speechSynthesis.getVoices().find(v => /^fr/i.test(v.lang));
    if (v) u.voice = v;
    speechSynthesis.speak(u);
  } catch (e) {}
}
const tais = () => { try { speechSynthesis.cancel(); } catch (e) {} };

// ------------------------------------------------------------------ la scène
if (!window.CORPS_GL) throw new Error('pas de WebGL');
const toile = $('toile');
const rendu = new THREE.WebGLRenderer({ canvas: toile, antialias: true, alpha: true, powerPreference: 'high-performance' });
rendu.toneMapping = THREE.NeutralToneMapping; rendu.toneMappingExposure = 1.05;
const QUALITES = [1.75, 1.35, 1.05, .8];
let qualite = Q.has('q') ? borne(+Q.get('q') | 0, 0, QUALITES.length - 1) : 0;
const scene = new THREE.Scene();
const cam = new THREE.PerspectiveCamera(30, 1, .05, 200);
scene.add(cam);
const hemi = new THREE.HemisphereLight(0xfff4fa, 0x6b62b8, 1.25); scene.add(hemi);
const soleil = new THREE.DirectionalLight(0xfff2e0, 2.1); soleil.position.set(2.5, 4, 6); scene.add(soleil);
const face = new THREE.DirectionalLight(0xdfe8ff, .7); face.position.set(-.4, .2, 1); cam.add(face); cam.add(face.target); face.target.position.set(0, 0, -1);

function degrade(dessin) {
  const c = document.createElement('canvas'); c.width = 256; c.height = 256;
  dessin(c.getContext('2d'));
  const t = new THREE.CanvasTexture(c); t.colorSpace = THREE.SRGBColorSpace; return t;
}
const fonds = {
  corps: degrade(g => {
    const r = g.createRadialGradient(128, 110, 10, 128, 128, 190);
    r.addColorStop(0, '#4a5fd0'); r.addColorStop(.5, '#2c3590'); r.addColorStop(1, '#151a4c');
    g.fillStyle = r; g.fillRect(0, 0, 256, 256);
    for (let i = 0; i < 26; i++) {
      const x = (i * 97) % 256, y = (i * 61 + 30) % 256, s = 4 + (i * 7) % 14;
      const b = g.createRadialGradient(x, y, 0, x, y, s);
      b.addColorStop(0, 'rgba(160,200,255,.16)'); b.addColorStop(1, 'rgba(160,200,255,0)');
      g.fillStyle = b; g.fillRect(x - s, y - s, 2 * s, 2 * s);
    }
  }),
  bras: degrade(g => {
    const r = g.createRadialGradient(128, 120, 10, 128, 128, 190);
    r.addColorStop(0, '#3f8fb8'); r.addColorStop(.55, '#235a8c'); r.addColorStop(1, '#122a55');
    g.fillStyle = r; g.fillRect(0, 0, 256, 256);
  }),
  tunnel: new THREE.Color('#ffd2b8')
};

// la peau : un verre doux, plus dense sur les bords ; uPlein = 1 la rend opaque (pour les cinq sens)
function verre(couleur, bord, min) {
  return new THREE.ShaderMaterial({
    uniforms: { uC: { value: new THREE.Color(couleur) }, uBord: { value: new THREE.Color(bord) }, uMin: { value: min }, uPlein: { value: 0 }, uShort: { value: 0 }, uTissu: { value: new THREE.Color('#2f9fb0') } },
    vertexShader: 'varying vec3 vN; varying vec3 vV; varying vec3 vO; void main(){ vO = position; vec4 mv = modelViewMatrix * vec4(position, 1.); vN = normalize(normalMatrix * normal); vV = normalize(-mv.xyz); gl_Position = projectionMatrix * mv; }',
    fragmentShader: `uniform vec3 uC; uniform vec3 uBord; uniform vec3 uTissu; uniform float uMin; uniform float uPlein; uniform float uShort; varying vec3 vN; varying vec3 vV; varying vec3 vO;
      void main(){ vec3 n = normalize(vN); float nv = abs(dot(n, normalize(vV))); float f = pow(1. - nv, 2.2);
        vec3 v = mix(uC, uBord, f); float a = mix(uMin, .9, f);
        float l = .66 + .4 * max(dot(n, normalize(vec3(.35, .5, .8))), 0.);
        float sh = uShort * smoothstep(.452, .458, vO.y) * (1. - smoothstep(.668, .674, vO.y)) * step(abs(vO.x), .19);
        vec3 p = mix(uC, uTissu, sh) * l + uBord * f * .18;
        gl_FragColor = vec4(mix(v, p, uPlein), mix(a, 1., uPlein));
        #include <colorspace_fragment>
      }`,
    transparent: true, depthWrite: false
  });
}
const mat = {
  peau: verre('#ffc9a8', '#ffe9d8', .1),
  cheveux: verre('#8a5632', '#d9a070', .2),
  peauBras: verre('#ffc9a8', '#ffe9d8', .1),
  verreSM: new THREE.MeshPhysicalMaterial({ color: 0xcfeeff, transparent: true, opacity: .32, roughness: .08, metalness: 0, depthWrite: false }),
  base: new THREE.MeshStandardMaterial({ vertexColors: true, roughness: .5 }),
  phare: new THREE.MeshBasicMaterial({ color: 0xfff6b0 })
};

mat.peau.uniforms.uShort.value = 1;
const mondes = { corps: new THREE.Group(), bras: new THREE.Group(), tunnel: new THREE.Group() };
for (const k in mondes) { scene.add(mondes[k]); mondes[k].visible = false; }
const N = {};                               // les mailles du corps, par nom
const OBJ = {};                             // les objets (sous-marin, cellules, pomme)
const sm = new THREE.Group();               // le sous-marin
let helice;
const B = { angle: .25, but: .25, m: {} };  // le bras
const chemins = {};

// ------------------------------------------------------------------ étincelles, poussières, anneau, étoile
const NB_ET = 160;
const etinc = { pos: new Float32Array(NB_ET * 3).fill(-999), vit: new Float32Array(NB_ET * 3), col: new Float32Array(NB_ET * 3), vie: new Float32Array(NB_ET), i: 0, vivantes: 0 };
let points, poussieres, anneau, etoile;
function rond(taille, f) {
  const c = document.createElement('canvas'); c.width = c.height = taille; f(c.getContext('2d'), taille);
  const t = new THREE.CanvasTexture(c); t.colorSpace = THREE.SRGBColorSpace; return t;
}
function fabriqueEffets() {
  const halo = rond(64, (g, s) => { const r = g.createRadialGradient(s / 2, s / 2, 0, s / 2, s / 2, s / 2); r.addColorStop(0, 'rgba(255,255,255,1)'); r.addColorStop(.3, 'rgba(255,255,255,.7)'); r.addColorStop(1, 'rgba(255,255,255,0)'); g.fillStyle = r; g.fillRect(0, 0, s, s); });
  const g = new THREE.BufferGeometry();
  g.setAttribute('position', new THREE.BufferAttribute(etinc.pos, 3)); g.setAttribute('color', new THREE.BufferAttribute(etinc.col, 3));
  points = new THREE.Points(g, new THREE.PointsMaterial({ size: .03, map: halo, vertexColors: true, transparent: true, depthWrite: false, depthTest: false, blending: THREE.AdditiveBlending, sizeAttenuation: true }));
  points.frustumCulled = false; points.renderOrder = 20; scene.add(points);
  // des poussières qui flottent autour du corps
  const n = 90, p = new Float32Array(n * 3);
  for (let i = 0; i < n; i++) { p[i * 3] = hasard(-1.1, 1.1); p[i * 3 + 1] = hasard(-.1, 1.5); p[i * 3 + 2] = hasard(-.9, .5); }
  const g2 = new THREE.BufferGeometry(); g2.setAttribute('position', new THREE.BufferAttribute(p, 3));
  poussieres = new THREE.Points(g2, new THREE.PointsMaterial({ size: .022, map: halo, color: 0x9fc4ff, transparent: true, opacity: .5, depthWrite: false, blending: THREE.AdditiveBlending }));
  poussieres.frustumCulled = false; mondes.corps.add(poussieres);
  const tAnneau = rond(128, (g, s) => { g.strokeStyle = '#ffe27a'; g.lineWidth = 9; g.beginPath(); g.arc(s / 2, s / 2, s / 2 - 10, 0, 7); g.stroke(); g.strokeStyle = 'rgba(255,255,255,.9)'; g.lineWidth = 3; g.beginPath(); g.arc(s / 2, s / 2, s / 2 - 10, 0, 7); g.stroke(); });
  anneau = new THREE.Sprite(new THREE.SpriteMaterial({ map: tAnneau, transparent: true, depthTest: false, depthWrite: false }));
  anneau.renderOrder = 30; anneau.visible = false; scene.add(anneau);
  etoile = new THREE.Sprite(new THREE.SpriteMaterial({ map: halo, color: 0xfff2a0, transparent: true, depthTest: false, depthWrite: false, blending: THREE.AdditiveBlending }));
  etoile.renderOrder = 31; etoile.visible = false; scene.add(etoile);
}
function etincelles(n, centre, etendue, taille = .03, couleur = [1, .85, .45], elan = .25) {
  points.material.size = taille;
  for (let k = 0; k < n; k++) {
    const i = etinc.i = (etinc.i + 1) % NB_ET;
    etinc.pos.set([centre.x + hasard(-1, 1) * etendue, centre.y + hasard(-1, 1) * etendue, centre.z + hasard(-1, 1) * etendue], i * 3);
    etinc.vit.set([hasard(-1, 1) * elan, hasard(-.3, 1) * elan, hasard(-1, 1) * elan], i * 3);
    etinc.col.set(couleur, i * 3); etinc.vie[i] = hasard(.5, 1.1);
  }
  etinc.vivantes = NB_ET; reveil();
}

// ------------------------------------------------------------------ chargement et construction
// les modèles sont coupés en deux parties par outils-jeux/partager-glb.js : ce que montre l'accueil, puis le reste ; poids en ko, pour la jauge
async function charge(partie, poids, avance) {
  const f = {}, noms = Object.keys(poids), tot = noms.reduce((s, n) => s + poids[n], 0), l = new THREE.GLTFLoader();
  return Promise.all(noms.map(async n => (await l.parseAsync(await cherche('modeles/' + n + '.' + partie + '.glb.gz', k => { f[n] = k; avance(noms.reduce((s, q) => s + (f[q] || 0) * poids[q], 0) / tot); }), '')).scene));
}
const jauge = k => { $('jauge').style.width = Math.round(k * 100) + '%'; };
function metCorps(corps, visible) {
  for (const o of [...corps.children]) {
    if (!o.isMesh) continue;
    N[o.name] = o; o.visible = visible;
    if (o.name === 'peau') { o.material = mat.peau; o.renderOrder = 6; }
    else if (o.name === 'cheveux') { o.material = mat.cheveux; o.renderOrder = 7; }
    else { o.material = mat.base.clone(); if (/^os_/.test(o.name)) o.material.roughness = .62; }
    mondes.corps.add(o);
  }
}
function metObjets(objets) { for (const o of [...objets.children]) if (o.isMesh) { OBJ[o.name] = o; o.material = mat.base; } }
async function demarre() {
  jauge(.08);
  const [corps, objets] = await charge('entree', { corps: 607, objets: 81 }, k => jauge(.08 + k * .85));
  fabriqueEffets();
  // --- le corps : la peau et les organes
  metCorps(corps, true);
  // --- le sous-marin
  metObjets(objets);
  for (const n of ['sm_coque', 'sm_pilote', 'sm_phare', 'sm_helice', 'sm_verre']) sm.add(OBJ[n]);
  OBJ.sm_verre.material = mat.verreSM; OBJ.sm_verre.renderOrder = 8; OBJ.sm_phare.material = mat.phare; helice = OBJ.sm_helice;
  const lueur = new THREE.Sprite(new THREE.SpriteMaterial({ map: etoile.material.map, color: 0xfff2a0, transparent: true, opacity: .55, depthWrite: false, blending: THREE.AdditiveBlending }));
  lueur.position.set(0, -.1, .62); lueur.scale.setScalar(.7); sm.add(lueur);
  taille();
  branche();
  window.addEventListener('resize', () => { taille(); reveil(); });
  document.addEventListener('visibilitychange', () => { if (document.hidden) pause(); else reveil(); });
  window.addEventListener('pagehide', tais);
  chargeSuite();
  const a = +Q.get('age');
  if (SERIES.includes(a)) { serie(a); ouvre(() => { if (Q.has('m')) joue(borne(+Q.get('m') - 1, 0, MISSIONS[a].length - 1)); else plan(); }); }
  else accueil();
}
/** Les os, les vaisseaux, le bras, les microbes : ils arrivent pendant que l'enfant choisit son âge. */
async function construisSuite() {
  const [corps, bras, objets] = await charge('suite', { corps: 263, bras: 76, objets: 107 }, k => jauge(k * .8));
  metCorps(corps, false);
  auRepos();
  for (const id in CIBLES) prepareCible(id);
  for (const k in REPERES) if (Array.isArray(REPERES[k]) && Array.isArray(REPERES[k][0])) chemins[k] = fabriqueChemin(REPERES[k]);
  // --- les objets
  metObjets(objets);
  OBJ.bouchee.material = new THREE.MeshStandardMaterial({ vertexColors: true, roughness: .5, emissive: 0x552200, depthTest: false, transparent: true });
  OBJ.bouchee.renderOrder = 12; OBJ.bouchee.scale.setScalar(.034); OBJ.bouchee.visible = false; mondes.corps.add(OBJ.bouchee);
  // l'air : quelques bulles bleues qui se suivent
  OBJ.air = new THREE.Group();
  const gb = new THREE.SphereGeometry(1, 12, 8), mb = new THREE.MeshBasicMaterial({ color: 0x9fe4ff, depthTest: false, transparent: true, opacity: .95 });
  for (let i = 0; i < 5; i++) { const b = new THREE.Mesh(gb, mb); b.scale.setScalar(.011 - i * .0012); b.renderOrder = 12; OBJ.air.add(b); }
  OBJ.air.visible = false; mondes.corps.add(OBJ.air);
  // --- le bras
  for (const o of [...bras.children]) {
    if (!o.isMesh) continue;
    B.m[o.name] = o;
    o.material = /^peau/.test(o.name) ? mat.peauBras : mat.base.clone();
    if (/^peau/.test(o.name)) o.renderOrder = 6;
  }
  B.pivot = new THREE.Group(); B.pivot.add(B.m.avantbras, B.m.peau_bas);
  B.g = new THREE.Group(); B.g.rotation.x = -Math.PI / 2 + .55; mondes.bras.add(B.g);
  B.g.add(B.m.humerus, B.m.peau_haut, B.pivot, B.m.biceps, B.m.triceps);
  B.att = { biceps: REPERES.bras.biceps.map(v3), triceps: REPERES.bras.triceps.map(v3) };
  poseBras(.25); B.L0 = { biceps: B.m.biceps.scale.z, triceps: B.m.triceps.scale.z }; poseBras(.25);
  cadreBras();
  await repos(); fabriqueTunnel();
  await vignettes();
  complet = true;
}
let suite = null, complet = false;
function chargeSuite() { jauge(0); suite = construisSuite(); suite.catch(() => {}); }
function rate(e, encore) {                              // un fichier n'est pas arrivé, même en insistant : un message et un bouton
  console.error(e); $('chargeTxt').textContent = 'Oh, le voyage n’a pas pu se charger. Vérifie la connexion, puis touche le bouton.';
  document.querySelector('.jauge').hidden = true; $('recharger').hidden = false; $('recharger').onclick = encore;
}
/** Ouvre un écran qui a besoin de tout le corps : s'il en manque encore, la jauge revient le temps qu'il arrive. */
async function ouvre(f) {
  if (!complet) {
    montre('charge');
    try { await suite; } catch (e) {
      rate(e, () => { $('chargeTxt').textContent = 'Le sous-marin se prépare…'; document.querySelector('.jauge').hidden = false; $('recharger').hidden = true; chargeSuite(); ouvre(f); }); return;
    }
  }
  f();
}
// le cœur bat et les poumons respirent déjà à l'accueil : on les remet au repos pour les mesurer ou les photographier
function auRepos() { for (const n of ['coeur', 'poumon_g', 'poumon_d']) N[n].scale.setScalar(1); }

function fabriqueChemin(pts) {
  const P = pts.map(v3), L = [0];
  for (let i = 1; i < P.length; i++) L.push(L[i - 1] + P[i].distanceTo(P[i - 1]));
  return { P, L, long: L[L.length - 1] };
}
function surChemin(ch, s, vers) {            // le point à la distance s
  s = borne(s, 0, ch.long);
  let i = 1; while (i < ch.L.length - 1 && ch.L[i] < s) i++;
  const k = (s - ch.L[i - 1]) / Math.max(1e-6, ch.L[i] - ch.L[i - 1]);
  return vers.copy(ch.P[i - 1]).lerp(ch.P[i], k);
}
function plusPres(ch, p) { let m = 1e9, j = 0; ch.P.forEach((q, i) => { const d = q.distanceToSquared(p); if (d < m) { m = d; j = i; } }); return ch.L[j]; }

// chaque cible garde ses mailles, son centre, et quelques points de sa surface (pour la trouver sous le doigt)
function prepareCible(id) {
  const c = CIBLES[id];
  c.objs = (c.mailles || []).map(n => N[n]).filter(Boolean);
  c.pts = [];
  for (const o of c.objs) {
    const p = o.geometry.attributes.position, pas = Math.max(1, Math.floor(p.count / 90));
    for (let i = 0; i < p.count; i += pas) c.pts.push({ o, p: new V3().fromBufferAttribute(p, i) });
  }
  for (const r of c.reperes || []) c.pts.push({ o: null, p: v3(REPERES[r]) });
  c.centre = new V3();
  if (c.reperes) c.centre.copy(v3(REPERES[c.reperes[0]]));
  else if (c.objs.length === 1 && REPERES[c.mailles[0]]) c.centre.copy(v3(REPERES[c.mailles[0]]));
  else if (REPERES[id]) c.centre.copy(v3(REPERES[id]));
  else if (c.objs.length) new THREE.Box3().setFromObject(c.objs[0]).getCenter(c.centre);
}

// ------------------------------------------------------------------ le bras : deux muscles tendus entre leurs attaches
const _a = new V3(), _b = new V3();
function poseBras(angle) {
  B.angle = angle;
  B.pivot.rotation.x = -angle;
  B.pivot.updateMatrixWorld(true);
  for (const n of ['biceps', 'triceps']) {
    const m = B.m[n], o = B.att[n][0];
    _a.copy(B.att[n][1]).applyEuler(B.pivot.rotation);
    const L = _a.distanceTo(o), k = B.L0 ? Math.pow(B.L0[n] / L, 1.25) : 1;
    m.position.copy(o); m.quaternion.setFromUnitVectors(_b.set(0, 0, 1), _a.sub(o).normalize()); m.scale.set(.3 * k, .3 * k, L);
  }
}

// ------------------------------------------------------------------ le tunnel : l'intérieur d'un vaisseau
const T = { items: [], leurres: [], cible: new THREE.Vector2(), pos: new THREE.Vector2(), v: 8, vBut: 8, q: 0, courbe: new THREE.Vector2(), compte: 0, mode: '', actif: false, QSM: 7 };
function fabriqueTunnel() {
  const g = new THREE.CylinderGeometry(3.3, 3.3, 110, 40, 50, true); g.rotateX(Math.PI / 2); g.translate(0, 0, -45);
  T.mat = new THREE.ShaderMaterial({
    uniforms: { uT: { value: 0 }, uB: { value: T.courbe }, uFond: { value: new THREE.Color('#ffd2b8') } },
    vertexShader: 'uniform vec2 uB; varying vec3 vP; void main(){ vP = position; vec3 p = position; float q = max(0., -p.z); p.xy += uB * q * q; gl_Position = projectionMatrix * modelViewMatrix * vec4(p, 1.); }',
    fragmentShader: `uniform float uT; uniform vec3 uFond; varying vec3 vP;
      void main(){ float a = atan(vP.y, vP.x); float z = vP.z + uT;
        float n = sin(a * 3. + sin(z * .33) * 1.6) * sin(z * .42 + a * 2.);
        vec3 c = mix(vec3(.93, .30, .36), vec3(1., .50, .50), .5 + .5 * n);
        float r = smoothstep(.55, 1., sin(z * 1.1 + sin(a * 2.) * .9));
        c = mix(c, vec3(1., .66, .62), r * .45);
        c *= .78 + .22 * smoothstep(-1., 1., sin(a + 1.2));
        float f = smoothstep(6., 70., -vP.z);
        gl_FragColor = vec4(mix(c, uFond, f * f * .92 + f * .08), 1.);
        #include <colorspace_fragment>
      }`,
    side: THREE.BackSide
  });
  T.tube = new THREE.Mesh(g, T.mat); T.tube.frustumCulled = false; mondes.tunnel.add(T.tube);
  // les globules rouges qui passent
  T.NG = 64;
  T.glob = new THREE.InstancedMesh(OBJ.globule_rouge.geometry, new THREE.MeshStandardMaterial({ vertexColors: true, roughness: .45 }), T.NG);
  T.glob.frustumCulled = false; mondes.tunnel.add(T.glob);
  T.g = [];
  for (let i = 0; i < T.NG; i++) {
    const a = hasard(0, 6.283), r = hasard(1.9, 2.9);
    T.g.push({ x: Math.cos(a) * r, y: Math.sin(a) * r, q: hasard(-4, 80), axe: new V3(hasard(-1, 1), hasard(-1, 1), hasard(-1, 1)).normalize(), ph: hasard(0, 6), vr: hasard(.3, 1.2), s: hasard(.55, .95), kv: hasard(.75, 1.2) });
  }
  T.lampe = new THREE.PointLight(0xfff0d0, 10, 14, 1.6); mondes.tunnel.add(T.lampe);
  // les bulles : oxygène (bleu) et gaz carbonique (gris)
  const etiquette = (txt, fond) => new THREE.Sprite(new THREE.SpriteMaterial({ map: rond(128, (g, s) => {
    g.fillStyle = fond; g.font = '800 58px "Baloo 2", system-ui, sans-serif'; g.textAlign = 'center'; g.textBaseline = 'middle'; g.fillText(txt, s / 2, s / 2 + 4);
  }), transparent: true, depthWrite: false }));
  const gs = new THREE.SphereGeometry(.42, 24, 16);
  T.mO2 = new THREE.MeshStandardMaterial({ color: 0x6fd0ff, emissive: 0x1f7fd0, emissiveIntensity: .7, roughness: .15, transparent: true, opacity: .9 });
  T.mCO2 = new THREE.MeshStandardMaterial({ color: 0x9a94b8, emissive: 0x3a3558, emissiveIntensity: .5, roughness: .3, transparent: true, opacity: .92 });
  for (let i = 0; i < 8; i++) {
    const m = new THREE.Mesh(gs, T.mO2), e1 = etiquette('O₂', '#ffffff'), e2 = etiquette('CO₂', '#ffffff');
    e1.scale.setScalar(.62); e2.scale.setScalar(.72); e1.position.z = e2.position.z = .47; e1.renderOrder = e2.renderOrder = 9; m.add(e1, e2); m.visible = false; mondes.tunnel.add(m);
    T.items.push({ m, e1, e2, x: 0, y: 0, q: 0, type: '', libre: true, pris: 0 });
  }
  // les microbes, les globules rouges à ne pas toucher, le globule blanc
  T.microbes = [];
  for (let i = 0; i < 4; i++) {
    const m = new THREE.Mesh(OBJ[i % 2 ? 'microbe_baton' : 'microbe_rond'].geometry, mat.base); m.visible = false; mondes.tunnel.add(m);
    T.microbes.push({ m, x: 0, y: 0, q: 10, libre: true, ph: hasard(0, 6), s: 0, type: 'microbe' });
  }
  for (let i = 0; i < 4; i++) {
    const m = new THREE.Mesh(OBJ.globule_rouge.geometry, T.glob.material); m.visible = false; mondes.tunnel.add(m);
    T.leurres.push({ m, x: 0, y: 0, q: 10, vx: 0, ph: hasard(0, 6), type: 'rouge', secoue: 0 });
  }
  T.blanc = new THREE.Mesh(OBJ.globule_blanc.geometry, mat.base); T.blanc.visible = false; mondes.tunnel.add(T.blanc);
  T.pb = new V3();
}
const zT = q => -q;
function poseT(o, x, y, q) { o.position.set(x + T.courbe.x * q * q, y + T.courbe.y * q * q, zT(q)); }
const _m4 = new THREE.Matrix4(), _q4 = new THREE.Quaternion(), _s3 = new V3(), _p3 = new V3();
function majTunnel(dt, t) {
  T.v += (T.vBut - T.v) * (1 - Math.exp(-dt * 2));
  const v = calme ? T.v * .5 : T.v;
  T.q += v * dt; T.mat.uniforms.uT.value = T.q;
  const amp = T.mode === 'microbes' ? .0004 : .0011;
  T.courbe.set(Math.sin(t * .23) * amp, Math.cos(t * .17) * amp * .7);
  const n = qualite >= 2 ? 40 : T.NG; T.glob.count = n;
  for (let i = 0; i < n; i++) {
    const g = T.g[i];
    g.q -= v * g.kv * dt; if (g.q < -5) g.q += 85;
    _q4.setFromAxisAngle(g.axe, g.ph + t * g.vr); _s3.setScalar(g.s);
    _p3.set(g.x + T.courbe.x * g.q * g.q, g.y + T.courbe.y * g.q * g.q, zT(g.q));
    T.glob.setMatrixAt(i, _m4.compose(_p3, _q4, _s3));
  }
  T.glob.instanceMatrix.needsUpdate = true;
  // le sous-marin suit le doigt
  const k = 1 - Math.exp(-dt * (etat.age === 4 ? 5 : 7));
  const dx = (T.cible.x - T.pos.x) * k, dy = (T.cible.y - T.pos.y) * k;
  T.pos.x += dx; T.pos.y += dy;
  poseT(sm, T.pos.x, T.pos.y + (calme ? 0 : Math.sin(t * 2.1) * .04), T.QSM);
  sm.rotation.set(-dy * 2.5, Math.PI + dx * 3, -dx * 6);
  helice.rotation.z += dt * (calme ? 3 : 14);
  T.lampe.position.set(sm.position.x, sm.position.y + .6, sm.position.z + 1.5);
  if (T.mode === 'bulles') majBulles(dt, t, v);
  if (T.mode === 'microbes') majMicrobes(dt, t);
}
function majBulles(dt, t, v) {
  const e = T.etape, petit = etat.age === 4;
  T.prochain -= dt; T.pilote -= dt; if (pointeur.tient) T.pilote = 2.5;
  if (T.actif && T.prochain <= 0) {
    const it = T.items.find(i => i.libre);
    if (it) {
      const co2 = e.co2 && T.sansCo2 <= 0 && Math.random() < .42;
      T.sansCo2 = co2 ? 2 : T.sansCo2 - 1;
      // une bulle d'oxygène n'arrive jamais droit sur le sous-marin : c'est à l'enfant de le conduire
      for (let k = 0, loin = -1; k < 30 && loin < (petit ? 1.3 : 1.15); k++) {
        const a = hasard(0, 6.283), r = Math.sqrt(Math.random()) * 1.55, x = Math.cos(a) * r, y = Math.sin(a) * r * .8, d = Math.hypot(x - T.cible.x, y - T.cible.y);
        if (co2 || d > loin) { loin = co2 ? 9 : d; it.x = x; it.y = y; }
      } it.q = T.QSM + 48; it.type = co2 ? 'co2' : 'o2'; it.libre = false; it.pris = 0;
      if (co2 && T.dernier) {              // jamais juste devant la bulle d'oxygène d'avant
        const d = Math.hypot(it.x - T.dernier.x, it.y - T.dernier.y);
        if (d < 1.1) { it.x = -T.dernier.x * .9 || .9; it.y = -T.dernier.y * .9; }
      }
      if (!co2) T.dernier = { x: it.x, y: it.y };
      it.m.material = co2 ? T.mCO2 : T.mO2; it.e1.visible = !co2 && !petit; it.e2.visible = co2; it.m.visible = true; it.m.scale.setScalar(1);
    }
    T.prochain = (petit ? 1.7 : e.vite ? .75 : 1.0) * (calme ? 1.6 : 1);
  }
  for (const it of T.items) {
    if (it.libre) continue;
    if (it.pris) {                         // attrapée : elle file vers le sous-marin en rétrécissant
      it.pris -= dt * 4;
      it.x += (T.pos.x - it.x) * .3; it.y += (T.pos.y - it.y) * .3; it.m.scale.setScalar(Math.max(.01, it.pris));
      if (it.pris <= 0) { it.libre = true; it.m.visible = false; }
    } else {
      it.q -= v * dt;
      const d = it.q - T.QSM;
      if (petit && T.pilote > 0 && d < 14 && d > 0 && Math.hypot(it.x - T.pos.x, it.y - T.pos.y) < 1.25) {      // un petit coup de pouce, une fois dans la bonne direction
        it.x += (T.pos.x - it.x) * dt * 1.6; it.y += (T.pos.y - it.y) * dt * 1.6; }
      const ecart = Math.hypot(it.x - T.pos.x, it.y - T.pos.y);
      if (T.actif && Math.abs(d) < .9 && ecart < (it.type === 'co2' ? .72 : petit ? 1.1 : 1.0)) {
        if (it.type === 'o2') {
          it.pris = 1; T.compte++; Son.bulle(); compteur(T.compte, e.n);
          etincelles(10, sm.position, .3, .16, [.5, .85, 1], 1.2);
          if (T.compte >= e.n) { T.actif = false; T.fin(); }
        } else {
          it.q = -99; it.libre = true; it.m.visible = false; Son.oups(); aide(e.aideCo2); T.secousse = .5; faux();
        }
      }
      if (it.q < -3 && !it.libre) {
        it.libre = true; it.m.visible = false;
        if (it.type === 'o2' && T.actif && ++T.ratees % 3 === 0) aide(petit ? 'Pose ton doigt sur la bulle : le sous-marin va vers ton doigt.' : 'Garde le doigt posé et glisse : le sous-marin suit ton doigt jusqu’aux bulles.');
      }
    }
    poseT(it.m, it.x, it.y + Math.sin(t * 2 + it.x * 5) * .05, it.q);
  }
  if (T.secousse > 0) { T.secousse -= dt; sm.rotation.z += Math.sin(t * 40) * .25 * T.secousse; }
}
function placeLibre() {
  for (let essai = 0; essai < 40; essai++) {
    const x = hasard(-1.55, 1.55), y = hasard(-.95, 1.15);
    if (x < -.5 && y < -.2) continue;                          // le coin du sous-marin
    if ([...T.microbes, ...T.leurres].every(o => o.m.visible === false || Math.hypot(o.x - x, o.y - y) > 1.05)) return { x, y };
  }
  return { x: hasard(-1.4, 1.4), y: hasard(-.5, 1.1) };
}
function lacheMicrobe() {
  const mi = T.microbes.find(m => m.libre); if (!mi || T.lances >= T.etape.n) return;
  const p = placeLibre(); mi.x = p.x; mi.y = p.y; mi.q = T.QSM + 3 + hasard(0, 1.5); mi.libre = false; mi.s = 0; mi.arrive = 0; mi.m.visible = true; T.lances++;
}
function majMicrobes(dt, t) {
  for (const mi of T.microbes) {
    if (mi.libre) continue;
    if (mi.mange) { mi.s = Math.max(0, mi.s - dt * 3.2); if (mi.s <= 0) { mi.libre = true; mi.mange = false; mi.m.visible = false; if (T.actif) lacheMicrobe(); } }
    else mi.s = Math.min(1, mi.s + dt * 2.5);
    const g = calme ? 0 : 1;
    poseT(mi.m, mi.x + g * Math.sin(t * 1.3 + mi.ph) * .12, mi.y + g * Math.cos(t * 1.7 + mi.ph) * .1, mi.q);
    mi.m.scale.setScalar(.95 * doux(mi.s)); mi.m.rotation.set(0, g * Math.sin(t * 1.1 + mi.ph) * .35, g * Math.sin(t * .9 + mi.ph) * .2);
  }
  for (const l of T.leurres) {
    if (!l.m.visible) continue;
    l.x += l.vx * dt * (calme ? .3 : 1); if (l.x > 2.3) l.x = -2.3; if (l.x < -2.3) l.x = 2.3;
    l.secoue = Math.max(0, l.secoue - dt);
    poseT(l.m, l.x + Math.sin(t * 30) * .12 * l.secoue, l.y + Math.sin(t + l.ph) * .08, l.q);
    l.m.rotation.set(1.1 + Math.sin(t * .6 + l.ph) * .4, t * .3 + l.ph, 0); l.m.scale.setScalar(1.05);
  }
  T.blanc.position.lerp(T.pb, 1 - Math.exp(-dt * 7));
  const s = 1.25 + (T.miam > 0 ? Math.sin(T.miam * 12) * .18 : 0) + (calme ? 0 : Math.sin(t * 2.4) * .03); T.miam = Math.max(0, (T.miam || 0) - dt);
  T.blanc.scale.set(s, 2.5 - s, s);
}

// ------------------------------------------------------------------ la caméra : cadrer un sujet dans la place libre
const VUES = {
  corps: { c: [0, .625, 0], w: .96, h: 1.31 }, torse: { c: [0, .775, 0], w: .4, h: .5 }, poitrine: { c: [0, .865, 0], w: .36, h: .3 },
  ventre: { c: [0, .65, 0], w: .32, h: .3 }, tete: { c: [0, 1.15, 0], w: .3, h: .27 }, haut: { c: [0, .885, 0], w: .44, h: .76 },
  buste: { c: [0, .93, 0], w: 1.0, h: .66 }, bras: { c: [0, .11, .03], w: .82, h: .5, az: -1.5, el: .1, fov: 26 },
  tunnel: { c: [0, 0, -7], w: 3.9, h: 3.5, fov: 52, el: .09 }, accueil: { c: [.12, .86, 0], w: .5, h: .86 }
};
// sur un téléphone, une vue plus serrée quand la cible serait trop petite pour un doigt
VUES.visage = { c: [0, 1.09, 0], w: .36, h: .34 }; VUES.cou = { c: [0, .955, 0], w: .36, h: .38 };
const vueDe = e => e.vuePetit && Math.min(innerWidth, innerHeight) < 500 ? e.vuePetit : e.vue;
const vue = { c: new V3(0, .63, 0), w: .68, h: 1.3, az: 0, el: .05, fov: 30, zone: { x: 0, y: 0, w: 1, h: 1 }, b: { c: new V3(0, .63, 0), w: .68, h: 1.3, az: 0, el: .05, fov: 30, zone: { x: 0, y: 0, w: 1, h: 1 } }, libre: true, auto: 0 };
function cadre(nom, az, direct) {
  const V = VUES[nom], b = vue.b;
  b.c.copy(v3(V.c)); b.w = V.w; b.h = V.h; b.fov = V.fov || 30; b.el = V.el === undefined ? .05 : V.el;
  const cible = az !== undefined ? az : V.az || 0;
  vue.az = Math.atan2(Math.sin(vue.az), Math.cos(vue.az));       // on repart du plus court chemin
  b.az = cible;
  if (direct) { vue.c.copy(b.c); vue.w = b.w; vue.h = b.h; vue.az = b.az; vue.el = b.el; vue.fov = b.fov; Object.assign(vue.zone, b.zone); }
  reveil();
}
// la place que l'interface laisse à la scène
function mesureZone() {
  const W = innerWidth, H = innerHeight, z = vue.b.zone;
  let haut = $('haut').getBoundingClientRect().bottom + 6, bas = H - 8;
  if (etat.ecran === 'jeu') {
    const cs = $('consigne'), G = $('num').getBoundingClientRect().right + 10, D = $('redire').getBoundingClientRect().left - 10;
    const large = D - G >= 340;
    cs.style.left = large ? (G + D) / 2 + 'px' : '50%'; cs.style.maxWidth = large ? (D - G) + 'px' : 'calc(100vw - 1.2em)'; cs.style.top = large ? '' : 'calc(var(--haut) + 4.4em)';
    const c = cs.getBoundingClientRect(); if (c.height) haut = Math.max(haut, c.bottom + 6);
    for (const id of ['choix', 'fait']) { const e = $(id); if (!e.hidden) bas = Math.min(bas, e.getBoundingClientRect().top - 10); }
  } else if (etat.ecran === 'accueil') {
    haut = document.querySelector('#accueil .titre').getBoundingClientRect().bottom + 4; bas = document.querySelector('#accueil .ages').getBoundingClientRect().top - 8;
  }
  if (bas - haut < H * .3) { haut = Math.min(haut, H * .3); bas = Math.max(bas, H * .65); }
  z.x = 6; z.w = W - 12; z.y = haut; z.h = bas - haut;
  reveil();
}
function placeCam() {
  const W = innerWidth, H = innerHeight, z = vue.zone;
  const t = Math.tan(vue.fov * Math.PI / 360);
  const d = Math.max(vue.h * H / (2 * t * z.h), vue.w * H / (2 * t * z.w));
  cam.position.set(vue.c.x + d * Math.sin(vue.az) * Math.cos(vue.el), vue.c.y + d * Math.sin(vue.el), vue.c.z + d * Math.cos(vue.az) * Math.cos(vue.el));
  cam.lookAt(vue.c);
  if (cam.fov !== vue.fov) cam.fov = vue.fov;
  cam.aspect = W / H;
  cam.setViewOffset(W, H, W / 2 - (z.x + z.w / 2), H / 2 - (z.y + z.h / 2), W, H);
  vue.dist = d;
}
// le bras se couche sur un écran large, se redresse sur un écran haut ; son cadre couvre ses deux positions extrêmes
function cadreBras() {
  if (!B.g) return;
  B.g.rotation.x = -Math.PI / 2 + (innerWidth > innerHeight ? .55 : 1.15);
  const bb = new THREE.Box3(), ep = v3(REPERES.bras.epaule), ma = v3(REPERES.bras.main);
  for (const a of etat.age === 9 ? [.22, .75, 1.15, 2.0] : [.22, 2.0]) { bb.expandByPoint(ep.clone().applyEuler(B.g.rotation)); bb.expandByPoint(ma.clone().applyEuler(new THREE.Euler(-a, 0, 0)).applyEuler(B.g.rotation)); }
  bb.expandByPoint(new V3()); bb.expandByScalar(.085);
  VUES.bras.c = [0, (bb.min.y + bb.max.y) / 2, (bb.min.z + bb.max.z) / 2]; VUES.bras.w = bb.max.z - bb.min.z; VUES.bras.h = bb.max.y - bb.min.y;
  if (etat.monde === 'bras') cadre('bras');
}
function taille() {
  cadreBras();
  rendu.setPixelRatio(Math.min(window.devicePixelRatio || 1, QUALITES[qualite]));
  rendu.setSize(innerWidth, innerHeight, false);
  mesureZone();
}
function ecran(p) { const v = _p3.copy(p).project(cam); return { x: (v.x + 1) / 2 * innerWidth, y: (1 - v.y) / 2 * innerHeight, devant: v.z < 1 }; }
const rayon = new THREE.Raycaster();
function vise(x, y) { rayon.setFromCamera(new THREE.Vector2(x / innerWidth * 2 - 1, -(y / innerHeight) * 2 + 1), cam); return rayon; }

// ------------------------------------------------------------------ la boucle : elle s'arrête quand plus rien ne bouge
let anims = [], maj = [], tourne = false, dernier = 0, ips = 60, nImg = 0, tIps = 0, lent = 0, eveilJusqua = 0, images = 0;
function anime(d, f, courbe = doux, fixe = false) {
  reveil();
  return new Promise(r => anims.push({ t: 0, d: Math.max(.001, calme && !fixe ? d * .5 : d), f, courbe, fin: r, jeton: etat.jeton }));
}
const attends = s => anime(s, () => {}, doux, true);
function vivant() {                       // faut-il encore dessiner ?
  if (cameraBouge || anims.length || etinc.vivantes > 0 || performance.now() < eveilJusqua) return true;
  if (etat.ecran === 'jeu' && etat.monde === 'tunnel') return true;      // le tunnel avance, même en mouvement réduit
  if (calme || etat.ecran === 'plan') return false;
  return etat.ecran === 'jeu' || etat.ecran === 'accueil';
}
let saute = false, cameraBouge = false;       // tant que la caméra n'est pas arrivée, on dessine (même si une image a été très lente)
function image(t) {
  // personne ne touche et rien d'important ne bouge : une image sur deux suffit au cœur qui bat (la tablette chauffe moins)
  if (!cameraBouge && !anims.length && etat.monde !== 'tunnel' && etinc.vivantes <= 0 && t > eveilJusqua && (saute = !saute)) return;
  const dt = Math.min(.05, (t - dernier) / 1000 || 0); dernier = t; images++;
  for (let i = 1; i < (window.__jeu.vite || 1); i++) avance(dt, t);          // essais automatiques : le temps passe plus vite
  avance(dt, t);
  dessine(dt, t);
}
function avance(dt, t) {
  for (const a of anims) {
    if (a.jeton !== etat.jeton) { a.mort = true; continue; }
    a.t += dt; const k = Math.min(1, a.t / a.d);
    a.f(a.courbe(k), k); if (k >= 1) { a.mort = true; a.fin(); }
  }
  anims = anims.filter(a => !a.mort);
  for (const f of maj) f(dt, t / 1000);
}
function dessine(dt, t) {
  nImg++;
  if (t - tIps > 1500) {
    ips = Math.round(nImg * 1000 / (t - tIps)); nImg = 0; tIps = t;
    lent = ips < 26 && t < eveilJusqua ? lent + 1 : 0;                              // trop lent deux fois de suite : on dessine moins fin
    if (lent >= 2 && qualite < QUALITES.length - 1 && !Q.has('q')) { qualite++; lent = 0; taille(); }
  }
  // caméra
  const k = 1 - Math.exp(-dt * (calme ? 9 : 3.6)), b = vue.b;
  if (vue.auto && !calme && !pointeur.tient) b.az += vue.auto * dt;
  vue.az += (b.az - vue.az) * k; vue.el += (b.el - vue.el) * k; vue.w += (b.w - vue.w) * k; vue.h += (b.h - vue.h) * k; vue.fov += (b.fov - vue.fov) * k;
  vue.c.lerp(b.c, k);
  for (const c of ['x', 'y', 'w', 'h']) vue.zone[c] += (b.zone[c] - vue.zone[c]) * k;
  cameraBouge = Math.abs(b.az - vue.az) + Math.abs(b.w - vue.w) + Math.abs(b.h - vue.h) + vue.c.distanceTo(b.c) + Math.abs(b.zone.y - vue.zone.y) / 500 + Math.abs(b.zone.h - vue.zone.h) / 500 > .002;
  placeCam();
  // étincelles
  if (etinc.vivantes > 0) {
    let n = 0;
    for (let i = 0; i < NB_ET; i++) if (etinc.vie[i] > 0) {
      etinc.vie[i] -= dt; n++;
      for (let j = 0; j < 3; j++) etinc.pos[i * 3 + j] += etinc.vit[i * 3 + j] * dt;
      if (etinc.vie[i] <= 0) etinc.pos[i * 3 + 1] = -999;
      else if (etinc.vie[i] < .4) for (let j = 0; j < 3; j++) etinc.col[i * 3 + j] *= .9;
    }
    etinc.vivantes = n;
    points.geometry.attributes.position.needsUpdate = true; points.geometry.attributes.color.needsUpdate = true;
  }
  rendu.render(scene, cam);
  if (!vivant()) { tourne = false; rendu.setAnimationLoop(null); }
}
function pause() { tourne = false; rendu.setAnimationLoop(null); tais(); if (Son.ctx) Son.ctx.suspend(); }
function reveil(ms = 300) {
  eveilJusqua = Math.max(eveilJusqua, performance.now() + ms);
  if (tourne || document.hidden) return;
  tourne = true; dernier = performance.now(); rendu.setAnimationLoop(image);
}

// ce qui vit tout seul dans le corps : le cœur qui bat, le sous-marin qui flotte, les lueurs
const lueurs = new Map();                  // maille -> force de la lueur
const pulsation = { t: 0, k: 0 };
const smBut = new V3(), smPos = new V3(-.3, .6, .25), _d = new V3();
let smRepos = .9, smAngle = .9, smSuit = null, etat3 = { souffle: 0, idee: 0, mobile: null };
maj.push((dt, t) => {
  if (etat.monde === 'tunnel') return majTunnel(dt, t);
  if (etat.monde === 'bras') {
    if (Math.abs(B.but - B.angle) > .001) poseBras(B.angle + (B.but - B.angle) * (1 - Math.exp(-dt * 5)));
    for (const n of ['biceps', 'triceps']) { const l = lueurs.get(n) || 0, m = B.m[n].material; m.emissive.setRGB(1, .8, .3); m.emissiveIntensity = l ? (calme ? .45 : .3 + .3 * Math.sin(t * 6)) : 0; }
    return;
  }
  // le cœur bat doucement
  if (N.coeur.visible) {
    pulsation.t += dt;
    if (!calme && !pulsation.regle && pulsation.t > 1) { pulsation.t = 0; pulsation.k = .55; }
    pulsation.k = Math.max(0, pulsation.k - dt * 2.6);
    const p = pulsation.k, s = 1 + .1 * (Math.sin(Math.min(1, (1 - p) * 2.2) * Math.PI) * p + .6 * Math.sin(borne((1 - p) * 2.2 - .9, 0, 1) * Math.PI) * p);
    N.coeur.scale.setScalar(s);
  }
  // les poumons
  const g = etat3.souffle;
  for (const n of ['poumon_g', 'poumon_d']) N[n].scale.set(1 + .16 * g, 1 + .1 * g, 1 + .22 * g);
  // les lueurs (l'indice, le cerveau qui s'allume)
  for (const [o, f] of lueurs) if (o.isMesh) { o.material.emissive.setRGB(1, .78, .25); o.material.emissiveIntensity = f * (calme ? .2 : .16 + .14 * Math.sin(t * 6)); }
  if (N.cerveau.visible && etat3.idee > 0) { etat3.idee = Math.max(0, etat3.idee - dt * 1.2); N.cerveau.material.emissive.setRGB(1, .85, .4); N.cerveau.material.emissiveIntensity = etat3.idee * .8; }
  if (anneau.visible) { const s = anneau.userData.r * (calme ? 1.1 : 1.1 + .12 * Math.sin(t * 5)); anneau.scale.set(s, s, 1); }
  // le sous-marin : il rejoint son but en flottant, le nez dans le sens de la marche
  if (smSuit) smBut.copy(smSuit.position).add(_d.set(-.12, .04, .13));
  _d.copy(smBut).sub(smPos);
  const pas = 1 - Math.exp(-dt * 3.2);
  smPos.addScaledVector(_d, pas);
  const vit = _d.length();
  const but = vit > .02 ? Math.atan2(_d.x, _d.z + .0001) : smRepos;
  let da = but - smAngle; da = Math.atan2(Math.sin(da), Math.cos(da)); smAngle += da * (1 - Math.exp(-dt * 5));
  const gr = etat.ecran === 'accueil' ? .15 : borne(vue.b.h * .15, .05, .17); sm.scale.setScalar(sm.scale.x + (gr - sm.scale.x) * pas);
  sm.position.copy(smPos); if (!calme) sm.position.y += Math.sin(t * 1.8) * .006;
  sm.rotation.set(0, smAngle, calme ? 0 : Math.sin(t * 1.3) * .08);
  helice.rotation.z += dt * (calme ? 2 : 6 + vit * 60);
  if (!calme) poussieres.rotation.y = t * .02;
});

// ------------------------------------------------------------------ le doigt, la souris
const pointeur = { tient: false, x: 0, y: 0, x0: 0, y0: 0, bouge: 0, id: null };
const geste = { bas: null, bouge: null, touche: null };
const seuil = () => etat.age === 4 ? 26 : 18;
function branche() {
  // la carte graphique a été reprise par le système (tablette en veille) : on recharge, la progression est gardée
  toile.addEventListener('webglcontextlost', e => { e.preventDefault(); pause(); });
  toile.addEventListener('webglcontextrestored', () => location.reload());
  // Un doigt (ou une paume) resté posé ne bloque rien : le nouveau doigt prend la main.
  // Le tremblement se mesure à la distance du point de départ : un doigt de 4 ans qui hésite reste un toucher.
  toile.addEventListener('pointerdown', e => {
    Son.pret(); reveil(2000);
    pointeur.tient = true; pointeur.id = e.pointerId; pointeur.x = pointeur.x0 = e.clientX; pointeur.y = pointeur.y0 = e.clientY; pointeur.bouge = 0;
    try { toile.setPointerCapture(e.pointerId); } catch (x) {}
    pointeur.pris = geste.bas ? geste.bas(e.clientX, e.clientY) : false;
  });
  toile.addEventListener('pointermove', e => {
    if (!pointeur.tient || e.pointerId !== pointeur.id) return;
    const dx = e.clientX - pointeur.x, dy = e.clientY - pointeur.y;
    pointeur.x = e.clientX; pointeur.y = e.clientY; pointeur.bouge = Math.max(pointeur.bouge, Math.hypot(e.clientX - pointeur.x0, e.clientY - pointeur.y0));
    reveil(1500);
    if (pointeur.pris) { if (geste.bouge) geste.bouge(e.clientX, e.clientY); }
    else if (vue.libre && pointeur.bouge > seuil()) { vue.b.az -= dx * .008; vue.b.el = borne(vue.b.el + dy * .004, -.25, .5); }
  });
  const fin = e => {
    if (!pointeur.tient || e.pointerId !== pointeur.id) return;
    pointeur.tient = false;
    if (e.type === 'pointerup' && !pointeur.pris && pointeur.bouge <= seuil() && geste.touche) geste.touche(pointeur.x0, pointeur.y0);
  };
  toile.addEventListener('pointerup', fin); toile.addEventListener('pointercancel', fin);
  toile.addEventListener('contextmenu', e => e.preventDefault());
  $('son').onclick = () => {
    Son.actif = !Son.actif; $('son').setAttribute('aria-pressed', Son.actif); $('son').setAttribute('aria-label', Son.actif ? 'Couper le son' : 'Remettre le son');
    if (!Son.actif) tais(); else Son.toc();
  };
  $('redire').onclick = () => { if (dernierDit) dire(dernierDit, true); };
  $('versPlan').onclick = () => { Son.toc(); plan(); };
  $('changerAge').onclick = () => { Son.toc(); accueil(); };
  document.querySelectorAll('.age').forEach(b => b.onclick = () => { Son.pret(); Son.toc(); serie(serieDe(+b.dataset.age)); ouvre(plan); });
  for (const [s, n] of [['.plusFacile', -1], ['.plusDifficile', 1]]) document.querySelectorAll(s).forEach(b => { b.onclick = () => { Son.toc(); serie(SERIES[borne(SERIES.indexOf(etat.age) + n, 0, 2)]); plan(); }; });
}

// ------------------------------------------------------------------ l'interface
const etat = { age: 0, mission: -1, etape: -1, jeton: 0, ecran: 'charge', monde: '', erreurs: 0, attendu: null, parmi: null, type: '' };
// la sauvegarde peut être abîmée ou interdite : on ne garde que ce qu'on reconnaît, et la partie continue sans elle
let memoire = {};
function sauve() { try { const s = JSON.parse(localStorage.getItem('voyage-corps') || '{}'); return s && typeof s === 'object' && !Array.isArray(s) ? s : {}; } catch (e) { return memoire; } }
function faites(age) { const f = sauve()[age]; return Array.isArray(f) ? MISSIONS[age].map(m => m.id).filter(id => f.includes(id)) : []; }
function note(age, id) { try { const s = sauve(), f = faites(age); if (!f.includes(id)) f.push(id); s[age] = f; memoire = s; localStorage.setItem('voyage-corps', JSON.stringify(s)); } catch (e) {} }

// la série de l'enfant : deux portes, trois séries ; la seconde ouvre la difficile quand le niveau (joueurs.js) le permet ou que la série 7 est finie
MISSIONS[9] = M9;
const JR = window.Joueurs, SERIES = [4, 7, 9];
const cran = () => { try { return (JR && JR.actif() && JR.difficulte()) || 0; } catch (e) { return 0; } };
const serieDe = p => p === 7 && (cran() >= 8.8 || faites(7).length >= MISSIONS[7].length || (cran() >= 8.2 && faites(9).length)) ? 9 : p;
const serie = a => { etat.age = a; document.body.dataset.age = document.body.dataset.serie = a; };
let faute = false;            // un seul avis par étape : la première erreur, ou la réussite sans erreur ; jamais pour une mission déjà réussie
function avis(juste) {
  if (juste ? faute : faute || !(faute = true)) return;
  if (etat.mission < 0 || faites(etat.age).includes(MISSIONS[etat.age][etat.mission].id)) return;
  try { if (JR && JR.actif()) JR.resultat(juste); } catch (e) {}
}
function faux() { etat.erreurs++; avis(false); }

function montre(nom) {
  etat.ecran = nom; document.body.dataset.ecran = nom;
  for (const id of ['charge', 'accueil', 'plan', 'jeu']) $(id).hidden = id !== nom;
  $('versPlan').hidden = nom !== 'jeu'; $('num').hidden = nom !== 'jeu'; $('redire').hidden = nom !== 'jeu' && !(nom === 'plan' && etat.age === 4);
}
function consigne(txt, img) {
  $('texte').textContent = typo(txt); dernierDit = txt;
  $('image').hidden = !img; if (img) $('image').innerHTML = IMAGES[img] || '';
  $('aide').hidden = true;
  dire(txt);
  mesureZone();
}
function aide(txt) {
  const a = $('aide'); a.hidden = true; void a.offsetWidth; a.textContent = typo(txt); a.hidden = false;
  const ch = $('choix'); a.style.bottom = ch.hidden ? '' : (innerHeight - ch.getBoundingClientRect().top + 10) + 'px';
  dire(txt);
  clearTimeout(aide.t); aide.t = setTimeout(() => { a.hidden = true; }, 9000);
}
function pips(k, n) {
  let h = ''; for (let i = 0; i < n; i++) h += '<i' + (i < k ? ' class="fait"' : '') + '></i>';
  $('num').innerHTML = h + '<b></b>';
}
function compteur(k, n) { const t = n ? ' ' + k + '/' + n : '', b = $('num').querySelector('b'); if (b.textContent.length !== t.length) { b.textContent = t; mesureZone(); } else b.textContent = t; }
async function fondu(f) {
  $('voile').classList.add('vu'); await attends(.32);
  try { await f(); rendu.render(scene, cam); } finally { $('voile').classList.remove('vu'); }
  await attends(.2);
}

// ------------------------------------------------------------------ changer de monde, montrer ce qu'il faut
function poseMonde(nom) {
  etat.monde = nom;
  for (const k in mondes) mondes[k].visible = k === nom;
  scene.background = fonds[nom];
  points.visible = true; anneau.visible = false; etoile.visible = false;
  hemi.intensity = nom === 'tunnel' ? 1.5 : 1.25;
  if (nom === 'corps') { mondes.corps.add(sm); sm.scale.setScalar(.085); vue.libre = true; }
  if (nom === 'bras') { vue.libre = false; }
  if (nom === 'tunnel') { mondes.tunnel.add(sm); sm.scale.setScalar(1.25); vue.libre = false; }
  sm.visible = nom !== 'bras';
}
async function versMonde(nom, vueNom, az) {
  if (etat.monde === nom) { cadre(vueNom, az); return; }
  await fondu(() => { poseMonde(nom); mesureZone(); cadre(vueNom, az, true); placeCam(); });
}
function couches(e) {
  const os = (e.montre || []).includes('os');
  const vus = new Set(os ? ['peau', 'cheveux'] : ['peau', 'cheveux', 'oeil_g', 'oeil_d', 'bouche']);
  for (const c of e.montre || []) for (const n of COUCHES[c]) vus.add(n);
  if (e.langue) vus.add('langue');
  const fant = new Set(e.fantome || []);
  for (const n in N) {
    const o = N[n]; o.visible = vus.has(n);
    if (o.material.isMeshStandardMaterial) {
      const f = fant.has(n);
      if (o.material.transparent !== f) { o.material.transparent = f; o.material.depthWrite = !f; o.material.needsUpdate = true; }
      o.material.opacity = f ? .2 : 1; o.renderOrder = f ? 3 : 0;
    }
  }
  const plein = e.peau ? 1 : 0;
  for (const m of [mat.peau, mat.cheveux]) if (m.depthWrite !== !!plein) { m.depthWrite = !!plein; m.needsUpdate = true; }
  if (mat.peau.uniforms.uPlein.value !== plein) { const d = mat.peau.uniforms.uPlein.value; anime(.5, k => { mat.peau.uniforms.uPlein.value = mat.cheveux.uniforms.uPlein.value = d + (plein - d) * k; }); }
  // devant un squelette, la peau s'efface un peu plus
  mat.peau.uniforms.uMin.value = os ? .06 : .1;
}
function eteins() { for (const [o] of lueurs) if (o.isMesh) o.material.emissiveIntensity = 0; lueurs.clear(); anneau.visible = false; }
function indice(id) {                      // montre où est la cible : elle brille, un anneau l'entoure
  const c = CIBLES[id];
  if (etat.monde === 'bras') { lueurs.set(id, 1); return; }
  for (const o of c.objs) lueurs.set(o, 1);
  const b = new THREE.Box3();
  if (c.objs.length) for (const o of c.objs) b.expandByObject(o); else for (const p of c.pts) b.expandByPoint(p.p);
  b.getCenter(anneau.position); anneau.userData.r = Math.max(.06, b.getSize(_s3).length() * .72); anneau.visible = true;
  reveil();
}
function placeSM(coin) {                   // le sous-marin attend dans un coin de la vue
  const V = vue.b, large = innerWidth > innerHeight; smSuit = null; smRepos = .9 + V.az;
  const x = -V.w * (V.w > .9 ? .4 : large ? .5 : .36) * (coin || 1), z = .14, y = V.w > .9 && V.h < 1 ? V.h * .2 : -V.h * .3;
  smBut.set(V.c.x + x * Math.cos(V.az) + z * Math.sin(V.az), V.c.y + y, z * Math.cos(V.az) - x * Math.sin(V.az));
}

// trouver ce qu'il y a sous le doigt, parmi les cibles de l'étape
function pique(x, y, parmi) {
  const r = vise(x, y);
  let mieux = null, dmin = 1e9;
  const px = innerHeight / (2 * vue.dist * Math.tan(vue.fov * Math.PI / 360));      // pixels par mètre, au niveau du sujet
  for (const id of parmi) {               // d'abord ce qui est à la surface (bouche, nez, oreilles, mains) : un rond autour du repère
    const c = CIBLES[id];
    for (const p of c.pts) if (!p.o) { const e = ecran(p.p), d = Math.hypot(e.x - x, e.y - y) / Math.max(18, (c.rayon || .03) * px); if (d < 1 && d < dmin) { dmin = d; mieux = id; } }
  }
  if (mieux) return mieux;
  dmin = 1e9;
  let autre = null;
  for (const id in CIBLES) for (const o of CIBLES[id].objs) {
    const liste = parmi.includes(id);
    if (!o.visible || (!liste && o.material.transparent)) continue;       // un organe fantôme se traverse
    if (!o.geometry.boundingSphere) o.geometry.computeBoundingSphere();
    const h = r.intersectObject(o, false)[0];
    if (h && h.distance < dmin) { dmin = h.distance; mieux = id; }
  }
  // un vaisseau passe devant le cœur : tout contre le cœur, c'est le cœur que l'enfant vise (le vaisseau se touche partout ailleurs)
  if ((mieux === 'arteres' || mieux === 'veines') && parmi.includes('coeur') && N.coeur.visible)
    for (const p of CIBLES.coeur.pts) { const e = ecran(_a.copy(p.p).applyMatrix4(p.o.matrixWorld)); if (Math.hypot(e.x - x, e.y - y) < 12) return 'coeur'; }
  if (mieux && parmi.includes(mieux)) return mieux;
  autre = mieux; mieux = null;             // un organe visible qui n'est pas dans la question : on le nommera, sauf si la cible est tout contre le doigt
  const tol = autre ? 16 : (etat.age === 4 ? 58 : 34) * Math.max(1, Math.min(innerWidth, innerHeight) / 800);
  dmin = 1e9;
  for (const id of parmi) {
    const c = CIBLES[id];
    for (const p of c.pts) {
      if (p.o && !p.o.visible) continue;
      const e = ecran(p.o ? _a.copy(p.p).applyMatrix4(p.o.matrixWorld) : p.p);
      const d = Math.hypot(e.x - x, e.y - y) - (p.o ? 0 : (c.rayon || .03) * px);
      if (d < tol && d < dmin) { dmin = d; mieux = id; }
    }
  }
  return mieux || autre;
}
function centreDe(id) {
  const c = CIBLES[id], b = new THREE.Box3();
  if (c.objs.length && !c.reperes) { for (const o of c.objs) b.expandByObject(o); return b.getCenter(new V3()); }
  return c.centre.clone();
}
function nomDe(id) { const c = CIBLES[id]; return etat.age === 4 && c.nom4 ? c.nom4 : c.nom; }
function erreur(id, cible, e, n) {
  faux(); Son.oups();
  const c = CIBLES[id], but = CIBLES[cible];
  for (const o of c.objs) { const x0 = o.userData.x0 === undefined ? (o.userData.x0 = o.position.x) : o.userData.x0; anime(.4, k => { o.position.x = x0 + Math.sin(k * Math.PI * 4) * .006 * (1 - k); }); }
  const txt = (e.aides && e.aides[id]) || (etat.age === 4 ? `Ça, ${c.nom4 ? 'c’est' : c.c} ${nomDe(id)}. ${but.ou4 || but.ou}` : `Ça, ${c.c} ${nomDe(id)} : ${c.role}. ${but.ou}`);
  aide(txt);
  if (n >= (etat.age === 4 ? 1 : 2)) indice(cible);
}
// toucher à côté de tout n'est pas une faute, mais au deuxième essai on aide à trouver
function aCote(cible, k) { Son.toc(); if (k % 2) return; const c = CIBLES[cible]; aide(etat.age === 4 ? c.ou4 || c.ou : c.ou); if (k >= 4) indice(cible); }
async function reussite(id, e, txt) {
  eteins(); Son.oui(); $('aide').hidden = true;
  const p = centreDe(id);
  etincelles(22, p, .03, .03);
  smSuit = null; smBut.copy(p).add(_d.set(-.07, .0, .16));
  if (txt) consigne(txt);
}

// ------------------------------------------------------------------ les étapes
function prepare(e) {
  eteins(); etat.erreurs = 0;
  couches(e);
  OBJ.bouchee.visible = OBJ.air.visible = false; etat3.mobile = null;
}
const ETAPES = {
  async touche(e) {
    await versMonde('corps', vueDe(e), e.az); prepare(e); consigne(e.dis, e.image); placeSM();
    const cibles = [].concat(e.cible);
    etat.attendu = cibles; etat.parmi = e.parmi;
    let n = 0, vide = 0;
    const id = await new Promise(fin => {
      geste.touche = (x, y) => {
        const t = pique(x, y, e.parmi); if (!t) return aCote(cibles[0], ++vide);
        if (cibles.includes(t)) { geste.touche = null; fin(t); } else erreur(t, cibles[0], e, ++n);
      };
    });
    etat.attendu = null;
    await reussite(id, e, e.oui);
    if (e.signal) await signal(id);
    await attends(etat.age === 4 ? 2.2 : 1.7);
  },
  async tape(e) {
    await versMonde('corps', vueDe(e), e.az); prepare(e); consigne(e.dis); placeSM();
    etat.attendu = [e.cible]; etat.parmi = [e.cible];
    if (etat.age === 4) indice(e.cible);
    let k = 0, vide = 0; compteur(0, e.n);
    await new Promise(fin => {
      geste.touche = (x, y) => {
        if (pique(x, y, [e.cible]) !== e.cible) return aCote(e.cible, ++vide);
        k++; compteur(k, e.n); eteins();
        const p = centreDe(e.cible);
        if (e.effet === 'bat') { pulsation.t = 0; pulsation.k = 1.25; Son.coeur(); etincelles(8, p, .02, .025, [1, .5, .55]); }
        if (e.effet === 'gonfle') { Son.souffle(); const air = chemins.air; anime(1, q => { etat3.souffle = Math.sin(q * Math.PI); etincelles(1, surChemin(air, air.long * (.3 + .7 * q), _b), .008, .02, [.6, .9, 1], .03); }, t => t); }
        if (e.effet === 'idee') { Son.idee(); etat3.idee = 1; etincelles(26, p, .05, .03, [1, .9, .4], .3); }
        if (k >= e.n) { geste.touche = null; fin(); }
      };
    });
    etat.attendu = null;
    await attends(.9);
    await reussite(e.cible, e, e.oui);
    if (e.effet === 'bat') for (let i = 0; i < 3; i++) { pulsation.t = 0; pulsation.k = 1.1; Son.coeur(); await attends(.85); }
    else await attends(etat.age === 4 ? 2.2 : 1.8);
    compteur(0, 0);
  },
  async trajet(e) {
    await versMonde('corps', vueDe(e), e.az); prepare(e);
    const mobile = e.mobile === 'sousmarin' ? sm : OBJ[e.mobile];
    let ch = chemins[e.chemin || e.suite[0].chemin], s = 0;
    const pos = new V3();
    const pose = () => {
      surChemin(ch, s, pos);
      if (mobile === sm) { smSuit = null; smBut.copy(pos); smBut.z += .1; }
      else if (mobile === OBJ.air) mobile.children.forEach((b, i) => surChemin(ch, s - i * .02, b.position));
      else mobile.position.copy(pos);
    };
    if (mobile !== sm) { mobile.visible = true; smSuit = mobile === OBJ.air ? mobile.children[0] : mobile; smRepos = .9; } else smRepos = 0;
    pose();
    if (mobile === sm) smPos.copy(smBut);
    for (let i = 0; i < e.suite.length; i++) {
      const st = e.suite[i];
      compteur(i, e.suite.length);
      consigne(st.dis);
      etat.attendu = [st.cible]; etat.parmi = e.parmi;
      if (e.guide) indice(st.cible);
      let n = 0, vide = 0;
      await new Promise(fin => {
        geste.touche = (x, y) => {
          const t = pique(x, y, e.parmi); if (!t) return aCote(st.cible, ++vide);
          if (t === st.cible) { geste.touche = null; fin(); } else erreur(t, st.cible, e, ++n);
        };
      });
      etat.attendu = null; eteins(); Son.oui(); $('aide').hidden = true;
      etincelles(14, centreDe(st.cible), .03, .03);
      // le mobile avance jusqu'à la cible
      let s0, s1;
      if (st.chemin) { ch = chemins[st.chemin]; s0 = (st.de || 0) * ch.long; s1 = (st.a === undefined ? 1 : st.a) * ch.long; }
      else {
        s0 = s;
        const arr = REPERES[e.chemin + '_arrets'], cle = st.jusqua || st.cible;
        s1 = arr && arr[cle] !== undefined ? ch.L[arr[cle]] : plusPres(ch, REPERES[cle] ? v3(REPERES[cle]) : CIBLES[cle].centre);
        if (i === e.suite.length - 1 && !st.jusqua && mobile === OBJ.air) s1 = ch.long;
      }
      if (e.mobile === 'bouchee') (i ? Son.gloup() : Son.croc()); else Son.glisse();
      const duree = borne(Math.abs(s1 - s0) * 5, 1.1, 3.4);
      await anime(duree, k => { s = s0 + (s1 - s0) * k; pose(); }, t => t * t * (3 - 2 * t), true);
      if (st.cible === 'poumons' && e.mobile === 'air') { Son.souffle(); await anime(1, q => { etat3.souffle = Math.sin(q * Math.PI); }, t => t, true); }
      compteur(i + 1, e.suite.length);
      await attends(.4);
    }
    Son.oui(); consigne(e.oui);
    await attends(etat.age === 4 ? 2.4 : 1.9);
    if (mobile !== sm) mobile.visible = false;
    smSuit = null; compteur(0, 0);
  },
  async choix(e) {
    const m = e.monde || 'corps';
    if (m === 'corps') { await versMonde('corps', vueDe(e), e.az); prepare(e); placeSM(); }
    etat.attendu = null;
    const c = $('choix'); c.innerHTML = ''; c.hidden = false; document.body.classList.add('choix');
    consigne(e.q);
    await new Promise(fin => {
      e.options.forEach(o => {
        const b = document.createElement('button'); b.type = 'button'; b.className = 'option'; b.textContent = typo(o.t); if (o.ok) b.dataset.ok = 1;
        b.onclick = () => {
          Son.pret(); reveil();
          if (o.ok) { b.classList.add('oui'); c.querySelectorAll('.option').forEach(x => { x.onclick = null; }); fin(); }
          else { faux(); b.classList.remove('non'); void b.offsetWidth; b.classList.add('non'); Son.oups(); aide(o.aide); }
        };
        c.appendChild(b);
      });
      mesureZone();
    });
    Son.oui(); $('aide').hidden = true; consigne(e.oui);
    await attends(1.9);
    c.hidden = true; document.body.classList.remove('choix'); mesureZone();
  },
  // ---- la série difficile : mesurer, régler, enchaîner les causes
  async compte(e) {
    await lieu(e); pulsation.regle = true;
    const n = MESURES.tirage(), c = panneau(); etat.bon = [n];
    consigne(e.dis);
    for (;;) {
      await bouton(c, 'Départ');
      c.innerHTML = '<p class="chrono"><b></b><i></i></p>'; mesureZone();
      let k = 0;
      await anime(e.duree, (_, q) => {                  // les n battements sont répartis entre 0,3 s et la fin
        c.querySelector('b').textContent = Math.ceil(e.duree * (1 - q)) + ' s'; c.querySelector('i').style.transform = 'scaleX(' + (1 - q) + ')';
        if (k < n && q * e.duree >= .3 + k * (e.duree - .6) / n) { k++; pulsation.t = 0; pulsation.k = 1.25; Son.coeur(); etincelles(6, centreDe('coeur'), .02, .025, [1, .5, .55]); }
      }, t => t, true);
      consigne(e.combien);
      const v = await curseur(c, { nom: 'Battements', unite: '', min: 5, max: 40, pas: 1, val: 10, bouton: 'Vérifier' });
      if (Math.abs(v - n) <= 1) break;
      faux(); Son.oups(); c.innerHTML = ''; aide(v < n ? e.moins : e.plus);
    }
    pulsation.regle = false; ferme(); Son.oui(); $('aide').hidden = true; avis(true); faute = false;
    await attends(.3);
    await ETAPES.choix({ ...e, ...MESURES.minute(n) });
  },
  async regle(e) {
    await lieu(e); etat.bon = e.bon;
    let t = 0, v = e.val; const jeton = etat.jeton, vivant = () => jeton === etat.jeton && !$('choix').hidden;
    if (e.effet === 'bat' || e.effet === 'gonfle') {     // le cœur, les poumons suivent le curseur
      pulsation.regle = e.effet === 'bat';
      const suit = dt => {
        if (!vivant()) { maj.splice(maj.indexOf(suit), 1); pulsation.regle = false; etat3.souffle = 0; return; }
        t += dt * v / 60; if (calme) return;
        if (e.effet === 'gonfle') etat3.souffle = .5 - .5 * Math.cos(t * 2 * Math.PI); else if (t >= 1) { t %= 1; pulsation.t = 0; pulsation.k = 1; Son.coeur(); }
      };
      maj.push(suit);
    }
    if (e.effet === 'levier') { charge2(); B.but = .75; }
    const c = panneau(); consigne(e.dis);
    for (;;) {
      v = await curseur(c, { ...e, val: v }, x => { v = x; });
      const d = e.juge(v);
      if (e.effet === 'levier') { Son.muscle(); B.but = d < 0 ? .22 : d ? 2.0 : 1.15; reveil(900); }
      if (!d) break;
      faux(); Son.oups(); aide((d < 0 ? e.moins : e.plus)(v));
      if (e.effet === 'levier') { await attends(1.6); B.but = .75; }
    }
    Son.oui(); $('aide').hidden = true; consigne(e.oui); c.innerHTML = '';
    if (e.effet === 'repas') { const ch = chemins.digestion, a = REPERES.digestion_arrets, s0 = ch.L[a.estomac], s1 = ch.L[a.gros] || ch.long; OBJ.bouchee.visible = true; await anime(3.2, k => surChemin(ch, s0 + (s1 - s0) * k, OBJ.bouchee.position), doux, true); OBJ.bouchee.visible = false; }
    await attends(2.6); ferme();
    if (e.effet === 'levier') { B.poids.visible = false; B.but = .25; }
  },
  async ordre(e) {
    await lieu(e);
    const c = panneau('cartes'), n = e.cartes.length; let k = 0;
    consigne(e.q); compteur(0, n);
    const rang = e.cartes.map((_, i) => i); do rang.sort(() => Math.random() - .5); while (rang.every((r, i) => r === i));
    await new Promise(fin => {
      for (const i of rang) {
        const b = document.createElement('button'); b.type = 'button'; b.className = 'option carte'; b.dataset.rang = i; b.innerHTML = '<i></i><span></span>'; b.lastChild.textContent = typo(e.cartes[i].t);
        b.onclick = () => {
          reveil(); if (i < k) return;
          if (i !== k) { faux(); Son.oups(); b.classList.remove('non'); void b.offsetWidth; b.classList.add('non'); aide(e.cartes[k].aide); return; }
          k++; Son.toc(); b.classList.remove('non'); b.classList.add('oui'); b.firstChild.textContent = k; $('aide').hidden = true; compteur(k, n); eteins();
          const o = e.cartes[i].brille; if (o && etat.monde === 'corps') { indice(o); etincelles(14, centreDe(o), .03, .03); }
          if (k === n) fin();
        };
        c.appendChild(b);
      }
      mesureZone();
    });
    await attends(.9); Son.oui(); consigne(e.oui); await attends(3); eteins(); compteur(0, 0); ferme();
  },
  async reaction(e) {
    await lieu(e); const c = panneau(), temps = [];
    consigne(e.dis); compteur(0, e.essais);
    c.innerHTML = '<button type="button" id="feu" aria-label="Le rond à toucher quand il devient vert"></button>';
    const f = $('feu'); mesureZone();
    await bouton(c, 'Départ', f);
    while (temps.length < e.essais) {
      f.className = 'attend'; f.textContent = 'Attends…';
      const jeton = etat.jeton, ms = await new Promise(fin => {
        let t0 = 0; const h = setTimeout(() => { if (jeton !== etat.jeton) return; f.className = 'vert'; f.textContent = 'Touche !'; t0 = performance.now(); }, 1200 + Math.random() * 1800);
        f.onpointerdown = () => { clearTimeout(h); f.onpointerdown = null; fin(t0 ? performance.now() - t0 : 0); };
      });
      if (!ms) { Son.oups(); aide(e.tot); f.className = ''; f.textContent = 'Trop tôt'; await attends(1.4); continue; }
      const s = Math.max(1, Math.round(ms / 10)); if (s > 300) { f.className = ''; f.textContent = 'On recommence'; await attends(1.2); continue; }      // distrait plus de trois secondes : l'essai ne compte pas
      temps.push(s); Son.toc(); $('aide').hidden = true; etat3.idee = 1; compteur(temps.length, e.essais);
      f.className = ''; f.textContent = String(s / 100).replace('.', ',') + ' s'; await attends(1.3);
    }
    ferme(); compteur(0, 0); await ETAPES.choix({ ...e, ...MESURES.moyenne(temps) });
  },
  async bras(e) {
    await versMonde('bras', 'bras'); eteins(); etat.erreurs = 0; B.but = .25;
    for (let i = 0; i < e.suite.length; i++) {
      const st = e.suite[i];
      compteur(i, e.suite.length); consigne(st.dis);
      etat.attendu = [st.cible]; etat.parmi = ['biceps', 'triceps'];
      if (e.guide) indice(st.cible);
      let n = 0, vide = 0;
      await new Promise(fin => {
        geste.touche = (x, y) => {
          const t = piqueBras(x, y); if (!t) return aCote(st.cible, ++vide);
          if (t === st.cible) { geste.touche = null; fin(); return; }
          faux(); Son.oups(); n++;
          aide(etat.age === 4 ? 'Ça, c’est l’autre muscle. Touche celui qui brille !' : `Ça, c’est ${CIBLES[t].nom} : ${CIBLES[t].role}. ${CIBLES[st.cible].ou}`);
          if (n >= 2 || etat.age === 4) indice(st.cible);
        };
      });
      etat.attendu = null; eteins(); $('aide').hidden = true; Son.muscle();
      B.but = st.cible === 'biceps' ? 2.0 : .22;
      await attends(1.1); Son.oui();
      etincelles(14, milieuMuscle(st.cible), .04, .03);
      compteur(i + 1, e.suite.length);
      await attends(.7);
    }
    consigne(e.oui); await attends(etat.age === 4 ? 2.4 : 1.8); compteur(0, 0);
  },
  async tunnel(e) {
    await fondu(() => { poseMonde('tunnel'); mesureZone(); cadre('tunnel', 0, true); prepareTunnel(e); });
    consigne(e.dis); compteur(0, e.n);
    etat.attendu = [e.mode];
    await new Promise(fin => { T.fin = fin; T.actif = true; if (e.mode === 'microbes') for (let i = 0; i < (etat.age === 4 ? 2 : 3); i++) lacheMicrobe(); });
    etat.attendu = null; geste.bas = geste.bouge = geste.touche = null;
    Son.bravo(); $('aide').hidden = true; consigne(e.oui);
    T.vBut = 14; await attends(2);
    compteur(0, 0);
  }
};
function piqueBras(x, y) {
  const r = vise(x, y); let mieux = null, dmin = 1e9;
  for (const n of ['biceps', 'triceps']) { const h = r.intersectObject(B.m[n], false)[0]; if (h && h.distance < dmin) { dmin = h.distance; mieux = n; } }
  if (mieux) return mieux;
  for (const n of ['biceps', 'triceps']) { const p = milieuMuscle(n), e = ecran(p), d = Math.hypot(e.x - x, e.y - y); if (d < 60 && d < dmin) { dmin = d; mieux = n; } }
  return mieux;
}
function milieuMuscle(n) { const m = B.m[n]; return new V3(0, 0, .5).applyMatrix4(m.matrixWorld); }
function prepareTunnel(e) {
  T.etape = e; T.mode = e.mode; T.compte = 0; T.lances = 0; T.prochain = 1.2; T.sansCo2 = 2; T.dernier = null; T.secousse = 0; T.actif = false; T.ratees = 0; T.pilote = 0;
  for (const it of T.items) { it.libre = true; it.m.visible = false; }
  for (const m of T.microbes) { m.libre = true; m.mange = false; m.m.visible = false; }
  for (const l of T.leurres) l.m.visible = false;
  T.blanc.visible = false;
  const versPlan = (x, y) => {             // le doigt, ramené dans le plan du sous-marin
    const r = vise(x, y).ray, k = (zT(T.QSM) - r.origin.z) / r.direction.z;
    let px = r.origin.x + r.direction.x * k, py = r.origin.y + r.direction.y * k;
    const d = Math.hypot(px, py); if (d > 1.75) { px *= 1.75 / d; py *= 1.75 / d; }
    T.cible.set(px, py);
  };
  if (e.mode === 'bulles') {
    T.vBut = etat.age === 4 ? 7 : e.vite ? 15 : 11; T.cible.set(0, -.3); T.pos.set(0, -.3);
    geste.bas = (x, y) => { versPlan(x, y); return true; };
    geste.bouge = versPlan; geste.touche = null;
  } else {
    T.vBut = 2.4; T.cible.set(-1.45, -1.0); T.pos.set(-1.45, -1.0);
    T.blanc.visible = true; T.pb.set(-.5, -1.0, zT(T.QSM + 1)); T.blanc.position.copy(T.pb);
    T.leurres.forEach((l, i) => { l.m.visible = true; l.x = -1.8 + i * 1.25; l.y = [-.2, .85, .1, 1.0][i]; l.q = T.QSM + 4.5 + (i % 2); l.vx = (i % 2 ? -1 : 1) * hasard(.12, .22) * (etat.age === 4 ? .5 : 1); });
    geste.bas = geste.bouge = null;
    geste.touche = (x, y) => {
      let mieux = null, dmin = 60;
      for (const o of [...T.microbes, ...T.leurres]) {
        if (!o.m.visible || o.libre || o.mange) continue;
        const p = ecran(o.m.position), d = Math.hypot(p.x - x, p.y - y) - (o.type === 'microbe' ? 12 : 0);
        if (d < dmin) { dmin = d; mieux = o; }
      }
      if (!mieux) return void Son.toc();
      if (mieux.type === 'rouge') { faux(); Son.oups(); mieux.secoue = .5; aide(e.aideRouge); return; }
      mieux.mange = true; T.pb.copy(mieux.m.position); T.miam = .6; Son.gloup(); T.compte++; compteur(T.compte, e.n);
      etincelles(12, mieux.m.position, .3, .14, [.9, .85, 1], 1);
      if (T.compte >= e.n) { T.actif = false; const f = T.fin; attends(.5).then(f); }
    };
  }
}
// un message file de l'organe des sens jusqu'au cerveau
// les panneaux de la série difficile, posés en bas de l'écran à la place des choix
async function lieu(e) {
  if (e.monde === 'bras') { cadreBras(); await versMonde('bras', 'bras'); eteins(); etat.erreurs = 0; }
  else if (e.monde === 'tunnel') { if (etat.monde !== 'tunnel') await fondu(() => { poseMonde('tunnel'); mesureZone(); cadre('tunnel', 0, true); prepareTunnel({ mode: 'microbes' }); geste.touche = null; for (const l of T.leurres) l.m.visible = false; }); etat.erreurs = 0; }
  else { await versMonde('corps', vueDe(e), e.az); prepare(e); placeSM(); }
  etat.attendu = null;
}
function panneau(classe = '') { const c = $('choix'); c.innerHTML = ''; c.className = 'panneau ' + classe; c.hidden = false; document.body.classList.add('choix'); return c; }
function ferme() { const c = $('choix'); c.hidden = true; c.className = ''; c.innerHTML = ''; document.body.classList.remove('choix'); mesureZone(); }
// attend un toucher : sur un nouveau bouton, ou sur celui qu'on donne
function bouton(c, texte, b) {
  if (!b) { b = document.createElement('button'); b.type = 'button'; b.className = 'gros'; b.id = 'valide'; c.innerHTML = ''; c.appendChild(b); mesureZone(); }
  b.textContent = texte; return new Promise(fin => { b.onclick = () => { b.onclick = null; Son.pret(); reveil(); fin(); }; });
}
function curseur(c, o, suit = () => {}) {
  c.innerHTML = `<div class="curseur"><label for="reglage">${typo(o.nom)}</label><output for="reglage"></output><button type="button" class="cran" id="moins" aria-label="Un peu moins">−</button><input type="range" id="reglage" min="${o.min}" max="${o.max}" step="${o.pas}" value="${o.val}"><button type="button" class="cran" id="plus" aria-label="Un peu plus">+</button></div><button type="button" class="gros" id="valide">${o.bouton}</button>`;
  const r = $('reglage'), m = () => { c.querySelector('output').textContent = r.value + o.unite.replace(' ', '\u00a0'); suit(+r.value); };
  r.oninput = () => { $('aide').hidden = true; m(); }; m();
  for (const [id, s] of [['moins', -1], ['plus', 1]]) $(id).onclick = () => { Son.toc(); r.value = +r.value + s * o.pas; r.oninput(); };
  mesureZone();
  return new Promise(fin => { $('valide').onclick = () => { reveil(); fin(+r.value); }; });
}
function charge2() {                       // le poids dans la main
  if (!B.poids) {
    B.poids = new THREE.Mesh(new THREE.CylinderGeometry(.028, .034, .05, 24), new THREE.MeshStandardMaterial({ color: 0xffb52e, roughness: .4, metalness: .3 }));
    B.pivot.add(B.poids); B.poids.position.copy(v3(REPERES.bras.main));
  }
  B.poids.visible = true;
}
async function signal(id) {
  const d = centreDe(id), a = CIBLES.cerveau.centre;
  N.cerveau.visible = true;
  const u = mat.peau.uniforms.uPlein, u2 = mat.cheveux.uniforms.uPlein;
  await anime(.4, k => { u.value = u2.value = 1 - k * .85; });
  etoile.visible = true; etoile.scale.setScalar(.07); Son.glisse();
  await anime(.9, k => { etoile.position.copy(d).lerp(a, k); etoile.position.z += .05 * Math.sin(k * Math.PI); }, doux, true);
  etoile.visible = false; etat3.idee = 1; Son.idee(); etincelles(16, a, .04, .03, [1, .9, .4]);
  await attends(.9);
  await anime(.35, k => { u.value = u2.value = .15 + .85 * k; });
  N.cerveau.visible = false;
}

// ------------------------------------------------------------------ les écrans
function nettoie() {
  etat.jeton++; anims = []; geste.bas = geste.bouge = geste.touche = null; etat.attendu = null; T.actif = false; T.fin = null;
  eteins(); clearTimeout(aide.t); tais();
  $('aide').hidden = true; $('choix').hidden = true; $('fait').hidden = true; document.body.classList.remove('choix');
  $('voile').classList.remove('vu'); $('choix').className = ''; $('choix').innerHTML = ''; faute = false; pulsation.regle = false; if (B.poids) B.poids.visible = false;
  etat3.souffle = 0; etat3.idee = 0; smSuit = null; B.but = .25;
  if (OBJ.bouchee) OBJ.bouchee.visible = OBJ.air.visible = false;
  mat.peau.uniforms.uPlein.value = mat.cheveux.uniforms.uPlein.value = 0; mat.peau.depthWrite = mat.cheveux.depthWrite = false;
}
function accueil() {
  nettoie(); etat.age = 0; montre('accueil');
  document.querySelector('.age[data-age="7"] span').textContent = serieDe(7) === 9 ? 'Mesures, causes et conséquences' : 'Sang, air, digestion, os, sens, défenses';
  poseMonde('corps'); couches({ montre: ['organes'] });
  mesureZone(); cadre('accueil', .35, true); vue.auto = 0;
  smRepos = 1.1; smBut.set(innerWidth > innerHeight ? -.27 : -.15, innerWidth > innerHeight ? .93 : 1.06, .2); smPos.copy(smBut);
  reveil();
}
function plan() {
  nettoie(); montre('plan');
  const M = MISSIONS[etat.age], f = faites(etat.age);
  const suivante = M.findIndex(m => !f.includes(m.id));
  $('plan').querySelector('h2').textContent = suivante < 0 ? typo('Tout le voyage est fait, bravo !') : 'La carte du voyage';
  const boite = $('missions'); boite.innerHTML = '';
  M.forEach((m, i) => {
    const b = document.createElement('button'); b.type = 'button';
    const faite = f.includes(m.id), ouverte = true;
    b.className = 'mission' + (faite ? ' faite' : '') + (i === suivante ? ' suivante' : '');
    b.disabled = !ouverte;
    b.innerHTML = `<small>${i + 1}</small><img alt="" src="${IMG[m.vignette] || ''}"><b>${m.titre}</b>`;
    b.setAttribute('aria-label', `Mission ${i + 1} : ${m.titre}` + (faite ? ', réussie' : ouverte ? '' : ', pas encore ouverte'));
    b.onclick = () => { Son.pret(); Son.toc(); joue(i); };
    boite.appendChild(b);
  });
  document.querySelectorAll('.plusFacile').forEach(b => { b.hidden = etat.age === 4; }); document.querySelectorAll('.plusDifficile').forEach(b => { b.hidden = etat.age === 9; });
  if (etat.monde !== 'corps') poseMonde('corps');
  couches({ montre: ['organes'] }); cadre('corps', 0, true);
  dernierDit = suivante < 0 ? 'Tout le voyage est fait, bravo ! Choisis une mission pour rejouer.' : 'Touche la mission qui bouge.'; dire(dernierDit);
  reveil();
}
async function joue(i) {
  nettoie();
  const M = MISSIONS[etat.age][i];
  etat.mission = i; montre('jeu'); mesureZone();
  if (!etat.monde) { poseMonde('corps'); couches({ montre: ['organes'] }); cadre('corps', 0, true); }
  let erreurs = 0;
  for (let k = 0; k < M.etapes.length; k++) {
    const e = M.etapes[k];
    etat.etape = k; etat.type = e.t; pips(k, M.etapes.length); faute = false;
    await ETAPES[e.t](e);
    if (!['tape', 'tunnel'].includes(e.t)) avis(true);
    erreurs += etat.erreurs;
    pips(k + 1, M.etapes.length);
  }
  // le fait à retenir, et la récompense (une seule fois par mission)
  etat.type = 'fait';
  if (etat.monde !== 'corps') await versMonde('corps', 'haut');
  couches({ montre: ['organes'] }); placeSM();
  $('texte').textContent = typo('Mission réussie !'); $('image').hidden = true;
  $('faitTxt').textContent = typo(M.fait); dernierDit = M.fait;
  note(etat.age, M.id);
  let adresse = '';
  try { if (window.Paquet) adresse = window.Paquet.donner(etat.age === 4 ? '4' : '7', 'corps3d-' + etat.age + '-' + M.id) || ''; } catch (x) {}
  const p = $('paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
  $('fait').hidden = false; Son.bravo(); dire('Mission réussie ! ' + M.fait + (adresse ? ' Tu gagnes un paquet de cartes !' : '') + ' Touche le bouton pour continuer le voyage.');
  mesureZone(); cadre('haut');
  etincelles(40, new V3(0, .9, .2), .25, .035);
  $('suite').onclick = () => { Son.toc(); plan(); };
}

// ------------------------------------------------------------------ les petites images de la carte (rendues une fois)
const IMG = {};
async function vignettes() {
  const sc = new THREE.Scene(), c2 = new THREE.PerspectiveCamera(24, 1, .01, 50);
  sc.add(new THREE.HemisphereLight(0xffffff, 0x8a80b0, 1.5)); const l = new THREE.DirectionalLight(0xffffff, 2); l.position.set(2, 3, 5); sc.add(l);
  poseBras(1.5);
  const brasV = new THREE.Group(); brasV.rotation.x = -Math.PI / 2 + .55; for (const n of ['humerus', 'biceps', 'triceps']) brasV.add(B.m[n].clone()); brasV.add(B.pivot.clone(true));
  brasV.traverse(o => { if (/^peau/.test(o.name)) o.visible = false; });
  poseBras(.25);
  const quoi = {
    coeur: [N.coeur], poumons: [N.poumon_g, N.poumon_d, N.trachee], pomme: [OBJ.pomme], cerveau: [N.cerveau], crane: [N.os_crane], cotes: [N.os_cotes],
    estomac: [N.estomac, N.grele, N.gros], globule: [OBJ.globule_rouge], blanc: [OBJ.globule_blanc], oeil: [N.oeil_g], sousmarin: [sm], muscle: [brasV]
  };
  const angles = { globule: [.5, .9], sousmarin: [-.7, .3], muscle: [-1.3, .15], oeil: [.25, .1], crane: [.5, .1], cerveau: [.6, .25], pomme: [.4, .25] };
  let faits = 0; const k2 = document.createElement('canvas'); k2.width = k2.height = 160; const x2 = k2.getContext('2d');
  for (const k in quoi) {
    await repos();                                    // une à la fois : le doigt reste servi
    auRepos();
    const g = new THREE.Group();
    for (const o of quoi[k]) { const c = o.clone(true); c.visible = true; c.traverse(x => { x.visible = x.name ? !/^peau/.test(x.name) : true; }); if (o === sm) { c.position.set(0, 0, 0); c.rotation.set(0, 0, 0); c.scale.setScalar(1); } g.add(c); }
    sc.add(g);
    const b = new THREE.Box3().setFromObject(g), ctr = b.getCenter(new V3()), r = b.getSize(new V3()).length() / 2;
    const [az, el] = angles[k] || [.3, .12], d = r / Math.sin(12 * Math.PI / 180) * .9;
    c2.position.set(ctr.x + d * Math.sin(az) * Math.cos(el), ctr.y + d * Math.sin(el), ctr.z + d * Math.cos(az) * Math.cos(el)); c2.lookAt(ctr);
    c2.near = d / 20; c2.far = d * 3; c2.updateProjectionMatrix();
    // dans un coin de la toile, sans changer sa taille : le doigt n'attend pas ; puis on remet le corps avant qu'elle ne se montre
    const pr = rendu.getPixelRatio(), T = 160 / pr;
    rendu.setViewport(0, 0, T, T); rendu.setScissor(0, 0, T, T); rendu.setScissorTest(true); rendu.setClearColor(0x000000, 0); rendu.clear(); rendu.render(sc, c2);
    x2.clearRect(0, 0, 160, 160); x2.drawImage(toile, 0, toile.height - 160, 160, 160, 0, 0, 160, 160); IMG[k] = k2.toDataURL('image/png');
    rendu.setScissorTest(false); rendu.setViewport(0, 0, innerWidth, innerHeight); if (etat.ecran === 'accueil') rendu.render(scene, cam);
    sc.remove(g); jauge(.8 + ++faits / Object.keys(quoi).length * .2);
  }
}

// ------------------------------------------------------------------ pour les essais (outils/LISEZMOI.md)
window.__jeu = {
  vite: 1,
  etat, vue, T, B,
  get ips() { return ips; }, get images() { return images; }, get tourne() { return tourne; }, get qualite() { return qualite; },
  mesure() { rendu.info.autoReset = true; rendu.render(scene, cam); return { appels: rendu.info.render.calls, triangles: rendu.info.render.triangles }; },
  nomme(x, y) { return pique(x, y, etat.parmi || []); }, ouRepere(id) { return ecran(CIBLES[id].centre); },
  // la largeur de la zone qui répond autour d'un point (diamètre du disque de même surface, en pixels)
  largeur(id, x, y) {
    const parmi = etat.parmi || [id]; let n = 0;
    for (let i = -7; i <= 7; i++) for (let j = -7; j <= 7; j++) if ((etat.monde === 'bras' ? piqueBras(x + i * 8, y + j * 8) : pique(x + i * 8, y + j * 8, parmi)) === id) n++;
    return Math.round(2 * Math.sqrt(n * 64 / Math.PI));
  },
  // où toucher pour viser une cible (un point de sa surface que rien ne cache parmi les cibles de l'étape)
  ou(id) {
    if (etat.monde === 'bras') { const e = ecran(milieuMuscle(id)); return piqueBras(e.x, e.y) === id ? { x: e.x, y: e.y } : null; }
    const c = CIBLES[id], parmi = etat.parmi || [id];
    let mieux = null, dm = 1e9; const cx = ecran(centreDe(id));
    for (const p of c.pts) {
      if (p.o && !p.o.visible) continue;
      const e = ecran(p.o ? _a.copy(p.p).applyMatrix4(p.o.matrixWorld) : p.p);
      if (e.x < 8 || e.y < 8 || e.x > innerWidth - 8 || e.y > innerHeight - 8) continue;
      const el = document.elementFromPoint(e.x, e.y); if (el !== toile) continue;
      if (pique(e.x, e.y, parmi) !== id) continue;
      // franchement dedans plutôt que sur le bord (un vrai doigt ne vise pas au pixel)
      const bord = [[7, 0], [-7, 0], [0, 7], [0, -7]].filter(([i, j]) => pique(e.x + i, e.y + j, parmi) !== id).length;
      const d = Math.hypot(e.x - cx.x, e.y - cx.y) + bord * 1000; if (d < dm) { dm = d; mieux = { x: e.x, y: e.y }; }
    }
    return mieux;
  },
  tunnel() {
    const f = o => { const e = ecran(o.m.position); return { type: o.type, x: e.x, y: e.y, q: o.q, lx: o.x, ly: o.y }; };
    return { mode: T.mode, compte: T.compte, sm: ecran(sm.position), pos: { x: T.pos.x, y: T.pos.y },
      items: T.items.filter(i => !i.libre && !i.pris).map(f), microbes: T.microbes.filter(m => !m.libre && !m.mange && m.s > .8).map(f), leurres: T.leurres.filter(l => l.m.visible).map(f) };
  },
  // le point de l'écran qui amène le sous-marin en (x, y) dans le tunnel
  versEcran(x, y) { return ecran(new V3(x, y, zT(T.QSM))); }
};

demarre().catch(e => rate(e, () => location.reload()));
