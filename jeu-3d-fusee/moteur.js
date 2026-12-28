// Mission fusée — le moteur : le rendu three.js, la caméra, les animations, les particules, les sons, la voix.
// Rien ici ne connaît les missions ; monde.js bâtit les lieux, jeu.js raconte l'histoire.
import * as THREE from '../jeu-3d-chateau/lib/three-gltf.min.js';

export { THREE };
export const $ = id => document.getElementById(id);
export const Q = new URLSearchParams(location.search);
export const calme = matchMedia('(prefers-reduced-motion: reduce)').matches;
export const V3 = THREE.Vector3;
export const borne = (x, a, b) => Math.max(a, Math.min(b, x));
export const doux = t => { t = borne(t, 0, 1); return t * t * (3 - 2 * t); };
export const mel = (a, b, t) => a + (b - a) * t;
export const hasard = (a, b) => a + Math.random() * (b - a);

// ------------------------------------------------------------------ l'état partagé et l'arrêt propre d'une mission
export const E = { jeton: 0, age: 4, t: 0, dt: 0, ips: 60, qualite: 0, pause: false, eco: 1, dessins: 0 };
export class Stop extends Error {}
const attentes = new Set();
let anims = [], suivis = [];
/** Une promesse que l'arrêt de la mission fait échouer (avec Stop), pour que son récit s'interrompe tout seul. */
export function promesse(f) {
  const p = new Promise((ok, non) => { attentes.add(non); f(v => { attentes.delete(non); ok(v); }); });
  p.catch(() => {});                           // une mission interrompue n'est pas une erreur
  return p;
}
export function arrete() {
  E.jeton++;
  for (const non of attentes) non(new Stop());
  attentes.clear();
  for (const a of anims) a.non(new Stop());
  anims = []; suivis = [];
}
/** Anime pendant `duree` secondes : f(k) reçoit l'avancement adouci de 0 à 1. */
const VITE = +Q.get('vite') || 1;           // pour les essais : le récit va plus vite (pas la physique)
export function anime(duree, f, courbe = doux, ferme = false) {
  if (calme && !ferme) duree = Math.min(duree, .2);
  duree /= VITE;
  const p = new Promise((ok, non) => anims.push({ t: 0, d: Math.max(duree, .001), f, courbe, ok, non }));
  p.catch(() => {});
  return p;
}
export const attends = s => anime(s, null, null, true);
/** f(dt) est appelée à chaque image jusqu'à la fin de la mission (ou jusqu'à ce qu'elle rende false). */
export function chaque(f) { const s = { f }; suivis.push(s); return () => { suivis = suivis.filter(x => x !== s); }; }

// ------------------------------------------------------------------ sons et voix
for (const e of ['pointerdown', 'keydown', 'touchend']) addEventListener(e, () => { Son.geste = true; }, { capture: true, passive: true });
export const Son = {
  ctx: null, actif: true, grondement: null, geste: false,
  pret() {
    if (!this.geste) return null;                  // pas de son avant le premier geste : le navigateur le refuserait
    if (!this.ctx) { try { this.ctx = new (window.AudioContext || window.webkitAudioContext)(); } catch (e) { return null; } }
    if (this.ctx.state === 'suspended' && !E.pause) this.ctx.resume();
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
  tampon(d) {
    const c = this.ctx, n = Math.floor(c.sampleRate * d), b = c.createBuffer(1, n, c.sampleRate), x = b.getChannelData(0);
    for (let i = 0; i < n; i++) x[i] = Math.random() * 2 - 1;
    return b;
  },
  bruit(d = .12, freq = 2400, vol = .1, type = 'bandpass') {
    if (!this.actif) return;
    const c = this.pret(); if (!c) return;
    const s = c.createBufferSource(), fl = c.createBiquadFilter(), g = c.createGain(), t = c.currentTime;
    s.buffer = this.tampon(d); fl.type = type; fl.frequency.value = freq; fl.Q.value = .8;
    g.gain.setValueAtTime(vol, t); g.gain.exponentialRampToValueAtTime(.0008, t + d);
    s.connect(fl).connect(g).connect(c.destination); s.start();
  },
  /** Le grondement des moteurs : force de 0 à 1 (0 l'éteint). `sourd` : entendu de l'intérieur, à travers la coque. */
  moteur(force, sourd = false) {
    if (!this.actif) force = 0;
    const c = force > 0 ? this.pret() : this.ctx; if (!c) return;
    if (!this.grondement) {
      if (force <= 0) return;
      const s = c.createBufferSource(), fl = c.createBiquadFilter(), g = c.createGain();
      s.buffer = this.tampon(2); s.loop = true; fl.type = 'lowpass'; g.gain.value = 0;
      s.connect(fl).connect(g).connect(c.destination); s.start();
      this.grondement = { fl, g };
    }
    const t = c.currentTime;
    this.grondement.fl.frequency.setTargetAtTime(sourd ? 110 : 160 + force * 520, t, .15);
    this.grondement.g.gain.setTargetAtTime(force * (sourd ? .5 : .38), t, .12);
  },
  prise() { this.note(520, .08, 'triangle', .12, 0, 760); },
  clac() { this.bruit(.06, 1500, .22); this.note(196, .1, 'triangle', .2); this.note(784, .25, 'sine', .12, .03); this.note(1175, .3, 'sine', .08, .08); },
  oups() { this.note(300, .22, 'sine', .12, 0, 220); },
  oui() { [523, 659, 784].forEach((f, i) => this.note(f, .22, 'triangle', .13, i * .09)); },
  bravo() { [523, 659, 784, 1047, 1319].forEach((f, i) => this.note(f, .34, 'triangle', .14, i * .11)); },
  bip(aigu) { this.note(aigu ? 1320 : 880, aigu ? .5 : .12, 'square', .07); },
  jet() { this.bruit(.16, 5200, .08, 'highpass'); },
  toc() { this.note(660, .07, 'sine', .08); },
  pop() { this.note(420, .12, 'sine', .14, 0, 900); },
  sourd() { this.note(70, .5, 'sine', .3, 0, 38); this.bruit(.25, 300, .2, 'lowpass'); }
};
let dernierDit = '';
export function dire(t, garde = true, muet = false) {
  if (garde) dernierDit = t;
  if (muet || !Son.actif || !('speechSynthesis' in window)) return;
  try {
    speechSynthesis.cancel();
    const u = new SpeechSynthesisUtterance(t.replace(/[«»]/g, '').replace(/\s:/g, ' :'));
    u.lang = 'fr-FR'; u.rate = .95;
    const v = speechSynthesis.getVoices().find(v => /^fr/i.test(v.lang));
    if (v) u.voice = v;
    speechSynthesis.speak(u);
  } catch (e) {}
}
export const redire = () => { if (dernierDit) dire(dernierDit); };
/** Certains navigateurs (Safari) ne laissent parler qu'après une première phrase lancée par un geste : on la lance, muette. */
export function amorceVoix() { try { const u = new SpeechSynthesisUtterance(' '); u.volume = 0; u.lang = 'fr-FR'; speechSynthesis.speak(u); } catch (e) {} }
export const tais = () => { try { speechSynthesis.cancel(); } catch (e) {} };

// ------------------------------------------------------------------ le rendu
export const toile = $('toile');
export let rendu = null;
export const scene = new THREE.Scene();
export const cam = new THREE.PerspectiveCamera(40, 1, .3, 30000);
export function creeRendu() {
  rendu = new THREE.WebGLRenderer({ canvas: toile, antialias: true, powerPreference: 'high-performance' });
  rendu.shadowMap.enabled = true; rendu.shadowMap.type = THREE.PCFShadowMap;
  rendu.toneMapping = THREE.ACESFilmicToneMapping; rendu.toneMappingExposure = 1.05;
  scene.background = new THREE.Color('#05070f');
  qualite(Q.has('q') ? +Q.get('q') : 0);
  taille();
  addEventListener('resize', taille);
  if (window.visualViewport) visualViewport.addEventListener('resize', taille);
  return rendu;
}
const RAPPORTS = [1.75, 1.3, 1], POINTS = [2.4e6, 1.5e6, 1e6];
// La finesse de l'image : celle de l'écran, plafonnée selon la qualité, et jamais plus de points au total que ce
// qu'une tablette dessine sans peine (un grand écran très fin ne quadruple pas le travail).
const rapport = () => { const e = window.devicePixelRatio || 1; return Math.max(Math.min(e, 1), Math.min(e, RAPPORTS[E.qualite], Math.sqrt(POINTS[E.qualite] / (innerWidth * innerHeight)))); };
/** 0 = belle, 1 = moyenne, 2 = légère (plus d'ombres, moins de points, moins de particules). */
export function qualite(n) {
  E.qualite = borne(n, 0, 2);
  rendu.setPixelRatio(rapport());
  rendu.shadowMap.enabled = E.qualite < 2;
  scene.traverse(o => { if (o.material && o.material.isMeshStandardMaterial) o.material.needsUpdate = true; });
  taille();
}
export function taille() {
  if (!rendu) return;
  const w = window.innerWidth, h = window.innerHeight;
  if (rendu.getPixelRatio() !== rapport()) rendu.setPixelRatio(rapport());
  rendu.setSize(w, h, false); cam.aspect = w / h;
  regleChamp(); cam.updateProjectionMatrix();
}
// Sur un écran debout, on élargit le champ pour garder la scène entière.
function regleChamp() {
  const a = cam.aspect, base = vue.champ;
  cam.fov = a >= 1.25 ? base : borne(2 * THREE.MathUtils.radToDeg(Math.atan(Math.tan(THREE.MathUtils.degToRad(base / 2)) * Math.pow(1.25 / a, .8))), base, 82);
}

// La caméra tourne autour d'une cible et rejoint en douceur la vue demandée ; `libre` laisse le doigt la faire tourner.
export const vue = { az: .5, el: .2, dist: 30, champ: 40, cible: new V3(), b: { az: .5, el: .2, dist: 30, cible: new V3() }, libre: false, tourne: 0, secousse: 0, vite: 3, elMin: -.2, elMax: 1.3 };
export function viser(o, direct) {
  if (o.az !== undefined) vue.b.az = o.az;
  if (o.el !== undefined) vue.b.el = o.el;
  if (o.dist !== undefined) vue.b.dist = o.dist;
  if (o.cible) vue.b.cible.copy(o.cible);
  if (o.champ) { vue.champ = o.champ; regleChamp(); cam.updateProjectionMatrix(); }
  if (o.vite) vue.vite = o.vite;
  if (direct) { vue.az = vue.b.az; vue.el = vue.b.el; vue.dist = vue.b.dist; vue.cible.copy(vue.b.cible); }
  placeCam(0);
}
const tremble = new V3();
function placeCam(dt) {
  if (dt) {
    const k = calme ? 1 : 1 - Math.exp(-dt * vue.vite);
    if (vue.tourne && !calme) vue.b.az += vue.tourne * dt;
    vue.az += (vue.b.az - vue.az) * k; vue.el += (vue.b.el - vue.el) * k; vue.dist += (vue.b.dist - vue.dist) * k;
    vue.cible.lerp(vue.b.cible, k);
  }
  const ce = Math.cos(vue.el);
  cam.position.set(vue.cible.x + vue.dist * ce * Math.sin(vue.az), vue.cible.y + vue.dist * Math.sin(vue.el), vue.cible.z + vue.dist * ce * Math.cos(vue.az));
  cam.lookAt(vue.cible);
  if (vue.secousse > 0 && !calme) {
    tremble.set(Math.random() - .5, Math.random() - .5, Math.random() - .5).multiplyScalar(vue.secousse);
    cam.position.add(tremble);
  }
  cam.updateMatrixWorld();
}
export function ecran(p) { const v = p.clone().project(cam); return { x: (v.x + 1) / 2 * innerWidth, y: (1 - v.y) / 2 * innerHeight, devant: v.z < 1 && v.z > -1 }; }
const rayon = new THREE.Raycaster();
export function rai(x, y) { rayon.setFromCamera(new THREE.Vector2(x / innerWidth * 2 - 1, -(y / innerHeight) * 2 + 1), cam); return rayon; }

// ------------------------------------------------------------------ le doigt : toucher, glisser, tourner autour
export const doigt = { touche: null, glisse: null, bas: false, x: 0, y: 0 };
export function branchesDoigt() {
  // Chaque doigt posé sur la scène est suivi à part : une paume qui traîne n'empêche pas un autre doigt de toucher,
  // et deux doigts qui pincent ne comptent pas pour une réponse. Le dernier doigt posé mène (glisser, tourner autour).
  const poses = new Map();
  let meneur = -1;
  toile.addEventListener('pointerdown', e => {
    Son.pret();
    for (const d of poses.values()) { d.seul = false; d.repos = true; }       // un doigt déjà posé (une paume) ne répondra pas
    poses.set(e.pointerId, { x: e.clientX, y: e.clientY, az: vue.b.az, el: vue.b.el, bouge: false, seul: poses.size === 0, repos: false });
    meneur = e.pointerId;
    doigt.bas = true; doigt.x = e.clientX; doigt.y = e.clientY;
    try { toile.setPointerCapture(e.pointerId); } catch (err) {}
    if (doigt.glisse) doigt.glisse(e.clientX, e.clientY, 'debut');
  });
  toile.addEventListener('pointermove', e => {
    const d = poses.get(e.pointerId);
    if (!d) { if (!poses.size) { doigt.x = e.clientX; doigt.y = e.clientY; } return; }
    const dx = e.clientX - d.x, dy = e.clientY - d.y;
    if (Math.hypot(dx, dy) > 26) d.bouge = true;        // un doigt de 4 ans glisse un peu en tapant
    if (e.pointerId !== meneur) return;
    doigt.x = e.clientX; doigt.y = e.clientY;
    if (doigt.glisse) doigt.glisse(e.clientX, e.clientY, 'bouge');
    else if (vue.libre && d.bouge && d.seul) { vue.b.az = d.az - dx * .006; vue.b.el = borne(d.el + dy * .004, vue.elMin, vue.elMax); }
  });
  const fin = (e, annule) => {
    const d = poses.get(e.pointerId);
    if (!d) return;
    poses.delete(e.pointerId); doigt.bas = poses.size > 0;
    if (e.pointerId === meneur) { meneur = -1; if (doigt.glisse) doigt.glisse(e.clientX, e.clientY, 'fin'); }
    // un toucher compte s'il n'a pas glissé, et pas pendant un pincement (deux doigts qui bougent)
    if (!annule && !d.bouge && !d.repos && doigt.touche && ![...poses.values()].some(x => x.bouge)) doigt.touche(e.clientX, e.clientY);
  };
  toile.addEventListener('pointerup', e => fin(e, false));
  toile.addEventListener('pointercancel', e => fin(e, true));
  addEventListener('blur', () => { poses.clear(); meneur = -1; doigt.bas = false; if (doigt.glisse) doigt.glisse(doigt.x, doigt.y, 'fin'); });
}
/** Quelle cible est sous le doigt ? D'abord le rayon exact, sinon la plus proche à l'écran (les petits doigts visent large). */
export function vise(cibles, x, y, marge = 46) {
  const r = rai(x, y);
  let mieux = null, dm = 1e9;
  for (const c of cibles) {
    if (c.objet.visible === false) continue;
    for (const o of [c.objet].concat(c.aussi || [])) {
      const t = r.intersectObject(o, true).find(h => seVoit(h.object));
      if (t && t.distance < dm) { dm = t.distance; mieux = c; }
    }
  }
  if (mieux) return mieux;
  dm = 1e9;
  for (const c of cibles) {
    const p = ecran(c.point ? c.point() : centre(c.objet));
    if (!p.devant) continue;
    const d = Math.hypot(p.x - x, p.y - y);
    if (d < (c.marge || marge) && d < dm) { dm = d; mieux = c; }
  }
  return mieux;
}
const boite = new THREE.Box3();
const seVoit = o => { for (; o; o = o.parent) if (!o.visible) return false; return true; };
export function centre(o) {
  if (!o.isObject3D) return o.clone();
  boite.setFromObject(o);
  return boite.isEmpty() ? o.getWorldPosition(new V3()) : boite.getCenter(new V3());
}

// ------------------------------------------------------------------ les particules (flammes, fumée, poussière, étincelles)
export class Nuee {
  constructor(n, additif) {
    this.n = n; this.i = 0;
    this.pos = new Float32Array(n * 3); this.col = new Float32Array(n * 4); this.tai = new Float32Array(n);
    this.vit = new Float32Array(n * 3); this.age = new Float32Array(n).fill(1); this.vie = new Float32Array(n).fill(0);
    this.t0 = new Float32Array(n); this.t1 = new Float32Array(n); this.c0 = new Float32Array(n * 4); this.c1 = new Float32Array(n * 4);
    this.frein = new Float32Array(n); this.g = new Float32Array(n);
    const geo = new THREE.BufferGeometry();
    geo.setAttribute('position', new THREE.BufferAttribute(this.pos, 3));
    geo.setAttribute('aCol', new THREE.BufferAttribute(this.col, 4));
    geo.setAttribute('aTaille', new THREE.BufferAttribute(this.tai, 1));
    this.mat = new THREE.ShaderMaterial({
      uniforms: { uEch: { value: 600 } }, transparent: true, depthWrite: false,
      blending: additif ? THREE.AdditiveBlending : THREE.NormalBlending,
      vertexShader: 'attribute vec4 aCol; attribute float aTaille; varying vec4 vCol; uniform float uEch;\nvoid main(){ vCol = aCol; vec4 mv = modelViewMatrix * vec4(position, 1.); gl_Position = projectionMatrix * mv; gl_PointSize = aTaille * uEch / max(.1, -mv.z); }',
      fragmentShader: 'varying vec4 vCol;\nvoid main(){ float d = length(gl_PointCoord - .5) * 2.; float a = smoothstep(1., ' + (additif ? '0.' : '.25') + ', d); gl_FragColor = vec4(vCol.rgb, vCol.a * a' + (additif ? ' * a' : '') + ');\n#include <colorspace_fragment>\n}'
    });
    this.points = new THREE.Points(geo, this.mat);
    this.points.frustumCulled = false; this.points.renderOrder = additif ? 6 : 5;
    this.vivants = 0;
  }
  /** p, v : position et vitesse ; vie en secondes ; t0→t1 : taille ; c0→c1 : couleur [r, g, b, a]. */
  emet(p, v, vie, t0, t1, c0, c1, frein = 0, g = 0) {
    const i = this.i; this.i = (i + 1) % this.n;
    this.pos.set([p.x, p.y, p.z], i * 3); this.vit.set([v.x, v.y, v.z], i * 3);
    this.age[i] = 0; this.vie[i] = vie; this.t0[i] = t0; this.t1[i] = t1; this.c0.set(c0, i * 4); this.c1.set(c1, i * 4);
    this.frein[i] = frein; this.g[i] = g;
  }
  maj(dt) {
    let vivants = 0;
    const { pos, vit, age, vie, col, c0, c1, tai } = this;
    for (let i = 0; i < this.n; i++) {
      if (age[i] >= vie[i]) { if (tai[i] !== 0) tai[i] = 0; continue; }
      vivants++;
      age[i] += dt;
      const k = Math.min(1, age[i] / vie[i]), f = Math.exp(-this.frein[i] * dt), j = i * 3, q = i * 4;
      vit[j] *= f; vit[j + 1] = vit[j + 1] * f - this.g[i] * dt; vit[j + 2] *= f;
      pos[j] += vit[j] * dt; pos[j + 1] += vit[j + 1] * dt; pos[j + 2] += vit[j + 2] * dt;
      tai[i] = this.t0[i] + (this.t1[i] - this.t0[i]) * Math.sqrt(k);
      col[q] = c0[q] + (c1[q] - c0[q]) * k; col[q + 1] = c0[q + 1] + (c1[q + 1] - c0[q + 1]) * k; col[q + 2] = c0[q + 2] + (c1[q + 2] - c0[q + 2]) * k;
      col[q + 3] = (c0[q + 3] + (c1[q + 3] - c0[q + 3]) * k) * Math.min(1, age[i] * 12) * (k > .7 ? (1 - k) / .3 : 1);
    }
    if (vivants || this.vivants) { const a = this.points.geometry.attributes; a.position.needsUpdate = a.aCol.needsUpdate = a.aTaille.needsUpdate = true; }
    this.vivants = vivants;
    this.mat.uniforms.uEch.value = rendu.domElement.height / (2 * Math.tan(THREE.MathUtils.degToRad(cam.fov / 2)));
  }
  vide() { this.vie.fill(0); this.age.fill(1); this.tai.fill(0); this.points.geometry.attributes.aTaille.needsUpdate = true; }
}
export const fumee = new Nuee(700, false), feu = new Nuee(500, true);
/** Combien de particules émettre : moins quand la qualité baisse ou que les animations sont réduites. */
export const dose = n => { const x = n * [1, .6, .35][E.qualite] * (calme ? .4 : 1); return Math.floor(x) + (Math.random() < x % 1 ? 1 : 0); };
const P = new V3(), W = new V3();
export function etincelles(n, ou, etendue = 1, taille = .5, couleur = [1, .85, .45], monte = 1) {
  for (let k = dose(n); k > 0; k--) {
    P.set(hasard(-1, 1), hasard(-1, 1), hasard(-1, 1)).multiplyScalar(etendue * .5).add(ou);
    W.set(hasard(-1, 1), hasard(-.3, 1) * monte, hasard(-1, 1)).multiplyScalar(etendue * 1.6);
    feu.emet(P, W, hasard(.5, 1.2), taille, taille * .2, [...couleur, 1], [couleur[0], couleur[1] * .6, couleur[2] * .3, 0], 1.5, etendue);
  }
}

// ------------------------------------------------------------------ la boucle
const maj = [];
export const aChaqueImage = f => maj.push(f);
let dernier = 0, lent = 0, images = 0, depuis = 0, rafId = 0, tour = 0;
function boucle(t) {
  rafId = requestAnimationFrame(boucle);
  let dt = (t - dernier) / 1000; dernier = t;
  if (!(dt > 0) || dt > .25) dt = .016;          // retour d'onglet, première image
  mesure(dt);
  dt = Math.min(dt, .05);
  E.dt = dt; E.t += dt;
  for (let i = anims.length - 1; i >= 0; i--) {
    const a = anims[i]; a.t += dt;
    const k = Math.min(1, a.t / a.d);
    if (a.f) a.f(a.courbe ? a.courbe(k) : k);
    if (k >= 1) { anims.splice(anims.indexOf(a), 1); a.ok(); }
  }
  for (const s of suivis.slice()) if (s.f(dt) === false) suivis = suivis.filter(x => x !== s);
  for (const f of maj) f(dt);
  fumee.maj(dt); feu.maj(dt);
  if (vue.secousse > 0) vue.secousse = Math.max(0, vue.secousse - dt * .5 * Math.max(.2, vue.secousse));
  placeCam(dt);
  // derrière le plan des missions ou l'écran de fin (presque opaques), une image sur deux ou trois suffit
  if (++tour % E.eco === 0) { rendu.render(scene, cam); E.dessins++; }
  images++;
}
// Si l'appareil peine (moins de 27 images par seconde pendant trois secondes), on allège ; jamais l'inverse en cours de route.
function mesure(dt) {
  depuis += dt;
  if (depuis >= 1) { E.ips = Math.round(images / depuis); images = 0; depuis = 0;
    if (Q.has('q') || E.qualite >= 2) return;
    if (E.ips < 27) { if (++lent >= 3) { lent = 0; qualite(E.qualite + 1); } } else lent = 0;
  }
}
export function demarre() { if (!rafId) { dernier = performance.now(); rafId = requestAnimationFrame(boucle); } }
export function suspend(oui) {
  E.pause = oui;
  if (oui) { cancelAnimationFrame(rafId); rafId = 0; tais(); if (Son.ctx && Son.ctx.state === 'running') Son.ctx.suspend(); }
  else { if (Son.ctx && Son.actif) Son.ctx.resume(); demarre(); }
}
/** Une image nette du jeu, sans attendre la boucle (pour les essais et l'aperçu). */
export function image() { placeCam(0); rendu.render(scene, cam); }
