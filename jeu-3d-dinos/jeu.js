// Le musée des dinosaures — le jeu.
// La scène : une rotonde de musée (ou un paysage d'autrefois), les animaux et leurs squelettes modélisés
// dans Blender (outils/*.py -> modeles/*.glb), three.js pour les dessiner (lib/, copié du paquet npm).
// Une mission est une suite d'étapes : monter un squelette (puis il reprend vie), toucher un animal,
// choisir une réponse, placer sur la frise, fouiller au pinceau.
import * as THREE from './lib/three-gltf.min.js';
import { ANIMAUX, PERIODES, SALLES, MISSIONS, groupes } from './donnees.js';

const $ = id => document.getElementById(id);
const Q = new URLSearchParams(location.search);
const calme = matchMedia('(prefers-reduced-motion: reduce)').matches;
const V3 = THREE.Vector3;
const SOCLE = 0.5;
const borne = (x, a, b) => Math.max(a, Math.min(b, x));
const doux = t => { t = borne(t, 0, 1); return t * t * (3 - 2 * t); };
const attends = ms => new Promise(r => setTimeout(r, ms));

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
  bruit(d = .12, freq = 2400, vol = .1) {
    if (!this.actif) return;
    const c = this.pret(); if (!c) return;
    const n = Math.floor(c.sampleRate * d), b = c.createBuffer(1, n, c.sampleRate), x = b.getChannelData(0);
    for (let i = 0; i < n; i++) x[i] = (Math.random() * 2 - 1) * (1 - i / n);
    const s = c.createBufferSource(), fl = c.createBiquadFilter(), g = c.createGain();
    s.buffer = b; fl.type = 'bandpass'; fl.frequency.value = freq; fl.Q.value = .8; g.gain.value = vol;
    s.connect(fl).connect(g).connect(c.destination); s.start();
  },
  prise() { this.note(520, .08, 'triangle', .12, 0, 760); },
  clac() { this.bruit(.05, 1500, .2); this.note(196, .1, 'triangle', .2); this.note(784, .25, 'sine', .12, .03); this.note(1175, .3, 'sine', .08, .08); },
  oups() { this.note(300, .22, 'sine', .12, 0, 220); },
  oui() { [523, 659, 784].forEach((f, i) => this.note(f, .22, 'triangle', .13, i * .09)); },
  bravo() { [523, 659, 784, 1047, 1319].forEach((f, i) => this.note(f, .34, 'triangle', .14, i * .11)); },
  eveil() { for (let i = 0; i < 14; i++) this.note(392 * Math.pow(2, i / 7), .5, 'sine', .06, i * .13); },
  appel() { this.note(150, .7, 'sawtooth', .05, 0, 105); this.note(225, .7, 'sine', .08, .02, 160); },
  brosse() { this.bruit(.09, 3200 + Math.random() * 1200, .05); },
  toc() { this.note(660, .07, 'sine', .08); }
};
let dernierDit = '';
function dire(t, garde = true) {
  if (garde) dernierDit = t;
  if (!Son.actif || !('speechSynthesis' in window)) return;
  try {
    speechSynthesis.cancel();
    const u = new SpeechSynthesisUtterance(t.replace(/[«»]/g, ''));
    u.lang = 'fr-FR'; u.rate = .95;
    const v = speechSynthesis.getVoices().find(v => /^fr/i.test(v.lang));
    if (v) u.voice = v;
    speechSynthesis.speak(u);
  } catch (e) {}
}
const tais = () => { try { speechSynthesis.cancel(); } catch (e) {} };

// ------------------------------------------------------------------ la scène
if (!window.MUSEE_GL) throw new Error('pas de WebGL');
const toile = $('toile');
const rendu = new THREE.WebGLRenderer({ canvas: toile, antialias: true, powerPreference: 'high-performance' });
rendu.setPixelRatio(Math.min(window.devicePixelRatio || 1, 1.75));
rendu.shadowMap.enabled = true;
rendu.shadowMap.type = THREE.PCFShadowMap;
rendu.toneMapping = THREE.ACESFilmicToneMapping; rendu.toneMappingExposure = 1.12;
const scene = new THREE.Scene();
scene.background = new THREE.Color('#2b2a3a');
const cam = new THREE.PerspectiveCamera(38, 1, .2, 700);
const hemi = new THREE.HemisphereLight(0xdfe8ff, 0x4a4038, 1.0); scene.add(hemi);
const soleil = new THREE.DirectionalLight(0xfff4dc, 2.6); soleil.castShadow = true;
soleil.shadow.mapSize.set(1024, 1024); soleil.shadow.bias = -.0006; soleil.shadow.normalBias = .04; soleil.shadow.radius = 5;
scene.add(soleil, soleil.target);
const appoint = new THREE.DirectionalLight(0x9ec6ff, .55); scene.add(appoint);
const brume = new THREE.Fog(0xbfe0fb, 110, 520);

const mat = {
  os: new THREE.MeshStandardMaterial({ vertexColors: true, roughness: .55 }),
  fossile: new THREE.MeshStandardMaterial({ vertexColors: true, roughness: .8, color: 0xd8c4a0 }),
  peau: new THREE.MeshStandardMaterial({ vertexColors: true, roughness: .68 }),
  aile: new THREE.MeshStandardMaterial({ vertexColors: true, roughness: .68, side: THREE.DoubleSide }),
  objet: new THREE.MeshStandardMaterial({ vertexColors: true, roughness: .7 }),
  musee: new THREE.MeshLambertMaterial({ vertexColors: true, side: THREE.DoubleSide }),
  vitre: new THREE.MeshBasicMaterial({ vertexColors: true, side: THREE.DoubleSide, toneMapped: false }),
  rayons: new THREE.MeshBasicMaterial({ vertexColors: true, side: THREE.DoubleSide, transparent: true, depthWrite: false, blending: THREE.AdditiveBlending, toneMapped: false }),
  paysage: new THREE.MeshLambertMaterial({ vertexColors: true, color: 0xd0d0d0, side: THREE.DoubleSide }),
  fantome: new THREE.MeshBasicMaterial({ color: 0xcfe9ff, transparent: true, opacity: .2, depthWrite: false }),
  brille: new THREE.MeshBasicMaterial({ color: 0xffe28a, transparent: true, opacity: .5, depthWrite: false })
};
const monde = new THREE.Group(), musee = new THREE.Group(), paysage = new THREE.Group(), scn = new THREE.Group();
scene.add(monde); monde.add(musee, paysage, scn);
const reserve = new THREE.Group();      // ce qui n'est pas en scène attend ici
let socle, ciel;
const A = {};                            // les animaux chargés
const objets = {};                       // enfant, bus, maison

function ombres(o, jette, recoit) { o.traverse(m => { if (m.isMesh) { m.castShadow = jette; m.receiveShadow = recoit; } }); }

function fabriqueCiel() {
  const g = new THREE.SphereGeometry(520, 24, 14), p = g.attributes.position, c = new Float32Array(p.count * 3);
  const haut = new THREE.Color('#3688e0'), bas = new THREE.Color('#bfe0fb'), sol = new THREE.Color('#a9c98a'), k = new THREE.Color();
  for (let i = 0; i < p.count; i++) {
    const y = p.getY(i) / 520;
    if (y >= 0) k.copy(bas).lerp(haut, Math.pow(y, .42)); else k.copy(bas).lerp(sol, borne(-y * 6, 0, 1));
    c.set([k.r, k.g, k.b], i * 3);
  }
  g.setAttribute('color', new THREE.BufferAttribute(c, 3));
  ciel = new THREE.Mesh(g, new THREE.MeshBasicMaterial({ vertexColors: true, side: THREE.BackSide, fog: false, depthWrite: false }));
  ciel.renderOrder = -1; ciel.frustumCulled = false;
  scene.add(ciel);
}

// l'ambiance : 0 = dans le musée, 1 = dans le paysage. Entre les deux, les murs se dissolvent.
const amb = { m: -1 };
const C = (a, b, t) => new THREE.Color(a).lerp(new THREE.Color(b), t);
function ambiance(m) {
  if (m === amb.m) return;
  const entre = m > 0 && m < 1, avant = amb.m > 0 && amb.m < 1;
  amb.m = m;
  musee.visible = m < 1; paysage.visible = m > 0; ciel.visible = m > 0;
  if (entre !== avant || mat.musee.alphaHash !== entre) {
    for (const x of [mat.musee, mat.vitre]) { x.alphaHash = entre; x.needsUpdate = true; }
  }
  mat.musee.opacity = mat.vitre.opacity = mat.rayons.opacity = 1 - m;
  const f = m >= 1 ? brume : null;
  scene.fog = f;
  hemi.color.copy(C('#dfe8ff', '#d6ecff', m)); hemi.groundColor.copy(C('#4a4038', '#8f9a62', m)); hemi.intensity = 1.0 - .42 * m;
  soleil.color.copy(C('#fff4dc', '#fff2cf', m)); soleil.intensity = 3.2 - 1.45 * m;
  appoint.intensity = .55 - .25 * m;
}
let portee = 10;
function eclaire(centre, r) {      // le soleil suit ce qu'on regarde, l'ombre couvre un rayon r
  portee = r;
  soleil.target.position.copy(centre);
  soleil.position.copy(centre).add(new V3(.42, 1, .5).multiplyScalar(r * 2.4));
  const c = soleil.shadow.camera;
  c.left = c.bottom = -r * 1.25; c.right = c.top = r * 1.25; c.near = .5; c.far = r * 6; c.updateProjectionMatrix();
  appoint.position.set(-r, r * .8, -r * 1.5);
}

// la caméra tourne autour d'une cible ; `libre` laisse le doigt la faire tourner
const vue = { az: .5, el: .2, dist: 30, cible: new V3(), b: { az: .5, el: .2, dist: 30, cible: new V3() }, libre: false, auto: 0, suit: null, dmin: 3, dmax: 80 };
function viser(o, direct) {
  Object.assign(vue.b, { az: o.az ?? vue.b.az, el: o.el ?? vue.b.el, dist: o.dist ?? vue.b.dist });
  if (o.cible) vue.b.cible.copy(o.cible);
  if (direct || calme) { vue.az = vue.b.az; vue.el = vue.b.el; vue.dist = vue.b.dist; vue.cible.copy(vue.b.cible); }
  placeCam();
}
function placeCam() {
  const ce = Math.cos(vue.el);
  cam.position.set(vue.cible.x + vue.dist * ce * Math.sin(vue.az), vue.cible.y + vue.dist * Math.sin(vue.el), vue.cible.z + vue.dist * ce * Math.cos(vue.az));
  cam.lookAt(vue.cible); cam.updateMatrixWorld();
}
function distPour(larg, haut, mx = 1.3, my = 1.6) {
  const t = Math.tan(THREE.MathUtils.degToRad(cam.fov) / 2);
  return Math.max(haut * my / 2 / t, larg * mx / 2 / (t * cam.aspect));
}
function taille() {
  const w = window.innerWidth, h = window.innerHeight;
  rendu.setSize(w, h, false); cam.aspect = w / h; cam.updateProjectionMatrix();
}
function ecran(p) { const v = p.clone().project(cam); return { x: (v.x + 1) / 2 * innerWidth, y: (1 - v.y) / 2 * innerHeight, devant: v.z < 1 }; }
const rayon = new THREE.Raycaster();
function rai(x, y) { rayon.setFromCamera(new THREE.Vector2(x / innerWidth * 2 - 1, -(y / innerHeight) * 2 + 1), cam); return rayon.ray; }

// de petites animations
let anims = [];
function anime(duree, f, courbe = doux) {
  if (calme) duree = Math.min(duree, .25);
  return new Promise(fin => anims.push({ t: 0, d: Math.max(duree, .001), f, courbe, fin, jeton: etat.jeton }));
}
// des étincelles
const NB_ET = 140;
const etinc = { pos: new Float32Array(NB_ET * 3), col: new Float32Array(NB_ET * 3), vit: new Float32Array(NB_ET * 3), vie: new Float32Array(NB_ET), i: 0 };
let points;
function fabriqueEtincelles() {
  const c = document.createElement('canvas'); c.width = c.height = 64;
  const x = c.getContext('2d'), g = x.createRadialGradient(32, 32, 0, 32, 32, 32);
  g.addColorStop(0, 'rgba(255,255,255,1)'); g.addColorStop(.35, 'rgba(255,240,190,.75)'); g.addColorStop(1, 'rgba(255,220,120,0)');
  x.fillStyle = g; x.fillRect(0, 0, 64, 64);
  const geo = new THREE.BufferGeometry();
  geo.setAttribute('position', new THREE.BufferAttribute(etinc.pos, 3)); geo.setAttribute('color', new THREE.BufferAttribute(etinc.col, 3));
  points = new THREE.Points(geo, new THREE.PointsMaterial({ size: .5, map: new THREE.CanvasTexture(c), vertexColors: true, transparent: true, depthWrite: false, blending: THREE.AdditiveBlending, fog: false }));
  points.frustumCulled = false; scene.add(points);
  etinc.pos.fill(-999);
}
function etincelles(n, centre, etendue, grosseur = .5, monte = 1, couleur = [1, .85, .45]) {
  if (calme) n = Math.ceil(n / 4);
  points.material.size = grosseur;
  for (let k = 0; k < n; k++) {
    const i = etinc.i = (etinc.i + 1) % NB_ET;
    etinc.pos[i * 3] = centre.x + (Math.random() - .5) * etendue.x; etinc.pos[i * 3 + 1] = centre.y + (Math.random() - .5) * etendue.y; etinc.pos[i * 3 + 2] = centre.z + (Math.random() - .5) * etendue.z;
    etinc.vit[i * 3] = (Math.random() - .5) * grosseur * 1.5; etinc.vit[i * 3 + 1] = (Math.random() * .8 + .4) * grosseur * 2.4 * monte; etinc.vit[i * 3 + 2] = (Math.random() - .5) * grosseur * 1.5;
    etinc.vie[i] = .8 + Math.random() * .8;
    etinc.col.set(couleur, i * 3);
  }
}

// ------------------------------------------------------------------ chargement
const chargeur = new THREE.GLTFLoader();
const charge = nom => new Promise((ok, non) => chargeur.load('modeles/' + nom + '.glb', ok, undefined, non));

async function demarre() {
  taille(); fabriqueCiel(); fabriqueEtincelles();
  const noms = ['decor', ...Object.keys(ANIMAUX)];
  let faits = 0;
  const gl = await Promise.all(noms.map(n => charge(n).then(g => { $('jauge').style.width = (++faits / noms.length * 100) + '%'; return g; })));
  // le décor
  const d = gl[0].scene;
  const prends = n => d.getObjectByName(n);
  const m = prends('musee'), v = prends('musee_vitres'); socle = prends('socle');
  const ry = prends('musee_rayons'); ry.material = mat.rayons; ry.renderOrder = 3;
  m.material = mat.musee; v.material = mat.vitre; socle.material = mat.musee; m.receiveShadow = true; socle.receiveShadow = true;
  musee.add(m, v, ry); monde.add(socle);
  const p = prends('paysage'); p.material = mat.paysage; p.receiveShadow = true; paysage.add(p);
  for (const n of ['enfant', 'bus', 'maison']) { const o = prends(n); o.material = mat.objet; o.castShadow = true; objets[n] = o; reserve.add(o); }
  // les animaux
  noms.slice(1).forEach((id, i) => {
    const g = gl[i + 1], a = A[id] = { id, os: {}, racine: new THREE.Group() };
    const animal = g.scene.getObjectByName('animal');
    a.racine.add(animal); reserve.add(a.racine);
    animal.traverse(o => { if (o.isMesh) { o.material = (id === 'pteranodon' ? mat.aile : mat.peau).clone(); o.frustumCulled = false; o.castShadow = true; a.chair = o; } });
    const b = new THREE.Box3().setFromObject(a.chair);
    a.boite = b; a.L = b.max.x - b.min.x; a.H = b.max.y - Math.min(0, b.min.y); a.W = b.max.z - b.min.z; a.cx = (b.max.x + b.min.x) / 2; a.ymin = b.min.y;
    a.mix = new THREE.AnimationMixer(animal);
    a.act = {}; for (const c of g.animations) a.act[c.name] = a.mix.clipAction(c);
    for (const o of [...g.scene.children]) if (o.name.startsWith('os_')) {
      o.material = mat.os; o.castShadow = true; o.userData.maison = o.position.clone();
      a.os[o.name.slice(3)] = o; reserve.add(o);
    }
  });
  for (const id in A) A[id].vignette = vignette(id);
  window.addEventListener('resize', () => { taille(); placeCam(); });
  document.addEventListener('visibilitychange', () => { document.hidden ? pause() : reprise(); });
  branche();
  const age = +Q.get('age'), mi = +Q.get('m');
  if ((age === 4 || age === 7) && mi) { etat.age = age; joue(mi - 1); } else accueil();
  reprise();
  window.__jeu = { etat, A, vue, THREE, cam, scene, get ips() { return ips; }, get dessins() { return rendu.info.render; } };
}

/** Une petite image de l'animal, prise avec la même 3D (pour la frise et les boutons). */
function vignette(id) {
  const a = A[id], s = new THREE.Scene();
  s.background = new THREE.Color('#fff8ec');
  s.add(new THREE.HemisphereLight(0xffffff, 0x9a8a7a, 2.2));
  const l = new THREE.DirectionalLight(0xffffff, 2); l.position.set(3, 6, 8); s.add(l);
  s.add(a.racine);
  const w = 200, h = 130, vol = id === 'pteranodon';
  const lx = vol ? a.L * .75 : a.L * .54, ly = lx * h / w;
  const c = new THREE.OrthographicCamera(-lx, lx, ly, -ly, -100, 200);
  const centre = new V3(a.cx, vol ? .15 : Math.max(a.H * .5, ly * .8 - (ly - a.H) * .3), 0);
  c.position.copy(centre).add(vol ? new V3(.5, .9, .8) : new V3(.35, .12, 1)); c.lookAt(centre);
  const pr = rendu.getPixelRatio();
  rendu.setPixelRatio(1); rendu.setSize(w, h, false); rendu.shadowMap.enabled = false;
  rendu.render(s, c);
  const url = toile.toDataURL('image/jpeg', .85);
  rendu.shadowMap.enabled = true; rendu.setPixelRatio(pr); taille();
  reserve.add(a.racine);
  return url;
}

// ------------------------------------------------------------------ la boucle
let tourne = false, dernier = 0, ips = 0, nImg = 0, tIps = 0;
const maj = new Set();                  // ce que l'étape en cours met à jour à chaque image
function image(t) {
  const dt = Math.min(.05, (t - dernier) / 1000 || 0); dernier = t;
  nImg++; if (t - tIps > 1000) { ips = Math.round(nImg * 1000 / (t - tIps)); nImg = 0; tIps = t; }
  for (const a of anims) {
    if (a.jeton !== etat.jeton) { a.mort = true; continue; }
    a.t += dt; const k = Math.min(1, a.t / a.d);
    a.f(a.courbe(k), k); if (k >= 1) { a.mort = true; a.fin(); }
  }
  anims = anims.filter(a => !a.mort);
  for (const f of maj) f(dt, t / 1000);
  for (const id in A) if (A[id].racine.parent !== reserve) A[id].mix.update(dt);
  // caméra
  if (vue.suit) vue.b.cible.copy(vue.suit());
  if (vue.auto && !calme && !pointeur.tient) vue.b.az += vue.auto * dt;
  const k = 1 - Math.exp(-dt * 3.4);
  vue.az += (vue.b.az - vue.az) * k; vue.el += (vue.b.el - vue.el) * k; vue.dist += (vue.b.dist - vue.dist) * k; vue.cible.lerp(vue.b.cible, k);
  placeCam();
  if (ciel.visible) ciel.position.copy(cam.position);
  // étincelles
  for (let i = 0; i < NB_ET; i++) if (etinc.vie[i] > 0) {
    etinc.vie[i] -= dt;
    for (let j = 0; j < 3; j++) etinc.pos[i * 3 + j] += etinc.vit[i * 3 + j] * dt;
    if (etinc.vie[i] <= 0) etinc.pos[i * 3 + 1] = -999;
    else if (etinc.vie[i] < .4) for (let j = 0; j < 3; j++) etinc.col[i * 3 + j] *= .92;
  }
  points.geometry.attributes.position.needsUpdate = true; points.geometry.attributes.color.needsUpdate = true;
  rendu.render(scene, cam);
}
function pause() { tourne = false; rendu.setAnimationLoop(null); tais(); if (Son.ctx) Son.ctx.suspend(); }
function reprise() { if (tourne || document.hidden) return; tourne = true; dernier = performance.now(); rendu.setAnimationLoop(image); }

// ------------------------------------------------------------------ le doigt, la souris
const pointeur = { tient: false, x: 0, y: 0, x0: 0, y0: 0, bouge: 0, id: null };
const geste = { bas: null, bouge: null, haut: null, touche: null };
function branche() {
  toile.addEventListener('pointerdown', e => {
    if (pointeur.tient) return;
    Son.pret();
    pointeur.tient = true; pointeur.id = e.pointerId; pointeur.x = pointeur.x0 = e.clientX; pointeur.y = pointeur.y0 = e.clientY; pointeur.bouge = 0;
    try { toile.setPointerCapture(e.pointerId); } catch (x) {}
    pointeur.pris = geste.bas ? geste.bas(e.clientX, e.clientY) : false;
  });
  toile.addEventListener('pointermove', e => {
    if (!pointeur.tient || e.pointerId !== pointeur.id) return;
    const dx = e.clientX - pointeur.x, dy = e.clientY - pointeur.y;
    pointeur.x = e.clientX; pointeur.y = e.clientY; pointeur.bouge += Math.abs(dx) + Math.abs(dy);
    if (pointeur.pris) { if (geste.bouge) geste.bouge(e.clientX, e.clientY); }
    else if (vue.libre) { vue.b.az -= dx * .008; vue.b.el = borne(vue.b.el + dy * .006, .04, 1.25); }
  });
  const fin = e => {
    if (!pointeur.tient || e.pointerId !== pointeur.id) return;
    pointeur.tient = false;
    if (pointeur.pris) { if (geste.haut) geste.haut(e.clientX, e.clientY); }
    else if (pointeur.bouge < 12 && geste.touche) geste.touche(e.clientX, e.clientY);
  };
  toile.addEventListener('pointerup', fin); toile.addEventListener('pointercancel', fin);
  toile.addEventListener('wheel', e => { if (vue.libre) { vue.b.dist = borne(vue.b.dist * (1 + Math.sign(e.deltaY) * .08), vue.dmin, vue.dmax); e.preventDefault(); } }, { passive: false });
  toile.addEventListener('contextmenu', e => e.preventDefault());
  $('son').onclick = () => {
    Son.actif = !Son.actif; $('son').setAttribute('aria-pressed', Son.actif); $('son').setAttribute('aria-label', Son.actif ? 'Couper le son' : 'Remettre le son');
    if (!Son.actif) tais(); else Son.toc();
  };
  $('redire').onclick = () => { if (dernierDit) dire(dernierDit); };
  $('versPlan').onclick = () => { Son.toc(); plan(); };
  $('changerAge').onclick = () => { Son.toc(); accueil(); };
  document.querySelectorAll('.age').forEach(b => b.onclick = () => { Son.pret(); Son.toc(); etat.age = +b.dataset.age; plan(); });
}

// ------------------------------------------------------------------ l'interface
const etat = { age: 0, mission: -1, jeton: 0 };
function sauve() { try { return JSON.parse(localStorage.getItem('musee-dinos') || '{}'); } catch (e) { return {}; } }
function faites(age) { const s = sauve(); return Array.isArray(s[age]) ? s[age] : []; }
function note(age, i) { try { const s = sauve(), f = faites(age); if (!f.includes(i)) f.push(i); s[age] = f; localStorage.setItem('musee-dinos', JSON.stringify(s)); } catch (e) {} }

function montre(ecranNom) {
  document.body.dataset.ecran = ecranNom; delete document.body.dataset.etape;
  for (const id of ['charge', 'accueil', 'plan', 'jeu', 'fin']) $(id).hidden = id !== ecranNom;
  $('versPlan').hidden = !(ecranNom === 'jeu' || ecranNom === 'fin'); $('num').hidden = ecranNom !== 'jeu'; $('redire').hidden = ecranNom !== 'jeu';
}
function consigne(txt, images, parle = true) {
  $('texte').textContent = txt;
  $('images').innerHTML = '';
  (images || []).forEach((im, i) => {
    if (i) { const f = document.createElement('span'); f.className = 'fleche'; f.textContent = '➜'; $('images').append(f); }
    if (im.startsWith('data:')) { const g = new Image(); g.src = im; g.alt = ''; $('images').append(g); } else $('images').append(im);
  });
  $('consigne').hidden = !txt;
  if (parle && txt) dire(txt);
}
let tAide = 0;
function aide(txt, parle = true) {
  clearTimeout(tAide);
  $('aide').hidden = !txt; $('aide').textContent = txt || '';
  if (txt && parle) dire(txt, false);
  if (txt) tAide = setTimeout(() => { $('aide').hidden = true; }, 7000);
}
function bouton(txt) {
  const b = $('suite'); b.textContent = txt; b.hidden = false;
  const jeton = etat.jeton;
  return new Promise(ok => { b.onclick = () => { if (jeton !== etat.jeton) return; Son.toc(); b.hidden = true; ok(); }; });
}
async function fondu(f) {
  const v = $('voile'); v.classList.add('vu'); await attends(calme ? 60 : 300);
  f(); await attends(60); v.classList.remove('vu');
}

/** Remet la scène à zéro entre deux étapes. */
function nettoie() {
  etat.jeton++;
  maj.clear(); geste.bas = geste.bouge = geste.haut = geste.touche = null; pointeur.pris = false;
  for (const id in A) {
    const a = A[id];
    reserve.add(a.racine); a.racine.position.set(0, 0, 0); a.racine.rotation.set(0, 0, 0); a.racine.scale.setScalar(1);
    a.chair.material.opacity = 1; if (a.chair.material.alphaHash) { a.chair.material.alphaHash = false; a.chair.material.needsUpdate = true; }
    a.mix.stopAllAction();
    if (mat.os.alphaHash) { mat.os.alphaHash = false; mat.os.opacity = 1; mat.os.needsUpdate = true; }
    for (const n in a.os) { const o = a.os[n]; reserve.add(o); o.position.copy(o.userData.maison); o.rotation.set(0, 0, 0); o.scale.setScalar(1); o.visible = true; o.material = mat.os; }
  }
  for (const n in objets) reserve.add(objets[n]);
  for (const o of [...scn.children]) scn.remove(o);
  scn.position.set(0, 0, 0);
  paysage.position.set(0, -.04, 0); paysage.scale.setScalar(1);
  if (cam.fov !== 38) { cam.fov = 38; cam.updateProjectionMatrix(); }
  socle.visible = false; socle.position.set(0, 0, 0); musee.scale.setScalar(1);
  vue.libre = false; vue.auto = 0; vue.suit = null;
  etinc.vie.fill(0); etinc.pos.fill(-999);
  aide(''); $('choix').hidden = true; $('frise').hidden = true; $('fiche').hidden = true; $('suite').hidden = true; $('consigne').hidden = true;
  delete document.body.dataset.etape;
  const pin = $('pinceau'); if (pin) pin.remove();
}
function posePaysage(k, recule = true) { paysage.scale.setScalar(k); paysage.position.set(0, -.04, recule ? -12 * k : 0); }
/** Une règle au sol, graduée tous les mètres, avec un trait à chaque bout. */
function regle(x0, x1, z, z0, z1) {
  const pos = [], col = [], rouge = [.85, .2, .15], blanc = [1, 1, 1], sombre = [.2, .18, .25];
  const q = (xa, xb, za, zb, c) => { pos.push(xa, .05, za, xb, .05, za, xb, .05, zb, xa, .05, za, xb, .05, zb, xa, .05, zb); for (let i = 0; i < 6; i++) col.push(...c); };
  for (let x = x0, i = 0; x < x1 - .01; x += 1, i++) q(x, Math.min(x + 1, x1), z - .22, z + .22, i % 2 ? blanc : rouge);
  q(x0 - .07, x0 + .07, z0, z1, sombre); q(x1 - .07, x1 + .07, z0, z1, sombre);
  const g = new THREE.BufferGeometry();
  g.setAttribute('position', new THREE.Float32BufferAttribute(pos, 3)); g.setAttribute('color', new THREE.Float32BufferAttribute(col, 3));
  const m = new THREE.Mesh(g, new THREE.MeshBasicMaterial({ vertexColors: true, side: THREE.DoubleSide })); scn.add(m); return m;
}
function agrandisMusee(dist) { musee.scale.setScalar(Math.max(1, (dist + 5) / 29)); }
function poseSocle(rx, rz, x = 0) { socle.visible = true; socle.scale.set(rx, SOCLE, rz); socle.position.set(x, 0, 0); }

function accueil() {
  etat.course = (etat.course || 0) + 1;
  nettoie(); tais(); montre('accueil'); ambiance(0);
  decorAccueil();
}
function decorAccueil() {
  const a = A.trex, st = new THREE.Group();
  for (const n in a.os) st.add(a.os[n]);
  st.position.set(-a.cx, SOCLE, 0); scn.add(st);
  poseSocle(a.L / 2 + 1, a.W / 2 + 1.2);
  eclaire(new V3(0, 2, 0), 9);
  const large = innerWidth > innerHeight;
  viser({ az: .7, el: .1, dist: distPour(a.L * .9, a.H, 1.25, large ? 1.9 : 2.6), cible: new V3(0, SOCLE + a.H * .52, 0) }, true);
  vue.auto = .1; vue.libre = true; vue.dmin = 8; vue.dmax = 28;
}
function plan() {
  etat.course = (etat.course || 0) + 1;
  nettoie(); tais(); montre('plan'); ambiance(0); decorAccueil();
  const age = etat.age, f = faites(age), M = MISSIONS[age];
  const suivante = M.findIndex((_, i) => !f.includes(i));
  $('salles').innerHTML = '';
  SALLES[age].forEach((s, k) => {
    const d = document.createElement('div'); d.className = 'salle';
    const finie = [0, 1, 2, 3].every(j => f.includes(k * 4 + j)); if (finie) d.classList.add('finie');
    d.innerHTML = `<h3>${s.nom}</h3><p>${s.quoi}</p><div class="missions"></div>`;
    for (let j = 0; j < 4; j++) {
      const i = k * 4 + j, b = document.createElement('button');
      b.type = 'button'; b.className = 'mission' + (f.includes(i) ? ' faite' : '') + (i === suivante ? ' suivante' : '');
      b.innerHTML = `<small>${M[i].ico}</small>${i + 1}`;
      b.setAttribute('aria-label', 'Mission ' + (i + 1) + (f.includes(i) ? ', déjà réussie' : ''));
      b.disabled = !(f.includes(i) || i === suivante || Q.has('tout'));
      b.onclick = () => { Son.pret(); Son.toc(); joue(i); };
      d.querySelector('.missions').append(b);
    }
    $('salles').append(d);
  });
  dire(suivante < 0 ? 'Tu as visité tout le musée ! Tu peux rejouer la mission que tu veux.' : 'Touche la mission qui brille.');
}

const ETAPES = {};
async function joue(i) {
  const age = etat.age, mis = MISSIONS[age][i];
  etat.mission = i;
  nettoie();
  const course = etat.course = (etat.course || 0) + 1;
  montre('jeu');
  $('num').textContent = 'Mission ' + (i + 1) + ' / ' + MISSIONS[age].length;
  for (const e of mis.etapes) {
    await fondu(() => { nettoie(); montre('jeu'); });
    if (course !== etat.course) return;
    await ETAPES[e.t](e);
    if (course !== etat.course) return;
  }
  note(age, i);
  const salle = Math.floor(i / 4), f = faites(age);
  const salleFinie = [0, 1, 2, 3].every(j => f.includes(salle * 4 + j)) && i % 4 === 3;
  if (salleFinie) return finSalle(salle);
  await fondu(() => plan());
}
function finSalle(k) {
  const age = etat.age, tout = faites(age).length >= MISSIONS[age].length;
  let adresse = '';
  try { if (window.Paquet) adresse = window.Paquet.donner(String(age), 'musee-dinos-' + age + '-salle-' + (k + 1)); } catch (e) {}
  nettoie(); montre('fin'); ambiance(0); decorAccueil();
  Son.bravo();
  $('finSur').textContent = 'Salle terminée !';
  $('finTitre').textContent = SALLES[age][k].nom;
  const cadeau = adresse ? ' Tu gagnes un paquet de Cartes des sciences !' : '';
  $('finTxt').textContent = (tout ? 'Bravo ! Tu as visité tout le musée des dinosaures.' : 'Bravo ! Tous les squelettes de cette salle sont debout.') + cadeau;
  $('paquet').hidden = !adresse; if (adresse) $('paquet').href = adresse;
  $('finSuite').textContent = tout && k === 1 ? 'Revoir le plan' : 'Continuer la visite';
  $('finSuite').onclick = () => { Son.toc(); plan(); };
  dire($('finTxt').textContent);
  etincelles(120, new V3(0, 5, 0), new V3(14, 8, 6), .7);
}

// ------------------------------------------------------------------ étape : remonter un squelette
function boiteDe(objs) {
  const b = new THREE.Box3();
  for (const o of objs) { o.geometry.computeBoundingBox(); b.union(o.geometry.boundingBox.clone().translate(o.userData.maison)); }
  return b;
}
ETAPES.monte = async function (e) {
  const id = e.a, a = A[id], d = ANIMAUX[id], age = etat.age, jeton = etat.jeton;
  ambiance(0);
  const leve = d.vol ? 1.7 : 0, haut = a.H + leve;
  const st = new THREE.Group(); st.position.set(-a.cx, SOCLE + leve - (d.vol ? 0 : 0), 0); scn.add(st);
  poseSocle(a.L / 2 + 1, a.W / 2 + 1.1);
  if (d.vol) {
    const tige = new THREE.Mesh(new THREE.CylinderGeometry(.04, .07, leve, 8), new THREE.MeshStandardMaterial({ color: 0x8a8f9a, metalness: .6, roughness: .4 }));
    tige.position.set(st.position.x, SOCLE + leve / 2 - .1, 0); tige.castShadow = true; scn.add(tige);
  }
  eclaire(new V3(0, haut / 2, 0), Math.max(a.L, 6) * .62);
  const large = innerWidth >= innerHeight;
  const az = a.L > 20 ? .3 : large ? .42 : .3, el = .2;
  const etend = a.L * Math.cos(az) + a.W * Math.sin(az);
  const dist = distPour(etend, haut + SOCLE, 1.16, large ? 2.5 : 3.1);
  agrandisMusee(dist);
  const visH = 2 * dist * Math.tan(THREE.MathUtils.degToRad(cam.fov) / 2);
  viser({ az, el, dist, cible: new V3(0, SOCLE + haut * .5 - visH * .2, 0) }, true);
  const camDir = cam.getWorldDirection(new V3());

  // les pièces, leurs fantômes sur le socle, et le plateau devant
  const G = groupes(id, age).map(g => {
    const membres = g.membres.map(n => a.os[n]).filter(Boolean);
    const b = boiteDe(membres), c = b.getCenter(new V3()), t = b.getSize(new V3());
    const grp = new THREE.Group(), fan = new THREE.Group();
    for (const o of membres) {
      grp.add(o); o.position.copy(o.userData.maison).sub(c);
      const f = new THREE.Mesh(o.geometry, mat.fantome.clone()); f.position.copy(o.position); fan.add(f);
    }
    grp.position.copy(c); fan.position.copy(c); st.add(fan, grp);
    fan.traverse(o => { if (o.isMesh) o.material.opacity = age === 4 ? .26 : .16; });
    return { nom: g.nom, grp, fan, maison: c, t, place: false, err: 0 };
  });
  const n = G.length, marge = large ? .06 : .04;
  const ordre = G.map((_, i) => i).sort(() => Math.random() - .5);
  const tv = Math.tan(THREE.MathUtils.degToRad(cam.fov) / 2);
  ordre.forEach((gi, i) => {
    const g = G[gi];
    const rangs = n <= 5 ? 1 : 2, parRang = Math.ceil(n / rangs), col = i % parRang, rg = Math.floor(i / parRang);
    const sx = marge + (col + .5 + (rg ? .0 : 0)) / parRang * (1 - 2 * marge), sy = rangs === 1 ? (large ? .84 : .8) : .74 + rg * .16;
    const r = rai(sx * innerWidth, sy * innerHeight), p = new V3();
    r.intersectPlane(new THREE.Plane(new V3(0, 1, 0), -.02), p);
    const dp = p.distanceTo(cam.position), visW = 2 * dp * tv * cam.aspect;
    const ext = g.t.x * Math.cos(az) + g.t.z * Math.sin(az);
    g.s0 = Math.min(2.2, visW * (1 - 2 * marge) / parRang * .84 / ext, 2 * dp * tv * (rangs === 2 ? .13 : large ? .2 : .1) / g.t.y);
    g.depart = p.clone().add(new V3(0, g.t.y * g.s0 / 2 + .03, 0)).sub(st.position);
    g.grp.position.copy(g.depart); g.grp.scale.setScalar(g.s0);
  });

  const vig = a.vignette;
  consigne(age === 4 ? 'Remets les os du squelette à leur place.' : 'Remonte le squelette ' + d.le.replace(/^le /, 'du ') + ' : chaque os à sa place.', ['🦴', vig]);
  const tol = () => Math.min(innerWidth, innerHeight) * (age === 4 ? .17 : .1);
  const mondeDe = p => p.clone().add(st.position);
  let tenu = null, dernierGeste = performance.now(), fini;
  const termine = new Promise(r => fini = r);
  const pulse = new Set();
  const aimante = g => {
    tenu = null; g.place = true; pulse.delete(g);
    const p0 = g.grp.position.clone(), s0 = g.grp.scale.x;
    anime(.2, k => { g.grp.position.lerpVectors(p0, g.maison, k); g.grp.scale.setScalar(s0 + (1 - s0) * k); });
    g.fan.visible = false;
    Son.clac();
    etincelles(16, mondeDe(g.maison), g.t.clone().multiplyScalar(.7), Math.max(.25, a.L * .035));
    aide('');
    if (G.every(x => x.place)) fini();
    else if (age === 4) dire(g.nom.replace(/^./, c => c.toUpperCase()) + ' !', false);
  };
  const retour = g => {
    const p0 = g.grp.position.clone(), s0 = g.grp.scale.x;
    anime(.35, k => { g.grp.position.lerpVectors(p0, g.depart, k); g.grp.scale.setScalar(s0 + (g.s0 - s0) * k); });
  };
  const pres = (g, x, y) => { const h = ecran(mondeDe(g.maison)); return Math.hypot(h.x - x, h.y - y) < tol(); };
  geste.bas = (x, y) => {
    if (G.every(g => g.place)) return false;
    let mieux = null, dm = 1e9;
    for (const g of G) if (!g.place) {
      const c = ecran(mondeDe(g.grp.position));
      const demi = Math.max(48, g.t.x * g.s0 / (2 * cam.position.distanceTo(mondeDe(g.grp.position)) * tv * cam.aspect) * innerWidth * .55);
      const dd = Math.hypot((c.x - x) / demi, (c.y - y) / Math.max(48, demi * .6));
      if (dd < 1.15 && dd < dm) { dm = dd; mieux = g; }
    }
    if (!mieux) return false;
    const pm = mondeDe(mieux.grp.position);
    tenu = { g: mieux, t0: pm.distanceTo(cam.position), tau: 0, s0: mieux.grp.scale.x };
    Son.prise(); dernierGeste = performance.now();
    if (age === 4) pulse.add(mieux);
    return true;
  };
  geste.haut = (x, y) => {
    if (!tenu) return;
    const g = tenu.g; tenu = null; dernierGeste = performance.now();
    if (pres(g, x, y)) return aimante(g);
    g.err++; Son.oups(); retour(g);
    if (g.err >= (age === 4 ? 1 : 2)) {
      pulse.add(g);
      aide('Pose ' + g.nom + ' sur la forme qui brille.');
    } else aide('Presque ! Essaie encore : cherche où va ' + g.nom + '.');
  };
  const planHome = new THREE.Plane();
  maj.add((dt, t) => {
    if (tenu) {
      const g = tenu.g;
      tenu.tau = Math.min(1, tenu.tau + dt / .22);
      const r = rai(pointeur.x, pointeur.y);
      planHome.setFromNormalAndCoplanarPoint(camDir, mondeDe(g.maison));
      const cible = new V3(); const touche = r.intersectPlane(planHome, cible);
      const t1 = touche ? cible.distanceTo(r.origin) : tenu.t0, k = doux(tenu.tau);
      const pos = r.origin.clone().addScaledVector(r.direction, tenu.t0 + (t1 - tenu.t0) * k);
      pos.y = Math.max(pos.y, g.t.y * .3);
      g.grp.position.copy(pos.sub(st.position)); g.grp.scale.setScalar(tenu.s0 + (1 - tenu.s0) * k);
      if (age === 4 && tenu.tau > .5 && pres(g, pointeur.x, pointeur.y)) aimante(g);
    }
    for (const g of G) if (!g.place) {
      const fort = pulse.has(g), op = fort ? .35 + .3 * Math.sin(t * 6) : (age === 4 ? .26 : .16);
      g.fan.traverse(o => { if (o.isMesh) { o.material.opacity = op; o.material.color.set(fort ? 0xffe28a : 0xcfe9ff); } });
    }
    // personne ne bouge ? une pièce sautille pour montrer quoi faire
    if (!tenu && performance.now() - dernierGeste > 9000) {
      dernierGeste = performance.now();
      const g = G.find(x => !x.place);
      if (g) { pulse.add(g); const y0 = g.depart.y; anime(.7, k => { if (!g.place && tenu?.g !== g) g.grp.position.y = y0 + Math.sin(k * Math.PI * 2) ** 2 * g.t.y * g.s0 * .25; }); aide('Attrape un os avec ton doigt, et glisse-le sur le squelette.'); }
    }
  });
  window.__jeu.pieces = () => G.filter(g => !g.place).map(g => ({ nom: g.nom, de: ecran(mondeDe(g.grp.position)), vers: ecran(mondeDe(g.maison)) }));

  await termine;
  if (jeton !== etat.jeton) return;
  window.__jeu.pieces = () => [];
  Son.bravo();
  etincelles(60, new V3(0, SOCLE + haut / 2, 0), new V3(a.L * .8, haut, a.W), Math.max(.3, a.L * .04));
  vue.libre = true; vue.auto = .22; vue.dmin = a.L * .4; vue.dmax = a.L * 3 + 12;
  viser({ dist: distPour(etend, haut + SOCLE, 1.2, d.vol ? 1.5 : 1.9), cible: new V3(0, SOCLE + (d.vol ? leve : haut * .45), 0), el: .16 });
  consigne('Bravo ! Le squelette est debout. Fais-le tourner avec ton doigt.', ['👆', '🔄']);
  await bouton('Réveille-le ! ✨');
  if (jeton !== etat.jeton) return;
  await vie(id, st);
};

/** Le squelette se couvre de chair, le musée s'efface, l'animal marche dans son paysage. */
async function vie(id, st) {
  const a = A[id], d = ANIMAUX[id], age = etat.age, jeton = etat.jeton;
  document.body.dataset.etape = 'vie';
  $('consigne').hidden = true;
  const m = a.chair.material;
  m.alphaHash = true; m.opacity = 0; m.needsUpdate = true;
  st.add(a.racine);
  a.act.repos.reset().play();
  Son.eveil();
  const centre = () => new V3(st.position.x + a.cx, st.position.y + (d.vol ? 0 : a.H / 2), 0);
  const fondOs = x => { mat.os.alphaHash = x < 1; mat.os.opacity = x; mat.os.needsUpdate = true; };
  await anime(2.4, k => {
    m.opacity = k;
    if (k > .45 && mat.os.opacity === 1) fondOs(.999);
    if (k > .45) mat.os.opacity = Math.max(.02, 1 - (k - .45) / .5);
    if (Math.random() < .7) etincelles(3, centre().add(scn.position), new V3(a.L * .9, a.H, a.W), Math.max(.3, a.L * .04));
  }, k => k);
  if (jeton !== etat.jeton) return;
  m.alphaHash = false; m.opacity = 1; m.needsUpdate = true;
  for (const n in a.os) a.os[n].visible = false;
  fondOs(1);
  // le musée s'efface
  const k0 = borne(a.L / 26, .32, 1);
  const R = d.vol ? 7 : Math.max(3.5, a.L * .62);
  paysage.scale.setScalar(d.vol ? .45 : k0); paysage.position.set(0, -.04, -R);
  const y0 = st.position.y, y1 = d.vol ? 4.2 : 0;
  await anime(2.2, k => {
    ambiance(borne(k, .001, .999));
    st.position.y = y0 + (y1 - y0) * doux(k);
    for (const o of scn.children) if (o !== pivot && o !== st) o.visible = k < .5;
  });
  if (jeton !== etat.jeton) return;
  ambiance(1); socle.visible = false;
  // il marche en rond (ou vole en cercle) ; la caméra le suit
  var pivot = new THREE.Group(); pivot.position.set(0, 0, -R); scn.add(pivot);
  pivot.add(st); st.position.set(-a.cx, y1, R);
  if (d.vol) st.rotation.x = -.22;
  const cadence = d.vol ? 1 : .6;
  const vitesse = d.vol ? 5.5 : 4 * Math.sin(d.pas) * d.jambe / (a.act.marche.getClip().duration / cadence);
  a.act.marche.reset().setEffectiveTimeScale(cadence).play(); a.act.repos.crossFadeTo(a.act.marche, 1.2, false);
  maj.add(dt => { pivot.rotation.y += vitesse / R * dt; });
  const pm = new V3();
  vue.suit = () => { pivot.updateMatrixWorld(); pm.set(0, y1 + (d.vol ? .2 : a.H * .5), R).applyMatrix4(pivot.matrixWorld); return pm.clone(); };
  eclaire(new V3(0, 0, -R), R + a.L * .6);
  vue.libre = true; vue.auto = .1; vue.dmin = a.L * .5; vue.dmax = a.L * 3 + 14;
  const large = innerWidth >= innerHeight;
  viser({ az: vue.b.az, el: d.vol ? .12 : .14, dist: distPour(a.L * (d.vol ? 1.6 : 1), a.H, large ? 1.75 : 1.4, large ? 2.5 : 4) });
  if (!d.vol) Son.appel();
  geste.touche = () => { Son.appel(); };
  // la fiche
  $('ficheNom').textContent = d.nom;
  $('ficheFaits').innerHTML = '';
  for (const [ico, t] of (age === 4 ? d.faits4 : d.faits7)) { const li = document.createElement('li'); li.innerHTML = `<i>${ico}</i><span></span>`; li.lastChild.textContent = t; $('ficheFaits').append(li); }
  $('fiche').hidden = false;
  dire((age === 4 ? d.vie4 : d.vie7) + ' Ses couleurs sont imaginées : personne n’a jamais vu sa vraie peau.');
  await bouton('Continuer ➜');
}

// ------------------------------------------------------------------ étape : toucher le bon animal
function boiteEcran(o) {
  const b = new THREE.Box3().setFromObject(o), r = { x0: 1e9, y0: 1e9, x1: -1e9, y1: -1e9 };
  for (const x of [b.min.x, b.max.x]) for (const y of [b.min.y, b.max.y]) for (const z of [b.min.z, b.max.z]) {
    const p = ecran(new V3(x, y, z)); r.x0 = Math.min(r.x0, p.x); r.x1 = Math.max(r.x1, p.x); r.y0 = Math.min(r.y0, p.y); r.y1 = Math.max(r.y1, p.y);
  }
  return r;
}
function anneau(r) {
  const m = new THREE.Mesh(new THREE.RingGeometry(r * .82, r, 40), new THREE.MeshBasicMaterial({ color: 0xffd34d, transparent: true, opacity: .85, depthWrite: false, side: THREE.DoubleSide }));
  m.rotation.x = -Math.PI / 2; m.position.y = .06; return m;
}
ETAPES.touche = async function (e) {
  const age = etat.age, jeton = etat.jeton;
  ambiance(1);
  for (let mi = 0; mi < e.manches.length; mi++) {
    const M = e.manches[mi];
    if (mi) await fondu(() => { const j = etat.jeton; nettoieScene(); etat.jeton = j; });
    if (jeton !== etat.jeton) return;
    const tourneY = -.55;
    let x = 0; const places = [];
    const ref = 7;
    for (const id of M.animaux) {
      const a = A[id], d = ANIMAUX[id];
      const s = M.echelle === 'vraie' ? 1 : ref / (id === 'pteranodon' ? a.W : Math.sqrt(a.L * a.H * 2.2));
      const emp = (a.L * Math.cos(tourneY) + a.W * Math.abs(Math.sin(tourneY))) * s * (id === 'pteranodon' ? .8 : 1);
      const h = new THREE.Group();
      h.add(a.racine); a.racine.position.set(-a.cx, d.vol ? 1.6 / s + (M.echelle === 'vraie' ? .6 : 0) : 0, 0);
      h.scale.setScalar(s); h.rotation.y = tourneY;
      const ecart = .6;
      h.position.x = x + emp / 2; x += emp + ecart;
      scn.add(h); a.act.repos.reset().play(); a.act.repos.time = Math.random() * 3;
      places.push({ id, h, emp, haut: a.H * s + (d.vol ? 1.6 : 0) });
    }
    const larg = x - .6, hmax = Math.max(...places.map(p => p.haut));
    for (const p of places) p.h.position.x -= larg / 2;

    eclaire(new V3(0, 0, 0), larg * .6 + 2);
    const large = innerWidth >= innerHeight;
    viser({ az: 0, el: .11, dist: distPour(larg, hmax, 1.02, large ? 2.1 : 3), cible: new V3(0, hmax * .5, 0) }, true);
    posePaysage(Math.max(.4, (vue.dist + 3) / 20), false);
    consigne(M.q, e.img);
    let err = 0, fait;
    const gagne = new Promise(r => fait = r);
    window.__jeu.cibles = () => places.map(p => { const b = boiteEcran(p.h); return { id: p.id, x: (b.x0 + b.x1) / 2, y: (b.y0 + b.y1) / 2, bon: p.id === M.cible }; });
    geste.touche = (px, py) => {
      let choisi = null, dm = 1e9;
      for (const p of places) {
        const b = boiteEcran(p.h), mx = 14;
        if (px > b.x0 - mx && px < b.x1 + mx && py > b.y0 - mx && py < b.y1 + mx) { const dd = Math.abs(px - (b.x0 + b.x1) / 2); if (dd < dm) { dm = dd; choisi = p; } }
      }
      if (!choisi) return;
      if (choisi.id === M.cible) {
        geste.touche = null; Son.oui(); aide('');
        const y0 = choisi.h.position.y;
        anime(.7, k => { choisi.h.position.y = y0 + Math.sin(k * Math.PI) * choisi.haut * .12; }, k => k);
        etincelles(30, choisi.h.position.clone().add(new V3(0, choisi.haut / 2, 0)), new V3(choisi.emp, choisi.haut, 2), Math.max(.3, larg * .02));
        consigne(M.bravo, e.img);
        setTimeout(fait, calme ? 2600 : 1200 + M.bravo.length * 62);
      } else {
        err++; Son.oups();
        const r0 = choisi.h.rotation.y;
        anime(.5, k => { choisi.h.rotation.y = r0 + Math.sin(k * Math.PI * 3) * .08; }, k => k);
        const autre = ANIMAUX[choisi.id], bon = ANIMAUX[M.cible];
        aide(M.echelle === 'vraie' ? 'Regarde bien les deux animaux, de la tête à la queue. ' + M.q.replace('Touche', 'Cherche')
          : 'Ça, c’est ' + autre.le + '. ' + bon.indice);
        if (err >= 2) { const p = places.find(p => p.id === M.cible), an = anneau(p.emp * .5); an.position.x = p.h.position.x; scn.add(an); maj.add((dt, t) => { an.material.opacity = .5 + .4 * Math.sin(t * 5); }); }
      }
    };
    await gagne;
    if (jeton !== etat.jeton) return;
  }
};
/** Vide la scène entre deux manches, sans changer d'étape. */
function nettoieScene() { const j = etat.jeton, c = etat.course; nettoie(); etat.jeton = j; etat.course = c; }

// ------------------------------------------------------------------ étape : choisir une réponse
function poseScene(s) {
  const large = innerWidth >= innerHeight;
  if (s.t === 'crane') {             // un crâne sur un petit socle, dans le musée
    ambiance(0);
    const a = A[s.a], o = a.os.crane, g = new THREE.Group();
    o.geometry.computeBoundingBox(); const t = o.geometry.boundingBox.getSize(new V3());
    const k = 3.4 / Math.max(t.x, t.y * 1.3);
    g.add(o); o.position.set(0, 0, 0); g.scale.setScalar(k); g.position.set(0, SOCLE + .9 + t.y * k / 2, 0);
    scn.add(g);
    const tige = new THREE.Mesh(new THREE.CylinderGeometry(.06, .09, 1.4, 8), new THREE.MeshStandardMaterial({ color: 0x8a8f9a, metalness: .6, roughness: .4 }));
    tige.position.y = SOCLE + .5; scn.add(tige);
    poseSocle(2.2, 2.2);
    eclaire(new V3(0, 2, 0), 5);
    viser({ az: .75, el: .06, dist: distPour(t.x * k, t.y * k + 2, 1.5, large ? 2.5 : 3.2), cible: new V3(0, SOCLE + .9 + t.y * k * (large ? .3 : .45), 0) }, true);
    vue.libre = true; vue.auto = .25; vue.dmin = 3; vue.dmax = 20;
    maj.add((dt, t2) => { vue.b.az = .75 + Math.sin(t2 * .5) * .55; });
    vue.auto = 0;
  } else if (s.t === 'animal') {     // l'animal vivant, dans son paysage
    ambiance(1);
    const a = A[s.a], d = ANIMAUX[s.a];
    const y = d.vol ? 3 : 0;
    scn.add(a.racine); a.racine.position.set(-a.cx, y, 0);
    a.act[d.vol ? 'marche' : 'repos'].reset().play();

    eclaire(new V3(0, 0, 0), a.L * .6 + 2);
    viser({ az: .6, el: .12, dist: distPour(d.vol ? a.W : a.L, a.H + y, 1.5, large ? 2.6 : 3.4), cible: new V3(0, y + a.H * (large ? .3 : .5) - (large ? a.H * .15 : 0), 0) }, true);
    posePaysage(Math.max(.4, (vue.dist + 3) / 20), false);
    vue.libre = true; vue.auto = .15; vue.dmin = a.L * .5; vue.dmax = vue.dist * 1.05;
  } else if (s.t === 'taille') {     // l'animal à côté d'un enfant, d'un bus, d'une maison, à la même échelle
    ambiance(1);
    const a = A[s.a], d = ANIMAUX[s.a], y = d.vol ? 9.2 : 0;
    cam.fov = 24; cam.updateProjectionMatrix();          // un téléobjectif : la perspective ne fausse presque plus les longueurs
    scn.add(a.racine); a.racine.position.set(d.vol ? 0 : -a.cx, y, d.vol ? -1 : 0); a.act.repos.reset().play();
    if (d.vol) a.racine.rotation.set(1.0, Math.PI / 2, 0);      // il monte au-dessus du toit, ailes grandes ouvertes face à nous
    const queue = -a.L / 2, tete = a.L / 2;
    const pose = (q, vu = true) => {
      const src = objets[q.quoi], o = q.rang || src.parent !== reserve ? src.clone() : src;
      let p;
      if (q.quoi === 'bus') p = new V3(queue + 6 + (q.rang || 0) * 12.4, 0, a.W / 2 + 3.4);
      else if (q.quoi === 'enfant') p = q.cote === 'dessous' ? new V3(5.2, 0, 1.5) : new V3(tete + .6, 0, a.W / 2 + 1.6);
      else p = d.vol ? new V3(0, 0, -1) : new V3(queue - 5.5, 0, -1.5);
      if (q.quoi === 'enfant') o.rotation.y = -.5;
      o.position.copy(p); o.visible = vu; scn.add(o); return o;
    };
    const posés = (s.avec || []).map(q => pose(q));
    if (!d.vol) regle(queue, tete, a.W / 2 + .9, -a.W / 2 - .4, a.W / 2 + ((s.avec || []).some(q => q.quoi === 'bus') ? 5.2 : 1.4));
    s.plus = (s.apres || []).map(q => pose(q, false));
    const b = new THREE.Box3().setFromObject(a.racine); for (const o of posés) b.union(new THREE.Box3().setFromObject(o));
    for (const q of (s.apres || [])) if (q.quoi === 'bus') b.max.x = Math.max(b.max.x, queue + 12.4 * (q.rang + 1));
    const c = b.getCenter(new V3()), t = b.getSize(new V3());
    eclaire(c.clone().setY(0), t.x * .6 + 2);
    viser({ az: d.vol ? 0 : .14, el: d.vol ? .16 : .36, dist: distPour(t.x + t.z * .2, t.y + t.z * .4, 1.12, large ? 1.9 : 2.6), cible: new V3(c.x, t.y * (large ? .28 : .42), c.z) }, true);
    posePaysage(Math.max(.6, (vue.dist + 3) / 20), false);
    vue.libre = true; vue.dmin = t.x * .4; vue.dmax = vue.dist * 1.05;
  }
}
function options(liste, surChoix) {
  const z = $('choix'); z.innerHTML = ''; z.hidden = false;
  liste.forEach((o, i) => {
    const b = document.createElement('button'); b.type = 'button'; b.className = 'option';
    if (o.img) { const g = new Image(); g.src = o.img; g.alt = ''; b.append(g); }
    else if (o.ico) { const s = document.createElement('span'); s.className = 'ico'; s.textContent = o.ico; b.append(s); }
    const t = document.createElement('span'); t.textContent = o.t; b.append(t);
    b.onclick = () => surChoix(o, b);
    z.append(b);
  });
}
function question(M, images) {
  const jeton = etat.jeton;
  consigne(M.q, images || M.img);
  return new Promise(fait => {
    let err = 0;
    options(M.options, (o, b) => {
      if (jeton !== etat.jeton || b.classList.contains('non') || $('choix').dataset.fini === '1') return;
      if (o.ok) {
        $('choix').dataset.fini = '1'; b.classList.add('oui'); Son.oui(); aide('');
        consigne(M.bravo, images || M.img);
        etincelles(24, vue.cible, new V3(vue.dist * .4, vue.dist * .25, 1), vue.dist * .025);
        fait(err);
      } else {
        err++; b.classList.add('non'); Son.oups();
        aide(o.non || M.non || 'Pas tout à fait. Regarde encore, et essaie une autre réponse.');
      }
    });
    $('choix').dataset.fini = '';
  });
}
const tempsLecture = t => calme ? 3000 : 1300 + t.length * 62;
ETAPES.choix = async function (e) {
  const jeton = etat.jeton;
  for (let mi = 0; mi < e.manches.length; mi++) {
    const M = e.manches[mi];
    if (mi) await fondu(nettoieScene);
    if (jeton !== etat.jeton) return;
    poseScene(M.scene);
    await question(M);
    if (jeton !== etat.jeton) return;
    for (const o of (M.scene.plus || [])) { o.visible = true; const s = o.scale.x; anime(.5, k => o.scale.setScalar(s * (.2 + .8 * k))); Son.clac(); }
    if (mi < e.manches.length - 1) { await attends(tempsLecture(M.bravo)); $('choix').hidden = true; }
    else { await attends(700); $('choix').hidden = true; await bouton('Continuer ➜'); }
    if (jeton !== etat.jeton) return;
  }
};

// ------------------------------------------------------------------ étape : la frise du temps
ETAPES.frise = async function (e) {
  const jeton = etat.jeton;
  const z = $('frise');
  const dessine = () => {
    z.innerHTML = ''; z.hidden = false;
    for (const p of PERIODES) {
      const b = document.createElement('button'); b.type = 'button'; b.className = 'periode'; b.dataset.p = p.cle;
      b.innerHTML = `<b>${p.nom}</b><small>${p.dates}</small><span class="rang"></span>`;
      for (const id of places[p.cle]) { const g = new Image(); g.src = A[id].vignette; g.alt = ANIMAUX[id].nom; b.querySelector('.rang').append(g); }
      z.append(b);
    }
  };
  const places = { trias: [], jurassique: [], cretace: [] }, ordre = PERIODES.map(p => p.cle);
  for (let i = 0; i < e.animaux.length; i++) {
    const id = e.animaux[i], d = ANIMAUX[id];
    if (i) await fondu(nettoieScene);
    if (jeton !== etat.jeton) return;
    poseScene({ t: 'animal', a: id });
    dessine();
    consigne('Quand vivait ' + d.le + ' ? Pose-le sur la frise du temps.', ['⏳', A[id].vignette]);
    await new Promise(fait => {
      z.querySelectorAll('.periode').forEach(b => b.onclick = () => {
        if (jeton !== etat.jeton || z.dataset.fini === '1') return;
        if (b.dataset.p === d.periode) {
          z.dataset.fini = '1'; Son.oui(); aide('');
          places[d.periode].push(id); dessine();
          consigne('Oui ! ' + d.quand, ['⏳', A[id].vignette]);
          fait();
        } else {
          Son.oups(); b.classList.remove('non'); void b.offsetWidth; b.classList.add('non');
          const tot = ordre.indexOf(b.dataset.p) > ordre.indexOf(d.periode);
          aide('Pas tout à fait : ' + d.le + ' vivait ' + (tot ? 'plus tôt, avant cette période. Essaie plus à gauche.' : 'plus tard, après cette période. Essaie plus à droite.'));
        }
      });
      z.dataset.fini = '';
    });
    if (jeton !== etat.jeton) return;
    await attends(tempsLecture(d.quand));
    if (jeton !== etat.jeton) return;
  }
  consigne('La frise est complète ! Le stégosaure avait disparu depuis 80 millions d’années quand le tyrannosaure est né : ils ne se sont jamais rencontrés.', ['⏳', '💡']);
  Son.bravo();
  await bouton('Continuer ➜');
};

// ------------------------------------------------------------------ étape : fouiller au pinceau
ETAPES.fouille = async function (e) {
  const jeton = etat.jeton, a = A[e.a], o = a.os.crane;
  ambiance(1);
  posePaysage(.6, false);
  // le fossile, couché sur le côté et un peu écrasé, comme on le trouve dans la roche
  const fos = new THREE.Group(), couche = new THREE.Group();
  o.geometry.computeBoundingBox(); const bb = o.geometry.boundingBox, t = bb.getSize(new V3()), c0 = bb.getCenter(new V3());
  couche.add(o); o.position.copy(c0).negate(); o.material = mat.fossile;
  couche.scale.set(1, 1, .2); fos.add(couche); fos.rotation.x = -Math.PI / 2;
  const ep = t.z * .2;
  fos.position.set(0, ep / 2 + .02, 0); scn.add(fos);
  const T = Math.max(t.x, t.y) * 1.45, ySable = ep + .06;
  const terre = new THREE.Mesh(new THREE.PlaneGeometry(T, T), new THREE.MeshLambertMaterial({ color: 0x7a5a3e }));
  terre.rotation.x = -Math.PI / 2; terre.position.y = .01; terre.receiveShadow = true; scn.add(terre);
  const bois = new THREE.MeshLambertMaterial({ color: 0xb98a55 });
  for (const [x, z, lx, lz] of [[0, -T / 2, T + .3, .15], [0, T / 2, T + .3, .15], [-T / 2, 0, .15, T + .3], [T / 2, 0, .15, T + .3]]) {
    const m = new THREE.Mesh(new THREE.BoxGeometry(lx * 1.02, ySable + .12, lz), bois); m.position.set(x, (ySable + .12) / 2, z); m.castShadow = true; scn.add(m);
  }
  // le sable : une image qu'on efface là où passe le pinceau
  const N = 256, cv = document.createElement('canvas'); cv.width = cv.height = N;
  const cx = cv.getContext('2d');
  cx.fillStyle = '#e3c58c'; cx.fillRect(0, 0, N, N);
  for (let i = 0; i < 2600; i++) { cx.fillStyle = ['#d2b077', '#efd7a4', '#c9a56c', '#f4e2b8'][i % 4]; cx.globalAlpha = .5; cx.fillRect(Math.random() * N, Math.random() * N, 1 + Math.random() * 3, 1 + Math.random() * 2); }
  cx.globalAlpha = 1;
  const tex = new THREE.CanvasTexture(cv); tex.colorSpace = THREE.SRGBColorSpace;
  const sable = new THREE.Mesh(new THREE.PlaneGeometry(T, T), new THREE.MeshLambertMaterial({ map: tex, alphaTest: .5 }));
  sable.rotation.x = -Math.PI / 2; sable.position.y = ySable; sable.receiveShadow = true; scn.add(sable);
  eclaire(new V3(0, 0, 0), T);
  const large = innerWidth >= innerHeight;
  viser({ az: 0, el: 1.0, dist: distPour(T, T * .86, large ? 1.2 : 1.12, large ? 1.42 : 1.2), cible: new V3(0, 0, large ? -T * .06 : 0) }, true);
  // quelles cases du quadrillage sont au-dessus du fossile ?
  const Gd = 22, masque = new Uint8Array(Gd * Gd), degage = new Uint8Array(Gd * Gd);
  scn.updateMatrixWorld(true);
  const rc = new THREE.Raycaster(); let total = 0;
  for (let i = 0; i < Gd; i++) for (let j = 0; j < Gd; j++) {
    rc.set(new V3((i + .5) / Gd * T - T / 2, 5, (j + .5) / Gd * T - T / 2), new V3(0, -1, 0));
    if (rc.intersectObject(o, false).length) { masque[i + j * Gd] = 1; total++; }
  }
  consigne('Frotte le sable avec ton doigt, comme avec un pinceau, pour dégager le fossile.', ['🖌️', '🦴']);
  const pin = document.createElement('div'); pin.id = 'pinceau'; pin.textContent = '🖌️';
  pin.style.cssText = 'position:fixed;z-index:7;font-size:44px;pointer-events:none;transform:translate(-18%,-88%);display:none;filter:drop-shadow(0 3px 3px rgba(0,0,0,.3))';
  document.body.append(pin);
  const planS = new THREE.Plane(new V3(0, 1, 0), -ySable), rB = N * .085;
  let av = null, nb = 0, dernierGeste = performance.now(), fait, tSon = 0;
  const fini = new Promise(r => fait = r);
  const efface = (u, v) => {
    const g = cx.createRadialGradient(u, v, rB * .35, u, v, rB);
    g.addColorStop(0, 'rgba(0,0,0,1)'); g.addColorStop(1, 'rgba(0,0,0,0)');
    cx.globalCompositeOperation = 'destination-out'; cx.fillStyle = g; cx.beginPath(); cx.arc(u, v, rB, 0, 7); cx.fill(); cx.globalCompositeOperation = 'source-over';
    const gi = u / N * Gd, gj = v / N * Gd, rr = rB / N * Gd * .8;
    for (let i = Math.max(0, Math.floor(gi - rr)); i <= Math.min(Gd - 1, Math.ceil(gi + rr)); i++)
      for (let j = Math.max(0, Math.floor(gj - rr)); j <= Math.min(Gd - 1, Math.ceil(gj + rr)); j++)
        if (!degage[i + j * Gd] && Math.hypot(i + .5 - gi, j + .5 - gj) < rr) { degage[i + j * Gd] = 1; if (masque[i + j * Gd]) nb++; }
  };
  const brosse = (x, y) => {
    const p = new V3(); if (!rai(x, y).intersectPlane(planS, p)) return;
    const u = (p.x + T / 2) / T * N, v = (p.z + T / 2) / T * N;
    pin.style.display = 'block'; pin.style.left = x + 'px'; pin.style.top = y + 'px';
    if (u < -rB || v < -rB || u > N + rB || v > N + rB) { av = null; return; }
    const pas = av ? Math.ceil(Math.hypot(u - av.u, v - av.v) / (rB * .4)) : 1;
    for (let i = 1; i <= pas; i++) efface(av ? av.u + (u - av.u) * i / pas : u, av ? av.v + (v - av.v) * i / pas : v);
    av = { u, v }; tex.needsUpdate = true; dernierGeste = performance.now();
    if (performance.now() - tSon > 90) { tSon = performance.now(); Son.brosse(); etincelles(2, p.setY(ySable + .05), new V3(T * .05, 0, T * .05), T * .035, .4, [.9, .78, .5]); }
    if (nb >= total * .8) fait();
  };
  geste.bas = (x, y) => { av = null; brosse(x, y); return true; };
  geste.bouge = brosse;
  geste.haut = () => { av = null; pin.style.display = 'none'; };
  let degagé = false;
  maj.add(() => {
    if (!degagé && performance.now() - dernierGeste > 8000) { dernierGeste = performance.now(); aide(nb > 0 ? 'Continue : il reste du sable sur le fossile. Frotte partout !' : 'Pose ton doigt sur le sable et frotte, comme avec un pinceau.'); }
  });
  window.__jeu.fouille = () => { const a2 = ecran(new V3(-T / 2, ySable, -T / 2)), b2 = ecran(new V3(T / 2, ySable, T / 2)); return { x0: a2.x, y0: a2.y, x1: b2.x, y1: b2.y, reste: 1 - nb / total }; };
  await fini;
  if (jeton !== etat.jeton) return;
  degagé = true; geste.bas = geste.bouge = geste.haut = null; pin.remove(); aide('');
  Son.bravo();
  etincelles(50, new V3(0, ySable, 0), new V3(T, .2, T), T * .05);
  await anime(.8, k => { sable.position.y = ySable - k * .02; cx.globalCompositeOperation = 'destination-out'; cx.fillStyle = 'rgba(0,0,0,.2)'; cx.fillRect(0, 0, N, N); cx.globalCompositeOperation = 'source-over'; tex.needsUpdate = true; });
  if (jeton !== etat.jeton) return;
  sable.visible = false;
  // le fossile se lève, on peut le tourner
  const haut = T * .42;
  anime(1.4, k => { fos.rotation.x = -Math.PI / 2 * (1 - k); couche.scale.z = .2 + .8 * k; fos.position.y = ep / 2 + (haut - ep / 2) * k; });
  viser({ az: .5, el: .22, dist: distPour(T, T * .7, 1.5, large ? 2.3 : 3), cible: new V3(0, haut * (large ? .7 : .9), 0) });
  vue.libre = true; vue.dmin = T * .5; vue.dmax = T * 4;
  maj.add((dt, t2) => { if (!pointeur.tient && !calme) vue.b.az = .5 + Math.sin(t2 * .5) * .5; });
  await attends(calme ? 300 : 1500);
  if (jeton !== etat.jeton) return;
  o.material = mat.os;
  await question({ q: e.q, options: e.options.map(id => ({ t: ANIMAUX[id].nom, img: A[id].vignette, ok: id === e.a, non: e.non })), bravo: e.bravo }, ['🦴', '❓']);
  if (jeton !== etat.jeton) return;
  await attends(700); $('choix').hidden = true;
  await bouton('Continuer ➜');
};

demarre().catch(err => {
  console.error(err);
  $('chargeTxt').textContent = 'Oh, le musée n’a pas pu ouvrir. Vérifie la connexion, puis recharge la page.';
});
