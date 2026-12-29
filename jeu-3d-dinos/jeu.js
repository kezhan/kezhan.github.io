// Le musée des dinosaures — le jeu.
// La scène : une rotonde de musée (ou un paysage d'autrefois), les animaux et leurs squelettes modélisés
// dans Blender (outils/*.py -> modeles/*.glb), three.js pour les dessiner (lib/, copié du paquet npm).
// Une mission est une suite d'étapes : monter un squelette (puis il reprend vie), toucher un animal,
// choisir une réponse, placer sur la frise, fouiller au pinceau.
import * as THREE from '../jeu-3d-chateau/lib/three-gltf.min.js';
import { cherche, repos, petiteImage } from './chargeur.js';
import { ANIMAUX, PERIODES, SALLES, MISSIONS, groupes } from './donnees.js';
import { M9, SALLES9 } from './donnees9.js';
import { creeNature } from '../joueurs/nature3d.js';
import { creeForet } from './foret.js';
import { creeMusee, VITRINES } from './musee.js';
import { creeBac } from './bac.js';
import { creePas } from '../joueurs/pas3d.js';
import { creeAmbiance } from '../joueurs/sons-nature.js';

const $ = id => document.getElementById(id);
const Q = new URLSearchParams(location.search);
const calme = matchMedia('(prefers-reduced-motion: reduce)').matches;
const V3 = THREE.Vector3;
const N = creeNature(THREE, { calme }); let foret = null, salle = null, bac = null;      // le ciel, la brume, l'eau, les plantes : ../joueurs/nature3d.js et foret.js
const SOCLE = 0.5;
const borne = (x, a, b) => Math.max(a, Math.min(b, x));
const doux = t => { t = borne(t, 0, 1); return t * t * (3 - 2 * t); };
const attends = ms => new Promise(r => setTimeout(r, ms));
const VITE = Q.has('vite');             // pour les essais : n'attend pas le temps de lecture
/** Typographie française : espaces insécables devant ! ? ; : et entre un nombre et son unité. */
const typo = t => String(t).replace(/ ([!?;])/g, '\u202f$1').replace(/ :/g, '\u00a0:').replace(/« /g, '«\u00a0').replace(/(\d) (?=\d)/g, '$1\u202f').replace(/ »/g, '\u00a0»')
  .replace(/(\d) (m|mètres?|millions?|bus|ans)(?![a-zà-ÿ])/g, '$1\u00a0$2').replace(/ (➜|✨)/g, '\u00a0$1');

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
// dehors, une forêt humide ; au musée, rien. Des insectes et des grenouilles, oui ; d'oiseaux, seulement au Crétacé
const Air = creeAmbiance(() => Son.actif && Son.ctx); let tAir = 0;
function ambianceSonore() {
  const d = amb.m >= 1, f = foret && foret.nom, a = foret ? foret.averse : 0;
  Air.regle(!d ? {} : f === 'fouille' ? { vent: .6 } : { vent: .3, criquets: .5 * (1 - a), grenouilles: f === 'trias' || f === 'mixte' ? 0 : .6, gouttes: .6, oiseaux: f === 'cretace' ? .5 * (1 - a) : 0, grave: .8, pluie: a });
}
let dernierDit = '';
const parole = { u: null, fin: null };      // la phrase en cours (gardée : sans cela Chrome l'oublie avant la fin)
function dire(t, garde = true) {
  if (garde) dernierDit = t;
  parole.u = parole.fin = null;
  if (!Son.actif || !window.speechSynthesis || !window.SpeechSynthesisUtterance) return;
  try {
    speechSynthesis.cancel();
    const net = t.replace(/[«»]/g, '').replace(/[\u00a0\u202f]/g, ' '), u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(t, net) : net);      // Langues.dit : une autre langue retrouve la phrase écrite, guillemets compris
    u.lang = 'fr-FR'; u.rate = .95;
    const v = speechSynthesis.getVoices().find(v => /^fr/i.test(v.lang));
    if (v) u.voice = v;
    parole.u = u; parole.fin = new Promise(r => { u.onend = u.onerror = r; });
    speechSynthesis.speak(u);
  } catch (e) { parole.u = parole.fin = null; }
}
const tais = () => { parole.u = parole.fin = null; try { speechSynthesis.cancel(); } catch (e) {} };
/** Laisse le temps de lire (ou d'écouter jusqu'au bout) la phrase qui vient d'être affichée. */
async function lecture(t) {
  if (VITE) return attends(350);
  const n = t.length, fin = parole.fin;
  await Promise.race([Promise.all([attends(1200 + n * 28), fin || attends(1300 + n * 62)]), attends(2600 + n * 95)]);
  if (fin) await attends(450);
}

// ------------------------------------------------------------------ la scène
const toile = $('toile');
function sansGL() {
  document.body.dataset.ecran = 'sansgl';
  for (const id of ['charge', 'accueil', 'plan', 'jeu', 'fin']) $(id).hidden = true;
  $('sansgl').hidden = false;
}
let rendu = null;
try { if (window.MUSEE_GL !== false) rendu = new THREE.WebGLRenderer({ canvas: toile, antialias: true, powerPreference: 'high-performance' }); } catch (e) { rendu = null; }
// Le nombre de points dessinés : jamais plus de 1,75 par point d'écran, ni plus de 2,4 millions en tout (sauf écran géant) ;
// puis la qualité baisse toute seule si l'appareil peine (voir `mesure`).
const qualite = { niveau: Q.has('q') ? +Q.get('q') || 0 : 0, fixe: Q.has('q'), pr: 1, n: 0, somme: 0, attente: 0, vite: 0, montees: 0, ombres: 1024 };
const NIVEAUX = [{ k: 1, ombres: 1024, nature: 1 }, { k: .8, ombres: 1024, nature: .65 }, { k: .65, ombres: 512, nature: .4 }, { k: .5, ombres: 512, nature: .25 }, { k: .5, ombres: 0, nature: 0 }, { k: .4, ombres: 0, nature: 0, bas: .47 }];
function prDeBase() { const d = window.devicePixelRatio || 1; return Math.max(Math.min(d, 1), Math.min(d, 1.75, Math.sqrt(2.4e6 / Math.max(1, innerWidth * innerHeight)))); }
function regleQualite() {
  const Q_ = NIVEAUX[qualite.niveau = borne(qualite.niveau, 0, NIVEAUX.length - 1)];
  qualite.pr = Math.max(Math.min(Q_.bas || .6, prDeBase()), prDeBase() * Q_.k);
  rendu.setPixelRatio(qualite.pr); N.detail(Q_.nature); if (salle) salle.detail(Q_.nature); if (bac) bac.detail(Q_.nature);
  if (Q_.ombres !== qualite.ombres) {
    qualite.ombres = Q_.ombres;
    soleil.castShadow = Q_.ombres > 0;
    if (Q_.ombres) { soleil.shadow.mapSize.set(Q_.ombres, Q_.ombres); if (soleil.shadow.map) { soleil.shadow.map.dispose(); soleil.shadow.map = null; } }
  }
  qualite.n = qualite.somme = qualite.vite = 0; qualite.attente = performance.now() + 700; sale = 4;
}
/** Chaque image dessinée donne sa durée : sous 25 images par seconde, on dessine moins de points, puis des ombres plus simples. */
function mesure(ms) {
  if (qualite.fixe) return;
  const t = performance.now();
  if (t < qualite.attente) return;                               // juste après un changement de scène, les images ne comptent pas
  if (ms > 400) { qualite.n = qualite.somme = 0; return; }      // un à-coup (onglet caché, chargement) non plus
  qualite.somme += ms;
  if (++qualite.n < 10 || (qualite.somme < 1000 && qualite.n < 60)) return;
  const moy = qualite.somme / qualite.n; qualite.n = qualite.somme = 0;
  if (moy > 40 && qualite.niveau < NIVEAUX.length - 1) { qualite.niveau += moy > 90 ? 2 : 1; regleQualite(); taille(); }
  else if (moy < 19 && qualite.niveau > 0 && qualite.montees < 2) { if (++qualite.vite >= 8) { qualite.montees++; qualite.niveau--; regleQualite(); taille(); } }
  else qualite.vite = 0;
}
let sale = 4;                            // nombre d'images à dessiner même si rien ne bouge
if (rendu) {
  rendu.shadowMap.enabled = true;
  rendu.shadowMap.type = THREE.PCFShadowMap;
  rendu.toneMapping = THREE.ACESFilmicToneMapping; rendu.toneMappingExposure = 1.12;
}
const scene = new THREE.Scene();
scene.background = new THREE.Color('#2b2a3a');
const cam = new THREE.PerspectiveCamera(38, 1, .2, 4200);
const hemi = new THREE.HemisphereLight(0xdfe8ff, 0x4a4038, 1.0); scene.add(hemi);
const soleil = new THREE.DirectionalLight(0xfff4dc, 2.6); soleil.castShadow = true;
soleil.shadow.mapSize.set(1024, 1024); soleil.shadow.bias = -.0006; soleil.shadow.normalBias = .04; soleil.shadow.radius = 5;
soleil.shadow.autoUpdate = false;       // l'ombre n'est recalculée qu'une image sur deux (voir `image`) : c'est invisible, et deux fois moins de travail
scene.add(soleil, soleil.target);
const appoint = new THREE.DirectionalLight(0x9ec6ff, .55); scene.add(appoint);
const brume = new THREE.Fog(0xcfe6f2, 70, 460);       // la brume de distance : ses bornes suivent l'échelle du paysage (voir `echellePaysage`)

const mat = {
  os: new THREE.MeshStandardMaterial({ vertexColors: true, roughness: .55 }),
  fossile: new THREE.MeshStandardMaterial({ vertexColors: true, roughness: .8, color: 0xd8c4a0 }),
  peau: new THREE.MeshLambertMaterial({ vertexColors: true }),
  aile: new THREE.MeshLambertMaterial({ vertexColors: true, side: THREE.DoubleSide }),
  objet: N.habille(new THREE.MeshStandardMaterial({ vertexColors: true, roughness: .7 })),
  socle: new THREE.MeshLambertMaterial({ vertexColors: true, side: THREE.DoubleSide }),
  sol: N.habille(new THREE.MeshLambertMaterial({ vertexColors: true }), { grain: true, sorte: true }),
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

function fabriqueCiel() { ciel = N.ciel(3600); scene.add(ciel); }

// l'ambiance : 0 = dans le musée, 1 = dans le paysage. Entre les deux, les murs se dissolvent.
const amb = { m: -1 };
const C = (a, b, t) => new THREE.Color(a).lerp(new THREE.Color(b), t);
function ambiance(m) {
  if (m === amb.m) return;
  sale = 4;
  const entre = m > 0 && m < 1, avant = amb.m > 0 && amb.m < 1;
  amb.m = m;
  paysage.visible = m > 0; ciel.visible = m > 0;
  const change = entre !== avant || mat.socle.alphaHash !== entre;
  if (change) { mat.socle.alphaHash = entre; mat.socle.needsUpdate = true; }
  mat.socle.opacity = 1 - m; musee.visible = m < 1; salle.fond(m, change); if (m > 0) salle.objets.visible = false;
  const f = m >= 1 ? brume : null;
  scene.fog = f;
  hemi.color.copy(C('#ffe8cc', '#e2f0ea', m)); hemi.groundColor.copy(C('#6a4c36', '#7f9468', m)); hemi.intensity = 1.0 + .75 * m;
  soleil.color.copy(C('#ffe6bc', '#ffeec0', m)); soleil.intensity = 2.9 + .8 * m; if (portee) eclaire(soleil.target.position.clone(), portee);
  appoint.intensity = .55 - .25 * m;
}
let portee = 10;
function eclaire(centre, r) {      // le soleil suit ce qu'on regarde, l'ombre couvre un rayon r
  portee = r;
  soleil.target.position.copy(centre);
  // au musée, les projecteurs ; dehors, le soleil bas derrière les arbres
  soleil.position.copy(centre).add(new V3(.42, 1, .5).lerp(N.U.nSoleil.value.clone().multiplyScalar(1.17), Math.max(0, amb.m)).multiplyScalar(r * 2.4));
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
  placeCam(); sale = 4;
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
  const w = Math.max(1, window.innerWidth), h = Math.max(1, window.innerHeight);
  const pr = Math.max(Math.min(NIVEAUX[qualite.niveau].bas || .6, prDeBase()), prDeBase() * NIVEAUX[qualite.niveau].k);
  if (Math.abs(pr - qualite.pr) > .01) { qualite.pr = pr; rendu.setPixelRatio(pr); }
  rendu.setSize(w, h, false); cam.aspect = w / h; cam.updateProjectionMatrix(); sale = 4;
}
let recadre = null;                      // l'étape en cours sait se recadrer quand l'écran change de taille ou tourne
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
  etinc.vivantes = true;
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
const charge = async (nom, partie) => chargeur.parseAsync(await cherche('modeles/' + nom + '.' + partie + '.glb.gz'), '');
/** Les modèles sont rangés en nombres courts (outils/alleger.py) : on remet les positions en mètres. */
function deplie(racine) {
  racine.traverse(o => {
    const g = o.geometry, q = g && g.userData.q;
    if (!q || g.userData.deplie) return;
    const p = g.attributes.position, f = new Float32Array(p.count * 3);
    for (let i = 0; i < p.count; i++) { f[i * 3] = q[0] + p.getX(i) * q[3]; f[i * 3 + 1] = q[1] + p.getY(i) * q[4]; f[i * 3 + 2] = q[2] + p.getZ(i) * q[5]; }
    g.setAttribute('position', new THREE.BufferAttribute(f, 3)); g.userData.deplie = true;
    g.computeBoundingBox(); g.computeBoundingSphere();
  });
  return racine;
}
function installeDecor(g) {
  const d = deplie(g.scene);
  const prends = n => d.getObjectByName(n);
  socle = prends('socle'); socle.material = mat.socle; socle.receiveShadow = true; monde.add(socle);
  // la rotonde, ses vitrines et ses visiteurs (musee.js)
  salle = creeMusee(THREE, N, { calme }); salle.detail(NIVEAUX[qualite.niveau].nature); musee.add(salle.salle); monde.add(salle.objets); salle.objets.visible = false;
  // le paysage : le sol du modèle, et tout ce qui y pousse (foret.js)
  const sol = prends('sol'); sol.material = mat.sol; sol.receiveShadow = true; paysage.add(sol);
  foret = creeForet(THREE, N, paysage, sol); N.detail(NIVEAUX[qualite.niveau].nature);
  for (const n of ['enfant', 'bus', 'maison']) { const o = prends(n); o.material = mat.objet; o.castShadow = true; objets[n] = o; reserve.add(o); }
}
function installeAnimal(id, g) {
  deplie(g.scene);
  const a = { id, os: {}, racine: new THREE.Group() };
  const animal = g.scene.getObjectByName('animal');
  a.racine.add(animal); reserve.add(a.racine);
  // la peau garde l'image de ses motifs (rayures, taches, écailles), qui multiplie les couleurs peintes sur les sommets
  animal.traverse(o => { if (o.isMesh) { const peau = o.material.map; o.material = (id === 'pteranodon' ? mat.aile : mat.peau).clone(); if (peau) o.material.map = peau; N.habille(o.material, { peau: { finesse: id === 'pteranodon' ? 1.2 : .55, force: .34 } }); o.frustumCulled = false; o.castShadow = true; o.receiveShadow = false; a.chair = o; } });
  a.paupieres = []; animal.traverse(o => { if (o.isBone && /^paupiere/.test(o.name)) a.paupieres.push(o); });
  if (!ANIMAUX[id].vol) { a.deux = id === 'trex' || id === 'plateosaure'; a.pieds = creePas(THREE, a.racine, a.chair, { appui: a.deux ? .6 : .64, leve: a.deux ? .16 : .11, ne: a.deux ? /_av/ : null, decale: (av, dr) => dr * .5 + av * .25 }); }
  a.animal = animal; a.y0 = animal.position.y; a.avance = null;
  a.tClin = 1 + Math.random() * 3; a.clin = 0;
  const b = new THREE.Box3().setFromObject(a.chair);
  a.boite = b; a.L = b.max.x - b.min.x; a.H = b.max.y - Math.min(0, b.min.y); a.W = b.max.z - b.min.z; a.cx = (b.max.x + b.min.x) / 2; a.ymin = b.min.y;
  a.mix = new THREE.AnimationMixer(animal);
  a.act = {}; for (const c of g.animations) a.act[c.name] = a.mix.clipAction(c);
  // la tête et le cou, pour le regard : seulement les os que toutes les animations remettent en place à chaque image
  animal.updateMatrixWorld(true); a.nuque = []; const qr = animal.getWorldQuaternion(new THREE.Quaternion()).invert();
  animal.traverse(o => { if (o.isBone && /^(cou\d|tete)$/.test(o.name) && g.animations.every(c => c.tracks.some(t => t.name === o.name + '.quaternion'))) { const p = o.parent.getWorldQuaternion(new THREE.Quaternion()).premultiply(qr); a.nuque.push({ o, p, i: p.clone().invert() }); } });
  a.regard = 0; a.tRegard = Math.random() * 9;
  for (const o of [...g.scene.children]) if (o.name.startsWith('os_')) {
    o.material = mat.os; o.castShadow = true; o.userData.maison = o.position.clone();
    a.os[o.name.slice(3)] = o; reserve.add(o);
  }
  A[id] = a;
  a.vignette = vignette(id);
}

// Le décor et le tyrannosaure de l'entrée d'abord ; les autres animaux arrivent pendant que l'enfant choisit son âge.
let tous = null, tousPrets = false;
async function demarre() {
  regleQualite(); taille(); fabriqueCiel(); fabriqueEtincelles();
  let faits = 0;
  const avance = sur => g => { $('jauge').style.width = (++faits / sur * 100) + '%'; return g; };
  const [dec, rex] = await Promise.all([charge('decor', 'entree').then(avance(2)), charge('trex', 'entree').then(avance(2))]);
  installeDecor(dec); installeAnimal('trex', rex);
  const autres = Object.keys(ANIMAUX).filter(id => id !== 'trex');
  faits = 0; $('jauge').style.width = '0%';
  tous = Promise.all(autres.map(id => charge(id, 'suite').then(avance(autres.length)))).then(async L => {
    for (const [i, id] of autres.entries()) { await repos(); installeAnimal(id, L[i]); }      // un à la fois : le doigt reste servi
    tousPrets = true;
  });
  tous.catch(() => {});
  window.addEventListener('resize', () => { taille(); if (recadre) recadre(); placeCam(); });
  document.addEventListener('visibilitychange', () => { document.hidden ? pause() : reprise(); });
  window.addEventListener('pagehide', tais);
  // l'affichage 3D peut se perdre (tablette qui manque de mémoire) : s'il ne revient pas tout seul, on propose de recharger
  let tPerte = 0;
  toile.addEventListener('webglcontextlost', e => { e.preventDefault(); clearTimeout(tPerte); tPerte = setTimeout(() => { $('panne').hidden = false; }, 2500); });
  toile.addEventListener('webglcontextrestored', () => { clearTimeout(tPerte); $('panne').hidden = true; sale = 8; });
  $('recharge').onclick = $('recharge2').onclick = () => location.reload();
  branche();
  window.__jeu = { etat, A, marche, vue, get salle() { return salle; }, THREE, cam, scene, rendu, qualite, soleil, anims: () => anims.length, get ips() { return ips; }, get dessinees() { return nDessin; }, get dessins() { return rendu.info.render; }, get pret() { return tousPrets; } };
  const age = +Q.get('age'), mi = +Q.get('m');
  if (SERIES.includes(age) && MISSIONS[age][mi - 1]) { serie(age); joue(mi - 1); } else accueil();
  reprise();
}

/** Les yeux clignent de temps en temps : la paupière (une demi-boule cachée dans l'œil) grossit un instant et le recouvre. */
function cligne(a, dt) {
  if (!a.paupieres.length) return;
  if (a.clin <= 0 && (a.tClin -= dt) < 0 && !calme) { a.clin = .2; a.tClin = 2.2 + Math.random() * 3.5; }
  const f = a.clin > 0 ? Math.sin(Math.PI * (1 - (a.clin -= dt) / .2)) : 0;
  for (const p of a.paupieres) p.scale.setScalar(1 + 1.45 * Math.max(0, f));
}
/** De temps en temps, il tourne la tête vers nous, puis regarde ailleurs. */
const qy = new THREE.Quaternion(), qz = new THREE.Quaternion(), HAUT = new V3(0, 1, 0), oeil = new V3();
/** Il marche pour de bon : chaque pied reste où il s'est posé (../joueurs/pas3d.js). `devant(s)` : la place de l'animal dans s secondes. Rend sa vitesse, en mètres par seconde. */
function marche(a, d, cadence, devant) {
  const clip = a.act.marche.getClip().duration, T = clip / cadence, appui = a.deux ? .6 : .64;
  a.avance = dt => { a.animal.position.y = a.y0 - a.pieds.pose(dt, { ph: a.act.marche.time / clip - .5 + appui / 2, T, devant }); };
  return 1.7 * Math.sin(d.pas) * d.jambe / (appui * T);
}
function regarde(a, dt) {
  if (!a.nuque.length || calme) return;
  a.tRegard += dt; a.racine.worldToLocal(oeil.copy(cam.position)); let v = Math.atan2(-oeil.z, oeil.x); if (Math.abs(v) > 2.3) v = 0;
  v = borne(v, -.75, .75) * doux((Math.sin(a.tRegard * .45) + .25) * 2) + Math.sin(a.tRegard * .8) * .08; a.regard += (v - a.regard) * Math.min(1, dt * 1.5);
  qy.setFromAxisAngle(HAUT, a.regard / a.nuque.length);
  for (const n of a.nuque) n.o.quaternion.premultiply(qz.copy(n.i).multiply(qy).multiply(n.p));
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
  rendu.shadowMap.enabled = false;
  const url = petiteImage(rendu, w, h, () => rendu.render(s, c), 'image/jpeg', .85);
  rendu.shadowMap.enabled = true;
  reserve.add(a.racine);
  if (tourne) { placeCam(); rendu.render(scene, cam); }       // la toile ne doit pas rester sur la vignette, même une image
  return url;
}

// ------------------------------------------------------------------ la boucle
let tourne = false, dernier = 0, ips = 0, nImg = 0, tIps = 0, nDessin = 0, tDessin = -1e9, suivi = false;
const maj = new Set();                  // ce que l'étape en cours met à jour à chaque image (rend `false` si rien n'a bougé)
/** Une image. On ne redessine que si quelque chose a bougé (ou deux fois par seconde, par prudence) : la tablette se repose. */
function image(t) {
  const brut = t - dernier, dt = Math.min(.05, brut / 1000 || 0); dernier = t;
  nImg++; if (t - tIps > 1000) { ips = Math.round(nImg * 1000 / (t - tIps)); nImg = 0; tIps = t; }
  let bouge = sale > 0 || pointeur.tient || anims.length > 0;
  for (const a of anims) {
    if (a.jeton !== etat.jeton) { a.mort = true; continue; }
    a.t += dt; const k = Math.min(1, a.t / a.d);
    a.f(a.courbe(k), k); if (k >= 1) { a.mort = true; a.fin(); }
  }
  if (anims.length) anims = anims.filter(a => !a.mort);
  for (const f of maj) if (f(dt, t / 1000) !== false) bouge = true;
  for (const id in A) if (A[id].racine.parent !== reserve) { A[id].mix.update(dt); regarde(A[id], dt); if (A[id].avance) A[id].avance(dt); cligne(A[id], dt); bouge = true; }
  // caméra
  if (vue.suit) vue.b.cible.copy(vue.suit());
  if (vue.auto && !calme && !pointeur.tient) vue.b.az += vue.auto * dt;
  const ecart = Math.abs(vue.b.az - vue.az) + Math.abs(vue.b.el - vue.el) + (Math.abs(vue.b.dist - vue.dist) + vue.cible.distanceTo(vue.b.cible)) / Math.max(1, vue.dist);
  if (ecart > 2e-4) {
    const k = 1 - Math.exp(-dt * 3.4);
    vue.az += (vue.b.az - vue.az) * k; vue.el += (vue.b.el - vue.el) * k; vue.dist += (vue.b.dist - vue.dist) * k; vue.cible.lerp(vue.b.cible, k);
    bouge = true;
  }
  // étincelles
  if (etinc.vivantes) {
    let reste = false;
    for (let i = 0; i < NB_ET; i++) if (etinc.vie[i] > 0) {
      etinc.vie[i] -= dt;
      for (let j = 0; j < 3; j++) etinc.pos[i * 3 + j] += etinc.vit[i * 3 + j] * dt;
      if (etinc.vie[i] <= 0) etinc.pos[i * 3 + 1] = -999;
      else { reste = true; if (etinc.vie[i] < .4) for (let j = 0; j < 3; j++) etinc.col[i * 3 + j] *= .92; }
    }
    etinc.vivantes = reste; bouge = true;
    points.geometry.attributes.position.needsUpdate = true; points.geometry.attributes.color.needsUpdate = true;
  }
  if (!bouge && t - tDessin < 500) { suivi = false; return; }
  placeCam();
  if (amb.m >= 0) foret.image(t / 1000, amb.m >= 1); N.image(dt, cam);
  if (t - tAir > 400) { tAir = t; ambianceSonore(); }
  soleil.shadow.needsUpdate = nDessin % 2 === 0 || sale > 0 || !bouge;
  rendu.render(scene, cam);
  if (suivi) mesure(brut);
  suivi = true; tDessin = t; nDessin++; if (sale > 0) sale--;
}
function pause() { tourne = false; suivi = false; pointeur.tient = false; rendu.setAnimationLoop(null); tais(); if (Son.ctx) Son.ctx.suspend(); }
function reprise() { if (tourne || document.hidden) return; tourne = true; dernier = performance.now(); sale = 4; rendu.setAnimationLoop(image); }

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
    ambianceSonore(); if (!Son.actif) tais(); else Son.toc();
  };
  $('redire').onclick = () => { if (dernierDit) dire(dernierDit); };
  $('versPlan').onclick = () => { Son.toc(); plan(); };
  $('versVisite').onclick = () => { Son.pret(); Son.toc(); visite(); };
  $('finVisite').onclick = () => { Son.toc(); accueil(); };
  $('changerAge').onclick = () => { Son.toc(); accueil(); };
  document.querySelectorAll('.age').forEach(b => b.onclick = () => { Son.pret(); Son.toc(); serie(serieDe(+b.dataset.age)); plan(); });
  for (const [s, n] of [['.plusFacile', -1], ['.plusDifficile', 1]]) document.querySelector(s).onclick = () => { Son.toc(); serie(SERIES[borne(SERIES.indexOf(etat.age) + n, 0, 2)]); plan(); };
}

// ------------------------------------------------------------------ l'interface
const etat = { age: 0, mission: -1, jeton: 0 };
// La progression : { "4": [missions réussies], "7": [...] } sous la clé « musee-dinos ». Si le navigateur refuse de
// garder quoi que ce soit (navigation privée stricte), on la garde en mémoire, le temps de la visite.
let memoire = null;

// la série de l'enfant : deux portes, trois séries ; la seconde ouvre la difficile quand le niveau (joueurs.js) le permet ou que la série 7 est finie
MISSIONS[9] = M9; SALLES[9] = SALLES9;
const JR = window.Joueurs, SERIES = [4, 7, 9];
const cran = () => { try { return (JR && JR.actif() && JR.difficulte()) || 0; } catch (e) { return 0; } };
const serieDe = p => p === 7 && (cran() >= 8.8 || faites(7).length >= MISSIONS[7].length || (cran() >= 8.2 && faites(9).length)) ? 9 : p;
const serie = a => { etat.age = a; document.body.dataset.serie = a; };
let faute = false;                       // un seul avis par étape : la première erreur, ou la réussite sans erreur ; jamais pour une mission déjà réussie
function avis(juste) {
  if (juste ? faute : faute || !(faute = true)) return;
  if (etat.mission < 0 || faites(etat.age).includes(etat.mission)) return;
  try { if (JR && JR.actif()) JR.resultat(juste); } catch (e) {}
}
function faux() { Son.oups(); avis(false); }
function sauve() {
  if (memoire) return memoire;
  let brut = null;
  try { brut = localStorage.getItem('musee-dinos'); } catch (e) { return memoire = {}; }
  try { const s = JSON.parse(brut || '{}'); return s && typeof s === 'object' && !Array.isArray(s) ? s : {}; } catch (e) { return {}; }
}
function faites(age) { const s = sauve(); return Array.isArray(s[age]) ? s[age].filter(i => Number.isInteger(i) && i >= 0 && i < MISSIONS[age].length) : []; }
function note(age, i) {
  const s = sauve(), f = faites(age); if (!f.includes(i)) f.push(i); s[age] = f;
  try { localStorage.setItem('musee-dinos', JSON.stringify(s)); } catch (e) { memoire = s; }
}

function montre(ecranNom) {
  document.body.dataset.ecran = ecranNom; delete document.body.dataset.etape;
  for (const id of ['charge', 'accueil', 'visite', 'plan', 'jeu', 'fin']) $(id).hidden = id !== ecranNom;
  $('versPlan').hidden = !(ecranNom === 'jeu' || ecranNom === 'fin'); $('num').hidden = ecranNom !== 'jeu'; $('redire').hidden = ecranNom !== 'jeu' && ecranNom !== 'visite' && !(etat.age === 4 && (ecranNom === 'plan' || ecranNom === 'fin'));
}
function consigne(txt, images, parle = true, dit = '') {
  $('texte').textContent = typo(txt);
  $('images').innerHTML = '';
  (images || []).forEach((im, i) => {
    if (i) { const f = document.createElement('span'); f.className = 'fleche'; f.textContent = '➜'; $('images').append(f); }
    if (im.startsWith('data:')) { const g = new Image(); g.src = im; g.alt = ''; $('images').append(g); } else $('images').append(im);
  });
  $('consigne').hidden = !txt;
  if (parle && txt) { dire(dit || txt); dernierDit = dit || txt; }
}
let tAide = 0;
function aide(txt, parle = true) {
  clearTimeout(tAide);
  $('aide').hidden = !txt; $('aide').textContent = typo(txt || '');
  const bas = $('consigne').getBoundingClientRect().bottom; $('aide').style.top = txt && bas && etat.age === 9 ? bas + 8 + 'px' : '';      // toujours sous la consigne, même longue
  if (txt && parle) dire(txt, false);
  if (txt) tAide = setTimeout(() => { $('aide').hidden = true; }, 7000);
}
/** Le gros bouton jaune. Si l'enfant ne le touche pas, il se met à battre, et à 4 ans la voix dit quoi faire. */
function bouton(txt, dit) {
  const b = $('suite'), jeton = etat.jeton;
  b.textContent = typo(txt); b.hidden = false; b.classList.remove('appelle');
  Promise.race([parole.fin || attends(0), attends(16000)]).then(() => attends(VITE ? 1e7 : 7000)).then(() => {
    if (jeton !== etat.jeton || b.hidden) return;
    b.classList.add('appelle');
    if (etat.age === 4) dire(dit || 'Touche le gros bouton jaune pour continuer.', false);
  });
  return new Promise(ok => { b.onclick = () => { if (jeton !== etat.jeton) return; Son.toc(); b.hidden = true; ok(); }; });
}
/** Un fondu au blanc ; `f` change la scène au milieu, sauf si l'enfant est parti ailleurs entre-temps. */
async function fondu(f) {
  const c = etat.course, v = $('voile'); v.classList.add('vu'); await attends(calme ? 60 : 300);
  if (c === etat.course) f();
  await attends(60); v.classList.remove('vu');
}

/** Remet la scène à zéro entre deux étapes. */
function nettoie() {
  etat.jeton++; etat.etape = '';
  recadre = null; sale = 4; etinc.vivantes = true; qualite.n = qualite.somme = 0; qualite.attente = performance.now() + 700;
  if (window.__jeu) window.__jeu.pieces = window.__jeu.cibles = window.__jeu.fouille = null;
  maj.clear(); geste.bas = geste.bouge = geste.haut = geste.touche = null; pointeur.pris = false;
  for (const id in A) {
    const a = A[id];
    reserve.add(a.racine); a.racine.position.set(0, 0, 0); a.racine.rotation.set(0, 0, 0); a.racine.scale.setScalar(1);
    a.chair.material.opacity = 1; if (a.chair.material.alphaHash) { a.chair.material.alphaHash = false; a.chair.material.needsUpdate = true; }
    a.mix.stopAllAction(); a.avance = null; a.animal.position.y = a.y0;
    if (mat.os.alphaHash) { mat.os.alphaHash = false; mat.os.opacity = 1; mat.os.needsUpdate = true; }
    for (const n in a.os) { const o = a.os[n]; reserve.add(o); o.position.copy(o.userData.maison); o.rotation.set(0, 0, 0); o.scale.setScalar(1); o.visible = true; o.material = mat.os; }
  }
  for (const n in objets) reserve.add(objets[n]);
  for (const o of [...scn.children]) scn.remove(o);
  scn.position.set(0, 0, 0); if (bac) { bac.jette(); bac = null; }
  salle.objets.visible = false; if (cam.view) cam.clearViewOffset();
  paysage.position.set(0, -.04, 0); echellePaysage(1);
  if (cam.fov !== 38) { cam.fov = 38; cam.updateProjectionMatrix(); }
  socle.visible = false; socle.position.set(0, 0, 0); musee.scale.setScalar(1);
  vue.libre = false; vue.auto = 0; vue.suit = null;
  etinc.vie.fill(0); etinc.pos.fill(-999);
  aide(''); $('choix').hidden = true; $('frise').hidden = true; $('fiche').hidden = true; $('epoques').hidden = true; $('suite').hidden = true; $('suite').classList.remove('appelle'); $('consigne').hidden = true;
  delete document.body.dataset.etape;
  const pin = $('pinceau'); if (pin) pin.remove();
}
/** Le paysage grandit avec le sujet (un diplodocus et un platéosaure y ont la même place) ; la brume suit. */
function echellePaysage(k) { paysage.scale.setScalar(k); brume.near = 30 * k; brume.far = 200 * k; if (foret) foret.echelle(k); }
/** Le paysage prend l'époque des animaux. S'ils n'ont pas vécu ensemble, on le dit, et rien n'y pousse qui ne soit des trois époques. */
function epoque(ids) {
  const P = [...new Set(ids.map(i => ANIMAUX[i].periode))]; foret.epoque(P.length > 1 ? 'mixte' : P[0]);
  $('epoques').hidden = P.length < 2;
}
function posePaysage(k, recule = true) { echellePaysage(k); paysage.position.set(0, -.04, recule ? -12 * k : 0); }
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
  document.querySelector('.age[data-age="7"] span').textContent = serieDe(7) === 9 ? 'Mesures, calculs et longues durées' : 'Fouilles, tailles et frise du temps';
  etat.course = (etat.course || 0) + 1;
  nettoie(); tais(); montre('accueil'); ambiance(0);
  decorAccueil(); touchesVitrines();
}
function decorAccueil(tourne = true) {
  const a = A.trex, st = new THREE.Group();
  for (const n in a.os) st.add(a.os[n]);
  st.position.set(-a.cx, SOCLE, 0); scn.add(st);
  poseSocle(a.L / 2 + 1, a.W / 2 + 1.2);
  eclaire(new V3(0, 2, 0), 9);
  // debout, la caméra recule pour voir tout le squelette : la salle grandit avec elle, sinon on en sortirait
  const cadre = d => {
    const large = innerWidth > innerHeight, dist = distPour(a.L * .9, a.H, 1.25, large ? 1.9 : 2.6);
    agrandisMusee(dist);
    viser({ az: d ? .7 : vue.b.az, el: large ? .1 : .16, dist, cible: new V3(0, SOCLE + a.H * (large ? .52 : .3), 0) }, true);
    vue.dmin = 8; vue.dmax = Math.max(28, dist * 1.05);
  };
  cadre(true); recadre = () => cadre(false);
  vue.auto = tourne ? .1 : 0; vue.libre = true;
  salle.objets.visible = true; if (tourne) maj.add(dt => salle.anime(dt, cam));      // derrière le plan, les visiteurs s'arrêtent aussi
}
/** La vitrine sous le doigt : la plus proche à l'écran, avec de la marge pour les petits doigts. */
function touchesVitrines() {
  geste.touche = (x, y) => {
    let mieux = -1, dm = 1; const t = Math.tan(THREE.MathUtils.degToRad(cam.fov) / 2);
    salle.places.forEach((p, i) => { const c = ecran(p.centre); if (!c.devant) return; const r = Math.max(36, .85 * innerHeight / (2 * t * cam.position.distanceTo(p.centre))), d = Math.hypot(c.x - x, c.y - y) / r; if (d < dm) { dm = d; mieux = i; } });
    if (mieux >= 0) visite(mieux);
  };
  window.__jeu.vitrines = () => salle.places.map(p => ({ id: p.id, ...ecran(p.centre) }));
}
/** La visite : on s'approche d'une vitrine, elle répond par un fait, écrit et dit. Rien n'est noté, il n'y a ni point ni question. */
function visite(i = 0) {
  if (document.body.dataset.ecran !== 'visite') {
    etat.course = (etat.course || 0) + 1; nettoie(); tais(); montre('visite'); ambiance(0); decorAccueil(); touchesVitrines(); vue.auto = 0;
    if (!$('boutons').children.length) VITRINES.forEach((v, k) => { const b = document.createElement('button'), g = new Image(); b.type = 'button'; g.src = vignetteFossile(v.id); g.alt = ''; b.append(g); b.setAttribute('aria-label', v.nom); b.onclick = () => { Son.pret(); visite(k); }; $('boutons').append(b); });
  }
  const p = salle.places[i]; etat.vitrine = i; Son.note(1319, .5, 'sine', .05); Son.note(1976, .6, 'sine', .025, .06);
  $('vitrineNom').textContent = typo(p.nom); $('vitrineDit').textContent = typo(p.dit); [...$('boutons').children].forEach((b, k) => b.setAttribute('aria-pressed', k === i));
  dire(p.nom + '. ' + p.dit);
  recadre = () => {                            // la fiche prend le bas (debout) ou la droite (couché) : la vitrine se met au milieu de ce qui reste
    const L = innerWidth, H = innerHeight, f = $('fichette').getBoundingClientRect(), large = L > H, l = large ? Math.max(120, f.left) : L, h = large ? H : Math.max(120, f.top);
    cam.setViewOffset(L, H, large ? (L - l) / 2 : 0, large ? 0 : (H - h) / 2 - 14, L, H);
    const t = Math.tan(THREE.MathUtils.degToRad(cam.fov) / 2), dist = Math.max(1.25 / (2 * t * h / H), 1.75 / (2 * t * cam.aspect * l / L));
    musee.scale.setScalar(1); viser({ az: Math.PI / 2 - p.a + .22, el: .2, dist, cible: p.centre }); vue.dmin = 1.6; vue.dmax = 9;
  };
  // on arrive par le tour de la salle, jamais à travers le squelette
  const az = Math.PI / 2 - p.a + .22; while (vue.az - az > Math.PI) vue.az -= 2 * Math.PI; while (az - vue.az > Math.PI) vue.az += 2 * Math.PI;
  recadre();
}
function vignetteFossile(id) {
  const o = salle.fossile(id), s = new THREE.Scene(), b = new THREE.Box3().setFromObject(o), c = b.getCenter(new V3()), t = b.getSize(new V3()), r = Math.max(t.x, t.y) * .56;
  s.background = new THREE.Color('#fff8ec'); s.add(o, new THREE.HemisphereLight(0xffffff, 0x9a8a7a, 2.4)); const l = new THREE.DirectionalLight(0xffffff, 2.2); l.position.set(-3, 5, 4); s.add(l);
  const k = new THREE.OrthographicCamera(-r, r, r, -r, -5, 9); k.position.copy(c).add(new V3(.12, .3, 1)); k.lookAt(c);
  const u = petiteImage(rendu, 128, 128, () => rendu.render(s, k), 'image/jpeg', .85); o.geometry.dispose(); placeCam(); rendu.render(scene, cam); return u;
}
function plan() {
  etat.course = (etat.course || 0) + 1;
  nettoie(); tais(); montre('plan'); ambiance(0); decorAccueil(false);      // derrière le plan, le squelette ne tourne pas : rien à redessiner
  const age = etat.age, f = faites(age), M = MISSIONS[age];
  document.querySelector('.plusFacile').hidden = age === 4; document.querySelector('.plusDifficile').hidden = age === 9;
  const suivante = M.findIndex((_, i) => !f.includes(i));
  $('salles').innerHTML = '';
  SALLES[age].forEach((s, k) => {
    const d = document.createElement('div'); d.className = 'salle';
    const finie = [0, 1, 2, 3].every(j => f.includes(k * 4 + j)); if (finie) d.classList.add('finie');
    d.innerHTML = `<h3>${s.nom}</h3><p>${typo(s.quoi)}</p><div class="missions"></div>`;
    for (let j = 0; j < 4; j++) {
      const i = k * 4 + j, b = document.createElement('button');
      b.type = 'button'; b.className = 'mission' + (f.includes(i) ? ' faite' : '') + (i === suivante ? ' suivante' : '');
      b.innerHTML = `<small>${M[i].ico}</small>${i + 1}`;
      b.setAttribute('aria-label', 'Mission ' + (i + 1) + (f.includes(i) ? ', déjà réussie' : ''));
      b.onclick = () => { Son.pret(); Son.toc(); joue(i); };
      d.querySelector('.missions').append(b);
    }
    $('salles').append(d);
  });
  dire(suivante < 0 ? 'Tu as visité tout le musée ! Tu peux rejouer la mission que tu veux.' : 'Touche la mission qui brille.');
}

const ETAPES = {};
async function joue(i) {
  const age = etat.age, mis = MISSIONS[age] && MISSIONS[age][i];
  if (!mis) return;
  etat.mission = i;
  nettoie(); tais();
  const course = etat.course = (etat.course || 0) + 1;
  if (!tousPrets) {            // les derniers squelettes ne sont pas encore arrivés : on patiente devant la jauge
    montre('charge'); $('chargeTxt').textContent = 'Les squelettes arrivent…';
    try { await tous; } catch (e) { return panne(); }
    if (course !== etat.course) return;
  }
  montre('jeu');
  $('num').textContent = 'Mission ' + (i + 1) + ' / ' + MISSIONS[age].length;
  for (const e of mis.etapes) {
    await fondu(() => { nettoie(); montre('jeu'); });
    if (course !== etat.course) return;
    etat.etape = e.t; faute = false;
    await ETAPES[e.t](e);
    if (course !== etat.course) return;
    if (e.t !== 'monte') avis(true);                  // le niveau d'abord, la sauvegarde ensuite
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
  try { if (window.Paquet) adresse = window.Paquet.donner(age === 4 ? '4' : '7', 'musee-dinos-' + age + '-salle-' + (k + 1)); } catch (e) {}
  nettoie(); montre('fin'); ambiance(0); decorAccueil();
  Son.bravo();
  $('finSur').textContent = 'Salle terminée !';
  $('finTitre').textContent = SALLES[age][k].nom;
  const cadeau = adresse ? ' Tu gagnes un paquet de Cartes des sciences !' : '';
  $('finTxt').textContent = typo((tout ? 'Bravo ! Tu as visité tout le musée des dinosaures.' : 'Bravo ! Tu as fini toutes les missions de cette salle.') + cadeau);
  $('paquet').hidden = !adresse; if (adresse) $('paquet').href = adresse;
  $('finSuite').textContent = tout && k === 1 ? 'Revoir le plan' : 'Continuer la visite';
  $('finSuite').onclick = () => { Son.toc(); plan(); };
  dire($('finTxt').textContent + (age === 4 ? ' Touche le gros bouton pour continuer.' : ''));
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
  if (d.vol) poseSocle(1.5, 1.5); else poseSocle(a.L / 2 + 1, a.W / 2 + 1.1);      // l'animal volant tient sur une tige, au-dessus d'un petit socle rond
  if (d.vol) {
    const tige = new THREE.Mesh(new THREE.CylinderGeometry(.04, .07, leve, 8), new THREE.MeshStandardMaterial({ color: 0x8a8f9a, metalness: .6, roughness: .4 }));
    tige.position.set(st.position.x, SOCLE + leve / 2 - .1, 0); tige.castShadow = true; scn.add(tige);
  }
  eclaire(new V3(0, haut / 2, 0), Math.max(a.L, 6) * .62);
  // le ptéranodon se regarde de face et d'un peu haut : ses ailes s'ouvrent alors sur toute la largeur de l'écran
  const tv = Math.tan(THREE.MathUtils.degToRad(cam.fov) / 2), el = d.vol ? .36 : .2, camDir = new V3();
  let large, az, etend, marge;
  const cadreVue = () => {
    large = innerWidth >= innerHeight; marge = large ? .06 : .04;
    az = d.vol ? 1.0 : a.L > 20 ? .3 : large ? .42 : .3;
    etend = a.L * Math.cos(az) + a.W * Math.sin(az);
    const dist = distPour(etend, haut + SOCLE, 1.16, large ? 2.5 : 3.1);
    agrandisMusee(dist);
    viser({ az, el, dist, cible: new V3(0, SOCLE + haut * .5 - 2 * dist * tv * .2, 0) }, true);
    cam.getWorldDirection(camDir);
  };
  cadreVue();

  // les pièces, leurs fantômes sur le socle, et le plateau devant (les os fins du ptéranodon ont un fantôme plus marqué)
  const opFan = (age === 4 ? .26 : .16) * (d.vol ? 1.9 : 1);
  const G = groupes(id, age).map(g => {
    const membres = g.membres.map(n => a.os[n]).filter(Boolean);
    const b = boiteDe(membres), c = b.getCenter(new V3()), t = b.getSize(new V3());
    const grp = new THREE.Group(), fan = new THREE.Group();
    for (const o of membres) {
      grp.add(o); o.position.copy(o.userData.maison).sub(c);
      const f = new THREE.Mesh(o.geometry, mat.fantome.clone()); f.position.copy(o.position); fan.add(f);
    }
    grp.position.copy(c); fan.position.copy(c); st.add(fan, grp);
    fan.traverse(o => { if (o.isMesh) o.material.opacity = opFan; });
    return { nom: g.nom, grp, fan, maison: c, t, place: false, err: 0 };
  });
  const n = G.length;
  const ordre = G.map((_, i) => i).sort(() => Math.random() - .5);
  let tenu = null;
  /** Range sur le plateau, en bas de l'écran, les pièces qui ne sont pas encore posées (aussi quand l'écran tourne). */
  const plateau = () => {
    ordre.forEach((gi, i) => {
      const g = G[gi];
      const rangs = n <= 5 ? 1 : 2, parRang = Math.ceil(n / rangs), col = i % parRang, rg = Math.floor(i / parRang);
      const sx = marge + (col + .5) / parRang * (1 - 2 * marge), sy = rangs === 1 ? (large ? .84 : .8) : .74 + rg * .16;
      const r = rai(sx * innerWidth, sy * innerHeight), p = new V3();
      if (!r.intersectPlane(new THREE.Plane(new V3(0, 1, 0), -.02), p)) return;
      const dp = p.distanceTo(cam.position), visW = 2 * dp * tv * cam.aspect;
      const ext = g.t.x * Math.cos(az) + g.t.z * Math.sin(az);
      g.s0 = Math.min(2.2, visW * (1 - 2 * marge) / parRang * .84 / ext, 2 * dp * tv * (rangs === 2 ? .13 : large ? .2 : .1) / g.t.y);
      g.depart = p.clone().add(new V3(0, g.t.y * g.s0 / 2 + .03, 0)).sub(st.position);
      if (!g.place && !(tenu && tenu.g === g)) { g.grp.position.copy(g.depart); g.grp.scale.setScalar(g.s0); }
    });
    // la lumière couvre aussi le plateau : chaque pièce y pose une vraie ombre
    const loin = Math.max(...G.map(g => g.depart ? Math.hypot(g.depart.x + st.position.x, g.depart.z) + g.t.x * g.s0 * .5 : 0));
    eclaire(new V3(0, haut / 2, 0), Math.max(Math.max(a.L, 6) * .62, loin / 1.25 + .4));
  };
  plateau();
  recadre = () => { cadreVue(); plateau(); };

  const vig = a.vignette;
  consigne(age === 4 ? 'Glisse les os du squelette à leur place.' : 'Remonte le squelette ' + d.le.replace(/^le /, 'du ') + ' : chaque os à sa place.', ['🦴', vig]);
  const tol = () => Math.min(innerWidth, innerHeight) * (age === 4 ? .17 : .1);
  const mondeDe = p => p.clone().add(st.position);
  let dernierGeste = performance.now(), fini;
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
    } else aide('Presque ! Essaie encore : cherche où placer ' + g.nom + '.');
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
      const fort = pulse.has(g), op = fort ? .35 + .3 * Math.sin(t * 6) : opFan;
      g.fan.traverse(o => { if (o.isMesh) { o.material.opacity = op; o.material.color.set(fort ? 0xffe28a : 0xcfe9ff); } });
    }
    // personne ne bouge ? une pièce sautille pour montrer quoi faire
    if (!tenu && performance.now() - dernierGeste > 9000) {
      dernierGeste = performance.now();
      const g = G.find(x => !x.place);
      if (g) { pulse.add(g); anime(.7, k => { if (!g.place && tenu?.g !== g) g.grp.position.y = g.depart.y + Math.sin(k * Math.PI * 2) ** 2 * g.t.y * g.s0 * .25; }); aide('Attrape un os avec ton doigt, et glisse-le sur le squelette.'); }
    }
    return !!tenu || pulse.size > 0;
  });
  window.__jeu.pieces = () => G.filter(g => !g.place).map(g => ({ nom: g.nom, de: ecran(mondeDe(g.grp.position)), vers: ecran(mondeDe(g.maison)) }));

  await termine;
  if (jeton !== etat.jeton) return;
  window.__jeu.pieces = () => [];
  Son.bravo();
  etincelles(60, new V3(0, SOCLE + haut / 2, 0), new V3(a.L * .8, haut, a.W), Math.max(.3, a.L * .04));
  vue.libre = true; vue.auto = .22; vue.dmin = a.L * .4; vue.dmax = a.L * 3 + 12;
  recadre = () => { viser({ dist: distPour(etend, haut + SOCLE, 1.2, d.vol ? 1.5 : 1.9), cible: new V3(0, SOCLE + (d.vol ? leve : haut * .45), 0), el: .16 }); };
  recadre();
  consigne('Bravo ! Le squelette est debout. Fais-le tourner avec ton doigt.', ['👆', '🔄'], true,
    age === 4 ? 'Bravo ! Le squelette est debout. Fais-le tourner avec ton doigt. Puis touche le gros bouton jaune pour le réveiller.' : '');
  await bouton('Réveille-le ! ✨', 'Touche le gros bouton jaune pour réveiller le squelette.');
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
  epoque([id]);
  const k0 = borne(a.L / 26, .32, 1);
  const R = d.vol ? 7 : Math.max(3.5, a.L * .62);
  echellePaysage(d.vol ? .45 : k0); paysage.position.set(0, -.04, -R);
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
  const vitesse = d.vol ? 5.5 : marche(a, d, cadence, s => { const t = pivot.rotation.y; pivot.rotation.y = t + vitesse / R * s; a.racine.updateWorldMatrix(true, false); const M = a.racine.matrixWorld.clone(); pivot.rotation.y = t; a.racine.updateWorldMatrix(true, false); return M; });
  a.act.marche.reset().setEffectiveTimeScale(cadence).play(); a.act.repos.crossFadeTo(a.act.marche, 1.2, false);
  maj.add(dt => { pivot.rotation.y += vitesse / R * dt; });
  const pm = new V3();
  // la caméra vise un peu à côté de l'animal : il reste ainsi à gauche de la fiche (ou dessous, écran debout), jamais derrière
  const tvV = Math.tan(THREE.MathUtils.degToRad(cam.fov) / 2), dec = new V3();
  vue.suit = () => {
    pivot.updateMatrixWorld(); pm.set(0, y1 + (d.vol ? .2 : a.H * .5), R).applyMatrix4(pivot.matrixWorld);
    const large = innerWidth >= innerHeight;
    if (large) pm.addScaledVector(dec.setFromMatrixColumn(cam.matrixWorld, 0), vue.dist * tvV * cam.aspect * .3);
    else pm.addScaledVector(dec.setFromMatrixColumn(cam.matrixWorld, 1), -vue.dist * tvV * .3);      // debout, la fiche est en bas
    return pm.clone();
  };
  eclaire(new V3(0, 0, -R), R + a.L * .6);
  vue.libre = true; vue.auto = .1; vue.dmin = a.L * .5; vue.dmax = a.L * 3 + 14;
  recadre = () => { const large = innerWidth >= innerHeight; viser({ az: vue.b.az, el: d.vol ? .34 : .14, dist: distPour(d.vol ? a.W * 1.15 : a.L, a.H, large ? (a.L > 20 ? 1.2 : 1.5) : 1.12, large ? (d.vol ? 3.4 : 2.1) : 3.2) }); };
  recadre();
  if (!d.vol) Son.appel();
  geste.touche = () => { Son.appel(); };
  // la fiche
  $('ficheNom').textContent = d.nom;
  $('ficheFaits').innerHTML = '';
  for (const [ico, t] of (age === 4 ? d.faits4 : d.faits7)) { const li = document.createElement('li'); li.innerHTML = `<i>${ico}</i><span></span>`; li.lastChild.textContent = typo(t); $('ficheFaits').append(li); }
  $('fichePeau').textContent = typo(age === 4 && d.peau4 || d.peau || ''); $('fichePeau').hidden = !d.peau;
  $('fiche').hidden = false;
  dire((age === 4 ? d.vie4 : d.vie7) + ' Ses couleurs sont imaginées : personne ne l’a jamais vu vivant.');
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
/** Le rectangle qu'un animal occupe à l'écran, au plus juste : les coins de sa propre boîte, tournée avec lui. */
function boiteAnimal(a) {
  const b = a.boite, r = { x0: 1e9, y0: 1e9, x1: -1e9, y1: -1e9 }, v = new V3();
  a.racine.updateWorldMatrix(true, false);
  for (const x of [b.min.x, b.max.x]) for (const y of [Math.min(0, b.min.y), b.max.y]) for (const z of [b.min.z, b.max.z]) {
    const p = ecran(v.set(x, y, z).applyMatrix4(a.racine.matrixWorld)); r.x0 = Math.min(r.x0, p.x); r.x1 = Math.max(r.x1, p.x); r.y0 = Math.min(r.y0, p.y); r.y1 = Math.max(r.y1, p.y);
  }
  return r;
}
function anneau(r) {
  const m = new THREE.Mesh(new THREE.RingGeometry(r * .82, r, 40), new THREE.MeshBasicMaterial({ color: 0xffd34d, transparent: true, opacity: .85, depthWrite: false, side: THREE.DoubleSide }));
  m.rotation.x = -Math.PI / 2; m.position.y = .06; return m;
}
ETAPES.touche = async function (e) {
  const age = etat.age, jeton = etat.jeton;
  for (let mi = 0; mi < e.manches.length; mi++) {
    const M = e.manches[mi];
    if (mi) await fondu(nettoieScene);
    if (jeton !== etat.jeton) return;
    epoque(M.animaux); ambiance(1);
    // Les animaux se présentent de trois quarts. À la même taille (échelle « comme »), ils se placent en quinconce
    // — l'un devant, l'autre derrière — pour être plus grands à l'écran ; en hauteur (tablette debout), ils s'étagent.
    // À leur vraie taille, ils restent côte à côte, à la même distance : la perspective ne doit pas fausser la comparaison.
    const vraie = M.echelle === 'vraie', ref = 7, n = M.animaux.length;
    let tourneY = -.72;
    const places = M.animaux.map(id => {
      const a = A[id], d = ANIMAUX[id];
      const s = vraie ? 1 : ref / (id === 'pteranodon' ? a.W : Math.sqrt(a.L * a.H * 2.2));
      const h = new THREE.Group();
      h.add(a.racine); a.racine.position.set(-a.cx, d.vol ? 1.6 / s + (vraie ? .6 : 0) : 0, 0);
      h.scale.setScalar(s);
      scn.add(h); a.act.repos.reset().play(); a.act.repos.time = Math.random() * 3;
      return { id, h, a, s, emp: 1, haut: a.H * s + (d.vol ? 1.6 : 0) };
    });
    let larg = 0;
    const range = () => {
      const large = innerWidth >= innerHeight;
      tourneY = large ? -.72 : -1.02;                  // debout, l'écran est étroit : les animaux se tournent davantage vers nous
      let x = 0;
      places.forEach((p, i) => {
        p.h.rotation.y = tourneY;
        p.emp = (p.a.L * Math.cos(tourneY) + p.a.W * Math.abs(Math.sin(tourneY))) * p.s * (p.id === 'pteranodon' ? .8 : 1);
        if (vraie) { p.h.position.set(x + p.emp / 2, 0, 0); x += p.emp + .6; }
        else if (large) { p.h.position.set(x + p.emp / 2, 0, (i % 2 ? 1 : -1) * ref * .42); x += p.emp * .87; if (i === n - 1) x += p.emp * .13 + .6; }
        else { p.h.position.set((i % 2 ? 1 : -1) * p.emp * (innerWidth < innerHeight * .6 ? .1 : .22), 0, (i - (n - 1) / 2) * ref * 1.05); x = Math.max(x, p.emp * 1.44 + .6); }
      });
      larg = x - .6;
      if (vraie || large) for (const p of places) p.h.position.x -= larg / 2;
    };
    range();
    const hmax = Math.max(...places.map(p => p.haut));
    recadre = () => {
      range();
      const large = innerWidth >= innerHeight, el = vraie ? .12 : large ? .17 : .34, cible = new V3(0, hmax * .5, 0);
      eclaire(new V3(0, 0, 0), (large || vraie ? larg * .6 : ref * 1.6) + 2);
      // on mesure à l'écran : les animaux remplissent la place libre sous la consigne, sans qu'un museau ni une queue ne sorte
      const haut = $('consigne').hidden ? 70 : $('consigne').getBoundingClientRect().bottom + 6;
      const R = { x0: innerWidth * .025, x1: innerWidth * .975, y0: Math.max(haut, innerHeight * (large ? .25 : .2)), y1: Math.min(innerHeight * (large ? .97 : .95), $('epoques').hidden ? 1e9 : $('epoques').getBoundingClientRect().top - 6) };      // le haut de l'écran reste au ciel et aux lointains
      let dist = distPour(larg, hmax, 1.02, large ? 2.1 : 3);
      const tv = Math.tan(THREE.MathUtils.degToRad(cam.fov) / 2), dr = new V3(), up = new V3();
      for (let k = 0; k < 5; k++) {
        viser({ az: 0, el, dist, cible }, true); scn.updateMatrixWorld(true);
        let x0 = 1e9, x1 = -1e9, y0 = 1e9, y1 = -1e9;
        for (const p of places) { const b = boiteAnimal(p.a); x0 = Math.min(x0, b.x0); x1 = Math.max(x1, b.x1); y0 = Math.min(y0, b.y0); y1 = Math.max(y1, b.y1); }
        const parPx = 2 * dist * tv / innerHeight;
        dr.setFromMatrixColumn(cam.matrixWorld, 0); up.setFromMatrixColumn(cam.matrixWorld, 1);
        cible.addScaledVector(dr, ((x0 + x1) / 2 - (R.x0 + R.x1) / 2) * parPx).addScaledVector(up, -((y0 + y1) / 2 - (R.y0 + R.y1) / 2) * parPx);
        dist *= Math.max((x1 - x0) / (R.x1 - R.x0), (y1 - y0) / (R.y1 - R.y0), .25);
      }
      viser({ az: 0, el, dist, cible }, true);
      posePaysage(Math.max(.4, (vue.dist + 3) / 20), false);
    };
    consigne(M.q, e.img);
    recadre();
    let err = 0, fait;
    const gagne = new Promise(r => fait = r);
    window.__jeu.cibles = () => places.map(p => { const b = boiteAnimal(p.a); return { id: p.id, x: (b.x0 + b.x1) / 2, y: (b.y0 + b.y1) / 2, bon: p.id === M.cible }; });
    geste.touche = (px, py) => {
      let choisi = null, dm = 1e9;
      for (const p of places) {
        const b = boiteAnimal(p.a), mx = 14;
        if (px > b.x0 - mx && px < b.x1 + mx && py > b.y0 - mx && py < b.y1 + mx) { const dd = Math.hypot((px - (b.x0 + b.x1) / 2) / (b.x1 - b.x0), (py - (b.y0 + b.y1) / 2) / (b.y1 - b.y0)); if (dd < dm) { dm = dd; choisi = p; } }
      }
      if (!choisi) return;
      if (choisi.id === M.cible) {
        geste.touche = null; Son.oui(); aide('');
        const y0 = choisi.h.position.y;
        anime(.7, k => { choisi.h.position.y = y0 + Math.sin(k * Math.PI) * choisi.haut * .12; }, k => k);
        etincelles(30, choisi.h.position.clone().add(new V3(0, choisi.haut / 2, 0)), new V3(choisi.emp, choisi.haut, 2), Math.max(.3, vue.dist * .016));
        consigne(M.bravo, e.img);
        lecture(M.bravo).then(fait);
      } else {
        err++; faux();
        const r0 = choisi.h.rotation.y;
        anime(.5, k => { choisi.h.rotation.y = r0 + Math.sin(k * Math.PI * 3) * .08; }, k => k);
        const autre = ANIMAUX[choisi.id], bon = ANIMAUX[M.cible];
        aide(M.echelle === 'vraie' ? 'Regarde bien les deux animaux, de la tête à la queue. ' + M.q.replace('Touche', 'Cherche')
          : 'Ça, c’est ' + autre.le + '. ' + bon.indice);
        if (err >= 2) { const p = places.find(p => p.id === M.cible), an = anneau(p.emp * .5); an.position.x = p.h.position.x; an.position.z = p.h.position.z; scn.add(an); maj.add((dt, t) => { an.material.opacity = .5 + .4 * Math.sin(t * 5); }); }
      }
    };
    await gagne;
    if (jeton !== etat.jeton) return;
  }
};
/** Vide la scène entre deux manches, sans changer d'étape. */
function nettoieScene() { const j = etat.jeton, c = etat.course, e = etat.etape; nettoie(); etat.jeton = j; etat.course = c; etat.etape = e; }

// ------------------------------------------------------------------ étape : choisir une réponse
function poseScene(s) {
  const estLarge = () => innerWidth >= innerHeight;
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
    recadre = () => { const large = estLarge(); viser({ az: .75, el: .06, dist: distPour(t.x * k, t.y * k + 2, 1.5, large ? 2.0 : 2.7), cible: new V3(0, SOCLE + .9 + t.y * k * (large ? .3 : .45), 0) }, true); };
    recadre();
    vue.libre = true; vue.auto = .25; vue.dmin = 3; vue.dmax = 20;
    maj.add((dt, t2) => { vue.b.az = .75 + Math.sin(t2 * .5) * .55; });
    vue.auto = 0;
  } else if (s.t === 'animal') {     // l'animal vivant, dans son paysage
    epoque([s.a]); ambiance(1);
    const a = A[s.a], d = ANIMAUX[s.a];
    const y = d.vol ? 3 : 0;
    scn.add(a.racine); a.racine.position.set(-a.cx, y, 0);
    a.act[d.vol || s.marche ? 'marche' : 'repos'].reset().play();
    s.pied = { x: -a.cx + (a.os.bassin ? a.os.bassin.userData.maison.x : 0), z: a.W / 2 + .35 };

    eclaire(new V3(0, 0, 0), a.L * .6 + 2);
    recadre = () => {
      const large = estLarge();
      // l'animal remplit la place libre entre la consigne et les boutons du bas, même quand il se montre de profil
      const tv = Math.tan(THREE.MathUtils.degToRad(cam.fov) / 2);
      const dist = distPour(d.vol ? a.W : a.L, a.H + (d.vol ? 1.6 : 0), 1.22, large ? 2.5 : 2.8);
      viser({ az: s.profil ? .12 : .6, el: .12, dist, cible: new V3(0, y + a.H * .5 - (large ? .1 : .14) * dist * tv, 0) }, true);
      posePaysage(Math.max(.4, (vue.dist + 3) / 20), false);
      vue.dmin = a.L * .5; vue.dmax = vue.dist * 1.05;
    };
    recadre();
    vue.libre = true; vue.auto = s.profil ? 0 : .15;
  } else if (s.t === 'taille') {     // l'animal à côté d'un enfant, d'un bus, d'une maison, à la même échelle
    epoque([s.a]); ambiance(1);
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
    if (!d.vol && !s.ruban) regle(queue, tete, a.W / 2 + .9, -a.W / 2 - .4, a.W / 2 + ((s.avec || []).some(q => q.quoi === 'bus') ? 5.2 : 1.4));
    s.pied = { x: queue, z: a.W / 2 + .9 };
    s.plus = (s.apres || []).map(q => pose(q, false));
    const b = new THREE.Box3().setFromObject(a.racine); for (const o of posés) b.union(new THREE.Box3().setFromObject(o));
    for (const q of (s.apres || [])) if (q.quoi === 'bus') b.max.x = Math.max(b.max.x, queue + 12.4 * (q.rang + 1));
    const c = b.getCenter(new V3()), t = b.getSize(new V3());
    eclaire(c.clone().setY(0), t.x * .6 + 2);
    recadre = () => {
      const large = estLarge();
      viser({ az: d.vol ? 0 : .14, el: d.vol ? .03 : .36, dist: distPour(t.x + t.z * .2, t.y + t.z * .4, 1.12, large ? 1.9 : 2.6), cible: new V3(c.x, t.y * (large ? .28 : .42), c.z) }, true);
      posePaysage(Math.max(.6, (vue.dist + 3) / 20), false);
      vue.dmin = t.x * .4; vue.dmax = vue.dist * 1.05;
    };
    recadre();
    vue.libre = true;
  }
}
function options(liste, surChoix) {
  const z = $('choix'); z.className = ''; z.innerHTML = ''; z.hidden = false;
  liste.forEach((o, i) => {
    const b = document.createElement('button'); b.type = 'button'; b.className = 'option';
    if (o.img) { const g = new Image(); g.src = o.img; g.alt = ''; b.append(g); }
    else if (o.ico) { const s = document.createElement('span'); s.className = 'ico'; s.textContent = o.ico; b.append(s); }
    const t = document.createElement('span'); t.textContent = typo(o.t); b.append(t);
    b.onclick = () => surChoix(o, b);
    z.append(b);
  });
}
function question(M, images) {
  const jeton = etat.jeton;
  // à 4 ans on ne sait pas lire les boutons : la voix dit aussi les réponses possibles
  consigne(M.q, images || M.img, true, etat.age === 4 ? M.q + ' ' + M.options.map(o => o.t).join(', ou ') + ' ?' : '');
  return new Promise(fait => {
    let err = 0;
    options(etat.age === 9 ? melange(M.options) : M.options, (o, b) => {
      if (jeton !== etat.jeton || b.classList.contains('non') || $('choix').dataset.fini === '1') return;
      if (o.ok) {
        $('choix').dataset.fini = '1'; b.classList.add('oui'); Son.oui(); aide('');
        consigne(M.bravo, images || M.img);
        etincelles(24, vue.cible, new V3(vue.dist * .4, vue.dist * .25, 1), vue.dist * .025);
        fait(err);
      } else {
        err++; b.classList.add('non'); faux();
        aide(o.non || M.non || 'Pas tout à fait. Regarde encore, et essaie une autre réponse.');
      }
    });
    $('choix').dataset.fini = '';
  });
}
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
    if (mi < e.manches.length - 1) await lecture(M.bravo); else await attends(700);
    if (jeton !== etat.jeton) return;                    // l'enfant est reparti au plan : on ne touche plus à rien
    $('choix').hidden = true;
    if (mi === e.manches.length - 1) await bouton('Continuer ➜');
    if (jeton !== etat.jeton) return;
  }
};

// ------------------------------------------------------------------ la série difficile : curseur, frise à l'échelle, chaîne des causes
const melange = l => { const r = l.map(x => [Math.random(), x]).sort((a, b) => a[0] - b[0]).map(x => x[1]); return l.length > 2 && r.every((x, i) => x === l[i]) ? melange(l) : r; };
/** Le curseur : − et + pour le doigt précis, « Vérifier » pour être jugé (bouger n'est jamais une erreur). Rend la valeur vérifiée à `juge`. */
function curseur(e, bouge, juge) {
  const z = $('choix'), nombre = v => typo(String(v).replace(/(\d)(?=(\d{3})+$)/g, '$1 ')) + (e.unite || ''); z.innerHTML = ''; z.hidden = false; z.className = 'regle';
  z.innerHTML = '<div class="curseur"><label for="reglage"></label><output></output><button type="button" class="cran" id="moins" aria-label="Un peu moins">−</button><input type="range" id="reglage"><button type="button" class="cran" id="plus" aria-label="Un peu plus">+</button></div><button type="button" class="gros" id="valide">Vérifier</button>';
  const r = $('reglage'); z.querySelector('label').textContent = e.nom; Object.assign(r, { min: e.min, max: e.max, step: e.pas }); r.value = e.val;
  const maj1 = () => { z.querySelector('output').textContent = nombre(+r.value); bouge(+r.value); sale = 4; };
  r.oninput = maj1; const cran1 = n => () => { r.value = +r.value + n * e.pas; Son.toc(); maj1(); }; $('moins').onclick = cran1(-1); $('plus').onclick = cran1(1);
  etat.bon = e.bon; maj1(); $('valide').onclick = () => juge(+r.value);
}
/** L'objet qui montre la mesure : un ruban au sol (ou une toise debout), une bande rouge ou blanche par mètre. */
function etalon(outil, pied) {
  const g = new THREE.Group(), debout = outil === 'toise', rouge = new THREE.MeshBasicMaterial({ color: 0xd9341f }), blanc = new THREE.MeshBasicMaterial({ color: 0xffffff }), bout = new THREE.MeshBasicMaterial({ color: 0xffc22e }), boite = new THREE.BoxGeometry(1, 1, 1);
  const bandes = []; for (let i = 0; i < 40; i++) { const m = new THREE.Mesh(boite, i % 2 ? blanc : rouge); bandes.push(m); g.add(m); }
  const tete = new THREE.Mesh(boite, bout); g.add(tete); g.position.set(pied.x, 0, pied.z); scn.add(g);
  return metres => {
    bandes.forEach((m, i) => { const l = Math.min(1, metres - i); m.visible = l > .001; if (!m.visible) return; if (debout) { m.scale.set(.16, l, .1); m.position.set(0, i + l / 2, 0); } else { m.scale.set(l, .06, .55); m.position.set(i + l / 2, .05, 0); } });
    if (debout) { tete.scale.set(1.5, .1, .14); tete.position.set(0, metres, 0); } else { tete.scale.set(.16, .9, .7); tete.position.set(metres, .45, 0); }
  };
}
ETAPES.regle = async function (e) {
  const jeton = etat.jeton; poseScene(e.scene); consigne(e.q, e.img);
  const montre1 = e.outil ? etalon(e.outil, e.scene.pied) : () => {}, metres = v => e.outil === 'toise' ? v / 100 : v;
  await new Promise(ok => curseur(e, v => montre1(metres(v)), v => { if (v === e.bon) ok(); else { faux(); aide((v < e.bon ? e.moins : e.plus)(v)); } }));
  if (jeton !== etat.jeton) return;
  await reussi(e);
};
async function reussi(e) {
  const jeton = etat.jeton; $('choix').hidden = $('choix').className !== 'chaine'; Son.oui(); aide(''); consigne(e.bravo, e.img); etincelles(24, vue.cible, new V3(vue.dist * .4, vue.dist * .25, 1), vue.dist * .025);
  await attends(700); if (jeton === etat.jeton) await bouton('Continuer ➜');
}
ETAPES.chaine = async function (e) {
  const jeton = etat.jeton; poseScene(e.scene); consigne(e.q, e.img);
  const z = $('choix'); z.innerHTML = ''; z.hidden = false; z.className = 'chaine'; let n = 0;
  await new Promise(ok => melange(e.cartes).forEach(c => {
    const b = document.createElement('button'), i = document.createElement('i'), s = document.createElement('span'); b.type = 'button'; b.className = 'option'; b.dataset.rang = e.cartes.indexOf(c); s.textContent = typo(c.t); b.append(i, s); z.append(b);
    b.onclick = () => {
      if (jeton !== etat.jeton || b.classList.contains('oui')) return;
      if (e.cartes[n] !== c) { faux(); b.classList.remove('faux'); void b.offsetWidth; b.classList.add('faux'); aide(e.cartes[n].aide); return; }
      b.classList.add('oui'); i.textContent = ++n; aide(''); if (n === e.cartes.length) ok(); else { Son.toc(); dire(c.t, false); }
    };
  }));
  if (jeton === etat.jeton) await reussi(e);
};
/** La frise à l'échelle : chaque période prend sa vraie largeur, et les 66 millions d'années jusqu'à nous aussi. */
ETAPES.ligne = async function (e) {
  const jeton = etat.jeton, z = $('frise'), DEBUT = 252, x = ma => (DEBUT - ma) / DEBUT * 100, bornes = [[252, 201], [201, 145], [145, 66], [66, 0]];
  poseScene({ t: 'animal', a: e.a }); consigne(e.q, ['⏳', A[e.a].vignette]);
  z.className = 'echelle'; z.hidden = false; z.innerHTML = '';
  bornes.forEach(([a, b], i) => { const d = document.createElement('div'); d.className = 'bande'; d.dataset.p = i < 3 ? PERIODES[i].cle : 'apres'; d.style.left = x(a) + '%'; d.style.width = x(b) - x(a) + '%'; d.innerHTML = `<b>${i < 3 ? PERIODES[i].nom : 'Après'}</b><small>${a}</small>`; z.append(d); });
  const pose = (ma, id, cl) => { const d = document.createElement('div'); d.className = 'repere ' + cl; d.style.left = x(ma) + '%'; const g = new Image(); g.src = A[id].vignette; g.alt = ANIMAUX[id].nom; d.append(g); z.append(d); return d; };
  pose(150, 'stegosaure', 'fixe'); const mien = pose(e.val, e.a, 'mien');
  // le curseur va du passé (à gauche) vers aujourd'hui (à droite) : on règle le temps écoulé depuis le début du Trias
  const enMa = v => DEBUT - v;
  await new Promise(ok => {
    curseur({ nom: 'Il y a', unite: '', min: 2, max: 250, pas: 2, val: DEBUT - e.val, bon: DEBUT - e.bon }, v => { mien.style.left = x(enMa(v)) + '%'; $('choix').querySelector('output').textContent = typo(enMa(v) + ' millions d’années'); },
      v => { const ma = enMa(v); if (ma === e.bon) ok(); else { faux(); aide((ma > e.bon ? e.tot : e.tard)(ma)); } });
    $('choix').classList.add('surFrise'); $('moins').setAttribute('aria-label', 'Plus ancien'); $('plus').setAttribute('aria-label', 'Plus récent'); $('moins').textContent = '◀'; $('plus').textContent = '▶';
  });
  if (jeton === etat.jeton) await reussi({ bravo: e.bravo, img: ['⏳', A[e.a].vignette] });
};

// ------------------------------------------------------------------ étape : la frise du temps
ETAPES.frise = async function (e) {
  const jeton = etat.jeton;
  const z = $('frise');
  const dessine = () => {
    z.className = ''; z.innerHTML = ''; z.hidden = false;
    for (const p of PERIODES) {
      const b = document.createElement('button'); b.type = 'button'; b.className = 'periode'; b.dataset.p = p.cle;
      b.innerHTML = `<b>${p.nom}</b><small>${typo(p.dates)}</small><span class="rang"></span>`;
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
          faux(); b.classList.remove('non'); void b.offsetWidth; b.classList.add('non');
          const tot = ordre.indexOf(b.dataset.p) > ordre.indexOf(d.periode);
          aide('Pas tout à fait : ' + d.le + ' vivait ' + (tot ? 'plus tôt, avant cette période. Essaie plus à gauche.' : 'plus tard, après cette période. Essaie plus à droite.'));
        }
      });
      z.dataset.fini = '';
    });
    if (jeton !== etat.jeton) return;
    await lecture('Oui ! ' + d.quand);
    if (jeton !== etat.jeton) return;
  }
  consigne('La frise est complète ! Le stégosaure avait disparu depuis environ 80 millions d’années quand le tyrannosaure est apparu : ils ne se sont jamais rencontrés.', ['⏳', '💡']);
  Son.bravo();
  await bouton('Continuer ➜');
};

// ------------------------------------------------------------------ étape : fouiller au pinceau
ETAPES.fouille = async function (e) {
  const jeton = etat.jeton, a = A[e.a], o = a.os.crane;
  foret.epoque('fouille'); ambiance(1);              // on fouille aujourd'hui : du sable, de l'argile et quelques herbes sèches
  posePaysage(.6, false);
  // le fossile, couché sur le côté et un peu écrasé, comme on le trouve dans la roche
  const fos = new THREE.Group(), couche = new THREE.Group();
  o.geometry.computeBoundingBox(); const bb = o.geometry.boundingBox, t = bb.getSize(new V3()), c0 = bb.getCenter(new V3());
  couche.add(o); o.position.copy(c0).negate(); o.material = mat.fossile;
  couche.scale.set(1, 1, .2); fos.add(couche); fos.rotation.x = -Math.PI / 2;
  const ep = t.z * .2;
  fos.position.set(0, ep / 2 + .02, 0); scn.add(fos);
  const T = Math.max(t.x, t.y) * 1.45, ySable = ep + .06, U = 256;      // U : le carré de sable compté en points, comme le pinceau
  const lebac = bac = creeBac(THREE, { T, haut: ySable, calme, fin: NIVEAUX[qualite.niveau].nature > 0 }); scn.add(lebac.groupe);
  eclaire(new V3(0, 0, 0), T);
  const estLarge = () => innerWidth >= innerHeight;
  recadre = () => { const large = estLarge(); if (bac) bac.cadre(large); viser({ az: 0, el: 1.0, dist: distPour(T, T * .86, large ? 1.2 : 1.22, large ? 1.42 : 1.2), cible: new V3(0, 0, large ? -T * .06 : 0) }, true); };
  recadre();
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
  const planS = new THREE.Plane(new V3(0, 1, 0), -ySable), rB = U * .085;
  let av = null, nb = 0, dernierGeste = performance.now(), fait, tSon = 0, couches = false;
  const fini = new Promise(r => fait = r);
  const efface = (u, v) => {
    lebac.creuse(u / U * T - T / 2, v / U * T - T / 2, rB / U * T);
    const gi = u / U * Gd, gj = v / U * Gd, rr = rB / U * Gd * .8;
    for (let i = Math.max(0, Math.floor(gi - rr)); i <= Math.min(Gd - 1, Math.ceil(gi + rr)); i++)
      for (let j = Math.max(0, Math.floor(gj - rr)); j <= Math.min(Gd - 1, Math.ceil(gj + rr)); j++)
        if (!degage[i + j * Gd] && Math.hypot(i + .5 - gi, j + .5 - gj) < rr) { degage[i + j * Gd] = 1; if (masque[i + j * Gd]) nb++; }
  };
  const brosse = (x, y) => {
    const p = new V3(); if (!rai(x, y).intersectPlane(planS, p)) return;
    const u = (p.x + T / 2) / T * U, v = (p.z + T / 2) / T * U;
    pin.style.display = 'block'; pin.style.left = x + 'px'; pin.style.top = y + 'px';
    if (u < -rB || v < -rB || u > U + rB || v > U + rB) { av = null; return; }
    const pas = av ? Math.ceil(Math.hypot(u - av.u, v - av.v) / (rB * .4)) : 1;
    for (let i = 1; i <= pas; i++) efface(av ? av.u + (u - av.u) * i / pas : u, av ? av.v + (v - av.v) * i / pas : v);
    av = { u, v }; dernierGeste = performance.now();
    if (performance.now() - tSon > 90) { tSon = performance.now(); Son.brosse(); etincelles(2, p.setY(ySable + .05), new V3(T * .05, 0, T * .05), T * .035, .4, [.9, .78, .5]); }
    if (nb >= total * .8) fait();
    else if (!couches && nb > total * .3) { couches = true; aide('Regarde les couleurs : ici, la couche du fond est la plus ancienne !'); }
  };
  geste.bas = (x, y) => { av = null; brosse(x, y); return true; };
  geste.bouge = brosse;
  geste.haut = () => { av = null; pin.style.display = 'none'; };
  let degagé = false;
  maj.add(dt => {
    if (!degagé && performance.now() - dernierGeste > 8000) { dernierGeste = performance.now(); aide(nb > 0 ? 'Continue : il reste du sable sur le fossile. Frotte partout !' : 'Pose ton doigt sur le sable et frotte, comme avec un pinceau.'); }
    return lebac.image(dt);
  });
  window.__jeu.fouille = () => { const a2 = ecran(new V3(-T / 2, ySable, -T / 2)), b2 = ecran(new V3(T / 2, ySable, T / 2)); return { x0: a2.x, y0: a2.y, x1: b2.x, y1: b2.y, reste: 1 - nb / total }; };
  await fini;
  if (jeton !== etat.jeton) return;
  degagé = true; geste.bas = geste.bouge = geste.haut = null; pin.remove(); aide('');
  Son.bravo();
  etincelles(50, new V3(0, ySable, 0), new V3(T, .2, T), T * .05);
  // le reste du sable part au-dessus du fossile ; les bords du trou gardent leurs couches
  const surOs = (x, z) => { const i0 = Math.round((x / T + .5) * Gd - .5), j0 = Math.round((z / T + .5) * Gd - .5); for (let i = -1; i <= 1; i++) for (let j = -1; j <= 1; j++) { const a = i0 + i, b = j0 + j; if (a >= 0 && b >= 0 && a < Gd && b < Gd && masque[a + b * Gd]) return true; } return false; };
  lebac.degage(surOs); await anime(.8, () => {});
  if (jeton !== etat.jeton) return;
  // le fossile se lève, on peut le tourner
  const haut = T * .42; lebac.ote();
  anime(1.4, k => { fos.rotation.x = -Math.PI / 2 * (1 - k); couche.scale.z = .2 + .8 * k; fos.position.y = ep / 2 + (haut - ep / 2) * k; });
  recadre = () => { const large = estLarge(); viser({ az: .5, el: .22, dist: distPour(T, T * .7, 1.5, large ? 2.3 : 3), cible: new V3(0, haut * (large ? .7 : .9), 0) }); };
  recadre();
  vue.libre = true; vue.dmin = T * .5; vue.dmax = T * 4;
  maj.add((dt, t2) => { if (!pointeur.tient && !calme) vue.b.az = .5 + Math.sin(t2 * .5) * .5; });
  await attends(calme ? 300 : 1500);
  if (jeton !== etat.jeton) return;
  o.material = mat.os;
  await question({ q: e.q, options: e.options.map(id => ({ t: ANIMAUX[id].nom, img: A[id].vignette, ok: id === e.a, non: e.non })), bravo: e.bravo }, ['🦴', '❓']);
  if (jeton !== etat.jeton) return;
  await attends(700);
  if (jeton !== etat.jeton) return;
  $('choix').hidden = true;
  await bouton('Continuer ➜');
};

function panne() {
  for (const id of ['accueil', 'plan', 'jeu', 'fin']) $(id).hidden = true;
  document.body.dataset.ecran = 'charge'; $('charge').hidden = false; $('versPlan').hidden = $('num').hidden = $('redire').hidden = true;
  $('chargeTxt').textContent = typo('Oh ! Le musée n’a pas pu ouvrir. Vérifie la connexion, puis touche le bouton.');
  $('recharge').hidden = false; $('recharge').onclick = () => location.reload();
}
if (rendu) demarre().catch(err => { console.warn(err); panne(); });
else sansGL();
