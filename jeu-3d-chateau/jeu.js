// Le château fort — le jeu : l'accueil, les missions, les gestes (tourner, zoomer, toucher), les sons et la voix.
// Le monde en 3D est dans monde.js, ce qu'on apprend dans donnees.js.
// Une mission est une suite d'étapes ; chaque type d'étape a sa petite fonction (touche, perso, choix, pont…).
import { M, THREE, V3, calme, creeRendu, construis, image as imageMonde, taille, posePont, poseHerse, soir, habille, brille, eteins, vise, ecran, regleQualite } from './monde.js';
import { cherche, repos, petiteImage, apresAppui } from './chargeur.js';
import { NOMS, GENS, VUES } from './donnees.js';
import { MISSIONS, SERIES, marche0 } from './marches.js';

const $ = id => document.getElementById(id);
const Q = new URLSearchParams(location.search);
const VITE = Q.has('vite') ? .12 : 1;              // pour les essais automatiques : tout va plus vite
const borne = (x, a, b) => Math.max(a, Math.min(b, x));
const doux = t => { t = borne(t, 0, 1); return t * t * (3 - 2 * t); };
const droit = t => t;
const attends = ms => new Promise(r => setTimeout(r, ms * VITE));
// la typographie française : pas de « ! », « ? », « : » ou « ; » seul en début de ligne, guillemets collés à leur mot,
// et le « e » des siècles en exposant (XIIe)
const LG = window.Langues && Langues.active ? Langues.langue : 'fr';
const typo = t => LG !== 'fr' ? String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;') : String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;')      // une autre langue remplace la phrase entière : pas de balise au milieu
  .replace(/(\d) (?=\d{3}(?!\d)|(?:m|cm|km|kg|t|h|min|s|litres|jours|parts|×|÷)(?![a-zé])|[=+−])/g, '$1\u00a0').replace(/([×÷]) (?=\d)/g, '$1\u00a0').replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/[^\s«(]+-(?:t-)?(?:ils?|elles?|on|tu|ce|les?|la|même|là)(?=[\s\u00a0.,;:?!)]|$)/g, '<span class="uni">$&</span>').replace(/\b([XVI]{2,})e\b/g, '$1<sup>e</sup>');
// « Ça, c'est le donjon. » mais « Ça, ce sont les douves. »
const cEst = (nom, debut = 'Ça') => `${debut}, ${/^les /.test(nom) ? 'ce sont' : 'c’est'} ${nom}.`;

const etat = { ecran: 'charge', age: 0, mi: -1, ei: 0, jeton: 0, geste: null, indice: null, minuteur: 0, type: '', fautes: 0 };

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
  bruit(d = .12, freq = 2400, vol = .1, quand = 0) {
    if (!this.actif) return;
    const c = this.pret(); if (!c) return;
    const n = Math.floor(c.sampleRate * d), b = c.createBuffer(1, n, c.sampleRate), x = b.getChannelData(0);
    for (let i = 0; i < n; i++) x[i] = (Math.random() * 2 - 1) * (1 - i / n);
    const s = c.createBufferSource(), fl = c.createBiquadFilter(), g = c.createGain();
    s.buffer = b; fl.type = 'bandpass'; fl.frequency.value = freq; fl.Q.value = .8; g.gain.value = vol;
    s.connect(fl).connect(g).connect(c.destination); s.start(c.currentTime + quand);
  },
  toc() { this.note(660, .07, 'sine', .08); },
  oups() { this.note(330, .2, 'sine', .11, 0, 262); },
  oui() { [523, 659, 784].forEach((f, i) => this.note(f, .22, 'triangle', .13, i * .09)); },
  bravo() { [392, 523, 659, 784, 1047, 1319].forEach((f, i) => this.note(f, .36, 'triangle', .13, i * .11)); [196, 262].forEach((f, i) => this.note(f, .7, 'sine', .1, i * .33)); },
  chaine() { for (let i = 0; i < 7; i++) { this.bruit(.05, 3200 + Math.random() * 1800, .09, i * .085); this.note(900 + Math.random() * 500, .04, 'square', .025, i * .085); } },
  pierre() { this.note(95, .28, 'sine', .3, 0, 50); this.bruit(.16, 420, .28); },
  bois() { this.note(170, .12, 'triangle', .2, 0, 110); this.bruit(.07, 1100, .14); },
  pas() { this.bruit(.04, 700, .06); },
  eau() { for (let i = 0; i < 6; i++) this.note(500 + Math.random() * 700, .16, 'sine', .05, i * .09, 300 + Math.random() * 300); },
  trompe() { [392, 392, 523].forEach((f, i) => this.note(f, i === 2 ? .6 : .2, 'sawtooth', .06, i * .22)); }
};
let dernierDit = '';
function dire(t, garde = true) {
  if (garde) dernierDit = t;
  if (!Son.actif || !('speechSynthesis' in window)) return;
  try {
    speechSynthesis.cancel();
    const u = new SpeechSynthesisUtterance(t.replace(/[«»]/g, ''));
    u.lang = 'fr-FR'; /* toujours : joueurs/langues.js traduit la phrase et prend la voix de la langue */ u.rate = .95;
    const voix = speechSynthesis.getVoices().filter(v => v.lang.slice(0, 2).toLowerCase() === LG), v = (LG === 'en' && voix.find(v => /GB/i.test(v.lang))) || voix[0];
    if (v) u.voice = v;
    speechSynthesis.speak(u);
  } catch (e) {}
}
const tais = () => { try { speechSynthesis.cancel(); } catch (e) {} };

// ------------------------------------------------------------------ la caméra : elle tourne autour d'une cible
const vue = { az: .62, el: .3, dist: 128, cible: new V3(0, 9, 4), b: { az: .62, el: .3, dist: 128, cible: new V3(0, 9, 4) }, base: 128, touche: 0 };
function facteur() {        // sur un écran étroit, on recule pour garder la même largeur de paysage
  const c = M.cam, h = Math.tan(THREE.MathUtils.degToRad(c.fov) / 2) * c.aspect;
  return Math.min(1.8, Math.max(1, .38 / h));
}
let vueChoisie = null;
function viser(v, direct) {
  if (typeof v === 'string') v = VUES[v];
  if (!v) return;
  vueChoisie = v;
  if (v.debout && M.cam.aspect < 1) v = Object.assign({}, v, v.debout);
  let az = v.az;
  while (az - vue.b.az > Math.PI) az -= 2 * Math.PI;
  while (az - vue.b.az < -Math.PI) az += 2 * Math.PI;
  vue.b.az = az; vue.b.el = v.el; vue.base = v.dist * facteur(); vue.b.dist = vue.base; vue.b.cible.set(...v.cible);
  if (direct || calme) { vue.az = vue.b.az; vue.el = vue.b.el; vue.dist = vue.b.dist; vue.cible.copy(vue.b.cible); }
  placeCam();
}
function placeCam() {
  const ce = Math.cos(vue.el), c = M.cam;
  c.position.set(vue.cible.x + vue.dist * ce * Math.sin(vue.az), vue.cible.y + vue.dist * Math.sin(vue.el), vue.cible.z + vue.dist * ce * Math.cos(vue.az));
  c.lookAt(vue.cible); c.updateMatrixWorld();
}
function suisCam(dt) {
  const k = 1 - Math.exp(-dt * 3.4 / VITE);
  vue.az += (vue.b.az - vue.az) * k; vue.el += (vue.b.el - vue.el) * k; vue.dist += (vue.b.dist - vue.dist) * k;
  vue.cible.lerp(vue.b.cible, k);
  placeCam();
}

// ------------------------------------------------------------------ de petites animations
let anims = [];
function anime(duree, f, courbe = doux) {
  duree *= VITE;
  if (calme) duree = Math.min(duree, .2);
  return new Promise(fin => anims.push({ t: 0, d: Math.max(duree, .001), f, courbe, fin, jeton: etat.jeton }));
}
function avanceAnims(dt) {
  if (!anims.length) return;
  const reste = [];
  for (const a of anims) {
    if (a.jeton !== etat.jeton) { a.fin(); continue; }
    a.t += dt;
    const k = Math.min(1, a.t / a.d);
    a.f(a.courbe(k));
    if (k >= 1) a.fin(); else reste.push(a);
  }
  anims = reste;
}

// des étincelles
const NB_ET = 160;
const etinc = { pos: new Float32Array(NB_ET * 3), col: new Float32Array(NB_ET * 3), vit: new Float32Array(NB_ET * 3), vie: new Float32Array(NB_ET), i: 0 };
let points;
function fabriqueEtincelles() {
  const c = document.createElement('canvas'); c.width = c.height = 64;
  const x = c.getContext('2d'), g = x.createRadialGradient(32, 32, 0, 32, 32, 32);
  g.addColorStop(0, 'rgba(255,255,255,1)'); g.addColorStop(.35, 'rgba(255,240,190,.75)'); g.addColorStop(1, 'rgba(255,220,120,0)');
  x.fillStyle = g; x.fillRect(0, 0, 64, 64);
  const geo = new THREE.BufferGeometry();
  geo.setAttribute('position', new THREE.BufferAttribute(etinc.pos, 3)); geo.setAttribute('color', new THREE.BufferAttribute(etinc.col, 3));
  points = new THREE.Points(geo, new THREE.PointsMaterial({ size: 2.2, map: new THREE.CanvasTexture(c), vertexColors: true, transparent: true, depthWrite: false, depthTest: false, blending: THREE.AdditiveBlending, fog: false }));
  points.frustumCulled = false; points.renderOrder = 5; M.scene.add(points);
  etinc.pos.fill(-9999);
}
function etincelles(n, centre, etendue = 3, couleur = [1, .85, .45]) {
  if (calme) n = Math.ceil(n / 5);
  points.material.size = Math.max(1.2, vue.dist * .022);
  for (let k = 0; k < n; k++) {
    const i = etinc.i = (etinc.i + 1) % NB_ET, a = Math.random() * 6.283, r = Math.random() * etendue;
    etinc.pos.set([centre.x + Math.cos(a) * r, centre.y + (Math.random() - .3) * etendue, centre.z + Math.sin(a) * r], i * 3);
    etinc.vit.set([Math.cos(a) * etendue * .7, etendue * (.6 + Math.random()), Math.sin(a) * etendue * .7], i * 3);
    etinc.col.set(couleur, i * 3); etinc.vie[i] = .8 + Math.random() * .7;
  }
}
function avanceEtincelles(dt) {
  let vivant = false;
  for (let i = 0; i < NB_ET; i++) {
    if (etinc.vie[i] <= 0) continue;
    vivant = true; etinc.vie[i] -= dt;
    for (let k = 0; k < 3; k++) etinc.pos[i * 3 + k] += etinc.vit[i * 3 + k] * dt;
    etinc.vit[i * 3 + 1] -= dt * 6;
    const f = Math.max(0, Math.min(1, etinc.vie[i] * 2));
    for (let k = 0; k < 3; k++) etinc.col[i * 3 + k] *= (.985 + .015 * f);
    if (etinc.vie[i] <= 0) etinc.pos[i * 3 + 1] = -9999;
  }
  if (vivant || points.userData.sale) { points.geometry.attributes.position.needsUpdate = points.geometry.attributes.color.needsUpdate = true; points.userData.sale = vivant; }
}

// un anneau lumineux, pour montrer où regarder
let marqueur;
function fabriqueMarqueur() {
  marqueur = new THREE.Mesh(new THREE.RingGeometry(.78, 1, 40), new THREE.MeshBasicMaterial({ color: 0xffd23a, transparent: true, opacity: .9, depthTest: false, side: THREE.DoubleSide, fog: false }));
  marqueur.rotation.x = -Math.PI / 2; marqueur.renderOrder = 4; marqueur.visible = false; M.scene.add(marqueur);
}
function marque(pos, r) { marqueur.position.copy(pos); marqueur.userData.r = r; marqueur.visible = true; }

// ------------------------------------------------------------------ les habitants et les objets
const protos = {}, persos = {}, gens = new THREE.Group(), choses = new THREE.Group(), histoire = new THREE.Group();
const rayBas = new THREE.Raycaster(), versBas = new V3(0, -1, 0);
function sol(x, z) {
  if (Math.abs(x) < 18.5 && Math.abs(z) < 17.4) return 0;
  rayBas.set(new V3(x, 60, z), versBas);
  const P = M.pieces, h = rayBas.intersectObjects([P.terrain, P.pont, P.pont_dormant, P.chatelet, P.chemin], true);
  return h.length ? h[0].point.y : 0;
}
function creePerso(d) {
  const g = new THREE.Group(), c = protos[d.modele].clone();
  g.add(c); g.userData.perso = d.id; g.userData.modele = d.modele; g.userData.phase = Math.random() * 6;
  g.scale.setScalar(d.modele === 'cheval' ? 1.55 : 1.9);
  g.position.set(d.x, sol(d.x, d.z), d.z); g.rotation.y = d.rot || 0;
  persos[d.id] = g; gens.add(g); M.ombreSale = 2;
  return g;
}
function saute(p, h = 1.3) {
  const y0 = p.position.y;
  return anime(.5, k => { p.position.y = y0 + Math.sin(k * Math.PI) * h; M.ombreSale = 2; }, droit);
}
async function marche(p, pts, vitesse = 11) {
  p.userData.marche = true;
  for (const [x1, z1] of pts) {
    const x0 = p.position.x, z0 = p.position.z, d = Math.hypot(x1 - x0, z1 - z0);
    if (d < .01) continue;
    p.rotation.y = Math.atan2(x1 - x0, z1 - z0);
    let pas = 0;
    await anime(d / vitesse, k => {
      const x = x0 + (x1 - x0) * k, z = z0 + (z1 - z0) * k, s = Math.abs(Math.sin(k * d * .75));
      p.position.set(x, sol(x, z) + s * .45, z); M.ombreSale = 2;
      if (s < .15 && pas !== Math.floor(k * d * .75 / Math.PI)) { pas = Math.floor(k * d * .75 / Math.PI); Son.pas(); }
    }, droit);
  }
  p.userData.marche = false;
}
function animePersos(dt, t) {
  for (const id in persos) {
    const p = persos[id];
    if (p.userData.marche || calme) continue;
    const s = p.userData.modele === 'cheval' ? 1.55 : 1.9;
    p.scale.y = s * (1 + .014 * Math.sin(t * 2.2 + p.userData.phase));
    p.children[0].rotation.z = .025 * Math.sin(t * 1.3 + p.userData.phase);
  }
  if (marqueur.visible) {
    const r = marqueur.userData.r * (1 + .12 * Math.sin(t * 6));
    marqueur.scale.setScalar(r); marqueur.material.opacity = .65 + .3 * Math.sin(t * 6);
  }
  if (flottant) { flottant.rotation.y = t * 1.2; flottant.position.y = flottant.userData.y + Math.sin(t * 2.4) * .7; }
}

// ------------------------------------------------------------------ de petites images pour les boutons
const vignettes = {};
let sv, camV;
function vignette(objets, o = {}) {
  if (!sv) {
    sv = new THREE.Scene(); sv.background = new THREE.Color('#fbeed3');
    sv.add(new THREE.HemisphereLight(0xffffff, 0x9a8a70, 1.5));
    const s = new THREE.DirectionalLight(0xfff4dc, 2.6); s.position.set(-4, 8, 6); sv.add(s);
    camV = new THREE.PerspectiveCamera(26, 4 / 3, .1, 3000);
  }
  const w = o.w || 240, h = o.h || 180, g = new THREE.Group();
  for (const ob of objets) { const c = ob.clone(); c.visible = true; g.add(c); }
  sv.add(g);
  const b = new THREE.Box3().setFromObject(g), c = b.getCenter(new V3()), dim = b.getSize(new V3());
  const r = Math.max(dim.y, Math.hypot(dim.x, dim.z) * .78) * .5, az = o.az ?? .55, el = o.el ?? .22;
  const d = r / Math.tan(THREE.MathUtils.degToRad(13)) * (o.marge || 1.12);
  camV.aspect = w / h; camV.near = d / 50; camV.far = d * 4; camV.updateProjectionMatrix();
  camV.position.set(c.x + d * Math.cos(el) * Math.sin(az), c.y + d * Math.sin(el), c.z + d * Math.cos(el) * Math.cos(az)); camV.lookAt(c);
  const url = petiteImage(M.rendu, w, h, () => M.rendu.render(sv, camV));
  sv.remove(g); if (etat.ecran !== 'charge') M.rendu.render(M.scene, M.cam);      // on remet le château avant que la toile ne se montre
  return url;
}
function imageDe(spec) {      // ['donjon', …] : des pièces du château ; '@nom' : un habitant ; '#nom' : un objet ; '%nom' : un vieux château
  const cle = spec.join('+');
  if (vignettes[cle]) return vignettes[cle];
  const k = spec[0][0], nom = spec[0].slice(1);
  let url;
  if (k === '@') url = vignette([protos[nom]], { az: .3, el: .1, marge: .86 });
  else if (k === '#') url = vignette([protos[nom]], { az: .7, el: .3 });
  else if (k === '%') url = vignette([protos[nom]], { az: .5, el: .4, marge: 1 });
  else url = vignette(spec.map(n => M.pieces[n]), { az: spec[0] === 'siege' ? 2.2 : .5, el: .3, marge: spec[0] === 'siege' ? .8 : 1.05 });
  return vignettes[cle] = url;
}

// ------------------------------------------------------------------ l'interface
function montre(nom) {
  etat.ecran = nom; document.body.dataset.ecran = nom;
  for (const id of ['charge', 'accueil', 'plan', 'jeu', 'fin']) $(id).hidden = id !== nom;
  $('versPlan').hidden = !(nom === 'jeu' || nom === 'fin');
  $('num').hidden = nom !== 'jeu';
  if (nom !== 'jeu' && nom !== 'fin' && M.soir) soir(0);
  $('redire').hidden = nom !== 'jeu' && !(etat.age <= DITE && (nom === 'plan' || nom === 'fin'));   // les petits réécoutent aussi la carte et le bravo
}
const DITE = 7;      // jusqu'à la marche 7, tout ce qui s'écrit se dit
function consigne(txt, img, parle = etat.age <= DITE) {
  $('texte').innerHTML = typo(txt);
  $('images').innerHTML = img ? (img[0] === '=' ? `<b class="motlu">${typo(img.slice(1))}</b>` : `<img src="${img}" alt="">`) : '';      // « =mot » : un mot à lire, jamais dit
  dernierDit = txt;
  if (parle) dire(txt);
}
function aide(txt, bravo = false, parle = etat.age <= DITE) {
  const a = $('aide');
  a.hidden = true; void a.offsetWidth;
  a.innerHTML = typo(txt); a.classList.toggle('bravo', bravo); a.hidden = false;
  if (parle) dire(txt, false);
}
const cacheAide = () => { $('aide').hidden = true; };
function videChoix() { const c = $('choix'); c.hidden = true; c.innerHTML = ''; c.className = ''; document.body.classList.remove('a-choix'); }
function options(liste, surChoix, classe = '') {
  const c = $('choix'); c.innerHTML = ''; c.className = classe; c.hidden = false; document.body.classList.add('a-choix');
  liste.forEach((o, i) => {
    const b = document.createElement('button');
    b.type = 'button'; b.className = 'option'; b.dataset.i = i;
    if (o.alt && !o.txt) b.setAttribute('aria-label', o.alt);
    b.innerHTML = (o.rang ? '<span class="rang"></span>' : '') + (o.img ? `<img src="${o.img}" alt="${o.alt || ''}">` : '') + (o.txt ? `<span>${typo(o.txt)}</span>` : '');
    b.addEventListener('click', () => { Son.pret(); surChoix(o, b, i); });
    c.appendChild(b);
  });
}
function fiche(txt, bouton = 'Continuer', info = false) {
  cacheAide();
  const f = $('fiche'), j = etat.jeton;
  $('ficheTxt').innerHTML = typo(txt); $('suite').innerHTML = typo(bouton); f.classList.toggle('info', info);
  $('choix').hidden = true; f.hidden = false; dernierDit = txt; if (etat.age <= DITE) dire(txt);
  return new Promise(fin => {
    const clic = () => { $('suite').removeEventListener('click', clic); f.hidden = true; fiche.annule = null; tais(); Son.toc(); fin(); };
    fiche.annule = () => { $('suite').removeEventListener('click', clic); f.hidden = true; fin(); };
    $('suite').addEventListener('click', clic);
    if (j !== etat.jeton) fiche.annule();
  });
}
async function fait(txt) {       // la bonne réponse : pour les petits, une bulle dite à voix haute ; pour les grands, une fiche à lire
  if (etat.age === 4) {
    aide(txt, true);
    await attends(Math.max(2300, txt.length * 62));
    cacheAide();
  } else await fiche(txt);
}
async function fondu(f) {
  const v = $('voile');
  if (!calme && VITE === 1) { v.classList.add('vu'); await new Promise(r => setTimeout(r, 300)); }
  await f();
  v.classList.remove('vu');
}
const etiquettes = [];
function etiquette(html, pos, de) {
  const e = document.createElement('div'); e.className = 'etiquette'; e.innerHTML = html;
  $('etiquettes').appendChild(e); etiquettes.push({ e, pos, de });
}
function placeEtiquettes() {
  for (const { e, pos } of etiquettes) {
    const p = ecran(pos);
    e.style.left = p.x + 'px'; e.style.top = p.y + 'px'; e.style.display = p.devant ? '' : 'none';
  }
}

// ------------------------------------------------------------------ la progression
function sauve() {      // une sauvegarde abîmée (autre chose qu'un objet) vaut une sauvegarde vide
  try { const s = JSON.parse(localStorage.getItem('chateau-fort') || '{}'); return s && typeof s === 'object' && !Array.isArray(s) ? s : {}; } catch (e) { return {}; }
}
// Une marche montre des missions de plusieurs listes : chacune se note sous sa clé d'origine, [liste, rang] (marches.js).
const reussie = m => { const l = sauve()[m.cle[0]]; return Array.isArray(l) && l.includes(m.cle[1]); };
function faites(age) { return MISSIONS[age].map((m, i) => reussie(m) ? i : -1).filter(i => i >= 0); }
function note(age, i) { try { const [k, n] = MISSIONS[age][i].cle, s = sauve(), f = Array.isArray(s[k]) ? s[k].filter(x => Number.isInteger(x) && x >= 0) : []; if (!f.includes(n)) f.push(n); s[k] = f; localStorage.setItem('chateau-fort', JSON.stringify(s)); } catch (e) {} }

// Deux portes, six marches : le niveau (joueurs.js) choisit seulement où l'on commence ; tout reste ouvert.
const JR = window.Joueurs, finie = a => faites(a).length >= MISSIONS[a].length;
const cran = () => { try { return (JR && JR.actif() && JR.difficulte()) || 0; } catch (e) { return 0; } };
const serieDe = p => marche0(p, cran(), finie);
const serie = a => { etat.age = a; document.body.dataset.serie = a; };
let faute = false;      // un seul avis par question : la première erreur, ou la réussite sans erreur ; jamais pour une mission déjà réussie
function avis(juste) {
  if (juste ? faute : faute || !(faute = true)) return;
  if (etat.mi < 0 || faites(etat.age).includes(etat.mi)) return;
  try { if (JR && JR.actif()) JR.resultat(juste); } catch (e) {}
}

// ------------------------------------------------------------------ les mesures tracées dans la scène (série difficile)
const mesures = new THREE.Group(), encres = {};
const encre = (c, op = 1) => encres[c + '|' + op] || (encres[c + '|' + op] = new THREE.MeshBasicMaterial({ color: c, transparent: true, opacity: op, depthTest: false, depthWrite: false, fog: false }));
const formes = { trait: new THREE.CylinderGeometry(1, 1, 1, 8), boite: new THREE.BoxGeometry(1, 1, 1), point: new THREE.SphereGeometry(1, 12, 8) };
const plein = new THREE.MeshStandardMaterial({ color: 0xe9d3a0, roughness: 1 });
const TRACE = {
  trait(a, b, couleur, ep = .24) {
    const p = new V3(...a), q = new V3(...b), d = q.clone().sub(p), l = d.length(); if (l < .01) return;
    const m = new THREE.Mesh(formes.trait, encre(couleur)); m.position.copy(p).add(q).multiplyScalar(.5); m.scale.set(ep, l, ep); m.quaternion.setFromUnitVectors(new V3(0, 1, 0), d.normalize()); m.renderOrder = 4; mesures.add(m);
  },
  boite(a, b, couleur, op = .6) {
    const m = new THREE.Mesh(formes.boite, op === 1 ? plein : encre(couleur, op)); m.position.set((a[0] + b[0]) / 2, (a[1] + b[1]) / 2, (a[2] + b[2]) / 2); m.scale.set(b[0] - a[0], b[1] - a[1], b[2] - a[2]);
    if (op === 1) { m.castShadow = m.receiveShadow = true; M.ombreSale = 2; } else m.renderOrder = 3; mesures.add(m);
  },
  point(a, r = .42) { const m = new THREE.Mesh(formes.point, encre(0x27324a)); m.position.set(...a); m.scale.setScalar(r); m.renderOrder = 5; mesures.add(m); },
  etq(txt, a) { etiquette(typo(txt), new V3(...a)); placeEtiquettes(); },
  vide() { mesures.clear(); M.ombreSale = 2; for (const { e } of etiquettes) e.remove(); etiquettes.length = 0; }
};

// ------------------------------------------------------------------ remettre le monde en ordre
const CHANTIER = {
  murs: ['rempart', 'tour_so', 'tour_ne', 'tour_no', 'tourjeu_0', 'tourjeu_1', 'tourjeu_2', 'chatelet', 'donjon'],
  toits: ['toit_so', 'toit_ne', 'toit_no', 'tourjeu_3', 'toit_go', 'toit_ge', 'toit_donjon', 'hourds', 'logis', 'forge', 'ecurie'],
  portes: ['herse', 'pont', 'pont_dormant'],
  fin: ['puits', 'cour']
};
const RUINE = [...CHANTIER.toits, 'tourjeu_2', 'tour_no'];      // un château abandonné : plus de toits, des tours ouvertes
let flottant = null, couvercle = null, solFrise = null;
function remetMonde() {
  const P = M.pieces;
  for (const n in P) { P[n].visible = true; P[n].scale.set(1, 1, 1); if (n !== 'pont') P[n].position.set(0, 0, 0); }
  P.siege.visible = false; P.fondations.visible = false;
  M.chateau.visible = true; histoire.visible = false; if (solFrise) solFrise.visible = false; if (couvercle) couvercle.visible = false;
  M.drapeaux.forEach(d => d.visible = true); M.chaines.forEach(c => c.visible = true);
  posePont(0); poseHerse(1); soir(0); M.fumee.visible = true;
  for (const id in persos) { gens.remove(persos[id]); delete persos[id]; }
  while (choses.children.length) choses.remove(choses.children[0]);
  flottant = null; marqueur.visible = false; eteins(); mesures.clear();
  for (const { e } of etiquettes) e.remove();
  etiquettes.length = 0;
  M.scene.fog.near = 190; M.scene.fog.far = 760;
  M.ombreSale = 3;
}
function installe(decor = {}) {
  remetMonde();
  const P = M.pieces;
  if ('pont' in decor) posePont(decor.pont);
  if ('herse' in decor) poseHerse(decor.herse);
  if (decor.siege) P.siege.visible = true;
  if (decor.tourCassee) for (let i = 0; i < 4; i++) P['tourjeu_' + i].visible = false;
  if (decor.chantier) {
    M.fumee.visible = false;
    for (const k in CHANTIER) for (const n of CHANTIER[k]) P[n].visible = false;
    P.eau.visible = false; M.drapeaux.forEach(d => d.visible = false); M.chaines.forEach(c => c.visible = false);
    if (!couvercle) {      // avant les travaux, le fossé n'est pas encore creusé : de l'herbe le recouvre
      couvercle = new THREE.Mesh(P.eau.children.length ? P.eau.children[0].geometry : P.eau.geometry, new THREE.MeshStandardMaterial({ color: 0x86ad52, roughness: 1 }));
      couvercle.receiveShadow = true; M.chateau.add(couvercle);
    }
    couvercle.visible = true; couvercle.position.y = .86; couvercle.scale.set(1, 1, 1);
  }
  for (const n of decor.sans || []) P[n].visible = false;
  if (decor.ruine) { M.fumee.visible = false; M.drapeaux.forEach(d => d.visible = false); for (const n of RUINE) P[n].visible = false; }
  if (decor.frise) installeFrise();
  for (const d of decor.persos || []) creePerso(d);
  viser(decor.vue || 'general', true);
}
const ORDRE_FRISE = ['vieux_donjon', 'mini', 'motte'];
function installeFrise() {
  M.chateau.visible = false;
  if (!solFrise) {
    solFrise = new THREE.Mesh(new THREE.CircleGeometry(900, 48), new THREE.MeshStandardMaterial({ color: 0x8fb45a, roughness: 1 }));
    solFrise.rotation.x = -Math.PI / 2; solFrise.position.y = -.05; solFrise.receiveShadow = true; M.scene.add(solFrise);
    // le château fort en petit : les mêmes pièces, posées sur un socle
    const mini = new THREE.Group(), P = M.pieces;
    for (const n in P) {
      if (['terrain', 'chemin', 'village', 'champs', 'siege', 'fondations', 'cour'].includes(n)) continue;
      const c = P[n].clone(); c.visible = true; c.scale.set(1, 1, 1);
      if (n === 'pont') c.rotation.x = 0;
      if (n === 'herse') c.position.y = 5.15;
      if (n === 'eau') c.position.y = .95;
      c.traverse(o => { delete o.userData.zone; });
      mini.add(c);
    }
    mini.scale.setScalar(.58);
    const socle = new THREE.Mesh(new THREE.CylinderGeometry(23, 23, 2.4, 40), new THREE.MeshStandardMaterial({ color: 0x86ad52, roughness: 1 }));
    socle.position.y = -1.2; socle.receiveShadow = true;
    const g = new THREE.Group(); g.add(socle, mini); g.name = 'mini';
    protos.mini = g;
    ORDRE_FRISE.forEach((n, i) => {
      const o = protos[n]; o.position.set((i - 1) * 46, 0, 0); o.userData.hist = n; o.rotation.y = n === 'mini' ? 0 : .25;
      histoire.add(o);
    });
  }
  solFrise.visible = true; histoire.visible = true; M.fumee.visible = false;
  histoire.children.forEach(o => { o.position.y = 0; });
  rangeFrise();
  M.scene.fog.near = 400; M.scene.fog.far = 1400;
}

function rangeFrise() {      // écran couché : les trois châteaux côte à côte ; écran debout : l'un derrière l'autre, pour rester grands
  const debout = M.cam.aspect < 1;
  ORDRE_FRISE.forEach((n, i) => { const o = protos[n]; o.position.set(debout ? 0 : (i - 1) * 46, o.position.y, debout ? (i - 1) * 52 : 0); });
  for (const q of etiquettes) if (q.de) { q.pos.x = q.de.position.x; q.pos.z = q.de.position.z; }
}

// ------------------------------------------------------------------ toucher dans la scène
const boite = new THREE.Box3(), coin = new V3();
function rectEcran(objets, marge) {
  boite.makeEmpty();
  for (const o of objets) if (o.visible) boite.expandByObject(o);
  if (boite.isEmpty()) return null;
  let x0 = 1e9, y0 = 1e9, x1 = -1e9, y1 = -1e9;
  for (let i = 0; i < 8; i++) {
    coin.set(i & 1 ? boite.max.x : boite.min.x, i & 2 ? boite.max.y : boite.min.y, i & 4 ? boite.max.z : boite.min.z);
    const p = ecran(coin); if (!p.devant) return null;
    x0 = Math.min(x0, p.x); y0 = Math.min(y0, p.y); x1 = Math.max(x1, p.x); y1 = Math.max(y1, p.y);
  }
  return { x0: x0 - marge, y0: y0 - marge, x1: x1 + marge, y1: y1 + marge };
}
const dans = (r, x, y) => r && x >= r.x0 && x <= r.x1 && y >= r.y0 && y <= r.y1;
const PETITES = ['puits', 'herse', 'pont', 'hourds'];
function zoneSous(x, y, cibles) {      // la zone touchée ; pour les petites cibles, on pardonne un doigt un peu à côté
  const h = vise(x, y, [M.chateau]);
  const z = h ? h.zone : '';
  if (cibles.includes(z)) return z;
  // marge autour de la cible, et jamais moins de 48 points de large et de haut (petit écran : la cible est minuscule)
  const m = etat.age === 4 ? 22 : 12;
  for (const c of cibles) if (PETITES.includes(c)) {
    const r = rectEcran(M.zones[c], 0); if (!r) continue;
    const mx = Math.max(m, (48 - (r.x1 - r.x0)) / 2), my = Math.max(m, (48 - (r.y1 - r.y0)) / 2);
    if (x >= r.x0 - mx && x <= r.x1 + mx && y >= r.y0 - my && y <= r.y1 + my) return c;
  }
  return z;
}
function persoSous(x, y) {
  const h = vise(x, y, [gens]);
  if (h && h.perso) return h.perso;
  let mieux = null, dm = etat.age === 4 ? 70 : 45;
  for (const id in persos) {
    const p = persos[id], e = ecran(p.position.clone().add(new V3(0, 1.7, 0))), d = Math.hypot(e.x - x, e.y - y);
    if (e.devant && d < dm) { dm = d; mieux = id; }
  }
  return mieux;
}
function centreZone(z) {
  boite.makeEmpty();
  for (const o of M.zones[z]) if (o.visible) boite.expandByObject(o);
  return boite.getCenter(new V3());
}
function montreZones(zones) {
  for (const z of zones) {
    brille(z, PETITES.includes(z) ? 2.2 : 1);
    if (PETITES.includes(z) || z === 'forge' || z === 'ecurie') {
      boite.makeEmpty(); for (const o of M.zones[z]) boite.expandByObject(o);
      const c = boite.getCenter(new V3()); c.y = Math.max(.3, boite.min.y + .3);
      marque(c, Math.max(3, Math.hypot(boite.max.x - boite.min.x, boite.max.z - boite.min.z) * .62));
    }
  }
}
function erreur(txt) { avis(false); etat.fautes++; Son.oups(); aide(txt); }
function indiceApres(f, delai = 13000) {       // les petits reçoivent un coup de pouce s'ils cherchent longtemps
  etat.indice = f;
  clearTimeout(etat.minuteur);
  if (etat.age === 4) etat.minuteur = setTimeout(() => { if (etat.indice === f) { f(); dire(dernierDit, false); } }, delai);
}
function finIndice() { clearTimeout(etat.minuteur); etat.indice = null; etat.geste = null; marqueur.visible = false; eteins(); }

// ------------------------------------------------------------------ les étapes
const ETAPES = {
  touche(E) {
    return new Promise(fin => {
      const cibles = E.zones || [E.zone];
      let fautes = 0;
      const indice = () => montreZones(cibles);
      indiceApres(indice);
      etat.geste = (x, y) => {
        const z = zoneSous(x, y, cibles);
        if (cibles.includes(z)) { etincelles(40, centreZone(z), 5); fin(); return; }
        if (!z || !NOMS[z]) { Son.toc(); return; }
        fautes++;
        erreur(`${cEst(NOMS[z])} ${E.aide}`);
        if (fautes >= (etat.age === 4 ? 1 : 2)) indice();
      };
    });
  },
  perso(E) {
    return new Promise(fin => {
      const reste = [].concat(E.qui), trajets = [];
      let fautes = 0;
      const indice = () => { const p = persos[reste[0]]; if (p) marque(p.position.clone().setY(p.position.y + .2), 2.6); };
      indiceApres(indice);
      etat.geste = (x, y) => {
        const id = persoSous(x, y);
        if (!id) { Son.toc(); return; }
        const p = persos[id];
        if (reste.includes(id)) {
          reste.splice(reste.indexOf(id), 1);
          marqueur.visible = false;
          etincelles(30, p.position.clone().setY(p.position.y + 3), 2.5);
          if (E.apresChacun) { Son.oui(); trajets.push(EFFETS[E.apresChacun](id, reste.length)); } else saute(p);
          if (!E.tous) fin();
          else if (!reste.length) { etat.geste = null; Promise.all(trajets).then(fin); }      // on attend que chacun soit arrivé
          else indiceApres(indice, 9000);
          return;
        }
        if (E.tous) { Son.toc(); return; }
        fautes++;
        erreur(`${cEst(GENS[p.userData.modele], 'Là')} ${E.aide}`);
        if (fautes >= (etat.age === 4 ? 1 : 2)) indice();
      };
    });
  },
  choix(E) {
    return new Promise(fin => {
      let fautes = 0;
      options(E.options.map(o => o.img ? Object.assign({}, o, { img: imageDe(o.img) }) : o), (o, b) => {
        if (b.classList.contains('non') || b.classList.contains('oui')) return;
        if (o.ok) {
          b.classList.add('oui');
          $('choix').querySelectorAll('.option').forEach(x => { x.disabled = true; });
          fin();
        } else {
          b.classList.add('non'); fautes++;
          erreur(o.aide || 'Pas tout à fait. Regarde bien et essaie encore.');
        }
      }, E.options[0].img ? 'dessins' : E.options.some(o => o.txt.length > 30) ? 'liste' : '');
    });
  },
  libre(E) {      // un avis : ni bonne ni mauvaise réponse, rien n'est compté
    return new Promise(fin => {
      options(E.options, async (o, b) => {
        $('choix').querySelectorAll('.option').forEach(x => { x.disabled = true; }); b.classList.add('oui'); Son.oui();
        if (o.effet) { $('choix').hidden = true; await EFFETS[o.effet](); }
        await fiche(o.fait); fin();
      }, 'liste');
    });
  },
  manoeuvre(E, quoi) {       // le pont-levis ou la herse : chaque toucher les fait bouger d'un cran
    return new Promise(fin => {
      const crans = quoi === 'pont' ? 3 : 2, pose = quoi === 'pont' ? posePont : poseHerse;
      let k = quoi === 'pont' ? M.pont : M.herse, occupe = false, fautes = 0;
      const cibles = quoi === 'pont' ? ['pont', 'chatelet', 'herse'] : ['herse'];
      const indice = () => { brille(quoi, 2.2); if (quoi === 'pont') brille('chatelet', .5); };
      indiceApres(indice, 9000);
      etat.geste = async (x, y) => {
        if (occupe) return;
        let z = zoneSous(x, y, cibles);
        if (quoi === 'herse' && z !== 'herse' && dans(rectEcran(M.zones.herse, 26), x, y)) z = 'herse';
        if (!cibles.includes(z)) {
          if (!z || !NOMS[z]) { Son.toc(); return; }
          fautes++; erreur(`${cEst(NOMS[z])} ${E.aide}`); if (fautes >= 1) indice();
          return;
        }
        occupe = true;
        const k0 = k, k1 = borne(k + (E.vers > k ? 1 : -1) / crans, 0, 1), j = etat.jeton;
        k = Math.abs(k1 - E.vers) < .01 ? E.vers : k1;
        Son.chaine(); cacheAide();
        await anime(.7, t => pose(k0 + (k - k0) * t));
        if (j !== etat.jeton) return;
        if (k === E.vers) { (quoi === 'pont' && E.vers === 0 ? Son.bois : Son.pierre).call(Son); etincelles(26, centreZone(quoi), 3); fin(); }
        occupe = false;
      };
    });
  },
  pont(E) { return ETAPES.manoeuvre(E, 'pont'); },
  herse(E) { return ETAPES.manoeuvre(E, 'herse'); },
  range(E) {
    return new Promise(fin => {
      const o = protos[E.objet].clone(), g = new THREE.Group(), ech = { marteau: 6, foin: 4.6, seau: 5.6, fanion: 5 }[E.objet] || 5;
      g.add(o); o.position.y = -.4; g.scale.setScalar(ech);
      const c = vue.b.cible;
      g.position.set(c.x + 3, c.y + 15, c.z + 7); g.userData.y = g.position.y;
      choses.add(g); flottant = g; M.ombreSale = 2;
      anime(.5, k => g.scale.setScalar(ech * k));
      let fautes = 0;
      const indice = () => montreZones([E.zone]);
      indiceApres(indice);
      etat.geste = async (x, y) => {
        const z = zoneSous(x, y, [E.zone]);
        if (z !== E.zone) {
          if (!z || !NOMS[z]) { Son.toc(); return; }
          fautes++; erreur(`${cEst(NOMS[z])} ${E.aide}`); if (fautes >= 1) indice();
          return;
        }
        etat.geste = null; flottant = null;
        const a = g.position.clone(), b = centreZone(z), j = etat.jeton;
        b.y = z === 'donjon' ? 29 : z === 'puits' ? 3.4 : 3;
        if (z === 'donjon') { b.x = -5.5; b.z = -6.5; }
        await anime(.9, k => {
          g.position.lerpVectors(a, b, k); g.position.y += Math.sin(k * Math.PI) * 6;
          g.scale.setScalar(ech * (1 - k * (E.objet === 'fanion' ? .45 : .62))); M.ombreSale = 2;
        });
        if (j !== etat.jeton) return;
        Son.bois(); etincelles(36, b, 3);
        fin();
      };
    });
  },
  tour(E) {
    return new Promise(fin => {
      let n = 0, occupe = false;
      const P = M.pieces, centre = new V3(20, 6, 20);
      const liste = [2, 0, 3, 1].map(i => ({ i, img: imageDe(['tourjeu_' + i]), alt: ['le pied de la tour', 'le mur rond', 'le haut à créneaux', 'le toit pointu'][i] }));
      marque(new V3(20, -.6, 20), 6.5);
      const indice = () => { const b = $('choix').querySelector(`[data-i="${liste.findIndex(l => l.i === n)}"]`); if (b) { b.classList.remove('oui'); void b.offsetWidth; b.classList.add('oui'); setTimeout(() => b.classList.remove('oui'), 900); } };
      indiceApres(indice, 15000);
      options(liste, async (o, b) => {
        if (occupe) return;
        if (o.i !== n) { b.classList.remove('non'); void b.offsetWidth; b.classList.add('non'); setTimeout(() => b.classList.remove('non'), 600); erreur(E.aides[n]); return; }
        occupe = true; cacheAide(); b.classList.add('pose');
        const p = P['tourjeu_' + n], j = etat.jeton;
        p.visible = true; marqueur.visible = false;
        await anime(.75, k => { p.position.y = (1 - k * k) * 34; M.ombreSale = 2; }, droit);
        if (j !== etat.jeton) return;
        p.position.y = 0; Son.pierre(); etincelles(34, new V3(20, [1, 8, 14, 19][n], 20), 5, [1, .95, .8]);
        n++; occupe = false;
        if (n === 4) { videChoix(); fin(); } else { dire(E.aides[n], false); indiceApres(indice, 15000); }
      }, 'pieces');
    });
  },
  ordre(E) {
    return new Promise(fin => {
      const faitsIci = [];
      options(E.cartes.map(c => Object.assign({ rang: true }, c)), async (c, b) => {
        if (b.disabled || faitsIci.includes(c.id)) return;
        if (!c.avant.every(a => faitsIci.includes(a))) {
          b.classList.remove('non'); void b.offsetWidth; b.classList.add('non'); setTimeout(() => b.classList.remove('non'), 700);
          erreur(c.aide); return;
        }
        const j = etat.jeton;
        faitsIci.push(c.id); cacheAide();
        b.classList.add('oui'); b.disabled = true; b.querySelector('.rang').textContent = faitsIci.length;
        $('choix').querySelectorAll('.option').forEach(x => { x.style.pointerEvents = 'none'; });
        Son.oui();
        $('choix').hidden = true;
        await EFFETS.chantier(c.id);
        if (j !== etat.jeton) return;
        await fiche(c.fait);
        if (j !== etat.jeton) return;
        if (faitsIci.length === E.cartes.length) { await EFFETS.chantier('fin'); videChoix(); fin(); return; }
        $('choix').hidden = false;
        $('choix').querySelectorAll('.option').forEach(x => { x.style.pointerEvents = ''; });
      }, 'liste travaux');
    });
  },
  regle(E) {       // la série difficile : régler une mesure, la voir dans la scène, puis la vérifier
    return new Promise(fin => {
      const c = $('choix'); c.className = 'regler'; c.hidden = false; document.body.classList.add('a-choix');
      c.innerHTML = `<div class="mesure"><b>${typo(E.nom)}</b><output></output><button type="button" class="cran" data-cran="-1" aria-label="Un peu moins">−</button><input type="range" aria-label="${E.nom}" min="${E.min}" max="${E.max}" step="${E.pas}"><button type="button" class="cran" data-cran="1" aria-label="Un peu plus">+</button></div><button type="button" class="gros verifier">Vérifier</button>`;
      const r = c.querySelector('input'), s = c.querySelector('output'), v = () => Math.round(+r.value * 10) / 10; r.value = E.val;
      const maj = () => { s.innerHTML = typo(E.dit(v())); r.setAttribute('aria-valuetext', s.textContent); TRACE.vide(); E.bouge(v(), TRACE); };
      r.oninput = () => { cacheAide(); maj(); };
      c.querySelectorAll('.cran').forEach(b => { b.onclick = () => { r.value = v() + E.pas * b.dataset.cran; Son.pret(); Son.toc(); r.oninput(); }; });
      c.querySelector('.verifier').onclick = () => { Son.pret(); const n = v(); if (n === E.bon) { c.querySelectorAll('button, input').forEach(x => { x.disabled = true; }); fin(); } else erreur((n < E.bon ? E.moins : E.plus)(n)); };
      maj();
    });
  },
  chaine(E) {      // des causes et des conséquences à remettre dans l'ordre
    return new Promise(fin => {
      let n = 0;
      options(E.cartes.map(c => ({ txt: c.txt, place: c.rang, rang: true })), (c, b) => {
        if (b.disabled) return;
        if (c.place !== n) { b.classList.remove('non'); void b.offsetWidth; b.classList.add('non'); setTimeout(() => b.classList.remove('non'), 700); erreur(E.aides[n]); return; }
        n++; cacheAide(); Son.toc(); b.classList.add('oui'); b.disabled = true; b.querySelector('.rang').textContent = n;
        if (n === E.cartes.length) fin();
      }, 'liste travaux chaine');
    });
  },
  frise(E) {
    return new Promise(fin => {
      let n = 0, occupe = false, fautes = 0;
      const indice = () => { const o = protos[E.ordre[n]]; marque(o.position.clone().setY(.3), 25); };
      etat.geste = async (x, y) => {
        if (occupe) return;
        const h = vise(x, y, [histoire]);
        let id = '';
        for (let o = h && h.objet; o; o = o.parent) if (o.userData.hist) { id = o.userData.hist; break; }
        if (!id) { Son.toc(); return; }
        const fait_ = E.ordre.indexOf(id) < n;
        if (fait_) { Son.toc(); return; }
        if (id !== E.ordre[n]) { fautes++; erreur(E.aides[n]); if (fautes >= 2) indice(); return; }
        occupe = true; fautes = 0; marqueur.visible = false; cacheAide();
        const o = protos[id], j = etat.jeton;
        Son.oui(); etincelles(50, o.position.clone().setY(12), 12);
        await anime(.5, k => { o.position.y = Math.sin(k * Math.PI) * 5; M.ombreSale = 2; }, droit);
        etiquette(`<b>${n + 1}</b>${E.dates[n]}`, o.position.clone().setY(id === 'motte' ? 22 : 30), o);
        if (j !== etat.jeton) return;
        await fiche(E.faits[n]);
        if (j !== etat.jeton) return;
        n++; occupe = false;
        if (n === E.ordre.length) fin();
      };
    });
  },
  async info(E) { await fiche(E.dis, E.bouton || 'Continuer', true); },
  async fin4() {
    Son.trompe();
    for (const id in persos) saute(persos[id], 1.6);
    etincelles(80, new V3(0, 16, 20), 14);
    await attends(3200);
  }
};

// ------------------------------------------------------------------ ce qui se passe après une étape
const ABRIS = [[-5, 8], [4.5, 9.5], [0, 5.5], [-8, 3], [7, 12]];
let abri = 0;
const EFFETS = {
  soir() { return anime(2.2, k => soir(k)); },
  async entreChevalier() {
    const c = persos.chevalier, h = persos.cheval;
    await Promise.all([
      c && marche(c, [[.9, 35], [.9, 19], [4, 9]], 9),
      h && marche(h, [[-.9, 37], [-.9, 21], [-3.5, 10]], 9)
    ]);
    if (c) c.rotation.y = 0;
    if (h) h.rotation.y = .4;
  },
  async va(id, x, z) {
    const p = persos[id]; if (!p) return;
    const d = Math.hypot(+x - p.position.x, +z - p.position.z);
    await marche(p, [[+x, +z]], Math.max(10, d / 1.6));
    p.rotation.y = 0; saute(p);
  },
  async refuge(id) {
    const p = persos[id]; if (!p) return;
    const but = ABRIS[abri++ % ABRIS.length];
    await marche(p, [[0, 37], [0, 19], but], 15);
    p.rotation.y = 0;
  },
  async numero(id, reste) {      // on compte du doigt : un numéro au-dessus de chacun, dit à voix haute
    const p = persos[id], n = Object.keys(persos).filter(k => persos[k].userData.numero).length + 1; if (!p) return;
    p.userData.numero = n; etiquette(`<b class="seul">${n}</b>`, p.position.clone().setY(p.position.y + 5.2)); placeEtiquettes(); dire(String(n), false); await saute(p); if (!reste) await attends(700);
  },
  async rentrent(...ids) { await Promise.all(ids.map(id => EFFETS.refuge(id))); },
  async pose(n) { const p = M.pieces[n]; p.visible = true; await anime(.9, k => { p.position.y = (1 - k * k) * 26; M.ombreSale = 2; }, droit); p.position.y = 0; Son.pierre(); },
  async releve() {
    viser('general'); RUINE.forEach(n => { M.pieces[n].visible = true; }); M.drapeaux.forEach(d => d.visible = true); Son.bois();
    await anime(1.6, k => { RUINE.forEach(n => { M.pieces[n].position.y = (1 - k) * 28; }); M.ombreSale = 2; }); Son.pierre(); etincelles(60, new V3(0, 16, 0), 20);
  },
  async refugeTous() {
    Son.trompe(); viser('alerte');
    await Promise.all(Object.keys(persos).map(id => EFFETS.refuge(id)));
  },
  async ferme() {
    Son.chaine();
    await anime(1.2, k => posePont(k));
    Son.chaine();
    await anime(.7, k => poseHerse(1 - k));
    Son.pierre();
  },
  async leveSiege() {
    const s = M.pieces.siege;
    await anime(1.2, k => { s.position.x = k * 60; s.position.z = k * 40; s.scale.setScalar(1 - k * .6); M.ombreSale = 2; });
    s.visible = false; s.position.set(0, 0, 0); s.scale.set(1, 1, 1);
  },
  async chantier(id) {
    const P = M.pieces;
    const pousse = (noms, d) => { noms.forEach(n => { P[n].visible = true; P[n].scale.y = .001; }); return anime(d, k => { noms.forEach(n => { P[n].scale.y = Math.max(.001, k); }); M.ombreSale = 2; }); };
    if (id === 'creuser') {
      viser('chantier'); Son.pierre();
      P.fondations.visible = true; P.fondations.position.y = -1.2;
      await anime(1.6, k => { couvercle.position.y = .86 - k * 4; P.fondations.position.y = -1.2 * (1 - k); M.ombreSale = 2; });
      couvercle.visible = false;
    } else if (id === 'murs') {
      viser('chantier');
      for (let i = 0; i < 5; i++) setTimeout(() => Son.pierre(), i * 420 * VITE);
      await pousse(CHANTIER.murs, 2.4);
      etincelles(50, new V3(0, 14, 0), 20, [1, .95, .8]);
    } else if (id === 'toits') {
      const noms = CHANTIER.toits;
      noms.forEach(n => { P[n].visible = true; });
      M.drapeaux.forEach(d => d.visible = true);
      for (let i = 0; i < 4; i++) setTimeout(() => Son.bois(), i * 300 * VITE);
      await anime(1.5, k => { noms.forEach((n, i) => { const q = borne(k * 1.6 - i * .05, 0, 1); P[n].position.y = (1 - q * q) * 30; P[n].scale.y = q > 0 ? 1 : .001; }); M.ombreSale = 2; }, droit);
      noms.forEach(n => { P[n].position.y = 0; P[n].scale.y = 1; });
    } else if (id === 'portes') {
      viser('entree');
      CHANTIER.portes.forEach(n => { P[n].visible = true; });
      M.chaines.forEach(c => c.visible = true);
      posePont(1); poseHerse(1); Son.chaine();
      await anime(1.3, k => { posePont(1 - k); });
      Son.bois();
      await anime(.6, k => poseHerse(1 - k)); await anime(.6, k => poseHerse(k));
    } else if (id === 'eau') {
      viser('douves'); Son.eau();
      P.eau.visible = true; P.eau.position.y = -2.3;
      await anime(2, k => { P.eau.position.y = -2.3 * (1 - k); });
    } else if (id === 'fin') {
      viser('general'); M.fumee.visible = true;
      CHANTIER.fin.forEach(n => { P[n].visible = true; });
      P.fondations.visible = false;
      creePerso({ id: 'seigneur', modele: 'seigneur', x: 0, z: 38 }); creePerso({ id: 'dame', modele: 'dame', x: 3, z: 39 });
      Son.trompe(); etincelles(90, new V3(0, 18, 0), 24);
      await attends(900);
    }
  }
};
async function effet(nom) {
  for (const un of nom.split('+')) { const [f, ...args] = un.split(':'); await EFFETS[f](...args); }
}

// ------------------------------------------------------------------ le déroulement
function accueil() {
  etat.jeton++; etat.geste = null; finIndice(); tais();
  if (fiche.annule) fiche.annule();
  cacheAide(); videChoix(); $('fiche').hidden = true;
  document.querySelector('.age[data-age="7"] span').textContent = serieDe(7) >= 9 ? 'Je mesure, je calcule, j’explique' : 'Je lis, je bâtis, je défends';
  installe({ vue: 'accueil' });
  montre('accueil');
}
/** Ouvre un écran qui a besoin de tous les modèles : s'il en manque encore, la jauge revient le temps qu'ils arrivent. */
async function ouvre(f) {
  if (!toutPret) {
    montre('charge');
    try { await suite; } catch (e) { rate(e, () => { $('chargeTxt').textContent = TXT_CHARGE; document.querySelector('#charge .jauge').hidden = false; $('recharger').hidden = true; chargeSuite(); ouvre(f); }); return; }
  }
  f();
}
function plan() {
  etat.jeton++; finIndice(); tais();
  if (fiche.annule) fiche.annule();
  cacheAide(); videChoix(); $('fiche').hidden = true;
  if (etat.ecran !== 'accueil' && etat.ecran !== 'plan') installe({ vue: 'accueil' });
  const age = etat.age, f = faites(age), liste = MISSIONS[age], c = $('missions');
  document.querySelector('.plusFacile').hidden = age === 4; document.querySelector('.plusDifficile').hidden = age === 11;
  $('marches').innerHTML = SERIES.map((a, k) => `<button type="button" class="marche${finie(a) ? ' fait' : ''}" data-marche="${a}"${a === age ? ' aria-current="step"' : ''} aria-label="${k ? 'Étape ' + k : 'Première marche'}${finie(a) ? ', réussie' : ''}">${k || '★'}</button>`).join('');
  c.innerHTML = '';
  const vides = [];
  const suivante = liste.findIndex((_, i) => !f.includes(i));
  liste.forEach((m, i) => {
    const b = document.createElement('button');
    b.type = 'button'; b.className = 'mission' + (f.includes(i) ? ' faite' : '') + (i === suivante ? ' suivante' : '');
    b.setAttribute('aria-label', `Mission ${i + 1} : ${m.titre}` + (f.includes(i) ? ' (réussie)' : ''));
    const deja = vignettes[m.image.join('+')];
    b.innerHTML = `<img ${deja ? `src="${deja}"` : ''} alt=""><span class="n">${i + 1}</span><span class="t">${typo(m.titre)}</span>`;
    b.addEventListener('click', () => { Son.pret(); Son.toc(); joue(i); });
    c.appendChild(b);
    if (!deja) vides.push([b.firstChild, m.image]);
  });
  montre('plan');
  (async () => { for (const [img, v] of vides) { await souffle(30); if (img.isConnected) img.src = imageDe(v); } })();      // une vignette à la fois : le doigt n'attend pas
  if (age <= DITE) dire(suivante < 0 ? 'Tu as tout réussi ! Choisis une mission pour rejouer.' : 'Touche la mission qui brille.');
}
function majNum() {
  const n = MISSIONS[etat.age][etat.mi].etapes.length;
  $('num').innerHTML = (etat.age === 4 ? '<span>' : `Mission ${etat.mi + 1}<span>`) + Array.from({ length: n }, (_, i) => `<i class="${i < etat.ei ? 'fait' : ''}"></i>`).join('') + '</span>';
  { const r = $('num').getBoundingClientRect(), u = parseFloat(getComputedStyle(document.body).fontSize) || 16; if (r.width) document.documentElement.style.setProperty('--gauche', ((r.right + 8) / u).toFixed(2) + 'em'); }
}
async function joue(i) {
  const j = ++etat.jeton, Mi = MISSIONS[etat.age][i];
  etat.mi = i; etat.ei = 0; etat.fautes = 0; abri = 0;
  finIndice(); tais(); cacheAide(); videChoix(); $('fiche').hidden = true;
  await fondu(() => { installe(Mi.decor); montre('jeu'); majNum(); consigne('', null, false); });
  if (j !== etat.jeton) return;
  for (let e = 0; e < Mi.etapes.length; e++) {
    etat.ei = e; majNum();
    await etape(Mi.etapes[e], j);
    if (j !== etat.jeton) return;
  }
  etat.ei = Mi.etapes.length; majNum();
  reussi(i);
}
async function etape(E, j) {
  cacheAide(); videChoix(); etat.type = E.t; faute = false; TRACE.vide(); mesures.visible = true;
  if (E.decor) {
    if ('herse' in E.decor && E.decor.herse !== M.herse) { const a = M.herse; Son.chaine(); anime(.6, k => poseHerse(a + (E.decor.herse - a) * k)); }
    if ('pont' in E.decor && E.decor.pont !== M.pont) { const a = M.pont; anime(.8, k => posePont(a + (E.decor.pont - a) * k)); }
  }
  if (E.vue) viser(E.vue);
  let img = null;
  if (E.montre) {
    const ou = E.ou || [0, 3];
    const p = persos[E.montre] || creePerso({ id: E.montre, modele: E.montre, x: ou[0], z: ou[1] });
    saute(p); marque(p.position.clone().setY(p.position.y + .2), 2.6);
    setTimeout(() => { if (j === etat.jeton && marqueur.position.distanceTo(p.position) < 1) marqueur.visible = false; }, 2600);
    img = imageDe(['@' + E.montre]);
  }
  if (E.mot) img = '=' + E.mot;
  if (E.t === 'range') img = imageDe(['#' + E.objet]);
  if (E.dessine) E.dessine(TRACE);
  if (E.t !== 'info') consigne(E.dis, img); else consigne(MISSIONS[etat.age][etat.mi].titre, null, false);
  await ETAPES[E.t](E);
  if (j !== etat.jeton) return;
  finIndice();
  if (!['info', 'fin4', 'libre'].includes(E.t)) avis(true);
  if (E.resout) { TRACE.vide(); E.resout(TRACE); }
  if (E.apresOk) effet(E.apresOk);
  if (E.fait) { Son.oui(); await fait(E.fait); }
  if (j !== etat.jeton) return;
  if (E.apres) await effet(E.apres);
}
function reussi(i) {
  const age = etat.age, [liste0, rang0] = MISSIONS[age][i].cle, deja = faites(age).includes(i), liste = MISSIONS[age];
  note(age, i);
  let adresse = '';
  // un paquet de cartes pour l'album, une seule fois par mission (le jeu marche aussi sans cartes/paquet.js)
  try { if (!deja && window.Paquet) adresse = window.Paquet.donner(age === 4 ? '4' : '7', `chateau-fort-${liste0}-mission-${rang0 + 1}`) || ''; } catch (e) {}
  const tout = liste.every((_, k) => faites(age).includes(k));
  const reste = liste.findIndex((_, k) => !faites(age).includes(k));
  $('finSur').hidden = age === 4; $('finSur').innerHTML = typo(`Mission ${i + 1} réussie !`);
  $('finTitre').innerHTML = typo(liste[i].titre);
  // ce qu'on garde de la mission : une phrase, dite aux petits
  const retiens = liste[i].retiens || '';
  $('finTxt').innerHTML = (tout ? typo('Tu as réussi toutes les missions : le château n’a plus de secrets pour toi ! ') : '') + (retiens ? `<b>${typo('À retenir :')}</b> ${typo(retiens)}` : typo('Bravo !'));
  const p = $('paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
  const s = $('finSuite');
  s.textContent = reste >= 0 ? 'Mission suivante' : 'Rejouer';
  s.onclick = () => { Son.toc(); joue(reste >= 0 ? reste : i); };
  montre('fin');
  Son.bravo();
  if (age <= DITE) dire((tout ? 'Bravo ! Tu as réussi toutes les missions ! ' : 'Bravo ! Mission réussie ! ') + retiens + (reste >= 0 ? ' Touche le gros bouton pour continuer.' : ''));
  else dernierDit = retiens;
}

// ------------------------------------------------------------------ les gestes : tourner, zoomer, toucher
function branche() {
  const toile = $('toile'), doigts = new Map();
  // Un toucher d'enfant est souvent long et tremblé : on mesure de combien le doigt s'est éloigné de son point de
  // départ (et non le chemin parcouru, qui grossit à chaque tremblement), et on laisse une seconde et demie.
  const JEU = 14, LONG = 4000;      // un petit appuie longtemps et son doigt tremble : c'est quand même un toucher
  let glisse = 0, tire = false, t0 = 0, x0 = 0, y0 = 0, ecart0 = 0, dist0 = 0, seul = false;
  toile.addEventListener('pointerdown', e => {
    Son.pret();
    try { toile.setPointerCapture(e.pointerId); } catch (x) {}
    doigts.set(e.pointerId, { x: e.clientX, y: e.clientY });
    if (doigts.size === 1) { glisse = 0; tire = false; t0 = performance.now(); x0 = e.clientX; y0 = e.clientY; seul = true; }
    else { seul = false; const [a, b] = [...doigts.values()]; ecart0 = Math.hypot(a.x - b.x, a.y - b.y); dist0 = vue.b.dist; }
    vue.touche = performance.now();
  });
  toile.addEventListener('pointermove', e => {
    const d = doigts.get(e.pointerId); if (!d) return;
    const dx = e.clientX - d.x, dy = e.clientY - d.y;
    d.x = e.clientX; d.y = e.clientY; vue.touche = performance.now();
    if (doigts.size === 1) {
      glisse = Math.max(glisse, Math.hypot(e.clientX - x0, e.clientY - y0));
      if (!tire && glisse > JEU) tire = true;
      if (tire) {
        toile.classList.add('tire');
        vue.b.az -= dx * .0062; vue.b.el = borne(vue.b.el + dy * .005, .07, 1.5);
        vue.az = vue.b.az; vue.el = vue.b.el;
      }
    } else if (doigts.size === 2) {
      const [a, b] = [...doigts.values()], ec = Math.hypot(a.x - b.x, a.y - b.y);
      if (ecart0 > 10) vue.b.dist = borne(dist0 * ecart0 / ec, vue.base * .45, vue.base * 1.7);
    }
  });
  const leve = e => {
    const d = doigts.get(e.pointerId); if (!d) return;
    doigts.delete(e.pointerId); toile.classList.remove('tire');
    if (e.type === 'pointerup' && seul && !tire && performance.now() - t0 < LONG && etat.ecran === 'jeu' && etat.geste) etat.geste(x0, y0);
    if (!doigts.size) seul = false; else tire = true;
  };
  toile.addEventListener('pointerup', leve); toile.addEventListener('pointercancel', leve);
  toile.addEventListener('wheel', e => { e.preventDefault(); vue.b.dist = borne(vue.b.dist * Math.exp(e.deltaY * .0012), vue.base * .45, vue.base * 1.7); vue.touche = performance.now(); }, { passive: false });
  toile.addEventListener('contextmenu', e => e.preventDefault());

  document.querySelectorAll('.age').forEach(b => b.addEventListener('click', () => { Son.pret(); Son.toc(); serie(serieDe(+b.dataset.age)); apresAppui(b, () => ouvre(plan), Son.actif); }));
  for (const [s, n] of [['.plusFacile', -1], ['.plusDifficile', 1]]) document.querySelector(s).addEventListener('click', () => { Son.toc(); serie(SERIES[borne(SERIES.indexOf(etat.age) + n, 0, SERIES.length - 1)]); plan(); $('plan').scrollTop = 0; });
  $('marches').addEventListener('click', e => { const b = e.target.closest('.marche'); if (b) { Son.pret(); Son.toc(); serie(+b.dataset.marche); plan(); $('plan').scrollTop = 0; } });
  $('changerAge').addEventListener('click', () => { Son.toc(); accueil(); });
  $('versPlan').addEventListener('click', () => { Son.toc(); plan(); });
  $('finPlan').addEventListener('click', () => { Son.toc(); plan(); });
  $('redire').addEventListener('click', () => { Son.pret(); if (dernierDit) dire(dernierDit, false); if (etat.ecran === 'jeu' && etat.indice && etat.age === 4) etat.indice(); });
  $('son').addEventListener('click', () => {
    Son.actif = !Son.actif;
    $('son').setAttribute('aria-pressed', String(Son.actif));
    $('son').setAttribute('aria-label', Son.actif ? 'Couper le son' : 'Remettre le son');
    if (!Son.actif) tais(); else { Son.pret(); Son.toc(); }
    try { localStorage.setItem('chateau-fort-son', Son.actif ? '1' : '0'); } catch (e) {}
  });
  try { if (localStorage.getItem('chateau-fort-son') === '0') { Son.actif = false; $('son').setAttribute('aria-pressed', 'false'); $('son').setAttribute('aria-label', 'Remettre le son'); } } catch (e) {}
  let redim = 0;
  window.addEventListener('resize', () => { clearTimeout(redim); redim = setTimeout(() => {
    const avant = M.cam.aspect < 1;
    taille(); M.ombreSale = 1;
    // l'écran a tourné : on reprend le point de vue prévu pour ce sens-là
    if (vueChoisie && avant !== (M.cam.aspect < 1)) { if (histoire.visible) rangeFrise(); viser(vueChoisie, true); }
  }, 80); });
  document.addEventListener('visibilitychange', () => { document.hidden ? pause() : reprise(); });
  // si la tablette reprend la mémoire de la carte graphique, three.js redessine tout dès qu'elle la rend
  toile.addEventListener('webglcontextlost', e => { e.preventDefault(); });
  toile.addEventListener('webglcontextrestored', () => { M.ombreSale = 3; });
}

// ------------------------------------------------------------------ la boucle
let tourne = false, dernier = 0, lent = 0, images = 0, cumul = 0, figees = 0;
function boucle(maintenant) {
  const brut = (maintenant - dernier) / 1000 || .016, dt = Math.min(.08, brut); dernier = maintenant;
  // si l'appareil peine, on allège : moins de pixels, des ombres plus simples
  if (!Q.has('q') && M.qualite < 2 && etat.ecran !== 'fin') {
    images++; cumul += Math.min(brut, .5);
    if (images >= 50 || (cumul > 1.5 && images >= 3)) {
      if (cumul / images > 1 / 26) lent++; else lent = 0;
      images = 0; cumul = 0;
      if (lent >= 2) { lent = 0; regleQualite(M.qualite + 1); }
    }
  }
  if (etat.ecran === 'accueil' && !calme && maintenant - vue.touche > 3500) vue.b.az += dt * .045;
  avanceAnims(dt); suisCam(dt); avanceEtincelles(dt);
  // l'écran de fin recouvre presque toute la scène : inutile de la redessiner soixante fois par seconde
  if (etat.ecran === 'fin' && !anims.length && ++figees % 12) return;
  imageMonde(dt);
  if (etiquettes.length) placeEtiquettes();
}
function pause() { tourne = false; M.rendu.setAnimationLoop(null); tais(); if (Son.ctx) Son.ctx.suspend(); }
function reprise() { if (tourne || document.hidden) return; tourne = true; dernier = performance.now(); M.rendu.setAnimationLoop(boucle); }

// ------------------------------------------------------------------ le démarrage
let suite = null, toutPret = false;
const TXT_CHARGE = $('chargeTxt').textContent;
const souffle = ms => new Promise(r => setTimeout(r, ms));
const jauge = k => { $('jauge').style.width = Math.round(k * 100) + '%'; };
/** Les habitants et les vieux châteaux : ils arrivent pendant que l'enfant choisit son âge. */
function chargeSuite() {
  jauge(0); const part = { gens: 0, histoire: 0 };
  const charge = async n => { const b = await cherche('modeles/' + n + '.suite.glb.gz', k => { part[n] = k; jauge((part.gens * .57 + part.histoire * .43) * .95); }); await repos(); return (await new THREE.GLTFLoader().parseAsync(b, '')).scene; };
  suite = (async () => {
    const lus = await Promise.all([charge('gens'), charge('histoire')]);
    for (const g of lus) { await repos(); habille(g, ''); for (const o of g.children) protos[o.name] = o; }
    toutPret = true;
  })();
  suite.catch(() => {});                                    // le message ne vient que si l'enfant en a besoin : voir « ouvre »
  // les vignettes se dessinent d'avance, sans se presser ; le plan fait lui-même celles qui lui manquent
  suite.then(async () => {
    const images = SERIES.flatMap(a => MISSIONS[a]).map(m => m.image).concat(['@seigneur', '@forgeron', '@cheval', '@paysan', '#marteau', '#foin', '#seau', '#fanion'].map(n => [n]));
    for (const v of images) { do await souffle(400); while (document.hidden); imageDe(v); }
  }, () => {});
}
async function demarre() {
  creeRendu($('toile')); taille();
  await construis(k => jauge(k));
  M.scene.add(gens, choses, histoire, mesures); histoire.visible = false;
  fabriqueEtincelles(); fabriqueMarqueur();
  M.surImage.push(animePersos);
  M.rendu.compile(M.scene, M.cam);
  chargeSuite();                                            // le château suffit à l'entrée
  branche();
  if (Q.has('test')) window.chateauTest = outilsEssai();
  const age = +Q.get('age'), mi = +Q.get('m');
  if (SERIES.includes(age)) { serie(age); installe({ vue: 'accueil' }); ouvre(() => { if (mi >= 1 && mi <= MISSIONS[age].length) joue(mi - 1); else plan(); }); }
  else accueil();
  reprise();
}
// pour les essais automatiques (index.html?test) : où toucher pour atteindre une zone ou un personnage
function outilsEssai() {
  const libre = (x, y) => document.elementFromPoint(x, y) === $('toile');
  const cherche = (bon, vite) => {      // « vite » : un premier tri bon marché, puis on vérifie du centre vers les bords
    const pts = [];
    for (let y = 8; y < innerHeight; y += 20) for (let x = 8; x < innerWidth; x += 20) if (libre(x, y) && (vite || bon)(x, y)) pts.push([x, y]);
    if (!pts.length) return null;
    const cx = pts.reduce((s, p) => s + p[0], 0) / pts.length, cy = pts.reduce((s, p) => s + p[1], 0) / pts.length;
    pts.sort((a, b) => Math.hypot(a[0] - cx, a[1] - cy) - Math.hypot(b[0] - cx, b[1] - cy));
    const p = vite ? pts.find(q => bon(q[0], q[1])) : pts[0];
    return p ? { x: p[0], y: p[1], n: pts.length } : null;
  };
  const fin = z => {      // une petite cible que la grille a manquée : on cherche plus finement, avec la tolérance du jeu
    const r = M.zones[z] && rectEcran(M.zones[z], 0); if (!r) return null;
    const cx = (r.x0 + r.x1) / 2, cy = (r.y0 + r.y1) / 2, pts = [];
    for (let y = r.y0; y <= r.y1; y += 5) for (let x = r.x0; x <= r.x1; x += 5) if (x > 0 && y > 0 && x < innerWidth && y < innerHeight && libre(x, y)) pts.push([Math.round(x), Math.round(y)]);
    pts.sort((a, b) => Math.hypot(a[0] - cx, a[1] - cy) - Math.hypot(b[0] - cx, b[1] - cy));
    const p = pts.find(q => zoneSous(q[0], q[1], [z]) === z);
    return p ? { x: p[0], y: p[1], n: 0 } : null;
  };
  return {
    etat: () => ({ ecran: etat.ecran, age: etat.age, mission: etat.mi + 1, etape: etat.ei, type: etat.type, attend: !!etat.geste, fautes: etat.fautes, qualite: M.qualite, pont: M.pont, herse: M.herse, anims: anims.length, persos: Object.keys(persos) }),
    zone: z => cherche((x, y) => { const h = vise(x, y, [M.chateau]); return !!h && h.zone === z; }, M.zones[z] && z !== 'cour' ? (x, y) => !!vise(x, y, M.zones[z]) : null) || fin(z),
    perso: id => cherche((x, y) => { const h = vise(x, y, [gens]); return !!h && h.perso === id; }) || (persos[id] ? (e => e.devant ? { x: Math.round(e.x), y: Math.round(e.y), n: 0 } : null)(ecran(persos[id].position.clone().add(new V3(0, 1.4, 0)))) : null),
    hist: id => cherche((x, y) => { const h = vise(x, y, [histoire]); for (let o = h && h.objet; o; o = o.parent) if (o.userData.hist) return o.userData.hist === id; return false; }),
    etape: () => (etat.mi >= 0 && MISSIONS[etat.age] && MISSIONS[etat.age][etat.mi].etapes[etat.ei]) || null,
    stable: () => Math.abs(vue.dist - vue.b.dist) < .6 && Math.abs(vue.az - vue.b.az) < .01 && Math.abs(vue.el - vue.b.el) < .01 && vue.cible.distanceTo(vue.b.cible) < .4,
    touche: (x, y) => { if (etat.geste) etat.geste(x, y); },
    facteur, viser: v => viser(v, true), finir: () => reussi(etat.mi),
    vue, M
  };
}

/** Un fichier n'est pas arrivé, même en insistant : un message, et un bouton pour réessayer. */
function rate(e, encore) {
  console.error(e); const b = $('recharger');
  $('chargeTxt').textContent = 'Oh ! Le château n’a pas pu se charger. Vérifie la connexion, puis touche le bouton.';
  document.querySelector('#charge .jauge').hidden = true; b.hidden = false; b.onclick = encore || (() => location.reload());
}
if (window.CHATEAU_GL) demarre().catch(e => rate(e));
