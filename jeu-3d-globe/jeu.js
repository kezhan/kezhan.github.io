/* Le globe des explorateurs : les règles du jeu, l'interface, la voix et les sons.
 *
 * Deux âges (donnees.js). On fait tourner le globe en le faisant glisser, on répond en le touchant.
 * Une erreur ne coûte rien : elle dit ce qu'on a touché et donne un indice, puis le globe se tourne
 * tout seul vers la réponse et un anneau la montre. Chaque mission réussie donne un tampon dans le
 * passeport (gardé dans ce navigateur) et, une seule fois, un paquet de cartes (../cartes/paquet.js).
 * Rien n'est envoyé nulle part.
 */
import { creerMonde, webglPossible, ecart } from './monde.js';
import { apresAppui } from './chargeur.js';
import { PAYS, FLEUVES } from './terre.js';
import { MISSIONS, LIEUX, NOMS_PAYS, ENCLAVES, NOMS_FLEUVES, ANIMAUX, ouVit, AFRIQUE, AMNORD } from './donnees.js';

const $ = id => document.getElementById(id);
const calme = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
const CLE = 'jeu-3d-globe';

/* ---- ce qui est gardé dans le navigateur ---- */
let garde = {muet: false, fait: {4: {}, 7: {}}};
try {
  const g = JSON.parse(localStorage.getItem(CLE) || '{}');
  garde.muet = !!g.muet;
  if (g.fait) for (const a of [4, 7]) if (g.fait[a] && typeof g.fait[a] === 'object') garde.fait[a] = g.fait[a];
} catch (e) { /* navigation privée : on joue sans mémoire */ }
function sauver() { try { localStorage.setItem(CLE, JSON.stringify(garde)); } catch (e) { /* tant pis */ } }
const faites = a => MISSIONS[a].filter(m => garde.fait[a][m.id]).length;
const premiereAFaire = a => { const i = MISSIONS[a].findIndex(m => !garde.fait[a][m.id]); return i < 0 ? MISSIONS[a].length : i; };

/* ---- l'état ---- */
let monde = null, portraits = {};
let age = null, iMission = 0, iEtape = 0, mission = null, etape = null, ecran = 'charge';
let bloque = false;            // une réponse vient d'être donnée : on attend la suite
let libre = false;             // exploration sans mission, après la fin
let erreurs = 0, aideMontree = false, tEtape = 0, tCondition = 0, paquetGagne = '';
let jeton = 0;                 // change à chaque étape lancée ou abandonnée : une suite qui arrive trop tard se reconnaît et ne fait rien
const etiquettes = [];
const minuteries = [];
const plusTard = (f, ms) => { const id = setTimeout(f, ms); minuteries.push(id); return id; };
const attendre = ms => new Promise(ok => plusTard(ok, calme ? Math.min(ms, 250) : ms));

/* ---- les sons (Web Audio, fabriqués ici : aucun fichier) ---- */
let ctx = null, sortie = null;
function audio() {
  if (garde.muet) return null;
  if (!ctx) {
    const A = window.AudioContext || window.webkitAudioContext;
    if (!A) return null;
    try { ctx = new A(); } catch (e) { return null; }
    sortie = ctx.createGain(); sortie.gain.value = 0.9; sortie.connect(ctx.destination);
  }
  if (ctx.state === 'suspended') ctx.resume();
  return ctx;
}
function note(freq, debut, duree, vol = 0.12, type = 'sine', glisse = 0) {
  const c = audio(); if (!c) return;
  const t = c.currentTime + debut, o = c.createOscillator(), g = c.createGain();
  o.type = type; o.frequency.setValueAtTime(freq, t);
  if (glisse) o.frequency.exponentialRampToValueAtTime(freq * glisse, t + duree);
  g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol, t + 0.02); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
  o.connect(g); g.connect(sortie); o.start(t); o.stop(t + duree + 0.05);
}
function souffle(debut, duree, vol, f0, f1) {
  const c = audio(); if (!c) return;
  const n = Math.floor(c.sampleRate * duree), tampon = c.createBuffer(1, n, c.sampleRate), d = tampon.getChannelData(0);
  for (let i = 0; i < n; i++) d[i] = (Math.random() * 2 - 1) * Math.sin(Math.PI * i / n);
  const s = c.createBufferSource(); s.buffer = tampon;
  const f = c.createBiquadFilter(); f.type = 'bandpass'; f.Q.value = 1.2;
  const t = c.currentTime + debut; f.frequency.setValueAtTime(f0, t); f.frequency.exponentialRampToValueAtTime(f1 || f0, t + duree);
  const g = c.createGain(); g.gain.value = vol;
  s.connect(f); f.connect(g); g.connect(sortie); s.start(t);
}
const sons = {
  touche() { note(620, 0, 0.09, 0.05, 'sine', 1.35); },
  bravo() { [523, 659, 784, 1047].forEach((f, i) => note(f, i * 0.11, 0.42, 0.11, 'triangle')); },
  fete() { [523, 659, 784, 1047, 784, 1047, 1319].forEach((f, i) => note(f, i * 0.13, 0.5, 0.11, 'triangle')); },
  oups() { note(392, 0, 0.22, 0.08, 'sine'); note(330, 0.16, 0.3, 0.08, 'sine'); },
  avion() { souffle(0, 1.3, 0.22, 300, 1400); note(110, 0, 1.2, 0.03, 'sawtooth', 1.5); },
  tampon() { note(140, 0, 0.16, 0.25, 'sine', 0.5); souffle(0, 0.12, 0.4, 900); },
  nouvelle() { note(784, 0, 0.18, 0.07, 'sine'); note(1047, 0.12, 0.3, 0.07, 'sine'); },
  clic() { note(880, 0, 0.06, 0.05, 'sine', 0.8); }
};

/* ---- la voix ---- */
let voix = null, aRedire = '';
function choisirVoix() {
  if (!window.speechSynthesis) return;
  const v = speechSynthesis.getVoices().filter(x => /^fr/i.test(x.lang));
  voix = v.find(x => /fr[-_]FR/i.test(x.lang) && x.localService) || v.find(x => /fr[-_]FR/i.test(x.lang)) || v[0] || null;
}
const puisContinue = () => age === 4 ? ' Touche le bouton pour continuer.' : '';   // le bouton « Continuer » ne se lit pas à 4 ans
function dire(texte, force) {
  if (!force && age !== 4) return;       // les grands lisent ; le bouton haut-parleur lit pour eux s'ils le demandent
  if (garde.muet || !window.speechSynthesis || !texte) return;
  try {
    speechSynthesis.cancel();
    const u = new SpeechSynthesisUtterance(texte.replace(/[«»]/g, '').replace(/[\u00a0\u202f]/g, ' '));
    u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; u.pitch = 1.05;
    speechSynthesis.speak(u);
  } catch (e) { /* pas de voix : le texte reste écrit */ }
}
function taire() { if (window.speechSynthesis) speechSynthesis.cancel(); }

/* ---- la typographie française : jamais de retour à la ligne avant « ! ? : ; », ni au milieu d'un nombre ---- */
const typo = t => String(t == null ? '' : t).replace(/ ([!?;])/g, '\u202f$1').replace(/ :/g, '\u00a0:').replace(/« /g, '«\u00a0').replace(/ »/g, '\u00a0»')
  .replace(/(\d) (\d{3})(?!\d)/g, '$1\u202f$2').replace(/(\d) (kilomètres|mètres|heures|tampons)/g, '$1\u00a0$2').replace(/ \/ /g, '\u00a0/\u00a0');
const ecrire = (id, t) => { $(id).textContent = typo(t); };

/* ---- les petits dessins des missions ---- */
const P = (corps, fond = '#1c7fc0') => '<svg viewBox="0 0 48 48" aria-hidden="true" style="stroke:none"><rect width="48" height="48" fill="' + fond + '"/>' + corps + '</svg>';
const PICTOS = {
  terre: P('<circle cx="24" cy="24" r="17" fill="#2f8fe0"/><path d="M14 16c5-5 12-4 15 0s-1 6 2 9 6 2 5 7-8 7-12 4-3-6-7-8-6-8-3-12z" fill="#6cc04a"/>', '#0b2a5c'),
  mer: P('<path d="M0 20c6-5 10-5 16 0s10 5 16 0 10-5 16 0v28H0z" fill="#49b6ee"/><path d="M0 31c6-5 10-5 16 0s10 5 16 0 10-5 16 0v17H0z" fill="#8fd6ff"/>', '#1667b8'),
  froid: P('<g stroke="#fff" stroke-width="3.4" stroke-linecap="round" fill="none"><path d="M24 7v34M9.3 15.5l29.4 17M9.3 32.5l29.4-17"/><path d="M19 10l5 5 5-5M19 38l5-5 5 5M10 22l6 2-1.5-6.5M38 26l-6-2 1.5 6.5M10 26l6-2-1.5 6.5M38 22l-6 2 1.5-6.5"/></g>', '#3aa0e8'),
  chaud: P('<circle cx="24" cy="24" r="9.5" fill="#ffd23c"/><g stroke="#ffd23c" stroke-width="3.6" stroke-linecap="round"><path d="M24 5v6M24 37v6M5 24h6M37 24h6M10.6 10.6l4.2 4.2M33.2 33.2l4.2 4.2M10.6 37.4l4.2-4.2M33.2 14.8l4.2-4.2"/></g>', '#f08a2e'),
  france: P('<rect x="6" y="11" width="12" height="26" fill="#1f4fc4"/><rect x="18" y="11" width="12" height="26" fill="#fff"/><rect x="30" y="11" width="12" height="26" fill="#e8463c"/>', '#cfe9ff'),
  nuit: P('<path d="M31 8a17 17 0 1 0 9 26A14 14 0 0 1 31 8z" fill="#ffe27a"/><g fill="#fff"><circle cx="12" cy="12" r="1.6"/><circle cx="20" cy="22" r="1.2"/><circle cx="9" cy="30" r="1.3"/></g>', '#10204f'),
  continents: P('<circle cx="24" cy="24" r="17" fill="#2f8fe0"/><path d="M12 15c4-3 9-2 9 2s-4 4-3 8-5 2-7-2-1-6 1-8zM27 12c5-1 10 3 10 7s-4 2-6 5 1 8-3 10-4-6-5-10 0-11 4-12z" fill="#6cc04a"/>', '#0b2a5c'),
  equateur: P('<circle cx="24" cy="24" r="17" fill="#2f8fe0"/><path d="M13 13c5-2 9 0 8 4s-5 3-6 6M30 30c4-1 7 2 5 6" stroke="#6cc04a" stroke-width="5" fill="none" stroke-linecap="round"/><path d="M5 24h38" stroke="#ff5a4d" stroke-width="3.6"/>', '#0b2a5c'),
  capitale: P('<path d="M24 6l5.3 11 12 1.6-8.8 8.3 2.2 11.9L24 33l-10.7 5.8 2.2-11.9-8.8-8.3 12-1.6z" fill="#ffd23c"/>', '#c9422f'),
  fleuve: P('<path d="M30 0c-10 8 6 14-6 24s8 14-4 24" stroke="#7fd4ff" stroke-width="7" fill="none" stroke-linecap="round"/>', '#58a84a'),
  montagne: P('<path d="M2 42L18 14l8 12 6-8 14 24z" fill="#8a7a6a"/><path d="M18 14l-5 9 5-2 3 3 2-3z" fill="#fff"/><path d="M32 18l-3.5 4.6 3.5-1 3 2.6z" fill="#fff"/>', '#8fd0f5'),
  saisons: P('<path d="M0 0h24v48H0z" fill="#f2a23a"/><circle cx="12" cy="24" r="6.5" fill="#ffe27a"/><g stroke="#fff" stroke-width="2.6" stroke-linecap="round"><path d="M36 13v22M26.5 18.5l19 11M26.5 29.5l19-11"/></g>', '#3aa0e8'),
  voyage: P('<path d="M6 40c8-22 22-28 36-30" stroke="#fff" stroke-width="2.6" stroke-dasharray="3 5" fill="none" stroke-linecap="round"/><path d="M42 8l-14 3-8-5-3 1 5 7-6 3-4-2-2 1 4 5 6 2 3-1 5-7 9 2 1-3-6-4z" fill="#fff" transform="translate(4 4)"/>', '#2f6fd0'),
  libre: P('<path d="M24 6l5.3 11 12 1.6-8.8 8.3 2.2 11.9L24 33l-10.7 5.8 2.2-11.9-8.8-8.3 12-1.6z" fill="#fff"/>', '#2f9e6e')
};
function poserPicto(el, img, nom) {
  if (portraits[nom]) { img.src = portraits[nom]; img.hidden = false; el.hidden = true; }
  else { img.hidden = true; el.hidden = false; el.innerHTML = PICTOS[nom] || PICTOS.terre; }
}

/* ---- écrans ---- */
function montrer(nom) {
  ecran = nom;
  document.body.setAttribute('data-ecran', nom);
  ['charge', 'sansgl', 'accueil', 'final'].forEach(n => { $(n).hidden = n !== nom; });
  $('hud').hidden = nom !== 'jeu';
  $('maison').hidden = !(nom === 'jeu' || nom === 'final');
  if (nom !== 'jeu') { $('quiz').hidden = true; $('tampon').hidden = true; $('passeport').hidden = true; }
  if (monde) monde.balade = nom !== 'jeu';
  if (nom === 'accueil') for (const a of [4, 7]) ecrire('ou' + a, faites(a) ? faites(a) + ' / ' + MISSIONS[a].length + ' tampons' : '');
}
function toutArreter() { jeton++; minuteries.forEach(clearTimeout); minuteries.length = 0; taire(); bloque = false; if (monde) monde.lever(false); }

/* ---- ce qu'on a touché ---- */
function dansAnneau(a, lat, lon) {
  let dedans = false;
  for (let i = 0, j = a.length - 2; i < a.length; j = i, i += 2) {
    const xi = a[i], yi = a[i + 1], xj = a[j], yj = a[j + 1];
    if ((yi > lat) !== (yj > lat) && lon < (xj - xi) * (lat - yi) / (yj - yi) + xi) dedans = !dedans;
  }
  return dedans;
}
const enclaveDe = (lat, lon) => ENCLAVES.find(e => dansAnneau(e.contour, lat, lon));
function paysDe(lat, lon) {
  if (enclaveDe(lat, lon)) return null;
  for (const id in PAYS) for (const a of PAYS[id]) if (dansAnneau(a, lat, lon)) return id;
  return null;
}
function versLigne(pts, lat, lon) {
  let m = Infinity;
  for (let i = 0; i < pts.length - 1; i++) for (let k = 0; k <= 6; k++) {
    const t = k / 6;
    m = Math.min(m, ecart(lat, lon, pts[i][0] + (pts[i + 1][0] - pts[i][0]) * t, pts[i][1] + (pts[i + 1][1] - pts[i][1]) * t));
  }
  return m;
}
const estTerre = code => !!(LIEUX[code] && LIEUX[code].terre);
function convient(c, h) {
  switch (c.g) {
    case 'terre': return estTerre(h.code);
    case 'mer': return !estTerre(h.code);
    case 'froid': return h.lat >= 66 || h.lat <= -60 || (h.code === AMNORD && h.lat > 60 && h.lon > -73 && h.lon < -12);
    case 'desert': return estTerre(h.code) && ((h.lat > 14 && h.lat < 33 && h.lon > -17 && h.lon < 60) || (h.lat > -31 && h.lat < -19 && h.lon > 114 && h.lon < 142));
    case 'sahara': return h.code === AFRIQUE && h.lat > 14 && h.lat < 33.5 && h.lon < 37;
    case 'continent': case 'ocean': return h.code === c.code;
    case 'pays': return paysDe(h.lat, h.lon) === c.id;
    case 'zone': return ecart(h.lat, h.lon, c.lat, c.lon) <= c.rayon;
    case 'ligne': return versLigne(c.pts, h.lat, h.lon) <= c.tol;
    case 'fleuve': return versLigne(FLEUVES[c.id], h.lat, h.lon) <= 2.4;
    case 'equateur': return Math.abs(h.lat) <= 4.5;
    case 'nuit': return h.jour < -0.03;
    case 'animal': return h.animal === c.id;
  }
  return false;
}
/** La réponse est bonne si l'endroit touché convient, ou un endroit tout proche : les doigts sont gros. */
function estBon(c, h) {
  if (c.g === 'animal') return h.animal === c.id;
  if (h.dehors) return false;
  if (convient(c, h)) return true;
  // en degrés sur le globe, mais jamais moins que la largeur d'un bout de doigt à l'écran (sur un téléphone, le globe est petit)
  const tol = Math.max((age === 4 ? 3.2 : 1.1) / monde.vue.zoom, (age === 4 ? 14 : 9) / monde.vue.rayonPx * 57.3);
  if (c.g === 'terre' || c.g === 'mer') return false;      // la différence entre les deux est justement ce qu'on apprend
  for (let k = 0; k < 8; k++) {
    const a = k * Math.PI / 4, lat = Math.max(-89.9, Math.min(89.9, h.lat + Math.sin(a) * tol)), lon = h.lon + Math.cos(a) * tol / Math.max(0.2, Math.cos(h.lat * Math.PI / 180));
    if (convient(c, {lat, lon, code: monde.lieu(lat, lon), jour: monde.ensoleille(lat, lon)})) return true;
  }
  return false;
}
function decrire(h) {
  if (h.animal) return {nom: ANIMAUX.find(a => a.id === h.animal).nom};
  const p = paysDe(h.lat, h.lon), enclave = age === 7 && enclaveDe(h.lat, h.lon);
  if (enclave) return {nom: enclave.nom};
  if (p && age === 7) return NOMS_PAYS[p];
  if (age === 7) for (const id in FLEUVES) if ((etape && etape.cible && etape.cible.g === 'fleuve') && versLigne(FLEUVES[id], h.lat, h.lon) <= 2.4) return {nom: NOMS_FLEUVES[id]};
  return LIEUX[h.code] || {nom: 'la mer'};
}
const caCest = d => (d.pluriel ? 'Ça, ce sont ' : 'Ça, c’est ') + d.nom + '.';

/* ---- les étiquettes posées sur le globe ---- */
function etiqueter(texte, lat, lon) {
  const el = document.createElement('span'); el.textContent = texte; $('etiquettes').appendChild(el);
  etiquettes.push({el, lat, lon});
}
function oterEtiquettes() { etiquettes.forEach(e => e.el.remove()); etiquettes.length = 0; }
function placerEtiquettes() {
  for (const e of etiquettes) {
    const p = monde.ecran(e.lat, e.lon, 1.09);
    e.el.style.opacity = p.devant ? Math.min(1, (p.face - 0.1) * 5).toFixed(2) : '0';
    e.el.style.transform = 'translate(' + p.x.toFixed(0) + 'px,' + p.y.toFixed(0) + 'px) translate(-50%,-135%)';
  }
}

/* ---- la bulle du bas ---- */
function bulle(texte, o = {}) {
  const b = $('bulle'); clearTimeout(bulle.id);
  ecrire('bTexte', texte); b.classList.toggle('doux', !!o.doux); b.classList.toggle('bravo', !!o.bravo);
  const s = $('bSuite'); s.hidden = !o.suite;
  b.hidden = false; b.classList.remove('arrive'); void b.offsetWidth; b.classList.add('arrive');
  aRedire = texte;
  if (o.suite) { s.onclick = () => { sons.clic(); cacherBulle(); o.suite(); }; s.focus({preventScroll: true}); }
  else bulle.id = plusTard(cacherBulle, o.duree || 10000);
}
function cacherBulle() { $('bulle').hidden = true; clearTimeout(bulle.id); if (etape && !libre) aRedire = etape.dit || etape.texte; }

/* ---- les missions ---- */
function allumer(quoi, bat) {
  if (!quoi) return;
  (quoi.pays || []).forEach(id => monde.contour(id, {bat}));
  if (quoi.fleuves) monde.fleuves(quoi.fleuves, {});
  if (quoi.equateur) monde.equateur(true);
}
function lancerMission(i) {
  toutArreter();
  iMission = i; mission = MISSIONS[age][i]; iEtape = 0; libre = false;
  oterEtiquettes(); monde.oterEpingles(); monde.toutEteindre(); monde.anneau(null);
  monde.poserAnimaux(age === 4 ? ANIMAUX : null, 0.25);
  const saisons = !!mission.saisons;
  $('saisons').hidden = !saisons; document.body.toggleAttribute('data-saisons', saisons);
  choisirSaison(saisons ? 'juin' : 'equinoxe');
  monde.soleil(!!mission.nuit);
  majCompte(false);
  sons.nouvelle();
  lancerEtape();
}
function lancerEtape() {
  etape = mission.etapes[iEtape]; jeton++;
  erreurs = 0; aideMontree = false; tEtape = 0; tCondition = 0; bloque = false;
  monde.anneau(null); cacherBulle(); $('bAide').classList.remove('appelle');
  monde.toutEteindre();
  allumer(etape.montre, age === 4);
  ecrire('mNum', 'Mission ' + (iMission + 1) + ' / ' + MISSIONS[age].length + (age === 7 ? ' · ' + mission.nom : ''));
  ecrire('mTexte', etape.type === 'quiz' ? 'Une question !' : etape.texte);
  poserPicto($('mPicto'), $('mPhoto'), mission.picto);
  const pas = $('mPas'); pas.textContent = '';
  if (mission.etapes.length > 1) mission.etapes.forEach((e, k) => { const s = document.createElement('i'); if (k < iEtape) s.className = 'fait'; else if (k === iEtape) s.className = 'ici'; pas.appendChild(s); });
  const carte = $('mission'); carte.classList.remove('neuve'); void carte.offsetWidth; carte.classList.add('neuve');
  aRedire = etape.dit || etape.texte;
  document.querySelectorAll('#saisons button').forEach(b => b.classList.toggle('appelle', etape.type === 'saison' && b.dataset.saison === etape.vers));
  if (etape.type === 'quiz') {
    bloque = true;
    const j = jeton, ouvrir = () => plusTard(() => { if (j === jeton) ouvrirQuiz(); }, calme ? 100 : 700);
    if (etape.vue) monde.voir(etape.vue[0], etape.vue[1], 1.2, etape.vue[2] || 1).then(ouvrir); else ouvrir();
  } else {
    if (etape.type !== 'touche' && etape.vue) monde.voir(etape.vue[0], etape.vue[1], 1.2, etape.vue[2] || 1);
    else if (etape.depart) monde.voir(etape.depart[0], etape.depart[1], 1.6, etape.depart[2] || 1);      // on approche les petits du bon coin du globe
    else if (age === 4 && Math.abs(monde.vue.lat) > 30) monde.voir(12, monde.vue.lon, 1.2, 1);            // on repart d'un globe droit, sans montrer la réponse
    else if (age === 7 && etape.type === 'touche' && monde.vue.rayonBase < 210) { if (Math.abs(monde.vue.zoom - 1.3) > 0.01) monde.voir(monde.vue.lat, monde.vue.lon, 0.8, 1.3); }   // petit écran : le globe un peu plus gros, les fleuves et les pays aussi
    else if (monde.vue.zoom > 1.01) monde.voir(monde.vue.lat, monde.vue.lon, 0.8, 1);
    dire(etape.dit || etape.texte);
  }
}
function etapeSuivante() {
  iEtape++;
  if (iEtape >= mission.etapes.length) finMission(); else lancerEtape();
}
const seuilAide = () => age === 4 ? 1 : 2;

/** Tourner le globe vers la réponse et l'entourer d'un anneau. */
function montrerCible() {
  aideMontree = true; $('bAide').classList.remove('appelle');
  const c = etape.cible;
  if (etape.type === 'tourne' || etape.type === 'saison') return;
  if (c.g === 'nuit') {
    const j = jeton;
    monde.voir(0, monde.vue.lon, 0.8, 1).then(() => { if (j !== jeton || bloque) return; const p = monde.pointDuCote(true); monde.anneau(p.lat, p.lon, 0.16); });
    return;
  }
  const v = c.g === 'animal' ? (() => { const a = ANIMAUX.find(x => x.id === c.id); return [a.lat * 0.78, a.lon, 1, a.lat, a.lon]; })() : etape.vue;
  if (!v) return;
  const lat = v[3] != null ? v[3] : v[0], lon = v[4] != null ? v[4] : v[1];
  const t = c.g === 'pays' || c.g === 'fleuve' ? 0.11 : c.g === 'animal' ? 0.15 : c.g === 'zone' || c.g === 'equateur' ? 0.1 : 0.17;
  const j = jeton;
  monde.voir(v[0], v[1], 1.3, v[2] || 1).then(() => { if (j === jeton && etape && etape.cible === c && !bloque) monde.anneau(lat, lon, t / (v[2] || 1)); });
}
function demanderAide() {
  if (libre || !etape) { bulle('Fais glisser le globe pour le faire tourner. Touche-le : je te dis où tu es !', {doux: true}); dire($('bTexte').textContent); return; }
  if (bloque) return;
  sons.clic();
  bulle(etape.aide, {doux: true}); dire(etape.aide);
  montrerCible();
}

function toucher(h, x, y) {
  if (ecran !== 'jeu' || bloque) return;
  audio();
  if (h.dehors && !h.animal) return;
  onde(x, y);
  if (libre) { sons.touche(); if (h.animal) monde.sauter(h.animal); const d = decrire(h); const t = h.animal ? ouVit(h.animal) : 'Ici, c’est ' + d.nom + '.'; bulle(t, {duree: 6000}); dire(t); return; }
  if (!etape || etape.type !== 'touche') { sons.touche(); return; }
  if (h.animal) monde.sauter(h.animal);
  if (estBon(etape.cible, h)) reussir(h); else rater(h);
}
function rater(h) {
  erreurs++; sons.oups();
  const hx = Object.assign({}, h, {glace: !estTerre(h.code) && (h.lat > 72 || h.lat < -62), froid: h.lat > 60 || h.lat < -55});
  let t = etape.sinon ? etape.sinon(hx) : null;
  const c = etape.cible;
  if (age === 4) {
    if (!t) t = h.animal ? ouVit(h.animal) : c.g === 'animal' ? 'Ce n’est pas ici. ' + etape.aide : caCest(decrire(h)) + ' ' + etape.aide;
  } else t = (t || caCest(decrire(h)) + ' ') + etape.aide;
  bulle(t, {doux: true}); dire(t);
  if (erreurs >= seuilAide()) montrerCible(); else if (age === 7) $('bAide').classList.add('appelle');
}
function reussir(h) {
  bloque = true; sons.bravo(); monde.anneau(null); cacherBulle(); $('bAide').classList.remove('appelle');
  const c = etape.cible || {}, v = etape.vue;
  // là où l'avion se pose : le lieu lui-même s'il a un nom, sinon l'endroit touché
  let lat = h.lat, lon = h.lon;
  if (c.g === 'animal') { const a = ANIMAUX.find(x => x.id === c.id); lat = a.lat; lon = a.lon; }
  else if (v && ['pays', 'continent', 'ocean', 'zone', 'ligne', 'fleuve', 'sahara'].includes(c.g)) { lat = v[0]; lon = v[1]; }
  else if (etape.type === 'tourne') { lat = etape.lieu[0]; lon = etape.lieu[1]; }
  if (c.g === 'equateur') lat = 0;
  if (c.g === 'pays') monde.contour(c.id, {});
  if (c.g === 'fleuve') monde.fleuves([c.id], {couleur: 0xffe14d, large: 0.024});
  allumer(etape.apres);
  if (c.g !== 'animal') monde.epingle(lat, lon);
  if (etape.etiquette) etiqueter(etape.etiquette, lat, lon);
  const dernier = iEtape === mission.etapes.length - 1, j = jeton;
  const arrive = Promise.race([Promise.all([monde.voler(lat, lon), etape.type === 'tourne' || c.g === 'nuit' || c.g === 'terre' || c.g === 'mer' ? null : monde.voir(lat, lon, 1.5, v && v[2] ? v[2] : 1)]), attendre(4500)]);
  sons.avion();
  arrive.then(() => attendre(dernier ? 500 : 150)).then(() => {
    if (ecran !== 'jeu' || etape == null || j !== jeton) return;      // on est parti ailleurs pendant le vol de l'avion
    if (dernier) finMission(etape.bravo);
    else { bulle(etape.bravo, {bravo: true, suite: etapeSuivante}); dire(etape.bravo + puisContinue()); }
  });
}

/* ---- les questions ---- */
function ouvrirQuiz() {
  if (ecran !== 'jeu') return;
  bloque = true; monde.lever(true);
  $('qSur').textContent = mission.nom;
  ecrire('qQuestion', etape.texte);
  const boite = $('qChoix'); boite.textContent = '';
  $('qAide').hidden = true; $('qSuite').hidden = true;
  etape.choix.forEach(ch => {
    const b = document.createElement('button'); b.type = 'button'; b.textContent = typo(ch.t);
    b.onclick = () => {
      if (!$('qSuite').hidden) return;
      audio();
      const a = $('qAide');
      if (ch.ok) {
        b.classList.add('oui'); sons.bravo();
        [...boite.children].forEach(x => { if (x !== b) { x.disabled = true; x.hidden = true; } });
        a.textContent = typo(etape.bravo); a.classList.add('oui'); a.hidden = false; aRedire = etape.bravo; dire(etape.bravo + puisContinue());
        $('qSuite').hidden = false; $('qSuite').focus({preventScroll: true});
      } else {
        b.classList.add('non'); b.disabled = true; erreurs++; sons.oups();
        a.textContent = typo(ch.aide); a.classList.remove('oui'); a.hidden = false; aRedire = ch.aide; dire(ch.aide);
      }
    };
    boite.appendChild(b);
  });
  $('quiz').hidden = false;
  aRedire = etape.texte + ' ' + etape.choix.map(c => c.t).join(' ? ') + ' ?';
  dire(aRedire);
  $('qSuite').onclick = () => {
    sons.clic(); $('quiz').hidden = true; taire(); monde.lever(false);
    const v = etape.ville, j = jeton;
    if (!v) { etapeSuivante(); return; }
    monde.epingle(v[0], v[1], 0xe8463c); etiqueter(v[2], v[0], v[1]); sons.avion();
    Promise.race([monde.voler(v[0], v[1]), attendre(4500)]).then(() => attendre(900)).then(() => { if (ecran === 'jeu' && j === jeton) etapeSuivante(); });
  };
}

/* ---- les saisons ---- */
let saison = 'equinoxe';
function choisirSaison(nom) {
  saison = nom; monde.saison(nom);
  document.querySelectorAll('#saisons button').forEach(b => b.setAttribute('aria-pressed', b.dataset.saison === nom ? 'true' : 'false'));
  document.documentElement.style.setProperty('--decl', nom === 'juin' ? '-1' : nom === 'decembre' ? '1' : '0');
}

/* ---- fin d'une mission : le tampon ---- */
function majCompte(saute) {
  const c = $('compte'); c.textContent = faites(age);
  if (saute) { c.classList.remove('plus'); void c.offsetWidth; c.classList.add('plus'); }
}
function finMission(texte) {
  bloque = true; cacherBulle();
  const deja = !!garde.fait[age][mission.id];
  garde.fait[age][mission.id] = 1; sauver(); majCompte(!deja);
  let adresse = '';
  // une raison par âge et par mission : rejouer une mission ne redonne pas de paquet
  try { if (window.Paquet) adresse = window.Paquet.donner(String(age), 'globe-3d-' + age + '-' + mission.id) || ''; } catch (e) { adresse = ''; }
  if (adresse) paquetGagne = adresse;
  const tout = faites(age) >= MISSIONS[age].length;
  $('tTitre').textContent = mission.nom;
  const t = (texte || 'Un nouveau tampon pour ton passeport !') + (adresse ? ' Tu gagnes un paquet de cartes !' : '');
  ecrire('tTexte', t);
  $('tSceau').innerHTML = PICTOS[mission.picto] || ''; if (portraits[mission.picto]) $('tSceau').innerHTML = '<img alt="" src="' + portraits[mission.picto] + '">';
  $('tPaquet').hidden = !adresse; if (adresse) $('tLien').href = adresse;
  $('tSuite').textContent = tout && !deja ? 'Terminer' : iMission + 1 < MISSIONS[age].length ? 'Mission suivante' : 'Voir mon passeport';
  const f = $('tampon'); f.hidden = false; f.classList.remove('frappe'); void f.offsetWidth; f.classList.add('frappe');
  $('tSuite').focus({preventScroll: true});
  sons.fete(); plusTard(sons.tampon, calme ? 0 : 420);
  aRedire = t; dire(t + puisContinue());
  $('tSuite').onclick = () => {
    sons.clic(); f.hidden = true; taire();
    if (tout && !deja) finir();
    else if (iMission + 1 < MISSIONS[age].length) lancerMission(iMission + 1);
    else { bloque = false; passerLibre(); ouvrirPasseport(); }
  };
}

/* ---- le passeport ---- */
function ouvrirPasseport() {
  if (!$('quiz').hidden || !$('tampon').hidden) return;
  sons.clic();
  const ul = $('pPages'); ul.textContent = '';
  const ouvertes = premiereAFaire(age);
  MISSIONS[age].forEach((m, i) => {
    const li = document.createElement('li'), b = document.createElement('button'), s = document.createElement('i'), nom = document.createElement('span');
    b.type = 'button';
    const fait = !!garde.fait[age][m.id], ferme = !fait && i > ouvertes;
    s.innerHTML = portraits[m.picto] ? '<img alt="" src="' + portraits[m.picto] + '">' : PICTOS[m.picto] || '';
    nom.textContent = (i + 1) + '. ' + m.nom;
    li.className = fait ? 'fait' : ferme ? 'ferme' : 'ouvert';
    b.setAttribute('aria-label', 'Mission ' + (i + 1) + ', ' + m.nom + (fait ? ', réussie' : ferme ? ', pas encore ouverte' : ', à faire'));
    b.append(s, nom);
    b.onclick = () => {
      if (ferme) { const t = 'Cette mission s’ouvrira quand tu auras réussi les précédentes.'; $('pLecture').textContent = t; dire(t); return; }
      $('passeport').hidden = true; lancerMission(i);
    };
    li.appendChild(b); ul.appendChild(li);
  });
  ecrire('pCompte', faites(age) + ' / ' + MISSIONS[age].length);
  $('pLecture').textContent = 'Touche une mission pour la jouer ou la rejouer.';
  $('passeport').hidden = false; $('pFermer').focus({preventScroll: true}); dire($('pLecture').textContent);
}
function fermerPasseport() { $('passeport').hidden = true; taire(); }

/* ---- début et fin ---- */
function demarrer(a) {
  toutArreter();
  age = a; document.body.setAttribute('data-age', String(age));
  montrer('jeu'); audio();
  const i = premiereAFaire(age);
  lancerMission(i >= MISSIONS[age].length ? 0 : i);
}
function passerLibre() {
  jeton++; libre = true; etape = null; mission = null; bloque = false;
  monde.anneau(null); monde.toutEteindre(); monde.soleil(false); $('saisons').hidden = true; document.body.removeAttribute('data-saisons'); choisirSaison('equinoxe');
  monde.poserAnimaux(age === 4 ? ANIMAUX : null, 0.25);
  const t = 'Touche le globe : je te dis où tu es !';
  $('mNum').textContent = 'Exploration libre'; ecrire('mTexte', t); $('mPas').textContent = '';
  poserPicto($('mPicto'), $('mPhoto'), 'libre'); aRedire = t;
}
function finir() {
  toutArreter(); etape = null; monde.soleil(false);
  ecrire('fTexte', age === 4
    ? 'Tu as trouvé la terre, la mer, le chaud, le froid, les animaux, la France et la nuit. Ton passeport est plein de tampons !'
    : 'Tu connais maintenant les continents, les océans, l’équateur et les pôles, des pays et leurs capitales, et tu sais pourquoi il y a le jour, la nuit et les saisons.');
  $('fPaquet').hidden = !paquetGagne; if (paquetGagne) $('fLien').href = paquetGagne;
  monde.voir(20, monde.vue.lon, 1, 1);
  montrer('final'); sons.fete(); dire($('fTexte').textContent, age === 4);
}

/* ---- à chaque image ---- */
let dernier = 0, enMarche = false, pair = false;
function image(maintenant) {
  if (!enMarche) return;
  requestAnimationFrame(image);
  // derrière l'accueil, la fin, le tampon ou le passeport, le globe n'est qu'un décor : une image sur deux suffit
  const decor = ecran !== 'jeu' || !$('tampon').hidden || !$('passeport').hidden;
  pair = !pair;
  if (decor && pair) return;
  const reel = Math.max(0.001, (maintenant - dernier) / 1000), dt = Math.min(0.05, reel); dernier = maintenant;
  monde.maj(dt); monde.rendre(); if (!decor) monde.mesure(Math.min(reel, 0.5));
  if (ecran !== 'jeu') return;
  placerEtiquettes();
  if (!etape || bloque || libre) return;
  tEtape += dt;
  if (etape.type === 'tourne') {
    const j = monde.ensoleille(etape.lieu[0], etape.lieu[1]);
    if (etape.nuit ? j < -0.1 : j > 0.15) { tCondition += dt; if (tCondition > 0.7) reussir({lat: etape.lieu[0], lon: etape.lieu[1]}); } else tCondition = 0;
  }
  // l'aide vient toute seule si on cherche longtemps
  if (!aideMontree && $('bulle').hidden) {
    if (age === 4 && tEtape > 16) { bulle(etape.aide, {doux: true}); dire(etape.aide); montrerCible(); }
    else if (age === 7 && tEtape > 30) $('bAide').classList.add('appelle');
  }
}
function marche(oui) {
  if (oui && !enMarche && monde) { enMarche = true; dernier = performance.now(); requestAnimationFrame(image); if (ctx && !garde.muet) ctx.resume(); }
  else if (!oui && enMarche) { enMarche = false; taire(); if (ctx) ctx.suspend(); }
}
function onde(x, y) { const t = $('touche'); t.style.transform = 'translate(' + x + 'px,' + y + 'px)'; t.classList.remove('onde'); void t.offsetWidth; t.classList.add('onde'); }

/* ---- le doigt, la souris, le clavier ---- */
function brancher() {
  const toile = $('toile'), doigts = new Map();
  // glisse : le doigt a quitté son point de départ (un doigt d'enfant tremble : on lui laisse un peu de jeu)
  let glisse = false, x0 = 0, y0 = 0, pince = 0;
  toile.addEventListener('pointerdown', e => {
    if (ecran !== 'jeu') return;
    audio();
    doigts.set(e.pointerId, {x: e.clientX, y: e.clientY});
    if (doigts.size === 1) { glisse = false; x0 = e.clientX; y0 = e.clientY; }
    else if (doigts.size === 2) { const [a, b] = [...doigts.values()]; pince = Math.hypot(a.x - b.x, a.y - b.y); glisse = true; }
    try { toile.setPointerCapture(e.pointerId); } catch (err) { /* vieux navigateur */ }
    e.preventDefault();
  });
  toile.addEventListener('pointermove', e => {
    const d = doigts.get(e.pointerId); if (!d) return;
    const dx = e.clientX - d.x, dy = e.clientY - d.y;
    if (doigts.size === 1) {
      if (!glisse && Math.hypot(e.clientX - x0, e.clientY - y0) > (e.pointerType === 'mouse' ? 6 : 14)) glisse = true;
      if (glisse) { monde.glisser(dx, dy, e.timeStamp); monde.anneau(null); toile.classList.add('tient'); }
      else return;                                   // tant que le doigt n'a presque pas bougé, c'est peut-être un simple toucher
    }
    d.x = e.clientX; d.y = e.clientY;
    if (doigts.size === 2) { const [a, b] = [...doigts.values()], p = Math.hypot(a.x - b.x, a.y - b.y); if (pince > 10) monde.zoomer(p / pince); pince = p; }
  });
  const fin = e => {
    if (!doigts.has(e.pointerId)) return;
    const seul = doigts.size === 1;
    doigts.delete(e.pointerId); toile.classList.remove('tient');
    // un toucher, bref ou appuyé : on répond là où le doigt s'est posé
    if (seul) { monde.lacher(e.timeStamp); if (e.type === 'pointerup' && !glisse) toucher(monde.viser(x0, y0), x0, y0); }
  };
  toile.addEventListener('pointerup', fin); toile.addEventListener('pointercancel', fin);
  toile.addEventListener('contextmenu', e => e.preventDefault());
  toile.addEventListener('wheel', e => { if (ecran === 'jeu') { monde.zoomer(e.deltaY < 0 ? 1.08 : 0.92); e.preventDefault(); } }, {passive: false});

  addEventListener('keydown', e => {
    if (ecran !== 'jeu') return;
    if (e.key === 'Escape') { if (!$('passeport').hidden) fermerPasseport(); return; }
    if (!$('quiz').hidden || !$('tampon').hidden || !$('passeport').hidden) return;
    const pas = {ArrowLeft: [40, 0], ArrowRight: [-40, 0], ArrowUp: [0, 40], ArrowDown: [0, -40]}[e.key];
    if (pas) { monde.glisser(pas[0], pas[1]); monde.lacher(); e.preventDefault(); }
    else if (e.key === '+' || e.key === '=') monde.zoomer(1.15);
    else if (e.key === '-') monde.zoomer(0.87);
    else if ((e.key === ' ' || e.key === 'Enter') && e.target === document.body) { const v = monde.vue; toucher(monde.viser(v.cx, v.cy), v.cx, v.cy); e.preventDefault(); }   // toucher le milieu du globe
  });

  document.querySelectorAll('.age').forEach(b => b.addEventListener('click', () => { audio(); apresAppui(b, () => demarrer(+b.dataset.age), !garde.muet); }));
  $('redire').onclick = () => { audio(); dire(aRedire, true); };
  $('bPasseport').onclick = ouvrirPasseport;
  $('qRedire').onclick = $('tRedire').onclick = () => { audio(); dire(aRedire, true); }; $('pRedire').onclick = () => { audio(); dire($('pLecture').textContent, true); };
  $('pFermer').onclick = fermerPasseport;
  $('passeport').addEventListener('click', e => { if (e.target === $('passeport')) fermerPasseport(); });
  $('bAide').onclick = demanderAide;
  $('zPlus').onclick = () => { sons.clic(); monde.zoomer(1.3); };
  $('zMoins').onclick = () => { sons.clic(); monde.zoomer(0.77); };
  document.querySelectorAll('#saisons button').forEach(b => b.addEventListener('click', () => {
    sons.clic(); choisirSaison(b.dataset.saison);
    if (etape && etape.type === 'saison' && !bloque && b.dataset.saison === etape.vers) {
      bloque = true; b.classList.remove('appelle'); const j = jeton;
      attendre(1900).then(() => { if (ecran === 'jeu' && etape && etape.type === 'saison' && j === jeton) { sons.bravo(); bulle(etape.bravo, {bravo: true, suite: etapeSuivante}); } });
    }
  }));
  $('maison').onclick = () => { toutArreter(); etape = null; mission = null; monde.anneau(null); monde.toutEteindre(); monde.soleil(false); oterEtiquettes(); monde.oterEpingles(); choisirSaison('equinoxe'); monde.voir(18, monde.vue.lon, 0.8, 1); montrer('accueil'); };
  $('rejouer').onclick = () => { montrer('jeu'); lancerMission(0); };
  $('changer').onclick = () => { toutArreter(); montrer('accueil'); };
  $('explorer').onclick = () => { montrer('jeu'); oterEtiquettes(); monde.oterEpingles(); passerLibre(); };
  const son = $('son');
  const majSon = () => { son.setAttribute('aria-pressed', garde.muet ? 'true' : 'false'); son.setAttribute('aria-label', garde.muet ? 'Remettre le son' : 'Couper le son'); };
  son.onclick = () => { garde.muet = !garde.muet; sauver(); majSon(); if (garde.muet) { taire(); if (ctx) ctx.suspend(); } else { audio(); sons.clic(); } };
  majSon();

  addEventListener('resize', () => monde.taille());
  addEventListener('orientationchange', () => setTimeout(() => monde.taille(), 200));
  document.addEventListener('visibilitychange', () => marche(!document.hidden));   // onglet caché : tout s'arrête
  addEventListener('pagehide', taire);
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
}

/* ---- départ ---- */
function sansGL() { montrer('sansgl'); }
(function depart() {
  const forceSans = /[?&]sansgl\b/.test(location.search);
  if (forceSans || !webglPossible()) { sansGL(); return; }
  const param = n => { const m = new RegExp('[?&]' + n + '=(\\d+)').exec(location.search); return m ? +m[1] : null; };
  // pour les essais : ?q=0 garde la plus belle image quoi qu'il arrive, ?q=2 la plus légère ; ?age=7&m=3 va droit à une mission
  try { monde = creerMonde($('toile'), {calme, qualite: param('q')}); }
  catch (e) { sansGL(); return; }
  $('toile').addEventListener('webglcontextlost', e => { e.preventDefault(); marche(false); sansGL(); });
  monde.charger(p => { $('avance').style.width = Math.round(p * 100) + '%'; }).then(() => {
    ANIMAUX.forEach(a => { portraits[a.id] = monde.portrait(a.id); });
    // les deux images de l'accueil : de vraies photos du globe
    monde.poserAnimaux(ANIMAUX, 0.22); monde.poserAvion(12, 5); monde.voir(2, 24, 0); monde.maj(0.02);
    $('imgAge4').src = monde.photo();
    monde.poserAnimaux(null); monde.contour('france', {}); monde.equateur(true); monde.poserAvion(40, -12); monde.voir(34, -8, 0); monde.maj(0.02);
    $('imgAge7').src = monde.photo();
    monde.toutEteindre(); monde.poserAvion(46, 2); monde.voir(18, 8, 0);
    brancher();
    montrer('accueil');
    marche(!document.hidden);
    const a = param('age'), m = param('m');
    if (a === 4 || a === 7) { demarrer(a); if (m >= 1 && m <= MISSIONS[a].length) lancerMission(m - 1); }
    window.__globe = {monde, etape: () => etape && {type: etape.type, cible: etape.cible, vue: etape.vue, vers: etape.vers, lieu: etape.lieu, texte: etape.texte}, etat: () => ({age, iMission, iEtape, type: etape && etape.type, ecran, bloque, erreurs, aideMontree, libre, saison, fait: garde.fait, ips: monde.ips, ratio: monde.ratio})};
  }).catch(() => { sansGL(); });
})();
