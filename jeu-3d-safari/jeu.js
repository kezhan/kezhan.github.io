// Le grand safari — le jeu : les écrans, les missions, l'album, les sons et la voix.
// Le monde en 3D est dans monde.js, les animaux et les missions dans donnees.js.
import { MILIEUX, ANIMAUX, A, ALBUM, MISSIONS } from './donnees.js';
import * as Monde from './monde.js';
import { creeEnquetes } from './enquetes.js';
import { ENQUETES } from './grands.js';
import { creeAmbiance } from '../joueurs/sons-nature.js';
const { M } = Monde;

const $ = id => document.getElementById(id);
const Q = new URLSearchParams(location.search);
const calme = matchMedia('(prefers-reduced-motion: reduce)').matches;
const Maj = t => t.charAt(0).toUpperCase() + t.slice(1);
const attends = ms => new Promise(r => setTimeout(r, ms));

// ------------------------------------------------------------------ sons et voix
const Son = {
  ctx: null, actif: true, moteur: null,
  pret() {
    if (!this.ctx) { try { this.ctx = new (window.AudioContext || window.webkitAudioContext)(); } catch (e) { return null; } }
    if (this.ctx.state === 'suspended') this.ctx.resume();
    return this.ctx;
  },
  // une voix : une onde qui glisse de f à f2, avec au besoin un tremblement (trem, en Hz) et un filtre
  note(f, d = .2, type = 'sine', vol = .16, quand = 0, f2 = 0, trem = 0, filtre = 0) {
    if (!this.actif) return;
    const c = this.pret(); if (!c) return;
    const t = c.currentTime + quand, o = c.createOscillator(), g = c.createGain();
    o.type = type; o.frequency.setValueAtTime(f, t);
    if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + d);
    g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(vol, t + Math.min(.04, d / 4)); g.gain.setValueAtTime(vol, t + d * .6); g.gain.exponentialRampToValueAtTime(.0008, t + d);
    let fin = g;
    if (trem) { const l = c.createOscillator(), lg = c.createGain(), g2 = c.createGain(); l.frequency.value = trem; lg.gain.value = .5; g2.gain.value = .6; l.connect(lg).connect(g2.gain); g.connect(g2); fin = g2; l.start(t); l.stop(t + d + .05); }
    if (filtre) { const fl = c.createBiquadFilter(); fl.type = 'lowpass'; fl.frequency.value = filtre; fin.connect(fl); fin = fl; }
    o.connect(g); fin.connect(c.destination); o.start(t); o.stop(t + d + .05);
  },
  bruit(d = .12, freq = 2400, vol = .1, quand = 0, type = 'bandpass') {
    if (!this.actif) return;
    const c = this.pret(); if (!c) return;
    const n = Math.floor(c.sampleRate * d), b = c.createBuffer(1, n, c.sampleRate), x = b.getChannelData(0);
    for (let i = 0; i < n; i++) x[i] = (Math.random() * 2 - 1) * Math.sin(Math.PI * i / n);
    const s = c.createBufferSource(), fl = c.createBiquadFilter(), g = c.createGain();
    s.buffer = b; fl.type = type; fl.frequency.value = freq; fl.Q.value = .8; g.gain.value = vol;
    s.connect(fl).connect(g).connect(c.destination); s.start(c.currentTime + quand);
  },
  clic() { this.bruit(.03, 3000, .25); this.bruit(.05, 1200, .2, .07); this.note(1400, .05, 'square', .04, .07); },
  oups() { this.note(330, .2, 'sine', .11, 0, 250); },
  oui() { [523, 659, 784].forEach((f, i) => this.note(f, .22, 'triangle', .13, i * .09)); },
  bravo() { [523, 659, 784, 1047, 1319].forEach((f, i) => this.note(f, .34, 'triangle', .14, i * .11)); },
  toc() { this.note(660, .07, 'sine', .08); },
  klaxon() { this.note(392, .16, 'square', .05, 0); this.note(494, .22, 'square', .05, .17); },
  // les cris, fabriqués simplement : ils donnent une idée, la voix dit le vrai mot (rugir, barrir…)
  cri(id) {
    const n = this.note.bind(this), b = this.bruit.bind(this);
    switch (id) {
      case 'lion': n(110, 1.3, 'sawtooth', .16, 0, 58, 24, 500); n(74, 1.3, 'sawtooth', .12, .05, 42, 19, 380); b(1.2, 300, .16, 0, 'lowpass'); break;
      case 'elephant': case 'elephanteau': { const k = id === 'elephant' ? 1 : 1.5; n(330 * k, .28, 'sawtooth', .08, 0, 660 * k, 0, 2400); n(660 * k, .75, 'sawtooth', .1, .26, 520 * k, 28, 2600); n(990 * k, .7, 'square', .03, .28, 780 * k, 28, 3000); break; }
      case 'capucin': [[1250, 0], [1250, .2], [1700, .42], [1700, .6]].forEach(([f, q]) => n(f, .15, 'triangle', .13, q, f * 1.35)); break;
      case 'zebre': n(950, .22, 'sawtooth', .06, 0, 1150, 0, 2500); n(1100, .7, 'sawtooth', .07, .2, 420, 17, 2500); break;
      case 'girafe': n(170, .5, 'sine', .08, 0, 150, 6); break;
      case 'jaguar': [0, .32, .64].forEach(q => { n(130, .26, 'sawtooth', .13, q, 90, 34, 700); b(.24, 500, .08, q, 'lowpass'); }); break;
      case 'toucan': [0, .22, .44, .66].forEach(q => { n(340, .13, 'square', .06, q, 300, 60, 1800); b(.1, 1500, .05, q); }); break;
      case 'caiman': n(70, .9, 'sawtooth', .16, 0, 52, 22, 300); b(.8, 200, .12, 0, 'lowpass'); break;
      case 'ours': n(95, 1.0, 'sawtooth', .15, 0, 62, 20, 450); b(.9, 350, .1, 0, 'lowpass'); break;
      case 'ourson': n(210, .5, 'sawtooth', .1, 0, 150, 20, 900); break;
      case 'phoque': [0, .3].forEach(q => n(330, .2, 'sawtooth', .1, q, 210, 30, 1200)); break;
      case 'renard': case 'fennec': [0, .2, .4].forEach(q => n(id === 'fennec' ? 1250 : 950, .12, 'triangle', .1, q, id === 'fennec' ? 800 : 620)); break;
      case 'dromadaire': n(150, 1.1, 'sawtooth', .13, 0, 105, 11, 650); n(226, 1.0, 'square', .04, .05, 160, 11, 800); break;
      case 'vipere': b(.9, 5200, .14, 0, 'highpass'); break;
    }
  },
  // le ronron de la jeep, quand elle roule
  roule(v) {
    if (!this.ctx || !this.actif) { if (this.moteur) this.moteur.g.gain.value = 0; return; }
    if (!this.moteur) {
      const c = this.ctx, o = c.createOscillator(), fl = c.createBiquadFilter(), g = c.createGain();
      o.type = 'sawtooth'; o.frequency.value = 50; fl.type = 'lowpass'; fl.frequency.value = 240; g.gain.value = 0;
      o.connect(fl).connect(g).connect(c.destination); o.start(); this.moteur = { o, g };
    }
    this.moteur.g.gain.value = v * .05; this.moteur.o.frequency.value = 46 + v * 38;
  }
};
// ce qu'on entend autour de la jeep : chaque milieu a ses bruits, très doux ; ils se coupent avec le bouton du son
const Air = creeAmbiance(() => Son.actif && Son.ctx);
function ambianceSonore() {
  const { milieux: [sav, jun, ban, des], averse } = Monde.etatAir(), k = etat.ecran === 'jeu' && $('album').hidden ? 1 : .5;
  Air.regle({ vent: (sav * .35 + jun * .15 + ban * .9 + des * .6) * k, criquets: sav * .8 * k, cigales: jun * .7 * (1 - averse) * k, oiseaux: (sav * .5 + jun) * (1 - averse) * k, grenouilles: jun * .7 * k, gouttes: jun * .5 * k, pluie: averse * k, vagues: ban * .5 * k });
}
let dernierDit = '';
const LG = window.Langues && Langues.active ? Langues.langue : 'fr';
function dire(t, garde = true) {
  if (garde) dernierDit = t;
  if (!Son.actif || !('speechSynthesis' in window)) return;
  try {
    speechSynthesis.cancel();
    const u = new SpeechSynthesisUtterance(LG === 'fr' ? t.replace(/[«»]/g, '').replace(/PAS/g, 'pas') : t);
    u.lang = 'fr-FR'; /* toujours : joueurs/langues.js traduit la phrase et prend la voix de la langue */ u.rate = .95;
    const l = speechSynthesis.getVoices().filter(v => v.lang.toLowerCase().indexOf(LG) === 0), v = l.find(v => /GB/.test(v.lang)) || l[0];
    if (v) u.voice = v;
    speechSynthesis.speak(u);
  } catch (e) {}
}
const tais = () => { try { speechSynthesis.cancel(); } catch (e) {} };

// ------------------------------------------------------------------ ce qui est gardé
const CLE = 'safari-3d';
let memoire = null;                                     // la copie en mémoire : si le stockage est interdit ou plein, la partie continue quand même
function propre(s) {                                    // une sauvegarde abîmée ne doit jamais casser le jeu : on ne garde que ce qui a la bonne forme
  const r = {};
  if (!s || typeof s !== 'object' || Array.isArray(s)) return r;
  for (const age of [4, 7]) {
    const a = s[age]; if (!a || typeof a !== 'object') continue;
    r[age] = { faites: Array.isArray(a.faites) ? [...new Set(a.faites.filter(i => Number.isInteger(i) && i >= 0 && i < MISSIONS[age].length))] : [],
      album: Array.isArray(a.album) ? [...new Set(a.album.filter(id => typeof id === 'string' && A[id]))] : [] };
  }
  const g = s[9]; if (g && typeof g === 'object') {       // les grandes enquêtes : celles qui sont finies, et le niveau choisi (un mot, de « 1 » à « 4 »)
    r[9] = { faites: Array.isArray(g.faites) ? [...new Set(g.faites.filter(i => Number.isInteger(i) && i >= 0 && i < ENQUETES.length))] : [] };
    if (/^[1-4]$/.test(g.niveau)) r[9].niveau = String(g.niveau);
  }
  if (s.muet === true) r.muet = true;
  if (s.age === 4 || s.age === 7 || s.age === 9) r.age = s.age;
  return r;
}
function lis() {
  if (memoire) return memoire;
  let s = null; try { s = JSON.parse(localStorage.getItem(CLE) || '{}'); } catch (e) {}
  return memoire = propre(s);
}
function ecris(f) { const s = lis(); f(s); try { localStorage.setItem(CLE, JSON.stringify(s)); } catch (e) {} }
const faites = age => (lis()[age] || {}).faites || [];
const album = age => (lis()[age] || {}).album || [];
function note(age, i) { ecris(s => { const a = s[age] = s[age] || {}; a.faites = a.faites || []; if (!a.faites.includes(i)) a.faites.push(i); }); }
function colle(age, id) { ecris(s => { const a = s[age] = s[age] || {}; a.album = a.album || []; if (!a.album.includes(id)) a.album.push(id); }); }

// ------------------------------------------------------------------ l'état, les écrans
const etat = { age: 0, mission: -1, etape: 0, attend: null, erreurs: 0, jeton: 0, ecran: 'charge', choisi: [] };
let IMG = {};                                           // les portraits des animaux
function ecran(nom) {
  etat.ecran = nom; document.body.dataset.ecran = nom;
  for (const id of ['charge', 'accueil', 'plan', 'enquetes', 'enquete', 'jeu', 'fin']) $(id).hidden = id !== nom;
  $('versPlan').hidden = !(nom === 'jeu' || nom === 'fin' || nom === 'enquete');
  $('num').hidden = nom !== 'jeu'; $('ouvreAlbum').hidden = !(nom === 'jeu' || nom === 'plan');
  $('redire').hidden = nom !== 'jeu' && nom !== 'enquete' && !(etat.age === 4 && (nom === 'plan' || nom === 'fin'));
  Monde.rythme(nom === 'jeu' || nom === 'enquete' ? 1 : 2);                  // derrière un écran de menu, le paysage se contente d'une image sur deux
  mesureZone();
}
// la bande de l'écran que l'interface laisse libre : le paysage s'y cadre (voir Monde.zoneLibre)
function mesureZone() {
  if (!M.pret) return;
  if (etat.ecran === 'enquete') { Eq.cadre(); return; }
  const H = innerHeight; let haut = $('haut').getBoundingClientRect().bottom, bas = H;
  if (etat.ecran === 'jeu') {
    for (const id of ['consigne', 'aide']) { const e = $(id); if (!e.hidden && e.className !== 'info') haut = Math.max(haut, e.getBoundingClientRect().bottom); }
    for (const id of ['choix', 'ordre', 'suite', 'milieux']) { const e = $(id); if (e.hidden) continue; const r = e.getBoundingClientRect(); if (r.height) bas = Math.min(bas, r.top); }
  } else { haut = H * .1; bas = H * .9; }
  Monde.zoneLibre(haut / H, bas / H);
}
const ICONES = {
  savane: '<svg viewBox="0 0 48 48"><circle cx="35" cy="12" r="6" fill="#ffd84a"/><path d="M4 40h40" stroke="#8a6a2a" stroke-width="3" stroke-linecap="round"/><path d="M22 40c0-8 1-12 3-16M25 24c-3-3-8-4-14-3 3-6 22-8 30 0-6-1-12 0-16 3" fill="#5f8a2c" stroke="#3f6a1c" stroke-width="2" stroke-linejoin="round" stroke-linecap="round"/></svg>',
  jungle: '<svg viewBox="0 0 48 48"><path d="M24 44V20" stroke="#5a3f24" stroke-width="4" stroke-linecap="round"/><path d="M24 22C12 22 6 14 5 6c9 0 18 5 19 16zM24 22c12 0 18-8 19-16-9 0-18 5-19 16zM24 30c-9 1-15-3-18-9 8-1 15 2 18 9zM24 30c9 1 15-3 18-9-8-1-15 2-18 9z" fill="#3fae4a" stroke="#1f6a2c" stroke-width="2" stroke-linejoin="round"/></svg>',
  banquise: '<svg viewBox="0 0 48 48"><g stroke="#2f7fb8" stroke-width="3.4" stroke-linecap="round" fill="none"><path d="M24 5v38M7.5 14.5l33 19M7.5 33.5l33-19"/><path d="M19 9l5 5 5-5M19 39l5-5 5 5M8 22l6-1.500-2-6M40 26l-6 1.500 2 6M10 31l6 1.500 1.500-6M38 17l-6-1.500-1.500 6"/></g></svg>',
  desert: '<svg viewBox="0 0 48 48"><circle cx="34" cy="13" r="7" fill="#ffb82a"/><path d="M2 42c8-16 14-18 20-8 5-10 12-12 24 8z" fill="#e8a84a" stroke="#b87a2a" stroke-width="2" stroke-linejoin="round"/></svg>',
  chaud: '<svg viewBox="0 0 48 48"><circle cx="24" cy="24" r="10" fill="#ffc62a" stroke="#e08a1a" stroke-width="2.500"/><g stroke="#e08a1a" stroke-width="3.400" stroke-linecap="round"><path d="M24 4v6M24 38v6M4 24h6M38 24h6M9.900 9.900l4.200 4.200M33.900 33.900l4.200 4.200M9.900 38.100l4.200-4.200M33.900 14.100l4.200-4.200"/></g></svg>',
  froid: '<svg viewBox="0 0 48 48"><g stroke="#2f7fb8" stroke-width="3.400" stroke-linecap="round" fill="none"><path d="M24 5v38M7.500 14.500l33 19M7.500 33.500l33-19"/><path d="M19 9l5 5 5-5M19 39l5-5 5 5"/></g></svg>'
};
ICONES.banquise = ICONES.froid;
// les empreintes, dessinées simplement (vues de dessus, l'avant en haut)
const EMPREINTES = {
  sabot: '<svg viewBox="0 0 60 60"><path d="M30 8c13 0 20 10 20 24 0 9-3 16-7 20l-8-6h-10l-8 6c-4-4-7-11-7-20C10 18 17 8 30 8z" fill="#5a4630"/><path d="M30 52l-5-12h10z" fill="#fff8ec"/></svg>',
  felin: '<svg viewBox="0 0 60 60" fill="#5a4630"><path d="M30 30c9 0 17 6 17 14 0 7-6 9-10 7-3-1-5-2-7-2s-4 1-7 2c-4 2-10 0-10-7 0-8 8-14 17-14z"/><ellipse cx="12" cy="24" rx="5.500" ry="7.500" transform="rotate(-18 12 24)"/><ellipse cx="23" cy="13" rx="5.500" ry="8"/><ellipse cx="37" cy="13" rx="5.500" ry="8"/><ellipse cx="48" cy="24" rx="5.500" ry="7.500" transform="rotate(18 48 24)"/></svg>',
  ours: '<svg viewBox="0 0 60 60" fill="#5a4630"><path d="M30 26c13 0 22 6 22 16 0 9-8 13-22 13S8 51 8 42c0-10 9-16 22-16z"/><g><ellipse cx="9" cy="23" rx="4" ry="5.500" transform="rotate(-24 9 23)"/><ellipse cx="19" cy="16" rx="4.200" ry="6"/><ellipse cx="30" cy="13.500" rx="4.400" ry="6.200"/><ellipse cx="41" cy="16" rx="4.200" ry="6"/><ellipse cx="51" cy="23" rx="4" ry="5.500" transform="rotate(24 51 23)"/></g><g stroke="#5a4630" stroke-width="2.200" stroke-linecap="round"><path d="M6 14l-1.500-5M18 6.500 17.500 1.500M30 4V-1M42 6.500l.5-5M54 14l1.500-5"/></g></svg>',
  coussin: '<svg viewBox="0 0 60 60"><path d="M30 12c14 0 21 12 21 24 0 11-8 17-21 17S9 47 9 36c0-12 7-24 21-24z" fill="#5a4630" opacity=".38"/><path d="M28 8c-9 1-14 10-14 22 0 9 3 14 8 14 5 0 7-5 7-14zM32 8c9 1 14 10 14 22 0 9-3 14-8 14-5 0-7-5-7-14z" fill="#5a4630"/></svg>',
  oiseau: '<svg viewBox="0 0 60 60" fill="none" stroke="#5a4630" stroke-width="5" stroke-linecap="round"><path d="M30 30 20 6M30 30 41 7M30 30 17 53M30 30 44 52"/><circle cx="30" cy="30" r="4" fill="#5a4630"/></svg>'
};

// ------------------------------------------------------------------ le plan des missions
function plan() {
  tais(); etat.jeton++; etat.mission = -1; etat.attend = null; clearTimeout(tCoup); Monde.zoomSur(null); Monde.montre(null);
  const age = etat.age, L = MISSIONS[age], f = faites(age), prochaine = L.findIndex((m, i) => !f.includes(i));
  $('missions').innerHTML = '';
  L.forEach((m, i) => {
    const b = document.createElement('button'); b.type = 'button'; b.className = 'mission' + (f.includes(i) ? ' faite' : '') + (i === prochaine ? ' suivante' : '');
    b.innerHTML = `<b>${i + 1}</b><span>${m.titre}</span><i aria-hidden="true">${f.includes(i) ? '★' : i === prochaine ? '▶' : ''}</i>`;
    b.setAttribute('aria-label', `Mission ${i + 1} : ${m.titre}${f.includes(i) ? ' (réussie)' : ''}`);
    b.onclick = () => { Son.pret(); Son.toc(); ouvre(() => mission(i)); };
    $('missions').append(b);
  });
  majCompte(); ecran('plan');
  if (age === 4) dire(f.length ? 'Choisis une mission !' : 'Touche le numéro un pour partir en safari !');
}

// ------------------------------------------------------------------ une mission, étape par étape
function majCompte() { $('compte').textContent = album(etat.age).filter(id => ALBUM.includes(id)).length; }
function mission(i) {
  etat.mission = i; etat.etape = 0; ecran('jeu'); milieux(); etape();
}
function milieux() {
  const n = $('milieux'); n.innerHTML = '';
  MILIEUX.forEach((m, k) => {
    const b = document.createElement('button'); b.type = 'button'; b.dataset.k = k; b.style.setProperty('--c', m.coul);
    b.innerHTML = ICONES[m.id] + `<span>${m.nom.replace(/^L[ae] /, '')}</span>`;
    b.setAttribute('aria-label', 'Aller ' + m.dans);
    b.onclick = () => { if (M.enRoute) return; Son.pret(); if (k === M.lieuIci) { dire(COURT[k], false); return; } Son.klaxon(); cache('aide'); route(k); };
    n.append(b);
  });
  majMilieux();
}
const COURT = ['La savane. Il fait chaud !', 'La jungle. Il fait chaud, et il pleut souvent !', 'La banquise. Brr, il fait très froid !', 'Le désert. Il fait très chaud !'];
function majMilieux() {
  for (const b of $('milieux').children) { b.classList.toggle('ici', +b.dataset.k === M.lieuIci && !M.enRoute); b.disabled = M.enRoute; }
}
function clignote(k) { for (const b of $('milieux').children) b.classList.toggle('appel', +b.dataset.k === k); }
let arrivee = null;
function route(k) {                       // la jeep part ; la promesse se réalise à l'arrivée
  return new Promise(ok => {
    arrivee = ok; Monde.montre(null); clignote(-1);
    Monde.allerA(k, false); majMilieux();
  });
}
M.surArrivee = (k, aRoule) => {
  majMilieux();
  const e = etapeIci();
  if (aRoule && etat.ecran === 'jeu' && !(e && e.t !== 'photo')) {       // une balade libre : on dit où l'on arrive
    info(MILIEUX[k].arrivee);
    if (etat.age === 4) dire(COURT[k] + (e && !etat.attend ? ' ' + e.dire : ''), false);
  }
  if (arrivee) { const f = arrivee; arrivee = null; f(k); }
};
const etapeIci = () => etat.mission >= 0 ? MISSIONS[etat.age][etat.mission].etapes[etat.etape] : null;
function montreEl(id, oui = true) { $(id).hidden = !oui; }
const cache = id => montreEl(id, false);
let tInfo = 0;
function info(t) { const a = $('aide'); a.textContent = t; a.className = 'info'; a.hidden = false; clearTimeout(tInfo); tInfo = setTimeout(() => { if (a.className === 'info') a.hidden = true; }, 6500); }
function aide(t) { const a = $('aide'); clearTimeout(tInfo); a.textContent = t; a.className = 'aide'; a.hidden = false; a.style.animation = 'none'; void a.offsetWidth; a.style.animation = ''; }

async function etape() {
  const jeton = ++etat.jeton, e = etapeIci(), L = MISSIONS[etat.age][etat.mission];
  etat.erreurs = 0; etat.attend = null; etat.choisi = [];
  $('num').textContent = `Mission ${etat.mission + 1} · ${etat.etape + 1}/${L.etapes.length}`;
  for (const id of ['aide', 'choix', 'ordre', 'suite', 'image', 'ecoute']) cache(id);
  $('consigne').className = ''; $('jeu').dataset.type = e.t;
  Monde.montre(null); Monde.zoomSur(null); clignote(-1);
  clearTimeout(tCoup);
  // une question se pose devant le bon paysage : la jeep y va toute seule
  if (e.t !== 'photo' && e.lieu != null && (e.lieu !== M.lieuIci || M.enRoute)) {
    $('texte').textContent = 'En route ' + ['pour la savane', 'pour la jungle', 'pour la banquise', 'pour le désert'][e.lieu] + '…';
    $('jeu').dataset.type = 'route';
    if (etat.age === 4) dire($('texte').textContent, false);
    await route(e.lieu); if (jeton !== etat.jeton) return;
    $('jeu').dataset.type = e.t;
  }
  $('texte').textContent = e.dire;
  if (e.t === 'photo') {
    if (e.montre && !e.sansImage) image(`<img src="${IMG[e.montre]}" alt="">`);
    if (e.empreinte) image(EMPREINTES[e.empreinte], 'trace');
    if (e.cri) { montreEl('ecoute'); setTimeout(() => jeton === etat.jeton && Son.cri(e.cri), etat.age === 4 ? 2600 : 600); }
    etat.attend = 'photo';
    coupDePouce(jeton);
  } else if (e.t === 'choix') {
    if (e.image) image(`<img src="${IMG[e.image]}" alt="">`);
    if (e.vedette) Monde.zoomSur(e.vedette);
    const c = $('choix'); c.innerHTML = ''; c.className = e.options[0].animal ? 'images' : e.options[0].icone ? 'icones' : 'textes';
    const ordreO = e.options.map((o, i) => i);
    if (etat.age === 7 && !e.options[0].icone && e.options.length > 2 && !/herbivore|mammifère/.test(e.options[0].txt + e.options[1].txt)) ordreO.sort(() => Math.random() - .5);
    for (const i of ordreO) {
      const o = e.options[i], b = document.createElement('button'); b.type = 'button'; b.dataset.i = i;
      if (o.animal) { b.innerHTML = `<img src="${IMG[o.animal]}" alt=""><span>${A[o.animal].court || A[o.animal].nom}</span>`; b.setAttribute('aria-label', A[o.animal].nom); }
      else if (o.icone) { b.innerHTML = ICONES[o.icone] + `<span>${o.txt}</span>`; b.setAttribute('aria-label', o.txt); }
      else b.textContent = o.txt;
      b.onclick = () => repond(b, o);
      c.append(b);
    }
    montreEl('choix'); etat.attend = 'choix';
  } else if (e.t === 'ordre') {
    prepareOrdre(e); etat.attend = 'ordre';
  }
  if (etat.age === 4) dire(e.dire); else dernierDit = e.dire;
}
function image(html, classe = '') { const i = $('image'); i.innerHTML = html; i.className = classe; i.hidden = false; }

// à 4 ans, si rien ne vient, on montre le chemin : d'abord le bon bouton, puis l'animal lui-même
let tCoup = 0;
function coupDePouce(jeton, tour = 0) {
  clearTimeout(tCoup);
  tCoup = setTimeout(() => {
    if (jeton !== etat.jeton || etat.attend !== 'photo') return;
    const e = etapeIci(); if (!e) return;
    if (!M.enRoute && $('album').hidden) {
      const k = lieuDe(e);
      if (k != null && k !== M.lieuIci) { if (e.lieu != null || tour >= 1) clignote(k); }
      else if (etat.age === 4 && tour >= 1) montreCible(e);
    }
    coupDePouce(jeton, tour + 1);
  }, etat.age === 4 ? (tour ? 14000 : 9000) : 40000);
}
function montreCible(e) { const id = ANIMAUX.find(a => e.bon(a.id) && a.milieu === M.lieuIci); if (id) Monde.montre(id.id); }
// le milieu où il faut aller pour cette photo : celui de l'étape, ou, s'il n'est pas donné, celui d'un bon animal (rien s'il y en a un ici)
function lieuDe(e) {
  if (e.lieu != null) return e.lieu;
  const bons = ANIMAUX.filter(a => e.bon(a.id));
  return bons.some(a => a.milieu === M.lieuIci) || !bons.length ? null : bons[0].milieu;
}

// ------------------------------------------------------------------ toucher un animal : la photo
function touche(id) {
  const a = A[id], age = etat.age, nouveau = !album(age).includes(a.bebe || id);
  Son.pret(); Son.clic();
  const img = Monde.photo(id);
  $('eclair').classList.remove('vu'); void $('eclair').offsetWidth; $('eclair').classList.add('vu');
  colle(age, a.bebe || id); if (a.bebe) colle(age, id); majCompte();
  $('photoImg').src = img || IMG[id]; $('photoNom').innerHTML = Maj(a.nom) + (nouveau ? ' <b>nouveau !</b>' : '');
  const p = $('photo'); p.hidden = false; p.style.animation = 'none'; void p.offsetWidth; p.style.animation = '';
  clearTimeout(touche.t); touche.t = setTimeout(() => { p.hidden = true; }, 2300);
  Monde.saute(id);
  setTimeout(() => Son.cri(id), 250);
  const e = etapeIci();
  if (etat.attend !== 'photo' || !e) { if (age === 4) dire(Maj(a.le) + ' !', false); else info(a.signe); return; }
  if (e.bon(id)) return reussi(id);
  // ce n'est pas lui : on dit qui c'est, et on aide
  etat.erreurs++;
  const perso = typeof e.non === 'function' ? e.non(id) : e.non && e.non[id];
  const ailleurs = e.lieu != null && a.milieu !== e.lieu && M.lieuIci !== e.lieu;
  const t = perso || (ailleurs ? `Ça, c’est ${a.le}. Pour cette photo, il faut aller ${MILIEUX[e.lieu].dans} : touche le bouton « ${MILIEUX[e.lieu].nom.replace(/^L[ae] /, '')} ».` : `Ça, c’est ${a.le}. ${e.indice}`);
  if (ailleurs) clignote(e.lieu);
  setTimeout(() => Son.oups(), 500);
  aide(t); if (age === 4) dire(t, false);
  if (etat.erreurs >= 2) {
    const k = lieuDe(e);
    if (k != null && k !== M.lieuIci) { if (e.lieu != null || etat.erreurs >= 3) clignote(k); } else if (age === 4 || etat.erreurs >= 3) montreCible(e);
  }
  coupDePouce(etat.jeton);
}
function reussi(id) {
  const e = etapeIci(); if (!e) return;
  etat.attend = null; clearTimeout(tCoup); Monde.montre(null); clignote(-1);
  setTimeout(() => Son.oui(), 420);
  cache('aide'); cache('choix'); cache('ordre'); cache('image'); cache('ecoute');
  $('texte').textContent = e.apres; $('consigne').className = 'bravo';
  const dernier = etat.etape === MISSIONS[etat.age][etat.mission].etapes.length - 1;
  $('suite').textContent = dernier ? 'Mission réussie !' : 'Continuer';
  montreEl('suite'); $('jeu').dataset.type = 'bravo';
  if (etat.age === 4) dire(e.apres); else dernierDit = e.apres;
}
$('suite').onclick = async () => {
  if ($('suite').hidden || !etapeIci()) return;
  Son.toc(); tais();
  const e = etapeIci(), L = MISSIONS[etat.age][etat.mission].etapes;
  cache('suite');
  if (e.puis != null && e.puis !== M.lieuIci) { const j = etat.jeton; $('texte').textContent = 'En route…'; $('consigne').className = ''; await route(e.puis); if (j !== etat.jeton) return; await attends(calme ? 300 : 1800); if (j !== etat.jeton) return; }
  if (etat.etape < L.length - 1) { etat.etape++; etape(); } else fin();
};

// ------------------------------------------------------------------ les questions à choix
function repond(b, o) {
  if (etat.attend !== 'choix') return;
  Son.pret();
  if (o.ok) { b.classList.add('juste'); for (const x of $('choix').children) x.disabled = true; etat.attend = null; const j = etat.jeton; setTimeout(() => j === etat.jeton && reussi(), 650); Son.toc(); return; }
  etat.erreurs++; b.classList.add('faux'); b.disabled = true; Son.oups();
  aide(o.pourquoi); if (etat.age === 4) dire(o.pourquoi, false);
}

// ------------------------------------------------------------------ la chaîne alimentaire à remettre en ordre
function prepareOrdre(e) {
  const cases = $('cases'), tuiles = $('tuiles'); cases.innerHTML = ''; tuiles.innerHTML = '';
  etat.choisi = e.chaine.map(() => null);
  e.chaine.forEach((_, i) => {
    if (i) cases.insertAdjacentHTML('beforeend', '<i aria-hidden="true">→</i>');
    const c = document.createElement('button'); c.type = 'button'; c.className = 'case'; c.dataset.i = i; c.setAttribute('aria-label', `Place ${i + 1} : vide`);
    c.onclick = () => { if (etat.attend !== 'ordre' || etat.choisi[i] == null) return; Son.toc(); etat.choisi[i] = null; majOrdre(e); };
    cases.append(c);
  });
  const melange = e.chaine.map((t, i) => i).sort(() => Math.random() - .5);
  if (melange.every((v, i) => v === i)) melange.reverse();
  for (const i of melange) {
    const b = document.createElement('button'); b.type = 'button'; b.className = 'tuile'; b.dataset.i = i; b.textContent = e.chaine[i];
    b.onclick = () => {
      if (etat.attend !== 'ordre') return;
      const libre = etat.choisi.indexOf(null); if (libre < 0) return;
      Son.pret(); Son.toc(); etat.choisi[libre] = i; majOrdre(e);
      if (!etat.choisi.includes(null)) { const j = etat.jeton; setTimeout(() => j === etat.jeton && verifieOrdre(e), 450); }
    };
    tuiles.append(b);
  }
  majOrdre(e); montreEl('ordre');
}
function majOrdre(e) {
  [...$('cases').querySelectorAll('.case')].forEach((c, i) => { const v = etat.choisi[i]; c.textContent = v == null ? '?' : e.chaine[v]; c.classList.toggle('pleine', v != null); c.classList.remove('faux'); c.setAttribute('aria-label', `Place ${i + 1} : ${v == null ? 'vide' : e.chaine[v]}`); });
  for (const b of $('tuiles').children) b.disabled = etat.choisi.includes(+b.dataset.i);
}
function verifieOrdre(e) {
  if (etat.attend !== 'ordre') return;
  if (etat.choisi.every((v, i) => v === i)) { etat.attend = null; for (const c of $('cases').querySelectorAll('.case')) c.classList.add('juste'); const j = etat.jeton; setTimeout(() => j === etat.jeton && reussi(), 700); return; }
  etat.erreurs++; Son.oups();
  const cs = [...$('cases').querySelectorAll('.case')];
  const premier = etat.choisi[0];
  aide(premier !== 0 ? `Presque toutes les chaînes alimentaires commencent par ce qui grandit grâce au soleil, sans manger personne${etat.erreurs > 1 ? ' : ici, ' + e.chaine[0] : ''}. Les bonnes cases restent en place, replace les autres.`
    : `Bon début ! Maintenant : qui mange ${e.chaine[0]} ? Et qui est le plus fort, tout au bout de la chaîne ? Replace les autres cases.`);
  etat.choisi.forEach((v, i) => { if (v !== i) { cs[i].classList.add('faux'); } });
  const j = etat.jeton; setTimeout(() => { if (j !== etat.jeton || etat.attend !== 'ordre') return; etat.choisi = etat.choisi.map((v, i) => v === i ? v : null); majOrdre(e); }, 900);
}

// ------------------------------------------------------------------ la fin d'une mission
function fin() {
  const age = etat.age, i = etat.mission, L = MISSIONS[age], deja = faites(age).includes(i);
  note(age, i); etat.attend = null; Monde.zoomSur(null);
  let adresse = '';
  try { if (window.Paquet) adresse = window.Paquet.donner(String(age), 'safari-3d-' + age + '-mission-' + (i + 1)) || ''; } catch (e) {}
  const tout = faites(age).length >= L.length, n = album(age).filter(id => ALBUM.includes(id)).length;
  $('finSur').textContent = `Mission ${i + 1} réussie`;
  $('finTitre').textContent = tout ? 'Bravo, grand reporter !' : 'Bravo !';
  $('finTxt').textContent = (tout ? 'Tu as réussi toutes les missions du safari. ' : '') + (n >= ALBUM.length ? 'Ton album est complet : 14 animaux !' : `Ton album compte ${n} ${n > 1 ? 'animaux' : 'animal'} sur 14.`) + (adresse ? ' Un paquet de cartes t’attend !' : '');
  $('paquet').hidden = !adresse; if (adresse) $('paquet').href = adresse;
  const suivante = i < L.length - 1;
  $('finSuite').textContent = suivante ? 'Mission suivante' : 'Revoir les missions';
  $('finSuite').onclick = () => { Son.toc(); suivante ? mission(i + 1) : plan(); };
  $('finPlan').hidden = !suivante;
  ecran('fin'); Son.bravo();
  if (age === 4) dire((tout ? 'Bravo ! Tu as réussi toutes les missions !' : 'Bravo ! Mission réussie !') + (adresse ? ' Un paquet de cartes t’attend !' : '') + (suivante ? ' Touche le gros bouton pour continuer.' : ''));
}

// ------------------------------------------------------------------ l'album
let albumDit = '';                                      // à 4 ans, l'album parle aussi, et se réécoute
const direAlbum = t => { albumDit = t; dire(t, false); };
function ouvreAlbum() {
  const age = etat.age, vus = album(age), p = $('pages'); p.innerHTML = ''; cache('fiche'); tais();
  $('albumCompte').textContent = `${vus.filter(id => ALBUM.includes(id)).length} / ${ALBUM.length}`;
  MILIEUX.forEach((m, k) => {
    const rang = document.createElement('div'); rang.className = 'rang'; rang.style.setProperty('--c', m.coul);
    rang.innerHTML = `<h3>${m.nom}</h3>`;
    for (const a of ANIMAUX.filter(a => a.milieu === k && !a.bebe)) {
      const vu = vus.includes(a.id), b = document.createElement('button'); b.type = 'button'; b.className = 'page' + (vu ? '' : ' vide');
      b.innerHTML = vu ? `<img src="${IMG[a.id]}" alt=""><span>${a.court || a.nom}</span>` : '<em>?</em><span>à trouver</span>';
      b.setAttribute('aria-label', vu ? a.nom : 'Un animal à trouver ' + m.dans);
      b.onclick = () => { Son.pret(); Son.toc(); vu ? fiche(a) : (age === 4 ? direAlbum('Cet animal vit ' + m.dans + '. À toi de le trouver !') : ficheVide(m)); };
      rang.append(b);
    }
    p.append(rang);
  });
  $('album').hidden = false; Monde.rythme(3); $('albumRedire').hidden = age !== 4;
  if (age === 4) direAlbum('Voici ton album. Touche une image pour écouter ce qu’elle raconte !');
}
/** Un « ! » ou un « : » ne se retrouve jamais seul au début d'une ligne. */
const typo = t => t.replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0');
function fiche(a) {
  const m = MILIEUX[a.milieu], L = [];
  $('ficheImg').src = IMG[a.id]; $('ficheImg').hidden = false; $('ficheNom').textContent = Maj(a.le);
  if (etat.age === 4) { L.push(a.signe, `Il vit ${m.dans} : il y fait ${m.temp}.`.replace(/^Il/, /^la /.test(a.le) ? 'Elle' : 'Il'), a.verbe); direAlbum(`${Maj(a.le)}. ${a.signe} ${a.verbe}`); setTimeout(() => Son.cri(a.id), 300); }
  else {
    L.push(`<b>Milieu :</b> ${m.nom.toLowerCase()}, ${m.ou}.`, `<b>Groupe :</b> ${a.classe}${a.regime ? ', ' + a.regime : ''}. ${a.mange}`, a.fait, ...(a.pres ? [`<b>De près :</b> ${a.pres}`] : []), `<b>Cri :</b> ${a.verbe}`);
    if (a.menace) L.push(`<b class="alerte">${a.menace}</b>`);
    if (a.id === 'ours') L.push('Les manchots, eux, vivent au sud de la Terre : ils ne croisent jamais l’ours polaire.');
    setTimeout(() => Son.cri(a.id), 200);
  }
  $('ficheFaits').innerHTML = L.map(t => `<li>${typo(t)}</li>`).join(''); histoire(a); $('fiche').hidden = false;
  $('fiche').scrollIntoView({ block: 'nearest', behavior: calme ? 'auto' : 'smooth' });
}
/** Une petite histoire vraie : la question d'abord, la réponse ensuite. Rien n'est compté : on a le droit de se tromper. */
function histoire(a) {
  const z = $('ficheHist'), h = etat.age === 4 ? null : a.histoire; z.hidden = !h; z.innerHTML = ''; if (!h) return;
  const q = document.createElement('p'), rang = document.createElement('div'); q.innerHTML = typo('<b>Devine :</b> ' + h.q); rang.className = 'devine';
  for (const [t, bon] of h.r.map((t, i) => [t, !i, Math.random()]).sort((x, y) => x[2] - y[2])) {
    const b = document.createElement('button'); b.type = 'button'; b.textContent = t; if (bon) b.dataset.bon = 1;
    b.onclick = () => {
      Son.pret(); Son.toc(); for (const x of rang.children) { x.disabled = true; x.classList.toggle('bon', !!x.dataset.bon); }
      const p = document.createElement('p'); p.className = 'puis'; p.setAttribute('role', 'status'); p.textContent = typo((bon ? 'Oui ! ' : 'Eh non : ' + h.r[0].charAt(0).toLowerCase() + h.r[0].slice(1) + '. ') + h.puis); z.append(p);
      if (h.lien) { const l = document.createElement('a'); l.className = 'suite'; l.href = h.lien[0]; l.textContent = h.lien[1]; z.append(l); }
      z.lastChild.scrollIntoView({ block: 'nearest', behavior: calme ? 'auto' : 'smooth' });
    };
    rang.append(b);
  }
  z.append(q, rang);
}
function ficheVide(m) { $('ficheHist').hidden = true; $('ficheImg').hidden = true; $('ficheNom').textContent = 'À trouver…'; $('ficheFaits').innerHTML = `<li>Cet animal vit ${m.dans}, ${m.ou}. Va le photographier !</li>`; $('fiche').hidden = false; }
$('albumRedire').onclick = () => { Son.pret(); if (albumDit) dire(albumDit, false); };
$('ouvreAlbum').onclick = () => { Son.pret(); Son.toc(); if (M.complet) ouvreAlbum(); else ouvre(() => { plan(); ouvreAlbum(); }); };
function fermeAlbum() { tais(); $('album').hidden = true; Monde.rythme(etat.ecran === 'jeu' ? 1 : 2); }
$('fermeAlbum').onclick = () => { Son.toc(); fermeAlbum(); };
$('album').addEventListener('click', ev => { if (ev.target === $('album')) fermeAlbum(); });
document.addEventListener('keydown', ev => { if (ev.key === 'Escape' && !$('album').hidden) fermeAlbum(); });

// ------------------------------------------------------------------ les boutons
$('son').onclick = () => {
  Son.actif = !Son.actif; $('son').setAttribute('aria-pressed', Son.actif); $('son').setAttribute('aria-label', Son.actif ? 'Couper le son' : 'Remettre le son');
  ecris(s => { s.muet = !Son.actif; });
  ambianceSonore(); if (!Son.actif) { tais(); Son.roule(0); } else { Son.pret(); Son.toc(); }
};
$('redire').onclick = () => { Son.pret(); if (dernierDit) dire(dernierDit); const e = etat.ecran === 'jeu' && etapeIci(); if (e && e.cri && etat.attend === 'photo') setTimeout(() => Son.cri(e.cri), 2200); };
$('ecoute').onclick = () => { Son.pret(); const e = etapeIci(); if (e && e.cri) Son.cri(e.cri); };
$('versPlan').onclick = () => { Son.toc(); etat.ecran === 'enquete' ? Eq.carte() : plan(); };
$('finPlan').onclick = () => { Son.toc(); plan(); };
$('changerAge').onclick = () => { Son.toc(); tais(); ecran('accueil'); };
// les grandes enquêtes, la série difficile : ouverte à tous ; un joueur déjà fort y arrive tout droit, et revient aux missions photo d'un bouton
const choisis = age => { etat.age = age; document.body.dataset.age = age; ecris(s => { s.age = age; }); };
const versEnquetes = () => { choisis(9); Eq.carte(); };
const Eq = creeEnquetes({ $, M, Son, tais, ecran, lis, ecris, etat, ouvre, dire: (t, note) => { if (note) { dernierDit = t; tais(); } else dire(t); }, photos: () => { Eq.ferme(); choisis(7); plan(); } });
for (const b of document.querySelectorAll('.versEnquetes')) b.onclick = () => { Son.pret(); Son.toc(); versEnquetes(); };
const fort = () => { try { return window.Joueurs && Joueurs.difficulte() >= 8.8; } catch (e) { return false; } };
for (const b of document.querySelectorAll('.age')) b.onclick = () => { Son.pret(); Son.toc(); if (b.dataset.age === '7' && fort()) { versEnquetes(); return; } etat.age = +b.dataset.age; document.body.dataset.age = etat.age; ecris(s => { s.age = etat.age; }); plan(); };

// le doigt sur le paysage : toucher un animal le photographie, glisser tourne le regard
const toile = $('toile');
let doigt = null;
toile.addEventListener('pointerdown', ev => {
  if (doigt) { doigt.annule = true; return; }             // un deuxième doigt : ce n'est pas une photo, et le premier garde la main
  doigt = { x: ev.clientX, y: ev.clientY, x0: ev.clientX, y0: ev.clientY, glisse: false, id: ev.pointerId }; try { toile.setPointerCapture(ev.pointerId); } catch (e) {}
});
toile.addEventListener('pointermove', ev => {
  if (!doigt || ev.pointerId !== doigt.id) return;
  if (!doigt.glisse && Math.hypot(ev.clientX - doigt.x0, ev.clientY - doigt.y0) > 12) doigt.glisse = true;
  if (doigt.glisse && etat.ecran === 'jeu') Monde.regarde((ev.clientX - doigt.x) * .0035, (ev.clientY - doigt.y) * .0016);
  doigt.x = ev.clientX; doigt.y = ev.clientY;
});
const leve = ev => {
  if (!doigt || ev.pointerId !== doigt.id) return;
  const d = doigt; doigt = null;
  if (etat.ecran === 'enquete') { if (!d.glisse && !d.annule && ev.type !== 'pointercancel') Eq.touche(ev.clientX, ev.clientY); return; }
  if (d.glisse || d.annule || ev.type === 'pointercancel' || etat.ecran !== 'jeu' || M.enRoute) return;
  const id = Monde.animalSous(ev.clientX, ev.clientY, etat.age === 4 ? 44 : 24);
  if (id) touche(id);
};
toile.addEventListener('pointerup', leve); toile.addEventListener('pointercancel', leve);
window.addEventListener('blur', () => { doigt = null; });

// ------------------------------------------------------------------ démarrage
let tZone = 0;
M.surImage = (dt, t) => { Son.roule(Monde.etatJeep()); if (t - tZone > .25 || t < tZone) { tZone = t; mesureZone(); ambianceSonore(); } };
window.addEventListener('resize', () => setTimeout(mesureZone, 60));
// la carte graphique a lâché (onglet resté longtemps en arrière-plan, mémoire…) : on attend qu'elle revienne, sinon on propose de recharger
let tPerte = 0;
M.surPerte = () => { tais(); Son.roule(0); $('perteTxt').textContent = 'Un instant… l’image revient.'; $('recharge').hidden = true; $('perte').hidden = false;
  clearTimeout(tPerte); tPerte = setTimeout(() => { $('perteTxt').textContent = 'Oh ! L’image du safari s’est arrêtée. Recharge la page : tes photos et tes missions sont gardées.'; $('recharge').hidden = false; }, 4000); };
M.surRetour = () => { clearTimeout(tPerte); $('perte').hidden = true; if (!document.hidden) Monde.marche(true); };
$('recharge').onclick = () => location.reload();
function pause() { Monde.marche(false); tais(); Son.roule(0); if (Son.ctx && Son.ctx.state === 'running') Son.ctx.suspend(); }
function reprise() { if (!M.pret || M.perdu) return; Monde.marche(true); if (Son.ctx && Son.actif) Son.ctx.resume(); }
document.addEventListener('visibilitychange', () => { document.hidden ? pause() : reprise(); });
window.addEventListener('pagehide', tais);

let suite = null;
const jauge = p => { $('jauge').style.width = Math.round(p * 100) + '%'; };
function rate(err, encore) {                           // un fichier n'est pas arrivé, même en insistant : un message et un bouton
  console.error(err);
  $('chargeTxt').textContent = 'Oh ! Le safari n’a pas pu se charger. Vérifie la connexion, puis réessaie.';
  document.querySelector('#charge .jauge').hidden = true; $('reessaie').hidden = false; $('chargeRetour').hidden = false; $('reessaie').onclick = encore;
}
function chargeSuite() { jauge(0); suite = Monde.construitSuite(jauge).then(im => { IMG = im; }); suite.catch(() => {}); }
/** Ouvre un écran qui a besoin de tous les animaux : s'il en manque encore, la jauge revient le temps qu'ils arrivent. */
async function ouvre(f) {
  if (!M.complet) {
    $('chargeTxt').textContent = 'Les animaux arrivent…'; ecran('charge');
    try { await suite; } catch (err) {
      rate(err, () => { document.querySelector('#charge .jauge').hidden = false; $('reessaie').hidden = $('chargeRetour').hidden = true; chargeSuite(); ouvre(f); }); return;
    }
  }
  f();
}

async function demarre() {
  if (!window.SAFARI_GL) return;
  const s = lis();
  if (s.muet) { Son.actif = false; $('son').setAttribute('aria-pressed', 'false'); $('son').setAttribute('aria-label', 'Remettre le son'); }
  try {
    Monde.creeRendu(toile);
    await Monde.construit(jauge);
  } catch (err) { rate(err, () => location.reload()); return; }
  if (Q.has('q')) { Monde.qualite(+Q.get('q')); M.figeQualite = true; }
  if (Q.has('vite')) M.vite = true;                    // pour les essais : la jeep fait le trajet en une seconde
  Monde.marche(!document.hidden); chargeSuite();
  window.__safari = { M, etat, Monde, A, IMG: () => IMG, etapeIci, ou: id => Monde.ecran(id), masque: id => Monde.masque(id), infos: () => M.rendu.info.render, son: Son, Eq };
  const age = +Q.get('age');
  if (age === 4 || age === 7) { etat.age = age; document.body.dataset.age = age; if (Q.has('m')) ouvre(() => mission(Math.max(0, Math.min(MISSIONS[age].length - 1, (+Q.get('m') || 1) - 1)))); else plan(); }
  else if (s.age === 9 && !age || age === 9) { versEnquetes(); if (Q.has('m')) ouvre(() => Eq.commence(Math.max(0, Math.min(ENQUETES.length - 1, (+Q.get('m') || 1) - 1)))); }
  else if (s.age) { etat.age = s.age; document.body.dataset.age = s.age; plan(); }      // la page a été rechargée : on retrouve ses missions
  else ecran('accueil');
}
demarre();
