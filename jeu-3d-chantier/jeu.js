/* Le grand chantier : l'interface, les commandes, la voix, les sons et la boucle d'images.
 *
 * Trois séries de neuf missions (donnees.js, donnees9.js). Les règles sont dans missions.js, missions7.js et missions9.js : une mission rend
 * tic(dt) et guide(). guide() dit ce qu'il faut faire maintenant : l'aide s'en sert pour montrer le bon bouton, et les
 * essais automatiques (outils/jouer.mjs) pour jouer comme un enfant.
 * Une erreur ne coûte rien : elle fait venir une explication. Chaque mission laisse un fait à retenir et, la première
 * fois, un paquet de cartes. Rien n'est envoyé nulle part : la progression et le son restent dans ce navigateur. */
import { repos, apresAppui } from './chargeur.js';
import { creerMonde, webglPossible, borne, mel, amorti } from './monde.js';
import { creerEngins } from './engins.js';
import { MISSIONS } from './donnees.js';
import { creerMissions, bloc, BETON, CODES } from './missions.js';
import { vignettes9 } from './missions9.js';

const $ = id => document.getElementById(id);
const calme = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches);
const CLE = 'jeu-3d-chantier', SERIES = [4, 7, 9], params = new URLSearchParams(location.search), TOUT = params.has('tout');

/* ---- ce qui est gardé dans le navigateur ---- */
const garde = {fait: {4: {}, 7: {}, 9: {}}, muet: false};
try {      // on ne reprend que ce qu'on reconnaît : une sauvegarde abîmée ne casse rien
  const g = JSON.parse(localStorage.getItem(CLE) || '{}');
  if (g && typeof g === 'object') { garde.muet = g.muet === true; for (const a of SERIES) { const f = g.fait && g.fait[a]; if (f && typeof f === 'object') for (const m of MISSIONS[a]) if (f[m.id]) garde.fait[a][m.id] = 1; } }
} catch (e) { /* navigation privée : on joue sans mémoire */ }
function sauver() { try { localStorage.setItem(CLE, JSON.stringify(garde)); } catch (e) { /* tant pis */ } }

/* ---- l'état ---- */
let M = null, E = null, TYPES = null, portraits = {};
let age = null, iMission = 0, def = null, mission = null, ecran = 'charge', bloque = false, aideActive = false, erreurs = 0, tCalme = 0, vite = 1, texteVoix = '', derniereParole = '';
let attentes = [], objets = [], guideVu = null;
const parc = {};        // les engins et les ouvriers déjà fabriqués
const typo = t => String(t == null ? '' : t).replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (kg|m|cm|cm²|t|tours?|dents|brins?|%)(?![\wà-ÿ])/g, '$1\u00a0$2').replace(/ ([×÷=→])/g, '\u00a0$1');

/* ---- la série suit l'enfant : le niveau vient de joueurs.js ---- */
const JR = window.Joueurs, cran = () => { try { return (JR && JR.actif() && JR.difficulte()) || 0; } catch (e) { return 0; } };
const serieDe = p => p === 7 && (cran() >= 8.8 || faites(7) >= MISSIONS[7].length || (cran() >= 8.2 && faites(9))) ? 9 : p;
let faute = false, nFautes = 0;      // un seul avis par exercice (une mission, ou une étape de la série difficile) : la première erreur, ou la réussite sans erreur
function avis(juste) { if (juste ? faute : faute || !(faute = true)) return; if (!def || garde.fait[age][def.id]) return; try { if (JR && JR.actif()) JR.resultat(juste); } catch (e) { /* on joue sans suivi */ } }
const ecrire = (el, t) => { t = typo(t); if (el.textContent !== t) el.textContent = t; };

/* ================================================================ LES SONS (Web Audio, fabriqués ici) */
/* un double toucher ne doit pas traverser : ce qui vient de s'ouvrir sous le doigt n'écoute qu'après un court instant */
let tOuvert = -1e9; const ouvre = () => { tOuvert = performance.now(); };
addEventListener('click', ev => { if (ev.detail && performance.now() - tOuvert < 380) { ev.stopPropagation(); ev.preventDefault(); } }, true);
let geste = false;      // le navigateur n'autorise le son qu'après un premier toucher
for (const t of ['pointerdown', 'keydown', 'click']) addEventListener(t, () => { geste = true; }, true);
let ctx = null, sortie = null, moteur = null, souffle = null;
function audio() {
  if (garde.muet || !geste) return null;
  if (!ctx) {
    const A = window.AudioContext || window.webkitAudioContext; if (!A) return null;
    try { ctx = new A(); } catch (e) { return null; }
    sortie = ctx.createGain(); sortie.gain.value = 0.9; sortie.connect(ctx.destination);
    const n = ctx.sampleRate * 2, tp = ctx.createBuffer(1, n, ctx.sampleRate), d = tp.getChannelData(0); let b = 0; for (let i = 0; i < n; i++) { b = (b + 0.05 * (Math.random() * 2 - 1)) / 1.05; d[i] = b * 3; }
    souffle = tp;
    /* le ronron du moteur : une onde grave qui bat, filtrée ; il monte quand on accélère */
    const g = ctx.createGain(), f = ctx.createBiquadFilter(), o1 = ctx.createOscillator(), o2 = ctx.createOscillator(), lfo = ctx.createOscillator(), gl = ctx.createGain(), ga = ctx.createGain();
    g.gain.value = 0; f.type = 'lowpass'; f.frequency.value = 260; o1.type = 'sawtooth'; o2.type = 'square'; o1.frequency.value = 46; o2.frequency.value = 23.4; lfo.frequency.value = 13; gl.gain.value = 0.3; ga.gain.value = 0.8;
    lfo.connect(gl); gl.connect(ga.gain); o1.connect(f); o2.connect(f); f.connect(ga); ga.connect(g); g.connect(sortie); o1.start(); o2.start(); lfo.start(); moteur = {g, f, o1, o2, lfo};
  }
  if (ctx.state === 'suspended') { const p = ctx.resume(); if (p && p.catch) p.catch(() => {}); }
  return ctx;
}
function note(freq, debut, duree, vol = 0.12, type = 'sine', glisse = 0) {
  const c = audio(); if (!c) return; const t = c.currentTime + debut, o = c.createOscillator(), g = c.createGain();
  o.type = type; o.frequency.setValueAtTime(freq, t); if (glisse) o.frequency.exponentialRampToValueAtTime(freq * glisse, t + duree);
  g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol, t + 0.02); g.gain.exponentialRampToValueAtTime(0.0001, t + duree); o.connect(g); g.connect(sortie); o.start(t); o.stop(t + duree + 0.05);
}
function bruitage(duree, vol, freq, type = 'lowpass', fin = 0) {
  const c = audio(); if (!c) return; const t = c.currentTime, s = c.createBufferSource(), f = c.createBiquadFilter(), g = c.createGain(); s.buffer = souffle; f.type = type; f.frequency.setValueAtTime(freq, t); if (fin) f.frequency.exponentialRampToValueAtTime(fin, t + duree);
  g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol, t + 0.03); g.gain.exponentialRampToValueAtTime(0.0001, t + duree); s.connect(f); f.connect(g); g.connect(sortie); s.start(t, Math.random()); s.stop(t + duree + 0.05);
}
const GAMME = [523, 587, 659, 784, 880, 1047, 1175];
const sons = {
  mission() { note(659, 0, 0.18, 0.09, 'triangle'); note(880, 0.14, 0.3, 0.09, 'triangle'); },
  bravo() { [523, 659, 784, 1047].forEach((f, i) => note(f, i * 0.11, 0.42, 0.11, 'triangle')); },
  fete() { [523, 659, 784, 1047, 784, 1047, 1319].forEach((f, i) => note(f, i * 0.13, 0.5, 0.11, 'triangle')); },
  oups() { note(392, 0, 0.22, 0.07); note(330, 0.16, 0.3, 0.07); },
  compte(n) { const f = GAMME[(Math.max(1, n) - 1) % 7]; note(f, 0, 0.35, 0.12, 'triangle'); note(f * 2, 0.05, 0.25, 0.04); },
  touche() { note(620, 0, 0.08, 0.05, 'sine', 1.3); },
  terre() { bruitage(0.7, 0.5, 900, 'lowpass', 240); }, verse() { bruitage(1.1, 0.5, 1400, 'lowpass', 300); }, choc() { bruitage(0.35, 0.9, 300, 'lowpass', 70); note(70, 0, 0.3, 0.25, 'sine', 0.6); }, clac() { note(1250, 0, 0.07, 0.07, 'square', 0.6); note(620, 0.05, 0.1, 0.08, 'triangle', 0.8); },
  grince() { note(190, 0, 0.5, 0.05, 'sawtooth', 0.7); }, klaxon() { note(330, 0, 0.18, 0.09, 'square'); note(330, 0.26, 0.4, 0.09, 'square'); }, plouf() { note(240, 0, 0.25, 0.12, 'sine', 0.5); }, roule() { bruitage(0.8, 0.4, 420, 'bandpass', 220); }
};

/* ---- la voix ---- */
let voix = null;
function choisirVoix() { if (!window.speechSynthesis) return; try { const v = speechSynthesis.getVoices().filter(x => /^fr/i.test(x.lang)); voix = v.find(x => /fr[-_]FR/i.test(x.lang) && x.localService) || v.find(x => /fr[-_]FR/i.test(x.lang)) || v[0] || null; } catch (e) { voix = null; } }
function dire(t) {
  if (!t) return; derniereParole = t; if (garde.muet || !window.speechSynthesis) return;
  try { speechSynthesis.cancel(); const u = new SpeechSynthesisUtterance(t.replace(/ cm²/g, ' centimètres carrés').replace(/ ÷ /g, ' divisé par ').replace(/ × /g, ' fois ').replace(/ → /g, ', ').replace(/\bkg\b/g, 'kilos').replace(/(\d) cm(?![\wà-ÿ])/g, '$1 centimètres').replace(/(\d) m(?![\wà-ÿ])/g, '$1 mètres').replace(/(\d) t(?![\wà-ÿ])/g, '$1 tonnes')); if (window.Langues && Langues.dit) Langues.dit(t, u.text); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = age === 4 ? 0.9 : 0.97; u.pitch = 1.06; speechSynthesis.speak(u); } catch (e) { /* le texte reste écrit */ }
}
function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }

/* ================================================================ LES COMMANDES : des boutons que l'on tient */
const IC = {
  'x-': 'M20 12H5M11 5l-7 7 7 7', 'x+': 'M4 12h15M13 5l7 7-7 7', 'y+': 'M12 20V5M5 11l7-7 7 7', 'y-': 'M12 4v15M5 13l7 7 7-7',
  'r-': 'M4 4v16M20 12H8M13 7l-5 5 5 5', 'r+': 'M4 4v16M8 12h12M15 7l5 5-5 5'       // le chariot : vers le mât, loin du mât
};
const brut = {x: 0, y: 0, r: 0, action: false}, cmd = {x: 0, y: 0, r: 0, action: false};
const tenus = new Map();         // pointeur ou touche -> commande : chaque doigt tient au plus un bouton
let boutons = {}, dispo = {}, suiteAction = null;
function calculer() {
  const s = {}; for (const n of tenus.values()) if (dispo[n]) s[n] = 1;
  for (const a of ['x', 'y', 'r']) brut[a] = (s[a + '+'] ? 1 : 0) - (s[a + '-'] ? 1 : 0); brut.action = !!s.action;
  for (const n in boutons) boutons[n].classList.toggle('appuye', !!s[n]);
}
function relacher() { tenus.clear(); calculer(); cmd.action = false; }
function tenir(cle, n) { if (bloque || ecran !== 'jeu' || !mission) return; audio(); const avant = brut.action; tenus.set(cle, n); tCalme = 0; calculer(); if (n === 'action' && !avant && suiteAction && dispo.action) suiteAction(); }
function lacherCle(cle) { if (tenus.delete(cle)) calculer(); }
function brancherBouton(b, n) {
  boutons[n] = b; dispo[n] = 1; b.type = 'button'; b.dataset.cmd = n;
  b.addEventListener('pointerdown', ev => { if (ev.button > 0) return; ev.preventDefault(); try { b.setPointerCapture(ev.pointerId); } catch (e) { /* vieux navigateur */ } tenir('p' + ev.pointerId, n); });
  for (const t of ['pointerup', 'pointercancel', 'lostpointercapture']) b.addEventListener(t, ev => lacherCle('p' + ev.pointerId));
  b.addEventListener('contextmenu', ev => ev.preventDefault());
  /* un lecteur d'écran ou un clavier « clique » sans tenir : une courte poussée */
  b.addEventListener('click', ev => { if (ev.detail === 0) { tenir('clic', n); setTimeout(() => lacherCle('clic'), 350); } });
}
/* c : {x: ['à gauche', 'à droite'], y: [bas, haut], r: [...], action: {t, f}} ; petits mots pour les 7 ans */
let empreinte = '';
function commandes(c) {
  const e = JSON.stringify([c, c && c.action ? c.action.t : 0]); suiteAction = c && c.action && c.action.f || null; if (e === empreinte) return; empreinte = e;
  relacher(); boutons = {}; dispo = {}; const G = $('cGauche'), C = $('cMilieu'), D = $('cDroite'); G.textContent = C.textContent = D.textContent = ''; C.className = '';
  const paire = (zone, a, noms, ordre) => { const p = document.createElement('div'); p.className = 'paire'; for (const s of ordre) { const b = document.createElement('button'), n = a + s, nom = noms[s === '-' ? 0 : 1]; b.className = 'cmd'; b.innerHTML = '<svg viewBox="0 0 24 24" aria-hidden="true"><path fill="none" d="' + IC[n] + '"/></svg>'; const m = document.createElement('small'); m.textContent = nom; b.appendChild(m); b.setAttribute('aria-label', nom); brancherBouton(b, n); p.appendChild(b); } zone.appendChild(p); };
  if (c) {
    if (c.x) paire(G, 'x', c.x, ['-', '+']); if (c.r) paire(c.x && c.y ? C : c.x ? D : G, 'r', c.r, ['-', '+']); if (c.y) paire(D, 'y', c.y, ['-', '+']);
    if (c.action) { const b = document.createElement('button'); b.className = 'action'; b.textContent = typo(c.action.t); brancherBouton(b, 'action'); C.appendChild(b); }
  }
  const lat = !!(c && (c.x || c.y || c.r)); $('commandes').classList.toggle('actif', lat); $('commandes').classList.toggle('seul', !lat); document.body.classList.toggle('actionHaute', lat && !!C.children.length);
  marges();
}
/* des choix au milieu : portraits d'engins ou petits réglages. L : [{id, image, t, nom}] */
function choix(L, faire, choisi) {
  const C = $('cMilieu'); C.querySelectorAll('.engin,.config').forEach(b => b.remove()); C.classList.toggle('large', !!L && !!L[0].image); if (!L) { marges(); return; } L.slice().reverse().forEach(q => {
    const b = document.createElement('button'); b.type = 'button'; b.dataset.choix = q.id; b.className = q.image ? 'engin' : 'action config' + (q.id === choisi ? ' choisi' : '');
    if (q.image) { const i = document.createElement('img'); i.alt = ''; i.src = portraits[q.image] || ''; b.appendChild(i); b.setAttribute('aria-label', q.nom); } else { b.textContent = typo(q.t); if (q.nom) b.setAttribute('aria-label', q.nom); }
    /* un toucher commencé sur le bouton d'avant, au même endroit, ne compte pas pour celui-ci */
    let vise = false; b.addEventListener('pointerdown', () => { vise = true; });
    b.addEventListener('click', ev => { if (ev.detail && !vise) return; vise = false; if (bloque || !mission) return; audio(); sons.touche(); tCalme = 0; C.querySelectorAll('.config').forEach(x => x.classList.toggle('choisi', x === b)); faire(q.id, b); }); C.prepend(b);
  });
  if (!Object.keys(boutons).some(n => n !== 'action')) { $('commandes').classList.add('seul'); $('commandes').classList.remove('actif'); } else document.body.classList.add('actionHaute'); marges();
}

/* la place que l'interface laisse à la 3D */
function marges() {
  if (!M) return; const m = M.cam.marges, h = innerHeight; let H = 0, B = 0, D = 0;
  if (ecran === 'jeu') {
    const c = $('mission'); H = c.offsetTop + c.offsetHeight; document.documentElement.style.setProperty('--sousMission', (H + 8) + 'px');
    for (const n of ['jauge', 'balance']) if (!$(n).hidden) H = Math.max(H, $(n).getBoundingClientRect().bottom); 
    let t = h; for (const b of $('commandes').querySelectorAll('button')) t = Math.min(t, b.getBoundingClientRect().top); B = h - t; let ab = B; if (h < 480) B *= 0.8;
    if (!$('plan').hidden) { document.documentElement.style.setProperty('--planBas', (h - t) + 'px'); const p = $('plan').getBoundingClientRect(); if (innerWidth > innerHeight) D = (innerWidth - p.left) * (def && def.id === 'plan' ? 1 : 0.6);      // en lisant le plan, les repères du chantier ne doivent pas être cachés dessous
      else B = ab = h - p.top; }
    document.documentElement.style.setProperty('--aideBas', (Math.max(ab, 12) + 10) + 'px');
  } else if (ecran === 'accueil' || ecran === 'menu') { const T = document.querySelector('#' + ecran + ' .titre').getBoundingClientRect(), a = $(ecran === 'menu' ? 'missions' : 'accueil').getBoundingClientRect(); H = T.bottom * 0.92; B = ecran === 'menu' ? (h - a.top) * 0.9 : h - document.querySelector('.ages').getBoundingClientRect().top; }
  m.h = Math.max(0, Math.min(h * 0.42, H)); m.b = Math.max(0, Math.min(h * 0.5, B)); m.d = Math.min(D, innerWidth * 0.45); m.g = 0; M.cam.touchee = 1; eveil = 1;
}

/* ================================================================ L'AIDE, LES JAUGES, LES PETITS CARRÉS */
let tAide = 0;
function aide(t, bien = false, duree) { const a = $('aide'); ecrire(a, t); a.hidden = false; a.classList.toggle('bien', bien); dire(t); tAide = duree || Math.max(5, t.length * 0.085); }
function cacherAide() { tAide = 0; $('aide').hidden = true; }
let nPips = '';
function pips(n, total) { const k = n + '/' + total; if (k === nPips) return; nPips = k; const c = $('compteur'); c.textContent = ''; for (let i = 0; i < total; i++) { const p = document.createElement('i'); if (i < n) p.className = 'plein' + (i === n - 1 ? ' neuf' : ''); c.appendChild(p); } marges(); }
/* q : {titre, v, max, limite, texte} */
function jauge(q) { const j = $('jauge'), h = j.hidden; j.hidden = !q; if (q) { ecrire($('jTitre'), q.titre); const b = $('jBarre'); b.style.width = borne(q.v / q.max * 100, 0, 100).toFixed(1) + '%'; b.classList.toggle('trop', q.limite !== undefined && q.v > q.limite + 0.01); $('jLimite').hidden = q.limite === undefined; if (q.limite !== undefined) $('jLimite').style.left = (q.limite / q.max * 100).toFixed(1) + '%'; ecrire($('jTexte'), q.texte || ''); } if (h !== j.hidden) marges(); }
function balance(q) {     // les deux côtés de la grue : ce qui la fait pencher en arrière, ce qui la fait pencher en avant
  const b = $('balance'), h = b.hidden; b.hidden = !q; if (q) { if (!b.firstChild) b.innerHTML = '<span></span><div class="deux"><i class="g"></i><u></u><i class="d"></i></div><p><span></span><span></span></p>'; const [t, d, p] = b.children; ecrire(t, q.titre); d.children[0].style.width = borne(q.g / q.max * 100, 1, 100) + '%'; d.children[2].style.width = borne(q.d / q.max * 100, 1, 100) + '%'; ecrire(p.children[0], q.tg); ecrire(p.children[1], q.td); } if (h !== b.hidden) marges();
}
function plan(html) { const p = $('plan'), h = p.hidden; p.hidden = !html; if (html && p.dataset.s !== html) { p.innerHTML = html; p.dataset.s = html; } if (h !== p.hidden) marges(); }

/* ================================================================ CE QUE LES MISSIONS REÇOIVENT */
const J = {
  calme, sons, cmd, brut, aide, commandes, choix, pips, jauge, balance, plan, dire,
  get M() { return M; }, get E() { return E; }, get age() { return age; }, get vues() { return portraits; }, get temps() { return tJeu; }, get aideActive() { return aideActive; },
  get debout() { return innerHeight > innerWidth; },
  /* un engin ou un ouvrier du parc, prêt à servir */
  prendre(nom) { let o = parc[nom]; if (!o) { const C = {pelleteuse: 'Pelleteuse', camion: 'Benne', betonniere: 'Betonniere', rouleau: 'Rouleau', grue: 'Grue'}[nom]; o = parc[nom] = C ? new E[C]() : new E.Bonhomme(nom); } o.voir(true); return o; },
  ajoute(o) { M.scene.add(o); objets.push(o); return o; }, pose(nom, x, y, z, r, e) { return J.ajoute(M.pose(nom, x, y, z, r, e)); }, garderTrace(o) { objets.push(o); return o; }, enleve(o) { if (o.parent) o.parent.remove(o); },
  consigne(t, dit, image) { ecrire($('mTexte'), t); if (image && portraits[image]) $('mPhoto').src = portraits[image]; texteVoix = dit || t; const c = $('mission'); c.classList.remove('neuve'); void c.offsetWidth; c.classList.add('neuve'); dire(texteVoix); marges(); tCalme = 0; },
  erreur(t, douce) { if (!douce) avis(false); erreurs++; tErr = tJeu; aideActive = age !== 9 || ++nFautes >= 3; sons.oups(); aide(t); },
  cacherAide() { cacherAide(); }, nouvelle() { faute = false; nFautes = 0; aideActive = false; }, gagnee() { avis(true); sons.bravo(); },
  /* une remarque douce, pas plus d'une fois toutes les 4 secondes */
  remarque(t) { if (tJeu - tErr < 4) return false; J.erreur(t, true); return true; },
  bien(t, duree) { if (t) aide(t, true, duree); progres(); },
  progres() { progres(); }, apres(s, f) { attentes.push({t: s, f}); },
  figer(oui) { bloque = oui; if (oui) relacher(); }, get bloque() { return bloque; },
  cadrer(c, net) { M.cadrer(c, net); }, reussir
};
let tErr = -9, tJeu = 0;
function progres() { tCalme = 0; if (age === 4) aideActive = false; }

/* ================================================================ LES ÉCRANS */
function montrer(nom) {
  ouvre();
  ecran = nom; document.body.setAttribute('data-ecran', nom); for (const n of ['charge', 'sansgl', 'accueil', 'menu']) $(n).hidden = n !== nom;
  $('hud').hidden = nom !== 'jeu'; $('maison').hidden = nom !== 'jeu'; for (const n of ['bravo', 'quiz', 'savoir']) $(n).hidden = true; if (nom !== 'jeu') bloque = false; marges();
}
function toutArreter() {
  taire(); if (mission && mission.fin) mission.fin(); mission = null; def = null; bloque = false; attentes = []; relacher(); guideVu = null; empreinte = ''; commandes(null); cacherAide(); jauge(null); balance(null); plan(null); pips(0, 0);
  if (!M) return; for (const n in parc) { const o = parc[n]; if (o.lacher) o.lacher(); o.voir(false); if (n === 'grue') { o.penche = 0; o.mettreLests(4); o.placer(-9.5, -7); o.y = 7; } } for (const o of objets) if (o.parent) o.parent.remove(o); objets = [];
  M.videEffets(); M.montrer(null); M.couper(null); M.cam.vitesse = 2.6; M.cam.secousse = 0;
}
const faites = a => MISSIONS[a].filter(m => garde.fait[a][m.id]).length;
const suivante = () => { const k = MISSIONS[age].findIndex(m => !garde.fait[age][m.id]); return k < 0 ? MISSIONS[age].length : k; };
/* la scène derrière les menus : l'école là où elle en est, et quelques engins garés */
function vitrine(a, n) {
  M.batir(a, n); const fini = n >= 9;
  const D = J.debout; if (!fini) { J.prendre('pelleteuse').placer(...(D ? [-4.6, 7.2, -0.5] : [-10.5, 6.8, -0.5])); const p = parc.pelleteuse; p.tour = 0.35; p.charge = 0; p.bras(4.4, 2.6, -0.7); const c = J.prendre('camion').placer(...(D ? [4.4, 10.4, Math.PI + 0.5] : [10.5, 6.6, Math.PI + 0.45])); c.angle = 0; c.charge = 0; c.glisse = 0; const g = J.prendre('grue'); g.placer(-9.5, -7); g.mettreLests(4); g.versXZ(3, -1); g.y = 7.5; J.prendre('ouvriere').placer(D ? -3.4 : -4.6, D ? 11.6 : 7.6, -1.2, 'salue'); }
  else { J.prendre('enfant1').placer(-3, 7.4, -1.5, 'joie'); J.prendre('enfant2').placer(2.6, 8, -1.7, 'salue'); J.prendre('ouvriere').placer(-5.4, 6.4, -1.3, 'salue'); }
  M.cadrer({x: 0, y: 2.2, z: D && !fini ? 5 : 1, l: D ? 15.5 : 30, h: 10.5, az: 14, el: 17}, true);
}
function ouvrirAccueil() { toutArreter(); document.querySelector('.age[data-age="7"] small').textContent = serieDe(7) === 9 ? 'Je calcule avant d’agir' : 'Je soulève des tonnes'; montrer('accueil'); const a = faites(9) ? 9 : faites(7) > faites(4) ? 7 : 4; vitrine(a, faites(4) + faites(7) + faites(9) ? prefixe(a) : 9); marges(); }
const prefixe = a => { const k = MISSIONS[a].findIndex(m => !garde.fait[a][m.id]); return k < 0 ? 9 : k; };
function ouvrirMenu(parle = true, final = false) {
  toutArreter(); montrer('menu'); const L = MISSIONS[age], pro = suivante(), n = faites(age), boite = $('missions'); boite.textContent = '';
  L.forEach((m, i) => {
    const b = document.createElement('button'), fait = !!garde.fait[age][m.id], ouverte = true; b.type = 'button'; b.className = 'mis' + (fait ? ' faite' : i === pro ? ' suivante' : ouverte ? '' : ' fermee'); b.dataset.m = i + 1;
    const im = document.createElement('img'), k = document.createElement('b'), t = document.createElement('span'); im.alt = ''; im.src = portraits[m.image] || ''; k.textContent = i + 1; ecrire(t, m.titre); b.append(im, k, t); b.setAttribute('aria-label', 'Mission ' + (i + 1) + ' : ' + m.titre + (fait ? ' (réussie)' : ouverte ? '' : ' (pas encore ouverte)'));
    if (ouverte) b.onclick = () => { audio(); iMission = i; apresAppui(b, lancer, !garde.muet); }; else { b.setAttribute('aria-disabled', 'true'); b.onclick = () => { audio(); const t2 = 'Il faut d’abord réussir la mission ' + (pro + 1) + ' : celle qui brille.'; ecrire($('mPhrase'), t2); dire(t2); }; } boite.appendChild(b);
  });
  document.querySelector('.plusFacile').hidden = age === 4; document.querySelector('.plusDifficile').hidden = age === 9;
  const t = age === 9 ? (final ? 'Toutes les machines marchent ! Tu calcules comme un ingénieur ou une ingénieure.' : n >= L.length ? 'Toutes les machines marchent ! Touche une carte pour rejouer.' : 'L’atelier des machines : calcule d’abord, essaie ensuite !') : final ? (age === 4 ? 'L’école est finie ! Bravo, chef de chantier !' : 'L’école est finie ! Tu connais les secrets des bâtisseurs.') : n === 0 ? 'Touche la carte qui brille pour commencer !' : n >= L.length ? 'L’école est finie ! Touche une carte pour rejouer.' : 'Touche la carte qui brille pour continuer l’école.';
  ecrire($('mPhrase'), t); $('bSavoir').hidden = n === 0; vitrine(age, prefixe(age)); marges(); M.cadrer({}, true); if (parle) dire(t);
  if (final) { sons.fete(); for (let i = 0; i < 6; i++) attentes.push({t: i * 0.5, f: () => M.confettis((Math.random() - 0.5) * 12, 6 + Math.random() * 3, 5, 50)}); }
}
function choisirAge(a) { age = a; document.body.setAttribute('data-age', String(a)); }
function lancer() {
  toutArreter(); def = MISSIONS[age][iMission]; aideActive = false; tCalme = 0; erreurs = 0; tErr = -9; tJeu = 0; faute = false; nFautes = 0; M.batir(age, iMission); montrer('jeu');
  ecrire($('mNum'), age === 4 ? '' : 'Mission ' + (iMission + 1) + ' / ' + MISSIONS[age].length + ' · ' + def.titre); $('mPhoto').src = portraits[def.image] || ''; $('bAide').classList.remove('appelle');
  sons.mission(); M.cam.vu = null; const m = TYPES[age][def.id](J); mission = m; marges(); M.cam.vu = null; guideVu = null;
}
function reussir() {
  if (!mission || bloque === 'fini') return; relacher(); bloque = 'fini'; cacherAide(); jauge(null); balance(null); plan(null); commandes(null); M.montrer(null); const m = def; if (m.quiz) ouvrirQuiz(m.quiz, () => bravo(m)); else bravo(m);
}
function bravo(m) {
  bloque = 'fini'; const nouvelle = !garde.fait[age][m.id]; if (age !== 9) avis(true); garde.fait[age][m.id] = 1; sauver(); let adresse = '';
  // un paquet de cartes par mission réussie ; la raison est unique : rejouer la mission n'en redonne pas
  if (nouvelle) { try { if (window.Paquet) adresse = window.Paquet.donner(age === 4 ? '4' : '7', 'chantier-' + age + '-' + m.id) || ''; } catch (e) { adresse = ''; } }
  $('bImage').src = portraits[m.image] || ''; ecrire($('bFait'), m.fait); ecrire($('bSur'), 'Mission ' + (iMission + 1) + ' réussie !'); $('bPaquet').hidden = !adresse; if (adresse) $('bLien').href = adresse;
  ouvre(); $('bravo').hidden = false; $('bSuite').focus({preventScroll: true}); sons.bravo(); dire('Bravo ! ' + m.fait + (adresse ? ' Tu gagnes un paquet de cartes !' : '') + (age === 4 ? ' Touche le bouton pour continuer.' : ''));
  $('bSuite').onclick = () => { $('bravo').hidden = true; taire(); if (nouvelle && faites(age) >= MISSIONS[age].length) ouvrirMenu(true, true); else if (iMission + 1 < MISSIONS[age].length) { iMission++; lancer(); } else ouvrirMenu(); };
}
function ouvrirQuiz(q, apres) {
  bloque = 'fini'; ecrire($('qQuestion'), q.question); const boite = $('qChoix'), zone = $('qAide'); boite.textContent = ''; zone.hidden = true; zone.classList.remove('bien'); $('qSuite').hidden = true; let fini = false;
  const L = q.choix.map(c => ({c, k: Math.random()})).sort((a, b) => a.k - b.k).map(x => x.c);
  for (const ch of L) {
    const b = document.createElement('button'); b.type = 'button'; ecrire(b, ch.t); if (ch.ok) b.dataset.ok = '1';
    b.onclick = () => { if (fini) return; zone.hidden = false; if (ch.ok) { fini = true; b.classList.add('oui'); sons.bravo(); [...boite.children].forEach(x => { if (x !== b) x.disabled = true; }); ecrire(zone, q.bravo); zone.classList.add('bien'); dire(q.bravo + (age === 4 ? ' Touche le bouton pour continuer.' : '')); $('qSuite').hidden = false; $('qSuite').focus({preventScroll: true}); } else { avis(false); b.classList.add('non'); b.disabled = true; sons.oups(); ecrire(zone, ch.aide); dire(ch.aide); } };
    boite.appendChild(b);
  }
  ouvre(); $('quiz').hidden = false; dire(q.question); $('qSuite').onclick = () => { $('quiz').hidden = true; taire(); apres(); };
}

/* ---- l'aide qui montre : rond de lumière, flèche, bouton qui palpite ---- */
function montrerGuide() {
  const g = mission && !bloque && mission.guide ? mission.guide() : null, oui = g && aideActive, C = oui ? [].concat(g.cmd || []) : [];
  const cle = oui ? JSON.stringify([C, g.choix]) : ''; if (cle !== guideVu) { guideVu = cle; for (const n in boutons) boutons[n].classList.toggle('montre', C.includes(n)); document.querySelectorAll('#cMilieu [data-choix]').forEach(b => b.classList.toggle('montre', !!oui && b.dataset.choix === String(g.choix))); }
  M.montrer(oui || (g && g.toujours) ? g.ronds : null, oui || (g && g.toujours) ? g.fleche : null);
}
function demanderAide() { if (!mission || bloque) return; audio(); if (age !== 9) aideActive = true; $('bAide').classList.remove('appelle'); const g = mission.guide && mission.guide(); aide((g && g.aide) || texteVoix); }

/* ================================================================ LA BOUCLE */
let nSaut = 0;          // en accéléré (essais automatiques), on ne dessine qu'une image sur douze
let dernier = 0, enMarche = false, idImage = 0, eveil = 1, nMenu = 0;
const fenetre = () => !$('bravo').hidden || !$('quiz').hidden || !$('savoir').hidden;
function pas(dt) {
  if (mission) {
    tJeu += dt; const k = amorti(12, dt); for (const a of ['x', 'y', 'r']) { cmd[a] = mel(cmd[a], bloque ? 0 : brut[a], k); if (Math.abs(cmd[a] - brut[a]) < 0.01) cmd[a] = bloque ? 0 : brut[a]; } cmd.action = !bloque && brut.action;
    if (tAide > 0 && (tAide -= dt) <= 0) $('aide').hidden = true;
    if (!bloque) { tCalme += dt; if (!aideActive && tCalme > (age === 4 ? 6 : 40)) { if (age === 4) aideActive = true; else $('bAide').classList.add('appelle'); } }
    if (bloque !== 'fini') mission.tic(dt);
  }
  if (attentes.length) { const L = attentes; attentes = []; const pretes = []; for (const a of L) { a.t -= dt; if (a.t <= 0) pretes.push(a); else attentes.push(a); } for (const a of pretes) a.f(); }
  M.maj(dt);
}
function image(t) {
  if (!enMarche) return; idImage = requestAnimationFrame(image);
  /* derrière une fenêtre, rien ne bouge : on ne dessine plus. Dans les menus, une image sur deux suffit. */
  if (fenetre()) { M.mesure(true); dernier = t; if (moteur) moteur.g.gain.value = 0; if (!eveil) return; eveil = 0; M.maj(0.001); M.rendre(); return; }
  const menu = ecran !== 'jeu'; if (menu && calme && !eveil && M.repos > 0.3 && !attentes.length) { dernier = t; M.mesure(true); return; }
  if (menu && (++nMenu & 1)) return; M.mesure(menu); eveil = 0; const dt = borne((t - dernier) / 1000, 0.001, 0.05); dernier = t;
  for (let k = 0; k < vite && !fenetre(); k++) pas(dt); if (mission) montrerGuide(); if (vite === 1 || ++nSaut % 12 === 0) M.rendre();
  if (moteur) { const f = mission && mission.moteur && !garde.muet && !bloque ? mission.moteur() : 0; moteur.g.gain.value = mel(moteur.g.gain.value, f ? 0.05 + 0.07 * f : 0, 0.15); moteur.o1.frequency.value = 42 + 34 * f; moteur.o2.frequency.value = 21 + 17 * f; moteur.lfo.frequency.value = 11 + 12 * f; moteur.f.frequency.value = 220 + 260 * f; }
}
function marche(oui) {
  if (oui && !enMarche && M) { enMarche = true; eveil = 1; dernier = performance.now(); M.mesure(true); cancelAnimationFrame(idImage); idImage = requestAnimationFrame(image); if (ctx && !garde.muet) ctx.resume().catch(() => {}); }
  else if (!oui && enMarche) { enMarche = false; cancelAnimationFrame(idImage); relacher(); taire(); if (ctx) ctx.suspend().catch(() => {}); }
}

/* ================================================================ LE DOIGT, LA SOURIS, LE CLAVIER */
function brancher() {
  const toile = $('toile'); let doigt = null;
  toile.addEventListener('pointerdown', ev => { if (ecran !== 'jeu' || bloque || !mission || doigt !== null || ev.button > 0) return; audio(); tCalme = 0; ev.preventDefault(); doigt = ev.pointerId; try { toile.setPointerCapture(ev.pointerId); } catch (e) { /* vieux navigateur */ } if (mission.toucher) mission.toucher(ev.clientX, ev.clientY); });
  toile.addEventListener('pointermove', ev => { if (ev.pointerId === doigt && mission && !bloque && mission.glisser) mission.glisser(ev.clientX, ev.clientY); });
  const fin = ev => { if (ev.pointerId !== doigt) return; doigt = null; if (mission && mission.lacher) mission.lacher(ev.clientX, ev.clientY, ev.type !== 'pointerup'); };
  for (const t of ['pointerup', 'pointercancel', 'lostpointercapture']) toile.addEventListener(t, fin); toile.addEventListener('contextmenu', ev => ev.preventDefault());
  const TC = {ArrowLeft: 'x-', ArrowRight: 'x+', ArrowUp: 'y+', ArrowDown: 'y-', a: 'r-', z: 'r+', q: 'r-', w: 'r+', ' ': 'action'};
  addEventListener('keydown', ev => { let n = TC[ev.key]; if (!n || ecran !== 'jeu' || fenetre()) return; if (n === 'action' && ev.target !== document.body && !ev.target.dataset.cmd) return; if (!dispo[n] && dispo[n.replace('r', 'y')] && !dispo[n]) n = n.replace('r', 'y'); if (!dispo[n]) return; ev.preventDefault(); if (!ev.repeat) tenir('k' + ev.key, n); });
  addEventListener('keyup', ev => lacherCle('k' + ev.key)); addEventListener('blur', relacher);
  document.querySelectorAll('.age').forEach(b => b.addEventListener('click', () => { audio(); choisirAge(serieDe(+b.dataset.age)); apresAppui(b, () => ouvrirAvec(() => ouvrirMenu()), !garde.muet); }));
  for (const [s, n] of [['.plusFacile', -1], ['.plusDifficile', 1]]) document.querySelector(s).addEventListener('click', () => { audio(); sons.touche(); choisirAge(SERIES[borne(SERIES.indexOf(age) + n, 0, 2)]); ouvrirMenu(); });
  $('reecouter').onclick = $('bRedire').onclick = $('qRedire').onclick = $('vRedire').onclick = () => { audio(); dire(derniereParole); };
  $('redire').onclick = () => { audio(); dire(texteVoix || derniereParole); }; $('bAide').onclick = demanderAide; $('maison').onclick = () => ouvrirMenu(); $('bAge').onclick = ouvrirAccueil;
  $('bSavoir').onclick = () => { const u = $('vFaits'); u.textContent = ''; for (const m of MISSIONS[age]) if (garde.fait[age][m.id]) { const li = document.createElement('li'); ecrire(li, m.fait); u.appendChild(li); } ouvre(); $('savoir').hidden = false; $('vFermer').focus({preventScroll: true}); if (age === 4) dire([...u.children].map(li => li.textContent).join(' ')); }; $('vFermer').onclick = () => { $('savoir').hidden = true; taire(); derniereParole = $('mPhrase').textContent; };
  const son = $('son'), majSon = () => { son.setAttribute('aria-pressed', garde.muet ? 'true' : 'false'); son.setAttribute('aria-label', garde.muet ? 'Remettre le son' : 'Couper le son'); };
  son.onclick = () => { garde.muet = !garde.muet; sauver(); majSon(); if (garde.muet) { taire(); if (ctx) ctx.suspend().catch(() => {}); } else audio(); }; majSon();
  const redim = () => { M.taille(); marges(); if (ecran !== 'jeu' && age && ecran === 'menu') vitrineCadre(); if (mission && mission.cadre) mission.cadre(); };
  const vitrineCadre = () => { toutArreter(); vitrine(age, prefixe(age)); marges(); M.cadrer({}, true); };
  addEventListener('resize', redim); addEventListener('orientationchange', () => setTimeout(redim, 200)); if (document.fonts && document.fonts.ready) document.fonts.ready.then(marges).catch(() => {});
  document.addEventListener('visibilitychange', () => marche(!document.hidden)); addEventListener('pagehide', taire);
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
}

/* ---- les petites images des cartes, prises sur les vrais modèles ---- */
/* d'abord les deux des boutons d'âge ; les autres quand tous les modèles sont là */
function premiersPortraits() {
  const g = L => { const o = new M.T.Group(); L.forEach(x => o.add(x)); return o; }, P = (n, x, y, z, r, e) => M.pose(n, x, y, z, r, e), p = J.prendre('pelleteuse'); p.placer(0, 0, 0); p.bras(4.6, 1.6, -0.6); p.tour = 0; p.anime(0.01); const pg = p.g.clone(true); pg.position.set(0, 0, 0); p.voir(false);
  const lev = g([P('cale', -0.8, 0, 0), P('rocher', -1.9, 0, 0, 0, 0.8)]), po = P('poutre', 0, 0.55, 0); po.rotation.z = -0.2; lev.add(po);
  Object.assign(portraits, M.portraits([['pelleteuse', pg, [0.7, 0.4, 1], 1.25], ['levier', lev, [0.15, 0.22, 1], 1.35]]));
}
async function fairePortraits() {
  const g = L => { const o = new M.T.Group(); L.forEach(x => o.add(x)); return o; }, P = (n, x, y, z, r, e) => M.pose(n, x, y, z, r, e), c = n => M.copie(n, false), p = parc.pelleteuse;
  const cam = J.prendre('camion'); cam.placer(0, 0, 0); cam.charge = 0.8; cam.vue = 0.8; cam.anime(0.01); const cg = cam.g.clone(true); cg.position.set(0, 0, 0); const b = J.prendre('betonniere'); b.placer(0, 0, 0); b.verse = 0; b.anime(0.01); const bg = b.g.clone(true); bg.position.set(0, 0, 0);
  const r = J.prendre('rouleau'); r.placer(0, 0, 0); r.anime(0.01); const rg = r.g.clone(true); rg.position.set(0, 0, 0); const pel = p.godet.clone(true); pel.rotation.set(0, 0, -0.5); pel.position.set(0, 1.4, 0);
  for (const o of [cam, b, r]) o.voir(false); cam.charge = 0; cam.vue = 0;
  const murs = (haut) => [P('dalle', 0, 0.3, 0), P('mur_arriere', 0, 0.3, -3.35, Math.PI), P('mur_avant', 0, 0.3, 3.35), P('mur_cote', -5.85, 0.3, 0, -Math.PI / 2), P('mur_cote', 5.85, 0.3, 0, Math.PI / 2)].concat(haut || []), toit = (y) => [P('toit', 0, y, 0), P('toit', 0, y, 0, Math.PI)];
  const pl = P('planche', -0.1, 0.62, 0); pl.scale.set(3.4, 1, 1); pl.rotation.z = 0.36; const qr = bloc(M, 1.6, 1.2, 1.8, 0xb9b4a9, BETON); qr.position.set(2.28, 0.6, 0); const ra = g([pl, qr, P('tonneau', -0.65, 0.97, 0)]);
  const planP = document.createElement('canvas'); planP.width = 320; planP.height = 240; { const x = planP.getContext('2d'); x.fillStyle = '#2f6fb3'; x.fillRect(0, 0, 320, 240); x.strokeStyle = 'rgba(255,255,255,.28)'; x.lineWidth = 2; for (let i = 0; i < 9; i++) { x.beginPath(); x.moveTo(i * 40, 0); x.lineTo(i * 40, 240); x.moveTo(0, i * 40); x.lineTo(320, i * 40); x.stroke(); } x.strokeStyle = '#fff'; x.lineWidth = 9; x.strokeRect(80, 60, 160, 110); x.fillStyle = '#ffc21a'; for (const [a, q] of [[80, 60], [240, 60], [80, 170], [240, 170]]) { x.beginPath(); x.arc(a, q, 13, 0, 7); x.fill(); } }
  portraits.plan = planP.toDataURL('image/jpeg', 0.85);
  const pou = P('poulie', 0, 0.45, 0), ch = P('chape', 0, 0.45, 0), niv = P('niveau', 0, 0.11, 0);
  const reste = [['godet', g([pel]), [-0.7, 0.35, 1], 1.15], ['camion', cg, [0.9, 0.45, 1], 1.2], ['rouleau', rg, [0.9, 0.4, 1], 1.2], ['betonniere', bg, [0.7, 0.4, 1], 1.25], ['grue', c('grue'), [0.25, 0.12, 1], 1.35, 0.12],
    ['ordre', g(murs()), [0.6, 0.6, 1], 1.35], ['toit', g(murs(toit(3.5))), [0.6, 0.42, 1], 1.3], ['toboggan', c('toboggan'), [0.4, 0.4, 1], 1.2], ['clocher', P('clocher', 0, 0.5, 0), [0.5, 0.25, 1], 1.25], ['fondations', g([P('coffrage', 0, 0, 0)]), [0.6, 0.55, 1], 1.45], ['rampe', ra, [-0.3, 0.3, 1], 1.45], ['brouette', c('brouette'), [0.7, 0.5, 1], 1.35], ['niveau', niv, [0.25, 0.45, 1], 1.5], ['poulie', g([pou, ch]), [0.35, 0.05, 1], 1.35],
    ['ouvriere', c('ouvriere'), [0.9, 0.12, 0.7], 2.1, 0.55], ['ouvrier', c('ouvrier'), [0.9, 0.12, 0.7], 2.1, 0.55], ...vignettes9(M, bloc, CODES)];
  for (const q of reste) { await repos(); Object.assign(portraits, M.portraits([q])); if (ecran !== 'charge') M.rendre(); }      // un à la fois : le doigt reste servi
}

/* ---- départ ---- */
function sansGL(pourquoi) { if (pourquoi) ecrire($('sTexte'), pourquoi); ecran = 'sansgl'; marche(false); document.body.setAttribute('data-ecran', 'sansgl'); for (const n of ['charge', 'accueil', 'menu', 'hud', 'maison', 'bravo', 'quiz', 'savoir']) $(n).hidden = true; $('sansgl').hidden = false; }
let suite = null, complet = false;
const avance = p => { $('avance').style.width = Math.round(p * 100) + '%'; };
function rate(e, encore) {      // un fichier n'est pas arrivé, même en insistant : un message et un bouton
  console.warn(e); $('chargeSur').hidden = document.querySelector('.barreCharge').hidden = true; $('chargeTxt').hidden = $('chargeEncore').hidden = false; $('bEncore').onclick = encore;
}
function chargerSuite() { avance(0); suite = M.chargerSuite(p => avance(p * 0.9)).then(fairePortraits).then(() => { avance(1); complet = true; }); suite.catch(() => {}); }
/* ouvre un écran qui a besoin de tous les engins : s'il en manque encore, la barre revient le temps qu'ils arrivent */
async function ouvrirAvec(f) {
  if (!complet) {
    montrer('charge'); try { await suite; } catch (e) { rate(e, () => { $('chargeSur').hidden = document.querySelector('.barreCharge').hidden = false; $('chargeTxt').hidden = $('chargeEncore').hidden = true; chargerSuite(); ouvrirAvec(f); }); return; }
  }
  f();
}
(async function depart() {
  if (params.has('sansgl') || !webglPossible()) { sansGL(); return; }
  try { M = creerMonde($('toile'), {calme, adapte: !params.has('beau'), qualite: params.get('q') === 'mini' ? 'mini' : ''}); } catch (e) { M = null; sansGL(); return; }
  $('toile').addEventListener('webglcontextlost', ev => { ev.preventDefault(); sansGL('La 3D s’est arrêtée. Recharge la page pour reprendre : tes missions réussies sont gardées.'); }); $('toile').addEventListener('webglcontextrestored', () => location.reload());
  try { await M.charger(avance); } catch (e) { rate(e, () => location.reload()); return; }
  M.finaliser(); E = creerEngins(M); TYPES = creerMissions(); premiersPortraits(); $('imgAge4').src = portraits.pelleteuse; $('imgAge7').src = portraits.levier; brancher();
  window.__jeu = {M, J, parc, garde, etat: () => ({age, i: iMission, id: def && def.id, ecran, bloque, erreurs, aideActive, texte: $('mTexte').textContent, aide: $('aide').hidden ? '' : $('aide').textContent, ips: M.ips, niveau: M.niveau, appels: M.info.calls, tri: M.info.triangles, images: M.images, cmd: Object.assign({}, brut)}), guide: () => mission && !bloque && mission.guide ? mission.guide() : null, mission: () => mission, vite: k => { vite = k; }};
  chargerSuite();
  const a = +params.get('age'), k = +params.get('m'); if (SERIES.includes(a)) { choisirAge(a); ouvrirAvec(() => { if (k >= 1 && k <= MISSIONS[a].length) { iMission = k - 1; lancer(); } else ouvrirMenu(false); }); }
  else if (faites(4) + faites(7) + faites(9)) ouvrirAvec(ouvrirAccueil); else ouvrirAccueil();      // un chantier commencé montre aussi ses engins
  marche(!document.hidden);
})();
