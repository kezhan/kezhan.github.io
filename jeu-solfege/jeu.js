// Les oiseaux sur le fil : le jeu. La théorie (notes, durées, mélodies, étapes) est dans donnees.js.
(function () {
'use strict';
var S = window.Solfege, N = S.PAR_ID, F = S.FIGURES;
var $ = function (s) { return document.querySelector(s); };
var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
// ?essai : pour les essais automatiques, le jeu va quatre fois plus vite et montre la question en cours (window.__essai) ;
// ?essai=lent : pareil, mais à la vraie vitesse
var ESSAI = /[?&]essai\b/.test(location.search), VIT = ESSAI && !/[?&]essai=lent\b/.test(location.search) ? 0.25 : 1;
var ENCRE = '#2b2140';
var PLUMES = ['#ff8f7d', '#62c3d6', '#b497ea', '#8bcf78', '#ffb663', '#f48fc0'];
var ARC = ['#e9503f', '#f39a2b', '#f4cf3a', '#59b866', '#35b5b0', '#4a86e0', '#8d62d8', '#e9503f'];
function h() { return Math.random(); }
function tirer(t) { return S.tirer(t, h); }
function melanger(t) { return S.melanger(t, h); }
function ent(a, b) { return a + Math.floor(h() * (b - a + 1)); }
function texte(html) { return String(html).replace(/<[^>]+>/g, ''); }
function borne(v, a, b) { return Math.max(a, Math.min(b, v)); }
function T(ms) { return ms * VIT; }
function notePos(pos) { return S.NOTES.filter(function (n) { return n.pos === pos; })[0]; }
// « temps » ne change pas en français, mais ailleurs : 1 beat, 2 beats
function spanTemps(c) { return window.Langues && Langues.active ? '<span translate="no">' + Langues.t(c + ', temps').replace(/^[\d½¼¾]+\s*/, '') + '</span>' : '<span>temps</span>'; }
function motTemps(t) { return t === 0.5 ? 'un demi-temps' : t + ' temps'; }
function chiffre(t) { return t === 0.5 ? '½' : String(t); }
// la typographie française : une espace insécable avant ? ! : ; et à l'intérieur des guillemets
function typo(t) { return String(t).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
function soigner(el) {
  var w = document.createTreeWalker(el, NodeFilter.SHOW_TEXT, null), n, t;
  while ((n = w.nextNode())) { t = typo(n.nodeValue); if (t !== n.nodeValue) n.nodeValue = t; }
}

/* ───────────── ce qui est gardé dans le navigateur (rien ne sort de l'appareil) ───────────── */
var CLE = 'oiseaux-sur-le-fil', mem = { son: true, fait: { 4: {}, 7: {}, 9: {} } }, SERIES = [4, 7, 9];
try {
  var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
  // on ne reprend que ce qui a un sens : les étapes qui existent, notées réussies (une sauvegarde abîmée ne casse rien)
  if (lu && typeof lu === 'object') { if (lu.son === false) mem.son = false; SERIES.forEach(function (a) { var f = lu.fait && lu.fait[a]; if (f && typeof f === 'object') S.ETAPES[a].forEach(function (x) { if (f[x.id] === 1 || f[x.id] === true) mem.fait[a][x.id] = 1; }); }); }
} catch (e) { /* navigation privée : on joue sans mémoire */ }
function noter() { try { localStorage.setItem(CLE, JSON.stringify(mem)); } catch (e) { /* tant pis */ } }

var etat = { ecran: 'accueil', age: 4, i: 0, acquis: 0, q: null, premier: true, verrou: false, gen: 0, aide: null, dernier: '', portrait: false, forme: '', calme: 0, serie: [] };
if (ESSAI) window.__essai = etat;
function etapes() { return S.ETAPES[etat.age]; }
function etape() { return etapes()[etat.i]; }
/* le niveau du joueur (voir « le niveau » dans joueurs/joueurs.js) : trois volières, 4, 7 et 9. La dernière s'ouvre derrière la porte des plus grands,
   dès qu'elle est à la portée du joueur ou que la volière 7 est finie ; les étapes faciles pour lui sont ouvertes d'avance. */
var JR = window.Joueurs, ouvertes = {}, NOMS = { 4: 'J’écoute', 7: 'Je lis', 9: 'Je vais plus loin' };
var NIVEAUX = { 4: [3, 3.2, 3.4, 3.7, 4.2, 4.4, 4.8, 5, 5.3, 5.6], 7: [6, 6.3, 6.5, 6.8, 7, 7.1, 7.3, 7.5, 7.7, 7.9, 8.1, 8.3, 8.6], 9: [8.8, 9.2, 9.6, 10, 10.4, 10.8, 11.1, 11.4, 11.8, 12.2, 12.6, 13, 13.4] };
function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
function cran() { return joueur() ? JR.difficulte() : 0; }
function finie(s) { return S.ETAPES[s].every(function (e) { return mem.fait[s][e.id]; }); }
function commencee(s) { return Object.keys(mem.fait[s]).length > 0; }
function choisirPorte(p) { return p === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && commencee(9)) ? 9 : p; }
function dAvance() {
  if (!joueur()) return 0;
  var a = etat.age, porte = a === 4 ? 4 : 7;
  if (document.documentElement.getAttribute('data-palier') === String(porte)) ouvertes[porte] = JR.avance(porte === 4 ? NIVEAUX[4] : NIVEAUX[7].concat(NIVEAUX[9]));
  return Math.max(0, Math.min(NIVEAUX[a].length - 1, (ouvertes[porte] || 0) - (a === 9 ? NIVEAUX[7].length : 0)));
}
function propose() { var a = dAvance(), e = etapes(), k, i; for (k = 0; k < e.length; k++) { i = (a + k) % e.length; if (!mem.fait[etat.age][e[i].id]) return i; } return -1; }
function juge(bien) { if (joueur() && !mem.fait[etat.age][etape().id]) JR.resultat(bien); }      // une question, un seul avis ; jamais dans une étape déjà réussie
function majSeries() {
  var i = SERIES.indexOf(etat.age); $('#plusFacile').hidden = i < 1;
  $('#plusDifficile').hidden = i > 1 || i === 1 && !(finie(7) || commencee(9) || cran() >= 8.8);
}
function ouverte() { return true; }      // tout est ouvert d’emblée ; la mission conseillée brille, rien n’est à débloquer
// une action plus tard, oubliée si on a changé de question entre-temps
function apres(ms, fn) { var g = etat.gen; return setTimeout(function () { if (g === etat.gen) fn(); }, ms); }
// On ne répond pas pendant qu'une séquence joue, pendant une aide, ni dans le tiers de seconde qui suit un changement d'écran :
// le deuxième toucher d'un double toucher ne doit pas répondre à la place de l'enfant.
function occupe() { return etat.verrou || !!etat.aide || performance.now() < etat.calme; }
function souffler() { etat.calme = performance.now() + (VIT < 1 ? 220 : 350); }

/* ───────────── les sons (Web Audio) : un timbre doux, juste (la = 440 Hz) ───────────── */
var ac = null, sortie = null, actifs = [], voix = null;
function audio() {
  if (!mem.son) return null;
  try {
    if (!ac) {
      var C = window.AudioContext || window.webkitAudioContext; if (!C) return null;
      ac = new C(); sortie = ac.createGain(); sortie.gain.value = 0.6; sortie.connect(ac.destination);
    }
    if (ac.state !== 'running' && !document.hidden) ac.resume();
  } catch (e) { ac = null; }
  return ac;
}
// pas de son : coupé par l'enfant, absent du navigateur, ou pas (encore) autorisé à jouer. Alors le son se montre en images.
function muet() { var a = audio(); return !a || a.state !== 'running'; }
function brancher(o, g, t, fin) { o.connect(g); o.start(t); o.stop(fin); }
// une note chantée : la fondamentale et trois harmoniques très légères, attaque douce, fin sans clic
function ton(midi, quand, duree, vol) {
  var a = audio(); if (!a) return;
  var f = S.freq(midi), t = a.currentTime + 0.05 + (quand || 0), g = a.createGain(), v = Math.max(0.0004, 0.3 * (vol === undefined ? 0.8 : vol)), oscs = [];
  if (midi < 60) v *= 1.5;                                                    // les petits haut-parleurs avalent le grave
  g.gain.setValueAtTime(0.0001, t);
  g.gain.exponentialRampToValueAtTime(v, t + Math.min(0.03, duree / 3));
  g.gain.exponentialRampToValueAtTime(v * 0.55, t + duree);
  g.gain.exponentialRampToValueAtTime(0.0001, t + duree + 0.14);
  g.connect(sortie);
  [[1, 1], [2, midi < 60 ? 0.45 : 0.26], [3, 0.1], [4, 0.035]].forEach(function (p) {
    var o = a.createOscillator(), h2 = a.createGain(); o.type = 'sine'; o.frequency.value = f * p[0]; h2.gain.value = p[1]; h2.connect(g); brancher(o, h2, t, t + duree + 0.2); oscs.push(o);
  });
  actifs.push({ g: g, oscs: oscs, fin: t + duree + 0.2 });
  if (actifs.length > 40) actifs = actifs.filter(function (x) { return x.fin > a.currentTime; });
}
function bruit(f1, f2, quand, duree, vol, type) {
  var a = audio(); if (!a) return;
  var o = a.createOscillator(), g = a.createGain(), t = a.currentTime + 0.05 + (quand || 0);
  o.type = type || 'triangle'; o.frequency.setValueAtTime(f1, t); if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + duree);
  g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol, t + 0.006); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
  g.connect(sortie); brancher(o, g, t, t + duree + 0.05);
}
function toc(quand) { bruit(620, 330, quand, 0.09, 0.5); bruit(1500, 900, quand, 0.03, 0.12, 'sine'); }
function tic(quand, fort) { bruit(fort ? 1760 : 1320, 0, quand, 0.045, fort ? 0.16 : 0.1, 'sine'); }
function taire() {
  if (!ac) return;
  var t = ac.currentTime;
  actifs.forEach(function (x) { try { x.g.gain.cancelScheduledValues(t); x.g.gain.setTargetAtTime(0.0001, t, 0.02); x.oscs.forEach(function (o) { o.stop(t + 0.12); }); } catch (e) { /* déjà finie */ } });
  actifs = [];
}
var son = {
  clic: function () { bruit(660, 0, 0, 0.06, 0.1); },
  juste: function () { ton(79, 0, 0.12, 0.5); ton(84, 0.1, 0.24, 0.5); },
  oups: function () { ton(64, 0, 0.16, 0.4); ton(60, 0.15, 0.3, 0.4); },
  fanfare: function () { [60, 64, 67, 72, 76, 79, 84].forEach(function (m, i) { ton(m, i * 0.11, 0.4, 0.6); }); }
};
var LG = window.Langues && Langues.active ? Langues.langue : 'fr';
function choisirVoix() {
  try {
    if (!window.speechSynthesis) return;
    var toutes = speechSynthesis.getVoices(), v = toutes.filter(function (x) { return x.lang.toLowerCase().indexOf(LG) === 0; });
    voix = v.filter(function (x) { return /fr[-_]FR|en[-_]GB/i.test(x.lang); })[0] || v[0] || null;
    sansFrancais = toutes.length > 0 && !voix;
    if (sansFrancais) voixEtat = 'non'; else if (voix && voixEtat === 'non') voixEtat = '';
    majVoix();
  } catch (e) { voix = null; }
}
// La voix : 'oui' dès qu'on l'a entendue commencer une phrase, 'non' si le navigateur n'en a pas (ou pas de française), '' tant qu'on ne sait pas.
var voixEtat = window.speechSynthesis && window.SpeechSynthesisUtterance ? '' : 'non', sansFrancais = false, enCours = null;
function majVoix() { var b = $('#redire'); if (b) b.classList.toggle('sans-voix', voixEtat === 'non'); }
function sansVoix() { return !mem.son || voixEtat === 'non'; }
// Dit le texte à voix haute, puis appelle fin() quand c'est dit. Sans voix (absente, muette ou son coupé), fin() vient tout de suite :
// le jeu n'attend jamais une voix qui ne parlera pas.
function dire(html, fin) {
  var txt = texte(html).replace(/½/g, LG === 'fr' ? 'un demi' : '½').replace(/\u00a0/g, ' '), fini = false, g = etat.gen, m1 = 0, m2 = 0;
  function suite() { if (fini) return; fini = true; clearTimeout(m1); clearTimeout(m2); if (enCours === suite) enCours = null; if (fin && g === etat.gen) fin(); }
  suite.oublier = function () { fini = true; clearTimeout(m1); clearTimeout(m2); if (enCours === suite) enCours = null; };
  if (enCours) { var avant = enCours; enCours = null; avant(); }
  clearTimeout(dire.tard);
  if (!mem.son || voixEtat === 'non' && !window.speechSynthesis) { suite(); return; }
  try {
    speechSynthesis.cancel();
    var u = new SpeechSynthesisUtterance(txt), parti = false;
    u.lang = 'fr-FR'; /* toujours : joueurs/langues.js traduit la phrase et prend la voix de la langue */ u.rate = 0.9; u.pitch = 1.08; if (voix) u.voice = voix;
    u.onstart = function () { parti = true; if (voixEtat !== 'oui') { voixEtat = 'oui'; majVoix(); } };
    u.onend = u.onerror = suite;
    if (sansFrancais) { suite(); return; }                    // pas de voix française : on ne fait pas lire du français par une voix étrangère
    speechSynthesis.speak(u);
    if (ESSAI && VIT < 1 || voixEtat === 'non') { suite(); return; }
    enCours = suite;
    m1 = setTimeout(function () { if (!parti) { if (voixEtat === '') { voixEtat = 'non'; majVoix(); } suite(); } }, voixEtat === 'oui' ? 3000 : 1400);   // rien n'a commencé : pas de voix ici
    m2 = setTimeout(suite, 3000 + 120 * txt.length);                                                 // au cas où la fin ne serait jamais annoncée
  } catch (e) { if (voixEtat === '') { voixEtat = 'non'; majVoix(); } suite(); }
}
function chut() { clearTimeout(dire.tard); var f = enCours; enCours = null; try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } if (f) f(); }

/* ───────────── dessins : l'oiseau, la portée, la clé, les figures ───────────── */
function etiquette(x, y, t, cls) {
  var w = 30 + 13 * t.length;
  return '<g class="etq ' + (cls || '') + '" transform="translate(' + x + ' ' + y + ')"><rect x="' + (-w / 2) + '" y="-17" width="' + w + '" height="34" rx="17"/><text y="1">' + t + '</text></g>';
}
// Un oiseau : son corps a la taille d'une tête de note (un interligne de haut). o : s échelle, c couleur, fil (le fil lui passe au milieu),
// supp (petite ligne supplémentaire), nom (étiquette), k (ce qu'on touche), hit (rayon de la zone tactile), couronne
function oiseau(x, y, o) {
  o = o || {};
  var s = o.s || 1, c = o.c || PLUMES[0];
  return '<g class="oiseau ' + (o.cls || '') + '"' + (o.id ? ' id="' + o.id + '"' : '') + (o.k !== undefined ? ' data-k="' + o.k + '" tabindex="0" role="button" aria-label="' + (o.dit || 'oiseau') + '"' : '') + ' transform="translate(' + x.toFixed(1) + ' ' + y.toFixed(1) + ')">' +
    (o.hit ? '<circle class="hit" r="' + o.hit + '"/>' : '') +
    '<g transform="scale(' + s + ')">' + (o.supp ? '<line class="fil" x1="-42" x2="42"/>' : '') + '<g class="o"><circle class="onde" r="30"/>' +
    '<path d="M-21-4L-42-13L-36 0L-43 10L-21 6Z" fill="' + c + '" stroke="' + ENCRE + '" stroke-width="3" stroke-linejoin="round"/>' +
    '<ellipse rx="26" ry="20" fill="' + c + '" stroke="' + ENCRE + '" stroke-width="3.2"/>' +
    '<ellipse cx="5" cy="9" rx="15" ry="9" fill="rgba(255,255,255,.4)"/>' +
    '<path d="M-13-1q9-11 19 0q-8 12-19 0z" fill="rgba(43,33,64,.2)" stroke="' + ENCRE + '" stroke-width="2"/>' +
    (o.fil ? '<path class="griffes" d="M-23 0H22M-5-4v8M3-4v8"/>' : '') +
    '<circle cx="12" cy="-8" r="5.8" fill="#fff" stroke="' + ENCRE + '" stroke-width="2"/><circle cx="13.6" cy="-8" r="2.8" fill="' + ENCRE + '"/>' +
    '<path class="bec1" d="M24.5-5L39 0L24.5 5Z"/><g class="bec2"><path d="M23.5-8L38-12L28-1Z"/><path d="M23.5 4L37 10L28-1Z"/></g>' +
    '<path d="M-3-19q0-9 6-11M3-20q3-8 9-8" fill="none" stroke="' + ENCRE + '" stroke-width="2.6" stroke-linecap="round"/>' +
    (o.couronne ? '<path d="M-12-19L-14-36L-5-27L1-39L7-27L16-36L13-19Z" fill="#ffc93c" stroke="' + ENCRE + '" stroke-width="2.6" stroke-linejoin="round"/>' : '') +
    '</g></g>' + (o.nom ? etiquette(0, o.nomY || 46 * s, o.nom) : '') + '</g>';
}
// la clé de sol, dessinée à la main : sa boucle s'enroule autour de la ligne du sol (y)
function cle(x, y, g) {
  return '<g class="cle" transform="translate(' + x + ' ' + y + ') scale(' + (g / 10) + ')"><path d="M-4.6 20.6C-6 27 3.4 29.4 3.2 22L-.6-33C-2-44.5 6.4-49 7.2-39.6C8-30 -1.6-24.6 -7.6-15.4C-14.6-4.6 -10.2 10.2 1 10.2C10.6 10.2 12.2-4.2 4-7.6C-3.2-10.6 -8.6-2.6 -4.4 2.2"/><circle cx="-3.6" cy="20.4" r="2.9"/></g>';
}
// la clé de fa : elle part de la quatrième ligne (y), que ses deux points entourent
function cleFa(x, y, g) { return '<g class="cle" transform="translate(' + x + ' ' + y + ') scale(' + (g / 10) + ')"><path d="M0 .5C-1.5-7 4-9.6 8-9C14.6-8 15.6-1 14 5C12 13 6 19 -3 23.5"/><circle cx="1.4" cy=".6" r="3"/><circle cx="20" cy="-5" r="1.7"/><circle cx="20" cy="5" r="1.7"/></g>'; }
function alteration(t, x, y, g) {
  return '<path class="alteration" transform="translate(' + x + ' ' + y + ') scale(' + (g / 10) + ')" stroke-width="' + (t === 'd' ? 1.9 : 1.8) + '" d="' + (t === 'd' ? 'M-2.4-11V12M2.4-12V11M-5.4-3L5.4-6.4M-5.4 6.4L5.4 3' : 'M-3-18V7.4M-3-1.5C1-6 6-4 4.6 0C3.4 3.4-.4 5.6-3 7.4') + '"/>';
}
// La forme du dessin suit celle du cadre : en hauteur (540 × 600), ou en largeur (de 800 à 1000 × 430), pour que rien ne soit
// plus petit qu'il ne faut. px : la taille d'une unité du dessin à l'écran ; doigt(r) : un rayon d'au moins 23 px à l'écran.
function gabarit(o) {
  o = o || {};
  var c = $('#cadre'), cw = c.clientWidth || 1000, ch = c.clientHeight || 430, p = cw < ch * 1.05, H = p ? (o.Hp || 600) : (o.H || 430);
  var W = p ? (o.Wp || 540) : o.fixe ? 1000 : Math.round(borne(H * cw / ch, 800, 1000) / 20) * 20;
  return { W: W, H: H, p: p, px: Math.min(cw / W, ch / H) };
}
function geo(o) {
  o = o || {};
  var f = gabarit(o), p = f.p, W = f.W, m = p ? 20 : 34, g = (p && o.gp) || o.g || (p ? 40 : 46);
  etat.portrait = p; etat.forme = f.W + '/' + f.H + '/' + Math.round(f.px * 8); etat.formeO = o;
  return { W: W, H: f.H, g: g, p: p, x0: m, x1: W - m, yb: (p && o.ybp) || o.yb || (p ? 372 : 306), px: f.px, doigt: function (r) { return Math.max(r, 23 / f.px); } };
}
function yDe(G, pos) { return G.yb - pos * G.g / 2; }
function scene(svg, G, cls) { $('#scene').innerHTML = '<svg viewBox="0 0 ' + G.W + ' ' + G.H + '" class="' + (cls || '') + '" preserveAspectRatio="xMidYMid meet">' + svg + '</svg>'; }
// la portée : deux poteaux, cinq fils ; o.cle, o.chiffre (4/4), o.numeros
function portee(G, o) {
  o = o || {};
  var s = '', i, y, haut = G.yb - 4 * G.g, g = G.g;
  [G.x0, G.x1].forEach(function (x) {
    s += '<rect class="poteau" x="' + (x - 8) + '" y="' + (haut - 30) + '" width="16" height="2400" rx="6"/><path class="poteau" d="M' + (x - 22) + ' ' + (haut - 16) + 'h44"/>';
  });
  for (i = 0; i < 5; i++) { y = G.yb - i * g; s += '<line class="fil" x1="' + G.x0 + '" x2="' + G.x1 + '" y1="' + y + '" y2="' + y + '"/><circle class="isolant" cx="' + G.x0 + '" cy="' + y + '" r="5"/><circle class="isolant" cx="' + G.x1 + '" cy="' + y + '" r="5"/>'; }
  if (o.cle === 'fa') s += cleFa(G.x0 + 1.2 * g, yDe(G, 6), g); else if (o.cle) s += cle(G.x0 + 1.75 * g, yDe(G, 2), g);
  if (o.chiffre) [6, 2].forEach(function (pos) {   // le chiffrage 4/4 : deux « 4 » dessinés, chacun haut de deux interlignes
    s += '<path class="chiffrage" transform="translate(' + (G.x0 + 3.75 * g) + ' ' + (yDe(G, pos) - g) + ') scale(' + g / 10 + ')" d="M6.6.4H10.2V12.4H12.4V15.6H10.2V19.6H6.3V15.6H-.9V12.7ZM6.3 5.6L3 12.4H6.3Z"/>';
  });
  if (o.numeros) {
    s += '<g class="numeros">';
    for (i = 0; i < 5; i++) s += '<g class="nl" data-n="' + (i + 1) + '" transform="translate(' + (G.x1 - 1.3 * g) + ' ' + (G.yb - i * g) + ')"><circle r="' + 0.42 * g + '"/><text y="1" font-size="' + 0.6 * g + '">' + (i + 1) + '</text></g>';
    for (i = 0; i < 4; i++) s += '<g class="ni" data-n="' + (i + 1) + '" transform="translate(' + (G.x1 - 2.5 * g) + ' ' + (G.yb - (i + 0.5) * g) + ')"><circle r="' + 0.4 * g + '"/><text y="1" font-size="' + 0.56 * g + '">' + (i + 1) + '</text></g>';
    s += '</g>';
  }
  return s;
}
// une note écrite : la tête garde un œil et un bec. o : haut (hampe vers le haut), lie (croche attachée : pas de crochet), k
function noteSVG(f, x, y, g, pos, o) {
  o = o || {};
  var pleine = f === 'noire' || f === 'croche', haut = o.haut !== undefined ? o.haut : pos < 4, s = '', sx = x + (haut ? 0.58 : -0.58) * g, y2 = y + (haut ? -3.3 : 3.3) * g, d = haut ? 1 : -1;
  if (pos === -2) s += '<line class="fil" x1="' + (x - 0.9 * g) + '" x2="' + (x + 0.9 * g) + '" y1="' + y + '" y2="' + y + '"/>';
  if (f !== 'ronde') {
    s += '<line class="hampe" x1="' + sx + '" x2="' + sx + '" y1="' + (y - d * 0.1 * g) + '" y2="' + y2 + '" stroke-width="' + 0.13 * g + '"/>';
    if (f === 'croche' && !o.lie) s += '<path class="crochet" d="M' + sx + ' ' + y2 + 'c' + 0.1 * g + ' ' + d * 0.95 * g + ' ' + 1.05 * g + ' ' + d * 1.05 * g + ' ' + 0.72 * g + ' ' + d * 2.3 * g + '" stroke-width="' + 0.2 * g + '"/>';
  }
  s += '<ellipse class="tete' + (pleine ? ' pleine' : '') + '" cx="' + x + '" cy="' + y + '" rx="' + 0.62 * g + '" ry="' + 0.43 * g + '" stroke-width="' + 0.15 * g + '" transform="rotate(-20 ' + x + ' ' + y + ')"/>' +
    '<circle class="oeil" cx="' + (x + 0.2 * g) + '" cy="' + (y - 0.11 * g) + '" r="' + 0.1 * g + '"/>' +
    '<path class="bec" d="M' + (x + 0.6 * g) + ' ' + (y + 0.02 * g) + 'l' + 0.36 * g + ' ' + 0.13 * g + 'l' + -0.38 * g + ' ' + 0.15 * g + 'z"/>';
  return '<g class="note' + (pleine ? ' pleine' : '') + '"' + (o.k !== undefined ? ' data-n="' + o.k + '"' : '') + '>' + s + '</g>';
}
function silenceSVG(f, x, G) {
  var g = G.g;
  if (f === 'soupir') return '<path class="soupir" transform="translate(' + x + ' ' + yDe(G, 4) + ') scale(' + g / 10 + ')" d="M-2.4-13.6L3.6-5.2C-.2-2.4-.6 1.6 4.2 6.6C-.8 4.8-4.6 7.6-.6 13.4C-7.4 10.4-7.8 3.2-2.6 2.2L-5.4-2.4C-1.4-5.4-.6-8.6-4-12.4Z"/>';
  var y = f === 'pause' ? yDe(G, 6) : yDe(G, 4) - g / 2;
  return '<rect class="repos" x="' + (x - 0.62 * g) + '" y="' + y + '" width="' + 1.24 * g + '" height="' + g / 2 + '" rx="' + 0.06 * g + '"/>';
}
function unites(f) { return { ronde: 3.2, blanche: 2.1, noire: 1.35, croche: 1.05, croches: 2.3, soupir: 1.35, demipause: 2.1, pause: 3.2, trou: 2.4 }[f]; }
// des mesures écrites entre xa et xb. mes : [[{ f, n }]] ; o : barres, fin (double barre), centre, umax. Rend le dessin et la place de chaque figure.
function mesuresSVG(G, mes, o) {
  o = o || {};
  var g = G.g, tot = 0, s = '', lieux = [], k = 0, paire = null;
  mes.forEach(function (m) { tot += 0.8; m.forEach(function (it) { tot += unites(it.f); }); });
  var u = Math.min((G.xb - G.xa) / tot, (o.umax || 9) * g), x = G.xa + (o.centre ? ((G.xb - G.xa) - u * tot) / 2 : 0);
  if (o.barres && o.centre) s += '<line class="barre" x1="' + x + '" x2="' + x + '" y1="' + G.yb + '" y2="' + (G.yb - 4 * g) + '"/>';
  mes.forEach(function (m, mi) {
    x += u * 0.5;
    m.forEach(function (it, j) {
      var w = unites(it.f) * u, cx = x + w / 2, pos = it.n ? N[it.n].pos : 4, y = yDe(G, pos), suiv = m[j + 1], haut, e;
      var L = { x: cx, y: it.f === 'trou' || F[it.f].silence ? yDe(G, 4) : y, f: it.f, n: it.n, bas: G.yb + 2.15 * g };
      if (it.f === 'trou') s += '<g class="trou"><rect x="' + (cx - 1.1 * g) + '" y="' + (G.yb - 4.6 * g) + '" width="' + 2.2 * g + '" height="' + 5.2 * g + '" rx="' + 0.4 * g + '"/><text x="' + cx + '" y="' + yDe(G, 4) + '" font-size="' + 2.2 * g + '">?</text></g>';
      else if (F[it.f].silence) s += silenceSVG(it.f, cx, G);
      else if (it.f === 'croches') {
        haut = pos < 4; e = (haut ? 0.44 : -0.44) * g;
        var xa = cx - 0.85 * g, xb = cx + 0.85 * g, ya = y + (haut ? -3.3 : 3.3) * g, sa = xa + (haut ? 0.58 : -0.58) * g, sb = xb + (haut ? 0.58 : -0.58) * g;
        s += '<g class="duo" data-n="' + k + '">' + noteSVG('croche', xa, y, g, pos, { haut: haut, lie: true }) + noteSVG('croche', xb, y, g, pos, { haut: haut, lie: true }) +
          '<path class="ligature" d="M' + sa + ' ' + ya + 'L' + sb + ' ' + ya + 'L' + sb + ' ' + (ya + e) + 'L' + sa + ' ' + (ya + e) + 'Z"/></g>';
      } else if (it.f === 'croche') {
        if (paire) {
          s += noteSVG('croche', cx, y, g, pos, { haut: paire.haut, lie: true, k: k });
          var d = paire.haut ? -3.3 : 3.3, da = (paire.haut ? 0.58 : -0.58) * g; e = (paire.haut ? 0.44 : -0.44) * g;
          s += '<path class="ligature" d="M' + (paire.x + da) + ' ' + (paire.y + d * g) + 'L' + (cx + da) + ' ' + (y + d * g) + 'L' + (cx + da) + ' ' + (y + d * g + e) + 'L' + (paire.x + da) + ' ' + (paire.y + d * g + e) + 'Z"/>';
          paire = null;
        } else if (suiv && suiv.f === 'croche') {
          paire = { x: cx, y: y, haut: (pos + N[suiv.n].pos) / 2 < 4 };
          s += noteSVG('croche', cx, y, g, pos, { haut: paire.haut, lie: true, k: k });
        } else s += noteSVG('croche', cx, y, g, pos, { k: k });
      } else s += noteSVG(it.f, cx, y, g, pos, { k: k });
      if (o.valeurs && it.f !== 'trou') s += '<g class="valeur" transform="translate(' + cx + ' ' + L.bas + ')"><circle r="' + 0.5 * g + '"/><text y="1" font-size="' + 0.62 * g + '">' + chiffre(F[it.f].temps) + '</text></g>';
      lieux.push(L); k++; x += w;
    });
    x += u * 0.3;
    if (o.barres) {
      s += '<line class="barre" x1="' + x + '" x2="' + x + '" y1="' + G.yb + '" y2="' + (G.yb - 4 * g) + '"/>';
      if (o.fin && mi === mes.length - 1) s += '<line class="barre" x1="' + (x + 0.22 * g) + '" x2="' + (x + 0.22 * g) + '" y1="' + G.yb + '" y2="' + (G.yb - 4 * g) + '" stroke-width="' + 0.2 * g + '"/>';
    }
  });
  return { svg: s, lieux: lieux };
}
// une figure sur une petite portée, pour les cartes de réponse
function carteFigure(f) {
  var G = { yb: 80, g: 15, xa: 12, xb: 118 }, s = '', i;
  for (i = 0; i < 5; i++) s += '<line class="fil" x1="8" x2="122" y1="' + (80 - 15 * i) + '" y2="' + (80 - 15 * i) + '"/>';
  return '<svg class="fig" viewBox="0 0 130 104" aria-hidden="true">' + s + mesuresSVG(G, [[{ f: f, n: 'la' }]], { centre: true, umax: 3 }).svg + '</svg>';
}
// l'oiseau caché dans son buisson (on l'entend sans le voir)
function buisson(G) {
  var x = G.W / 2, y = G.H * 0.56, s = '<path class="branche" d="M' + (x - 330) + ' ' + (y + 96) + 'Q' + x + ' ' + (y + 60) + ' ' + (x + 330) + ' ' + (y + 100) + '"/>';
  s += '<g id="chanteur" transform="translate(' + x + ' ' + y + ')"><g class="o"><circle class="onde" r="120"/><g class="feuilles">';
  [[-96, 28, 62], [96, 30, 62], [-52, -40, 70], [56, -44, 68], [0, 34, 78], [0, -70, 62], [-120, -14, 44], [122, -12, 44]].forEach(function (c, i) { s += '<circle cx="' + c[0] + '" cy="' + c[1] + '" r="' + c[2] + '" fill="' + ['#57a968', '#57a968', '#6cbb78', '#6cbb78', '#7fca87', '#7fca87', '#4b9a5d', '#4b9a5d'][i] + '"/>'; });
  s += '</g><path d="M-70 0q12-16 26-6M40-58q14-10 24 2M-20 60q16 10 34 0M70 30q10-10 22-4" fill="none" stroke="rgba(43,33,64,.25)" stroke-width="5" stroke-linecap="round"/>' +
    '<g class="yeux"><ellipse cx="-24" cy="-6" rx="15" ry="18" fill="#fff" stroke="' + ENCRE + '" stroke-width="3.5"/><ellipse cx="24" cy="-6" rx="15" ry="18" fill="#fff" stroke="' + ENCRE + '" stroke-width="3.5"/><circle cx="-21" cy="-3" r="7" fill="' + ENCRE + '"/><circle cx="27" cy="-3" r="7" fill="' + ENCRE + '"/></g>' +
    '<path class="bec1" d="M-12 18L0 34L12 18Z"/><g class="bec2"><path d="M-13 14L0 8L13 14L0 22Z"/><path d="M-11 30L0 24L11 30L0 40Z"/></g></g></g>';
  return s;
}
// les petites images des réponses des 4 ans
function vignette(id) {
  var s = '', i;
  function arcs(x, y, n, e) { var t = ''; for (var j = 1; j <= n; j++) t += '<path d="M' + (x + 7 * j) + ' ' + (y - 8 * j) + 'q' + 7 * j + ' ' + 8 * j + ' 0 ' + 16 * j + '" fill="none" stroke="' + ENCRE + '" stroke-width="' + e + '" stroke-linecap="round"/>'; return t; }
  if (id === 'aigu') s = '<path d="M26 82V30M14 44L26 28L38 44" class="trait"/>' + oiseau(84, 30, { s: 0.55, c: PLUMES[1] }) + '<path d="M6 92H134" class="sol"/>';
  else if (id === 'grave') s = '<path d="M26 18V70M14 56L26 72L38 56" class="trait"/>' + oiseau(86, 60, { s: 1.15, c: PLUMES[2] }) + '<path d="M6 92H134" class="sol"/>';
  else if (id === 'fort') s = oiseau(46, 54, { s: 0.95, c: PLUMES[0], cls: 'chante fixe' }) + arcs(86, 50, 3, 5);
  else if (id === 'doux') s = oiseau(52, 58, { s: 0.7, c: PLUMES[5] }) + arcs(84, 58, 1, 3);
  else if (id === 'long') s = oiseau(34, 40, { s: 0.6, c: PLUMES[3] }) + '<rect x="12" y="68" width="116" height="16" rx="8" fill="' + PLUMES[3] + '" stroke="' + ENCRE + '" stroke-width="3.5"/>';
  else if (id === 'court') s = oiseau(34, 40, { s: 0.6, c: PLUMES[4] }) + '<rect x="12" y="68" width="20" height="16" rx="8" fill="' + PLUMES[4] + '" stroke="' + ENCRE + '" stroke-width="3.5"/>';
  else if (id === 'monte' || id === 'descend') {
    for (i = 0; i < 4; i++) s += '<rect x="' + (14 + i * 29) + '" y="' + (id === 'monte' ? 72 - i * 17 : 21 + i * 17) + '" width="25" height="' + (id === 'monte' ? 22 + i * 17 : 73 - i * 17) + '" rx="5" fill="' + ARC[i + 3] + '" stroke="' + ENCRE + '" stroke-width="3.5"/>';
    s += '<path d="' + (id === 'monte' ? 'M22 56L112 6M92 6H114V26' : 'M24 6L114 56M94 58H116V38') + '" class="trait"/>';
  } else if (id === 'ligne') s = '<path d="M8 50H132" class="trait fin"/><ellipse cx="70" cy="50" rx="27" ry="20" fill="' + PLUMES[1] + '" stroke="' + ENCRE + '" stroke-width="4"/><path d="M42 50H98" class="trait fin"/>';
  else if (id === 'interligne') s = '<path d="M8 28H132M8 72H132" class="trait fin"/><ellipse cx="70" cy="50" rx="27" ry="20" fill="' + PLUMES[2] + '" stroke="' + ENCRE + '" stroke-width="4"/>';
  else if (id === 'ok') s = '<path d="M38 52L62 76L104 26" class="trait" stroke-width="13"/>';
  return '<svg class="vig" viewBox="0 0 140 98" aria-hidden="true">' + s + '</svg>';
}

/* ───────────── faire chanter : le son, l'oiseau qui s'anime, et le son en images ───────────── */
// seq : [{ m: hauteur midi, t: début (s), d: durée (s), v: force, qui: élément à animer, fn, toc, tic }] ; o : ruban (forcer l'image), plage [min, max]
function chanter(seq, o) {
  o = o || {};
  var fin = 0, defaut = $('#chanteur');
  seq.forEach(function (n) {
    var t = n.t * VIT, d = Math.max(0.06, n.d * VIT), qui = n.qui === undefined ? defaut : n.qui;
    fin = Math.max(fin, t + d);
    if (n.toc) toc(t); else if (n.tic) tic(t, n.fort); else if (n.m) ton(n.m, t, d, n.v);
    apres(t * 1000, function () {
      if (n.fn) n.fn();
      if (qui && (n.m || n.toc)) { qui.classList.add('chante'); apres(Math.max(140, d * 1000 - 40), function () { qui.classList.remove('chante'); }); }
    });
  });
  if (o.ruban || muet()) ruban(seq, o.plage, fin);
  return fin * 1000;
}
// Le son en images : une bulle par note, haute si le son est aigu, longue s'il dure, épaisse s'il est fort. Remplace l'oreille quand le son est coupé.
function ruban(seq, plage, fin) {
  var r = $('#ruban'), b = r.lastElementChild, notes = seq.filter(function (n) { return n.m || n.toc || n.tic; }), s = '';
  var ms = notes.filter(function (n) { return n.m; }).map(function (n) { return n.m; }), lo = plage ? plage[0] : Math.min.apply(null, ms) - 3, hi = plage ? plage[1] : Math.max.apply(null, ms) + 3;
  if (!ms.length) { lo = 0; hi = 1; }
  if (hi - lo < 12) { lo -= (12 - (hi - lo)) / 2; hi = lo + 12; }
  var total = Math.max(fin / VIT, 1.2);
  notes.forEach(function (n) {
    var g = (n.t / total * 100).toFixed(1), delai = CALME.matches ? 0 : (n.t * VIT).toFixed(2);
    if (n.m) s += '<span style="left:' + g + '%;width:max(14px,' + (n.d / total * 96).toFixed(1) + '%);bottom:' + (8 + (n.m - lo) / (hi - lo) * 72).toFixed(1) + '%;height:' + Math.round(7 + 19 * (n.v === undefined ? 0.8 : n.v)) + 'px;animation-delay:' + delai + 's"></span>';
    else s += '<u style="left:' + g + '%;animation-delay:' + delai + 's"></u>';
  });
  b.innerHTML = s; r.hidden = false;
}
function annoncer(t, tenace) {
  var a = $('#annonce'); a.innerHTML = typo(t); a.hidden = !t; a.classList.remove('pop'); void a.offsetWidth; a.classList.add('pop');
  clearTimeout(annoncer.m); if (t && !tenace) annoncer.m = setTimeout(function () { a.hidden = true; }, 2600);
}
// joue une séquence en gardant les réponses verrouillées jusqu'à la fin
function jouer(seq, o, fin) {
  taire(); etat.verrou = true;
  var d = chanter(seq, o);
  apres(d + T(150), function () { etat.verrou = false; if (fin) fin(); });
  return d;
}
function feter(n) {
  if (CALME.matches) return;
  var f = $('#fete'), s = '', i;
  for (i = 0; i < n; i++) s += '<i style="left:' + ent(8, 92) + '%;top:' + ent(30, 70) + '%;--x:' + ent(-120, 120) + 'px;--y:' + ent(-260, -90) + 'px;--r:' + ent(-200, 200) + 'deg;background:' + tirer(ARC) + ';animation-delay:' + (h() * 0.25).toFixed(2) + 's"></i>';
  f.innerHTML = s; clearTimeout(feter.m); feter.m = setTimeout(function () { f.innerHTML = ''; }, 1900);
}

/* ───────────── les réponses : cartes à toucher, oiseaux à toucher, oiseau à poser ───────────── */
function cartes(liste, quand, cls) {
  var r = $('#reponses');
  r.className = cls || '';
  r.innerHTML = liste.map(function (c) { return '<button type="button" class="carte" data-v="' + c.v + '"' + (c.nom ? ' aria-label="' + c.nom + '"' : '') + '>' + c.html + '</button>'; }).join('');
  r.onclick = function (e) { var b = e.target.closest('.carte'); if (!b || occupe()) return; son.clic(); quand(b.dataset.v, b); };
  soigner(r);
}
// « À toi ! », écrit et dit aux petits : le premier toucher fait taire la voix
function aToi(tenace) { annoncer('À toi !', tenace); if (etat.age === 4) dire('À toi !'); }
function marquer(b, ok) { if (!b) return; b.classList.remove('bon', 'non'); void b.offsetWidth; b.classList.add(ok ? 'bon' : 'non'); }
function surScene(fn) {
  $('#scene').onclick = function (e) { var o = e.target.closest('[data-k]'); if (!o || occupe()) return; fn(o.dataset.k, o); };
}
// au clavier de l'ordinateur, Entrée ou Espace sur un oiseau vaut un toucher
document.addEventListener('keydown', function (e) {
  var o = (e.key === 'Enter' || e.key === ' ') && e.target.closest && e.target.closest('svg [data-k]');
  if (o) { e.preventDefault(); o.dispatchEvent(new MouseEvent('click', { bubbles: true })); }
});
function outils(html) { $('#outils').innerHTML = html; soigner($('#outils')); }
var B_ECOUTER = '<button type="button" id="ecouter" class="outil"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 9v6h4l5 4V5L8 9H4z"/><path d="M16 8.5a5 5 0 0 1 0 7M18.5 6a8.5 8.5 0 0 1 0 12" fill="none"/></svg><span>Réécouter</span></button>';
var B_FLECHES = '<button type="button" id="haut" class="outil rond" aria-label="Monter l’oiseau"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 19V6M5 12l7-7 7 7" fill="none"/></svg></button><button type="button" id="bas" class="outil rond" aria-label="Descendre l’oiseau"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 5v13M5 12l7 7 7-7" fill="none"/></svg></button>';
function carteValider(mot) { return [{ v: 'ok', html: vignette('ok') + '<span>' + (mot || 'Valider') + '</span>' }]; }
// Un ou plusieurs oiseaux à poser sur la portée, au doigt (toucher ou glisser) ou avec les flèches. st : { pos: [], actif } gardé par la question.
function poseur(G, st, o) {
  var xs = o.xs, s = (o.s || 1) * G.g / 40;
  function dessin(i) {
    var p = st.pos[i], t = '';
    if (xs.length > 1) t += '<g class="rang' + (i === st.actif ? ' actif' : '') + '" transform="translate(' + xs[i] + ' ' + (G.yb + 2.9 * G.g) + ')"><circle class="hit" r="' + G.doigt(0.7 * G.g) + '"/><circle r="' + 0.5 * G.g + '"/><text y="1" font-size="' + 0.62 * G.g + '">' + (i + 1) + '</text></g>';
    if (p !== null) t += oiseau(xs[i], yDe(G, p), { s: s, c: o.c ? o.c[i] : PLUMES[i % 6], fil: p >= 0 && p % 2 === 0, supp: p === -2, cls: 'pose' + (i === st.actif ? ' actif' : ''), id: 'pose' + i });
    return t;
  }
  var api = {
    svg: function () { return '<rect class="zone" x="' + (G.x0 + 3 * G.g) + '" y="' + (yDe(G, o.max) - G.g) + '" width="' + (G.x1 - G.x0 - 3.4 * G.g) + '" height="' + ((o.max - o.min) * G.g / 2 + 2 * G.g) + '" rx="' + G.g / 2 + '"/>' + xs.map(function (x, i) { return '<g id="rang' + i + '">' + dessin(i) + '</g>'; }).join(''); },
    maj: function () { xs.forEach(function (x, i) { var e = $('#rang' + i); if (e) e.innerHTML = dessin(i); }); },
    mettre: function (i, p, muet2) { p = borne(p, o.min, o.max); var change = st.pos[i] !== p || st.actif !== i; st.pos[i] = p; st.actif = i; api.maj(); if (change && !muet2 && o.quand) o.quand(i, p); },
    brancher: function () {
      var svg = $('#scene svg'), tenu = -1, doigt = null;
      function ou(e) { var pt = svg.createSVGPoint(); pt.x = e.clientX; pt.y = e.clientY; return pt.matrixTransform(svg.getScreenCTM().inverse()); }
      function place(e) { var l = ou(e); api.mettre(tenu, Math.round((G.yb - l.y) / (G.g / 2))); }
      svg.addEventListener('pointerdown', function (e) {
        if (occupe() || tenu >= 0) return;                    // un deuxième doigt ne déplace rien
        var l = ou(e), i = 0;
        if (l.x < G.x0 + 2.6 * G.g || l.y > yDe(G, o.min) + G.g || l.y < yDe(G, o.max) - G.g) return;
        xs.forEach(function (x, j) { if (Math.abs(l.x - x) < Math.abs(l.x - xs[i])) i = j; });
        tenu = i; doigt = e.pointerId; try { svg.setPointerCapture(e.pointerId); } catch (er) { /* rien */ } place(e); e.preventDefault();
      });
      svg.addEventListener('pointermove', function (e) { if (tenu >= 0 && e.pointerId === doigt && !etat.verrou && !etat.aide) place(e); });
      ['pointerup', 'pointercancel', 'lostpointercapture'].forEach(function (n) { svg.addEventListener(n, function (e) { if (e.pointerId === doigt) tenu = -1; }); });
      var hb = function (d) { return function () { if (occupe()) return; var i = st.actif, p = st.pos[i]; api.mettre(i, p === null ? (d > 0 ? 1 : -1) : p + d); }; };
      if ($('#haut')) { $('#haut').onclick = hb(1); $('#bas').onclick = hb(-1); }
    }
  };
  return api;
}

/* ───────────── les exercices ─────────────
   Chaque fabrique rend une question : cle (pour ne pas la reposer deux fois de suite), consigne, dit (4 ans), monter() qui dessine
   la scène d'après l'état de la question (rejouable si l'écran tourne), debut(), sol (la bonne réponse, lue par les essais automatiques). */
var creer = {};

var ECOUTE = {
  hauteur: { rep: ['aigu', 'grave'], un: ['un chant aigu', 'un chant grave'], consigne: 'Le chant de l’oiseau caché est-il <b>aigu</b> ou <b>grave</b> ?', dit: 'Écoute l’oiseau caché. C’est aigu, ou c’est grave ?', plage: [44, 92],
    expl: ['Ce chant était <b>aigu</b> : tout fin, tout en haut, comme un petit oiseau.', 'Ce chant était <b>grave</b> : gros, tout en bas, comme un gros hibou.'] },
  nuance: { rep: ['fort', 'doux'], un: ['un chant fort', 'un chant doux'], consigne: 'L’oiseau caché chante-t-il <b>fort</b> ou <b>doux</b> ?', dit: 'Écoute l’oiseau caché. Il chante fort, ou il chante doux ?',
    expl: ['Ce chant était <b>fort</b> : l’oiseau chantait à pleine voix.', 'Ce chant était <b>doux</b> : tout léger, comme un secret.'] },
  duree: { rep: ['long', 'court'], un: ['un chant long', 'un chant court'], consigne: 'Le chant de l’oiseau caché est-il <b>long</b> ou <b>court</b> ?', dit: 'Écoute l’oiseau caché. Son chant est long, ou court ?',
    expl: ['Ce chant était <b>long</b> : il a duré longtemps.', 'Ce chant était <b>court</b> : il s’est arrêté tout de suite.'] },
  sens: { rep: ['monte', 'descend'], un: ['un chant qui monte', 'un chant qui descend'], consigne: 'Le chant <b>monte</b> ou <b>descend</b> ?', dit: 'Écoute bien. Le chant monte, ou il descend ?',
    expl: ['Ce chant <b>montait</b> : chaque note était plus aiguë que la précédente, comme un escalier qu’on grimpe.', 'Ce chant <b>descendait</b> : chaque note était plus grave que la précédente, comme un escalier qu’on descend.'] }
};
var DO_MAJEUR = [60, 62, 64, 65, 67, 69, 71, 72, 74, 76, 77, 79];
creer.ecoute = function (p) {
  var tout = p.q === 'tout', genre = tout ? tirer(['hauteur', 'nuance', 'duree', 'sens']) : p.q, D = ECOUTE[genre], v = ent(0, 1), m0 = ent(64, 72), i0 = ent(0, 4), nb = tout ? 3 : 5, n = etat.serie.length;
  if (n >= 2 && etat.serie[n - 1] === v && etat.serie[n - 2] === v) v = 1 - v;      // jamais trois fois de suite la même réponse
  etat.serie.push(v);
  function seq(k) {
    if (genre === 'hauteur') return [{ m: k ? (tout ? ent(52, 57) : ent(48, 53)) : (tout ? ent(79, 84) : ent(84, 89)), t: 0, d: 0.9, v: 0.8 }];
    if (genre === 'nuance') return [{ m: m0, t: 0, d: 0.9, v: k ? (tout ? 0.2 : 0.16) : 1 }];
    if (genre === 'duree') return [{ m: m0, t: 0, d: k ? (tout ? 0.22 : 0.14) : (tout ? 1.5 : 2), v: 0.8 }];
    var t = DO_MAJEUR.slice(i0, i0 + nb); if (k) t.reverse();
    return t.map(function (m, j) { return { m: m, t: j * 0.44, d: 0.4, v: 0.8 }; });
  }
  var seqs = [seq(0), seq(1)];
  var q = { cle: genre + v + '-' + m0 + '-' + i0 + '-' + ent(0, 9), consigne: D.consigne, dit: D.dit, sol: { carte: v },
    monter: function () {
      var G = geo(); scene(buisson(G), G); outils(B_ECOUTER);
      cartes(D.rep.map(function (r, k) { return { v: k, html: vignette(r) + '<span>' + r + '</span>', nom: r }; }), function (val, b) {
        if (+val === v) { marquer(b, true); juste(); return; }
        marquer(b, false);
        faux({ texte: D.expl[v] + ' Écoute la différence : d’abord ' + D.un[1 - v] + ', puis ' + D.un[v] + '.', demo: function () {
          annoncer(D.rep[1 - v], true);
          var d = chanter(seqs[1 - v], { ruban: true, plage: D.plage });
          apres(d + T(700), function () { annoncer(D.rep[v], true); chanter(seqs[v], { ruban: true, plage: D.plage }); });
          return d + T(700) + 2000 * VIT;
        } }, 2);
      }, 'deux');
    },
    ecouter: function () { jouer(seqs[v], { plage: D.plage }); },
    debut: function () { q.ecouter(); } };
  return q;
};

creer.meme = function () {
  var notes = melanger(tirer(etat.acquis >= 2 ? [[60, 64, 67], [62, 65, 69], [64, 67, 71]] : [[55, 64, 72], [57, 65, 74], [60, 67, 76], [59, 66, 72]])), bon = ent(0, 2), st = { choisi: -1, ecoute: false };
  function chante(k, o) { var m = k === 'm' ? notes[bon] : notes[+k]; taire(); chanter([{ m: m, t: 0, d: 0.8, v: 0.8, qui: $(k === 'm' ? '#modele' : '#cand' + k) }], { plage: [50, 80], ruban: o }); }
  var q = { cle: notes.join() + bon, consigne: 'Touche l’oiseau à la couronne pour l’écouter. Lequel des trois autres chante <b>la même note</b> ?', dit: 'Écoute l’oiseau à la couronne. Puis touche les trois autres. Quand tu as trouvé celui qui chante la même note, touche le bouton « C’est lui ! », en bas.', sol: { k: bon },
    monter: function () {
      var G = geo(), s = '', y1 = G.p ? 150 : 120, y2 = G.p ? 420 : 330, e = G.p ? 1.5 : 1.7;
      s += '<path class="branche" d="M' + (G.W / 2 - 170) + ' ' + (y1 + 44) + 'Q' + G.W / 2 + ' ' + (y1 + 30) + ' ' + (G.W / 2 + 170) + ' ' + (y1 + 46) + '"/>' + oiseau(G.W / 2, y1, { s: e, c: '#fff1c9', couronne: true, id: 'modele', k: 'm', hit: 80, dit: 'l’oiseau à la couronne' });
      s += '<line class="fil" x1="0" x2="' + G.W + '" y1="' + (y2 + 34 * e / 1.7) + '" y2="' + (y2 + 34 * e / 1.7) + '"/>';
      [0.2, 0.5, 0.8].forEach(function (f, k) { s += oiseau(G.W * f, y2, { s: e, c: PLUMES[k + 1], id: 'cand' + k, k: k, hit: 84, dit: 'oiseau ' + (k + 1), cls: 'cand' + (st.choisi === k ? ' choisi' : '') }); });
      scene(s, G); outils('');
      surScene(function (k, el) {
        chante(k);
        if (k === 'm') { st.ecoute = true; return; }
        st.choisi = +k; [0, 1, 2].forEach(function (j) { $('#cand' + j).classList.toggle('choisi', j === st.choisi); });
      });
      cartes(carteValider('C’est lui !'), function (val, b) {
        if (!st.ecoute) { annoncer('Écoute d’abord l’oiseau à la couronne.'); if (etat.age === 4) dire('Écoute d’abord l’oiseau à la couronne.'); return; }
        if (st.choisi < 0) { annoncer('Touche un des trois oiseaux.'); if (etat.age === 4) dire('Touche un des trois oiseaux pour le choisir.'); return; }
        if (st.choisi === bon) { marquer(b, true); juste(); return; }
        marquer(b, false);
        var c = st.choisi;
        faux({ texte: 'Ce n’est pas la même note : celui-ci chante plus <b>' + (notes[c] > notes[bon] ? 'aigu' : 'grave') + '</b> que l’oiseau à la couronne. Écoute-les l’un après l’autre.', demo: function () {
          chante('m', true); apres(T(1300), function () { chante(c, true); }); return T(2400);
        } });
      });
    },
    debut: function () { etat.verrou = false; chante('m'); st.ecoute = true; } };
  q.reprise = q.debut;
  return q;
};

creer.echo = function (p) {
  var motif = tirer(S.RYTHMES[p.motifs]), battue = p.motifs === 'reguliers' ? 0.6 : 0.72, st = { coups: [], aToi: false }, minuterie = 0, G, x0, ech;
  var long = Math.max.apply(null, motif), total = motif.reduce(function (a, b) { return a + b; }, 0);
  function point(rang, i, t, gros) { var e = $('#points' + rang); if (e) e.insertAdjacentHTML('beforeend', '<circle class="point" cx="' + Math.min(G.x1 - 20, x0 + t * ech).toFixed(1) + '" cy="0" r="' + (gros ? 21 : 15) + '"/>'); }
  function modele(compte) {
    var t = 0, seq = [];
    $('#points0').innerHTML = ''; $('#points1').innerHTML = ''; st.coups = []; st.aToi = false; clearTimeout(minuterie);
    [0].concat(motif).forEach(function (e, i) {
      t += e * battue;
      var quand = t, gros = i < motif.length ? motif[i] === long : true;
      seq.push({ toc: 1, t: t, d: 0.12, qui: $('#pic'), fn: function () { point(0, i, quand / battue, gros); if (compte) annoncer(String(i + 1), true); } });
    });
    return seq;
  }
  function juger() {
    var ecarts = st.coups.slice(1).map(function (t, i) { return t - st.coups[i]; }), r = S.juger(motif, ecarts), n = motif.length + 1, k = st.coups.length;
    st.aToi = false;
    if (r.ok) { juste(); return; }
    faux({ texte: r.nombre ? 'Le pic-vert a frappé <b>' + n + ' fois</b>, et toi ' + k + ' fois. Écoute encore en comptant les coups.'
      : p.motifs === 'reguliers' ? 'Tu as frappé le bon nombre de coups ! Mais le pic-vert frappe <b>bien régulièrement</b> : toujours le même temps entre deux coups. Regarde ses points, tous à la même distance.'
      : 'Tu as frappé le bon nombre de coups ! Mais écoute bien : après un <b>gros point</b>, le pic-vert attend longtemps ; après un <b>petit point</b>, il refrappe vite.',
      demo: function () { var d = chanter(modele(true)); return d + 300; } });
  }
  var q = { cle: motif.join(), consigne: 'Écoute le pic-vert, puis frappe <b>pareil</b> sur le tambour.', dit: 'Écoute le pic-vert. Puis frappe pareil sur le tambour.', sol: { motif: motif, battue: battue },
    monter: function () {
      G = geo(); x0 = G.W * (G.p ? 0.32 : 0.36); ech = Math.min(150, (G.x1 - 40 - x0) / Math.max(total, 1.5));
      var y = G.H * 0.5, s = '';
      s += '<rect class="tronc" x="' + (G.p ? 20 : 60) + '" y="-20" width="' + (G.p ? 70 : 96) + '" height="' + (G.H + 40) + '" rx="20"/><path d="M' + (G.p ? 44 : 92) + ' 60v70M' + (G.p ? 66 : 126) + ' 240v90M' + (G.p ? 40 : 84) + ' 380v60" class="ecorce"/>';
      s += '<g id="pic" transform="translate(' + (G.p ? 150 : 222) + ' ' + (G.p ? 130 : y - 60) + ')"><g class="o"><path d="M10 30L44 96L18 78Z" fill="#3a3152" stroke="' + ENCRE + '" stroke-width="3"/><ellipse cx="8" cy="18" rx="27" ry="42" transform="rotate(14 8 18)" fill="#5fae6a" stroke="' + ENCRE + '" stroke-width="3.5"/>' +
        '<ellipse cx="2" cy="26" rx="13" ry="26" transform="rotate(14 2 26)" fill="#e9f5d0"/><circle cx="-6" cy="-32" r="23" fill="#5fae6a" stroke="' + ENCRE + '" stroke-width="3.5"/><path d="M-22-48q16-18 36 0q-8 4-12 12z" fill="#e9503f" stroke="' + ENCRE + '" stroke-width="3" stroke-linejoin="round"/>' +
        '<path d="M-27-34L-64-26L-26-20Z" fill="#ffc93c" stroke="' + ENCRE + '" stroke-width="3" stroke-linejoin="round"/><circle cx="-12" cy="-34" r="6" fill="#fff" stroke="' + ENCRE + '" stroke-width="2"/><circle cx="-13.5" cy="-34" r="2.8" fill="' + ENCRE + '"/><path d="M-14 56l-22 6M-8 62l-24 12" stroke="' + ENCRE + '" stroke-width="4" stroke-linecap="round"/></g></g>';
      s += '<g transform="translate(0 ' + (G.p ? 330 : y - 30) + ')"><line class="guide" x1="' + (x0 - 30) + '" x2="' + (G.x1 - 10) + '"/><g id="points0" class="points"></g></g>';
      s += '<g transform="translate(0 ' + (G.p ? 450 : y + 90) + ')"><line class="guide" x1="' + (x0 - 30) + '" x2="' + (G.x1 - 10) + '"/><g id="points1" class="points toi"></g></g>';
      s += '<text class="legende" x="' + (x0 - 30) + '" y="' + (G.p ? 290 : y - 72) + '">le pic-vert</text><text class="legende" x="' + (x0 - 30) + '" y="' + (G.p ? 410 : y + 48) + '">toi</text>';
      scene(s, G); outils(B_ECOUTER);
      $('#reponses').className = ''; $('#reponses').onclick = null;
      $('#reponses').innerHTML = '<button type="button" id="tambour" aria-label="Frapper sur le tambour"><svg viewBox="0 0 160 116" aria-hidden="true"><ellipse cx="80" cy="84" rx="68.5" ry="28.5" fill="' + ENCRE + '"/><ellipse cx="80" cy="76" rx="66" ry="26" fill="#c98b52" stroke="' + ENCRE + '" stroke-width="5"/><path d="M14 44v32M146 44v32" stroke="' + ENCRE + '" stroke-width="5"/><rect x="14" y="40" width="132" height="38" fill="#c98b52"/><ellipse cx="80" cy="42" rx="66" ry="26" fill="#fff1c9" stroke="' + ENCRE + '" stroke-width="5"/><ellipse class="peau" cx="80" cy="42" rx="42" ry="15" fill="#ffd98a"/></svg></button>';
      function frappe(e) {
        if (e.type === 'click' && e.detail) return;
        e.preventDefault();
        if (!st.aToi || etat.aide || performance.now() < etat.calme) return;
        // l'instant où le doigt a touché (et non celui où la page s'en occupe) : une tablette qui rame ne fausse pas le rythme de l'enfant
        var t = performance.now(), b = $('#tambour'); if (e.timeStamp > 0 && e.timeStamp <= t && t - e.timeStamp < 1500) t = e.timeStamp;
        toc(0); if (!st.coups.length) chut(); b.classList.remove('frappe'); void b.offsetWidth; b.classList.add('frappe');
        st.coups.push(t); point(1, st.coups.length - 1, (t - st.coups[0]) / 1000 / VIT / battue, false);
        annoncer('');
        clearTimeout(minuterie);
        if (st.coups.length > motif.length + 4) { juger(); return; }
        var g = etat.gen; minuterie = setTimeout(function () { if (g === etat.gen) juger(); }, T(Math.max(st.coups.length <= motif.length ? 2500 : 1500, long * battue * 2400)));   // il manque un coup : on laisse le temps d'hésiter
      }
      $('#tambour').addEventListener('pointerdown', frappe); $('#tambour').addEventListener('click', frappe);
    },
    ecouter: function () { annoncer(''); jouer(modele(false), {}, function () { st.aToi = true; aToi(true); }); },
    debut: function () { q.ecouter(); } };
  return q;
};

// do, ré, mi : trois oiseaux de couleur sur la portée
function trio(G, noms) {
  var s = portee(G, { cle: true }), l = G.x1 - G.x0;
  ['do', 'ré', 'mi'].forEach(function (id, i) {
    var n = N[id];
    s += oiseau(G.x0 + l * [0.4, 0.62, 0.84][i], yDe(G, n.pos), { s: G.g / 34, c: S.COULEURS[id], fil: n.pos === 0, supp: n.pos === -2, k: id, id: 'o-' + id, hit: G.doigt(G.g * 1.25), nom: id, nomY: -G.g * 1.15 });
  });
  scene(s, G, noms ? '' : 'sansnoms');
}
var G_TRIO = { g: 54, gp: 46, yb: 318, ybp: 380 };
function presenter(fin) {
  // aux petits, chaque oiseau est nommé à voix haute après son chant : ils ne lisent pas encore l'étiquette
  if (etat.age === 4 && !sansVoix()) {
    (function un(i) {
      if (i > 2) { annoncer(''); if (fin) fin(); return; }
      var id = ['do', 'ré', 'mi'][i]; annoncer(id, true);
      apres(chanter([{ m: N[id].midi, t: 0, d: 0.7, v: 0.8, qui: $('#o-' + id) }], { plage: [56, 68] }) + 250, function () { dire(id, function () { apres(T(250), function () { un(i + 1); }); }); });
    })(0);
    return 0;
  }
  var seq = ['do', 'ré', 'mi'].map(function (id, i) { return { m: N[id].midi, t: i * 0.85, d: 0.7, v: 0.8, qui: $('#o-' + id), fn: function () { annoncer(id, true); } }; });
  var d = chanter(seq, { plage: [56, 68] }); apres(d + 200, function () { annoncer(''); if (fin) fin(); }); return d + 200;
}
creer.noms = function () {
  var cible = tirer(['do', 'ré', 'mi']);
  var q = { cle: cible, consigne: 'Touche l’oiseau qui s’appelle <b class="nom">' + cible + '</b>.', dit: 'Touche l’oiseau qui s’appelle ' + cible + '.', sol: { k: cible },
    monter: function () {
      trio(geo(G_TRIO), false); outils(''); cartes([], function () {});
      surScene(function (k, el) {
        chut(); taire(); chanter([{ m: N[k].midi, t: 0, d: 0.7, v: 0.8, qui: el }], { plage: [56, 68] });
        if (k === cible) { el.classList.add('nomme'); juste(); return; }
        faux({ texte: 'Celui-ci s’appelle <b>' + k + '</b>. Regarde bien : <b>do</b> est tout en bas, sur son petit fil. <b>Ré</b> est juste au-dessus. <b>Mi</b> est posé sur le premier grand fil.',
          montrer: function () { $('#scene svg').classList.remove('sansnoms'); }, ranger: function () { $('#scene svg').classList.add('sansnoms'); annoncer(''); el.classList.remove('nomme'); }, demo: function () { return presenter(); } });
      });
    },
    lecon: function () { $('#scene svg').classList.remove('sansnoms'); return presenter(); },
    finLecon: function () { $('#scene svg').classList.add('sansnoms'); },
    // Sans voix pour dire le nom, les trois oiseaux se présentent (nom écrit et chant), puis le nom demandé reste affiché :
    // l'enfant le retrouve par sa forme écrite et par sa place.
    debut: function () {
      if (!sansVoix()) { etat.verrou = false; return; }
      var svg = $('#scene svg'); svg.classList.remove('sansnoms');
      presenter(function () { svg.classList.add('sansnoms'); annoncer('<b class="nom">' + cible + '</b>&nbsp;?', true); etat.verrou = false; });
    } };
  q.reprise = q.debut;
  return q;
};
creer.simon = function () {
  var n = etat.acquis >= 1 ? 3 : 2, suite = [], st = { i: 0 }, x;
  while (suite.length < n) { x = tirer(['do', 'ré', 'mi']); if (x !== suite[suite.length - 1]) suite.push(x); }
  function modele() { return suite.map(function (id, i) { return { m: N[id].midi, t: i * 0.8, d: 0.65, v: 0.8, qui: $('#o-' + id) }; }); }
  var q = { cle: suite.join(), consigne: 'Écoute la chanson, puis touche les oiseaux <b>dans le même ordre</b>.', dit: 'Écoute la chanson. Puis touche les oiseaux dans le même ordre.', sol: { suite: suite },
    monter: function () {
      trio(geo(G_TRIO), true); outils(B_ECOUTER); cartes([], function () {});
      surScene(function (k, el) {
        chut(); taire(); chanter([{ m: N[k].midi, t: 0, d: 0.55, v: 0.8, qui: el }], { plage: [56, 68] }); annoncer('');
        if (k === suite[st.i]) { st.i++; if (st.i === n) juste(); return; }
        st.i = 0;
        faux({ texte: 'La chanson était : <b>' + suite.join(', ') + '</b>. Écoute-la encore, puis recommence depuis le début.', demo: function () { return chanter(modele(), { plage: [56, 68], ruban: true }) + 200; } });
      });
    },
    ecouter: function () { st.i = 0; jouer(modele(), { plage: [56, 68] }, function () { aToi(); }); },
    debut: function () { q.ecouter(); } };
  return q;
};

/* ── 7 ans ── */
creer.portee = function () {
  var forme = tirer(['ou', 'num', 'num', 'touche', 'touche']), pos = ent(0, 8), L = S.lieu(pos), ligne = L.genre === 'ligne', coul = tirer(PLUMES), x = 0.42 + h() * 0.3, st = { pos: [null], actif: 0 }, P;
  var mot = ligne ? 'la <b>' + S.ordinal(L.n, true) + ' ligne</b>' : 'le <b>' + S.ordinal(L.n) + ' interligne</b>';
  var compte = 'On compte toujours de bas en haut : ' + [1, 2, 3, 4, 5].slice(0, L.n).join(', ') + '. ';
  function voir() { $('#scene svg').classList.add(ligne ? 'compte-l' : 'compte-i'); [].forEach.call(document.querySelectorAll(ligne ? '.nl' : '.ni'), function (e) { e.classList.toggle('vu', +e.dataset.n <= L.n); }); }
  function cacher() { $('#scene svg').classList.remove('compte-l', 'compte-i'); }
  var q = { cle: forme + pos, sol: forme === 'touche' ? { pos: [pos], min: 0 } : { carte: forme === 'ou' ? L.genre : L.n } };
  q.consigne = forme === 'ou' ? 'Cet oiseau est-il <b>sur une ligne</b> ou <b>dans un interligne</b> ?' : forme === 'num' ? (ligne ? 'Sur <b>quelle ligne</b> est posé cet oiseau ? Compte à partir du bas.' : 'Dans <b>quel interligne</b> est cet oiseau ? Compte à partir du bas.')
    : 'Pose l’oiseau ' + (ligne ? 'sur ' : 'dans ') + mot + '.';
  q.monter = function () {
    var G = geo(), s = portee(G, { numeros: true });
    if (forme === 'touche') {
      if (st.pos[0] === null) do { st.pos[0] = ent(0, 8); } while (st.pos[0] === pos);
      P = poseur(G, st, { xs: [G.x0 + (G.x1 - G.x0) * 0.5], min: 0, max: 8, c: [coul] });
      scene(s + P.svg(), G); outils(B_FLECHES); P.brancher();
      cartes(carteValider(), function (v, b) {
        var c = st.pos[0];
        if (c === pos) { marquer(b, true); juste(); return; }
        marquer(b, false);
        faux({ texte: 'Ton oiseau est ' + S.lieu(c).texte + '. ' + compte + 'Cherche ' + mot + '.', montrer: voir, ranger: cacher });
      });
      return;
    }
    scene(s + oiseau(G.x0 + (G.x1 - G.x0) * x, yDe(G, pos), { s: G.g / 40, c: coul, fil: ligne }), G); outils('');
    var liste = forme === 'ou' ? [{ v: 'ligne', html: vignette('ligne') + '<span>sur une ligne</span>' }, { v: 'interligne', html: vignette('interligne') + '<span>dans un interligne</span>' }]
      : [1, 2, 3, 4, 5].slice(0, ligne ? 5 : 4).map(function (n) { return { v: n, html: '<b>' + n + '</b><span>' + (n === 1 ? (ligne ? '1re' : '1er') : n + 'e') + '</span>', nom: S.ordinal(n, ligne) }; });
    cartes(liste, function (v, b) {
      if (String(v) === String(q.sol.carte)) { marquer(b, true); juste(); return; }
      marquer(b, false);
      if (forme === 'ou') faux({ texte: ligne ? 'Regarde : le fil passe au milieu de l’oiseau. Il est <b>sur une ligne</b>.' : 'Regarde : l’oiseau est blotti entre deux fils, aucun ne lui passe au milieu. Il est <b>dans un interligne</b>.' }, 2);
      else faux({ texte: compte + 'C’est ' + mot + '.', montrer: voir, ranger: cacher });
    }, forme === 'ou' ? 'deux' : 'petites');
  };
  return q;
};

creer.lecture = function (p) {
  var n = N[tirer(p.notes)], coul = tirer(PLUMES), x = 0.42 + h() * 0.36, L = S.lieu(n.pos);
  var autres = p.notes.map(function (id) { return N[id]; }).filter(function (a) { return a.nom !== n.nom; }).sort(function (a, b) { return Math.abs(a.pos - n.pos) - Math.abs(b.pos - n.pos); });
  var noms = [n.nom]; autres.forEach(function (a) { if (noms.length < p.choix + 1 && noms.indexOf(a.nom) < 0) noms.push(a.nom); });
  noms = [n.nom].concat(melanger(noms.slice(1)).slice(0, p.choix - 1));
  var ordre = ['do', 'ré', 'mi', 'fa', 'sol', 'la', 'si']; noms.sort(function (a, b) { return ordre.indexOf(a) - ordre.indexOf(b); });
  function chante() { taire(); chanter([{ m: n.midi, t: 0, d: 0.8, v: 0.8, qui: $('#lu') }], { plage: [58, 74] }); }
  var q = { cle: n.id, consigne: 'Quelle note chante cet oiseau ?', sol: { carte: n.nom },
    monter: function () {
      var G = geo();
      scene(portee(G, { cle: true }) + oiseau(G.x0 + (G.x1 - G.x0) * x, yDe(G, n.pos), { s: G.g / 40, c: coul, fil: L.genre === 'ligne', supp: L.genre === 'supp', id: 'lu', k: 'lu', hit: G.doigt(G.g * 1.1), nom: n.nom, nomY: n.pos > 2 ? G.g * 1.2 : -G.g * 1.2 }), G, 'sansnoms');
      outils(''); surScene(chante);
      cartes(noms.map(function (nom) { return { v: nom, html: '<b class="nom">' + nom + '</b>' }; }), function (v, b) {
        if (v === n.nom) { marquer(b, true); $('#scene svg').classList.remove('sansnoms'); chante(); juste(); return; }
        marquer(b, false);
        faux({ texte: 'Regarde où il est posé : ' + L.texte + '. ' + S.ASTUCES[n.id], demo: function () { chante(); return T(900); },
          montrer: function () { $('#scene svg').classList.add('indice'); }, ranger: function () { $('#scene svg').classList.remove('indice'); } });
      }, 'petites');
    } };
  return q;
};

creer.pose = function (p) {
  var n = N[tirer(p.notes)], coul = tirer(PLUMES), st = { pos: [null], actif: 0 }, P;
  var q = { cle: n.id, consigne: 'Pose l’oiseau sur le <b class="nom">' + n.long + '</b>, puis valide.', sol: { pos: [n.pos], min: -2 },
    monter: function () {
      var G = geo();
      if (st.pos[0] === null) do { st.pos[0] = ent(-2, 8); } while (st.pos[0] === n.pos);
      P = poseur(G, st, { xs: [G.x0 + (G.x1 - G.x0) * 0.58], min: -2, max: 8, c: [coul], quand: function (i, pos) { taire(); ton(notePos(pos).midi, 0, 0.5, 0.7); } });
      scene(portee(G, { cle: true }) + P.svg(), G); outils(B_FLECHES); P.brancher();
      cartes(carteValider(), function (v, b) {
        var c = st.pos[0];
        if (c === n.pos) { marquer(b, true); taire(); chanter([{ m: n.midi, t: 0, d: 0.8, qui: $('#pose0') }]); juste(); return; }
        marquer(b, false);
        faux({ texte: 'Ton oiseau est ' + S.lieu(c).texte + ' : là, c’est un ' + notePos(c).long + '. ' + S.ASTUCES[n.id] });
      });
    } };
  return q;
};

creer.oreille = function (p) {
  var liste = S.OREILLE[p.n], groupe = tirer(etat.acquis < 2 ? liste.slice(0, 3) : liste), notes = groupe.map(function (id) { return N[id]; }), bon = tirer(notes), PL = [58, 74];
  function pres(noms) { return notes.map(function (n, i) { return { m: n.midi, t: i * 0.85, d: 0.7, v: 0.8, qui: $('#o-' + n.id) }; }); }
  var quatre = notes.length > 3;
  function mystere(montre) { return [{ m: bon.midi, t: 0, d: 0.9, v: 0.8, qui: montre ? $('#o-' + bon.id) : $('#chanteur') }]; }
  function tout(fin) {
    taire(); etat.verrou = true; annoncer('Ils se présentent…', true);
    var d = chanter(pres(), { plage: PL });
    apres(d + T(700), function () { annoncer('Qui chante ?', true); var d2 = chanter(mystere(), { plage: PL }); apres(d2 + T(100), function () { etat.verrou = false; if (fin) fin(); }); });
  }
  var q = { cle: groupe.join() + bon.id, consigne: 'Les oiseaux se présentent, du plus grave au plus aigu. Puis l’un d’eux chante derrière le nuage : <b>lequel ?</b>', sol: { k: bon.id },
    monter: function () {
      var G = geo(), s = portee(G, { cle: true }), l = G.x1 - G.x0;
      notes.forEach(function (n, i) {
        var L = S.lieu(n.pos);
        s += oiseau(G.x0 + l * ((quatre ? 0.3 : 0.34) + (quatre ? 0.56 : 0.42) * i / (notes.length - 1)), yDe(G, n.pos), { s: G.g / 40, c: PLUMES[(i * 2 + 1) % 6], fil: L.genre === 'ligne', supp: L.genre === 'supp', k: n.id, id: 'o-' + n.id, hit: quatre && G.p ? Math.min(G.doigt(G.g * 1.1), l * 0.092) : G.doigt(G.g * 1.1), dit: n.long, nom: n.nom, nomY: n.pos > 2 ? G.g * 1.2 : -G.g * 1.2 });
      });
      s += '<g id="chanteur" transform="translate(' + (G.x1 - 110) + ' ' + (G.p ? 80 : 66) + ')"><g class="o"><circle class="onde" r="60"/><path d="M-66 34a26 26 0 0 1 4-52 40 40 0 0 1 76-8 32 32 0 0 1 58 22 20 20 0 0 1-4 38z" fill="#fff" stroke="' + ENCRE + '" stroke-width="3.5" stroke-linejoin="round"/><text class="mystere" x="2" y="8">?</text></g></g>';
      scene(s, G);
      outils(B_ECOUTER + '<button type="button" id="presentation" class="outil"><span>La présentation</span></button>');
      $('#presentation').onclick = function () { if (!occupe()) tout(); };
      cartes([], function () {});
      surScene(function (k, el) {
        if (k === bon.id) { el.classList.add('nomme'); taire(); chanter(mystere(true), { plage: PL }); juste(); return; }
        faux({ texte: 'C’était le <b>' + bon.long + '</b>, ' + S.lieu(bon.pos).texte + '. Plus un oiseau est haut sur la portée, plus son chant est aigu. Réécoute la présentation, puis le chant mystère.',
          demo: function () { var d = chanter(pres(), { plage: PL, ruban: true }); apres(d + T(700), function () { chanter(mystere(true), { plage: PL, ruban: true }); }); return d + T(1700); } }, notes.length === 2 ? 2 : 1);
      });
    },
    ecouter: function () { jouer(mystere(), { plage: PL }); },
    debut: function () { tout(); } };
  return q;
};

// le métronome compte les temps pendant qu'une figure dure
function battre(f, compte) {
  var X = F[f], n = Math.max(1, X.temps), b = 0.62, seq = [], i;
  for (i = 0; i < (compte || n); i++) (function (i) { seq.push({ tic: 1, fort: i === 0, t: i * b, d: 0.05, fn: function () { annoncer(String(i + 1), true); [].forEach.call(document.querySelectorAll('.temps'), function (e, j) { e.classList.toggle('vu', j === i); }); } }); })(i);
  if (!X.silence) { if (X.temps <= 1 && f !== 'noire') { seq.push({ m: 69, t: 0, d: b * 0.45, v: 0.8 }); if (f === 'croches') seq.push({ m: 69, t: b / 2, d: b * 0.45, v: 0.8 }); } else seq.push({ m: 69, t: 0, d: b * X.temps - 0.06, v: 0.8 }); }
  seq.push({ t: (compte || n) * b, d: 0.05 });
  return seq;
}
function grande(G, f, o) {     // une figure seule, en grand, sur la portée
  G.xa = G.x0 + 3.2 * G.g; G.xb = G.x1 - G.g;
  return portee(G, { cle: true }) + mesuresSVG(G, [[{ f: f, n: 'la' }]], { centre: true, umax: 3, valeurs: o }).svg;
}
creer.figures = function (p) {
  var sil = p.silences, forme = tirer(sil ? ['temps', 'laquelle', 'nom', 'pareil'] : ['temps', 'laquelle', 'nom', 'oreille']);
  var liste = sil ? ['soupir', 'demipause', 'pause'] : forme === 'temps' ? ['ronde', 'blanche', 'noire', 'croche', 'croches'] : forme === 'oreille' ? ['ronde', 'blanche', 'noire'] : ['ronde', 'blanche', 'noire', 'croche'];
  var f = tirer(liste), X = F[f], note = { soupir: 'noire', demipause: 'blanche', pause: 'ronde' }[f], q = { cle: forme + f };
  var aide = { texte: X.regle, demo: function () { return chanter(battre(f), { ruban: true }) + 200; }, ranger: function () { annoncer(''); } };
  if (forme === 'temps') {
    q.consigne = sil ? 'Combien de temps dure ce silence ?' : f === 'croches' ? 'Combien de temps durent ces deux croches, ensemble ?' : 'Combien de temps dure cette note ?';
    q.sol = { carte: chiffre(X.temps) };
    q.monter = function () {
      var G = geo(); scene(grande(G, f), G); outils('');
      cartes((sil ? ['1', '2', '4'] : ['½', '1', '2', '4']).map(function (c) { return { v: c, html: '<b>' + c + '</b>' + spanTemps(c), nom: c + ' temps' }; }), function (v, b) {
        if (v === q.sol.carte) { marquer(b, true); juste(); } else { marquer(b, false); faux(aide); }
      }, 'petites');
    };
  } else if (forme === 'nom') {
    q.consigne = sil ? 'Comment s’appelle ce silence ?' : 'Comment s’appelle cette note ?'; q.sol = { carte: f };
    q.monter = function () {
      var G = geo(); scene(grande(G, f), G); outils('');
      cartes(liste.map(function (c) { return { v: c, html: '<b class="nom">' + F[c].nom + '</b>' }; }), function (v, b) {
        if (v === f) { marquer(b, true); juste(); } else { marquer(b, false); faux({ texte: 'Ça, c’est ' + X.une + '. ' + X.regle, demo: aide.demo, ranger: aide.ranger }); }
      }, 'petites');
    };
  } else {
    q.consigne = forme === 'laquelle' ? 'Touche ' + (sil ? 'le silence' : 'la note') + ' qui dure <b>' + motTemps(X.temps) + '</b>.' : forme === 'pareil' ? 'Quel silence dure aussi longtemps qu’' + F[note].une + ' ?'
      : 'Écoute en comptant les 4 temps. La note chantée est-elle une <b>ronde</b>, une <b>blanche</b> ou une <b>noire</b> ?';
    q.sol = { carte: f };
    var ordre = forme === 'oreille' ? liste : melanger(liste);
    q.monter = function () {
      var G = geo(), s, i;
      if (forme === 'pareil') s = grande(G, note);
      else if (forme === 'oreille') { s = buisson(G); for (i = 0; i < 4; i++) s += '<g class="temps" transform="translate(' + (G.W / 2 + (i - 1.5) * 84) + ' ' + (G.p ? 70 : 50) + ')"><circle r="30"/><text y="2">' + (i + 1) + '</text></g>'; }
      else { G.xa = G.x0 + 3.2 * G.g; G.xb = G.x1 - G.g; s = portee(G, { cle: true }) + oiseau(G.W * 0.45, yDe(G, 8) - G.g / 2, { s: G.g / 40, c: PLUMES[1] }) + oiseau(G.W * 0.7, yDe(G, 8) - G.g / 2, { s: G.g / 40, c: PLUMES[4] }); }
      scene(s, G); outils(forme === 'oreille' ? B_ECOUTER : '');
      cartes(ordre.map(function (c) { return { v: c, html: carteFigure(c) + (forme === 'oreille' ? '<span>' + F[c].nom + '</span>' : ''), nom: forme === 'oreille' ? F[c].nom : 'figure' }; }), function (v, b) {
        if (v === f) { marquer(b, true); juste(); return; }
        marquer(b, false);
        faux({ texte: (forme === 'oreille' ? 'La note a duré <b>' + motTemps(X.temps) + '</b> : c’était une ' + X.nom + '. ' : 'Tu as touché ' + F[v].une + ' : ' + motTemps(F[v].temps) + '. ') + X.regle,
          // les cartes laissent la place à l'explication : la bonne figure se montre en grand sur la portée
          montrer: function () { var G2 = geo(); scene(grande(G2, f), G2); }, ranger: function () { annoncer(''); if (etat.q === q && !etat.fini) q.monter(); },
          demo: function () { return chanter(battre(f, forme === 'oreille' ? 4 : 0), { ruban: true }) + 200; } });
      }, 'figures');
    };
    if (forme === 'oreille') { q.ecouter = function () { jouer(battre(f, 4), {}, function () { annoncer(''); }); }; q.debut = q.ecouter; }
  }
  return q;
};

// Une portée où tiennent ces figures sans se toucher : s'il y en a beaucoup, tout est dessiné un peu plus petit.
function geoMesure(items, marge) {
  var G = geo(), tot = 0.8; items.forEach(function (it) { tot += unites(it.f); });
  var g = Math.min(G.g, (G.x1 - G.x0) / (marge + 0.8 + 1.4 * tot));
  G.yb -= 2 * (G.g - g); G.g = g; G.xa = G.x0 + marge * g; G.xb = G.x1 - 0.8 * g;
  return G;
}
function habiller(g) { return g.map(function (f) { return { f: f, n: tirer(['mi', 'fa', 'sol', 'la', 'si', 'do2']) }; }); }
function detail(g) { return g.map(function (it) { return chiffre(F[it.f || it].temps); }).join(' + '); }
// joue des figures écrites, le métronome par-dessous
function lireMesure(items, lieux, tics) {
  var b = 0.6, t = 0, seq = [], i, tot = 0;
  items.forEach(function (it, k) {
    var X = F[it.f], e = document.querySelector('#scene [data-n="' + k + '"]');
    if (it.f === 'croches') { seq.push({ m: N[it.n].midi, t: t, d: b * 0.45, qui: e }); seq.push({ m: N[it.n].midi, t: t + b / 2, d: b * 0.45, qui: e }); }
    else if (!X.silence) seq.push({ m: N[it.n].midi, t: t, d: b * X.temps - 0.05, qui: e });
    t += b * X.temps; tot += X.temps;
  });
  if (tics) for (i = 0; i < tot; i++) seq.push({ tic: 1, fort: i % 4 === 0, t: i * b, d: 0.05 });
  seq.push({ t: t, d: 0.05 });
  return seq;
}
creer.compter = function () {
  var forme = tirer(['total', 'complete']), total = forme === 'total' ? ent(2, 5) : tirer([3, 4, 4, 5]), items = habiller(S.groupe(total, h, true));
  var q = { cle: forme + items.map(function (i) { return i.f; }).join(), sol: { carte: total },
    consigne: forme === 'total' ? 'Combien de temps valent ces figures, toutes ensemble ?' : 'Voici une mesure à quatre temps. Contient-elle bien <b>4 temps</b> ?',
    monter: function (valeurs) {
      var G = geoMesure(items, forme === 'total' ? 3.4 : 5.5);
      var M = mesuresSVG(G, [items], { centre: forme === 'total', umax: 2.2, barres: forme === 'complete', fin: true, valeurs: true });
      scene(portee(G, { cle: true, chiffre: forme === 'complete' }) + M.svg, G, valeurs ? 'valeurs' : ''); outils('');
      var liste = forme === 'total' ? [2, 3, 4, 5].map(function (n) { return { v: n, html: '<b>' + n + '</b>' + spanTemps(n), nom: n + ' temps' }; })
        : [{ v: 4, html: '<b class="nom">Oui</b><span>4 temps tout juste</span>' }, { v: 3, html: '<b class="nom">Non</b><span>il manque 1 temps</span>' }, { v: 5, html: '<b class="nom">Non</b><span>1 temps de trop</span>' }];
      cartes(liste, function (v, b) {
        if (+v === total) { marquer(b, true); $('#scene svg').classList.add('valeurs'); taire(); chanter(lireMesure(items)); juste({ delai: 600 * total + 500 }); return; }
        marquer(b, false);
        faux({ texte: 'Compte figure par figure : <b>' + detail(items) + ' = ' + total + '</b> temps.' + (forme === 'total' ? '' : total === 4 ? ' La mesure est bien remplie.' : total < 4 ? ' Il manque 1 temps pour arriver à 4.' : ' C’est 1 temps de trop pour une mesure à quatre temps.'),
          montrer: function () { $('#scene svg').classList.add('valeurs'); }, ranger: function () { $('#scene svg').classList.remove('valeurs'); }, demo: function () { return chanter(lireMesure(items, null, true)) + 200; } });
      }, 'petites');
    } };
  return q;
};
creer.completer = function () {
  var c = S.completer(h), avant = habiller(c.avant), suite = habiller(c.apres), st = { mis: null };
  var q = { cle: c.avant.join() + '_' + c.apres.join() + c.bonne, sol: { carte: c.bonne }, consigne: 'Quelle figure complète cette mesure à quatre temps ?',
    monter: function () {
      var items = avant.concat([st.mis ? { f: st.mis, n: 'sol' } : { f: 'trou' }], suite), G = geoMesure(avant.concat([{ f: 'trou' }], suite), 5.5);
      scene(portee(G, { cle: true, chiffre: true }) + mesuresSVG(G, [items], { umax: 2.2, barres: true, fin: true, valeurs: true }).svg, G, st.mis ? 'valeurs' : ''); outils('');
      cartes(c.options.map(function (f) { return { v: f, html: carteFigure(f), nom: F[f].nom }; }), function (v, b) {
        if (v === c.bonne) { marquer(b, true); st.mis = v; q.monter(); etat.verrou = true; taire(); chanter(lireMesure(avant.concat([{ f: v, n: 'sol' }], suite))); juste({ delai: 2900 }); return; }
        marquer(b, false);
        faux({ texte: (c.deja ? 'Il y a déjà <b>' + detail(avant.concat(suite)) + (avant.length + suite.length > 1 ? ' = ' + c.deja : '') + ' temps</b> dans la mesure. ' : '') + 'Pour arriver à 4, il manque <b>' + c.manque + ' temps</b>. Tu as choisi ' + F[v].une + ', qui dure ' + motTemps(F[v].temps) + '.',
          montrer: function () { $('#scene svg').classList.add('valeurs'); }, ranger: function () { $('#scene svg').classList.remove('valeurs'); } });
      }, 'figures');
    } };
  return q;
};

var TOUCHES = ['do', 'ré', 'mi', 'fa', 'sol', 'la', 'si', 'do2'];
creer.clavier = function (p) {
  var m, essais = 0, liste = p.grands ? S.MELODIES9 : S.MELODIES;
  do { m = tirer(etat.acquis === 0 ? liste.slice(0, 3) : liste); } while (m.titre === etat.dernier && ++essais < 9);
  var notes = [].concat.apply([], m.mesures), st = { i: 0, erreurs: 0, rate: 0 }, lieux = [], noms = etat.acquis === 0 && !p.grands;
  function el(k) { return document.querySelector('#scene [data-n="' + k + '"]'); }
  function curseur() {
    [].forEach.call(document.querySelectorAll('#scene .note'), function (e) { var k = +e.dataset.n; e.classList.toggle('faite', k < st.i); e.classList.toggle('ici', k === st.i); });
    var c = $('#curseur'), L = lieux[st.i]; if (c) { c.style.display = L ? '' : 'none'; if (L) c.setAttribute('transform', 'translate(' + L.x + ' ' + L.sy + ')'); }
  }
  function rejouer() {
    var b = 0.42, t = 0, seq = notes.map(function (x, k) { var n = { m: N[x.n].midi, t: t, d: b * F[x.f].temps - 0.04, v: 0.8, qui: el(k) }; t += b * F[x.f].temps; return n; });
    return chanter(seq);
  }
  var q = { cle: m.titre, sol: { touches: notes.map(function (x) { return x.n; }) },
    consigne: 'Lis et joue <b>« ' + m.titre + ' »</b> : une touche pour chaque oiseau, dans l’ordre.',
    monter: function () {
      var G = geo({ g: 30, gp: 25, H: 300, Wp: 620, Hp: 520, yb: 204, ybp: 190, fixe: true }), s = '', k = 0, sys = G.p ? [m.mesures.slice(0, 2), m.mesures.slice(2)] : [m.mesures];
      lieux = [];
      sys.forEach(function (mes, j) {
        var g2 = { W: G.W, H: G.H, g: G.g, x0: G.x0, x1: G.x1, yb: G.yb + j * 250 };
        g2.xa = g2.x0 + (j ? 3.1 : 5.4) * G.g; g2.xb = g2.x1 - 0.5 * G.g;
        var M = mesuresSVG(g2, mes, { barres: true, fin: j === sys.length - 1 });
        s += portee(g2, { cle: true, chiffre: j === 0 }) + M.svg.replace(/data-n="(\d+)"/g, function (x, d) { return 'data-n="' + (+d + k) + '"'; });
        M.lieux.forEach(function (L) { L.sy = g2.yb + 2.6 * G.g; lieux.push(L); }); k += M.lieux.length;
      });
      s += '<path id="curseur" d="M0 0l-11 17h22z"/>';
      scene(s, G); outils('<p class="origine">' + m.origine + '</p>');
      var r = $('#reponses'); r.className = ''; r.onclick = null;
      r.innerHTML = '<div id="clavier" class="' + (noms ? 'noms' : '') + '">' + TOUCHES.map(function (id, i) { return '<button type="button" class="touche" data-t="' + id + '" aria-label="' + N[id].long + '"><span>' + N[id].nom + '</span></button>' + ([0, 1, 3, 4, 5].indexOf(i) >= 0 ? '<i style="left:' + ((i + 1) * 12.5) + '%"></i>' : ''); }).join('') + '</div>';
      curseur();
      function appui(e) {
        var b = e.target.closest('.touche'); if (!b || occupe()) return;
        if (e.type === 'click' && e.detail) return;     // le toucher a déjà joué la note ; le clic ne sert qu'au clavier de l'ordinateur
        e.preventDefault();
        var id = b.dataset.t, x = notes[st.i];
        taire(); ton(N[id].midi, 0, 0.5, 0.8);
        b.classList.remove('joue', 'non'); void b.offsetWidth;
        if (id === x.n) {
          b.classList.add('joue'); var e2 = el(st.i); if (e2) { e2.classList.add('chante'); setTimeout(function () { e2.classList.remove('chante'); }, 260); }
          st.i++; st.rate = 0; curseur(); annoncer('');
          if (st.i === notes.length) {
            etat.verrou = true;
            apres(T(700), function () {
              annoncer(st.erreurs <= 1 ? 'Écoute ta mélodie !' : '', true);
              var d = rejouer();
              if (st.erreurs <= 1) juste({ delai: d + 500, muet: true });
              else apres(d + 300, function () { encore({ texte: 'Tu as joué la mélodie jusqu’au bout ! Il y a eu ' + st.erreurs + ' fausses notes en chemin : rejoue-la pour la savoir sans te tromper.', ranger: function () { st.i = 0; st.erreurs = 0; st.rate = 0; noms = true; q.monter(); } }); });
            });
          }
          return;
        }
        b.classList.add('non'); st.erreurs++; st.rate++;
        if (st.rate < 2) { annoncer('Pas celle-ci. Regarde bien où l’oiseau est posé.'); return; }
        var n = N[x.n];
        encore({ texte: 'L’oiseau à jouer est ' + S.lieu(n.pos).texte + '. ' + S.ASTUCES[n.id] + ' Sa touche est allumée sur le clavier.',
          montrer: function () { var t = r.querySelector('[data-t="' + x.n + '"]'); if (t) t.classList.add('allumee'); $('#jeu').classList.add('clavier-visible'); },
          ranger: function () { $('#jeu').classList.remove('clavier-visible'); st.rate = 0; } });
      }
      r.querySelector('#clavier').addEventListener('pointerdown', appui); r.querySelector('#clavier').addEventListener('click', appui);
    } };
  return q;
};

creer.dictee = function (p) {
  var nb = p.n || 3, trois = nb === 3, niveau = etat.acquis >= 1 ? 1 : 0, ids = trois ? S.dictee(h, niveau) : S.dictee9(h), notes = ids.map(function (id) { return N[id]; }), st = { pos: ids.map(function () { return null; }), actif: 0 }, P, PL = [57, 74];
  function seq(poses, e) { return poses.map(function (pos, i) { return { m: notePos(pos).midi, t: i * 0.75, d: 0.65, v: 0.8, qui: e ? $('#pose' + i) : $('#chanteur') }; }); }
  var cible = notes.map(function (n) { return n.pos; });
  var q = { cle: ids.join(), sol: { pos: cible, min: -2 }, consigne: 'Écoute les ' + (trois ? 'trois' : 'quatre') + ' notes, puis pose ' + (trois ? 'trois' : 'quatre') + ' oiseaux. La première note est un <b class="nom">' + notes[0].nom + '</b>.',
    monter: function () {
      var G = geo({ g: 42, gp: 38, yb: 284, ybp: 350 }), l = G.x1 - G.x0;
      P = poseur(G, st, { xs: (trois ? [0.42, 0.62, 0.82] : [0.36, 0.53, 0.7, 0.87]).map(function (f) { return G.x0 + l * f; }), min: -2, max: trois ? 5 : 6, c: [PLUMES[1], PLUMES[4], PLUMES[2], PLUMES[3]], quand: function (i, pos) { taire(); ton(notePos(pos).midi, 0, 0.5, 0.7); } });
      var s = portee(G, { cle: true }) + P.svg() + '<g id="chanteur" transform="translate(' + (G.x1 - 110) + ' ' + (G.p ? 80 : 60) + ')"><g class="o"><circle class="onde" r="60"/><path d="M-66 34a26 26 0 0 1 4-52 40 40 0 0 1 76-8 32 32 0 0 1 58 22 20 20 0 0 1-4 38z" fill="#fff" stroke="' + ENCRE + '" stroke-width="3.5" stroke-linejoin="round"/><text class="mystere" x="2" y="8">?</text></g></g>';
      scene(s, G); outils(B_ECOUTER + B_FLECHES); P.brancher();
      cartes(carteValider(), function (v, b) {
        if (st.pos.indexOf(null) >= 0) { annoncer('Pose d’abord tous les oiseaux : touche la portée au-dessus de chaque numéro.'); return; }
        var fautes = ids.map(function (x, i) { return i; }).filter(function (i) { return st.pos[i] !== cible[i]; }), mien = st.pos.slice();
        if (!fautes.length) { marquer(b, true); taire(); chanter(seq(cible, true), { plage: PL }); juste({ delai: 2600 }); return; }
        marquer(b, false);
        faux({ texte: 'Écoute la dictée, puis ta réponse. ' + fautes.map(function (i) { return 'Le ' + S.ordinal(i + 1) + ' oiseau est trop ' + (st.pos[i] > cible[i] ? 'haut : son chant est trop aigu.' : 'bas : son chant est trop grave.'); }).join(' '),
          demo: function () { annoncer('La dictée', true); var d = chanter(seq(cible), { plage: PL, ruban: true }); apres(d + T(600), function () { annoncer('Ta réponse', true); chanter(seq(mien, true), { plage: PL, ruban: true }); }); return 2 * d + T(700); }, ranger: function () { annoncer(''); } });
      });
      // toucher un numéro choisit l'oiseau que déplacent les flèches
      $('#scene').onclick = function (e) { var g = e.target.closest('.rang'); if (g && !occupe()) { st.actif = [].indexOf.call(document.querySelectorAll('#scene .rang'), g); P.maj(); } };
    },
    ecouter: function () { jouer(seq(cible), { plage: PL }); },
    debut: function () { q.ecouter(); } };
  return q;
};

/* ── les questions de grands.js : un dessin (ou un buisson à écouter), des étiquettes, des sons ── */
function clavierSVG(G, d) {      // un clavier de do à do ; les touches montrées sont dorées
  var w = Math.min((G.W - 60) / 8, 100), H = Math.min(G.H - 70, w * 3), x0 = (G.W - 8 * w) / 2, y = (G.H - H) / 2 + 10, s = '', b = [0, 2, 4, 5, 7, 9, 11, 12];
  b.forEach(function (n, i) { var on = d.on.indexOf(n) >= 0; s += '<rect class="tb' + (on ? ' on' : '') + '" x="' + (x0 + i * w) + '" y="' + y + '" width="' + w + '" height="' + H + '" rx="9"/><text class="tnom" x="' + (x0 + (i + 0.5) * w) + '" y="' + (y + H - w * 0.32) + '" font-size="' + w * 0.36 + '">' + S.NOTES[i].nom + '</text>'; });
  [[1, 1], [3, 2], [6, 4], [8, 5], [10, 6]].forEach(function (n) { s += '<rect class="tn' + (d.on.indexOf(n[0]) >= 0 ? ' on' : '') + '" x="' + (x0 + (n[1] - 0.31) * w) + '" y="' + y + '" width="' + 0.62 * w + '" height="' + H * 0.6 + '" rx="7"/>'; });
  return s;
}
function dessiner(d, G) {
  var x, s, n;
  if (d.k === 'ecoute') return buisson(G);
  if (d.k === 'touches') return clavierSVG(G, d);
  if (d.k === 'note') return portee(G, { cle: d.clef }) + oiseau(G.x0 + (G.x1 - G.x0) * 0.6, yDe(G, d.pos), { s: G.g / 40, c: PLUMES[3], fil: d.pos % 2 === 0, id: 'lu', nom: d.nom, nomY: d.pos > 2 ? G.g * 1.2 : -G.g * 1.2 });
  if (d.k === 'deux') return portee(G, { cle: true }) + [d.a, d.b].map(function (id, i) { n = N[id]; return oiseau(G.x0 + (G.x1 - G.x0) * (i ? 0.78 : 0.5), yDe(G, n.pos), { s: G.g / 40, c: PLUMES[i ? 4 : 1], fil: n.pos >= 0 && n.pos % 2 === 0, supp: n.pos === -2, id: i ? 'qb' : 'qa', nom: n.nom, nomY: n.pos > 2 ? G.g * 1.2 : -G.g * 1.2 }); }).join('');
  if (d.k === 'mesure') return portee(G, { cle: true }) + mesuresSVG(G, [habiller9(d)], { centre: true, umax: 2.2, barres: true, fin: true, valeurs: true }).svg;
  if (d.k === 'armure') { s = portee(G, { cle: true }); for (x = 0; x < d.n; x++) s += alteration(d.t, G.x0 + (4.2 + x * 1.25) * G.g, yDe(G, S.G9.PLACES[d.t][x]), G.g); return s; }
  if (d.k === 'signe') {
    s = portee(G, { cle: true }); x = G.x0 + (G.x1 - G.x0) * 0.62; n = yDe(G, 4);
    if (d.t === '<' || d.t === '>') { var e = d.t === '<' ? 1 : -1; return s + '<rect class="etiqs" x="' + (x - 4.4 * G.g) + '" y="' + (n - 1.6 * G.g) + '" width="' + 8.8 * G.g + '" height="' + 3.2 * G.g + '" rx="' + 0.5 * G.g + '"/><path class="soufflet" d="M' + (x + e * 3.5 * G.g) + ' ' + (n - G.g) + 'L' + (x - e * 3.5 * G.g) + ' ' + n + 'L' + (x + e * 3.5 * G.g) + ' ' + (n + G.g) + '"/>'; }
    var L = Math.max(2.4, d.t.length * 1.05) * G.g; return s + '<rect class="etiqs" x="' + (x - L / 2 - 0.6 * G.g) + '" y="' + (n - 1.6 * G.g) + '" width="' + (L + 1.2 * G.g) + '" height="' + 3.2 * G.g + '" rx="' + 0.5 * G.g + '"/><text class="signe' + (d.t.length < 3 ? ' nuance' : '') + '" x="' + x + '" y="' + n + '" font-size="' + (d.t.length < 3 ? 2.6 : 1.75) * G.g + '">' + d.t + '</text>';
  }
  // figures : notes, points et doubles croches, avec leur valeur écrite dessous quand on aide
  s = portee(G, { cle: true }); n = d.g.length;
  d.g.forEach(function (f, i) {
    var pt = /\.$/.test(f), b = f.replace('.', ''), dbl = b === 'double', pas = Math.min(3.1 * G.g, (G.x1 - G.x0 - 4 * G.g) / n), cx = G.x0 + 3.4 * G.g + (G.x1 - G.x0 - 4 * G.g) / 2 + (i - (n - 1) / 2) * pas - 0.2 * G.g, y = yDe(G, 3), g = Math.min(G.g, pas / 2.1);
    s += noteSVG(dbl ? 'croche' : b, cx, y, g, 3, { haut: true, k: i });
    if (dbl) s += '<path class="crochet" d="M' + (cx + 0.58 * g) + ' ' + (y - 2.4 * g) + 'c' + 0.1 * g + ' ' + 0.8 * g + ' ' + 0.95 * g + ' ' + 0.85 * g + ' ' + 0.66 * g + ' ' + 1.8 * g + '" stroke-width="' + 0.2 * g + '"/>';
    if (pt) s += '<circle class="point9" cx="' + (cx + 1.3 * g) + '" cy="' + y + '" r="' + 0.2 * g + '"/>';
    s += '<g class="valeur" transform="translate(' + cx + ' ' + (G.yb + 1.3 * G.g) + ')"><circle r="' + 0.62 * G.g + '"/><text y="1" font-size="' + 0.62 * G.g + '">' + S.G9.quarts(S.G9.FIG[f][0]) + '</text></g>';
  });
  return s;
}
function habiller9(d) { return d.it = d.it || habiller(d.g); }
creer.question = function (p) {
  var d = S.QUESTIONS[p.id](h), D = d.dessin;
  function seq(montre) {
    if (D.k === 'mesure') return lireMesure(habiller9(D));
    return d.sons.map(function (x, i) { return { m: x.m, t: x.t, d: x.d, v: x.v || 0.8, qui: x.qui ? $('#q' + x.qui) : D.k === 'note' ? $('#lu') : D.k === 'figures' ? document.querySelector('#scene [data-n="' + i + '"]') : undefined }; });
  }
  function chante() { var s = seq(); return s.length ? chanter(s, d.plage ? { plage: d.plage } : {}) : 0; }
  function sourd() { if (d.ecoute && muet()) annoncer('Sans le son : ' + d.muet, true); }      // l'oreille ne peut pas répondre : on écrit ce qu'elle entendrait
  var q = { cle: d.cle, consigne: d.consigne, sol: { carte: d.bon },
    monter: function () {
      var G = D.k === 'mesure' ? geoMesure(habiller9(D), 3.4) : geo();
      scene(dessiner(D, G), G, etat.fini ? 'valeurs' : 'sansnoms'); outils(d.ecoute ? B_ECOUTER : '');
      cartes(d.options.map(function (o) { return { v: o.v, html: '<b class="nom">' + o.t + '</b>' + (o.s === 'temps' ? spanTemps(o.t) : o.s ? '<span>' + o.s + '</span>' : ''), nom: o.t + (o.s ? ', ' + o.s : '') }; }), function (v, b) {
        if (v === d.bon) { marquer(b, true); $('#scene svg').classList.remove('sansnoms'); $('#scene svg').classList.add('valeurs'); taire(); juste({ delai: Math.max(1300, chante() / VIT + 400) }); return; }
        marquer(b, false);
        faux({ texte: d.aide, montrer: function () { $('#scene svg').classList.remove('sansnoms'); $('#scene svg').classList.add('valeurs'); }, ranger: function () { $('#scene svg').classList.add('sansnoms'); $('#scene svg').classList.remove('valeurs'); },
          demo: d.sons.length || D.k === 'mesure' ? function () { return chante() + 200; } : null }, d.cout);
      }, d.options.length < 3 || d.large ? 'mots9' : 'petites mots9');
    } };
  if (d.ecoute) { q.ecouter = function () { jouer(seq(), { plage: d.plage }, sourd); }; q.debut = q.ecouter; }
  return q;
};

/* ───────────── le moteur d'une étape : questions, réussites, aide ───────────── */
function dessinerProgres(effet, avant) {
  var e = etape(), s = '', i, P = $('#progres');
  if (P.children.length !== e.but) {
    for (i = 0; i < e.but; i++) s += '<li><svg viewBox="-46 -34 92 68" aria-hidden="true">' + oiseau(0, 0, { c: ARC[i % 8] }) + '</svg></li>';
    P.innerHTML = s;
  }
  for (i = 0; i < e.but; i++) P.children[i].className = (i < etat.acquis ? 'fait' : '') + (effet === 'pop' && i === etat.acquis - 1 ? ' pop' : '') + (effet === 'part' && i >= etat.acquis && i < avant ? ' part' : '');
  P.setAttribute('aria-label', etat.acquis + ' réussites sur ' + e.but);
}
function nouvelle(avecLecon) {
  etat.gen++; taire(); chut(); fermerAide(true);
  var e = etape(), q, n = 0;
  do { q = creer[e.type](e.p || {}); } while (q.cle === etat.dernier && ++n < 12);
  etat.dernier = q.cle; etat.q = q; etat.premier = true; etat.verrou = true; etat.fini = false;
  $('#ruban').hidden = true; annoncer('');
  $('#consigne').innerHTML = typo(q.consigne); voirSoleil();
  $('#jeu').dataset.type = e.type;
  q.monter(); brancherEcouter();
  if (avecLecon) {
    ouvrirAide({ texte: e.lecon, lecon: true, demo: q.lecon || null, ranger: function () { if (q.finLecon) q.finLecon(); lancer(q); } });
  } else lancer(q);
}
// aux petits on dit la consigne ; fn vient quand elle est dite (tout de suite s'il n'y a pas de voix)
function consigneDite(q, fn) { if (etat.age === 4) dire(q.dit || q.consigne, fn); else fn(); }
function lancer(q) {
  souffler();
  if (q.debut) { etat.verrou = true; consigneDite(q, function () { apres(T(350), function () { q.debut(); }); }); } else { etat.verrou = false; consigneDite(q, function () {}); }
}
function brancherEcouter() { var b = $('#ecouter'); if (b) b.onclick = function () { if (!occupe() && etat.q && etat.q.ecouter) etat.q.ecouter(); }; }
function remonter() { if (etat.q) { etat.q.monter(); brancherEcouter(); if (etat.aide && etat.aide.montrer) etat.aide.montrer(); if (etat.q.remonte) etat.q.remonte(); } }
function juste(o) {
  o = o || {};
  if (etat.fini) return;
  etat.fini = true; etat.verrou = true;
  if (!o.muet) son.juste();
  if (etat.premier) { juge(true); etat.acquis++; dessinerProgres('pop'); feter(10); }
  else annoncer('Oui, c’est ça !');
  var g = etat.acquis >= etape().but, suite = function () { if (g) reussir(); else nouvelle(); };
  if (etat.age === 4 && !etat.premier) apres(T(900), function () { dire('Oui, c’est ça !', function () { apres(T(400), suite); }); });
  else apres(T(o.delai || 1300), suite);
}
// Une erreur : pas de punition, une aide qui explique et fait réentendre. Un oiseau s'envole du fil des réussites et reviendra
// (deux quand il n'y avait que deux réponses possibles : au hasard, on n'arrive pas au bout).
function faux(aide, cout) {
  son.oups(); if (etat.premier) juge(false);
  var avant = etat.acquis;
  etat.acquis = Math.max(0, avant - (cout || 1));
  if (avant > etat.acquis) dessinerProgres('part', avant);
  etat.premier = false;
  ouvrirAide(aide, true);
}
function encore(aide) { ouvrirAide(aide); }
// ce que la voix dit d'une aide : le texte, puis le bouton à toucher (les petits ne lisent pas son nom)
function ditAide(a) { return a.texte + ' ' + (etat.age !== 4 ? '' : a.lecon ? 'Touche le bouton vert : c’est parti !' : 'Ensuite, touche le bouton vert.'); }
function ouvrirAide(a, erreur) {
  etat.aide = a; etat.verrou = true;
  $('#jeu').classList.add('en-aide'); $('#jeu').classList.toggle('en-lecon', !!a.lecon);
  $('#aideTexte').innerHTML = typo(a.texte);
  $('#aideOk').lastElementChild.textContent = a.lecon ? 'C’est parti !' : 'J’ai compris';
  $('#aideEcouter').hidden = !a.demo;
  $('#aide').hidden = false; voirSoleil();
  if (a.montrer) a.montrer();
  var demo = function () { if (a.demo) apres(T(a.lecon ? 500 : 900), function () { if (etat.aide === a) a.demo(); }); };
  // après une erreur, la voix attend que la note touchée et le « oups » soient finis
  if (etat.age !== 4) demo(); else if (erreur) apres(T(800), function () { dire(ditAide(a), demo); }); else dire(ditAide(a), demo);
}
function fermerAide(sansSuite) {
  var a = etat.aide;
  $('#aide').hidden = true; $('#jeu').classList.remove('en-aide', 'en-lecon'); voirSoleil();
  if (!a) return;
  etat.aide = null; etat.verrou = false; taire(); chut(); $('#ruban').hidden = true; annoncer('');
  if (sansSuite) return;
  souffler();
  etat.gen++;                                           // la démonstration en cours s'arrête là
  [].forEach.call(document.querySelectorAll('#scene .chante'), function (e) { e.classList.remove('chante'); });
  if (a.ranger) a.ranger();
  if (a.lecon || !etat.q || etat.fini) return;
  // on repose la question : la consigne est redite aux petits, et ce qui s'écoute est rejoué
  var q = etat.q;
  reposer(q, consigneDite);
}
function reposer(q, parler) {
  var fn = q.reprise || q.ecouter;
  if (fn) { etat.verrou = true; parler(q, function () { apres(T(350), function () { if (!etat.aide) fn(); }); }); }
  else parler(q, function () {});
}
// Le bouton « Écouter la consigne » : ce qui jouait s'arrête, la voix parle seule, puis ce qui s'écoute est rejoué.
function redire() {
  if (!$('#bravo').hidden) { dire(ditBravo()); return; }
  if (etat.ecran === 'carte') { dire(carteDit()); return; }
  if (etat.ecran !== 'jeu' || !etat.q || etat.fini) return;
  clearTimeout(dire.tard); if (enCours) enCours.oublier();
  var a = etat.aide;
  if (a || etat.q.reprise || etat.q.ecouter) {
    etat.gen++; taire(); $('#ruban').hidden = true;
    [].forEach.call(document.querySelectorAll('#scene .chante'), function (e) { e.classList.remove('chante'); });
  }
  if (a) { if (a.montrer) a.montrer(); dire(ditAide(a), function () { if (a.demo) apres(T(500), function () { if (etat.aide === a) a.demo(); }); }); return; }
  reposer(etat.q, function (q, fn) { dire(q.dit || q.consigne, fn); });
}
function carteDit() {
  var n = etapes().filter(function (x) { return mem.fait[etat.age][x.id]; }).length;
  return !n ? 'Touche l’oiseau sur fond jaune pour commencer.' : n === etapes().length ? 'Tu as réussi toutes les étapes ! Touche un oiseau pour rejouer.' : 'Touche l’oiseau sur fond jaune pour continuer, ou un oiseau qui a son étoile pour rejouer.';
}
function ditBravo() { return 'Bravo ! ' + $('#bravoTexte').textContent + ($('#paquet').hidden ? '' : ' Pour l’ouvrir, touche le bouton du paquet.') + ' ' + ($('#suivante').hidden ? 'Touche le bouton pour revoir toutes les étapes.' : 'Touche le bouton vert pour continuer.'); }
function reussir() {
  var e = etape(), age = etat.age, dernier = etat.i === etapes().length - 1, adresse = '';
  etat.gen++; taire(); chut();
  mem.fait[age][e.id] = 1; noter();
  try { if (window.Paquet && Paquet.donner) adresse = Paquet.donner(age === 4 ? '4' : '7', 'oiseaux-fil-' + age + '-' + e.id) || ''; } catch (er) { adresse = ''; }
  var tous = etapes().every(function (x) { return mem.fait[age][x.id]; });
  $('#bravoSur').textContent = typo('Étape ' + (etat.i + 1) + ' réussie !');
  $('#bravoTitre').textContent = typo(e.titre);
  $('#bravoTexte').textContent = typo((dernier ? (tous ? 'Tu as réussi toutes les étapes : ' + (age === 4 ? 'tu as une oreille musicale !' : 'tu sais lire la musique !') : 'C’était la dernière étape. Il t’en reste à réussir sur le chemin.')
    : 'Tous les oiseaux sont revenus sur le fil. La suite t’attend : « ' + etapes()[etat.i + 1].titre + ' ».') + (adresse ? ' Tu gagnes un paquet de cartes !' : ''));
  $('#suivante').hidden = dernier;
  var p = $('#paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
  $('#bravoChoeur').innerHTML = [0, 1, 2, 3, 4].map(function (i) { return '<svg class="choriste chante c' + i + '" viewBox="-46 -40 92 76">' + oiseau(0, 0, { c: ARC[i + (age === 4 ? 0 : 2)], cls: 'fixe' }) + '</svg>'; }).join('');
  $('#bravo').hidden = false;
  son.fanfare(); feter(34);
  $('#bravoEcouter').hidden = age !== 4 || sansVoix();
  if (age === 4) dire.tard = setTimeout(function () { dire(ditBravo()); }, T(1300));   // après la fanfare
  ($('#suivante').hidden ? $('#versCarte') : $('#suivante')).focus();
}

/* ───────────── les écrans ───────────── */
function montrer(ecran) {
  etat.gen++; taire(); chut(); fermerAide(true);
  etat.ecran = ecran; document.body.dataset.ecran = ecran; voirSoleil();
  ['accueil', 'carte', 'jeu'].forEach(function (e) { $('#' + e).hidden = e !== ecran; });
  $('#bravo').hidden = true;
  $('#maison').hidden = ecran === 'accueil';
  $('#maison').setAttribute('aria-label', ecran === 'jeu' ? 'Revenir aux étapes' : 'Revenir à l’accueil');
  $('#progres').hidden = ecran !== 'jeu'; $('#redire').hidden = !(ecran === 'jeu' || ecran === 'carte' && etat.age === 4);
  if (ecran !== 'jeu') { etat.q = null; $('#scene').innerHTML = ''; }
  vie();
}
function heros() {
  var c = $('#heros'), cw = c.clientWidth || 600, ch = c.clientHeight || 300;
  var p = Math.min(cw / 620, ch / 430) > Math.min(cw / 1000, ch / 400), G = { W: p ? 620 : 1000, H: p ? 430 : 400, g: p ? 36 : 40, x0: 30, yb: p ? 290 : 270 };
  G.x1 = G.W - 30;
  var s = portee(G, { cle: true }), l = G.x1 - G.x0, b = '', px = Math.min(cw / G.W, ch / G.H), e = G.g / 40, t = Math.max(92 * e, 46 / px);
  S.NOTES.slice(0, 8).forEach(function (n, i) {
    var L = S.lieu(n.pos), x = G.x0 + l * (0.24 + i * 0.094), y = yDe(G, n.pos);
    if (L.genre === 'supp') s += '<line class="fil" x1="' + (x - 42 * e) + '" x2="' + (x + 42 * e) + '" y1="' + y + '" y2="' + y + '"/>';
    b += '<button type="button" class="hb b' + (i % 4) + '" data-k="' + n.id + '" aria-label="' + n.long + '" style="left:' + ((x - t / 2) / G.W * 100).toFixed(2) + '%;top:' + ((y - t / 2) / G.H * 100).toFixed(2) + '%;width:' + (t / G.W * 100).toFixed(2) + '%">' +
      '<svg viewBox="' + [-t / e / 2, -t / e / 2, t / e, t / e].join(' ') + '" aria-hidden="true">' + oiseau(0, 0, { c: ARC[i], fil: L.genre === 'ligne', cls: 'fixe' }) + '</svg></button>';
  });
  c.innerHTML = '<div class="plan" style="width:' + Math.floor(G.W * px) + 'px;height:' + Math.floor(G.H * px) + 'px"><svg viewBox="0 0 ' + G.W + ' ' + G.H + '" aria-hidden="true">' + s + '</svg>' + b + '</div>';
}
// le chemin : les cartes des étapes remplissent l'écran (colonnes et hauteur selon la place), sans jamais devenir minuscules
function taillerChemin() {
  var L = $('#etapes'), n = etapes().length, w = L.clientWidth, hh = L.clientHeight - 42, bas = window.innerHeight <= 520;
  // écran bas (téléphone couché) : tout tient en deux rangs, sans défiler ; tablette debout : trois colonnes qui remplissent la hauteur
  var cols = bas ? Math.ceil(n / 2) : w >= 980 ? 5 : w >= 620 ? (hh > w * 1.1 ? 3 : 4) : w >= 440 ? 3 : 2, ecart = bas ? 8 : borne(w * 0.016, 10, 18), mini = bas ? 96 : 128, rangs;
  while (cols < 5 && w / (cols + 1) >= 108 && Math.ceil(n / cols) * (mini + ecart) - ecart > hh) cols++;      // plutôt une colonne de plus qu'un chemin qui défile
  rangs = Math.ceil(n / cols);
  L.classList.toggle('serre', w / cols < 135);
  L.style.setProperty('--cols', cols); L.style.setProperty('--ecart', ecart.toFixed(0) + 'px');
  L.style.setProperty('--haut', Math.round(borne((hh - (rangs - 1) * ecart) / rangs, mini, 290)) + 'px');
}
function carte() {
  montrer('carte'); majSeries(); document.body.dataset.serie = etat.age;
  var suite = propose();
  var age = etat.age, e = etapes(), fait = e.filter(function (x) { return mem.fait[age][x.id]; }).length;
  $('#carteTitre').innerHTML = '<span>' + NOMS[age] + '</span> ' + (fait === e.length ? 'Toutes les étapes sont réussies !' : fait ? fait + ' étape' + (fait > 1 ? 's' : '') + ' sur ' + e.length : 'Choisis une étape');
  $('#etapes').innerHTML = e.map(function (x, i) {
    var ok = !!mem.fait[age][x.id], libre = ouverte(i);
    return '<li><button type="button" class="etape' + (ok ? ' faite' : '') + (libre ? '' : ' fermee') + (i === suite ? ' prochaine' : '') + '" data-i="' + i + '"' + (libre ? '' : ' disabled') + ' aria-label="Étape ' + (i + 1) + ' : ' + x.titre + (ok ? ', réussie' : libre ? '' : ', pas encore ouverte') + '">' +
      '<svg viewBox="-46 -40 92 76" aria-hidden="true">' + (libre ? oiseau(0, 0, { c: ARC[i % 7], cls: ok ? 'chante fixe' : '' }) : '<ellipse rx="26" ry="20" fill="#e6dcc8" stroke="' + ENCRE + '" stroke-width="3.2" stroke-dasharray="6 6"/>') + '</svg>' +
      '<b>' + (i + 1) + '</b><span>' + x.titre + '</span>' + (ok ? '<i class="etoile" aria-hidden="true"><svg viewBox="0 0 24 24"><path d="M12 2.5l2.9 6.2 6.6.8-4.9 4.6 1.3 6.6-5.9-3.3-5.9 3.3 1.3-6.6L2.5 9.5l6.6-.8z"/></svg></i>' : '') + '</button></li>';
  }).join('');
  soigner($('#etapes')); soigner($('#carteTitre')); taillerChemin();
  var p = $('#etapes .prochaine'); if (p && p.scrollIntoView) p.scrollIntoView({ block: 'nearest' });
  if (age === 4) dire(carteDit());
}
function ouvrirEtape(i) {
  etat.i = i; etat.acquis = 0; etat.dernier = ''; etat.serie = [];
  montrer('jeu'); dessinerProgres();
  nouvelle(true);
}

$('.ages').addEventListener('click', function (e) {
  var b = e.target.closest('.age'); if (!b) return;
  etat.age = choisirPorte(+b.dataset.age); audio(); choisirVoix(); son.clic(); souffler(); carte();
});
[['#plusFacile', -1], ['#plusDifficile', 1]].forEach(function (x) { $(x[0]).addEventListener('click', function () { var s = SERIES[SERIES.indexOf(etat.age) + x[1]]; if (!s || performance.now() < etat.calme) return; etat.age = s; son.clic(); souffler(); carte(); }); });
$('#heros').addEventListener('click', function (e) { var o = e.target.closest('[data-k]'); if (!o) return; taire(); ton(N[o.dataset.k].midi, 0, 0.6, 0.8); o.classList.remove('chante'); void o.offsetWidth; o.classList.add('chante'); clearTimeout(o.m); o.m = setTimeout(function () { o.classList.remove('chante'); }, 600); });
$('#etapes').addEventListener('click', function (e) { var b = e.target.closest('.etape'); if (!b || b.disabled || etat.ecran !== 'carte' || performance.now() < etat.calme) return; audio(); son.clic(); ouvrirEtape(+b.dataset.i); });
$('#maison').addEventListener('click', function () { if (performance.now() < etat.calme) return; souffler(); son.clic(); if (etat.ecran === 'jeu') carte(); else { montrer('accueil'); heros(); } });
$('#redire').addEventListener('click', redire); $('#bravoEcouter').addEventListener('click', redire);
$('#aideOk').addEventListener('click', function () { if (!etat.aide) return; son.clic(); fermerAide(); });
$('#aideEcouter').addEventListener('click', function () { var a = etat.aide; if (!a || !a.demo) return; etat.gen++; taire(); chut(); $('#ruban').hidden = true; if (a.montrer) a.montrer(); a.demo(); });
$('#suivante').addEventListener('click', function () { if ($('#bravo').hidden || etat.i + 1 >= etapes().length) return; son.clic(); ouvrirEtape(etat.i + 1); });
$('#versCarte').addEventListener('click', function () { if ($('#bravo').hidden) return; son.clic(); souffler(); carte(); });
function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', String(!mem.son)); b.setAttribute('aria-label', mem.son ? 'Couper le son' : 'Remettre le son'); document.body.classList.toggle('muet', !mem.son); }
$('#son').addEventListener('click', function () {
  mem.son = !mem.son; noter(); majSon();
  if (!mem.son) { taire(); chut(); if (etat.ecran === 'jeu') annoncer('Son coupé : le son se montre en images.'); } else { audio(); son.clic(); }
});
if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
// Quand le cadre change de forme (écran tourné, fenêtre redimensionnée, panneau d'aide qui s'ouvre ou se ferme), la scène est
// redessinée à la bonne taille : elle remplit toujours la place qu'elle a.
// Le soleil du décor s'efface quand un texte passerait devant lui (consigne longue, titre, aide) : jamais l'un sur l'autre.
function soleil() {
  var s = $('.soleil'); if (!s) return;
  var r = s.getBoundingClientRect(), pris = false;
  [].forEach.call(document.querySelectorAll('#consigne, #aide, #annonce, #carteTitre, #etapes, .titre .sur, h1, .histoire, .ages, #heros .hb, #ruban'), function (e) {
    if (pris || e.hidden || !e.offsetParent && getComputedStyle(e).position !== 'fixed') return;
    var b = e.getBoundingClientRect(); if (!b.width || !b.height) return;
    if (e.id === 'etapes') b = { left: b.left, right: b.right, top: b.top, bottom: Math.min(b.bottom, b.top + e.scrollHeight) };
    pris = b.left < r.right + 6 && b.right > r.left - 6 && b.top < r.bottom + 6 && b.bottom > r.top - 6;
  });
  s.classList.toggle('efface', pris);
}
var mSoleil = 0;
function voirSoleil() { clearTimeout(mSoleil); mSoleil = setTimeout(soleil, 60); }
function ajuster() {
  voirSoleil();
  if (etat.ecran === 'accueil') heros();
  else if (etat.ecran === 'carte') taillerChemin();
  else if (etat.ecran === 'jeu' && etat.q) { var f = gabarit(etat.formeO); if (f.W + '/' + f.H + '/' + Math.round(f.px * 8) !== etat.forme) remonter(); }
}
var mResize = 0;
window.addEventListener('resize', function () { clearTimeout(mResize); mResize = setTimeout(ajuster, 160); });
if (window.ResizeObserver) new ResizeObserver(function () { if (etat.ecran === 'jeu') requestAnimationFrame(ajuster); }).observe($('#cadre'));
// Onglet caché : plus un son, le moteur audio s'endort ; au retour il se réveille (au premier toucher s'il le faut).
document.addEventListener('visibilitychange', function () {
  if (document.hidden) { taire(); chut(); if (ac && ac.state === 'running') { try { ac.suspend(); } catch (e) { /* rien */ } } }
  else if (ac && mem.son) { try { ac.resume(); } catch (e) { /* rien */ } }
  vie();
});
document.addEventListener('pointerdown', function () { if (ac && mem.son && ac.state !== 'running' && !document.hidden) { try { ac.resume(); } catch (e) { /* rien */ } } }, true);
// le clin d'œil de l'oiseau caché : une petite minuterie, seulement pendant le jeu et quand l'onglet est visible
var mClin = 0;
function vie() {
  var faut = etat.ecran === 'jeu' && !document.hidden && !CALME.matches;
  if (faut && !mClin) mClin = setInterval(function () { var y = document.querySelector('#scene .yeux'); if (!y) return; y.classList.add('clin'); setTimeout(function () { y.classList.remove('clin'); }, 170); }, 4300);
  else if (!faut && mClin) { clearInterval(mClin); mClin = 0; }
}
soigner(document.body); majVoix();
$('#prof').innerHTML = '<svg viewBox="-46 -40 92 76">' + oiseau(0, 0, { c: '#fff1c9', couronne: true }) + '</svg>';
majSon(); heros();
})();
