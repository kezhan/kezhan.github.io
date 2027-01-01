// Le labo des couleurs : le jeu. Le modèle des couleurs est dans couleurs.js, les défis dans defis.js.
(function () {
'use strict';
var C = window.Couleurs, D = window.Defis, G = D.G, JR = window.Joueurs;
window.Cahier.habiller(document.body, (JR && JR.possible && JR.actif() || {}).age || 8, 'F', 'arts');      // the common style: letters, sizes and inks follow the age
var $ = function (s) { return document.querySelector(s); };
var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
var ENCRE = '#1d2b4f', NEUTRE = [233, 226, 212];
var PC = {}; C.ORDRE.forEach(function (k) { PC[k] = C.peinture(function () { var r = {}; r[k] = 1; return r; }()); });
var LUM = [{ k: 'r', nom: 'rouge', c: [255, 40, 40], x: 0.2, motif: 'pois' }, { k: 'v', nom: 'vert', c: [40, 230, 60], x: 0.5, motif: 'damier' }, { k: 'b', nom: 'bleu', c: [50, 90, 255], x: 0.8, motif: 'vagues' }];

function total(r) { var t = 0; for (var k in r) t += r[k] || 0; return t; }
function copie(r) { var o = {}; for (var k in r) if (r[k]) o[k] = r[k]; return o; }
function borne(v, a, b) { return Math.max(a, Math.min(b, v)); }
function melRVB(a, b, t) { return [Math.round(a[0] + (b[0] - a[0]) * t), Math.round(a[1] + (b[1] - a[1]) * t), Math.round(a[2] + (b[2] - a[2]) * t)]; }
function rgba(c, a) { return 'rgba(' + c[0] + ',' + c[1] + ',' + c[2] + ',' + a + ')'; }
function du(nom) { return (/^[aeiouh]/.test(nom) ? 'de l’' : 'du ') + nom; }
function le(nom) { return (/^(<b>)?[aeiouh]/.test(nom) ? 'l’' : 'le ') + nom; }
function enListe(t) { return t.length < 2 ? t.join('') : t.slice(0, -1).join(', ') + ' et ' + t[t.length - 1]; }
function gouttesDe(n, p) { return n + (n > 1 ? ' gouttes de ' : ' goutte de ') + p; }
// typographie française : une espace insécable avant ! ? : ; et à l'intérieur des guillemets (jamais de « ! » seul en début de ligne)
function fr(t) { return String(t).replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
function feminin(nom) { return ({ vert: 'verte', bleu: 'bleue', noir: 'noire', blanc: 'blanche' })[nom] || nom; }
// un tirage au sort qui se rejoue à l'identique à partir de sa graine (l'ordre des défis d'une série ne change pas en cours de route)
function hasard(graine) { var a = graine >>> 0; return function () { a = (a + 0x6D2B79F5) >>> 0; var t = Math.imul(a ^ (a >>> 15), 1 | a); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; }
function battre(t, alea) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor((alea || Math.random)() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }

/* ───────────── ce qui est gardé dans le navigateur (rien ne sort de l'appareil) ───────────── */
// tour : combien de séries finies à chaque âge (absent des anciennes sauvegardes : 0). Il sert de graine pour varier la série suivante.
var CLE = 'labo-couleurs', mem = { son: true, ou: { 4: 0, 7: 0, 9: 0 }, palette: [], tour: { 4: 0, 7: 0, 9: 0 } }, dessins = [];
function entier(v, max) { v = Math.floor(+v); return v > 0 ? Math.min(v, max) : 0; }
// une recette relue dans la mémoire : seulement des pigments connus et des nombres de gouttes raisonnables
function recetteSure(r) {
  var o = {}, n = 0; if (!r || typeof r !== 'object') return null;
  C.ORDRE.forEach(function (k) { var v = entier(r[k], 99); if (v) { o[k] = v; n++; } });
  return n ? o : null;
}
try {
  var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
  if (lu && typeof lu === 'object') {
    if (lu.son === false) mem.son = false;
    if (lu.ou && typeof lu.ou === 'object') mem.ou = { 4: entier(lu.ou[4], D[4].length), 7: entier(lu.ou[7], D[7].length), 9: entier(lu.ou[9], D[9].length) };
    if (lu.tour && typeof lu.tour === 'object') mem.tour = { 4: entier(lu.tour[4], 1e6), 7: entier(lu.tour[7], 1e6), 9: entier(lu.tour[9], 1e6) };
    if (Array.isArray(lu.palette)) mem.palette = lu.palette.map(recetteSure).filter(Boolean).slice(-30);
  }
} catch (e) { /* navigation privée ou sauvegarde abîmée : on joue sans mémoire */ }
try {
  var ld = JSON.parse(localStorage.getItem(CLE + '-dessins') || '[]');
  if (Array.isArray(ld)) dessins = ld.filter(function (d) { return d && typeof d.d === 'string' && /^data:image\//.test(d.d); }).slice(0, 12);
} catch (e) { /* pas de galerie */ }
function noter() { try { localStorage.setItem(CLE, JSON.stringify(mem)); } catch (e) { /* tant pis */ } }
function noterDessins() { try { localStorage.setItem(CLE + '-dessins', JSON.stringify(dessins)); return true; } catch (e) { return false; } }

// la série suit le niveau de l'enfant (Joueurs) : la porte difficile ouvre la série 9 quand la série d'avant est finie ou bien au-dessous de son niveau
function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
function cran() { return joueur() ? JR.difficulte() : 0; }
function finie(a) { return mem.tour[a] > 0; }
function entamee(a) { return finie(a) || mem.ou[a] > 0; }
function serieDe(p) { return p === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && entamee(9)) ? 9 : p; }
function couleurDe(d) { return d.genre ? G.couleur(d) : d.lumiere ? C.lumiere(d.lumiere) : C.peinture(d.cible); }

/* ───────────── sons (Web Audio) et voix ───────────── */
var ac = null, voix = null;
function audio() {
  if (!mem.son) return null;
  try { if (!ac) ac = new (window.AudioContext || window.webkitAudioContext)(); if (ac.state === 'suspended') ac.resume(); } catch (e) { ac = null; }
  return ac;
}
function note(f, quand, duree, type, vol, glisse) {
  var a = audio(); if (!a) return;
  var o = a.createOscillator(), g = a.createGain(), t = a.currentTime + (quand || 0);
  o.type = type || 'sine'; o.frequency.setValueAtTime(f, t);
  if (glisse) o.frequency.exponentialRampToValueAtTime(glisse, t + duree);
  g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.2, t + 0.015); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
  o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.05);
}
var son = {
  clic: function () { note(520, 0, 0.07, 'triangle', 0.12); },
  ploc: function (i) { note(760 + 90 * (i || 0), 0, 0.16, 'sine', 0.26, 240); note(1400, 0.05, 0.08, 'sine', 0.06, 900); },
  glou: function () { for (var i = 0; i < 6; i++) note(260 + Math.random() * 260, i * 0.11, 0.12, 'sine', 0.1, 180 + Math.random() * 200); },
  vide: function () { note(420, 0, 0.5, 'sine', 0.12, 110); },
  oups: function () { note(392, 0, 0.18, 'triangle', 0.14); note(330, 0.16, 0.26, 'triangle', 0.14); },
  bravo: function () { [523, 659, 784, 1047, 1319].forEach(function (f, i) { note(f, i * 0.09, 0.32, 'triangle', 0.18); }); note(2093, 0.5, 0.5, 'sine', 0.07); },
  lampe: function (i, n) { note([330, 415, 494][i] * (n ? 1 : 0.5), 0, 0.22, 'sine', 0.16); },
  fanfare: function () { [523, 523, 659, 784, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.14, 0.3, 'triangle', 0.18); }); }
};
function choisirVoix() {
  if (!PARLE) return;
  var v = []; try { v = speechSynthesis.getVoices() || []; } catch (e) { /* pas de voix */ }
  v = v.filter(function (x) { return /^fr/i.test(x.lang); });
  voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
}
var PARLE = !!(window.speechSynthesis && window.SpeechSynthesisUtterance);
// « suite » : la phrase attend la fin de celle qui est en train d'être dite, au lieu de la couper
function dire(txt, suite) {
  if (!mem.son || !PARLE) return;
  try {
    if (!suite) speechSynthesis.cancel();
    var net = String(txt).replace(/<[^>]+>/g, '').replace(/\u00a0/g, ' '), dit = net.replace(/ − /g, ' moins ').replace(/ \+ /g, ' plus '), u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(net, dit) : dit);      // Langues.dit : la voix d’une autre langue retrouve la phrase écrite
    u.lang = 'fr-FR'; u.rate = 0.92; u.pitch = 1.08; if (voix) u.voice = voix;
    speechSynthesis.speak(u);
  } catch (e) { /* pas de voix : les images et le texte suffisent */ }
}

/* ───────────── dessins : Léon, les objets, les pots ───────────── */
var TRONC = 'M84 166C72 108 124 62 186 78C198 50 238 40 260 62C284 64 302 88 296 112C292 134 268 144 246 140C222 170 150 184 84 166Z';
var QUEUE = 'M98 166C46 172 16 134 42 104C64 80 102 96 94 124C89 140 66 138 66 122';
// Deux dessins superposés : la branche, puis Léon. Quand il saute de joie ou fait non, c'est son dessin entier qui bouge
// (un simple déplacement, que le navigateur anime sans rien redessiner) et la branche reste en place.
function leon(cadrage) {
  var debut = '" viewBox="0 0 320 230" aria-hidden="true"' + (cadrage ? ' preserveAspectRatio="' + cadrage + '"' : '') + '>';
  return '<svg class="leon branche' + debut +
    '<path d="M6 200Q160 180 314 202" fill="none" stroke="#7a4a2b" stroke-width="15" stroke-linecap="round"/>' +
    '<path d="M6 200Q160 180 314 202" fill="none" stroke="#a8683d" stroke-width="6" stroke-linecap="round" stroke-dasharray="26 18"/>' +
    '</svg><svg class="leon moi' + debut +
    '<g class="corps">' +
    '<path d="' + QUEUE + '" fill="none" stroke="' + ENCRE + '" stroke-width="27" stroke-linecap="round"/>' +
    '<path class="p t" d="' + QUEUE + '" fill="none" stroke-width="17" stroke-linecap="round"/>' +
    '<path d="M130 160L120 194M200 158L208 194" fill="none" stroke="' + ENCRE + '" stroke-width="22" stroke-linecap="round"/>' +
    '<path class="p t" d="M130 160L120 194M200 158L208 194" fill="none" stroke-width="12" stroke-linecap="round"/>' +
    '<path class="p f" d="' + TRONC + '" stroke="' + ENCRE + '" stroke-width="5" stroke-linejoin="round"/>' +
    '<path d="M118 100Q132 134 116 168M150 82Q166 126 150 174M184 80Q198 124 186 168" fill="none" stroke="rgba(43,33,64,.16)" stroke-width="11" stroke-linecap="round"/>' +
    '<path d="M92 156C130 172 206 170 244 136" fill="none" stroke="rgba(255,255,255,.35)" stroke-width="9" stroke-linecap="round"/>' +
    '<path d="M150 76l8-14 8 12 9-14 8 15" fill="none" stroke="' + ENCRE + '" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"/>' +
    '<circle class="p f" cx="246" cy="92" r="23" stroke="' + ENCRE + '" stroke-width="5"/>' +
    '<circle cx="248" cy="92" r="13" fill="#fff"/><circle class="pupille" cx="252" cy="91" r="6.5" fill="' + ENCRE + '"/>' +
    '<path class="bouche" d="M262 124Q282 128 294 114" fill="none" stroke="' + ENCRE + '" stroke-width="4.5" stroke-linecap="round"/>' +
    '<circle cx="272" cy="112" r="6" fill="rgba(255,120,140,.5)"/>' +
    '</g></svg>';
}
function tache() {
  return '<svg class="obj" viewBox="0 0 100 100" aria-hidden="true"><g class="c" stroke="' + ENCRE + '" stroke-width="3.5" stroke-linejoin="round">' +
    '<path d="M50 9c13-5 22 6 32 11s15 15 9 27 5 23-6 32-19 3-31 8-25 4-33-8-3-20-8-32 4-24 13-29 12-5 24-9z"/><circle cx="88" cy="84" r="5"/><circle cx="12" cy="20" r="4"/></g>' +
    '<path d="M32 30q10-12 24-10" fill="none" stroke="rgba(255,255,255,.6)" stroke-width="5" stroke-linecap="round"/></svg>';
}
var OBJETS = {
  feuille: '<path class="c" d="M50 6C88 22 92 66 50 95C8 66 12 22 50 6Z"/><path d="M50 22V95M50 46l17-12M50 64l19-11M50 46L33 34M50 64L31 53" fill="none"/>',
  orange: '<circle class="c" cx="50" cy="56" r="37"/><path d="M50 19q2-9 10-12" fill="none"/><path d="M52 16q14-12 26-2q-12 10-26 2z" fill="#7cc36a"/><path d="M30 44q6-10 16-12" fill="none" stroke="rgba(255,255,255,.6)" stroke-width="5"/>',
  raisin: '<path d="M50 6v16M50 12q12-8 24 0" fill="none"/><g class="c"><circle cx="30" cy="36" r="13"/><circle cx="52" cy="34" r="13"/><circle cx="73" cy="38" r="13"/><circle cx="40" cy="57" r="13"/><circle cx="63" cy="58" r="13"/><circle cx="51" cy="79" r="13"/></g>',
  fleur: '<path d="M50 60V97M50 82q-16-2-20-14M50 86q14-2 18-12" fill="none" stroke="#3d8a4d" stroke-width="5"/><g class="c"><circle cx="50" cy="20" r="15"/><circle cx="73" cy="36" r="15"/><circle cx="64" cy="62" r="15"/><circle cx="36" cy="62" r="15"/><circle cx="27" cy="36" r="15"/></g><circle cx="50" cy="42" r="12" fill="#ffd54a"/>',
  papillon: '<g class="c"><path d="M50 50C36 12 4 14 8 42c2 14 16 18 26 14C18 66 22 92 40 88c10-2 12-22 10-38z"/><path d="M50 50C64 12 96 14 92 42c-2 14-16 18-26 14 16 10 12 36-6 32-10-2-12-22-10-38z"/></g><path d="M50 30v52M50 30q-6-14-14-16M50 30q6-14 14-16" fill="none" stroke-width="5"/>',
  souris: '<path d="M82 70q16 4 12-14" fill="none"/><path class="c" d="M10 66C16 40 44 30 66 40C84 46 90 62 84 76C60 84 28 82 10 66Z"/><circle class="c" cx="50" cy="34" r="14"/><circle cx="50" cy="34" r="7" fill="#f7b4c0" stroke="none"/><circle cx="30" cy="56" r="3.5" fill="' + ENCRE + '"/><circle cx="10" cy="66" r="4" fill="#f58aa0"/><path d="M18 68l-12 6M19 71l-10 12" fill="none" stroke-width="2"/>',
  nuit: '<rect class="c" x="8" y="8" width="84" height="84" rx="22"/><path d="M66 22a24 24 0 1 0 12 40a20 20 0 0 1-12-40z" fill="#ffe9a8"/><g fill="#fff" stroke="none"><circle cx="28" cy="28" r="3.5"/><circle cx="40" cy="70" r="3"/><circle cx="24" cy="54" r="2.5"/><circle cx="76" cy="76" r="3"/></g>',
  pomme: '<path d="M50 28q0-12 8-20" fill="none"/><path d="M54 20q14-10 24 0q-12 8-24 0z" fill="#7cc36a"/><path class="c" d="M50 30C66 18 92 28 88 56C86 80 68 96 50 88C32 96 14 80 12 56C8 28 34 18 50 30Z"/><path d="M26 46q4-12 14-14" fill="none" stroke="rgba(255,255,255,.6)" stroke-width="5"/>',
  chocolat: '<rect class="c" x="14" y="10" width="72" height="82" rx="10"/><path d="M50 10V92M14 37H86M14 65H86" fill="none"/><path d="M24 20h14M60 20h14" fill="none" stroke="rgba(255,255,255,.35)" stroke-width="5"/>',
  glace: '<path d="M30 52L50 96L70 52Z" fill="#e8b56a"/><path d="M38 60l20 14M62 60L44 74" fill="none" stroke-width="2.5"/><circle class="c" cx="50" cy="34" r="26"/><path d="M34 26q6-10 16-10" fill="none" stroke="rgba(255,255,255,.6)" stroke-width="5"/>'
};
function objet(nom) { return '<svg class="obj" viewBox="0 0 100 100" aria-hidden="true"><g stroke="' + ENCRE + '" stroke-width="3.5" stroke-linejoin="round" stroke-linecap="round">' + OBJETS[nom] + '</g></svg>'; }
function pastille(c, motif) {
  return '<svg class="pastille" viewBox="0 0 40 40" aria-hidden="true"><circle cx="20" cy="20" r="16.5" fill="' + C.hex(c) + '" stroke="' + ENCRE + '" stroke-width="3"/>' +
    (motif && motif !== 'uni' ? '<circle cx="20" cy="20" r="15" fill="url(#m-' + motif + ')" opacity=".5"' + (C.clair(c) ? '' : ' style="filter:invert(1)"') + '/>' : '') + '</svg>';
}
function potSVG(k) {
  return '<svg viewBox="0 0 100 112" aria-hidden="true"><path d="M15 30H85V90Q85 106 69 106H31Q15 106 15 90Z" fill="' + C.hex(PC[k]) + '" stroke="' + ENCRE + '" stroke-width="5" stroke-linejoin="round"/>' +
    '<path d="M25 40V88" fill="none" stroke="rgba(255,255,255,.55)" stroke-width="6" stroke-linecap="round"/>' +
    '<rect x="9" y="12" width="82" height="20" rx="7" fill="' + ENCRE + '"/><path d="M30 12q-4-8 6-9t10 6M62 12q6-8 12-2" fill="' + C.hex(PC[k]) + '" stroke="' + ENCRE + '" stroke-width="3.5"/>' +
    '<rect x="33" y="48" width="44" height="42" rx="9" fill="#fffaf0" stroke="' + ENCRE + '" stroke-width="3.5"/><rect x="36" y="51" width="38" height="36" rx="6" fill="url(#m-' + C.PIGMENTS[k].motif + ')"/></svg>';
}
function projoSVG(l) {
  return '<svg viewBox="0 0 100 100" aria-hidden="true"><path d="M50 96V70" stroke="' + ENCRE + '" stroke-width="9" stroke-linecap="round"/><path d="M30 96h40" stroke="' + ENCRE + '" stroke-width="9" stroke-linecap="round"/>' +
    '<path d="M22 30L60 12Q84 22 82 52L44 70Q20 60 22 30Z" fill="#3a3152" stroke="' + ENCRE + '" stroke-width="5" stroke-linejoin="round"/>' +
    '<ellipse class="lentille" cx="33" cy="50" rx="15" ry="21" transform="rotate(-25 33 50)" stroke="' + ENCRE + '" stroke-width="5"/>' +
    '<rect x="56" y="28" width="22" height="22" rx="5" fill="#fffaf0" stroke="' + ENCRE + '" stroke-width="3" transform="rotate(-25 67 39)"/><rect x="58" y="30" width="18" height="18" rx="3" fill="url(#m-' + l.motif + ')" transform="rotate(-25 67 39)"/></svg>';
}

/* ───────────── le bocal : la peinture coule, tourbillonne et se mélange ───────────── */
var bol = (function () {
  var cv = $('#bol'), ctx = cv.getContext('2d'), W = 0, H = 0, dpr = 1;
  var de = {}, vers = {}, t = 1, coul = NEUTRE, niveau = 0, cap = 4, agite = 0, phase = 0;
  var gouttes = [], volutes = [], eclats = [], bulles = [];
  function taille() {
    dpr = finesse(); W = cv.clientWidth; H = cv.clientHeight;
    var w = Math.max(1, Math.round(W * dpr)), h = Math.max(1, Math.round(H * dpr));
    if (cv.width !== w || cv.height !== h) { cv.width = w; cv.height = h; }
    lancerBoucle();
  }
  function geo() {
    var R = Math.min(W * 0.42, H * 0.335), cx = W / 2, cy = H - R - Math.max(8, H * 0.045), nw = R * 0.4;
    return { R: R, cx: cx, cy: cy, nw: nw, haut: cy - R * 1.44, bas: cy + R };
  }
  function chemin(g) {
    var dy = Math.sqrt(g.R * g.R - g.nw * g.nw);
    ctx.beginPath(); ctx.moveTo(g.cx - g.nw, g.haut); ctx.lineTo(g.cx - g.nw, g.cy - dy);
    ctx.arc(g.cx, g.cy, g.R, Math.atan2(-dy, -g.nw), Math.atan2(-dy, g.nw), true);
    ctx.lineTo(g.cx + g.nw, g.haut);
  }
  function cible() { return total(vers) ? 0.2 + 0.62 * Math.min(1, total(vers) / cap) : 0; }
  function surface(g) { return g.bas - niveau * g.R * 1.72; }
  function courante() {
    if (t >= 1 || !total(de)) return vers;
    var e = t < 0.5 ? 2 * t * t : 1 - Math.pow(-2 * t + 2, 2) / 2, r = {};
    C.ORDRE.forEach(function (k) { var v = (de[k] || 0) + ((vers[k] || 0) - (de[k] || 0)) * e; if (v > 1e-4) r[k] = v; });
    return r;
  }
  function impact(p) {
    var g = geo(), ys = surface(g), c = PC[p];
    de = courante(); vers = copie(etat.recette); t = 0; agite = 1;
    if (CALME.matches) { t = 1; return; }
    for (var i = 0; i < 5; i++) volutes.push({ c: c, a: Math.random() * 6.3, rr: 0.2 + Math.random() * 0.75, dir: Math.random() < 0.5 ? -1 : 1, vie: 1, lw: 5 + Math.random() * 9 });
    for (i = 0; i < 10; i++) eclats.push({ x: g.cx + (Math.random() - 0.5) * 16, y: ys, vx: (Math.random() - 0.5) * 220, vy: -160 - Math.random() * 260, r: 2.5 + Math.random() * 4.5, c: c });
    for (i = 0; i < 4; i++) bulles.push({ x: g.cx + (Math.random() - 0.5) * g.R, y: g.bas - 8, r: 2 + Math.random() * 4, v: 30 + Math.random() * 50 });
  }
  function dessiner(dt) {
    var g = geo(), i, calme = CALME.matches;
    if (W < 2) return;
    phase += dt; agite *= Math.exp(-dt * 1.5); if (agite < 0.012) agite = 0;
    if (t < 1) t = Math.min(1, t + dt / (calme ? 0.25 : 1.5));
    if (total(vers)) coul = C.peinture(courante());
    var nc = cible(); niveau += (nc - niveau) * Math.min(1, dt * (calme ? 30 : 5));
    if (Math.abs(nc - niveau) < 0.002) niveau = nc;
    var ys = surface(g), amp = calme ? 0 : Math.min(1, agite * 4) * 1.6 + agite * 8;
    ctx.setTransform(dpr, 0, 0, dpr, 0, 0); ctx.clearRect(0, 0, W, H);
    ctx.fillStyle = 'rgba(43,33,64,.14)'; ctx.beginPath(); ctx.ellipse(g.cx, g.bas + 3, g.R * 0.82, Math.max(5, g.R * 0.07), 0, 0, 6.3); ctx.fill();
    chemin(g); ctx.fillStyle = 'rgba(255,255,255,.62)'; ctx.fill();
    ctx.save(); chemin(g); ctx.clip();
    if (niveau > 0.004) {
      var gr = ctx.createLinearGradient(0, ys, 0, g.bas);
      gr.addColorStop(0, C.hex(melRVB(coul, [255, 255, 255], 0.16))); gr.addColorStop(0.5, C.hex(coul)); gr.addColorStop(1, C.hex(melRVB(coul, [20, 10, 40], 0.2)));
      ctx.beginPath(); ctx.moveTo(g.cx - g.R - 4, g.bas + 4);
      for (var x = g.cx - g.R - 4; x <= g.cx + g.R + 6; x += 6) ctx.lineTo(x, ys + Math.sin(x * 0.045 + phase * 2.4) * amp + Math.sin(x * 0.021 - phase * 1.5) * amp * 0.6);
      ctx.lineTo(g.cx + g.R + 4, g.bas + 4); ctx.closePath(); ctx.fillStyle = gr; ctx.fill();
      ctx.save(); ctx.clip();
      var ly = (ys + g.bas) / 2, lr = (g.bas - ys) / 2;
      ctx.lineCap = 'round';
      for (i = volutes.length - 1; i >= 0; i--) {
        var v = volutes[i]; v.vie -= dt / 1.7; v.a += v.dir * dt * (1.5 + 3.5 * v.vie);
        if (v.vie <= 0) { volutes.splice(i, 1); continue; }
        ctx.strokeStyle = rgba(melRVB(coul, v.c, Math.min(1, v.vie * 1.3)), Math.min(1, v.vie * 1.6)); ctx.lineWidth = v.lw * (0.6 + v.vie);
        ctx.beginPath(); ctx.ellipse(g.cx, ly, v.rr * g.R * 0.9, Math.max(2, v.rr * lr * 0.95), 0, v.a, v.a + 1 + (1 - v.vie) * 3); ctx.stroke();
      }
      for (i = bulles.length - 1; i >= 0; i--) {
        var b = bulles[i]; b.y -= b.v * dt; b.x += Math.sin(phase * 5 + i) * 0.4;
        if (b.y < ys + 6) { bulles.splice(i, 1); continue; }
        ctx.strokeStyle = 'rgba(255,255,255,.6)'; ctx.lineWidth = 1.5; ctx.beginPath(); ctx.arc(b.x, b.y, b.r, 0, 6.3); ctx.stroke();
      }
      ctx.restore();
    } else { volutes.length = 0; bulles.length = 0; }
    for (i = eclats.length - 1; i >= 0; i--) {
      var e = eclats[i]; e.vy += 1100 * dt; e.x += e.vx * dt; e.y += e.vy * dt;
      if (e.y > ys + 4 && e.vy > 0) { eclats.splice(i, 1); continue; }
      ctx.fillStyle = C.hex(e.c); ctx.beginPath(); ctx.arc(e.x, e.y, e.r, 0, 6.3); ctx.fill();
    }
    for (i = gouttes.length - 1; i >= 0; i--) {
      var d = gouttes[i]; d.vy += 2400 * dt; d.y += d.vy * dt;
      if (d.y >= ys - 4 || d.y > g.bas - 14) { gouttes.splice(i, 1); impact(d.p); if (d.fin) d.fin(); continue; }
      ctx.fillStyle = C.hex(PC[d.p]); ctx.strokeStyle = ENCRE; ctx.lineWidth = 2.5;
      ctx.beginPath(); ctx.moveTo(g.cx, d.y - d.r * 2.6); ctx.bezierCurveTo(g.cx + d.r * 0.3, d.y - d.r * 1.2, g.cx + d.r, d.y - d.r * 0.6, g.cx + d.r, d.y);
      ctx.arc(g.cx, d.y, d.r, 0, Math.PI); ctx.bezierCurveTo(g.cx - d.r, d.y - d.r * 0.6, g.cx - d.r * 0.3, d.y - d.r * 1.2, g.cx, d.y - d.r * 2.6); ctx.fill(); ctx.stroke();
    }
    ctx.restore();
    chemin(g); ctx.strokeStyle = ENCRE; ctx.lineWidth = Math.max(3.5, g.R * 0.035); ctx.lineJoin = 'round'; ctx.stroke();
    ctx.fillStyle = 'rgba(255,255,255,.85)'; ctx.beginPath(); ctx.ellipse(g.cx, g.haut, g.nw + g.R * 0.07, Math.max(4, g.R * 0.055), 0, 0, 6.3); ctx.fill(); ctx.stroke();
    ctx.strokeStyle = 'rgba(255,255,255,.75)'; ctx.lineCap = 'round'; ctx.lineWidth = Math.max(4, g.R * 0.06);
    ctx.beginPath(); ctx.arc(g.cx, g.cy, g.R * 0.8, Math.PI * 0.78, Math.PI * 1.12); ctx.stroke();
    ctx.beginPath(); ctx.arc(g.cx, g.cy, g.R * 0.8, Math.PI * 1.18, Math.PI * 1.24); ctx.stroke();
  }
  return {
    taille: taille, dessiner: dessiner,
    // faut-il encore une image ? (une goutte tombe, le mélange tourne, le niveau monte, la surface remue)
    bouge: function () { return t < 1 || agite > 0 || gouttes.length > 0 || volutes.length > 0 || eclats.length > 0 || bulles.length > 0 || niveau !== cible(); },
    regler: function (r, c, direct) { cap = c || cap; de = direct ? copie(r) : courante(); vers = copie(r); t = direct ? 1 : 0; gouttes = []; if (direct) { volutes = []; eclats = []; bulles = []; agite = 0; niveau = cible(); if (total(r)) coul = C.peinture(r); } else agite = Math.max(agite, 0.5); lancerBoucle(); },
    verser: function (p, fin) {
      lancerBoucle();
      if (CALME.matches || W < 2) { impact(p); if (fin) fin(); return; }
      var g = geo(); gouttes.push({ p: p, y: g.haut - 30, vy: 60, r: Math.max(7, g.R * 0.09), fin: fin });
    },
    remuer: function () { agite = 1.6; lancerBoucle(); if (CALME.matches) return; var ps = Object.keys(vers); for (var i = 0; i < 7; i++) volutes.push({ c: PC[ps[i % ps.length]], a: i, rr: 0.2 + Math.random() * 0.75, dir: i % 2 ? 1 : -1, vie: 0.8, lw: 5 + Math.random() * 8 }); },
    bouche: function () { var r = cv.getBoundingClientRect(), g = geo(); return { x: r.left + g.cx, y: r.top + Math.max(0, g.haut - 34) }; },
    centre: function () { var r = cv.getBoundingClientRect(), g = geo(); return { x: r.left + g.cx, y: r.top + g.cy }; },
    couleur: function () { return coul; }
  };
})();

/* ───────────── la scène : trois projecteurs, la lumière s'additionne ───────────── */
var tampon = document.createElement('canvas'), somme = document.createElement('canvas');
var SILHOUETTE = null, SQUEUE = null;
try { SILHOUETTE = new Path2D(TRONC); SQUEUE = new Path2D(QUEUE); } catch (e) { /* très vieux navigateur : pas d'ombres */ }
function silhouette(c, x, bas, ech, pied) {
  if (!SILHOUETTE) return;
  c.save(); c.translate(x - 165 * ech, bas - 232 * ech); c.scale(ech, ech);
  c.fill(SILHOUETTE); c.lineWidth = 22; c.lineCap = 'round'; c.stroke(SQUEUE);
  c.lineWidth = 16; c.beginPath(); c.moveTo(130, 160); c.lineTo(120, 196); c.moveTo(200, 158); c.lineTo(208, 196); c.stroke();
  c.fillRect(60, 192, 210, 14); c.fillRect(156, 200, 18, pied || 40);
  c.restore();
}
function etiquette(ctx, txt, x, y, px) {
  ctx.font = '800 ' + px + 'px Titre, system-ui, sans-serif'; ctx.textAlign = 'center'; ctx.textBaseline = 'middle';
  var w = ctx.measureText(txt).width + px * 1.1, h = px * 1.55;
  ctx.fillStyle = '#fffaf0'; ctx.strokeStyle = ENCRE; ctx.lineWidth = Math.max(1.5, px * 0.14);
  ctx.beginPath(); if (ctx.roundRect) ctx.roundRect(x - w / 2, y - h / 2, w, h, h / 2); else ctx.rect(x - w / 2, y - h / 2, w, h); ctx.fill(); ctx.stroke();
  ctx.fillStyle = ENCRE; ctx.fillText(txt, x, y + px * 0.06);
}
// les bords de l'écran un peu plus sombres : un dégradé calculé une seule fois, en petit, puis étiré à chaque image
var ombreBords = null;
function vignette(rapport) {
  if (ombreBords && Math.abs(ombreBords.rapport - rapport) < 0.01) return ombreBords;
  var c = ombreBords || document.createElement('canvas'), w = 96, h = Math.max(8, Math.round(w / rapport)), x = c.getContext('2d');
  c.width = w; c.height = h; c.rapport = rapport;
  var vg = x.createRadialGradient(w / 2, h / 2, h * 0.3, w / 2, h / 2, w * 0.75);
  vg.addColorStop(0, 'rgba(0,0,0,0)'); vg.addColorStop(1, 'rgba(10,6,30,.28)'); x.fillStyle = vg; x.fillRect(0, 0, w, h);
  return (ombreBords = c);
}
// niv : niveaux (fractionnaires pendant un fondu) ; entier : l'état réel, pour les noms écrits sur la scène
// ech : points du canvas par point d'écran (les noms gardent une taille lisible sur les écrans denses)
function peindreScene(ctx, W, H, niv, entier, ombres, noms, ech0) {
  var ex = Math.round(W * 0.07), ey = Math.round(H * 0.06), ew = Math.round(W * 0.86), eh = Math.round(H * 0.72), px = borne(W / (ech0 || 1) * 0.042, 13, 22) * (ech0 || 1), ech = ew * 0.25 / 290;
  ctx.fillStyle = '#17122b'; ctx.fillRect(0, 0, W, H);
  ctx.fillStyle = '#231b3d'; ctx.fillRect(0, ey + eh, W, H);
  ctx.save(); ctx.beginPath(); if (ctx.roundRect) ctx.roundRect(ex, ey, ew, eh, W * 0.02); else ctx.rect(ex, ey, ew, eh); ctx.clip();
  if (!ombres) {
    // sans ombre, tout l'écran reçoit la même lumière : la somme des trois projecteurs est une seule couleur, un seul aplat
    ctx.fillStyle = C.hex([Math.min(255, 12 + C.intensite(niv.r)), Math.min(255, 9 + C.intensite(niv.v)), Math.min(255, 22 + C.intensite(niv.b))]); ctx.fillRect(ex, ey, ew, eh);
  } else {
    // avec Léon devant, chaque projecteur éclaire tout sauf son ombre : on additionne trois calques. Les grands écrans denses
    // les calculent à demi-taille (le bord d'une ombre est doux de toute façon), c'est quatre fois moins de points à remplir.
    var q = ew > 700 ? 0.5 : 1, sw = Math.round(ew * q), sh = Math.round(eh * q);
    // changer la taille d'un canvas le vide et le réalloue : on ne le fait que si elle a vraiment changé
    if (somme.width !== sw || somme.height !== sh) { somme.width = sw; somme.height = sh; tampon.width = sw; tampon.height = sh; }
    var s = somme.getContext('2d'), t = tampon.getContext('2d');
    s.globalCompositeOperation = 'source-over'; s.fillStyle = '#0c0916'; s.fillRect(0, 0, sw, sh); s.globalCompositeOperation = 'lighter';
    LUM.forEach(function (l) {
      var v = C.intensite(niv[l.k]); if (v < 2) return;
      var col = [l.k === 'r' ? v : 0, l.k === 'v' ? v : 0, l.k === 'b' ? v : 0];
      t.globalCompositeOperation = 'source-over'; t.fillStyle = C.hex(col); t.fillRect(0, 0, sw, sh);
      t.globalCompositeOperation = 'destination-out'; t.fillStyle = t.strokeStyle = '#000'; silhouette(t, sw * (0.5 + (0.5 - l.x) * 0.96), sh * 0.88, ech * q, 900);
      s.drawImage(tampon, 0, 0);
    });
    ctx.drawImage(somme, ex, ey, ew, eh);
  }
  ctx.drawImage(vignette(ew / eh), ex, ey, ew, eh);
  ctx.restore();
  ctx.strokeStyle = '#4b3f6e'; ctx.lineWidth = Math.max(3, W * 0.008); ctx.beginPath(); if (ctx.roundRect) ctx.roundRect(ex, ey, ew, eh, W * 0.02); else ctx.rect(ex, ey, ew, eh); ctx.stroke();
  // les faisceaux, du bas de la scène vers l'écran
  ctx.save(); ctx.globalCompositeOperation = 'lighter';
  LUM.forEach(function (l) {
    var n = niv[l.k]; if (n < 0.05) return;
    var gr = ctx.createLinearGradient(0, H, 0, ey + eh * 0.5); gr.addColorStop(0, rgba(l.c, 0.34 * Math.min(1, n))); gr.addColorStop(1, rgba(l.c, 0));
    ctx.fillStyle = gr; ctx.beginPath(); ctx.moveTo(W * l.x - W * 0.025, H); ctx.lineTo(W * l.x + W * 0.025, H); ctx.lineTo(ex + ew * 0.98, ey + eh * 0.4); ctx.lineTo(ex + ew * 0.02, ey + eh * 0.4); ctx.fill();
  });
  ctx.restore();
  if (ombres) { ctx.fillStyle = ctx.strokeStyle = '#0d0a1c'; silhouette(ctx, W / 2, H * 0.985, ech * 0.8); }
  if (noms) {
    etiquette(ctx, C.nomLumiere(entier), ex + ew / 2, ey + px * 1.3, px);
    if (ombres) LUM.forEach(function (l) {
      if (!entier[l.k]) return;
      var sans = { r: entier.r, v: entier.v, b: entier.b }; sans[l.k] = 0;
      etiquette(ctx, 'ombre ' + feminin(C.nomLumiere(sans)), ex + ew * (0.5 + (0.5 - l.x) * 0.96), ey + eh * 0.88 - 205 * ech - px, px * 0.85);
    });
  }
}

/* ───────────── la fête : des éclaboussures de peinture ───────────── */
var fete = (function () {
  var cv = $('#fete'), ctx = cv.getContext('2d'), ps = [], tourne = false, avant = 0;
  function taille() { if (cv.hidden) return; if (cv.width !== window.innerWidth || cv.height !== window.innerHeight) { cv.width = window.innerWidth; cv.height = window.innerHeight; } }
  cv.hidden = true;
  function tour(ts) {
    var dt = Math.min(0.05, (ts - avant) / 1000); avant = ts;
    ctx.clearRect(0, 0, cv.width, cv.height);
    for (var i = ps.length - 1; i >= 0; i--) {
      var p = ps[i]; p.vy += 900 * dt; p.x += p.vx * dt; p.y += p.vy * dt; p.vie -= dt * p.fond;
      if (p.vie <= 0 || p.y > cv.height + 40) { ps.splice(i, 1); continue; }
      ctx.globalAlpha = Math.min(1, p.vie * 2); ctx.fillStyle = p.c;
      ctx.beginPath(); ctx.ellipse(p.x, p.y, p.r, p.r * (1 + Math.min(0.8, Math.abs(p.vy) / 900)), Math.atan2(p.vy, p.vx) - Math.PI / 2, 0, 6.3); ctx.fill();
    }
    ctx.globalAlpha = 1;
    if (ps.length) requestAnimationFrame(tour); else { tourne = false; cv.hidden = true; }
  }
  return {
    taille: taille,
    gerbe: function (x, y, couleurs, n) {
      if (CALME.matches) return;
      cv.hidden = false; taille();
      for (var i = 0; i < n; i++) {
        var a = -Math.PI / 2 + (Math.random() - 0.5) * 2.6, v = 300 + Math.random() * 620;
        ps.push({ x: x, y: y, vx: Math.cos(a) * v, vy: Math.sin(a) * v, r: 4 + Math.random() * 11, c: C.hex(couleurs[i % couleurs.length]), vie: 1, fond: 0.45 + Math.random() * 0.4 });
      }
      if (!tourne) { tourne = true; avant = performance.now(); requestAnimationFrame(tour); }
    }
  };
})();
var ARC = [{ rouge: 1 }, { rouge: 1, jaune: 1 }, { jaune: 1 }, { bleu: 1, jaune: 1 }, { bleu: 1, blanc: 1 }, { bleu: 1 }, { rouge: 1, bleu: 1 }, { rouge: 1, blanc: 1 }].map(C.peinture);

/* ───────────── l'état du jeu ───────────── */
// manche : change à chaque défi lancé ou quitté, pour qu'une goutte encore en vol ne tombe pas dans le défi suivant
var etat = { ecran: 'accueil', age: 4, mode: 'peinture', i: 0, defi: null, recette: {}, cap: 4, erreurs: 0, occupe: false, lum: { r: 0, v: 0, b: 0 }, vu: { r: 0, v: 0, b: 0 }, cible: NEUTRE, nomCible: '', manche: 0, juge: '' };
var minuteries = [];
function plusTard(f, ms) { minuteries.push(setTimeout(f, CALME.matches ? Math.min(ms, 350) : ms)); }
function taire() { if (PARLE) try { speechSynthesis.cancel(); } catch (e) { /* tant pis */ } }
function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; etat.occupe = false; etat.manche++; taire(); $('#bravo').hidden = true; }

// La série d'un âge pour ce tour. Au premier tour, c'est l'ordre du fichier. Ensuite, les défis d'un même palier changent de place
// et, à 7 ans, une teinte peut laisser sa place à une variante de même difficulté : on ne réussit pas en récitant la partie d'avant.
// La graine est le nombre de séries finies, gardé en mémoire : la série reste la même tant qu'elle n'est pas terminée.
var series = {};
function serie(age) {
  var tour = mem.tour[age] || 0, cle = age + ':' + tour;
  if (series[cle]) return series[cle];
  var liste = D[age], alea = hasard(tour * 7919 + age), out = [], debut = 0;
  if (tour) {
    (D.PALIERS[age] || [liste.length]).forEach(function (n) { out = out.concat(battre(liste.slice(debut, debut + n), alea)); debut += n; });
    out = out.concat(liste.slice(debut)).map(function (d) { var f = D.formes(d); return f[Math.floor(alea() * f.length)]; });
  } else out = liste;
  return (series[cle] = out);
}

function ditAccueil() { return 'Le labo des couleurs. ' + (joueur() ? 'Touche Jouer pour aider Léon.' : 'Tu as quatre ans ? Touche le 4. Tu as sept ans ? Touche le 7.') + ' Pour peindre, touche le pinceau.'; }
function montrer(ecran) {
  etat.ecran = ecran; document.body.dataset.ecran = ecran;
  ['accueil', 'labo', 'atelier', 'fin'].forEach(function (e) { $('#' + e).hidden = e !== ecran; });
  $('#maison').hidden = ecran === 'accueil';
  $('#progres').hidden = !(ecran === 'labo' && etat.mode !== 'libre');
  $('#redire').hidden = !PARLE; etat.dit = '';
  if (ecran !== 'labo') delete document.body.dataset.mode;
  majPaliers();
  if (ecran === 'labo') { bol.taille(); tailleEcran(); lancerBoucle(); }
}
// monter ou descendre d'une série : au premier défi qui s'ouvre, après deux erreurs, et à la fin
function majPaliers() {
  var a = etat.age, fin = etat.ecran === 'fin', jeu = etat.ecran === 'labo' && etat.mode !== 'libre', la = fin || jeu && etat.ouvre, z = $('.paliers');
  $('#plusFacile').hidden = a === 4 || !(la || jeu && etat.erreurs > 1);
  $('#plusDifficile').hidden = !la || a === 9 || a === 7 && !(finie(7) || entamee(9) || cran() >= 8.8);
  if (fin) $('#fin .choix').after(z); else if (z.parentNode !== $('#tableau')) $('#tableau').appendChild(z);
}
function peau(c) { $('#leon').style.setProperty('--peau', C.hex(c)); }
function reaction(cl) { var l = $('#leon'); l.classList.remove('joie', 'non'); void l.offsetWidth; if (cl) l.classList.add(cl); }

function majProgres() {
  var liste = serie(etat.age), h = '';
  liste.forEach(function (d, j) {
    var c = couleurDe(d);
    h += '<li class="' + (j < etat.i ? 'fait' : j === etat.i ? 'ici' : '') + (d.lumiere ? ' lum' : '') + '"' + (j < etat.i ? ' style="--c:' + C.hex(c) + '"' : '') + '><span>' + (j + 1) + '</span></li>';
  });
  $('#progres').innerHTML = h;
  $('#progres').setAttribute('aria-label', 'Défi ' + (etat.i + 1) + ' sur ' + liste.length);
}

function consigne(txt, parle) { txt = fr(txt); $('#consigne').innerHTML = txt; if (parle !== false) dire(txt); }
function aide(txt) { var a = $('#aide'); txt = txt ? fr(txt) : ''; a.hidden = !txt; a.textContent = txt; if (txt) { a.style.animation = 'none'; void a.offsetWidth; a.style.animation = ''; dire(txt); majPaliers(); } }

function ouvrirSerie(age) {
  toutArreter(); etat.age = age; etat.i = mem.ou[age] || 0; etat.ouvre = true; document.body.dataset.serie = age;
  // la page a été fermée sur la toute dernière carte de réussite : la série est finie, on va à la fête (et au paquet de cartes)
  if (etat.i >= serie(age).length) { etat.mode = 'peinture'; finir(); return; }
  etat.mode = 'peinture'; montrer('labo'); lancer();
}

function lancer() {
  var d = serie(etat.age)[etat.i], labo = $('#labo');
  etat.defi = d; etat.dit = ''; etat.erreurs = 0; etat.occupe = false; etat.manche++; etat.juge = '';
  etat.mode = d.genre ? 'code' : d.lumiere ? 'lumiere' : 'peinture';
  labo.dataset.mode = etat.mode; labo.dataset.age = etat.age; document.body.dataset.mode = etat.mode;
  $('#progres').hidden = false; majProgres(); majPaliers(); aide(''); reaction('');
  $('#poste').hidden = true; $('#poste').className = ''; $('#poste').onclick = null; $('#outils').hidden = $('#etagere').hidden = false; delete labo.dataset.genre;
  $('#jauge').hidden = true; $('#indices').innerHTML = ''; $('#garder').hidden = true; $('#cible').hidden = false;
  $('#bol').hidden = !!d.lumiere; $('#ecran').hidden = !d.lumiere; $('#mini').hidden = !d.lumiere; $('#objet').hidden = !!d.lumiere;
  $('#valider').hidden = etat.age === 4; $('#vider').hidden = etat.age === 4 || !!d.lumiere || !!d.genre; $('#puces').hidden = !!d.lumiere || !!d.genre;
  if (d.genre) { $('#bol').hidden = true; lancer9(d); return; }
  if (d.lumiere) {
    etat.lum = { r: 0, v: 0, b: 0 }; etat.vu = { r: 0, v: 0, b: 0 };
    etat.cible = C.lumiere(d.lumiere); etat.nomCible = C.nomLumiere(d.lumiere);
    $('#nomCible').textContent = d.ombres ? 'ombres ' + enListe(LUM.filter(function (l) { return d.lumiere[l.k]; }).map(function (l) { var sans = { r: d.lumiere.r, v: d.lumiere.v, b: d.lumiere.b }; sans[l.k] = 0; return feminin(C.nomLumiere(sans)); }).reverse()) : etat.nomCible;
    peau(NEUTRE);
    var mini = $('#mini'); peindreScene(mini.getContext('2d'), mini.width, mini.height, d.lumiere, d.lumiere, d.ombres, false); sceneSale = true;
    projecteurs(); majLumiere(); consigne(d.dit);
    $('#indices').innerHTML = '<p>' + fr('Touche un projecteur pour l’allumer' + (d.niveaux === 3 ? ' : un peu, à fond, puis éteint.' : ' ou l’éteindre.')) + '</p>';
    tailleEcran(); lancerBoucle();
  } else {
    etat.cible = C.peinture(d.cible); etat.nomCible = d.teinte || C.nom(etat.cible);
    etat.recette = copie(d.base || {}); etat.cap = etat.age === 4 ? total(etat.recette) + d.gouttes : d.max;
    bol.taille(); bol.regler(etat.recette, etat.cap, true);
    $('#objet').innerHTML = etat.age === 4 ? objet(d.objet) : tache(); $('#objet').style.setProperty('--c', C.hex(etat.cible));
    $('#nomCible').textContent = etat.nomCible;
    peau(d.base ? C.peinture(d.base) : NEUTRE);
    pots(battre(d.pots)); majOutils();
    if (etat.age === 4) {
      var nb = d.base ? C.nom(C.peinture(d.base)) : '';
      consigne(d.base ? 'Léon est ' + nb + '. Il veut devenir ' + (d.geste === 'foncer' ? 'plus foncé' : 'plus clair') + ', comme ' + d.comme + '. Verse ' + (d.gouttes > 1 ? 'deux gouttes' : 'une goutte') + ' du bon pot.'
        : 'Léon veut devenir <b>' + etat.nomCible + '</b>, comme ' + d.comme + '. Touche deux pots pour faire le mélange !');
    } else {
      var ks = Object.keys(d.cible);
      if (d.aide === 'recette') {
        consigne('Fabrique ' + le('<b>' + d.teinte + '</b>') + ' : ' + enListe(ks.map(function (k) { return gouttesDe(d.cible[k], k); })) + '.');
        $('#indices').innerHTML = recetteHTML(d.cible, false);
      } else if (d.aide === 'pots') {
        consigne('Fabrique ' + le('<b>' + d.teinte + '</b>') + ' en ' + d.max + ' gouttes, avec ' + enListe(ks.map(du)) + '. Combien de chaque ?');
        $('#indices').innerHTML = recetteHTML(d.cible, true) + '<p>' + d.max + ' gouttes en tout</p>';
      } else {
        consigne('Retrouve ' + le('<b>' + d.teinte + '</b>') + ' en ' + d.max + ' gouttes. À toi de trouver la recette !');
        $('#indices').innerHTML = '<p>' + d.max + ' gouttes en tout</p>';
      }
    }
  }
}

function recetteHTML(r, cache) {
  return '<div class="recette">' + Object.keys(r).filter(function (k) { return r[k]; }).map(function (k) {
    return '<span>' + pastille(PC[k], C.PIGMENTS[k].motif) + '<b>' + (cache ? '?' : r[k]) + '</b><i>' + k + '</i></span>';
  }).join('<em>+</em>') + '</div>';
}

/* ───────────── peinture : pots, gouttes, jugement ───────────── */
function pots(liste) {
  var e = $('#etagere'); e.innerHTML = ''; e.className = 'peinture';
  liste.forEach(function (k) {
    var b = document.createElement('button'); b.type = 'button'; b.className = 'pot'; b.dataset.pig = k;
    b.setAttribute('aria-label', 'Ajouter une goutte de ' + k);
    b.innerHTML = potSVG(k) + '<b>' + k + '</b>';
    b.addEventListener('click', function () { ajouter(k, b); });
    e.appendChild(b);
  });
}
function majOutils() {
  var lum = etat.mode === 'lumiere', c = lum ? C.lumiere(etat.lum) : C.peinture(etat.recette), n = lum ? C.nomLumiere(etat.lum) : total(etat.recette) ? C.nom(c) : 'vide';
  $('#nomMelange').innerHTML = '<small>' + (lum ? 'Sur l’écran' : 'Dans le bocal') + '</small><b>' + n + '</b>';
  if (lum) return;
  var h = '';
  C.ORDRE.forEach(function (k) {
    if (!etat.recette[k]) return;
    var fixe = etat.mode !== 'libre' && (etat.age === 4 || !!(etat.defi && etat.defi.base));
    h += '<li>' + (fixe ? '<span class="puce">' : '<button type="button" class="puce" data-pig="' + k + '" aria-label="Enlever une goutte de ' + k + '">') + pastille(PC[k], C.PIGMENTS[k].motif) +
      '<b>' + etat.recette[k] + '</b>' + (fixe ? '</span>' : '<i>−</i></button>') + '</li>';
  });
  var ul = $('#puces'); ul.innerHTML = h;
  // pas assez de place pour toutes les gouttes (téléphone, cinq peintures) : des puces serrées, côte à côte
  // (mesurer oblige le navigateur à tout mettre en page sur-le-champ : seulement à partir de trois peintures, avant ça tient toujours)
  ul.classList.remove('serre'); if (!ul.hidden && ul.children.length > 1 && ul.scrollHeight > ul.clientHeight + 1) ul.classList.add('serre');
  $('#vider').disabled = !total(etat.recette);
  if (etat.mode === 'libre') { peau(total(etat.recette) ? c : NEUTRE); $('#garder').disabled = !total(etat.recette); }
}
function voler(pot, k, fin) {
  if (CALME.matches || !pot.animate) { fin(); return; }
  var a = pot.getBoundingClientRect(), b = bol.bouche(), el = document.createElement('div');
  el.className = 'vol'; el.style.background = C.hex(PC[k]); document.body.appendChild(el);
  var ax = a.left + a.width / 2, ay = a.top + a.height * 0.2, mx = (ax + b.x) / 2, my = Math.min(ay, b.y) - 70;
  el.animate([{ transform: 'translate(' + ax + 'px,' + ay + 'px) scale(.5)' }, { transform: 'translate(' + mx + 'px,' + my + 'px) scale(1.15)', offset: 0.55 }, { transform: 'translate(' + b.x + 'px,' + b.y + 'px) scale(.9)' }],
    { duration: 480, easing: 'cubic-bezier(.4,0,.6,1)' }).onfinish = function () { el.remove(); fin(); };
}
function ajouter(k, pot) {
  if (etat.occupe || etat.ecran !== 'labo') return;
  if (total(etat.recette) >= etat.cap) { aide('Le bocal est plein ! ' + (etat.mode === 'libre' ? 'Garde ta couleur, ou enlève une goutte.' : 'Enlève une goutte, ou touche « C’est prêt ! ».')); return; }
  var manche = etat.manche, seul = etat.age === 4 && etat.mode === 'peinture';
  etat.recette[k] = (etat.recette[k] || 0) + 1;
  var plein = total(etat.recette) >= etat.cap;
  if (seul && plein) etat.occupe = true;
  if (!$('#aide').hidden) { aide(''); taire(); }
  // à 4 ans, un pot montré arrête de briller dès qu'il a donné toutes ses gouttes : il reste à trouver l'autre
  if (seul && etat.recette[k] >= (etat.defi.cible[k] || 0)) pot.classList.remove('brille');
  pot.classList.remove('verse'); void pot.offsetWidth; pot.classList.add('verse');
  son.clic(); majOutils();
  voler(pot, k, function () {
    if (etat.manche !== manche || etat.ecran !== 'labo') return;
    bol.verser(k, function () {
      if (etat.manche !== manche) return;
      son.ploc(C.ORDRE.indexOf(k));
      if (seul && plein) { bol.remuer(); plusTard(son.glou, 150); plusTard(juger, 1700); }
    });
  });
}
function retirer(k) {
  if (etat.occupe || !etat.recette[k]) return;
  etat.recette[k]--; if (!etat.recette[k]) delete etat.recette[k];
  son.clic(); bol.regler(etat.recette, etat.cap); majOutils();
}
function vider() {
  if (etat.occupe || !total(etat.recette)) return;
  etat.recette = {}; son.vide(); bol.regler({}, etat.cap); majOutils();
}
function ressemblance(e) { return e < D.SEUIL ? 100 : Math.round(borne(100 - e * 3.2, 5, 95)); }
function jauge(e) {
  var j = $('#jauge'), p = ressemblance(e); j.hidden = false;
  j.querySelector('i').style.transform = 'scaleX(' + p / 100 + ')'; j.querySelector('b').textContent = p + '\u00a0%';
}
function brille(bons, ternir) {
  [].forEach.call(document.querySelectorAll('#etagere button'), function (b) {
    var k = b.dataset.pig || b.dataset.lum, ok = bons.indexOf(k) >= 0;
    b.classList.toggle('brille', ok); b.classList.toggle('pale', !!ternir && !ok); b.removeAttribute('data-signe');
  });
}
function juger() {
  if (etat.ecran !== 'labo' || etat.mode === 'libre') return;
  var d = etat.defi;
  if (d.genre) { juger9(); return; }
  if (d.lumiere) {
    if (etat.lum.r === d.lumiere.r && etat.lum.v === d.lumiere.v && etat.lum.b === d.lumiere.b) { reussi(); return; }
    son.oups(); reaction('non');
    if (!etat.lum.r && !etat.lum.v && !etat.lum.b) { aide('L’écran est tout noir : touche un projecteur pour l’allumer.'); return; }
    // appuyer encore sur « C’est prêt ! » sans rien changer ne fait pas avancer l'aide
    var cleL = '' + etat.lum.r + etat.lum.v + etat.lum.b; if (cleL !== etat.juge) { etat.juge = cleL; etat.erreurs++; }
    jauge(Math.max(D.SEUIL + 1, C.ecart(C.lumiere(etat.lum), etat.cible)));
    var faux = LUM.filter(function (l) { return etat.lum[l.k] !== d.lumiere[l.k]; }).map(function (l) { return l.k; });
    if (etat.erreurs < 2) aide('Tu as fait ' + du(C.nomLumiere(etat.lum)) + '. ' + (d.ombres ? 'Regarde les ombres du modèle' : 'Le modèle est ' + etat.nomCible) + ' : change un projecteur !');
    else { brille(faux, false); aide(faux.length > 1 ? 'Change les projecteurs qui clignotent.' : 'Change le projecteur qui clignote.'); }
    return;
  }
  if (!total(etat.recette)) { aide('Le bocal est vide : touche un pot de peinture.'); return; }
  var c = C.peinture(etat.recette), e = C.ecart(c, etat.cible), ks = Object.keys(d.cible).filter(function (k) { return !(d.base && d.base[k] === d.cible[k]); });
  peau(c);
  if (e < D.SEUIL) { reussi(); return; }
  son.oups(); reaction('non');
  var manque = etat.age === 7 ? d.max - total(etat.recette) : 0;
  if (manque > 0) { jauge(e); aide('Il faut ' + d.max + ' gouttes en tout : il en manque ' + (manque > 1 ? manque : 'une') + '.'); return; }
  var cleP = cleRecette(etat.recette) + '/' + total(etat.recette), pareil = cleP === etat.juge;
  etat.juge = cleP; if (!pareil || etat.age === 4) etat.erreurs++;
  if (etat.age === 4) {
    etat.occupe = true;
    brille(etat.erreurs < 2 ? ks.slice(0, 1) : ks, etat.erreurs >= 2);
    // dire ce qui s'est passé et ce qu'on cherche, pas seulement quel pot toucher
    aide(d.base ? (d.geste === 'foncer' ? 'Le blanc éclaircit la couleur. Pour la foncer, prends le pot qui brille !' : 'Le noir fonce la couleur. Pour l’éclaircir, prends le pot qui brille !')
      : 'Ça fait ' + du(C.nom(c)) + ', et Léon veut ' + du(etat.nomCible) + '. ' + (etat.erreurs < 2 ? 'Prends le pot qui brille et cherche l’autre peinture.' : 'Prends les deux pots qui brillent !'));
    plusTard(function () {
      etat.recette = copie(d.base || {}); son.vide(); bol.regler(etat.recette, etat.cap); majOutils();
      peau(d.base ? C.peinture(d.base) : NEUTRE); etat.occupe = false;
    }, 2300);
    return;
  }
  jauge(e);
  if (etat.erreurs === 1) { brille(ks, true); aide('Presque ! Les bons pots brillent. Cherche le bon nombre de gouttes.'); }
  else if (etat.erreurs === 2) {
    brille(ks, true);
    [].forEach.call(document.querySelectorAll('#etagere .pot'), function (b) {
      var k = b.dataset.pig, ecartK = (d.cible[k] || 0) - (etat.recette[k] || 0);
      if (ecartK) b.dataset.signe = ecartK > 0 ? '+' : '−';
    });
    aide('Regarde les pots : le signe + veut dire « encore », le signe − veut dire « trop ».');
  } else { $('#indices').innerHTML = recetteHTML(d.cible, false); brille(ks, true); aide('Voici la recette. Vide le bocal et suis-la goutte à goutte.'); }
}

function reussi() {
  var d = etat.defi, lum = !!d.lumiere, mot, phrase, h;
  try { if (joueur()) JR.resultat(etat.erreurs < 2); } catch (e) { /* sans joueur */ }      // l'avis d'abord : la sauvegarde ferait compter la réussite deux fois
  etat.occupe = true; aide(''); brille([], false);
  mem.ou[etat.age] = etat.i + 1;
  if (!lum && !d.genre) retenir(d.cible);
  noter();
  $('#jauge').hidden = true; reaction('joie'); son.bravo();
  if (lum || d.genre) peau(etat.cible);
  var li = $('#progres').children[etat.i]; if (li) { li.className = 'fait pop' + (lum ? ' lum' : ''); li.style.setProperty('--c', C.hex(etat.cible)); }
  var o = lum || d.genre ? (function () { var r = $(lum ? '#ecran' : '#poste').getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; })() : bol.centre();
  fete.gerbe(o.x, o.y, [etat.cible].concat(ARC), 46);
  if (d.genre) { mot = MOTS9[d.genre]; phrase = d.su; h = formule9(d); }
  else if (lum) {
    mot = d.ombres ? 'Ombres colorées !' : etat.nomCible.charAt(0).toUpperCase() + etat.nomCible.slice(1) + ' !';
    phrase = d.su;
    h = LUM.filter(function (l) { return d.lumiere[l.k]; }).map(function (l) {
      var seul = { r: 0, v: 0, b: 0 }; seul[l.k] = d.lumiere[l.k];
      return '<span>' + pastille(C.lumiere(seul), l.motif) + '<i>' + (d.lumiere[l.k] === 1 ? 'un peu de ' : '') + l.nom + '</i></span>';
    }).join('<em>+</em>') + '<em>=</em><span>' + pastille(etat.cible) + '<i>' + etat.nomCible + '</i></span>';
  } else {
    var nom = C.nom(etat.cible), ajout = Object.keys(d.cible).filter(function (k) { return (d.cible[k] || 0) > ((d.base || {})[k] || 0); });
    mot = etat.nomCible.charAt(0).toUpperCase() + etat.nomCible.slice(1) + ' !';
    if (etat.age === 4) phrase = d.base ? 'Bravo ! Avec ' + enListe(ajout.map(du)) + ', ' + le(C.nom(C.peinture(d.base))) + ' devient ' + nom + ' !'
      : 'Bravo ! ' + enListe(ajout.map(du)).replace(/^d/, 'D') + ', ça donne ' + du(nom) + ' !';
    else phrase = enListe(ajout.map(function (k) { return gouttesDe(d.cible[k], k); })) + ' : voilà ' + le(d.teinte) + ' !';
    h = (d.base ? '<span>' + pastille(C.peinture(d.base)) + '<i>' + C.nom(C.peinture(d.base)) + '</i></span><em>+</em>' : '') +
      ajout.map(function (k) { var n = d.cible[k] - ((d.base || {})[k] || 0); return '<span>' + pastille(PC[k], C.PIGMENTS[k].motif) + '<i>' + (etat.age === 7 || n > 1 ? n + ' ' : '') + k + '</i></span>'; }).join('<em>+</em>') +
      '<em>=</em><span>' + pastille(etat.cible) + '<i>' + etat.nomCible + '</i></span>';
  }
  phrase = fr(phrase); mot = fr(mot);
  consigne(phrase, false);
  plusTard(function () {
    $('#bravoTache').innerHTML = tache(); $('#bravoTache').style.setProperty('--c', C.hex(etat.cible));
    $('#bravoMot').textContent = mot; $('#bravoRecette').innerHTML = '<span class="formule">' + h + '</span><span class="phrase">' + phrase + '</span>';
    $('#bravo').hidden = false; etat.dit = phrase + (etat.age === 4 ? ' Touche la flèche pour continuer.' : ''); dire(etat.dit, true); $('#suivant').focus();
    fete.gerbe(window.innerWidth / 2, window.innerHeight * 0.55, [etat.cible].concat(ARC), 30);
  }, 1100);
}
function suivant() {
  if ($('#bravo').hidden) return;   // deux appuis coup sur coup ne sautent pas un défi
  $('#bravo').hidden = true; son.clic();
  etat.i++; etat.ouvre = false;
  if (etat.i >= serie(etat.age).length) finir(); else lancer();
}

/* ───────────── la série difficile : les codes, les complémentaires, les contrastes (grands.js) ───────────── */
var NOMC = ['rouge', 'vert', 'bleu'];
function nomCode(c) { return C.nom(c) + ' : ' + G.code(c); }
function blob(c, signe) {      // une tache de couleur ; sans couleur, un petit écran avec un signe
  if (c) return tache().replace('class="obj"', 'class="obj" style="--c:' + C.hex(c) + '"');
  return '<svg class="obj" viewBox="0 0 100 100" aria-hidden="true"><rect x="8" y="14" width="84" height="58" rx="9" fill="#2a2244" stroke="' + ENCRE + '" stroke-width="4"/><path d="M50 72v14M30 88h40" stroke="' + ENCRE + '" stroke-width="6" stroke-linecap="round"/><text x="50" y="54" text-anchor="middle" font-family="Titre, sans-serif" font-weight="800" font-size="32" fill="#fff">' + signe + '</text></svg>';
}
function barres(c) {      // un code dessiné : trois barres, avec les motifs des trois lumières
  return '<span class="barres">' + LUM.map(function (l, i) { return '<span><i>' + l.nom.charAt(0).toUpperCase() + '</i><em><u style="width:' + Math.round(c[i] / 2.55) + '%;background:' + C.hex(l.c) + '"></u></em><b>' + c[i] + '</b></span>'; }).join('') + '</span>';
}
function mot(x, y, t, px) { var w = t.length * px * 0.56 + px; return '<g><rect x="' + (x - w / 2) + '" y="' + (y - px * 0.85) + '" width="' + w + '" height="' + px * 1.6 + '" rx="' + px * 0.8 + '" fill="#fffaf0" stroke="' + ENCRE + '" stroke-width="2.5"/><text x="' + x + '" y="' + (y + px * 0.32) + '" text-anchor="middle" font-size="' + px + '">' + t + '</text></g>'; }
function etage(x, y, l, px) {      // une étiquette sur une ou deux lignes
  if (l.length < 2) return mot(x, y, l[0], px); var w = Math.max(l[0].length, l[1].length) * px * 0.56 + px * 0.8;
  return '<rect x="' + (x - w / 2) + '" y="' + (y - px * 1.2) + '" width="' + w + '" height="' + px * 2.4 + '" rx="' + px * 0.8 + '" fill="#fffaf0" stroke="' + ENCRE + '" stroke-width="2.5"/>' + l.map(function (t, i) { return '<text x="' + x + '" y="' + (y + (i ? 0.92 : -0.12) * px) + '" font-size="' + px + '">' + t + '</text>'; }).join('');
}
function ecranCode() {      // ce que montre le grand écran pendant qu'on tourne les molettes
  var d = etat.defi, a = d.genre === 'deviner' ? d.cible : d.base, m = etat.code, h, blanc;
  if (d.genre === 'blanc') {
    blanc = m.map(function (x, i) { return Math.min(255, x + d.base[i]); });
    h = '<rect x="4" y="4" width="392" height="252" rx="18" fill="#17122b"/><circle cx="148" cy="122" r="104" fill="' + C.hex(a) + '"/><circle cx="252" cy="122" r="104" fill="' + C.hex(m) + '" stroke="#5d5185" stroke-width="2.5"/><path d="M200 32A104 104 0 0 1 200 212A104 104 0 0 1 200 32Z" fill="' + C.hex(blanc) + '" stroke="#5d5185" stroke-width="2.5"/>' +
      mot(88, 122, C.nom(a), 19) + mot(200, 122, C.nom(blanc), 19) + mot(312, 122, 'toi', 19);
  } else if (a) h = '<rect x="4" y="4" width="196" height="252" fill="' + C.hex(a) + '"/><rect x="200" y="4" width="196" height="252" fill="' + C.hex(m) + '"/>' + mot(100, 226, d.genre === 'deviner' ? 'le modèle' : 'au départ', 19) + mot(300, 226, 'toi', 19);
  else h = '<rect x="4" y="4" width="392" height="252" fill="' + C.hex(m) + '"/>' + mot(200, 226, 'ton écran', 19);
  return '<svg class="moniteur" viewBox="0 0 400 260" role="img" aria-label="Ta couleur : ' + C.nom(m) + '" font-family="Titre, system-ui, sans-serif" font-weight="800" fill="' + ENCRE + '"><defs><clipPath id="coin"><rect x="4" y="4" width="392" height="252" rx="18"/></clipPath></defs><g clip-path="url(#coin)">' + h + '</g><rect x="4" y="4" width="392" height="252" rx="18" fill="none" stroke="' + ENCRE + '" stroke-width="7"/></svg>';
}
function majCode() {
  $('#poste').innerHTML = ecranCode(); $('#nomMelange').innerHTML = '<small>' + (etat.defi.genre === 'blanc' ? 'Ton projecteur' : 'Sur ton écran') + '</small><b>' + C.nom(etat.code) + '</b>';
  [].forEach.call(document.querySelectorAll('.molette'), function (m) {
    var i = +m.dataset.canal, v = etat.code[i];
    m.querySelector('output').textContent = v; m.querySelector('.moins').disabled = !v; m.querySelector('.plus').disabled = v === 255; m.querySelector('u').style.width = v / 2.55 + '%';
  });
}
function molettes() {
  var e = $('#etagere'); e.innerHTML = ''; e.className = 'codes';
  LUM.forEach(function (l, i) {
    var m = document.createElement('div'); m.className = 'molette'; m.dataset.canal = i; m.setAttribute('role', 'group'); m.setAttribute('aria-label', 'Molette ' + l.nom);
    m.innerHTML = '<p>' + pastille(l.c, l.motif) + '<b>' + l.nom + '</b><output aria-live="polite">0</output></p><em><u style="background:' + C.hex(l.c) + '"></u></em><div><button type="button" class="moins" aria-label="Moins de ' + l.nom + '">−</button><button type="button" class="plus" aria-label="Plus de ' + l.nom + '">+</button></div>';
    [['.moins', -G.PAS], ['.plus', G.PAS]].forEach(function (x) {
      m.querySelector(x[0]).addEventListener('click', function () {
        if (etat.occupe) return; etat.code[i] = borne(etat.code[i] + x[1], 0, 255); note([330, 415, 494][i] * (0.6 + etat.code[i] / 400), 0, 0.14, 'sine', 0.14);
        m.removeAttribute('data-signe'); if (!$('#aide').hidden) { aide(''); taire(); } majCode();
      });
    });
    e.appendChild(m);
  });
}
function signes() {      // + ou − au-dessus des molettes à changer
  [].forEach.call(document.querySelectorAll('.molette'), function (m) { var i = +m.dataset.canal, x = etat.defi.cible[i] - etat.code[i]; if (x) m.dataset.signe = x > 0 ? '+' : '−'; else m.removeAttribute('data-signe'); });
}
function cercle(montres) {      // montres : les places découvertes
  var h = '', i; function pt(a, r) { a = (a - 90) * Math.PI / 180; return (150 + r * Math.cos(a)).toFixed(1) + ' ' + (150 + r * Math.sin(a)).toFixed(1); }
  for (i = 0; i < 12; i++) {
    var vu = montres.indexOf(i) >= 0, c = G.ROUE[i][1], prim = i % 4 === 0;
    h += '<g role="button" tabindex="0" data-place="' + i + '" class="quartier' + (vu ? ' vu' : '') + '" aria-label="' + (vu ? G.ROUE[i][0] : 'Place ' + (i + 1) + ', à découvrir') + '"><path d="M' + pt(i * 30 - 15, 62) + 'L' + pt(i * 30 - 15, 144) + 'A144 144 0 0 1 ' + pt(i * 30 + 15, 144) + 'L' + pt(i * 30 + 15, 62) + 'A62 62 0 0 0 ' + pt(i * 30 - 15, 62) + 'Z" fill="' + (vu ? C.hex(c) : '#e9e2d4') + '"/>' +
      (vu ? '' : '<text x="' + pt(i * 30, 103).split(' ')[0] + '" y="' + (+pt(i * 30, 103).split(' ')[1] + 9) + '">?</text>') + '</g>';
  }
  for (i = 0; i < 12; i++) if (montres.indexOf(i) >= 0) { var q = pt(i * 30, 106).split(' '); h += '<g class="nom">' + etage(+q[0], +q[1], G.ROUE[i][0].replace('-', '- ').split(' '), 13) + '</g>'; }
  return '<svg class="roue" viewBox="0 0 300 300" font-family="Titre, system-ui, sans-serif" font-weight="800" text-anchor="middle" font-size="26" fill="' + ENCRE + '">' + h + '<circle cx="150" cy="150" r="60" fill="#fffaf0" stroke="' + ENCRE + '" stroke-width="3"/><text x="150" y="146" font-size="15">En face</text><text x="150" y="168" font-size="18">du ' + G.ROUE[etat.defi.de][0] + '\u00a0?</text></svg>';
}
function gris(v) { return [v, v, v]; }
function trioDeFonds(nus) {
  var d = etat.defi, h = '';
  for (var i = 0; i < 3; i++) h += '<rect x="' + (4 + i * 131) + '" y="4" width="131" height="172" fill="' + C.hex(gris(nus ? 255 : d.fonds[i])) + '"/><rect x="' + (43 + i * 131) + '" y="' + 40 + '" width="53" height="53" fill="' + C.hex(gris(d.gris[i])) + '"/>' + mot(69.5 + i * 131, 142, 'ABC'.charAt(i), 24);
  return '<svg class="fonds" viewBox="0 0 401 180" role="img" aria-label="Trois petits carrés gris, A, B et C, sur des fonds différents" font-family="Titre, system-ui, sans-serif" font-weight="800" fill="' + ENCRE + '">' + h + '<rect x="4" y="4" width="393" height="172" fill="none" stroke="' + ENCRE + '" stroke-width="5"/></svg>';
}
var PAIRES = [[0, 1], [1, 2], [0, 2]];
function choix(liste, cl, f) {      // une grille de boutons ; f(bouton, valeur) juge
  var z = document.createElement('div'); z.className = 'grille ' + cl;
  liste.forEach(function (x) { var b = document.createElement('button'); b.type = 'button'; b.className = 'carte'; b.dataset.v = x.v; b.innerHTML = x.h; if (x.nom) b.setAttribute('aria-label', x.nom); b.addEventListener('click', function () { if (!etat.occupe && !b.disabled) f(b, x.v); }); z.appendChild(b); });
  $('#poste').appendChild(z);
}
function rate(txt) { etat.erreurs++; son.oups(); reaction('non'); aide(txt); }
function lancer9(d) {
  var p = $('#poste'), g = d.genre, m = G.molettes(d), connue = { deviner: d.cible, moitie: d.base, negatif: d.base, blanc: [255, 255, 255], cercle: g === 'cercle' && G.ROUE[d.de][1] }[g];
  etat.cible = G.couleur(d); etat.nomCible = G.modele(d); etat.code = [0, 0, 0]; etat.ordre = []; peau(connue || NEUTRE);
  p.hidden = false; p.innerHTML = ''; $('#labo').dataset.genre = g; $('#outils').hidden = $('#etagere').hidden = $('#valider').hidden = !m;
  $('#objet').innerHTML = blob(connue, { hexa: '#', choix: '?', fonds: 'A', panneaux: 'Aa' }[g] || '123'); $('#nomCible').textContent = etat.nomCible;
  if (m) { molettes(); majCode(); }
  else if (g === 'choix') choix(battre(d.autres.concat([d.bon])).map(function (c) { return { v: c.join(), h: barres(c), nom: 'Code ' + G.code(c) }; }), 'codes', function (b, v) {
    var c = v.split(',').map(Number); b.style.setProperty('--c', C.hex(c)); b.classList.add('montre'); b.disabled = true;
    if (v === d.bon.join()) { reussi(); return; }
    rate('Ce code donne ' + du(C.nom(c)) + '. ' + d.aide); if (etat.erreurs > 1) montrerBon(d.bon.join());
  });
  else if (g === 'cercle') {
    var montres = [0, 4, 8]; p.innerHTML = cercle(montres);
    p.onclick = function (e) {
      var q = e.target.closest('[data-place]'), i; if (!q || etat.occupe || etat.defi !== d) return; i = +q.dataset.place;
      if (montres.indexOf(i) >= 0) { aide(i === d.de ? 'C’est ' + le(G.ROUE[i][0]) + '. On cherche la couleur d’en face.' : 'C’est ' + le(G.ROUE[i][0]) + ', une primaire. Cherche le mélange des deux.'); return; }
      montres.push(i); p.innerHTML = cercle(montres); if (i === G.face(d.de)) { reussi(); return; }
      rate('Ici, c’est ' + le(G.ROUE[i][0]) + '. ' + (etat.erreurs ? 'La complémentaire est juste en face, de l’autre côté du cercle.' : 'Cherche la place à mi-chemin des deux autres primaires.'));
      if (etat.erreurs > 2) p.querySelector('[data-place="' + G.face(d.de) + '"]').classList.add('ici');
    };
  } else if (g === 'fonds') {
    p.innerHTML = '<div id="trio">' + trioDeFonds() + '</div>';
    choix(PAIRES.map(function (x) { return { v: x.join(), h: 'ABC'.charAt(x[0]) + ' et ' + 'ABC'.charAt(x[1]) }; }), 'paires', function (b, v) {
      $('#trio').innerHTML = trioDeFonds(true); b.disabled = true; if (v === d.bon.join()) { reussi(); return; }
      rate('Ces deux-là sont différents. J’ai enlevé les fonds : regarde encore.'); if (etat.erreurs > 1) montrerBon(d.bon.join());
    });
  } else {
    choix(battre(d.liste).map(function (x) { return { v: d.liste.indexOf(x), h: '<span class="panneau" style="background:' + C.hex(x[3]) + ';color:' + C.hex(x[2]) + '">PISCINE</span><small>' + x[0] + ' sur ' + x[1] + '</small>', nom: 'Panneau ' + x[0] + ' sur ' + x[1] }; }), 'panneaux', function (b, v) {
      if (v !== etat.ordre.length) {
        rate(etat.erreurs ? 'Voici les panneaux en gris : cherche le plus grand écart entre clair et foncé.' : 'Un autre panneau se lit mieux. Cherche le plus grand écart entre clair et foncé.');
        if (etat.erreurs > 1) $('#poste').classList.add('gris'); if (etat.erreurs > 2) montrerBon(etat.ordre.length); return;
      }
      etat.ordre.push(v); b.disabled = true; b.classList.remove('ici'); b.classList.add('range'); b.dataset.rang = etat.ordre.length; aide(''); son.ploc(v);
      if (etat.ordre.length === 4) { $('#poste').classList.remove('gris'); reussi(); }
    });
  }
  consigne(d.dit.replace(/(#[0-9A-F]{6}|\d+, \d+, \d+)/, '<b>$1</b>'));
  $('#indices').innerHTML = d.memo ? '<p>' + fr(d.memo) + '</p>' : '';
}
function montrerBon(v) { [].forEach.call(document.querySelectorAll('#poste .carte'), function (b) { b.classList.toggle('ici', b.dataset.v === String(v)); }); }
function juger9() {
  var d = etat.defi, m = etat.code, cle = m.join(), i, trop;
  if (cle === d.cible.join()) { reussi(); return; }
  son.oups(); reaction('non');
  if (cle === etat.juge && etat.erreurs) { aide('Rien n’a changé. Tourne une molette, puis réessaie.'); return; }
  etat.juge = cle; etat.erreurs++;
  if (d.genre === 'deviner') jauge(Math.max(D.SEUIL + 1, C.ecart(m, d.cible)));
  if (etat.erreurs > 2) { signes(); $('#indices').innerHTML = fr('<p>Le code cherché : <b>') + G.code(d.cible) + '</b></p>'; aide('Voici le code. Règle les trois molettes dessus.'); return; }
  if (etat.erreurs > 1) { signes(); aide('Regarde les molettes : + veut dire « encore », − veut dire « trop ».'); return; }
  if (d.genre === 'blanc') {
    trop = NOMC.filter(function (n, k) { return d.base[k] + m[k] > 255; });
    aide(trop.length ? 'Il y a trop de ' + trop[0] + ' : ' + le(C.nom(d.base).replace(/ .*/, '').replace('turquoise', 'cyan')) + ' en contient déjà.' : 'Le milieu n’est pas blanc. Quelle lumière manque au premier projecteur ?'); return;
  }
  for (i = 0; i < 3; i++) if (m[i] !== d.cible[i]) break;
  aide(d.genre === 'moitie' ? 'Regarde le ' + NOMC[i] + ' : quelle est la moitié de ' + d.base[i] + ' ?' : d.genre === 'negatif' ? 'Regarde le ' + NOMC[i] + ' : combien manque-t-il à ' + d.base[i] + ' pour faire 255 ?' :
    d.genre === 'hexa' ? 'Regarde le ' + NOMC[i] + ', ' + G.hexa(d.cible).substr(1 + 2 * i, 2) + ' : le premier signe fois seize, plus le deuxième.' :
    d.genre === 'deviner' ? 'Pas encore. Compare les deux moitiés de l’écran : laquelle est la plus claire ?' : 'Regarde le ' + NOMC[i] + ' : il doit être à ' + d.cible[i] + '.');
}
function formule9(d) {
  var c = etat.cible;
  function un(x, t) { return '<span>' + pastille(x) + '<i>' + t + '</i></span>'; }
  if (d.genre === 'blanc') return un(d.base, G.code(d.base)) + '<em>+</em>' + un(d.cible, G.code(d.cible)) + '<em>=</em>' + un([255, 255, 255], 'blanc');
  if (d.base) return un(d.base, G.code(d.base)) + '<em>→</em>' + un(d.cible, G.code(d.cible));
  if (d.genre === 'cercle') return un(G.ROUE[d.de][1], G.ROUE[d.de][0]) + '<em>↔</em>' + un(c, G.ROUE[G.face(d.de)][0]);
  if (d.genre === 'panneaux') return d.liste.map(function (x) { return '<span class="mini" style="background:' + C.hex(x[3]) + ';color:' + C.hex(x[2]) + '"><i>' + String(Math.round(G.contraste(x[2], x[3]) * 10) / 10).replace('.', ',') + '</i></span>'; }).join('');
  if (d.genre === 'hexa') return un(c, G.hexa(c)) + '<em>=</em><span class="nu"><i>' + G.code(c) + '</i></span>';
  return un(c, G.code(c));
}
var MOTS9 = { suivre: 'Code réussi !', choix: 'Bien lu !', deviner: 'Même couleur !', moitie: 'Bien calculé !', blanc: 'Du blanc !', negatif: 'Négatif réussi !', cercle: 'Juste en face !', fonds: 'Bien vu !', panneaux: 'Bien rangé !', hexa: 'Code déchiffré !' };

/* ───────────── lumière : les projecteurs ───────────── */
function projecteurs() {
  var e = $('#etagere'); e.innerHTML = ''; e.className = 'lumiere';
  LUM.forEach(function (l, i) {
    var b = document.createElement('button'); b.type = 'button'; b.className = 'projo'; b.dataset.lum = l.k;
    b.innerHTML = projoSVG(l) + '<b>' + l.nom + '</b><span class="niveau"><i></i><i></i></span>';
    b.addEventListener('click', function () {
      if (etat.occupe) return;
      var n = etat.lum[l.k]; etat.lum[l.k] = etat.defi.niveaux === 3 ? (n + 1) % 3 : n ? 0 : 2;
      son.lampe(i, etat.lum[l.k]); b.classList.remove('brille'); if (!$('#aide').hidden) { aide(''); taire(); } majLumiere(); lancerBoucle();
    });
    e.appendChild(b);
  });
}
function majLumiere() {
  [].forEach.call(document.querySelectorAll('#etagere .projo'), function (b) {
    var l = LUM.filter(function (x) { return x.k === b.dataset.lum; })[0], n = etat.lum[l.k], seul = { r: 0, v: 0, b: 0 }; seul[l.k] = n;
    b.dataset.niveau = n; b.setAttribute('aria-pressed', n ? 'true' : 'false');
    b.setAttribute('aria-label', 'Projecteur ' + l.nom + ' : ' + ['éteint', 'allumé un peu', 'allumé à fond'][n]);
    b.querySelector('.lentille').setAttribute('fill', n ? C.hex(C.lumiere(seul)) : '#1c1730'); b.style.setProperty('--l', C.hex(C.lumiere(seul)));
  });
  majOutils();
}
var sceneSale = true;   // la scène est à repeindre (nouveau défi, nouvelle taille) même si aucun projecteur ne change
function tailleEcran() {
  var cv = $('#ecran'); if (cv.hidden) return;
  // des aplats et des dégradés : les trois quarts de la finesse du bocal suffisent, et c'est presque moitié moins de points à remplir
  var dpr = finesseScene(), w = Math.max(2, Math.round(cv.clientWidth * dpr)), h = Math.max(2, Math.round(cv.clientHeight * dpr));
  if (cv.width !== w || cv.height !== h) { cv.width = w; cv.height = h; }
  sceneSale = true; lancerBoucle();
}

/* ───────────── la boucle d'animation (bocal ou scène) ───────────── */
// Elle ne tourne que tant que quelque chose bouge : au repos (ou onglet caché), plus aucune image n'est calculée.
// Tout ce qui met en mouvement (une goutte, un projecteur, un changement de taille) la relance avec lancerBoucle().
var boucle = false, avant = 0;
// Sur un écran dense, les deux canvas ont quatre fois plus de points à remplir. Si l'appareil ne suit pas (deux images sur trois
// en retard pendant une demi-seconde de mouvement), on dessine un cran moins fin, une fois pour toutes : mieux vaut fluide que net.
var qualite = 1, lentes = 0, comptees = 0;
function finesse() { var d = Math.min(2, window.devicePixelRatio || 1); return Math.max(1, d * qualite); }
function finesseScene() { return Math.max(1, finesse() * 0.75); }
function jaugerVitesse(ms) {
  if (ms > 200) return;   // un retour d'onglet, pas une image lente
  comptees++; if (ms > 26) lentes++;
  if (comptees < 30) return;
  if (lentes >= 20 && finesse() > 1) { qualite *= 0.75; bol.taille(); tailleEcran(); }
  comptees = lentes = 0;
}
function lancerBoucle() { if (!boucle && etat.ecran === 'labo' && !document.hidden) { boucle = true; avant = performance.now(); requestAnimationFrame(tour); } }
function tour(ts) {
  if (etat.ecran !== 'labo' || etat.mode === 'code' || document.hidden) { boucle = false; return; }
  var dt = Math.max(0, Math.min(0.05, (ts - avant) / 1000)), encore; jaugerVitesse(ts - avant); avant = ts;
  if (etat.mode === 'lumiere') {
    var cv = $('#ecran'), k = CALME.matches ? 1 : Math.min(1, dt * 9); encore = false;
    LUM.forEach(function (l) {
      var reste = etat.lum[l.k] - etat.vu[l.k];
      if (Math.abs(reste) < 0.004) { if (reste) { etat.vu[l.k] = etat.lum[l.k]; sceneSale = true; } } else { etat.vu[l.k] += reste * k; encore = true; }
    });
    if ((encore || sceneSale) && cv.width > 2) { peindreScene(cv.getContext('2d'), cv.width, cv.height, etat.vu, etat.lum, etat.defi.ombres, true, finesseScene()); sceneSale = false; }
  } else { bol.dessiner(dt); encore = bol.bouge(); }
  if (encore) requestAnimationFrame(tour); else boucle = false;
}

/* ───────────── fin d'une série : le paquet de cartes ───────────── */
var roue = 0;
function finir() {
  var age = etat.age, liste = serie(age), cs = liste.map(couleurDe);
  mem.ou[age] = 0; mem.tour[age] = (mem.tour[age] || 0) + 1; noter();
  montrer('fin');
  $('#finLeon').innerHTML = leon();
  $('#finTexte').textContent = fr(age === 4 ? 'Tu as fabriqué ' + liste.length + ' couleurs pour Léon. Elles t’attendent dans l’atelier !'
    : age === 9 ? 'Tu lis et tu écris les couleurs comme un écran, avec trois nombres. Et tu connais les complémentaires !' : 'Tu sais doser la peinture et additionner la lumière. Tes teintes t’attendent dans l’atelier !');
  $('#finPalette').innerHTML = cs.map(function (c, j) { return '<span style="--c:' + C.hex(c) + ';--d:' + (j * 0.08) + 's">' + tache() + '</span>'; }).join('');
  var adresse = '', jour = new Date(), raison = 'labo-couleurs-' + age + '-' + jour.getFullYear() + '-' + (jour.getMonth() + 1) + '-' + jour.getDate();
  try { if (window.Paquet && Paquet.donner) adresse = Paquet.donner(age === 4 ? '4' : '7', raison) || ''; } catch (e) { adresse = ''; }
  var p = $('#paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
  var n = 0; clearInterval(roue);
  var change = function () { $('#finLeon').style.setProperty('--peau', C.hex(cs[n++ % cs.length])); };
  change(); roue = setInterval(function () { if (etat.ecran !== 'fin') { clearInterval(roue); return; } change(); }, 1100);
  son.fanfare();
  plusTard(function () { fete.gerbe(window.innerWidth * 0.3, window.innerHeight * 0.6, cs, 50); fete.gerbe(window.innerWidth * 0.7, window.innerHeight * 0.6, cs, 50); }, 200);
  etat.dit = 'Bravo ! Tu as terminé tous les défis.' + (adresse ? ' Tu gagnes un paquet de cartes des sciences ! Touche le premier bouton pour l’ouvrir.' : ' Touche le premier bouton pour peindre avec tes couleurs.');
  dire(etat.dit);
  var but = adresse ? p : $('#finAtelier'); try { but.focus({ preventScroll: true }); } catch (e) { /* tant pis */ }
}

/* ───────────── la palette des couleurs fabriquées ───────────── */
function cleRecette(r) {
  var ks = C.ORDRE.filter(function (k) { return r[k]; }), g = function (a, b) { return b ? g(b, a % b) : a; }, d = ks.reduce(function (a, k) { return g(a, r[k]); }, 0) || 1;
  return ks.map(function (k) { return k + r[k] / d; }).join('+');
}
function retenir(r) {
  r = copie(r); var cle = cleRecette(r);
  if (Object.keys(r).length < 2 || mem.palette.some(function (x) { return cleRecette(x) === cle; })) return false;
  mem.palette.push(r); if (mem.palette.length > 30) mem.palette.shift();
  return true;
}

/* ───────────── l'atelier libre ───────────── */
var ATELIER = 'Choisis une couleur, puis peins avec ton doigt. Le bouton avec un plus sert à fabriquer une nouvelle couleur.';
var atelier = (function () {
  var cv = $('#papier'), ctx = cv.getContext('2d'), PAPIER = '#fffdf6';
  var couleur = PC.bleu, taille = 22, gomme = false, trait = null, piles = [], vide = true;
  function blanc() { ctx.fillStyle = PAPIER; ctx.fillRect(0, 0, cv.width, cv.height); vide = true; }
  function pos(e) { var r = cv.getBoundingClientRect(); return { x: (e.clientX - r.left) * cv.width / r.width, y: (e.clientY - r.top) * cv.height / r.height }; }
  // pour annuler : une copie de la feuille dans un autre canvas (bien plus rapide au toucher que de relire tous ses points)
  function memo() {
    try {
      var c = piles.length >= 6 ? piles.shift() : document.createElement('canvas');
      c.width = cv.width; c.height = cv.height; c.getContext('2d').drawImage(cv, 0, 0); c.vide = vide; piles.push(c);
    } catch (e) { /* pas d'annulation */ }
  }
  function style() { ctx.strokeStyle = ctx.fillStyle = gomme ? PAPIER : C.hex(couleur); ctx.lineCap = ctx.lineJoin = 'round'; }
  cv.addEventListener('pointerdown', function (e) {
    if (e.button) return; e.preventDefault();
    try { cv.setPointerCapture(e.pointerId); } catch (x) { /* souris synthétique */ }
    memo(); var p = pos(e); trait = { id: e.pointerId, x: p.x, y: p.y, mx: p.x, my: p.y, l: taille };
    style(); ctx.beginPath(); ctx.arc(p.x, p.y, taille / 2, 0, 6.3); ctx.fill(); vide = false;
  });
  function tracer(e) {
    var p = pos(e), mx = (trait.x + p.x) / 2, my = (trait.y + p.y) / 2, d = Math.hypot(p.x - trait.x, p.y - trait.y);
    // le pinceau s'affine un peu quand il va vite, comme un vrai
    trait.l += ((gomme ? taille : taille * borne(1.15 - d / 160, 0.55, 1.15)) - trait.l) * 0.3;
    style(); ctx.lineWidth = trait.l; ctx.beginPath(); ctx.moveTo(trait.mx, trait.my); ctx.quadraticCurveTo(trait.x, trait.y, mx, my); ctx.stroke();
    trait.x = p.x; trait.y = p.y; trait.mx = mx; trait.my = my;
  }
  // le doigt va plus vite que l'écran : on trace tous les points reçus entre deux images, la ligne reste ronde même sur une tablette lente
  cv.addEventListener('pointermove', function (e) {
    if (!trait || e.pointerId !== trait.id) return;
    var tous = e.getCoalescedEvents ? e.getCoalescedEvents() : [];
    if (tous.length > 1) tous.forEach(tracer); else tracer(e);
  }, { passive: true });
  function fin(e) { if (trait && e.pointerId === trait.id) trait = null; }
  cv.addEventListener('pointerup', fin); cv.addEventListener('pointercancel', fin);

  function palette() {
    var h = '', toutes = C.ORDRE.map(function (k) { var r = {}; r[k] = 1; return r; }).concat(mem.palette);
    toutes.forEach(function (r, j) {
      var c = C.peinture(r), nom = j < 5 ? C.ORDRE[j] : C.nom(c);
      h += '<button type="button" data-j="' + j + '" style="--c:' + C.hex(c) + '" aria-label="Peindre en ' + nom + '" aria-pressed="' + (!gomme && C.hex(c) === C.hex(couleur)) + '"><span>' + nom + '</span></button>';
    });
    $('#palette').innerHTML = h;
    [].forEach.call($('#palette').children, function (b, j) {
      b.addEventListener('click', function () { couleur = C.peinture(toutes[j]); gomme = false; son.clic(); marquer(); });
    });
    marquer();
  }
  function marquer() {
    [].forEach.call($('#palette').children, function (b) { b.setAttribute('aria-pressed', String(!gomme && b.style.getPropertyValue('--c') === C.hex(couleur))); });
    [].forEach.call(document.querySelectorAll('#pinceaux [data-taille]'), function (b) { b.setAttribute('aria-pressed', String(+b.dataset.taille === taille)); b.style.setProperty('--c', gomme ? '#c9c2b4' : C.hex(couleur)); });
    $('#gomme').setAttribute('aria-pressed', String(gomme));
  }
  [].forEach.call(document.querySelectorAll('#pinceaux [data-taille]'), function (b) { b.addEventListener('click', function () { taille = +b.dataset.taille; son.clic(); marquer(); }); });
  $('#gomme').addEventListener('click', function () { gomme = !gomme; son.clic(); marquer(); });
  $('#annuler').addEventListener('click', function () { var i = piles.pop(); if (i) { ctx.drawImage(i, 0, 0); vide = !!i.vide; son.clic(); } });
  var surEffacer = 0;
  $('#effacer').addEventListener('click', function () {
    var b = this;
    if (vide) return;
    if (!surEffacer) { b.textContent = fr('Effacer ? Touche encore'); dire('Tu veux tout effacer ? Touche encore le même bouton.'); surEffacer = setTimeout(function () { surEffacer = 0; b.textContent = 'Tout effacer'; }, 3000); return; }
    clearTimeout(surEffacer); surEffacer = 0; b.textContent = 'Tout effacer'; memo(); blanc(); son.vide();
  });
  $('#sauver').addEventListener('click', function () {
    if (vide) { annonce('Peins d’abord quelque chose !'); return; }
    if (dessins.length >= 12) { annonce('Ta galerie est pleine : efface un dessin dans « Mes dessins ».'); return; }
    var petit = document.createElement('canvas'); petit.width = 900; petit.height = 600; petit.getContext('2d').drawImage(cv, 0, 0, 900, 600);
    dessins.push({ d: petit.toDataURL('image/jpeg', 0.8), t: Date.now() });
    if (noterDessins()) { son.bravo(); annonce('Dessin gardé ! Retrouve-le dans « Mes dessins ».'); var r = cv.getBoundingClientRect(); fete.gerbe(r.left + r.width / 2, r.top + r.height / 2, ARC, 30); }
    else { dessins.pop(); annonce('Il n’y a plus de place : efface un dessin dans « Mes dessins ».'); }
  });
  $('#voir').addEventListener('click', galerie);
  $('#fermer').addEventListener('click', function () { $('#galerie').hidden = true; $('#voir').focus(); });
  function galerie() {
    var ul = $('#dessins'); ul.innerHTML = ''; $('#galerieVide').hidden = !!dessins.length;
    dessins.forEach(function (d, j) {
      var li = document.createElement('li'), jour = new Date(d.t);
      li.innerHTML = '<img alt="Dessin du ' + jour.getDate() + '/' + (jour.getMonth() + 1) + '" src="' + d.d + '"><div><button type="button" class="reprendre">Reprendre</button><button type="button" class="jeter">Effacer</button></div>';
      li.querySelector('.reprendre').addEventListener('click', function () {
        var im = new Image(); im.onload = function () { memo(); ctx.drawImage(im, 0, 0, cv.width, cv.height); vide = false; }; im.src = d.d; $('#galerie').hidden = true;
      });
      li.querySelector('.jeter').addEventListener('click', function () {
        if (this.dataset.sur) { dessins.splice(dessins.indexOf(d), 1); noterDessins(); galerie(); } else { this.dataset.sur = 1; this.textContent = fr('Sûr ? Touche encore'); dire('Tu veux effacer ce dessin ? Touche encore le même bouton.'); }
      });
      ul.appendChild(li);
    });
    $('#galerie').hidden = false; $('#fermer').focus();
  }
  blanc();
  return { ouvrir: function (c) { if (c) { couleur = c; gomme = false; } palette(); montrer('atelier'); etat.dit = ATELIER; dire(etat.dit); } };
})();

var tAnnonce = 0;
function annonce(txt) {
  var t = $('#annonce'); if (!t) { t = document.createElement('p'); t.id = 'annonce'; t.setAttribute('role', 'status'); document.body.appendChild(t); }
  txt = fr(txt); t.textContent = txt; t.classList.remove('vu'); void t.offsetWidth; t.classList.add('vu'); dire(txt);
  clearTimeout(tAnnonce); tAnnonce = setTimeout(function () { t.classList.remove('vu'); }, 3600);
}

// fabriquer une couleur pour l'atelier : le labo sans défi
function ouvrirLibre() {
  toutArreter(); etat.mode = 'libre'; etat.defi = null; etat.recette = {}; etat.cap = 8; etat.erreurs = 0;
  montrer('labo');
  var labo = $('#labo'); labo.dataset.mode = 'libre'; labo.dataset.age = 7; document.body.dataset.mode = 'libre';
  $('#poste').hidden = true; $('#outils').hidden = $('#etagere').hidden = false; delete labo.dataset.genre; majPaliers();
  $('#bol').hidden = false; $('#ecran').hidden = true; $('#cible').hidden = true; $('#jauge').hidden = true; $('#indices').innerHTML = '';
  $('#valider').hidden = true; $('#vider').hidden = false; $('#puces').hidden = false; $('#garder').hidden = false; aide('');
  bol.taille(); bol.regler({}, 8, true); pots(D.TOUS); peau(NEUTRE); majOutils();
  consigne('Invente ta couleur ! Touche les pots, regarde Léon, puis garde-la pour peindre.');
}

/* ───────────── branchements ───────────── */
function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', String(!mem.son)); b.setAttribute('aria-label', mem.son ? 'Couper le son' : 'Remettre le son'); }
function init() {
  $('#leon').innerHTML = leon('xMinYMax meet');
  $('#heros').innerHTML = '<div class="grand">' + leon() + '</div>' + ARC.map(function (c, i) { return '<span class="eclab e' + i + '" style="--c:' + C.hex(c) + '">' + tache() + '</span>'; }).join('');
  // « des couleurs » : une lettre, une peinture
  var mot = $('#mot'), lettres = window.Langues && Langues.active ? Langues.t(mot.textContent) : mot.textContent, n = 0;
  mot.setAttribute('translate', 'no'); mot.setAttribute('aria-label', lettres); mot.innerHTML = lettres.split('').map(function (l) {
    return l === ' ' ? ' ' : '<i aria-hidden="true" style="--c:' + C.hex(ARC[n % ARC.length]) + ';--d:' + (n++ * 0.07) + 's">' + l + '</i>';
  }).join('');
  var k = 0; $('#heros').style.setProperty('--peau', C.hex(ARC[3]));
  setInterval(function () { if (etat.ecran === 'accueil' && !document.hidden) $('#heros').style.setProperty('--peau', C.hex(ARC[k++ % ARC.length])); }, 2200);

  [].forEach.call(document.querySelectorAll('.age[data-age]'), function (b) { b.addEventListener('click', function () { audio(); son.clic(); ouvrirSerie(serieDe(+b.dataset.age)); }); });
  $('#plusFacile').addEventListener('click', function () { audio(); son.clic(); ouvrirSerie(etat.age === 9 ? 7 : 4); });
  $('#plusDifficile').addEventListener('click', function () { audio(); son.clic(); ouvrirSerie(etat.age === 4 ? 7 : 9); });
  $('#versAtelier').addEventListener('click', function () { audio(); son.clic(); atelier.ouvrir(); });
  $('#maison').addEventListener('click', function () {
    son.clic(); var libre = etat.ecran === 'labo' && etat.mode === 'libre'; toutArreter();
    if (libre) atelier.ouvrir(); else { montrer('accueil'); dire(ditAccueil()); }
  });
  $('#redire').hidden = !PARLE;
  // réécouter : toujours la consigne, puis l'aide si elle est affichée
  $('#redire').addEventListener('click', function () {
    audio();
    if (etat.ecran === 'accueil') dire(ditAccueil());
    else dire(etat.dit || $('#consigne').textContent + ($('#aide').hidden ? '' : ' ' + $('#aide').textContent) + (etat.mode === 'lumiere' ? ' ' + $('#indices').textContent : ''));
  });
  $('#son').addEventListener('click', function () { mem.son = !mem.son; noter(); majSon(); if (!mem.son) taire(); else son.clic(); });
  $('#valider').addEventListener('click', function () { if (!etat.occupe) juger(); });
  $('#vider').addEventListener('click', vider);
  $('#puces').addEventListener('click', function (e) { var b = e.target.closest('button[data-pig]'); if (b) retirer(b.dataset.pig); });
  $('#garder').addEventListener('click', function () {
    if (!total(etat.recette)) return;
    var c = C.peinture(etat.recette); retenir(etat.recette); noter(); son.bravo();
    var o = bol.centre(); fete.gerbe(o.x, o.y, [c], 30); toutArreter(); atelier.ouvrir(c);
  });
  $('#suivant').addEventListener('click', suivant);
  $('#rejouer').addEventListener('click', function () { son.clic(); ouvrirSerie(etat.age); });
  $('#finAtelier').addEventListener('click', function () { son.clic(); atelier.ouvrir(); });
  $('#fabriquer').addEventListener('click', function () { son.clic(); ouvrirLibre(); });
  window.addEventListener('resize', function () { fete.taille(); if (etat.ecran === 'labo') { bol.taille(); tailleEcran(); majOutils(); } }, { passive: true });
  window.addEventListener('pagehide', taire);
  document.addEventListener('visibilitychange', function () { if (document.hidden) taire(); else lancerBoucle(); });
  document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
  if (PARLE) { choisirVoix(); try { if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); } catch (e) { /* tant pis */ } }
  fete.taille(); majSon();
  // pour les essais automatiques : ?age=7&defi=6 ouvre directement un défi
  var q = /[?&]age=([479])(?:&defi=(\d+))?/.exec(location.search);
  if (q) { if (q[2]) mem.ou[q[1]] = borne(+q[2] - 1, 0, D[q[1]].length - 1); ouvrirSerie(+q[1]); }
}
init();
})();
