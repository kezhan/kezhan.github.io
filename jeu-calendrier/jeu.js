// La ronde du temps : le jeu. Deux parcours (4 ans, 7 ans), et deux de plus pour un joueur choisi : les premières images (petits.js) et les grands calculs (grands.js) ; chaque étape tire ses questions au sort.
// Une étape se gagne en remplissant ses étoiles. Une erreur ouvre une explication, puis une nouvelle question arrive :
// pour les questions à choix, une étoile déjà gagnée repart ; une suite courte à ranger reprend du début. On ne réussit donc pas
// en tapant au hasard : l'explication reste affichée plus longtemps quand les erreurs s'enchaînent, et marteler l'écran ne répond à rien.
(function () {
'use strict';
var D = window.Dates, P = window.Petits, G = window.Grands, Ds = window.Dessin, J = D.JOURS, M = D.MOIS, S = D.SAISONS;
var $ = function (s) { return document.querySelector(s); };
var CALME = Ds.CALME;
function alea() { return Math.random(); }
function ent(a, b) { return D.ent(alea, a, b); }
function pris(t) { return D.pris(alea, t); }
function melange(t) { return D.melange(alea, t); }
function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
// à un joueur, jamais « 4 ans » ni « 7 ans » en chiffres : ce serait pris pour son âge ou pour un niveau
function nomme(t) { t = String(t); return joueur() ? t.replace(/(^|\D)([47])([ \u00a0]ans)/g, function (x, a, n, b) { return a + (n === '4' ? 'quatre' : 'sept') + b; }) : t; }
// typographie française : une espace insécable avant ? ! : ; et à l'intérieur des guillemets (jamais dans une balise)
function typo(t) { return nomme(t).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
function sansBalises(t) { return nomme(t).replace(/<sup>er<\/sup>/g, 'er').replace(/<sup>e<\/sup>/g, 'e').replace(/<[^>]+>/g, '').replace(/−/g, ' moins ').replace(/×/g, ' fois '); }

/* ───────── ce qui est gardé dans le navigateur ───────── */
var CLE = 'ronde-du-temps', mem = { son: true, fait: { 4: [], 7: [] } };   // les séries 3 et 9 s'ajoutent à la première réussite : { 3: { journuit: true }, 9: { semaines: true } }
try {
  var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
  // on ne garde que ce qui a du sens : un son vrai ou faux, et pour chaque âge une liste de vrai/faux pas plus longue que le parcours
  if (lu && typeof lu === 'object') { if (lu.son === false) mem.son = false; if (lu.fait && typeof lu.fait === 'object') [4, 7].forEach(function (a) { if (Array.isArray(lu.fait[a])) mem.fait[a] = lu.fait[a].slice(0, a === 4 ? 10 : 12).map(function (x) { return x === true; }); });
    if (lu.fait && typeof lu.fait === 'object') [[3, P], [9, G]].forEach(function (z) { var f = lu.fait[z[0]]; if (f && typeof f === 'object' && !Array.isArray(f)) z[1].ETAPES.forEach(function (e) { if (f[e.id] === true) (mem.fait[z[0]] = mem.fait[z[0]] || {})[e.id] = true; }); });
  }
} catch (e) { /* navigation privée : on joue sans mémoire */ }
function noter() { try { localStorage.setItem(CLE, JSON.stringify(mem)); } catch (e) { /* tant pis */ } }

/* ───────── sons et voix ───────── */
var ac = null, voix = null, voixConnues = false;
function audio() {
  if (!mem.son) return null;
  try { if (!ac) { var A = window.AudioContext || window.webkitAudioContext; if (!A) return null; ac = new A(); } if (ac.state === 'suspended') ac.resume(); } catch (e) { ac = null; }
  return ac;
}
function note(f, quand, duree, type, vol, glisse) {
  var a = audio(); if (!a) return;
  try {
    var o = a.createOscillator(), g = a.createGain(), t = a.currentTime + (quand || 0);
    o.type = type || 'sine'; o.frequency.setValueAtTime(f, t);
    if (glisse) o.frequency.exponentialRampToValueAtTime(glisse, t + duree);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.2, t + 0.015); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
    o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.05);
  } catch (e) { /* pas de son */ }
}
var GAMME = [523.25, 587.33, 659.25, 698.46, 783.99, 880, 987.77, 1046.5, 1174.66, 1318.51, 1396.91, 1567.98];
var son = {
  clic: function () { note(520, 0, 0.07, 'triangle', 0.1); },
  pose: function (i) { note(GAMME[(i || 0) % 12], 0, 0.28, 'triangle', 0.2); },
  oui: function () { note(659, 0, 0.14, 'triangle', 0.18); note(988, 0.1, 0.26, 'triangle', 0.18); },
  oups: function () { note(392, 0, 0.18, 'sine', 0.14); note(311, 0.16, 0.3, 'sine', 0.14); },
  bravo: function () { [523, 659, 784, 1047, 1319].forEach(function (f, i) { note(f, i * 0.09, 0.32, 'triangle', 0.18); }); note(2093, 0.5, 0.5, 'sine', 0.07); },
  fanfare: function () { [523, 523, 659, 784, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.14, 0.3, 'triangle', 0.18); }); },
  chanson: function (nb) { for (var i = 0; i < (nb || 7); i++) note(GAMME[i], i * 0.42, 0.36, 'triangle', 0.14); },
  souffle: function () { note(900, 0, 0.5, 'sine', 0.05, 200); }
};
function choisirVoix() {
  if (!window.speechSynthesis) return;
  try {
    var l = window.Langues && Langues.active ? Langues.langue : 'fr', toutes = speechSynthesis.getVoices(), v = toutes.filter(function (x) { return x.lang.slice(0, 2).toLowerCase() === l; });      // la voix de la langue choisie : langues.js traduit ce qu'on dit
    voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
    voixConnues = toutes.length > 0;
  } catch (e) { voix = null; voixConnues = false; }
  majIndice();
}
// Le jeu peut-il parler français ? Non si le son est coupé, si le navigateur n'a pas de synthèse vocale,
// ou s'il n'a aucune voix française (une voix anglaise qui lit du français, c'est incompréhensible : on se tait).
function muet() { return !mem.son || !window.speechSynthesis || !window.SpeechSynthesisUtterance || !voix; }
// À 4 ans, sans voix, la consigne écrite ne suffit pas : un petit dessin dans la consigne montre ce qu'il faut chercher.
function majIndice() {
  var e = $('#indice'), q = etat && etat.q; if (!e) return;
  var h = etat.age === 4 && etat.ecran === 'jeu' && q && q.indice && muet() ? q.indice : '';
  if (e.innerHTML !== h && !(h && e.firstChild && e.dataset.q === String(etat.nq))) { e.innerHTML = h; e.dataset.q = String(etat.nq); }
  e.hidden = !h;
}
var direT = 0, ditEcran = '';   // ditEcran : ce que le bouton « réécouter » redit hors d'une question
var tourVoix = 0;
function eteindre() { [].forEach.call(document.querySelectorAll('.lue'), function (e) { e.classList.remove('lue'); }); }
function direSuite(l, ici) {
  try {
    var u = new SpeechSynthesisUtterance(sansBalises(l[0].t)); u.lang = 'fr-FR'; u.rate = 0.9; u.pitch = 1.08; if (voix) u.voice = voix;
    u.onend = function () { if (ici !== tourVoix) return; eteindre(); if (l[1]) { if (l[1].e) l[1].e.classList.add('lue'); direSuite(l.slice(1), ici); } };
    speechSynthesis.speak(u);
  } catch (e) { eteindre(); }
}
function taire() { tourVoix++; eteindre(); clearTimeout(direT); if (window.speechSynthesis) { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } } }
// retard : le temps qu'un petit bruit se termine, pour que la voix ne passe pas dessus
// suite : les réponses à lire ensuite, [{ t: texte, e: élément }] ; chacune s'éclaire pendant qu'on la dit
function dire(txt, force, retard, suite) {
  taire();
  if (retard) { direT = setTimeout(function () { dire(txt, force, 0, suite); }, retard); return; }
  if (document.hidden) return;
  if (!mem.son || !window.speechSynthesis || !window.SpeechSynthesisUtterance || (!parlant() && !force)) return;
  if (voixConnues && !voix) return;   // des voix, mais aucune française
  try {
    var u = new SpeechSynthesisUtterance(sansBalises(txt));
    u.lang = 'fr-FR'; u.rate = 0.9; u.pitch = 1.08; if (voix) { try { u.voice = voix; } catch (e) { /* la langue suffira */ } }
    if (suite && suite.length) { var ici = tourVoix; u.onend = function () { if (ici !== tourVoix) return; eteindre(); if (suite[0].e) suite[0].e.classList.add('lue'); direSuite(suite, ici); }; }
    speechSynthesis.speak(u);
  } catch (e) { /* pas de voix : les images et le texte suffisent */ }
}

/* ───────── l'état, les minuteries, la fête ───────── */
var etat = { age: 4, serie: 4, i: 0, etoiles: 0, q: null, nq: 0, occupe: false, ecran: 'accueil', ctx: {}, fautes: 0, suite: 0, arme: 0 };
var minuteries = [];
function plusTard(f, ms) { var t = setTimeout(function () { minuteries.splice(minuteries.indexOf(t), 1); f(); }, ms); minuteries.push(t); }
function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; etat.occupe = false; taire(); }
var fete = (function () {
  var cv = $('#fete'), c = cv.getContext('2d'), ps = [], tourne = false, avant = 0;
  function taille() { cv.width = window.innerWidth; cv.height = window.innerHeight; }
  function tour(ts) {
    var dt = Math.min(0.05, (ts - avant) / 1000); avant = ts;
    c.clearRect(0, 0, cv.width, cv.height);
    ps = ps.filter(function (p) { return p.vie > 0 && p.y < cv.height + 30; });
    ps.forEach(function (p) {
      p.vy += 620 * dt; p.x += p.vx * dt; p.y += p.vy * dt; p.a += p.va * dt; p.vie -= dt;
      c.save(); c.translate(p.x, p.y); c.rotate(p.a); c.globalAlpha = Math.min(1, p.vie * 2); c.fillStyle = p.c; c.fillRect(-p.t / 2, -p.t / 3, p.t, p.t * 0.66); c.restore();
    });
    if (ps.length) requestAnimationFrame(tour); else { tourne = false; c.clearRect(0, 0, cv.width, cv.height); }
  }
  window.addEventListener('resize', taille); taille();
  return { gerbe: function (x, y, nb) {
    if (CALME.matches) return;
    for (var i = 0; i < (nb || 40); i++) { var a = -Math.PI / 2 + (Math.random() - 0.5) * 2.2, v = 260 + Math.random() * 420; ps.push({ x: x, y: y, vx: Math.cos(a) * v, vy: Math.sin(a) * v, a: Math.random() * 6, va: (Math.random() - 0.5) * 12, t: 8 + Math.random() * 8, c: pris(Ds.COUL_JOURS), vie: 1.6 + Math.random() }); }
    if (!tourne) { tourne = true; avant = performance.now(); requestAnimationFrame(tour); }
  } };
})();

/* ───────── le niveau du joueur (voir « le niveau » dans joueurs/joueurs.js) ─────────
 * Quatre séries, 3, 4, 7 et 9 : la première et la dernière ne s'ouvrent qu'avec un joueur, derrière les deux portes habituelles.
 * etat.serie est la série jouée ; etat.age reste 4 (rien à lire, tout est dit) ou 7. Sans joueur, rien de tout cela ne sert. */
var JR = window.Joueurs, SERIES = [3, 4, 7, 9];
function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
function cran() { return joueur() ? JR.difficulte() : 0; }
function jeune() { var j = joueur(); return !!j && +j.age < 6; }       // un bon niveau, mais pas encore l'âge de lire
function parlant() { return etat.age === 4 || jeune(); }
function cleEtape(serie, i) { return ETAPES[serie][i].id || i; }
function estFait(serie, i) { return !!(mem.fait[serie] && mem.fait[serie][cleEtape(serie, i)]); }
function finie(serie) { return ETAPES[serie].every(function (e, i) { return estFait(serie, i); }); }
function grands() { return cran() >= 8.8 || finie(7) || cran() >= 8.2 && !!mem.fait[9]; }      // une fois ouverte, une petite baisse ne la referme pas
function choisirPorte(p) { return !joueur() ? p : p === 4 && cran() < 4 && !finie(3) ? 3 : p === 7 && grands() ? 9 : p; }
function conseillee() { return choisirPorte(+document.documentElement.getAttribute('data-palier') || (cran() < 6 ? 4 : 7)); }
function choisirSerie(x) { etat.serie = x; etat.age = x < 5 ? 4 : 7; document.body.dataset.age = etat.age; document.body.dataset.serie = x; }
// Combien d'étapes sont ouvertes d'avance. Le moteur garde un seul compte par porte : les deux séries d'une même porte forment donc une seule échelle.
var NIVEAUX = { 3: P.NIVEAUX, 4: [4, 4, 4.2, 4.4, 4.6, 4.8, 5, 5.2, 5.4, 5.6], 7: [6, 6.2, 6.4, 6.6, 6.8, 7, 7.1, 7.2, 7.4, 7.5, 7.6, 7.8], 9: G.NIVEAUX }, ouvertes = {};
function avance() {
  if (!joueur()) return 0;
  var bas = etat.age === 4, avant = etat.serie === 9 ? NIVEAUX[7].length : etat.serie === 4 ? NIVEAUX[3].length : 0;
  if (document.documentElement.getAttribute('data-palier') === String(etat.age)) ouvertes[etat.age] = JR.avance(bas ? NIVEAUX[3].concat(NIVEAUX[4]) : NIVEAUX[7].concat(NIVEAUX[9]));
  return Math.max(0, Math.min(ETAPES[etat.serie].length - 1, (ouvertes[etat.age] || 0) - avant));
}
// l'étape proposée : la première à faire, à partir de celles qui conviennent au joueur ; -1 quand tout est réussi
function proposee() {
  var n = avance(), nb = ETAPES[etat.serie].length;
  for (var k = 0; k < nb; k++) if (!estFait(etat.serie, (n + k) % nb)) return (n + k) % nb;
  return -1;
}
// Une question, un seul avis au moteur : faux dès la première erreur, vrai si elle est réussie du premier coup ; jamais dans une étape déjà réussie.
function juge(ok) {
  if (etat.juge === etat.nq || !joueur() || estFait(etat.serie, etat.i)) return;
  etat.juge = etat.nq; JR.resultat(ok);
}
function majSeries() {
  var i = SERIES.indexOf(etat.serie), j = joueur(), a = $('#plusFacile'), b = $('#plusDifficile');
  a.hidden = !j || i < 1; b.hidden = !j || i > 2 || !(i === 0 || finie(etat.serie) || SERIES.indexOf(conseillee()) > i);
}

/* ───────── petits morceaux d'écran ───────── */
var ABR = ['lun.', 'mar.', 'mer.', 'jeu.', 'ven.', 'sam.', 'dim.'];
function calendrier(c, o) {
  o = o || {};
  var h = '<div class="cal' + (o.petit ? ' petit' : '') + '" data-m="' + c.m + '"><div class="cal-titre">' + M[c.m - 1] + ' ' + c.a + '</div><div class="cal-grille">', vide = D.jourSemaine(c.a, c.m, 1), n = D.joursDuMois(c.a, c.m), j;
  for (j = 0; j < 7; j++) h += '<span class="cal-jour' + (j > 4 ? ' we' : '') + '" title="' + J[j] + '">' + (o.initiales ? ABR[j].charAt(0).toUpperCase() : ABR[j]) + '</span>';
  for (j = 0; j < vide; j++) h += '<span></span>';
  for (j = 1; j <= n; j++) h += o.cliquable ? '<button type="button" class="case" data-j="' + j + '" aria-label="' + D.ecrire({ a: c.a, m: c.m, j: j }) + '">' + j + '</button>' : '<span class="case" data-j="' + j + '">' + j + '</span>';
  return h + '</div></div>';
}
function marquer(mois, jours, cl) { (jours || []).forEach(function (j) { var e = $('#scene .cal[data-m="' + mois + '"] .case[data-j="' + j + '"]'); if (e) e.classList.add(cl); }); }
function bulle(t, o) { return '<div class="bulle"><span class="petit-timi">' + Ds.timi(o) + '</span>' + (t ? '<p>' + t + '</p>' : '') + '</div>'; }
function paysage() {
  function arbre(x, y, r) { return '<g transform="translate(' + x + ' ' + y + ')"><rect x="-4" y="-4" width="8" height="30" rx="3" fill="#8a5a3c"/><circle cy="-14" r="' + r + '" fill="#4fb36b"/><circle cx="' + (-r * 0.35) + '" cy="' + (-14 - r * 0.3) + '" r="' + (r * 0.45) + '" fill="#6cc784"/></g>'; }
  return '<svg class="paysage" viewBox="0 0 1000 300" preserveAspectRatio="xMidYMax slice" aria-hidden="true"><circle cx="110" cy="62" r="32" fill="#ffd23f"/><circle cx="110" cy="62" r="44" fill="#ffd23f" opacity=".3"/>' +
    '<path d="M0 300V200Q180 120 380 190T760 180T1000 160V300z" fill="#a9e3a1"/>' + arbre(455, 168, 24) + arbre(650, 160, 20) + arbre(905, 150, 26) + arbre(215, 150, 18) +
    '<path d="M0 300V244Q250 200 500 236T1000 222V300z" fill="#86d38f"/></svg>' +
    '<svg class="nuage n1" viewBox="0 0 110 50" aria-hidden="true"><g fill="#fff"><ellipse cx="50" cy="32" rx="50" ry="17"/><ellipse cx="70" cy="19" rx="30" ry="19"/></g></svg><svg class="nuage n2" viewBox="0 0 120 50" aria-hidden="true"><g fill="#fff"><ellipse cx="62" cy="33" rx="58" ry="17"/><ellipse cx="37" cy="20" rx="32" ry="20"/></g></svg>';
}
function grandTimi(o) { return '<div class="grand-timi">' + Ds.timi(o) + '</div>'; }
function ephemeride(f) {
  var noms = { '-2': 'avant-hier', '-1': 'hier', '0': 'aujourd’hui', '1': 'demain', '2': 'après-demain' }, h = '<div class="ephe">', a = Math.min(0, f.n), b = Math.max(0, f.n);
  if (Math.abs(f.n) === 1) { a = -1; b = 1; }
  for (var k = a; k <= b; k++) {
    var p = f.b.split(' ');
    h += '<div class="feuille' + (k === 0 ? ' ici' : '') + (k === f.n ? ' cible' : '') + '"><b>' + noms[k] + '</b>' + (k === 0 ? '<span class="js">' + p[0] + '</span><span class="nb">' + p[1] + '</span><span class="ms">' + p[2] + ' ' + p[3] + '</span>' : '<span class="nb">' + (k === f.n ? '?' : '') + '</span>') + '</div>';
  }
  return h + '</div>';
}
function escalier() {
  var l = [['un jour', 8], ['une semaine', 20], ['un mois', 38], ['une saison', 62], ['une année', 100]];
  return '<div class="escalier">' + l.map(function (x, i) { return '<div><i style="--l:' + x[1] + ';background:' + Ds.COUL_JOURS[i + 1] + '"></i><span>' + x[0] + '</span></div>'; }).join('') + '</div>';
}
function friseVie(n, marques) {
  var h = '<div class="frise"><div class="ligne">';
  for (var a = n; a <= n + 9; a++) h += '<div class="an' + (a === n ? ' naissance' : '') + (marques && marques.indexOf(a) >= 0 ? ' marque' : '') + '"><i></i><span>' + a + '</span>' + (a === n ? '<em>naissance</em>' : '') + '</div>';
  return h + '</div></div>';
}
function etoileSVG() { return '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 2.5l2.9 6.2 6.6.8-4.9 4.6 1.3 6.6L12 17.4l-5.9 3.3 1.3-6.6L2.5 9.5l6.6-.8z"/></svg>'; }

/* ───────── fabriquer les questions ───────── */
var MOM = [
  { nom: 'matin', le: 'le matin', ciel: 'le soleil se lève', fait: 'Timi prend son petit déjeuner' },
  { nom: 'midi', le: 'le midi', ciel: 'le soleil est tout en haut du ciel', fait: 'Timi mange son déjeuner' },
  { nom: 'soir', le: 'le soir', ciel: 'le soleil se couche', fait: 'Timi lit une histoire en pyjama' },
  { nom: 'nuit', le: 'la nuit', ciel: 'il fait noir, on peut voir la lune et les étoiles', fait: 'Timi dort' }
];
var SAI = [
  { le: 'le printemps', au: 'au printemps', signe: 'les fleurs poussent et les oiseaux chantent' },
  { le: 'l’été', au: 'en été', signe: 'il fait chaud et le soleil brille fort' },
  { le: 'l’automne', au: 'en automne', signe: 'les feuilles deviennent orange et tombent' },
  { le: 'l’hiver', au: 'en hiver', signe: 'il fait froid et la neige peut tomber' }
];
function autre(c, n, cle) { cle = cle || 'dernier'; var v; do { v = ent(0, n - 1); } while (v === c[cle]); c[cle] = v; return v; }
function ordre(o) { o.type = 'ordre'; o.fait = o.fixe || 0; o.cartes = melange(o.items.slice(o.fixe || 0)); return o; }

/* ---- 4 ans ---- */
var E4 = [
  { t: 'Matin, midi, soir, nuit', n: 4, retenir: 'Le matin, le soleil se lève. À midi, il est tout en haut. Le soir, il se couche. La nuit, il fait noir : on peut voir la lune et les étoiles.',
    tirer: function (k, c) {
      var m = autre(c, 4);
      return { type: 'choix', forme: 'cartes', colonnes: 2, texte: 'Touche <b>' + MOM[m].le + '</b>.', dit: (k === 0 && !c.vu ? 'Voici la journée de Timi. ' : '') + 'Touche ' + MOM[m].le + ' : ' + MOM[m].ciel + '.',
        indice: Ds.moment(m, 'ciel'), aideImg: Ds.moment(m, 'tout'),
        options: melange([0, 1, 2, 3]).map(function (i) { return { img: Ds.moment(i, 'tout'), t: MOM[i].nom, ok: i === m, aide: 'Tu as touché ' + MOM[i].le + ' : ' + MOM[i].ciel + ' et ' + MOM[i].fait + '. Cherche ' + MOM[m].le + ' : ' + MOM[m].ciel + '.' }; }) };
    } },
  { t: 'La journée de Timi', n: 4, retenir: 'On prend le petit déjeuner le matin, on déjeune à midi, on met son pyjama le soir et on dort la nuit.',
    tirer: function (k, c) {
      var m = autre(c, 4), quoi = ['Timi se réveille et prend son petit déjeuner.', 'C’est le milieu de la journée : Timi mange son déjeuner.', 'Timi a mis son pyjama. Il lit une histoire avant d’aller au lit.', 'Timi dort dans son lit.'][m];
      var pourquoi = ['On prend le petit déjeuner le matin, quand on se réveille.', 'On déjeune à midi, au milieu de la journée.', 'On met son pyjama le soir, avant d’aller dormir.', 'On dort la nuit, quand il fait tout noir.'][m];
      return { type: 'choix', colonnes: 2, scene: '<div class="cadre">' + Ds.moment(m, 'activite') + '</div>', texte: quoi + ' <b>C’est quel moment ?</b>', dit: quoi + ' C’est quel moment de la journée ?',
        aideImg: Ds.moment(m, 'ciel'),
        options: melange([0, 1, 2, 3]).map(function (i) { return { img: Ds.moment(i, 'ciel'), t: MOM[i].nom, ok: i === m, aide: 'Tu as touché ' + MOM[i].le + ' : ' + MOM[i].ciel + '. ' + pourquoi }; }) };
    } },
  { t: 'Range la journée', n: 2, retenir: 'La journée va toujours dans le même ordre : le matin, le midi, le soir, puis la nuit. Et le lendemain, ça recommence !',
    tirer: function (k) {
      return ordre({ forme: 'large', texte: 'Range la journée de Timi. <b>Touche ce qui vient en premier.</b>', dit: 'Range la journée de Timi. Touche ce qui vient en premier, puis la suite.',
        items: [0, 1, 2, 3].map(function (i) { return { id: i, img: Ds.moment(i, k ? 'ciel' : 'tout'), t: MOM[i].nom }; }),
        suite: function (i) { return ['', 'Et après le matin ?', 'Et après le midi ?', 'Et pour finir ?'][i]; },
        aideOrdre: function (att) { return ['La journée commence le matin, quand le soleil se lève.', 'Après le matin vient le midi : le soleil est tout en haut du ciel.', 'Après le midi vient le soir : le soleil se couche.', 'Après le soir vient la nuit : il fait noir.'][att.id]; } });
    } },
  { t: 'Avant, après', n: 4, retenir: 'Après le matin vient le midi, après le midi vient le soir, après le soir vient la nuit. Avant, c’est dans l’autre sens.',
    tirer: function (k, c) {
      var apres = k === 0 ? true : k === 1 ? false : alea() < 0.5, m = apres ? ent(0, 2) : ent(1, 3), bon = apres ? m + 1 : m - 1, mot = apres ? 'après' : 'avant';
      if (c.amv === m + mot) return this.tirer(k, c); c.amv = m + mot;
      var bande = '<div class="bande">' + [0, 1, 2, 3].map(function (i) { return '<div class="' + (i === m ? 'ici' : i === bon ? 'trou' : 'loin') + '" data-i="' + i + '">' + (i === m ? Ds.moment(i, 'ciel') : i === bon ? '<span>?</span>' : '') + '</div>'; }).join('<i>›</i>') + '</div>';
      var expl = apres ? ['Après le matin vient le midi : le soleil est tout en haut du ciel.', 'Après le midi vient le soir : le soleil se couche.', 'Après le soir vient la nuit : il fait noir.'][m]
        : ['', 'Avant le midi, il y a le matin : le soleil se lève.', 'Avant le soir, il y a le midi : le soleil est tout en haut du ciel.', 'Avant la nuit, il y a le soir : le soleil se couche.'][m];
      return { type: 'choix', forme: 'large', colonnes: 4, scene: bande, texte: 'Qu’est-ce qui vient juste <b>' + mot + '</b> ' + MOM[m].le + ' ?', dit: 'Regarde : c’est ' + MOM[m].le + '. Qu’est-ce qui vient juste ' + mot + ' ' + MOM[m].le + ' ?',
        revele: function () { var t = $('#scene .trou'); if (t) { t.innerHTML = Ds.moment(bon, 'ciel'); t.classList.add('trouve'); } },
        options: melange([0, 1, 2, 3]).map(function (i) { return { img: Ds.moment(i, 'ciel'), t: MOM[i].nom, ok: i === bon, aide: (i === m ? 'Ça, c’est ' + MOM[m].le + ' lui-même. ' : '') + expl }; }) };
    } },
  { t: 'La chanson des jours', n: 4, retenir: 'Les sept jours de la semaine : lundi, mardi, mercredi, jeudi, vendredi, samedi, dimanche. Puis une nouvelle semaine commence !',
    tirer: function (k, c) {
      var x = autre(c, 6) + 1, opts = melange([x].concat(melange([0, 1, 2, 3, 4, 5, 6].filter(function (i) { return i !== x && i !== x - 1; })).slice(0, 3)));
      var debut = J.slice(0, x).join(', '), premier = k === 0 && !c.vu;
      var train = '<div class="voie">' + paysage() + '<div class="train"><button type="button" id="chanson" aria-label="Écouter la chanson des jours">' + Ds.loco() + '<b>♪</b></button>' + J.map(function (n, i) { return '<span class="wag' + (i < x ? '' : i === x ? ' trou' : ' loin') + '" data-j="' + i + '">' + Ds.wagon(i, { vide: i >= x, q: i === x }) + '</span>'; }).join('') + '</div></div>';
      return { type: 'choix', forme: 'large', colonnes: 4, scene: train, chanson: premier, texte: maj(debut) + '… <b>et après ?</b>',
        dit: (premier ? 'Écoute les jours de la semaine : ' + J.join(', ') + '. À toi ! ' : '') + maj(debut) + '… et après ? ' + opts.slice(0, 3).map(function (i) { return J[i]; }).join(', ') + ' ou ' + J[opts[3]] + ' ?',
        revele: function () { var t = $('#scene .wag.trou'); if (t) { t.innerHTML = Ds.wagon(x); t.classList.add('trouve'); } },
        options: opts.map(function (i) { return { img: Ds.wagon(i), nu: true, dit: J[i], ok: i === x, aide: 'Après ' + J[x - 1] + ' vient ' + J[x] + '. Chante avec moi : ' + J.slice(0, x + 1).join(', ') + ' !' }; }) };
    } },
  { t: 'Hier, aujourd’hui, demain', n: 3, retenir: 'Hier, c’est le jour d’avant : il est déjà passé. Demain, c’est le jour d’après : il n’est pas encore arrivé.',
    tirer: function (k, c) {
      var a = autre(c, 5) + 1, quoi = k === 0 ? 1 : k === 1 ? -1 : pris([-1, 1]), bon = a + quoi, mot = quoi > 0 ? 'demain' : 'hier';
      var train = '<div class="voie">' + paysage() + '<div class="train touche">' + J.map(function (n, i) { return '<button type="button" class="wag' + (i === a ? ' ici' : '') + '" data-v="' + i + '" aria-label="' + n + '">' + (i === a ? '<span class="passager">' + Ds.timi() + '</span>' : '') + Ds.wagon(i) + '</button>'; }).join('') + '</div></div>';
      return { type: 'train', forme: 'large', scene: train, reponse: bon, texte: 'Aujourd’hui, c’est ' + J[a] + '. Touche <b>' + mot + '</b>.', dit: 'Aujourd’hui, c’est ' + J[a] + ' : Timi est sur son wagon. Touche le wagon de ' + mot + '.',
        juste: function (v) { return v === bon; }, perd: true, indice: Ds.fleche(quoi),
        revele: function () { var w = $('#scene .wag[data-v="' + bon + '"]'); if (w) w.classList.add('montre'); },
        aide: function (v) { return (v === a ? 'Ça, c’est aujourd’hui, ' + J[a] + '. ' : '') + (quoi > 0 ? 'Demain, c’est le jour juste après aujourd’hui. Après ' + J[a] + ' vient ' + J[bon] + '.' : 'Hier, c’est le jour juste avant aujourd’hui. Avant ' + J[a] + ', il y a ' + J[bon] + '.'); } };
    } },
  { t: 'Les quatre saisons', n: 4, retenir: 'Au printemps les fleurs poussent, en été il fait chaud, en automne les feuilles tombent, en hiver il fait froid.',
    tirer: function (k, c) {
      var s = autre(c, 4);
      return { type: 'choix', forme: 'cartes', colonnes: 2, texte: 'Touche <b>' + SAI[s].le + '</b>.', dit: 'Touche ' + SAI[s].le + ' : ' + SAI[s].signe + '.',
        indice: Ds.symbole(s), aideImg: Ds.saison(s),
        options: melange([0, 1, 2, 3]).map(function (i) { return { img: Ds.saison(i), t: S[i], ok: i === s, aide: 'Tu as touché ' + SAI[i].le + ' : ' + SAI[i].signe + '. ' + maj(SAI[s].au) + ', ' + SAI[s].signe + '.' }; }) };
    } },
  { t: 'Les habits des saisons', n: 4, retenir: 'Quand il fait froid, on met un manteau, un bonnet et une écharpe. Quand il fait chaud, un short et un chapeau. Quand il pleut, un ciré et des bottes. Et le soir, un pyjama !',
    debut: function (c) { c.cas = melange([0, 1, 2, 3]); },
    tirer: function (k, c) {
      var cas = [{ s: 3, h: 'hiver', dit: 'C’est l’hiver. Il neige et il fait très froid.' }, { s: 1, h: 'ete', dit: 'C’est l’été. Le soleil brille et il fait très chaud.' }, { s: 2, h: 'pluie', pluie: true, dit: 'C’est l’automne. Il pleut beaucoup.' }, { soir: true, h: 'pyjama', dit: 'C’est le soir. Timi va bientôt se coucher.' }];
      var x = cas[c.cas[k % 4]], vue = function (h) { return '<div class="cadre">' + (x.soir ? Ds.chambre(h) : Ds.saison(x.s, { pluie: x.pluie, timi: h })) + '</div>'; }, nom = { hiver: 'le manteau, le bonnet et l’écharpe', ete: 'le short et le chapeau de soleil', pluie: 'le ciré et les bottes de pluie', pyjama: 'le pyjama' }, quand = { hiver: 'c’est pour quand il fait froid', ete: 'c’est pour quand il fait chaud', pluie: 'c’est pour quand il pleut', pyjama: 'c’est pour aller dormir' };
      var il = { hiver: 'Quand il neige, il faut le manteau, le bonnet et l’écharpe pour rester bien au chaud.', ete: 'Quand il fait très chaud, on met un short et un chapeau pour se protéger du soleil.', pluie: 'Quand il pleut, il faut le ciré et les bottes pour rester au sec.', pyjama: 'Le soir, on met son pyjama pour aller dormir.' };
      return { type: 'choix', colonnes: 2, scene: vue(''), texte: x.dit + ' <b>Que doit mettre Timi ?</b>', dit: x.dit + ' Que doit mettre Timi ?',
        revele: function (gagne) { if (gagne) $('#scene').innerHTML = vue(x.h); }, aideImg: Ds.tenue(x.h),
        options: melange(['hiver', 'ete', 'pluie', 'pyjama']).map(function (h) { return { img: Ds.tenue(h), nu: true, etiquette: nom[h], ok: h === x.h, aide: maj(nom[h]) + ', ' + quand[h] + '. ' + il[x.h] }; }) };
    } },
  { t: 'La roue des saisons', n: 3, retenir: 'Les saisons tournent comme une roue : le printemps, l’été, l’automne, l’hiver… puis le printemps revient.',
    tirer: function (k, c) {
      var s0 = k === 0 ? 0 : c.s0 = (function () { var x; do { x = ent(1, 3); } while (x === c.s0); return x; })(), items = [0, 1, 2, 3].map(function (i) { var s = (s0 + i) % 4; return { id: s, img: Ds.saison(s), t: S[s] }; });
      return ordre({ rail: 'roue4', fixe: 1, colonnes: 3, perd: true, items: items, texte: 'La roue de l’année tourne. Après ' + SAI[s0].le + ', <b>qu’est-ce qui vient ?</b>', dit: 'La roue de l’année tourne. Voici ' + SAI[s0].le + '. Qu’est-ce qui vient après ?',
        suite: function (i) { return i < 4 ? 'Oui ! Et après ' + SAI[items[i - 1].id].le + ' ?' : ''; },
        aideOrdre: function (att) { return ['Après l’hiver vient le printemps : les fleurs poussent.', 'Après le printemps vient l’été : il fait chaud.', 'Après l’été vient l’automne : les feuilles tombent.', 'Après l’automne vient l’hiver : il fait froid.'][att.id]; } });
    } },
  { t: 'L’anniversaire', n: 3, retenir: 'Un anniversaire revient une fois par an, quand la roue de l’année a fait un tour. À chaque anniversaire, on a un an de plus !',
    debut: function (c) { c.age = ent(2, 4); },
    tirer: function (k, c) {
      var a = c.age + k, t = k === 0 ? 'C’est l’anniversaire de Timi ! Il a ' + a + ' ans. <b>Mets ' + a + ' bougies</b> sur son gâteau.' : 'La roue a fait un tour : un an a passé. L’an dernier, Timi avait ' + (a - 1) + ' ans. <b>Mets les bougies</b> de son nouvel anniversaire.';
      return { type: 'bougies', reponse: a, tour: k > 0, texte: t, dit: t + ' Appuie sur plus, puis sur le bouton vert.', juste: function (v) { return v === a; },
        aide: function (v) { return (k === 0 ? 'Timi a ' + a + ' ans : il faut ' + a + ' bougies. ' : 'À chaque anniversaire, on a un an de plus : ' + (a - 1) + ' et encore 1, ça fait ' + a + '. ') + (v > a ? 'Tu en as mis ' + v + ', c’est trop.' : v < a ? 'Tu en as mis ' + v + ', il en manque.' : ''); } };
    } }
];

/* ---- 7 ans ---- */
function avecScene(q, scene) { q.scene = scene; return q; }
function carteTexte(t, id) { return { id: id === undefined ? t : id, t: t }; }
var POURQUOI = {
  ete: function () { return orbiteQ(0, 'l’été'); }, hiver: function () { return orbiteQ(2, 'l’hiver'); },
  chaud: { texte: 'Pourquoi fait-il plus chaud en été ?', options: [
    { t: 'Notre moitié de la Terre penche vers le Soleil : les jours sont longs et le Soleil monte haut.', ok: true },
    { t: 'La Terre est plus près du Soleil.', aide: 'Non : la Terre est même un peu plus près du Soleil début janvier, en plein hiver chez nous ! Ce qui compte, c’est que la Terre est penchée.' },
    { t: 'Le Soleil brille plus fort en été.', aide: 'Le Soleil brille pareil toute l’année. Ce qui change, c’est la façon dont la Terre, penchée, reçoit sa lumière.' }],
    aide: 'En été, notre moitié de la Terre penche vers le Soleil : il monte haut dans le ciel et les jours sont longs, alors il chauffe davantage.' },
  sud: { texte: 'Quand c’est l’été en France, quelle saison est-ce en Australie, dans l’autre moitié de la Terre ?', options: [
    { t: 'l’hiver', ok: true }, { t: 'l’été aussi' }, { t: 'le printemps' }],
    aide: 'Quand la moitié nord penche vers le Soleil, la moitié sud penche à l’opposé : les saisons sont inversées. En Australie, c’est <b>l’hiver</b>.' },
  tour: { texte: 'Combien de temps la Terre met-elle pour faire un tour complet autour du Soleil ?', options: [
    { t: 'un an', ok: true },
    { t: 'un jour', aide: 'En un jour, la Terre fait un tour sur elle-même : c’est ce qui fait le jour et la nuit. Le tour du Soleil, lui, prend <b>un an</b>.' },
    { t: 'un mois', aide: 'Un mois, c’est à peu près le temps que met la Lune pour tourner autour de la Terre. Le tour du Soleil prend <b>un an</b>.' }],
    aide: 'La Terre fait le tour du Soleil en <b>un an</b> : 365 jours et presque 6 heures.' },
  long: { texte: 'En France, quel est le jour le plus long de l’année ?', options: [
    { t: 'vers le 21 juin', ok: true },
    { t: 'vers le 21 décembre', aide: 'Vers le 21 décembre, c’est le jour le plus court : l’hiver commence. Le jour le plus long est vers le <b>21 juin</b>, au début de l’été.' },
    { t: 'vers le 20 mars', aide: 'Vers le 20 mars, le jour et la nuit durent à peu près autant : le printemps commence. Le jour le plus long est vers le <b>21 juin</b>.' }],
    aide: 'Le jour le plus long est vers le <b>21 juin</b> : c’est le début de l’été.' }
};
function orbiteQ(bon, nom) {
  return { type: 'orbite', scene: Ds.orbite(), reponse: bon, perd: true, texte: 'La Terre tourne autour du Soleil, toujours penchée du même côté. Le point rouge, c’est la France. Touche la Terre là où c’est <b>' + nom + ' en France</b>.',
    juste: function (v) { return v === bon; },
    aide: function (v) {
      var regle = bon === 0 ? 'C’est l’été quand le Nord penche <b>vers</b> le Soleil (en juin).' : 'C’est l’hiver quand le Nord penche <b>à l’opposé</b> du Soleil (en décembre).';
      if (v === 1 || v === 3) return 'Ici, la Terre ne penche ni vers le Soleil ni à l’opposé : le jour et la nuit durent à peu près autant. C’est le début ' + (v === 1 ? 'de l’automne' : 'du printemps') + '. ' + regle;
      return (v === 0 ? 'Ici, le Nord penche vers le Soleil : en France les jours sont longs, c’est l’été. ' : 'Ici, le Nord penche à l’opposé du Soleil : en France les jours sont courts, c’est l’hiver. ') + regle;
    } };
}
function choixFixe(x) {
  return { type: 'choix', colonnes: 1, scene: Ds.orbite(), orbiteVue: true, texte: x.texte, aide: function () { return x.aide; },
    options: melange(x.options).map(function (o) { return { t: o.t, ok: !!o.ok, aide: o.aide }; }) };
}
var E7 = [
  { t: 'Les jours dans l’ordre', n: 4, retenir: 'Lundi, mardi, mercredi, jeudi, vendredi, samedi, dimanche : 7 jours font une semaine, puis on recommence à lundi.',
    tirer: function (k) {
      if (k > 1) return avecScene(D.qRangJour(alea), grandTimi());
      var d = k === 0 ? 0 : ent(1, 6), items = [0, 1, 2, 3, 4, 5, 6].map(function (i) { return carteTexte(J[(d + i) % 7], (d + i) % 7); });
      return ordre({ rail: 'debout', colonnes: 2, items: items, texte: k === 0 ? 'Range les jours de la semaine <b>à partir de lundi</b>.' : 'La semaine continue toujours : range les 7 jours <b>à partir de ' + J[d] + '</b>.',
        aideOrdre: function (att, i) { return i === 0 ? (d === 0 ? 'En France, la semaine commence le lundi : le premier jour à ranger est <b>lundi</b>.' : 'La consigne demande de partir de ' + att.t + ' : le premier jour à ranger est <b>' + att.t + '</b>.') : 'Après ' + items[i - 1].t + ' vient <b>' + att.t + '</b>' + (att.id === 0 ? ' : après dimanche, une nouvelle semaine commence.' : '.'); } });
    } },
  { t: 'Les douze mois', n: 4, retenir: 'Une année a 12 mois : janvier, février, mars, avril, mai, juin, juillet, août, septembre, octobre, novembre, décembre.',
    tirer: function (k) {
      if (k > 0) return avecScene(D.qRangMois(alea), '<div class="sans-noms">' + Ds.roue({}) + '</div>');
      var items = M.map(function (n, i) { return carteTexte(n, i + 1); });
      return ordre({ rail: 'roue', colonnes: 3, items: items, texte: 'Allume la roue de l’année : touche les mois <b>dans l’ordre</b>, de janvier à décembre.',
        aideOrdre: function (att, i) { return i === 0 ? 'L’année commence en <b>janvier</b>.' : 'Après ' + M[i - 1] + ' vient <b>' + att.t + '</b>, le ' + D.nieme(i + 1) + ' mois.'; } });
    } },
  { t: 'L’astuce des poings', n: 5, retenir: 'Sur les poings : une bosse, 31 jours ; un creux, 30 jours. Février est à part : 28 jours, ou 29 les années bissextiles.',
    tirer: function (k, c) {
      var q = D.qJoursDansMois(alea, false, c.mois); c.mois = q.mois;
      q.scene = Ds.poings({ noms: k < 3 });
      q.texte += k < 3 ? ' Aide-toi des poings : on compte bosse, creux, bosse…' : ' Cette fois les mois ont leur numéro : ' + M[q.mois - 1] + ' est le ' + D.nieme(q.mois) + ' mois.';
      q.revele = function () { $('#scene').innerHTML = Ds.poings({ noms: true, mois: q.mois }); };
      return q;
    } },
  { t: 'Lire un calendrier', n: 4, retenir: 'Dans un calendrier, chaque colonne est un jour de la semaine et chaque ligne est une semaine. Une case plus bas, c’est 7 jours plus tard.',
    tirer: function (k) { return [D.qJourDu, D.qNieme, D.qCombien, pris([D.qJourDu, D.qNieme])][k](alea); } },
  { t: 'Hier et demain', n: 4, retenir: 'Demain, on avance d’un jour ; hier, on recule d’un jour. À la fin du mois, on passe au 1er du mois suivant.',
    tirer: function (k) { var q = D.qVoisin(alea, [0, 1, 1, 2][k]); q.scene = ephemeride(q.frise3); q.revele = function () { var c = $('#scene .cible .nb'); if (c) { c.textContent = ''; c.parentNode.insertAdjacentHTML('beforeend', '<span class="ms">' + q.frise3.r + '</span>'); } }; return q; } },
  { t: 'Les durées', n: 4, retenir: 'Un jour dure 24 heures, une semaine 7 jours, un mois 28 à 31 jours, une saison environ 3 mois, une année 12 mois : 365 ou 366 jours.',
    debut: function (c) { c.deja = []; },
    tirer: function (k, c) {
      if (k > 0) { var q = D.qDuree(alea, c.deja); c.deja.push(q.donnees.c); if (c.deja.length > 4) c.deja.shift(); return avecScene(q, escalier()); }
      var l = ['un jour', 'une semaine', 'un mois', 'une saison', 'une année'], pq = ['', 'Une semaine, c’est 7 jours : c’est plus long qu’un jour.', 'Un mois, c’est environ 4 semaines : 28 à 31 jours.', 'Une saison, c’est environ 3 mois.', 'Une année, c’est 4 saisons : 12 mois.'];
      return ordre({ rail: 'debout', colonnes: 1, items: l.map(function (t, i) { return carteTexte(t, i); }), texte: 'Range ces durées <b>de la plus courte à la plus longue</b>.',
        aideOrdre: function (att, i) { return i === 0 ? 'La plus courte de toutes, c’est <b>un jour</b> : 24 heures.' : 'Après ' + l[i - 1] + ' vient <b>' + att.t + '</b>. ' + pq[i]; } });
    } },
  { t: 'Les années bissextiles', n: 4, retenir: 'La Terre met 365 jours et presque 6 heures à faire le tour du Soleil. Avec ces heures en trop, on ajoute un jour presque tous les 4 ans : le 29 février. L’année bissextile compte 366 jours.',
    tirer: function (k) { return avecScene(D.qBissextile(alea, ['laquelle', 'annee', 'fevrier', 'laquelle'][k]), Ds.perles()); } },
  { t: 'Combien de jours entre deux dates ?', n: 4, retenir: 'Pour compter les jours entre deux dates : on va jusqu’à la fin du mois, puis on ajoute les jours du mois suivant.',
    tirer: function (k) { return D.qEntre(alea, [0, 1, 1, 2][k]); } },
  { t: 'Les saisons et les mois', n: 4, retenir: 'En France, le printemps commence vers le 20 mars, l’été vers le 21 juin, l’automne vers le 23 septembre et l’hiver vers le 21 décembre.',
    tirer: function () {
      var q = D.qSaisonDe(alea), a = Ds.angle(q.date.m, q.date.j);
      q.scene = '<div class="roue-date" style="--a:' + (-90 - a).toFixed(1) + 'deg">' + Ds.roue({}) + '</div>';
      q.options.forEach(function (o) { o.pastille = Ds.COUL_SAISON[o.saison]; });
      q.revele = function () { var x = $('#scene .anneau'); if (x) x.classList.remove('cache'); };
      return q;
    } },
  { t: 'Pourquoi y a-t-il des saisons ?', n: 5, retenir: 'La Terre est penchée et fait le tour du Soleil en un an. Quand notre moitié penche vers le Soleil, c’est l’été ; six mois plus tard, c’est l’hiver.',
    debut: function (c) { c.vues = []; },
    tirer: function (k, c) {
      if (k === 0) return POURQUOI.ete(); if (k === 2) return POURQUOI.hiver();
      // les questions à choix : jamais deux fois de suite la même, et d'abord celles qu'on n'a pas encore vues
      var noms = k === 1 ? ['chaud', 'tour'] : ['sud', 'long', 'tour', 'chaud'], neuves = noms.filter(function (n) { return c.vues.indexOf(n) < 0; });
      var n = neuves.length ? (k === 1 ? neuves[0] : pris(neuves)) : pris(noms.filter(function (x) { return x !== c.vues[c.vues.length - 1]; }));
      c.vues.push(n); return choixFixe(POURQUOI[n]);
    } },
  { t: 'La frise de la vie de Timi', n: 4, retenir: 'Sur une frise, le temps avance de gauche à droite. Pour trouver un âge : l’année qu’on regarde moins l’année de naissance.',
    tirer: function (k) {
      if (k > 0) { var q = D.qFrise(alea, k === 1 ? 'annee' : k === 2 ? 'age' : pris(['annee', 'age'])); q.scene = friseVie(q.naissance); q.revele = function () { $('#scene').innerHTML = friseVie(q.naissance, [q.donnees.an || q.reponse]); }; return q; }
      var n = ent(2015, 2019), ev = [[0, 'Timi naît'], [1, 'il fait ses premiers pas'], [3, 'il entre à la maternelle'], [5, 'il apprend à faire du vélo'], [6, 'il apprend à lire']];
      var items = ev.map(function (e) { return { id: n + e[0], t: '<b>' + (n + e[0]) + '</b> ' + e[1] }; });
      return ordre({ forme: 'large', rail: 'frise', colonnes: 5, compagnon: 'Sur une frise, le temps avance de gauche à droite.', items: items, texte: 'Voici des moments de la vie de Timi. Range-les sur la frise, <b>du plus ancien au plus récent</b>.',
        aideOrdre: function (att, i) { return i === 0 ? 'Tout commence par la naissance, en <b>' + att.id + '</b> : c’est la plus petite année.' : 'Du plus ancien au plus récent : après ' + items[i - 1].id + ', l’année la plus proche est <b>' + att.id + '</b>.'; } });
    } },
  { t: 'Le grand défi du calendrier', n: 5, retenir: 'Tu sais lire un calendrier, trouver la date d’hier et de demain et compter les jours. Le temps n’a plus de secret pour toi !',
    tirer: function (k) { return [function () { return D.qPlusTard(alea); }, function () { return D.qPremierSuivant(alea); }, function () { return D.qEntre(alea, 2); }, function () { var q = D.qVoisin(alea, 2); q.scene = ephemeride(q.frise3); return q; }, function () { return D.qPlusTard(alea); }][k](); } }
];
/* ---- les premières images ---- */
var MOMENTS = ['matin', 'midi', 'soir', 'nuit'], QUATRE = ['printemps', 'ete', 'automne', 'hiver'];
function image(x) { return x[0] === 'saison' ? Ds.saison(QUATRE.indexOf(x[1])) : x[0] === 'tenue' ? Ds.tenue(x[1]) : x[0] === 'gateau' ? Ds.gateau(x[1]) : Ds.moment(MOMENTS.indexOf(x[1]), x[0]); }
var E3 = P.ETAPES.map(function (e) {
  return { id: e.id, t: e.t, n: 3, retenir: e.retenir, debut: function (c) { c.file = melange(e.questions); c.k = 0; },
    tirer: function (k, c) {
      var x = c.file[c.k++ % c.file.length], bon = image(x.bon);
      return { type: 'choix', forme: 'deux', perd: false, texte: x.t, dit: x.t, aideImg: bon, aide: function () { return x.aide; }, options: melange([{ img: bon, ok: true, etiquette: 'image de ' + x.bon[1] }, { img: image(x.faux), etiquette: 'image de ' + x.faux[1] }]) };
    } };
});
/* ---- les grands calculs ---- */
var E9 = G.ETAPES.map(function (e) {
  return { id: e.id, t: e.t, n: e.n || 4, retenir: e.retenir, tirer: function (k) {
    var q = e.tirer(alea, Math.min(k, (e.n || 4) - 1));
    if (q.regle) { q.scene = '<div class="regle"><b>La règle</b><p>' + typo(q.regle) + '</p></div>'; q.lire = q.regle; } else if (e.mois) q.scene = Ds.poings({ noms: true });
    return q;
  } };
});
var ETAPES = { 3: E3, 4: E4, 7: E7, 9: E9 };

/* ───────── les écrans ───────── */
function montrer(ecran) {
  etat.ecran = ecran; document.body.dataset.ecran = ecran;
  ['accueil', 'carte', 'jeu', 'bravo', 'fin'].forEach(function (e) { $('#' + e).hidden = e !== ecran; });
  $('#maison').hidden = ecran === 'accueil' || ecran === 'carte'; $('#etoiles').hidden = ecran !== 'jeu'; $('#redire').hidden = ecran === 'accueil' || (ecran !== 'jeu' && !parlant());
  $('main').scrollTop = 0;
  majIndice();
}
// la date du jour sur l'accueil : relue à chaque retour (et quand l'onglet revient), pour suivre minuit
var jourAffiche = '';
function majDate() {
  var j = new Date(), d = { a: j.getFullYear(), m: j.getMonth() + 1, j: j.getDate() }, cle = d.a + '-' + d.m + '-' + d.j;
  if (cle === jourAffiche) return d;
  jourAffiche = cle;
  $('#aujourdhui').innerHTML = typo('Aujourd’hui, nous sommes le <b>' + D.ecrire(d, { jour: true, annee: true }) + '</b> : c’est ' + SAI[D.saisonLe(d.a, d.m, d.j)].le + '.');
  $('[data-portrait="7"]').innerHTML = '<div class="mini-cal">' + calendrier({ a: d.a, m: d.m }, { initiales: true }) + '</div>';
  var c = $('.mini-cal .case[data-j="' + d.j + '"]'); if (c) c.classList.add('ce-jour');
  return d;
}
function accueil() {
  toutArreter(); montrer('accueil'); delete document.body.dataset.age; delete document.body.dataset.serie;
  var r = $('#grandeRoue'); if (!r.firstChild) r.innerHTML = Ds.roue({ saisons: true, centre: 'vide' }) + '<span class="au-centre">' + Ds.timi({ bras: 'haut' }) + '</span>';
  var d = majDate();
  var t = r.querySelector('.tourne'), a = -90 - Ds.angle(d.m, d.j);
  t.style.transform = 'rotate(' + (a - 150) + 'deg)';
  requestAnimationFrame(function () { requestAnimationFrame(function () { t.style.transform = 'rotate(' + a.toFixed(1) + 'deg)'; }); });
}
function carte() {
  toutArreter(); montrer('carte');
  var L = ETAPES[etat.serie], j = joueur(), n = avance(), offre = j ? proposee() : -1;
  $('#carteTitre').textContent = { 3: 'Les images de Timi', 4: 'La ronde de Timi', 7: 'Le tour du calendrier', 9: 'Les grands calculs' }[etat.serie];
  $('#etapes').innerHTML = L.map(function (e, i) {
    var f = estFait(etat.serie, i), ouvert = true;
    return '<li><button type="button" class="etape' + (f ? ' faite' : '') + (i === offre ? ' prochaine' : '') + '" data-i="' + i + '"' + (ouvert ? '' : ' disabled') + ' aria-label="Étape ' + (i + 1) + ' : ' + e.t + (f ? ', réussie' : ouvert ? '' : ', pas encore ouverte') + '"><span class="no">' + (f ? etoileSVG() : i + 1) + '</span><span class="nom">' + typo(e.t) + '</span></button></li>';
  }).join('');
  majSeries();
  var suite = !finie(etat.serie);
  ditEcran = suite ? j ? 'Touche l’étape qui brille : ' + L[offre].t + '.' : 'Touche l’étape qui a un rond jaune.' : 'Tu as tout réussi ! Touche une étape pour y rejouer.';
  if (parlant()) dire(ditEcran, false, 100);
}
function majEtoiles(perdue) {
  var n = ETAPES[etat.serie][etat.i].n, h = '';
  for (var i = 0; i < n; i++) h += '<span class="' + (i < etat.etoiles ? 'pleine' : '') + (perdue && i === etat.etoiles ? ' repart' : '') + (!perdue && i === etat.etoiles - 1 ? ' gagne' : '') + '">' + etoileSVG() + '</span>';
  $('#etoiles').innerHTML = h; $('#etoiles').setAttribute('aria-label', etat.etoiles + ' étoile' + (etat.etoiles > 1 ? 's' : '') + ' sur ' + n);
}
function ouvrirEtape(i) {
  toutArreter();
  var E = ETAPES[etat.serie][i];
  etat.i = i; etat.etoiles = 0; etat.ctx = {}; etat.fautes = 0; etat.suite = 0;
  if (E.debut) E.debut(etat.ctx);
  montrer('jeu');
  $('#num').textContent = i + 1; $('#titre').textContent = typo(E.t);
  majEtoiles(); question();
}
function question() {
  var E = ETAPES[etat.serie][etat.i], q = E.tirer(etat.etoiles, etat.ctx), essais = 0;
  while (q.texte === etat.ctx.derniereQuestion && essais++ < 6) q = E.tirer(etat.etoiles, etat.ctx);   // jamais deux fois de suite la même question
  etat.ctx.derniereQuestion = q.texte;
  etat.ctx.vu = true; etat.q = q; etat.nq++; etat.occupe = false;
  $('#aide').hidden = true; $('#reponses').hidden = false;
  afficher(q); majIndice(); armer();
  if (q.chanson) chanter(!muet());      // la voix chante les jours : les notes ne passent pas dessus
  direQuestion(q);
}
// à qui a un bon niveau sans savoir encore lire, on dit aussi la règle et les réponses
function direQuestion(q, force) {
  var l = [];
  if (etat.age !== 4 && jeune()) l = (q.type === 'choix' ? q.options.map(function (o, i) { return { t: o.t || o.etiquette, e: $('#reponses .option[data-i="' + i + '"]') }; }) : q.type === 'ordre' ? q.cartes.map(function (c) { return { t: c.t, e: $('#reponses .option[data-id="' + c.id + '"]') }; }).filter(function (x) { return x.e && !x.e.disabled; }) : []);
  dire((q.lire && jeune() ? q.lire + ' ' : '') + (q.dit || q.texte), force, 0, l);
}
// Les réponses « s'arment » un court instant après l'apparition de la question, le temps de l'écouter ou de la lire.
// Un doigt qui tape sans arrêt relance ce délai : marteler l'écran ne répond donc jamais à rien.
var minuterieArme = 0;
function armer() {
  var d = etat.age === 4 ? 900 : 650;
  etat.arme = performance.now() + d; $('#plateau').classList.add('attente');
  clearTimeout(minuterieArme); minuterieArme = setTimeout(function () { $('#plateau').classList.remove('attente'); }, d);
}
function pret() { if (performance.now() >= etat.arme) { $('#plateau').classList.remove('attente'); return true; } armer(); return false; }
function chanter(sansNotes) {
  if (!sansNotes) son.chanson(7);
  if (CALME.matches) return;
  var l = $('#chanson'); if (l) { l.classList.remove('chante'); void l.offsetWidth; l.classList.add('chante'); }
}

/* ───────── afficher une question ───────── */
function optionHTML(o, i) {
  return '<button type="button" class="option' + (o.img ? ' image' : '') + (o.nu ? ' nue' : '') + '" data-i="' + i + '"' + (o.etiquette || o.dit ? ' aria-label="' + (o.etiquette || o.dit) + '"' : '') + '>' + (o.img || '') +
    (o.pastille ? '<i class="pastille" style="background:' + o.pastille + '"></i>' : '') + (o.t ? '<span>' + typo(o.t) + '</span>' : '') + '</button>';
}
function afficher(q) {
  var sc = $('#scene'), rp = $('#reponses'), p = $('#plateau'), h = '';
  p.dataset.type = q.type; p.dataset.forme = q.forme || ''; p.dataset.rail = q.rail || '';
  $('#texte').innerHTML = typo(q.texte);
  // la scène
  if (q.type === 'ordre' && !q.scene) sc.innerHTML = (q.compagnon ? '<div class="compagnon">' + bulle(q.compagnon, {}) + '</div>' : '') + railHTML(q);
  else if (q.scene) sc.innerHTML = nomme(q.scene);
  else if (q.cal) {
    sc.innerHTML = '<div class="cals' + (q.cal2 ? ' deux' : '') + '">' + calendrier(q.cal, { cliquable: q.type === 'grille', petit: !!q.cal2 }) + (q.cal2 ? calendrier(q.cal2, { petit: true }) : '') + '</div>';
    marquer(q.cal.m, q.depart, 'depart'); marquer((q.cal2 || q.cal).m, q.arrivee, 'arrivee');
  } else if (q.type === 'bougies') { q.nb = 0; sc.innerHTML = '<div class="fete-scene' + (q.tour ? ' tour' : '') + '"><div class="mini-roue">' + Ds.roue4([1, 1, 1, 1]) + '</div><div id="gateau">' + Ds.gateau(0) + '</div><span class="invite">' + Ds.timi({ bras: 'haut' }) + '</span></div>'; }
  else sc.innerHTML = q.forme === 'large' || q.forme === 'deux' ? '' : grandTimi();
  sc.hidden = !sc.innerHTML;
  // sur grand écran, Timi vient tenir compagnie sous une scène qui laisse de la place
  if (q.scene && !q.forme && sc.firstElementChild && !sc.querySelector('.fete-scene, .grand-timi, .voie') && sc.firstElementChild.getBoundingClientRect().height < sc.clientHeight * 0.55) sc.insertAdjacentHTML('beforeend', '<div class="soutien">' + Ds.timi({ bras: 'haut' }) + '</div>');
  // les réponses
  if (q.type === 'choix') h = '<div class="options c' + (q.colonnes || 2) + '">' + q.options.map(optionHTML).join('') + '</div>';
  else if (q.type === 'ordre') h = '<div class="options cartes c' + (q.colonnes || 4) + '">' + q.cartes.map(function (c, i) { return '<button type="button" class="option' + (c.img ? ' image' : '') + '" data-id="' + c.id + '">' + (c.img || '') + '<span>' + c.t + '</span></button>'; }).join('') + '</div>';
  else if (q.type === 'nombre') h = '<div class="pave"><output id="saisie" aria-label="Ta réponse"></output><div class="touches">' + [1, 2, 3, 4, 5, 6, 7, 8, 9].map(function (c) { return '<button type="button" data-c="' + c + '">' + c + '</button>'; }).join('') + '<button type="button" data-c="x" aria-label="Effacer">⌫</button><button type="button" data-c="0">0</button><button type="button" data-c="ok" class="ok" aria-label="Valider">OK</button></div></div>';
  else if (q.type === 'bougies') h = '<div class="pave bougies"><div class="touches deux"><button type="button" data-b="-1" aria-label="Enlever une bougie">−</button><button type="button" data-b="1" aria-label="Ajouter une bougie">+</button></div><button type="button" data-b="ok" class="ok large" aria-label="C’est prêt">✓</button></div>';
  else if (q.type === 'grille') h = bulle('Touche la bonne case du calendrier.', {});
  else if (q.type === 'orbite') h = bulle(typo('Regarde bien de quel côté penche le Nord (N) : vers le Soleil, ou à l’opposé ?'), {});
  else if (q.type === 'train') h = '';
  rp.innerHTML = h; rp.hidden = !h;
  if (q.type === 'ordre') majOrdre(q, true);
  if (q.orbiteVue) $('#scene .orbite').classList.add('revele', 'vue');
  if (q.saisie === undefined) q.saisie = '';
}
function railHTML(q) {
  if (q.rail === 'roue') return Ds.roue({ eteints: true });
  if (q.rail === 'roue4') return Ds.roue4([0, 0, 0, 0]);
  return '<ol class="rail' + (q.rail === 'frise' ? ' frise-rail' : q.rail === 'debout' ? ' debout' : '') + (q.items[0].img ? ' images' : '') + '" style="--nb:' + q.items.length + '">' + q.items.map(function (x, i) { return '<li data-i="' + i + '"><span class="rang">' + (i + 1) + '</span></li>'; }).join('') + '</ol>';
}
function majOrdre(q, direct) {
  var i, it;
  if (q.rail === 'roue') {
    [].forEach.call(document.querySelectorAll('#scene .mois'), function (g) { g.classList.toggle('eteint', +g.dataset.m > q.fait); });
    $('#scene .tourne').style.transform = 'rotate(' + (-(Math.max(q.fait, 1) - 1) * 30 - 15) + 'deg)';
  } else if (q.rail === 'roue4') {
    var pose = [0, 0, 0, 0]; for (i = 0; i < q.fait; i++) pose[q.items[i].id] = 1;
    var a = -(q.items[Math.max(0, q.fait - 1)].id) * 90, anc = $('#scene .tourne'), avant = anc ? anc.style.transform : '';
    $('#scene').innerHTML = Ds.roue4(pose);
    var t = $('#scene .tourne'), droit = function (x) { var n = parseFloat(String(x).replace('rotate(', '')) || 0; [].forEach.call(document.querySelectorAll('#scene .qm'), function (e) { e.style.transform = 'rotate(' + (-n) + 'deg)'; }); };
    t.style.transform = direct || !avant ? 'rotate(' + a + 'deg)' : avant; droit(t.style.transform);
    if (!direct) requestAnimationFrame(function () { requestAnimationFrame(function () { t.style.transform = 'rotate(' + a + 'deg)'; droit('rotate(' + a + 'deg)'); }); });
  } else {
    [].forEach.call(document.querySelectorAll('#scene .rail li'), function (li, k) {
      it = q.items[k];
      li.className = k < q.fait ? 'pose' : k === q.fait ? 'prochain' : '';
      li.innerHTML = k < q.fait ? (it.img || '') + '<span>' + it.t + '</span>' : '<span class="rang">' + (k + 1) + '</span>';
    });
  }
  [].forEach.call(document.querySelectorAll('#reponses .option'), function (b) {
    var place = false; for (i = 0; i < q.fait; i++) if (String(q.items[i].id) === b.dataset.id) place = true;
    b.classList.toggle('partie', place); b.disabled = place; b.classList.remove('non');
  });
}

/* ───────── répondre ───────── */
function repondre(v, el, aideOption) {
  var q = etat.q;
  if (etat.occupe || !q || etat.ecran !== 'jeu') return;
  if (q.juste ? q.juste(v) : v) juste(el); else faux(v, el, aideOption);
}
function reveler(q, gagne) {
  if (q.cal) { marquer(q.cal.m, q.montre, 'montre'); if (q.arrivee) marquer((q.cal2 || q.cal).m, q.arrivee, 'montre'); }
  if (q.type === 'orbite' || q.orbiteVue) { var o = $('#scene .orbite'); if (o) { o.classList.add('revele'); if (q.type === 'orbite') o.querySelector('.terre[data-pos="' + q.reponse + '"]').classList.add('bonne'); } }
  if (q.revele) q.revele(gagne);
}
function juste(el) {
  var q = etat.q, E = ETAPES[etat.serie][etat.i];
  juge(true); if (jeune()) taire();
  etat.occupe = true; etat.suite = 0; son.oui(); if (el) el.classList.add('oui');
  etat.etoiles++; majEtoiles();
  reveler(q, true);
  var r = el ? el.getBoundingClientRect() : { left: innerWidth / 2, top: innerHeight / 2, width: 0, height: 0 };
  fete.gerbe(r.left + r.width / 2, r.top + r.height / 2, 14);
  var parle = etat.age === 4 && !muet(), bougies = q.type === 'bougies';
  if (etat.age === 4) dire(pris(['Oui, bravo !', 'Bravo !', 'C’est ça !', 'Très bien !']), false, bougies ? 1500 : 380);
  var fini = etat.etoiles >= E.n;
  plusTard(function () { if (fini) reussi(); else question(); }, bougies ? (parle ? 2900 : 2000) : parle ? 1900 : fini ? 1300 : 1100);
}
function faux(v, el, aideOption) {
  var q = etat.q, txt = aideOption || (q.aide ? q.aide(v) : '');
  etat.occupe = true; etat.fautes++; etat.suite++; son.oups();
  if (el) { el.classList.remove('non'); void el.offsetWidth; el.classList.add('non'); }
  if (q.perd !== false && (q.type === 'choix' || q.perd) && etat.etoiles > 0) { etat.etoiles--; majEtoiles(true); }
  reveler(q, false);
  ouvrirAide(txt);
}
function ouvrirAide(txt) {
  var q = etat.q, img = q && q.aideImg;
  juge(false);
  // à 4 ans, l'aide montre aussi l'image de ce qu'il fallait trouver : on comprend même sans savoir lire
  $('#aide').classList.toggle('avec-image', !!img);
  $('#aideTimi').innerHTML = img ? '<span class="aide-image">' + img + '</span>' : Ds.timi({ bouche: 'o' });
  $('#aideTexte').innerHTML = typo(txt); $('#aide').hidden = false; $('#reponses').hidden = true;
  var b = $('#compris'); b.disabled = true; plusTard(function () { b.disabled = false; if (etat.age !== 4) { try { b.focus({ preventScroll: true }); } catch (e) { /* rien */ } } }, [900, 2400, 4000, 6000, 8000][Math.min(etat.suite, 5) - 1] || 900);
  dire(txt + (parlant() ? ' Touche le bouton vert pour réessayer.' : ''), false, 480);
}
function compris() {
  var q = etat.q;
  if ($('#aide').hidden || $('#compris').disabled) return;
  son.clic(); $('#aide').hidden = true; $('#reponses').hidden = false; etat.occupe = false;
  if (q.type === 'ordre') { q.fait = q.items.length <= 5 ? (q.fixe || 0) : Math.max(q.fixe || 0, q.fait - 1); majOrdre(q); armer(); direQuestion(q); }
  else question();
}
function toucheOrdre(b) {
  var q = etat.q, att = q.items[q.fait];
  if (etat.occupe || b.disabled) return;
  if (String(att.id) !== b.dataset.id) {
    etat.occupe = true; etat.fautes++; etat.suite++; son.oups(); b.classList.remove('non'); void b.offsetWidth; b.classList.add('non');
    if (q.perd && etat.etoiles > 0) { etat.etoiles--; majEtoiles(true); }
    ouvrirAide(q.aideOrdre(att, q.fait)); return;
  }
  son.pose(q.fait); q.fait++; etat.suite = 0; majOrdre(q);
  if (q.fait >= q.items.length) { juste(null); return; }
  if (parlant()) dire(maj(sansBalises(att.t)) + ' ! ' + (q.suite ? q.suite(q.fait) : ''), false, 280);
}
function touchePave(c) {
  var q = etat.q, s = $('#saisie');
  if (etat.occupe) return;
  if (c === 'ok') { if (q.saisie === '') { s.classList.remove('vide'); void s.offsetWidth; s.classList.add('vide'); return; } var v = parseInt(q.saisie, 10); repondre(v, s); return; }
  son.clic();
  if (c === 'x') q.saisie = q.saisie.slice(0, -1); else if (q.saisie.length < (q.chiffres || 3)) q.saisie = (q.saisie === '0' ? '' : q.saisie) + c;
  s.textContent = q.saisie;
}
function toucheBougie(b) {
  var q = etat.q;
  if (etat.occupe) return;
  if (b === 'ok') {
    if (q.juste(q.nb)) { $('#gateau').innerHTML = Ds.gateau(q.nb, true); son.souffle(); juste($('#gateau')); plusTard(function () { son.bravo(); }, 350); }
    else faux(q.nb, $('#gateau'));
    return;
  }
  var n = Math.max(0, Math.min(9, q.nb + (+b)));
  if (n === q.nb) return;
  q.nb = n; son.pose(n); $('#gateau').innerHTML = Ds.gateau(n);
  if (etat.age === 4 && +b > 0) dire(String(n), false, 200);
}

/* ───────── réussir une étape, finir ───────── */
function reussi() {
  var age = etat.serie, i = etat.i, L = ETAPES[age], E = L[i], adresse = '', j = joueur();
  toutArreter();
  (mem.fait[age] = mem.fait[age] || {})[cleEtape(age, i)] = true; noter();
  // un paquet de cartes par étape réussie, une seule fois (paquet.js retient la raison) ; sans ce fichier, on joue quand même
  try { if (window.Paquet && window.Paquet.donner) adresse = window.Paquet.donner(String(etat.age), 'ronde-du-temps-' + age + '-' + (E.id || i + 1)) || ''; } catch (e) { adresse = ''; }
  montrer('bravo');
  $('#bravoTimi').innerHTML = Ds.timi({ bras: 'haut' });
  $('#bravoTitre').textContent = typo(pris(['Bravo !', 'Étape réussie !', 'Super !']));
  $('#bravoTexte').textContent = typo(E.retenir);
  var p = $('#paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
  var dernier = i === L.length - 1, tout = finie(age);
  if (j) dernier = tout || proposee() < 0;
  $('#suivant').innerHTML = dernier ? (tout ? 'La fête <span aria-hidden="true">➜</span>' : 'Les étapes <span aria-hidden="true">➜</span>') : 'Suivant <span aria-hidden="true">➜</span>';
  son.bravo();
  fete.gerbe(innerWidth * 0.3, innerHeight * 0.7, 40); fete.gerbe(innerWidth * 0.7, innerHeight * 0.7, 40);
  ditEcran = 'Bravo ! ' + E.retenir + (adresse ? ' Tu gagnes un paquet de cartes : touche le bouton bleu pour l’ouvrir.' : '') + ' Touche le bouton vert pour continuer.';
  dire(ditEcran, false, 1050);
}
function suivant() {
  var L = ETAPES[etat.serie], tout = finie(etat.serie);
  if (joueur()) { if (tout) finir(); else ouvrirEtape(proposee()); return; }
  if (etat.i < L.length - 1) ouvrirEtape(etat.i + 1); else if (tout) finir(); else carte();
}
function finir() {
  toutArreter(); montrer('fin');
  $('#finRoue').innerHTML = Ds.roue({ saisons: true, centre: 'vide' }) + '<span class="au-centre">' + Ds.timi({ bras: 'haut' }) + '</span>';
  $('#finTexte').textContent = typo(etat.serie === 3 ? 'Tu connais le jour et la nuit, le chaud et le froid, et les bougies du gâteau. Timi est très fier de toi !' : etat.serie === 9 ? 'Jours, mois, années bissextiles : tu calcules toutes les dates. Timi est très fier de toi !' : etat.age === 4 ? 'Tu connais la journée, les jours de la semaine et les quatre saisons. Timi est très fier de toi !' : 'Les jours, les mois, le calendrier et les saisons n’ont plus de secret pour toi. Timi est très fier de toi !');
  var plus = joueur() && etat.serie < 9; $('#finPlus').hidden = !plus;
  son.fanfare(); fete.gerbe(innerWidth * 0.25, innerHeight * 0.65, 60); fete.gerbe(innerWidth * 0.75, innerHeight * 0.65, 60);
  ditEcran = 'Bravo ! La roue a fait tout son tour. ' + $('#finTexte').textContent + (plus ? ' De nouvelles étapes t’attendent : touche le premier bouton, sous le texte.' : etat.age === 4 ? ' Pour rejouer, touche le premier bouton, sous le texte.' : '');
  dire(ditEcran, false, 1200);
}

/* ───────── les gestes ───────── */
document.addEventListener('click', function (ev) {
  var b = ev.target.closest ? ev.target.closest('button, .terre') : null, q = etat.q;
  if (!b) return;
  if (b.classList.contains('age')) { audio(); son.clic(); choisirSerie(choisirPorte(+b.dataset.age)); carte(); return; }
  if (b.classList.contains('etape')) { son.clic(); ouvrirEtape(+b.dataset.i); return; }
  if (etat.ecran !== 'jeu' || !q) return;
  if (b.id === 'chanson') { chanter(!muet()); dire(J.join(', ') + ' !', true); return; }
  if (b.closest('#aide')) return;
  if (etat.occupe) return;
  if (b.classList.contains('option')) {
    if (!pret()) return;
    if (q.type === 'ordre') toucheOrdre(b);
    else { var o = q.options[+b.dataset.i]; if (!etat.occupe && !b.disabled) { if (o.ok) juste(b); else faux(o.v, b, o.aide); } }
    return;
  }
  if (b.dataset.c) { touchePave(b.dataset.c); return; }
  if (b.dataset.b) { toucheBougie(b.dataset.b); return; }
  if (b.classList.contains('case') && q.type === 'grille') { if (pret()) repondre(+b.dataset.j, b); return; }
  if (b.classList.contains('wag') && q.type === 'train') { if (pret()) repondre(+b.dataset.v, b); return; }
  if (b.classList.contains('terre') && q.type === 'orbite') { if (pret()) repondre(+b.dataset.pos, b); return; }
});
document.addEventListener('keydown', function (ev) {
  var q = etat.q;
  if (etat.ecran !== 'jeu' || !q) return;
  if ((ev.key === 'Enter' || ev.key === ' ') && ev.target.classList && ev.target.classList.contains('terre')) { ev.preventDefault(); if (pret()) repondre(+ev.target.dataset.pos, ev.target); return; }
  if (q.type !== 'nombre' || !$('#aide').hidden) return;
  if (/^[0-9]$/.test(ev.key)) touchePave(ev.key); else if (ev.key === 'Backspace') touchePave('x'); else if (ev.key === 'Enter' && document.activeElement && !document.activeElement.dataset.c) touchePave('ok');
});
$('#compris').addEventListener('click', compris);
$('#maison').addEventListener('click', function () { son.clic(); carte(); });
$('#changer').addEventListener('click', function () { son.clic(); accueil(); });
$('#refaire').addEventListener('click', function () { son.clic(); ouvrirEtape(etat.i); });
$('#suivant').addEventListener('click', function () { son.clic(); suivant(); });
function changerSerie(pas) { son.clic(); choisirSerie(SERIES[Math.max(0, Math.min(3, SERIES.indexOf(etat.serie) + pas))]); carte(); }
$('#plusFacile').addEventListener('click', function () { changerSerie(-1); });
$('#plusDifficile').addEventListener('click', function () { changerSerie(1); });
$('#finPlus').addEventListener('click', function () { changerSerie(1); });
$('#finCarte').addEventListener('click', function () { son.clic(); carte(); });
$('#finAge').addEventListener('click', function () { son.clic(); accueil(); });
// réécouter : l'aide si elle est ouverte, sinon la question (et où l'on en est quand on range), jamais le dernier petit mot dit
$('#redire').addEventListener('click', function () {
  audio();
  var q = etat.q;
  if (etat.ecran !== 'jeu') dire(ditEcran, true);
  else if (!$('#aide').hidden) dire($('#aideTexte').textContent + (parlant() ? ' Touche le bouton vert pour réessayer.' : ''), true);
  else if (q && etat.age !== 4 && jeune()) direQuestion(q, true);
  else if (q) dire((q.type === 'ordre' && q.suite && q.fait > (q.fixe || 0) && q.fait < q.items.length ? q.suite(q.fait) : '') || q.dit || q.texte, true);
});
function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', mem.son ? 'false' : 'true'); b.setAttribute('aria-label', mem.son ? 'Couper le son' : 'Remettre le son'); }
$('#son').addEventListener('click', function () {
  mem.son = !mem.son; noter(); majSon(); majIndice();
  if (!mem.son) taire(); else { audio(); son.clic(); }
});
if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
window.addEventListener('pagehide', taire);

/* ───────── départ ───────── */
$('#decor').innerHTML = Ds.decor();
$('[data-portrait="4"]').innerHTML = Ds.moment(0, 'tout');
majSon(); accueil();
// l'onglet revient au premier plan : la date a peut-être changé ; Timi cligne des yeux de temps en temps (une classe, pas une animation sans fin)
document.addEventListener('visibilitychange', function () { if (!document.hidden && etat.ecran === 'accueil') majDate(); if (document.hidden) taire(); });
setInterval(function () {
  if (document.hidden || CALME.matches) return;
  document.body.classList.add('cligne'); setTimeout(function () { document.body.classList.remove('cligne'); }, 160);
}, 4500);
// pour les essais automatiques : l'état du jeu, en lecture
window.RondeDuTemps = { etat: etat, etapes: ETAPES, mem: mem,
  aller: function (age, i, k) { choisirSerie(age); ouvrirEtape(i); if (k) { etat.etoiles = k; majEtoiles(); question(); } } };
})();
