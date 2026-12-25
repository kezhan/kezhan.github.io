// Le pinceau du panda : tracer les caractères chinois dans le bon ordre et le bon sens des traits.
// Tracés et médianes : donnees/caracteres.js (hanzi-writer-data, Arphic Public License). Tout le reste est écrit pour ce jeu.
(function () {
  'use strict';
  var L = window.LECONS, H = window.HANZI;
  var $ = function (id) { return document.getElementById(id); };
  var CLE = 'pinceau-panda-v1';
  var ENCRE = '#1c1a19', ROUGE = '#c8372d';
  var calme = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;

  /* ---------- ce qui est gardé ---------- */
  function neuf() { return { faites: {}, srs: {}, carnet: {}, tour: 0 }; }
  var etat = { age: null, son: true, lire: null, ages: { '4': neuf(), '7': neuf() } };
  // Une sauvegarde abîmée (coupée, bricolée, d'une autre version) ne doit jamais bloquer le jeu : on garde ce qui est sain, pas plus.
  function entier(x, a, b) { x = Math.floor(+x); return isFinite(x) ? Math.min(b, Math.max(a, x)) : a; }
  function objet(x) { return x && typeof x === 'object' && !Array.isArray(x) ? x : {}; }
  function propre(a) {
    var o = neuf(), k, f = objet(objet(a).faites), s = objet(objet(a).srs), c = objet(objet(a).carnet);
    for (k in f) if (+f[k] > 0) o.faites[k] = entier(f[k], 1, 1e6);
    for (k in s) if (H[k] && s[k] && typeof s[k] === 'object') o.srs[k] = { b: entier(s[k].b, 0, 5), d: entier(s[k].d, 0, 1e9), n: entier(s[k].n, 0, 1e9) };
    for (k in c) if (H[k] && c[k] && Array.isArray(c[k].t) && c[k].t.length && c[k].t.length <= 40 && c[k].t.every(function (p) { return Array.isArray(p) && p.length >= 3 && p.length % 3 === 0 && p.length < 3000 && p.every(function (v) { return typeof v === 'number' && isFinite(v); }); })) o.carnet[k] = { t: c[k].t, j: +c[k].j || 0 };
    o.tour = entier(objet(a).tour, 0, 1e9);
    if (objet(a).encours && /^(object|string)$/.test(typeof a.encours)) o.encours = a.encours;   // vérifié au moment de reprendre (un objet dans les anciennes parties, un texte ensuite)
    return o;
  }
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
    if (lu && typeof lu === 'object') etat = { age: L.ETAPES[lu.age] ? String(lu.age) : null, son: lu.son !== false, lire: typeof lu.lire === 'boolean' ? lu.lire : null, ages: { '4': propre(objet(lu.ages)['4']), '7': propre(objet(lu.ages)['7']) } };
    ['3', '9'].forEach(function (a) { if (objet(objet(lu).ages)[a]) etat.ages[a] = propre(lu.ages[a]); });   // les petites et les grandes missions, quand un joueur y est passé
  } catch (e) { }
  function garde() { try { localStorage.setItem(CLE, JSON.stringify(etat)); } catch (e) { } }
  function moi() { var a = etat.age || '4'; return etat.ages[a] || (etat.ages[a] = neuf()); }

  /* ---------- le bon chemin : il suit le niveau du joueur (../joueurs/joueurs.js, « le niveau ») ----------
   * Quatre séries : '3' (petits.js), '4', '7' (lecons.js) et '9' (grands.js). Sans joueur, seulement '4' et '7', comme toujours. */
  var JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function petit() { return etat.age === '3' || etat.age === '4'; }   // on ne lit pas encore : tout est dit
  function jeunot() { var j = joueur(); return !!j && +j.age < 6; }   // un petit au niveau élevé : il réfléchit bien, mais ne lit pas forcément
  // l'âge où chaque étape convient. Les tons du chemin '7' ne sont ouverts d'avance qu'à partir de 8,4 : toute la suite s'en sert.
  var NIVEAUX = { '3': [3, 3.1, 3.2, 3.3, 3.4, 3.5, 3.6, 3.7], '4': [4, 4.2, 4.4, 4.6, 4.8, 5, 5.1, 5.2, 5.3, 5.4, 5.5, 5.6], '7': [6, 6.4, 6.8, 7.4, 7.6, 7.7, 7.8, 7.9, 8, 8.1, 8.2, 8.3, 8.4, 8.5], '9': L.ETAPES['9'].map(function (e) { return e.age; }) };
  // combien d'étapes sont ouvertes d'avance. Joueurs.avance() retient son compte par entrée du jeu ('4' ou '7'), pas par série : on ne le lui demande que pour ces deux-là,
  // quand c'est bien l'entrée du joueur ; sinon, le compte d'une série ouvrirait les étapes d'une autre. Même règle ici : un an de marge.
  function avance() {
    var n = NIVEAUX[etat.age], d = cran(), i = 0; if (!joueur()) return 0;
    if (document.documentElement.getAttribute('data-palier') === etat.age) return JR.avance(n);
    while (i < n.length - 1 && n[i] <= d - 1) i++; return i;
  }
  function faites(a) { return Object.keys(objet(etat.ages[a]).faites || {}).length; }
  function toutFait(a) { return L.ETAPES[a].every(function (e) { return etat.ages[a] && etat.ages[a].faites[e.id]; }); }
  function petites() { return !!joueur() && cran() < 4 && !faites('4') && !toutFait('3'); }
  function grandes() { return !!joueur() && (cran() >= 8.8 || faites('9') > 0 || toutFait('7')); }
  function choisirSerie(porte) { return porte === '4' && petites() ? '3' : porte === '7' && grandes() ? '9' : porte; }
  // l'autre chemin, au bas de la carte : revenir en arrière, ou repartir vers la suite
  function autreSerie() {
    if (!joueur()) return null;
    return etat.age === '9' ? ['7', 'Les premiers caractères'] : etat.age === '7' && grandes() ? ['9', 'Les grandes missions'] : etat.age === '3' ? ['4', 'Le chemin suivant'] : etat.age === '4' && (cran() < 4 || faites('3')) ? ['3', 'Le tout petit chemin'] : null;
  }
  // Les réussites et les erreurs dites au moteur : une fois par question nouvelle, et une fois par mission pour l'ensemble des tracés ; jamais sur une étape déjà réussie.
  // Un trait suivi avec son modèle animé, une règle à découvrir ou une leçon ne comptent pas.
  var QUESTIONS = { ou: 1, sens: 1, pinyin: 1, compte: 1, relie: 1, ton: 1, mot: 1, q: 1, calcul: 1, image: 1, pareil: 1 }, signales = {};
  function signale(juste, quoi) {
    var cle = etat.age + '/' + J.e.id + '/' + quoi; if (J.revision || moi().faites[J.e.id] || signales[cle] || !joueur()) return;
    signales[cle] = 1; try { JR.resultat(juste); } catch (e) { /* le jeu marche sans */ }
  }

  /* ---------- petits outils ---------- */
  function melange(a) { a = a.slice(); for (var i = a.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), x = a[i]; a[i] = a[j]; a[j] = x; } return a; }
  function borne(x, a, b) { return x < a ? a : x > b ? b : x; }
  function dist(a, b) { var dx = a[0] - b[0], dy = a[1] - b[1]; return Math.sqrt(dx * dx + dy * dy); }
  function longueur(p) { var s = 0; for (var i = 1; i < p.length; i++) s += dist(p[i - 1], p[i]); return s; }
  // n points à distance régulière le long de la ligne
  function reech(p, n) {
    var tot = longueur(p), out = [p[0].slice(0, 2)];
    if (tot < 1e-6) { while (out.length < n) out.push(p[0].slice(0, 2)); return out; }
    var pas = tot / (n - 1), acc = 0, i = 1, a = p[0];
    while (out.length < n - 1 && i < p.length) {
      var d = dist(a, p[i]);
      if (acc + d >= pas && d > 0) { var f = (pas - acc) / d; a = [a[0] + (p[i][0] - a[0]) * f, a[1] + (p[i][1] - a[1]) * f]; out.push(a); acc = 0; }
      else { acc += d; a = p[i]; i++; }
    }
    while (out.length < n) out.push(p[p.length - 1].slice(0, 2));
    return out;
  }
  function pointA(p, f) {   // point à la fraction f de la longueur
    var tot = longueur(p) * f, i;
    for (i = 1; i < p.length; i++) { var d = dist(p[i - 1], p[i]); if (tot <= d) { var q = d ? tot / d : 0; return [p[i - 1][0] + (p[i][0] - p[i - 1][0]) * q, p[i - 1][1] + (p[i][1] - p[i - 1][1]) * q]; } tot -= d; }
    return p[p.length - 1];
  }

  /* ---------- la géométrie des caractères (carré de 1024, y vers le bas) ---------- */
  var G = {}, RETOURNE = [1, 0, 0, -1, 0, 900];
  function fabrique(traits, medianes, m) {   // m : matrice [a b c d e f] appliquée aux données
    var g = { n: traits.length, chemins: [], med: [], lon: [], gras: Math.abs(m[0]) }, M = new DOMMatrix(m);
    traits.forEach(function (s, i) {
      var p = new Path2D(); p.addPath(new Path2D(s), M); g.chemins.push(p);
      var md = medianes[i].map(function (q) { return [m[0] * q[0] + m[2] * q[1] + m[4], m[1] * q[0] + m[3] * q[1] + m[5]]; });
      g.med.push(md); g.lon.push(longueur(md));
    });
    return g;
  }
  function geo(c) { return G[c] || (G[c] = fabrique(H[c].strokes, H[c].medians, RETOURNE)); }
  // un trait de base, sorti d'un vrai caractère, agrandi au milieu de la feuille
  function geoGeste(nom) {
    if (G['g:' + nom]) return G['g:' + nom];
    var de = L.GESTES[nom].de, md = H[de[0]].medians[de[1]], x0 = 1e9, x1 = -1e9, y0 = 1e9, y1 = -1e9;
    md.forEach(function (q) { x0 = Math.min(x0, q[0]); x1 = Math.max(x1, q[0]); y0 = Math.min(y0, q[1]); y1 = Math.max(y1, q[1]); });
    var k = Math.min(2.4, 640 / Math.max(x1 - x0, y1 - y0, 1)), cx = (x0 + x1) / 2, cy = (y0 + y1) / 2;
    return (G['g:' + nom] = fabrique([H[de[0]].strokes[de[1]]], [md], [k, 0, 0, -k, 512 - k * cx, 512 + k * cy]));
  }
  // un caractère en SVG (aucune police chinoise n'est nécessaire)
  function signe(c, cls) {
    return '<svg class="signe' + (cls ? ' ' + cls : '') + '" viewBox="0 0 1024 1024" aria-hidden="true"><g transform="translate(0 900) scale(1 -1)">' +
      H[c].strokes.map(function (s) { return '<path d="' + s + '"/>'; }).join('') + '</g></svg>';
  }
  function riche(txt) { return Array.from(txt).map(function (c) { return H[c] ? signe(c, 'dans') : c; }).join(''); }
  function signesDe(m) { return Array.from(m).map(function (c) { return signe(c); }).join(''); }

  /* ---------- reconnaître un trait ---------- */
  // Tolérances, dans le carré de 1024 du caractère ; réglées par outils/mesurer.js sur des milliers de tracés simulés.
  // À 4 ans tout est plus large : on demande le bon trait, au bon endroit à peu près, dans le bon sens.
  var TOL = {
    '4': { debut: 300, fin: 340, moy: 230, forme: 210, rmin: 0.5, rmax: 2.5, cos: -0.05, point: 190, fleche: 0.36, fleche0: 40 },
    '7': { debut: 225, fin: 255, moy: 140, forme: 125, rmin: 0.58, rmax: 1.9, cos: 0.2, point: 120, fleche: 0.3, fleche0: 25 }
  };
  TOL['3'] = TOL['4']; TOL['9'] = TOL['7'];
  function etendue(p) { var x0 = 1e9, x1 = -1e9, y0 = 1e9, y1 = -1e9, i; for (i = 0; i < p.length; i++) { x0 = Math.min(x0, p[i][0]); x1 = Math.max(x1, p[i][0]); y0 = Math.min(y0, p[i][1]); y1 = Math.max(y1, p[i][1]); } return Math.sqrt((x1 - x0) * (x1 - x0) + (y1 - y0) * (y1 - y0)); }
  // les flèches : de combien le trait s'écarte, d'un côté et de l'autre, de la ligne droite qui joint ses deux bouts,
  // par rapport à sa taille (c'est ce qui distingue un coin d'un trait droit)
  function fleches(p, taille) {
    var a = p[0], b = p[p.length - 1], dx = b[0] - a[0], dy = b[1] - a[1], c = Math.sqrt(dx * dx + dy * dy) || 1, haut = 0, bas = 0, i, h;
    for (i = 1; i < p.length - 1; i++) { h = ((p[i][0] - a[0]) * dy - (p[i][1] - a[1]) * dx) / c; if (h > haut) haut = h; if (h < bas) bas = h; }
    return [haut / Math.max(taille, 1), bas / Math.max(taille, 1)];
  }
  // Compare le geste U à la médiane M : départ, arrivée, sens, forme générale, taille.
  // Une main qui tremble allonge beaucoup le chemin parcouru sans changer le trait : la taille se lit donc sur l'étendue du geste,
  // et le sens sur de longues cordes (un quart du trait), pas sur de petits bouts.
  function comparer(U, M, tol) {
    var N = 20, u = reech(U, N), m = reech(M, N), lu = longueur(U), lm = longueur(M), i;
    var moy = 0, inv = 0, cu = [0, 0], cm = [0, 0];
    for (i = 0; i < N; i++) { moy += dist(u[i], m[i]); inv += dist(u[i], m[N - 1 - i]); cu[0] += u[i][0]; cu[1] += u[i][1]; cm[0] += m[i][0]; cm[1] += m[i][1]; }
    moy /= N; inv /= N; cu[0] /= N; cu[1] /= N; cm[0] /= N; cm[1] /= N;
    var forme = 0, sc = 0, sn = 0;
    for (i = 0; i < N; i++) forme += dist([u[i][0] - cu[0], u[i][1] - cu[1]], [m[i][0] - cm[0], m[i][1] - cm[1]]);
    forme /= N;
    for (i = 5; i < N; i += 2) {
      var ax = u[i][0] - u[i - 5][0], ay = u[i][1] - u[i - 5][1], bx = m[i][0] - m[i - 5][0], by = m[i][1] - m[i - 5][1];
      sc += ax * bx + ay * by; sn += Math.sqrt((ax * ax + ay * ay) * (bx * bx + by * by));
    }
    var cos = sn > 1e-6 ? sc / sn : 1;
    var d0 = dist(u[0], m[0]), d1 = dist(u[N - 1], m[N - 1]), e0 = dist(u[0], m[N - 1]), e1 = dist(u[N - 1], m[0]);
    var eu = etendue(u), em = etendue(m), petit = lm < 150, r = { score: moy + forme * 0.5, envers: false, ok: false };
    if (petit) {   // un point : un petit coup de pinceau au bon endroit, pas à l'envers s'il est assez long pour avoir un sens
      var ferme = lu > 130 && dist(u[0], u[N - 1]) < lu * 0.3;   // un rond ou un gribouillis : ce n'est pas un coup de pinceau
      var pres = dist(cu, cm) <= tol.point && eu <= em * tol.rmax + 70 && lu <= lm * 3 + 150 && !ferme;
      var vx = u[N - 1][0] - u[0][0], vy = u[N - 1][1] - u[0][1], wx = m[N - 1][0] - m[0][0], wy = m[N - 1][1] - m[0][1];
      var contre = eu > 55 && vx * wx + vy * wy < -0.35 * Math.sqrt((vx * vx + vy * vy) * (wx * wx + wy * wy));
      r.ok = pres && !contre; r.envers = pres && contre; r.score = dist(cu, cm) + forme * 0.5;
      return r;
    }
    var tourne = d0 + d1 > e0 + e1;   // le départ est du côté de l'arrivée
    var ratio = eu / Math.max(em, 1), taille = ratio >= tol.rmin && ratio <= tol.rmax && lu <= lm * 2.8 + 160;
    var fu = fleches(u, eu), fm = fleches(m, em), jeu = tol.fleche + tol.fleche0 / Math.max(em, 1);
    var courbe = em < 260 || (Math.abs(fu[0] - fm[0]) <= jeu && Math.abs(fu[1] - fm[1]) <= jeu);
    r.ok = !tourne && taille && courbe && d0 <= tol.debut && d1 <= tol.fin && moy <= tol.moy && forme <= tol.forme && cos >= tol.cos;
    r.detail = { tourne: tourne, ratio: ratio, courbe: courbe, d0: d0, d1: d1, moy: moy, forme: forme, cos: cos };   // pour outils/mesurer.js
    r.envers = !r.ok && tourne && taille && e0 <= tol.debut && e1 <= tol.fin && inv <= tol.moy;
    return r;
  }
  // Le verdict pour le trait i du caractère g : 'ok', 'tape' (le doigt n'a fait que se poser), 'ordre' (c'est un trait qui vient
  // plus tard), 'deja' (un trait déjà tracé), 'sens' (à l'envers) ou 'forme'. tape : en dessous de cette longueur, c'est un tapotement.
  function verdict(U, g, i, age, tape) {
    var tol = TOL[age] || TOL['7'], r = comparer(U, g.med[i], tol), autre = -1, sa = 1e9, j, rj;
    if (longueur(U) < (tape || 14)) return 'tape';
    for (j = i + 1; j < g.n; j++) { rj = comparer(U, g.med[j], tol); if (rj.ok && rj.score < sa) { sa = rj.score; autre = j; } }
    if (r.ok && !(autre >= 0 && sa < r.score * 0.7)) return 'ok';
    if (autre >= 0) return 'ordre';
    if (r.envers) return 'sens';
    for (j = 0; j < i; j++) if (comparer(U, g.med[j], tol).ok) return 'deja';
    return 'forme';
  }
  // Quel ton dessine ce geste ? 1 plat, 2 montant, 3 creux, 4 descendant ; 0 trop petit, -1 pas de gauche à droite.
  function quelTon(U) {
    var P = reech(U, 24), a = P[0], b = P[23], dx = b[0] - a[0], bas = -1e9, ib = 0;
    if (longueur(P) < 160) return 0;
    if (dx < longueur(P) * 0.25) return -1;
    P.forEach(function (q, i) { if (q[1] > bas) { bas = q[1]; ib = i; } });
    if (ib > 3 && ib < 21 && bas - a[1] > 0.14 * dx && bas - b[1] > 0.2 * dx) return 3;
    var dy = b[1] - a[1];
    if (Math.abs(dy) < 0.22 * dx) return 1;
    return dy < 0 ? 2 : 4;
  }
  var COURBES = [null, [[190, 300], [830, 300]], [[210, 660], [810, 250]], [[190, 400], [330, 600], [450, 700], [600, 600], [830, 300]], [[210, 230], [810, 700]]];

  /* ---------- le son ---------- */
  var ctxA = null;
  function audio() {
    if (ctxA || !etat.son) return ctxA;
    var A = window.AudioContext || window.webkitAudioContext; if (!A) return null;
    try { ctxA = new A(); } catch (e) { ctxA = null; }
    return ctxA;
  }
  function note(f, quand, duree, vol, type) {
    if (!etat.son) return; var a = audio(); if (!a) return;
    try {
      if (a.state === 'suspended') a.resume();
      var t = a.currentTime + (quand || 0), o = a.createOscillator(), g = a.createGain();
      o.type = type || 'triangle'; o.frequency.setValueAtTime(f, t);
      g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.12, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + (duree || 0.5));
      o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + (duree || 0.5) + 0.05);
    } catch (e) { }
  }
  var GAMME = [392, 440, 523.25, 587.33, 659.25, 783.99, 880, 1046.5, 1174.66, 1318.5];   // sol la do ré mi : cinq notes, comme une cithare
  var SON = {
    clic: function () { note(660, 0, 0.09, 0.05, 'sine'); },
    trait: function (i) { note(GAMME[i % GAMME.length], 0, 0.7, 0.11); note(GAMME[i % GAMME.length] * 2, 0, 0.25, 0.03, 'sine'); },
    doux: function () { note(220, 0, 0.28, 0.07, 'sine'); note(196, 0.09, 0.3, 0.05, 'sine'); },
    bravo: function () { [2, 4, 5, 7].forEach(function (n, i) { note(GAMME[n], i * 0.11, 0.9, 0.1); }); },
    fete: function () { [0, 2, 4, 5, 7, 9, 7, 9].forEach(function (n, i) { note(GAMME[n], i * 0.13, 1.1, 0.1); }); },
    pose: function () { note(140, 0, 0.16, 0.12, 'sine'); }
  };

  /* ---------- la voix ---------- */
  var voix = { fr: null, zh: null, cherche: false, casse: false };
  function chercheVoix() {
    if (!window.speechSynthesis) return;
    var vs = []; try { vs = speechSynthesis.getVoices() || []; } catch (e) { }
    function lang(v) { return (v.lang || '').replace('_', '-').toLowerCase(); }
    voix.fr = vs.filter(function (v) { return lang(v) === 'fr-fr'; })[0] || vs.filter(function (v) { return /^fr/.test(lang(v)); })[0] || null;
    // le mandarin : zh-CN d'abord, puis une autre voix de mandarin ; jamais le cantonais (zh-HK, yue)
    voix.zh = vs.filter(function (v) { return /^(zh-cn|cmn-hans-cn|zh-hans-cn|cmn-cn)/.test(lang(v)); })[0] ||
      vs.filter(function (v) { return /^(zh|cmn)/.test(lang(v)) && !/hk|yue|mo/.test(lang(v)); })[0] || null;
    if (voix.casse) voix.zh = null;
    voix.cherche = true;
    document.body.classList.toggle('sans-zh', !voix.zh);
  }
  if (window.speechSynthesis) { chercheVoix(); try { speechSynthesis.addEventListener('voiceschanged', chercheVoix); } catch (e) { } } else document.body.classList.add('sans-zh');
  function lit() { return etat.lire == null ? petit() || jeunot() : etat.lire; }
  // morceaux : chaînes en français, ou { zh: '山' } pour le chinois
  function parle(morceaux, force) {
    if (!etat.son || !window.speechSynthesis) return;
    try {
      speechSynthesis.cancel();
      morceaux.forEach(function (m) {
        if (!m) return;
        var u;
        if (m.zh) {
          if (!voix.zh) return; u = new SpeechSynthesisUtterance(m.zh); u.voice = voix.zh; u.lang = voix.zh.lang; u.rate = 0.7;
          // une voix annoncée mais qui ne marche pas (voix en ligne sans réseau) : on repasse à l'aide écrite
          u.onerror = function (ev) { if (ev && /synthesis-(failed|unavailable)|language-unavailable|voice-unavailable|network/.test(ev.error || '')) { voix.zh = null; voix.casse = true; document.body.classList.add('sans-zh'); } };
        }
        else { if (!force && !lit()) return; u = new SpeechSynthesisUtterance(String(m).replace(/[«»]/g, '')); if (voix.fr) u.voice = voix.fr; u.lang = 'fr-FR'; u.rate = 0.92; }
        speechSynthesis.speak(u);
      });
    } catch (e) { }
  }
  function tais() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { } }

  /* ---------- le panda (dessin original) ---------- */
  function panda() {
    return '<svg viewBox="0 0 220 230" aria-hidden="true"><g class="corps">' +
      '<ellipse cx="110" cy="218" rx="74" ry="8" fill="#1c1a19" opacity=".12"/>' +
      '<path d="M52 205c-14-34 6-72 58-72s72 38 58 72c-8 14-108 14-116 0z" fill="#fbf7ec" stroke="#1c1a19" stroke-width="3"/>' +
      '<path d="M60 150c-22 6-34 30-26 50c6 12 26 10 30-4c2-14 4-30-4-46z" fill="#1c1a19"/>' +
      '<ellipse cx="78" cy="208" rx="24" ry="13" fill="#1c1a19"/><ellipse cx="142" cy="208" rx="24" ry="13" fill="#1c1a19"/>' +
      '<g class="bras"><path d="M158 150c18-6 34-22 40-40c3-10-12-16-18-6c-8 12-20 22-32 26z" fill="#1c1a19"/>' +
      '<g transform="rotate(28 192 104)"><rect x="188" y="36" width="8" height="64" rx="3" fill="#b98a4a" stroke="#1c1a19" stroke-width="1.500"/><rect x="187" y="92" width="10" height="9" fill="#c8372d"/><path d="M186 101h12c0 14-3 22-6 30c-3-8-6-16-6-30z" fill="#1c1a19"/></g></g>' +
      '</g><g class="tete">' +
      '<circle cx="58" cy="40" r="24" fill="#1c1a19"/><circle cx="162" cy="40" r="24" fill="#1c1a19"/>' +
      '<path d="M110 22c46 0 76 28 76 62s-30 60-76 60s-76-26-76-60s30-62 76-62z" fill="#fbf7ec" stroke="#1c1a19" stroke-width="3"/>' +
      '<ellipse cx="76" cy="84" rx="19" ry="24" transform="rotate(24 76 84)" fill="#1c1a19"/><ellipse cx="144" cy="84" rx="19" ry="24" transform="rotate(-24 144 84)" fill="#1c1a19"/>' +
      '<g class="yeux"><circle cx="79" cy="81" r="8" fill="#fbf7ec"/><circle cx="141" cy="81" r="8" fill="#fbf7ec"/><circle cx="80.500" cy="82" r="4.500" fill="#1c1a19"/><circle cx="139.500" cy="82" r="4.500" fill="#1c1a19"/><circle cx="82" cy="80" r="1.600" fill="#fff"/><circle cx="141" cy="80" r="1.600" fill="#fff"/></g>' +
      '<g class="rit"><path d="M70 83q9-10 18 0M132 83q9-10 18 0" fill="none" stroke="#fbf7ec" stroke-width="4" stroke-linecap="round"/></g>' +
      '<ellipse cx="54" cy="110" rx="11" ry="7" fill="#e8998c" opacity=".55"/><ellipse cx="166" cy="110" rx="11" ry="7" fill="#e8998c" opacity=".55"/>' +
      '<path d="M100 104c0-6 20-6 20 0c0 5-6 9-10 9s-10-4-10-9z" fill="#1c1a19"/>' +
      '<path class="bouche" d="M96 120c5 8 23 8 28 0" fill="none" stroke="#1c1a19" stroke-width="3" stroke-linecap="round"/>' +
      '</g></svg>';
  }
  var humeurT = 0;
  function humeur(h) {   // 'content' un instant, puis calme
    var p = $('pandaJeu'); clearTimeout(humeurT); p.className = 'panda ' + (h || '');
    if (h) humeurT = setTimeout(function () { p.className = 'panda'; }, 1600);
  }

  /* ---------- le paysage à l'encre : montagnes, brume, bambous (tout est calculé ici) ---------- */
  function paysage() {
    var graine = 7; function alea() { graine = (graine * 16807) % 2147483647; return graine / 2147483647; }
    function crete(base, pics, rug) {   // des pains de sucre : une somme de bosses
      var d = 'M-20 900L-20 ' + base, x, y;
      for (x = -20; x <= 1620; x += 10) {
        y = base;
        pics.forEach(function (p) { var u = (x - p[0]) / p[2]; y -= p[1] * Math.exp(-u * u) * (1 + 0.06 * Math.sin(x * 0.045 + p[0])); });
        y += Math.sin(x * 0.021) * rug + Math.sin(x * 0.083 + 2) * rug * 0.4;
        d += 'L' + x + ' ' + y.toFixed(1);
      }
      return d + 'L1620 900Z';
    }
    function bambou(x, h, pen, ep) {
      var s = '', y = 900, n = Math.ceil(h / 78), i, dx = 0, f = '';
      for (i = 0; i < n; i++) {
        var y2 = y - 78 + alea() * 10, x2 = x + dx + pen * 8;
        s += '<path d="M' + (x + dx - ep / 2) + ' ' + y + 'L' + (x2 - ep / 2 + 0.6) + ' ' + (y2 + 3) + 'h' + (ep - 1.2) + 'L' + (x + dx + ep / 2) + ' ' + y + 'z"/>';
        if (i > n - 5 && alea() > 0.25) {
          var cote = alea() > 0.5 ? 1 : -1, bx = x2, by = y2 + 2, j;
          for (j = 0; j < 3; j++) {
            var a = (cote > 0 ? -30 : 210) + (j - 1) * 26 * cote + alea() * 14, lg = 70 + alea() * 50, r = a * Math.PI / 180;
            var ex = bx + Math.cos(r) * lg, ey = by - Math.sin(r) * lg + 20, mx = (bx + ex) / 2, my = (by + ey) / 2, nx = -(ey - by) / lg * 11, ny = (ex - bx) / lg * 11;
            f += '<path d="M' + bx + ' ' + by + 'Q' + (mx + nx).toFixed(1) + ' ' + (my + ny).toFixed(1) + ' ' + ex.toFixed(1) + ' ' + ey.toFixed(1) + 'Q' + (mx - nx).toFixed(1) + ' ' + (my - ny).toFixed(1) + ' ' + bx + ' ' + by + 'z"/>';
          }
        }
        y = y2; dx += pen * 8;
      }
      return '<g class="tige">' + s + '</g><g class="feuilles">' + f + '</g>';
    }
    var svg = $('paysage');
    svg.setAttribute('viewBox', '0 0 1600 900');
    svg.innerHTML = '<defs>' +
      '<linearGradient id="lav1" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#7d8f95" stop-opacity=".55"/><stop offset=".55" stop-color="#9fb0b2" stop-opacity=".18"/><stop offset="1" stop-color="#efe6d0" stop-opacity="0"/></linearGradient>' +
      '<linearGradient id="lav2" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#4e6268" stop-opacity=".75"/><stop offset=".6" stop-color="#7d9093" stop-opacity=".25"/><stop offset="1" stop-color="#efe6d0" stop-opacity="0"/></linearGradient>' +
      '<linearGradient id="lav3" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#2c3a3e" stop-opacity=".9"/><stop offset=".7" stop-color="#4c5f62" stop-opacity=".45"/><stop offset="1" stop-color="#5f7173" stop-opacity=".2"/></linearGradient>' +
      '<radialGradient id="halo"><stop offset="0" stop-color="#c8372d" stop-opacity=".95"/><stop offset=".62" stop-color="#c8372d" stop-opacity=".9"/><stop offset=".66" stop-color="#d9694f" stop-opacity=".25"/><stop offset="1" stop-color="#d9694f" stop-opacity="0"/></radialGradient>' +
      '</defs>' +
      '<circle class="soleil" cx="1250" cy="200" r="120" fill="url(#halo)"/>' +
      '<path fill="url(#lav1)" d="' + crete(560, [[120, 250, 70], [300, 330, 60], [470, 210, 90], [760, 300, 55], [900, 180, 80], [1130, 360, 62], [1330, 240, 75], [1520, 310, 66]], 10) + '"/>' +
      '<g class="oiseaux" fill="none" stroke="#2c3a3e" stroke-width="3" stroke-linecap="round" opacity=".7"><path d="M640 170q12-12 22 0q12-12 22 0"/><path d="M720 130q9-9 17 0q9-9 17 0"/><path d="M590 120q7-7 13 0q7-7 13 0"/></g>' +
      '<path fill="url(#lav2)" d="' + crete(690, [[40, 260, 80], [230, 180, 60], [610, 290, 68], [820, 200, 90], [1050, 150, 70], [1420, 300, 85], [1580, 200, 60]], 14) + '"/>' +
      '<path fill="url(#lav3)" d="' + crete(850, [[-10, 200, 130], [330, 70, 150], [1270, 90, 170], [1610, 230, 140]], 9) + '"/>' +
      '<g class="eau" fill="none" stroke="#4e6268" stroke-width="2.500" stroke-linecap="round" opacity=".35"><path d="M520 832h170M760 846h260M600 868h120M900 880h210M1080 838h90"/></g>' +
      '<g class="bambous">' + bambou(70, 760, 0.3, 26) + bambou(150, 620, 0.9, 20) + bambou(1540, 700, -0.5, 24) + bambou(20, 520, -0.2, 16) + '</g>';
  }

  /* ---------- les écrans ---------- */
  var ECRANS = ['accueil', 'carte', 'jeu', 'fin', 'carnet'];
  function ecran(nom) {
    ECRANS.forEach(function (e) { $(e).hidden = e !== nom; });
    document.body.setAttribute('data-ecran', nom); document.body.classList.toggle('grandes', etat.age === '9');
    $('maison').hidden = nom === 'accueil'; $('reecouter').hidden = nom !== 'carte' && nom !== 'jeu' || !(petit() || jeunot()) || !window.speechSynthesis;
    $('retour').hidden = nom !== 'accueil';
    if (nom !== 'jeu') { annule(); T.quitte(); tais(); }
    if (nom === 'accueil') { $('titre').textContent = ''; annonce(); }
    if (nom === 'carte') $('titre').textContent = joueur() ? { '3': 'Le tout petit chemin', '4': 'Le chemin du panda', '7': 'Le chemin du panda', '9': 'Les grandes missions' }[etat.age] : 'Le chemin des ' + etat.age + ' ans';
    if (nom === 'carnet') $('titre').textContent = 'Mon carnet de calligraphie';
    window.scrollTo(0, 0);
  }
  var minuteurs = [];
  function plusTard(f, ms) { var id = setTimeout(f, ms); minuteurs.push(id); return id; }
  function annule() { minuteurs.forEach(clearTimeout); minuteurs = []; }

  /* ---------- la tablette : la feuille quadrillée où l'on trace ---------- */
  var T = (function () {
    var boite = $('tablette'), cF = $('fond'), cV = $('vif'), xF = cF.getContext('2d'), xV = cV.getContext('2d');   // deux feuilles seulement : le papier (grille, guides, encre posée) et l'encre vive
    var t = { cote: 0, dpr: 1, k: 1, o: 0, g: null, i: 0, mode: '', actif: false, erreurs: 0, aides: 0, main: [], indice: false, ton: 0, age: '7', fini: null, refus: null };
    var pts = [], doigt = null, larg = 0, anim = 0, fondu = 0, demoEnCours = false;

    function unites(x) { x.setTransform(t.dpr * t.k, 0, 0, t.dpr * t.k, t.dpr * t.o, t.dpr * t.o); }
    function pixels(x) { x.setTransform(t.dpr, 0, 0, t.dpr, 0, 0); }
    function vide(x) { x.setTransform(1, 0, 0, 1, 0, 0); x.clearRect(0, 0, cF.width, cF.height); }

    t.mesure = function () {
      var sc = $('scene'), c = Math.floor(Math.min(sc.clientWidth, sc.clientHeight));
      if (c < 40) return;
      boite.style.width = boite.style.height = c + 'px';
      var dpr = Math.min(window.devicePixelRatio || 1, 2);
      if (c === t.cote && dpr === t.dpr) return;
      t.cote = c; t.dpr = dpr; t.o = c * 0.075; t.k = c * 0.85 / 1024;
      [cF, cV].forEach(function (cv) { cv.width = Math.round(c * dpr); cv.height = Math.round(c * dpr); });
      t.encre();
    };

    // le papier : le quadrillage 田字格, ce qu'il reste à suivre selon le mode, puis les traits déjà réussis, à l'encre
    var nMontres = null;
    t.fond = function () { if (!t.cote) return; grille(); poseEncre(xF); };
    function grille() {
      var c = t.cote, m = c * 0.035, x = xF, g = t.g;
      vide(x); pixels(x);
      x.lineWidth = Math.max(1.5, c * 0.004); x.strokeStyle = 'rgba(200,55,45,.42)'; x.setLineDash([]);
      if (t.ton) {   // la portée des tons : quatre hauteurs de voix
        x.setLineDash([c * 0.012, c * 0.02]); x.strokeStyle = 'rgba(78,98,104,.35)'; x.beginPath();
        [0.25, 0.42, 0.58, 0.75].forEach(function (f) { x.moveTo(m * 2, c * f); x.lineTo(c - m * 2, c * f); }); x.stroke(); x.setLineDash([]);
        unites(x);
        if (t.indice) { x.strokeStyle = 'rgba(200,55,45,.3)'; x.lineWidth = 70; x.lineCap = 'round'; x.lineJoin = 'round'; ligne(x, lisse(COURBES[t.ton]), 1); depart(x, COURBES[t.ton]); }
        return;
      }
      x.strokeRect(m, m, c - 2 * m, c - 2 * m);
      x.setLineDash([c * 0.014, c * 0.014]); x.strokeStyle = 'rgba(200,55,45,.3)'; x.beginPath();
      x.moveTo(c / 2, m); x.lineTo(c / 2, c - m); x.moveTo(m, c / 2); x.lineTo(c - m, c / 2); x.stroke();
      x.strokeStyle = 'rgba(200,55,45,.16)'; x.beginPath(); x.moveTo(m, m); x.lineTo(c - m, c - m); x.moveTo(c - m, m); x.lineTo(m, c - m); x.stroke(); x.setLineDash([]);
      if (!g || t.i >= g.n) return;
      unites(x);
      var j, guide = t.mode === 'guide' || t.mode === 'contour';
      if (guide) { x.fillStyle = t.mode === 'contour' ? 'rgba(28,26,25,.13)' : 'rgba(28,26,25,.07)'; for (j = t.i + 1; j < g.n; j++) x.fill(g.chemins[j]); }
      if (guide || t.indice) {
        x.fillStyle = 'rgba(200,55,45,.26)'; x.fill(g.chemins[t.i]);
        var md = g.med[t.i];
        if (g.lon[t.i] > 150) {   // la route à suivre, en pointillés, avec sa flèche
          x.strokeStyle = 'rgba(255,255,255,.9)'; x.lineWidth = 9 * Math.min(g.gras, 1.6); x.lineCap = 'round'; x.lineJoin = 'round'; x.setLineDash([4, 30]); ligne(x, md, 1); x.setLineDash([]);
          var a = pointA(md, 0.72), b = pointA(md, 0.96), ang = Math.atan2(b[1] - a[1], b[0] - a[0]), fl = 34;
          x.fillStyle = 'rgba(200,55,45,.85)'; x.beginPath(); x.moveTo(b[0] + Math.cos(ang) * fl * 0.6, b[1] + Math.sin(ang) * fl * 0.6);
          x.lineTo(b[0] + Math.cos(ang + 2.5) * fl, b[1] + Math.sin(ang + 2.5) * fl); x.lineTo(b[0] + Math.cos(ang - 2.5) * fl, b[1] + Math.sin(ang - 2.5) * fl); x.closePath(); x.fill();
        }
        depart(x, md);
      }
    };
    function depart(x, md) {   // la pastille « pose ton pinceau ici »
      x.fillStyle = '#fff'; x.beginPath(); x.arc(md[0][0], md[0][1], 36, 0, 7); x.fill();
      x.fillStyle = ROUGE; x.beginPath(); x.arc(md[0][0], md[0][1], 26, 0, 7); x.fill();
    }
    function ligne(x, p, f) {
      var tot = longueur(p) * f, i; x.beginPath(); x.moveTo(p[0][0], p[0][1]);
      for (i = 1; i < p.length; i++) {
        var d = dist(p[i - 1], p[i]);
        if (tot >= d) { x.lineTo(p[i][0], p[i][1]); tot -= d; } else { var q = d ? tot / d : 0; x.lineTo(p[i - 1][0] + (p[i][0] - p[i - 1][0]) * q, p[i - 1][1] + (p[i][1] - p[i - 1][1]) * q); break; }
      }
      x.stroke();
    }
    function lisse(p) { if (p.length < 3) return p; var o = [], i, n = 28; for (i = 0; i <= n; i++) o.push(spline(p, i / n)); return o; }
    function spline(p, f) {   // Catmull-Rom, pour arrondir le creux du troisième ton
      var n = p.length - 1, x = f * n, i = Math.min(Math.floor(x), n - 1), u = x - i, a = p[Math.max(i - 1, 0)], b = p[i], c = p[i + 1], d = p[Math.min(i + 2, n)];
      function h(k) { return 0.5 * (2 * b[k] + (c[k] - a[k]) * u + (2 * a[k] - 5 * b[k] + 4 * c[k] - d[k]) * u * u + (3 * b[k] - a[k] - 3 * c[k] + d[k]) * u * u * u); }
      return [h(0), h(1)];
    }

    // les traits déjà réussis, à l'encre ; nDemo : pendant une démonstration, les traits déjà montrés
    t.encre = function (nDemo) { nMontres = nDemo == null ? null : nDemo; t.fond(); };
    function poseEncre(x) {
      if (!t.g && !t.ton) return; unites(x); x.setLineDash([]);
      if (t.ton) { if (t.i) { x.strokeStyle = ENCRE; x.lineWidth = 64; x.lineCap = 'round'; x.lineJoin = 'round'; ligne(x, lisse(COURBES[t.ton]), 1); } return; }
      var j, n = nMontres != null ? nMontres : t.i;
      x.fillStyle = nMontres != null ? '#5b5650' : ENCRE;
      for (j = 0; j < n; j++) x.fill(t.g.chemins[j]);
    }

    function effaceVif() { clearTimeout(fondu); cV.classList.remove('part'); vide(xV); rangePinceau(); }
    function partVif(apres) {   // l'encre vive s'efface doucement
      clearTimeout(fondu); cV.classList.add('part');
      rangePinceau();
      fondu = setTimeout(function () { cV.classList.remove('part'); vide(xV); if (apres) apres(); }, calme ? 30 : 260);
    }
    function stopAnim() { if (anim) cancelAnimationFrame(anim); anim = 0; clearTimeout(t._att); rangePinceau(); if (demoEnCours) { demoEnCours = false; t.encre(); } }

    // montre un trait : le pinceau le peint le long de sa médiane. Chaque image n'ajoute que le petit bout nouveau (de f0 à f) au lieu
    // d'effacer et de repeindre toute la feuille, et le pinceau est un élément à part, déplacé sans rien redessiner.
    function peint(i, f0, f) {
      var g = t.g, md = g.med[i], n = md.length, a = md[0], b = md[1], y = md[n - 1], z = md[n - 2], la = dist(a, b) || 1, lz = dist(y, z) || 1, e = 70 * g.gras;
      var p = [[a[0] + (a[0] - b[0]) / la * e, a[1] + (a[1] - b[1]) / la * e]].concat(md, [[y[0] + (y[0] - z[0]) / lz * e, y[1] + (y[1] - z[1]) / lz * e]]);
      unites(xV); xV.save(); xV.clip(g.chemins[i]); xV.strokeStyle = ROUGE; xV.lineWidth = 250 * g.gras; xV.lineCap = 'round'; xV.lineJoin = 'round'; morceau(xV, p, f0, f); xV.restore();
      var q = pointA(md, f); pinceau(q[0], q[1]);
    }
    function morceau(x, p, f0, f1) {   // la ligne p entre les fractions f0 et f1 de sa longueur
      var tot = longueur(p), d0 = tot * f0, d1 = tot * f1, acc = 0, i, commence = false; x.beginPath();
      for (i = 1; i < p.length; i++) {
        var d = dist(p[i - 1], p[i]), u, v;
        if (acc + d >= d0 && d > 0) {
          u = Math.max(0, (d0 - acc) / d); v = Math.min(1, (d1 - acc) / d);
          if (!commence) { x.moveTo(p[i - 1][0] + (p[i][0] - p[i - 1][0]) * u, p[i - 1][1] + (p[i][1] - p[i - 1][1]) * u); commence = true; }
          x.lineTo(p[i - 1][0] + (p[i][0] - p[i - 1][0]) * v, p[i - 1][1] + (p[i][1] - p[i - 1][1]) * v);
        }
        acc += d; if (acc >= d1) break;
      }
      x.stroke();
    }
    var outil = $('pinceau'), sorti = false;
    function pinceau(ux, uy) {   // le pinceau du panda, posé sur la pointe
      outil.style.transform = 'translate(' + (t.o + ux * t.k).toFixed(1) + 'px,' + (t.o + uy * t.k).toFixed(1) + 'px) rotate(0.6rad) scale(' + (t.cote / 520).toFixed(3) + ')';
      if (!sorti) { outil.removeAttribute('hidden'); sorti = true; }
    }
    function rangePinceau() { if (sorti) { outil.setAttribute('hidden', ''); sorti = false; } }
    function animeTrait(i, apres) {
      var duree = calme ? 1 : borne(t.g.lon[i] / t.g.gras * 1.25, 420, 1150), t0 = 0, fait = 0;
      vide(xV);
      function pas(h) {
        if (!t0) t0 = h; var f = Math.min(1, (h - t0) / duree), e = f < 0.5 ? 2 * f * f : 1 - 2 * (1 - f) * (1 - f);
        peint(i, Math.max(0, fait - 0.02), e); fait = e;
        if (f < 1) anim = requestAnimationFrame(pas); else { anim = 0; t._att = setTimeout(apres, calme ? 500 : 280); }
      }
      anim = requestAnimationFrame(pas);
    }
    // « Montre-moi » : remontre le trait attendu, puis laisse son contour
    t.montre = function (apres) {
      if (!t.g || t.i >= t.g.n) return;
      stopAnim(); effaceVif();
      if (t.ton) { t.indice = true; t.fond(); return; }
      animeTrait(t.i, function () { t.indice = true; t.fond(); partVif(apres); });
    };
    // démonstration du caractère entier, trait après trait, puis la feuille redevient blanche
    t.demoTout = function (apres) {
      stopAnim(); effaceVif(); demoEnCours = true; var j = 0;
      (function un() {
        if (j >= t.g.n) { t._att = setTimeout(function () { demoEnCours = false; effaceVif(); t.encre(); if (apres) apres(); }, calme ? 900 : 650); return; }
        animeTrait(j, function () { j++; vide(xV); rangePinceau(); t.encre(j); un(); });
      })();
    };

    /* le pinceau de l'enfant. L'encre est posée tout de suite, dans le pointermove même (pas une image plus tard) ; le trait passe
       par des courbes entre les points du doigt (pas de coins quand la main va vite), s'épaissit quand la main ralentit,
       commence fin (le pinceau se pose) et finit en pointe quand il est levé en plein élan. */
    var cadre = null, typeDoigt = '', chemin = 0, milieu = null, vit = 0;
    function tampon(x, y, w) { xV.beginPath(); xV.arc(x, y, w / 2, 0, 6.2832); xV.fill(); }
    // de a à b en courbe (c : point de contrôle), l'épaisseur glissant de w0 à w1
    function courbe(a, c, b, w0, w1) {
      var d = Math.sqrt((c[0] - a[0]) * (c[0] - a[0]) + (c[1] - a[1]) * (c[1] - a[1])) + Math.sqrt((b[0] - c[0]) * (b[0] - c[0]) + (b[1] - c[1]) * (b[1] - c[1]));
      var n = Math.max(1, Math.ceil(d / Math.max(1, Math.min(w0, w1) * 0.14))), s, f, g;
      for (s = 1; s <= n; s++) { f = s / n; g = 1 - f; tampon(g * g * a[0] + 2 * g * f * c[0] + f * f * b[0], g * g * a[1] + 2 * g * f * c[1] + f * f * b[1], w0 + (w1 - w0) * f); }
    }
    function ajoute(q) {
      var d0 = pts[pts.length - 1], dx = q[0] - d0[0], dy = q[1] - d0[1], d = Math.sqrt(dx * dx + dy * dy);
      if (d < 0.6) return;
      var wmax = t.cote * 0.058, wmin = wmax * 0.34, v = d / Math.max(q[2] - d0[2], 4) / (t.cote / 600);
      vit += (v - vit) * 0.5; chemin += d;
      var cible = borne(wmax * (1.14 - vit * 0.55), wmin, wmax) * (0.45 + 0.55 * Math.min(1, chemin / (t.cote * 0.045)));   // le pinceau se pose : fin d'abord
      var w = larg + (cible - larg) * Math.min(1, d / (t.cote * 0.05)) * 0.6, m = [(d0[0] + q[0]) / 2, (d0[1] + q[1]) / 2];
      if (milieu) courbe(milieu, d0, m, milieu[2], (larg + w) / 2); else courbe(d0, d0, m, larg, (larg + w) / 2);
      courbe(m, m, q, (larg + w) / 2, w);   // jusque sous le doigt, sans attendre le point suivant
      milieu = [m[0], m[1], (larg + w) / 2]; larg = w; pts.push([q[0], q[1], q[2], w]);
    }
    function pos(e) { return [e.clientX - cadre.left, e.clientY - cadre.top, e.timeStamp]; }
    function longueurPx() { var s = 0, i; for (i = 1; i < pts.length; i++) s += Math.abs(pts[i][0] - pts[i - 1][0]) + Math.abs(pts[i][1] - pts[i - 1][1]); return s; }
    // Quel contact est le pinceau ? Le premier posé… sauf s'il ne trace pas : tant qu'il n'a pas bougé (une paume, une main posée),
    // un autre contact qui se met à glisser prend sa place. Dès que le pinceau trace, plus rien ne peut le lui prendre.
    var attente = {};
    function commence(id, type, p) {
      stopAnim(); effaceVif();
      doigt = id; typeDoigt = type; try { cV.setPointerCapture(id); } catch (er) { }
      larg = t.cote * 0.024; chemin = 0; milieu = null; vit = 0.6; pts = [[p[0], p[1], p[2], larg]];
      pixels(xV); xV.fillStyle = ENCRE; tampon(p[0], p[1], larg);
    }
    cV.addEventListener('pointerdown', function (e) {
      if (!t.actif || (e.pointerType === 'mouse' && e.button !== 0)) return;
      if (e.pointerType === 'touch' && Math.max(e.width || 0, e.height || 0) > 90) return;   // un contact aussi large, c'est une paume, pas un doigt
      e.preventDefault();
      if (doigt !== null) {
        if (e.pointerType === 'pen' && typeDoigt !== 'pen') { try { cV.releasePointerCapture(doigt); } catch (er) { } }   // le stylet arrive : c'est lui le pinceau
        else { if (longueurPx() < 10) attente[e.pointerId] = pos(e); return; }
      } else { attente = {}; cadre = cV.getBoundingClientRect(); }
      audio(); commence(e.pointerId, e.pointerType, pos(e));
    });
    cV.addEventListener('pointermove', function (e) {
      if (e.pointerId !== doigt) {
        var a = attente[e.pointerId], p; if (!a || doigt === null) return;
        if (longueurPx() >= 10) { delete attente[e.pointerId]; return; }
        p = pos(e); if (Math.abs(p[0] - a[0]) + Math.abs(p[1] - a[1]) < 10) return;
        try { cV.releasePointerCapture(doigt); } catch (er) { }
        delete attente[e.pointerId]; commence(e.pointerId, e.pointerType, a);
      }
      e.preventDefault();
      var l = e.getCoalescedEvents ? e.getCoalescedEvents() : null, i;
      pixels(xV); xV.fillStyle = ENCRE;
      if (l && l.length) for (i = 0; i < l.length; i++) ajoute(pos(l[i])); else ajoute(pos(e));
    });
    function leve(e) {
      delete attente[e.pointerId];
      if (e.pointerId !== doigt) return;
      doigt = null;
      if (e.type === 'pointercancel') { pts = []; partVif(); return; }   // le système a repris la main : ce n'était pas un trait
      var n = pts.length, U = pts.map(function (p) { return [(p[0] - t.o) / t.k, (p[1] - t.o) / t.k, p[3] / t.k]; });
      if (n > 2 && vit > 0.25) {   // le pinceau quitte la feuille en plein élan : une pointe
        var a = pts[n - 3], b = pts[n - 1], d = Math.sqrt((b[0] - a[0]) * (b[0] - a[0]) + (b[1] - a[1]) * (b[1] - a[1])) || 1, lg = Math.min(t.cote * 0.05, larg * 1.1 * Math.min(1.6, vit));
        var q = [b[0] + (b[0] - a[0]) / d * lg, b[1] + (b[1] - a[1]) / d * lg];
        pixels(xV); xV.fillStyle = ENCRE; courbe(b, b, q, larg, larg * 0.12);
        U.push([(q[0] - t.o) / t.k, (q[1] - t.o) / t.k, larg * 0.12 / t.k, 1]);   // gardée pour le carnet, pas pour juger
      }
      pts = []; juge(U);
    }
    cV.addEventListener('pointerup', leve); cV.addEventListener('pointercancel', leve);
    cV.addEventListener('lostpointercapture', leve);

    function juge(U) {
      if (!t.actif) { partVif(); return; }
      var geste = U.filter(function (p) { return !p[3]; });
      if (t.ton) {
        var q = quelTon(geste);
        if (q === t.ton) { t.i = 1; t.encre(); partVif(); t.actif = false; t.fini(); }
        else { if (q !== 0) t.erreurs++; t.refus(q); partVif(function () { t.indice = true; t.fond(); }); }
        return;
      }
      var g = t.g, v = verdict(geste, g, t.i, t.age, 7 / t.k);   // moins de 7 pixels de chemin : le doigt s'est seulement posé
      if (v === 'ok') {
        t.main.push(compacte(U)); t.i++; t.indice = false; t.encre(); partVif(); eclat(g.med[t.i - 1]);
        if (t.i >= g.n) { t.actif = false; t.fini(); }
        else { t.pose(t.i - 1); if (t.mode === 'guide') animeTrait(t.i, function () { partVif(); }); }
      } else if (v === 'tape') {   // pas une faute : on montre seulement où poser le pinceau et par où passer
        t.refus('tape'); partVif(function () { if (t.actif) { t.indice = true; t.fond(); } });
      } else {
        t.erreurs++;
        t.refus(v);
        partVif(function () { if (t.actif) t.montre(); });
      }
    }
    function compacte(U) {
      var o = [], d = null;
      U.forEach(function (p, i) { if (!d || i === U.length - 1 || dist(p, d) >= 12) { o.push(Math.round(p[0]), Math.round(p[1]), Math.round(p[2])); d = p; } });
      return o;
    }
    function eclat(md) {
      if (calme) return;
      var b = md[md.length - 1], e = $('eclats'), i;
      for (i = 0; i < 5; i++) {
        var s = document.createElement('i'); s.style.left = (t.o + b[0] * t.k) + 'px'; s.style.top = (t.o + b[1] * t.k) + 'px';
        s.style.setProperty('--dx', Math.round((Math.random() - 0.5) * 90) + 'px'); s.style.setProperty('--dy', Math.round((Math.random() - 0.7) * 80) + 'px');
        e.appendChild(s); setTimeout(function (n) { return function () { if (n.parentNode) n.parentNode.removeChild(n); }; }(s), 800);
      }
    }

    // o : { g, mode, age, ton, demo, fini(erreurs, aides, main), refus(type), pose(i) }
    t.charge = function (o) {
      stopAnim(); effaceVif(); $('eclats').innerHTML = '';
      t.g = o.g || null; t.ton = o.ton || 0; t.mode = o.mode || 'libre'; t.i = 0; t.erreurs = 0; t.aides = 0; t.main = []; t.indice = false;
      t.age = o.age || '7'; t.actif = true; boite.classList.remove('fini');
      t.fini = function () { boite.classList.add('fini'); o.fini(t.erreurs, t.aides, t.main); };
      t.refus = o.refus || function () { }; t.pose = o.pose || function () { };
      t.mesure(); t.encre();
      if (o.demo) t.demoTout(); else if (t.mode === 'guide') animeTrait(0, function () { partVif(); });
    };
    t.recommence = function () { if (!t.g && !t.ton) return; stopAnim(); effaceVif(); t.i = 0; t.main = []; t.indice = false; t.actif = true; boite.classList.remove('fini'); t.encre(); };
    t.quitte = function () { stopAnim(); effaceVif(); t.actif = false; doigt = null; pts = []; };
    t.lache = function () { if (doigt !== null) { doigt = null; pts = []; effaceVif(); } };   // la page passe à l'arrière-plan au milieu d'un trait
    // pour les essais automatiques : où tracer le trait attendu, en pixels de la page
    t.attendu = function (j) {
      var r = cV.getBoundingClientRect(), md = t.ton ? lisse(COURBES[t.ton]) : t.g && t.g.med[j == null ? t.i : j];
      return md ? md.map(function (q) { return [r.left + t.o + q[0] * t.k, r.top + t.o + q[1] * t.k]; }) : null;
    };
    return t;
  })();

  // l'encre de l'enfant, redessinée en petit (carnet, rouleau de fin)
  function dessineMain(cv, traits, taille) {
    var dpr = Math.min(window.devicePixelRatio || 1, 2), x = cv.getContext('2d'), k = taille * 0.86 / 1024, o = taille * 0.07;
    cv.width = cv.height = Math.round(taille * dpr); x.setTransform(dpr * k, 0, 0, dpr * k, dpr * o, dpr * o); x.fillStyle = ENCRE;
    traits.forEach(function (p) {
      var i, s;
      for (i = 0; i < p.length; i += 3) {
        if (!i) { x.beginPath(); x.arc(p[0], p[1], p[2] / 2, 0, 7); x.fill(); continue; }
        var dx = p[i] - p[i - 3], dy = p[i + 1] - p[i - 2], d = Math.sqrt(dx * dx + dy * dy), n = Math.max(1, Math.ceil(d / 7));
        for (s = 1; s <= n; s++) { x.beginPath(); x.arc(p[i - 3] + dx * s / n, p[i - 2] + dy * s / n, (p[i - 1] + (p[i + 2] - p[i - 1]) * s / n) / 2, 0, 7); x.fill(); }
      }
    });
  }

  /* ---------- la répétition espacée : les caractères mal sus reviennent plus souvent ---------- */
  var ATTENTE = [1, 2, 3, 5, 8, 13];
  function note_(c, erreurs, aides) {
    var S = moi(), s = S.srs[c] || { b: 0, d: 0, n: 0 };
    if (!erreurs && !aides) s.b = Math.min(5, s.b + 1); else if (erreurs + aides > 2) s.b = Math.max(0, s.b - 2); else s.b = Math.max(0, s.b - 1);
    s.d = S.tour + ATTENTE[s.b]; s.n = (s.n || 0) + 1; S.srs[c] = s; garde();
  }
  function aRevoir(n, sauf) {   // un caractère mal su attend peu : il redevient vite le plus en retard
    var S = moi();
    return Object.keys(S.srs).filter(function (c) { return H[c] && sauf.indexOf(c) < 0; })
      .map(function (c) { var s = S.srs[c], attente = ATTENTE[s.b] || 1; return { c: c, u: (S.tour - s.d + attente) / attente, b: s.b, h: Math.random() }; })   // u : temps écoulé, compté en « attentes »
      .sort(function (x, y) { return (y.u - x.u) || (x.b - y.b) || (x.h - y.h); }).slice(0, n).map(function (x) { return x.c; });
  }

  /* ---------- dérouler une étape en activités ---------- */
  function dejaAppris(age, jusqua) {
    var out = [], E = L.ETAPES[age], i;
    for (i = 0; i < E.length; i++) { (E[i].neufs || []).forEach(function (c) { out.push(c); }); if (E[i] === jusqua) break; }
    return out;
  }
  function derouler(e) {
    var A = [], age = etat.age, neufs = e.neufs || [], rang = L.ETAPES[age].indexOf(e), connus = dejaAppris(age, e);
    if (age === '3') return e.a.slice();
    if (age === '9') return L.deroulerGrand(e, aRevoir);
    if (age === '4') {
      (e.gestes || []).forEach(function (g) { A.push({ t: 'geste', g: g, m: 'guide' }); });
      (e.gestes || []).forEach(function (g) { A.push({ t: 'geste', g: g, m: 'contour' }); });
      neufs.forEach(function (c) { A.push({ t: 'trace', c: c, m: 'guide' }); A.push({ t: 'trace', c: c, m: 'contour' }); });
      (e.revus || []).forEach(function (c) { A.push({ t: 'trace', c: c, m: 'contour' }); });
      if (connus.length >= 3) melange(neufs.concat(e.revus || [])).slice(0, 3).forEach(function (c) { A.push({ t: 'ou', c: c, parmi: connus }); });
      if (neufs.length) aRevoir(1, neufs).forEach(function (c) { A.push({ t: 'trace', c: c, m: 'contour', revu: true }); });
    } else {
      (e.gestes || []).forEach(function (g) { A.push({ t: 'geste', g: g, m: 'contour' }); });
      if (e.tons) A.push({ t: 'tons' });
      neufs.forEach(function (c) { if (e.regles && e.regles[c]) A.push({ t: 'regle', r: e.regles[c] }); A.push({ t: 'trace', c: c, m: 'demo' }); });
      var tonsVus = rang >= 3, m = melange(neufs);
      if (neufs.length >= 3) A.push({ t: 'relie', cs: m.slice(0, 4) });
      A.push({ t: 'compte', c: m.filter(function (c) { return L.CAR[c].n > 1; })[0] || m[0] });
      A.push({ t: 'pinyin', c: m[m.length - 1], tons: tonsVus, parmi: connus });
      if (tonsVus) { A.push({ t: 'ton', c: m[0] }); if (e.tons) { A.push({ t: 'ton', c: '五' }); A.push({ t: 'ton', c: '十' }); A.push({ t: 'ton', c: '三' }); } }
      A.push({ t: 'sens', c: m[1 % m.length], parmi: connus });
      melange(neufs).forEach(function (c) { A.push({ t: 'trace', c: c, m: 'memoire' }); });
      aRevoir(e.defi || 2, neufs).forEach(function (c) { A.push({ t: 'trace', c: c, m: 'memoire', revu: true }); });
      (e.mots || []).forEach(function (w) { A.push({ t: 'mot', m: w, parmi: connus }); });
    }
    return A;
  }

  /* ---------- le jeu ---------- */
  var J = { e: null, liste: [], n: 0, jeton: 0, revision: false, retour: 'carte', fautes: 0, traces: 0, rates: 0 };
  function lance(e, liste, retour) {
    J.e = e; J.liste = liste || derouler(e); J.n = 0; J.revision = !!liste; J.retour = retour || 'carte'; J.traces = J.rates = 0;
    var ec = moi().encours; if (typeof ec === 'string') try { ec = JSON.parse(ec); } catch (er) { ec = null; }   // la page a été rechargée au milieu de cette étape : on la reprend là où elle en était
    if (!liste && ec && ec.id === e.id && Array.isArray(ec.liste) && ec.n > 0 && ec.n < ec.liste.length && ec.liste.every(activiteSaine)) { J.liste = ec.liste; J.n = Math.floor(ec.n); }
    ecran('jeu'); $('titre').textContent = e.titre; T.mesure(); activite();
  }
  function activiteSaine(a) {
    function connu(c) { return typeof c === 'string' && !!L.CAR[c]; }
    if (!a || typeof a !== 'object' || !ACT[a.t]) return false;
    if (a.c != null && !connu(a.c)) return false;
    if ((a.t === 'trace' || a.t === 'ou' || a.t === 'sens' || a.t === 'pinyin' || a.t === 'compte' || a.t === 'ton') && !connu(a.c)) return false;
    if (a.t === 'trace' && ['guide', 'contour', 'demo', 'memoire'].indexOf(a.m) < 0) return false;
    if (a.mot != null && !(typeof a.mot === 'string' && L.MOTS_GRANDS[a.mot])) return false;
    if (a.t === 'lecon' || a.t === 'q') { var e9 = L.ETAPES['9'].filter(function (x) { return x.id === a.m; })[0]; if (!e9 || !(a.t === 'q' ? e9.q && e9.q[a.i] : e9.lecon)) return false; }
    if (a.t === 'calcul' && !((a.s === 'lire' || a.s === 'ecrire') && /^(?!.*(.).*\1)[2-9]{2,3}$/.test(a.n))) return false;
    if ((a.t === 'image' || a.t === 'pareil') && !(connu(a.c) && connu(a.autre) && a.c !== a.autre && (a.t === 'pareil' || L.CAR[a.c].img && L.CAR[a.autre].img))) return false;
    if (a.t === 'geste' && !(L.GESTES[a.g] && (a.m === 'guide' || a.m === 'contour'))) return false;
    if (a.t === 'regle' && !L.REGLES[a.r]) return false;
    if (a.t === 'mot' && !L.MOTS[a.m]) return false;
    if (a.t === 'relie' && !(Array.isArray(a.cs) && a.cs.length && a.cs.every(connu))) return false;
    if ((a.t === 'ou' || a.t === 'sens' || a.t === 'pinyin' || a.t === 'mot') && !(Array.isArray(a.parmi) && a.parmi.length >= 3 && a.parmi.every(connu))) return false;
    return true;
  }
  var ditBulle = [];
  function bulle(html, dit) { $('bulle').innerHTML = html; ditBulle = dit || [$('bulle').textContent]; if (dit !== false) parle(ditBulle); }
  function prete(oui) { var s = $('suivant'); s.disabled = !oui; s.classList.toggle('bat', !!oui); }
  function activite() {
    annule(); T.quitte(); J.jeton++; J.fautes = 0;
    var a = J.liste[J.n], p = $('perles');
    if (!J.revision) { moi().encours = JSON.stringify({ id: J.e.id, n: J.n, liste: J.liste }); garde(); }
    p.innerHTML = '<i style="width:' + Math.round(J.n / J.liste.length * 100) + '%"></i><b>' + (J.n + 1) + ' / ' + J.liste.length + '</b>';
    prete(false); humeur(''); $('fiche').innerHTML = ''; $('quiz').innerHTML = '';
    var trace = a.t === 'geste' || a.t === 'trace' || a.t === 'ton';
    $('tablette').hidden = !trace; $('quiz').hidden = trace; $('montre').hidden = $('efface').hidden = !trace;
    $('jeu').setAttribute('data-act', a.t);
    ACT[a.t](a);
  }
  function suite() {
    var a = J.liste[J.n]; if (QUESTIONS[a.t]) signale(!J.fautes, J.n);
    J.n++; if (J.n >= J.liste.length) finEtape(); else activite();
  }
  function bientot(ms) { var j = J.jeton; prete(true); plusTard(function () { if (j === J.jeton) suite(); }, ms); }

  function courbeTon(t) { return '<svg class="ton t' + t + '" viewBox="0 0 60 40" aria-hidden="true"><path d="' + ['', 'M6 10H54', 'M8 32 52 8', 'M6 12Q22 44 34 30T54 6', 'M8 8 52 34'][t] + '"/></svg>'; }
  function pinyin(p, t) { return '<span class="pinyin t' + t + '">' + p + '</span>'; }
  function ficheDe(k, cache) {
    var d = k.img ? '<div class="origine"><svg viewBox="0 0 100 100" aria-hidden="true">' + L.DESSINS[k.img] + '</svg><svg class="fleche" viewBox="0 0 40 24" aria-hidden="true"><path d="M3 12h30M24 4l10 8-10 8" fill="none"/></svg>' + signe(k.c) + '</div>' : '';
    return '<div class="carte-mot">' + (cache ? '' : '<div class="mini">' + signe(k.c) + '</div>') +
      '<button type="button" class="ecoute" id="ecoute" aria-label="Écouter"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 9v6h4l5 4V5L8 9H4z"/><path d="M16 8.500a5 5 0 0 1 0 7M18.500 6a8.500 8.500 0 0 1 0 12" fill="none"/></svg></button>' +
      '<p class="lecture">' + pinyin(k.p, k.t) + (!petit() && k.t ? courbeTon(k.t) : '') + '</p><p class="sens">' + k.s + '</p>' +
      '<p class="aide">Pas de voix chinoise. On dit à peu près « ' + k.aide + ' »</p></div>' +
      (cache ? '' : d + (k.o ? '<p class="histoire-signe">' + riche(k.o) + '</p>' : ''));
  }
  function brancheEcoute(k, zh) {
    var b = $('ecoute'); if (!b) return;
    b.addEventListener('click', function () {
      SON.clic(); parle([{ zh: zh || k.c }, voix.zh ? null : k.s + '. Je n’ai pas de voix chinoise ici. Ça se dit à peu près : ' + k.aide], true);
      var a = $('fiche').querySelector('.aide');   // sans voix chinoise, le bouton fait aussi ressortir l'aide écrite
      if (a && !voix.zh) { a.classList.remove('vu'); void a.offsetWidth; a.classList.add('vu'); }
    });
  }

  var REFUS = {
    ordre: ['Ce trait-là viendra après. D’abord celui-ci.', 'Pas encore celui-là ! Regarde lequel vient d’abord.'],
    deja: ['Celui-là est déjà tracé. Maintenant, c’est celui-ci.', 'Ce trait-là, tu l’as déjà fait. Regarde le suivant.'],
    sens: ['Dans l’autre sens ! Le pinceau part du point rouge.', 'On part de l’autre bout. Regarde le pinceau.'],
    forme: ['Presque ! Regarde le pinceau, puis essaie encore.', 'Pas tout à fait. Regarde bien, tu vas y arriver.']
  };
  var BRAVOS = ['Bravo !', 'Très beau !', 'Quel coup de pinceau !', 'Magnifique !', 'Quel beau trait !'];
  function fleche() { return etat.age === '3' || etat.age === '4' && J.n < 2 ? ' Touche le bouton vert pour continuer.' : ''; }   // à 4 ans on ne lit pas « Suivant » : on le dit, au début
  function unDe(a) { return a[Math.floor(Math.random() * a.length)]; }
  function refuse(type) {
    if (type === 'tape') { bulle('Pose le pinceau sur le point rouge, et glisse jusqu’au bout du trait.', false); return; }   // sans bruit : c'est souvent une main posée par mégarde
    SON.doux(); humeur('pense'); bulle(unDe(REFUS[type]));
  }

  var ACT = {
    geste: function (a) {
      var g = L.GESTES[a.g];
      $('fiche').innerHTML = '<div class="carte-mot"><p class="lecture"><span class="pinyin">' + g.p + '</span></p><p class="sens">' + g.fr + '</p></div>';
      bulle(a.m === 'guide' ? g.dit + ' Regarde, puis suis le trait rouge.' : (petit() ? 'Encore une fois : ' + g.fr + '.' : g.dit));
      T.charge({ g: geoGeste(a.g), mode: a.m, age: etat.age, refus: refuse, fini: function (erreurs, aides) { if (a.m === 'contour') { J.traces++; if (erreurs + aides) J.rates++; } SON.bravo(); humeur('content'); bulle(unDe(BRAVOS) + ' C’est ' + g.fr + '.' + fleche()); prete(true); } });
    },
    trace: function (a) {
      var k = L.CAR[a.c], memoire = a.m === 'memoire';
      $('fiche').innerHTML = ficheDe(k, memoire); brancheEcoute(k);
      if (a.m === 'guide') bulle('Voici <b>' + k.le + '</b>. Regarde le pinceau, puis suis le trait rouge.', ['Voici ' + k.le + '.', { zh: k.c }, 'Regarde le pinceau, puis suis le trait rouge.']);
      else if (a.m === 'contour') bulle((a.revu ? 'Tu te souviens ? ' : 'Encore une fois : ') + '<b>' + k.le + '</b>. Pars du point rouge.', [(a.revu ? 'Tu te souviens ? ' : 'Encore une fois : ') + k.le + '.', { zh: k.c }, 'Pars du point rouge.']);
      else if (a.m === 'demo') bulle('Voici <b>' + k.le + '</b> : ' + pinyin(k.p, k.t) + '. Regarde l’ordre des ' + k.n + ' trait' + (k.n > 1 ? 's' : '') + ', puis écris-le sans modèle.', ['Voici ' + k.le + '.', { zh: k.c }, 'Regarde l’ordre des traits, puis écris-le sans modèle.']);
      else bulle((a.revu ? 'Le panda se demande si tu te souviens… ' : 'De mémoire ! ') + (a.mot ? 'Pour écrire le mot « ' + L.MOTS_GRANDS[a.mot].s + ' » : ' : 'Écris ') + '<b>' + k.s + '</b>, ' + pinyin(k.p, k.t) + '.', [(a.revu ? 'Tu te souviens ? ' : 'De mémoire ! ') + (a.mot ? 'Pour écrire le mot : ' + L.MOTS_GRANDS[a.mot].s + ', trace : ' : 'Écris : ') + k.s + '.', { zh: k.c }]);
      T.charge({
        g: geo(a.c), mode: a.m, age: etat.age, demo: a.m === 'demo', refus: refuse,
        pose: function (i) { SON.trait(i); },
        fini: function (erreurs, aides, main) {
          SON.bravo(); humeur('content');
          if (a.m === 'memoire' || a.m === 'contour') { J.traces++; if (erreurs + aides > k.n / 4) J.rates++; }
          note_(a.c, erreurs, aides + (a.m === 'guide' ? 1 : 0));   // un tracé tout guidé ne compte pas encore comme su
          moi().carnet[a.c] = { t: main, j: Date.now() }; garde();
          if (memoire) { $('fiche').innerHTML = ficheDe(k, false); brancheEcoute(k); }
          bulle(unDe(BRAVOS) + ' ' + signe(a.c, 'dans') + ' ' + pinyin(k.p, k.t) + ' : ' + k.s + '.' + fleche(), [unDe(BRAVOS), { zh: k.c }, k.s + '.' + fleche()]);
          prete(true);
        }
      });
    },
    // 4 ans : « Où est la montagne ? »
    ou: function (a) {
      var k = L.CAR[a.c], autres = melange(a.parmi.filter(function (c) { return c !== a.c; })).slice(0, 2), choix = melange([a.c].concat(autres));
      bulle('Où est <b>' + k.le + '</b> ? Touche le bon caractère.', ['Où est ' + k.le + ' ? Touche le bon caractère.']);
      $('quiz').innerHTML = '<div class="tuiles">' + choix.map(function (c) { return '<button type="button" class="tuile" data-c="' + c + '">' + signe(c) + '</button>'; }).join('') + '</div>';
      tuiles(function (b) {
        var c = b.getAttribute('data-c');
        if (c === a.c) { b.classList.add('oui'); SON.bravo(); humeur('content'); bulle('Oui ! ' + signe(c, 'dans') + ' : ' + k.le + '.', ['Oui ! C’est ' + k.le + '.', { zh: c }]); return true; }
        b.classList.add('non'); SON.doux(); bulle('Ça, c’est <b>' + L.CAR[c].le + '</b>. Cherche encore ' + k.le + '.', ['Ça, c’est ' + L.CAR[c].le + '. Cherche encore ' + k.le + '.']);
      });
    },
    // 3 ans : « Où est la montagne ? », deux dessins, le caractère au-dessus
    image: function (a) {
      var k = L.CAR[a.c], x = L.CAR[a.autre];
      bulle('En chinois, ' + k.le + ' s’écrit comme ça. Où est <b>' + k.le + '</b> ?', ['Où est ' + k.le + ' ? Touche la bonne image.', { zh: k.c }]);
      $('quiz').innerHTML = '<div class="grand-signe">' + signe(a.c) + '</div><div class="tuiles images">' + melange([a.c, a.autre]).map(function (c) { return '<button type="button" class="tuile" data-c="' + c + '" aria-label="' + L.CAR[c].le + '"><svg viewBox="0 0 100 100" aria-hidden="true">' + L.DESSINS[L.CAR[c].img] + '</svg></button>'; }).join('') + '</div>';
      deux(a, k, x, 'Touche l’autre image.');
    },
    // 3 ans : le même caractère que le grand
    pareil: function (a) {
      var k = L.CAR[a.c], x = L.CAR[a.autre];
      bulle('Regarde le grand signe. Touche <b>le même</b>, en dessous.');
      $('quiz').innerHTML = '<div class="grand-signe">' + signe(a.c) + '</div><div class="tuiles">' + melange([a.c, a.autre]).map(function (c) { return '<button type="button" class="tuile" data-c="' + c + '" aria-label="' + L.CAR[c].le + '">' + signe(c) + '</button>'; }).join('') + '</div>';
      deux(a, k, x, 'Il n’est pas pareil que le grand. Touche l’autre.');
    },
    // les mots de la mission, à regarder et à écouter
    lecon: function (a) {
      var e = L.ETAPES['9'].filter(function (x) { return x.id === a.m; })[0];
      bulle(texte(e.ditLecon) + (voix.zh ? ' Touche une carte pour l’écouter.' : ''), paroles(e.ditLecon));
      $('quiz').innerHTML = '<div class="lecon' + (e.lecon.length > 6 ? ' serree' : '') + '">' + e.lecon.map(function (w, i) {
        var m = Array.isArray(w) ? w[0] : w, x = entree(m), s = Array.isArray(w) ? w[1] : x.s;
        return '<button type="button" class="tuile" data-i="' + i + '"><span class="signes">' + (e.cles ? signeCle(m) : signesDe(m)) + '</span>' + litPinyin(x.p) + '<small>' + colle(s) + '</small></button>';
      }).join('') + '</div>';
      Array.prototype.forEach.call($('quiz').querySelectorAll('.tuile'), function (b) {
        b.addEventListener('click', function () { var w = e.lecon[+b.getAttribute('data-i')], m = Array.isArray(w) ? w[0] : w; SON.clic(); b.classList.add('vu'); parle([{ zh: m }, Array.isArray(w) ? w[1] : entree(m).s], true); });
      });
      prete(true);
    },
    q: function (a) { var q = L.question(a); if (q.o) compose(q); else choisis(q); },
    calcul: function (a) { ACT.q(a); },
    sens: function (a) {
      var k = L.CAR[a.c], autres = [];
      melange(a.parmi).forEach(function (c) { var s = L.CAR[c].s; if (s !== k.s && autres.indexOf(s) < 0 && autres.length < 2) autres.push(s); });
      melange(L.CARACTERES).forEach(function (x) { if (x.s !== k.s && autres.indexOf(x.s) < 0 && autres.length < 2) autres.push(x.s); });
      var choix = melange([k.s].concat(autres));
      bulle('Que veut dire ce caractère ?', jeunot() ? ['Que veut dire ce caractère ? ' + choix.join(', ou ') + ' ?'] : null);
      $('quiz').innerHTML = '<div class="grand-signe">' + signe(a.c) + '</div><div class="reponses">' + choix.map(function (s) { return '<button type="button" class="tuile mot" data-v="' + s + '">' + s + '</button>'; }).join('') + '</div>';
      tuiles(function (b) {
        if (b.getAttribute('data-v') === k.s) { b.classList.add('oui'); SON.bravo(); humeur('content'); bulle('Oui ! ' + signe(a.c, 'dans') + ' ' + pinyin(k.p, k.t) + ' veut dire <b>' + k.s + '</b>.', ['Oui !', { zh: a.c }, k.s]); return true; }
        b.classList.add('non'); SON.doux(); bulle('Pas celui-là. Regarde bien sa forme…');
      });
    },
    pinyin: function (a) {
      var k = L.CAR[a.c], choix = [k.p], t;
      if (a.tons) for (t = 1; t <= 4 && choix.length < 3; t++) { var v = avecTon(sansTon(k.p), ((k.t + t - 1) % 4) + 1); if (choix.indexOf(v) < 0) choix.push(v); }
      melange(a.parmi).forEach(function (c) { var p = L.CAR[c].p; if (choix.length < 4 && choix.indexOf(p) < 0 && sansTon(p) !== sansTon(k.p)) choix.push(p); });
      bulle('Comment se lit <b>' + k.s + '</b> ?' + (a.tons ? ' Attention au ton.' : ''));
      $('quiz').innerHTML = '<div class="grand-signe">' + signe(a.c) + '<p>' + k.s + '</p></div><div class="reponses">' + melange(choix).map(function (p) { return '<button type="button" class="tuile mot" data-v="' + p + '"><span class="pinyin t' + tonDe(p) + '">' + p + '</span></button>'; }).join('') + '</div>';
      tuiles(function (b) {
        var v = b.getAttribute('data-v');
        if (v === k.p) { b.classList.add('oui'); SON.bravo(); humeur('content'); bulle('Oui ! ' + pinyin(k.p, k.t) + ', au ton ' + L.TONS[k.t].nom + '.' + (voix.zh ? '' : ' Ça se dit à peu près « ' + k.aide + ' ».'), ['Oui !', { zh: a.c }]); return true; }
        b.classList.add('non'); SON.doux(); bulle(sansTon(v) === sansTon(k.p) ? 'Le bon son, mais pas le bon ton. Essaie encore.' : 'Ce n’est pas ce son-là. Essaie encore.');
      });
    },
    compte: function (a) {
      var k = L.CAR[a.c], n = k.n, choix = [n];
      [n + 1, n - 1, n + 2, n - 2].forEach(function (x) { if (x > 0 && choix.length < 3) choix.push(x); });
      bulle('Regarde le pinceau… Combien de traits pour écrire <b>' + k.s + '</b> ?');
      $('quiz').innerHTML = '<div class="grand-signe compte">' + signe(a.c) + '<b class="compteur"></b></div><div class="reponses">' + choix.sort(function (x, y) { return x - y; }).map(function (x) { return '<button type="button" class="tuile mot chiffre" data-v="' + x + '">' + x + '</button>'; }).join('') + '</div>';
      var svg = $('quiz').querySelector('.grand-signe svg');
      apparait(svg, 650, false);
      tuiles(function (b) {
        if (+b.getAttribute('data-v') === n) { b.classList.add('oui'); SON.bravo(); humeur('content'); bulle('Oui, ' + n + ' trait' + (n > 1 ? 's' : '') + ' ! Compte avec le panda.'); apparait(svg, 420, true); return true; }
        b.classList.add('non'); SON.doux(); bulle('Regarde encore, et compte chaque coup de pinceau.'); apparait(svg, 650, false);
      }, 1200 + n * 420);
    },
    // une règle d'ordre, découverte par l'exemple : lequel de ces deux traits vient d'abord ?
    regle: function (a) {
      var R = L.REGLES[a.r], k = L.CAR[R.c];
      function avec(i) { var n = -1; return signe(R.c).replace(/<path /g, function () { n++; return n === i ? '<path class="lui" ' : '<path '; }); }
      function option(i) { return '<button type="button" class="tuile" data-v="' + i + '">' + avec(i) + '</button>'; }
      bulle('Une énigme ! Pour écrire <b>' + k.s + '</b>, lequel de ces deux traits rouges trace-t-on d’abord ?');
      $('quiz').innerHTML = '<div class="tuiles deux">' + melange([R.a, R.b]).map(option).join('') + '</div><div class="regle" hidden><div class="grand-signe petit">' + signe(R.c) + '</div><div><h3>' + R.titre + '</h3><p>' + R.dit + '</p></div></div>';
      tuiles(function (b) {
        var bon = +b.getAttribute('data-v') === R.a, r = $('quiz').querySelector('.regle');
        Array.prototype.forEach.call($('quiz').querySelectorAll('.tuile'), function (x) { x.classList.add(+x.getAttribute('data-v') === R.a ? 'oui' : 'apres'); });
        if (bon) { SON.bravo(); humeur('content'); } else SON.pose();
        r.hidden = false; apparait(r.querySelector('svg'), 600, false);
        bulle((bon ? 'Oui ! ' : 'Regarde bien le pinceau. ') + 'Voilà une règle : <b>' + R.titre.toLowerCase() + '</b>.', [(bon ? 'Oui ! ' : 'Regarde. ') + R.titre + '. ' + R.dit]);
        return 'attends';
      });
    },
    relie: function (a) {
      var cs = a.cs, droite = melange(cs), choisi = null, faits = 0;
      bulle('Relie chaque caractère à son sens : touche un caractère, puis un mot.', jeunot() ? ['Relie chaque caractère à son sens : touche un caractère, puis un mot. De haut en bas, les mots sont : ' + droite.map(function (c) { return L.CAR[c].s; }).join(', ') + '.'] : null);
      $('quiz').innerHTML = '<div class="relie"><div class="col">' + cs.map(function (c) { return '<button type="button" class="tuile" data-c="' + c + '">' + signe(c) + '</button>'; }).join('') + '</div><div class="col">' +
        droite.map(function (c) { return '<button type="button" class="tuile mot" data-s="' + L.CAR[c].s + '">' + L.CAR[c].s + '</button>'; }).join('') + '</div></div>';
      Array.prototype.forEach.call($('quiz').querySelectorAll('.tuile'), function (b) {
        b.addEventListener('click', function () {
          if (b.classList.contains('oui')) return;
          var c = b.getAttribute('data-c');
          if (c) { if (choisi) choisi.classList.remove('pris'); choisi = b; b.classList.add('pris'); SON.clic(); return; }
          if (!choisi) { bulle('Touche d’abord un caractère, à gauche.'); return; }
          var k = L.CAR[choisi.getAttribute('data-c')];
          if (b.getAttribute('data-s') === k.s) {
            faits++; b.classList.add('oui', 'c' + faits); choisi.classList.remove('pris'); choisi.classList.add('oui', 'c' + faits); choisi = null; SON.trait(faits);
            bulle(signe(k.c, 'dans') + ' ' + pinyin(k.p, k.t) + ' : ' + k.s + '.', [{ zh: k.c }]);
            if (faits === cs.length) { SON.bravo(); humeur('content'); bientot(1500); }
          } else { J.fautes++; b.classList.add('non'); plusTard(function () { b.classList.remove('non'); }, 500); SON.doux(); bulle('Pas ensemble, ces deux-là. Essaie un autre mot.'); }
        });
      });
    },
    // les quatre tons, présentés comme quatre gestes
    tons: function () {
      var vus = {};
      bulle('Le chinois chante ! Le même son change de sens selon sa musique : ce sont les <b>quatre tons</b>. Touche chaque carte.');
      $('quiz').innerHTML = '<div class="tons">' + [1, 2, 3, 4].map(function (t) {
        var o = L.TONS[t];
        return '<button type="button" class="tuile carte-ton" data-t="' + t + '">' + courbeTon(t) + '<span class="pinyin t' + t + '">' + o.ex + '</span><b>ton ' + o.nom + '</b><i>' + o.sens + '</i></button>';
      }).join('') + '</div>';
      Array.prototype.forEach.call($('quiz').querySelectorAll('.tuile'), function (b) {
        b.addEventListener('click', function () {
          var t = +b.getAttribute('data-t'), o = L.TONS[t];
          b.classList.remove('joue'); void b.offsetWidth; b.classList.add('joue', 'vu'); vus[t] = 1;
          note([0, 660, 440, 494, 700][t], 0, 0.5, 0.08, 'sine');   // une petite note pour l'oreille, même sans voix
          bulle(pinyin(o.ex, t) + ' : ' + o.dit, [{ zh: ['', '妈', '麻', '马', '骂'][t] }, o.dit]);
          if (Object.keys(vus).length === 4) prete(true);
        });
      });
    },
    // dessiner le ton d'un caractère comme un geste
    ton: function (a) {
      var k = L.CAR[a.c];
      $('fiche').innerHTML = ficheDe(k, false).replace(/<svg class="ton[^]*?<\/svg>/, ''); brancheEcoute(k);
      bulle('Dessine la musique de ' + pinyin(k.p, k.t) + ' : un seul geste, de gauche à droite, comme son petit accent.', ['Dessine le ton.', { zh: k.c }]);
      T.charge({
        ton: k.t, age: etat.age,
        refus: function (q) {
          if (q !== 0) J.fautes++; SON.doux(); humeur('pense');
          bulle(q === 0 ? 'Un grand geste, sur toute la feuille !' : q === -1 ? 'De gauche à droite, comme quand on lit.' : 'Ça, c’est le ton ' + L.TONS[q].nom + '. Regarde l’accent de ' + pinyin(k.p, k.t) + ' et suis le chemin rouge.');
        },
        fini: function () { SON.bravo(); humeur('content'); bulle('Oui ! ' + pinyin(k.p, k.t) + ' est au ton <b>' + L.TONS[k.t].nom + '</b>.', ['Oui !', { zh: k.c }]); prete(true); }
      });
    },
    // composer un mot avec les caractères appris
    mot: function (a) {
      var w = L.MOTS[a.m], cs = Array.from(a.m), leurre = melange(a.parmi.filter(function (c) { return cs.indexOf(c) < 0; })).slice(0, Math.max(2, 5 - cs.length)), rang = 0;
      bulle('Compose le mot <b>' + w.s + '</b> : ' + riche(w.de) + '.', ['Compose le mot : ' + w.s + '.'].concat(w.de.split(/([\u4e00-\u9fff])/).map(function (x) { return H[x] ? lit() && { zh: x } : /[a-zà-ÿ]/i.test(x) ? x : ''; })));   // un signe cité est dit en chinois
      $('quiz').innerHTML = '<div class="mot-sens"><b>' + w.s + '</b><span class="pinyin" id="motPinyin"></span></div><div class="cases">' + cs.map(function () { return '<i class="case"></i>'; }).join('') + '</div>' +
        '<div class="tuiles petites">' + melange(cs.concat(leurre)).map(function (c) { return '<button type="button" class="tuile" data-c="' + c + '">' + signe(c) + '<small>' + L.CAR[c].s + '</small></button>'; }).join('') + '</div>';
      var cases = $('quiz').querySelectorAll('.case');
      Array.prototype.forEach.call($('quiz').querySelectorAll('.tuile'), function (b) {
        b.addEventListener('click', function () {
          if (b.classList.contains('pose') || rang >= cs.length) return;
          var c = b.getAttribute('data-c');
          if (c === cs[rang]) {
            cases[rang].innerHTML = signe(c); cases[rang].classList.add('pleine'); b.classList.add('pose'); SON.trait(rang); rang++;
            if (rang === cs.length) {
              SON.bravo(); humeur('content'); $('motPinyin').textContent = w.p;
              bulle('<b>' + w.s + '</b> se dit <span class="pinyin">' + w.p + '</span>.' + (voix.zh ? '' : ' À peu près « ' + w.aide + ' ».') + (w.oral ? ' Deux tons creux de suite : le premier se met à monter, on entend <span class="pinyin">' + w.oral + '</span>.' : ''), [{ zh: a.m }, w.s]);
              if (w.oral) prete(true); else bientot(2600);   // cette remarque se lit : on laisse le temps
            }
          } else { J.fautes++; b.classList.add('non'); plusTard(function () { b.classList.remove('non'); }, 500); SON.doux(); bulle(signe(c, 'dans') + ' veut dire « ' + L.CAR[c].s + ' ». Il faut : ' + riche(w.de) + '.'); }
        });
      });
    }
  };
  /* ---------- les questions des grandes missions (grands.js) ---------- */
  function entree(w) { return L.CAR[w] || L.MOTS[w] || L.MOTS_GRANDS[w] || null; }
  var HAN = /[\u4e00-\u9fff]/;
  function colle(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }   // pas de « ? » seul au début d'une ligne
  function litPinyin(p) { var n = Array.from(p.normalize('NFD')).filter(function (l) { return /[\u0300\u0301\u0304\u030c]/.test(l); }).length; return '<span class="pinyin' + (n === 1 && p.indexOf(' ') < 0 ? ' t' + tonDe(p) : '') + '">' + p + '</span>'; }
  // un texte de grands.js : les caractères deviennent des dessins, {pinyin} prend la couleur de son ton, {1} à {4} dessinent un ton
  function texte(t) { return riche(colle(t)).replace(/\{([^}]+)\}/g, function (_, p) { return /^[1-4]$/.test(p) ? courbeTon(+p) : litPinyin(p); }); }
  // le même, à voix haute : les caractères en chinois (sans voix chinoise, leur prononciation approchée), le pinyin seulement s'il n'est pas déjà dit
  function paroles(t) {
    var suite = [];
    t.replace(/([\u4e00-\u9fff]+)( \{[^}]+\})?|\{([^}]+)\}|([^{\u4e00-\u9fff]+)/g, function (_, z, x, p, f) {
      if (p) { if (/^[1-4]$/.test(p)) return ''; var k = L.CARACTERES.concat(L.GRANDS).filter(function (c) { return c.p === p; })[0]; if (k) z = k.c; else f = sansTon(p); }
      if (z) suite.push(voix.zh ? { zh: z } : Array.from(z).map(function (c) { return L.CAR[c].aide; }).join('-')); else if (/[a-zà-ÿ0-9]/i.test(f)) suite.push(f.replace(/→/g, ''));
      return '';
    });
    if (voix.zh) return suite;
    return [suite.join(' ')];
  }
  function signeCle(c) { var n = -1, t = window.HANZI_CLES && HANZI_CLES[c] || []; return signe(c, 'cle').replace(/<path /g, function () { n++; return t.indexOf(n) >= 0 ? '<path class="lui" ' : '<path '; }); }
  function montrer(q) {
    if (!q.m) return '';
    var l = Array.from(q.m).length === 1 && HAN.test(q.m);
    return (l ? '<div class="grand-signe">' + (q.cle ? signeCle(q.m) : signe(q.m)) + '</div>' : '<p class="phrase' + (q.m.length > 13 ? ' longue' : '') + '">' + q.m.split(' ').map(function (w) { return '<span class="signes' + (HAN.test(w) ? '' : /^[?,:]$/.test(w) && q.m.indexOf(' ? ') < 0 ? ' point' : ' trou') + '">' + riche(w) + '</span>'; }).join('') + '</p>') +
      (q.lex ? '<p class="lexique">' + q.lex.split(' ').map(function (w) { var x = entree(w); return '<span>' + signesDe(w) + litPinyin(x.p) + '<i>' + x.s + '</i></span>'; }).join('') + '</p>' : '');
  }
  // le sens d'un signe ; dans une grande mission, celui que sa leçon lui donne (本 : « racine », mais ici « les livres »)
  function sensIci(w) { var a = J.liste[J.n], e = L.ETAPES['9'].filter(function (x) { return x.id === a.m && !x.cles; })[0], p = e && (e.lecon || []).filter(function (x) { return x[0] === w && Array.isArray(x); })[0]; return p ? p[1] : entree(w).s; }
  function sensDe(w) { var x = entree(w); return x ? signesDe(w).replace(/class="signe"/g, 'class="signe dans"') + ' ' + litPinyin(x.p) + ' : ' + colle('« ' + sensIci(w).replace(/[«»]\s?/g, '') + ' »') + '. ' : ''; }
  function juste(q, html) { SON.bravo(); humeur('content'); bulle('Oui ! ' + (html || '') + texte(q.r), ['Oui !'].concat(paroles(q.r))); }
  function choisis(q) {
    var bon = q.c[0], dit = paroles(q.d), signes = q.c.every(function (c) { return /^[\u4e00-\u9fff ]+$/.test(c); }), un = signes && q.c.every(function (c) { return c.length === 1; }), choix = melange(q.c);
    if (jeunot() && !signes) dit = dit.concat(choix.map(function (c, i) { return paroles((i ? 'Ou : ' : '') + c); }).reduce(function (x, y) { return x.concat(y, '.'); }, []).filter(function (x) { return x !== '.'; }));   // celui qui ne lit pas entend aussi les réponses
    bulle(texte(q.d), dit);
    $('quiz').innerHTML = montrer(q) + '<div class="' + (un ? 'tuiles' : 'reponses') + (q.m ? '' : ' seules') + '">' + choix.map(function (c, i) {
      return '<button type="button" class="tuile' + (un ? '' : ' mot') + '" data-i="' + q.c.indexOf(c) + '"' + (signes ? ' aria-label="Réponse ' + (i + 1) + '"' : '') + '>' + (signes ? c.split(' ').map(function (w) { return '<span class="signes">' + signesDe(w) + '</span>'; }).join('') : '<span>' + texte(c) + '</span>') + '</button>';
    }).join('') + '</div>';
    tuiles(function (b) {
      var c = q.c[+b.getAttribute('data-i')];
      if (c === bon) { b.classList.add('oui'); juste(q); return 'attends'; }
      b.classList.add('non'); SON.doux(); humeur('pense');
      bulle((signes && c.indexOf(' ') < 0 ? sensDe(c) : '') + texte(q.a), paroles(q.a));
    });
  }
  function compose(q) {
    var reste = q.o.slice(), pose = 0;
    bulle(texte(q.d), paroles(q.d));
    $('quiz').innerHTML = '<div class="cases' + (q.o.length > 3 ? ' longues' : '') + '">' + q.o.map(function () { return '<i class="case"></i>'; }).join('') + '</div><div class="tuiles petites">' + melange(q.o.concat(q.l)).map(function (w) {
      return '<button type="button" class="tuile" data-w="' + w + '"><span class="signes">' + signesDe(w) + '</span><small>' + colle(sensIci(w)) + '</small></button>'; }).join('') + '</div>';
    var cases = $('quiz').querySelectorAll('.case');
    Array.prototype.forEach.call($('quiz').querySelectorAll('.tuile'), function (b) {
      b.addEventListener('click', function () {
        if (b.classList.contains('pose') || !reste.length) return;
        var w = b.getAttribute('data-w'), ou = q.libre ? reste.indexOf(w) : reste[0] === w ? 0 : -1;
        if (ou >= 0) {
          cases[pose].innerHTML = '<span class="signes">' + signesDe(w) + '</span>'; cases[pose].classList.add('pleine'); b.classList.add('pose'); SON.trait(pose); pose++; reste.splice(ou, 1);
          if (reste.length) return;
          if (q.res) cases[0].parentNode.insertAdjacentHTML('beforeend', '<b class="egale">=</b><i class="case pleine">' + signe(q.res) + '</i>');
          juste(q); prete(true); return;
        }
        J.fautes++; b.classList.add('non'); plusTard(function () { b.classList.remove('non'); }, 500); SON.doux(); humeur('pense');
        bulle((reste.indexOf(w) >= 0 ? signesDe(w).replace(/class="signe"/g, 'class="signe dans"') + ' viendra après. ' : sensDe(w)) + texte(q.a), paroles((reste.indexOf(w) >= 0 ? w + ' viendra après. ' : '') + q.a));
      });
    });
  }
  // deux réponses seulement, pour les plus petits
  function deux(a, k, x, aide) {
    tuiles(function (b) {
      if (b.getAttribute('data-c') === a.c) { b.classList.add('oui'); SON.bravo(); humeur('content'); bulle('Oui ! C’est <b>' + k.le + '</b>.', ['Oui ! C’est ' + k.le + '.', { zh: a.c }]); return true; }
      b.classList.add('non'); SON.doux(); humeur('pense'); bulle('Ça, c’est <b>' + x.le + '</b>. ' + aide, ['Ça, c’est ' + x.le + '. ' + aide]);
    }, 2600);
  }
  // les tuiles d'un quiz : quand(b) rend vrai si c'est gagné (on avance alors tout seul), 'attends' pour laisser lire
  function tuiles(quand, delai) {
    var fini = false;
    Array.prototype.forEach.call($('quiz').querySelectorAll('.tuile'), function (b) {
      b.addEventListener('click', function () {
        if (fini || b.classList.contains('non')) return;
        var r = quand(b);
        if (r) { fini = true; if (r === 'attends') prete(true); else bientot(delai || 1700); } else J.fautes++;
      });
    });
  }
  // fait apparaître les traits d'un caractère SVG un à un (et les compte)
  function apparait(svg, pas, compte) {
    var ps = svg.querySelectorAll('path'), cpt = svg.parentNode.querySelector('.compteur'), j = J.jeton;
    Array.prototype.forEach.call(ps, function (p) { p.style.opacity = 0.08; });
    if (cpt) cpt.textContent = '';
    Array.prototype.forEach.call(ps, function (p, i) {
      plusTard(function () { if (j !== J.jeton) return; p.style.opacity = 1; if (compte && cpt) { cpt.textContent = i + 1; SON.trait(i); } }, calme ? 0 : 300 + i * pas);
    });
  }
  /* le pinyin : enlever ou poser un ton */
  var VOY = { a: 'āáǎà', e: 'ēéěè', i: 'īíǐì', o: 'ōóǒò', u: 'ūúǔù', 'ü': 'ǖǘǚǜ' };
  function sansTon(p) { return Array.from(p).map(function (l) { for (var v in VOY) if (VOY[v].indexOf(l) >= 0) return v; return l; }).join(''); }
  function tonDe(p) { var t = 0; Array.from(p).forEach(function (l) { for (var v in VOY) { var i = VOY[v].indexOf(l); if (i >= 0) t = i + 1; } }); return t; }
  function avecTon(p, t) {   // l'accent va sur a ou e, sinon sur le o de « ou », sinon sur la dernière voyelle
    var i = p.indexOf('a'); if (i < 0) i = p.indexOf('e'); if (i < 0 && p.indexOf('ou') >= 0) i = p.indexOf('ou');
    if (i < 0) { for (var j = p.length - 1; j >= 0; j--) if (VOY[p[j]]) { i = j; break; } }
    return i < 0 ? p : p.slice(0, i) + VOY[p[i]][t - 1] + p.slice(i + 1);
  }

  $('montre').addEventListener('click', function () { if (!T.actif) return; SON.clic(); T.aides++; T.montre(); });
  $('efface').addEventListener('click', function () { SON.clic(); prete(false); T.recommence(); });
  $('suivant').addEventListener('click', function () { if ($('suivant').disabled) return; SON.clic(); suite(); });

  /* ---------- la fin d'une étape ---------- */
  function finEtape() {
    var S = moi(), e = J.e, premiere = !J.revision && !S.faites[e.id], adresse = '';
    if (J.traces) signale(J.rates * 3 <= J.traces, 'traces');   // avant la sauvegarde : le moteur sait alors que ce jeu dit lui-même ses résultats
    S.tour++;
    if (!J.revision) { S.faites[e.id] = (S.faites[e.id] || 0) + 1; delete S.encours; }
    garde();
    // un paquet de cartes, une seule fois par étape réussie ; le jeu marche sans ce fichier
    if (premiere && window.Paquet && typeof window.Paquet.donner === 'function') { try { adresse = window.Paquet.donner(petit() ? '4' : '7', 'pinceau-panda-' + etat.age + '-' + e.id) || ''; } catch (er) { } }
    ecran('fin'); $('titre').textContent = e.titre;
    $('finSur').textContent = J.revision ? 'Révision terminée' : 'Étape réussie';
    $('finTitre').textContent = e.titre;
    var cs = (e.neufs || []).concat(e.revus || []), box = $('finSignes'); box.innerHTML = '';
    if (!cs.length) cs = Array.from(e.signe);
    cs.slice(0, 8).forEach(function (c, i) {
      var d = document.createElement('div'); d.className = 'pose'; d.style.animationDelay = (0.25 + i * 0.12) + 's';
      var m = S.carnet[c];
      if (m && e.neufs || m && e.revus) { var cv = document.createElement('canvas'); d.appendChild(cv); dessineMain(cv, m.t, 110); } else d.innerHTML = signe(c);
      if (L.CAR[c] && (e.neufs || e.revus)) d.insertAdjacentHTML('beforeend', '<span class="pinyin t' + L.CAR[c].t + '">' + L.CAR[c].p + '</span>');
      box.appendChild(d);
    });
    $('finMots').innerHTML = (e.mots || []).map(function (w) { return '<span>' + signesDe(w) + '<i>' + entree(w).s + '</i></span>'; }).join('');
    $('tamponSigne').innerHTML = '<g transform="translate(18 18) scale(.082)"><g transform="translate(0 900) scale(1 -1)">' + H[e.signe].strokes.map(function (s) { return '<path d="' + s + '"/>'; }).join('') + '</g></g>';
    var t = $('tampon'); t.classList.remove('tape'); void t.getBoundingClientRect(); t.classList.add('tape');
    var c = $('cadeau'); c.hidden = !adresse; if (adresse) c.href = adresse;
    $('range').hidden = !Object.keys(S.carnet).length;
    var E = L.ETAPES[etat.age], suiv = E[E.indexOf(e) + 1];
    var bout = !J.revision && !suiv && joueur() ? etat.age === '3' && toutFait('3') ? '4' : etat.age === '7' && toutFait('7') ? '9' : '' : '';   // la série est finie : la suivante s'ouvre
    $('etapeSuivante').textContent = J.revision ? 'Retour au chemin' : suiv ? 'L’étape suivante' : bout ? 'La suite du chemin' : 'Retour au chemin';
    $('etapeSuivante').onclick = function () { SON.clic(); if (!J.revision && suiv) lance(suiv); else { if (bout) { etat.age = bout; garde(); } versCarte(); } };
    $('pandaFin').className = 'panda content';
    SON.fete(); plusTard(SON.pose, 620);
    parle([J.revision ? 'Révision terminée. Bravo !' : 'Bravo ! Étape réussie.' + (adresse ? ' Tu as gagné un paquet de cartes.' : '') + (petit() || jeunot() ? ' Pour continuer, touche le bouton rouge.' : '')]);
    petales();
  }
  function petales() {
    var p = $('petales'); p.innerHTML = ''; if (calme) return;
    for (var i = 0; i < 26; i++) {
      var s = document.createElement('i'); s.style.left = Math.round(Math.random() * 100) + '%'; s.style.animationDelay = (Math.random() * 2.2).toFixed(2) + 's';
      s.style.animationDuration = (3.4 + Math.random() * 2.6).toFixed(2) + 's'; s.style.setProperty('--r', Math.round(Math.random() * 360) + 'deg'); s.style.setProperty('--x', Math.round((Math.random() - 0.5) * 160) + 'px');
      p.appendChild(s);
    }
    setTimeout(function () { p.innerHTML = ''; }, 7000);
  }
  $('finCarnet').addEventListener('click', function () { SON.clic(); versCarnet(); });

  /* ---------- le chemin des étapes ---------- */
  var ditCarte = '';
  $('reecouter').addEventListener('click', function () { audio(); parle(document.body.getAttribute('data-ecran') === 'jeu' ? ditBulle : [ditCarte], true); });
  // avec un joueur, l'accueil annonce la série qui l'attend vraiment
  function annonce() {
    if (!joueur()) return;
    document.querySelector('.age[data-age="4"] span').textContent = petites() ? 'Des petits traits et des images' : 'Les gestes du pinceau et les premiers caractères';
    document.querySelector('.age[data-age="7"] span').textContent = grandes() ? 'Douze grandes missions : clés, mots, tons et phrases' : '60 caractères, les tons, le pinyin et des mots';
  }
  function versCarte() {
    var S = moi(), E = L.ETAPES[etat.age], ch = $('chemin'), prochaine = -1;
    var debut = avance();   // le panda attend à la première étape pas encore faite, à partir de celles qui conviennent au joueur
    E.map(function (e, i) { return (i + debut) % E.length; }).forEach(function (i) { if (prochaine < 0 && !S.faites[E[i].id]) prochaine = i; });
    ch.innerHTML = E.map(function (e, i) {
      return '<button type="button" class="etape' + (S.faites[e.id] ? ' faite' : '') + (i === prochaine ? ' ici' : '') + '" data-i="' + i + '" style="animation-delay:' + (i * 0.04) + 's">' +
        '<span class="rond-encre"><svg class="enso" viewBox="0 0 100 100" aria-hidden="true"><path d="M50 8C24 8 8 28 8 50s18 42 42 42s42-16 42-42c0-18-10-32-24-38" fill="none"/></svg>' + signe(e.signe) + '</span>' +
        '<b><small>' + (i + 1) + '.</small> ' + e.titre + '</b><i>' + riche(e.sous) + '</i>' + (S.faites[e.id] ? '<em class="cachet" aria-label="réussie">' + signe('好') + '</em>' : '') +
        (i === prochaine ? '<span class="panda petit">' + panda() + '</span>' : '') + '</button>';
    }).join('');
    Array.prototype.forEach.call(ch.querySelectorAll('.etape'), function (b) { b.addEventListener('click', function () { audio(); SON.clic(); lance(E[+b.getAttribute('data-i')]); }); });
    var nb = Object.keys(S.carnet).length;
    $('nbCarnet').textContent = nb ? '(' + nb + ')' : '';
    $('versRevision').hidden = Object.keys(S.srs).length < 3;
    ecran('carte');
    var autre = autreSerie(), ba = $('autreChemin'); ba.hidden = !autre;
    if (autre) { ba.textContent = autre[1]; ba.onclick = function () { SON.clic(); etat.age = autre[0]; garde(); versCarte(); }; }
    ditCarte = prochaine < 0 ? 'Choisis une étape.' : petit() ? 'Touche l’image où le panda t’attend.' : 'Choisis une étape. Le panda t’attend devant celle-ci : ' + E[prochaine].titre + '.';
    if (petit() || jeunot()) parle([ditCarte]);
  }
  $('versCarnet').addEventListener('click', function () { SON.clic(); versCarnet(); });
  $('versRevision').addEventListener('click', function () { SON.clic(); revision(); });
  // « Le panda choisit » : les caractères les plus en retard ou les moins bien sus
  function revision() {
    var cs = aRevoir(5, []), A = cs.map(function (c) { return { t: 'trace', c: c, m: petit() ? 'contour' : 'memoire', revu: true }; });
    if (!petit() && cs.length >= 3) A.splice(2, 0, { t: 'relie', cs: melange(cs).slice(0, 4) });
    if (petit() && cs.length >= 3) A.push({ t: 'ou', c: cs[0], parmi: cs });
    lance({ id: 'revision', titre: 'Le panda choisit', signe: cs[0], revus: cs }, A);
  }

  /* ---------- le carnet de calligraphie ---------- */
  function versCarnet() {
    var S = moi(), f = $('feuillets'), cs = L.CARACTERES.concat(L.GRANDS).filter(function (k) { return S.carnet[k.c]; });
    f.innerHTML = ''; $('carnetVide').hidden = !!cs.length;
    cs.forEach(function (k) {
      var b = document.createElement('button'); b.type = 'button'; b.className = 'feuillet'; b.setAttribute('data-c', k.c);
      var s = S.srs[k.c] || { b: 0 };
      b.innerHTML = '<canvas></canvas><span class="pinyin t' + k.t + '">' + k.p + '</span><b>' + k.s + '</b><span class="force" aria-label="su ' + s.b + ' sur 5">' + [1, 2, 3, 4, 5].map(function (i) { return '<i' + (i <= s.b ? ' class="ok"' : '') + '></i>'; }).join('') + '</span>';
      f.appendChild(b); dessineMain(b.querySelector('canvas'), S.carnet[k.c].t, 132);
      b.addEventListener('click', function () { SON.clic(); ouvreFeuillet(k); });
    });
    ecran('carnet');
  }
  function ouvreFeuillet(k) {
    parle([{ zh: k.c }, k.s], true);
    ouvre(k.s, '<div class="deux-signes"><div><canvas id="maMain"></canvas><small>de ta main</small></div><div>' + signe(k.c) + '<small>le modèle</small></div></div>' +
      '<p class="lecture">' + pinyin(k.p, k.t) + courbeTon(k.t) + ' <span class="aide">à peu près « ' + k.aide + ' »</span></p>' + (k.o ? '<p class="histoire-signe">' + riche(k.o) + '</p>' : '') +
      '<p><button type="button" class="gros" id="retrace">Le retracer</button></p>');
    dessineMain($('maMain'), moi().carnet[k.c].t, 150);
    $('retrace').addEventListener('click', function () {
      ferme(); lance({ id: 'carnet', titre: 'Mon carnet', signe: k.c, revus: [k.c] }, [{ t: 'trace', c: k.c, m: petit() ? 'contour' : 'memoire', revu: true }], 'carnet');
    });
  }

  /* ---------- les réglages ---------- */
  function ouvre(titre, html) { $('panneauTitre').textContent = titre; $('panneauCorps').innerHTML = html; $('voile').hidden = false; $('panneauFerme').focus(); }
  function ferme() { $('voile').hidden = true; }
  $('panneauFerme').addEventListener('click', function () { SON.clic(); ferme(); });
  $('voile').addEventListener('click', function (e) { if (e.target === $('voile')) ferme(); });
  document.addEventListener('keydown', function (e) { if (e.key === 'Escape' && !$('voile').hidden) ferme(); });
  function reglages() {
    chercheVoix();
    var zh = voix.zh ? '<p class="etat-voix oui"><b>Voix chinoise : trouvée</b> (' + voix.zh.name + '). Le panda dit chaque caractère en chinois.</p>'
      : '<p class="etat-voix non"><b>Il n’y a pas de voix chinoise sur cet appareil.</b> Le panda ne peut pas dire les mots en chinois : il affiche le pinyin et une aide de prononciation « à la française ». Pour l’entendre, ajoute une voix « chinois (Chine) » dans les réglages de synthèse vocale de l’appareil.</p>';
    var fr = !window.speechSynthesis ? '<p class="etat-voix non">Cet appareil ne sait pas lire à voix haute : les consignes restent écrites.</p>' : '';
    ouvre('Réglages', zh + fr +
      '<p><button type="button" class="gros clair" id="essaiVoix">Essayer la voix</button></p>' +
      '<label class="coche"><input type="checkbox" id="lireConsignes"' + (lit() ? ' checked' : '') + '> Lire les consignes à voix haute</label>' +
      (etat.age ? '<p><button type="button" class="gros clair" id="changeAge">' + (joueur() ? 'Accueil' : 'Changer d’âge') + '</button></p><p><button type="button" class="lien" id="oublie">' + (joueur() ? 'Effacer ce chemin et son carnet' : 'Effacer le chemin et le carnet des ' + etat.age + ' ans') + '</button></p>' : '') +
      '<p class="petit">Tracés et ordre des traits : hanzi-writer-data (David Chanin), d’après Make Me a Hanzi et les polices Arphic, sous Arphic Public License. <a href="donnees/SOURCE.md">Source et licence</a>.</p>');
    $('essaiVoix').addEventListener('click', function () { audio(); SON.bravo(); parle(['Bonjour ! En chinois, on dit :', { zh: '你好' }, voix.zh ? null : 'Mais je n’ai pas de voix chinoise ici.'], true); });
    $('lireConsignes').addEventListener('change', function () { etat.lire = this.checked; garde(); if (!this.checked) tais(); });
    if (etat.age) {
      $('changeAge').addEventListener('click', function () { ferme(); etat.lire = null; ecran('accueil'); });
      $('oublie').addEventListener('click', function () {
        if (this.getAttribute('data-sur')) { etat.ages[etat.age] = neuf(); garde(); ferme(); versCarte(); }
        else { this.setAttribute('data-sur', '1'); this.textContent = 'Vraiment tout effacer ? Touche encore pour confirmer.'; }
      });
    }
  }
  $('reglage').addEventListener('click', function () { SON.clic(); reglages(); });

  /* ---------- la barre ---------- */
  function majSon() { $('son').setAttribute('aria-pressed', String(!etat.son)); $('son').setAttribute('aria-label', etat.son ? 'Couper le son' : 'Remettre le son'); }
  $('son').addEventListener('click', function () { etat.son = !etat.son; garde(); majSon(); if (etat.son) { audio(); SON.clic(); } else tais(); });
  $('maison').addEventListener('click', function () {
    SON.clic();
    var e = document.body.getAttribute('data-ecran');
    if (e === 'jeu' && J.retour === 'carnet') versCarnet(); else if (e === 'carte') ecran('accueil'); else versCarte();
  });
  Array.prototype.forEach.call(document.querySelectorAll('.age'), function (b) {
    b.addEventListener('click', function () { etat.age = choisirSerie(b.getAttribute('data-age')); etat.lire = null; garde(); audio(); SON.clic(); chercheVoix(); versCarte(); if (!petit() && !jeunot()) parle(['Choisis une étape.']); });
  });

  /* ---------- départ ---------- */
  paysage();
  $('pandaAccueil').innerHTML = $('pandaJeu').innerHTML = $('pandaFin').innerHTML = panda();
  Array.prototype.forEach.call(document.querySelectorAll('i.signe[data-c]'), function (i) { i.outerHTML = signe(i.getAttribute('data-c')); });
  $('sceau').innerHTML = '<rect x="4" y="4" width="52" height="52" rx="9"/><g transform="translate(9 9) scale(.041)"><g transform="translate(0 900) scale(1 -1)">' + H['好'].strokes.map(function (s) { return '<path d="' + s + '"/>'; }).join('') + '</g></g>';
  majSon();
  var tRetaille = 0;
  function retaille() { if (document.body.getAttribute('data-ecran') === 'jeu') T.mesure(); }
  window.addEventListener('resize', function () { clearTimeout(tRetaille); tRetaille = setTimeout(retaille, 80); });
  window.addEventListener('orientationchange', function () { setTimeout(retaille, 250); });
  document.addEventListener('visibilitychange', function () { if (document.hidden) { tais(); T.lache(); } });
  document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ctxA && ctxA.state === 'running') ctxA.suspend(); } else if (ctxA && ctxA.state === 'suspended') ctxA.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
  // empêche la page de défiler ou de zoomer sous le pinceau
  $('jeu').addEventListener('touchmove', function (e) { if (e.target.id === 'vif') e.preventDefault(); }, { passive: false });
  ecran('accueil');

  // pour les essais automatiques
  window.__pinceau = { T: T, J: J, etat: etat, comparer: comparer, verdict: verdict, TOL: TOL, geoGeste: geoGeste, quelTon: quelTon, geo: geo, derouler: derouler, voix: voix };
})();
