/* Les deux côtés — le jeu. On choisit une histoire et par qui commencer ; on la vit, on dit ce que l'on croit de l'autre ;
   on passe de l'autre côté ; puis la scène s'ouvre en entier et l'on entend les deux pensées, au même instant.
   Aucune note, aucun point : on revient en arrière quand on veut, et l'on peut toujours essayer autrement.
   Rien ne sort de l'appareil. « jeu-emotions-deux-journal » garde les histoires vécues ; comme le journal des petites histoires, cette clé ne compte pas dans le niveau. */
(function () {
'use strict';
window.Cahier.habiller(document.body, (window.Joueurs && Joueurs.possible && Joueurs.actif() || {}).age || 8, 'F', 'vivre');      // the common style: letters, sizes and inks follow the age
var EN = window.Enfants, LI = window.Lieux, O = window.Decors.O, H = window.DeuxCotes, CLE = 'jeu-emotions-deux-journal';
var $ = function (s, r) { return (r || document).querySelector(s); }, $$ = function (s, r) { return [].slice.call((r || document).querySelectorAll(s)); };
var calme = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches);
var memo = { vues: [], muet: false };
try { var lu = JSON.parse(localStorage.getItem(CLE) || '{}') || {}; memo.muet = lu.muet === true; if (Array.isArray(lu.vues)) memo.vues = H.map(function (h) { return h.id; }).filter(function (i) { return lu.vues.indexOf(i) >= 0; }); } catch (e) { /* sauvegarde illisible : on repart de zéro */ }
function noter() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* navigation privée */ } }
function typo(t) { return String(t).replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
function esc(t) { return typo(t).replace(/&/g, '&amp;').replace(/</g, '&lt;'); }
function nom(q) { return EN.QUI[q].nom; }

/* ---------- le son ---------- */
var ctx = null;
function note(f, t0, d, vol) {
  if (memo.muet) return;
  if (!ctx) { var A = window.AudioContext || window.webkitAudioContext; if (!A) return; try { ctx = new A(); } catch (e) { return; } }
  if (ctx.state === 'suspended') ctx.resume();
  var o = ctx.createOscillator(), g = ctx.createGain(), t = ctx.currentTime + t0; o.type = 'triangle'; o.frequency.value = f;
  g.gain.setValueAtTime(.0001, t); g.gain.linearRampToValueAtTime(vol || .08, t + .02); g.gain.exponentialRampToValueAtTime(.0001, t + d); o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + d + .05);
}
var sons = { clic: function () { note(520, 0, .1); }, pense: function () { note(660, 0, .25, .05); note(880, .1, .35, .05); }, cote: function () { [392, 494, 587, 784].forEach(function (f, i) { note(f, i * .11, .4, .07); }); }, fin: function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * .14, .5, .08); }); } };

/* ---------- la voix : une petite file de phrases ; chaque personnage pense avec sa hauteur à lui ---------- */
var file = [], tour = 0, voixDe = {};
function voix(l) { if (!window.speechSynthesis) return null; if (voixDe[l]) return voixDe[l]; var p = l.slice(0, 2), v = speechSynthesis.getVoices().filter(function (x) { return x.lang.slice(0, 2).toLowerCase() === p; }); return voixDe[l] = v.filter(function (x) { return x.lang.replace('_', '-') === l; })[0] || v[0] || null; }
function chut() { tour++; if (window.speechSynthesis) try { speechSynthesis.cancel(); } catch (e) { /* pas de voix */ } $$('.dite').forEach(function (e) { e.classList.remove('dite'); }); }
/* l : [{ t: texte, q: personnage qui pense, l: langue, e: élément à montrer pendant qu'on le dit }] */
function dire(l) {
  file = l; chut(); if (memo.muet || !window.speechSynthesis) return;
  var moi = tour;
  l.forEach(function (x) {
    if (!x.t) return;
    try {
      var net = x.t.replace(/[«»]/g, '').replace(/\s+/g, ' ').trim(), u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(x.t, net) : net); u.lang = x.l || 'fr-FR'; var v = voix(u.lang); if (v) u.voice = v;
      u.rate = .93; u.pitch = x.q ? EN.QUI[x.q].voix : 1.05;
      u.onstart = function () { if (moi !== tour) return; $$('.dite').forEach(function (e) { e.classList.remove('dite'); }); if (x.e && x.e.isConnected) x.e.classList.add('dite'); };
      u.onend = function () { if (moi === tour && x.e) x.e.classList.remove('dite'); };
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix */ }
  });
}

/* ---------- dessiner une scène ---------- */
function bulle(x, y, r, dessin, px, py, qui) {
  return '<g class="pensee" data-q="' + qui + '"><circle cx="' + (px + (x - px) * .12) + '" cy="' + (py + (y - py) * .12) + '" r="' + r * .1 + '"/><circle cx="' + (px + (x - px) * .32) + '" cy="' + (py + (y - py) * .32) + '" r="' + r * .17 + '"/>' +
    '<path d="M' + (x - r * .62) + ',' + (y + r * .72) + ' a' + r * .5 + ',' + r * .5 + ' 0 0 1 ' + -r * .36 + ',' + -r * .86 + ' a' + r * .56 + ',' + r * .56 + ' 0 0 1 ' + r * .6 + ',' + -r * .76 + ' a' + r * .62 + ',' + r * .5 + ' 0 0 1 ' + r * .92 + ',' + r * .06 + ' a' + r * .52 + ',' + r * .52 + ' 0 0 1 ' + r * .44 + ',' + r * .8 + ' a' + r * .48 + ',' + r * .48 + ' 0 0 1 ' + -r * .46 + ',' + r * .76 + 'Z"/>' + LI.objet(dessin, x - r * .56, y - r * .62, Math.round(r * 1.14)) + '</g>';
}
function parole(x, y, lignes, v) {
  if (window.Langues && Langues.t) lignes = lignes.map(function (t) { return Langues.t(t); });      // traduites avant d’être mesurées : la bulle a la taille de ses mots
  var l = Math.max.apply(null, lignes.map(function (t) { return t.length; })) * 15.5 + 40, h = lignes.length * 33 + 22, g = Math.max(v[0] + 8, Math.min(v[0] + v[1] - l - 8, x - l / 2)), px = Math.max(g + 30, Math.min(g + l - 30, x));
  return '<g class="parole"><path d="M' + (px - 13) + ',' + (y - 3) + ' L' + px + ',' + (y + 24) + ' L' + (px + 13) + ',' + (y - 3) + 'Z"/><rect x="' + g + '" y="' + (y - h) + '" width="' + l + '" height="' + h + '" rx="24"/>' + lignes.map(function (t, i) { return '<text x="' + (g + l / 2) + '" y="' + (y - h + 39 + i * 33) + '" text-anchor="middle" translate="no">' + esc(t) + '</text>'; }).join('') + '</g>';
}
/* o : { moi: personnage du joueur, pense: { personnage: dessin }, fixe: 1 pour une vignette } */
function dessine(h, s, o) {
  o = o || {}; var v = s.v || [0, 960], haut = 480 - v[1] * .75, out = '', bulles = '', dit = s.dit;
  out += LI.FOND[h.lieu];
  (h.meubles || []).concat(s.m || []).forEach(function (m) { out += LI.MEUBLES[m[0]](m[1]); });
  (s.o || []).forEach(function (x) { out += LI.objet(x[0], x[1] - x[3] / 2, x[2] - x[3], x[3]); });
  function toutou() { var c = s.chien; if (c) out += '<g class="chien" transform="translate(' + c[0] + ',446) scale(' + c[1] + ')">' + EN.chien('', c[2]) + '</g>'; }
  if (s.chien && !s.chien[2]) toutou();
  var deux = o.pense ? s.g.filter(function (g) { return o.pense[g[0]]; }) : [], milieu = deux.length === 2 ? (deux[0][1] + deux[1][1]) / 2 : 0;      // deux pensées : chacune part de son côté
  s.g.forEach(function (g) {
    var a = g[3] || {}, q = g[0], e = EN.enfant(q, g[2], a), z = e.z * (a.z || 1) * (h.id === 'escargot' && q === 'anouk' && a.z ? 1.2 : 1), y = a.y || 440, sommet = y + e.haut / e.z * z, ty = y + e.tete / e.z * z;
    out += '<g transform="translate(' + g[1] + ',' + y + ') scale(' + z + ')"><ellipse rx="' + (EN.QUI[q].roues ? 78 : 50) + '" ry="9" cy="2" fill="#1d2b4f" opacity=".13"/>' + (o.moi === q ? '<ellipse class="moi" rx="' + (EN.QUI[q].roues ? 84 : 60) + '" ry="13" cy="3"/>' : '') + '<g class="vit e-' + g[2].replace(/\d$/, '') + '">' + e.h + '</g></g>';
    var parle = dit && dit[0] === q, sens = milieu ? (g[1] < milieu ? 1 : -1) : a.t || 1;
    if (parle) bulles += parole(g[1] + sens * (o.pense && o.pense[q] ? 62 : 24), Math.max(haut + (dit.length - 1) * 33 + 30, sommet - 26), dit.slice(1), v);
    if (o.pense && o.pense[q]) {
      var r = Math.max(50, v[1] * .088), bx = g[1] - sens * (parle ? 100 : 34) * (v[1] / 600), by = parle ? sommet + 6 : sommet - r * .95;
      if (by < haut + r + 4) { by = haut + r + 4; bx = g[1] - sens * Math.max(112 * z, r + 70); if (bx < v[0] + r || bx > v[0] + v[1] - r) bx = g[1] + sens * Math.max(112 * z, r + 70); }
      bx = Math.max(v[0] + r + 4, Math.min(v[0] + v[1] - r - 4, bx));
      bulles += bulle(bx, by, r, o.pense[q], g[1] + (bx - g[1]) * .2, by > sommet ? ty : sommet + 4, q);
    }
  });
  if (s.chien && s.chien[2]) toutou();
  (s.d || []).forEach(function (x) { out += LI.objet(x[0], x[1] - x[3] / 2, x[2] - x[3], x[3]); });
  var ciel = { chambre: '#fdebd3', cour: '#d6eefa', portail: '#d6eefa', parc: '#d6eefa', jardin: '#d6eefa', classe: '#e4f1e6', salon: '#fbe3e0' }[h.lieu];
  return '<svg class="perso scene' + (o.fixe ? ' fige' : '') + '" viewBox="' + [v[0], haut, v[1], v[1] * .75].join(' ') + '" aria-hidden="true" focusable="false"><rect x="-200" y="-300" width="1400" height="302" fill="' + ciel + '"/>' + out + bulles + '</svg>';
}
/* Montrer une scène ; le cadre glisse de l'ancien morceau vers le nouveau. Un morceau : [gauche, haut, largeur]. */
var vueAvant = null, glisse = 0;
function vue(s) { var v = s.v || [0, 960]; return [v[0], 480 - v[1] * .75, v[1]]; }
function cadrer(v) {
  var de = vueAvant, svg = $('#scene svg'), t0 = 0, dure = v[2] > 800 ? 1100 : 500; vueAvant = v; cancelAnimationFrame(glisse);
  function met(x, y, w) { svg.setAttribute('viewBox', [x, y, w, w * .75].join(' ')); }
  if (!de || calme || String(de) === String(v)) { met(v[0], v[1], v[2]); return; }
  met(de[0], de[1], de[2]);
  glisse = requestAnimationFrame(function pas(t) { if (!t0) t0 = t; var k = Math.min(1, (t - t0) / dure), e = 1 - Math.pow(1 - k, 3); met(de[0] + (v[0] - de[0]) * e, de[1] + (v[1] - de[1]) * e, de[2] + (v[2] - de[2]) * e); if (k < 1) glisse = requestAnimationFrame(pas); });
}
function montrer(h, s, o) { $('#scene').innerHTML = dessine(h, s, o); $('#loupes').innerHTML = ''; cadrer(vue(s)); }

/* Deux loupes trop proches s'écartent : le doigt n'en touche qu'une. p : places, en part de la largeur. */
function ecarter(p) {
  var l = $('#cadre').clientWidth || 330, m = 56, b = 26, n, i, j, k, x, y, d;
  p = p.map(function (a) { return [a[0] * l, a[1] * l]; });
  for (n = 0; n < 40; n++) {
    for (i = 0; i < p.length; i++) for (j = i + 1; j < p.length; j++) {
      x = p[j][0] - p[i][0]; y = p[j][1] - p[i][1]; d = Math.sqrt(x * x + y * y) || 1;
      if (d < m) { k = (m - d) / d / 2 + 0.01; p[i][0] -= x * k; p[i][1] -= y * k; p[j][0] += x * k; p[j][1] += y * k; }
    }
    p.forEach(function (a) { a[0] = Math.max(b, Math.min(l - b, a[0])); a[1] = Math.max(b, Math.min(l * 0.75 - b, a[1])); });
  }
  $$('.loupe').forEach(function (e, q) { e.style.left = p[q][0] / l * 100 + '%'; e.style.top = p[q][1] / (l * 0.75) * 100 + '%'; });
}

/* ---------- le panneau : un texte, une pensée, des boutons ---------- */
var FL = '<svg class="fl" viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12h13M12 5l7 7-7 7"/></svg>', RE = '<svg class="fl" viewBox="0 0 24 24" aria-hidden="true"><path d="M14 5l-7 7 7 7"/></svg>', AU = '<svg class="fl" viewBox="0 0 24 24" aria-hidden="true"><path d="M5 8h9a5 5 0 0 1 0 10H8M9 4L5 8l4 4"/></svg>';
function dessin(i) { return '<span class="dessin">' + O[i] + '</span>'; }
function garde(b, f) { var ne = performance.now(); b.addEventListener('click', function () { if (performance.now() - ne < 350) return; f(b); }); }
/* o : { t, p, qui, choix: [{ t, i|tete }], prendre, avant, suite, mot, autre, vus } */
function panneau(o) {
  var h = '<div class="mots">';
  if (o.titre) h += '<h2>' + esc(o.titre) + '</h2>';
  if (o.t) h += '<p class="dit">' + esc(o.t) + (o.etr ? ' <q lang="pt">' + o.etr + '</q>' : '') + '</p>';
  if (o.p) h += '<p class="pense">' + EN.portrait(o.qui, 'calme') + '<span>' + esc(o.p) + '</span></p>';
  h += '</div>';
  if (o.choix) h += '<div class="choix c' + o.choix.length + (o.classe ? ' ' + o.classe : '') + '">' + o.choix.map(function (c, i) { return '<button type="button" class="opt' + (o.vus && o.vus.indexOf(i) >= 0 ? ' vu' : '') + '" data-i="' + i + '">' + (c.tete ? EN.portrait(c.tete, 'joie1') : dessin(c.i)) + '<b>' + esc(c.t) + '</b></button>'; }).join('') + '</div>';
  h += '<div class="pied">' + (o.avant && !o.autre ? '<button type="button" class="revenir" aria-label="Revenir en arrière">' + RE + '</button>' : '') + (o.autre ? '<button type="button" class="gros leger autre">' + (o.autreDessin || AU) + '<span>' + (o.motAutre || 'Essayer autrement') + '</span></button>' : '') +
    (o.suite ? '<button type="button" class="gros suite">' + (o.motAvant || '') + '<span>' + esc(o.mot || 'Continuer') + '</span>' + FL + '</button>' : '') + '</div>';
  var P = $('#panneau'); P.innerHTML = h; P.scrollTop = 0;
  $$('.opt', P).forEach(function (b) { garde(b, function () { o.prendre(+b.dataset.i, b); }); });
  if (o.avant && !o.autre) garde($('.revenir', P), function () { sons.clic(); o.avant(); });
  if (o.autre) garde($('.autre', P), function () { sons.clic(); o.autre(); });
  if (o.suite) garde($('.suite', P), function () { sons.clic(); o.suite(); });
  // ce qui se dit : le texte, la pensée, puis chaque choix (le bouton se montre pendant qu'on le lit)
  var l = []; if (o.titre) l.push({ t: o.titre + '.' }); if (o.t) l.push({ t: o.t, e: $('.dit', P) }); if (o.etr) l.push({ t: o.etr, l: 'pt-PT', q: 'rosa' }); if (o.p) l.push({ t: o.p, q: o.qui, e: $('.pense', P) });
  if (o.choix) o.choix.forEach(function (c, i) { l.push({ t: c.t, e: $$('.opt', P)[i] }); });
  if (o.guide) l.push({ t: o.guide, e: $('.suite', P) });
  if (o.muet !== 1) dire(l); return l;
}
function toi(q) { var b = $('#toi'); b.hidden = !q; b.innerHTML = q ? EN.portrait(q, 'joie1') + '<span>' + (EN.QUI[q].nom === 'Papa' || EN.QUI[q].nom === 'Mamie' ? 'Tu es ' + (q === 'papa' ? 'le papa' : 'la mamie') : 'Tu es ' + nom(q)) + '</span>' : ''; }

/* ====================== une histoire ====================== */
var etat = null;
function commencer(i) {
  var h = H[i], idee = null, premier = 'a';
  $('#liste').hidden = true; $('#histoire').hidden = false; $('#maison').hidden = false; $('#retour').hidden = true; vueAvant = null; corps('histoire');
  function qui(c) { return h[c].qui; }
  function autre(c) { return c === 'a' ? 'b' : 'a'; }
  function choisir() {
    toi(null); montrer(h, h.couv);
    panneau({ titre: h.titre, t: 'Qui veux-tu être en premier ?', classe: 'tetes', choix: ['a', 'b'].map(function (c) { return { t: nom(qui(c)), tete: qui(c) }; }), prendre: function (k) { sons.clic(); premier = k ? 'b' : 'a'; pas(premier, 0); } });
  }
  function pas(c, n) {                 // une étape d'un côté
    var P = h[c].pas, x = P[n], q = qui(c), avant = n ? function () { pas(c, n - 1); } : c === premier ? choisir : function () { passage(); }, suite = function () { if (n + 1 < P.length) pas(c, n + 1); else if (c === premier) deviner(); else reponse(); };
    toi(q); etat = { c: c, n: n };
    if (x.regarde) return regarder(x, q, avant, suite);
    if (x.essaie) return essayer(x, q, [], avant, suite);
    var pense = {}; pense[q] = x.i; montrer(h, x.s, { moi: q, pense: pense });
    panneau({ t: x.t, etr: x.etr, p: x.p, qui: q, avant: avant, suite: suite, guide: n || c !== premier ? '' : 'Touche la flèche pour continuer.' });
  }
  function regarder(x, q, avant, suite, vus) {     // on touche une loupe : l'image s'approche
    vus = vus || []; montrer(h, x.s, { moi: q }); var v = vue(x.s);
    $('#loupes').innerHTML = x.c.map(function (c, i) { return '<button type="button" class="loupe' + (vus.indexOf(i) >= 0 ? ' vu' : '') + '" data-i="' + i + '" aria-label="Regarder : ' + typo(c.n) + '" style="left:' + (c.x - v[0]) / v[2] * 100 + '%;top:' + (c.y - v[1]) / (v[2] * .75) * 100 + '%">' + O.loupe + '</button>'; }).join('');
    ecarter(x.c.map(function (c) { return [(c.x - v[0]) / v[2], (c.y - v[1]) / v[2]]; }));
    panneau({ t: x.regarde, avant: avant, suite: vus.length ? suite : null, guide: vus.length ? '' : 'Touche une loupe.' });
    $$('.loupe').forEach(function (b, i) {
      garde(b, function () {
        var c = x.c[i], l = 270, encore = function () { regarder(x, q, avant, suite, vus); }; sons.pense(); if (vus.indexOf(i) < 0) vus.push(i); $('#loupes').innerHTML = '';
        cadrer([Math.max(v[0], Math.min(v[0] + v[2] - l, c.x - l / 2)), Math.max(v[1], Math.min(480 - l * .75, c.y - l * .375)), l]);
        panneau({ titre: c.n, t: c.t, avant: encore, autre: vus.length < x.c.length ? encore : null, motAutre: 'Regarder encore', autreDessin: '<span class="petiteloupe">' + O.loupe + '</span>', suite: suite, guide: vus.length === 1 ? 'Regarde encore, ou continue.' : '' });
      });
    });
  }
  function essayer(x, q, vus, avant, suite, apres) {        // un choix, son effet, et le droit d'essayer autrement
    montrer(h, x.s, q ? { moi: q } : {});
    panneau({ t: x.essaie, choix: x.c, vus: vus, avant: avant, prendre: function (i) {
      var c = x.c[i]; sons.clic(); if (vus.indexOf(i) < 0) vus.push(i); montrer(h, c.s, q ? { moi: q } : {});
      panneau({ t: c.dit, avant: function () { essayer(x, q, vus, avant, suite); }, autre: vus.length < x.c.length ? function () { essayer(x, q, vus, avant, suite); } : null, suite: suite, guide: vus.length === 1 ? 'Tu peux essayer autrement, ou continuer.' : '' });
    } });
  }
  function deviner() {
    var d = h[premier].devine, l = h[premier].pas; toi(qui(premier)); montrer(h, h.couv, { moi: qui(premier) });
    panneau({ t: d.q, choix: d.c, avant: function () { pas(premier, l.length - 1); }, prendre: function (i) { sons.clic(); idee = i; passage(); } });
  }
  function passage() {                 // on change de côté
    var c = autre(premier), q = qui(c); toi(null); sons.cote(); vueAvant = null;
    $('#scene').innerHTML = '<div class="passage"><span class="un">' + EN.portrait(qui(premier), 'surprise') + '</span><svg class="tourne" viewBox="0 0 100 60" aria-hidden="true"><path d="M8,34 Q50,-10 88,26 M88,26 l-3,-17 M88,26 l-17,-2"/></svg><span class="deux">' + EN.portrait(q, 'joie1') + '</span></div>'; $('#loupes').innerHTML = '';
    panneau({ t: 'Garde ton idée. On remonte le temps, et on change de côté : te voilà ' + (q === 'papa' ? 'dans les chaussures de Papa' : q === 'mamie' ? 'dans les pantoufles de Mamie' : 'à la place ' + (/^[AEIOUYÉ]/.test(nom(q)) ? 'd’' : 'de ') + nom(q)) + ' !', avant: deviner, suite: function () { pas(c, 0); }, mot: 'J’y vais' });
  }
  function reponse() {                 // l'idée du début, et ce qui était vrai
    var d = h[premier].devine, c = autre(premier); toi(null); montrer(h, h.couv);
    panneau({ t: idee === null ? 'En vrai :' : 'Ton idée, au début :', avant: function () { pas(c, h[c].pas.length - 1); }, suite: function () { ensemble(0); }, mot: 'Voir les deux côtés', muet: 1 });
    var m = $('#panneau .mots'); if (idee !== null) m.insertAdjacentHTML('beforeend', '<p class="idee">' + dessin(d.c[idee].i) + '<span>' + esc(d.c[idee].t) + '</span></p>');
    m.insertAdjacentHTML('beforeend', '<p class="vrai">' + EN.portrait(qui(c), 'joie1') + '<span>' + esc(d.vrai) + '</span></p>');
    dire(idee === null ? [{ t: 'En vrai :' }, { t: d.vrai, e: $('.vrai') }] : [{ t: 'Ton idée, au début :' }, { t: d.c[idee].t, e: $('.idee') }, { t: 'Et voici ce que tu sais maintenant. ' + d.vrai, e: $('.vrai') }]);
  }
  function ensemble(n) {               // le même instant, avec les deux pensées
    var x = h.ensemble[n], ouvert = {}; toi(null);
    function suite() { if (n + 1 < h.ensemble.length) ensemble(n + 1); else fini(); }
    function avant() { if (n) ensemble(n - 1); else reponse(); }
    function deux(qi) {
      var pense = {}; ['a', 'b'].forEach(function (c) { if (ouvert[c]) pense[qui(c)] = x[c][1]; }); montrer(h, x.s, { pense: pense });
      var tout = ouvert.a && ouvert.b;
      panneau({ titre: x.t, t: qi ? '' : n ? 'Et là, que pensaient-ils ?' : 'Voici le même moment, vu en entier. Touche chacun pour entendre ce qu’il pensait.', avant: avant, suite: tout ? suite : null, muet: 1,
        classe: 'penses', choix: ['a', 'b'].map(function (c) { return { t: ouvert[c] ? x[c][0] : nom(qui(c)), tete: qui(c) }; }), prendre: function (k) { var c = k ? 'b' : 'a'; ouvert[c] = 1; sons.pense(); deux(c); } });
      $$('#panneau .opt').forEach(function (b, k) { if (ouvert[k ? 'b' : 'a']) b.classList.add('ouvert'); else b.classList.add('ferme'); });
      if (qi) dire([{ t: x[qi][0], q: qui(qi), e: $$('#panneau .opt')[qi === 'a' ? 0 : 1] }]); else dire([{ t: x.t + '.' }, { t: $('#panneau .dit').textContent }, { t: nom(qui('a')), e: $$('#panneau .opt')[0] }, { t: nom(qui('b')), e: $$('#panneau .opt')[1] }]);
    }
    deux(null);
  }
  function fini() {
    essayer({ essaie: h.suite.q, s: h.suite.s, c: h.suite.c }, null, [], function () { ensemble(h.ensemble.length - 1); }, function () {
      montrer(h, h.fin.s); sons.fin(); if (memo.vues.indexOf(h.id) < 0) { memo.vues.push(h.id); noter(); }
      panneau({ t: h.fin.t, avant: fini, suite: envrai });
    });
  }
  function envrai() {
    vueAvant = null; $('#loupes').innerHTML = '';
    $('#scene').innerHTML = '<div class="envrai"><span>' + EN.portrait(h.a.qui, 'joie') + '</span>' + dessin(h.vrai.i) + '<span>' + EN.portrait(h.b.qui, 'joie') + '</span></div>';
    panneau({ titre: 'À faire en vrai', t: h.vrai.t + (h.vrai.plus ? ' ' + h.vrai.plus : ''), avant: fini, suite: liste, mot: 'Les histoires' });
  }
  choisir();
}

/* ====================== la liste des histoires ====================== */
function corps(e) { document.body.dataset.ecran = e; }
function liste() {
  chut(); toi(null); vueAvant = null; $('#histoire').hidden = true; $('#liste').hidden = false; $('#maison').hidden = true; $('#retour').hidden = false; corps('liste');
  var fort = 0; try { var J = window.Joueurs; if (J && J.actif && J.actif() && J.difficulte) fort = J.difficulte(); } catch (e) { /* sans joueur */ }
  var ordre = H.slice().sort(function (a, b) { return fort >= 7 ? (a.tout || 0) - (b.tout || 0) : 0; }), pro = ordre.filter(function (h) { return memo.vues.indexOf(h.id) < 0; })[0];
  $('#rangs').innerHTML = [['Des histoires toutes simples', 1], ['Des histoires à secrets', 0]].map(function (r) {
    return '<h2>' + r[0] + '</h2><div class="rang">' + H.map(function (h, i) {
      if (!!h.tout !== !!r[1]) return ''; var vue = memo.vues.indexOf(h.id) >= 0;
      return '<button type="button" class="carte' + (h === pro ? ' prochaine' : '') + '" data-i="' + i + '" aria-label="' + typo(h.titre) + (vue ? ' (déjà vécue)' : '') + '">' + dessine(h, h.couv, { fixe: 1 }) + '<b>' + esc(h.titre) + '</b>' + (vue ? '<i>' + O.coeur + '</i>' : '') + '</button>';
    }).join('') + '</div>';
  }).join('');
  $$('.carte').forEach(function (b) { garde(b, function () { sons.clic(); commencer(+b.dataset.i); }); });
  dire([{ t: 'Les deux côtés. Tu vas vivre la même histoire deux fois : une fois avec l’un, une fois avec l’autre.' }, { t: 'Touche une image.', e: $('.carte.prochaine') }]);
}

function majSon() { document.body.classList.toggle('muet', memo.muet); $('#son').setAttribute('aria-pressed', memo.muet); $('#son').setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
$('#son').addEventListener('click', function () { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) { chut(); if (ctx) ctx.suspend(); } else { sons.clic(); dire(file); } });
$('#dis').addEventListener('click', function () { if (memo.muet) { memo.muet = false; noter(); majSon(); } dire(file); });
$('#maison').addEventListener('click', function () { sons.clic(); liste(); });
window.addEventListener('pagehide', chut);
document.addEventListener('visibilitychange', function () { if (document.hidden) { chut(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended' && !memo.muet) ctx.resume(); });
if (window.speechSynthesis && speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', function () { voixDe = {}; });
majSon(); liste();
})();
