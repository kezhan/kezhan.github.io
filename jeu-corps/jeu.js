/* Mon corps, quelle machine ! — le jeu.
   Six façons de jouer (glisser, toucher, frotter, suivre le tube, faire battre le cœur, respirer) servent aux vingt premières missions ; les dix difficiles et leur pavé de chiffres sont dans grands.js.
   Rien ne sort de l'appareil : seules les missions réussies et le réglage du son sont gardés dans le navigateur. */
(function () {
'use strict';
var NS = 'http://www.w3.org/2000/svg', CLE = 'jeu-corps';
var $ = function (s, r) { return (r || document).querySelector(s); };
var $$ = function (s, r) { return [].slice.call((r || document).querySelectorAll(s)); };
var calme = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
var scene = $('#scene'), corps = document.body;
var COUL = ['#ff6f5e', '#19b6a4', '#ffc54a', '#6fb7ff', '#ff9fb0', '#9a6fe0'];

var memo = { fait: { 4: [], 7: [], 9: [] }, muet: false };
try {
  var lu = JSON.parse(localStorage.getItem(CLE) || '{}');
  if (lu && lu.fait) [4, 7, 9].forEach(function (a) {   // on ne garde que des numéros de mission : une mémoire abîmée ne casse rien
    if (Array.isArray(lu.fait[a])) memo.fait[a] = lu.fait[a].filter(function (n, i, t) { return typeof n === 'number' && n >= 0 && n < 20 && n % 1 === 0 && t.indexOf(n) === i; });
  });
  memo.muet = !!(lu && lu.muet);
} catch (e) { /* navigation privée : le jeu marche sans mémoire */ }
function noter() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) {} }

// six étapes, une par année d'école (annees.js) : l'enfant arrive à la sienne, et toutes restent ouvertes
var JR = window.Joueurs, fautes = 0, marche = 0;
function habit(a) { window.Cahier.habiller(document.body, (JR && JR.possible && JR.actif() || {}).age || a, 'F', 'sciences'); }   // the common style: letters, corners and inks follow the age
habit(4);
function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
function cran() { return joueur() ? JR.difficulte() : 0; }
function toutFait(m) { return ETAPES[m][1].every(function (x) { return memo.fait[x[0]].indexOf(x[1]) >= 0; }); }
function choisirMarche(p) {   // le niveau du joueur ; sans joueur, la porte touchée
  if (!joueur()) return p === 4 ? 0 : 2; var c = cran();
  return c < 5 || c < 6 && !toutFait(0) ? 0 : c < 7 ? 1 : c < 8 ? 2 : c < 9 ? 3 : c < 10.5 ? 4 : 5;
}

var age = 4, liste = [], enCours = null, minuteries = [], clavier = null, auRevoir = null, sonde = null;   // sonde : ce que la mission attend (pour verifier.js)

/* ---------- petits outils ---------- */
function apres(ms, f) { var id = setTimeout(function () { minuteries.splice(minuteries.indexOf(id), 1); f(); }, calme ? Math.min(ms, 700) : ms); minuteries.push(id); return id; }
function melange(a) { a = a.slice(); for (var i = a.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), t = a[i]; a[i] = a[j]; a[j] = t; } return a; }
function pt(ev) { var p = scene.createSVGPoint(), m = scene.getScreenCTM(); p.x = ev.clientX; p.y = ev.clientY; return m ? p.matrixTransform(m.inverse()) : { x: 0, y: 0 }; }
function svgEl(h) { var t = document.createElementNS(NS, 'g'); t.innerHTML = h; return t.firstChild; }
function dist(ax, ay, bx, by) { return Math.sqrt((ax - bx) * (ax - bx) + (ay - by) * (ay - by)); }
function F(x, y, s) { var f = function (cx, cy) { return [x + cx * s, y + cy * s]; }; f.tr = 'translate(' + x + ',' + y + ') scale(' + s + ')'; f.s = s; return f; }
function centre(c, cx, cy) { return D.g('translate(' + -cx + ',' + -cy + ')', c); }
function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }

/* ---------- le son : Web Audio pour les bruits, la voix du navigateur pour les consignes ---------- */
var ctx = null, voix = null;
function audio() {
  if (memo.muet) return null;
  if (!ctx) { var A = window.AudioContext || window.webkitAudioContext; if (!A) return null; try { ctx = new A(); } catch (e) { return null; } }
  if (ctx.state === 'suspended') ctx.resume();
  return ctx;
}
function note(f, t0, d, type, vol, f2) {
  var c = audio(); if (!c) return;
  var o = c.createOscillator(), g = c.createGain(), t = c.currentTime + (t0 || 0);
  o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + d);
  g.gain.setValueAtTime(0.0001, t); g.gain.linearRampToValueAtTime(vol || .16, t + .015); g.gain.exponentialRampToValueAtTime(.0001, t + d);
  o.connect(g); g.connect(c.destination); o.start(t); o.stop(t + d + .05);
}
var souffle = null;
var sons = {
  prend: function () { note(440, 0, .08, 'sine', .09); },
  pose: function () { note(660, 0, .14, 'triangle', .15); note(990, .08, .22, 'triangle', .11); },
  oups: function () { fautes++; note(310, 0, .16, 'sine', .11); note(262, .14, .24, 'sine', .09); },
  etape: function () { [523, 659, 784].forEach(function (f, i) { note(f, i * .09, .26, 'triangle', .13); }); },
  bravo: function () { [523, 659, 784, 1047, 784, 1047, 1319].forEach(function (f, i) { note(f, i * .12, .38, 'triangle', .15); }); },
  bulle: function () { note(700 + Math.random() * 500, 0, .07, 'sine', .05, 1400); },
  croc: function () { note(180, 0, .07, 'square', .07, 90); },
  coeur: function () { note(95, 0, .14, 'sine', .4, 45); note(80, .17, .12, 'sine', .28, 40); },
  air: function (entre) {   // un souffle : du bruit filtré qui monte (inspire) ou descend (expire)
    var c = audio(); if (!c) return;
    sons.airStop();
    var n = c.sampleRate * 2, b = c.createBuffer(1, n, c.sampleRate), d = b.getChannelData(0), i;
    for (i = 0; i < n; i++) d[i] = Math.random() * 2 - 1;
    var s = c.createBufferSource(), fl = c.createBiquadFilter(), g = c.createGain(), t = c.currentTime;
    s.buffer = b; s.loop = true; fl.type = 'bandpass'; fl.Q.value = .8;
    fl.frequency.setValueAtTime(entre ? 500 : 1100, t); fl.frequency.linearRampToValueAtTime(entre ? 1300 : 400, t + 1.4);
    g.gain.setValueAtTime(.0001, t); g.gain.linearRampToValueAtTime(.09, t + .15); if (!entre) g.gain.exponentialRampToValueAtTime(.0001, t + 1);
    s.connect(fl); fl.connect(g); g.connect(c.destination); s.start(t); if (!entre) s.stop(t + 1.1);
    souffle = { s: s, g: g };
  },
  airStop: function () { if (souffle && ctx) { try { souffle.g.gain.cancelScheduledValues(ctx.currentTime); souffle.g.gain.setTargetAtTime(.0001, ctx.currentTime, .05); souffle.s.stop(ctx.currentTime + .25); } catch (e) {} } souffle = null; }
};
function choisirVoix() {
  if (!window.speechSynthesis) return;
  var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
  voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
}
function dire(t) {
  if (memo.muet || !window.speechSynthesis || !t) return;
  try {
    speechSynthesis.cancel();
    var u = new SpeechSynthesisUtterance(t.replace(/<[^>]+>/g, ''));
    u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = .92; u.pitch = 1.08;
    speechSynthesis.speak(u);
  } catch (e) {}
}
function chut() { if (window.speechSynthesis) try { speechSynthesis.cancel(); } catch (e) {} sons.airStop(); }

/* ---------- la consigne, en haut : un bouton pour la réécouter, une image, le texte ---------- */
var derniere = '';
function montrer(t, picto) { $('#texte').textContent = t; if (picto != null) $('#picto').innerHTML = picto; }
function consigne(t, picto, muette) { derniere = t; montrer(t, picto || ''); var c = $('#consigne'); c.classList.remove('neuve'); void c.offsetWidth; c.classList.add('neuve'); if (!muette) dire(t); }
function etapes(n) { var b = $('#etapes'), h = '', i; for (i = 0; i < n; i++) h += '<i></i>'; b.innerHTML = h; b.hidden = n < 2; }
function etapeFaite(i) { var p = $$('#etapes i')[i]; if (p) p.className = 'ok'; }

/* ---------- effets dans la scène ---------- */
// la mission en volume (enfant3d.js) : la scène dessinée passe au-dessus et ne garde que les effets, à la taille de l'écran
var TROIS = null, vue3 = null, LARG = 1000, GAUCHE = 0;
function preparer3D() { if (TROIS) return TROIS; try { TROIS = import('./enfant3d.js').catch(function () { return null; }); } catch (e) { TROIS = Promise.resolve(null); } return TROIS; }
function fermer3D() { if (vue3) { vue3.fermer(); vue3 = null; } corps.classList.remove('en3d'); LARG = 1000; scene.setAttribute('viewBox', '0 0 1000 600'); }
// cadre : [x, y, largeur, hauteur], la partie de la scène montrée quand l'écran est debout
function monter(h, cadre) {
  fermer3D(); GAUCHE = 0; if (cadre && debout()) { GAUCHE = cadre[0]; LARG = cadre[0] + cadre[2]; scene.setAttribute('viewBox', cadre.join(' ')); }
  scene.innerHTML = h + '<g id="g-fx"></g><g id="g-main" class="main-aide" hidden>' + D.g('translate(0,26) rotate(-18)', D.OBJ.doigt()) + '</g>';
}
function etincelles(x, y, n) {
  var fx = $('#g-fx'), h = '', i, a, d; if (!fx) return; n = n || 8;
  for (i = 0; i < n; i++) { a = i / n * 6.283 + Math.random() * .6; d = 38 + Math.random() * 40;
    h += '<path class="etinc" d="M0-10l2.8 7.2L10 0 2.8 2.8 0 10-2.8 2.8-10 0-2.8-2.8z" fill="' + COUL[i % COUL.length] + '" style="--dx:' + Math.round(Math.cos(a) * d) + 'px;--dy:' + Math.round(Math.sin(a) * d) + 'px"/>'; }
  var el = svgEl('<g transform="translate(' + x + ',' + y + ')">' + h + '</g>'); fx.appendChild(el); apres(900, function () { el.remove(); });
}
function bulle(x, y, t, reste) {
  var fx = $('#g-fx'); if (!fx || !t) return; var w = t.length * 11.5 + 36;
  x = Math.max(GAUCHE + w / 2 + 8, Math.min(LARG - 8 - w / 2, x)); y = Math.max(30, y);
  var el = svgEl('<g transform="translate(' + x + ',' + y + ')"><g class="bulle"><rect x="' + -w / 2 + '" y="-21" width="' + w + '" height="42" rx="21"/><text y="7.5">' + t + '</text></g></g>');
  fx.appendChild(el); if (!reste) apres(2300, function () { el.remove(); });
}
function mainAide(x1, y1, x2, y2) {
  var m = $('#g-main'); if (!m) return;
  m.hidden = false; m.style.transition = 'none'; m.style.transform = 'translate(' + x1 + 'px,' + y1 + 'px)'; void m.getBoundingClientRect();
  m.style.transition = ''; m.style.transform = 'translate(' + x2 + 'px,' + y2 + 'px)';
  apres(1900, function () { m.hidden = true; });
}

/* ---------- des morceaux de décor ---------- */
function tapis(x, rx) { return '<ellipse cx="' + x + '" cy="566" rx="' + (rx || 170) + '" ry="20" fill="#3b2a4f" opacity=".1"/>'; }
function rond(x, y, r, c) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + (c || '#fff') + '" opacity=".55"/>'; }
// écran debout : l'établi des pièces passe sous le dessin, qui prend toute la largeur (moteurGlisse le pose lui-même)
var bac = null;
function debout() { return innerHeight > innerWidth * 1.05; }
function plateau(x, y, w, h) { bac = { x: x }; return debout() ? '' : '<rect class="plateau" x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="34"/>'; }
function panneau(x, y, w, h, id, dedans) {
  return '<clipPath id="' + id + '"><rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="40"/></clipPath><g clip-path="url(#' + id + ')">' + dedans + '</g>' +
    '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="40" fill="none" stroke="#fff" stroke-width="8"/>';
}
function semis(n, f) { var h = '', i; for (i = 0; i < n; i++) h += f(i, (i * 137.5) % 100 / 100, (i * 61.8 + 13) % 100 / 100); return h; }
function meteo(temps) {
  var x = 40, y = 14, w = 520, h = 572, c;
  if (temps === 'neige') c = '<rect x="40" y="14" width="520" height="572" fill="#cfe6fb"/><ellipse cx="170" cy="560" rx="260" ry="90" fill="#fff"/><ellipse cx="470" cy="580" rx="240" ry="80" fill="#f1f8ff"/>' +
    '<g fill="#b8c9de"><circle cx="150" cy="96" r="30"/><circle cx="190" cy="84" r="38"/><circle cx="232" cy="98" r="28"/><rect x="124" y="92" width="134" height="36" rx="18"/></g>' +
    semis(26, function (i, a, b) { return '<circle class="flocon" cx="' + (50 + a * 500) + '" cy="0" r="' + (4 + (i % 3) * 2) + '" fill="#fff" style="--y:' + Math.round(b * 560) + ';animation-delay:' + (-b * 6).toFixed(2) + 's;animation-duration:' + (5 + (i % 4)) + 's"/>'; });
  else if (temps === 'pluie') c = '<rect x="40" y="14" width="520" height="572" fill="#b9c8dc"/><rect x="40" y="520" width="520" height="70" fill="#8fa5c0"/><ellipse cx="200" cy="556" rx="90" ry="14" fill="#a9bdd6"/><ellipse cx="440" cy="540" rx="70" ry="10" fill="#a9bdd6"/>' +
    '<g fill="#8794ab"><circle cx="110" cy="80" r="34"/><circle cx="160" cy="64" r="44"/><circle cx="214" cy="82" r="32"/><rect x="80" y="76" width="166" height="42" rx="21"/><circle cx="400" cy="70" r="30"/><circle cx="444" cy="56" r="40"/><circle cx="492" cy="72" r="30"/><rect x="372" y="66" width="150" height="38" rx="19"/></g>' +
    semis(30, function (i, a, b) { return '<path class="goutte" d="M' + (50 + a * 500) + ' 0l-6 22" stroke="#5a8fd6" stroke-width="4" stroke-linecap="round" style="--y:' + Math.round(b * 520) + ';animation-delay:' + (-b * 1.2).toFixed(2) + 's"/>'; });
  else c = '<rect x="40" y="14" width="520" height="572" fill="#8fd3ff"/><ellipse cx="300" cy="610" rx="420" ry="130" fill="#ffe2a1"/><ellipse cx="300" cy="640" rx="420" ry="110" fill="#ffd27a"/>' +
    D.au(D.OBJ.soleil(), 140, 110, 2) + '<g fill="#fff" opacity=".9"><circle cx="420" cy="90" r="22"/><circle cx="452" cy="80" r="28"/><circle cx="486" cy="92" r="20"/><rect x="400" y="88" width="106" height="26" rx="13"/></g>';
  return panneau(x, y, w, h, 'cl-meteo', c);
}
/* le panneau « que fait l'enfant ? » pour le cœur et les poumons */
function activite(e, etat) {
  var c;
  if (etat === 'dort') c = '<rect x="30" y="50" width="380" height="500" fill="#2f3270"/>' +
    semis(14, function (i, a, b) { return '<circle class="scint" cx="' + (50 + a * 340) + '" cy="' + (70 + b * 190) + '" r="' + (2 + i % 3) + '" fill="#fff6c9" style="animation-delay:' + (-a * 3).toFixed(1) + 's"/>'; }) +
    D.au(D.OBJ.lune(), 330, 130, 1.4) + '<rect x="30" y="486" width="380" height="70" fill="#23265a"/>' +
    '<rect x="48" y="330" width="26" height="170" rx="12" fill="#b9793f"/><rect x="60" y="424" width="336" height="56" rx="18" fill="#fff3e0"/><rect x="72" y="476" width="18" height="34" fill="#b9793f"/><rect x="366" y="476" width="18" height="34" fill="#b9793f"/>' +
    '<ellipse cx="134" cy="418" rx="64" ry="24" fill="#fff"/>' + D.g('translate(88,404) rotate(-90) scale(.6)', D.enfant(e, { dort: true })) +
    '<path d="M196 372h176a24 24 0 0 1 24 24v36a14 14 0 0 1-14 14H196z" fill="#ff7f6b"/><path d="M196 372h30v74h-30z" fill="#fff3e0"/>' +
    '<g class="zzz" fill="#fff6c9" font-size="34"><text x="170" y="330">z</text><text x="198" y="296">z</text><text x="230" y="258">Z</text></g>';
  else c = '<rect x="30" y="50" width="380" height="500" fill="#bfe3ff"/>' + D.au(D.OBJ.soleil(), 340, 120, 1.5) +
    '<g class="nuages" fill="#fff"><circle cx="100" cy="130" r="20"/><circle cx="128" cy="120" r="26"/><circle cx="158" cy="132" r="18"/><rect x="82" y="128" width="94" height="24" rx="12"/></g>' +
    '<ellipse cx="220" cy="520" rx="330" ry="110" fill="#8fce6a"/><rect x="30" y="500" width="380" height="60" fill="#7cc35a"/>' +
    '<g class="vitesse" stroke="#fff" stroke-width="6" stroke-linecap="round" opacity=".8"><path d="M60 250h46M48 300h34M70 350h50"/></g>' +
    '<ellipse cx="220" cy="524" rx="70" ry="10" fill="#3b2a4f" opacity=".15"/>' + D.g('translate(220,166) scale(.78)', D.enfant(e, { classe: 'court' }));
  return panneau(30, 50, 380, 500, 'cl-act', c) + '<g transform="translate(220,74)"><rect x="-92" y="-22" width="184" height="44" rx="22" fill="#fff"/><text class="chip" y="8">' + e.nom + (etat === 'dort' ? ' dort' : ' court') + '</text></g>';
}

/* =====================================================================
   1. GLISSER : des pièces à poser sur des cibles
   cible  { type, x, y, r, cap, places, miroir, ef, vide }
   pièce  { type (absent = intrus), svg, x, y, e, ef, fx, fy, z, nom, ok, aide, non, consigne, picto }
   ===================================================================== */
// les pièces, rangées sous le dessin en autant de colonnes qu'il faut pour qu'elles soient le plus grandes possible
function rangerDessous(pieces, L) {
  var b = scene.getBoundingClientRect(), H = Math.max(600 + L * .42, L * b.height / Math.max(1, b.width)), l = L - 40, h = H - 636, n = pieces.length, W = 0, T = 0, meilleur = null, c, s;
  pieces.forEach(function (p) { var pr = $('.prise', p.el); pr.style.display = 'none'; p.b = p.el.firstChild.getBBox(); pr.style.display = ''; W = Math.max(W, p.b.width * p.e); T = Math.max(T, p.b.height * p.e); p.ef = p.ef || 0; p.e0 = p.e; });
  for (c = 1; c <= n; c++) { s = Math.min(l / c / (W + 10), h / Math.ceil(n / c) / (T + 6), 1.5); var v = h / Math.ceil(n / c) * b.width / L < 48 ? s * .4 : s; if (!meilleur || v > meilleur.v) meilleur = { c: c, s: s, v: v }; }   // une rangée laisse au moins 48 px au doigt
  var rangs = Math.ceil(n / meilleur.c);
  pieces.slice().sort(function (a, d) { return a.y - d.y || a.x - d.x; }).forEach(function (p, i) {
    var r = Math.floor(i / meilleur.c), dans = Math.min(meilleur.c, n - r * meilleur.c); p.e *= meilleur.s; p.ox = (p.b.x + p.b.width / 2) * p.e; p.oy = (p.b.y + p.b.height / 2) * p.e; $('.prise', p.el).setAttribute('cx', p.b.x + p.b.width / 2); $('.prise', p.el).setAttribute('cy', p.b.y + p.b.height / 2); $('.prise', p.el).setAttribute('r', Math.min((p.pr || 54) * meilleur.s, h / rangs / 2, l / meilleur.c / 2) / p.e);
    p.x = L / 2 + (i % meilleur.c - (dans - 1) / 2) * l / Math.max(dans, meilleur.c === dans ? dans : meilleur.c) - (p.b.x + p.b.width / 2) * p.e; p.y = 618 + (r + .5) * h / rangs - (p.b.y + p.b.height / 2) * p.e;
  });
  LARG = L; scene.setAttribute('viewBox', '0 0 ' + L + ' ' + H);
  $('#g-bac').innerHTML = '<rect class="plateau" style="fill:#fff8ec" x="8" y="608" width="' + (L - 16) + '" height="' + (H - 616) + '" rx="34"/>';
}
function moteurGlisse(m, fin) {
  var cibles = m.cibles, pieces = m.pieces, drag = null, sel = null, bloque = false, faits = 0, gi = 0;
  var ordre = m.guide ? melange(pieces.filter(function (p) { return p.type; })) : null;
  var h = (m.decor || '') + '<g id="g-cibles">';
  cibles.forEach(function (c, i) {
    c.n = 0; c.cap = c.cap || 1; if (!c.places) c.places = [[c.x, c.y]];
    h += '<g class="cible" data-i="' + i + '" data-t="' + c.type + '">' + (c.vide || '') + '<circle class="halo" cx="' + c.x + '" cy="' + c.y + '" r="' + c.r + '"/></g>';
  });
  h += '</g><g id="g-bac"></g><g id="g-poses"></g><g id="g-pieces">';
  pieces.forEach(function (p, i) {
    p.e = p.e || 1; p.err = 0; p.i = i;
    h += '<g class="piece" data-i="' + i + '" data-t="' + (p.type || '') + '"><g class="saut"><circle class="prise" r="' + (p.pr || 54) / p.e + '"/>' + p.svg +
      (m.noms && p.nom && !p.sansNom ? '<text class="nomp" y="' + (p.ny || 66) / p.e + '" font-size="' + 19 / p.e + '">' + p.nom + '</text>' : '') + '</g></g>';
  });
  monter(h + '</g>', m.cadre);
  etapes(cibles.reduce(function (a, c) { return a + c.cap; }, 0));
  function poser(p, x, y, e, mir) { p.el.style.transform = 'translate(' + x + 'px,' + y + 'px) scale(' + (mir ? -e : e) + ',' + e + ')'; }
  pieces.forEach(function (p) { p.el = $('.piece[data-i="' + p.i + '"]', scene); });
  if (debout() && bac) rangerDessous(pieces, bac.x);
  pieces.forEach(function (p) { p.el.style.transition = 'none'; poser(p, p.x, p.y, p.e); });
  void scene.getBoundingClientRect(); apres(30, function () { pieces.forEach(function (p) { p.el.style.transition = ''; }); });      // elles sont là tout de suite, sans arriver du coin
  function elCible(c) { return $('.cible[data-i="' + cibles.indexOf(c) + '"]', scene); }
  function courant() { return ordre ? ordre[gi] : null; }
  function majGuide() {
    var c = courant(); if (!c) return;
    pieces.forEach(function (p) { p.el.classList.toggle('active', p === c); p.el.classList.toggle('attente', !p.placee && p !== c); });
    consigne(c.consigne, c.picto);
  }
  function deselect() { if (sel) sel.el.classList.remove('sel'); sel = null; }
  function cibleA(q, p) {
    var bon = null, bd = 1e9, autre = null, ad = 1e9;
    cibles.forEach(function (c) {
      var d = dist(q.x, q.y, c.x, c.y); if (d > c.r + 28) return;
      if (c.type === p.type && c.n < c.cap) { if (d < bd) { bon = c; bd = d; } } else if (d < ad) { autre = c; ad = d; }
    });
    return bon || autre;
  }
  function retour(p) { poser(p, p.x, p.y, p.e); }
  function reussir(p, c) {
    var pl = p.fx != null ? [p.fx, p.fy] : c.places[c.n], ef = p.ef || c.ef || p.e0 || p.e, el = p.el, fini;
    c.n++; faits++; p.placee = true; p.x = pl[0]; p.y = pl[1];
    el.classList.add('posee'); el.classList.remove('active');
    poser(p, pl[0], pl[1], ef, c.miroir);
    apres(480, function () {   // une fois arrivée, la pièce se range dans la pile des pièces posées, à sa hauteur
      var poses = $('#g-poses'), ref = null, z = p.z || 0; if (!poses) return; el.dataset.z = z;
      $$('.piece', poses).some(function (ch) { if (+ch.dataset.z > z) { ref = ch; return true; } });
      poses.insertBefore(el, ref);
    });
    sons.pose(); etincelles(pl[0], pl[1]); etapeFaite(faits - 1);
    if (c.n >= c.cap) elCible(c).classList.add('pleine');
    elCible(c).classList.remove('indice');
    if (m.noms && p.nom) bulle(pl[0], pl[1] - (p.bh || 56), p.nom);
    if (m.surPose) m.surPose(p, c);
    fini = cibles.every(function (k) { return k.n >= k.cap; });
    dire(p.ok || p.nom); if (p.ok) montrer(p.ok);
    if (fini) { bloque = true; pieces.forEach(function (q) { if (!q.placee) q.el.classList.add('ecartee'); }); apres(m.pause || 1700, fin); }
    else if (ordre) { gi++; apres(1500, majGuide); }
  }
  function rater(p, c) {
    p.err++; sons.oups(); retour(p);
    p.el.classList.add('non'); apres(520, function () { p.el.classList.remove('non'); });
    if (!p.type) { dire(p.non); montrer(p.non); p.ecartee = true; apres(520, function () { p.el.classList.add('ecartee'); }); return; }
    var t = (m.surErreur && m.surErreur(p, c)) || p.aide || 'Essaie une autre place.';
    dire(t); montrer(t);
    var bons = cibles.filter(function (k) { return k.type === p.type && k.n < k.cap; });
    bons.forEach(function (k) { var e = elCible(k); e.classList.add('indice'); apres(3200, function () { e.classList.remove('indice'); }); });
    if (p.err >= 2 && bons[0]) mainAide(p.x, p.y, bons[0].x, bons[0].y);
  }
  function essayer(p, c) {
    if (c.type === p.type && c.n < c.cap) reussir(p, c);
    else if (c.type === p.type) { retour(p); var t = 'Cette place est déjà prise.'; dire(t); montrer(t); }
    else rater(p, c);
  }
  scene.onpointerdown = function (ev) {
    if (bloque || drag) return;
    var gEl = ev.target.closest('.piece'), q = pt(ev), p = gEl && pieces[+gEl.dataset.i];
    if (p && !p.placee && !p.ecartee) {
      if (ordre && p !== courant()) { var a = courant().el; a.classList.add('non'); apres(520, function () { a.classList.remove('non'); }); return; }
      drag = { p: p, dx: q.x - p.x, dy: q.y - p.y, x0: q.x, y0: q.y, x: p.x, y: p.y, bouge: false, id: ev.pointerId };
      gEl.classList.add('tenue'); gEl.parentNode.appendChild(gEl);
      try { scene.setPointerCapture(ev.pointerId); } catch (e) {}
      sons.prend(); ev.preventDefault();
    } else if (sel) { var c = cibleA(q, sel), s = sel; deselect(); if (c) essayer(s, c); }
  };
  scene.onpointermove = function (ev) {
    if (!drag || ev.pointerId !== drag.id) return;
    var q = pt(ev); drag.x = q.x - drag.dx; drag.y = q.y - drag.dy;
    if (Math.abs(q.x - drag.x0) + Math.abs(q.y - drag.y0) > 12) drag.bouge = true;
    poser(drag.p, drag.x, drag.y, drag.p.e * 1.12);
  };
  scene.onpointerup = scene.onpointercancel = function (ev) {
    if (!drag || ev.pointerId !== drag.id) return;
    var d = drag, p = d.p, c; drag = null; p.el.classList.remove('tenue');
    if (!d.bouge) {   // un simple toucher : on choisit la pièce, puis on touchera sa place
      retour(p); if (sel === p) deselect(); else { deselect(); sel = p; p.el.classList.add('sel'); if (!ordre && p.nom) dire(p.nom); }
      return;
    }
    deselect(); c = cibleA({ x: d.x, y: d.y }, p);
    if (c) essayer(p, c); else retour(p);
  };
  sonde = function () { return { type: 'glisse', bloque: bloque,
    pieces: pieces.map(function (p) { return { i: p.i, t: p.type || '', x: p.x + (!p.placee && p.ox || 0), y: p.y + (!p.placee && p.oy || 0), placee: !!p.placee, ecartee: !!p.ecartee, libre: !ordre || p === courant() }; }),
    cibles: cibles.map(function (c) { return { t: c.type, x: c.x, y: c.y, libre: c.n < c.cap }; }) }; };
  if (ordre) majGuide();
}

/* =====================================================================
   2. TOUCHER : « montre-moi… » sur un dessin
   zone { id, nom, ca, forme, cs (centres), r } — étape { z, dit, ok }
   ===================================================================== */
// la même mission autour d'un enfant en volume : on le tourne, on l'approche, et on touche
function moteurTouche3D(m, fin, M) {
  monter('');
  var boite = $('#jeu'), v, i = 0, err = 0, bloque = false, noms = {}; m.zones.concat(Z_EN_PLUS).forEach(function (z) { noms[z.id] = z; });
  try { v = M.ouvrir(boite, m.e, { cadre: m.trois, toucher: toucher }); } catch (e) { TROIS = Promise.resolve(null); return moteurTouche(m, fin); }
  vue3 = v; corps.classList.add('en3d'); LARG = boite.clientWidth; scene.setAttribute('viewBox', '0 0 ' + LARG + ' ' + boite.clientHeight);
  var plus = melange(Z_EN_PLUS.filter(function (z) { return z.pour === m.trois; })).slice(0, 2).map(function (z) { return { z: z.id, dit: z.dit ? z.dit.replace('*', m.e.nom) : 'Touche ' + z.nom + ' de ' + m.e.nom + '.' }; });
  m.etapes = m.etapes.concat(plus); etapes(m.etapes.length);
  function demander() { err = 0; bloque = false; v.indice(''); consigne(m.etapes[i].dit, D.svg(D.OBJ.doigt())); }
  sonde = function () {
    var et = m.etapes[i], ici = function (z) { var q = v.ou(z), p = pt({ clientX: q[0], clientY: q[1] }); return { z: z, x: p.x, y: p.y, vu: q[2] }; };
    return { type: 'touche', trois: true, bloque: bloque || v.bouge(), z: et && et.z, reste: m.etapes.length - i, zones: m.zones.concat(et && !m.zones.some(function (z) { return z.id === et.z; }) ? [noms[et.z]] : []).map(function (z) { return ici(z.id); }) };
  };
  var calme = 0; function ecoute(ms) { bloque = true; clearTimeout(calme); calme = setTimeout(function () { calme = 0; bloque = false; }, ms); minuteries.push(calme); }      // taper à toute vitesse ne sert à rien : on attend que le doigt se calme
  function toucher(id, cx, cy) {
    if (calme) ecoute(700); if (bloque || !noms[id] || i >= m.etapes.length) return; var et = m.etapes[i], q = pt({ clientX: cx, clientY: cy }), z = noms[id], t; q.y = Math.max(70, q.y);
    if (id === et.z) {
      bloque = true; sons.pose(); etincelles(q.x, q.y); bulle(q.x, q.y - 50, z.nom); etapeFaite(i); v.indice(''); v.content(); t = 'Bravo, ' + z.ca + ' !'; dire(t); montrer(t);
      if (err >= 2 && !et.bis) { m.etapes.push({ z: et.z, dit: 'Encore une fois : ' + et.dit.charAt(0).toLowerCase() + et.dit.slice(1), bis: true }); $('#etapes').appendChild(document.createElement('i')); }
      i++; apres(1900, i < m.etapes.length ? demander : fin);
    } else {
      err++; sons.oups(); bulle(q.x, q.y - 50, z.nom); t = 'Ça, ' + z.ca + '. ' + (et.z === 'dos' ? 'Fais tourner ' + m.e.nom + ' pour voir son dos.' : 'Cherche ' + noms[et.z].nom + '.'); dire(t); montrer(t); v.indice(et.z, true); if (err >= 2) v.montrer(et.z);
      ecoute(850);
    }
  }
  demander();
}
function moteurTouche(m, fin) {
  if (m.trois && !m.plat) { var attend = true, tard, moi = enCours; monter(''); sonde = null; consigne('Voici ' + m.e.nom + ' !', D.svg(D.OBJ.doigt())); tard = setTimeout(function () { if (attend) { attend = false; m.plat = true; moteurTouche(m, fin); } }, 9000); minuteries.push(tard); preparer3D().then(function (M) { return M && M.charger(m.e).then(function () { return M; }, function () { return null; }); }).then(function (M) { if (!attend || enCours !== moi) return; attend = false; clearTimeout(tard); if (M) moteurTouche3D(m, fin, M); else { m.plat = true; moteurTouche(m, fin); } }); return; }
  var i = 0, err = 0, bloque = false, zs = {};
  m.zones.forEach(function (z) { zs[z.id] = z; });
  monter(m.decor + '<g transform="' + m.f.tr + '"><g id="g-halos">' + m.zones.map(function (z) {
    return z.cs.map(function (c) { return '<circle class="halo" data-z="' + z.id + '" cx="' + c[0] + '" cy="' + c[1] + '" r="' + z.r + '"/>'; }).join('');
  }).join('') + '</g><g id="g-zones">' + m.zones.map(function (z) { return '<g class="zone" data-z="' + z.id + '">' + z.forme + '</g>'; }).join('') + '</g></g>', m.cadre);
  etapes(m.etapes.length);
  function halos(id, oui) { $$('.halo[data-z="' + id + '"]', scene).forEach(function (el) { el.classList.toggle('indice', oui); }); }
  function demander() { err = 0; bloque = false; var et = m.etapes[i]; consigne(et.dit, et.picto || D.svg(D.OBJ.doigt())); }
  sonde = function () { return { type: 'touche', bloque: bloque, z: m.etapes[i] && m.etapes[i].z, reste: m.etapes.length - i, zones: m.zones.map(function (z) { var s = m.f(z.cs[0][0], z.cs[0][1]); return { z: z.id, x: s[0], y: s[1] }; }) }; };
  scene.onpointerdown = function (ev) {
    var zEl = ev.target.closest('.zone'), q = pt(ev), ctm = scene.getScreenCTM(), pres = null, dp = 26 / ((ctm && ctm.a) || 1);
    // un petit doigt vise mal : à moins de 26 px (à l'écran) du centre d'une zone, c'est elle qu'on a touchée — le nez reste attrapable sur un téléphone
    if (!zEl && !bloque) m.zones.forEach(function (z) { z.cs.forEach(function (c0) { var p0 = m.f(c0[0], c0[1]), d0 = dist(q.x, q.y, p0[0], p0[1]); if (d0 < dp) { dp = d0; pres = z.id; } }); });
    if (bloque || (!zEl && !pres)) return;
    var id = zEl ? zEl.dataset.z : pres, et = m.etapes[i], t, c, s;
    if (id === et.z) {
      bloque = true; sons.pose(); etincelles(q.x, q.y); bulle(q.x, q.y - 50, zs[id].nom); etapeFaite(i); halos(id, false);
      if (m.surOk) m.surOk(et);
      t = et.ok || 'Bravo, ' + zs[id].ca + ' !'; dire(t); montrer(t);
      // trouvé après plusieurs essais (peut-être au hasard) : on le redemandera une fois, à la fin
      if (err >= 2 && !et.bis) { m.etapes.push({ z: et.z, dit: 'Encore une fois : ' + et.dit.charAt(0).toLowerCase() + et.dit.slice(1), ok: et.ok, picto: et.picto, bis: true }); $('#etapes').appendChild(document.createElement('i')); }
      i++; apres(1900, i < m.etapes.length ? demander : fin);
    } else {
      err++; sons.oups(); bulle(q.x, q.y - 50, zs[id].nom);
      t = zs[id].role && (age === 9 || m.roles) ? 'Ça, ' + zs[id].ca + ' : ' + zs[id].role + '. ' + et.dit : 'Ça, ' + zs[id].ca + '. Cherche ' + zs[et.z].nom + '.'; dire(t); montrer(t);
      if (age !== 9 || err > 1) halos(et.z, true);
      bloque = true; apres(850, function () { bloque = false; });   // le temps d'écouter : taper partout très vite ne sert à rien
      if (err >= 2) { c = zs[et.z].cs[0]; s = m.f(c[0], c[1]); mainAide(s[0] + 110, s[1] + 110, s[0] + 12, s[1] + 12); }
    }
  };
  demander();
}

/* =====================================================================
   3. FROTTER : l'éponge suit le doigt et efface les taches
   ===================================================================== */
function moteurFrotte(m, fin) {
  var i = 0, prog = 0, mauvais = 0, tenu = false, last = null, bloque = false, semer = 0, BUT = 380, f = m.f;
  var h = m.decor + '<g transform="' + f.tr + '"><g id="g-halos">' + m.zones.map(function (z) {
    return z.cs.map(function (c) { return '<circle class="halo" data-z="' + z.id + '" cx="' + c[0] + '" cy="' + c[1] + '" r="' + (z.r + 6) + '"/>'; }).join('');
  }).join('') + '</g>' + m.zones.map(function (z) {
    return '<g class="tache" data-z="' + z.id + '">' + z.cs.map(function (c) {
      return D.au('<path d="M-18-6c2-12 16-14 22-6 10-4 18 6 12 14 4 10-8 18-16 12-8 6-20 0-18-8-6-2-6-10-2-12z" fill="#8a6a4a"/><circle cx="-4" cy="-2" r="3" fill="#6f5238"/><circle cx="8" cy="6" r="2.4" fill="#6f5238"/>', c[0], c[1], z.r / 22);
    }).join('') + '</g>';
  }).join('') + '</g><g id="g-mousse"></g><g id="eponge">' + D.au(D.OBJ.eponge(), 0, 0, 1.25) + '</g>';
  monter(h, m.cadre); etapes(m.etapes.length);
  var ep = $('#eponge'), mousse = $('#g-mousse');
  function placer(x, y) { ep.style.transform = 'translate(' + x + 'px,' + y + 'px)'; }
  placer(m.repos[0], m.repos[1]);
  function zone(id) { return m.zones.filter(function (z) { return z.id === id; })[0]; }
  function sur(z, q) { return z.cs.some(function (c) { var s = f(c[0], c[1]); return dist(q.x, q.y, s[0], s[1]) < (z.r + 30) * f.s; }); }
  function demander() { prog = 0; mauvais = 0; bloque = false; consigne(m.etapes[i].dit, D.svg(D.OBJ.eponge())); }
  sonde = function () { var z = m.etapes[i] && zone(m.etapes[i].z); return { type: 'frotte', bloque: bloque, z: z && z.id, prog: prog / BUT, centres: z ? z.cs.map(function (c) { return f(c[0], c[1]); }) : [],
    autres: m.zones.filter(function (o) { return o !== z; }).map(function (o) { return f(o.cs[0][0], o.cs[0][1]); }) }; };
  scene.onpointerdown = function (ev) { if (bloque) return; tenu = true; last = pt(ev); ep.classList.add('tenue'); placer(last.x, last.y); try { scene.setPointerCapture(ev.pointerId); } catch (e) {} ev.preventDefault(); };
  scene.onpointermove = function (ev) {
    if (!tenu || bloque) return;
    var q = pt(ev), d = dist(q.x, q.y, last.x, last.y), et = m.etapes[i], z = zone(et.z), b; last = q; placer(q.x, q.y);
    if (d < 1) return;
    if (sur(z, q)) {
      prog += d; semer += d;
      if (semer > 34) { semer = 0; sons.bulle(); b = svgEl('<circle class="savon" cx="' + (q.x + Math.random() * 50 - 25) + '" cy="' + (q.y + Math.random() * 40 - 20) + '" r="' + (6 + Math.random() * 10) + '"/>'); mousse.appendChild(b); apres(1300, function () { b.remove(); }); }
      $('.tache[data-z="' + z.id + '"]', scene).style.opacity = Math.max(0, 1 - prog / BUT);
      if (prog >= BUT) {
        bloque = true; tenu = false; ep.classList.remove('tenue'); sons.etape(); etapeFaite(i);
        $$('.halo[data-z="' + z.id + '"]', scene).forEach(function (e) { e.classList.remove('indice'); });
        z.cs.forEach(function (c) { var s = f(c[0], c[1]); etincelles(s[0], s[1], 6); });
        var t = maj(z.nom) + ' : ' + (z.propre || 'tout propre') + ' !'; dire(t); montrer(t);
        i++; apres(1700, i < m.etapes.length ? demander : fin);
      }
    } else if (m.zones.some(function (o) { return o !== z && sur(o, q); })) {
      mauvais += d;
      if (mauvais > 200) { mauvais = -900; var t2 = 'Cherche ' + z.nom + ' : ça brille !'; dire(t2); montrer(t2); sons.oups();
        $$('.halo[data-z="' + z.id + '"]', scene).forEach(function (e) { e.classList.add('indice'); }); }
    }
  };
  scene.onpointerup = scene.onpointercancel = function () { tenu = false; ep.classList.remove('tenue'); };
  demander();
}

/* =====================================================================
   4. LE TRAJET : faire glisser la bouchée le long du tube digestif
   ===================================================================== */
var ETAPES_DIGESTION = [
  { nom: 'la bouche', l: ['Les dents coupent et écrasent,', 'la salive mouille la bouchée.'] },
  { nom: 'l’œsophage', l: ['Ce tube pousse la bouchée', 'jusqu’à l’estomac.'] },
  { nom: 'l’estomac', l: ['Il brasse les aliments', 'et en fait une bouillie.'] },
  { nom: 'l’intestin grêle', l: ['Ici, les nutriments', 'passent dans le sang.'] },
  { nom: 'le gros intestin', l: ['Il récupère l’eau. Le reste', 'partira aux toilettes.'] }
];
function moteurTrajet(m, fin) {
  var seg = 0, s = 0, etat = 'glisse', tenu = false, crocs = 0, loin = 0;
  var h = m.decor + '<g id="g-chemins">' + D.TUBE.map(function (d, k) { return '<path class="chemin" data-k="' + k + '" d="' + d + '"/>'; }).join('') + '</g>' +
    '<circle id="croque" class="halo" cx="330" cy="140" r="46"/>' +
    ETAPES_DIGESTION.map(function (e, k) {
      return '<g class="fiche" data-k="' + k + '" transform="translate(' + (debout() ? '22,618) scale(1.4' : '585,' + (22 + k * 113)) + ')"><rect width="395" height="100" rx="26"/><circle cx="46" cy="50" r="27"/><text class="num" x="46" y="60">' + (k + 1) + '</text>' +
        '<text class="nomf" x="88" y="36">' + maj(e.nom) + '</text><text class="role" x="88" y="62">' + e.l[0] + '</text><text class="role" x="88" y="84">' + e.l[1] + '</text></g>';
    }).join('') + '<g id="bouchee"><g class="anim"><g class="b">' + D.OBJ.bouchee() + '</g></g></g>';
  monter(h, [0, 0, 600, 770]); etapes(5);
  var chemins = $$('.chemin', scene), L = chemins.map(function (c) { return c.getTotalLength(); }), b = $('#bouchee'), look = $('#bouchee .b');
  function placer() { var p = chemins[seg].getPointAtLength(s); b.style.transform = 'translate(' + p.x + 'px,' + p.y + 'px)'; return p; }
  function actif() { chemins.forEach(function (c, k) { c.classList.toggle('actif', k === seg && etat === 'glisse'); }); }
  function fiche(k) { $$('.fiche', scene).forEach(function (el, j) { el.classList.toggle('vue', j <= k); el.classList.toggle('ici', j === k); }); etapeFaite(k); }
  function annoncer(k, picto) { var e = ETAPES_DIGESTION[k]; fiche(k); consigne(maj(e.nom) + '. ' + e.l.join(' '), picto || D.svg(D.OBJ.bouchee())); }
  function aspect(e, c) { look.style.transform = 'scale(' + e + ')'; if (c) $('circle', look).setAttribute('fill', c); }
  function suivant() { seg++; s = 0; etat = 'glisse'; placer(); actif(); }
  function finSegment() {
    sons.etape(); var p = placer(); etincelles(p.x, p.y, 6);
    if (seg === 0) { etat = 'croque'; tenu = false; actif(); fiche(0); $('#croque').classList.add('indice'); consigne('Miam ! Touche la bouche trois fois pour bien mâcher.', D.svg(D.SENS.langue())); }
    else if (seg === 1) { annoncer(2); aspect(.9); etat = 'pause'; tenu = false; suivant(); etat = 'glisse'; actif(); }
    else if (seg === 2) {   // l'estomac brasse un instant avant de laisser passer
      etat = 'pause'; tenu = false; actif(); b.classList.add('brasse'); aspect(.85, '#d6b04a');
      apres(1500, function () { b.classList.remove('brasse'); annoncer(3); suivant(); });
    }
    else if (seg === 3) { annoncer(4); aspect(.7, '#b98a4a'); suivant(); }
    else { etat = 'fini'; tenu = false; actif(); b.classList.add('part'); var t = 'Le voyage est fini ! Ton corps a gardé tout ce qui est bon.'; consigne(t, D.svg(D.OBJ.etoile())); apres(2600, fin); }
  }
  scene.onpointerdown = function (ev) {
    var q = pt(ev);
    if (etat === 'croque') {
      if (dist(q.x, q.y, 330, 140) > 90) return;
      crocs++; sons.croc(); b.classList.remove('croc'); void b.getBoundingClientRect(); b.classList.add('croc'); aspect(1 - crocs * .07);
      if (crocs >= 3) { $('#croque').classList.remove('indice'); etat = 'pause'; apres(450, function () { annoncer(1); suivant(); }); }
      return;
    }
    if (etat !== 'glisse') return;
    tenu = true; try { scene.setPointerCapture(ev.pointerId); } catch (e) {} ev.preventDefault(); scene.onpointermove(ev);
  };
  scene.onpointermove = function (ev) {
    if (!tenu || etat !== 'glisse') return;
    var q = pt(ev), c = chemins[seg], best = -1, bd = 1e9, ds, p, d;
    for (ds = 0; ds <= 120; ds += 3) { if (s + ds > L[seg]) { ds = L[seg] - s; } p = c.getPointAtLength(s + ds); d = dist(p.x, p.y, q.x, q.y); if (d < bd) { bd = d; best = s + ds; } if (s + ds >= L[seg]) break; }
    if (bd < 80) { loin = 0; if (best > s) { s = best; placer(); } if (s >= L[seg] - 1) finSegment(); }
    else if (++loin === 25) { p = c.getPointAtLength(Math.min(L[seg], s + 60)); var o = c.getPointAtLength(s); mainAide(o.x, o.y, p.x, p.y); sons.oups(); var t3 = 'Suis bien le tube, là où ça clignote.'; montrer(t3); dire(t3); }
  };
  scene.onpointerup = scene.onpointercancel = function () { tenu = false; };
  placer(); actif();
  sonde = function () { var pts = [], k; if (etat === 'glisse') for (k = s; k < L[seg]; k += 14) { var p = chemins[seg].getPointAtLength(k); pts.push([p.x, p.y]); }
    if (etat === 'glisse') { var q = chemins[seg].getPointAtLength(L[seg]); pts.push([q.x, q.y]); }
    return { type: 'trajet', etat: etat, seg: seg, pts: pts, bouche: [330, 140] }; };
  consigne('Glisse la bouchée de pomme jusqu’à la bouche.', D.svg(D.OBJ.pomme()));
}

/* =====================================================================
   5. LE CŒUR : le faire battre au bon rythme en le touchant
   ===================================================================== */
function moteurCoeur(m, fin) {
  var e = m.e, BUT = 6, k = -1, M, dern = 0, ints = [], bons = 0, hors = 0, bloque = true;
  var manches = [
    { etat: 'dort', min: 38, max: 96, tempo: 62, dit: e.nom + ' dort. Son cœur bat lentement. Touche le cœur, tout doucement.' },
    { etat: 'court', min: 124, max: 280, tempo: 150, dit: e.nom + ' court ! Les muscles ont besoin de plus de sang : touche le cœur vite, vite !' },
    { etat: 'dort', min: 38, max: 96, tempo: 62, dit: 'La course est finie, ' + e.nom + ' se repose. Le cœur ralentit : touche lentement.' }
  ];
  var cpt = '', i;
  for (i = 0; i < BUT; i++) cpt += D.au('<g class="pt">' + D.O.coeur() + '</g>', 610 + i * 36, 560, .34);
  monter('<g id="act"' + (debout() ? ' transform="translate(563,558) scale(.62)"' : '') + '></g><circle cx="700" cy="235" r="178" fill="#fff" opacity=".6"/><circle id="metro" cx="700" cy="235" r="170"/>' +
    '<g id="ondes"></g><g id="coeur" transform="translate(700,245)"><g class="bat">' + D.g('scale(3.3)', D.O.coeur(true)) + '</g><circle class="prise" r="165"/></g>' +
    '<defs><linearGradient id="g-jauge"><stop offset="0" stop-color="#6fb7ff"/><stop offset=".5" stop-color="#ffc54a"/><stop offset="1" stop-color="#ff6f5e"/></linearGradient></defs>' +
    '<rect x="520" y="462" width="360" height="34" rx="17" fill="url(#g-jauge)" stroke="#fff" stroke-width="5"/><rect id="cible-j" y="455" height="48" rx="14"/>' +
    '<text class="chip" x="520" y="530" style="text-anchor:start">lent</text><text class="chip" x="880" y="530" style="text-anchor:end">rapide</text>' +
    '<g id="aiguille"><path d="M0 0l-13-24h26z" fill="#3b2a4f"/><circle cy="-30" r="11" fill="#3b2a4f"/></g>' + cpt, [480, 44, 440, 866]);
  etapes(manches.length);
  var coeur = $('#coeur'), aig = $('#aiguille'), metro = $('#metro');
  function xDe(bpm) { return 520 + Math.max(0, Math.min(1, (bpm - 30) / 190)) * 360; }
  function aiguille(bpm) { aig.style.transform = 'translate(' + xDe(bpm) + 'px,462px)'; }
  function compteur() { $$('.pt', scene).forEach(function (p, j) { p.classList.toggle('ok', j < bons); }); }
  function manche() {
    k++; if (k >= manches.length) { fin(); return; }
    M = manches[k]; bons = 0; hors = 0; ints = []; dern = 0; bloque = false;
    $('#act').innerHTML = activite(e, M.etat);
    var a = xDe(M.min), b = xDe(Math.min(M.max, 220)), c = $('#cible-j'); c.setAttribute('x', a); c.setAttribute('width', b - a);
    metro.classList.remove('vu'); metro.style.animationDuration = Math.round(60000 / M.tempo) + 'ms';
    aiguille(M.etat === 'dort' ? 125 : 60); compteur();
    consigne(M.dit, D.svg(M.etat === 'dort' ? D.OBJ.lune() : D.OBJ.course()));
  }
  function battre() {
    if (bloque) return;
    var t = performance.now(), d = t - dern, bpm, o; dern = t;
    sons.coeur(); coeur.classList.remove('boum'); void coeur.getBoundingClientRect(); coeur.classList.add('boum');
    o = svgEl('<circle class="onde" cx="700" cy="245" r="150"/>'); $('#ondes').appendChild(o); apres(700, function () { o.remove(); });
    if (d > 2600) { ints = []; return; }
    ints.push(d); if (ints.length > 2) ints.shift();
    bpm = 60000 / (ints.reduce(function (a, x) { return a + x; }, 0) / ints.length); aiguille(bpm);
    if (bpm >= M.min && bpm <= M.max) { bons++; hors = 0; }
    else {
      hors++; bons = Math.max(0, bons - 1);
      var txt = bpm < M.min ? 'Plus vite !' : 'Plus doucement…';
      if (hors >= 2) { montrer(txt + ' Suis le cercle qui bat.'); metro.classList.add('vu'); }
      if (hors === 3) { dire(txt); sons.oups(); }
    }
    compteur();
    if (bons >= BUT) {
      bloque = true; sons.etape(); etapeFaite(k); etincelles(700, 245, 10); metro.classList.remove('vu');
      var t2 = M.etat === 'dort' ? 'Oui ! Au repos, le cœur bat lentement.' : 'Oui ! Quand on court, le cœur bat plus vite.'; dire(t2); montrer(t2);
      apres(2400, manche);
    }
  }
  coeur.onpointerdown = function (ev) { ev.preventDefault(); battre(); };
  sonde = function () { return { type: 'coeur', bloque: bloque, manche: k, tempo: M && M.tempo, bons: bons, but: BUT, x: 700, y: 245 }; };
  clavier = battre;
  manche();
}

/* =====================================================================
   6. LES POUMONS : appuyer pour inspirer, lâcher pour expirer
   ===================================================================== */
function moteurPoumons(m, fin) {
  var e = m.e, BUT = 4, k = -1, M, v = 0, tenu = false, debut = 0, avant = 0, bons = 0, rates = 0, bloque = true, raf = 0, tPrec = 0, vivant = true;
  var manches = [
    { etat: 'dort', lent: true, cycle: 3400, dit: e.nom + ' dort : respire lentement. Appuie longtemps pour inspirer, puis lâche pour expirer.' },
    { etat: 'court', lent: false, cycle: 1000, dit: e.nom + ' court ! Les muscles demandent plus d’oxygène : respire vite. Appuie, lâche, appuie, lâche !' }
  ];
  var cpt = '', i;
  for (i = 0; i < BUT; i++) cpt += '<circle class="pt souffle" cx="' + (646 + i * 36) + '" cy="40" r="13"/>';
  monter('<g id="act"' + (debout() ? ' transform="translate(563,546) scale(.62)"' : '') + '></g><rect x="552" y="66" width="296" height="372" rx="80" fill="' + e.peau + '"/><rect x="574" y="86" width="252" height="336" rx="64" fill="#fff" opacity=".45"/>' +
    '<g id="air"></g><g id="poumons" transform="translate(254.5,-155) scale(1.35)">' + D.O.poumonsGrands() + '</g>' +
    '<g id="rythme" transform="translate(915,250)"><circle class="ballon" r="34"/><text class="chip" y="72">le rythme</text></g>' +
    '<g id="bouton" transform="translate(700,512)"><rect x="-190" y="-44" width="380" height="88" rx="44"/><text y="10">Appuie pour inspirer</text></g>' + cpt, [425, 14, 550, 884]);
  etapes(manches.length);
  var lobes = $('#poumons .lobes'), bouton = $('#bouton'), rythme = $('#rythme'), air = $('#air');
  function compteur() { $$('.pt', scene).forEach(function (p, j) { p.classList.toggle('ok', j < bons); }); }
  function manche() {
    k++; if (k >= manches.length) { fin(); return; }
    M = manches[k]; bons = 0; rates = 0; avant = 0; bloque = false;
    $('#act').innerHTML = activite(e, M.etat);
    rythme.classList.remove('vu'); $('.ballon', rythme).style.animationDuration = M.cycle + 'ms'; compteur();
    consigne(M.dit, D.svg(M.etat === 'dort' ? D.OBJ.lune() : D.OBJ.course()));
  }
  function boucle(t) {
    if (!vivant) return;
    var dt = Math.min(.05, (t - tPrec) / 1000 || 0); tPrec = t;
    var nv = Math.max(0, Math.min(1, v + (tenu ? dt / (M && !M.lent ? .55 : 1.5) : -dt / (M && !M.lent ? .45 : 1.1))));
    if (nv !== v) { v = nv; lobes.style.transform = 'scale(' + (.9 + v * .2) + ')'; }   // poumons au repos : rien à redessiner
    raf = requestAnimationFrame(boucle);
  }
  function grain(entre) {
    if (calme) return;
    var g = svgEl('<circle class="grain ' + (entre ? 'entre' : 'sort') + '" cx="' + (692 + Math.random() * 16) + '" cy="130" r="5"/>'); air.appendChild(g); apres(800, function () { g.remove(); });
  }
  function inspirer(ev) {
    if (ev) ev.preventDefault();
    if (bloque || tenu) return;
    tenu = true; debut = performance.now(); bouton.classList.add('tenu'); $('text', bouton).textContent = 'Inspire…'; sons.air(true);
    for (var j = 0; j < 4; j++) apres(j * 130, function () { if (tenu) grain(true); });
  }
  function expirer() {
    if (!tenu) return;
    tenu = false; bouton.classList.remove('tenu'); $('text', bouton).textContent = 'Expire…'; sons.air(false); grain(false); apres(160, function () { grain(false); });
    if (bloque) return;
    var t = performance.now(), duree = t - debut, cycle = avant ? debut - avant : 0, ok, txt; avant = debut;
    if (M.lent) { ok = duree >= 1000; txt = 'Plus lentement : garde le doigt appuyé, compte un, deux, puis lâche.'; }
    else { ok = duree >= 90 && duree < 900 && (!cycle || cycle < 1700); txt = 'Plus vite ! Appuie, lâche, appuie, lâche…'; }
    if (ok) { bons++; sons.pose(); }
    else { rates++; montrer(txt); rythme.classList.add('vu'); if (rates === 1 || rates % 4 === 0) { dire(txt); sons.oups(); } }
    compteur();
    if (bons >= BUT) {
      bloque = true; sons.etape(); etapeFaite(k); etincelles(700, 250, 10); rythme.classList.remove('vu');
      var t2 = M.lent ? 'Oui ! Quand on dort, on respire lentement.' : 'Oui ! Quand on court, on respire plus vite.'; dire(t2); montrer(t2);
      apres(2400, manche);
    } else apres(700, function () { if (!tenu) $('text', bouton).textContent = 'Appuie pour inspirer'; });
  }
  bouton.onpointerdown = inspirer; $('#poumons').onpointerdown = inspirer;
  sonde = function () { return { type: 'poumons', bloque: bloque, manche: k, lent: M && M.lent, bons: bons, but: BUT, x: 700, y: 512 }; };
  window.addEventListener('pointerup', expirer); window.addEventListener('pointercancel', expirer);
  clavier = function (bas) { if (bas) inspirer(); else expirer(); };
  clavier.tenir = true;
  auRevoir = function () { vivant = false; cancelAnimationFrame(raf); window.removeEventListener('pointerup', expirer); window.removeEventListener('pointercancel', expirer); sons.airStop(); };
  raf = requestAnimationFrame(boucle);
  manche();
}

/* =====================================================================
   LES MISSIONS
   ===================================================================== */
function grille(xs, ys) { var p = []; ys.forEach(function (y) { xs.forEach(function (x) { p.push([x, y]); }); }); return p; }
function ranger(pieces, places) { places = melange(places).slice(0, pieces.length); pieces.forEach(function (p, i) { p.x = places[i][0]; p.y = places[i][1]; }); return pieces; }
function pointille(x, y, r) { return '<circle class="trou" cx="' + x + '" cy="' + y + '" r="' + r + '"/>'; }

var Z_CORPS = [
  { id: 'tete', nom: 'la tête', ca: 'c’est la tête', forme: '<circle cx="0" cy="72" r="70"/>', cs: [[0, 72]], r: 76 },
  { id: 'ventre', nom: 'le ventre', ca: 'c’est le ventre', forme: '<ellipse cx="0" cy="228" rx="56" ry="66"/>', cs: [[0, 232]], r: 56 },
  { id: 'bras', nom: 'le bras', ca: 'c’est le bras', forme: '<path d="M-54 166L-90 250M54 166L90 250" stroke="#000" stroke-width="46" stroke-linecap="round"/>', cs: [[-72, 208], [72, 208]], r: 40 },
  { id: 'jambe', nom: 'la jambe', ca: 'c’est la jambe', forme: '<rect x="-58" y="318" width="50" height="104" rx="20"/><rect x="8" y="318" width="50" height="104" rx="20"/>', cs: [[-33, 368], [33, 368]], r: 44 },
  { id: 'main', nom: 'la main', ca: 'c’est la main', forme: '<circle cx="-99" cy="276" r="29"/><circle cx="99" cy="276" r="29"/>', cs: [[-99, 276], [99, 276]], r: 30 },
  { id: 'pied', nom: 'le pied', ca: 'c’est le pied', forme: '<ellipse cx="-44" cy="442" rx="36" ry="24"/><ellipse cx="44" cy="442" rx="36" ry="24"/>', cs: [[-44, 440], [44, 440]], r: 34 }
];
// ce que le volume permet en plus : tourner autour, et des noms plus précis
var Z_EN_PLUS = [
  { id: 'dos', nom: 'le dos', ca: 'c’est le dos', pour: 'corps', dit: 'Fais tourner * avec ton doigt, et touche son dos.' },
  { id: 'front', nom: 'le front', ca: 'c’est le front', pour: 'visage' }, { id: 'menton', nom: 'le menton', ca: 'c’est le menton', pour: 'visage' },
  { id: 'poitrine', nom: 'la poitrine', ca: 'c’est la poitrine', pour: 'corps' }, { id: 'cou', nom: 'le cou', ca: 'c’est le cou' }, { id: 'fesses', nom: 'les fesses', ca: 'ce sont les fesses' }
];
var Z_VISAGE = [
  { id: 'cheveux', nom: 'les cheveux', ca: 'ce sont les cheveux', forme: '<path d="M-68 62C-74 10-36-4 0-4s74 14 68 66C44 40 22 32 0 32s-44 8-68 30z"/>', cs: [[0, 18]], r: 30 },
  { id: 'oreilles', nom: 'les oreilles', ca: 'ce sont les oreilles', forme: '<circle cx="-67" cy="78" r="15"/><circle cx="67" cy="78" r="15"/>', cs: [[-66, 78], [66, 78]], r: 17 },
  { id: 'joues', nom: 'les joues', ca: 'ce sont les joues', forme: '<circle cx="-42" cy="96" r="11"/><circle cx="42" cy="96" r="11"/>', cs: [[-41, 94], [41, 94]], r: 13 },
  { id: 'yeux', nom: 'les yeux', ca: 'ce sont les yeux', forme: '<circle cx="-23" cy="71" r="14"/><circle cx="23" cy="71" r="14"/>', cs: [[-23, 72], [23, 72]], r: 15 },
  { id: 'bouche', nom: 'la bouche', ca: 'c’est la bouche', forme: '<ellipse cx="0" cy="105" rx="22" ry="10.5"/>', cs: [[0, 103]], r: 20 },
  { id: 'nez', nom: 'le nez', ca: 'c’est le nez', forme: '<circle cx="0" cy="87" r="9.5"/>', cs: [[0, 87]], r: 12 }
];
var SENS = {
  oeil: { nom: 'les yeux', avec: 'Avec les yeux, on voit.', sous: 'la vue' },
  oreille: { nom: 'les oreilles', avec: 'Avec les oreilles, on entend.', sous: 'l’ouïe' },
  nez: { nom: 'le nez', avec: 'Avec le nez, on sent les odeurs.', sous: 'l’odorat' },
  langue: { nom: 'la langue', avec: 'Avec la langue, on goûte.', sous: 'le goût' },
  main: { nom: 'la peau', avec: 'Avec la peau, on touche.', sous: 'le toucher' }
};

function mToucheCorps(e) {
  var f = F(500, 26, 1.18);
  return { type: 'touche', trois: 'corps', e: e, f: f, zones: Z_CORPS,
    decor: rond(500, 300, 285) + tapis(500) + D.g(f.tr, D.enfant(e)),
    etapes: melange(Z_CORPS).map(function (z) { return { z: z.id, dit: 'Touche ' + z.nom + ' de ' + e.nom + '.' }; }) };
}
function mToucheVisage(e) {
  var f = F(500, 80, 2.9);
  return { type: 'touche', trois: 'visage', e: e, f: f, zones: Z_VISAGE,
    decor: rond(500, 300, 290) + D.g(f.tr, D.tronc(e) + D.tete(e)),
    etapes: melange(Z_VISAGE).map(function (z) { return { z: z.id, dit: 'Touche ' + z.nom + ' de ' + e.nom + '.' }; }) };
}
function mPuzzleCorps(e) {
  var f = F(320, 26, 1.18), s = f.s;
  function c(type, cx, cy, r, mir) { var p = f(cx, cy); return { type: type, x: p[0], y: p[1], r: r, miroir: mir, ef: s }; }
  function p(type, nom, dessin, cx, cy, z) { return { type: type, nom: nom, ok: maj(nom) + ' !', aide: 'Regarde bien la forme : cherche la bonne place pour ' + nom + '.', svg: centre(dessin, cx, cy), e: .62, z: z, pr: 70 }; }
  return { type: 'glisse',
    decor: rond(320, 300, 285) + tapis(320) + D.g(f.tr, D.g('', D.silhouette('#eadbc6'), 'fantome')) + plateau(600, 24, 380, 552),
    cibles: [c('tete', 0, 72, 70), c('tronc', 0, 222, 62), c('bras', -75, 220, 44), c('bras', 75, 220, 44, true), c('jambe', -40, 372, 52), c('jambe', 40, 372, 52, true)],
    pieces: ranger([p('tete', 'la tête', D.tete(e), 0, 72, 4), p('tronc', 'le ventre', D.tronc(e), 0, 222, 2), p('bras', 'le bras', D.bras(e, -1), -75, 220, 3), p('bras', 'le bras', D.bras(e, -1), -75, 220, 3),
      p('jambe', 'la jambe', D.jambe(e, -1), -40, 372, 1), p('jambe', 'la jambe', D.jambe(e, -1), -40, 372, 1)], grille([695, 885], [115, 300, 485])),
    consigne: e.nom + ' est en morceaux ! Glisse chaque partie du corps à sa place.', picto: D.svg(D.OBJ.miniEnfant(e)) };
}
function mPuzzleVisage(e) {
  var f = F(320, 80, 2.9), s = f.s;
  function c(type, cx, cy, r, mir) { var p = f(cx, cy); return { type: type, x: p[0], y: p[1], r: r, miroir: mir, ef: s, vide: pointille(p[0], p[1], r * .8) }; }
  function p(type, nom, ok, dessin, cx, cy, e2, z) { return { type: type, nom: nom, ok: ok, aide: 'Regarde les ronds en pointillés : cherche la bonne place pour ' + nom + '.', svg: centre(dessin, cx, cy), e: e2, z: z, pr: 62 }; }
  return { type: 'glisse',
    decor: rond(320, 300, 290) + D.g(f.tr, D.tronc(e) + D.crane(e)) + plateau(600, 24, 380, 552),
    cibles: [c('cheveux', 0, 26, 86), c('oeil', -23, 72, 36), c('oeil', 23, 72, 36, true), c('oreille', -64, 78, 34), c('oreille', 64, 78, 34, true), c('nez', 0, 87, 26), c('bouche', 0, 104, 34)],
    pieces: ranger([p('cheveux', 'les cheveux', 'Les cheveux !', D.cheveux(e), 0, 34, .95, 5), p('oeil', 'l’œil', 'Un œil, pour voir !', D.oeil(e, -1), -23, 72, 2.9, 3), p('oeil', 'l’œil', 'Un œil, pour voir !', D.oeil(e, -1), -23, 72, 2.9, 3),
      p('oreille', 'l’oreille', 'Une oreille, pour entendre !', D.oreille(e, -1), -63, 78, 2.6, 1), p('oreille', 'l’oreille', 'Une oreille, pour entendre !', D.oreille(e, -1), -63, 78, 2.6, 1),
      p('nez', 'le nez', 'Le nez, pour sentir !', D.nez(e), 0, 87, 2.9, 3), p('bouche', 'la bouche', 'La bouche, pour manger et parler !', D.bouche(e) , 0, 104, 2.4, 3)],
      [[690, 110], [870, 110], [660, 260], [780, 260], [900, 260], [700, 420], [870, 420], [780, 520]]),
    consigne: 'Le visage de ' + e.nom + ' est tout vide ! Glisse les yeux, le nez, la bouche, les oreilles et les cheveux.', picto: D.svg(D.OBJ.miniTete(e)) };
}
function mSens(objets) {
  var ids = ['oeil', 'oreille', 'nez', 'langue', 'main'], D5 = debout(), pl = D5 ? [[120, 100], [330, 100], [540, 100], [225, 345], [435, 345]] : [130, 315, 500, 685, 870].map(function (x) { return [x, 150]; });   // écran debout : trois en haut, deux dessous
  var decor = ids.map(function (id, i) {
    return '<g transform="translate(' + pl[i] + ')"><circle r="82" fill="#fff"/><circle r="82" fill="none" stroke="' + COUL[i] + '" stroke-width="8"/>' + D.g('scale(1.35)', D.SENS[id]()) + '<text class="chip" y="118">' + SENS[id].sous + '</text></g>';
  }).join('') + (D5 ? '<rect class="plateau" x="16" y="500" width="628" height="370" rx="40"/>' : '<rect class="plateau" x="40" y="352" width="920" height="210" rx="40"/>');
  return { type: 'glisse', guide: true, decor: decor, cadre: [0, 0, 660, 880],
    cibles: ids.map(function (id, i) { return { type: id, x: pl[i][0], y: pl[i][1], r: 86, places: [[pl[i][0] + 58, pl[i][1] + 62]], ef: .72 }; }),
    pieces: ranger(objets.map(function (o) {
      return { type: o[1], nom: o[2], svg: D.OBJ[o[0]](), e: 1.5, pr: 74, consigne: o[3], picto: D.svg(D.OBJ[o[0]]()), ok: SENS[o[1]].avec };
    }), pl.map(function (q) { return D5 ? [q[0], q[1] < 200 ? 592 : 772] : [q[0], 456]; })),
    surErreur: function (p, c) { return 'Ça, c’est pour ' + SENS[c.type].sous + '. ' + SENS[c.type].avec + ' Cherche encore !'; } };
}
var HABITS = {
  bonnet: { nom: 'le bonnet', d: D.V.bonnet(), c: [0, 24], e: .82, z: 6 },
  echarpe: { nom: 'l’écharpe', d: D.V.echarpe(), c: [0, 162], e: .95, z: 5 },
  manteau: { nom: 'le manteau', d: D.V.manteau(), c: [0, 222], e: .5, z: 4 },
  bottes: { nom: 'les bottes fourrées', d: D.V.bottes('#8a5a3c', '#fff3e0'), c: [0, 420], e: .72, z: 2 },
  lunettes: { nom: 'les lunettes de soleil', d: D.V.lunettes(), c: [0, 72], e: 1.05, z: 6 },
  chapeau: { nom: 'le chapeau de soleil', d: D.V.chapeau(), c: [0, 6], e: .6, z: 7 },
  parapluie: { nom: 'le parapluie', d: D.V.parapluie(), c: [99, 78], e: .36, z: 8 },
  sandales: { nom: 'les sandales', d: D.V.sandales(), c: [0, 440], e: .75, z: 2 },
  cire: { nom: 'l’imperméable', d: D.V.manteau('#ffc928', '#e8504a'), c: [0, 222], e: .5, z: 4 },
  bottesPluie: { nom: 'les bottes de pluie', d: D.V.bottes('#e8504a'), c: [0, 420], e: .72, z: 2 }
};
function mHabille(e, temps, bons, intrus, dit, picto) {
  var f = F(300, 128, .95), cx = f(0, 240);
  function piece(id, non) {
    var hb = HABITS[id], p = f(hb.c[0], hb.c[1]);
    return { type: non ? null : 'habit', nom: hb.nom, ok: maj(hb.nom) + ' !', non: non, svg: centre(hb.d, hb.c[0], hb.c[1]), e: hb.e, ef: f.s, fx: p[0], fy: p[1], z: hb.z, pr: 72 };
  }
  return { type: 'glisse',
    decor: meteo(temps) + '<ellipse cx="300" cy="568" rx="130" ry="14" fill="#3b2a4f" opacity=".12"/>' + D.g(f.tr, D.enfant(e, { classe: 'habille' })) + plateau(600, 24, 380, 552),
    cibles: [{ type: 'habit', x: cx[0], y: cx[1], r: 215, cap: bons.length }],
    pieces: ranger(bons.map(function (id) { return piece(id); }).concat(intrus.map(function (x) { return piece(x[0], x[1]); })), grille([695, 885], [115, 300, 485])),
    consigne: dit, picto: picto, pause: 2200,
    surPose: function (p, c) { if (c.n >= c.cap) [[-150, -120], [150, -120], [-170, 40], [170, 40], [0, -230]].forEach(function (d, j) { apres(200 + j * 160, function () { etincelles(cx[0] + d[0], cx[1] + d[1], 7); }); }); } };
}
function mFrotte(e) {
  var f = F(330, 26, 1.18);
  var zones = [
    { id: 'mains', nom: 'les mains', propre: 'toutes propres', cs: [[-99, 276], [99, 276]], r: 24 },
    { id: 'genoux', nom: 'les genoux', propre: 'tout propres', cs: [[-33, 372], [33, 372]], r: 22 },
    { id: 'pieds', nom: 'les pieds', propre: 'tout propres', cs: [[-46, 440], [46, 440]], r: 24 },
    { id: 'joues', nom: 'les joues', propre: 'toutes propres', cs: [[-38, 92], [38, 92]], r: 18 }
  ];
  return { type: 'frotte', f: f, zones: zones, repos: debout() ? [330, 660] : [760, 330], cadre: [70, 10, 520, 800],
    decor: rond(330, 300, 285) + tapis(330) + D.g(f.tr, D.enfant(e)) +
      '<g transform="translate(' + (debout() ? '330,712' : '760,380') + ')"><ellipse cy="60" rx="150" ry="18" fill="#3b2a4f" opacity=".1"/><path d="M-150-10h300l-26 62a24 24 0 0 1-22 14h-204a24 24 0 0 1-22-14z" fill="#6fb7ff"/><rect x="-162" y="-24" width="324" height="26" rx="13" fill="#9ad0ff"/>' +
      '<g fill="#fff" stroke="#cfe8ff" stroke-width="3"><circle cx="-90" cy="-34" r="22"/><circle cx="-52" cy="-44" r="16"/><circle cx="84" cy="-36" r="24"/><circle cx="48" cy="-40" r="14"/><circle cx="116" cy="-28" r="12"/></g></g>',
    etapes: zones.map(function (z) { return { z: z.id, dit: 'Frotte ' + z.nom + ' de ' + e.nom + ' avec l’éponge.' }; }) };
}

/* ----- 7 ans ----- */
function radio(x) { return '<rect x="' + (x - 215) + '" y="10" width="430" height="580" rx="44" fill="#2f3270"/><rect x="' + (x - 215) + '" y="10" width="430" height="580" rx="44" fill="none" stroke="#fff" stroke-width="8"/>' +
  semis(16, function (i, a, b) { return '<circle cx="' + (x - 200 + a * 400) + '" cy="' + (24 + b * 550) + '" r="2.5" fill="#fff" opacity=".25"/>'; }); }
var OS_FIXES = { centre: ['crane', 'colonne', 'cotes', 'bassin'], membres: ['humerus', 'avantbras', 'femur', 'tibia'], petits: ['clavicule', 'main', 'pied'] };
function squelette(noms, classe) { return noms.map(function (n) { var d = D.S[n](); return D.g('', OS_FIXES.centre.indexOf(n) >= 0 ? d : d + D.miroir(d), classe || ''); }).join(''); }
function mSquelette(partie) {
  var X = 330, f = F(X, 28, 1.08), s = f.s, defs, grand = { grand: true };
  var INFO = {
    crane: ['le crâne', 0, 66, 62, 'Le crâne protège le cerveau : il va tout en haut, dans la tête.', 1.05],
    cotes: ['les côtes', 0, 200, 56, 'Les côtes font une cage autour du cœur et des poumons, dans la poitrine.', 1.05],
    colonne: ['la colonne vertébrale', 0, 212, 40, 'La colonne vertébrale tient le dos bien droit, tout au milieu.', 1.05],
    bassin: ['le bassin', 0, 302, 46, 'Le bassin est en bas du ventre : les jambes s’y accrochent.', 1.05],
    humerus: ['l’humérus', -66, 187, 30, 'L’humérus est l’os du haut du bras, sous l’épaule.', 1.4],
    avantbras: ['le radius et le cubitus', -85, 243, 30, 'Le radius et le cubitus sont les deux os de l’avant-bras.', 1.4],
    femur: ['le fémur', -32, 356, 36, 'Le fémur est l’os de la cuisse, sous le bassin.', 1.3],
    tibia: ['le tibia et le péroné', -34, 436, 36, 'Le tibia et le péroné sont les deux os de la jambe, sous le genou.', 1.3]
  };
  var aPlacer = partie === 1 ? OS_FIXES.centre : OS_FIXES.membres, fixes = (partie === 1 ? OS_FIXES.membres : OS_FIXES.centre).concat(OS_FIXES.petits);
  var cibles = [], pieces = [];
  aPlacer.forEach(function (n) {
    var I = INFO[n], p = f(I[1], I[2]), q;
    function piece() { return { type: n, nom: I[0], aide: I[4], ok: maj(I[0]) + '.', svg: centre(D.S[n](), I[1], I[2]), e: I[5], ef: s, z: n === 'colonne' ? 0 : 1, pr: 62, ny: n === 'cotes' || n === 'crane' ? 78 : n === 'colonne' ? 104 : 70, bh: 70 }; }
    cibles.push({ type: n, x: p[0], y: p[1], r: I[3] }); pieces.push(piece());
    if (partie === 2) { q = f(-I[1], I[2]); cibles.push({ type: n, x: q[0], y: q[1], r: I[3], miroir: true }); pieces.push(piece()); }
  });
  var noms2 = '';
  if (partie === 1) ranger(pieces, [[705, 130], [885, 130], [705, 400], [885, 400]]);
  else melange([70, 208, 346, 484]).forEach(function (y, r) {
    var a = pieces[r * 2], b = pieces[r * 2 + 1]; a.x = 725; b.x = 860; a.y = b.y = y; a.sansNom = b.sansNom = true;
    noms2 += '<text class="chip petit fort" x="792" y="' + (y + 72) + '">' + a.nom + '</text>';
  });
  return { type: 'glisse', noms: true,
    decor: radio(X) + D.g(f.tr, D.silhouette('#5661bd', grand) + squelette(aPlacer, 'fantome-os') + squelette(fixes)) + plateau(600, 12, 385, 576) + noms2,
    cibles: cibles, pieces: pieces, pause: 2000,
    consigne: partie === 1 ? 'Le squelette a perdu des os ! Remets le crâne, les côtes, la colonne vertébrale et le bassin.' : 'Il manque les os des bras et des jambes. Glisse chaque os à sa place.',
    picto: D.svg(partie === 1 ? D.g('translate(0,-42) scale(.62)', D.S.crane()) : D.OBJ.osCroises()) };
}
function mArticulations() {
  var f = F(500, 28, 1.08);
  function membre(cl) {   // un bras et une jambe articulés : chaque groupe tourne autour de son articulation
    return D.g('', '<g class="art a-epaule" style="transform-origin:-58px 162px;--a:62deg">' + D.S.humerus() + '<g class="art a-coude" style="transform-origin:-76px 217px;--a:105deg">' + D.S.avantbras() +
      '<g class="art a-poignet" style="transform-origin:-93px 267px;--a:48deg">' + D.S.main() + '</g></g></g>' +
      '<g class="art a-hanche" style="transform-origin:-32px 316px;--a:34deg">' + D.S.femur() + '<g class="art a-genou" style="transform-origin:-33px 399px;--a:58deg">' + D.S.tibia() +
      '<g class="art a-cheville" style="transform-origin:-36px 470px;--a:30deg">' + D.S.pied() + '</g></g></g>', cl);
  }
  function z(id, nom, x, y, role) { return { id: id, nom: nom, ca: 'c’est ' + nom, forme: '<circle cx="' + -x + '" cy="' + y + '" r="24"/><circle cx="' + x + '" cy="' + y + '" r="24"/>', cs: [[-x, y], [x, y]], r: 21, role: role }; }
  var zones = [z('epaule', 'l’épaule', 58, 162, 'elle fait tourner le bras'), z('coude', 'le coude', 76, 217, 'il plie le bras'), z('poignet', 'le poignet', 93, 267, 'il fait bouger la main'),
    z('hanche', 'la hanche', 32, 316, 'elle relie la jambe au bassin'), z('genou', 'le genou', 33, 399, 'il plie la jambe'), z('cheville', 'la cheville', 36, 468, 'elle fait bouger le pied')];
  return { type: 'touche', f: f, zones: zones, cadre: [296, 6, 408, 588],
    decor: radio(500) + D.g(f.tr, D.silhouette('#5661bd', { grand: true }) + squelette(OS_FIXES.centre) + squelette(['clavicule']) + membre('') + D.g('scale(-1,1)', membre(''))) +
      '<g transform="translate(140,300)"><circle r="92" fill="#fff" opacity=".6"/>' + D.g('scale(1.5)', D.OBJ.osCroises()) + '</g><text class="chip" x="140" y="430">Où ça plie ?</text>' +
      '<text class="chip" x="860" y="290">Une articulation,</text><text class="chip" x="860" y="318">c’est l’endroit où</text><text class="chip" x="860" y="346">deux os se rejoignent.</text>',
    etapes: melange(zones).map(function (zo) { return { z: zo.id, dit: 'Touche ' + zo.nom + ' du squelette.', ok: maj(zo.nom) + ' : ' + zo.role + '.' }; }),
    surOk: function (et) { $$('.a-' + et.z, scene).forEach(function (el) { el.classList.remove('plie'); void el.getBoundingClientRect(); el.classList.add('plie'); }); } };
}
function decorDigestion(e) { return rond(330, 300, 292, '#fff') + D.buste(e, { bouche: true }) + D.digestif(); }
function mTrajet(e) { return { type: 'trajet', decor: decorDigestion(e) }; }
function mEtiquettes(e) {
  var pts = [[348, 139], [336, 226], [392, 326], [378, 438], [412, 470]], ys = [70, 185, 300, 415, 530];
  var cibles = [], pieces = [];
  ETAPES_DIGESTION.forEach(function (et, k) {
    var nom = et.nom.replace(/^(la |le |l’)/, ''), w = 196;
    cibles.push({ type: 'e' + k, x: 665, y: ys[k], r: 70, vide: '<path class="trait" d="M' + pts[k][0] + ' ' + pts[k][1] + 'L' + (665 - w / 2) + ' ' + ys[k] + '"/><circle cx="' + pts[k][0] + '" cy="' + pts[k][1] + '" r="7" fill="#3b2a4f"/><rect class="trou" x="' + (665 - w / 2) + '" y="' + (ys[k] - 26) + '" width="' + w + '" height="52" rx="26"/>' });
    pieces.push({ type: 'e' + k, nom: et.nom, ok: maj(et.nom) + '. ' + et.l.join(' '), aide: maj(et.nom) + '. ' + et.l.join(' ') + ' Où est-ce ?', pr: 60,
      svg: '<rect class="etiq" x="' + -w / 2 + '" y="-24" width="' + w + '" height="48" rx="24"/><text class="etiq-t" y="8">' + nom + '</text>' });
  });
  ranger(pieces, ys.map(function (y) { return [878, y]; }));
  return { type: 'glisse', decor: decorDigestion(e) + plateau(770, 12, 216, 576), cibles: cibles, pieces: pieces, pause: 2600,
    consigne: 'Tu te souviens du voyage ? Glisse chaque nom sur son étiquette.', picto: D.svg(D.OBJ.etiquette()) };
}
function mCoeur(e) { return { type: 'coeur', e: e }; }
function mPoumons(e) { return { type: 'poumons', e: e }; }
var ALIMENTS = {
  carotte: ['la carotte', 'legume'], brocoli: ['le brocoli', 'legume'], pomme: ['la pomme', 'legume'], pain: ['le pain', 'feculent'], pates: ['les pâtes', 'feculent'], riz: ['le riz', 'feculent'],
  poisson: ['le poisson', 'proteine'], oeuf: ['l’œuf', 'proteine'], fromage: ['le fromage', 'laitier'], lait: ['le lait', 'laitier'], yaourt: ['le yaourt', 'laitier'], eau: ['l’eau', 'boisson']
};
// quatre paniers et huit choses à ranger : en ligne, ou deux par deux quand l'écran est debout
function quatre() {
  var d = debout(), xs = d ? [134, 376, 134, 376] : [133, 378, 622, 867], ys = d ? [150, 150, 402, 402] : [150, 150, 150, 150];
  return { xs: xs, ys: ys, cadre: [0, 12, 510, 830], plateau: d ? '<rect class="plateau" x="10" y="526" width="490" height="306" rx="40"/>' : '<rect class="plateau" x="20" y="272" width="960" height="318" rx="40"/>',
    places: d ? grille([72, 194, 316, 438], [592, 732]) : grille([140, 380, 620, 860], [348, 492]) };
}
function mFamilles() {
  var fam = [
    ['legume', 'Fruits et légumes', '#5ccf7a', 'Les fruits et les légumes apportent des vitamines et des fibres.'],
    ['feculent', 'Féculents', '#ffc54a', 'Les féculents donnent de l’énergie pour longtemps.'],
    ['proteine', 'Viande, poisson, œuf', '#ff8f7a', 'La viande, le poisson et les œufs aident à construire les muscles.'],
    ['laitier', 'Produits laitiers', '#6fb7ff', 'Les produits laitiers apportent du calcium pour les os.']
  ], q4 = quatre(), info = {};
  fam.forEach(function (x) { info[x[0]] = x; });
  return { type: 'glisse', noms: true, cadre: q4.cadre,
    decor: fam.map(function (x, i) { return '<g transform="translate(' + q4.xs[i] + ',' + q4.ys[i] + ')"><rect x="-112" y="-128" width="224" height="232" rx="34" fill="#fff"/><rect x="-112" y="-128" width="224" height="232" rx="34" fill="none" stroke="' + x[2] + '" stroke-width="8"/><rect x="-112" y="-128" width="224" height="58" rx="29" fill="' + x[2] + '"/><text class="chip"' + (x[1].length > 16 ? ' style="font-size:19px"' : '') + ' y="-91">' + x[1] + '</text></g>'; }).join('') +
      q4.plateau,
    cibles: fam.map(function (x, i) { return { type: x[0], x: q4.xs[i], y: q4.ys[i] + 22, r: 108, cap: 2, places: [[q4.xs[i] - 52, q4.ys[i] + 28], [q4.xs[i] + 52, q4.ys[i] + 28]], ef: .98 }; }),
    pieces: ranger(melange(['carotte', 'brocoli', 'pomme']).slice(0, 2).concat(melange(['pain', 'pates', 'riz']).slice(0, 2), ['poisson', 'oeuf'], melange(['fromage', 'lait', 'yaourt']).slice(0, 2)).map(function (n) {   // deux aliments par famille, pas toujours les mêmes
      var a = ALIMENTS[n]; return { type: a[1], nom: a[0], svg: D.OBJ[n](), e: 1.2, ok: info[a[1]][3], aide: maj(a[0]) + ' ? Cherche la famille « ' + info[a[1]][1].toLowerCase() + ' ».', ny: 68, bh: 60 };
    }), q4.places),
    consigne: 'Range chaque aliment dans sa famille.', picto: D.svg(D.OBJ.pomme()) };
}
function mAssiette() {
  var P = [
    ['carotte', 'legume', 'la carotte'], ['brocoli', 'legume', 'le brocoli'], ['pates', 'feculent', 'les pâtes'], ['riz', 'feculent', 'le riz'], ['poisson', 'proteine', 'le poisson'], ['oeuf', 'proteine', 'l’œuf'],
    ['eau', 'boisson', 'l’eau'], ['pomme', 'dessert', 'la pomme'], ['yaourt', 'dessert', 'le yaourt'],
    ['soda', null, 'le soda', 'Le soda est très sucré : c’est pour les jours de fête. À table, on boit de l’eau.'], ['bonbons', null, 'les bonbons', 'Les bonbons, c’est pour de temps en temps. Au dessert, cherche un fruit ou un laitage.']
  ];
  var AIDE = { legume: 'C’est un légume : il va dans la grande part verte de l’assiette.', feculent: 'C’est un féculent : il va dans la part jaune.', proteine: 'Il va dans la part rose, avec la viande, le poisson et les œufs.', boisson: 'L’eau se boit : elle va dans le rond « à boire ».', dessert: 'C’est pour la fin du repas : cherche le rond du dessert.' };
  var OK = { legume: 'Des légumes : la plus grande part de l’assiette !', feculent: 'Des féculents, pour l’énergie.', proteine: 'Viande, poisson ou œuf : pour les muscles.', boisson: 'De l’eau : la meilleure boisson !', dessert: 'Un fruit ou un laitage pour finir.' };
  return { type: 'glisse', noms: true, pause: 2400,
    decor: '<ellipse cx="350" cy="336" rx="246" ry="240" fill="#3b2a4f" opacity=".08"/><circle cx="350" cy="320" r="236" fill="#fff"/><circle cx="350" cy="320" r="236" fill="none" stroke="#e6dcf2" stroke-width="8"/>' +
      '<path d="M350 124a196 196 0 0 0 0 392z" fill="#dff5e3"/><path d="M350 124a196 196 0 0 1 196 196h-196z" fill="#fff3cf"/><path d="M350 516a196 196 0 0 0 196-196h-196z" fill="#ffe3dc"/>' +
      '<path d="M350 124v392M350 320h196" stroke="#fff" stroke-width="8"/>' +
      '<text class="chip petit" x="252" y="200">légumes</text><text class="chip petit" x="440" y="216">féculents</text><text class="chip petit" x="446" y="470">viande, poisson,</text><text class="chip petit" x="440" y="492">œuf…</text>' +
      '<circle class="trou" cx="78" cy="96" r="60"/><text class="chip petit" x="78" y="182">à boire</text><circle class="trou" cx="78" cy="486" r="60"/><text class="chip petit" x="78" y="572">dessert</text>' +
      plateau(612, 12, 376, 576),
    cibles: [{ type: 'legume', x: 250, y: 330, r: 100, ef: 1.7 }, { type: 'feculent', x: 438, y: 268, r: 74, ef: 1.25 }, { type: 'proteine', x: 438, y: 392, r: 74, ef: 1.25 }, { type: 'boisson', x: 78, y: 96, r: 62, ef: 1.15 }, { type: 'dessert', x: 78, y: 486, r: 62, ef: 1.1 }],
    pieces: ranger(P.map(function (a) { return { type: a[1], nom: a[2], non: a[3], svg: D.OBJ[a[0]](), e: .95, ok: OK[a[1]], aide: AIDE[a[1]], ny: 60, pr: 56, bh: 66 }; }),
      grille([680, 800, 920], [78, 212, 346, 480])),
    consigne: 'Prépare une assiette équilibrée : des légumes, des féculents, de la viande, du poisson ou un œuf. Ajoute à boire et un dessert.', picto: D.svg(D.OBJ.assiette()) };
}
function mOrganes(e) {
  var L = [
    ['cerveau', 'le cerveau', 330, 64, 54, 1.05, 'Le cerveau est dans la tête, bien protégé par le crâne.', 2],
    ['poumons', 'les poumons', 330, 300, 86, 2.25, 'Les deux poumons sont dans la poitrine, derrière les côtes.', 1],
    ['coeur', 'le cœur', 348, 322, 36, .92, 'Le cœur est dans la poitrine, entre les deux poumons.', 3],
    ['estomac', 'l’estomac', 366, 428, 44, .95, 'L’estomac est en haut du ventre, sous les poumons.', 2],
    ['intestins', 'les intestins', 330, 530, 60, 1.35, 'Les intestins remplissent le bas du ventre.', 1]
  ];
  return { type: 'glisse', noms: true, pause: 2400,
    decor: rond(330, 300, 292, '#fff') + D.buste(e) + plateau(600, 12, 385, 576),
    cibles: L.map(function (o) { return { type: o[0], x: o[2], y: o[3], r: o[4], ef: o[5], vide: pointille(o[2], o[3], o[4] * .82) }; }),
    pieces: ranger(L.map(function (o) { return { type: o[0], nom: o[1], svg: D.O[o[0]](), e: 1.3, ok: o[6], aide: o[6], z: o[7], ny: 72, pr: 66, bh: 74 }; }), [[700, 100], [885, 100], [700, 290], [885, 290], [792, 470]]),
    consigne: 'Où se cachent les organes ? Glisse chacun à sa place dans le corps de ' + e.nom + '.', picto: D.svg(D.O.cerveau()) };
}

var GRANDS = window.CorpsGrands({ F: F, $: function (s) { return $(s, scene); }, scene: scene, melange: melange, ranger: ranger, grille: grille, maj: maj, dist: dist, rond: rond, tapis: tapis, plateau: plateau, radio: radio, squelette: squelette, monter: monter, debout: debout, quatre: quatre,
  etapes: etapes, etapeFaite: etapeFaite, consigne: consigne, montrer: montrer, dire: dire, etincelles: etincelles, apres: apres, sons: sons, sonde: function (f) { sonde = f; }, adieu: function (f) { auRevoir = f; } });
var ANNEES = window.CorpsAnnees({ F: F, $: function (s) { return $(s, scene); }, scene: scene, pt: pt, melange: melange, ranger: ranger, maj: maj, rond: rond, monter: monter, debout: debout, etapes: etapes, etapeFaite: etapeFaite, consigne: consigne, montrer: montrer, dire: dire, etincelles: etincelles, bulle: bulle, mainAide: mainAide, apres: apres, sons: sons, sonde: function (f) { sonde = f; } }), ETAPES = ANNEES.ETAPES;
function avec(plus, l) { return l.concat(plus); }
function missions(a) {
  if (a === 9) return GRANDS.missions;
  var E = D.ENFANTS, O = D.OBJ, k = function (c, s) { return D.g('scale(' + (s || 1) + ')', c); };
  if (a === 4) return avec(ANNEES.plus[4], [
    { e: 0, titre: 'De la tête aux pieds', icone: O.miniEnfant(E[0]), savoir: 'Ton corps a une tête, deux bras, deux jambes… et il bouge tout le temps !', creer: function () { return mToucheCorps(E[0]); } },
    { e: 1, titre: 'Le corps en morceaux', icone: O.miniEnfant(E[1]), savoir: 'Les bras et les jambes s’appellent les membres.', creer: function () { return mPuzzleCorps(E[1]); } },
    { e: 2, titre: 'Mon visage', icone: O.miniTete(E[2]), savoir: 'Tes yeux, ton nez, ta bouche et tes oreilles sont sur ta tête.', creer: function () { return mToucheVisage(E[2]); } },
    { e: 0, titre: 'Le visage tout vide', icone: O.miniTete(E[0]), savoir: 'Chaque visage est différent, et c’est très bien comme ça.', creer: function () { return mPuzzleVisage(E[0]); } },
    { e: 2, titre: 'Mes cinq sens', icone: k(D.SENS.oeil()), savoir: 'On a cinq sens : la vue, l’ouïe, l’odorat, le goût et le toucher.', creer: function () {
      return mSens([['arcenciel', 'oeil', 'l’arc-en-ciel', 'Avec quoi vois-tu l’arc-en-ciel ?'], ['cloche', 'oreille', 'la cloche', 'Avec quoi entends-tu la cloche qui sonne ?'], ['fleur', 'nez', 'la fleur', 'Avec quoi sens-tu le parfum de la fleur ?'],
        ['glace', 'langue', 'la glace', 'Avec quoi goûtes-tu la glace ?'], ['nounours', 'main', 'le doudou', 'Avec quoi touches-tu le doudou tout doux ?']]); } },
    { e: 3, titre: 'Brr, il neige !', icone: k(centre(D.V.bonnet(), 0, 22), .58), savoir: 'Quand il fait froid, les vêtements chauds gardent la chaleur de ton corps.', creer: function () {
      var e = E[3]; return mHabille(e, 'neige', ['bonnet', 'echarpe', 'manteau', 'bottes'], [['lunettes', 'Les lunettes de soleil, c’est pour quand le soleil brille fort.'], ['sandales', 'En sandales dans la neige, les pieds auraient trop froid !']],
        'Il neige ! Habille ' + e.nom + ' pour qu’' + e.il + ' ait bien chaud.', D.svg(O.flocon())); } },
    { e: 1, titre: 'Encore les cinq sens', icone: k(D.SENS.oreille()), savoir: 'Ta peau sent si c’est doux, si c’est froid ou si c’est chaud.', creer: function () {
      return mSens([['papillon', 'oeil', 'le papillon', 'Avec quoi vois-tu les couleurs du papillon ?'], ['tambour', 'oreille', 'le tambour', 'Avec quoi entends-tu le tambour ?'], ['painchaud', 'nez', 'le pain chaud', 'Avec quoi sens-tu la bonne odeur du pain chaud ?'],
        ['citron', 'langue', 'le citron', 'Avec quoi goûtes-tu le citron qui pique ?'], ['glacon', 'main', 'le glaçon', 'Avec quoi sens-tu que le glaçon est froid ?']]); } },
    { e: 1, titre: 'Il pleut, il mouille', icone: k(centre(D.V.parapluie(), 99, 60), .27), savoir: 'Un vêtement imperméable ne laisse pas passer l’eau.', creer: function () {
      var e = E[1]; return mHabille(e, 'pluie', ['cire', 'bottesPluie', 'parapluie'], [['lunettes', 'Les lunettes de soleil, c’est pour quand le soleil brille fort.'], ['sandales', 'En sandales sous la pluie, les pieds seraient tout mouillés !']],
        'Il pleut ! Habille ' + e.nom + ' pour qu’' + e.il + ' reste au sec.', D.svg(O.nuage())); } },
    { e: 2, titre: 'Plein soleil', icone: k(O.soleil(), .95), savoir: 'Au soleil, le chapeau met ta tête à l’ombre. Un adulte te met aussi de la crème solaire. Et on ne regarde jamais le soleil !', creer: function () {
      var e = E[2]; return mHabille(e, 'soleil', ['chapeau', 'lunettes', 'sandales'], [['bonnet', 'Le bonnet tient trop chaud quand il fait beau.'], ['manteau', 'Le manteau, c’est pour quand il fait froid.'], ['bottes', 'Les bottes fourrées tiennent trop chaud au soleil.']],
        'Le soleil brille fort ! Habille ' + e.nom + ' pour aller jouer dehors.', D.svg(O.soleil())); } },
    { e: 3, titre: 'Tout propre !', icone: O.bulles(), savoir: 'L’eau et le savon emportent la saleté.', creer: function () { return mFrotte(E[3]); } }
  ]);
  return [
    { e: 1, titre: 'Le squelette', icone: k(centre(D.S.crane(), 0, 66), .62), savoir: 'Le crâne protège le cerveau. Les côtes protègent le cœur et les poumons.', creer: function () { return mSquelette(1); } },
    { e: 3, titre: 'Les os des bras et des jambes', icone: O.osCroises(), savoir: 'Le fémur, l’os de la cuisse, est l’os le plus long du corps. Un adulte a 206 os !', creer: function () { return mSquelette(2); } },
    { e: 0, titre: 'Là où ça plie', icone: k(centre(D.S.humerus() + D.S.avantbras() + D.S.main(), -78, 222), .85), savoir: 'Une articulation, c’est l’endroit où deux os se rejoignent. Grâce à elles, tu peux bouger.', creer: mArticulations },
    { e: 2, titre: 'Le voyage d’une bouchée', icone: k(D.O.estomac(), .95), savoir: 'De la bouche jusqu’au bout, le voyage des aliments dure souvent plus d’une journée.', creer: function () { return mTrajet(E[2]); } },
    { e: 3, titre: 'Les noms du voyage', icone: k(D.O.intestins(), .95), savoir: 'Dans l’intestin grêle, les nutriments passent dans le sang, qui les apporte à tout le corps.', creer: function () { return mEtiquettes(E[3]); } },
    { e: 2, titre: 'Boum-boum, le cœur', icone: k(D.O.coeur(true), .95), savoir: 'Le cœur est un muscle. Il pompe le sang sans jamais s’arrêter, même quand tu dors.', creer: function () { return mCoeur(E[2]); } },
    { e: 1, titre: 'Inspire, expire', icone: k(D.O.poumons(), .95), savoir: 'L’air apporte de l’oxygène à ton corps. Quand tu cours, tes muscles en demandent plus.', creer: function () { return mPoumons(E[1]); } },
    { e: 0, titre: 'Les familles d’aliments', icone: O.pomme(), savoir: 'Manger un peu de chaque famille donne à ton corps tout ce qu’il lui faut.', creer: mFamilles },
    { e: 3, titre: 'Mon assiette équilibrée', icone: O.assiette(), savoir: 'L’eau est la seule boisson dont ton corps a vraiment besoin.', creer: mAssiette },
    { e: 0, titre: 'Chaque organe à sa place', icone: k(D.O.cerveau(), .95), savoir: 'Le cerveau commande tout le corps : ses messages voyagent par les nerfs.', creer: function () { return mOrganes(E[0]); } }
  ].concat(ANNEES.plus[7]);
}
var MOTEURS = { glisse: moteurGlisse, touche: moteurTouche, frotte: moteurFrotte, trajet: moteurTrajet, coeur: moteurCoeur, poumons: moteurPoumons, calcul: GRANDS.moteurCalcul, pantin: ANNEES.moteurs.pantin, toise: ANNEES.moteurs.toise };

/* =====================================================================
   LES ÉCRANS
   ===================================================================== */
function ecran(nom) {
  corps.dataset.ecran = nom;
  ['accueil', 'carte', 'jeu'].forEach(function (id) { $('#' + id).hidden = id !== nom; });
  $('#consigne').hidden = nom !== 'jeu'; $('#etapes').hidden = nom !== 'jeu' || !$('#etapes').children.length;
  $('#maison').hidden = nom !== 'jeu'; $('#retour').hidden = nom === 'jeu';
  $('#reecouter').hidden = nom !== 'carte' || marche > 2 || !window.speechSynthesis;   // pendant une mission, le bouton est dans la bulle
  $('#bravo').hidden = true; $('#cadeau').hidden = true;
}
function arreter() {
  minuteries.forEach(clearTimeout); minuteries = [];
  if (auRevoir) { auRevoir(); auRevoir = null; }
  clavier = null; sonde = null; scene.onpointerdown = scene.onpointermove = scene.onpointerup = scene.onpointercancel = null;
  fermer3D(); scene.innerHTML = ''; chut(); enCours = null;
}
function accueil() { arreter(); ecran('accueil'); }
function nomEtape(m) { return m ? 'Étape ' + m : 'Étape étoile, pour la maternelle'; }
function versMarche(m) { marche = m; liste = ETAPES[m][1].map(function (x) { var d = missions(x[0])[x[1]]; d.a = x[0]; d.n = x[1]; return d; }); age = liste[0].a; }
function faite(d) { return memo.fait[d.a].indexOf(d.n) >= 0; }
function carte() {
  arreter(); versMarche(marche); ecran('carte'); if (!marche) preparer3D();
  var prochaine = -1, h = '', complet = toutFait(marche);
  corps.dataset.serie = marche; habit([4, 6, 7, 8, 9, 10][marche]);
  $('#marches').innerHTML = ETAPES.map(function (e, m) { return '<button type="button" class="marche' + (toutFait(m) ? ' faite' : '') + (m === marche ? ' ici' : '') + '" data-m="' + m + '" aria-pressed="' + (m === marche) + '" aria-label="' + nomEtape(m) + '">' + (m || '★') + '</button>'; }).join('');
  liste.forEach(function (d, i) { if (prochaine < 0 && !faite(d)) prochaine = i; });
  h = '<div class="serie"><p class="ruban">' + ETAPES[marche][0] + '</p><div class="rang" data-n="' + (liste.length + 1) + '">';
  liste.forEach(function (m, i) {
    var ok = faite(m);
    h += '<button type="button" class="mission' + (ok ? ' faite' : '') + (i === prochaine ? ' prochaine' : '') + '" data-i="' + i + '" style="--c:' + COUL[i % COUL.length] + '">' +
      '<span class="pastille"><svg viewBox="-50 -50 100 100" aria-hidden="true">' + m.icone + '</svg><i class="num">' + (i + 1) + '</i>' + (ok ? '<svg class="etoile" viewBox="-34 -34 68 68" aria-hidden="true">' + D.OBJ.etoile() + '</svg>' : '') + '</span>' +
      '<span class="nom">' + m.titre + (ok ? '<span class="sr"> (réussie)</span>' : '') + '</span></button>';
  });
  h += '<div class="lot' + (complet ? ' gagne' : '') + '" aria-hidden="true"><svg viewBox="-50 -50 100 100">' + D.OBJ.paquet() + '</svg><span>' + (complet ? 'Gagné !' : 'À gagner') + '</span></div></div></div>';
  $('#series').innerHTML = h;
  $('#titreCarte').textContent = 'Choisis une mission';
  derniere = marche > 2 ? 'Choisis une mission.' : prochaine < 0 ? 'Tout est réussi ! Choisis une mission pour rejouer.' : 'Touche la mission qui bouge.';
  if (marche < 3) dire(ETAPES[marche][0] + '. ' + derniere);
}
function lancer(i) {
  arreter(); ecran('jeu');
  bac = null; var def = liste[i]; age = def.a || age; var m = def.creer(); enCours = { i: i, def: def }; fautes = 0;
  $('#scene').setAttribute('aria-label', def.titre);
  scene.dataset.type = m.type;
  MOTEURS[m.type](m, function () { reussite(i); });
  if (m.consigne) consigne(m.consigne, m.picto);
}

/* ---------- la fin d'une mission ---------- */
var confettis = (function () {
  var cv = $('#confettis'), c = cv.getContext('2d'), ps = [], raf = 0;
  function taille() { cv.width = innerWidth; cv.height = innerHeight; }
  function pas() {
    c.clearRect(0, 0, cv.width, cv.height);
    ps = ps.filter(function (p) { return p.y < cv.height + 30 && p.v > 0; });
    ps.forEach(function (p) {
      p.vy += .16; p.x += p.vx; p.y += p.vy; p.vx *= .99; p.r += p.vr; p.v--;
      c.save(); c.translate(p.x, p.y); c.rotate(p.r); c.fillStyle = p.c; c.globalAlpha = Math.min(1, p.v / 40);
      if (p.f) { c.beginPath(); c.arc(0, 0, p.t / 2, 0, 6.3); c.fill(); } else c.fillRect(-p.t / 2, -p.t / 3, p.t, p.t * .66);
      c.restore();
    });
    if (ps.length) raf = requestAnimationFrame(pas); else { c.clearRect(0, 0, cv.width, cv.height); raf = 0; }
  }
  return function () {
    if (calme) return;
    taille();
    for (var i = 0; i < 130; i++) {
      var g = i % 2, a = (g ? -1.05 : -2.1) + (Math.random() - .5) * .9, v = 9 + Math.random() * 11;
      ps.push({ x: g ? cv.width + 10 : -10, y: cv.height * .72, vx: Math.cos(a) * v, vy: Math.sin(a) * v, r: Math.random() * 6, vr: (Math.random() - .5) * .3, t: 9 + Math.random() * 10, c: COUL[i % COUL.length], f: i % 3 === 0, v: 170 + Math.random() * 60 });
    }
    if (!raf) raf = requestAnimationFrame(pas);
  };
})();
var suiteApres = null;
function reussite(i) {
  var def = liste[i], nouveau = !faite(def), serieFinie, e = D.ENFANTS[def.e];
  if (nouveau) { if (joueur()) JR.resultat(fautes <= 2); memo.fait[def.a].push(def.n); noter(); }
  serieFinie = nouveau && toutFait(marche);
  minuteries.forEach(clearTimeout); minuteries = []; if (auRevoir) { auRevoir(); auRevoir = null; } clavier = null;
  $('#badge').innerHTML = '<svg viewBox="-50 -50 100 100" aria-hidden="true">' + def.icone + '</svg>';
  $('.etoiles').innerHTML = [0, 1, 2].map(function () { return '<svg viewBox="-34 -34 68 68">' + D.OBJ.etoile() + '</svg>'; }).join('');
  $('#bravoTitre').textContent = ['Bravo !', 'Magnifique !', 'Super !', 'Quelle machine !', 'Formidable !'][i % 5];
  $('#bravoMission').textContent = 'Mission ' + (i + 1) + ' réussie : ' + def.titre;
  $('#savoir').innerHTML = (marche > 1 ? '<b>Le sais-tu ?</b> ' : '') + def.savoir;
  $('#copain').innerHTML = '<svg viewBox="-130 -40 260 520">' + D.enfant(e, { classe: 'saute' }) + '</svg>';
  var reste = liste.map(function (m, j) { return j; }).filter(function (j) { return !faite(liste[j]); }), prochain = i + 1 < liste.length ? i + 1 : (reste.length ? reste[0] : -1);
  $('#suite').textContent = prochain >= 0 ? 'Mission suivante' : 'Voir les missions';
  suiteApres = { prochain: prochain, serie: serieFinie ? marche : -1 };
  $('#bravo').hidden = false; $('#bravo').classList.remove('entre'); void $('#bravo').offsetWidth; $('#bravo').classList.add('entre');
  sons.bravo(); confettis();
  apres(900, function () { dire($('#bravoTitre').textContent + ' ' + def.savoir + (marche < 2 && prochain >= 0 ? ' Touche le gros bouton pour continuer.' : '')); });
  $('#suite').focus();
}
function apresBravo(versProchain) {
  var s = suiteApres; if (!s) return;
  var aller = function () { if (versProchain && s.prochain >= 0) lancer(s.prochain); else carte(); };
  chut();
  if (s.serie < 0) { aller(); return; }
  // une étape entière vient d'être réussie pour la première fois : un paquet de Cartes des sciences, une seule fois par étape
  var adresse = '';
  try { adresse = window.Paquet ? window.Paquet.donner(s.serie < 2 ? '4' : '7', 'corps-etape-' + s.serie) : ''; } catch (e) { adresse = ''; }
  $('#bravo').hidden = true;
  $('#cadeauDessin').innerHTML = '<svg viewBox="-50 -50 100 100" aria-hidden="true">' + (adresse ? D.OBJ.paquet() : D.g('scale(1.25)', D.OBJ.etoile())) + '</svg>';
  $('#cadeauTitre').textContent = adresse ? 'Un paquet de cartes pour toi !' : 'Étape terminée !';
  $('#cadeauTexte').textContent = adresse ? 'Tu as réussi toute l’étape « ' + ETAPES[s.serie][0] + ' ». Voici un paquet de Cartes des sciences à ouvrir.' : 'Tu as réussi toute l’étape « ' + ETAPES[s.serie][0] + ' ». Quelle machine, ce corps !';
  $('#ouvrir').hidden = !adresse; if (adresse) $('#ouvrir').href = adresse;
  $('#cadeau').hidden = false; $('#cadeau').classList.remove('entre'); void $('#cadeau').offsetWidth; $('#cadeau').classList.add('entre');
  sons.bravo(); confettis(); dire($('#cadeauTitre').textContent);
  $('#continuer').onclick = function () { $('#cadeau').hidden = true; aller(); };
  (adresse ? $('#ouvrir') : $('#continuer')).focus();
}

/* ---------- branchements ---------- */
function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); corps.classList.toggle('muet', memo.muet); }
$('#dessin4').innerHTML = '<svg viewBox="-150 -10 300 470" aria-hidden="true">' + D.g('translate(-62,0)', D.enfant(D.ENFANTS[0], { classe: 'coucou' })) + D.g('translate(62,0)', D.enfant(D.ENFANTS[1])) + '</svg>';
$('#dessin7').innerHTML = '<svg viewBox="-150 -10 300 500" aria-hidden="true">' + D.g('translate(-62,0)', D.enfant(D.ENFANTS[2], { grand: true })) + D.g('translate(62,0)', D.enfant(D.ENFANTS[3], { grand: true, classe: 'coucou' })) + '</svg>';
$$('.age').forEach(function (b) { b.onclick = function () { marche = choisirMarche(+b.dataset.age); audio(); sons.pose(); carte(); if (marche > 2) dire(derniere); }; });
$('#series').onclick = function (ev) { var b = ev.target.closest('.mission'); if (b) { audio(); lancer(+b.dataset.i); } };
$('#changer').onclick = accueil;
$('#marches').onclick = function (ev) { var b = ev.target.closest('.marche'); if (b) { marche = +b.dataset.m; audio(); sons.pose(); carte(); $('#carte').scrollTop = 0; } };
$('#maison').onclick = carte;
$('#reecouter').onclick = $('#redire').onclick = function () { audio(); dire(derniere); };
$('#suite').onclick = function () { apresBravo(true); };
$('#versCarte').onclick = function () { apresBravo(false); };
$('#son').onclick = function () { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) chut(); else { audio(); sons.pose(); } };
document.addEventListener('keydown', function (ev) {
  if (ev.key === 'Escape' && corps.dataset.ecran === 'jeu' && $('#bravo').hidden) carte();
  if ((ev.key === ' ' || ev.key === 'Enter') && clavier && !ev.repeat && !ev.target.closest('button, a')) { ev.preventDefault(); clavier(true); }
});
document.addEventListener('keyup', function (ev) { if ((ev.key === ' ' || ev.key === 'Enter') && clavier && clavier.tenir) clavier(false); });
scene.addEventListener('contextmenu', function (ev) { ev.preventDefault(); });
if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
window.addEventListener('pagehide', chut);
document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
  if (document.hidden) { chut(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
});
majSon(); ecran('accueil');
// pour les essais (verifier.js) : ouvrir une mission directement, savoir ce qu'elle attend, passer des coordonnées de la scène à celles de l'écran
window.JeuCorps = { missions: missions, PB: GRANDS.PB, ETAPES: ETAPES, lancer: function (a, i) { ETAPES.forEach(function (e, m) { e[1].forEach(function (x, j) { if (x[0] === a && x[1] === i) { versMarche(m); lancer(j); } }); }); },
  sonde: function () { return sonde ? sonde() : null; },
  ecran: function (x, y) { var p = scene.createSVGPoint(); p.x = x; p.y = y; p = p.matrixTransform(scene.getScreenCTM()); return [p.x, p.y]; },
  etat: function () { return { ecran: corps.dataset.ecran, age: age, marche: marche, mission: enCours ? enCours.i : -1, bravo: !$('#bravo').hidden, cadeau: !$('#cadeau').hidden, texte: $('#texte').textContent, nb: liste.length }; } };
})();
