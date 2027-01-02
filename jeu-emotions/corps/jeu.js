/* Mon corps est à moi — le jeu. Une situation, des réponses ; celle qui ne va pas est expliquée et l'on essaie autrement.
   Ni points, ni erreurs comptées, ni question sur la vie de l'enfant ; seul le silence du son est retenu. Les personnages et les lieux sont ceux des « deux côtés ». */
(function () {
'use strict';
var EN = window.Enfants, LI = window.Lieux, O = window.Decors.O, M = window.MonCorps, CLE = 'jeu-emotions-corps-son', E = '#3d3357', PEAU = '#d79c72';
var $ = function (s, r) { return (r || document).querySelector(s); }, $$ = function (s, r) { return [].slice.call((r || document).querySelectorAll(s)); };
var muet = false; try { muet = localStorage.getItem(CLE) === '1'; } catch (e) { /* navigation privée */ }
function typo(t) { return String(t).replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
function esc(t) { return typo(t).replace(/&/g, '&amp;').replace(/</g, '&lt;'); }
function s100(d) { return '<svg viewBox="0 0 100 100" aria-hidden="true">' + d + '</svg>'; }
function trait(d, c, l) { return '<path d="' + d + '" fill="none" stroke="' + (c || E) + '" stroke-width="' + (l || 7) + '" stroke-linecap="round" stroke-linejoin="round"/>'; }
var PAUME = '<path d="M30,94 C16,80 10,66 14,58 c4,-5 10,0 15,8 V28 c0,-9 11,-9 11,0 v20 -30 c0,-9 11,-9 11,0 v30 -24 c0,-9 11,-9 11,0 v28 -16 c0,-8 10,-8 10,0 v28 c0,14 -6,22 -12,30z" fill="' + PEAU + '" stroke="#a8693f" stroke-width="3"/>';
var PORTE = '<rect x="22" y="2" width="56" height="96" rx="3" fill="#8a5f38"/><rect x="27" y="7" width="46" height="91" fill="#c9966a"/><rect x="33" y="14" width="34" height="32" rx="2" fill="#b5804f"/><rect x="33" y="54" width="34" height="34" rx="2" fill="#b5804f"/><circle cx="67" cy="51" r="3.4" fill="#ffd166"/>';
var TETE = '<circle cx="50" cy="50" r="40" fill="#ffd166"/><circle cx="36" cy="42" r="5" fill="' + E + '"/><circle cx="64" cy="42" r="5" fill="' + E + '"/>';
Object.assign(O, {
  serrer: s100(trait('M10,74 Q12,34 46,42 M90,74 Q88,34 54,42', '#ff9fb5', 15) + '<path d="M50,90 C26,72 20,60 24,48 c5,-12 20,-12 26,0 c6,-12 21,-12 26,0 c4,12 -2,24 -26,42z" fill="#ff7d6b"/>'),
  non: s100('<path d="M10,12 H90 q6,0 6,6 V64 q0,6 -6,6 H48 L28,92 V70 H10 q-6,0 -6,-6 V18 q0,-6 6,-6z" fill="#3fbfa6"/>' + trait('M36,27 L64,55 M64,27 L36,55', '#fff', 9)),
  stop: s100(PAUME + trait('M84,26 l10,-6 M86,44 h10', E, 5)),
  continue: s100(trait('M82,38 A34,34 0 1 0 84,58', '#9a84dd', 11) + '<path d="M90,16 V46 H60Z" fill="#9a84dd"/>'),
  bisou: s100('<path d="M8,50 Q28,22 42,28 Q50,32 58,28 Q72,22 92,50 Q72,80 50,80 Q28,80 8,50Z" fill="#ff7d6b"/>' + trait('M14,50 Q50,62 86,50', '#b8402f', 5)),
  porte: s100(PORTE), frapper: s100(PORTE + '<circle cx="24" cy="52" r="14" fill="' + PEAU + '" stroke="#a8693f" stroke-width="3"/>' + trait('M6,30 l7,8 M2,52 h8', E, 5)),
  ouvrir: s100('<rect x="22" y="2" width="56" height="96" rx="3" fill="#8a5f38"/><rect x="28" y="8" width="44" height="90" fill="#fff3cf"/><path d="M28,8 L54,20 V96 L28,98Z" fill="#c9966a"/><circle cx="48" cy="56" r="3.4" fill="#ffd166"/>'),
  bouche: s100(TETE + trait('M32,68 H68', E, 7) + trait('M38,62 V74 M50,62 V74 M62,62 V74', E, 4)),
  masque: s100(TETE + trait('M32,62 Q50,78 68,62', E, 6) + '<path d="M76,48 c8,12 8,16 0,18 c-8,-2 -8,-6 0,-18z" fill="#7cc8f5" stroke="#fff" stroke-width="2"/>'),
  oeil: s100('<path d="M4,50 Q50,4 96,50 Q50,96 4,50Z" fill="#fff" stroke="' + E + '" stroke-width="6"/><circle cx="50" cy="50" r="19" fill="#5b99d4"/><circle cx="50" cy="50" r="9" fill="' + E + '"/>'),
  noeud: s100('<circle cx="50" cy="50" r="40" fill="#c9b8d9"/>' + trait('M24,42 q14,-22 30,-6 t8,28 t-26,2 t4,-26 t32,8 M30,66 q20,18 42,-4', '#6d55bd', 6)),
  oreille: s100('<path d="M28,40 C28,12 78,10 78,42 C78,60 60,62 58,78 C56,94 34,94 34,76" fill="' + PEAU + '" stroke="#a8693f" stroke-width="5" stroke-linecap="round"/>' + trait('M42,42 C42,28 64,28 64,42 C64,52 50,50 52,62', '#a8693f', 5) + trait('M6,40 q6,10 0,20 M16,34 q9,16 0,32', '#3fbfa6', 5)),
  cadenas: s100(trait('M30,48 V32 a20,20 0 0 1 40,0 V48', '#8d86a8', 10) + '<rect x="18" y="46" width="64" height="46" rx="9" fill="#ffd166"/><circle cx="50" cy="64" r="7" fill="' + E + '"/><path d="M47,66 h6 l3,14 h-12z" fill="' + E + '"/>'),
  maillots: '<svg viewBox="0 0 100 100" aria-hidden="true"><path d="M8,40 H46 L49,76 H30 L27,58 L24,76 H5Z" fill="#5b99d4"/>' + trait('M8,45 H46', '#fff', 4) + '<path d="M60,20 q0,12 4,16 q10,6 20,0 q4,-4 4,-16 l5,0 q0,18 -3,26 q-3,8 2,20 q-2,8 -14,14 h-8 q-12,-6 -14,-14 q5,-12 2,-20 q-3,-8 -3,-26z" fill="#ff7d6b"/><g fill="#fff"><circle cx="68" cy="48" r="2.6"/><circle cx="80" cy="52" r="2.6"/><circle cx="71" cy="62" r="2.6"/><circle cx="82" cy="66" r="2.6"/></g></svg>',
  doudou: s100('<path d="M30,34 Q18,4 32,4 Q42,8 42,30 M70,34 Q82,4 68,4 Q58,8 58,30" fill="#c9b8d9"/><circle cx="50" cy="44" r="25" fill="#c9b8d9"/><ellipse cx="50" cy="80" rx="22" ry="18" fill="#b9a4f0"/><circle cx="41" cy="40" r="3.5" fill="' + E + '"/><circle cx="59" cy="40" r="3.5" fill="' + E + '"/>' + trait('M44,53 q6,6 12,0', E, 4)),
  photo: s100('<rect x="6" y="24" width="88" height="62" rx="10" fill="#46507c"/><path d="M34,24 l6,-12 h20 l6,12z" fill="#46507c"/><circle cx="50" cy="55" r="21" fill="#fff"/><circle cx="50" cy="55" r="13" fill="#7fb8ee"/><circle cx="82" cy="36" r="4" fill="#ffd166"/>'),
  telephone: s100('<rect x="24" y="4" width="52" height="92" rx="10" fill="#46507c"/><rect x="30" y="14" width="40" height="66" rx="3" fill="#dff3ff"/><circle cx="50" cy="88" r="4" fill="#fff"/><path d="M38,32 q-3,20 18,32 l7,-7 -7,-6 -5,3 q-6,-5 -8,-11 l4,-4 -4,-9z" fill="#1f8f79"/>'),
  ecran: s100('<rect x="4" y="14" width="92" height="62" rx="7" fill="#46507c"/><rect x="10" y="20" width="80" height="50" fill="#dff3ff"/><path d="M44,76 h12 v10 h14 v6 H30 v-6 h14z" fill="#46507c"/><path d="M22,30 H78 V56 H44 L32,65 V56 H22Z" fill="#fff" stroke="#9a84dd" stroke-width="3"/><text x="50" y="52" text-anchor="middle" font-size="24" font-weight="800" fill="#6d55bd">?</text>')
});

/* ---------- le son et la voix ---------- */
var ctx = null, file = [], tour = 0;
function note(f, t0, d, vol) {
  if (muet) return; if (!ctx) { var A = window.AudioContext || window.webkitAudioContext; if (!A) return; try { ctx = new A(); } catch (e) { return; } }
  if (ctx.state === 'suspended') ctx.resume();
  var o = ctx.createOscillator(), g = ctx.createGain(), t = ctx.currentTime + t0; o.type = 'triangle'; o.frequency.value = f; g.gain.setValueAtTime(.0001, t); g.gain.linearRampToValueAtTime(vol || .07, t + .02); g.gain.exponentialRampToValueAtTime(.0001, t + d); o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + d + .05);
}
function clic() { note(520, 0, .1); } function oui() { [523, 659, 784].forEach(function (f, i) { note(f, i * .12, .4); }); } function hm() { note(392, 0, .22, .05); note(440, .16, .3, .05); }
function chut() { tour++; if (window.speechSynthesis) try { speechSynthesis.cancel(); } catch (e) { /* pas de voix */ } $$('.dite').forEach(function (e) { e.classList.remove('dite'); }); }
function dire(l) {
  file = l; chut(); if (muet || !window.speechSynthesis) return; var moi = tour;
  l.forEach(function (x) { if (!x.t) return; try {
    var net = x.t.replace(/[«»]/g, '').replace(/\s+/g, ' ').trim(), u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(x.t, net) : net); u.lang = 'fr-FR'; u.rate = .9;
    var v = speechSynthesis.getVoices().filter(function (y) { return /^fr/i.test(y.lang); })[0]; if (v) u.voice = v;
    u.onstart = function () { if (moi !== tour) return; $$('.dite').forEach(function (e) { e.classList.remove('dite'); }); if (x.e && x.e.isConnected) x.e.classList.add('dite'); };
    u.onend = function () { if (moi === tour && x.e) x.e.classList.remove('dite'); }; speechSynthesis.speak(u);
  } catch (e) { /* pas de voix */ } });
}

/* ---------- une scène ---------- */
function parole(x, y, lignes, v) {
  if (window.Langues && Langues.t) lignes = lignes.map(function (t) { return Langues.t(t); });
  var l = Math.max.apply(null, lignes.map(function (t) { return t.length; })) * 15.5 + 40, h = lignes.length * 33 + 22, g = Math.max(v[0] + 8, Math.min(v[0] + v[1] - l - 8, x - l / 2)), px = Math.max(g + 30, Math.min(g + l - 30, x));
  return '<g class="parole"><path d="M' + (px - 13) + ',' + (y - 3) + ' L' + px + ',' + (y + 24) + ' L' + (px + 13) + ',' + (y - 3) + 'Z"/><rect x="' + g + '" y="' + (y - h) + '" width="' + l + '" height="' + h + '" rx="24"/>' + lignes.map(function (t, i) { return '<text x="' + (g + l / 2) + '" y="' + (y - h + 39 + i * 33) + '" text-anchor="middle" translate="no">' + esc(t) + '</text>'; }).join('') + '</g>';
}
function dessine(h, s, fixe) {
  var v = s.v || [190, 580], r = !fixe && window.matchMedia && matchMedia('(max-width: 600px) and (min-height: 760px)').matches ? .98 : .75, haut = 480 - v[1] * r,      // debout sur un grand écran : plus de ciel, et l'image remplit
     out = LI.FOND[h.lieu], b = '';
  (s.o || []).forEach(function (x) { out += LI.objet(x[0], x[1] - x[3] / 2, x[2] - x[3], x[3]); });
  s.g.forEach(function (g) {
    var e = EN.enfant(g[0], g[2], g[3] || {});
    out += '<g transform="translate(' + g[1] + ',440) scale(' + e.z + ')"><ellipse rx="' + (EN.QUI[g[0]].roues ? 78 : 50) + '" ry="9" cy="2" fill="#3d3357" opacity=".13"/><g class="vit e-' + g[2].replace(/\d$/, '') + '">' + e.h + '</g></g>';
    if (s.dit && s.dit[0] === g[0]) b += parole(g[1], Math.max(haut + (s.dit.length - 1) * 33 + 30, 440 + e.haut - 26), s.dit.slice(1), v);
  });
  if (s.voix) b += parole(s.voix[0], 160, [s.voix[1]], v);
  return '<svg class="perso scene' + (fixe ? ' fige' : '') + '" viewBox="' + [v[0], haut, v[1], v[1] * r].join(' ') + '" aria-hidden="true" focusable="false"><rect x="-200" y="-300" width="1400" height="302" fill="' + ({ chambre: '#fdebd3', classe: '#e4f1e6', salon: '#fbe3e0' }[h.lieu] || '#d6eefa') + '"/>' + out + b + '</svg>';
}
/* La main de confiance : un adulte au bout de chaque doigt. Sur l'écran, des exemples ; les vrais prénoms s'écrivent sur une feuille, jamais ici. */
var DOIGTS = [['papa', 205, 285], ['mamie', 320, 130], ['maitresse', 455, 90], ['papa2', 590, 125], ['docteur', 705, 210]];
function main5() {
  var bouts = DOIGTS.map(function (d, i) { return trait('M' + [[400, 520], [420, 470], [470, 460], [520, 470], [560, 500]][i].join(',') + ' L' + d[1] + ',' + d[2], PEAU, 84); }).join('');
  var heads = DOIGTS.map(function (d) { var q = d[0] === 'papa2' ? 'oncle' : d[0]; return '<svg x="' + (d[1] - 66) + '" y="' + (d[2] - 66) + '" width="132" height="132" viewBox="0 0 100 100" overflow="visible">' + EN.portrait(q, 'joie1').replace('<svg ', '<svg width="100" height="100" ') + '</svg>'; }).join('');
  return '<svg class="perso fige" viewBox="60 0 800 600" aria-hidden="true"><rect x="0" y="0" width="960" height="720" fill="#dff3ec"/>' + bouts + '<ellipse cx="480" cy="560" rx="140" ry="130" fill="' + PEAU + '"/><path d="M480,610 C420,565 404,540 414,512 c12,-28 50,-28 66,0 c16,-28 54,-28 66,0 c10,28 -6,53 -66,98z" fill="#ff7d6b"/>' + heads + '</svg>';
}
EN.QUI.oncle = Object.assign({}, EN.QUI.papa, { peau: '#f6c9a4', cheveux: '#a8582e', barbe: 0, haut: '#7fc98f' }); EN.QUI.docteur = Object.assign({}, EN.QUI.maitresse, { peau: '#6f4430', cheveux: '#211a20', coupe: 'boucles', haut: '#fff', lunettes: 0 });

/* ---------- le panneau ---------- */
var FL = '<svg class="fl" viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12h13M12 5l7 7-7 7"/></svg>', AU = '<svg class="fl" viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12a7 7 0 1 0 2.5-5.4M5 4v4h4"/></svg>';
function garde(b, f) { var ne = performance.now(); if (b) b.addEventListener('click', function () { if (performance.now() - ne < 350) return; f(); }); }
/* o : { titre, t, q, lignes, choix, prendre, autre, suite, mot } */
function panneau(o) {
  var P = $('#panneau'), l = [];
  P.innerHTML = '<div class="mots">' + (o.titre ? '<h2>' + esc(o.titre) + '</h2>' : '') + (o.t ? '<p class="dit">' + esc(o.t) + '</p>' : '') + (o.q ? '<h2 class="ask">' + esc(o.q) + '</h2>' : '') + (o.lignes || []).map(function (x) { return '<p class="ligne">' + (x.n ? '<b translate="no">' + esc(x.n) + '</b>' : '') + '<span>' + esc(x.t) + '</span></p>'; }).join('') + '</div>' +
    (o.choix ? '<div class="choix c' + o.choix.length + '">' + o.choix.map(function (c, i) { return '<button type="button" class="opt" data-i="' + i + '"><span class="dessin">' + O[c.i] + '</span><b>' + esc(c.t) + '</b></button>'; }).join('') + '</div>' : '') +
    '<div class="pied">' + (o.autre ? '<button type="button" class="gros leger autre">' + AU + '<span>Essayer autrement</span></button>' : '') + (o.suite ? '<button type="button" class="gros suite"><span>' + esc(o.mot || 'Continuer') + '</span>' + FL + '</button>' : '') + '</div>';
  P.scrollTop = 0;
  if (o.titre) l.push({ t: o.titre + '.' }); if (o.t) l.push({ t: o.t, e: $('.dit', P) }); if (o.q) l.push({ t: o.q, e: $('.ask', P) });
  (o.lignes || []).forEach(function (x, i) { var e = $$('.ligne', P)[i]; if (x.n) l.push({ t: x.n.replace(/ /g, '').split('').join(', ') + '.', e: e });      // un numéro se dit chiffre par chiffre, et ne se traduit pas (116 111 n'est pas un millier)
    l.push({ t: x.t, e: e }); });
  (o.choix || []).forEach(function (c, i) { var b = $$('.opt', P)[i]; l.push({ t: c.t, e: b }); garde(b, function () { o.prendre(i); }); });
  garde($('.autre', P), function () { clic(); o.autre(); }); garde($('.suite', P), function () { clic(); o.suite(); });
  dire(l);
}
function ouvrir(nom) { $('#liste').hidden = nom !== 'liste'; $('#histoire').hidden = nom === 'liste'; $('#maison').hidden = nom === 'liste'; $('#retour').hidden = nom !== 'liste'; document.body.setAttribute('data-vue', nom); document.body.classList.remove('lecture'); }

/* ---------- la partie ---------- */
function situation(m, n) {
  var h = M[m][n]; ouvrir('jeu'); document.body.setAttribute('data-marche', m); $('#scene').innerHTML = dessine(h, h.s);
  panneau({ t: h.t, q: h.q, choix: h.c, prendre: function (i) {
    var c = h.c[i]; (c.ok ? oui : hm)(); $('#scene').innerHTML = dessine(h, c.s || h.s);
    panneau({ t: c.r, autre: c.ok ? null : function () { situation(m, n); }, suite: c.ok ? function () { if (n + 1 < M[m].length) situation(m, n + 1); else confiance(m); } : null });
  } });
}
function confiance(m) {
  ouvrir('jeu'); $('#scene').innerHTML = main5();
  panneau({ titre: 'Ma main de confiance', t: m === 1 ? 'Prends une feuille, avec un grand. Trace le tour de ta main. Sur chaque doigt, dessine un adulte à qui tu peux tout dire.' : 'Prends une feuille. Trace le tour de ta main. Sur chaque doigt, écris le nom d’un adulte à qui tu peux tout dire. Choisis-en au moins un hors de la maison.', suite: m === 1 ? accueil : aide, mot: m === 1 ? 'C’est fait' : 'Qui peut m’aider ?' });
}
/* Les numéros : vérifiés (voir les sources). Un numéro qui change se change ici. */
function aide() {
  ouvrir('jeu'); document.body.classList.add('lecture'); $('#scene').innerHTML = '<svg viewBox="0 0 400 300" aria-hidden="true"><rect width="400" height="300" fill="#dff3ec"/><svg x="40" y="60" width="150" height="180">' + O.telephone + '</svg><svg x="210" y="60" width="150" height="180">' + O.oreille + '</svg></svg>';
  panneau({ titre: 'Qui peut m’aider ?', t: 'D’abord, un adulte de confiance. On peut aussi téléphoner : c’est gratuit, et l’on n’a pas besoin d’être sûr.', lignes: [
    { n: '119', t: 'France : enfants en danger, jour et nuit' }, { n: '3018', t: 'France : harcèlement, messages et photos' }, { n: '116 111', t: 'Luxembourg : le téléphone des enfants' }, { n: '0800 1111', t: 'Royaume-Uni : Childline' }], suite: accueil, mot: 'J’ai compris' });
}
function grands() {
  ouvrir('jeu'); document.body.classList.add('lecture'); $('#scene').innerHTML = dessine({ lieu: 'salon' }, { g: [['lila', 400, 'joie1', { t: 1 }], ['mamie', 580, 'joie1', { t: -1, pose: 'coeur' }]] }, 1);
  panneau({ titre: 'Pour les grands', lignes: [
    { t: 'À faire ensemble, une ou deux situations à la fois. Ne demandez pas : « Et toi, ça t’est arrivé ? » Laissez la porte ouverte.' },
    { t: 'Si un enfant vous confie quelque chose : écoutez, dites « je te crois, tu as bien fait, ce n’est pas ta faute ». N’enquêtez pas vous-même. En France, le 119 conseille aussi les adultes, même pour un simple doute.' },
    { t: 'Écrit d’après les programmes officiels français et anglais. Pas encore relu par un professionnel de l’enfance.' }], suite: accueil, mot: 'J’ai compris' });
}
function accueil() {
  ouvrir('liste'); var d = null; try { d = window.Joueurs && Joueurs.difficulte ? Joueurs.difficulte('jeu-emotions') : null; } catch (e) { /* sans joueur */ }
  var moi = d === null ? 0 : d < 6 ? 1 : d < 9 ? 2 : 3, N = [0, ['Je peux dire non', 'calin'], ['Les secrets', 'surprise'], ['Un vrai oui', 'confidence']];
  $('#marches').innerHTML = [1, 2, 3].map(function (m) { var h = M[m].filter(function (x) { return x.id === N[m][1]; })[0]; return '<button type="button" class="carte' + (m === moi ? ' prochaine' : '') + '" data-m="' + m + '">' + dessine(h, h.s, 1) + '<b>' + esc(N[m][0]) + '</b></button>'; }).join('');
  $$('.carte').forEach(function (b) { garde(b, function () { clic(); situation(+b.dataset.m, 0); }); });
  dire([{ t: 'Mon corps est à moi.' }].concat([1, 2, 3].map(function (m, i) { return { t: N[m][0] + '.', e: $$('.carte')[i] }; })));
}
$('#dis').addEventListener('click', function () { dire(file); });
function son() { document.body.classList.toggle('muet', muet); $('#son').setAttribute('aria-pressed', muet); } son();
$('#son').addEventListener('click', function () { muet = !muet; try { localStorage.setItem(CLE, muet ? '1' : '0'); } catch (e) { /* navigation privée */ } son(); if (muet) chut(); });
$('#maison').addEventListener('click', function () { clic(); accueil(); }); $('#aider').addEventListener('click', function () { clic(); aide(); }); $('#grands').addEventListener('click', function () { clic(); grands(); });
window.addEventListener('pagehide', chut); document.addEventListener('visibilitychange', function () { if (document.hidden) chut(); });
accueil();
})();
