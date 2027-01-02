// Vérifie les textes des expériences : node jeu-matiere/verifier.js
//   chaque essai a une question, un geste et une explication ; à 4 ans, la question dite à voix haute nomme les choix ;
//   chaque conclusion a une seule bonne phrase, et chaque phrase fausse a une explication qui ne recopie pas la bonne ;
//   ce que fait chaque objet (flotter, être attiré, se mélanger…) est bien ce que dit l'explication ; les conseils de prudence sont là.
'use strict';
global.window = {};
require('./donnees.js');
require('./grands.js');
window.D = { O: {}, TABLE: 520 }; window.S = { borne: function () {}, dist: function () {} }; window.Labo = {};
require('./sims-annees.js'); require('./annees.js');
var EXP = window.EXPERIENCES, soucis = 0, nb = 0;
function ok(v, texte) { nb++; if (!v) { soucis++; console.log('  ✗ ' + texte); } }
function plat(t) { return t.toLowerCase().replace(/\u00a0/g, ' '); }

// ce que dit la science pour chaque objet : [réponse, ce que l'explication doit dire]
var VRAI = {
  bassin: { pomme: 'flotte', caillou: 'coule', bouchon: 'flotte', balle: 'flotte', buche: 'flotte', bille: 'coule', glacon: 'flotte', cle: 'coule', cliege: 'flotte', cfer: 'coule', cbois: 'flotte', cglace: 'flotte', cpate: 'coule', boulepate: 'coule' },
  aimant: { clou: 1, trombone: 1, ciseaux: 1, crayon: 0, alu: 0, gomme: 0, canette: 0, cuivre: 0 },
  toucher: { soupe: 'chaud', chocolat: 'chaud', neige: 'froid', glace: 'froid' }
};
// les expériences des premières années (annees.js) : la réponse de chaque essai, et le mot que l'explication doit dire
var PETITS = {
  boit: function (o) { return { eponge: ['boit', 'boit'], mouchoir: ['boit', 'boit'], cire: ['glisse', 'glisse'], assiette: ['glisse', 'glisse'] }[o.objet]; },
  chateau: function (o) { return o.sable === 'sec' ? ['tombe', 's’écroule'] : ['tient', 'il tient']; },
  laine: function (o) { return o.mode === 'glacon' ? ['nu', 'nu fond'] : ['laine', 'gant reste chaude']; },
  transvase: function () { return ['pareil', 'pareil']; },
  bain: function (o) { var n = Math.abs(o.a - o.de); return [o.a > o.de ? 'chaude' : 'froide', n === 15 && o.a === 27 ? '20, puis encore 7 petits' : 'de ' + n + ' degrés']; },
  cloche: function (o) { return o.flotte ? ['descend', 'il descend'] : o.trou ? ['mouille', 'mouillé'] : ['sec', 'sec !']; },
  linge: function (o) { return [o.but, { soleil: 'au soleil', vent: 'dans le vent', etale: 'étalé' }[o.but]]; }
};
var RIEN = /n’attire pas|ne l’attire pas|n’est pas attiré/;
function essai(e, sim, nom, age) {
  var o = e.o || {}, p = plat(e.pourquoi || '');
  ok(e.q && e.faire && e.pourquoi, nom + ' : question, geste ou explication manquants');
  ok(/[.!?»)]$/.test(e.pourquoi || ''), nom + ' : l’explication ne finit pas par un point');
  ok((e.pourquoi || '').length <= (age === '4' ? 120 : 181) && (e.q || '').length <= (age === '4' ? 96 : 102), nom + ' : texte trop long, il pousserait les boutons hors d’un téléphone couché');
  if (PETITS[sim]) { var v = PETITS[sim](o); ok(v && (!e.choix || e.choix.filter(function (c) { return c[0] === v[0]; }).length === 1), nom + ' : la bonne réponse n’est pas proposée'); ok(v && p.indexOf(v[1]) >= 0, nom + ' : l’explication ne dit pas « ' + (v && v[1]) + ' »'); }
  if (sim === 'bassin' && !o.cube) { var f = VRAI.bassin[o.objet]; ok(f, nom + ' : objet inconnu ' + o.objet); ok(p.indexOf(f) >= 0 && p.indexOf(f === 'flotte' ? 'coule' : 'flotte') < 0, nom + ' : ' + o.objet + ' ' + f + ', mais l’explication dit : ' + p); }
  if (sim === 'aimant') { var a = VRAI.aimant[o.objet]; ok(a !== undefined, nom + ' : objet inconnu ' + o.objet); ok(RIEN.test(p) === !a, nom + ' : aimant et ' + o.objet + ', l’explication dit : ' + p); }
  if (sim === 'toucher') ok(p.indexOf(VRAI.toucher[o.objet]) >= 0, nom + ' : ' + o.objet + ' doit être ' + VRAI.toucher[o.objet]);
  if (age === '4' && e.choix && e.choix[0][0] !== 'oui') e.choix.forEach(function (c) { // le mot le plus long du choix, à sa racine près
    var mot = plat(c[1]).replace('toujours ', '').split(/[ ’]/).sort(function (x, y) { return y.length - x.length; })[0];
    ok(plat(e.q).indexOf(mot.slice(0, 3)) >= 0, nom + ' : la question lue à voix haute ne nomme pas « ' + c[1] + ' »');
  });
}
['4', '7', '9'].forEach(function (age) {
  EXP[age].forEach(function (x) {
    var nom = 'série ' + age + ', ' + x.id;
    ok(x.titre && x.carnet, nom + ' : titre ou carnet manquant');
    x.essais.forEach(function (e, i) { (e.ou || [e]).forEach(function (y) { essai(y, y.sim || x.sim, nom + ' essai ' + (i + 1), age); }); });
    if (age !== '4') ok(x.conclusion, nom + ' : pas de conclusion');
    if (x.conclusion) {
      var bons = x.conclusion.choix.filter(function (c) { return c[1]; });
      ok(bons.length === 1 && x.conclusion.choix[0][1], nom + ' : il faut une seule bonne phrase, la première');
      x.conclusion.choix.forEach(function (c) { if (!c[1]) { ok(c[2] && c[2].length > 25, nom + ' : la phrase fausse « ' + c[0] + ' » n’est pas expliquée'); ok(plat(c[2] || '').indexOf(plat(bons[0][0]).replace(/\.$/, '')) < 0, nom + ' : l’aide recopie la bonne phrase'); } });
    }
  });
  var tout = plat(JSON.stringify(EXP[age]));
  ok(!/[a-zà-ÿ]'[a-zà-ÿ]/.test(tout), age + ' ans : apostrophe droite dans un texte');
  if (age === '9') return;
  ok(/jamais [^.]*aimant[^.]*bouche/.test(tout), age + ' ans : pas de mise en garde sur les aimants dans la bouche');
  ok(/brûle/.test(tout) && /adulte/.test(tout), age + ' ans : pas de mise en garde sur le chaud, avec un adulte');
});

// les six étapes : chaque expérience à une seule place, et aucune n'est perdue
var places = {}; window.MARCHES_MATIERE.forEach(function (l, m) { ok(l.length >= 5 && l.length <= 9, 'étape ' + m + ' : ' + l.length + ' expériences'); l.forEach(function (x) { ok(!places[x.id], x.id + ' est dans deux étapes'); places[x.id] = 1; ok(m < 2 === (x.serie === 4), x.id + ' : images et voix sans phrase à lire pour les deux premières étapes, et pour elles seules'); }); });
['4', '7', '9'].forEach(function (a) { EXP[a].forEach(function (x) { ok(places[x.id], x.id + ' n’est dans aucune étape'); }); });

// la troisième série : chaque réponse est recalculée ici, sans regarder les simulations
function fr(x) { return String(Math.round(x * 100) / 100).replace('.', ','); }
var BLOC = { flotte: 1, coule: 1 }, LIQ = { huile: 92, eau: 100, miel: 140 };
var CALCUL = {
  volume: function (o) { return o.but === 'niveau' ? fr(50 + o.v) : o.but === 'autant' ? 'autant' : fr(o.m / o.v); },
  calcule: function (o) { return o.cube.m / o.cube.v < 1 ? 'flotte' : 'coule'; },
  liquides: function (o) { return o.cube.m / o.cube.v < (o.liq || 1) ? 'flotte' : 'coule'; },
  tiede: function (o) { return fr((o.a[0] * o.a[1] + o.b[0] * o.b[1]) / (o.a[0] + o.b[0])); },
  satur: function (o) { return o.but === 'masse' ? fr(o.eau + 12 * o.n) : o.but === 'limite' ? 'non' : fr(Math.floor(o.eau * 36 / 100 / 12)); },
  pression: function (o) { return fr(60 / o.v); },
  tri: function (o) { return o.dans.length === 3 ? null : o.dans.indexOf('fer') >= 0 ? 'aimant' : 'filtre'; },
  bobine: function (o) { return o.ferme ? 'tombent' : o.inverse ? 'oui' : o.tours > 100 ? 'plus' : 'autant'; },
  tour: function (o) { if (!o.cube) return 'miel'; var m = o.cube.m; return m < LIQ.huile ? 'dessus' : m < LIQ.eau ? 'haut' : m < LIQ.miel ? 'bas' : 'fond'; }
};
EXP['9'].forEach(function (x) {
  x.essais.forEach(function (e, i) { (e.ou || [e]).forEach(function (y) {
    var nom = 'série 9, ' + x.id + ' essai ' + (i + 1), o = y.o;
    if (x.id === 'enquete') { // une seule paire doit répondre à la question, et les temps annoncés sont les bons
      var P = [], duree = function (c) { return 120 / (c.t > 40 ? 2 : 1) / (c.r ? 4 : 1); };
      for (var a = 0; a < 4; a++) for (var b = a + 1; b < 4; b++) { var d = ['t', 'r', 'g'].filter(function (k) { return o.v[a][k] !== o.v[b][k]; }); if (d.length === 1 && d[0] === o.but) P.push([a, b]); }
      ok(P.length === 1, nom + ' : ' + P.length + ' paires possibles');
      if (P.length) P[0].forEach(function (k) { ok(plat(y.pourquoi).indexOf(duree(o.v[k]) + ' s') >= 0, nom + ' : ' + duree(o.v[k]) + ' s n’est pas dans l’explication'); });
      return;
    }
    var r = CALCUL[x.id](o); if (r === null) { ok(!y.choix, nom + ' : un défi n’a pas de choix'); return; }
    ok(y.choix.filter(function (c) { return c[0] === r; }).length === 1, nom + ' : la bonne réponse (' + r + ') n’est pas proposée');
    ok(new Set(y.choix.map(function (c) { return c[1]; })).size === y.choix.length, nom + ' : deux choix identiques');
    if (o.r) ok(o.r === r, nom + ' : la simulation dit ' + o.r + ', le calcul ' + r);
    if (BLOC[r]) ok(plat(y.pourquoi).split(/[.!:,]/)[0].indexOf(r) >= 0, nom + ' : ' + r + ', mais l’explication dit autre chose');
    if (/^[0-9]/.test(r)) ok(plat(y.pourquoi).indexOf(r) >= 0, nom + ' : ' + r + ' n’est pas dans l’explication');
    if (o.cube && x.id !== 'tour') ok(plat(y.q).indexOf(o.cube.m + ' g') >= 0, nom + ' : la masse n’est pas dans la question');
  }); });
});
console.log(soucis ? soucis + ' souci(s) sur ' + nb + ' contrôles.' : 'Les textes des expériences sont en ordre (' + nb + ' contrôles).');
process.exit(soucis ? 1 : 0);
