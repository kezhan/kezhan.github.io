#!/usr/bin/env node
// node jeu-3d-abeilles/verifier.js : contrôle les missions sans navigateur : fleurs, bêtes et rôles demandés présents, une seule bonne réponse par question,
// une explication pour chaque erreur, textes. Puis « Les grandes enquêtes » (grands.js) : chaque enquête est tirée au sort des centaines de fois, et toutes
// les réponses sont refaites ici depuis la scène, sans reprendre les formules du jeu. Code de sortie 1 au moindre échec.
'use strict';
var fs = require('fs'), path = require('path'), faits = 0, rates = 0;
function ok(v, quoi) { faits++; if (!v) { rates++; console.log('  ✗ ' + quoi); } return v; }
function texte(t, quoi) { ok(typeof t === 'string' && t.trim().length > 1 && !/undefined|NaN|\[object|<[a-z]/.test(t), quoi + ' : texte vide ou abîmé « ' + t + ' »'); }
var NB = { un: 1, une: 1, deux: 2, trois: 3, quatre: 4, cinq: 5, six: 6 };
// ------------------------------------------------------------------ les grandes enquêtes : tout refaire depuis la scène
var egal = function (a, b) { return Math.abs(a - b) < 1e-6; }, mod = function (a) { return ((a % 360) + 360) % 360; }, num = function (t) { return +String(t).replace(/\u00a0/g, '').replace(',', '.').replace('−', '-').replace(/[^\d.-]/g, ''); };
var nombres = function (t) { return (t.replace(/(\d)\u00a0(?=\d{3})/g, '$1').replace(/(\d),(\d)/g, '$1.$2').match(/\d+(\.\d+)?/g) || []).map(Number); };
/** La somme des angles d'une forme, en la coupant vraiment en triangles depuis un coin ; un coin = cette somme partagée. */
var coinDe = function (n) { var s = 0; for (var i = 2; i < n; i++) s += 180; return s / n; };
var VOISINES = [[1, 0], [-1, 0], [0, 1], [0, -1], [1, -1], [-1, 1]], voisines = function (c) { return VOISINES.map(function (d) { return (c[0] + d[0]) + ',' + (c[1] + d[1]); }); };
/** Les anneaux, trouvés en s'élargissant d'une alvéole à ses voisines : aucune formule. */
function cernes(n) { var vus = { '0,0': 0 }, l = ['0,0'], r = [1]; for (var k = 1; k <= n; k++) { var s = []; l.forEach(function (c) { voisines(c.split(',').map(Number)).forEach(function (v) { if (!(v in vus)) { vus[v] = k; s.push(v); } }); }); l = s; r.push(s.length); } return { vus: vus, r: r }; }
function tours(nid, fl) {      // tous les ordres, un par un : le plus court, et combien il y en a
  var d = function (a, b) { return Math.round(5 * Math.hypot(a[0] - b[0], a[1] - b[1])); }, min = 1e9, combien = 0, l = fl.map(function (f) { return [f.u, f.v]; });
  (function va(a, reste, s) { if (!reste.length) { combien++; min = Math.min(min, s + d(a, nid)); return; } reste.forEach(function (p, i) { va(p, reste.slice(0, i).concat(reste.slice(i + 1)), s + d(a, p)); }); })(nid, l, 0);
  return { min: min, combien: combien, d: d };
}
var jour = function (txt) { var a = txt.split(' '); return Date.UTC(2026, a[1] === 'juin' ? 5 : 4, +a[0]); }, plus = function (t, j) { return new Date(t + j * 864e5); };
var REFAIT = {
  six: function (q, s) { var f = s.formes; if (q.d.k === 'angle') { ok(egal(f.k * coinDe(f.n), 360), 'six : les formes ne font pas le tour'); return coinDe(f.n); } if (q.d.k === 'trou') return 360 - f.k * coinDe(f.n); var t = function (n) { return n * s.cotes[n]; }; if (q.d.k === 'tour') { s.egales.forEach(function (n) { var c = s.cotes[n], a = n * c * c / (4 * Math.tan(Math.PI / n)); ok(Math.abs(a / (s.cotes[4] * s.cotes[4]) - 1) < .01, 'six : les trois pièces n’ont pas la même surface'); }); return t(6); } return Math.round((t(q.d.f) - t(6)) * 10) / 10; },
  anneaux: function (q) { var k = q.d.k, C = cernes(16), som = function (n) { return C.r.slice(0, n + 1).reduce(function (a, b) { return a + b; }); }; if (k === 'rang') return C.r[q.d.r]; if (k === 'total') return som(q.d.r); for (var i = 1; i < 17; i++) if ((k === 'lequel' ? C.r[i] : som(i)) === q.donne) return i; },
  miel: function (q, s, av) { var v = q.d.v, p = s.parts, S = p.sucre * v, T = (p.sucre + p.eau) * v; ok(p.sucre / (p.sucre + p.eau) >= .2 && p.sucre / (p.sucre + p.eau) <= .6, 'miel : un nectar a entre 20 et 60 % de sucre'); if (q.d.k === 'sucre') return S; var M = S; while (S / M > .8 + 1e-9) M += .25; return q.d.k === 'miel' ? M : T - M; },
  boussole: function (q, s) { if (q.d.k === 'lire') return Math.abs(s.danses[0].a); var a = mod(s.massifs[0].a - s.soleil); return Math.min(a, 360 - a); },
  distance: function (q, s) { if (q.d.k === 'moyenne') { var l = q.lignes.map(function (x) { return num(x[1]); }); if (q.d.n > 2) { l.pop(); l.shift(); } return Math.round(l.reduce(function (a, b) { return a + b; }) / l.length * 1000) / 1000; } if (q.d.k === 'metres') return Math.round(s.danses[0].T * 1000); var t = 0, d = num(q.dit.match(/à ([\d\u00a0]+) mètres\./)[1]); while (t * 7 < d) t++; ok(t * 7 === d, 'distance : la durée ne tombe pas juste'); return q.d.n > 3 ? 2 * t : t; },
  bourdon: function (q, s) { var R = tours(s.nid, s.fleurs); if (q.d.k === 'ordres') return q.d.n === 4 ? R.combien / 2 : R.combien; if (q.d.k === 'detour') { var a = s.nid, t = 0; s.chemin.concat([s.nid]).forEach(function (p) { t += R.d(a, p); a = p; }); return t - R.min; } return q.d.avant - q.d.avant * 80 / 100; },
  couleurs: function (q, s) { var l = s.cartes.abeilles, n = l.reduce(function (a, b) { return a + b; }), b = l[s.cartes.bleu]; ok(l.every(function (x, i) { return i === s.cartes.bleu || x < 4; }), 'couleurs : trop d’abeilles sur un gris'); return q.d.k === 'hasard' ? n / l.length : q.d.k === 'bleu' ? b : b / n * 100; },
  calendrier: function (q, s) { var k = q.d.k, t = s.marques && s.marques[0] && s.marques[0].t; if (k === 'sortie') return plus(jour(t), 21).getUTCDate(); if (k === 'ponte') { var d = plus(jour(t), -21); ok(d.getUTCMonth() === 4, 'calendrier : ponte hors du mois de mai'); return d.getUTCDate(); } if (k === 'ecart') return 24 - 16; return plus(jour(q.d.r + ' juin'), -24).getUTCDate(); },
  famille: function (q, s) { var l = ['M'], R = [l]; for (var i = 0; i < 16; i++) { var p = []; l.forEach(function (x) { p.push('F'); if (x === 'F') p.push('M'); }); R.push(l = p); } s.arbre.forEach(function (x, i) { ok(x.join() === R[i].join(), 'famille : la rangée ' + i + ' est fausse'); }); return q.d.k === 'suivante' ? R[s.arbre.length].length : q.d.k === 'loin' ? R[q.d.r].length : R[q.d.m].filter(function (x) { return x === 'M'; }).length; },
  chaleur: function (q, s) { var l = s.marques.map(function (m) { return num(m.t); }); if (q.d.k === 'ecart') return Math.round((l[0] - q.d.dehors) * 10) / 10; if (q.d.k === 'moyenne') return Math.round(l.reduce(function (a, b) { return a + b; }) / l.length * 10) / 10; l.sort(function (a, b) { return a - b; }); return Math.round((l[l.length - 1] - l[0]) * 10) / 10; }
};
var GESTE = {
  cases: function (q, ou, id) {
    ok(q.bons.length > 0, ou + ' : rien à toucher');
    if (id === 'anneaux') { var C = cernes(3); ok(Object.keys(C.vus).filter(function (c) { return C.vus[c] === q.d.a; }).sort().join(' ') === q.bons.map(String).sort().join(' '), ou + ' : l’anneau est faux'); q.bons.forEach(function (c) { ok(!q.scene.pose[c], ou + ' : alvéole déjà pleine'); }); }
    if (id === 'calendrier') { var j = q.d.age, e = j < 3 ? 'oeuf' : j < 9 ? 'larve' : 'couvain', p = q.scene.pose; ok(j !== 3 && j !== 9 && j !== 10 && j !== 21, ou + ' : un jour où les sources hésitent'); ok(Object.keys(p).filter(function (c) { return p[c] === e; }).sort().join(' ') === q.bons.map(String).sort().join(' '), ou + ' : les alvéoles à toucher'); var d = nombres(q.dit); ok(d[0] - d[1] === j, ou + ' : les dates'); }
    if (id === 'famille') { var h = q.scene.arbre[q.scene.arbre.length - 1], f = []; h.forEach(function (x, i) { if (x === 'F') f.push([q.scene.arbre.length - 1, i]); }); ok(String(f) === String(q.bons), ou + ' : les femelles'); }
  },
  gouttes: function (q, ou) { var s = q.scene.parts; ok(s.sucre / (s.sucre + q.bon) === .8 && q.bon < s.eau && Number.isInteger(q.bon), ou + ' : 4 parts sur 5'); var t = s.sucre / (s.sucre + s.eau); ok(t >= .2 && t <= .6, ou + ' : un nectar a entre 20 et 60 % de sucre'); },
  boussole: function (q, ou) { ok(mod(q.scene.soleil + q.danse) === q.bon && q.bon % q.pas === 0, ou + ' : le cap'); var m = q.scene.massifs.map(function (x) { return x.a; }); ok(m.filter(function (a) { return a === q.bon; }).length === 1, ou + ' : un seul massif au bon endroit'); ok(m.length >= 3, ou + ' : trop peu de massifs'); ok(!/\d/.test(q.dit), ou + ' : la question dit l’angle'); },
  danseuse: function (q, ou) { ok(Math.abs(q.scene.danses[0].T - q.scene.danses[1].T) >= 1.4, ou + ' : les deux danses se ressemblent trop'); },
  chrono: function (q, ou) { ok(q.scene.danses[0].T === q.bon && q.marge <= .6, ou + ' : la durée'); },
  tournee: function (q, ou) { var R = tours(q.scene.nid, q.scene.fleurs); ok(R.min === q.bon, ou + ' : ' + q.bon + ' annoncé, ' + R.min + ' trouvé'); },
  chaleur: function (q, ou) { var c = q.scene.chaud, d = Math.max(Math.abs(c.foyer[0]), Math.abs(c.foyer[1]), Math.abs(c.foyer[0] + c.foyer[1])); ok(c.haut - c.pente * d < 33 && d >= 2, ou + ' : le milieu est déjà dans le couvain'); ok(c.haut >= 33 && c.haut <= 36, ou + ' : la chaleur des petits'); }
};
async function grandes() {
  var G = await import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, 'grands.js')).toString('base64')), TIRAGES = 120; ok(G.ENQUETES.length === 10, 'dix enquêtes'); ok(G.FAMILLES.every(function (f, i) { return G.ENQUETES.some(function (e) { return e.famille === i; }); }), 'une famille vide');
  G.ENQUETES.forEach(function (E) {
    ['titre', 'question', 'retenir', 'vrai'].forEach(function (k) { texte(E[k], E.id + '.' + k); });
    for (var n = 1; n < 5; n++) {
      var bons = {};
      for (var x = 0; x < (E.id === 'bourdon' && n === 4 ? 15 : TIRAGES); x++) {
        var T = E.tours(n, Math.random); ok(T.length >= 3 && T.length <= 5, E.id + ' niveau ' + n + ' : ' + T.length + ' tours');
        T.forEach(function (q, i) {
          var ou = E.id + ' niveau ' + n + ' tour ' + (i + 1); texte(q.dit, ou); texte(q.fait, ou); ok(q.scene && (q.scene.lieu === 'rayon' || q.scene.lieu === 'pre') && q.scene.w > 0 && q.scene.h > 0, ou + ' : pas de scène');
          if (q.t === 'calcul') {
            var r = REFAIT[E.id](q, q.scene); ok(r !== undefined && egal(r, q.bon), ou + ' : ' + q.bon + ' annoncé, ' + r + ' recalculé'); ok(q.bon > 0 && q.bon < 1e5 && String(q.bon).length < 7 && (q.virgule || Number.isInteger(q.bon)), ou + ' : réponse impossible à taper (' + q.bon + ')');
            texte(q.aide, ou); ok(!(q.bon in q.pieges), ou + ' : la bonne réponse est un piège'); for (var p in q.pieges) texte(q.pieges[p], ou + ' piège ' + p); q.lignes.forEach(function (l) { texte(l[0], ou); ok(l[1] && !/undefined|NaN/.test(l[1]), ou + ' : ' + l[1]); });
            ok(nombres(q.fait).some(function (v) { return egal(v, q.bon); }), ou + ' : l’explication ne dit pas ' + q.bon + ' « ' + q.fait + ' »'); bons[i + ':' + q.bon] = 1;
          } else if (q.t === 'choix') { ok(q.rep.length >= 3 && new Set(q.rep.map(function (x) { return x[0]; })).size === q.rep.length, ou + ' : réponses en double'); ok(q.rep.filter(function (x) { return x[1] === ''; }).length === 1, ou + ' : une seule bonne réponse'); q.rep.forEach(function (x) { if (x[1]) texte(x[1], ou); ok(x[2] && x[2].lieu, ou + ' : une réponse ne montre rien'); }); if (q.d.k === 'pave') q.rep.forEach(function (x) { ok((360 / coinDe(x[2].formes.n) % 1 === 0) === !x[1], ou + ' : ' + x[0]); }); }
          else { ok(GESTE[q.t], ou + ' : sorte inconnue ' + q.t); texte(q.aide, ou); GESTE[q.t](q, ou, E.id); }
        });
      }
      ok(Object.keys(bons).length >= 5, E.id + ' niveau ' + n + ' : toujours les mêmes réponses');
    }
  });
}
(async function () {
  var D = await import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, 'donnees.js')).toString('base64')), jeu = fs.readFileSync(path.join(__dirname, 'jeu.js'), 'utf8'), monde = fs.readFileSync(path.join(__dirname, 'monde.js'), 'utf8');
  var portraits = eval(jeu.match(/monde\.portraits\((\[[^\]]+\])\)/)[1]), sortes = ['butiner', 'ruche', 'betes', 'polliniser', 'planter', 'proteger', 'roles', 'remplir', 'nourrir', 'cotes', 'cycle', 'miel', 'danse'], ids = Object.keys(D.BETES), roles = Object.keys(D.ROLES), trous = 6;
  Object.keys(D.FLEURS).forEach(function (f) { ['nom', 'de', 'autre', 'un', 'le', 'couleur'].forEach(function (k) { texte(D.FLEURS[f][k], f + '.' + k); }); ok(monde.indexOf(f) > 0, f + ' ne pousse pas dans le pré'); });
  ids.forEach(function (b) { var d = D.BETES[b]; texte(d.nom, b); texte(d.le, b); texte(d.mot, b); ok(d.insecte === (d.pattes === 6), b + ' : un insecte a six pattes'); ok(/n’est pas un insecte/.test(d.mot) === !d.insecte, b + ' : le mot dit le contraire'); ok(monde.indexOf(b) > 0, b + ' n’est pas dans le pré'); });
  function question(q, ou) { texte(q.question, ou); texte(q.bravo, ou); ok(q.choix.filter(function (c) { return c.ok; }).length === 1, ou + ' : il faut une bonne réponse et une seule'); ok(q.choix.length > 1 && new Set(q.choix.map(function (c) { return c.t; })).size === q.choix.length, ou + ' : réponses en double'); q.choix.forEach(function (c) { texte(c.t, ou); if (!c.ok) texte(c.aide, ou + ', explication'); }); }
  [4, 7].forEach(function (age) {
    var L = D.MISSIONS[age]; ok(L.length === 9, age + ' ans : neuf alvéoles'); ok(new Set(L.map(function (m) { return m.id; })).size === L.length, age + ' ans : identifiants en double');
    L.forEach(function (m, i) {
      var ou = age + ' ans, mission ' + (i + 1) + ' (' + m.id + ')'; ['titre', 'texte', 'aide', 'fait'].forEach(function (k) { texte(m[k], ou + '.' + k); }); texte(m.dit || m.demandes && m.demandes[0].dit, ou + ', voix'); ok(sortes.indexOf(m.type) >= 0, ou + ' : sorte inconnue'); ok(portraits.indexOf(m.image) >= 0, ou + ' : image absente, ' + m.image); ok(['pre', 'ruche'].indexOf(m.lieu) >= 0, ou + ' : lieu');
      if (m.lieu === 'pre') ok(jeu.indexOf("'" + age + ':' + m.id + "'") > 0, ou + ' : pas de point de départ dans le pré');
      if (m.n > 1) { var dits = ((m.texte + ' ' + (m.texteSemer || '')).match(/\d+|\b(deux|trois|quatre|cinq|six)\b/gi) || []).map(function (x) { return +x || NB[x.toLowerCase()]; }); ok(dits.indexOf(m.n) >= 0 || /Trois fois/.test(m.texte) && m.n === 3, ou + ' : « ' + m.texte + ' » n’annonce pas ' + m.n); }
      if (m.especes) { m.especes.forEach(function (f) { ok(D.FLEURS[f], ou + ' : fleur inconnue'); if (!m.pollen) ok(D.FLEURS[f].nectar, ou + ' : ' + f + ' n’a pas de nectar'); }); if (age === 4) ok(m.especes.length === 1 && Object.keys(D.FLEURS).filter(function (f) { return D.FLEURS[f].couleur === D.FLEURS[m.especes[0]].couleur; }).length === 1 && m.texte.indexOf(D.FLEURS[m.especes[0]].couleur) > 0 || m.n > 1 && m.texte.indexOf(D.FLEURS[m.especes[0]].couleur + 's') > 0, ou + ' : la couleur demandée'); }
      if (m.type === 'betes') { if (m.bons) ok(ids.filter(function (b) { return D.BETES[b].insecte; }).sort().join() === m.bons.slice().sort().join(), ou + ' : les insectes à trouver'); else m.demandes.forEach(function (d) { ok(D.BETES[d.id], ou); texte(d.texte, ou); texte(d.dit, ou); ok(d.texte.indexOf(D.BETES[d.id].le) > 0, ou + ' : la consigne ne nomme pas ' + d.id); }); }
      if (m.type === 'roles') m.demandes.forEach(function (d) { ok(roles.indexOf(d.role) >= 0, ou); texte(d.texte, ou); texte(d.dit, ou); roles.forEach(function (r) { if (r !== d.role) texte(m.autre[r], ou + ', erreur ' + r); }); });
      if (m.type === 'planter' || m.type === 'proteger') ok(m.n <= trous, ou + ' : plus de fleurs à semer que de trous'); if (m.type === 'cycle') { ok(m.etapes.map(function (e) { return e.etat; }).join() === 'oeuf,larve,nymphe,naissance', ou + ' : l’ordre'); m.etapes.forEach(function (e) { texte(e.nom, ou); texte(e.bravo, ou); }); }
      if (m.type === 'danse') { var v = { 0: /haut/, 90: /droite/, 180: /bas/, 270: /gauche/ }; m.manches.forEach(function (x) { ok(v[x.angle] && v[x.angle].test(x.bravo), ou + ' : direction ' + x.angle); }); }
      if (m.quiz) question(m.quiz, ou); (m.questions || []).forEach(function (q, k) { question(q, ou + ', question ' + (k + 1)); }); if (['polliniser', 'cotes', 'miel'].indexOf(m.type) >= 0) ok(m.quiz, ou + ' : pas de question'); if (m.type === 'miel') texte(m.texteFermer, ou); if (m.retour) texte(m.texteRetour, ou);
    });
  });
  await grandes();
  console.log(faits + ' contrôles, ' + (rates ? rates + ' ÉCHEC(S)' : 'tout est bon')); process.exit(rates ? 1 : 0);
})();
