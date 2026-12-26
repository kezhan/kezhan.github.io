#!/usr/bin/env node
// node verifier.js — relit toutes les données des olympiades des animaux, sans navigateur.
// Contrôle que chaque épreuve est complète, que chaque manche (tirée 300 fois au hasard) a bien une solution juste et une seule,
// que les calculs (temps, mesures, médailles) sont exacts, que les relais n'ont qu'un ordre possible, que les dessins existent,
// que les épreuves d'adresse sont faisables, et que les textes sont propres (longueur, typographie, pas d'émoji).
// Code de sortie 1 au moindre défaut.
'use strict';
global.window = {};
var M = require('./donnees.js'); require('./grands.js');
var D = require('./dessins.js'), G = D.G;

var defauts = [], faits = 0;
function ok(vrai, quoi) { faits++; if (!vrai) { if (defauts.indexOf(quoi) < 0) defauts.push(quoi); } return vrai; }
function dessin(nom, ou) { ok(!!D.ANIMAUX[nom] || (typeof G[nom] === 'string' && G[nom].length > 20), ou + ' : dessin « ' + nom + ' » absent'); }

/* ───────── les textes ───────── */
var LONG = { txt: 100, savoir: 110, aide: 110, retenir: 105, nom: 26, mot: 36, indice: 50 };
function texte(s, sorte, ou, max) {
  max = max || LONG[sorte] || 80;
  ok(typeof s === 'string' && s.trim() === s && s.length > 0, ou + ' : texte « ' + sorte + ' » vide ou mal bordé');
  if (typeof s !== 'string') return;
  ok(s.length <= max, ou + ' : « ' + sorte + ' » trop long (' + s.length + ' > ' + max + ') : ' + s);
  ok(!/'/.test(s), ou + ' : apostrophe droite : ' + s);
  ok(!/ [?!:;»]/.test(s) && !/« /.test(s), ou + ' : espace sécable avant un signe double : ' + s);
  ok(!/  /.test(s), ou + ' : double espace : ' + s);
  ok(!/\.\.\./.test(s), ou + ' : trois points au lieu de … : ' + s);
  ok(!/[\u{1F000}-\u{1FFFF}\u{2600}-\u{27BF}\u{FE0F}]/u.test(s), ou + ' : émoji : ' + s);
  ok(!/undefined|NaN|null/.test(s), ou + ' : valeur manquante : ' + s);
  if (/^(txt|savoir|aide)$/.test(sorte)) ok(/[.!?…»]$/.test(s), ou + ' : « ' + sorte + ' » sans ponctuation finale : ' + s);
  if (sorte !== 'retenir') ok(/^[A-ZÀÂÇÉÈÊÎÔŒ«0-9]/.test(s), ou + ' : « ' + sorte + ' » sans majuscule : ' + s);
}

/* ───────── les dessins : des balises bien fermées, des valeurs partout ───────── */
function propre(s, ou) {
  ok((s.match(/<g[ >]/g) || []).length === (s.match(/<\/g>/g) || []).length, ou + ' : groupes mal fermés');
  ok(!/NaN|undefined/.test(s), ou + ' : valeur manquante');
  ok((s.match(/"/g) || []).length % 2 === 0, ou + ' : guillemets impairs');
}
Object.keys(G).forEach(function (k) { propre(G[k], 'dessin ' + k); });
Object.keys(D.ANIMAUX).forEach(function (a) {
  ['', 'joie', 'oups'].forEach(function (h) { propre(D.tete(a, h), 'tête ' + a + ' ' + h); });
  propre(D.athlete(a, { temoin: true }), 'athlète ' + a);
  ok(M.ANIMAUX[a] === D.ANIMAUX[a].nom, 'animal ' + a + ' : même nom dans les données et les dessins');
});
propre(D.bondi('joie'), 'Bondi');
Object.keys(D.CHEMINS).forEach(function (sc) { Object.keys(D.CHEMINS[sc]).forEach(function (k) { propre(D.parcours(sc), 'parcours ' + sc); propre(D.parcours(sc, k), 'parcours ' + sc + ' ' + k); ok(!!M.OU[k], 'parcours ' + sc + ' : le chemin « ' + k + ' » a un nom'); }); });
Object.keys(M.MOTS).forEach(function (k) { dessin(k, 'mot ' + k); texte(M.MOTS[k], 'mot', 'mot ' + k); });
Object.keys(M.GESTES).forEach(function (k) { dessin(k, 'geste ' + k); texte(M.GESTES[k], 'mot', 'geste ' + k); });
ok(Object.keys(M.GESTES).length === 4, 'quatre gestes pour l’échauffement');
// les anneaux du jeu : cinq, et pas disposés comme l'emblème officiel (trois en haut, deux en bas)
ok((G.anneaux.match(/<circle/g) || []).length === 10, 'les anneaux du jeu sont cinq (dessinés deux fois : le contour et la couleur)');
ok(!/#0085c7|#f4c300|#009f3d|#df0024/i.test(G.anneaux), 'les anneaux du jeu n’utilisent pas les couleurs officielles');

/* ───────── les manches, une par une ───────── */
var SORTES = ['choix', 'tri', 'ordre', 'suite', 'pouls', 'moment', 'lancer', 'sprint', 'depart', 'chrono', 'parcours', 'lacets'];
var ADRESSE = ['moment', 'lancer', 'sprint', 'depart', 'chrono', 'parcours', 'lacets'];
function nombre(s) { return parseFloat(String(s).replace(',', '.').replace(/\u00a0/g, ' ')); }
function permutations(t) { if (t.length < 2) return [t]; var r = []; t.forEach(function (x, i) { permutations(t.slice(0, i).concat(t.slice(i + 1))).forEach(function (p) { r.push([x].concat(p)); }); }); return r; }

/* la série difficile : chaque réponse est refaite ici, à partir de ce qui est écrit à l'écran */
var vusGrand = {};
function minutes(s) { var m = /^(\d+)\u00a0h\u00a0(\d\d)$/.exec(s); if (m) { ok(+m[2] < 60, 'heure impossible ' + s); return m[1] * 60 + +m[2]; } m = /^(\d+)\u00a0min$/.exec(s); return m ? +m[1] : NaN; }
function lu(s) { return +String(s).replace(/(\d)\u00a0(?=\d{3})/g, '$1').replace(',', '.').replace(/\u00a0?[a-z%]+$/i, ''); }
function grand(d, ou) {
  var t = d.txt, bon = d.rep && d.rep.filter(function (r) { return r.ok; })[0].mot, n = (t.replace(/(\d)\u00a0(?=\d{3})/g, '$1').match(/\d+/g) || []).map(Number), g = d.grille && d.grille.lignes, l = g && g[0].slice(2), v = d.vue && d.vue.val, j, k;
  function som(x) { return x.reduce(function (a, b) { return a + b; }, 0); }
  function max(x) { return Math.max.apply(null, x); }
  function gagnant(notes, noms) { j = max(notes); ok(notes.filter(function (x) { return Math.abs(x - j) < 1e-9; }).length === 1, ou + ' : égalité'); ok(noms[notes.indexOf(j)] === bon, ou + ' : gagnant ' + bon); }
  function egal(x, y) { ok(Math.abs(x - y) < 1e-6, ou + ' : ' + t + ' → ' + bon + ' au lieu de ' + y); }
  if (d.rep) d.rep.forEach(function (r) { ok(!/^0|^-|−/.test(r.mot) || /^0,/.test(r.mot), ou + ' : réponse impossible ' + r.mot); });
  if (g) g.forEach(function (x) { dessin(x[0], ou); ok(x.length === d.grille.tetes.length + 2, ou + ' : grille complète'); });
  var noms = g && g.map(function (x) { return x[1]; }), nbr = g && g.map(function (x) { return x.slice(2).map(lu); });
  if (d.t === 'ordre') {
    var val = d.bon.map(function (id) { return d.cartes.filter(function (c) { return c.id === id; })[0].val; }), cle = val.map(function (s) { var m; if (d.champ) { m = /^(\d+)\u00a0pts \(([+−]?)(\d+)\)$/.exec(s); return m ? -(m[1] * 100 + (m[2] === '−' ? -1 : 1) * m[3]) : NaN; } return d.duree ? minutes(s) : nombre(s); });
    ok(cle.every(function (x, i) { return x === x && (!i || x > cle[i - 1]); }), ou + ' : classement ' + val.join(' / ')); if (d.champ) ok(val.some(function (s, i) { return i && parseInt(s, 10) === parseInt(val[i - 1], 10); }), ou + ' : une égalité de points'); k = 'ordre';
  } else if (/Qui a gagné la course/.test(t)) { k = 'min'; j = v.map(nombre); ok(M.ANIMAUX[d.vue.qui[j.indexOf(Math.min.apply(null, j))]] === bon, ou + ' : plus petit temps'); }
  else if (/temps sépare/.test(t)) { k = 'écart'; egal(nombre(bon), nombre(v[1]) - nombre(v[0])); } else if (/avait le record/.test(t)) { k = 'record'; egal(nombre(bon), nombre(v[0]) - nombre(v[1])); }
  else if (/longueur moyenne/.test(t)) { k = 'moyenne'; egal(lu(bon), som(nbr[0]) / 3); } else if (/meilleure moyenne/.test(t)) { k = 'meilleure'; gagnant(nbr.map(som), noms); ok(som(nbr[noms.indexOf(bon)]) % 3 === 0, ou + ' : moyenne entière'); }
  else if (/dernière note/.test(t)) { k = 'manque'; egal((som(l.slice(0, 3).map(Number)) + +bon) / 4, n[0]); ok(+bon <= 10, ou + ' : note sur 10'); } else if (/meilleur lancer/.test(t)) { k = 'étendue'; egal(lu(bon), 100 * (max(nbr[0]) - Math.min.apply(null, nbr[0]))); }
  else if (d.vue && d.vue.s === 'barres') { var par = {}; d.vue.noms.forEach(function (x, i) { par[x] = v[i]; }); v.forEach(function (x) { ok(x > 0 && x <= 5 * d.vue.pas && x % (d.vue.pas / 2) === 0, ou + ' : barre lisible'); }); var c = d.vue.noms.filter(function (x) { return t.indexOf(x) > 0; }).sort(function (a, b) { return t.indexOf(a) - t.indexOf(b); }); k = 'barres' + c.length; egal(+bon, !c.length ? som(v) / 4 : c.length === 1 ? par[c[0]] : par[c[0]] - par[c[1]]); }
  else if (d.vue && d.vue.s === 'courbe') { var y = d.vue.y; ok(y.length === 7 && y.every(function (x) { return x >= 60 && x <= 240; }) && y.filter(function (x) { return x === max(y); }).length === 1, ou + ' : courbe'); if (/le plus vite/.test(t)) { k = 'sommet'; egal(+bon.slice(7), y.indexOf(max(y))); } else { k = 'montée'; egal(+bon, y[n[1]] - y[n[0]]); } }
  else if (/Combien de points pour/.test(t)) { k = 'points'; egal(+bon, 3 * l[0] + +l[1]); } else if (/Qui est en tête/.test(t)) { k = 'tête'; gagnant(nbr.map(function (x) { return 3 * x[0] + x[1]; }), noms); ok(nbr.every(function (x) { return som(x) === 8; }), ou + ' : autant de matchs'); }
  else if (/se rencontrent/.test(t)) { k = 'matchs'; for (j = 0, c = 0; j < n[0]; j++) c += j; egal(+bon, c); } else if (/Combien de nuls/.test(t)) { k = 'nuls'; egal(n[1] * 3 + +bon, n[0]); }
  else if (/tour de piste/.test(t)) { k = 'tours'; egal(lu(bon) * 400, n[1]); } else if (/Combien de mètres par seconde/.test(t)) { k = 'm/s'; egal(lu(bon) * n[1], n[0]); } else if (/kilomètres fait-on/.test(t)) { k = 'km/h'; egal(lu(bon) * 1000, n[0] * 3600); }
  else if (/Combien de temps faut-il/.test(t)) { k = 'temps'; egal(lu(bon) * n[1], n[0]); } else if (/court le plus vite/.test(t)) { k = 'compare'; gagnant(nbr.map(function (x) { return x[0] / x[1]; }), noms); }
  else if (/À quelle heure arrive/.test(t) || /finit à/.test(t)) { var h = t.match(/\d+\u00a0h\u00a0\d\d/g).map(minutes); k = /arrive/.test(t) ? 'arrivée' : 'durée'; egal(minutes(bon), /arrive/.test(t) ? h[0] + h[1] : h[1] - h[0]); } else if (/en heures et minutes/.test(t)) { k = 'conversion'; egal(minutes(bon), n[0]); }
  else if (/temps de repos/.test(t)) { k = 'repos'; j = /natation/.test(t) ? 0 : 1; egal(minutes(bon), minutes(g[j + 1][2]) - minutes(g[j][3])); }
  else if (/pourcentage de réussite/.test(t)) { k = 'pourcentage'; egal(lu(bon) * n[1], n[0] * 100); } else if (/meilleur pourcentage/.test(t)) { k = 'taux'; gagnant(nbr.map(function (x) { return x[0] / x[1]; }), noms); } else if (/de ses \d+ lancers/.test(t)) { k = 'part'; egal(+bon * 100, n[0] * n[1]); }
  else if (/Quelle fraction/.test(t)) { k = 'fraction'; d.rep.forEach(function (r) { var f = r.mot.split('/'); ok((Math.abs(f[0] / f[1] - n[0] / n[1]) < 1e-9) === !!r.ok, ou + ' : fraction ' + r.mot); }); } else ok(false, ou + ' : question non contrôlée : ' + t);
  vusGrand[k] = 1;
}

function manche(d, age, ou) {
  ok(SORTES.indexOf(d.t) >= 0, ou + ' : sorte inconnue « ' + d.t + ' »');
  texte(d.txt, 'txt', ou); texte(d.savoir, 'savoir', ou);
  if (d.aide) texte(d.aide, 'aide', ou);
  if (d.vue) { ok(typeof D.VUES[d.vue.s] === 'function', ou + ' : vue « ' + d.vue.s + ' » inconnue'); if (D.VUES[d.vue.s]) propre(D.vue(d.vue), ou + ' vue ' + d.vue.s); }
  if (d.img) dessin(d.img, ou);

  if (age === 9 && (d.t === 'choix' || d.t === 'ordre')) grand(d, ou);
  if (d.t === 'choix') {
    var bons = d.rep.filter(function (r) { return r.ok; });
    ok(bons.length === 1, ou + ' : une bonne réponse, et une seule (' + bons.length + ')');
    ok(d.rep.length >= 2 && d.rep.length <= 4, ou + ' : deux à quatre réponses');
    ok(d.rep.map(function (r) { return r.mot; }).filter(function (m, i, t) { return t.indexOf(m) === i; }).length === d.rep.length, ou + ' : deux réponses identiques : ' + d.rep.map(function (r) { return r.mot; }).join(' / '));
    d.rep.forEach(function (r) { texte(r.mot, 'mot', ou + ' réponse', 38); if (r.img) dessin(r.img, ou); if (!r.ok) texte(r.aide, 'aide', ou + ' réponse « ' + r.mot + ' »'); });
    if (age === 4) ok(d.rep.every(function (r) { return r.img; }), ou + ' : à 4 ans, toutes les réponses sont des images');
    if (age === 4) ok(d.rep.length <= 3, ou + ' : à 4 ans, trois réponses au plus');
    var bon = bons[0] || {};
    // on refait les calculs à part
    if (d.vue && d.vue.s === 'arrivee') {
      ok(d.vue.couloirs.slice().sort().join() === d.vue.ordre.slice().sort().join() && d.vue.ordre.length === 3, ou + ' : l’arrivée a trois coureurs, les mêmes dans les couloirs et au classement');
      var k = /premier/.test(d.txt) ? 0 : /deuxième/.test(d.txt) ? 1 : /dernier/.test(d.txt) ? 2 : -1;
      ok(k >= 0 && bon.img === d.vue.ordre[k], ou + ' : la bonne réponse est bien à cette place');
    }
    if (d.vue && d.vue.s === 'course') ok(/vite/.test(d.txt) ? bon.img === d.vue.vite : bon.img !== d.vue.vite && (bon.img === d.vue.a || bon.img === d.vue.b), ou + ' : le rapide est le rapide, le lent est le lent');
    if (age === 7 && d.vue && d.vue.s === 'fiches' && /gagné/.test(d.txt)) {
      var t = d.vue.val.map(nombre), min = Math.min.apply(null, t);
      ok(t.filter(function (x) { return x === min; }).length === 1 && bon.img === d.vue.qui[t.indexOf(min)], ou + ' : le gagnant a le plus petit temps, sans égalité');
      ok(d.savoir.indexOf(M.ANIMAUX[bon.img]) === 0, ou + ' : l’explication nomme le gagnant');
    }
    if (age === 7 && d.vue && d.vue.s === 'fiches' && /sépare/.test(d.txt)) { var e = Math.round((nombre(d.vue.val[1]) - nombre(d.vue.val[0])) * 10); ok(e > 0 && e < 10 && parseInt(bon.mot, 10) === e && /dixièmes de seconde/.test(bon.mot), ou + ' : l’écart est de ' + e + ' dixièmes'); }
    if (d.vue && d.vue.s === 'fiches' && /écart entre le saut/.test(d.txt)) { var ec = Math.round((nombre(d.vue.val[0]) - nombre(d.vue.val[1])) * 100); ok(ec > 0 && bon.mot === ec + '\u00a0cm', ou + ' : l’écart est de ' + ec + ' cm (' + bon.mot + ')'); }
    if (d.vue && d.vue.s === 'regle') {
      ok(nombre(bon.mot) === d.vue.val, ou + ' : la marque lue est la bonne (' + bon.mot + ' / ' + d.vue.val + ')');
      ok(d.vue.val > d.vue.min && d.vue.val < d.vue.max, ou + ' : la marque est sur la règle');
      d.rep.forEach(function (r) { ok(nombre(r.mot) > 0, ou + ' : réponse positive ' + r.mot); });
    }
    if (d.table) {
      var eq = d.table.eq, par = {}; eq.forEach(function (x) { par[x.nom] = x; });
      ok(eq.length === 4 && Object.keys(par).length === 4, ou + ' : quatre équipes différentes');
      eq.forEach(function (x) { ok([x.or, x.ar, x.br].every(function (v) { return v >= 0 && v <= 9 && v === Math.round(v); }), ou + ' : des nombres de médailles entiers'); dessin(x.a, ou); });
      if (/le plus de médailles d’or/.test(d.txt)) { var mx = Math.max.apply(null, eq.map(function (x) { return x.or; })); ok(eq.filter(function (x) { return x.or === mx; }).length === 1 && par[bon.mot].or === mx, ou + ' : une seule équipe a le plus d’or'); }
      else if (/première au classement/.test(d.txt)) {
        var tri = eq.slice().sort(function (a, b) { return b.or - a.or || b.ar - a.ar || b.br - a.br; });
        ok(par[bon.mot] === tri[0] && (tri[0].or !== tri[1].or || tri[0].ar !== tri[1].ar), ou + ' : la première du classement est sûre (or, puis argent)');
        ok(tri[0].or === tri[1].or && M.total(tri[1]) > M.total(tri[0]), ou + ' : le piège est là : égalité d’or, et la deuxième a plus de médailles en tout');
      } else if (/pour les (\S+), en tout/.test(d.txt)) { var qui = /pour les (\S+), en tout/.exec(d.txt)[1]; ok(par[qui] && +bon.mot === par[qui].or + par[qui].ar + par[qui].br, ou + ' : le total de la ligne est juste'); }
      else if (/Il manque/.test(d.txt)) { var l = eq[d.table.trou[0]]; ok(d.table.total && d.table.trou[1] === 'br' && +bon.mot === l.br && d.txt.indexOf(l.nom) > 0, ou + ' : le nombre caché se retrouve avec le total'); }
      else if (/d’argent ont été données/.test(d.txt)) ok(+bon.mot === eq.reduce(function (s, x) { return s + x.ar; }, 0), ou + ' : le total de la colonne est juste');
      else ok(false, ou + ' : question de tableau non contrôlée : ' + d.txt);
      d.rep.forEach(function (r) { if (/^\d+$/.test(r.mot)) ok(+r.mot >= 0, ou + ' : réponse négative'); });
    }
  }
  if (d.t === 'tri') {
    ok(d.bacs.length === 2, ou + ' : deux cases');
    d.bacs.forEach(function (b) { texte(b.mot, 'mot', ou + ' case', 22); dessin(b.img, ou); });
    ok(d.cartes.length >= 4 && d.cartes.length <= 6, ou + ' : quatre à six cartes');
    d.cartes.forEach(function (c) { texte(c.mot, 'mot', ou + ' carte', 26); if (c.img) dessin(c.img, ou); ok(d.bacs.some(function (b) { return b.id === c.bac; }), ou + ' : la carte « ' + c.mot + ' » a une case'); if (age === 4) ok(!!c.img, ou + ' : à 4 ans, une image par carte'); });
    d.bacs.forEach(function (b) { ok(d.cartes.some(function (c) { return c.bac === b.id; }), ou + ' : la case « ' + b.mot + ' » sert au moins une fois'); });
    ok(d.cartes.map(function (c) { return c.mot; }).filter(function (m, i, t) { return t.indexOf(m) === i; }).length === d.cartes.length, ou + ' : pas deux fois la même carte');
    texte(d.aide, 'aide', ou);
  }
  if (d.t === 'ordre') {
    var ids = d.cartes.map(function (c) { return c.id; });
    ok(d.places.length === d.cartes.length && d.bon.length === d.cartes.length && d.bon.slice().sort().join() === ids.slice().sort().join(), ou + ' : autant de places que de cartes, et un ordre complet');
    ok(d.cartes.length >= 3 && d.cartes.length <= 4, ou + ' : trois ou quatre cartes');
    ok(ids.join() !== d.bon.join(), ou + ' : les cartes ne sont pas déjà rangées');
    d.cartes.forEach(function (c) { dessin(c.img, ou); texte(c.mot, 'mot', ou + ' carte', 16); });
    texte(d.aide, 'aide', ou);
    if (age === 7 && d.cartes[0].v !== undefined) {
      var v = d.bon.map(function (id) { return d.cartes.filter(function (c) { return c.id === id; })[0].v; }), sens = /plus long|sauts/.test(d.txt) ? -1 : 1;
      ok(v.every(function (x, i) { return !i || (x - v[i - 1]) * sens > 0; }), ou + ' : le classement est strict, sans égalité (' + v.join(' ') + ')');
      d.cartes.forEach(function (c) { ok(Math.round(nombre(c.val) * 10) === c.v, ou + ' : la valeur écrite est la valeur comptée'); });
    }
    if (d.vue && d.vue.s === 'arrivee') ok(d.bon.join() === d.vue.ordre.join(), ou + ' : le podium suit l’arrivée');
    if (d.indices) {
      d.indices.forEach(function (x) { texte(x.mot, 'indice', ou + ' indice'); });
      var bonnes = permutations(ids).filter(function (p) { return d.indices.every(function (x) { return M.indiceVrai(x, p); }); });
      ok(bonnes.length === 1 && bonnes[0].join() === d.bon.join(), ou + ' : les indices donnent un seul ordre, le bon (' + bonnes.length + ' trouvés)');
      d.indices.forEach(function (x, i) { var sans = d.indices.filter(function (y, j) { return j !== i; }); ok(permutations(ids).filter(function (p) { return sans.every(function (y) { return M.indiceVrai(y, p); }); }).length > 1, ou + ' : l’indice « ' + x.mot + ' » est utile'); });
    }
    if (d.forme !== 'podium' && !d.indices && d.cartes[0].v === undefined) ok(d.bon.join() === 'a,b,c,d', ou + ' : les étapes sont dans l’ordre écrit');
  }
  if (d.t === 'suite') { ok(d.gestes.length >= 2 && d.gestes.length <= 4, ou + ' : deux à quatre gestes'); d.gestes.forEach(function (g, i) { ok(!!M.GESTES[g], ou + ' : geste connu'); ok(!i || g !== d.gestes[i - 1], ou + ' : pas deux fois le même geste à la suite'); }); texte(d.aide, 'aide', ou); }
  if (d.t === 'pouls') ok(d.n >= 3 && d.n <= 8 && d.tempo >= 350 && d.de >= 2 && d.n >= d.de && d.n <= d.de + 2, ou + ' : des battements qu’on peut compter');
  if (d.t === 'moment') {
    ok(['longueur', 'hauteur', 'relais'].indexOf(d.mode) >= 0, ou + ' : mode connu');
    // la zone, traversée à vitesse constante, doit rester ouverte assez longtemps pour un enfant
    var ms = d.zone * 200 / 215 * d.duree, zc = d.mode === 'relais' ? 112 : d.mode === 'hauteur' ? 86 : 110;
    ok(ms >= (age === 4 ? 600 : 250), ou + ' : la zone reste ouverte ' + Math.round(ms) + ' ms');
    ok(zc - d.zone * 200 > 20 && zc + d.zone * 200 + (d.mode === 'hauteur' ? 38 : 0) < 190, ou + ' : la zone tient sur la piste, même élargie après deux essais');
  }
  if (d.t === 'lancer') {
    ok(d.cible - d.tol >= 0 && d.cible + d.tol <= 1, ou + ' : toute la zone verte est sur la jauge');
    var vert = 2 * d.tol * d.periode / 2;
    ok(vert >= (age === 4 ? 450 : 200), ou + ' : le vert reste sous la flèche ' + Math.round(vert) + ' ms');
    ok(['cible', 'seau'].indexOf(d.decor) >= 0, ou + ' : décor connu');
  }
  if (d.t === 'sprint') { ok(d.pas >= 5 && d.pas <= 16, ou + ' : un nombre d’appuis raisonnable'); if (d.mode === 'lent') texte(d.aide, 'aide', ou); }
  if (d.t === 'depart') texte(d.aide, 'aide', ou);
  if (d.t === 'chrono') ok(d.duree >= 3 && d.duree <= 8 && d.tol >= 0.4, ou + ' : une course de 3 à 8 secondes, et une tolérance indulgente');
  if (d.t === 'parcours') { ok(!!D.CHEMINS[d.sc] && !!D.CHEMINS[d.sc][d.ou], ou + ' : le bon chemin existe'); ok(Object.keys(D.CHEMINS[d.sc]).length >= 2, ou + ' : au moins deux chemins'); }
  if (d.t === 'lacets') texte(d.aide, 'aide', ou);
}

/* ───────── les épreuves ───────── */
var ids = {};
[4, 7, 9].forEach(function (age) {
  var ms = M.MISSIONS[age];
  ok(ms.length === (age === 4 ? 9 : age === 7 ? 11 : 8), age + ' ans : ' + ms.length + ' épreuves');
  ms.forEach(function (m, k) {
    var ou = age + ' ans, ' + m.id;
    ok(!ids[age + m.id], ou + ' : identifiant en double'); ids[age + m.id] = 1;
    texte(m.nom, 'nom', ou); texte(m.retenir, 'retenir', ou); dessin(m.ico, ou);
    ok(/^#[0-9a-f]{6}$/.test(m.teinte), ou + ' : teinte');
    ok(m.manches.length >= 4 && m.manches.length <= 6, ou + ' : quatre à six manches');
    var sortes = {}, g, i;
    for (g = 1; g <= 300; g++) {
      var rnd = M.alea(g * 7919 + age * 131 + k), vus = {}, sign = [];
      for (i = 0; i < m.manches.length; i++) {
        var d = M.concret(m.manches[i], rnd, vus);
        manche(d, age, ou + ', manche ' + (i + 1));
        sortes[d.t] = 1; sign.push(d.txt + '|' + JSON.stringify(d.vue || d.grille || d.table || d.indices || d.cartes || d.gestes || ''));
      }
      ok(sign.filter(function (s, j) { return sign.indexOf(s) === j; }).length === sign.length || m.manches.every(function (x) { return x.gen === 'suite'; }), ou + ' : deux fois la même manche dans une partie (graine ' + g + ')');
    }
    m.sortes = Object.keys(sortes);
  });
  // l'adresse et la réflexion alternent : sur l'ensemble des épreuves, il y a des deux
  var adr = ms.filter(function (m) { return m.sortes.some(function (s) { return ADRESSE.indexOf(s) >= 0; }); }).length;
  ok(adr >= 3 && adr < ms.length, age + ' ans : des épreuves d’adresse (' + adr + ') et des épreuves de réflexion');
  ok(ms[ms.length - 1].id === 'finale', age + ' ans : la grande finale à la fin');
});
// les paquets de questions sont assez garnis pour ne pas se répéter dans une épreuve
Object.keys(M.POOLS).forEach(function (nom) {
  var besoin = 0;
  [4, 7, 9].forEach(function (a) { M.MISSIONS[a].forEach(function (m) { besoin = Math.max(besoin, m.manches.filter(function (x) { return x.pioche === nom; }).length); }); });
  ok(nom === 'parcours' || besoin > 0, 'paquet ' + nom + ' : jamais utilisé');
  ok(M.POOLS[nom].length >= besoin, 'paquet ' + nom + ' : ' + M.POOLS[nom].length + ' questions pour ' + besoin + ' tirages');
  M.POOLS[nom].forEach(function (d, i) { manche(M.concret(d, M.alea(i + 1), {}), nom === 'materiel' || nom === 'parcours' ? 4 : 7, 'paquet ' + nom + ' ' + (i + 1)); });
});
// quelques vérités à ne pas abîmer
function reponse(pool, debut) { var q = M.POOLS[pool].filter(function (d) { return d.txt.indexOf(debut) === 0; })[0]; return q ? M.reponses(q.rep).filter(function (r) { return r.ok; })[0].mot : ''; }
ok(reponse('olymp', 'Voici les anneaux') === '5', 'cinq anneaux');
ok(/4\u00a0ans/.test(reponse('olymp', 'Tous les combien')), 'les Jeux tous les 4 ans');
ok(/Grèce/.test(reponse('olymp', 'Dans quel pays')), 'les Jeux sont nés en Grèce');
ok(/argent/.test(reponse('olymp', 'Quelle médaille reçoit le deuxième')), 'l’argent pour le deuxième');
ok(/2\u00a0ans/.test(reponse('saisons', 'Les Jeux d’été et les Jeux d’hiver')), 'deux ans entre Jeux d’été et d’hiver');
M.SAISONS.hiver.forEach(function (x) { dessin(x[0], 'sport d’hiver ' + x[1]); ok(M.SAISONS.ete.every(function (y) { return y[0] !== x[0]; }), 'un sport n’est pas à la fois d’été et d’hiver'); });
M.SAISONS.ete.forEach(function (x) { dessin(x[0], 'sport d’été ' + x[1]); });
ok(M.SAISONS.hiver.length >= 6 && M.SAISONS.ete.length >= 6, 'assez de sports pour deux tris sans répétition');
ok(M.GRADES.length === 5, 'cinq grades');

ok(Object.keys(vusGrand).length === 30, 'les 30 sortes de questions difficiles sont toutes contrôlées (' + Object.keys(vusGrand).length + ')');

console.log(faits + ' contrôles, ' + defauts.length + ' défaut' + (defauts.length > 1 ? 's' : ''));
defauts.slice(0, 60).forEach(function (d) { console.log('  ✗ ' + d); });
process.exit(defauts.length ? 1 : 0);
