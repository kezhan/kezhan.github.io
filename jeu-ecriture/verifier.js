#!/usr/bin/env node
// node jeu-ecriture/verifier.js : les modèles de tracé, sans navigateur. Contrôle ici ET dans jeu-lettres (les deux jeux doivent apprendre le même geste) :
//   le nombre de traits, leur ordre et leur sens (chiffres, capitales) ; la hauteur des cursives, en interlignes Seyès ; le point et la barre posés
//   après le mot ; les ronds qui partent vers la gauche, sans trait d'attaque en début de mot.
// Ce qui vient d'Éduscol et ce qui reste un choix d'école est dit dans outils-jeux/sources.md.
'use strict';
var path = require('path'), faits = 0, soucis = 0;
function dit(ok, quoi) { faits++; if (!ok) { soucis++; console.log('  ✗ ' + quoi); } }
global.window = {};
require(path.join(__dirname, '..', 'ecriture', 'cursive.js'));
require(path.join(__dirname, 'modeles.js')); require(path.join(__dirname, '..', 'jeu-lettres', 'lettres.js'));
var M = global.window.Modeles, L = global.window.Lettres;

// Les deux jeux dans le même repère : ligne d'écriture à y = 0, y vers le bas, un interligne = 100.
var JEUX = [
  { nom: 'écriture', pts: function (g, id) { return M.fiche(g, id).traits.map(function (t) { return t.pts || t; }); }, dy: 0, m: M },
  { nom: 'lettres', pts: function (g, id) { return L.fiche(g, id).traits; }, dy: -300, m: L }
];

// Chaque trait en une lettre : v = descend droit, h = va à droite, d = oblique vers la droite en descendant, g = oblique vers la gauche en descendant,
// r = rond ou courbe qui part vers la gauche, c = courbe ou ligne brisée qui part autrement.
var CHIFFRES = { '0': 'r', '1': 'c', '2': 'c', '3': 'c', '4': 'cv', '5': 'rh', '6': 'r', '7': 'ch', '8': 'r', '9': 'r' };
var CAPS = { A: 'gdh', B: 'vc', C: 'r', D: 'vc', E: 'vhhh', F: 'vhh', G: 'r', H: 'vvh', I: 'v', J: 'c', K: 'v', L: 'c', M: 'vc', N: 'vdv', O: 'r', P: 'vc', Q: 'rd', R: 'vc', S: 'r', T: 'vh', U: 'c', V: 'c', W: 'c', X: 'dg', Z: 'c' };
function genre(t) {
  var a = t[0], b = t[t.length - 1], dx = b.x - a.x, dy = b.y - a.y, l = 0, i;
  for (i = 1; i < t.length; i++) l += Math.hypot(t[i].x - t[i - 1].x, t[i].y - t[i - 1].y);
  if (Math.hypot(dx, dy) > 0.97 * l) {
    if (Math.abs(dx) < 12) return dy > 0 ? 'v' : '(vers le haut)';
    if (Math.abs(dy) < 12) return dx > 0 ? 'h' : '(vers la gauche)';
    return dy < 0 ? '(remonte)' : dx > 0 ? 'd' : 'g';
  }
  return t[Math.min(8, t.length - 1)].x < a.x - 2 && courbe(t) ? 'r' : 'c';
}
function courbe(t) {          // le début du trait est-il courbe (un rond), et non une ligne droite ?
  var a = t[0], n = Math.min(40, t.length - 1), b = t[n], k = t[n >> 1];
  return Math.abs((b.x - a.x) * (k.y - a.y) - (b.y - a.y) * (k.x - a.x)) / (Math.hypot(b.x - a.x, b.y - a.y) || 1) > 4;
}
JEUX.forEach(function (J) {
  [['chiffre', CHIFFRES], ['cap', CAPS]].forEach(function (x) {
    Object.keys(x[1]).forEach(function (id) {
      var t = J.pts(x[0], id), vu = t.map(genre).join('');
      if (id === 'K') { dit(vu[0] === 'v' && t.length > 1, J.nom + ', K : le trait debout d’abord (' + vu + ')'); return; }   // la suite en un ou deux traits, selon le jeu
      dit(vu === x[1][id], J.nom + ', ' + id + ' : traits « ' + vu + ' », attendus « ' + x[1][id] + ' »');
    });
  });
  // Y : la petite branche de gauche, puis la grande qui part d'en haut à droite et descend jusqu'à la ligne
  var y2 = J.pts('cap', 'Y'), g = y2[1]; dit(y2.length === 2 && genre(y2[0]) === 'd' && g[0].x > y2[0][0].x && Math.abs(g[g.length - 1].y + J.dy) < 5, J.nom + ', Y : la branche de gauche, puis la grande');
  // E et F : les barres dans l'ordre haut, milieu, bas
  ['E', 'F'].forEach(function (id) { var y = J.pts('cap', id).slice(1).map(function (t) { return t[0].y; }); dit(y.every(function (v, i) { return !i || v > y[i - 1]; }), J.nom + ', ' + id + ' : les barres vont de haut en bas'); });
});

// Cursives : [jusqu'où monte la lettre, jusqu'où elle descend], en interlignes.
var HAUT = {}, BAS = {};
'abcdefghijklmnopqrstuvwxyz'.split('').forEach(function (c) { HAUT[c] = 'bfhkl'.indexOf(c) >= 0 ? 3 : 'td'.indexOf(c) >= 0 ? 2 : 1; BAS[c] = 'fgjpqyz'.indexOf(c) >= 0 ? 2 : 0; });
JEUX.forEach(function (J) {
  Object.keys(HAUT).forEach(function (c) {
    if (!J.m.CUR[c]) { dit(false, J.nom + ' : la cursive ' + c + ' manque'); return; }
    var t = J.pts('cur', c), y = t[0].concat(c === 'x' ? t[1] : []).map(function (p) { return p.y + J.dy; }), h = -Math.min.apply(0, y) / 100, b = Math.max.apply(0, y) / 100;
    dit(Math.abs(h - HAUT[c]) < 0.2, J.nom + ', ' + c + ' : monte à ' + h.toFixed(2) + ' interligne(s), attendu ' + HAUT[c]);
    dit(Math.abs(b - BAS[c]) < 0.25, J.nom + ', ' + c + ' : descend à ' + b.toFixed(2) + ' interligne(s), attendu ' + BAS[c]);
    dit(t.length === ('ijtx'.indexOf(c) >= 0 ? 2 : 1), J.nom + ', ' + c + ' : ' + t.length + ' trait(s)');
    if ('acdgoq'.indexOf(c) >= 0) dit(t[0][0].y + J.dy < -60 && t[0][10].x < t[0][0].x, J.nom + ', ' + c + ' : le rond part d’en haut, vers la gauche, sans trait d’attaque');
    else if (c !== 'x') dit(Math.abs(t[0][0].y + J.dy) < 12, J.nom + ', ' + c + ' : le trait d’attaque part de la ligne');
  });
  // le point et la barre après le mot : dans « titi », un seul long trait, puis barre, point, barre, point
  var titi = J.pts('cur', 'titi').map(function (t) { return t.length === 1 ? 'point' : genre(t) === 'h' ? 'barre' : 'mot'; }).join(' ');
  dit(titi === 'mot barre point barre point', J.nom + ', « titi » : ' + titi);
});
// ---------- les toutes premières pages et les grandes pages du cahier ----------
require(path.join(__dirname, 'petits.js')); require(path.join(__dirname, 'grands.js'));
var P = M.ETAPES['3'], G = M.ETAPES['9'], ids = {};
function sansAccent(s) { return s.normalize('NFD').replace(/[\u0300-\u036f]/g, ''); }
['3', '4', '7', '9'].forEach(function (a) {
  var n = M.NIVEAUX[a]; if (n) dit(n.length === M.ETAPES[a].length && n.every(function (x, i) { return !i || x >= n[i - 1]; }), 'série ' + a + ' : un niveau par page, qui ne redescend jamais');
  ids = {}; M.ETAPES[a].forEach(function (e) { dit(!ids[e.id], 'série ' + a + ' : page en double ' + e.id); ids[e.id] = 1; });
});
P.forEach(function (e) { dit(e.fiches.length === 2 && e.phases.join() === 'pointille', e.id + ' : deux gestes, sur les pointillés'); e.fiches.forEach(function (f) {
  dit(f.traits.length === 1 && f.traits[0].pts.length > 40, f.txt + ' : un seul grand geste'); dit(!!f.dit && f.l === 460, f.txt + ' : tout est dit'); var b = M.boite([f.traits[0].pts]); dit(b.x0 >= 20 && b.x1 <= 440 && b.y0 >= -320 && b.y1 <= 0, f.txt + ' : le geste tient dans sa page');
}); });
// Chaque réponse est recalculée ici, avec la règle, sans regarder la réponse du jeu.
var EN_OUX = ['bijou', 'caillou', 'chou', 'genou', 'hibou', 'joujou', 'pou'], EN_ALS = ['bal', 'carnaval', 'chacal', 'festival', 'régal'];
function pluriel(m) { return /[sxz]$/.test(m) ? m : /eau$/.test(m) || EN_OUX.indexOf(m) >= 0 ? m + 'x' : /al$/.test(m) && EN_ALS.indexOf(m) < 0 ? m.slice(0, -2) + 'aux' : m + 's'; }
var VERBES = {      // [radicaux des formes demandées, terminaisons je tu il nous vous ils]
  futur: ['ai', 'as', 'a', 'ons', 'ez', 'ont'], imparfait: ['ais', 'ais', 'ait', 'ions', 'iez', 'aient'], present: ['e', 'es', 'e', 'ons', 'ez', 'ent'] }, QUI = ['je', 'tu', 'il', 'nous', 'vous', 'ils'];
function conjugue(v, temps, qui) {
  var i = QUI.indexOf(qui), t = VERBES[temps][i]; if (v === 'faire' && temps === 'present' && qui === 'vous') return 'faites';
  if (temps === 'futur') return (v === 'voir' ? 'verr' : v) + t; var r = v.slice(0, -2); if (/^[ao]/.test(t)) r = /g$/.test(r) ? r + 'e' : r.replace(/c$/, 'ç'); return r + t;
}
var ACCORDS = { 'des robes': ['blanc', 'blanche'], 'une voisine': ['gentil', 'gentille'], 'une soupe': ['épais', 'épaisse'], 'elles sont': ['partir', 'partie'], 'des idées': ['nouveau', 'nouvelle'], 'des chaussures': ['marron', null] };
// Mots de même son : le bon est celui qui remplace le mot-témoin de la phrase.
var SONS = [['sont', 'son'], ['verre', 'vert', 'ver', 'vers'], ['maire', 'mer', 'mère'], ['peau', 'pot'], ['temps', 'tant', 'tend'], ['voix', 'voie', 'vois']];
var PROPRES = { Lyon: 'ville', Italie: 'pays', 'Léa': 'prénom', 'Rhône': 'fleuve', Espagnol: 'personne' }, ACCENTUES = ['blé', 'zèbre', 'forêt', 'rivière', 'hôpital', 'fenêtre'], SAVANTS = ['rhume', 'théâtre', 'pyramide', 'orchestre', 'labyrinthe', 'photographe'];
var MAJ_VUES = {}; ['7', '9'].forEach(function (a) { M.ETAPES[a].forEach(function (e) { if (/^maj/.test(e.id)) e.fiches.forEach(function (f) { dit(!MAJ_VUES[f.txt], 'majuscule apprise deux fois : ' + f.txt); MAJ_VUES[f.txt] = 1; }); }); });
dit(Object.keys(MAJ_VUES).sort().join('') === 'ABCDEFGHIJKLMNOPQRSTUVWXYZ', 'les 26 majuscules sont apprises, une fois chacune');
var pages9 = 0; G.forEach(function (e) {
  pages9++; dit(!!e.vue && e.fiches.length >= 5, e.id + ' : une vignette et au moins cinq fiches');
  if (!/^maj/.test(e.id)) dit(!e.fiches.some(function (f) { return f.txt === e.vue; }), e.id + ' : la vignette ne donne pas une réponse');
  e.fiches.forEach(function (f) {
    var q = f.q, t = f.txt, r, m;
    t.split('').forEach(function (c) { dit(c === ' ' || c === '.' || M.CUR[c] || M.MAJ[c] || M.MAJ_ACC[c] || M.SIGNES[c], t + ' : le signe « ' + c + ' » sait s’écrire'); });
    dit(f.l < 1500, t + ' : trop long pour une ligne (' + Math.round(f.l) + ')'); f.traits.forEach(function (x) { dit(x.pts.every(function (p) { return isFinite(p.x) && isFinite(p.y); }), t + ' : tracé abîmé'); });
    dit(!!q === (/question/.test(e.phases[0]) || e.id === 'savants'), t + ' : sa question'); if (!q) return;
    [q.texte, q.dit, q.aide, q.oui].concat(Object.keys(q.pieges).map(function (k) { return q.pieges[k]; })).forEach(function (x) { dit(typeof x === 'string' && x.length > 8 && !/undefined|(^|\D)[47] ans/.test(x), t + ' : texte manquant'); });
    dit(q.oui.length < 105 && q.texte.length < 85, t + ' : textes courts'); Object.keys(q.pieges).forEach(function (p) {
      dit(p !== t && q.pieges[p].length < 80, t + ' : le piège « ' + p + ' » est faux et expliqué'); var a = M.mot(p).traits, b = f.traits;
      dit(!a.every(function (x, i) { return b[i] && b[i].pts.length === x.pts.length; }) || a.length !== b.length, t + ' : le piège « ' + p + ' » s’écrit autrement');
    });
    if (e.id === 'pluriels') { m = /^Un (\S+), des /.exec(q.texte); dit(m && pluriel(m[1]) === t, 'pluriel de ' + (m && m[1]) + ' : ' + (m && pluriel(m[1])) + ', et non ' + t); }
    if (e.id === 'verbes') { m = /^(\S+), (?:au |à l’)(\S+) → (?:\S+, )?(je|tu|il|nous|vous|ils) /.exec(q.texte); r = m && conjugue(m[1], sansAccent(m[2]), m[3]); dit(r === t, q.texte + ' : ' + r + ', et non ' + t); }
    if (e.id === 'accords') { m = /→ (\S+ \S+) ……$/.exec(q.texte); r = m && ACCORDS[m[1]]; dit(r && q.texte.indexOf(r[0]) === 0 && (r[1] ? r[1] + (/^(des|elles)/.test(m[1]) ? 's' : '') : r[0]) === t, q.texte + ' : ' + t); }
    if (e.id === 'homophones') { r = SONS.filter(function (s) { return s[0] === t; })[0]; dit(r && Object.keys(q.pieges).sort().join() === r.slice(1).sort().join(), t + ' : les pièges se prononcent comme lui'); dit(q.texte.split('……').length === 2 && q.dit.indexOf(q.texte.replace('……', t)) > 0, t + ' : la voix lit la phrase entière'); }
    if (e.id === 'propres') { dit(!!PROPRES[t] && q.texte.indexOf(' ' + t.toLowerCase()) > 0 && q.texte.indexOf(t) < 0, t + ' : sans majuscule dans la phrase'); dit(!!q.pieges[t.toLowerCase()], t + ' : l’oubli de la majuscule est expliqué'); }
    if (e.id === 'accents9') { dit(ACCENTUES.indexOf(t) >= 0 && t.normalize('NFD').length === t.length + 1 && q.texte.split(sansAccent(t)).length === 3 && q.texte.indexOf(t) < 0, t + ' : un seul accent, enlevé de la question'); m = t.normalize('NFD').charCodeAt(t.normalize('NFD').search(/[\u0300-\u036f]/)); dit({ 0x301: /aigu/, 0x300: /grave/, 0x302: /circonflexe/ }[m].test(q.aide) && [/aigu/, /grave/, /circonflexe/].filter(function (x) { return x.test(q.aide); }).length === 1, t + ' : l’aide nomme le bon accent'); }
    if (e.id === 'savants') dit(SAVANTS.indexOf(t) >= 0 && q.dit.indexOf(t) > 0 && sansAccent(q.texte.toLowerCase()).indexOf(sansAccent(t).slice(0, 6)) < 0, t + ' : dicté, et non écrit');
  });
});
dit(pages9 >= 8 && P.length === 6, pages9 + ' grandes pages');

// ---------- six marches, une par année d'école (annees.js, english.js) ----------
var AVANT = {}; G.forEach(function (e) { AVANT[e.id] = 1; });
require(path.join(__dirname, 'annees.js')); require(path.join(__dirname, 'english.js'));
var DICO = {}; (process.argv[2] || '').split(',').forEach(function (f, i) { if (f) { DICO[i ? 'en' : 'fr'] = {}; require(path.resolve(f)).forEach(function (m) { DICO[i ? 'en' : 'fr'][m] = 1; }); } });      // facultatif : deux listes de mots (français,anglais)
function fiches(liste, f) { liste.forEach(function (e) { e.fiches.forEach(function (x) { f(e, x); }); }); }
var TOUTES = M.ETAPES['9'].filter(function (e) { return !AVANT[e.id]; }), EN = M.ETAPES.e, OK = { pointille: 1, cote: 1, memoire: 1, dictee: 1, question: 1, copie: 1 };
[[M.MARCHES, M.NOMS, M.DES, ['3', '4', '7', '9']], [M.EN.MARCHES, M.EN.NOMS, M.EN.DES, ['3', '4', 'e']]].forEach(function (C, lg) {
  var vu = {}; dit(C[0].length === 6 && C[1].length === 6, 'six marches, six noms');
  C[0].forEach(function (l, m) { dit(l.length >= 6 || m > 3, 'marche ' + m + ' : au moins six pages'); dit(l.length >= 5, 'marche ' + m + ' : cinq pages'); l.forEach(function (e) { var k = e.s + ':' + e.id; dit(!vu[k], k + ' : une seule marche'); vu[k] = 1; dit(M.ETAPES[e.s].indexOf(e) >= 0 && e.phases.every(function (p) { return OK[p]; }), k + ' : sa série et ses phases'); }); });
  C[3].forEach(function (s) { M.ETAPES[s].forEach(function (e) { dit(vu[s + ':' + e.id], 'la page ' + s + ':' + e.id + ' est dans une marche'); }); });
  C[2].forEach(function (d, m) { dit(d.length === C[0][m].length && d.every(function (x, i) { return !i || x >= d[i - 1]; }), 'marche ' + m + ' : un âge par page, qui ne redescend jamais'); });
});
// toutes les fiches ajoutées : elles s'écrivent, tiennent sur une ligne, et chaque piège est faux, expliqué, et ne ressemble pas à la bonne réponse
[TOUTES, EN].forEach(function (liste, lg) {
  var ids = {}; liste.forEach(function (e) { dit(!ids[e.id] && /^[a-z][a-z0-9]{1,11}$/.test(e.id), e.id + ' : un nom à lui'); ids[e.id] = 1; dit(e.prenom || e.fiches.length >= 3 && e.fiches.length <= 8, e.id + ' : de trois à huit fiches'); dit(e.titre.length < 32 && e.sous.length < 42, e.id + ' : titre court'); if (e.vue && e.vue.length > 1 && !/^caps|^maj/.test(e.id)) dit(!e.fiches.some(function (f) { return f.txt === e.vue && (f.q || e.phases[0] === 'dictee'); }), e.id + ' : la vignette ne donne pas une réponse'); });
  fiches(liste, function (e, f) {
    var q = f.q, t = f.txt; t.split('').forEach(function (c) { dit(c === ' ' || c === '.' || M.CUR[c] || M.MAJ[c] || M.MAJ_ACC[c] || M.SIGNES[c], t + ' : le signe « ' + c + ' » sait s’écrire'); });
    dit(f.l < 1500, t + ' : trop long pour une ligne (' + Math.round(f.l) + ')'); f.traits.forEach(function (x) { dit(x.pts.every(function (p) { return isFinite(p.x) && isFinite(p.y); }), t + ' : tracé abîmé'); });
    if (e.phases[0] === 'copie' || e.phases[0] === 'dictee' && / /.test(t)) dit(/^[A-ZÀ-Ý].*[.?!]$/.test(t), t + ' : une majuscule et un point');
    dit(!!q || e.phases[0] !== 'question', t + ' : sa question'); if (!q) return;
    [q.texte, q.dit, q.aide, q.oui].concat(Object.keys(q.pieges).map(function (k) { return q.pieges[k]; })).forEach(function (x) { dit(typeof x === 'string' && x.length > 8 && !/undefined/.test(x), t + ' : texte manquant'); if (lg) dit(!/[«»]| [?!:;]|[éèà]/.test(x), t + ' : ponctuation anglaise : ' + x); });
    dit(q.oui.length < 105 && q.texte.length < 85 && q.aide.length < 90, t + ' : textes courts (' + q.oui.length + ', ' + q.texte.length + ', ' + q.aide.length + ')');
    dit(Object.keys(q.pieges).length > 0, t + ' : au moins un piège'); dit((' ' + q.texte.toLowerCase() + ' ').search(new RegExp('[^a-zà-ÿœ’]' + t.toLowerCase() + '[^a-zà-ÿœ’]')) < 0 || /^(souris|sheep)$/.test(t), t + ' : la question ne montre pas la réponse');
    Object.keys(q.pieges).forEach(function (p) { dit(p !== t && q.pieges[p].length < 80, t + ' : le piège « ' + p + ' » est faux et expliqué'); var a = M.mot(p).traits, b = f.traits; dit(!a.every(function (x, i) { return b[i] && b[i].pts.length === x.pts.length && x.pts.every(function (p, j) { return Math.hypot(p.x - b[i].pts[j].x, p.y - b[i].pts[j].y) < 25; }); }) || a.length !== b.length, t + ' : le piège « ' + p + ' » s’écrit autrement'); });
  });
  var D = DICO[lg ? 'en' : 'fr']; if (D) fiches(liste, function (e, f) { if (/^(joins|name)$/.test(e.id) || f.txt.length < 2) return; f.txt.toLowerCase().split(/[ .,?!]+/).forEach(function (m) { if (m && !/’/.test(m)) dit(D[m] || /^(a|i|ben|sam)$/.test(m), e.id + ' : mot inconnu de la liste, « ' + m + ' »'); }); });
});
// chaque lettre et chaque majuscule est apprise une fois dans le cours anglais ; les familles de lettres sont celles du geste (sources.md)
(function () {
  function lettres(ids) { return ids.map(function (id) { return M.page('e:' + id).fiches.map(function (f) { return f.txt; }).join(''); }).join('').split('').sort().join(''); }
  dit(lettres(['down', 'curly', 'curves', 'humps', 'zigzag']) === 'abcdefghijklmnopqrstuvwxyz', 'anglais : les 26 lettres, une fois chacune'); dit(lettres(['caps1', 'caps2', 'caps3', 'caps4']) === 'ABCDEFGHIJKLMNOPQRSTUVWXYZ', 'anglais : les 26 majuscules, une fois chacune');
})();
// les règles françaises, recalculées
function presentEr(v, i) { var r = v.slice(0, -2), t = VERBES.present[i]; if (/y$/.test(r) && /^(e|es|ent)$/.test(t)) r = r.slice(0, -1) + 'i'; if (/^o/.test(t)) r = /g$/.test(r) ? r + 'e' : r.replace(/c$/, 'ç'); return r + t; }
var NOMBRE = { tu: 1, ils: 5, vous: 4, nous: 3, 'Léa et Tom': 5, 'mon frère': 2, 'les chiens du voisin': 5, 'la lune, derrière les nuages,': 2, 'les fleurs de mon jardin': 5, 'la dame aux chapeaux rouges': 2, 'les canards de la mare': 5, 'chacun de mes amis': 2 };
var PARTICIPES = { tomber: 'tombé', venir: 'venu', arriver: 'arrivé', 'naître': 'né', rester: 'resté', descendre: 'descendu', manger: 'mangé', finir: 'fini', voir: 'vu', prendre: 'pris', 'écrire': 'écrit', chanter: 'chanté' }, FIN = { 'la neige est': 'e', 'mes cousins sont': 's', 'les filles sont': 'es', 'ma sœur est': 'e', 'ils sont': 's', 'la dame est': 'e' };
var PASSE = { 'finir il': 'finit', 'prendre il': 'prit', 'venir il': 'vint', 'être ils': 'furent' }, FEMININ = { lent: 'lente', doux: 'douce' };
var PAREILS = [['et', 'est'], ['on', 'ont'], ['son', 'sont'], ['ces', 'ses', 'c’est', 's’est'], ['mais', 'mes'], ['peu', 'peut', 'peux'], ['leur', 'leurs'], ['la', 'l’a'], ['tout', 'tous'], ['quelle', 'qu’elle', 'quel'], ['sans', 's’en', 'sent']];
fiches(TOUTES, function (e, f) {
  var q = f.q, t = f.txt, m, r; if (!q) return; m = /^(\S+?)(?:, au (?:présent|passé composé|passé simple))? → (.+) ……$/.exec(q.texte);
  if (e.id === 'undes') { m = /^Une? (\S+), des /.exec(q.texte); r = m && pluriel(m[1]); }
  else if (e.id === 'terminaisons' || e.id === 'sujet') r = presentEr(m[1], NOMBRE[m[2]]);
  else if (e.id === 'participe') r = PARTICIPES[m[1]] + FIN[m[2]];
  else if (e.id === 'avoir') r = PARTICIPES[m[1]];
  else if (e.id === 'adverbes') r = /ent$/.test(m[1]) && m[1] !== 'lent' ? m[1].slice(0, -3) + 'emment' : /ant$/.test(m[1]) ? m[1].slice(0, -3) + 'amment' : (FEMININ[m[1]] || m[1]) + 'ment';
  else if (e.id === 'recit') { var qui = /ils$/.test(m[2]) ? 'ils' : 'il'; r = PASSE[m[1] + ' ' + qui] || m[1].slice(0, -2) + (qui === 'ils' ? 'èrent' : 'a'); }
  else if (e.id === 'jambe') r = /[bpm]/.test(t.charAt(2)) || /^(pompier|tempête)$/.test(t) ? t.replace(/n(?=[mbp])/g, 'm') : t;
  else if (/^(petitsmots|ces|leur|quelle)$/.test(e.id)) { r = PAREILS.filter(function (g) { return g.indexOf(t) >= 0; })[0]; dit(r && Object.keys(q.pieges).every(function (p) { return r.indexOf(p) >= 0; }), t + ' : les pièges se prononcent comme lui'); dit(q.texte.split('……').length === 2 && q.dit.indexOf(q.texte.replace('……', t)) > 0, t + ' : la voix lit la phrase entière'); r = t; }
  else r = t;
  dit(r === t, q.texte + ' : ' + r + ', et non ' + t);
  if (e.id === 'poisson') dit(/[aeiouéè]ss[aeiouéè]/.test(t) !== /[aeiouéè]s[aeiouéè]/.test(t) && /z/.test(q.aide) === !/ss/.test(t), t + ' : un s ou deux s');
});
// les règles anglaises, recalculées
var IRR = { leaf: 'leaves', child: 'children', mouse: 'mice', sheep: 'sheep', potato: 'potatoes' }, COURT = { 'can not': 'can’t', 'did not': 'didn’t', 'it is': 'it’s', 'she will': 'she’ll', 'we are': 'we’re' };
function suffixe(v, x) { if (/[^aeiou]e$/.test(v)) return v.slice(0, -1) + x; if (/[^aeiou]y$/.test(v) && x === 'ed') return v.slice(0, -1) + 'i' + x; return /^[^aeiou]*[aeiou][^aeiouwxy]$/.test(v) ? v + v.slice(-1) + x : v + x; }
function plural(n) { return IRR[n] || (/(s|x|sh|ch)$/.test(n) ? n + 'es' : /[^aeiou]y$/.test(n) ? n.slice(0, -1) + 'ies' : n + 's'); }
var NON = { happy: 'un', like: 'dis', active: 'in', possible: 'im', legal: 'il', regular: 'ir' }, SAME = ['sea see', 'here hear', 'two too to', 'blew blue', 'son sun', 'night knight', 'brake break', 'great grate', 'piece peace', 'meet meat', 'whose who’s', 'plain plane', 'passed past', 'aloud allowed', 'steel steal', 'guest guessed', 'advice advise', 'practice practise', 'licence license'].map(function (x) { return x.split(' '); });
fiches(EN, function (e, f) {
  var q = f.q, t = f.txt, m, r = t; if (!q) return;
  if ((m = /^One (\S+), two ……$/.exec(q.texte))) r = plural(m[1]);
  else if ((m = /^(\S+) \+ -(ing|ed) → /.exec(q.texte))) r = suffixe(m[1], m[2]);
  else if (e.id === 'short') r = COURT[q.texte.split(' → ')[0]];
  else if (e.id === 'prefix') { m = /^not (\S+) → /.exec(q.texte); r = NON[m[1]] + m[1]; }
  else if (e.id === 'own') { m = /of the (\S+) → the /.exec(q.texte); r = m[1] + (/s$/.test(m[1]) ? '’' : '’s'); }
  else if (e.id === 'ance') { m = /^(\S+?)(a|e)nt: the → /.exec(q.texte); r = m[1] + m[2] + 'nce'; }
  else if (e.id === 'ie') r = /cei/.test(t) || /[^c]ie/.test(t) ? t : 'i avant e, sauf après c';
  else if (e.id === 'cious') { m = /(?:of|an) (\S+): it is/.exec(q.texte); r = /tion$/.test(m[1]) ? m[1].replace(/tion$/, 'tious') : m[1].replace(/ce$/, 'cious'); }
  else if (/^same|^ce$/.test(e.id)) { m = SAME.filter(function (g) { return g.indexOf(t) >= 0; })[0]; dit(m && Object.keys(q.pieges).every(function (p) { return m.indexOf(p) >= 0; }), t + ' : les pièges se prononcent (presque) comme lui'); dit(q.texte.split('……').length === 2 && q.dit.indexOf(q.texte.replace('……', t)) > 0, t + ' : la voix lit la phrase entière'); }
  dit(r === t, q.texte + ' : ' + r + ', et non ' + t);
});
dit(TOUTES.length === 15 && EN.length === 41, 'pages ajoutées : ' + TOUTES.length + ' en français, ' + EN.length + ' en anglais');

// ---------- le cahier de belle écriture : chaque lettre a son modèle, chaque mot son image, chaque son son fichier ----------
(function () {
  var fs = require('fs'), R = path.join(__dirname, '..'), lit = function (f) { return fs.readFileSync(path.join(R, f), 'utf8'); };
  ['regard', 'chinois', 'lettres'].forEach(function (f) { require(path.join(R, 'ecriture', f + '.js')); });
  var B = require('./belle-donnees.js'), E = global.LettresEcrites || global.window.LettresEcrites, I = require(path.join(R, 'jeu-orthographe', 'images.js')), H = {}, w = { window: {} };
  require('vm').runInNewContext(lit('jeu-anglais/mots.js'), Object.assign(w, { window: w }));
  H.window = H; require('vm').runInNewContext(lit('jeu-chinois/donnees/caracteres.js'), H); require('vm').runInNewContext(lit('jeu-chinois/donnees/caracteres-pinceau.js'), H); H = H.window ? H.window.HANZI : H.HANZI;
  function sait(t, style, lg) { if (lg === 'zh') return Array.from(t).every(function (c) { return !!H[c]; }); return E.sait(t, style); }
  dit(B.LANGUES.length === 6, 'cahier : six langues');
  B.LANGUES.forEach(function (l) {
    var F = B.FEUILLES[l[0]]; dit(F && F.length === 4, l[0] + ' : quatre feuilles'); F.forEach(function (f) { f.mots.forEach(function (m) {
      dit(sait(m[0], 'script', l[0]) && sait(m[0], 'lie', l[0]), l[0] + ' « ' + m[0] + ' » : un signe sans modèle');
      dit(l[0] === 'fr' || !!m[1], m[0] + ' : son sens'); if (m[2]) { var d = ''; try { d = m[2].indexOf('a:') ? I.image(m[2]) : w.Anglais.dessin(m[2].slice(2)); } catch (e) { d = ''; } dit(/<(svg|path|g)/.test(d), m[0] + ' : image « ' + m[2] + ' » absente'); }
      if (m[3]) { dit(l[0] !== 'fr' && l[0] !== 'es', m[0] + ' : son inutile'); dit(fs.existsSync(path.join(R, 'jeu-langues/audio', /^v-/.test(m[3]) ? 'lod' : l[0], m[3] + '.mp3')), m[0] + ' : son « ' + m[3] + ' » absent'); } else dit(l[0] !== 'lb', m[0] + ' : en luxembourgeois, aucune voix de l’appareil : il faut un son');
    }); });
  });
  B.PLUMES.forEach(function (p) { p.mots.forEach(function (m) { dit(sait(m, p.style, p.langue), 'calligraphie « ' + m + ' » : un signe sans modèle'); }); });
  // les huit gestes de 永 : ils couvrent ses cinq traits, bout à bout, sans trou ; les secrets des outils ont leurs deux longueurs et leur essai
  (function () { var h = H[B.HUIT.mot], par = {}; dit(!!h && h.strokes.length === 5 && B.HUIT.gestes.length === 8, '永 : cinq traits, huit gestes'); B.HUIT.gestes.forEach(function (g) { dit((par[g.t] || 0) === g.de && g.a > g.de, g.nom + ' : commence où le précédent finit'); par[g.t] = g.a; dit(g.dit.length === 2 && g.dit[0].length < 50 && g.dit[1].length < 130, g.nom + ' : deux longueurs de texte'); }); dit(Object.keys(par).length === 5 && Object.keys(par).every(function (t) { return par[t] >= h.medians[t].length - 1; }), '永 : chaque trait est couvert jusqu’au bout'); })();
  B.SECRETS.forEach(function (s) { dit(s.dit.length === 2 && s.dit[0].length < 100 && s.dit[1].length < 300 && s.essai.length === 2 && s.essai[0].length < 90 && /<path/.test(s.svg), s.id + ' : textes, essai et dessin'); });
  B.HISTOIRES.forEach(function (h) { dit(h.dit.length === 2 && h.dit[0].length < 80 && h.dit[1].length < 330, h.id + ' : deux longueurs de texte'); dit(sait(h.mot, 'script', h.langue), h.mot + ' : un signe sans modèle'); });
  'ABCDEFGHIJKLMNOPQRSTUVWXYZ'.split('').forEach(function (c) { dit(sait(c, 'lie') && sait(c, 'script'), 'lettrine ' + c); });
})();

console.log(faits + ' contrôles sur les modèles des deux jeux et les pages du cahier, ' + (soucis ? soucis + ' écart(s).' : 'tout est en ordre.'));
process.exit(soucis ? 1 : 0);
