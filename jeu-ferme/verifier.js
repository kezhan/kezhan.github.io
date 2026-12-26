// node verifier.js : relit toutes les missions. Chaque manche doit avoir une bonne réponse, une seule, des dessins qui existent,
// et aucune « mauvaise » réponse qui serait vraie d'après les tables de faits ci-dessous. Sort avec le code 1 au moindre souci.
'use strict';
var D = require('./dessins.js'), M = require('./grands.js');
var soucis = 0, vus = 0;
function souci(ou, quoi) { soucis++; console.log('  ECHEC ' + ou + ' : ' + quoi); }
function veut(ok, ou, quoi) { if (!ok) souci(ou, quoi); return ok; }
function distincts(l) { return l.every(function (x, i) { return l.indexOf(x) === i; }); }
function dessin(v) { return D.existe(v) && !!M.NOMS[v]; }

/* les faits, écrits une seconde fois, indépendamment des missions */
var MERE = { veau: 'vache', poussin: 'poule', agneau: 'mouton', porcelet: 'cochon', poulain: 'cheval', caneton: 'canard', chevreau: 'chevre', lapereau: 'lapin' };
var DONNE = { lait: ['vache', 'chevre', 'mouton', 'cheval', 'cochon', 'lapin'], oeuf: ['poule', 'canard', 'abeille'], laine: ['mouton', 'chevre', 'lapin'], miel: ['abeille'] };   // large exprès : tout ce qui pourrait se défendre
var MAISON = { poule: 'poulailler', vache: 'etable', abeille: 'ruche', chien: 'niche', canard: 'mare' };
var RAYON = { pomme: 'fruits', poire: 'fruits', cerise: 'fruits', fraise: 'fruits', carotte: 'legumes', salade: 'legumes', radis: 'legumes', poireau: 'legumes', pdt: 'legumes', oeuf: 'animaux', lait: 'animaux', miel: 'animaux', fromage: 'animaux' };
// le cœur de la récolte en France métropolitaine, là où tous les calendriers de saison s'accordent (1 = janvier) ;
// la tomate, par exemple, se cueille encore en septembre, mais sa pleine saison est juillet-août
var MOIS = { asperge: [4, 5, 6], petitspois: [5, 6], fraise: [5, 6], tomate: [7, 8], melon: [7, 8], ble: [7, 8], peche: [7, 8], raisin: [9, 10], citrouille: [10, 11], chataigne: [10, 11], pomme: [9, 10, 11], poireau: [12, 1, 2], chou: [12, 1, 2], endive: [12, 1, 2] };
var SAISON_DU_MOIS = { 12: 'hiver', 1: 'hiver', 2: 'hiver', 3: 'printemps', 4: 'printemps', 5: 'printemps', 6: 'printemps', 7: 'ete', 8: 'ete', 9: 'automne', 10: 'automne', 11: 'automne' };
var HERBIVORES = ['vache', 'cheval', 'mouton'], MANGE = { poule: 'grains', canard: 'grains', abeille: 'fleur', chien: 'os', veau: 'biberon' };
var CHAINES = { herbe: ['lapin', 'sauterelle'], lapin: ['renard'], ble: ['mulot'], mulot: ['chouette'], salade: ['limace'], limace: ['herisson'], sauterelle: ['poule'], poule: ['renard'] };   // qui est mangé par qui
var ORDRES = [['ble', 'farine', 'pain'], ['vache', 'lait', 'fromage'], ['oeuf', 'poussin', 'poule'], ['graine', 'pousse', 'carotte'], ['mouton', 'laine', 'pull'],
  ['labour', 'semis', 'blevert', 'moisson', 'moulin', 'petrin', 'pate', 'four'], ['traite', 'creme', 'baratte', 'beurre'], ['traite', 'caille', 'moule', 'sel', 'cave']];

function choix(t, ou, m) {
  var n = t.n || 3;
  veut(typeof t.texte === 'string' && t.texte.length > 5, ou, 'consigne manquante');
  veut(typeof t.fait === 'string' && /[.!]$/.test(t.fait), ou, 'explication manquante ou sans point final');
  veut(t.faux.indexOf(t.bon) < 0, ou, 'la bonne réponse est aussi dans les mauvaises');
  veut(distincts(t.faux), ou, 'deux mauvaises réponses identiques');
  veut(t.faux.length >= n - 1 || (t.fixe && t.fixe.length >= 2), ou, 'pas assez de mauvaises réponses (' + t.faux.length + ' pour ' + n + ' cartes)');
  if (t.fixe) veut(t.fixe.filter(function (x) { return x === t.bon; }).length === 1 && distincts(t.fixe), ou, 'liste fixe sans la bonne réponse, ou avec un doublon');
  var tous = [t.bon].concat(t.faux), img = tous.filter(dessin).length;
  if (!t.mots) veut(img === 0 || img === tous.length, ou, 'mélange de cartes dessinées et de cartes écrites : ' + tous.join(', '));
  if (typeof t.sujet === 'string') { veut(D.existe(t.sujet), ou, 'dessin inconnu : ' + t.sujet); if (!t.sansNom) veut(!!M.NOMS[t.sujet], ou, 'nom inconnu : ' + t.sujet); }
  aides(t, ou, m, t.fixe ? t.fixe.filter(function (x) { return x !== t.bon; }) : t.faux);
  // les faits
  var s = t.sujet;
  if (m.id === 'bebes') veut(MERE[s] === t.bon, ou, 'la mère de ' + s + ' n’est pas ' + t.bon);
  if (m.id === 'donne') {
    if (DONNE[s]) { veut(DONNE[s].indexOf(t.bon) >= 0, ou, t.bon + ' ne donne pas ' + s); t.faux.forEach(function (f) { veut(DONNE[s].indexOf(f) < 0, ou, f + ' pourrait aussi donner ' + s); }); }
    else { veut(DONNE[t.bon] && DONNE[t.bon].indexOf(s) >= 0, ou, s + ' ne donne pas ' + t.bon); t.faux.forEach(function (f) { veut(DONNE[f].indexOf(s) < 0, ou, s + ' pourrait aussi donner ' + f); }); }
  }
  if (m.id === 'maisons') veut(MAISON[s] === t.bon || MAISON[t.bon] === s, ou, 'mauvaise maison');
  if (m.id === 'repas') {
    if (HERBIVORES.indexOf(s) >= 0) { veut(t.bon === 'foin', ou, 'un herbivore mange du foin'); veut(t.faux.every(function (f) { return ['os', 'biberon', 'miel'].indexOf(f) >= 0; }), ou, 'mauvaise réponse discutable pour un herbivore'); }
    else { veut(MANGE[s] === t.bon, ou, 'mauvais repas'); if (s === 'poule' || s === 'canard') veut(t.faux.indexOf('fleur') < 0, ou, 'fleur discutable'); }
  }
  if (m.id === 'saisons') veut(M.SAISONS.indexOf(t.bon) >= 0 && t.fixe === M.SAISONS, ou, 'saison');
}
// la première aide existe pour chaque erreur possible, explique (plus de trois mots) et ne nomme pas la bonne réponse
function nu(x) { return ' ' + String(M.NOMS[x] || x).toLowerCase().replace(/^(les?|la|du|des|en|au|un|une) |^l’/, '').replace(/[.,;:?!]/g, ' ').trim() + ' '; }
function aides(t, ou, m, faux) {
  faux.forEach(function (f) {
    var a = M.piste(m.id, t, f);
    if (!veut(typeof a === 'string' && /[.!?]$/.test(a) && a.split(' ').length > 3, ou, 'pas d’aide quand on touche « ' + f + ' »')) return;
    if (m.id === 'trouve' || m.id === 'panier' || typeof t.bon !== 'string') return;
    veut((' ' + a.toLowerCase().replace(/[.,;:?!«»]/g, ' ').replace(/ l’/g, ' ') + ' ').indexOf(nu(t.bon)) < 0, ou, 'l’aide pour « ' + f + ' » donne la réponse : ' + a);
    veut(a !== t.fait, ou, 'la première aide répète l’explication finale');
  });
}
function rangement(t, ou, m) {
  aides(t, ou, m, m.bacs.map(function (b) { return b.id; }).filter(function (b) { return b !== t.bon; }));
  veut(m.bacs && m.bacs.some(function (b) { return b.id === t.bon; }), ou, 'bac inconnu : ' + t.bon);
  veut(D.existe(t.id), ou, 'dessin inconnu : ' + t.id); veut(typeof t.mot === 'string' && t.mot.length > 2, ou, 'étiquette manquante');
  veut(typeof t.fait === 'string' && /[.!]$/.test(t.fait), ou, 'explication manquante'); veut(typeof t.texte === 'string' && t.texte.length > 5, ou, 'consigne manquante');
  if (m.id === 'parties') veut(ORGANE[t.id] === t.bon, ou, t.id + ' : ' + t.bon);
  if (m.id === 'panier') veut(RAYON[t.id] === t.bon, ou, t.id + ' n’est pas dans ' + t.bon);
  if (m.id === 'recoltes') veut(MOIS[t.id] && MOIS[t.id].every(function (mo) { return SAISON_DU_MOIS[mo] === t.bon; }), ou, t.id + ' ne se récolte pas seulement en ' + t.bon);
}
/* la série difficile : chaque calcul est refait autrement (en comptant pas à pas, sans reprendre la formule du jeu) */
function fois(n, f) { for (var i = 0; i < n; i++) f(i); }
function plein(total, part) { var n = 0; while (total >= part) { total -= part; n++; } return n; }
var REFAIT = {
  rangs: function (d) { var n = 0; fois(d.r, function () { fois(d.a, function () { n++; }); }); return n - d.v; },
  caisses: function (d) { var n = 0; fois(d.n, function () { n += d.p; }); return n % d.c ? -1 : plein(n, d.c); },
  sachets: function (d) { return plein(d.n, d.s); },
  oeufs: function (d) { var n = 0; fois(d.s, function () { fois(d.p, function () { n += d.o; }); }); return n % d.b ? -1 : plein(n, d.b); },
  cloture: function (d) { var n = 0; for (var x = 0; x < d.L + 2; x++) for (var y = 0; y < d.l + 2; y++) { var b = (x === 0 || x > d.L) + (y === 0 || y > d.l); if (b === 1) n++; } return n - d.p; },
  aire: function (d) { var n = 0; fois(d.L, function () { fois(d.l, function () { n++; }); }); return n; },
  poteaux: function (d) { var p = {}; for (var x = 0; x <= d.L; x += d.e) { p[x + ',0'] = 1; p[x + ',' + d.l] = 1; } for (var y = 0; y <= d.l; y += d.e) { p['0,' + y] = 1; p[d.L + ',' + y] = 1; } return Object.keys(p).length; },
  largeur: function (d) { return plein(d.A, d.L) * d.L === d.A ? plein(d.A, d.L) : -1; },
  troupeau: function (d) { var n = 0; fois(d.b, function () { n += d.t / d.a; }); return n; },
  stock: function (d) { var j = 0, s = d.s; while (s > 0) { fois(d.n, function () { s -= d.r; }); j++; } return s === 0 ? j : -1; },
  melange: function (d) { var ble = 0, mais = 0; while (ble + mais < d.T) { ble += d.a; mais += d.b; } return ble + mais === d.T ? ble : -1; },
  eau: function (d) { var n = 0; fois(d.v, function () { n += d.l; }); fois(d.m, function () { n += d.w; }); return n; },
  monnaie: function (d) { var r = 50; fois(d.a, function () { r -= d.pa; }); fois(d.b, function () { r -= d.pb; }); return r > 0 ? r : -1; },
  kilo: function (d) { return d.t * d.b / d.a; },
  benefice: function (d) { var n = -d.c - d.e; fois(d.n, function () { n += d.p; }); return n; },
  remise: function (d) { return d.p * (100 - d.r) / 100; },
  camions: function (d) { var n = 0; fois(d.h, function () { n += d.t; }); return n % d.c ? -1 : plein(n, d.c); },
  farine: function (d) { return d.b * 3 / 4; },
  pains: function (d) { var n = 0; fois(d.s, function () { fois(d.m, function () { n += d.p; }); }); return n - d.u; },
  comte: function (d) { var n = 0; fois(d.j, function () { fois(d.v, function () { n += d.l; }); }); return n / d.f; },
  beurre: function (d) { return d.L * 1000 / d.r / d.g; },
  retour: function (d) { var an = d.a, i = d.i, n = 0; for (;;) { an++; i = (i + 1) % 4; if (i === d.j && ++n === d.fois) return an; } },
  moyenne: function (d, s) { return M.somme(s.tableau.v[s.l]) / 4; }, barres: function (d, s) { return M.somme(s.barres.v) / 4; },
  colonne: function (d, s) { var n = 0; s.tableau.v.forEach(function (l) { n += l[s.c] * d.kg; }); return n; },
  ecart: function (d, s) { return s.tableau.v[d.a].reduce(function (n, x, j) { return n + x - s.tableau.v[d.b][j]; }, 0); },
  objectif: function (d, s) { var n = 0, t = M.somme(s.tableau.v[s.l]); while ((t + n) / 5 < d.m) n++; return n; }
};
function calcul(t, ou) {
  var s = t.sujet, k = t.d && t.d.k;
  if (!veut(!!REFAIT[k], ou, 'calcul inconnu : ' + k)) return;
  veut(REFAIT[k](t.d, s) === t.bon, ou, k + ' : réponse ' + t.bon + ', recalculée ' + REFAIT[k](t.d, s));
  veut(t.bon > 0 && t.bon < 100000 && t.bon % 1 === 0, ou, k + ' : réponse impossible à taper : ' + t.bon);
  veut(t.fait.replace(/\u00a0/g, '').indexOf(String(t.bon)) >= 0, ou, k + ' : l’explication ne donne pas ' + t.bon + ' : ' + t.fait);
  veut(/[.!]$/.test(t.fait) && /[.!?]$/.test(t.aide) && t.aide.length > 25, ou, k + ' : aide ou explication');
  veut(!t.pieges[t.bon], ou, k + ' : la bonne réponse est un piège');
  veut(!/undefined|NaN|null/.test(JSON.stringify([t.texte, t.fait, t.aide, t.pieges])), ou, k + ' : texte abîmé');
  (s.fiche || []).forEach(function (x) { veut(D.existe(x[0]) && x[1] && String(x[2]).length, ou, 'fiche : ' + x); });
  if (s.champ) veut(D.existe(s.champ.animal), ou, 'animal inconnu');
}
function ronde(t, ou) {
  var i = t.d.i, n = t.d.n; while (n) { i = (i + (n > 0 ? 1 : 3)) % 4; n += n > 0 ? -1 : 1; }
  veut(t.d.ordre[i] === t.bon && t.sujet.ronde[t.sujet.ici] === t.d.ordre[t.d.i], ou, 'rotation : ' + t.bon + ', attendu ' + t.d.ordre[i]);
  veut(t.faux.length === 3 && t.fait.length > 20, ou, 'rotation : choix');
}
var ORGANE = { carotte: 'racine', radis: 'racine', betterave: 'racine', salade: 'feuille', chou: 'feuille', poireau: 'feuille', endive: 'feuille', tomate: 'fruit', citrouille: 'fruit', melon: 'fruit', poire: 'fruit', petitspois: 'graine', ble: 'graine', mais: 'graine', tournesol: 'graine' };
function sousSuite(petite, grande) { var i = 0; grande.forEach(function (x) { if (x === petite[i]) i++; }); return i === petite.length; }
function rangee(t, ou, m) {
  veut(t.suite.length >= 3 && distincts(t.suite), ou, 'suite trop courte ou avec un doublon');
  t.suite.forEach(function (v) { veut(D.existe(v), ou, 'dessin inconnu : ' + v); veut(!!((t.legendes && t.legendes[v]) || M.NOMS[v]), ou, 'légende inconnue : ' + v); });
  veut(typeof t.fait === 'string' && /[.!]$/.test(t.fait), ou, 'explication manquante');
  veut(typeof t.aide === 'string' && t.aide.length > 20, ou, 'première aide manquante');
  if (m.id === 'chaines') t.suite.forEach(function (v, i) { if (i) veut((CHAINES[t.suite[i - 1]] || []).indexOf(v) >= 0, ou, v + ' ne mange pas ' + t.suite[i - 1]); });
  else veut(ORDRES.some(function (o) { return sousSuite(t.suite, o); }), ou, 'ordre inconnu : ' + t.suite.join(' → '));
}
function tableau(t, sorte, ou) {
  var s = t.sujet, attendu, T = s.tableau, b = s.barres;
  if (sorte === 'lecture') attendu = String(T.v[s.l][s.c]);
  if (sorte === 'jour') attendu = T.jours[M.unique(T.v[s.l])];
  if (sorte === 'produit') { var col = T.v.map(function (l) { return l[s.c]; }); attendu = 'les ' + T.produits[M.unique(col)].nom; }
  if (sorte === 'total') attendu = String(M.somme(T.v[s.l]));
  if (sorte === 'ecart') { attendu = String(T.v[s.deux[0]][s.c] - T.v[s.deux[1]][s.c]); veut(+attendu > 0, ou, 'écart nul ou négatif'); }
  if (sorte === 'barres') attendu = String(b.v[b.c]);
  if (sorte === 'creux') { attendu = b.noms[M.unique(b.v, 1)]; veut(b.v.filter(function (x) { return x === Math.min.apply(null, b.v); }).length === 1, ou, 'deux barres les plus courtes'); }
  veut(attendu === t.bon, ou, 'réponse ' + t.bon + ', attendu ' + attendu);
  veut(t.faux.length === 3 && distincts(t.faux.concat([t.bon])), ou, 'cartes en double : ' + t.bon + ' / ' + t.faux.join(', '));
  (T ? [].concat.apply([], T.v) : b.v).forEach(function (x) { veut(x >= 1 && x <= 12, ou, 'nombre hors du diagramme : ' + x); });
}

[4, 7, 9].forEach(function (age) {
  var liste = M[age];
  console.log('série ' + age + ' : ' + liste.length + ' missions');
  veut(liste.length >= 8, age + ' ans', 'moins de 8 missions');
  veut(distincts(liste.map(function (m) { return m.id; })), age + ' ans', 'deux missions du même nom');
  liste.forEach(function (m, i) {
    var avant = soucis, manches = m.manches(), nb = 0;
    veut(D.existe(m.icone), m.id, 'icône inconnue'); veut(M.SAISONS.indexOf(m.saison) >= 0, m.id, 'saison inconnue'); veut(!!m.bilan && !!m.titre, m.id, 'titre ou bilan manquant');
    veut(manches.length >= m.but, m.id, 'il faut ' + m.but + ' réussites mais il n’y a que ' + manches.length + ' manches');
    manches.forEach(function (src, k) {
      var tirages = src.gen ? (src.sorte === 'variante' ? 40 : 3000) : 1;
      for (var r = 0; r < tirages; r++) {
        var t = src.gen ? src.gen() : src, ou = m.id + ' n°' + (k + 1) + (src.gen ? ' (' + src.sorte + ')' : '');
        nb++;
        if (t.type === 'choix') { choix(t, ou, m); if (t.sujet && t.sujet.ronde) ronde(t, ou); else if (src.gen && src.sorte !== 'variante') tableau(t, src.sorte, ou); }
        else if (t.type === 'calcul') calcul(t, ou);
        else if (t.type === 'tri') rangement(t, ou, m);
        else if (t.type === 'ordre') rangee(t, ou, m);
        else souci(ou, 'type inconnu');
        if (soucis - avant > 5) return;
      }
    });
    vus += nb;
    console.log((soucis === avant ? '  ok    ' : '  ECHEC ') + (i + 1) + '. ' + m.titre + ' : ' + manches.length + ' manches, ' + m.but + ' réussites du premier coup demandées' + (nb > manches.length ? ' (' + nb + ' tirages vérifiés)' : ''));
  });
});
// tous les noms affichés ont un dessin
Object.keys(M.NOMS).forEach(function (k) { veut(D.existe(k), 'noms', 'pas de dessin pour ' + k); });
console.log(soucis ? soucis + ' souci(s).' : 'Tout est bon : ' + vus + ' manches vérifiées.');
process.exit(soucis ? 1 : 0);
