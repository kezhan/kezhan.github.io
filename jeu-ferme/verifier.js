// node verifier.js : relit toutes les missions. Chaque manche doit avoir une bonne réponse, une seule, des dessins qui existent,
// et aucune « mauvaise » réponse qui serait vraie d'après les tables de faits ci-dessous. Sort avec le code 1 au moindre souci.
'use strict';
var D = require('./dessins.js'), M = require('./missions.js');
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
  if (m.id === 'panier') veut(RAYON[t.id] === t.bon, ou, t.id + ' n’est pas dans ' + t.bon);
  if (m.id === 'recoltes') veut(MOIS[t.id] && MOIS[t.id].every(function (mo) { return SAISON_DU_MOIS[mo] === t.bon; }), ou, t.id + ' ne se récolte pas seulement en ' + t.bon);
}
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

[4, 7].forEach(function (age) {
  var liste = M[age];
  console.log(age + ' ans : ' + liste.length + ' missions');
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
        if (t.type === 'choix') { choix(t, ou, m); if (src.gen && src.sorte !== 'variante') tableau(t, src.sorte, ou); }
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
