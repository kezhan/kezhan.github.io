// node verifier.js : contrôle toutes les données de La pizzeria des fractions, et prouve que chaque défi a une solution juste.
// Pour chaque activité, on tire 400 séries de défis (les graines 0 à 399) et, pour chaque défi :
//   - l'état de départ ne gagne pas ; Fractions.resoudre donne un état que Fractions.juge accepte ;
//   - les états voisins (Fractions.faux) sont refusés, chacun avec une aide ;
//   - on refait les comptes à part, sans se fier au jeu : partages qui tombent juste, fractions refaites en nombres décimaux,
//     une seule bonne carte, une seule bonne réponse au choix, commandes servables avec les couteaux offerts, sommes, graduations ;
//   - on relit les textes : espaces insécables devant « ? ! : ; », guillemets, apostrophes, fractions {a/b} bien formées et dicibles.
// On vérifie aussi les dessins (aucun « NaN », aucun emoji, une vignette par activité) et les fichiers de la page.
// (Le jeu lui-même se rejoue dans un navigateur avec node outils/jouer.js.)
'use strict';
var fs = require('fs'), path = require('path');
var F = require('./donnees.js'), D = require('./dessins.js');
var erreurs = [], dites = {}, comptes = {}, NB = '\u00a0', GRAINES = 400, defisVus = 0;
function non(ou, quoi) { if (dites[quoi]) return; dites[quoi] = 1; if (erreurs.length < 80) erreurs.push(ou + ' : ' + quoi); }
function somme(t) { return t.reduce(function (s, x) { return s + x; }, 0); }
function proche(a, b) { return Math.abs(a - b) < 1e-9; }
var DENS = [2, 3, 4, 6, 8], TOUS = [2, 3, 4, 5, 6, 8, 10, 12, 100, 1000];      // TOUS : avec les grandes recettes

/* ───────── les textes ───────── */
function texte(ou, t) {
  if (typeof t !== 'string' || !t.trim()) { non(ou, 'texte vide'); return; }
  if (/'/.test(t)) non(ou, 'apostrophe droite dans « ' + t + ' »');
  if (/[^\u00a0][?!:;]/.test(t.replace(/\{\d+\/\d+\}/g, 'F'))) non(ou, 'il manque une espace insécable devant ? ! : ; dans « ' + t + ' »');
  if (/«[^\u00a0]|[^\u00a0]»/.test(t)) non(ou, 'il manque une espace insécable dans les guillemets de « ' + t + ' »');
  if (/ {2}|^ | $|\u00a0 | \u00a0/.test(t)) non(ou, 'espaces en trop dans « ' + t + ' »');
  if (/undefined|NaN|null|\[object/.test(t)) non(ou, 'texte cassé : « ' + t + ' »');
  if (/["<>]/.test(t)) non(ou, 'caractère interdit dans « ' + t + ' »');
  var m, re = /\{([^}]*)\}/g;
  while ((m = re.exec(t))) {
    var q = /^(\d+)\/(\d+)$/.exec(m[1]);
    if (!q) non(ou, 'fraction mal écrite : ' + m[0]);
    else if (TOUS.indexOf(+q[2]) < 0 || +q[1] < 1 || +q[1] > 999) non(ou, 'fraction que la voix ne sait pas dire : ' + m[0]);
  }
  var v = F.voix(t), h = F.html(t);
  if (/[{}]|\d\/\d|undefined/.test(v)) non(ou, 'la voix lirait mal « ' + v + ' »');
  if (/[{}]/.test(h) || (h.match(/<span/g) || []).length !== (h.match(/<\/span>/g) || []).length) non(ou, 'fraction mal affichée dans « ' + t + ' »');
  if (!/[.!?…]$/.test(t.replace(/\{\d+\/\d+\}$/, '.'))) non(ou, 'pas de ponctuation finale : « ' + t + ' »');
}

/* ───────── les mots des fractions ───────── */
(function () {
  var attendu = { '1/2': 'un demi', '3/2': 'trois demis', '1/3': 'un tiers', '2/3': 'deux tiers', '1/4': 'un quart', '3/4': 'trois quarts', '5/6': 'cinq sixièmes', '1/8': 'un huitième', '7/8': 'sept huitièmes' };
  Object.keys(attendu).forEach(function (k) { var p = k.split('/'); if (F.mots(+p[0], +p[1]) !== attendu[k]) non('mots', k + ' se dit « ' + F.mots(+p[0], +p[1]) + ' » au lieu de « ' + attendu[k] + ' »'); });
  if (F.voix('Sers {1/2} de la pizza.') !== 'Sers la moitié de la pizza.') non('voix', '{1/2} de… doit se dire « la moitié de »');
  if (F.voix('{1/4}' + NB + '+' + NB + '{2/4} = {3/4}') !== 'un quart plus deux quarts égale trois quarts') non('voix', 'l’addition se dit mal : ' + F.voix('{1/4}' + NB + '+' + NB + '{2/4} = {3/4}'));
  if (F.html('{3/4}').replace(/<[^>]+>/g, '') !== '34') non('html', 'la fraction en étages est mal construite');
})();

/* ───────── les activités ───────── */
[4, 7].forEach(function (age) {
  var ids = {};
  if (!Array.isArray(F.ACT[age]) || F.ACT[age].length < 6) non('ACT', 'il faut au moins six activités à ' + age + ' ans');
  F.ACT[age].forEach(function (a) {
    if (ids[a.id]) non('ACT', 'activité en double : ' + a.id); ids[a.id] = 1;
    if (!D.icone[a.id]) non('ACT', 'pas de vignette pour ' + a.id);
    if (!a.nom || a.nom.length > 30) non('ACT', 'nom absent ou trop long : ' + a.nom);
    if (/'|[^\u00a0][?!:]/.test(a.nom)) non('ACT', 'typographie du nom : ' + a.nom);
  });
});
(function () {
  if (F.DES[4].length !== F.ACT[4].length) non('DES', 'un âge par activité');
  F.DES[4].forEach(function (x, i, t) { if (i && x <= t[i - 1]) non('DES', 'les âges doivent monter'); });
  // les six marches : chaque activité sur une seule marche, aucune oubliée, et la marche de départ de chaque niveau
  var l = F.MARCHES.slice(1).reduce(function (a, b) { return a.concat(b); }, []), tous = F.liste(7).map(function (a) { return a.id; }), jamais = function () { return false; };
  if (F.MARCHES.length !== 6 || String(F.MARCHES[0]) !== String(F.ACT[4].map(function (a) { return a.id; }))) non('MARCHES', 'six marches, la première est celle de la maternelle');
  if (String(l.slice().sort()) !== String(tous.slice().sort())) non('MARCHES', 'activité oubliée ou en double');
  F.MARCHES.forEach(function (x, m) { if (x.length < 6 || x.length > 9 || F.etape(m).some(function (a) { return !a; })) non('MARCHES', 'marche ' + m + ' mal remplie'); });
  [[4, 0, 0], [4, 3, 0], [4, 5.5, 0], [7, 0, 1], [7, 6.5, 1], [7, 7, 2], [7, 8.2, 3], [7, 9.5, 4], [7, 11, 5], [4, 8, 3]].forEach(function (q) { if (F.marche0(q[0], q[1], jamais) !== q[2]) non('marche0', JSON.stringify(q)); });
  if (F.marche0(7, 7, function (m) { return m === 2; }) !== 3 || F.marche0(4, 5.5, function (m) { return !m; }) !== 1 || F.marche0(7, 12, function () { return true; }) !== 5) non('marche0', 'une marche finie mène à la suivante');
  F.GRANDS.concat(F.NEUVES).forEach(function (a) { if (!D.icone[a.id]) non('GRANDS', 'pas de vignette pour ' + a.id); if (!a.nom || a.nom.length > 30 || /'|[^\u00a0][?!:]/.test(a.nom)) non('GRANDS', 'nom : ' + a.nom); });
})();
var tousIds = F.ACT[4].concat(F.liste(7)).map(function (a) { return a.id; });
if (tousIds.filter(function (x, i) { return tousIds.indexOf(x) !== i; }).length) non('ACT', 'un même nom d’activité aux deux âges');

/* ───────── chaque défi, refait à part ───────── */
var TYPES = { partage: 1, coupe: 1, choisir: 1, juste: 1, recompose: 1, garnir: 1, servir: 1, qcm: 1, ecrire: 1, comparer: 1, quantite: 1, addition: 1, bande: 1, nombre: 1, calcul: 1, reste: 1, ranger: 1 };
function compte(t, v) { return t.filter(function (x) { return x === v; }).length; }
function carteOk(ou, c) {
  if (c.f === 'rond') { if (!F.RONDS[c.sorte] || c.num < 1 || c.num > c.den || 24 % c.den) non(ou, 'carte ronde impossible ' + JSON.stringify(c)); }
  else if (c.f === 'coupe') { if (!F.RONDS[c.sorte] || c.pos < 0 || c.pos > 6) non(ou, 'carte coupée impossible ' + JSON.stringify(c)); }
  else if (c.f === 'partage') {
    if (c.amis.length !== c.parts.length || c.amis.some(function (a) { return !F.AMIS[a]; })) non(ou, 'partage mal formé ' + JSON.stringify(c));
    if (c.amis.filter(function (a, i) { return c.amis.indexOf(a) !== i; }).length) non(ou, 'le même ami deux fois');
    if (c.mode === 'objets') { if (!F.GARN[c.sorte] || c.parts.some(function (p) { return p < 1 || p > 6; })) non(ou, 'partage d’objets impossible ' + JSON.stringify(c)); }
    else if (c.mode === 'parts') { if (!F.RONDS[c.sorte] || somme(c.parts) !== 8 || c.parts.length !== 2) non(ou, 'partage d’un rond impossible ' + JSON.stringify(c)); }
    else non(ou, 'mode de partage inconnu');
  } else non(ou, 'carte inconnue ' + JSON.stringify(c));
}
function controler(ou, d, age, dens) {
  var i, n, S, DENS = dens || [2, 3, 4, 6, 8];
  if (!TYPES[d.type]) { non(ou, 'type inconnu ' + d.type); return; }
  comptes[d.type] = (comptes[d.type] || 0) + 1;
  texte(ou, d.dit); if (d.plus) texte(ou + ' (voix)', d.plus);
  // le départ ne gagne pas, la solution gagne, les voisins perdent avec une aide
  var r0 = F.juge(d, F.init(d)); if (r0.ok) non(ou, 'le défi est gagné avant d’avoir joué ' + JSON.stringify(d));
  var sol = F.resoudre(d), r = F.juge(d, sol);
  if (!r.ok) non(ou, 'la solution est refusée ' + JSON.stringify(d) + ' → ' + JSON.stringify(sol));
  if (r.mot) texte(ou + ' (bravo)', r.mot);
  var fx = F.faux(d); if (fx.length < 2) non(ou, 'pas assez d’erreurs voisines essayées');
  fx.forEach(function (S) { var q = F.juge(d, S); if (q.ok) non(ou, 'une mauvaise réponse est acceptée ' + JSON.stringify(d) + ' ← ' + JSON.stringify(S)); else texte(ou + ' (aide)', q.aide); });

  switch (d.type) {
    case 'partage':
      if (!F.GARN[d.sorte] || d.total % d.amis.length || d.total > (age === 4 ? 10 : 12) || d.amis.length < 2 || d.amis.length > (age === 4 ? 3 : 4)) non(ou, 'partage impossible ' + d.total + ' pour ' + d.amis.length);
      if (d.amis.filter(function (a, i) { return d.amis.indexOf(a) !== i || !F.AMIS[a]; }).length) non(ou, 'amis en double ou inconnus');
      if (d.dit.indexOf(String(d.total)) < 0 || d.dit.indexOf(F.GARN[d.sorte].des) < 0) non(ou, 'la consigne ne dit pas combien il y en a : ' + d.dit);
      d.amis.forEach(function (a, j) { if (compte(sol.lieu, j) !== d.total / d.amis.length) non(ou, 'la solution n’est pas un partage égal'); });
      // un partage inégal mais complet doit être refusé
      S = F.init(d); S.lieu = S.lieu.map(function () { return 0; }); if (F.juge(d, S).ok) non(ou, 'tout donner au même est accepté');
      break;
    case 'coupe':
      if (!F.OBJETS[d.objet] || d.pas !== 7 || d.depart === 3 || d.depart < 0 || d.depart > 6 || !/^[vh]$/.test(d.sens)) non(ou, 'coupe mal réglée ' + JSON.stringify(d));
      if (d.objet === 'baguette' && d.sens !== 'v') non(ou, 'la baguette se coupe en travers');
      if (d.dit.indexOf(F.OBJETS[d.objet].la) < 0) non(ou, 'la consigne ne nomme pas ' + d.objet);
      for (i = 0; i < 7; i++) { S = { pos: i }; if (F.juge(d, S).ok !== (i === 3)) non(ou, 'seul le milieu fait deux moitiés (position ' + i + ')'); }
      break;
    case 'choisir': {
      if (d.cartes.length < 3 || d.cartes.length > 4) non(ou, 'il faut 3 ou 4 cartes');
      d.cartes.forEach(function (c) { carteOk(ou, c); });
      var bonnes = [];
      d.cartes.forEach(function (c, k) {
        var bon;
        if (d.but === 'juste') bon = c.parts.every(function (p) { return p === c.parts[0]; });
        else if (d.but === 'coupe') bon = c.pos === 3;
        else { var b = d.cartes[d.bon]; bon = c.sorte === b.sorte && proche(c.num / c.den, b.num / b.den); }
        if (bon) bonnes.push(k);
      });
      if (bonnes.length !== 1 || bonnes[0] !== d.bon) non(ou, 'il faut une seule bonne carte, la numéro ' + d.bon + ' (trouvé ' + bonnes + ') ' + JSON.stringify(d.cartes));
      if (d.but === 'part') {
        var b = d.cartes[d.bon], v = b.num / b.den;
        if (proche(v, 1) && !/enti/.test(d.dit) || proche(v, 0.5) && !/moitié/.test(d.dit) || !proche(v, 1) && !proche(v, 0.5)) non(ou, 'la consigne ne va pas avec la bonne carte : ' + d.dit);
        if (d.dit.indexOf(F.RONDS[b.sorte].la) < 0 && d.dit.indexOf(F.RONDS[b.sorte].dela) < 0) non(ou, 'la consigne ne nomme pas le bon plat : ' + d.dit);
        if (d.cartes.filter(function (c) { return c.sorte === b.sorte && proche(c.num / c.den, v); }).length !== 1) non(ou, 'deux cartes identiques');
      }
      var vues = d.cartes.map(function (c) { return JSON.stringify(c); });
      if (vues.filter(function (x, k) { return vues.indexOf(x) !== k; }).length) non(ou, 'deux cartes identiques ' + vues.join(' '));
      break;
    }
    case 'juste':
      carteOk(ou, d.carte);
      if (sol.rep !== d.carte.parts.every(function (p) { return p === d.carte.parts[0]; })) non(ou, 'la réponse « juste » ne correspond pas au partage');
      break;
    case 'recompose': {
      if (d.plats.length < 1 || d.plats.length > 2) non(ou, 'un ou deux plats');
      if (d.plats.length === 2 && d.plats[0].sorte === d.plats[1].sorte) non(ou, 'deux plats de la même sorte : on ne peut pas savoir où va une part');
      n = 0; d.plats.forEach(function (p, j) {
        n += p.n; if (!F.RONDS[p.sorte] || 24 % p.n || p.n < 2 || p.n > 4) non(ou, 'plat impossible ' + JSON.stringify(p));
        var ks = d.pieces.filter(function (q) { return q.plat === j; }).map(function (q) { return q.k; }).sort().join('');
        if (ks !== '0123'.slice(0, p.n)) non(ou, 'les parts du plat ' + j + ' ne refont pas un entier (' + ks + ')');
      });
      if (n !== d.pieces.length || n > 8) non(ou, 'trop de parts ou parts orphelines');
      break;
    }
    case 'garnir': {
      n = 0; Object.keys(d.modele).forEach(function (k) { n += d.modele[k]; if (!F.GARN[k] || d.modele[k] < 1 || d.bols.indexOf(k) < 0) non(ou, 'garniture sans bol ou inconnue : ' + k); if (d.vu ? d.modele[k] !== 2 * d.vu[k] || d.bols.length === 1 && (d.dit.indexOf(d.vu[k] + ' ' + F.GARN[k].des) < 0 || !/le double/.test(d.dit)) : d.dit.indexOf(F.GARN[k].de) < 0) non(ou, 'la consigne ne va pas avec ' + k); });
      if (n < 1 || n > 8) non(ou, 'modèle de ' + n + ' garnitures (la pizza a 9 places)');
      if (d.bols.filter(function (k, i) { return d.bols.indexOf(k) !== i; }).length) non(ou, 'deux bols pareils');
      break;
    }
    case 'servir': {
      if (!F.RONDS[d.sorte] || !F.AMIS[d.ami] || d.num < 1 || d.num > d.den || DENS.indexOf(d.den) < 0) non(ou, 'commande impossible ' + JSON.stringify(d));
      var coupes = d.fixe ? [d.fixe] : d.coupes, faisables = coupes.filter(function (c) { return (c * d.num) % d.den === 0; });
      if (!faisables.length) non(ou, 'aucun couteau ne permet de servir ' + d.num + '/' + d.den);
      coupes.forEach(function (c) { if (24 % c) non(ou, 'couteau impossible : ' + c); });
      faisables.forEach(function (c) { var k = c * d.num / d.den; if (!F.juge(d, { n: c, k: k }).ok || !proche(k / c, d.num / d.den)) non(ou, k + '/' + c + ' devrait être accepté'); for (i = 0; i <= c; i++) if (i !== k && F.juge(d, { n: c, k: i }).ok) non(ou, i + '/' + c + ' est accepté à tort'); });
      if (d.fixe && d.fixe === d.den) non(ou, 'fraction équivalente sans changement de parts');
      if (d.modele && (!F.AMIS[d.ami2] || d.ami2 === d.ami)) non(ou, 'il faut deux amis différents');
      if (d.dit.indexOf('{' + d.num + '/' + d.den + '}') < 0 && F.voix(d.dit).indexOf(F.mots(d.num, d.den)) < 0 && !(d.num === 1 && d.den === 2 && /moitié/.test(d.dit))) non(ou, 'la consigne ne dit pas la fraction : ' + d.dit);
      if (d.dit.indexOf(F.AMIS[d.ami].au) < 0 && d.dit.indexOf(F.AMIS[d.ami].du) < 0 && d.dit.toLowerCase().indexOf(F.AMIS[d.ami].le) < 0) non(ou, 'la consigne ne nomme pas l’ami servi : ' + d.dit);
      break;
    }
    case 'qcm': {
      if (d.choix.length < 3) non(ou, 'il faut au moins trois réponses');
      var bons = d.choix.filter(function (c) { return proche(c[0] / c[1], d.num / d.den); });
      if (bons.length !== 1 || d.choix[d.bon][0] !== d.num || d.choix[d.bon][1] !== d.den) non(ou, 'une seule bonne réponse attendue ' + JSON.stringify(d.choix));
      if (d.act === 'motsfrac') {      // refait à partir de la consigne seule
        var ok1 = d.choix.filter(function (c) { var x = /«.(.*).»/.exec(d.dit), h = /(\d+) au numérateur|numérateur est (\d+)/.exec(d.dit), b = /(\d+) au dénominateur|dénominateur est (\d+)/.exec(d.dit); return x ? F.mots(c[0], c[1]) === x[1] : (!h || c[0] === +(h[1] || h[2])) && (!b || c[1] === +(b[1] || b[2])) && (h || b); });
        if (ok1.length !== 1 || ok1[0] !== d.choix[d.bon]) non(ou, 'plusieurs réponses vont avec la consigne ' + d.dit + ' ' + JSON.stringify(d.choix));
      }
      if (d.act === 'complete') { if (d.vue.num + d.num !== d.den || d.vue.den !== d.den || d.dit.indexOf('{' + d.vue.num + '/' + d.den + '}') < 0) non(ou, 'ce qui manque est faux ' + JSON.stringify(d)); break; }
      d.choix.forEach(function (c) { if (c[0] < 1 || c[0] > c[1] && !dens || DENS.indexOf(c[1]) < 0) non(ou, 'réponse proposée illisible ' + c); });
      if (d.vue.num !== d.num || d.vue.den !== d.den) non(ou, 'le dessin ne montre pas la fraction demandée');
      if (d.vue.f === 'mot') { if (!proche(+d.vue.t.replace(',', '.'), d.num / d.den) || d.dit.indexOf(d.vue.t) < 0) non(ou, 'le nombre à virgule n’est pas le bon ' + JSON.stringify(d)); }
      break;
    }
    case 'nombre': {        // refait à partir de la consigne seule
      var nbs = (d.dit.replace(/\{[^}]*\}/g, '').match(/\d+/g) || []).map(Number), fra = /\{(\d+)\/(\d+)\}/.exec(d.dit), v = -1;
      if (d.act === 'combien' || d.act === 'paquets') v = nbs[0] / nbs[1];
      else if (d.act === 'moitienb') v = /la moitié/.test(d.dit) ? nbs[0] / 2 : /dans chaque assiette/.test(d.dit) ? 2 * nbs[0] : -1;
      else if (/entières|entiers/.test(d.dit)) { v = 0; for (n = +fra[1]; n >= +fra[2]; n -= +fra[2]) v++; }
      else if (/%/.test(d.dit)) { v = nbs[0] * nbs[1] / 100; if (/de moins/.test(d.dit)) v = nbs[0] - v; }
      else if (fra) v = nbs[0] / +fra[2] * +fra[1];
      if (v !== Math.round(v) || v < 1 || v > 999 || d.rep !== v) non(ou, 'la réponse devrait être ' + v + ' : ' + JSON.stringify(d));
      for (i = 0; i <= 999; i++) if (F.juge(d, { haut: String(i), bas: '' }).ok !== (i === v)) non(ou, i + ' est mal jugé');
      if (d.vue.f === 'plats' && (d.vue.t > 30 || d.vue.t % d.vue.n || d.vue.t !== (d.vue.servi ? v : nbs[0]) || (d.act === 'combien' || d.act === 'moitienb') && d.vue.n !== (nbs[1] || 2) || d.act === 'paquets' && (d.vue.n !== v || !d.vue.secret))) non(ou, 'le dessin ne va pas avec la consigne ' + JSON.stringify(d));
      if (d.total && (d.vue.total !== d.total || !proche(d.vue.num / d.vue.den, /%/.test(d.dit) ? nbs[1] / 100 : fra[1] / fra[2]))) non(ou, 'le dessin ne va pas avec la consigne');
      break;
    }
    case 'calcul': {
      var fs_ = (d.dit.match(/\{\d+\/\d+\}/g) || []).map(function (x) { return x.slice(1, -1).split('/').map(Number); }), w = NaN, u = d.vue;
      if (/^(addquart|sommegrande|partsdiff)$/.test(d.act) && Math.max(fs_[0][1], fs_[1][1]) % Math.min(fs_[0][1], fs_[1][1])) non(ou, 'un dénominateur doit être un multiple de l’autre : ' + d.dit);
      if (d.act === 'complete') { w = 1 - fs_[0][0] / fs_[0][1]; if (String([u.num, u.den]) !== String(fs_[0])) non(ou, 'le dessin ne va pas avec la consigne'); }
      else if (d.act === 'mesure') w = u.num / u.den;
      else if (d.act === 'egales') { w = fs_[0][0] / fs_[0][1]; if (!d.exact || d.den % fs_[0][1] || d.den <= fs_[0][1] || d.dit.indexOf('des ' + F.PARTS[d.den]) < 0) non(ou, 'égalité mal posée ' + d.dit); }
      else if (d.act === 'dixiemes') { w = fs_.length === 2 ? fs_[0][0] / fs_[0][1] + fs_[1][0] / fs_[1][1] : fs_.length ? fs_[0][0] / fs_[0][1] : u.num / u.den; if (!proche(u.num / u.den, w)) non(ou, 'le gâteau dessiné n’est pas le bon'); if (/avec des/.test(d.dit) && (!d.exact || d.dit.indexOf('des ' + F.PARTS[d.den]) < 0)) non(ou, 'la consigne ne dit pas les parts'); }
      else if (d.act === 'fois') { w = +/fait (\d+)/.exec(d.dit)[1] * fs_[0][0] / fs_[0][1]; if (u.n !== d.fois || String([u.num, u.den]) !== String(fs_[0]) || /\{1\/2\}/.test(d.dit)) non(ou, 'le dessin ne va pas avec la consigne'); }
      else if (d.act === 'milliemes') w = fs_.length ? fs_[0][0] / fs_[0][1] : +/verse (\d+)/.exec(d.dit)[1] / 1000;
      else if (/^(partsdiff|addquart|sommegrande)$/.test(d.act)) w = /\u2212/.test(d.dit) ? fs_[0][0] / fs_[0][1] - fs_[1][0] / fs_[1][1] : fs_[0][0] / fs_[0][1] + fs_[1][0] / fs_[1][1];
      else if (d.act === 'morceau') { w = fs_[0][0] / fs_[0][1] * fs_[1][0] / fs_[1][1]; if (String(u.a) !== String(fs_[0]) || String(u.b) !== String(fs_[1])) non(ou, 'le gâteau dessiné n’est pas celui de la consigne'); }
      else if (d.act === 'simple') { w = fs_[0][0] / fs_[0][1]; if (/Simplifie/.test(d.dit) && F.pgcd(d.num, d.den) !== 1) non(ou, 'pas la plus simple'); if (!d.exact || d.den >= fs_[0][1]) non(ou, 'rien à simplifier'); if (!/Simplifie/.test(d.dit) && d.dit.indexOf('des ' + F.PARTS[d.den]) < 0) non(ou, 'la consigne ne dit pas les parts'); }
      else if (d.act === 'plusquun') w = fs_.length ? (/ (une?|deux|trois) (pizza|tarte|gâteau)/.exec(d.dit) ? { un: 1, une: 1, deux: 2, trois: 3 }[RegExp.$1] : NaN) + fs_[0][0] / fs_[0][1] : u.num / u.den;
      if (!proche(w, d.num / d.den) || DENS.indexOf(d.den) < 0) non(ou, 'la réponse devrait valoir ' + w + ' : ' + JSON.stringify(d));
      for (i = 0; i <= 24; i++) for (n = 0; n <= 24; n++) if (F.juge(d, { haut: String(i), bas: String(n) }).ok !== (n > 0 && proche(i / n, w) && (!d.exact || n === d.den))) non(ou, i + '/' + n + ' est mal jugé pour ' + d.dit);
      break;
    }
    case 'ecrire':
      if (d.vue.num !== d.num || d.vue.den !== d.den || d.num < 1 || d.num >= d.den || DENS.indexOf(d.den) < 0) non(ou, 'fraction à écrire impossible ' + JSON.stringify(d));
      if (d.vue.f === 'rond' && !F.RONDS[d.vue.sorte]) non(ou, 'plat inconnu');
      // toute écriture équivalente à un chiffre est acceptée, rien d'autre
      for (i = 0; i <= 9; i++) for (n = 0; n <= 9; n++) if (F.juge(d, { haut: String(i), bas: String(n) }).ok !== (n > 0 && i * d.den === n * d.num)) non(ou, i + '/' + n + ' est mal jugé pour ' + d.num + '/' + d.den);
      break;
    case 'comparer': {
      var g = d.g[0] / d.g[1], dr = d.dr[0] / d.dr[1], bonne = proche(g, dr) ? '=' : g > dr ? 'g' : 'd';
      if (sol.rep !== bonne) non(ou, 'comparaison fausse ' + JSON.stringify(d));
      if (d.g[0] === d.dr[0] && d.g[1] === d.dr[1]) non(ou, 'deux fractions identiques');
      [d.g, d.dr].forEach(function (f) { if (f[0] < 1 || f[0] > f[1] || DENS.indexOf(f[1]) < 0) non(ou, 'fraction impossible ' + f); });
      if (!F.AMIS[d.amis[0]] || !F.AMIS[d.amis[1]] || d.amis[0] === d.amis[1]) non(ou, 'il faut deux amis différents');
      if (bonne === '=' && !/=/.test(d.dit)) non(ou, 'les parts sont égales, et la consigne n’en parle pas : ' + d.dit);
      break;
    }
    case 'quantite': {
      var but = d.total * d.num / d.den;
      if (!F.GARN[d.sorte] || d.total % d.den || d.total > 12 || but < 1 || but >= d.total) non(ou, 'quantité impossible ' + JSON.stringify(d));
      if (compte(sol.sur, true) !== but) non(ou, 'la solution ne met pas ' + but);
      for (i = 0; i <= d.total; i++) { S = F.init(d); for (n = 0; n < i; n++) S.sur[d.total - 1 - n] = true; if (F.juge(d, S).ok !== (i === but)) non(ou, i + ' sur ' + d.total + ' est mal jugé'); }
      if (d.dit.indexOf(String(d.total)) < 0) non(ou, 'la consigne ne dit pas le total');
      var a = F.juge(d, F.init(d)).aide; if (a.indexOf(d.den + ' paquets') < 0 || /par paquet/.test(a)) non(ou, 'l’aide doit dire combien de paquets faire, sans compter à la place de l’enfant : ' + a);
      break;
    }
    case 'addition':
      if (!F.RONDS[d.sorte] || d.a < 1 || d.b < 1 || d.a + d.b > d.den || DENS.indexOf(d.den) < 0) non(ou, 'addition impossible ' + JSON.stringify(d));
      if (d.dit.indexOf('{' + d.a + '/' + d.den + '}') < 0 || d.dit.indexOf('{' + d.b + '/' + d.den + '}') < 0) non(ou, 'la consigne ne montre pas les deux fractions');
      for (i = 0; i <= 16; i++) for (n = 0; n <= 16; n++) if (F.juge(d, { a: d.a, b: d.b, haut: String(i), bas: String(n) }).ok !== (n > 0 && proche(i / n, (d.a + d.b) / d.den))) non(ou, i + '/' + n + ' est mal jugé pour ' + d.a + '/' + d.den + ' + ' + d.b + '/' + d.den);
      if (F.juge(d, { a: d.a - 1, b: d.b, haut: String(d.a + d.b), bas: String(d.den) }).ok) non(ou, 'la somme est acceptée avant d’avoir rassemblé les parts');
      break;
    case 'reste':
      if (!F.RONDS[d.sorte] || d.b < 1 || d.b >= d.a || d.a > d.den || DENS.indexOf(d.den) < 0) non(ou, 'soustraction impossible ' + JSON.stringify(d));
      if (d.dit.indexOf('{' + d.a + '/' + d.den + '}') < 0 || d.dit.indexOf('{' + d.b + '/' + d.den + '}') < 0 || d.dit.toLowerCase().indexOf(F.AMIS[d.ami].le) < 0) non(ou, 'la consigne ne montre pas les deux fractions et l’ami');
      for (i = 0; i <= 16; i++) for (n = 0; n <= 16; n++) if (F.juge(d, { k: d.b, haut: String(i), bas: String(n) }).ok !== (n > 0 && proche(i / n, (d.a - d.b) / d.den))) non(ou, i + '/' + n + ' est mal jugé');
      break;
    case 'ranger': {
      var vs = d.cartes.map(function (c) { return c[0] / c[1]; });
      if (d.cartes.length < 3 || d.cartes.length > 4) non(ou, 'trois ou quatre fractions à ranger');
      vs.forEach(function (x, i) { if (i && x < vs[i - 1]) n = -1; vs.forEach(function (y, j) { if (i < j && proche(x, y)) non(ou, 'deux fractions égales à ranger ' + JSON.stringify(d.cartes)); }); });
      if (n !== -1) non(ou, 'les fractions sont déjà rangées');
      sol.ordre.forEach(function (x, i) { if (i && vs[sol.ordre[i - 1]] >= vs[x]) non(ou, 'la solution n’est pas rangée'); });
      if (d.act === 'ranger' && vs.some(function (x) { return x >= 1; })) non(ou, 'au CE2, des fractions plus petites que 1');
      break;
    }
    case 'bande': {
      var cible = d.num * d.grad / d.den;
      if (cible !== Math.round(cible) || cible < 1 || cible > d.max * d.grad || d.max * d.grad > (d.act === 'droite' ? 12 : 8) || DENS.indexOf(d.den) < 0) non(ou, 'graduation impossible ' + JSON.stringify(d));
      for (i = 0; i <= d.max * d.grad; i++) if (F.juge(d, { pos: i }).ok !== (i === cible)) non(ou, 'la position ' + i + ' est mal jugée');
      if (d.max === 1 && d.num > d.den) non(ou, 'fraction plus grande que la bande');
      break;
    }
  }
  if (age === 4 && /\{\d/.test(d.dit)) non(ou, 'une fraction écrite à 4 ans');
}

[4, 7].forEach(function (age) {
  // les bornes par âge : trois cartes au plus à 4 ans ; les dénominateurs du cycle 2 à 7 ans, et plus d'une unité seulement au dernier défi
  F.ACT[age].forEach(function (a) {
    for (var g = 0; g < 200; g++) F.defis(age, a.id, g).forEach(function (d, k) {
      var ou = age + ' ans, ' + a.id + ', graine ' + g + ', défi ' + (k + 1);
      if (age === 4 && d.cartes && d.cartes.length > 3) non(ou, 'plus de trois cartes');
      if (age === 4 && d.total > 12) non(ou, 'plus de douze choses à partager');
      if (age === 7 && d.den && [2, 3, 4, 5, 6, 8, 10].indexOf(d.den) < 0) non(ou, 'dénominateur hors du cycle 2 : ' + d.den);
      if (age === 7 && d.type === 'bande' && d.num > d.den && k < 4) non(ou, 'plus grand que 1 trop tôt');
    });
  });
  F.ACT[age].forEach(function (a) {
    var varies = {};
    for (var g = 0; g < GRAINES; g++) {
      var ds = F.defis(age, a.id, g), ou = age + ' ans, ' + a.id + ', graine ' + g;
      if (!Array.isArray(ds) || ds.length !== 5) { non(ou, 'il faut cinq défis'); continue; }
      if (JSON.stringify(ds) !== JSON.stringify(F.defis(age, a.id, g))) non(ou, 'la même graine ne redonne pas les mêmes défis');
      ds.forEach(function (d, k) { defisVus++; if (d.k !== k || d.act !== a.id) non(ou, 'défi mal numéroté'); controler(ou + ', défi ' + (k + 1), d, age); varies[JSON.stringify(d)] = 1; });
      var textes = ds.map(function (d) { return JSON.stringify(d).replace(/"k":\d/, ''); });
      if (textes.filter(function (x, i) { return textes.indexOf(x) !== i; }).length) non(ou, 'deux fois le même défi dans une série');
    }
    if (Object.keys(varies).length < 12) non(age + ' ans, ' + a.id, 'pas assez de variété : ' + Object.keys(varies).length + ' défis différents seulement');
  });
});
// les grandes recettes, une marche par année, et les séries plus courtes des trois ans
F.GRANDS.concat(F.NEUVES).forEach(function (a) {
  var varies = {};
  for (var g = 0; g < GRAINES; g++) {
    var ds = F.defis(7, a.id, g), ou = 'grande recette ' + a.id + ', graine ' + g;
    if (ds.length !== 5) non(ou, 'il faut cinq défis');
    ds.forEach(function (d, k) { defisVus++; if (d.k !== k || d.act !== a.id) non(ou, 'défi mal numéroté'); controler(ou + ', défi ' + (k + 1), d, 7, TOUS); if (d.type === 'nombre' || d.type === 'calcul' || d.type === 'qcm') { texte(ou + ' (mot)', d.mot); texte(ou + ' (aide)', d.aide); } if (F.MARCHES[1].indexOf(a.id) >= 0 && /\{\d/.test(d.dit + F.juge(d, F.resoudre(d)).mot + F.faux(d).map(function (S) { return F.juge(d, S).aide; }))) non(ou, 'au CP, aucune fraction écrite'); varies[JSON.stringify(d)] = 1; });
    var t = ds.map(function (d) { return d.type === 'comparer' ? String([d.g, d.dr].map(String).sort()) : d.type + (d.total || '') + [d.amis && d.amis.length, d.a, d.b, d.den, d.num, d.grad] + JSON.stringify(d.cartes || d.modele || '') + JSON.stringify(d.vue); }); if (t.some(function (x, i) { return t.indexOf(x) !== i; })) non(ou, 'deux fois le même défi : ' + t.join(' '));
  }
  if (Object.keys(varies).length < 12) non(a.id, 'pas assez de variété');
});
F.ACT[4].forEach(function (a) {
  for (var g = 0; g < GRAINES; g++) {
    var ds = F.defis(4, a.id, g, 3), ou = '3 ans, ' + a.id + ', graine ' + g; if (ds.length !== 3) non(ou, 'trois défis à trois ans');
    ds.forEach(function (d, k) { defisVus++; if (d.k !== k) non(ou, 'défi mal numéroté'); if (d.type === 'choisir') { if (d.cartes.length !== 2) non(ou, 'deux cartes à trois ans'); d = JSON.parse(JSON.stringify(d)); if (F.valeurCarte(d.cartes[0]) === F.valeurCarte(d.cartes[1])) non(ou, 'deux bonnes cartes'); var b = d.cartes[d.bon]; if (d.but === 'juste' ? !F.partageJuste(b) : d.but === 'coupe' ? b.pos !== 3 : !proche(b.num / b.den, /moitié/.test(d.dit) ? 0.5 : 1)) non(ou, 'la bonne carte n’est pas la bonne'); } else controler(ou + ', défi ' + (k + 1), d, 4); });
    if (JSON.stringify(F.defis(4, a.id, g, 6)) !== JSON.stringify(F.defis(4, a.id, g))) non(ou, 'au-dessus de quatre ans, les défis de toujours');
  }
});
Object.keys(TYPES).forEach(function (t) { if (!comptes[t]) non('types', 'aucun défi de type ' + t); });

/* ───────── les dessins ───────── */
(function () {
  function bon(ou, s) {
    if (typeof s !== 'string' || !s) { non(ou, 'dessin vide'); return; }
    if (/NaN|undefined|Infinity/.test(s)) non(ou, 'dessin cassé (NaN ou undefined)');
    if (/<image|href=|url\(http/.test(s)) non(ou, 'le dessin appelle une image extérieure');
    if ((s.match(/<g[ >]/g) || []).length !== (s.match(/<\/g>/g) || []).length) non(ou, 'balises <g> mal fermées');
  }
  Object.keys(D.icone).forEach(function (k) { bon('vignette ' + k, D.icone[k]); if (tousIds.indexOf(k) < 0) non('vignette ' + k, 'vignette sans activité'); });
  bon('porte 4', D.porte[4]); bon('porte 7', D.porte[7]);
  ['', 'joie', 'triste'].forEach(function (h) { bon('Pipo ' + h, D.pipo(h)); bon('Pipo en entier', D.pipoGrand(h)); Object.keys(F.AMIS).forEach(function (a) { bon('tête ' + a, D.tete(a, 50, 50, 80, h)); }); });
  Object.keys(F.RONDS).concat('nature').forEach(function (s) {
    if (!D.RECETTE[s]) { non('recette', 'pas de recette pour ' + s); return; }
    [1, 2, 3, 4, 6, 8].forEach(function (k) { bon(s + ' en ' + k, D.rond(s, 100, 100, 80, k)); for (var i = 0; i < k; i++) bon(s + ' part', D.part(s, 100, 100, 80, i, k, 3)); });
    bon(s + ' morceau', D.morceau(s, 100, 100, 80, -2, 0.4)); bon(s + ' coupé', D.coupe(s === 'nature' ? 'pizza' : s, 0, 0, 100, 100, 'v', 0.4, 10));
  });
  Object.keys(F.GARN).forEach(function (s) { bon('garniture ' + s, D.garn(s, 10, 10, 30)); });
  Object.keys(F.OBJETS).forEach(function (s) { bon('objet ' + s, D.objet(s, 0, 0, 200, s === 'baguette' ? 44 : 120)); bon('objet coupé ' + s, D.coupe(s, 0, 0, 200, 120, 'h', 0.5, 12)); });
  bon('barre', D.barre(0, 0, 300, 50, 8, function (i) { return i < 3; }, 'choco')); bon('pizza longue', D.barre(0, 0, 300, 50, 4, function (i) { return i < 3; }, 'pizza'));
  bon('fraction', D.frac(50, 50, 3, 4, 30)); bon('roulette', D.roulette(50, 50, 80)); bon('couteau', D.couteau(0, 0, 0, 100, 10)); bon('assiette', D.assiette(50, 50, 40) + D.planche(50, 50, 40) + D.traits(50, 50, 40, 8) + D.bol(0, 0, 100, 60));
})();

/* ───────── les fichiers de la page ───────── */
(function () {
  var ici = __dirname, html = fs.readFileSync(path.join(ici, 'index.html'), 'utf8');
  ['style.css', 'donnees.js', 'dessins.js', 'jeu.js'].forEach(function (f) { if (html.replace(/\?v=\w+"/g, '"').indexOf('"' + f + '"') < 0) non('index.html', f + ' n’est pas chargé'); if (!fs.existsSync(path.join(ici, f))) non('fichiers', f + ' manque'); });
  if (html.indexOf('../cartes/paquet.js') < 0) non('index.html', 'paquet.js n’est pas chargé');
  if (html.indexOf('href="../jeux/"') < 0) non('index.html', 'pas de retour vers ../jeux/');
  if (!/lang="fr"/.test(html) || !/Baloo\+2/.test(html)) non('index.html', 'langue ou police');
  var emoji = /[\u{1F000}-\u{1FAFF}\u{2600}-\u{27BF}\u{FE0F}]/u;
  ['index.html', 'style.css', 'donnees.js', 'dessins.js', 'jeu.js'].forEach(function (f) {
    var t = fs.readFileSync(path.join(ici, f), 'utf8'), sans = t.replace(/[★✓✗]/g, '');
    if (emoji.test(sans)) non(f, 'un emoji s’est glissé dans le fichier');
    if (/<img|\.png|\.gif|\.webp/.test(t)) non(f, 'image extérieure');
  });
  var css = fs.readFileSync(path.join(ici, 'style.css'), 'utf8'), js = fs.readFileSync(path.join(ici, 'jeu.js'), 'utf8');
  if (!/prefers-reduced-motion/.test(css) || !/prefers-reduced-motion/.test(js)) non('mouvement', 'prefers-reduced-motion n’est pas respecté');
  if (!/speechSynthesis/.test(js) || !/fr-FR/.test(js)) non('voix', 'pas de voix française');
  if (!/Paquet\.donner/.test(js) || !/localStorage/.test(js)) non('jeu.js', 'paquets ou mémoire absents');
  Object.keys(TYPES).forEach(function (t) { if (!new RegExp('T\\.' + t + ' = ').test(js)) non('jeu.js', 'pas de contrôleur pour ' + t); });
  // les phrases fixes du jeu : même typographie que les défis
  var m, re = /'((?:[^'\\]|\\.)*[a-zéèà’]{3} (?:[^'\\]|\\.)*)'/g, fixes = 0;
  while ((m = re.exec(js))) {
    var t = m[1].replace(/\\u00a0/g, NB);
    if (/[<>=(){}\[\]]|^ | $|  /.test(t) || t.length < 12) continue;
    fixes++;
    if (/[^\u00a0][?!:;]/.test(t)) non('jeu.js', 'espace insécable manquante dans « ' + t + ' »');
  }
  if (fixes < 8) non('jeu.js', 'phrases fixes introuvables (' + fixes + ')');
  if (fs.existsSync(path.join(ici, 'apercu.jpg'))) {
    var b = fs.readFileSync(path.join(ici, 'apercu.jpg')), i = 2, w = 0, h = 0;
    while (i < b.length) { if (b[i] !== 0xFF) break; var mk = b[i + 1], len = b.readUInt16BE(i + 2); if (mk >= 0xC0 && mk <= 0xC3) { h = b.readUInt16BE(i + 5); w = b.readUInt16BE(i + 7); break; } i += 2 + len; }
    if (w !== 640 || h !== 360) non('apercu.jpg', 'doit mesurer 640 x 360 (trouvé ' + w + ' x ' + h + ')');
  } else non('apercu.jpg', 'l’aperçu manque');
})();

/* ───────── le bilan ───────── */
console.log(F.GRANDS.length + ' grandes recettes, ' + F.NEUVES.length + ' activités de plus ; six marches : ' + F.MARCHES.map(function (m) { return m.length; }).join(', '));
var nb = F.ACT[4].length + F.ACT[7].length;
console.log(nb + ' activités (' + F.ACT[4].length + ' à 4 ans, ' + F.ACT[7].length + ' à 7 ans), ' + defisVus + ' défis rejoués sur ' + GRAINES + ' graines');
console.log(Object.keys(comptes).map(function (k) { return k + ' ' + comptes[k]; }).join(', '));
if (erreurs.length) { console.log('\n' + erreurs.length + ' défaut' + (erreurs.length > 1 ? 's' : '') + ' :'); erreurs.forEach(function (e) { console.log(' - ' + e); }); process.exit(1); }
console.log('Tout est juste : chaque défi a une solution acceptée, et les mauvaises réponses voisines sont refusées avec une aide.');
