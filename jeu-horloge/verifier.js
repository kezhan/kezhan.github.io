// node jeu-horloge/verifier.js : toutes les missions de l'horloge, aux six marches. L'heure écrite, l'heure dite, l'étiquette et la réponse
// attendue doivent dire la même chose ; les durées sont recomptées ; les images se rangent d'une seule façon ; et l'on tire 4 000 journées
// pour vérifier que le temps n'y recule jamais. Sort avec le code 1 si quelque chose ne passe pas.
'use strict';
var fs = require('fs'), path = require('path'), vm = require('vm');
var source = fs.readFileSync(path.join(__dirname, 'jeu.js'), 'utf8').replace(/\r/g, '');
var n = 0, soucis = [];
function verif(ok, t) { n++; if (!ok && soucis.indexOf(t) < 0) soucis.push(t); }
function uniques(t) { return new Set(t).size === t.length; }
function morceau(debut, fin) { var a = source.indexOf(debut), b = source.indexOf(fin, a); if (a < 0 || b < 0) { console.log('  ECHEC jeu.js a changé : je ne trouve plus « ' + (a < 0 ? debut : fin) + ' »'); process.exit(1); } return source.slice(a, b); }

// On prend dans le jeu les images, l'heure en mots, les missions et le tirage, sans l'écran.
var J = vm.runInNewContext('var lutin = function () { return ""; }, memo = { fini: { 4: 0, 7: 0 } };' + morceau('var mod =', 'var lerp') + morceau('var ICONES', '\nfunction ') + morceau('function etatMaison', 'var montre') + morceau('var NOMS =', '/* ───────────────────────── sons et voix') +
  ';({ ICONES: ICONES, etatMaison: etatMaison, enMots: enMots, enChiffres: enChiffres, MOMENTS: MOMENTS, M4: M4, M7: M7, tirer: tirer, memo: memo })', { Math: Math, Object: Object, HorlogeGrands: require('./grands.js') });

var S = require('./outils/solution.js'), nu = S.nu, lire = S.lire;
function texte(t, ou) {
  var x = nu(t); if (!x.trim() || t == null) { verif(false, ou + ' : texte vide'); return; }
  verif(x === x.trim() && !/ {2}|\b(?:undefined|null|NaN)\b|\[object|�|[<>{}\\]|'|\.\.\./.test(x), ou + ' : signe étrange dans « ' + x + ' »');
  verif(!/[^\s!?…][!?;:»]|«\S/.test(x), ou + ' : espace oubliée dans « ' + x + ' »');
}

// toutes les heures d'une phrase, écrites en mots ou en chiffres
function heures(t) {
  var re = /(?:midi|minuit|(?:\d+|une|deux|trois|quatre|cinq|six|sept|huit|neuf|dix|onze) heures?)(?: (?:moins le quart|moins vingt-cinq|moins vingt|moins dix|moins cinq|et quart|et demie?|vingt-cinq|vingt|dix|cinq)(?![a-zà-ÿ]))?/gi;
  return (nu(t).match(re) || []).map(function (x) { return lire(x.toLowerCase()); });
}
for (var t = 0; t < 1440; t += 5) { verif(lire(J.enMots(t)) === t % 720, 'l’heure ' + t + ' min se dit « ' + J.enMots(t) + ' »'); verif(J.enChiffres(t) === (Math.floor(t / 60) % 12 || 12) + ' h ' + String(t % 60).padStart(2, '0'), 'l’heure ' + t + ' min s’écrit « ' + J.enChiffres(t) + ' »'); }

Object.keys(J.MOMENTS).forEach(function (k) { texte(J.MOMENTS[k].nom, k); verif(!!J.ICONES[k], 'image manquante ' + k); });
// ce que fait la maison des lutins à l'heure de chaque image
var VIE = { reveil: ['reveil'], petitdej: ['petitdej'], neige: ['matin'], lutin: ['matin'], midi: ['dejeuner'], luge: ['dejeuner', 'luge'], gouter: ['gouter'], lanterne: ['soir'], sapin: ['soir'], reveillon: ['soir', 'reveillon'], dodo: ['dodo'], perenoel: ['dodo'], train: null };
function auVillage(ic, cible, ou) {
  verif(!!J.ICONES[ic], ou + ' : image manquante ' + ic); verif(ic in VIE, ou + ' : image inconnue ' + ic);
  if (VIE[ic]) verif(VIE[ic].indexOf(J.etatMaison((cible % 1440) / 60)) >= 0, ou + ' : à cette heure-là, le village montre « ' + J.etatMaison((cible % 1440) / 60) + ' »');
}
function ordre(m, ou, age) {
  verif(m.cartes.length >= (age === 3 ? 2 : 3) && m.cartes.length <= 5 && uniques(m.cartes), ou + ' : cartes en double ou en mauvais nombre');
  verif(m.cartes.every(function (k) { return J.MOMENTS[k]; }), ou + ' : moment inconnu');
  verif(m.cartes.every(function (k, i) { return !i || J.MOMENTS[k].t > J.MOMENTS[m.cartes[i - 1]].t; }), ou + ' : les images ne sont pas dans l’ordre de la journée');
  verif(m.depart < J.MOMENTS[m.cartes[0]].t || m.depart == null, ou + ' : l’horloge part après la première image');
}
function heure(m, ou, age) {
  auVillage(m.ic, m.cible, ou);
  verif(m.cible % (age === 4 ? 60 : 5) === 0 && m.depart % (age === 4 ? 60 : 5) === 0, ou + ' : heure impossible à régler à cet âge');
  verif(m.cible > m.depart && (m.cible - m.depart) % 720 !== 0, ou + ' : l’horloge est déjà à la bonne heure, ou après');
  verif((m.evt === 'train') === (m.ic === 'train') && (m.ic !== 'train' || m.cible % 60 === 0), ou + ' : le train n’est en gare qu’aux heures pile');
  var c = m.cible % 720, d = m.depart % 720, h = (c / 60 | 0) || 12, mn = c % 60, b = nu(m.badge), dites = heures(m.titre);
  if (/montre des lutins/.test(m.titre)) { var aff = /dit (\d+) h (\d\d)\./.exec(nu(m.titre)), en = /^L’après-midi, la montre continue après 12\. Enlève 12 : (\d+ h \d\d), c’est (.+)\.$/.exec(nu(m.astuce)); verif(aff && +aff[1] * 60 + +aff[2] === m.cible && en && en[1] === b && lire(en[2]) === c && b === aff[1] + ' h ' + aff[2], ou + ' : la montre dit une autre heure'); return; }
  if (!m.duree) verif(dites.length >= 1 && dites.every(function (x) { return x === c; }), ou + ' : le titre n’annonce pas ' + J.enMots(m.cible));
  verif(heures(m.bravo)[0] === c, ou + ' : la phrase de fin se trompe d’heure');
  var chiffre = /sur le (\d+)/.exec(nu(age === 4 ? m.consigne : m.astuce));
  if (age === 4) { verif(b === String(h), ou + ' : étiquette ' + b + ' au lieu de ' + h); verif(chiffre && +chiffre[1] === h, ou + ' : la consigne montre un autre chiffre'); return; }
  if (!m.duree && chiffre) verif(+chiffre[1] === (mn / 5 || 12), ou + ' : l’aide envoie la grande aiguille sur le ' + chiffre[1]);
  var cinq = /((?:\d+, )+\d+)\./.exec(nu(m.astuce)), but = m.duree || mn;
  if (cinq) verif(cinq[1] === Array.from({ length: but / 5 }, function (_, i) { return 5 * (i + 1); }).join(', '), ou + ' : l’aide compte mal de 5 en 5');
  if (m.duree) {
    var min = { '+ ½ heure': 30, '+ ¼ d’heure': 15 }[b] || +(/^\+ (\d+) minutes$/.exec(b) || [])[1];
    verif(min === m.duree && m.cible - m.depart === m.duree, ou + ' : l’étiquette « ' + b + ' » ne dit pas ' + m.duree + ' minutes');
    verif(dites[0] === d, ou + ' : le titre ne part pas de ' + J.enMots(m.depart));
    verif(m.duree === 15 || m.duree === 30, ou + ' : au CE1, des quarts et des demies');
    var dit = /dans (une demi-heure|un quart d’heure|(\d+) minutes)/.exec(nu(m.titre)); verif(dit && (dit[2] ? +dit[2] : dit[1] === 'une demi-heure' ? 30 : 15) === m.duree, ou + ' : le titre annonce une autre durée');
    verif(nu(m.astuce).indexOf(m.duree + ' minutes') >= 0, ou + ' : l’aide parle d’une autre durée');
  } else {
    var e = /^(\d+) h (\d\d)$/.exec(b), q = /^(\d+) h moins (le quart|\d+)$/.exec(b);
    var lu = e ? (+e[1] % 12) * 60 + +e[2] : q ? ((+q[1] % 12) * 60 - (q[2] === 'le quart' ? 15 : +q[2]) + 720) % 720 : NaN; verif(lu === c, ou + ' : l’étiquette « ' + b + ' » ne dit pas ' + J.enMots(m.cible));
    var r = /Règle l’horloge sur (.+?)(?:, puis.*)?\.$/.exec(nu(m.consigne)), av = /Il manque (un quart d’heure|(\d+) minutes) avant (\d+) heures/.exec(nu(m.consigne)); verif(!!r || !!av, ou + ' : consigne sans heure');
    if (r) { var x = /^(\d+) h (\d\d)$/.exec(r[1]); verif((x ? (+x[1] % 12) * 60 + +x[2] : lire(r[1])) === c, ou + ' : la consigne donne une autre heure'); }
    if (av) verif(((+av[3] % 12) * 60 - (av[2] ? +av[2] : 15) + 720) % 720 === c, ou + ' : la consigne donne une autre heure');
  }
}
/* Une question à trois réponses : la bonne est refaite à partir de la phrase ; les deux autres sont fausses et différentes. */
function question(m, ou) {
  auVillage(m.ic, m.t, ou); verif(m.choix.length === 3 && uniques(m.choix) && m.choix.indexOf(m.bon) >= 0, ou + ' : trois réponses différentes'); m.choix.concat(m.bon, m.astuce).forEach(function (t) { texte(t, ou); });
  var q = nu(m.titre + ' ' + m.consigne), r = S.choix(m); if (!r || isNaN(r.v)) { verif(false, ou + ' : question inconnue « ' + q + ' »'); return; }
  var v = r.v, lu = m.choix.map(r.lire); verif(lu.every(function (x) { return !isNaN(x) && x >= 0; }), ou + ' : réponse illisible ' + m.choix.join(' / '));
  verif(r.lire(m.bon) === v && lu.filter(function (x) { return x === v; }).length === 1, ou + ' : « ' + q + ' » ne donne pas « ' + m.bon + ' »');
  verif(nu(m.astuce).indexOf(nu(m.bon)) < 0, ou + ' : l’aide donne la réponse « ' + m.astuce + ' »');
  if (m.film) verif(m.film[0] === m.t && m.film[1] > m.t && (/^deux|^Le film/.test(m.titre) || m.film[1] - m.film[0] === v), ou + ' : l’horloge montre une autre durée');
}
// ce que chaque marche a le droit de demander : les heures pile, puis les demies et les quarts
function auRythme(m, pas, ou) { [m.cible, m.depart, m.t].concat(m.film || []).forEach(function (t) { if (t != null) verif(t % pas === 0, ou + ' : une heure trop fine pour cette marche'); }); }
var MAR = require('./marches.js');
[[3, MAR.PETITS], [4, J.M4], [7, J.M7]].forEach(function (p) {
  var age = p[0], plan = p[1]; verif(plan.length === 10, 'série ' + age + ' : dix missions');
  plan.forEach(function (choix, i) {
    verif(choix.length >= 1, 'série ' + age + ', mission ' + (i + 1) + ' : aucune variante');
    choix.forEach(function (m) {
      var ou = 'série ' + age + ', mission ' + (i + 1) + ' (' + (m.cartes ? m.cartes.join(', ') : nu(m.badge || m.ic)) + ')';
      [m.titre, m.consigne, m.bravo].concat(m.type !== 'ordre' && age !== 3 ? [m.badge] : [], age === 7 && m.type !== 'ordre' || m.type === 'moment' ? [m.astuce] : []).forEach(function (t) { texte(t, ou); });
      if (age === 3) { verif(!/\d/.test(m.titre + m.consigne + m.bravo + (m.astuce || '')), ou + ' : un nombre à la marche ★'); [m.titre, m.consigne, m.astuce || ''].forEach(function (t) { verif(t.length < 90, ou + ' : phrase trop longue'); }); }
      if (age !== 3 && m.type !== 'ordre') auRythme(m, age === 4 ? 60 : 15, ou);
      if (m.type === 'moment') {
        auVillage(m.ic, m.cible, ou); verif(age === 3 && m.etats.indexOf(J.etatMaison(m.cible % 1440 / 60)) >= 0 && m.etats.indexOf(J.etatMaison(m.depart / 60)) < 0 && m.depart % 60 === 0, ou + ' : le moment demandé, ou déjà là au départ');
      } else if (m.type === 'choix') question(m, ou); else { verif(m.type === 'ordre' || m.type === 'heure' && age !== 3, ou + ' : sorte inconnue'); (m.type === 'ordre' ? ordre : heure)(m, ou, age); }
    });
  });
  // des journées tirées au sort : le temps avance toujours, et chaque départ laisse quelque chose à faire
  var vues = {}, avantCle = '';
  for (var k = 0; k < 2000; k++) {
    var l; try { l = J.tirer(plan); } catch (e) { verif(false, 'série ' + age + ' : une journée ne trouve plus de mission possible'); break; }
    var fin = 0, duree = 0, cle = l.map(function (m) { return m.cartes || m.cible || m.t; }).join(' '); vues[cle] = 1;
    verif(l.length === plan.length, 'série ' + age + ' : une journée incomplète'); verif(cle !== avantCle, 'série ' + age + ' : deux journées pareilles de suite'); avantCle = cle;
    l.forEach(function (m, i) { var ou = 'série ' + age + ', mission ' + (i + 1); if (m.type === 'choix') { verif(m.t >= fin, ou + ' : la journée recule'); fin = m.film ? m.film[1] : m.t; duree = 0; return; } if (m.type !== 'heure') { duree = 0; return; }
      verif(m.cible > fin, ou + ' : la journée recule'); verif((m.cible - m.depart) % 720 !== 0 && m.depart < m.cible, ou + ' : déjà à l’heure au départ');
      if (m.duree) verif(m.cible - m.depart === m.duree && m.duree !== duree, ou + ' : durée fausse ou répétée'); fin = m.cible; duree = m.duree || 0; });
  }
  verif(Object.keys(vues).length >= 10, 'série ' + age + ' : trop peu de journées différentes');
});

/* Les grands calculs (grands.js) : 3 000 journées ; chaque réponse est recalculée à partir de la phrase que l'enfant lit. */
var G = require('./grands.js'), vuesG = {};
for (var k = 0; k < 3000; k++) {
  var lg = G.tirer(Math.random, J.enMots, 'aiguille'); verif(lg.length === 10, 'grands : dix missions');
  var finG = 0;
  lg.forEach(function (m, i) {
    if (m.type === 'choix') { ['titre', 'consigne', 'bravo', 'badge'].forEach(function (c) { texte(m[c], 'grands ' + (i + 1) + ' ' + c); }); question(m, 'grands ' + (i + 1)); verif(m.t > finG, 'grands ' + (i + 1) + ' : la journée recule'); verif(new RegExp('cela fait ' + m.bon + '\\.').test(m.bravo), 'grands ' + (i + 1) + ' : ' + m.bravo); finG = m.film[1]; return; }
    var ou = 'grands ' + (i + 1); ['titre', 'consigne', 'astuce', 'bravo', 'badge'].forEach(function (c) { texte(m[c], ou + ' ' + c); }); auVillage(m.ic, m.cible, ou);
    var x = new RegExp(S.REFAIRE[i][0]).exec(m.titre); verif(!!x && (S.REFAIRE[i][1](x) - m.cible) % 1440 === 0, ou + ' : « ' + m.titre + ' » ne donne pas ' + J.enMots(m.cible));
    verif(m.cible % (m.pas || 5) === 0 && (m.depart % 5 === 0 || m.pas === 1) && (m.cible - m.depart) % 720 !== 0, ou + ' : horloge impossible ou déjà juste'); verif(m.cible > finG, ou + ' : la journée recule'); finG = m.cible;
    verif(m.pas === 1 ? m.bravo.indexOf('Il est ' + J.enMots(m.cible) + '.') === 0 : heures(m.bravo)[0] === m.cible % 720, ou + ' : la phrase de fin se trompe d’heure'); verif(new RegExp('(cela fait|arrive à) ' + G.heure(m.cible) + '\\.').test(m.bravo), ou + ' : le calcul montré ne finit pas sur la réponse : ' + m.bravo);
    vuesG[m.titre] = 1;
  });
}
verif(Object.keys(vuesG).length > 300, 'grands : trop peu de missions différentes');

/* Les marches 3 et 5 (marches.js) : 3 000 journées chacune, chaque réponse refaite à partir de la phrase. */
// chaque égalité écrite dans une phrase est refaite : « 4 × 15 + 20 = 80 », « 1 260 ÷ 60 = 21 »
function egalites(t, ou) { (nu(t).replace(/(\d) (?=\d{3}(?!\d))/g, '$1').match(/\d+(?: [+×÷] \d+)*(?: = \d+(?: [+×÷] \d+)*)/g) || []).forEach(function (e) { var c = e.split(' = ').map(function (x) { return Function('return ' + x.replace(/×/g, '*').replace(/÷/g, '/'))(); }); verif(c[0] === c[1], ou + ' : ' + e); }); }
['minutes', 'secondes'].forEach(function (cle) { var vuesM = {};
  for (var k = 0; k < 3000; k++) {
    var l = MAR[cle](Math.random), fin = 0; verif(l.length === 10, cle + ' : dix missions');
    l.forEach(function (m, i) {
      var ou = cle + ' ' + (i + 1); ['titre', 'consigne', 'astuce', 'bravo', 'badge'].forEach(function (c) { texte(m[c], ou + ' ' + c); verif(!/\d h 00/.test(m[c]), ou + ' : une heure pile'); }); egalites(m.astuce, ou); egalites(m.bravo, ou); vuesM[m.titre] = 1;
      if (m.type === 'choix') { question(m, ou); verif(m.t > fin, ou + ' : la journée recule'); fin = m.film ? m.film[1] : m.t; return; }
      auVillage(m.ic, m.cible, ou); verif(S.regler(m) === m.cible % 1440, ou + ' : « ' + nu(m.titre) + ' » ne donne pas ' + G.heure(m.cible));
      verif(m.cible % m.pas === 0 && m.depart % m.pas === 0 && (m.cible - m.depart) % 720 !== 0, ou + ' : horloge impossible ou déjà juste'); verif(m.cible > fin, ou + ' : la journée recule'); fin = m.cible;
      verif(new RegExp('(Il est|cela fait) ' + G.heure(m.cible) + '\\.').test(m.bravo), ou + ' : la phrase de fin : ' + m.bravo);
    });
  }
  verif(Object.keys(vuesM).length > 120, cle + ' : trop peu de missions différentes');
});
// la marche où l'on commence
(function () { var de = function (l) { return function (c) { return l.indexOf(c) >= 0; }; }, tout = MAR.MARCHES;
  [[4, 0, [], 4], [4, 0, [4], 6], [4, 3, [], 4], [4, 4, [6], 6], [4, 4, tout, 4], [4, 5.5, [], 4], [4, 5.5, [4], 6], [7, 0, [], 7], [7, 6, [], 6], [7, 7, [], 7], [7, 7, [7], 8], [7, 8, [], 8], [7, 9, [], 9], [7, 10.5, [], 11], [7, 12, tout, 11]].forEach(function (x) { verif(MAR.marche0(x[0], x[1], de(x[2])) === x[3], 'marche0 ' + x[0] + ', ' + x[1] + ' : ' + MAR.marche0(x[0], x[1], de(x[2]))); });
  verif(uniques(tout.map(function (c) { return MAR.CLES[c]; })) && MAR.CLES[6] === '4' && MAR.CLES[7] === '7' && MAR.CLES[9] === 'grands', 'les clés déjà enregistrées'); })();

soucis.forEach(function (s) { console.log('  ECHEC ' + s); });
console.log(soucis.length ? soucis.length + ' erreur(s) sur ' + n + ' contrôles.' : 'Tout est bon : ' + n + ' contrôles.');
process.exit(soucis.length ? 1 : 0);
