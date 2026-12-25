// node jeu-horloge/verifier.js : toutes les missions de l'horloge, aux deux âges. L'heure écrite, l'heure dite, l'étiquette et la réponse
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
  ';({ ICONES: ICONES, etatMaison: etatMaison, enMots: enMots, enChiffres: enChiffres, MOMENTS: MOMENTS, M4: M4, M7: M7, tirer: tirer, memo: memo })', { Math: Math, Object: Object });

function nu(t) { return String(t).replace(/<[^>]+>/g, '').replace(/\u00a0/g, ' '); }
function texte(t, ou) {
  var x = nu(t); if (!x.trim() || t == null) { verif(false, ou + ' : texte vide'); return; }
  verif(x === x.trim() && !/ {2}|\b(?:undefined|null|NaN)\b|\[object|�|[<>{}\\]|'|\.\.\./.test(x), ou + ' : signe étrange dans « ' + x + ' »');
  verif(!/[^\s!?…][!?;:»]|«\S/.test(x), ou + ' : espace oubliée dans « ' + x + ' »');
}

/* L'heure, relue à part. lire('huit heures et demie') → 510, sur douze heures (0 à 719). */
var MOTS = ['zéro', 'une', 'deux', 'trois', 'quatre', 'cinq', 'six', 'sept', 'huit', 'neuf', 'dix', 'onze'], MIN = { cinq: 5, dix: 10, 'et quart': 15, vingt: 20, 'vingt-cinq': 25, 'et demie': 30, 'et demi': 30 };
function lire(t) {
  var m = /^(midi|minuit|(?:(\d+|[a-zé]+) heures?))(?: (moins )?(le quart|et quart|et demie?|[a-z-]+))?$/.exec(t); if (!m) return NaN;
  var h = m[2] ? (/\d/.test(m[2]) ? +m[2] : MOTS.indexOf(m[2])) : 0; if (h < 0 || h > 12 || (m[2] && !h)) return NaN;
  if ((/^une? heures/.test(t) && !/^une heure( |$)/.test(t)) || (m[4] === 'et demi' && m[2]) || (m[4] === 'et demie' && !m[2])) return NaN;   // l'accord
  var x = !m[4] ? 0 : m[4] === 'le quart' ? 15 : MIN[m[4]]; if (x == null || (m[4] === 'le quart' && !m[3])) return NaN;
  return ((h % 12) * 60 + (m[3] ? -x : x) + 720) % 720;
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
  verif(m.cartes.length >= 3 && m.cartes.length <= 5 && uniques(m.cartes), ou + ' : cartes en double ou en mauvais nombre');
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
[[4, J.M4], [7, J.M7]].forEach(function (p) {
  var age = p[0], plan = p[1]; verif(plan.length === 10, age + ' ans : dix missions');
  plan.forEach(function (choix, i) {
    verif(choix.length >= 1, age + ' ans, mission ' + (i + 1) + ' : aucune variante');
    choix.forEach(function (m) {
      var ou = age + ' ans, mission ' + (i + 1) + ' (' + (m.cartes ? m.cartes.join(', ') : nu(m.badge)) + ')';
      [m.titre, m.consigne, m.bravo].concat(m.type === 'heure' ? [m.badge] : [], age === 7 && m.type === 'heure' ? [m.astuce] : []).forEach(function (t) { texte(t, ou); });
      verif(m.type === 'ordre' || m.type === 'heure', ou + ' : sorte inconnue'); (m.type === 'ordre' ? ordre : heure)(m, ou, age);
    });
  });
  // des journées tirées au sort : le temps avance toujours, et chaque départ laisse quelque chose à faire
  var vues = {}, avantCle = '';
  for (var k = 0; k < 2000; k++) {
    J.memo.fini[4] = J.memo.fini[7] = k < 1000 ? 0 : 1;   // d'abord un enfant qui débute, puis un enfant qui a déjà fini une journée
    var l; try { l = J.tirer(plan); } catch (e) { verif(false, age + ' ans : une journée ne trouve plus de mission possible'); break; }
    var fin = 0, duree = 0, cle = l.map(function (m) { return m.cartes || m.cible; }).join(' '); vues[cle] = 1;
    verif(l.length === plan.length, age + ' ans : une journée incomplète'); verif(cle !== avantCle, age + ' ans : deux journées pareilles de suite'); avantCle = cle;
    l.forEach(function (m, i) { if (m.type !== 'heure') { duree = 0; return; }
      verif(m.cible > fin, age + ' ans, mission ' + (i + 1) + ' : la journée recule'); verif((m.cible - m.depart) % 720 !== 0 && m.depart < m.cible, age + ' ans, mission ' + (i + 1) + ' : déjà à l’heure au départ');
      if (m.duree) verif(m.cible - m.depart === m.duree && m.duree !== duree, age + ' ans, mission ' + (i + 1) + ' : durée fausse ou répétée'); fin = m.cible; duree = m.duree || 0; });
  }
  verif(Object.keys(vues).length >= 10, age + ' ans : trop peu de journées différentes');
});

/* Les grands calculs (grands.js) : 3 000 journées ; chaque réponse est recalculée à partir de la phrase que l'enfant lit. */
var G = require('./grands.js'), vuesG = {};
function mn(t) { var m = /^(\d+) h (\d\d)$/.exec(t); return m ? +m[1] * 60 + +m[2] : NaN; }
function du(t) { var m = /^(?:(\d+) heures?)?(?: ?(\d+)(?: minutes)?)?$/.exec(t); return m ? (+m[1] || 0) * 60 + (+m[2] || 0) : NaN; }
var H = '(\\d+ h \\d\\d)', DU = '(\\d+ heures?(?: \\d+)?|\\d+ minutes)', PARTS = { 'un quart': 15, 'un tiers': 20, 'une demi': 30, 'deux tiers': 40, 'trois quarts': 45, 'un douzième': 5, 'un sixième': 10 };
var REFAIRE = [
  ['prêt à ' + H + '. Il cuit ' + DU, function (x) { return mn(x[1]) - du(x[2]); }], ['commence à ' + H + ' et dure ' + DU, function (x) { return mn(x[1]) + du(x[2]); }],
  ['Il est ' + H + '. Les lutins vont faire (\\d+) .*, à (\\d+) minutes', function (x) { return mn(x[1]) + x[2] * x[3]; }], ['arriver à ' + H + '.*Il a (\\d+) minutes de retard', function (x) { return mn(x[1]) + +x[2]; }],
  ['Départ en luge à ' + H + '.*montée prend (\\d+) .*pause (\\d+) .*descente (\\d+) ', function (x) { return mn(x[1]) + +x[2] + +x[3] + +x[4]; }], ['à ' + H + ', après ' + DU, function (x) { return mn(x[1]) - du(x[2]); }],
  ['Il est ' + H + '.*dans (.+?)(?: d’heure|-heure)', function (x) { return mn(x[1]) + PARTS[x[2]]; }], ['il est ' + H + '.*on a ' + DU + ' (de retard|d’avance)', function (x) { return mn(x[1]) + (x[3] === 'de retard' ? 1 : -1) * du(x[2]); }],
  ['commencé à ' + H + '.*arrive ' + DU, function (x) { return mn(x[1]) + du(x[2]); }], ['reste (\\d+) villages, à (\\d+) minutes', function (x) { return -x[1] * x[2]; }]
];
for (var k = 0; k < 3000; k++) {
  var lg = G.tirer(Math.random, J.enMots, 'aiguille'); verif(lg.length === 10, 'grands : dix missions');
  lg.forEach(function (m, i) {
    var ou = 'grands ' + (i + 1); ['titre', 'consigne', 'astuce', 'bravo', 'badge'].forEach(function (c) { texte(m[c], ou + ' ' + c); }); auVillage(m.ic, m.cible, ou);
    var x = new RegExp(REFAIRE[i][0]).exec(m.titre); verif(!!x && (REFAIRE[i][1](x) - m.cible) % 1440 === 0, ou + ' : « ' + m.titre + ' » ne donne pas ' + J.enMots(m.cible));
    verif(m.cible % 5 === 0 && m.depart % 5 === 0 && (m.cible - m.depart) % 720 !== 0, ou + ' : horloge impossible ou déjà juste'); verif(!i || m.cible > lg[i - 1].cible, ou + ' : la journée recule');
    verif(heures(m.bravo)[0] === m.cible % 720, ou + ' : la phrase de fin se trompe d’heure'); verif(new RegExp('(cela fait|arrive à) ' + G.heure(m.cible) + '\\.').test(m.bravo), ou + ' : le calcul montré ne finit pas sur la réponse : ' + m.bravo);
    vuesG[m.titre] = 1;
  });
}
verif(Object.keys(vuesG).length > 300, 'grands : trop peu de missions différentes');

soucis.forEach(function (s) { console.log('  ECHEC ' + s); });
console.log(soucis.length ? soucis.length + ' erreur(s) sur ' + n + ' contrôles.' : 'Tout est bon : ' + n + ' contrôles.');
process.exit(soucis.length ? 1 : 0);
