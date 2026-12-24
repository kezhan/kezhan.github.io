// node verifier.js [chemin d'une liste de mots français, un par ligne ou tableau JSON]
// Vérifie les réserves d'exercices de La fabrique des syllabes : une seule bonne réponse, des syllabes qui recomposent le mot,
// des images qui existent, une aide pour chaque erreur. Avec un dictionnaire, vérifie aussi que chaque mot existe
// et qu'aucune mauvaise réponse ne fabrique un vrai mot. Sort avec le code 1 au premier souci.
'use strict';
var L = require('./donnees.js'); require('./petits.js'); require('./grands.js'); var D = require('./dessins.js'), fs = require('fs');
var soucis = 0, vus = 0;
function souci(t) { soucis++; console.log('  ECHEC ' + t); }
function verif(ok, t) { if (!ok) souci(t); }

var dico = null;
if (process.argv[2]) {
  var brut = fs.readFileSync(process.argv[2], 'utf8');
  dico = new Set((brut.trim().charAt(0) === '[' ? JSON.parse(brut) : brut.split(/\r?\n/)).map(function (m) { return m.trim().toLowerCase(); }));
  console.log('dictionnaire : ' + dico.size + ' formes');
}
var HORS_DICO = { 'œuf': 1, 'sœur': 1, 'igloo': 1 };   // absents de certaines listes (ligature, mot d'emprunt) : vérifiés à la main
function existe(m) { m = m.toLowerCase().replace(/[.,!?]/g, '').replace(/^(l|d|j|n|s)’/, ''); return !dico || dico.has(m) || HORS_DICO[m]; }
function inconnu(m) { return !dico || !dico.has(m.toLowerCase()); }

// un tirage reproductible
function hasard(graine) { var a = graine >>> 0; return function () { a = (a + 0x6D2B79F5) >>> 0; var t = Math.imul(a ^ (a >>> 15), 1 | a); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; }
function permutations(l, n) { if (!n) return [[]]; var out = []; l.forEach(function (x, i) { permutations(l.slice(0, i).concat(l.slice(i + 1)), n - 1).forEach(function (p) { out.push([x].concat(p)); }); }); return out; }

console.log('images');
Object.keys(L.IMAGES).forEach(function (n) {
  var im = L.IMAGES[n];
  verif(D.a(n), n + ' : pas de dessin');
  verif(im[2].replace(/-/g, '') === im[0], n + ' : les syllabes « ' + im[2] + ' » ne recomposent pas « ' + im[0] + ' »');
  verif(existe(im[0]), n + ' : « ' + im[0] + ' » absent du dictionnaire');
  verif(L.SONS[im[3]], n + ' : son initial inconnu ' + im[3]);
  var p = im[0].charAt(0).replace('î', 'i');
  verif(im[3] === p || (im[3] === 'ch' && im[0].slice(0, 2) === 'ch'), n + ' : le son ' + im[3] + ' ne correspond pas à la première lettre de ' + im[0]);
  verif(im[4] === 0 || im[4] === im[2].split('-').length, n + ' : ' + im[4] + ' syllabes annoncées, ' + im[2]);
  verif(im[4] === 0 || !/[^éu]e$/.test(im[0]), n + ' : mot en e muet utilisé pour compter');
});
Object.keys(L.SONS).forEach(function (s) { if (L.SONS[s][2]) verif(L.sonDe(L.SONS[s][2]) === s, 'son ' + s + ' : l’exemple ' + L.SONS[s][2] + ' ne commence pas par ce son'); });
Object.keys(L.MOTS2).forEach(function (n) {   // la deuxième aide désigne chaque caisse par sa première lettre : elles doivent toutes différer
  var t = L.syll(n).concat([L.MOTS2[n]]).map(function (x) { return x.charAt(0); });
  verif(new Set(t).size === t.length, 'mot de deux syllabes ' + n + ' : deux caisses commencent par la même lettre');
});
Object.keys(L.ATTAQUES).forEach(function (n) { verif(L.syll(n)[0] === L.ATTAQUES[n], 'attaque ' + n + ' : ' + L.ATTAQUES[n] + ' n’est pas la première syllabe'); });
['z', 'ss', 's'].forEach(function (b) { L.S[b].forEach(function (m) {
  verif(existe(m), 's/z : « ' + m + ' » absent du dictionnaire');
  verif(m.split('s').length === (b === 'ss' ? 3 : 2), 's/z : « ' + m + ' » doit contenir un seul groupe de s');
  verif(L.bruitDuS(m) === (b === 'z' ? 'z' : 's'), 's/z : la règle donne ' + L.bruitDuS(m) + ' pour « ' + m + ' », rangé dans ' + b);
}); });
L.PHRASES.forEach(function (p) {
  var m = p.split(' ');
  verif(/^[A-Z]/.test(m[0]) && m.slice(1).every(function (x) { return !/^[A-ZÀ-Ý]/.test(x); }), 'phrase « ' + p + ' » : une seule majuscule, au début');
  verif(/\.$/.test(p) && m.slice(0, -1).every(function (x) { return !/\./.test(x); }), 'phrase « ' + p + ' » : un seul point, à la fin');
  m.forEach(function (x) { verif(existe(x), 'phrase « ' + p + ' » : « ' + x + ' » absent du dictionnaire'); });
});

// une seule lettre muette par mot : pas de consonne double, pas de e final, et le h ne se cache pas dans un mot qui a déjà une autre lettre muette
L.MUETTES.forEach(function (d) {
  var m = d[0], reste = m.slice(0, d[1]) + m.slice(d[1] + 1);
  verif(!/([b-df-hj-np-tv-z])\1/.test(m), 'lettre muette : « ' + m + ' » a une consonne double, dont une ne s’entend pas non plus');
  verif(!/[^é]e$/.test(m), 'lettre muette : le e final de « ' + m + ' » est muet aussi');
  verif(!/[tdsxzp]$/.test(reste) || ['sept', 'huit'].indexOf(m) >= 0, 'lettre muette : la fin de « ' + m + ' » est muette aussi');
});
// un indice ne doit pas contenir le mot à trouver
L.MOTS3.forEach(function (d) { verif(d[2].toLowerCase().indexOf(d[0].replace(/-/g, '')) < 0, 'indice de ' + d[0] + ' : il donne le mot'); });

Object.keys(L.COMME).forEach(function (g) { verif(L.COMME[g].indexOf(g) >= 0 && existe(L.COMME[g]), 'écriture ' + g + ' : le mot repère « ' + L.COMME[g] + ' » ne la contient pas'); });
L.MUETTES.forEach(function (d) {
  var l = d[0].charAt(d[1]);
  verif('tpsdzgclhx'.indexOf(l) >= 0, 'lettre muette « ' + l + ' » de ' + d[0] + ' : une voyelle ne peut pas être la lettre muette ici');
  if (d[2]) verif(d[2].indexOf(d[0]) === 0 && d[2].length > d[0].length, 'lettre muette : « ' + d[2] + ' » ne prolonge pas « ' + d[0] + ' », on n’y entend pas son ' + l);
});
// les machines des 4 ans qui apprennent des lettres : chaque lettre nouvelle revient assez souvent
[[0, ['a', 'i', 'o']], [1, ['u', 'é']], [3, ['m', 'l', 's', 'r']], [4, ['p', 't', 'f', 'v', 'b', 'n']]].forEach(function (c) {
  var r = L.ETAPES[4].filter(function (e) { return e.memo === c[0]; })[0].reserve(hasard(c[0] + 1));
  c[1].forEach(function (x) { verif(r.filter(function (e) { return e.montre.son === x; }).length >= 2, 'machine ' + (c[0] + 1) + ' des 4 ans : la lettre ' + x + ' n’est presque jamais demandée'); });
});

function controle(age, n, e) {
  var ou = age + ' ans, étape ' + (n + 1) + ', ' + e.id + ' : ';
  verif(e.id && e.court && e.dit && typeof e.aide === 'function' && e.fin && e.fin.dit, ou + 'champ manquant');
  verif(!/\[[^\]]*\]/.test(L.parle(e.dit)) && !/undefined|NaN|[\[\]{}]/.test(L.parle(e.dit) + L.affiche(e.dit) + L.affiche(e.court) + L.parle(e.fin.dit) + L.affiche(e.fin.dit)), ou + 'consigne mal formée : ' + e.dit);
  var m = e.montre || {};
  if (m.image) verif(D.a(m.image), ou + 'image inconnue ' + m.image);
  if (e.fin.image) verif(D.a(e.fin.image), ou + 'image inconnue ' + e.fin.image);
  function aideOk(t) { verif(typeof t === 'string' && t.length > 15 && !/undefined|NaN|[\[\]{}]/.test(L.parle(t) + L.affiche(t)), ou + 'aide mal formée : ' + t); }
  if (e.k === 'choix') {
    var bons = e.options.filter(function (o) { return o.ok; }), cles = e.options.map(function (o) { return JSON.stringify(o.v).toLowerCase(); });
    verif(bons.length === 1, ou + bons.length + ' bonnes réponses');
    verif(age === 3 ? e.options.length === 2 : age === 9 ? e.options.length === 3 : e.options.length >= 3 && e.options.length <= (age === 4 ? 3 : 4), ou + 'deux choix à 3 ans, trois à 4 ans et chez les grands, trois ou quatre à 7 ans');
    if (JUGES[age]) JUGES[age](e, bons[0], ou);
    if (age === 4) e.options.forEach(function (o) {   // à 4 ans, on ne propose que des lettres déjà présentées
      var connues = L.CONNUES[L.ETAPES[4][n].memo] || L.CONNUES[4];
      if (o.k === 'lettre' || o.k === 'syll') o.v.toLowerCase().split('').forEach(function (x) { verif(connues.indexOf(x) >= 0, ou + 'la lettre « ' + x + ' » est proposée avant d’avoir été présentée'); });
    });
    verif(new Set(cles).size === cles.length, ou + 'deux choix identiques ' + cles.join(' '));
    e.options.forEach(function (o) {
      if (o.k === 'image') verif(D.a(o.v), ou + 'image inconnue ' + o.v);
      if (o.k === 'scene') o.v.forEach(function (p) { verif(D.a(p[0]), ou + 'image inconnue ' + p[0]); });
      if (!o.ok) aideOk(e.aide(o.v, o));
    });
    if (m.son && e.options[0].k === 'image') {   // un seul dessin commence par le son demandé
      verif(e.options.filter(function (o) { return L.sonDe(o.v) === m.son; }).length === 1 && L.sonDe(bons[0].v) === m.son, ou + 'plusieurs dessins commencent par ' + m.son);
    }
    if (m.son && e.options[0].k === 'lettre') verif(bons[0].v.toLowerCase() === m.son && L.sonDe(m.image) === m.son, ou + 'la lettre ne correspond pas au son');
    if (age !== 3 && m.image && !m.son && e.options[0].k === 'lettre') verif(bons[0].v === L.sonDe(m.image), ou + 'mauvaise initiale');
    if (/^attaque/.test(e.id)) verif(L.mot(m.image).indexOf(bons[0].v) === 0 && e.options.filter(function (o) { return L.mot(m.image).indexOf(o.v) === 0; }).length === 1, ou + 'plusieurs syllabes ouvrent le mot');
    if (m.trou) {
      verif(m.trou[0] + e.rep + m.trou[1] === e.mot, ou + 'le trou ne recompose pas ' + e.mot);
      verif(existe(e.mot), ou + '« ' + e.mot + ' » absent du dictionnaire');
      e.faux.forEach(function (f) { verif(inconnu(f), ou + 'la mauvaise réponse « ' + f + ' » est un vrai mot'); });
      if (/^mbp/.test(e.id)) {   // la règle elle-même : m devant m, b, p et seulement là
        var suite = m.trou[1].charAt(0), devant = 'mbp'.indexOf(suite) >= 0;
        verif(suite && devant === /m$/.test(e.rep), ou + 'règle m/b/p contredite par ' + e.mot);
      }
    }
    if (e.vrais) { e.vrais.forEach(function (v) { verif(existe(v), ou + '« ' + v + ' » devrait être un vrai mot'); }); e.faux.forEach(function (f) { verif(inconnu(f), ou + '« ' + f + ' » est un vrai mot'); }); }
  } else if (e.k === 'compte') {
    verif(e.n === e.syllabes.length && e.n >= 1 && e.n <= 4, ou + 'compte incohérent'); aideOk(e.aide());
  } else if (e.k === 'assemble') {
    var sol = e.solution.join('|');
    verif(e.solution.every(function (s) { return e.tuiles.indexOf(s) >= 0; }) && e.tuiles.length >= e.solution.length, ou + 'il manque une étiquette');
    if (e.genre !== 'mot') verif(e.tuiles.length > e.solution.length, ou + 'pas d’étiquette en trop');
    if (e.genre === 'mot') { verif(e.solution.join(' ') === e.phrase, ou + 'la phrase ne se recompose pas'); verif(e.tuiles.join(' ') !== e.phrase, ou + 'phrase déjà dans l’ordre'); }
    if (e.genre === 'syll') {
      var cible = e.mot || L.mot(m.image);
      verif(e.solution.join('') === cible, ou + 'les syllabes ne recomposent pas ' + cible);
      verif(existe(cible), ou + '« ' + cible + ' » absent du dictionnaire');
      permutations(e.tuiles, e.solution.length).forEach(function (p) { if (p.join('|') !== sol) verif(inconnu(p.join('')) && p.join('') !== cible, ou + 'un autre mot se fabrique : ' + p.join('-')); });
    }
    if (e.genre === 'lettre') e.tuiles.forEach(function (x) { verif(L.CONNUES[4].indexOf(x) >= 0, ou + 'lettre inconnue à souder : ' + x); });
    if (e.genre === 'lettre') verif(e.solution.join('') === m.cible && new Set(e.tuiles).size === 4, ou + 'soudure incohérente');
    for (var r = 0; r < e.solution.length; r++) { aideOk(e.aide(1, r)); aideOk(e.aide(2, r)); }
  } else if (e.k === 'muette') {
    verif(existe(e.mot), ou + '« ' + e.mot + ' » absent du dictionnaire');
    verif(e.rang >= 0 && e.rang < e.mot.length && e.fin.mot.join('') === e.mot, ou + 'rang de la lettre muette');
    for (var j = 0; j < e.mot.length; j++) if (j !== e.rang) { aideOk(e.aide(j, 1)); aideOk(e.aide(j, 2)); }
  } else if (e.k === 'tri') {
    verif(e.cartes.length === 3 && new Set(e.cartes.map(function (c) { return c.mot; })).size === 3, ou + 'trois mots différents');
    verif(e.cartes.some(function (c) { return c.bac === 's'; }) && e.cartes.some(function (c) { return c.bac === 'z'; }), ou + 'les deux bruits doivent être présents');
    e.cartes.forEach(function (c) { verif(c.bac === L.bruitDuS(c.mot), ou + 'mauvais bac pour ' + c.mot); aideOk(e.aide([c.mot])); });
  } else souci(ou + 'genre inconnu ' + e.k);
}

// ── les paliers 3 et 9 : la bonne réponse est recalculée ici, sans regarder celle que donne le jeu ──
var AU_SON = { chapeau: 'o', bateau: 'o', gateau: 'o', mouton: 'on', ballon: 'on', papillon: 'on', pantalon: 'on', lapin: 'in', main: 'in', fusee: 'é', epee: 'é', lune: 'une', tortue: 'u', souris: 'i', velo: 'o', chat: 'a', robot: 'o', moto: 'o', maison: 'on', pomme: 'omme' };   // le dernier son, à l'oreille
function classe(q, texte) {   // des indices grammaticaux simples, relus dans la phrase elle-même
  if (/ (comme|tels?|telles?) |pareils? à|pareilles? à/.test(texte)) return 'une comparaison';
  if (/ (est|sont) /.test(texte)) return 'une métaphore';
  return 'une personnification';
}
var JUGEMENT = /délicieux|plus belle|ennuyeux|plus gentil|trop |magnifique|plus joli|amusante|meilleur|superbe|vraiment|fascinante|plus drôle/;   // un mot qui juge : c'est une opinion
var TEMPS = [[/^Avant de (\S+)/, 2], [/^Après avoir/, 1], [/pendant que|Tandis que|\ben conduisant/, 0], [/déjà .* quand/, 1], [/^Dès que/, 1], [/une fois son/, 2], [/avant d’/, 1], [/avait préparées/, 2], [/jusqu’à/, 1]];   // 0 : ensemble ; 1 : la première action écrite vient d'abord ; 2 : la seconde
var JUGES = {
  3: function (e, bon, ou) {
    var f = e.options.filter(function (o) { return !o.ok; })[0], c = e.id.split('-')[0], m = e.montre;
    if (c === 'mot') verif(e.dit.indexOf(L.leMot(bon.v)) > 0 && e.dit.indexOf(L.leMot(f.v)) < 0, ou + 'le mot dit n’est pas le bon dessin');
    if (c === 'combien') verif(bon.v.length === (/ deux /.test(e.dit) ? 2 : 1) && f.v.length !== bon.v.length && f.v[0][0] === bon.v[0][0], ou + 'le nombre d’objets');
    if (c === 'place') { var haut = function (s) { return s[1][2] < s[0][2]; }; verif(haut(bon.v) === / sur la table/.test(e.dit) && haut(f.v) !== haut(bon.v) && bon.v[1][0] === f.v[1][0], ou + 'sur ou sous'); }
    if (c === 'rime') verif(AU_SON[e.modele] && AU_SON[f.v] && AU_SON[e.modele] === AU_SON[bon.v] && AU_SON[f.v] !== AU_SON[bon.v], ou + 'les derniers sons : ' + [e.modele, bon.v, f.v]);
    if (c === 'pareil') verif(L.sonDe(e.modele) === L.sonDe(bon.v) && L.sonDe(f.v) !== L.sonDe(bon.v), ou + 'les premiers sons : ' + [e.modele, bon.v, f.v]);
    if (c === 'forme') verif(m.grande === bon.v && f.v !== bon.v, ou + 'la même lettre');
    verif(e.dit.length < 75 && e.aide(f.v, f).length < 110, ou + 'trop long pour 3 ans : ' + e.dit);
  },
  9: function (e, bon, ou) {
    var c = e.id.split('-')[0], r = (e.montre.recit || ''), net = r.replace(/\*/g, ''), p, t;
    verif(!e.montre.recit || net.length <= 125, ou + 'texte trop long : ' + net.length); verif(e.aide(1).length <= 125, ou + 'aide trop longue : ' + e.aide(1).length);
    [net, e.court, e.aide(1)].concat(e.options.map(function (o) { return o.v; })).forEach(function (x) {
      verif(!/ {2}|\.\.|'|(?<![a-zà-ÿœ])(de|le|la|que|je|ne|se) [aeiouéèêh](?!uit|ibou|éros|aut|iboux)/i.test(x.replace(/« [^»]* »/g, '«»')) || /la (onz|huit)/.test(x), ou + 'typographie ou élision : ' + x);
    });
    if (/reprise|inconnu/.test(c)) verif((r.match(/\*/g) || []).length === 2, ou + 'un seul groupe en couleur');
    if (c === 'inconnu') verif(e.court.indexOf(/\*(.+)\*/.exec(r)[1]) > 0 && net.toLowerCase().indexOf(bon.v) < 0, ou + 'le mot demandé');
    if (c === 'indice') { p = /« ([^»]+) »/.exec(e.aide(1))[1].toLowerCase(); verif(net.toLowerCase().indexOf(p.slice(0, 5)) >= 0, ou + 'l’aide cite un indice absent du texte : ' + p); verif(net.toLowerCase().indexOf(bon.v.toLowerCase().replace(/^(à l[ae’] ?|la |son )/, '').replace(/\.$/, '')) < 0, ou + 'la réponse est écrite dans le texte'); }
    if (c === 'lien') { verif((r.match(/_/g) || []).length === 1, ou + 'un seul trou'); verif(/^[A-ZÀ]/.test(bon.v) === (r.charAt(0) === '_' || /[.!?] _/.test(r)), ou + 'la majuscule du mot qui relie'); e.options.forEach(function (o) { verif(/^[A-ZÀ]/.test(o.v) === /^[A-ZÀ]/.test(bon.v), ou + 'une majuscule trahit la réponse'); }); }
    if (c === 'temps') { t = TEMPS.filter(function (x) { return x[0].test(net); }); verif(t.length === 1, ou + 'le mot du temps : ' + t.length); verif(t.length && (t[0][1] === 0) === (bon.v === 'tout en même temps'), ou + 'ensemble, ou l’un après l’autre'); ORDRE_ATTENDU[e.id] && verif(ORDRE_ATTENDU[e.id] === bon.v, ou + 'ce qui vient d’abord'); }
    if (c === 'avis') e.options.forEach(function (o) { verif(JUGEMENT.test(o.v) === ((e.cherche === 'opinion') === o.ok), ou + 'fait ou opinion : ' + o.v); });
    if (c === 'image') verif(classe(e, ' ' + r) === bon.v, ou + 'l’image de la phrase : ' + classe(e, ' ' + r));
  }
};
var ORDRE_ATTENDU = { 'temps-0': 'fermer la fenêtre', 'temps-1': 'dîner', 'temps-3': 'le départ du train', 'temps-4': 'le lever du rideau', 'temps-5': 'finir le dessin', 'temps-6': 'goûter la sauce', 'temps-8': 'préparer les crêpes', 'temps-10': 'les aboiements' };   // relu à la main, phrase par phrase
// la table des âges : une case par machine, jamais plus facile que la précédente
[4, 7, 9].forEach(function (a) { var t = L.AGES[a]; verif(t.length === L.ETAPES[a].length && t.every(function (x, i) { return !i || x >= t[i - 1]; }) && t[0] >= [4, 6, 9][[4, 7, 9].indexOf(a)] && t[t.length - 1] < [6, 9, 12][[4, 7, 9].indexOf(a)], 'table des âges ' + a); });

[3, 4, 7, 9].forEach(function (age) {
  console.log({ 3: 'les tout-petits', 9: 'les grands lecteurs' }[age] || age + ' ans');
  verif(L.ETAPES[age].length >= (age === 3 ? 6 : 10), 'pas assez d’étapes');
  verif(L.ETAPES[age].map(function (e) { return e.memo; }).sort(function (x, y) { return x - y; }).every(function (m, i) { return m === i; }), 'chaque machine garde sa propre case dans la sauvegarde');
  if (age === 4) verif(L.ETAPES[4].findIndex(function (e) { return /^Défi/.test(e.titre); }) === 7, 'les défis des 4 ans ne viennent qu’après les sept premières machines');
  L.ETAPES[age].forEach(function (et, n) {
    var ids = {}, tailles = [];
    for (var g = 1; g <= 40; g++) {
      var r = et.reserve(hasard(g * 7919 + n)), les = {};
      tailles.push(r.length);
      r.forEach(function (e) { verif(!les[e.id], et.titre + ' : identifiant en double ' + e.id); les[e.id] = 1; ids[e.id] = 1; controle(age, n, e); vus++; });
    }
    var mini = Math.min.apply(null, tailles), nb = Object.keys(ids).length;
    verif(mini >= et.but * 1.5, et.titre + ' : réserve trop courte (' + mini + ' pour ' + et.but + ' à réussir)');
    verif(et.titre && et.lecon && et.signe && !/\[[^\]]*\]/.test(L.parle(et.lecon)), et.titre + ' : leçon manquante');
    verif(et.retiens && et.retiens.length > 20 && !/undefined|[\[\]{}]/.test(L.parle(et.retiens) + L.affiche(et.retiens)), et.titre + ' : pas de phrase à retenir');
    console.log('  ' + (soucis ? '  ' : 'ok ') + (n + 1) + '. ' + et.titre + ' : ' + nb + ' exercices en réserve, ' + et.but + ' à réussir du premier coup');
  });
});
console.log(vus + ' exercices fabriqués et contrôlés' + (dico ? ', mots vérifiés au dictionnaire' : ' (sans dictionnaire : passer une liste de mots en argument pour vérifier les vrais et les faux mots)'));
console.log(soucis ? soucis + ' souci(s)' : 'Tout est bon.');
process.exit(soucis ? 1 : 0);
