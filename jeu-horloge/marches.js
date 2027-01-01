/* L'horloge du réveillon, les six marches : ★ pour qui ne lit pas, puis de 1 à 5, une par année de primaire. L'enfant voit ★ 1 2 3 4 5 ; dans le code, 4 6 7 8 9 11.
 *   ★ les moments de la journée, sans nombre ; 1 les heures pile ; 2 demies et quarts ; 3 à la minute, une heure c'est 60 minutes ; 4 les grands calculs (grands.js) ; 5 les secondes, les horaires.
 * CLES : le nom de la marche dans la mémoire. « 4 », « 7 » et « grands » existaient avant les marches : ce qui est réussi le reste.
 * Ici, les missions des marches ★, 3 et 5 ; les marches 1 et 2 sont dans jeu.js. Trois sortes de missions nouvelles ou partagées :
 *   moment : amener le village à un moment (etats), sans lire l'heure ; heure : régler l'horloge (pas : 1 pour la minute près) ;
 *   choix : trois réponses, t l'heure que montre l'horloge, bon la bonne réponse, film [début, fin] l'horloge qui parcourt la durée.
 * Aucune heure des marches 3 et 5 n'est une heure pile. Sans écran : verifier.js refait chaque calcul à partir de la phrase. */
(function (r) {
'use strict';
var G = typeof module !== 'undefined' && module.exports ? require('./grands.js') : r.HorlogeGrands, heure = G.heure, duree = G.duree;
var MARCHES = [4, 6, 7, 8, 9, 11], CLES = { 4: 'petits', 6: '4', 7: '7', 8: 'minutes', 9: 'grands', 11: 'secondes' };
/** La marche où l'enfant commence : la porte touchée (4 ou 7), son niveau (0 sans joueur) et ce qui est déjà fini. */
function marche0(porte, niveau, finie) {
  var a = porte === 4 ? 4 : !niveau ? 7 : niveau >= 10.5 ? 11 : niveau >= 9 ? 9 : niveau >= 8 ? 8 : niveau >= 7 ? 7 : 6;
  if (a === 4 && (niveau ? niveau < 5 : !finie(4))) return finie(6) && !finie(4) ? 6 : 4;      // il sait déjà les heures pile : on ne le fait pas redescendre
  while (a !== 11 && finie(a)) a = MARCHES[MARCHES.indexOf(a) + 1];
  return finie(a) ? (porte === 4 ? 4 : 11) : a;
}

/* ───────── ★ : une phrase dite, une aiguille, des images ; aucun nombre à lire ───────── */
function moment(ic, etats, depart, cible, titre, bravo, aide) { return { type: 'moment', ic: ic, etats: etats, depart: depart, cible: cible, titre: titre, consigne: 'Tourne l’aiguille verte, puis sonne la cloche.', bravo: bravo, astuce: aide }; }
function deux(a, b) { return { type: 'ordre', cartes: [a, b], depart: 360, titre: 'Qu’est-ce qui vient en premier ?', consigne: 'Touche la première image, puis l’autre.', bravo: 'Oui, c’est le bon ordre !' }; }
function suite(l) { return { type: 'ordre', cartes: l, depart: 360, titre: 'La journée des lutins', consigne: 'Touche les images dans l’ordre, du matin jusqu’à la nuit.', bravo: 'La journée est dans le bon ordre !' }; }
var PETITS = [
  [moment('reveil', ['reveil', 'petitdej', 'matin'], 240, 420, 'Il fait nuit. Fais venir le matin !', 'Il fait jour. Bonjour, les lutins !', 'Il fait encore nuit. Tourne jusqu’à voir le soleil.')],
  [deux('reveil', 'dodo'), deux('petitdej', 'dodo')],
  [moment('midi', ['dejeuner'], 540, 720, 'Les lutins ont faim. Fais venir le repas de midi !', 'À table, les lutins !', 'Regarde la fenêtre de la maison : le repas n’est pas encore sur la table.')],
  [suite(['reveil', 'midi', 'dodo']), suite(['petitdej', 'midi', 'dodo'])],
  [moment('luge', ['luge'], 720, 840, 'Après le repas, la luge ! Fais venir l’après-midi.', 'Quelle belle glissade !', 'Regarde devant la maison : la luge n’est pas encore là.')],
  [deux('midi', 'gouter'), deux('gouter', 'dodo'), deux('petitdej', 'midi')],
  [moment('lanterne', ['soir'], 960, 1080, 'Le soleil va se coucher. Fais venir le soir !', 'Le lutin est sorti avec sa lanterne.', 'Regarde devant la maison : le lutin n’a pas encore sa lanterne.')],
  [suite(['reveil', 'gouter', 'dodo']), suite(['petitdej', 'gouter', 'dodo'])],
  [moment('dodo', ['dodo'], 1140, 1260, 'Les lutins sont fatigués. Fais venir la nuit !', 'Chut ! Les lutins dorment.', 'Regarde la fenêtre de la maison : les lutins ne dorment pas encore.')],
  [suite(['reveil', 'midi', 'gouter', 'dodo']), suite(['petitdej', 'midi', 'gouter', 'dodo'])]
];

/* ───────── les outils du tirage ───────── */
function outils(alea) {
  var o = { ent: function (a, b, p) { p = p || 1; return a + p * Math.floor(alea() * ((b - a) / p + 1)); }, un: function (l) { return l[Math.floor(alea() * l.length)]; } };
  o.minute = function (a, b) { var m; do { m = o.ent(a, b); } while (m % 5 < 2); return m; };      // entre deux chiffres du cadran, et « 2 minutes » au moins à ajouter
  return o;
}
function regler(ic, cible, depart, pas, badge, titre, consigne, astuce, bravo) {
  var m = { type: 'heure', long: true, grand: true, pas: pas, ic: ic, cible: cible, depart: depart, badge: badge, titre: titre, consigne: consigne, astuce: astuce, bravo: bravo };
  return m;
}
function choisir(ic, t, badge, titre, consigne, bon, autres, astuce, bravo, film) { return { type: 'choix', long: true, grand: true, ic: ic, t: t, badge: badge, titre: titre, consigne: consigne, bon: bon, choix: [bon].concat(autres), astuce: astuce, bravo: bravo, film: film }; }
function plus(a, d) { return heure(a) + ' plus ' + duree(d) + ', cela fait ' + heure(a + d); }
// lire les aiguilles : les deux erreurs courantes sont l'heure d'après, et le chiffre du cadran pris pour des minutes
function lecture(ic, t, titre, astuce, bravo) { return choisir(ic, t, '? h ?', titre, 'Regarde les aiguilles. Quelle heure est-il ?', heure(t), [heure(t + 60), heure(t - t % 60 + Math.floor(t % 60 / 5))], astuce, 'Il est ' + heure(t) + '. ' + bravo); }

/* ───────── 3 : l'heure à la minute, 60 minutes, des problèmes courts ───────── */
var MINUTES = [['une demi-heure', 30, 50, 20], ['un quart d’heure', 15, 25, 20], ['trois quarts d’heure', 45, 75, 30], ['une heure et quart', 75, 115, 65], ['une heure et demie', 90, 150, 130]];
function minutes(alea) {
  var o = outils(alea), M = [], a, d, e, x, y, t;
  a = 420 + o.un([5, 10, 20, 25, 35, 40, 50, 55]);
  M.push(regler('reveil', a, 390, 5, heure(a), 'Le réveil des lutins sonne à ' + heure(a) + '.', 'Mets l’horloge à l’heure, puis sonne la cloche.', 'De chiffre en chiffre, la grande aiguille compte 5 minutes. Arrête-la sur ' + a % 60 + ' minutes.', 'Il est ' + heure(a) + '. Debout, les lutins !'));
  M.push(lecture('petitdej', 480 + o.minute(13, 53), 'Le petit-déjeuner est prêt.', 'La petite aiguille a passé le 8, mais pas encore le 9. Compte les minutes de 5 en 5, puis une par une.', 'La petite aiguille est entre le 8 et le 9.'));
  a = 540 + o.minute(17, 53); e = a - a % 5;
  M.push(regler('lutin', a, 540, 1, heure(a), 'Les lutins sortent jouer à ' + heure(a) + '.', 'Place la grande aiguille à la minute près.', 'Va d’abord à ' + heure(e) + ', puis ajoute ' + a % 5 + ' minutes : ' + a % 5 + ' petits traits.', 'Il est ' + heure(a) + '. Vite, dans la neige !'));
  x = o.un(MINUTES); a = 610;
  M.push(choisir('neige', a, '60 min', 'Les lutins jouent dans la neige pendant ' + x[0] + '.', 'Combien de minutes cela fait-il ?', x[1] + ' minutes', [x[2] + ' minutes', x[3] + ' minutes'], 'Un tour de la grande aiguille, c’est 60 minutes. Un demi-tour, 30. Un quart de tour, 15.', 'Le compte est bon : ' + x[0] + ', c’est ' + x[1] + ' minutes.', [a, a + x[1]]));
  do { a = 720 + o.ent(5, 20, 5); d = o.ent(20, 40, 5); } while (a + d > 775);
  M.push(regler('midi', a + d, a, 5, '+ ' + d + ' minutes', 'Le gâteau entre au four à ' + heure(a) + '. Il cuit ' + d + ' minutes.', 'À quelle heure faut-il le sortir ?', 'Pars de ' + heure(a) + ', et avance la grande aiguille de ' + d + ' minutes.', plus(a, d) + '. Que ça sent bon !'));
  M.push(lecture('luge', 840 + o.minute(13, 53), 'C’est l’après-midi. La course de luge commence !', 'L’après-midi, on continue de compter après 12 : 2 heures, c’est 14 heures. Compte ensuite les minutes de 5 en 5, puis une par une.', 'Trois, deux, un… partez !'));
  a = 900 + o.ent(5, 10, 5); d = o.ent(20, 30, 5);
  M.push(choisir('luge', a, '? minutes', 'La balade en luge va de ' + heure(a) + ' à ' + heure(a + d) + '.', 'Combien de temps dure-t-elle ?', d + ' minutes', [d + 10 + ' minutes', d - 10 + ' minutes'], 'Suis la grande aiguille, et compte 5 minutes à chaque chiffre.', 'De ' + heure(a) + ' à ' + heure(a + d) + ', il y a ' + d + ' minutes.', [a, a + d]));
  do { a = 900 + o.ent(45, 55, 5); d = o.ent(20, 40, 5); } while (a + d <= 960); e = 960 - a;
  M.push(regler('gouter', a + d, a, 5, '+ ' + d + ' minutes', 'Il est ' + heure(a) + '. Le goûter est dans ' + d + ' minutes.', 'À quelle heure est le goûter ?', 'Encore ' + e + ' minutes, et la grande aiguille est sur le 12. Il en reste ' + (d - e) + ' à ajouter.', plus(a, d) + '. Miam, un chocolat chaud !'));
  x = o.un([70, 75, 80, 85, 90, 95]); y = o.un([x, x - 10, x + 10, x - 5, x + 5].filter(function (v) { return v > 62; })); t = x === y ? 'Les deux pareil' : x > y ? 'Le film' : 'Le concert';
  M.push(choisir('sapin', 1090, '60 min', 'Le film dure ' + duree(x) + '. Le concert dure ' + y + ' minutes.', 'Lequel dure le plus longtemps ?', t, ['Le film', 'Le concert', 'Les deux pareil'].filter(function (v) { return v !== t; }), 'Une heure, c’est 60 minutes. Change ' + duree(x) + ' en minutes, puis compare.', duree(x) + ', c’est ' + x + ' minutes. Le concert dure ' + y + ' minutes.'));
  do { a = 1320 + o.ent(5, 20, 5); d = o.ent(15, 25, 5); e = o.ent(20, 35, 5); } while ((a + d + e) % 60 === 0 || d + e === 60);
  M.push(regler('perenoel', a + d + e, a, 5, d + ' + ' + e + ' min', 'Il est ' + heure(a) + '. Le Père Noël charge son traîneau en ' + d + ' minutes, puis il vole ' + e + ' minutes.', 'À quelle heure arrive-t-il au village ?', 'Cela fait ' + d + ' + ' + e + ' = ' + (d + e) + ' minutes en tout. Pars de ' + heure(a) + '.', d + ' + ' + e + ' = ' + (d + e) + ' minutes, et ' + plus(a, d + e) + '. Le voilà !'));
  return M;
}

/* ───────── 5 : les secondes, les horaires, plusieurs étapes ───────── */
function ms(s) { return Math.floor(s / 60) + ' min ' + s % 60 + ' s'; }
function msMots(s) { return Math.floor(s / 60) + ' minutes ' + s % 60 + ' secondes'; }
function mille(n) { return String(n).replace(/\B(?=(\d{3})+$)/g, '\u00a0'); }
// [nombre de parts, parts prises, en mots]
var PARTS = [[5, 2, 'deux cinquièmes'], [5, 3, 'trois cinquièmes'], [6, 5, 'cinq sixièmes'], [10, 3, 'trois dixièmes'], [10, 7, 'sept dixièmes'], [12, 5, 'cinq douzièmes']];
function secondes(alea) {
  var o = outils(alea), M = [], a, b, d, e, k, n, s, x, y, l, r;
  do { b = 480 + o.ent(12, 40); x = o.ent(8, 15); y = o.ent(20, 25); e = o.ent(7, 18); a = b - x - y - e; } while (a < 425 || a > 475 || x === e);
  M.push(regler('reveil', a, b, 1, 'train à ' + heure(b), 'Lili la lutine prend le train de ' + heure(b) + '. Il lui faut ' + x + ' minutes pour s’habiller, ' + y + ' minutes pour manger et ' + e + ' minutes pour aller à la gare.', 'À quelle heure doit-elle se lever, au plus tard ?', 'Cela fait ' + x + ' + ' + y + ' + ' + e + ' = ' + (x + y + e) + ' minutes en tout. Recule depuis ' + heure(b) + '.', x + ' + ' + y + ' + ' + e + ' = ' + (x + y + e) + ' minutes, et ' + heure(b) + ' moins ' + (x + y + e) + ' minutes, cela fait ' + heure(a) + '.'));
  s = o.un([o.ent(130, 159), o.ent(205, 235)]); k = Math.floor(s / 60);
  M.push(choisir('neige', 560, s + ' s', 'La luge de Nino descend la piste en ' + s + ' secondes.', 'Combien cela fait-il, en minutes et en secondes ?', ms(s), [Math.floor(s / 100) + ' min ' + s % 100 + ' s', ms(s + 60)], 'Une minute, c’est 60 secondes, et pas 100. Cherche combien de fois 60 il y a dans ' + s + '.', s + ' = ' + k + ' × 60 + ' + s % 60 + '. Cela fait ' + msMots(s) + '.'));
  do { x = o.ent(2, 4) * 60 + o.ent(25, 55, 5); y = o.ent(2, 4) * 60 + o.ent(25, 55, 5); } while (x === y || x % 60 + y % 60 < 65); s = x + y; d = x % 60 + y % 60;
  M.push(choisir('neige', 620, '? min ? s', 'Premier tour de piste : ' + msMots(x) + '. Second tour : ' + msMots(y) + '.', 'Combien de temps en tout ?', ms(s), [ms(s - 60), ms(s % 60 > 45 ? s - 10 : s + 10)], 'Ajoute d’abord les secondes : ' + x % 60 + ' + ' + y % 60 + ' = ' + d + '. C’est plus d’une minute.', d + ' secondes, c’est 1 minute et ' + (d - 60) + ' secondes. En tout, cela fait ' + msMots(s) + '.'));
  // trois trains : le dernier qui arrive à temps ; celui d'après part avant le rendez-vous, mais arrive trop tard
  do { l = []; a = 635 + o.ent(0, 12); for (k = 0; k < 3; k++) { d = o.ent(41, 49); l.push([a, a + d]); a += o.ent(27, 36); } k = o.ent(0, 1); r = o.ent(Math.floor((l[k][1] + 3) / 5) * 5 + 5, l[k + 1][1] - 3, 1); r -= r % 5; }
  while (r <= l[k][1] || r >= l[k + 1][1] || r <= l[k + 1][0] || r % 60 === 0 || l.some(function (t) { return t[0] % 60 === 0 || t[1] % 60 === 0; }));
  n = l.map(function (t) { return heure(t[0]) + ' → ' + heure(t[1]); });
  x = choisir('train', 632, 'horaires', 'Lili a rendez-vous à Sapinville à ' + heure(r) + '. Voici les trains : départ, puis arrivée.', 'Quel est le dernier train qui arrive à temps ?', n[k], n.filter(function (_, i) { return i !== k; }), 'L’heure d’arrivée est après la flèche. Elle doit être avant ' + heure(r) + '.', 'Le train de ' + heure(l[k][0]) + ' arrive à ' + heure(l[k][1]) + '. Le suivant arrive trop tard.'); x.choix = n; x.range = true; M.push(x);
  do { a = 795 + o.ent(0, 35); d = o.ent(70, 105); b = a + d; } while (b % 60 === 0 || b % 60 >= a % 60 || d % 60 < 12 || d % 60 > 48 || Math.floor(b / 60) - Math.floor(a / 60) !== 2 || a % 60 > 57 || b % 60 < 2);
  e = 60 - a % 60; x = Math.floor(a / 60) + 1;
  M.push(choisir('train', a, '? h ?', 'Le train des jouets part à ' + heure(a) + ' et arrive à ' + heure(b) + '.', 'Combien de temps dure le voyage ?', duree(d), [duree(d + 60), duree(d % 60 > 35 ? d - 10 : d + 10)], 'De ' + heure(a) + ' jusqu’à l’heure pile, il y a ' + e + ' minutes. Ensuite, compte jusqu’à ' + heure(b) + '.', e + ' minutes, plus ' + duree(d - e) + ', cela fait ' + duree(d) + '.', [a, b]));
  do { k = o.un([12, 10, 20, 15, 30]); n = o.ent(4, 16); d = n * 60 / k; a = 960 + o.ent(3, 22); } while (d < 15 || d > 45 || a + d > 1016 || n === k);
  M.push(regler('gouter', a + d, a, 1, k + ' en 1 heure', 'La machine emballe ' + k + ' cadeaux en 1 heure, toujours au même rythme. Elle démarre à ' + heure(a) + '.', 'À quelle heure aura-t-elle emballé ' + n + ' cadeaux ?', 'Une heure, c’est 60 minutes : ' + 60 + ' ÷ ' + k + ' = ' + 60 / k + ' minutes pour un cadeau.', n + ' × ' + 60 / k + ' = ' + d + ' minutes, et ' + plus(a, d) + '.'));
  do { s = o.un([45, 75, 90, 150]); n = o.ent(8, 24, 2); d = n * s / 60; a = 1020 + o.ent(4, 28); } while (d % 1 || d < 12 || d > 45 || (a + d) % 60 === 0);
  M.push(regler('lanterne', a + d, a, 1, n + ' × ' + s + ' s', 'Un lutin allume une lanterne en ' + s + ' secondes. Il commence à ' + heure(a) + '.', 'À quelle heure aura-t-il allumé ' + n + ' lanternes ?', 'Il lui faut ' + n + ' × ' + s + ' = ' + mille(n * s) + ' secondes. Divise par 60 pour avoir des minutes.', mille(n * s) + ' ÷ 60 = ' + d + ' minutes, et ' + plus(a, d) + '.'));
  do { x = o.ent(61, 66); y = 60 * o.ent(61, 66) + o.un([10, 20, 40, 50]); k = o.ent(2, 6); l = [[x * 60, 'Lili'], [y, 'Nino'], [3600 + k * 60, 'Zoé']].sort(function (p, q) { return p[0] - q[0]; }); } while (l[0][0] === l[1][0] || l[1][0] === l[2][0] || l[2][0] - l[0][0] > 200);
  x = choisir('sapin', 1125, '? s', 'Le grand tour en luge : Lili met ' + x + ' minutes, Nino met ' + mille(y) + ' secondes et Zoé met 1 heure et ' + k + ' minutes.', 'Qui est le plus rapide ?', l[0][1], [l[1][1], l[2][1]], 'Mets tout dans la même unité : une heure, c’est 60 minutes, et une minute, 60 secondes.', 'En secondes : Lili, ' + mille(x * 60) + ' ; Nino, ' + mille(y) + ' ; Zoé, ' + mille(3600 + k * 60) + '.'); x.choix = ['Lili', 'Nino', 'Zoé']; x.range = true; M.push(x);
  do { x = o.un(PARTS); d = 60 / x[0] * x[1]; a = 1170 + o.ent(5, 35); } while (a + d > 1256 || a % 60 === 0 || (a + d) % 60 === 0);
  M.push(regler('reveillon', a + d, a, 1, x[2], 'Le repas du réveillon commence à ' + heure(a) + '. Le dessert arrive ' + x[2] + ' d’heure plus tard.', 'À quelle heure mange-t-on la bûche ?', 'Une heure, c’est 60 minutes. Partage en ' + x[0] + ' : 60 ÷ ' + x[0] + ' = ' + 60 / x[0] + ' minutes. Prends ' + x[1] + ' parts.', '60 ÷ ' + x[0] + ' × ' + x[1] + ' = ' + d + ' minutes, et ' + plus(a, d) + '. Miam, une bûche au chocolat !'));
  do { k = o.ent(4, 9); d = o.ent(7, 16); e = o.ent(10, 25, 5); n = k * d + e; } while (n < 61 || n > 165 || n % 60 === 0);
  M.push(regler('perenoel', 1440 - n, 1440, 1, k + ' × ' + d + ' + ' + e, 'Le Père Noël veut avoir fini à minuit. Il lui reste ' + k + ' villages, à ' + d + ' minutes chacun, et une pause de ' + e + ' minutes pour les rennes.', 'À quelle heure doit-il partir, au plus tard ?', 'Cela fait ' + k + ' × ' + d + ' + ' + e + ' = ' + n + ' minutes, soit ' + duree(n) + '. Recule depuis minuit.', k + ' × ' + d + ' + ' + e + ' = ' + n + ' minutes, et minuit moins ' + duree(n) + ', cela fait ' + heure(1440 - n) + '. En route, les rennes !'));
  return M;
}
var H = { MARCHES: MARCHES, CLES: CLES, marche0: marche0, PETITS: PETITS, minutes: minutes, secondes: secondes };
if (typeof module !== 'undefined' && module.exports) module.exports = H; else r.HorlogeMarches = H;
})(typeof window !== 'undefined' ? window : globalThis);
