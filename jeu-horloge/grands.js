/* L'horloge du réveillon, la marche 4 : les grands calculs d'heures (les six marches : marches.js).
 * Dix missions, du matin à minuit, tirées avec des nombres nouveaux à chaque partie : durées au-delà d'une heure, heures sur 24, calculs à l'envers,
 * retards à la minute près, fractions d'heure, durée entre deux instants, plusieurs étapes, heures d'autres pays. Une mission a la forme de celles de jeu.js ; `calcul` est l'opération, montrée après la réponse.
 * Sans écran : verifier.js refait chaque calcul à part. */
(function (r) {
'use strict';
var mod = function (a, n) { return ((a % n) + n) % n; };
function heure(t) { t = mod(t, 1440); return Math.floor(t / 60) + ' h ' + ('0' + t % 60).slice(-2); }      // sur 24 heures
function duree(m) { var h = Math.floor(m / 60), n = m % 60; return !h ? n + ' minutes' : (h === 1 ? '1 heure' : h + ' heures') + (n ? ' ' + n : ''); }
var FRACTIONS = [[15, 'un quart d’heure', '60 ÷ 4 = 15 minutes'], [20, 'un tiers d’heure', '60 ÷ 3 = 20 minutes'], [30, 'une demi-heure', '60 ÷ 2 = 30 minutes'], [40, 'deux tiers d’heure', '60 ÷ 3 × 2 = 40 minutes'], [45, 'trois quarts d’heure', '60 ÷ 4 × 3 = 45 minutes']];
function tirer(alea, enMots, ROUGE) {
  var ent = function (a, b, p) { p = p || 1; return a + p * Math.floor(alea() * ((b - a) / p + 1)); }, un = function (l) { return l[Math.floor(alea() * l.length)]; };
  function mission(ic, cible, depart, badge, titre, consigne, astuce, calcul, suite) {
    var m = { type: 'heure', long: true, grand: true, ic: ic, cible: cible, depart: depart, badge: badge, titre: titre, consigne: consigne, astuce: astuce, calcul: calcul, bravo: 'Il est ' + enMots(cible) + '. ' + calcul + '. ' + suite };
    if (cible > depart && cible - depart < 60) m.duree = cible - depart; return m;
  }
  // une aide pour avancer : d'abord les heures, puis jusqu'à l'heure pile, puis le reste
  function pas(de, m) { var h = Math.floor(m / 60), n = m % 60, x = de + h * 60, reste = 60 - x % 60, t = h ? (n ? 'D’abord ' : 'Avance de ') + (h > 1 ? h + ' heures' : n ? 'une heure' : '60 minutes, un tour complet') + ' : ' + heure(x) + '. ' : ''; return (t + (!n ? '' : x % 60 && n > reste ? 'Jusqu’à ' + heure(x + reste) + ', il y a ' + reste + ' minutes. Il en reste ' + (n - reste) + ' à ajouter.' : (h ? 'Puis' : 'La ' + ROUGE + ' avance de') + ' ' + n + ' minutes' + (h ? ' de plus.' : n % 5 ? '.' : ', soit ' + n / 5 + ' chiffres.'))).trim(); }
  function recul(de, m) { var h = Math.floor(m / 60), n = m % 60, x = de - h * 60, avant = x % 60, t = h ? 'Recule d’abord ' + (h > 1 ? 'de ' + h + ' heures' : 'd’une heure') + ' : ' + heure(x) + '. ' : ''; return (t + (!n ? '' : avant && n > avant ? 'Recule jusqu’à ' + heure(x - avant) + ' : ' + avant + ' minutes. Il en reste ' + (n - avant) + ' à enlever.' : 'Recule la ' + ROUGE + ' de ' + n + ' minutes, soit ' + n / 5 + ' chiffres.')).trim(); }
  var M = [], a, d, n, k, f, p;
  // 1. à l'envers : quand faut-il commencer ? (entre 7 h et 8 h, les lutins se réveillent)
  do { a = ent(480, 525, 5); d = ent(35, 80, 5); } while (a - d < 420 || a - d >= 480);
  M.push(mission('reveil', a - d, a, 'prêt à ' + heure(a), 'Le pain doit être prêt à ' + heure(a) + '. Il cuit ' + duree(d) + '.', 'À quelle heure faut-il le mettre au four ? Recule les aiguilles.', recul(a, d), heure(a) + ' moins ' + duree(d) + ', cela fait ' + heure(a - d), 'Que ça sent bon !'));
  // 2. une durée de plus d'une heure
  do { a = ent(545, 580, 5); d = ent(65, 100, 5); } while (a + d > 670 || (a + d) % 60 === 0);
  M.push(mission('lutin', a + d, a, '+ ' + duree(d), 'La partie de boules de neige commence à ' + heure(a) + ' et dure ' + duree(d) + '.', 'À quelle heure se termine-t-elle ?', pas(a, d), heure(a) + ' plus ' + duree(d) + ', cela fait ' + heure(a + d), 'Tout le monde est trempé !'));
  // 3. plusieurs fois la même durée
  a = M[1].cible + 5; do { k = ent(3, 5); d = ent(10, 20, 5); } while (a + k * d > 715 && k * d > 30);
  if (a + k * d > 715) { k = 2; d = 10; if (a + 20 > 715) a = 690; }
  M.push(mission('neige', a + k * d, a, k + ' × ' + d + ' min', 'Il est ' + heure(a) + '. Les lutins vont faire ' + k + ' bonshommes de neige, à ' + d + ' minutes chacun.', 'À quelle heure auront-ils fini ?', k + ' fois ' + d + ' minutes, cela fait ' + k * d + ' minutes. ' + pas(a, k * d), k + ' × ' + d + ' = ' + k * d + ' minutes, et ' + heure(a) + ' plus ' + k * d + ' minutes, cela fait ' + heure(a + k * d), 'Quelle belle équipe !'));
  // 4. l'heure sur 24 heures et un retard, à la minute près
  do { a = ent(725, 755); d = ent(17, 50); } while (a + d > 805 || (a + d) % 60 === 0 || a % 5 === 0 || d % 5 === 0);
  M.push(mission('midi', a + d, a, 'retard : ' + d + ' min', 'Le facteur devait arriver à ' + heure(a) + ', pendant le repas. Il a ' + d + ' minutes de retard.', 'À quelle heure arrive-t-il ?', pas(a, d), heure(a) + ' plus ' + d + ' minutes, cela fait ' + heure(a + d), 'Il apporte une lettre du Père Noël !')); M[3].pas = 1;
  // 5. l'après-midi : trajet, pause, trajet
  a = ent(815, 830, 5); n = ent(25, 45, 5); k = ent(10, 15, 5); d = ent(25, 45, 5);
  M.push(mission('luge', a + n + k + d, a, n + ' + ' + k + ' + ' + d + ' min', 'Départ en luge à ' + heure(a) + '. La montée prend ' + n + ' minutes, la pause ' + k + ' minutes et la descente ' + d + ' minutes.', 'À quelle heure arrive la luge ?', 'Ajoute d’abord les trois durées : ' + n + ' + ' + k + ' + ' + d + ' = ' + (n + k + d) + ' minutes. ' + pas(a, n + k + d), n + ' + ' + k + ' + ' + d + ' = ' + (n + k + d) + ' minutes, et l’on arrive à ' + heure(a + n + k + d), 'Quelle glissade !'));
  // 6. à l'envers, de l'après-midi : quand part-il ?
  do { a = ent(1025, 1075, 5); d = ent(40, 105, 5); } while (a - d < 965 || a - d > 1010);
  M.push(mission('gouter', a - d, a, 'arrivée à ' + heure(a), 'Lili la lutine arrive chez sa grand-mère à ' + heure(a) + ', après ' + duree(d) + ' de marche.', 'Elle est partie juste après le goûter. À quelle heure ?', recul(a, d), heure(a) + ' moins ' + duree(d) + ', cela fait ' + heure(a - d), 'Sa grand-mère a fait des gaufres !'));
  // 7. une fraction d'heure
  f = un(FRACTIONS); a = ent(1025, 1065, 5);
  M.push(mission('lanterne', a + f[0], a, '+ ' + f[1], 'Il est ' + heure(a) + '. Les lanternes s’allument dans ' + f[1] + '.', 'À quelle heure s’allument-elles ?', 'Une heure, c’est 60 minutes : ' + f[2] + '.', f[2] + ', et ' + heure(a) + ' plus ' + f[0] + ' minutes, cela fait ' + heure(a + f[0]), 'Que de jolies lumières !'));
  // 8. l'heure ailleurs dans le monde, en hiver (aucun pays n'est à l'heure d'été en même temps que l'Europe)
  p = un([['À New York, il est', -6], ['À Tokyo, il est', 8], ['À Pékin, il est', 7], ['À Dakar, il est', -1], ['À New Delhi, il est', 4.5]]); a = ent(1125, 1165, 5); d = Math.abs(p[1]) * 60; n = a + p[1] * 60;
  M.push(mission('lanterne', a, 1080, (p[1] < 0 ? '− ' : '+ ') + duree(d).replace(' heures', ' h').replace(' heure', ' h'), p[0] + ' ' + heure(n) + (n >= 1440 ? ' et c’est déjà demain' : '') + '. Là-bas, on a ' + duree(d) + ' ' + (p[1] < 0 ? 'de retard sur' : 'd’avance sur') + ' le village.', 'Quelle heure est-il au village, ce soir ?', p[1] < 0 ? 'Là-bas, il est plus tôt. Au village, il faut donc ajouter ' + duree(d) + ' à ' + heure(n) + '.' : 'Là-bas, il est plus tard. Au village, il faut donc enlever ' + duree(d) + ' à ' + heure(n) + '.', heure(n) + (p[1] < 0 ? ' plus ' : ' moins ') + duree(d) + ', cela fait ' + heure(a), 'Le Père Noël connaît toutes ces heures par cœur !'));
  // 9. la durée entre deux instants, en passant une heure pile
  do { a = ent(1175, 1190, 5); d = ent(65, 85, 5); } while (a + d > 1265 || (a + d) % 60 === 0 || a % 60 === 0 || (a + d) % 60 >= a % 60); n = 60 - a % 60;
  M.push({ type: 'choix', long: true, grand: true, ic: 'reveillon', t: a, badge: '? h ?', titre: 'Le repas du réveillon commence à ' + heure(a) + '. La bûche arrive à ' + heure(a + d) + '.', consigne: 'Combien de temps a-t-on attendu la bûche ?', bon: duree(d), choix: [duree(d), duree(d + 10), duree(d + 60)], film: [a, a + d],
    astuce: 'De ' + heure(a) + ' jusqu’à l’heure pile, il y a ' + n + ' minutes. Ensuite, compte jusqu’à ' + heure(a + d) + '.', bravo: n + ' minutes, plus ' + duree(d - n) + ', cela fait ' + duree(d) + '. Miam, une bûche au chocolat !' });
  // 10. la tournée du Père Noël : multiplier, puis reculer depuis minuit
  do { k = ent(4, 12); d = ent(5, 20, 5); } while (k * d < 45 || k * d > 150 || k * d % 60 === 0);
  M.push(mission('perenoel', 1440 - k * d, 1440, k + ' × ' + d + ' min', 'Le Père Noël veut avoir fini à minuit. Il lui reste ' + k + ' villages, à ' + d + ' minutes chacun.', 'À quelle heure doit-il partir, au plus tard ?', k + ' fois ' + d + ' minutes, cela fait ' + duree(k * d) + '. ' + recul(1440, k * d), k + ' × ' + d + ' = ' + k * d + ' minutes, et minuit moins ' + duree(k * d) + ', cela fait ' + heure(1440 - k * d), 'En route, les rennes !'));
  return M;
}
var G = { tirer: tirer, heure: heure, duree: duree };
if (typeof module !== 'undefined' && module.exports) module.exports = G; else r.HorlogeGrands = G;
})(typeof window !== 'undefined' ? window : globalThis);
