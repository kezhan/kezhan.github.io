// Le chemin de l'école : la série difficile (9). Huit missions faites de « tours » tirés au hasard ou écrits ici.
//   calcul : { d (d.k = la sorte), dit, lignes: [[image, nom, valeur]], bon, unite, fait, aide, pieges }   un pavé de chiffres
//   choix  : { dit, panneau | img, rep: [[texte, pourquoi non (vide = la bonne)]], fait }
//   ordre  : { dit, feux: { N, E, S, O }, ordre, fait }   un carrefour vu du ciel : qui passe d'abord ?
// Règles simples de l'école de conduite : réaction = dizaines × 3, freinage = dizaines × dizaines (doublé sous la pluie). Tout est refait par verifier.js.
var Grands = (function () {
'use strict';
var NB = '\u00a0';
function e(a, b) { return a + Math.floor(Math.random() * (b - a + 1)); }
function un(l) { return l[e(0, l.length - 1)]; }
function melange(l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = e(0, i), t = l[i]; l[i] = l[j]; l[j] = t; } return l; }
function nb(n) { return String(n).replace(/\B(?=(\d{3})+$)/g, NB); }
function km(m) { return m % 1000 ? nb(m) + NB + 'm' : m / 1000 + NB + 'km'; }
function calcul(d, dit, lignes, bon, unite, fait, aide, pieges) {
  var p = {}; Object.keys(pieges || {}).forEach(function (k) { if (+k > 0 && +k !== bon) p[k] = pieges[k]; });
  return { t: 'calcul', d: d, dit: dit, lignes: lignes, bon: bon, unite: unite, fait: fait, aide: aide, pieges: p };
}
var REAC = ['cours', 'pour réagir', 'dizaines × 3'], FREIN = ['stopMain', 'pour freiner', 'dizaines × dizaines'];
function allure(v) { return ['voiture', 'vitesse', v + NB + 'km/h']; }
var C = {
  reaction: function () { var v = un([30, 50, 70, 80, 90, 110]), z = v / 10, p = {}; p[z * z] = 'Ça, c’est le freinage. Pour la réaction, on multiplie par 3.';
    return calcul({ k: 'reaction', v: v }, 'Le conducteur voit un danger. Combien de mètres roule-t-il avant de toucher le frein' + NB + '?', [allure(v), REAC], z * 3, 'm', z + ' × 3 = ' + z * 3 + '. Pendant qu’il réagit, la voiture avance déjà de ' + z * 3 + ' m.', 'Dans ' + v + ', il y a ' + z + ' dizaines.', p); },
  freinage: function () { var v = un([30, 50, 70, 80, 90]), z = v / 10, p = {}; p[z * 3] = 'Ça, c’est la réaction. Pour le freinage, on multiplie les dizaines par elles-mêmes.'; p[z * 2] = 'On multiplie ' + z + ' par ' + z + ', pas par 2.';
    return calcul({ k: 'freinage', v: v }, 'Combien de mètres faut-il ensuite pour freiner, sur route sèche' + NB + '?', [allure(v), FREIN], z * z, 'm', z + ' × ' + z + ' = ' + z * z + '. Plus on va vite, plus le freinage est long.', 'Dans ' + v + ', il y a ' + z + ' dizaines.', p); },
  arret: function () { var v = un([30, 50, 70, 80, 90]), z = v / 10, b = z * 3 + z * z, p = {}; p[z * z] = 'N’oublie pas la distance de réaction.'; p[z * 3] = 'N’oublie pas la distance de freinage.';
    return calcul({ k: 'arret', v: v }, 'Quelle distance faut-il en tout pour s’arrêter' + NB + '?', [allure(v), REAC, FREIN], b, 'm', z * 3 + ' + ' + z * z + ' = ' + b + '. À ' + v + ' km/h, il faut ' + b + ' m pour s’arrêter.', 'Calcule la réaction, puis le freinage, et additionne les deux.', p); },
  pluie: function () { var v = un([30, 50, 70, 80, 90]), z = v / 10, b = z * 3 + 2 * z * z, p = {}; p[z * 3 + z * z] = 'C’est la distance sur route sèche. Sous la pluie, le freinage double.'; p[2 * (z * 3 + z * z)] = 'Seul le freinage double. Le temps de réaction ne change pas.';
    return calcul({ k: 'pluie', v: v }, 'Il pleut' + NB + ': le freinage est deux fois plus long. Quelle est la distance d’arrêt' + NB + '?', [allure(v), REAC, ['stopMain', 'pour freiner', '2 × dizaines × dizaines']], b, 'm', z * 3 + ' + 2 × ' + z * z + ' = ' + b + '. Sous la pluie, il faut ' + b + ' m.', 'Réaction, plus deux fois le freinage.', p); },
  marge: function () { var v = un([30, 50, 70]), z = v / 10, a = z * 3 + z * z, m = e(3, 15), D = a + m, p = {}; p[a] = 'C’est la distance d’arrêt. Combien reste-t-il jusqu’au ballon' + NB + '?';
    return calcul({ k: 'marge', v: v, D: D }, 'Un ballon roule sur la route. À combien de mètres du ballon la voiture s’arrête-t-elle' + NB + '?', [allure(v), ['ballon', 'le ballon est à', D + NB + 'm'], REAC, FREIN], m, 'm', 'Pour s’arrêter' + NB + ': ' + z * 3 + ' + ' + z * z + ' = ' + a + ' m. Il reste ' + D + ' − ' + a + ' = ' + m + ' m.', 'Calcule d’abord toute la distance d’arrêt.', p); },
  pied: function () { var d = un([400, 800, 1200, 1600, 2000, 2400]), p = {}; p[d / 200] = 'Ça, c’est le temps à vélo.';
    return calcul({ k: 'pied', d: d }, 'Combien de minutes dure le trajet à pied' + NB + '?', [['plan', 'distance', km(d)], ['marche', 'à pied, 1 minute', '80' + NB + 'm']], d / 80, 'min', nb(d) + ' ÷ 80 = ' + d / 80 + '. Il faut ' + d / 80 + ' minutes.', 'En 10 minutes, on marche 800 m. Pars de là.', p); },
  velo: function () { var d = e(4, 15) * 400, p = {}; p[d / 80] = 'Ça, c’est le temps à pied.';
    return calcul({ k: 'velo', d: d }, 'Combien de minutes dure le trajet à vélo' + NB + '?', [['plan', 'distance', km(d)], ['velo', 'à vélo, 1 minute', '200' + NB + 'm']], d / 200, 'min', nb(d) + ' ÷ 200 = ' + d / 200 + '. Il faut ' + d / 200 + ' minutes.', 'Combien de minutes faut-il pour faire 1 000 m' + NB + '?', p); },
  gain: function () { var d = e(2, 7) * 400, a = d / 80, b = d / 200, p = {}; p[a] = 'C’est le temps à pied. Compare avec le vélo.'; p[b] = 'C’est le temps à vélo. Compare avec la marche.';
    return calcul({ k: 'gain', d: d }, 'Combien de minutes gagne-t-on à vélo plutôt qu’à pied' + NB + '?', [['plan', 'distance', km(d)], ['marche', 'à pied, 1 minute', '80' + NB + 'm'], ['velo', 'à vélo, 1 minute', '200' + NB + 'm']], a - b, 'min', 'À pied ' + a + ' min, à vélo ' + b + ' min' + NB + ': on gagne ' + (a - b) + ' minutes.', 'Calcule les deux durées, puis la différence.', p); },
  vitesse: function () { var v = un([30, 60, 90, 120]), m = un([2, 4, 5, 6, 10]), b = v * 1000 / 60 * m, p = {}; p[v * 1000 / 60] = 'C’est la distance en une seule minute.';
    return calcul({ k: 'vitesse', v: v, m: m }, 'Combien de mètres fait cette voiture en ' + m + ' minutes' + NB + '?', [allure(v), ['plan', 'en 60 minutes', nb(v * 1000) + NB + 'm']], b, 'm', 'En 1 minute' + NB + ': ' + nb(v * 1000) + ' ÷ 60 = ' + nb(v * 1000 / 60) + ' m. En ' + m + ' minutes' + NB + ': ' + nb(b) + ' m.', 'Cherche d’abord la distance en une minute' + NB + ': divise par 60.', p); },
  retard: function () { var h = 480 + e(5, 10) * 5, a = e(1, 4) * 5, d = a * 80, b = h - 480 - a, p = {}; p[h - 480] = 'C’est l’heure de la cloche. Il faut partir plus tôt.'; p[a] = 'C’est la durée du trajet. À quelle heure faut-il partir' + NB + '?';
    return calcul({ k: 'retard', d: d, h: h - 480 }, 'Noa va à l’école à pied et veut arriver juste à l’heure. Le départ est à 8 heures et combien de minutes' + NB + '?', [['cours', 'la cloche sonne à', '8' + NB + 'h' + NB + (h - 480)], ['plan', 'distance', km(d)], ['marche', 'à pied, 1 minute', '80' + NB + 'm']], b, 'min', 'Le trajet dure ' + a + ' min, et ' + (h - 480) + ' − ' + a + ' = ' + b + '. On part à 8 h ' + (b < 10 ? '0' : '') + b + '.', 'Calcule la durée du trajet, puis recule depuis l’heure de la cloche.', p); }
};

/* ───── le carrefour : chacun va tout droit ; DROITE[x] = la branche à droite de celui qui arrive par x ───── */
var DROITE = { S: 'E', E: 'N', N: 'O', O: 'S' }, GENRES = [['la voiture rouge', '#e2533b'], ['la voiture bleue', '#3d8fd1'], ['la voiture jaune', '#f5b93a']];
function carrefour(n, signe) {
  // une chaîne : le premier n'a personne à sa droite, chacun des suivants a le précédent à sa droite
  var x = un(['N', 'E', 'S', 'O']), l = [x]; while (l.length < n) l.push(Object.keys(DROITE).filter(function (k) { return DROITE[k] === l[l.length - 1]; })[0]);
  var g = melange(GENRES).slice(0, n), velo = Math.random() < .5 ? e(0, n - 1) : -1, qui = {}, ordre = l.slice(), t;
  l.forEach(function (b, i) { qui[b] = { nom: i === velo ? 'le vélo' : g[i][0], coul: i === velo ? '#2fae54' : g[i][1], velo: i === velo }; });
  if (signe) { qui[l[0]].signe = signe; ordre = l.slice(1).concat(l[0]); }   // le premier de la chaîne a un panneau : il passe en dernier
  function N(b) { return qui[b].nom; }
  function maj(s) { return s[0].toUpperCase() + s.slice(1); }
  t = signe ? maj(N(l[0])) + (signe === 'stop' ? ' a un stop' : ' doit céder le passage') + NB + ': ' + (n > 2 ? 'les autres passent d’abord, en gardant la priorité à droite.' : 'l’autre passe d’abord.') : maj(N(l[0])) + ' n’a personne à sa droite' + NB + ': c’est à son tour. Les autres suivent, de droite en droite.';
  return { t: 'ordre', dit: (n > 2 ? 'Tous les trois' : 'Tous les deux') + ' vont tout droit. Touche ' + (n > 2 ? 'les véhicules' : 'les deux véhicules') + ' dans l’ordre où ils passent.', qui: qui, ordre: ordre, fait: t,
    aide: signe ? 'Regarde le panneau' + NB + ': ' + (signe === 'stop' ? 'au stop' : 'avec ce triangle') + ', on laisse passer tout le monde. Pour les autres, c’est la priorité à droite.' : 'Pas de panneau' + NB + ': priorité à droite. Mets-toi à la place du conducteur. Qui n’a personne à sa droite' + NB + '?' };
}

function Q(dit, vue, rep, fait) { return { t: 'choix', dit: dit, panneau: vue[0] === '#' ? vue.slice(1) : '', img: vue[0] === '#' ? '' : vue, rep: rep, fait: fait }; }
var QCM = {
  signe: [
    Q('Tu es à vélo et tu vois ce panneau. Que fais-tu' + NB + '?', '#cedez', [['Je ralentis et je laisse passer ceux de l’autre route.', ''], ['Je m’arrête toujours, même si la route est vide.', 'Ça, c’est le stop. Ici, on ralentit, et on s’arrête seulement si quelqu’un arrive.'], ['Je passe le premier.', 'C’est le contraire' + NB + ': «\u00a0céder\u00a0», c’est laisser la place.']], 'Céder le passage' + NB + ': on ralentit, on regarde, on laisse passer.'),
    Q('Que dit ce panneau à un cycliste' + NB + '?', '#sensInterdit', [['Je n’entre pas par ici, je prends une autre rue.', ''], ['J’entre, car un vélo n’est pas une voiture.', 'Sans panneau spécial pour les vélos, le sens interdit est aussi pour toi.'], ['La rue est fermée dans les deux sens.', 'Ça, c’est le rond blanc bordé de rouge. Ici, on peut arriver de l’autre côté.']], 'Le sens interdit vaut aussi pour les vélos, sauf si un petit panneau dit le contraire.'),
    Q('Quelle différence avec la piste au panneau carré' + NB + '?', '#pisteObligatoire', [['Rond bleu' + NB + ': la piste est obligatoire. Carré bleu' + NB + ': elle est conseillée.', ''], ['Aucune, c’est le même panneau.', 'La forme compte' + NB + ': le rond bleu oblige, le carré bleu informe.'], ['Le rond bleu interdit les vélos.', 'Une interdiction est bordée de rouge, pas bleue.']], 'Rond bleu, obligation. Carré bleu, indication.'),
    Q('Ce panneau est au bord de la route. Où est le danger' + NB + '?', '#dangerPassage', [['Un peu plus loin' + NB + ': un passage pour piétons arrive.', ''], ['Juste ici, sous le panneau.', 'Un triangle prévient à l’avance, pour laisser le temps de ralentir.'], ['Il n’y a pas de danger, c’est une information.', 'Un triangle bordé de rouge annonce toujours un danger.']], 'Le triangle prévient avant. Le carré bleu se trouve au passage même.'),
    Q('Une voiture arrive devant ce panneau. Que fait-elle' + NB + '?', '#stop', [['Elle s’arrête complètement, même si la route est vide.', ''], ['Elle ralentit seulement.', 'Au stop, les roues s’arrêtent vraiment.'], ['Elle klaxonne et elle passe.', 'Le klaxon ne donne pas la priorité.']], 'Au stop, tout le monde s’arrête, à chaque fois.'),
    Q('Où sommes-nous, si ce panneau est à l’entrée de la rue' + NB + '?', '#trente', [['Dans une rue où personne ne dépasse 30 km/h.', ''], ['Dans une rue où il faut rouler au moins à 30 km/h.', 'Un rond bordé de rouge interdit' + NB + ': ici, d’aller plus vite que 30.'], ['À 30 km de l’école.', 'Le nombre est une vitesse, pas une distance.']], 'Rond bordé de rouge' + NB + ': interdit de dépasser 30 km/h.')
  ],
  ville: [
    Q('Au feu rouge, un grand rectangle avec un vélo est peint devant les voitures. À quoi sert ce «\u00a0sas\u00a0»' + NB + '?', 'velo', [['À attendre devant les voitures, bien visible.', ''], ['À garer son vélo.', 'On ne se gare jamais au milieu de la route.'], ['À passer au rouge.', 'Le feu rouge arrête aussi les vélos.']], 'Dans le sas, les conducteurs te voient avant de démarrer.'),
    Q('Tu longes des voitures garées à vélo. Où roules-tu' + NB + '?', 'garees', [['À un mètre d’elles, au cas où une portière s’ouvre.', ''], ['Tout contre elles, pour laisser la place.', 'Une portière peut s’ouvrir d’un coup. Garde un mètre.'], ['Entre elles, en zigzag.', 'Si tu disparais entre deux voitures, plus personne ne te voit.']], 'Une portière ouverte prend presque un mètre' + NB + ': garde tes distances.'),
    Q('En ville, quelle place une voiture doit-elle laisser pour dépasser un vélo' + NB + '?', 'voiture', [['Au moins 1 mètre.', ''], ['Au moins 20 centimètres.', 'C’est beaucoup trop près' + NB + ': le vélo peut faire un écart.'], ['Aucune, si elle va doucement.', 'Même doucement, il faut de la place.']], '1 mètre en ville, et 1 mètre et demi à la campagne.'),
    Q('Tu arrives à vélo à un rond-point français avec des triangles «\u00a0cédez le passage\u00a0». Qui passe d’abord' + NB + '?', '#cedez', [['Ceux qui tournent déjà dans le rond-point.', ''], ['Moi, car je viens de droite.', 'Avec le triangle, la priorité à droite ne compte plus' + NB + ': on cède.'], ['Le plus gros véhicule.', 'La taille ne donne jamais la priorité.']], 'On entre quand la place est libre.'),
    Q('En France, jusqu’à quel âge le casque est-il obligatoire à vélo' + NB + '?', 'casque', [['Jusqu’à ses 12 ans, et il reste très utile après.', ''], ['Jusqu’à ses 5 ans.', 'La loi protège les enfants bien plus longtemps' + NB + ': jusqu’à 12 ans.'], ['Il n’est jamais obligatoire.', 'Si, pour les enfants de moins de 12 ans, même passagers.']], 'Moins de 12 ans' + NB + ': casque obligatoire. Après, on le garde quand même.'),
    Q('Tu veux tourner à gauche à vélo. Que fais-tu d’abord' + NB + '?', 'brasG', [['Je regarde derrière moi, puis je tends le bras gauche.', ''], ['Je tourne vite, avant les voitures.', 'Il faut d’abord savoir qui arrive derrière, puis prévenir.'], ['Je tends le bras droit.', 'Le bras montre le côté où tu vas' + NB + ': ici, à gauche.']], 'Regarder, prévenir, puis tourner.'),
    Q('Pourquoi ne met-on pas d’écouteurs à vélo' + NB + '?', 'o_ecouteurs', [['On n’entend plus les dangers, et c’est interdit.', ''], ['Parce que le vent les fait tomber.', 'Le vrai danger, c’est de ne plus entendre une voiture ou une sirène.'], ['Parce que la musique fait pédaler trop vite.', 'Ce n’est pas la vitesse' + NB + ': c’est ce que l’on n’entend plus.']], 'À vélo, les oreilles voient ce que les yeux ne voient pas.')
  ],
  loi: [
    Q('En France, à partir de quel âge peut-on conduire une trottinette électrique sur la route' + NB + '?', 'bordRoute', [['14 ans.', ''], ['8 ans.', 'Elle va jusqu’à 25 km/h' + NB + ': la loi demande au moins 14 ans.'], ['Il n’y a pas d’âge.', 'Si' + NB + ': la loi demande au moins 14 ans.']], '14 ans, seul dessus, et pas sur le trottoir.'),
    Q('Combien de personnes peuvent monter sur une trottinette électrique' + NB + '?', 'bordRoute', [['Une seule.', ''], ['Deux, si on se tient bien.', 'À deux, on freine mal et on tombe. C’est interdit.'], ['Trois, avec un petit.', 'C’est très dangereux, et interdit.']], 'Une trottinette, une personne.'),
    Q('Le feu des voitures passe à l’orange. Que doit faire le conducteur' + NB + '?', 'voiture', [['S’arrêter, sauf s’il est déjà trop près pour freiner sans danger.', ''], ['Accélérer pour passer.', 'Accélérer rend le carrefour encore plus dangereux.'], ['Rien, l’orange ne veut rien dire.', 'L’orange annonce le rouge' + NB + ': on s’arrête.']], 'Orange, c’est «\u00a0arrête-toi\u00a0», pas «\u00a0dépêche-toi\u00a0».'),
    Q('Le conducteur lit un message en roulant. Quel est le plus grand danger' + NB + '?', 'telephone', [['Il ne regarde plus la route pendant plusieurs secondes.', ''], ['Il va user son téléphone.', 'Pense à la distance' + NB + ': à 50 km/h, on fait 14 mètres par seconde.'], ['Il va arriver en retard.', 'Le danger est bien plus grave' + NB + ': il roule sans voir.']], 'À 50 km/h, deux secondes sans regarder font presque 28 mètres.'),
    Q('Tu descends du bus et tu dois traverser. Quand traverses-tu' + NB + '?', 'sansFeu', [['Quand le bus est reparti et que je vois loin.', ''], ['Juste devant le bus, il est arrêté.', 'Le bus te cache' + NB + ': les autres conducteurs ne te voient pas.'], ['Juste derrière le bus.', 'Derrière non plus, tu ne vois pas ce qui arrive.']], 'On attend que le bus parte' + NB + ': alors on voit, et on est vu.'),
    Q('En ville, pourquoi 30 km/h plutôt que 50' + NB + '?', '#trente', [['La voiture s’arrête bien plus court, et les chocs sont moins graves.', ''], ['Pour que les voitures fassent plus de bruit.', 'C’est l’inverse' + NB + ': moins vite, c’est souvent moins de bruit.'], ['Pour gagner du temps.', 'On perd quelques secondes, mais on évite des accidents.']], 'Distance d’arrêt' + NB + ': 18 m à 30 km/h, 40 m à 50 km/h.'),
    Q('Une ligne blanche continue sépare les deux côtés de la route. Que veut-elle dire' + NB + '?', 'bordRoute', [['Interdit de la franchir ou de rouler dessus.', ''], ['On peut dépasser quand on veut.', 'Ça, c’est quand les traits sont séparés, et si la voie est libre.'], ['La route est réservée aux vélos.', 'Une voie pour vélos porte un dessin de vélo.']], 'Ligne continue' + NB + ': chacun reste de son côté.')
  ],
  secours: [
    Q('Quel numéro permet d’appeler les secours par message, quand on n’entend pas ou ne parle pas' + NB + '?', 'telephone', [['Le 114.', ''], ['Le 15.', 'Le 15 est le SAMU, par la voix. Pour écrire, c’est le 114.'], ['Le 18.', 'Le 18, ce sont les pompiers, par la voix. Pour écrire, c’est le 114.']], 'Le 114 marche par message' + NB + ': utile aussi quand on ne peut pas parler.'),
    Q('Une personne à terre ne répond pas mais respire. Comment les secouristes la placent-ils en attendant' + NB + '?', 'appelle', [['Sur le côté, pour qu’elle respire bien.', ''], ['Debout contre un mur.', 'Elle tomberait. On ne met jamais debout une personne inconsciente.'], ['Assise, la tête en arrière.', 'Elle pourrait s’étouffer. On la tourne sur le côté.']], 'On l’appelle la position latérale de sécurité. On l’apprend avec un formateur.'),
    Q('Au téléphone, que dis-tu en premier aux secours' + NB + '?', 'telephone', [['L’endroit exact où je suis.', ''], ['Le nom de ma maîtresse.', 'Si la communication coupe, il faut qu’ils sachent où venir.'], ['La couleur des voitures.', 'Ils en auront peut-être besoin, mais pas d’abord.']], 'L’endroit d’abord' + NB + ': même si l’appel coupe, les secours peuvent partir.'),
    Q('Un motard est tombé. Peux-tu lui enlever son casque' + NB + '?', 'casque', [['Non, on n’y touche pas' + NB + ': son cou est peut-être blessé.', ''], ['Oui, pour qu’il soit à l’aise.', 'Bouger sa tête peut aggraver une blessure du cou.'], ['Oui, s’il fait chaud.', 'Même s’il fait chaud, on laisse faire les secours.']], 'On ne touche pas au casque. On prévient, on reste près de lui.'),
    Q('Une voiture en panne est arrêtée la nuit au bord de la route. Que font d’abord les passagers' + NB + '?', 'o_gilet', [['Ils mettent un gilet fluo et vont derrière la barrière.', ''], ['Ils attendent dans la voiture.', 'Une autre voiture pourrait la heurter. On se met à l’abri derrière la barrière.'], ['Ils poussent la voiture sur la route.', 'Personne ne marche sur la route, surtout la nuit.']], 'D’abord se protéger' + NB + ': gilet, puis derrière la barrière.')
  ]
};
function qcm(k, n) { return melange(QCM[k]).slice(0, n || 99); }

var MISSIONS = [
  { id: 'reagir', titre: 'S’arrêter à temps', img: 'voiture', bravo: 'Bien calculé !', regle: 'Une voiture ne s’arrête jamais d’un coup' + NB + ': il faut réagir, puis freiner. Deux fois plus vite, c’est bien plus de deux fois plus long.', tours: function () { return [C.reaction(), C.freinage(), C.arret(), C.arret(), C.marge()]; } },
  { id: 'droite', titre: 'La priorité à droite', img: 'cours', bravo: 'Carrefour bien lu !', regle: 'Sans panneau ni feu, je laisse passer celui qui vient de ma droite. À vélo aussi.', tours: function () { return [carrefour(2), carrefour(3), carrefour(3), carrefour(3)]; } },
  { id: 'signe', titre: 'Lire et décider', img: 'panneaux', bravo: 'Panneaux compris !', regle: 'Rond rouge, interdiction. Triangle, danger. Rond bleu, obligation. Carré bleu, indication.', tours: function () { return qcm('signe'); } },
  { id: 'trajets', titre: 'Bien partir', img: 'plan', bravo: 'Toujours à l’heure !', regle: 'À pied, on fait environ 800 m en 10 minutes' + NB + '; à vélo, 2 km.', tours: function () { return [C.pied(), C.velo(), C.gain(), C.vitesse(), C.retard()]; } },
  { id: 'ville', titre: 'Le vélo en ville', img: 'velo', bravo: 'Cycliste averti !', regle: 'Être vu, garder ses distances, regarder derrière soi et prévenir avant de tourner.', tours: function () { return qcm('ville'); } },
  { id: 'signes', titre: 'Stop et cédez', img: 'stopMain', bravo: 'Priorités comprises !', regle: 'Au stop et au cédez le passage, on laisse passer les autres. Entre eux, c’est la priorité à droite.', tours: function () { return melange([carrefour(2, 'stop'), carrefour(3, 'cedez'), carrefour(3, 'stop'), carrefour(3)]); } },
  { id: 'secours', titre: 'Les bons gestes', img: 'telephone', bravo: 'Secouriste en herbe !', regle: 'Protéger, alerter, secourir. Le 112 partout en Europe, le 114 par message.', tours: function () { return qcm('secours'); } },
  { id: 'loi', titre: 'Le code de la route', img: 'formes', bravo: 'Tu connais la loi !', regle: 'Les règles sont les mêmes pour tous' + NB + ': elles rendent chacun prévisible.', tours: function () { return qcm('loi'); } },
  { id: 'examen', titre: 'Le grand examen', img: 'examen', tol: 4, bravo: 'Examen réussi !', regle: 'Tu sais lire un carrefour, un panneau et une distance d’arrêt. Reste toujours attentif.', tours: function () { return [C.pluie()].concat(qcm('loi', 1), carrefour(3, 'cedez'), qcm('ville', 2), C.pluie(), qcm('signe', 1), carrefour(3), qcm('secours', 1), C.marge()); } }
];

/* ───── à l'écran ───── */
var ici = null;     // le tour en cours, pour les essais (outils/ages.js)
var COCHE = '<svg viewBox="0 0 24 24" width="30" height="30" aria-hidden="true"><path d="M5 12.500l4.800 5L19 7" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/></svg>';
function pips(n, t) { var s = ''; for (var k = 0; k < n; k++) s += '<i class="' + (k < t ? 'on' : k === t ? 'la' : '') + '"></i>'; return '<div class="pips">' + s + '</div>'; }
function dessinCarrefour(D, t) {
  var s = '<rect width="320" height="320" rx="22" fill="#a9d684"/><path d="M112 0H208V112H320V208H208V320H112V208H0V112H112Z" fill="#6d7587"/><path d="M160 6V98M160 222V314M6 160H98M222 160H314" stroke="#fff" stroke-width="4" stroke-dasharray="14 11"/>';
  [[18, 20], [270, 22], [20, 266], [266, 268]].forEach(function (p) { s += '<rect x="' + p[0] + '" y="' + p[1] + '" width="34" height="34" rx="7" fill="#f4e3c1" stroke="#23304a" stroke-width="3"/>'; });
  // on dessine tout comme si l'on arrivait du bas, puis on tourne : 0 = S, 90 = O, 180 = N, 270 = E
  var A = { S: 0, O: 90, N: 180, E: 270 };
  Object.keys(t.qui).forEach(function (b) {
    var q = t.qui[b], corps = q.velo ? '<circle cx="184" cy="232" r="9" fill="none" stroke="#23304a" stroke-width="4"/><circle cx="184" cy="276" r="9" fill="none" stroke="#23304a" stroke-width="4"/><path d="M184 232V276M172 240H196" stroke="' + q.coul + '" stroke-width="6" stroke-linecap="round"/><circle cx="184" cy="256" r="10" fill="#fff" stroke="' + q.coul + '" stroke-width="5"/>'
      : '<rect x="166" y="222" width="36" height="62" rx="11" fill="' + q.coul + '" stroke="#23304a" stroke-width="3.500"/><rect x="171" y="236" width="26" height="13" rx="4" fill="#dff0fb"/><rect x="172" y="266" width="24" height="9" rx="4" fill="#dff0fb"/><path d="M171 224h7M190 224h7" stroke="#fff6c9" stroke-width="4" stroke-linecap="round"/>';
    s += '<g transform="rotate(' + A[b] + ' 160 160)"><path d="M184 214V196M177 203l7-8 7 8" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/>' + (q.signe ? '<path d="M164 213H206" stroke="#fff" stroke-width="7"' + (q.signe === 'stop' ? '' : ' stroke-dasharray="8 6"') + '/>' : '') +
      '<g class="vh" data-k="' + b + '" tabindex="0" role="button" aria-label="' + q.nom + '"><rect x="154" y="212" width="60" height="84" rx="12" fill="transparent"/>' + corps + '</g></g>';
    // le panneau reste droit : on tourne sa place, pas son dessin
    if (q.signe) { var a = A[b] * Math.PI / 180, x = 236 - 160, y = 226 - 160, X = 160 + x * Math.cos(a) - y * Math.sin(a), Y = 160 + x * Math.sin(a) + y * Math.cos(a); s += '<g transform="translate(' + (X - 23) + ' ' + (Y - 23) + ') scale(.46)">' + D.P[q.signe].d + '</g>'; }
  });
  return '<svg viewBox="0 0 320 320" class="croisement">' + s + '</svg>';
}
var J = {
  calcul: async function (M, t, tete) {
    var s = M.scene(tete + '<div class="calcul9"><div class="donnees9">' + t.lignes.map(function (l) { return '<div>' + M.I[l[0]] + '<span>' + l[1] + '</span><b>' + l[2] + '</b></div>'; }).join('') + '</div><div><div class="ecranTel" aria-live="polite"></div><div class="clavier">' +
      [1, 2, 3, 4, 5, 6, 7, 8, 9].map(function (c) { return '<button type="button" data-k="' + c + '">' + c + '</button>'; }).join('') + '<button type="button" class="efface" data-k="x" aria-label="Effacer">←</button><button type="button" data-k="0">0</button><button type="button" class="appel" data-k="ok" aria-label="Valider">' + COCHE + '</button></div></div></div><p class="fait"></p>', 'neuf');
    var ec = s.querySelector('.ecranTel'), n = '', rates = 0;
    function voir() { ec.textContent = (n ? nb(+n) : '…') + ' ' + t.unite; }
    function clavier(ev) { var k = /^[0-9]$/.test(ev.key) ? ev.key : ev.key === 'Backspace' ? 'x' : ev.key === 'Enter' ? 'ok' : ''; if (!k || document.getElementById('voile').hidden === false || ev.ctrlKey || ev.metaKey || ev.altKey) return; ev.preventDefault(); var b = s.querySelector('[data-k="' + k + '"]'); if (b) b.click(); }
    function garde(ev) { if (ev.target.closest('.clavier')) ev.preventDefault(); }
    voir(); window.addEventListener('keydown', clavier); s.addEventListener('mousedown', garde);
    var quitte = new Promise(function (_, non) { M.attendre(1e9).catch(non); });      // on sort si la mission est quittée
    try {
      for (;;) {
        var c = await Promise.race([quitte, new Promise(function (ok) { s.onclick = function (ev) { var b = ev.target.closest('.clavier [data-k]'); if (b) ok(b.dataset.k); }; })]);
        if (c === 'x') n = n.slice(0, -1); else if (c !== 'ok') { if (n.length < 6) n = n === '0' ? c : n + c; M.sons.clic(); }
        else if (n) {
          if (+n === t.bon) { ec.classList.add('juste'); break; }
          var g = +n; n = ''; voir(); rates++; await M.erreur(rates > 1 ? t.fait : t.pieges[g] || t.aide);
        }
        voir();
      }
    } finally { window.removeEventListener('keydown', clavier); s.removeEventListener('mousedown', garde); s.onclick = null; }
    return s;
  },
  choix: async function (M, t, tete) {
    var bon = t.rep.filter(function (r) { return !r[1]; })[0][0], D = Dessins;
    var s = M.scene(tete + '<div class="grosPanneau"><div>' + (t.panneau ? D.panneau(t.panneau) + '<div class="poteau"></div>' : '<div class="image9">' + M.I[t.img] + '</div>') + '</div></div><div class="reponses">' + melange(t.rep).map(function (r) { return '<button type="button" class="carte" data-k="' + t.rep.indexOf(r) + '">' + r[0] + '</button>'; }).join('') + '</div><p class="fait"></p>', 'neuf');
    for (;;) { var el = await M.clicScene(), r = t.rep[+el.dataset.k]; if (r[0] === bon) { el.classList.add('bon'); return s; } el.classList.add('non'); await M.erreur(r[1]); el.classList.remove('non'); el.classList.add('pris'); }
  },
  ordre: async function (M, t, tete) {
    var s = M.scene(tete + '<div class="rue9">' + dessinCarrefour(Dessins, t) + '<ol>' + t.ordre.map(function (_, i) { return '<li><b>' + (i + 1) + '</b><span>…</span></li>'; }).join('') + '</ol></div><p class="fait"></p>', 'neuf'), k = 0, rates = 0;
    while (k < t.ordre.length) {
      var el = await M.clicScene();
      if (el.dataset.k !== t.ordre[k]) { rates++; await M.erreur(rates > 1 ? t.fait : t.aide); continue; }
      el.classList.add('pris'); s.querySelectorAll('.rue9 li span')[k].textContent = t.qui[t.ordre[k]].nom; s.querySelectorAll('.rue9 li')[k].classList.add('bon'); M.sons.pose(); k++;
    }
    return s;
  }
};
function jouer(m) {
  return async function (M) {
    var T = m.tours();
    M.cadre({ x: 560, y: 300, w: 900, h: 560 }).catch(function () {});
    for (var i = 0; i < T.length; i++) {
      ici = T[i]; M.dire(ici.dit); M.retirerBoutons();
      var s = await J[ici.t](M, ici, pips(T.length, i)); ici = null;
      M.sons.oui(); s.querySelector('.fait').textContent = T[i].fait; s.classList.add('fini');
      await M.bouton({ texte: 'Continuer', classe: 'vert sansImage', id: 'continuer' });
    }
    M.finScene();
  };
}
return { MISSIONS: MISSIONS, C: C, QCM: QCM, carrefour: carrefour, DROITE: DROITE, tour: function () { return ici; },
  missions: function (I) { return MISSIONS.map(function (m) { return { id: m.id, titre: m.titre, img: I[m.img], bravo: m.bravo, regle: m.regle, tol: m.tol || 3, jouer: jouer(m) }; }); } };
})();
if (typeof module !== 'undefined' && module.exports) module.exports = Grands;
