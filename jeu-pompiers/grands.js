// La caserne des pompiers : la série la plus difficile (9), chargée après donnees.js.
// Plans d'évacuation à lire, triangle du feu, chaleur, calculs de pompier, numéros du Luxembourg, de France et d'Europe, premiers gestes.
// Les gestes suivent les références officielles : Sécurité civile (PSC, juillet 2026), Croix-Rouge, ameli.fr, 112.public.lu, police.public.lu.
(function () {
  'use strict';
  var M = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : window.Pompiers;
  var OUI_NON = function (o, n) { return [{ id: 'oui', mot: o, img: 'oui' }, { id: 'non', mot: n, img: 'non' }]; };
  function q(img, txt, bon, f1, a1, f2, a2, savoir) { return { t: 'choix', img: img, txt: txt, savoir: savoir, options: [{ mot: bon, ok: 1 }, { mot: f1, aide: a1 }, { mot: f2, aide: a2 }] }; }

  /* ───────── les plans : chambres en haut, un couloir, les sorties en bas, puis dehors ───────── */
  var TRACES = [
    ['+-+-+-+-+-+-+-+-+',
     '|       |     | |',
     '+ + + + + + + + +',
     '| |F    |  D  |F|',
     '+ +-+-+ + +-+-+ +',
     '|      F        |',
     '+ + +-+ + + + + +',
     '| |S| |   | | |S|',
     '+-+ +-+-+-+-+-+ +',
     '|o R o o o o o o|',
     '+-+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+-+',
     '| |     |D      |',
     '+ + + + + + + + +',
     '|      F   F|   |',
     '+ +-+-+ +-+ +-+ +',
     '|F              |',
     '+ +-+ + + + + + +',
     '| | |A| |E|   |S|',
     '+-+-+ +-+ +-+-+ +',
     '|o o o R o o o o|',
     '+-+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+-+',
     '|              D|',
     '+ + + + + + + + +',
     '|     |     |  F|',
     '+-+-+ +-+ +-+ +-+',
     '|            F  |',
     '+ + + + +-+ + + +',
     '|E| |A|   |   |S|',
     '+ +-+ +-+-+-+-+ +',
     '|o R o o o o o o|',
     '+-+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+-+',
     '|    D|   | |   |',
     '+ + + + + + + + +',
     '|      F    |   |',
     '+ +-+-+-+ + + +-+',
     '|      F        |',
     '+ + + + +-+ + + +',
     '|S| |   | | |S| |',
     '+ +-+-+-+-+-+ +-+',
     '|o o o o o o R o|',
     '+-+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+-+',
     '|  D        |   |',
     '+ + + + + + + + +',
     '|     |F    |   |',
     '+ +-+-+ +-+-+-+ +',
     '|      F        |',
     '+ +-+ + + + +-+ +',
     '|S| | |S| | |   |',
     '+ +-+-+ +-+-+-+-+',
     '|o o o o o o R o|',
     '+-+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+-+',
     '|               |',
     '+ + + + + + + + +',
     '|D|F    |   |   |',
     '+ + +-+-+ +-+-+ +',
     '|F F            |',
     '+ + + + + + + + +',
     '| | | |S| |S| | |',
     '+-+-+-+ +-+ +-+-+',
     '|o o o o R o o o|',
     '+-+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+',
     '|           | |',
     '+ + + + + + + +',
     '|     |D      |',
     '+ +-+-+ +-+-+ +',
     '|    F     F  |',
     '+-+ + + + + + +',
     '| |S| | | |S| |',
     '+-+ +-+-+-+ +-+',
     '|o o o o o o R|',
     '+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+',
     '|  D      |   |',
     '+ + + + + + + +',
     '|F  |         |',
     '+ +-+-+ +-+ +-+',
     '|        F    |',
     '+ + + +-+ + + +',
     '|S| |A| | |E| |',
     '+ +-+ +-+-+ +-+',
     '|o o R o o o o|',
     '+-+-+-+-+-+-+-+']
  ];
  var LECTURES = [
    ['+-+-+-+-+-+-+-+',
     '|         |   |',
     '+ + + + + + + +',
     '|  F  |D  |   |',
     '+-+ +-+-+ + +-+',
     '|      F      |',
     '+ + + + + +-+ +',
     '|S|   |S| | |S|',
     '+ +-+-+ +-+-+ +',
     '|o o o o R o o|',
     '+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+',
     '|   |         |',
     '+ + + + + + + +',
     '|     |     |D|',
     '+-+ + + +-+-+ +',
     '|  F       F  |',
     '+ +-+ +-+ + + +',
     '|S| |S|   |S| |',
     '+ +-+ +-+-+ +-+',
     '|o R o o o o o|',
     '+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+',
     '|     |   | | |',
     '+ + + + + + + +',
     '|F  | | |D| | |',
     '+ +-+ + + + + +',
     '|        F    |',
     '+ +-+ +-+ + + +',
     '|S| |S|   |S| |',
     '+ +-+ +-+-+ +-+',
     '|o o o o R o o|',
     '+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+',
     '|             |',
     '+ + + + + + + +',
     '|  D  |   |   |',
     '+ +-+-+ +-+ +-+',
     '|  F F        |',
     '+ + + + +-+ + +',
     '| |S| |S|   |S|',
     '+-+ +-+ +-+-+ +',
     '|o R o o o o o|',
     '+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+',
     '| |     |    D|',
     '+ + + + + + + +',
     '|   | |F| |  F|',
     '+ + + + + +-+ +',
     '|             |',
     '+ + + + + + + +',
     '|   |S| |S| |S|',
     '+-+-+ +-+ +-+ +',
     '|o o o o o o R|',
     '+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+',
     '|D  |         |',
     '+ + + + + + + +',
     '|         |   |',
     '+-+ + +-+-+-+ +',
     '|  F          |',
     '+-+ + + + + + +',
     '| |S| |S| | |S|',
     '+-+ +-+ +-+-+ +',
     '|o R o o o o o|',
     '+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+',
     '|           | |',
     '+ + + + + + + +',
     '|     |      D|',
     '+-+-+ +-+ +-+ +',
     '|        F   F|',
     '+-+ + + + + + +',
     '| | |S| |S| |S|',
     '+-+-+ +-+ +-+ +',
     '|o o o R o o o|',
     '+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+',
     '|   | |   |   |',
     '+ + + + + + + +',
     '|        D|   |',
     '+-+ + +-+ + +-+',
     '|        F    |',
     '+ + + + + + + +',
     '| |S| | |S| |S|',
     '+-+ +-+-+ +-+ +',
     '|o o R o o o o|',
     '+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+',
     '|     |  D    |',
     '+ + + + + + + +',
     '|     |   |  F|',
     '+ +-+-+-+ + +-+',
     '|    F        |',
     '+ + + + + + + +',
     '|S| |S| | | |S|',
     '+ +-+ +-+-+-+ +',
     '|o R o o o o o|',
     '+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+',
     '|    D|       |',
     '+ + + + + + + +',
     '|  F     F|   |',
     '+ +-+-+-+ + +-+',
     '|             |',
     '+ + + + + + + +',
     '| |S|   |S| |S|',
     '+-+ +-+-+ +-+ +',
     '|o o o R o o o|',
     '+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+',
     '| |           |',
     '+ + + + + + + +',
     '| |   |    D| |',
     '+ + +-+ +-+-+ +',
     '|    F        |',
     '+ + + + + + + +',
     '|S| |S|   |S| |',
     '+ +-+ +-+-+ +-+',
     '|o R o o o o o|',
     '+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+',
     '|   |   | |   |',
     '+ + + + + + + +',
     '|   | | |D    |',
     '+-+ + + + +-+ +',
     '|        F    |',
     '+ +-+ + + + + +',
     '|S| |S|     |S|',
     '+ +-+ +-+-+-+ +',
     '|o o o o o R o|',
     '+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+',
     '|       |     |',
     '+ + + + + + + +',
     '| |        D F|',
     '+ + +-+-+-+-+ +',
     '|    F        |',
     '+ + + + +-+ + +',
     '|S| | |S| |S| |',
     '+ +-+-+ +-+ +-+',
     '|o o o o R o o|',
     '+-+-+-+-+-+-+-+'],
    ['+-+-+-+-+-+-+-+',
     '| |  D        |',
     '+ + + + + + + +',
     '| |     |F  | |',
     '+ +-+ +-+ +-+ +',
     '|    F        |',
     '+ + + + +-+ + +',
     '|S| |S| |   |S|',
     '+ +-+ +-+-+-+ +',
     '|o R o o o o o|',
     '+-+-+-+-+-+-+-+']
  ];
  TRACES.forEach(function (l, i) { M.PLANS['trace' + (i + 1)] = { nom: 'l’étage', lignes: l }; });
  LECTURES.forEach(function (l, i) { M.PLANS['lire' + (i + 1)] = { nom: 'l’étage', lignes: l, lire: 1 }; });
  // les sorties d'un plan, de gauche à droite, et le nombre de pas pour chacune sans fumée ni ascenseur (0 : barrée)
  M.sorties = function (id) {
    var p = M.lirePlan(id), vu = {}, file = [[p.depart[0], p.depart[1], 0]], s = [];
    vu[p.depart] = 0;
    while (file.length) {
      var c = file.shift();
      [[1, 0], [-1, 0], [0, 1], [0, -1]].forEach(function (v) {
        var x = c[0] + v[0], y = c[1] + v[1];
        if (!p.ouvert(c[0], c[1], v[0], v[1]) || vu[x + ',' + y] !== undefined || 'FAoRS'.indexOf(p.cases[c[1]][c[0]]) >= 0 || 'FAoR'.indexOf(p.cases[y][x]) >= 0) return;
        vu[x + ',' + y] = c[2] + 1; file.push([x, y, c[2] + 1]);
      });
    }
    for (var i = 0; i < p.w; i++) for (var j = 0; j < p.h; j++) if (p.cases[j][i] === 'S') s.push({ x: i, y: j, pas: vu[i + ',' + j] || 0 });
    return s;
  };
  function neuf(liste, vus, rnd, cle) {
    var l = liste.filter(function (x, i) { return !vus[cle + liste.indexOf(x)]; }); if (!l.length) l = liste;
    var x = l[Math.floor(rnd() * l.length)]; vus[cle + liste.indexOf(x)] = 1; return x;
  }
  function entre(rnd, a, b) { return a + Math.floor(rnd() * (b - a + 1)); }
  function heure(h, m) { return Math.floor(h + m / 60) + ' h ' + (m % 60 < 10 ? '0' : '') + m % 60; }

  M.GEN.sortie = function (m, rnd, vus) {
    var id = neuf(LECTURES.map(function (l, i) { return 'lire' + (i + 1); }), vus, rnd, 'l'), s = M.sorties(id);
    var bon = s.filter(function (x) { return x.pas; }).sort(function (a, b) { return a.pas - b.pas; })[0];
    return { t: 'choix', fixe: 1, plan: id, txt: 'Tu es au point rouge. Quelle est la sortie sûre la plus proche ?',
      savoir: 'Sortie ' + (s.indexOf(bon) + 1) + ' : ' + bon.pas + ' cases, sans fumée. Avant de courir, on lit le plan.',
      options: s.map(function (x, i) { return x === bon ? { mot: 'Sortie ' + (i + 1), ok: 1 } : { mot: 'Sortie ' + (i + 1), aide: x.pas ? 'Elle est sûre, mais plus loin : ' + x.pas + ' cases. Cherche plus court.' : 'La fumée barre le chemin de cette sortie. Suis le couloir avec ton doigt.' }; }) };
  };
  M.GEN.tracer = function (m, rnd, vus) {
    return { t: 'plan', plan: neuf(TRACES.map(function (l, i) { return 'trace' + (i + 1); }), vus, rnd, 't'), court: 1, options: [],
      txt: 'Trace le chemin le plus court jusqu’au point de rassemblement, sans fumée et sans ascenseur.', savoir: 'C’est le chemin sûr le plus court. Compter avant de partir, c’est gagner du temps.' };
  };

  /* ───────── les calculs de pompier : trois réponses, dont deux erreurs qu'on fait vraiment ───────── */
  M.CALCULS = {
    appel: function (r) {
      var n = entre(r, 21, 28), a = entre(r, 2, 4), k = entre(r, 1, 3); if (k === a) k = a - 1; var p = n - a - k;
      return { img: 'rassemblement', txt: 'Une classe de ' + n + ' élèves, dont ' + a + ' absents. Au rassemblement, on en compte ' + p + '. Combien en manque-t-il ?', juste: k, faux: [[a + k, 'Les ' + a + ' absents sont chez eux : ils ne sont pas dans l’école. Enlève-les d’abord.'], [0, 'Recompte : ' + n + ' moins ' + a + ' absents, combien devraient être là ?']],
        savoir: n + ' − ' + a + ' = ' + (n - a) + ' élèves attendus. ' + (n - a) + ' − ' + p + ' = ' + k + '. On le dit aussitôt aux pompiers.' };
    },
    duree: function (r) {
      var h = entre(r, 8, 14), d = entre(r, 54, 58), t = entre(r, 60 - d + 2, 60 - d + 5), f = d + t;
      return { img: 'detecteur', txt: 'L’alarme sonne à ' + heure(h, d) + '. Tout le monde est dehors à ' + heure(h, f) + '. Combien de temps a pris la sortie ?', juste: t + ' minutes', faux: [[(d - f % 60) + ' minutes', 'Une heure a 60 minutes, pas 100. Va d’abord jusqu’à l’heure pile, puis continue.'], [f % 60 + ' minutes', 'Ça, c’est seulement le temps après l’heure pile. Ajoute ce qui s’est passé avant.']],
        savoir: 'De ' + heure(h, d) + ' à l’heure pile : ' + (60 - d) + ' min. Puis encore ' + f % 60 + ' min. En tout : ' + t + ' minutes.' };
    },
    citerne: function (r) {
      var l = [250, 500][entre(r, 0, 1)], m = l === 250 ? entre(r, 6, 12) : entre(r, 4, 8), c = l * m;
      return { img: 'lance', txt: 'La citerne contient ' + c + ' litres. La lance en envoie ' + l + ' par minute. Combien de temps dure l’eau ?', juste: m + ' minutes', faux: [[m * 2 + ' minutes', 'C’est trop : en 2 minutes, la lance envoie déjà ' + 2 * l + ' litres.'], [m / 2 + ' minutes', 'C’est trop peu : il resterait encore la moitié de l’eau.']].map(function (x) { return [String(x[0]).replace('.', ','), x[1]]; }),
        savoir: c + ' ÷ ' + l + ' = ' + m + ' minutes. Voilà pourquoi on se branche vite sur une borne d’incendie !' };
    },
    etage: function (r) {
      var e = entre(r, 4, 9);
      return { img: 'grandeEchelle', txt: 'Un étage mesure 3 mètres. À quelle hauteur est le plancher du ' + e + 'e étage ? Le rez-de-chaussée est à 0.', juste: 3 * e + ' mètres', faux: [[3 * (e + 1) + ' mètres', 'Le rez-de-chaussée est au niveau 0 : on ne monte que ' + e + ' étages.'], [e + 3 + ' mètres', 'Il faut 3 mètres pour chaque étage : c’est une multiplication.']],
        savoir: e + ' × 3 = ' + 3 * e + ' mètres. ' + (3 * e <= 30 ? 'Une grande échelle de 30 mètres y arrive.' : '') };
    },
    arrivee: function (r) {
      var h = entre(r, 9, 18), d = entre(r, 48, 53), p = entre(r, 3, 5), t = entre(r, 60 - d + 1, 60 - d + 5), k = d + p + t;
      return { img: 'camion', txt: 'Appel à ' + heure(h, d) + '. L’équipe part ' + p + ' minutes plus tard et roule ' + t + ' minutes. À quelle heure arrive-t-elle ?', juste: heure(h, k), faux: [[heure(h, d + t), 'Tu as oublié les ' + p + ' minutes pour s’équiper et monter dans le camion.'], [heure(h + 1, k), 'Une heure de trop : 60 minutes font une seule heure.']],
        savoir: p + ' + ' + t + ' = ' + (p + t) + ' minutes après l’appel : il est ' + heure(h, k) + '.' };
    },
    rythme: function (r) {
      var f = [100, 110, 120][entre(r, 0, 2)], m = entre(r, 2, 4);
      return { img: 'appeler', txt: 'Un secouriste appuie ' + f + ' fois par minute sur la poitrine. Combien de fois en ' + m + ' minutes ?', juste: f * m, faux: [[f + m, 'Chaque minute, il recommence ' + f + ' fois : c’est une multiplication.'], [f * m / 2, 'C’est trop peu. Compte ' + f + ' pour chaque minute.']],
        savoir: f + ' × ' + m + ' = ' + f * m + '. Le bon rythme est de 100 à 120 par minute. C’est fatigant : on se relaie.' };
    }
  };
  M.GEN.calcul = function (m, rnd) {
    var c = M.CALCULS[m.sorte](rnd);
    return { t: 'choix', img: c.img, txt: c.txt, savoir: c.savoir, options: [{ mot: String(c.juste), ok: 1 }].concat(c.faux.map(function (f) { return { mot: String(f[0]), aide: f[1] }; })) };
  };

  /* ───────── les messages d'alerte : que manque-t-il ? ───────── */
  M.MESSAGES = [
    ['Ici Nour. Il y a le feu dans la cuisine, on est tous dehors.', 'ou'], ['Je m’appelle Tom. Mon papi est tombé et ne peut plus se lever.', 'ou'], ['C’est Lina. Une voiture a heurté un vélo, un enfant est blessé.', 'ou'],
    ['Ici Hugo, 12 rue des Écoles à Esch, 3e étage. Venez vite !', 'quoi'], ['Je m’appelle Mia, je suis au parc de Mersch, près du lac. À l’aide !', 'quoi'], ['C’est Adam, 5 rue Haute à Diekirch. Dépêchez-vous !', 'quoi'],
    ['Ici Zoé, place de la Gare à Wiltz. Deux voitures se sont cognées.', 'qui'], ['C’est Paul, 8 rue du Moulin à Ettelbruck. Il y a le feu au 2e étage.', 'qui']
  ];
  M.GEN.manque = function (m, rnd, vus) {
    var x = neuf(M.MESSAGES, vus, rnd, 'm'), N = { ou: 'L’endroit exact', quoi: 'Ce qui se passe', qui: 'S’il y a des personnes en danger' };
    var A = { ou: 'Relis : l’endroit est déjà donné, avec la ville.', quoi: 'Relis : on sait déjà ce qui se passe.', qui: 'Relis : on sait déjà pour les personnes, ou il manque plus urgent.' };
    var S = { ou: 'Sans adresse, personne ne peut venir. L’endroit est ce que les secours demandent en premier.', quoi: 'Feu, chute, accident ? Selon la réponse, ce n’est pas le même camion qui part.', qui: 'Combien de personnes, blessées ou coincées ? Les secours envoient assez de monde.' };
    return { t: 'choix', img: 'telephone', txt: '« ' + x[0] + ' » Que faut-il encore dire ?', savoir: S[x[1]], options: ['ou', 'quoi', 'qui'].map(function (k) { return k === x[1] ? { mot: N[k], ok: 1 } : { mot: N[k], aide: A[k] }; }) };
  };

  /* ───────── les premiers gestes ───────── */
  M.GESTES = [
    q('casserole', 'Tu t’es brûlé la main avec de la soupe. Que fais-tu tout de suite ?', 'De l’eau tempérée qui coule, 20 minutes', 'Un glaçon sur la brûlure', 'La glace abîme encore plus la peau. L’eau doit être tempérée, ni glacée ni chaude.', 'Du beurre ou du dentifrice', 'Rien de gras : cela garde la chaleur dans la peau. Seulement de l’eau.', 'Eau tempérée, au moins 10 minutes, 20 si possible. On prévient un adulte, et on ne perce jamais une cloque.'),
    q('serviette', 'Ton ami saigne du nez dans la cour. Comment l’aides-tu ?', 'Assis, tête en avant, il se pince le nez', 'Debout, la tête en arrière', 'En arrière, le sang coule dans la gorge et on l’avale. La tête va vers l’avant.', 'Allongé sur le dos', 'Allongé, il avalerait son sang. On s’assoit, la tête vers l’avant.', 'Il pince les deux narines 10 minutes sans relâcher. Si cela continue, il faut un avis médical.'),
    q('torchon', 'Une coupure à la jambe saigne beaucoup. Quel est le geste qui aide ?', 'Appuyer fort dessus avec un tissu propre', 'La laisser saigner pour la nettoyer', 'Quand ça saigne beaucoup, on arrête d’abord le sang : on appuie.', 'Soulever le tissu sans arrêt pour regarder', 'Si on relâche, le sang repart. On appuie sans s’arrêter.', 'On appuie fort, sans relâcher, et on appelle un adulte et le 112. Si possible, on ne touche pas le sang.'),
    q('verreCasse', 'Un morceau de verre est planté dans le bras de quelqu’un. Que fait-on ?', 'On ne l’enlève pas et on appelle le 112', 'On le retire vite', 'Surtout pas : en le retirant, le sang peut couler bien plus fort.', 'On appuie dessus', 'Cela l’enfoncerait. On n’y touche pas du tout.', 'Un objet planté reste en place : seuls les soignants l’enlèvent.'),
    q('pomme', 'Ton ami a avalé de travers. Il tousse très fort et peut parler. Que fais-tu ?', 'Je l’encourage à tousser', 'Je lui tape dans le dos', 'Tant qu’il tousse et parle, l’air passe. La toux est plus efficace que les tapes.', 'Je lui donne un verre d’eau', 'Pas d’eau : elle peut aussi partir de travers. On le laisse tousser.', 'Tousser fait sortir le morceau. On reste avec lui et on appelle un adulte.'),
    q('pomme', 'Cette fois, il ne peut plus ni tousser, ni parler, ni respirer. Que fait l’adulte ?', 'Des claques fortes entre les épaules', 'Il attend que ça passe', 'L’air ne passe plus du tout : il faut agir tout de suite.', 'Il lui donne du pain à manger', 'Rien ne doit entrer dans la bouche : cela boucherait encore plus.', 'Jusqu’à 5 claques dans le dos, puis des pressions au ventre. Quelqu’un appelle le 112.'),
    q('velo', 'Une cycliste est tombée. Elle parle, mais elle a très mal au cou. Que fais-tu ?', 'Je lui dis de ne pas bouger, j’appelle', 'Je l’aide à se relever', 'Si son cou est blessé, bouger peut l’aggraver. Elle reste comme elle est.', 'Je lui tourne la tête pour regarder', 'On ne touche pas à la tête ni au cou après une chute.', 'Après un choc au cou, au dos ou à la tête, on ne bouge pas la personne. On la rassure et on appelle.'),
    q('prise', 'Quelqu’un est resté collé à un appareil électrique. Que fait-on en premier ?', 'Un adulte coupe le courant', 'On le tire par la main', 'Le courant passerait aussi dans ton corps. On ne touche pas.', 'On jette de l’eau dessus', 'L’eau conduit l’électricité : ce serait encore plus dangereux.', 'On coupe le courant au compteur, sans toucher la personne. Ensuite seulement, on aide et on appelle le 112.')
  ];
  M.GEN.geste = function (m, rnd, vus) { return neuf(M.GESTES, vus, rnd, 'g'); };

  /* ───────── les missions ───────── */
  var CLASSES = [{ id: 'A', gros: 'A', mot: 'Solides' }, { id: 'B', gros: 'B', mot: 'Liquides' }, { id: 'C', gros: 'C', mot: 'Gaz' }, { id: 'F', gros: 'F', mot: 'Huile de cuisson' }];
  var COTES = [{ id: 'combustible', mot: 'Combustible', img: 'bois' }, { id: 'air', mot: 'Air', img: 'fenetre' }, { id: 'chaleur', mot: 'Chaleur', img: 'flamme' }];
  var TROIS = [{ id: 'contact', mot: 'Par contact', img: 'casserole' }, { id: 'monte', mot: 'L’air chaud monte', img: 'fumee' }, { id: 'loin', mot: 'À distance', img: 'stop' }];
  var LUX = [{ id: '112', gros: '112', mot: 'Pompiers, ambulance' }, { id: '113', gros: '113', mot: 'Police' }, { id: 'aucun', mot: 'Pas d’appel', img: 'non' }];
  var DOUTE = 'Oui, le 112 fait suivre l’appel. Pour la police, le numéro direct au Luxembourg est le 113.';
  function sit(img, mot, bac, aide) { var r = { img: img, mot: mot, bac: bac, aide: aide }; if (bac === '113') r.aussi = { '112': DOUTE }; return r; }

  M.MISSIONS[9] = [
    { id: 'lecture', nom: 'Lire le plan', ico: 'plan', teinte: '#d6f3ee', retenir: 'Dans un hôtel, une école, un cinéma : je cherche le plan au mur, « vous êtes ici » et deux sorties.',
      manches: [
        { gen: 'sortie' }, { gen: 'sortie' },
        q('plan', 'Tu arrives dans un hôtel. Un plan est affiché dans le couloir. Que regardes-tu d’abord ?', 'Où je suis, puis deux sorties différentes', 'Seulement la piscine', 'La piscine peut attendre ! D’abord, on repère comment sortir.', 'Le chemin de l’ascenseur', 'Pendant un incendie, on ne prend jamais l’ascenseur.', 'Deux sorties, car la première peut être pleine de fumée.'),
        { gen: 'sortie' }, { gen: 'sortie' },
        q('escalier', 'La nuit, à l’hôtel, la fumée cache tout. Quelle astuce aide à trouver l’escalier ?', 'Avoir compté les portes jusqu’à lui', 'Suivre les autres sans réfléchir', 'Les autres peuvent se tromper. Mieux vaut avoir compté les portes soi-même.', 'Allumer une bougie', 'Jamais de flamme ! Et une bougie ne traverse pas la fumée.', 'En arrivant, on compte les portes entre sa chambre et l’escalier. Dans le noir, la main suit le mur.')] },
    { id: 'trace', nom: 'Le plus court chemin', ico: 'sortir', teinte: '#dff0d0', retenir: 'Le meilleur chemin n’est pas toujours le plus court : c’est le plus court parmi ceux qui sont sûrs.',
      manches: [{ gen: 'tracer' }, { gen: 'tracer' }, { gen: 'tracer' }, { gen: 'tracer' }] },
    { id: 'cotes', nom: 'Casser le triangle', ico: 'triangle', teinte: '#ffe3c2', retenir: 'Éteindre un feu, c’est toujours enlever le combustible, l’air ou la chaleur.',
      manches: [
        { t: 'tri', n: 6, bacs: COTES, txt: 'Chaque geste enlève un côté du triangle du feu. Lequel ?', savoir: 'Un seul côté en moins, et le feu s’arrête.', items: [
          { img: 'robinet', mot: 'Fermer le robinet du gaz', bac: 'combustible', aide: 'Sans gaz, il n’y a plus rien à brûler : c’est le combustible.' },
          { img: 'plante', mot: 'Couper les broussailles autour de la maison', bac: 'combustible', aide: 'Les herbes sèches brûlent : on enlève le combustible.' },
          { img: 'papier', mot: 'Éloigner les papiers du feu', bac: 'combustible', aide: 'Le papier brûle : c’est du combustible qu’on retire.' },
          { img: 'casserole', mot: 'Poser un couvercle sur la casserole en feu', bac: 'air', aide: 'Le couvercle ne refroidit pas : il empêche l’air d’arriver.' },
          { img: 'torchon', mot: 'Étouffer les flammes avec une couverture anti-feu', bac: 'air', aide: 'La couverture se colle au feu et le prive d’air.' },
          { img: 'sable', mot: 'Recouvrir le feu de sable', bac: 'air', aide: 'Le sable recouvre tout : l’air ne passe plus.' },
          { img: 'lance', mot: 'Arroser le bois qui brûle', bac: 'chaleur', aide: 'L’eau refroidit : elle enlève la chaleur.' },
          { img: 'arrosoir', mot: 'Noyer les braises du feu de camp', bac: 'chaleur', aide: 'Les braises sont encore très chaudes : l’eau les refroidit.' }] },
        { t: 'tri', n: 6, bacs: CLASSES, txt: 'Sur un extincteur, des lettres disent quels feux il combat. Range chaque feu.', savoir: 'A : solides. B : liquides. C : gaz. F : huiles de cuisson. Il existe aussi D, pour les métaux.', items: [
          { img: 'bois', mot: 'Des bûches en feu', bac: 'A', aide: 'Le bois est un solide : A.' }, { img: 'livre', mot: 'Des cartons et des livres en feu', bac: 'A', aide: 'Le papier et le carton sont des solides : A.' },
          { img: 'essence', mot: 'De l’essence en feu', bac: 'B', aide: 'L’essence coule : c’est un liquide, B.' }, { img: 'produit', mot: 'De l’alcool à brûler en feu', bac: 'B', aide: 'L’alcool est un liquide : B.' },
          { img: 'clp_gaz', mot: 'Une bouteille de gaz qui fuit et brûle', bac: 'C', aide: 'C’est un gaz : C.' }, { img: 'casserole', mot: 'La friteuse en feu', bac: 'F', aide: 'L’huile de cuisson a sa lettre à elle : F.' }] },
        q('casserole', 'Pourquoi ne jette-t-on jamais d’eau sur de l’huile en feu ?', 'L’eau devient vapeur et projette l’huile', 'L’eau est trop froide', 'Le danger, c’est plutôt que l’huile est trop chaude pour l’eau. Que devient l’eau ?', 'L’huile boit l’eau', 'L’huile et l’eau ne se mélangent pas. L’eau coule au fond et se change en vapeur.', 'L’eau descend sous l’huile, bout d’un coup et lance de l’huile en feu partout. Un adulte pose un couvercle.'),
        q('multiprise', 'Une multiprise fume. Que doit faire un adulte en premier ?', 'Couper le courant', 'Verser un verre d’eau dessus', 'L’eau conduit l’électricité : on risque une décharge.', 'La débrancher à mains nues', 'Elle est brûlante et peut être sous tension. On coupe au tableau électrique.', 'On coupe le courant au tableau électrique. Et on évite de brancher trop d’appareils sur une seule prise.')] },
    { id: 'chaleur', nom: 'La chaleur voyage', ico: 'flamme', teinte: '#ffd9d2', retenir: 'La chaleur passe par contact, avec l’air chaud qui monte, et à distance : elle peut allumer un feu plus loin.',
      manches: [
        { t: 'tri', n: 6, bacs: TROIS, txt: 'Comment la chaleur arrive-t-elle jusque-là ?', savoir: 'Les savants disent : conduction, convection, rayonnement.', items: [
          { img: 'casserole', mot: 'La poignée en métal devient brûlante.', bac: 'contact', aide: 'La chaleur avance dans le métal, de proche en proche : par contact.' },
          { img: 'fer', mot: 'Le fer chauffe la chemise qu’il touche.', bac: 'contact', aide: 'Le fer touche le tissu : par contact.' },
          { img: 'cle', mot: 'Une clé posée sur le poêle devient chaude.', bac: 'contact', aide: 'La clé touche le poêle : par contact.' },
          { img: 'fumee', mot: 'La fumée s’accumule sous le plafond.', bac: 'monte', aide: 'L’air chaud est plus léger : il monte et emporte la fumée.' },
          { img: 'escalier', mot: 'Le haut de l’escalier s’enfume le premier.', bac: 'monte', aide: 'La fumée chaude grimpe, comme dans une cheminée.' },
          { img: 'ballon', mot: 'L’air chaud soulève une montgolfière.', bac: 'monte', aide: 'L’air chaud monte, et le ballon avec lui.' },
          { img: 'flamme', mot: 'Assis devant la cheminée, tu as chaud aux joues.', bac: 'loin', aide: 'Tu ne touches rien : la chaleur traverse l’air à distance, comme celle du Soleil.' },
          { img: 'tissu', mot: 'Un rideau roussit sans toucher le radiateur.', bac: 'loin', aide: 'Il ne le touche pas : la chaleur arrive à distance.' }] },
        q('serviette', 'Du linge sèche devant un radiateur électrique. À quelle distance le mettre ?', 'À un mètre au moins', 'Posé dessus, ça sèche plus vite', 'Un linge posé dessus peut prendre feu. On ne couvre jamais un chauffage.', 'À dix centimètres', 'Trop près : la chaleur agit à distance. Il faut un mètre.', 'Rideaux, linge, canapé : à un mètre au moins d’un chauffage.'),
        q('porte', 'Il y a le feu et ta porte est fermée. Comment savoir si le danger est juste derrière ?', 'Je sens la chaleur avec le dos de la main', 'J’ouvre un tout petit peu pour voir', 'Même un peu, l’air et la fumée passent d’un coup. On vérifie d’abord sans ouvrir.', 'Je regarde par le trou de la serrure', 'La fumée ou la chaleur pourraient te blesser l’œil. On utilise le dos de la main.', 'On approche le dos de la main. Porte chaude ou fumée dessous : on n’ouvre pas, on se montre à la fenêtre.'),
        q('escalier', 'Le feu est chez un voisin et l’escalier est plein de fumée. Chez toi, tout va bien. Que fais-tu ?', 'Je reste chez moi, porte fermée', 'Je descends en retenant ma respiration', 'La fumée est très toxique et on n’y voit rien. On ne la traverse jamais.', 'J’ouvre la porte pour faire un courant d’air', 'Le courant d’air ferait entrer la fumée chez toi.', 'Porte fermée, linge mouillé en bas, on appelle le 112 et on se montre à la fenêtre : les pompiers arrivent.'),
        q('porte', 'La nuit, faut-il dormir avec la porte de la chambre ouverte ou fermée, contre le feu ?', 'Fermée : elle retient la fumée', 'Grande ouverte', 'Ouverte, elle laisse entrer la fumée. Fermée, elle la retient un bon moment.', 'Ça ne change rien', 'Si : une porte fermée ralentit beaucoup le feu et la fumée.', 'Une porte fermée fait gagner de précieuses minutes. Et le détecteur réveille tout le monde.')] },
    { id: 'calculs', nom: 'Calculs de pompier', ico: 'loupe', teinte: '#fff0b8', retenir: 'Compter les personnes, le temps, l’eau, les mètres : un pompier calcule toute la journée.',
      manches: [{ gen: 'calcul', sorte: 'appel' }, { gen: 'calcul', sorte: 'duree' }, { gen: 'calcul', sorte: 'citerne' }, { gen: 'calcul', sorte: 'etage' }, { gen: 'calcul', sorte: 'arrivee' }] },
    { id: 'pays', nom: 'Ici et ailleurs', ico: 'europe', teinte: '#e3dcff', retenir: 'Au Luxembourg : 112 pour les pompiers et l’ambulance, 113 pour la police. Le 112 marche dans toute l’Europe.',
      manches: [
        { t: 'tri', n: 6, bacs: LUX, txt: 'Tu es au Luxembourg, sans adulte. Quel numéro ?', savoir: 'Au Luxembourg : 112 pour le feu, les blessés et les malades. 113 pour la police.', items: [
          sit('fumee', 'De la fumée sort d’un garage.', '112', 'Un incendie : les pompiers, au 112.'), sit('ambulance', 'Mamie est tombée et ne répond plus.', '112', 'Une urgence médicale : l’ambulance, au 112.'),
          sit('piscine', 'Quelqu’un est en train de se noyer.', '112', 'Une vie en danger : le 112. On ne saute pas à l’eau.'), sit('produit', 'Ton cousin a bu un produit ménager.', '112', 'Un empoisonnement : le 112. On garde la bouteille pour la montrer.'),
          sit('police', 'Un cambrioleur est entré chez les voisins.', '113', 'Un voleur : c’est la police, au 113.'), sit('porte', 'Un inconnu te menace devant la porte.', '113', 'Une menace : c’est la police, au 113.'),
          sit('ballon', 'Tu as perdu ton ballon.', 'aucun', 'Personne n’est en danger : on demande à un adulte.'), sit('pile', 'La télécommande n’a plus de piles.', 'aucun', 'Ce n’est pas une urgence du tout !')] },
        { t: 'tri', n: 5, bacs: [{ id: 'lu', gros: 'L', mot: 'Luxembourg' }, { id: 'fr', gros: 'F', mot: 'France' }, { id: 'eu', mot: 'Toute l’Europe', img: 'europe' }], txt: 'Ce numéro d’urgence, il marche où ?', savoir: 'Chaque pays a ses numéros. Un seul marche partout dans l’Union européenne : le 112.', items: [
          { mot: '113 : la police', bac: 'lu', aide: 'Le 113 appelle la police au Luxembourg. En France, c’est le 17.' }, { mot: '15 : le SAMU', bac: 'fr', aide: 'Le SAMU, au 15, c’est en France.' },
          { mot: '17 : la police', bac: 'fr', aide: 'Le 17, c’est la police en France. Au Luxembourg, c’est le 113.' }, { mot: '18 : les pompiers', bac: 'fr', aide: 'Le 18, c’est en France. Au Luxembourg, les pompiers sont au 112.' },
          { mot: '112 : tous les secours', bac: 'eu', aide: 'Le 112 est le même dans toute l’Union européenne.' }] },
        q('telephone', 'En vacances au Portugal, tu vois un accident. Tu ne connais pas les numéros du pays. Alors ?', 'Je fais le 112', 'Je fais le 113, comme au Luxembourg', 'Le 113 ne marche que dans certains pays. Un seul numéro marche partout.', 'J’attends de rentrer à la maison', 'Une urgence n’attend pas ! Il existe un numéro pour toute l’Europe.', 'Le 112 est gratuit et répond dans toute l’Union européenne, jour et nuit.'),
        q('bulle', 'Tu es triste, ou quelqu’un te fait du mal, et tu veux parler. Au Luxembourg, qui appeler ?', 'Le 116 111, le téléphone des jeunes', 'Personne, je garde ça pour moi', 'Tu as le droit d’être aidé. Parle à un adulte de confiance ou appelle le 116 111.', 'Le numéro des renseignements', 'Il existe un numéro fait exprès pour les enfants et les jeunes.', 'Au 116 111, on écoute les enfants sans demander leur nom. Si tu es en danger maintenant : le 113 ou le 112.')] },
    { id: 'message', nom: 'Le message parfait', ico: 'telephone', teinte: '#d6f3ee', retenir: 'Où, quoi, combien de personnes : trois réponses claires, et on ne raccroche pas le premier.',
      manches: [
        { gen: 'manque' }, { gen: 'manque' },
        { t: 'ordre', img: 'telephone', txt: 'Un immeuble prend feu. Tu es dehors, à l’abri. Remets ton appel au 112 dans l’ordre.', savoir: 'L’endroit d’abord : si la ligne coupe, les secours savent déjà où venir.', etapes: [
          { mot: '« Je suis au 7 rue du Pont, à Remich. »' }, { mot: '« Il y a le feu au deuxième étage. »' }, { mot: '« Une dame est coincée à la fenêtre. »' }, { mot: 'Je réponds aux questions.' }, { mot: 'Je raccroche quand on me le dit.' }] },
        { gen: 'manque' },
        q('voiturette', 'Accident sur l’autoroute. Comment dire où tu es ?', 'Le numéro de l’autoroute et le sens', '« Sur une grande route grise »', 'Toutes les routes sont grises ! Il faut quelque chose que les secours peuvent trouver.', 'La couleur de notre voiture', 'Utile plus tard, mais cela ne dit pas où tu es.', 'Le numéro, la direction, la dernière sortie vue, et le chiffre sur les petits panneaux du bord.'),
        q('plante', 'Tu es perdu en forêt et ton ami s’est tordu la cheville. Comment aider les secours à te trouver ?', 'Je décris ce que je vois et je reste là', 'Je marche au hasard en téléphonant', 'Si tu bouges, les secours cherchent au mauvais endroit. On reste sur place.', 'Je dis « à côté d’un arbre »', 'Il y en a des milliers ! Un panneau, un pont, un clocher, voilà qui aide.', 'Un panneau de sentier, un pont, un clocher. Certains téléphones envoient aussi leur position au 112.')] },
    { id: 'gestes', nom: 'Premiers gestes', ico: 'serviette', teinte: '#ffd9d2', retenir: 'Je me protège, j’appelle un adulte ou le 112, puis j’aide avec les gestes que je connais.',
      manches: [{ gen: 'geste' }, { gen: 'geste' }, { gen: 'geste' }, { gen: 'geste' }, { gen: 'geste' }, { gen: 'geste' }] },
    { id: 'repond', nom: 'Il ne répond plus', ico: 'ambulance', teinte: '#dff0d0', retenir: 'Danger ? Il répond ? Il respire ? J’appelle le 112 et je suis les conseils.',
      manches: [
        q('enfant', 'Quelqu’un est allongé par terre et ne bouge pas. Que fais-tu avant d’approcher ?', 'Je regarde s’il y a un danger', 'Je cours vers lui sans regarder', 'Une voiture, du courant, du gaz ? Si tu es blessé aussi, tu ne peux plus aider.', 'Je le prends en photo', 'Une photo ne l’aide pas. Regarde s’il y a un danger, puis agis.', 'Un secouriste se protège toujours d’abord. S’il y a un danger, on reste loin et on appelle.'),
        q('toucher', 'Pas de danger. Comment savoir s’il est conscient ?', 'Je lui parle et je lui serre la main', 'Je le secoue très fort', 'S’il est blessé, le secouer peut l’aggraver. On parle fort et on serre la main.', 'Je lui jette de l’eau au visage', 'Cela ne l’aide pas. On lui parle : « Tu m’entends ? Serre ma main ! »', '« Tu m’entends ? Ouvre les yeux ! Serre ma main ! » S’il ne réagit pas, il a perdu connaissance.'),
        q('loupe', 'Il ne réagit pas. Comment savoir s’il respire ?', 'Je regarde si son ventre et sa poitrine bougent', 'Je lui ferme la bouche', 'Jamais ! Il faut laisser passer l’air.', 'Je lui demande s’il respire', 'Il ne t’entend pas. Regarde plutôt son ventre et sa poitrine.', 'Le ventre et la poitrine se soulèvent : il respire.'),
        q('coussin', 'Il s’est senti mal, sans tomber. Il ne répond pas, mais il respire. Quelle position ?', 'Couché sur le côté', 'Couché sur le dos', 'Sur le dos, la langue ou un liquide peuvent boucher sa gorge.', 'Assis sur une chaise', 'Il tomberait. Couché sur le côté, il respire mieux.', 'Sur le côté, sa gorge reste libre : c’est la position latérale de sécurité. On surveille sa respiration.'),
        { t: 'ordre', img: 'telephone', txt: 'Remets les gestes du secouriste dans l’ordre.', savoir: 'Protéger, vérifier, alerter, secourir : c’est l’ordre des secouristes.', etapes: [
          { mot: 'Je vérifie qu’il n’y a pas de danger.' }, { mot: 'Je lui parle et je serre sa main.' }, { mot: 'Je regarde s’il respire.' }, { mot: 'J’appelle le 112 et je dis ce que j’ai vu.' }, { mot: 'Je reste et je suis les conseils.' }] },
        q('appeler', 'Il ne respire pas. Que fait l’adulte, en attendant les secours ?', 'Il appuie fort et vite sur la poitrine', 'Il attend sans rien faire', 'Chaque minute compte. Au téléphone, les secours expliquent quoi faire.', 'Il lui donne à boire', 'Jamais : il ne peut pas avaler, cela l’étoufferait.', 'Il appuie au centre de la poitrine. Un défibrillateur, la boîte avec un cœur, parle et guide les gestes.'),
        { gen: 'calcul', sorte: 'rythme' }] }
  ];
  M.typographie(M.MISSIONS[9]); M.typographie(M.GESTES);
  if (typeof module !== 'undefined' && module.exports) module.exports = M;
})();
