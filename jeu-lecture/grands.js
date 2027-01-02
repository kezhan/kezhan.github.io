// La fabrique des syllabes, troisième atelier (série 9) : lire vite, lire juste, et surtout comprendre. Complète donnees.js (l'objet Lecture).
// Genres d'exercices : ceux de l'atelier 7, plus « bacs » (tri selon deux bruits), « recit » (un petit texte à lire, ___ pour un mot qui manque) et les choix « idee » (une réponse écrite).
(function (racine) {
  'use strict';
  var L = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : racine.Lecture, melange = L.melange;
  function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
  function choix(genre, bon, faux, h) { return melange([{ k: genre, v: bon, ok: true }].concat(faux.map(function (f) { return { k: genre, v: f, ok: false }; })), h); }

  /* ───────── 1. une écriture, deux bruits ───────── */
  // [nom, lettres à regarder, [bruit, étiquette, mots], [bruit, étiquette, mots], la règle]
  var BRUITS = [
    ['ch', 'ch', ['ch', 'ch', ['machine', 'architecte', 'parachute', 'chirurgien', 'échelle']], ['k', 'k', ['orchestre', 'écho', 'chorale', 'chronomètre', 'orchidée']], 'Souvent « ch » se lit comme dans chat. Dans des mots venus du grec, il se lit k : chorale, écho.'],
    ['ti', 'ti', ['t', 't', ['partie', 'métier', 'amitié', 'question', 'pitié']], ['s', 's', ['addition', 'patience', 'acrobatie', 'initiale', 'démocratie']], 'Devant une voyelle, « ti » se lit souvent « si » : addition, patience. Mais pas toujours : métier, amitié.'],
    ['ent', 'ent', ['muet', 'muet', ['ils marchent', 'elles jouent', 'ils rêvent', 'elles dansent', 'ils plongent']], ['an', 'an', ['souvent', 'un accent', 'un moment', 'un serpent', 'content']], 'À la fin d’un verbe avec ils ou elles, « ent » ne s’entend pas. Ailleurs, il se lit « an ».'],
    ['x', 'x', ['ks', 'ks', ['taxi', 'boxe', 'texte', 'galaxie', 'klaxon']], ['gz', 'gz', ['examen', 'exemple', 'exact', 'exercice', 'exister']], 'Quand un mot commence par « ex » et qu’une voyelle suit, x se lit gz : exemple. Sinon, il se lit souvent ks : taxi.'],
    ['ill', 'ill', ['iy', 'iye', ['famille', 'bille', 'coquille', 'papillon', 'béquille']], ['il', 'il', ['ville', 'mille', 'tranquille', 'village', 'million']], '« ill » se lit presque toujours comme dans fille. Trois mots font exception, avec leur famille : ville, mille, tranquille.']
  ];
  function bruits(h) {
    var out = [];
    BRUITS.forEach(function (b) {
      var x = melange(b[2][2], h), y = melange(b[3][2], h), i;
      for (i = 0; i < 3; i++) (function (trio) {
        out.push({ id: 'bruit-' + b[0] + '-' + trio.map(function (c) { return c.mot; }).sort().join('-'), k: 'tri', bacs: [[b[2][0], b[2][1]], [b[3][0], b[3][1]]], court: 'Comment se lit « ' + b[1] + ' » ?', dit: 'Lis chaque mot dans ta tête. Comment se lisent les lettres en rouge ?', ecrit: 'Lis chaque mot. Comment se lisent les lettres en rouge ?',
          cartes: trio, aide: function (fautes) { return 'Relis « ' + fautes[0] + ' » à voix haute. ' + b[4]; }, fin: { dit: trio.map(function (c) { return c.mot; }).join(', ') + '. ' + b[4] } });
      })(melange([carte(x[i], b, 2), carte(y[i], b, 3), i % 2 ? carte(x[i + 2], b, 2) : carte(y[(i + 3) % 5], b, 3)], h));
    });
    return out;
  }
  function carte(mot, b, cote) { var i = mot.lastIndexOf(b[1]); return { mot: mot, bac: b[cote][0], vu: [mot.slice(0, i), b[1], mot.slice(i + b[1].length)] }; }

  /* ───────── 2. l'intrus de la famille ───────── */
  // [intrus, trois mots de la même famille, le mot d'où ils viennent, ce que dit l'intrus]
  var FAMILLES = [['terrible', 'terrain', 'enterrer', 'terrestre', 'terre', 'Terrible vient de terreur.'], ['facteur', 'facile', 'facilement', 'faciliter', 'facile', 'Le facteur distribue le courrier.'], ['courgette', 'coureur', 'parcourir', 'course', 'courir', 'La courgette vient de la courge.'],
    ['montrer', 'montagne', 'montée', 'surmonter', 'mont', 'Montrer, c’est faire voir.'], ['mariage', 'marin', 'marée', 'sous-marin', 'mer', 'Mariage vient de marier.'], ['chance', 'chanteur', 'chanson', 'chantonner', 'chant', 'La chance n’a rien à voir avec le chant.'],
    ['planète', 'planter', 'plantation', 'replanter', 'plante', 'Une planète tourne autour d’une étoile.'], ['fleuve', 'fleuriste', 'fleurir', 'fleurette', 'fleur', 'Un fleuve se jette dans la mer.'], ['portrait', 'portable', 'transporter', 'porteur', 'porter', 'Un portrait représente une personne.'],
    ['ventre', 'venteux', 'éventail', 'ventilateur', 'vent', 'Le ventre est une partie du corps.'], ['poison', 'poissonnier', 'poissonnerie', 'poissonneux', 'poisson', 'Poison, avec un seul s, se lit avec le son z.'], ['salle', 'salé', 'salière', 'dessaler', 'sel', 'Une salle est une grande pièce.'],
    ['colline', 'collage', 'décoller', 'autocollant', 'colle', 'Une colline est une petite montagne.'], ['brasier', 'brassard', 'embrasser', 'brasse', 'bras', 'Brasier vient de braise.'], ['nombril', 'nombreux', 'dénombrer', 'innombrable', 'nombre', 'Le nombril est au milieu du ventre.'], ['peine', 'peintre', 'peinture', 'repeindre', 'peindre', 'La peine, c’est la tristesse.']];
  function familles(h) {
    return FAMILLES.map(function (d) {
      return { id: 'famille-' + d[0], k: 'choix', court: 'Trouve l’intrus de la famille.', dit: 'Trois mots viennent du même mot. Trouve l’intrus, celui qui n’est pas de leur famille.', ecrit: 'Trois mots sont de la même famille. Trouve l’intrus.', montre: { pancarte: 'Un intrus dans la famille' },
        options: choix('mot', d[0], d.slice(1, 4), h), vrais: d.slice(0, 5), faux: [], aide: function (v) { return '« ' + v + ' » vient de « ' + d[4] + ' ». Cherche deux autres mots qui parlent de la même chose.'; },
        fin: { texte: d[0], barre: true, dit: 'Bien vu ! ' + maj(d[1]) + ', ' + d[2] + ' et ' + d[3] + ' viennent de ' + d[4] + '. ' + d[5] } };
    });
  }

  /* ───────── 3. les lettres savantes ───────── */
  var P_H = ['f', 'ff', 'v'], T_H = ['t', 'tt', 'ht'], C_H = ['k', 'c', 'qu'], Y = ['i', 'ie', 'ï'], S_C = ['s', 'ss', 'ç'];
  var POURQUOI = { ph: '« ph » se lit f. Beaucoup de mots venus du grec l’ont gardé, comme photo : phôs veut dire « lumière ».', th: '« th » se lit t. On le trouve dans des mots venus du grec, comme thermomètre : thermos veut dire « chaud », et metron « mesure ».', ch: 'Ici, « ch » se lit k, comme dans écho : en grec, êkhô veut dire « bruit qui revient ».', y: 'Entre deux consonnes, « y » se lit i, comme dans stylo.', sc: 'Devant e ou i, « sc » se lit s, comme dans scène.', rh: '« rh » se lit r, comme dans rhume.' };
  var SAVANTES = [['pharmacie', 'ph', P_H, 'On y achète des médicaments.'], ['théâtre', 'th', T_H, 'Des acteurs y jouent une pièce.'], ['orchestre', 'ch', C_H, 'Un chef y dirige les musiciens.'], ['rythme', 'y', Y, 'On le suit en tapant dans ses mains.'], ['bibliothèque', 'th', T_H, 'On y emprunte des livres.'],
    ['labyrinthe', 'y', Y, 'On s’y perd entre les murs.'], ['dauphin', 'ph', P_H, 'Il saute au-dessus des vagues.'], ['descendre', 'sc', S_C, 'Le contraire de monter.'], ['piscine', 'sc', S_C, 'On y nage, même en hiver.'], ['ascenseur', 'sc', S_C, 'Il monte les étages sans effort.'],
    ['pyjama', 'y', Y, 'On le met pour dormir.'], ['mystère', 'y', Y, 'Une énigme que personne n’explique.'], ['chronomètre', 'ch', C_H, 'Il mesure le temps d’une course.'], ['rhinocéros', 'rh', ['r', 'rr', 'hr'], 'Il porte une corne sur le nez.'], ['sympathique', 'th', T_H, 'Gentil, agréable, plein de bonne humeur.'], ['géographie', 'ph', P_H, 'On y étudie les pays et les cartes.']];
  function savantes(h) {
    return SAVANTES.map(function (d) {
      var i = d[0].indexOf(d[1]), a = d[0].slice(0, i), b = d[0].slice(i + d[1].length);
      return { id: 'savant-' + d[0], k: 'choix', court: 'Quelles lettres manquent ?', dit: 'Complète le mot : ' + d[0] + '.', ecrit: 'Quelles lettres manquent ? Lis l’indice sous le mot.', montre: { trou: [a, b], indice: d[3] }, options: choix('syll', d[1], d[2], h), mot: d[0], rep: d[1], faux: d[2].map(function (f) { return a + f + b; }),
        aide: function (v) { return 'On écrirait « ' + a + v + b + ' » : ce n’est pas ainsi que ce mot s’écrit. Pense à une écriture plus rare, venue d’une langue ancienne.'; }, fin: { mot: [a, d[1], b], note: POURQUOI[d[1]], dit: maj(d[0]) + '. ' + POURQUOI[d[1]] } };
    });
  }

  /* ───────── 4. les mots en morceaux : préfixe, cœur, suffixe ───────── */
  var MORCEAUX = [['dé-mont-able', 'tion', 'Qu’on peut mettre en pièces, puis remonter.'], ['in-cass-able', 'ment', 'Impossible à briser.'], ['im-poli-ment', 'eur', 'Sans dire bonjour ni merci.'], ['dés-ordonn-é', 'tion', 'Très mal rangé.'], ['in-visible-ment', 'able', 'Sans que personne ne le voie.'], ['sur-charg-é', 'tion', 'Qui porte bien trop de choses.'],
    ['mal-adroite-ment', 'eur', 'En faisant tout tomber.'], ['in-attend-u', 'tion', 'Que personne n’avait prévu.'], ['dé-courage-ment', 'eur', 'La perte de l’envie de continuer.'], ['en-courage-ment', 'tion', 'Un mot gentil qui donne de la force.'], ['inter-nation-al', 'eur', 'Entre plusieurs pays.'], ['sou-terr-ain', 'eur', 'Un passage sous le sol.'], ['trans-port-eur', 'ain', 'Il conduit des marchandises.'], ['re-nouvel-able', 'tion', 'Comme l’énergie du vent ou du soleil.']];
  function morceaux(h) {
    return MORCEAUX.map(function (d) {
      var s = d[0].split('-'), m = s.join('');
      return { id: 'morceau-' + m, k: 'assemble', court: 'Fabrique le mot. Un morceau est en trop.', dit: 'Fabrique le mot : ' + m + '. Un morceau est en trop.', ecrit: 'Fabrique le mot de l’indice. Un morceau est en trop.', montre: { indice: d[2] }, tuiles: melange(s.concat([d[1]]), h), solution: s, genre: 'syll', mot: m,
        aide: function (essai, rang) { return essai > 1 ? 'Le morceau numéro ' + (rang + 1) + ' est « ' + s[rang] + ' ».' : 'Cherche d’abord le cœur du mot, le morceau du milieu. Puis ce qui se colle devant, et ce qui se colle derrière.'; },
        fin: { syllabes: s, note: d[2], dit: maj(m) + '. ' + d[2] } };
    });
  }

  /* ───────── les questions sur un texte : [texte, question, bonne réponse, deux autres, l'indice à regarder] ───────── */
  function questions(prefixe, liste) {
    return function (h) {
      return liste.map(function (d, i) {
        return { id: prefixe + '-' + i, k: 'choix', court: d[1], dit: 'Lis le texte. ' + d[1], ecrit: d[1], montre: { recit: d[0] }, options: choix('idee', d[2], [d[3], d[4]], h), aide: function (v) { return 'Pas « ' + v.replace(/\.$/, '') + ' ». ' + d[5]; },
          fin: { recit: d[0], phrase: d[2], dit: d[2] } };
      });
    };
  }
  // 5. de qui, de quoi parle-t-on ?
  var QUI = [['Nina a prêté son vélo à Hugo. Il l’a cassé.', 'Qu’est-ce qui est cassé ?', 'Le vélo.', 'Le bras de Hugo.', 'La porte.', 'Le petit « l’ » remplace une chose dont on vient de parler : que prête Nina ?'],
    ['Le renard guettait la poule. Quand elle l’aperçut, elle s’enfuit.', 'Qui s’enfuit ?', 'La poule.', 'Le renard.', 'Tous les deux.', '« Elle » remplace un nom féminin. Le renard, on dirait « il ».'],
    ['Tom appelle sa sœur. Elle ne lui répond pas.', 'Qui est « lui » ?', 'Tom.', 'La sœur de Tom.', 'Un voisin.', '« Elle », c’est la sœur. À qui ne répond-elle pas ?'],
    ['Les pompiers arrivent chez les voisins. Ils éteignent vite le feu.', 'Qui est « ils » ?', 'Les pompiers.', 'Les voisins.', 'Les passants.', 'Qui a le métier et le matériel pour éteindre un feu ?'],
    ['Le lion et le rat étaient amis. Le roi des animaux aimait beaucoup ce petit compagnon.', 'Qui est « ce petit compagnon » ?', 'Le rat.', 'Le lion.', 'Un lionceau.', 'Le roi des animaux, c’est le lion. Son compagnon est donc l’autre animal.'],
    ['Victor Hugo a écrit Les Misérables. L’écrivain est mort en 1885.', 'Qui est « l’écrivain » ?', 'Victor Hugo.', 'Un ami de Victor Hugo.', 'Un personnage du livre.', 'Qui a écrit le livre ? On le nomme autrement pour ne pas répéter son nom.'],
    ['Maman lave les verres. Papa les essuie.', 'Que fait Papa ?', 'Il essuie les verres.', 'Il essuie la table.', 'Il lave les verres.', '« Les » remplace le mot dont on vient de parler.'],
    ['Le chat a vu la souris près de l’armoire. Celle-ci s’est sauvée dans son trou.', 'Qui est « celle-ci » ?', 'La souris.', 'L’armoire.', 'Le chat.', '« Celle-ci » est féminin, et une armoire ne se sauve pas.'],
    ['Léa a invité Inès dans sa nouvelle maison. Inès la trouve très grande.', 'Qu’est-ce qui est très grand ?', 'La maison.', 'Léa.', 'Le jardin.', 'De quoi vient-on de dire qu’elle est nouvelle ?'],
    ['J’ai perdu mon stylo. Prête-moi le tien.', 'Que veut dire « le tien » ?', 'Ton stylo.', 'Mon stylo.', 'Ton cahier.', '« Le tien » : ce qui est à toi. De quel objet parle-t-on ?'],
    ['Le capitaine regarda son navire. Le trois-mâts avait souffert de la tempête.', 'Qui est « le trois-mâts » ?', 'Le navire.', 'Le capitaine.', 'La tempête.', 'Les mâts portent les voiles. Où en trouve-t-on ?'],
    ['La maîtresse félicite Marie : son exposé était très clair.', 'Qui a fait l’exposé ?', 'Marie.', 'La maîtresse.', 'Toute la classe.', 'On félicite quelqu’un pour son propre travail.']];
  // 7. lire entre les lignes
  var LIGNES = [['Le sol était trempé, et les gens refermaient leurs parapluies.', 'Que s’est-il passé ?', 'La pluie vient de s’arrêter.', 'Il va bientôt pleuvoir.', 'Il a neigé toute la nuit.', 'On referme son parapluie quand on n’en a plus besoin.'],
    ['Karim souffla ses onze bougies sous les applaudissements.', 'Que se passe-t-il ?', 'C’est son anniversaire.', 'Il y a une panne de courant.', 'Il éteint un incendie.', 'Onze bougies, des applaudissements : à quelle fête penses-tu ?'],
    ['Julie entra sur la pointe des pieds. Dans le berceau, rien ne bougeait.', 'Pourquoi marche-t-elle ainsi ?', 'Pour ne pas réveiller le bébé.', 'Parce qu’elle a mal aux pieds.', 'Pour jouer à la danseuse.', 'Qui dort dans un berceau ?'],
    ['Marc fouilla ses poches, puis son sac. Il s’assit devant la porte et attendit sa mère.', 'Que lui est-il arrivé ?', 'Il a oublié ses clés.', 'Il a perdu son goûter.', 'Il s’est fâché avec sa mère.', 'Il reste dehors, devant la porte. Que lui manque-t-il pour entrer ?'],
    ['Les valises étaient près de la porte. Papa vérifia les billets une dernière fois.', 'Que va faire la famille ?', 'Partir en voyage.', 'Rentrer de voyage.', 'Ranger la maison.', 'On vérifie ses billets avant quelque chose, pas après.'],
    ['On n’entendait que des pages tournées et, parfois, un chuchotement.', 'Où est-on ?', 'Dans une bibliothèque.', 'Dans une piscine.', 'Dans une gare.', 'Des pages, et l’on parle tout bas : quel est ce lieu calme ?'],
    ['Zoé rendit sa copie avec un grand sourire et rejoignit ses amis.', 'Que pense Zoé ?', 'Elle pense avoir réussi.', 'Elle pense avoir tout raté.', 'Elle pense qu’elle est malade.', 'Son sourire en dit long.'],
    ['Le chien prit sa laisse dans sa gueule, puis courut vers la porte.', 'Que veut-il ?', 'Sortir se promener.', 'Dormir.', 'Manger sa pâtée.', 'À quoi sert une laisse ?'],
    ['L’inspecteur regarda la fenêtre brisée : tous les morceaux de verre étaient dehors.', 'Que comprend-il ?', 'On l’a cassée de l’intérieur.', 'On l’a cassée de l’extérieur.', 'Elle est encore entière.', 'Quand on frappe une vitre, les morceaux tombent de l’autre côté.'],
    ['Quand Inès revint, il ne restait que des miettes. Le chat se léchait les moustaches.', 'Qui a mangé le gâteau ?', 'Le chat.', 'Inès.', 'Personne.', 'Regarde bien qui se lèche les moustaches.'],
    ['Les volets étaient clos depuis des années, et l’herbe montait jusqu’aux fenêtres.', 'Comment est la maison ?', 'Elle est abandonnée.', 'Elle est toute neuve.', 'Elle est pleine de monde.', 'Si quelqu’un y vivait, que ferait-il des volets et de l’herbe ?'],
    ['Adam rougit, regarda ses chaussures et ne répondit pas.', 'Que ressent Adam ?', 'Il est gêné.', 'Il est en colère.', 'Il a sommeil.', 'Que fait-on de ses yeux quand on n’ose pas regarder les autres ?']];
  // 11. le bon titre
  var T = 'Quel est le meilleur titre ?', TITRES = [['Les abeilles récoltent le nectar des fleurs, puis le transforment en miel dans la ruche.', T, 'Comment naît le miel', 'Les couleurs des fleurs', 'Les dangers des guêpes', 'Le titre doit parler de tout le texte : du début, la fleur, jusqu’à la fin.'],
    ['Le chameau peut boire cent litres d’eau d’un coup. La graisse de ses bosses lui sert de réserve.', T, 'Un champion contre la soif', 'Un voyage en caravane', 'Le prix d’un chameau', 'De quoi le chameau est-il protégé, grâce à l’eau et à ses réserves ?'],
    ['Au Moyen Âge, on copiait les livres à la main. Puis l’imprimerie a permis d’en fabriquer des milliers.', T, 'L’histoire du livre', 'La vie au Moyen Âge', 'Apprendre à écrire', 'Le Moyen Âge n’est que le début. De quel objet parle-t-on dans les deux phrases ?'],
    ['Se brosser les dents, éviter les bonbons, voir le dentiste : ces gestes évitent les caries.', T, 'Garder des dents saines', 'Le métier de dentiste', 'La recette des bonbons', 'Le dentiste n’est qu’un exemple. À quoi servent tous ces gestes ?'],
    ['Le volcan gronde, la terre tremble. Soudain, la lave jaillit et coule sur les pentes.', T, 'L’éruption', 'Une promenade en montagne', 'Le tremblement de terre', 'La terre tremble, mais ce n’est qu’un signe. Que se passe-t-il ensuite ?'],
    ['Certains oiseaux nous quittent en automne. Ils rejoignent des pays chauds et reviennent au printemps.', T, 'Le voyage des oiseaux', 'Les oiseaux en cage', 'Les quatre saisons', 'Les saisons disent quand. Mais de qui parle-t-on, et que font-ils ?'],
    ['L’eau de la mer s’évapore, forme des nuages, retombe en pluie, puis rejoint la mer.', T, 'Le grand tour de l’eau', 'La pêche en mer', 'La météo de demain', 'Suis l’eau : d’où part-elle, où revient-elle ?'],
    ['Marie Curie a découvert le polonium et le radium. Elle a reçu deux prix Nobel.', T, 'Une grande scientifique', 'L’histoire du prix Nobel', 'Une chanteuse célèbre', 'Les deux phrases parlent d’une personne. Qui est-elle ?'],
    ['Trier, réparer, donner : un objet qui ne finit pas à la poubelle, c’est un déchet de moins.', T, 'Jeter moins', 'Ranger sa chambre', 'Acheter du neuf', 'Trier, réparer, donner : quel est le but commun ?'],
    ['Le poulpe change de couleur, lance de l’encre et se glisse dans une fente. Ses ennemis le perdent.', T, 'Comment le poulpe se cache', 'Dessiner à l’encre', 'Le repas du poulpe', 'Couleur, encre, fente : à quoi servent ces trois ruses ?']];

  /* ───────── 6. les petits mots qui relient ───────── */
  var LIENS = [['Il pleuvait très fort, ___ nous sommes sortis nous promener.', 'pourtant', 'donc', 'car', 'On ne s’attend pas à une promenade sous la pluie : il faut un mot qui oppose.'], ['Léo a mis son manteau, ___ il faisait froid.', 'car', 'pourtant', 'donc', 'Le froid est la raison : il faut un mot qui explique.'], ['Elle a raté son bus, ___ elle est arrivée en retard.', 'donc', 'car', 'pourtant', 'Le retard vient après, à cause du bus : il faut un mot qui annonce la conséquence.'],
    ['Zoé a terminé la course, ___ elle soit fatiguée.', 'bien qu’', 'parce qu’', 'dès qu’', 'Regarde « soit » : c’est un subjonctif. Et la fatigue aurait dû l’arrêter.'], ['Il a économisé ___ acheter un vélo.', 'afin d’', 'à cause d’', 'au-dessus d’', 'Le vélo est son but.'], ['___ la neige, le train est arrivé à l’heure.', 'Malgré', 'À cause de', 'Grâce à', 'La neige aurait dû le retarder : il faut un mot qui oppose.'],
    ['Le match est annulé ___ l’orage.', 'à cause de', 'grâce à', 'malgré', 'L’orage est la raison, et c’est une mauvaise nouvelle.'], ['Nous avons gagné ___ ton dernier but.', 'grâce à', 'à cause de', 'au lieu de', 'Le but est la raison, et c’est une bonne nouvelle.'], ['___ la cloche sonne, les élèves sortent.', 'Dès que', 'Pourtant', 'Ensuite', 'La cloche dit à quel moment ils sortent.'],
    ['Il ne viendra pas, ___ il est malade.', 'puisqu’', 'pourtant', 'donc', 'La maladie est la raison.'], ['Tu peux prendre du gâteau ___ une glace, mais pas les deux.', 'ou bien', 'et aussi', 'ainsi que', 'Pas les deux : il faut choisir.'], ['On lave d’abord les fruits, ___ on les coupe.', 'ensuite', 'pourtant', 'car', '« D’abord » annonce une suite.'],
    ['Mon frère adore nager ; moi, ___, je déteste l’eau.', 'au contraire', 'de même', 'par conséquent', 'Adorer et détester s’opposent.'], ['Il cherchait ses lunettes ___ elles étaient sur son nez.', 'alors qu’', 'afin qu’', 'parce qu’', 'Les deux choses arrivent en même temps, et c’est surprenant.']];
  function liens(h) {
    return LIENS.map(function (d, i) {
      var phrase = d[0].replace('___', d[1]).replace(/’ /, '’');
      return { id: 'lien-' + i, k: 'choix', court: 'Quel mot relie les deux idées ?', dit: 'Lis la phrase. Quel mot relie les deux idées ?', ecrit: 'Quel mot relie les deux idées ?', montre: { recit: d[0] }, options: choix('idee', d[1], [d[2], d[3]], h), phrase: phrase, aide: function (v) { return 'Relis la phrase avec « ' + v + ' » : l’idée ne tient pas. ' + d[4]; }, fin: { recit: phrase, dit: phrase } };
    });
  }

  /* ───────── 8, 9, 10. le sens : un mot dans son texte, une expression, un mot par ses morceaux ───────── */
  var CONTEXTE = [['Le sentier était si *escarpé* qu’il fallait grimper avec les mains.', 'très raide', 'très plat', 'très large', 'Quand doit-on s’aider des mains pour marcher ?'], ['La chaleur était *accablante* : personne n’avait la force de bouger.', 'qui épuise', 'qui amuse', 'très légère', 'Que fait cette chaleur aux gens ?'], ['Ce marchand *cupide* ne pensait qu’à son or.', 'qui aime trop l’argent', 'très généreux', 'très bavard', 'À quoi pense-t-il toute la journée ?'],
    ['Sa voix était à peine *audible* : je dus tendre l’oreille.', 'qu’on peut entendre', 'en colère', 'très grave', 'À quoi sert l’oreille ?'], ['L’enfant *téméraire* sauta sans penser au danger.', 'trop hardi', 'très prudent', 'très triste', 'Il ne pense pas au danger : est-il prudent ?'], ['Il était *taciturne* : il ne disait presque jamais un mot.', 'qui parle peu', 'qui rit souvent', 'qui marche lentement', 'La fin de la phrase explique le mot.'],
    ['Les *vivres* s’épuisaient : il ne restait qu’un peu de pain.', 'la nourriture', 'les voyageurs', 'les vêtements', 'Le pain en fait partie.'], ['Le chevalier *dégaina* : sa lame brilla au soleil.', 'sortit son épée', 'descendit de cheval', 'retira son casque', 'D’où vient cette lame ?'], ['À l’*aube*, quand le ciel s’éclaira, les pêcheurs partirent.', 'le lever du jour', 'le milieu de la nuit', 'la fin de la journée', 'À quel moment le ciel commence-t-il à s’éclairer ?'],
    ['Sa chambre était *exiguë* : le lit touchait les deux murs.', 'toute petite', 'immense', 'très sombre', 'Un lit qui touche les deux murs : quelle taille a la pièce ?'], ['L’eau était *limpide* : on voyait chaque caillou au fond.', 'transparente', 'sale', 'glacée', 'Pourquoi voit-on le fond ?'], ['Il s’*obstinait* : dix fois il tomba, dix fois il recommença.', 'refusait d’abandonner', 'avait très peur', 'se moquait des autres', 'Que fait-il chaque fois qu’il tombe ?'], ['Le pont *vétuste* grinçait : ses planches avaient plus de cent ans.', 'vieux et abîmé', 'tout neuf', 'très solide', 'Quel âge ont ses planches ?']];
  var EXPRESSIONS = [['avoir un chat dans la gorge', 'être enroué', 'avoir très soif', 'aimer les animaux', 'Avec un chat dans la gorge, Papa ne pouvait plus chanter.'], ['donner sa langue au chat', 'renoncer à deviner', 'raconter un secret', 'nourrir son chat', 'Je ne trouve pas la réponse de ta devinette : je donne ma langue au chat.'], ['tomber dans les pommes', 's’évanouir', 'glisser dans un verger', 'cueillir des fruits', 'Il est tombé dans les pommes ; heureusement, il s’est vite réveillé.'], ['poser un lapin', 'ne pas venir au rendez-vous', 'offrir un animal', 'raconter une blague', 'Je l’ai attendu une heure : il m’a posé un lapin.'],
    ['avoir le cœur sur la main', 'être généreux', 'être blessé', 'avoir peur', 'Elle partage tout ce qu’elle a : elle a le cœur sur la main.'], ['mettre la charrue avant les bœufs', 'commencer par la fin', 'travailler à la ferme', 'aller très vite', 'Décorer un gâteau avant de le cuire, c’est mettre la charrue avant les bœufs.'], ['être dans la lune', 'être distrait', 'voyager en fusée', 'dormir dehors', 'Il n’a rien entendu de la leçon : il était dans la lune.'], ['coûter les yeux de la tête', 'être très cher', 'faire mal aux yeux', 'être gratuit', 'Cette voiture coûte les yeux de la tête : nous ne pouvons pas l’acheter.'],
    ['garder son sang-froid', 'rester calme', 'avoir froid', 'se mettre en colère', 'Pendant l’orage, le pilote a gardé son sang-froid et a bien atterri.'], ['vendre la mèche', 'dévoiler un secret', 'vendre des bougies', 'se couper les cheveux', 'La fête était une surprise, mais Tom a vendu la mèche.'], ['jeter l’éponge', 'abandonner', 'faire la vaisselle', 'prendre un bain', 'Après dix essais ratés, il a jeté l’éponge.'], ['chercher midi à quatorze heures', 'compliquer une chose simple', 'arriver en retard', 'régler sa montre', 'La réponse est facile : ne cherche pas midi à quatorze heures !']];
  var RACINES = [['antigel', 'qui empêche de geler', 'qui gèle très vite', 'qui a déjà gelé', '« anti » veut dire contre, comme dans antivol'], ['prévoir', 'voir à l’avance', 'voir une deuxième fois', 'mal voir', '« pré » veut dire avant, comme dans préhistoire'], ['survoler', 'voler au-dessus', 'voler en dessous', 'voler trop vite', '« sur » veut dire au-dessus, comme dans surface'], ['multicolore', 'de plusieurs couleurs', 'sans couleur', 'd’une seule couleur', '« multi » veut dire plusieurs, comme dans multiplier'],
    ['carnivore', 'qui mange de la viande', 'qui mange des plantes', 'qui mange de tout', '« vore » veut dire qui mange, et « carni » parle de la viande'], ['herbivore', 'qui mange des plantes', 'qui vit dans l’herbe', 'qui mange de la viande', '« vore » veut dire qui mange, comme dans dévorer'], ['télescope', 'pour voir au loin', 'pour parler au loin', 'pour voir le tout petit', '« télé » veut dire au loin, et « scope » qui sert à regarder'], ['microscope', 'pour voir le tout petit', 'pour voir au loin', 'pour parler plus fort', '« micro » veut dire tout petit, et « scope » qui sert à regarder'],
    ['polygone', 'une figure à plusieurs côtés', 'une figure toute ronde', 'une figure en couleurs', '« poly » veut dire plusieurs, comme dans polyglotte'], ['insecticide', 'qui tue les insectes', 'qui attire les insectes', 'qui ressemble à un insecte', '« cide » veut dire qui tue'], ['hydravion', 'un avion qui se pose sur l’eau', 'un avion sans pilote', 'un avion très rapide', '« hydr » parle de l’eau, comme dans hydrater'], ['biologie', 'l’étude des êtres vivants', 'l’étude des étoiles', 'l’étude des mots', '« bio » parle de la vie, et « logie » de l’étude'], ['autoportrait', 'un portrait de soi-même', 'un dessin de voiture', 'un portrait de famille', '« auto » veut dire soi-même, comme dans autocollant : il colle tout seul']];
  function sens(prefixe, liste, question, indice) {
    return function (h) {
      return liste.map(function (d) {
        var m = (/\*([^*]+)\*/.exec(d[0]) || [0, d[0]])[1], nu = d[0].replace(/\*/g, ''), sait = indice(d);
        return { id: prefixe + '-' + m.replace(/[ -]/g, '_'), k: 'choix', court: question, dit: prefixe === 'contexte' ? 'Lis la phrase. ' + question : maj(nu) + '. ' + question, ecrit: question, montre: { recit: d[0] }, options: choix('idee', d[1], [d[2], d[3]], h), mot: m,
          aide: function (v) { return 'Pas « ' + v + ' ». ' + sait; }, fin: { recit: d[0], phrase: d[1], note: prefixe === 'contexte' ? '' : sait, dit: maj(m) + ' : ' + d[1] + '.' + (prefixe === 'contexte' ? '' : ' ' + sait) } };
      });
    };
  }

  var G = { bruits: bruits, familles: familles, savantes: savantes, morceaux: morceaux, qui: questions('qui', QUI), liens: liens, lignes: questions('ligne', LIGNES), contexte: sens('contexte', CONTEXTE, 'Que veut dire le mot en rouge ?', function (d) { return d[4]; }),
    expressions: sens('expression', EXPRESSIONS, 'Que veut dire cette expression ?', function (d) { return 'Par exemple : ' + d[4]; }), racines: sens('racine', RACINES, 'Que veut dire ce mot ?', function (d) { return d[4] + '.'; }), titres: questions('titre', TITRES) };
  function melee(h) { var out = []; Object.keys(G).forEach(function (k) { out = out.concat(melange(G[k](h), h).slice(0, 2)); }); return out; }

  L.ETAPES[9] = [
    { titre: 'Une écriture, deux bruits', signe: 'ch = k ?', but: 5, lecon: 'Les mêmes lettres ne se lisent pas toujours pareil : machine, mais orchestre. Range chaque mot selon le bruit des lettres en rouge.', retiens: 'Les mêmes lettres peuvent faire deux bruits : c’est le mot entier qui décide.', reserve: G.bruits },
    { titre: 'L’intrus de la famille', signe: 'terre…', but: 6, lecon: 'Les mots ont des familles : terre, terrain, enterrer. Méfie-toi : deux mots peuvent se ressembler sans être de la même famille.', retiens: 'Les mots d’une même famille ont un morceau en commun, et une idée en commun.', reserve: G.familles },
    { titre: 'Les lettres savantes', signe: 'ph th y', but: 6, lecon: 'Des mots venus du grec ou du latin ont gardé des écritures rares : ph, th, y, rh, sc, et ch qui se lit k.', retiens: '« ph » se lit f, « th » se lit t, « y » se lit souvent i : des lettres venues de loin.', reserve: G.savantes },
    { titre: 'Les mots en morceaux', signe: 'dé·mont', but: 5, lecon: 'Un long mot se démonte. Au milieu, son cœur ; devant, un préfixe ; derrière, un suffixe. Remonte chaque mot !', retiens: 'Préfixe, cœur, suffixe : devant un mot très long, on cherche ses morceaux.', reserve: G.morceaux },
    { titre: 'De qui parle-t-on ?', signe: 'il, elle, l’', but: 6, lecon: 'Pour ne pas se répéter, un texte remplace les noms : il, elle, lui, le petit animal… Bon lecteur, tu sais toujours de qui l’on parle.', retiens: 'Quand tu lis « il » ou « elle », demande-toi quel nom il remplace.', reserve: G.qui },
    { titre: 'Les mots qui relient', signe: 'car, donc', but: 6, lecon: 'Car explique, donc annonce la suite, pourtant oppose. Ces petits mots montrent comment les idées tiennent ensemble.', retiens: '« car » donne la raison, « donc » la conséquence, « pourtant » oppose deux idées.', reserve: G.liens },
    { titre: 'Entre les lignes', signe: '? !', but: 6, lecon: 'Un texte ne dit pas tout. Cherche les indices, comme un détective, et devine ce qui n’est pas écrit.', retiens: 'Lire, c’est aussi réunir des indices pour comprendre ce qui n’est pas écrit.', reserve: G.lignes },
    { titre: 'Le mot inconnu', signe: 'aube ?', but: 6, lecon: 'Tu ne connais pas un mot ? Lis toute la phrase : les autres mots t’aident à trouver son sens.', retiens: 'Un mot inconnu ? On lit la phrase entière avant d’ouvrir le dictionnaire.', reserve: G.contexte },
    { titre: 'Les expressions', signe: 'un chat ?', but: 6, lecon: 'Certaines phrases ne veulent pas dire ce qu’elles disent : personne n’a vraiment un chat dans la gorge ! Trouve leur sens.', retiens: 'Dans une expression, on ne prend pas les mots au pied de la lettre.', reserve: G.expressions },
    { titre: 'Le sens par les racines', signe: 'télé…', but: 6, lecon: 'Télé veut dire au loin, scope veut dire regarder : un télescope sert à regarder au loin. Trouve le sens grâce aux morceaux.', retiens: 'Quelques racines grecques et latines suffisent pour comprendre des centaines de mots.', reserve: G.racines },
    { titre: 'Le bon titre', signe: '« … »', but: 5, lecon: 'Un bon titre dit l’idée de tout le texte, pas seulement un détail. Lis jusqu’au bout avant de choisir.', retiens: 'L’idée principale, c’est ce dont parlent toutes les phrases du texte.', reserve: G.titres },
    { titre: 'Le grand atelier', signe: '★', but: 8, lecon: 'Tu connais toutes les machines de cet atelier. On mélange tout !', retiens: 'Lire, c’est reconnaître les mots, relier les idées et comprendre ce qui n’est pas écrit.', reserve: melee }
  ];
  L.ETAPES[9].forEach(function (e, i) { e.memo = i; });
  L.G9 = { BRUITS: BRUITS, FAMILLES: FAMILLES, SAVANTES: SAVANTES, MORCEAUX: MORCEAUX, G: G, questions: questions, choix: choix, maj: maj };
  if (typeof module !== 'undefined' && module.exports) module.exports = L;
})(typeof window !== 'undefined' ? window : globalThis);
