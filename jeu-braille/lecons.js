/* Les six chemins de la page, un par point. Chacun rend sa suite de pas selon le niveau n (3 à 14) ; la mécanique est dans jeu.js, le braille dans points.js.
 * Un pas : t (sa sorte), dit (la consigne, lue), vue (ce qu'on montre), oui (dit après la réussite), et selon la sorte :
 *   libre  poser ce que l'on veut, trois lettres à trouver      pose  but : les points à lever ; modele : 1 toujours là, 2 montré puis caché ; aide : l'indice
 *   choix  rep : [réponse, ce qu'on dit si elle est fausse], la bonne en premier (jeu.js mélange) ; pari : toute réponse passe
 *   double les dessins qui doublent       table  les quatre rangées à toucher       doigt  lettre à sentir, rep : les autres lettres proposées
 *   nom, message  écrire soi-même         vrai  à faire avec ses mains
 * Les faits d'histoire : outils-jeux/sources.md. On demande d'abord, on explique ensuite. */
(function (monde) {
  'use strict';
  var P = monde.Points || require('./points.js'), T = function (t) { return monde.Langues ? monde.Langues.t(t) : t; };      // un mot à lire en points s'écrit dans la langue de l'enfant
  var CHEMINS = [
    { id: 'poser', nom: 'Poser', dit: 'Pose les points toi-même.', retenir: 'Six points, levés ou non : cela suffit.', suite: ['../jeu-notions/#doubler', 'Doubler, encore et encore'] },
    { id: 'regle', nom: 'La règle', dit: 'Une règle est cachée. Trouve-la.', retenir: 'Dix dessins à retenir. La règle donne tous les autres.', suite: ['../jeu-logique/', 'Cherche d’autres règles cachées'] },
    { id: 'ecrire', nom: 'Écrire', dit: 'Ton prénom, puis un message.', retenir: 'Tu écris, quelqu’un d’autre lit : c’est cela, une écriture.', suite: ['../jeu-codes/', 'Ici tout le monde peut lire. Et un code secret ?'] },
    { id: 'lire', nom: 'Lire', dit: 'Glisse ton doigt et lis.', retenir: 'Lire avec les doigts, c’est lire.', suite: ['../jeu-lecture/', 'Lis encore, avec les yeux ou les oreilles'] },
    { id: 'histoire', nom: 'L’histoire', dit: 'Qui a eu cette idée ?', retenir: 'Louis Braille a enlevé des points au lieu d’en ajouter.', suite: ['../jeu-decouvertes/', 'Refais les grandes découvertes'] },
    { id: 'vrai', nom: 'En vrai', dit: 'Fabrique une lettre avec tes mains.', retenir: 'Une boîte à œufs, et l’on écrit.', suite: ['../jeu-experiences/', 'D’autres choses à fabriquer'] }
  ];
  function pose(c, o) { var x = { t: 'pose', c: c, but: P.points(c), dit: 'Pose la lettre ' + P.nom(c) + '.', aide: P.ruse(c), oui: 'Oui, c’est ' + P.nom(c) + ' !' }; Object.keys(o || {}).forEach(function (k) { x[k] = o[k]; }); return x; }

  var FAIRE = {
    poser: function (n) {
      var l = [{ t: 'libre', combien: 3, dit: 'Touche les points : ils se lèvent. Trouve trois lettres.', oui: 'Trois lettres ! Six points te suffisent.' }];
      if (n <= 5) return l.concat([pose('a', { modele: 1 }), pose('b', { modele: 1 }), pose('c', { modele: 1 }), pose('l', { modele: 1, oui: 'C’est l ! Trois points, tout droits, comme un bâton.' })]);
      l = l.concat(n >= 9 ? [pose('e', { modele: 2, dit: 'Regarde bien, puis pose la lettre e de mémoire.' }), pose('i', { modele: 2, dit: 'Même chose avec i.', oui: 'Oui ! Les lettres e et i sont comme dans un miroir. Pense à les regarder ensemble.' })] : [pose('b', { modele: 1 }), pose('d', { modele: 2, dit: 'Regarde bien, puis pose la lettre d de mémoire.' })]);
      return l.concat([
        { t: 'choix', pari: 1, dit: 'Chaque point est levé, ou non. Avec six points, combien de dessins différents ? Parie !', rep: [['64', ''], ['12', ''], ['36', '']], oui: 'Pari noté. On compte ensemble.' },
        { t: 'double', dit: 'Commence avec un seul point, puis ajoute les autres.', oui: '2 × 2 × 2 × 2 × 2 × 2 = 64. Chaque point ajouté double tout. Un des 64 n’a aucun point : c’est l’espace entre deux mots.' }
      ]);
    },
    regle: function (n) {
      var petit = n <= 5, l = [
        { t: 'pose', but: [3, 6], vue: ['r', 0], dit: 'Voici les lettres de a à j. Deux points ne se lèvent jamais. Touche-les.', aide: 'Regarde tout en bas de chaque lettre.', oui: 'Oui ! De a à j, tout tient dans les quatre points du haut.' },
        { t: 'pose', but: [3], vue: ['v', 'abc', 'klm'], dit: 'Sous a, b, c, voici k, l, m. Quel point s’ajoute ? Touche-le.', aide: 'Compare a et k : un seul point a changé.', oui: 'Le point 3, toujours lui.' },
        pose('n', { vue: ['v', 'abcd', 'klm?'], dit: 'La lettre n va sous d. Devine-la : pose ses points.', aide: 'Commence par faire d. Puis ajoute le point que tu as trouvé.', oui: 'Tu ne l’avais jamais vue, et tu l’as devinée !' })
      ];
      if (petit) return l.concat([{ t: 'table', rangs: 2, dit: 'Voilà la règle : la rangée du dessous est la même, avec un point de plus. Touche les lettres.', oui: 'Tu connais la règle.' }]);
      l.push(pose('t', { vue: ['v', 'hij', 'rs?'], dit: 'Et la dernière de cette rangée : t, sous j.', aide: 'Fais j, puis ajoute le même point.', oui: 'De k à t : les dix mêmes dessins, avec le point 3 en plus.' }),
        { t: 'pose', but: [6], vue: ['v', 'klm', 'uvx'], dit: 'On recommence dessous : u, v, x. Quel point s’ajoute à k, l, m ?', aide: 'Compare k et u.', oui: 'Le point 6, cette fois.' },
        { t: 'choix', vue: ['r', 'uvxyz'], dit: 'u, v, x, y, z… Une lettre manque ! Pourquoi le w n’est-il pas à sa place ?', rep: [['Le français s’en servait à peine', ''], ['Louis Braille l’a oublié', 'Il a rangé les lettres du français de son temps, et n’en a pas oublié.'], ['Il est trop dur à écrire', 'Il a quatre points, comme g ou v. Rien de difficile.']], oui: 'En 1829, l’alphabet français se disait sans w. On lui a donné plus tard la dernière place, tout au bout.' });
      if (n >= 8) l.push(pose('w', { vue: ['v', 'r', '?'], dit: 'Un secret pour retenir le w : c’est r vu dans un miroir. Pose-le.', aide: 'Ce qui est à gauche passe à droite.', oui: 'Oui ! Le w est le reflet du r.' }));
      l.push({ t: 'table', rangs: 4, dit: 'Tout l’alphabet, accents compris : dix dessins, quatre rangées. Touche une lettre.', oui: n >= 8 ? 'Quarante signes, dix dessins à retenir. Tu as cherché ce qui se répète avant d’apprendre par cœur : fais pareil la prochaine fois.' : 'Quarante signes, et seulement dix dessins à retenir !' });
      return l;
    },
    ecrire: function () { return [{ t: 'nom', dit: 'Écris ton prénom avec le clavier. Ensuite, tu le poses en points.', oui: 'Voilà ton prénom en braille !' }, { t: 'message', dit: 'Maintenant un message à deviner. Pour qui ?', oui: 'Ton message est prêt. Passe l’écran à quelqu’un, ou envoie-lui le lien.' }]; },
    lire: function (n) {
      var D = n <= 5 ? [['b', 'a', 'c'], ['l', 'a', 'g']] : n <= 8 ? [['c', 'b', 'e'], ['p', 'f', 'l']] : [['h', 'j', 'd'], ['r', 'w', 'p']];
      var M = n <= 5 ? [['bec', 'cage', 'aide'], ['cage', 'badge', 'bac']] : n <= 8 ? [['lapin', 'sapin', 'melon'], ['robot', 'rabot', 'radis'], ['soleil', 'sommet', 'pomme']] : [['forêt', 'foret', 'forte'], ['wagon', 'jargon', 'raton'], ['garçon', 'glaçon', 'gazon']]; M = M.map(function (m) { return m.map(T); });
      return D.map(function (d, i) { return { t: 'doigt', c: d[0], rep: d, dit: i ? 'Encore une. Glisse ton doigt, puis choisis la lettre.' : 'Les points sont cachés. Glisse ton doigt : chaque point fait un petit bruit. Quelle lettre est-ce ?', oui: 'Oui, c’est ' + P.nom(d[0]) + ' ! Tu l’as lue avec le doigt.' }; })
        .concat(M.map(function (m, i) { return { t: 'choix', vue: ['m', m[0]], dit: i ? 'Et ce mot ?' : 'Lis ce mot. Une ruse : regarde d’abord la première lettre, puis sa longueur.', rep: m.map(function (x) { return [x, x.length !== m[0].length ? 'Compte les lettres : il n’y en a pas autant.' : 'Presque. Compare lettre par lettre.']; }), oui: '« ' + m[0] + ' », c’est lu !' }; }))
        .concat([{ t: 'choix', dit: 'Comment les bons lecteurs de braille vont-ils plus vite ?', rep: [['Avec les deux index', ''], ['En appuyant très fort', 'Au contraire : le doigt glisse, tout léger.'], ['Avec les pouces', 'Le bout de l’index sent mieux les petits points.']], oui: 'Les deux index se partagent la ligne : pendant que l’un la finit, l’autre part déjà chercher la suivante.' }]);
    },
    histoire: function (n) {
      var q = [
        [1, 'age', 'Louis Braille met au point ses six points. Quel âge a-t-il ?', [['Environ 15 ans', ''], ['Environ 40 ans', 'Bien plus jeune ! Il est encore à l’école.'], ['Environ 70 ans', 'Bien plus jeune ! Il est encore à l’école.']], 'Il est né en 1809 à Coupvray, près de Paris, et ne voit plus depuis qu’il est petit. Son livre paraît en 1829 : il a vingt ans.'],
        [0, 'barbier', 'Il n’est pas parti de rien. De quelle idée ?', [['D’une écriture en points', ''], ['D’un jeu de dominos', 'Cela y ressemble, mais non.'], ['De traces dans la neige', 'Jolie idée, mais non.']], 'Charles Barbier écrivait déjà avec des points, jusqu’à douze par signe. Ses signes notaient des sons, pas des lettres.'],
        [1, 'doigt', 'Douze points, ou six : quel signe tient sous un seul doigt ?', [['Celui de six points', ''], ['Celui de douze points', 'Regarde : il dépasse. Le doigt doit monter et descendre.']], 'Le doigt sent tout d’un coup, et il file. Pour faire mieux, Louis a enlevé.'],
        [0, 'nuit', 'On raconte que Barbier inventa ses points pour des soldats, la nuit. Est-ce vrai ?', [['On n’en est pas sûr', ''], ['Oui, c’est certain', 'On le lit souvent. Mais répété n’est pas prouvé.'], ['Non, personne ne l’a dit', 'Si, beaucoup de livres le racontent encore.']], 'Une historienne a relu ses vieux livres : en 1815, il pensait déjà aux personnes aveugles. Les soldats sont peut-être une légende.'],
        [0, 'livre', 'À l’école, on lisait déjà de grosses lettres en relief. Que permet le braille en plus ?', [['Écrire soi-même', ''], ['Lire des images', 'Non. Pense à ce qu’on fait avec un crayon.'], ['Parler plus vite', 'Non. Pense à ce qu’on fait avec un crayon.']], 'Lire et écrire, prendre des notes, garder un secret. Et le titre de son livre annonce aussi la musique !'],
        [1, 'boite', 'Où trouve-t-on du braille près de chez toi ?', [['Sur les boîtes de médicaments', ''], ['Sur les œufs', 'Sur un œuf, il y a un code imprimé à l’encre : il ne se sent pas.'], ['Sur les feuilles des arbres', 'Leurs bosses sont des nervures : elles n’écrivent rien.']], 'En France, le nom du médicament doit y être en braille. Cherche aussi près des boutons d’ascenseur.'],
        [0, 'mains', 'Et la langue des signes, qu’est-ce que c’est ?', [['Une vraie langue', ''], ['Des gestes au hasard', 'Non : elle a ses mots et sa grammaire.'], ['La même partout', 'Non : elle change d’un pays à l’autre, comme les autres langues.']], 'Elle a sa grammaire, et la loi française la reconnaît depuis 2005. Elle s’apprend avec quelqu’un qui signe : ici, on n’en dessine aucun signe, pour ne pas t’en montrer un faux.']
      ];
      return q.filter(function (x) { return n > 5 || x[0]; }).map(function (x) { return { t: 'choix', vue: ['i', x[1]], dit: x[2], rep: x[3], oui: x[4] }; });
    },
    vrai: function (n) {
      var l = [pose('f', { oeufs: 1, modele: n <= 5 ? 1 : 0, dit: 'Une boîte de six œufs a six creux. Pose des boules pour écrire f.', oui: 'Avec une vraie boîte et des boules de papier, cela marche aussi !' })];
      if (n > 5) l.push(pose('l', { but: P.miroir(P.points('l')), vue: ['m', 'l'], dit: 'Sur du papier épais, on pousse les points par-derrière, puis on retourne la feuille. Pour lire l devant, où pousser derrière ?', aide: 'Quand la feuille se retourne, la gauche passe à droite.', oui: 'Oui ! Derrière, tout est à l’envers. On écrit donc de droite à gauche.', retourne: 1 }));
      return l.concat([{ t: 'vrai', dit: 'À toi, pour de vrai ! Choisis un essai.', oui: 'Bravo ! Raconte ce que ton doigt a senti.', essais: [
        ['La boîte à œufs', 'Ferme les yeux, et lis avec les mains.', ['Prends une boîte de six œufs, vide, et des boules de papier.', 'Quelqu’un écrit une lettre dans les creux.', 'Ferme les yeux. Touche. Quelle lettre est-ce ?']],
        ['Le papier qui parle', 'À faire avec un grand.', ['Pose une feuille épaisse sur une serviette pliée.', 'Avec un crayon peu pointu, pousse les points par-derrière, à l’envers.', 'Retourne la feuille, ferme les yeux, et lis du bout du doigt.']],
        ['La chasse au braille', 'À faire avec un grand.', ['Demande une boîte de médicament vide.', 'Cherche les points du bout du doigt.', 'Lis la première lettre. Est-ce celle du nom imprimé ?']]
      ] }]);
    }
  };
  var L = { CHEMINS: CHEMINS, un: function (id) { return CHEMINS.filter(function (c) { return c.id === id; })[0] || null; }, pas: function (id, n) { return FAIRE[id](n); }, TOUTS_PRETS: ['bravo', 'à ce soir', 'je t’aime'].map(T) };
  if (typeof module === 'object') module.exports = L; else monde.Lecons = L;
})(this);
