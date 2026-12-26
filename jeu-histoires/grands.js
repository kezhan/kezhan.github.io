/* La fabrique d'histoires, la série difficile : six histoires plus longues, où tout n'est pas écrit.
 * Mêmes scènes et même typographie que donnees.js (espaces et apostrophes simples ; la bonne réponse toujours en premier).
 * questions : comprendre et déduire. preuves : la phrase du texte qui le prouve. mots : [mot du texte, sa phrase, sens juste, sens faux, sens faux].
 * pensees : qui peut penser cela ? ordre : quatre moments. liaison : des mots qui disent la cause, l'opposition, la conséquence. resume : le bon, puis deux ratés. */
(function () {
  'use strict';
  var api = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : window.Histoires;
  var Q9 = [
    {
      id: 'marmite', titre: 'L\'affaire de la marmite', c: '#f2867c',
      pages: [
        { t: 'Le jour du grand concours, Mirette pose sa soupe dans la cour du château, puis part chercher une louche. À son retour, la marmite est renversée. Plus une goutte !\n— C\'est Filou ! s\'écrie Titus. Ce lutin fait des farces du matin au soir.', s: { l: 'chateau', a: [['sorciere', 110, 274, 1.4, 'surprise'], ['chevalier', 310, 274, 1.35, 'colere']], o: [['marmite', 212, 278, .9, true]] } },
        { t: 'Filou baisse la tête. Il jure qu\'il cueillait des fraises, mais personne ne l\'écoute. Seule Mirette remarque ses doigts : ils sont tout rouges. Elle ne dit rien et s\'accroupit près de la marmite.', s: { l: 'chateau', a: [['lutin', 110, 274, 1.35, 'triste'], ['sorciere', 300, 274, 1.4, 'neutre']], o: [['fraises', 205, 278, .7, true]] } },
        { t: 'Sur le sol, de minuscules traces mouillées partent de côté, vers le bassin. Elles ne vont ni en avant, ni en arrière : de côté. Mirette les suit à pas de loup. Au bout, quelqu\'un dort, le ventre rond, une carotte dans la pince.', s: { l: 'riviere', a: [['sorciere', 110, 254, 1.3, 'surprise'], ['crabe', 300, 270, 1, 'dodo']], o: [['zzz', 345, 190, .5, true]] } },
        { t: 'Titus devient plus rouge que son plumet. Il s\'approche de Filou, retire son casque et lui tend la main.\n— J\'ai parlé trop vite, murmure-t-il.\nFilou réfléchit, puis lui offre la plus grosse de ses fraises.', s: { l: 'chateau', a: [['chevalier', 115, 274, 1.35, 'triste'], ['lutin', 300, 274, 1.3, 'joie']], o: [['fraises', 208, 278, .6, true]] } }
      ],
      questions: [
        { type: 'devine', q: 'Qui a vidé la marmite ?', r: ['Un crabe', 'Le lutin Filou', 'Le chevalier Titus'] },
        { type: 'pourquoi', q: 'Pourquoi les doigts de Filou sont-ils rouges ?', r: ['Il a vraiment cueilli des fraises', 'Il s\'est brûlé avec la soupe', 'Il a froid'] },
        { type: 'pourquoi', q: 'Pourquoi Titus accuse-t-il Filou ?', r: ['Parce que Filou fait souvent des farces', 'Parce qu\'il l\'a vu renverser la soupe', 'Parce que Mirette le lui a dit'] },
        { type: 'devine', q: 'Que montre la fraise offerte à la fin ?', r: ['Filou pardonne à Titus', 'Filou se moque de Titus', 'Filou avoue sa farce'] }
      ],
      preuves: [
        { q: 'Quelle phrase aide à deviner le coupable ?', r: ['Sur le sol, de minuscules traces mouillées partent de côté, vers le bassin.', 'Plus une goutte !', 'Titus devient plus rouge que son plumet.'] },
        { q: 'Quelle phrase montre que Titus a honte ?', r: ['Titus devient plus rouge que son plumet.', 'Ce lutin fait des farces du matin au soir.', 'Elle ne dit rien et s\'accroupit près de la marmite.'] }
      ],
      mots: [['à pas de loup', 'Mirette les suit à pas de loup.', 'Sans faire de bruit', 'En courant très vite', 'En hurlant'], ['jure', 'Il jure qu\'il cueillait des fraises.', 'Promet que c\'est vrai', 'Dit un gros mot', 'Fait semblant de croire']],
      pensees: [{ t: 'Je dis la vérité, et personne ne me croit.', bon: 'lutin', autres: ['chevalier', 'crabe'] }, { t: 'Avant d\'accuser, je préfère regarder les traces.', bon: 'sorciere', autres: ['chevalier', 'lutin'] }],
      ordre: ['Mirette part chercher une louche.', 'Titus accuse Filou devant tout le monde.', 'Des traces mènent à un dormeur bien rond.', 'Titus reconnaît son erreur.'],
      liaison: 'Titus accuse Filou {sans|avec|pour} aucune preuve. {Pourtant|Donc|Grâce à cela}, le lutin est innocent. Mirette observe les traces ; {ainsi|cependant|sinon}, elle découvre le vrai gourmand.',
      resume: ['On accuse Filou à tort ; en observant les traces, Mirette trouve le vrai coupable.', 'Mirette gagne le grand concours de soupes grâce aux fraises de Filou.', 'Filou renverse la marmite, puis il demande pardon à Titus.']
    },
    {
      id: 'lettre', titre: 'La lettre la plus lente du monde', c: '#4fb6e8',
      pages: [
        { t: 'En rangeant le grenier, Barnabé le robot trouve un vieux carnet. Dame Plume y a écrit, il y a très longtemps : « Mon ami a promis de m\'apporter sa réponse lui-même. Je l\'attends. » La chouette soupire : elle a fini par croire qu\'il l\'avait oubliée.', s: { l: 'chambre', a: [['robot', 120, 274, 1.4, 'surprise'], ['chouette', 300, 274, 1.1, 'triste']], o: [['lettre', 212, 266, .6, true]] } },
        { t: 'Barnabé, lui, ne croit que les calculs. Il cherche l\'adresse de l\'ami : le potager, tout au bout de la vallée. « Trente kilomètres », note-t-il. Puis il lit la signature au bas de la page, et ses yeux clignotent. Il reprend son calcul à zéro.', s: { l: 'maison', a: [['robot', 180, 274, 1.55, 'surprise']], o: [['carte', 310, 262, .9, true]] } },
        { t: '— Dame Plume, annonce-t-il, vous devriez mettre deux assiettes.\n— Pour qui donc ?\n— D\'après mes calculs, votre ami n\'est pas en retard. Il a marché chaque jour, sans jamais s\'arrêter. Il sera là pour le dessert.', s: { l: 'maison', a: [['robot', 110, 274, 1.4, 'joie'], ['chouette', 300, 274, 1.15, 'surprise']], o: [['gateau', 208, 272, .8, true]] } },
        { t: 'À quatre heures, on entend un tout petit bruit contre la porte. Sur le seuil, il y a un ruban d\'argent qui brille jusqu\'à l\'horizon. Une voix essoufflée s\'élève.\n— J\'ai fait aussi vite que j\'ai pu. La réponse est oui !', s: { l: 'jardin', a: [['escargot', 120, 274, 1.3, 'joie'], ['chouette', 300, 274, 1.2, 'joie']], o: [['coeur', 210, 140, .5, true]] } }
      ],
      questions: [
        { type: 'devine', q: 'Qui est l\'ami de Dame Plume ?', r: ['Un escargot', 'Un robot', 'Un facteur très distrait'] },
        { type: 'pourquoi', q: 'Pourquoi Barnabé refait-il son calcul ?', r: ['La signature lui apprend que l\'ami est très lent', 'Il s\'est trompé dans l\'adresse', 'Dame Plume le lui demande'] },
        { type: 'quoi', q: 'Que croyait Dame Plume avant ce jour ?', r: ['Que son ami l\'avait oubliée', 'Que son ami était en route', 'Que la lettre était fausse'] },
        { type: 'devine', q: 'Qu\'est-ce que le ruban d\'argent ?', r: ['La trace laissée par un escargot', 'Un ruban de cadeau', 'Une rivière gelée'] }
      ],
      preuves: [
        { q: 'Quelle phrase explique le long retard ?', r: ['Il a marché chaque jour, sans jamais s\'arrêter.', 'Barnabé, lui, ne croit que les calculs.', 'Il reprend son calcul à zéro.'] },
        { q: 'Quelle phrase montre que Dame Plume n\'espérait plus ?', r: ['La chouette soupire : elle a fini par croire qu\'il l\'avait oubliée.', 'Je l\'attends.', 'Pour qui donc ?'] }
      ],
      mots: [['essoufflée', 'Une voix essoufflée s\'élève.', 'Qui manque de souffle', 'Qui souffle des bougies', 'Qui est en colère'], ['seuil', 'Sur le seuil, il y a un ruban d\'argent.', 'L\'entrée, au pied de la porte', 'Le haut du toit', 'Le fond du jardin']],
      pensees: [{ t: 'Un nombre bien calculé vaut mieux qu\'un soupir.', bon: 'robot', autres: ['chouette', 'escargot'] }, { t: 'J\'ai tenu ma promesse, à ma vitesse.', bon: 'escargot', autres: ['robot', 'chouette'] }],
      ordre: ['Barnabé trouve un vieux carnet.', 'Il lit la signature et refait son calcul.', 'Il conseille de mettre deux assiettes.', 'Quelqu\'un frappe tout doucement à la porte.'],
      liaison: 'Dame Plume attend {depuis|avant|dans} longtemps. Elle croit son ami perdu ; {en réalité|par conséquent|par exemple}, il est en chemin. Il arrive très tard, {car|mais|donc} il marche très lentement.',
      resume: ['Un ami très lent tient enfin une vieille promesse faite à Dame Plume.', 'Barnabé porte une lettre à l\'autre bout de la vallée.', 'Dame Plume se fâche avec un ami qui ne lui répond jamais.']
    },
    {
      id: 'ile', titre: 'L\'île qui rapetisse', c: '#6fbb52',
      pages: [
        { t: 'Olga la pirate plante son drapeau sur une île toute neuve. Elle compte vingt grands pas d\'une rive à l\'autre, enterre son coffre au bord de l\'eau et s\'endort. À midi, elle recompte : douze pas !\n— On m\'a volé un morceau d\'île ! hurle-t-elle.', s: { l: 'ile', a: [['pirate', 150, 274, 1.45, 'colere']], o: [['coffre', 300, 278, .85, true]] } },
        { t: 'Pince-Mi le crabe ne lève même pas un œil.\n— Personne n\'a rien volé, dit-il. Attends donc six heures.\nMais Olga ne sait pas attendre. Elle entasse des cailloux, gronde les vagues, et mord même son chapeau.', s: { l: 'ile', a: [['pirate', 130, 274, 1.4, 'colere'], ['crabe', 310, 284, 1, 'neutre']], o: [['cailloux', 220, 280, .8, true]] } },
        { t: 'L\'eau grimpe encore. Du coffre, on ne voit plus que le couvercle, et bientôt plus rien. Olga s\'assoit sur le dernier rocher, les bottes trempées.\n— Mon trésor… Je ne le reverrai jamais.', s: { l: 'ile', c: 'soir', a: [['pirate', 200, 262, 1.4, 'triste']], o: [['rocher', 200, 282, 1.3]] } },
        { t: 'Le soir, l\'eau recule sans se presser. L\'île mesure de nouveau vingt pas, et le coffre brille sous la lune, couvert d\'algues.\n— La mer respire, explique Pince-Mi. Deux fois par jour, elle monte, et deux fois, elle redescend.\nOlga note dans son carnet : « Demander aux crabes AVANT de crier. »', s: { l: 'ile', c: 'nuit', a: [['pirate', 115, 274, 1.35, 'joie'], ['crabe', 320, 284, 1, 'joie']], o: [['coffre', 220, 278, .9, true]] } }
      ],
      questions: [
        { type: 'devine', q: 'Pourquoi l\'île devient-elle plus petite ?', r: ['La mer monte et la recouvre en partie', 'Quelqu\'un en a volé un morceau', 'Olga fait des pas plus grands'] },
        { type: 'pourquoi', q: 'Pourquoi Pince-Mi reste-t-il calme ?', r: ['Il connaît bien la mer', 'Il se moque du trésor', 'Il dort profondément'] },
        { type: 'quoi', q: 'Quelle erreur fait Olga avec son coffre ?', r: ['Elle l\'enterre au bord de l\'eau', 'Elle le laisse grand ouvert', 'Elle le confie au crabe'] },
        { type: 'devine', q: 'Qu\'est-ce qu\'Olga a appris ?', r: ['À demander avant de se fâcher', 'À nager avec un coffre', 'À ne plus jamais parler aux crabes'] }
      ],
      preuves: [
        { q: 'Quelle phrase explique ce qui s\'est passé ?', r: ['Deux fois par jour, elle monte, et deux fois, elle redescend.', 'Elle entasse des cailloux, gronde les vagues, et mord même son chapeau.', 'On m\'a volé un morceau d\'île !'] },
        { q: 'Quelle phrase montre qu\'Olga perd espoir ?', r: ['Je ne le reverrai jamais.', 'Attends donc six heures.', 'Personne n\'a rien volé, dit-il.'] }
      ],
      mots: [['entasse', 'Elle entasse des cailloux.', 'Met en tas', 'Jette au loin', 'Compte un par un'], ['respire', 'La mer respire, explique Pince-Mi.', 'Monte et descend, comme une poitrine', 'Avale de l\'air avec un nez', 'S\'endort']],
      pensees: [{ t: 'Inutile de s\'agiter : la mer redescendra.', bon: 'crabe', autres: ['pirate', 'dragon'] }, { t: 'Il y a sûrement un voleur là-dessous !', bon: 'pirate', autres: ['crabe', 'chouette'] }],
      ordre: ['Olga compte vingt pas et enterre son coffre.', 'Elle ne compte plus que douze pas et crie au vol.', 'L\'eau recouvre le coffre.', 'La mer recule et rend le trésor.'],
      liaison: 'Olga crie au voleur {au lieu de|afin de|grâce à} réfléchir. Le crabe lui dit d\'attendre ; {malgré cela|c\'est pourquoi|ensuite}, elle s\'énerve. {Lorsque|Parce que|Avant que} la mer redescend, le coffre réapparaît.',
      resume: ['Olga croit qu\'on lui vole son île, mais c\'est la marée qui monte puis redescend.', 'Un crabe vole le trésor d\'Olga et le cache sous un rocher.', 'Olga construit un mur de cailloux qui arrête la mer.']
    },
    {
      id: 'course', titre: 'La victoire de trop', c: '#f2a23a',
      pages: [
        { t: 'Chaque printemps, Pimpon le dragon et Zélie la souris font la course jusqu\'au grand sapin. Chaque printemps, Pimpon gagne. Cette année, il se penche, ralentit, s\'arrête même pour refaire un lacet. Zélie arrive la première. Elle saute de joie jusqu\'au soir.', s: { l: 'foret', a: [['dragon', 90, 274, 1.35, 'neutre'], ['souris', 260, 274, 1.05, 'joie']], o: [['sapin', 345, 268, 2]] } },
        { t: 'Le lendemain, en lui apportant un gâteau, Zélie s\'arrête net. Elle regarde les pieds de son ami. De grosses pattes vertes, des griffes… et pas la moindre chaussure.\n— Quel lacet ? demande-t-elle d\'une voix glacée.', s: { l: 'jardin', a: [['dragon', 290, 274, 1.45, 'surprise'], ['souris', 110, 274, 1.05, 'colere']], o: [['gateau', 190, 280, .7, true]] } },
        { t: '— Je voulais te faire plaisir, bredouille Pimpon.\n— Tu m\'as fait croire que j\'avais réussi ! Un cadeau qui ment n\'est pas un cadeau.\nLe dragon regarde ses pattes. Il n\'avait pas pensé à cela.', s: { l: 'jardin', a: [['dragon', 290, 274, 1.45, 'triste'], ['souris', 120, 274, 1.05, 'triste']], o: [['quoi', 205, 130, .5, true]] } },
        { t: 'Zélie réfléchit toute la nuit, puis change la règle : la course passera par le tunnel aux racines. Pimpon s\'y coince les ailes et souffle de vraies gouttes de sueur. Il perd de trois moustaches. Cette fois, ils sautent de joie tous les deux.', s: { l: 'foret', a: [['dragon', 110, 274, 1.3, 'joie'], ['souris', 270, 274, 1.05, 'joie']], o: [['arbre', 350, 266, 2], ['coeur', 190, 130, .45, true]] } }
      ],
      questions: [
        { type: 'devine', q: 'Pourquoi Zélie gagne-t-elle la première course ?', r: ['Pimpon l\'a laissée gagner', 'Elle s\'est beaucoup entraînée', 'Pimpon s\'est blessé au pied'] },
        { type: 'quoi', q: 'Comment Zélie découvre-t-elle la vérité ?', r: ['Pimpon ne porte pas de chaussures', 'Un ami lui raconte tout', 'Elle lit une lettre'] },
        { type: 'pourquoi', q: 'Pourquoi Zélie est-elle fâchée ?', r: ['Sa victoire était un mensonge', 'Le gâteau est raté', 'Pimpon a gagné trop souvent'] },
        { type: 'devine', q: 'Pourquoi Pimpon est-il joyeux d\'avoir perdu ?', r: ['Zélie a vraiment gagné, sans tricherie', 'Il déteste les courses', 'Il a reçu un prix'] }
      ],
      preuves: [
        { q: 'Quelle phrase prouve que le lacet était une excuse ?', r: ['De grosses pattes vertes, des griffes… et pas la moindre chaussure.', 'Elle saute de joie jusqu\'au soir.', 'Il perd de trois moustaches.'] },
        { q: 'Quelle phrase montre que Pimpon fait un vrai effort ?', r: ['Pimpon s\'y coince les ailes et souffle de vraies gouttes de sueur.', 'Le dragon regarde ses pattes.', 'Je voulais te faire plaisir, bredouille Pimpon.'] }
      ],
      mots: [['bredouille', 'Je voulais te faire plaisir, bredouille Pimpon.', 'Parle en cherchant ses mots', 'Crie de toutes ses forces', 'Chante doucement'], ['une voix glacée', 'Elle demande cela d\'une voix glacée.', 'Une voix froide, sans gentillesse', 'Une voix enrhumée', 'Une voix qui a faim']],
      pensees: [{ t: 'Je préfère perdre pour de vrai que gagner pour de faux.', bon: 'souris', autres: ['dragon', 'ours'] }, { t: 'Je croyais bien faire, et je lui ai fait de la peine.', bon: 'dragon', autres: ['souris', 'robot'] }],
      ordre: ['Pimpon s\'arrête pour refaire un lacet.', 'Zélie regarde les pieds de son ami.', 'Elle choisit un nouveau chemin de course.', 'Pimpon perd, et ils sont heureux tous les deux.'],
      liaison: 'Pimpon ralentit {pour|sans|malgré} faire plaisir à Zélie. {Cependant|Ainsi|De plus}, une fausse victoire rend triste. Zélie change le parcours, {si bien que|bien que|à moins que} la course devient juste.',
      resume: ['Pimpon laisse gagner Zélie, qui préfère une course juste à une victoire offerte.', 'Pimpon perd la course parce que son lacet est défait, et Zélie le console.', 'Zélie triche en passant par un tunnel secret, et Pimpon se met en colère.']
    },
    {
      id: 'nuit', titre: 'Le village qui avait perdu ses étoiles', c: '#9b7bd6',
      pages: [
        { t: 'Depuis que le village a posé cent lampes neuves, on y voit la nuit comme en plein jour. Tout le monde est ravi. Tout le monde, sauf Dame Plume, qui se cogne aux branches, et Nouka la renarde, qui cherche en vain la Grande Ourse.', s: { l: 'toit', c: 'soir', a: [['chouette', 110, 266, 1.2, 'triste'], ['renarde', 290, 266, 1.3, 'triste']], o: [['lampe', 200, 262, .8, true]] } },
        { t: '— Les étoiles sont parties ! dit Nouka.\n— On ne perd pas des étoiles comme on perd une clé, répond la chouette. Grimpons.\nElles marchent longtemps, jusqu\'au sommet de la montagne. Plus elles montent, plus le ciel se remplit.', s: { l: 'montagne', c: 'nuit', a: [['renarde', 120, 274, 1.35, 'surprise'], ['chouette', 290, 274, 1.1, 'neutre']], o: [['etoile', 205, 80, .5, true]] } },
        { t: 'Là-haut, des milliers d\'étoiles scintillent. Tout en bas, le village forme une grosse tache orange qui mange le bord du ciel. Nouka regarde l\'une, puis l\'autre. Elle dévale la pente sans même dire au revoir.', s: { l: 'montagne', c: 'nuit', a: [['renarde', 200, 274, 1.45, 'joie']], o: [['filante', 110, 90, .7, true], ['etoile', 300, 70, .5, true]] } },
        { t: 'Le lendemain, elle ne fait pas de discours. Elle demande juste une chose : une heure, une seule, sans lampes. On accepte en ronchonnant. À neuf heures, le noir tombe… et cent bouches s\'ouvrent en même temps. Depuis, chaque soir, le village s\'éteint à neuf heures.', s: { l: 'toit', c: 'nuit', a: [['ours', 90, 266, 1.2, 'surprise'], ['renarde', 205, 266, 1.25, 'joie'], ['chouette', 320, 266, 1.1, 'joie']], o: [['filante', 150, 80, .7, true]] } }
      ],
      questions: [
        { type: 'pourquoi', q: 'Pourquoi ne voit-on plus les étoiles au village ?', r: ['Les lampes éclairent trop le ciel', 'Les étoiles se sont éloignées', 'Il y a toujours des nuages'] },
        { type: 'quoi', q: 'Que comprend Nouka au sommet ?', r: ['La lumière vient du village', 'La montagne est trop haute', 'Le soleil va se lever'] },
        { type: 'devine', q: 'Pourquoi cent bouches s\'ouvrent-elles ?', r: ['Tout le monde s\'émerveille devant le ciel', 'Tout le monde a sommeil', 'Tout le monde crie de colère'] },
        { type: 'devine', q: 'Pourquoi Nouka ne fait-elle pas de discours ?', r: ['Voir le ciel convaincra mieux que des mots', 'Elle a perdu sa voix', 'Elle a peur de Dame Plume'] }
      ],
      preuves: [
        { q: 'Quelle phrase montre où est le vrai problème ?', r: ['Tout en bas, le village forme une grosse tache orange qui mange le bord du ciel.', 'Elles marchent longtemps, jusqu\'au sommet de la montagne.', 'Elle demande juste une chose : une heure, une seule, sans lampes.'] },
        { q: 'Quelle phrase montre que les habitants ont changé d\'avis ?', r: ['Depuis, chaque soir, le village s\'éteint à neuf heures.', 'On accepte en ronchonnant.', 'Tout le monde est ravi.'] }
      ],
      mots: [['en vain', 'Nouka cherche en vain la Grande Ourse.', 'Sans réussir', 'Avec un grand plaisir', 'Dans une bouteille'], ['dévale', 'Elle dévale la pente.', 'Descend très vite', 'Remonte lentement', 'Regarde de loin']],
      pensees: [{ t: 'Moi, j\'y voyais mieux quand il faisait noir.', bon: 'chouette', autres: ['ours', 'renarde'] }, { t: 'Inutile d\'expliquer : je vais leur montrer.', bon: 'renarde', autres: ['ours', 'chouette'] }],
      ordre: ['Le village pose cent lampes neuves.', 'Deux amies montent au sommet de la montagne.', 'Nouka demande une heure sans lampes.', 'Le village s\'éteint chaque soir à neuf heures.'],
      liaison: 'Les lampes éclairent bien ; {en revanche|par exemple|en effet}, elles cachent les étoiles. Nouka ne discute pas, {mais|car|ni} elle montre le ciel. Les habitants sont {tellement|peu|jamais} émerveillés qu\'ils éteignent chaque soir.',
      resume: ['Nouka comprend que les lampes cachent les étoiles et le montre à tout le village.', 'Dame Plume rapporte des étoiles au village, une par une.', 'Le village pose encore plus de lampes pour retrouver les étoiles.']
    },
    {
      id: 'carte', titre: 'Le trésor de grand-père', c: '#e8504a',
      pages: [
        { t: 'Dans la vieille veste de son grand-père, Gaston l\'ours trouve une carte, pliée en huit. Une croix rouge y est tracée, au bout du jardin. Au dos, une phrase : « Pour Gaston, quand il saura attendre. Creuser ne sert à rien. »', s: { l: 'maison', a: [['ours', 170, 274, 1.5, 'surprise']], o: [['carte', 300, 262, 1, true]] } },
        { t: 'Gaston lit la première phrase, saute la seconde et court chercher sa pelle. Il creuse le lundi. Il creuse le mardi. Le mercredi, le jardin ressemble à un gruyère. Pas une pièce, pas un bijou. Seulement des racines, partout, épaisses comme son bras.', s: { l: 'jardin', a: [['ours', 130, 274, 1.45, 'colere']], o: [['trou', 270, 282, 1.1], ['pelle', 340, 270, .9]] } },
        { t: 'Épuisé, il s\'allonge à l\'ombre, le dos contre un tronc. Ploc ! Quelque chose de rond et de rouge rebondit sur son nez. Il croque dedans. Alors il relit la carte, lentement cette fois, jusqu\'au dernier mot. Puis il regarde au-dessus de lui.', s: { l: 'jardin', a: [['ours', 170, 276, 1.4, 'surprise']], o: [['arbre', 280, 266, 2.5]] } },
        { t: 'Sur l\'écorce, une date est gravée : celle de sa naissance. Gaston rebouche tous les trous avec beaucoup de soin, surtout autour des racines. Il garde un pépin dans sa poche. Un jour, lui aussi dessinera une carte.', s: { l: 'jardin', c: 'soir', a: [['ours', 130, 274, 1.45, 'joie']], o: [['arbre', 310, 266, 2.4], ['coeur', 215, 130, .5, true]] } }
      ],
      questions: [
        { type: 'devine', q: 'Quel est le trésor de grand-père ?', r: ['Un pommier planté pour Gaston', 'Un coffre rempli de pièces', 'Une vieille veste'] },
        { type: 'pourquoi', q: 'Pourquoi Gaston creuse-t-il pour rien ?', r: ['Il n\'a pas lu toute la phrase', 'La carte est fausse', 'Quelqu\'un a déjà pris le trésor'] },
        { type: 'quand', q: 'Quand l\'arbre a-t-il été planté ?', r: ['À la naissance de Gaston', 'Le mercredi', 'L\'année dernière'] },
        { type: 'devine', q: 'Pourquoi Gaston garde-t-il un pépin ?', r: ['Pour planter un arbre à son tour', 'Pour le manger plus tard', 'Pour reboucher un trou'] }
      ],
      preuves: [
        { q: 'Quelle phrase prouve que l\'arbre a été planté pour lui ?', r: ['Sur l\'écorce, une date est gravée : celle de sa naissance.', 'Il creuse le lundi.', 'Pas une pièce, pas un bijou.'] },
        { q: 'Quelle phrase montre que Gaston a changé de façon de lire ?', r: ['Alors il relit la carte, lentement cette fois, jusqu\'au dernier mot.', 'Gaston lit la première phrase, saute la seconde et court chercher sa pelle.', 'Puis il regarde au-dessus de lui.'] }
      ],
      mots: [['ressemble à un gruyère', 'Le jardin ressemble à un gruyère.', 'Est plein de trous', 'Sent le fromage', 'Est tout jaune'], ['épuisé', 'Épuisé, il s\'allonge à l\'ombre.', 'Très fatigué', 'Très content', 'Tombé dans un puits']],
      pensees: [{ t: 'J\'aurais dû lire jusqu\'au bout.', bon: 'ours', autres: ['chevalier', 'souris'] }],
      ordre: ['Gaston trouve une carte dans une veste.', 'Il fait des trous dans tout le jardin.', 'Un fruit lui tombe sur le nez.', 'Il rebouche les trous avec soin.'],
      liaison: 'Gaston creuse trois jours {alors que|afin que|pour que} la carte le lui déconseille. {À force de|Avant de|Faute de} creuser, il est épuisé. Il trouve le trésor {seulement quand|bien avant que|sans que} il lève les yeux.',
      resume: ['Trop pressé, Gaston creuse partout, puis comprend que le trésor est l\'arbre planté pour lui.', 'Gaston trouve un coffre de pièces d\'or sous un pommier.', 'Grand-père se trompe en dessinant sa carte, et Gaston la corrige.']
    }
  ];
  api.LIVRES['9'] = Q9;
  if (typeof module !== 'undefined' && module.exports) module.exports = api;
})();
