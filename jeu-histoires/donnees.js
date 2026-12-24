/* La fabrique d'histoires : les histoires, les questions et les cartes de l'atelier.
 * Une scène = { l: lieu, c: ciel, o: [[objet, x, y, taille, devant, miroir]], a: [[personnage, x, y, taille, humeur, miroir, option]] }.
 * Dans les questions à choix, la bonne réponse est toujours écrite en premier : le jeu mélange.
 * Les textes sont tapés avec des espaces et des apostrophes simples ; le jeu pose les espaces insécables et les apostrophes courbes. */
(function () {
  'use strict';

  /* ---------- Les personnages ---------- */
  var PERSOS = {
    ours: { nom: 'Gaston', long: 'Gaston l\'ours', g: 'm' },
    souris: { nom: 'Zélie', long: 'Zélie la souris', g: 'f' },
    dragon: { nom: 'Pimpon', long: 'Pimpon le dragon', g: 'm' },
    chevalier: { nom: 'Titus', long: 'Titus le chevalier', g: 'm' },
    sorciere: { nom: 'Mirette', long: 'Mirette la sorcière', g: 'f' },
    chouette: { nom: 'Dame Plume', long: 'Dame Plume la chouette', g: 'f' },
    escargot: { nom: 'Léon', long: 'Léon l\'escargot', g: 'm' },
    renarde: { nom: 'Nouka', long: 'Nouka la renarde', g: 'f' },
    robot: { nom: 'Barnabé', long: 'Barnabé le robot', g: 'm' },
    pirate: { nom: 'Olga', long: 'Olga la pirate', g: 'f' },
    crabe: { nom: 'Pince-Mi', long: 'Pince-Mi le crabe', g: 'm' },
    lutin: { nom: 'Filou', long: 'Filou le lutin', g: 'm' }
  };
  // Les humeurs : le mot sous le visage, et la phrase dite quand on a trouvé (masculin, féminin)
  var HUMEURS = {
    joie: { mot: ['content', 'contente'], phrase: ['est content', 'est contente'] },
    triste: { mot: ['triste', 'triste'], phrase: ['est triste', 'est triste'] },
    peur: { mot: ['inquiet', 'inquiète'], phrase: ['a peur', 'a peur'] },
    colere: { mot: ['fâché', 'fâchée'], phrase: ['est fâché', 'est fâchée'] },
    surprise: { mot: ['étonné', 'étonnée'], phrase: ['est étonné', 'est étonnée'] },
    dodo: { mot: ['endormi', 'endormie'], phrase: ['dort', 'dort'] }
  };

  /* ---------- 4 ans : six histoires à écouter ---------- */
  var LIT = ['lit', 215, 286, 2.4, true];
  var Q4 = [
    {
      id: 'gateau', titre: 'Le gâteau de Gaston', c: '#f2867c',
      pages: [
        { t: 'Gaston l\'ours a préparé un gros gâteau. Miam, ça sent bon !', s: { l: 'maison', a: [['ours', 135, 274, 1.5, 'joie']], o: [['gateau', 290, 266, 1.15]] } },
        { t: 'Gaston sort chercher une cuillère. Pendant ce temps, Zélie la souris grignote un petit bout… puis un autre… puis encore un autre !', s: { l: 'maison', a: [['souris', 150, 272, 1.1, 'joie']], o: [['demiGateau', 290, 266, 1.15]] } },
        { t: 'Gaston revient. Oh ! Il ne reste qu\'une miette. Gaston est fâché. « Pardon », dit Zélie. Alors ils font un nouveau gâteau, tous les deux.', s: { l: 'maison', a: [['ours', 110, 274, 1.5, 'colere'], ['souris', 335, 272, 1, 'triste']], o: [['miette', 228, 266, 1]] } }
      ],
      suite: { q: 'Zélie grignote, grignote… À ton avis, que va trouver Gaston en revenant ?', faux: { l: 'maison', a: [['ours', 90, 274, 1.3, 'joie']], o: [['gateau', 265, 272, 2.3]] } },
      qui: { q: 'Qui a mangé le gâteau ?', bon: 'souris', autres: ['ours', 'chouette'] },
      emotion: { page: 2, qui: 'ours', q: 'Comment est Gaston quand il voit l\'assiette vide ?', bon: 'colere', autres: ['joie', 'dodo'] },
      intrus: { l: 'lune', a: [['robot', 140, 266, 1.4, 'joie']], o: [['fusee', 290, 262, 1.5]] }
    },
    {
      id: 'chapeau', titre: 'Le chapeau de Mirette', c: '#9b7bd6',
      pages: [
        { t: 'Mirette la petite sorcière se promène avec son beau chapeau pointu.', s: { l: 'jardin', a: [['sorciere', 180, 274, 1.6, 'joie']] } },
        { t: 'Wouch ! Le vent emporte le chapeau, tout en haut d\'un arbre. Mirette est très triste.', s: { l: 'jardin', a: [['sorciere', 120, 274, 1.5, 'triste', false, { sans: true }]], o: [['arbre', 300, 266, 2.3], ['chapeau', 300, 66, .62], ['vent', 150, 112, .9]] } },
        { t: 'Dame Plume la chouette attrape le chapeau et le rapporte. « Merci, Dame Plume ! » dit Mirette.', s: { l: 'jardin', a: [['sorciere', 120, 274, 1.5, 'joie'], ['chouette', 240, 274, 1.05, 'joie']], o: [['arbre', 330, 266, 2.3]] } }
      ],
      suite: { q: 'Le chapeau est coincé tout là-haut. À ton avis, que va-t-il se passer ?', faux: { l: 'lune', o: [['chapeau', 200, 262, 1.4]] } },
      qui: { q: 'Qui a rapporté le chapeau ?', bon: 'chouette', autres: ['sorciere', 'dragon'] },
      emotion: { page: 1, qui: 'sorciere', opt: { sans: true }, q: 'Comment est Mirette quand son chapeau s\'envole ?', bon: 'triste', autres: ['joie', 'colere'] },
      intrus: { l: 'bateau', a: [['pirate', 150, 274, 1.5, 'joie']], o: [['coffre', 300, 272, 1]] }
    },
    {
      id: 'hoquet', titre: 'Le hoquet de Pimpon', c: '#6fbb52',
      pages: [
        { t: 'Pimpon le petit dragon a le hoquet. Hic ! À chaque hoquet, une flamme sort de sa bouche.', s: { l: 'chateau', a: [['dragon', 140, 274, 1.5, 'surprise']], o: [['flamme', 204, 226, .7, true]] } },
        { t: 'Hic ! Oh non ! La flamme chatouille les fesses de Titus le chevalier. Titus est très étonné : il saute en l\'air !', s: { l: 'chateau', a: [['dragon', 100, 274, 1.4, 'surprise'], ['chevalier', 300, 214, 1.3, 'surprise']], o: [['flamme', 190, 226, .9, true]] } },
        { t: 'Titus donne à Pimpon un grand verre d\'eau. Glou, glou, glou… Le hoquet est parti ! « Merci, Titus ! »', s: { l: 'chateau', a: [['dragon', 120, 274, 1.5, 'joie'], ['chevalier', 300, 274, 1.4, 'joie']], o: [['verre', 210, 268, .6, true]] } }
      ],
      suite: { q: 'Pauvre Pimpon ! À ton avis, que va faire Titus pour l\'aider ?', faux: { l: 'chambre', c: 'nuit', a: [['chevalier', 180, 262, 1.25, 'dodo']], o: [LIT, ['zzz', 290, 150, .7, true]] } },
      qui: { q: 'Qui a le hoquet ?', bon: 'dragon', autres: ['chevalier', 'ours'] },
      emotion: { page: 1, qui: 'chevalier', q: 'Comment est Titus quand la flamme le chatouille ?', bon: 'surprise', autres: ['dodo', 'triste'] },
      intrus: { l: 'riviere', a: [['renarde', 120, 252, 1.4, 'joie']], o: [['nappe', 280, 256, 1.2]] }
    },
    {
      id: 'retard', titre: 'Léon est en retard', c: '#f2a23a',
      pages: [
        { t: 'C\'est l\'anniversaire de Zélie la souris. Léon l\'escargot part de bon matin, un cadeau sur le dos.', s: { l: 'jardin', a: [['escargot', 190, 274, 1.5, 'joie', true]], o: [['cadeau', 175, 172, .5, true]] } },
        { t: 'Léon avance tout doucement. Le soleil se couche déjà ! Léon a peur d\'arriver trop tard.', s: { l: 'jardin', c: 'soir', a: [['escargot', 150, 274, 1.5, 'peur', true]], o: [['cadeau', 135, 172, .5, true]] } },
        { t: 'Nouka la renarde passe par là. « Grimpe sur ma tête, Léon ! » Et hop, ils filent comme le vent.', s: { l: 'jardin', c: 'soir', a: [['renarde', 210, 276, 1.5, 'joie'], ['escargot', 212, 152, .62, 'joie', true, { vol: true }]], o: [['cadeau', 206, 108, .22, true], ['vent', 70, 190, .8]] } },
        { t: 'Léon arrive juste à temps pour le gâteau. Zélie ouvre son cadeau : une jolie fleur !', s: { l: 'maison', c: 'soir', a: [['souris', 110, 272, 1.15, 'joie'], ['escargot', 320, 274, 1.1, 'joie']], o: [['gateau', 215, 266, .95], ['fleur', 40, 270, .7, true]] } }
      ],
      suite: { q: 'Nouka court très vite. À ton avis, comment l\'histoire va-t-elle finir ?', faux: { l: 'jardin', c: 'nuit', a: [['escargot', 190, 274, 1.5, 'dodo', true]], o: [['zzz', 120, 170, .7, true]] } },
      qui: { q: 'Qui a porté Léon ?', bon: 'renarde', autres: ['souris', 'ours'] },
      emotion: { page: 1, qui: 'escargot', q: 'Comment est Léon quand le soleil se couche ?', bon: 'peur', autres: ['joie', 'colere'] },
      intrus: { l: 'grotte', a: [['dragon', 130, 274, 1.5, 'joie']], o: [['marmite', 250, 270, 1]] }
    },
    {
      id: 'bruit', titre: 'Le bruit de la nuit', c: '#5b6fb0',
      pages: [
        { t: 'C\'est la nuit. Barnabé le robot est dans son lit, mais il n\'arrive pas à dormir.', s: { l: 'chambre', c: 'nuit', a: [['robot', 180, 262, 1.25, 'triste']], o: [LIT] } },
        { t: 'Crac, crac ! Quel est ce bruit ? Barnabé a peur. Il se lève tout doucement.', s: { l: 'chambre', c: 'nuit', a: [['robot', 150, 274, 1.5, 'peur']], o: [['quoi', 300, 180, .9, true]] } },
        { t: 'Barnabé allume sa lampe. Ce n\'est que Zélie la souris, qui croque une biscotte ! Barnabé éclate de rire. Alors Zélie lui chante une berceuse.', s: { l: 'chambre', c: 'nuit', a: [['robot', 105, 274, 1.45, 'joie'], ['souris', 310, 274, 1.05, 'joie']], o: [['lampe', 205, 270, .8], ['biscotte', 366, 250, .32, true]] } },
        { t: 'Barnabé ferme les yeux et s\'endort enfin. Bonne nuit, Barnabé !', s: { l: 'chambre', c: 'nuit', a: [['robot', 180, 262, 1.25, 'dodo'], ['souris', 350, 276, .8, 'joie']], o: [LIT, ['notes', 345, 180, .5, true], ['zzz', 245, 130, .5, true]] } }
      ],
      suite: { q: 'Zélie chante une douce berceuse. À ton avis, que va faire Barnabé ?', faux: { l: 'lune', a: [['robot', 130, 266, 1.4, 'joie']], o: [['fusee', 290, 262, 1.5]] } },
      qui: { q: 'Qui croquait une biscotte ?', bon: 'souris', autres: ['robot', 'chouette'] },
      emotion: { page: 3, qui: 'robot', q: 'Comment est Barnabé à la fin de l\'histoire ?', bon: 'dodo', autres: ['colere', 'peur'] },
      intrus: { l: 'montagne', a: [['renarde', 170, 274, 1.5, 'joie']] }
    },
    {
      id: 'tresor', titre: 'Le trésor d\'Olga', c: '#4fb6e8',
      pages: [
        { t: 'Olga la pirate a trouvé une carte au trésor. « En route ! » dit-elle.', s: { l: 'bateau', a: [['pirate', 140, 276, 1.5, 'joie']], o: [['carte', 290, 262, .9, true]] } },
        { t: 'Sur une petite île, elle creuse un grand trou sous le palmier.', s: { l: 'ile', a: [['pirate', 120, 270, 1.4, 'neutre']], o: [['trou', 240, 288, 1.1], ['pelle', 200, 262, .8, true]] } },
        { t: 'Elle trouve un coffre ! Dedans, pas de pièces d\'or… mais un gros ballon rouge.', s: { l: 'ile', a: [['pirate', 110, 270, 1.4, 'surprise']], o: [['coffreOuvert', 245, 284, 1.2], ['ballon', 245, 228, .6, true]] } },
        { t: 'Olga joue au ballon avec les crabes. Elle rit, elle est très contente. Quel beau trésor !', s: { l: 'ile', a: [['pirate', 110, 270, 1.4, 'joie'], ['crabe', 290, 284, .8, 'joie'], ['crabe', 215, 292, .55, 'joie']], o: [['ballon', 215, 170, .5, true]] } }
      ],
      suite: { q: 'Un ballon ! À ton avis, que va faire Olga ?', faux: { l: 'ile', a: [['pirate', 120, 270, 1.4, 'triste']], o: [['coffre', 250, 284, 1.1]] } },
      qui: { q: 'Qui a trouvé la carte au trésor ?', bon: 'pirate', autres: ['chevalier', 'renarde'] },
      emotion: { page: 3, qui: 'pirate', q: 'Comment est Olga quand elle joue au ballon ?', bon: 'joie', autres: ['triste', 'peur'] },
      intrus: { l: 'foret', a: [['sorciere', 150, 274, 1.5, 'joie']], o: [['champignon', 290, 270, .9]] }
    }
  ];

  /* ---------- 7 ans : six histoires à lire ---------- */
  var Q7 = [
    {
      id: 'piquenique', titre: 'Le pique-nique surprise', c: '#6fbb52',
      pages: [
        { t: 'Ce matin, Nouka la renarde trouve une lettre devant sa porte. Dedans, pas un mot : seulement un dessin, avec une flèche et un sapin.', s: { l: 'jardin', a: [['renarde', 140, 274, 1.5, 'surprise']], o: [['lettre', 275, 268, .75], ['dessin', 300, 190, .6, true]] } },
        { t: 'Nouka suit la flèche. Elle marche jusqu\'au grand sapin, au bout du chemin. Là, un panneau montre la rivière.', s: { l: 'foret', a: [['renarde', 120, 274, 1.4, 'neutre']], o: [['sapin', 315, 268, 2.3], ['panneau', 225, 272, .9]] } },
        { t: 'Au bord de l\'eau, elle découvre une nappe à carreaux, des tartines… et son ami Gaston l\'ours.\n— Surprise ! crie Gaston. Je t\'invite à un pique-nique !', s: { l: 'riviere', a: [['renarde', 90, 254, 1.3, 'surprise'], ['ours', 310, 254, 1.4, 'joie']], o: [['nappe', 200, 258, 1.2]] } },
        { t: 'Nouka éclate de rire. C\'était donc lui, le mystérieux facteur !', s: { l: 'riviere', a: [['renarde', 90, 254, 1.3, 'joie'], ['ours', 310, 254, 1.4, 'joie']], o: [['nappe', 200, 258, 1.2], ['coeur', 200, 130, .5, true]] } }
      ],
      questions: [
        { type: 'qui', q: 'Qui trouve une lettre ?', r: ['Nouka la renarde', 'Gaston l\'ours', 'Un facteur'] },
        { type: 'quand', q: 'Quand Nouka trouve-t-elle la lettre ?', r: ['Ce matin', 'Hier soir', 'Pendant la nuit'] },
        { type: 'ou', q: 'Où Gaston attend-il Nouka ?', r: ['Au bord de la rivière', 'En haut du sapin', 'Devant sa porte'] },
        { type: 'devine', q: 'Qui a déposé la lettre devant la porte ?', r: ['Gaston', 'Un vrai facteur', 'Nouka elle-même'] }
      ],
      vf: [['Dans la lettre, il y a un long message.', false], ['Nouka marche jusqu\'au grand sapin.', true], ['Gaston a préparé un pique-nique.', true], ['À la fin, Nouka est en colère.', false]],
      ordre: ['Nouka trouve une lettre devant sa porte.', 'Elle suit la flèche jusqu\'au grand sapin.', 'Elle arrive au bord de la rivière.', 'Gaston lui offre un pique-nique.'],
      liaison: '{D\'abord|Enfin|Car}, Nouka trouve une lettre. {Ensuite|D\'abord|Parce que}, elle suit les flèches. {Enfin|D\'abord|Car}, elle retrouve Gaston au bord de l\'eau.',
      ponct: [{ qui: 'Gaston pose une question à Nouka.', base: 'Tu viens au pique-nique', bon: '?' }, { qui: 'Gaston crie de joie.', base: 'C\'est une surprise', bon: '!' }],
      autres: ['Nouka se perd dans la forêt', 'Le sapin de Noël']
    },
    {
      id: 'parapluie', titre: 'Un parapluie pour Zélie', c: '#4fb6e8',
      pages: [
        { t: 'Il pleut à grosses gouttes sur le jardin. Léon l\'escargot adore la pluie : il sort se promener.', s: { l: 'jardin', c: 'pluie', a: [['escargot', 190, 274, 1.5, 'joie', true]] } },
        { t: 'En chemin, il croise Zélie la souris, cachée sous une feuille. Elle grelotte, car elle est toute mouillée.', s: { l: 'jardin', c: 'pluie', a: [['escargot', 100, 274, 1.2, 'neutre', true], ['souris', 285, 274, .85, 'triste']], o: [['feuille', 300, 274, 1.6, true]] } },
        { t: '— Viens chez moi, dit Léon. C\'est tout près !\nMais sa coquille est bien trop petite pour deux.', s: { l: 'jardin', c: 'pluie', a: [['escargot', 130, 274, 1.4, 'triste', true], ['souris', 300, 274, .95, 'triste']], o: [['quoi', 215, 150, .6, true]] } },
        { t: 'Alors Léon a une idée. Il montre à Zélie un gros champignon rouge : quel beau parapluie ! Les deux amis attendent le soleil en chantant.', s: { l: 'jardin', c: 'pluie', a: [['escargot', 105, 274, 1.2, 'joie', true], ['souris', 285, 276, .95, 'joie']], o: [['champignon', 285, 274, 2], ['notes', 190, 150, .45, true]] } }
      ],
      questions: [
        { type: 'quoi', q: 'Quel temps fait-il dans cette histoire ?', r: ['Il pleut', 'Il neige', 'Il fait grand soleil'] },
        { type: 'ou', q: 'Où Zélie se cache-t-elle au début ?', r: ['Sous une feuille', 'Sous un champignon', 'Dans une coquille'] },
        { type: 'pourquoi', q: 'Pourquoi Zélie grelotte-t-elle ?', r: ['Parce qu\'elle est toute mouillée', 'Parce qu\'elle a peur de Léon', 'Parce qu\'il neige'] },
        { type: 'pourquoi', q: 'Pourquoi Zélie ne va-t-elle pas dans la coquille ?', r: ['Parce que la coquille est trop petite', 'Parce que la coquille est trop loin', 'Parce que Léon ne veut pas'] },
        { type: 'devine', q: 'Comment est Léon avec Zélie ?', r: ['Gentil', 'Moqueur', 'Peureux'] }
      ],
      vf: [['Léon déteste la pluie.', false], ['Zélie est toute mouillée.', true], ['Léon et Zélie entrent tous les deux dans la coquille.', false], ['Le champignon sert de parapluie.', true]],
      ordre: ['Léon sort se promener sous la pluie.', 'Il rencontre Zélie, cachée sous une feuille.', 'Il l\'invite, mais sa coquille est trop petite.', 'Zélie s\'abrite sous un gros champignon.'],
      liaison: 'Zélie grelotte, {car|mais|enfin} elle est mouillée. Léon l\'invite chez lui, {mais|car|d\'abord} sa coquille est trop petite. {Alors|Parce que|Demain}, il lui trouve un champignon.',
      ponct: [{ qui: 'Zélie pose une question à Léon.', base: 'Il y a de la place pour deux', bon: '?' }, { qui: 'Zélie s\'écrie, ravie.', base: 'Quel beau parapluie', bon: '!' }],
      autres: ['La course des escargots', 'Léon déteste la pluie']
    },
    {
      id: 'grince', titre: 'Le robot qui grinçait', c: '#9b7bd6',
      pages: [
        { t: 'Samedi soir, c\'est la fête au château. Tout le monde danse, sauf Barnabé le robot. Il reste assis dans un coin.', s: { l: 'chateau', c: 'soir', a: [['robot', 80, 276, 1.25, 'triste'], ['chevalier', 235, 270, 1.15, 'joie'], ['dragon', 340, 274, 1.2, 'joie']], o: [['notes', 290, 130, .5, true]] } },
        { t: '— Pourquoi ne danses-tu pas ? demande Mirette la sorcière.\n— Mes jambes grincent, répond Barnabé tout bas. On va se moquer de moi.', s: { l: 'chateau', c: 'soir', a: [['robot', 120, 274, 1.45, 'triste'], ['sorciere', 290, 274, 1.45, 'neutre']], o: [['quoi', 345, 120, .55, true]] } },
        { t: 'Mirette sort de son chapeau une petite bouteille d\'huile. Une goutte sur chaque genou, et hop !', s: { l: 'chateau', c: 'soir', a: [['robot', 110, 274, 1.45, 'surprise'], ['sorciere', 300, 274, 1.45, 'joie']], o: [['huile', 205, 262, .6, true]] } },
        { t: 'Barnabé se lève. Cric, crac… puis plus un bruit. Il danse jusqu\'à minuit, et c\'est lui qui danse le mieux !', s: { l: 'chateau', c: 'nuit', a: [['sorciere', 65, 274, 1.1, 'joie'], ['chevalier', 340, 274, 1.1, 'joie'], ['robot', 200, 262, 1.55, 'joie']], o: [['notes', 105, 110, .5, true], ['notes', 300, 130, .45, true]] } }
      ],
      questions: [
        { type: 'quand', q: 'Quand la fête a-t-elle lieu ?', r: ['Samedi soir', 'Dimanche matin', 'Mercredi midi'] },
        { type: 'ou', q: 'Où se passe la fête ?', r: ['Au château', 'Dans la forêt', 'Sur un bateau'] },
        { type: 'qui', q: 'Qui aide Barnabé ?', r: ['Mirette la sorcière', 'Titus le chevalier', 'Personne'] },
        { type: 'pourquoi', q: 'Pourquoi Barnabé ne danse-t-il pas ?', r: ['Il a peur qu\'on se moque de lui', 'Il n\'aime pas la musique', 'Il est trop fatigué'] },
        { type: 'devine', q: 'Pourquoi ses jambes ne grincent-elles plus ?', r: ['Grâce à l\'huile de Mirette', 'Parce qu\'il a bien dormi', 'Parce que la musique est trop forte'] }
      ],
      vf: [['Au début, Barnabé danse avec tout le monde.', false], ['Les jambes de Barnabé grincent.', true], ['Mirette met de l\'huile sur les genoux de Barnabé.', true], ['Barnabé rentre chez lui avant la fin de la fête.', false]],
      ordre: ['Barnabé reste assis dans un coin.', 'Mirette lui demande pourquoi il ne danse pas.', 'Elle met de l\'huile sur ses genoux.', 'Barnabé danse jusqu\'à minuit.'],
      liaison: 'Barnabé ne danse pas, {car|mais|enfin} ses jambes grincent. {Soudain|Hier|Car}, Mirette sort une bouteille d\'huile. {Enfin|D\'abord|Parce que}, Barnabé danse comme un champion.',
      ponct: [{ qui: 'Mirette pose une question à Barnabé.', base: 'Tu ne danses pas', bon: '?' }, { qui: 'Barnabé répond tout bas, d\'une voix triste.', base: 'Mes jambes grincent', bon: '.' }],
      autres: ['La sorcière a perdu son chapeau', 'Une fête sur la Lune']
    },
    {
      id: 'soupe', titre: 'La soupe qui réchauffe', c: '#f2867c',
      pages: [
        { t: 'C\'est l\'hiver. Sur la montagne, il neige depuis trois jours. Pimpon le petit dragon grelotte : il n\'arrive plus à cracher du feu ! Il souffle, il souffle encore… Rien. Pas la moindre étincelle.', s: { l: 'montagne', a: [['dragon', 170, 276, 1.55, 'triste']] } },
        { t: 'Soudain, quelqu\'un frappe à l\'entrée de la grotte. C\'est Titus le chevalier, avec une énorme marmite.\n— Je t\'apporte de la soupe au piment, dit-il.', s: { l: 'grotte', a: [['dragon', 100, 276, 1.45, 'surprise'], ['chevalier', 320, 274, 1.35, 'joie']], o: [['marmite', 212, 276, .9, true]] } },
        { t: 'Pimpon en avale une grande cuillère. Ouh là là, ça pique ! Ses joues deviennent rouges, ses oreilles fument… et une belle flamme jaillit.', s: { l: 'grotte', a: [['dragon', 110, 276, 1.5, 'peur'], ['chevalier', 330, 274, 1.3, 'surprise']], o: [['marmite', 250, 280, .7, true], ['flamme', 185, 232, .8, true]] } },
        { t: '— Merci, Titus ! Reste donc te réchauffer près de mon feu.\nEt les deux amis finissent la soupe, bien au chaud.', s: { l: 'grotte', a: [['dragon', 95, 276, 1.45, 'joie'], ['chevalier', 320, 274, 1.35, 'joie']], o: [['marmite', 208, 282, .8, true], ['coeur', 208, 130, .45, true]] } }
      ],
      questions: [
        { type: 'quand', q: 'En quelle saison se passe l\'histoire ?', r: ['En hiver', 'En été', 'Au printemps'] },
        { type: 'ou', q: 'Où habite Pimpon ?', r: ['Dans une grotte', 'Dans un château', 'Dans une cabane'] },
        { type: 'qui', q: 'Qui apporte la soupe ?', r: ['Titus le chevalier', 'Pimpon le dragon', 'Mirette la sorcière'] },
        { type: 'pourquoi', q: 'Pourquoi Pimpon grelotte-t-il ?', r: ['Il n\'arrive plus à cracher du feu', 'Il a mangé trop de glace', 'Il a perdu son manteau'] },
        { type: 'devine', q: 'Pourquoi la flamme revient-elle ?', r: ['Parce que la soupe est très piquante', 'Parce que le soleil est revenu', 'Parce que Titus a allumé un feu'] }
      ],
      vf: [['Il neige depuis trois jours.', true], ['Titus apporte une soupe à la tomate.', false], ['La soupe pique très fort.', true], ['À la fin, Titus repart tout de suite chez lui.', false]],
      ordre: ['Pimpon n\'arrive plus à cracher du feu.', 'Titus arrive avec une marmite de soupe.', 'Pimpon goûte la soupe, qui pique très fort.', 'Une belle flamme jaillit enfin.'],
      liaison: 'Pimpon a froid, {car|mais|enfin} il ne crache plus de feu. {Soudain|Hier|Car}, Titus frappe à l\'entrée de la grotte. Pimpon goûte la soupe, {puis|car|d\'abord} une flamme jaillit.',
      ponct: [{ qui: 'Pimpon crie, la bouche en feu.', base: 'Ça pique', bon: '!' }, { qui: 'Titus pose une question à Pimpon.', base: 'Tu veux de la soupe', bon: '?' }],
      autres: ['Le chevalier contre le dragon', 'Un été à la plage']
    },
    {
      id: 'cle', titre: 'Où est passée la clé ?', c: '#f2a23a',
      pages: [
        { t: 'Depuis une semaine, Olga la pirate cherche la clé de son coffre. Elle a regardé sous son lit, dans ses bottes et même dans la soupe. Rien !', s: { l: 'chambre', a: [['pirate', 130, 274, 1.5, 'triste']], o: [['coffre', 300, 276, 1.1], ['quoi', 215, 130, .55, true]] } },
        { t: 'Ce matin, sur le pont du bateau, elle entend un drôle de bruit : gling, gling ! C\'est Pince-Mi, son petit crabe. Il se promène fièrement, la clé autour du cou, comme un collier.', s: { l: 'bateau', a: [['pirate', 115, 276, 1.45, 'surprise'], ['crabe', 300, 284, .95, 'joie']], o: [['cle', 300, 286, .36, true]] } },
        { t: '— Rends-la-moi, petit coquin ! dit Olga en riant.\nEn échange, elle lui offre un vrai collier de coquillages. Marché conclu !', s: { l: 'bateau', a: [['pirate', 115, 276, 1.45, 'joie'], ['crabe', 310, 284, .95, 'joie']], o: [['collier', 310, 290, .42, true], ['cle', 205, 250, .5, true]] } },
        { t: 'Enfin, Olga ouvre son coffre. Dedans, il y a… sa collection de chaussettes rayées. Son plus grand trésor !', s: { l: 'chambre', a: [['pirate', 115, 274, 1.5, 'joie']], o: [['coffreOuvert', 295, 280, 1.25], ['chaussettes', 295, 222, .6, true]] } }
      ],
      questions: [
        { type: 'quand', q: 'Depuis combien de temps Olga cherche-t-elle sa clé ?', r: ['Depuis une semaine', 'Depuis hier', 'Depuis un an'] },
        { type: 'ou', q: 'Où Olga entend-elle le bruit ?', r: ['Sur le pont du bateau', 'Sous son lit', 'Sur une île'] },
        { type: 'qui', q: 'Qui avait la clé ?', r: ['Pince-Mi le crabe', 'Un perroquet', 'Olga, dans sa botte'] },
        { type: 'pourquoi', q: 'Pourquoi Pince-Mi rend-il la clé ?', r: ['Parce qu\'il reçoit un collier en échange', 'Parce qu\'il a peur d\'Olga', 'Parce que la clé est trop lourde'] },
        { type: 'devine', q: 'Olga est-elle fâchée contre Pince-Mi ?', r: ['Non, elle rit', 'Oui, elle crie très fort', 'Oui, elle pleure'] }
      ],
      vf: [['Olga a cherché sa clé dans la soupe.', true], ['Le crabe porte la clé autour du cou.', true], ['Olga donne des pièces d\'or au crabe.', false], ['Le coffre est rempli de chaussettes rayées.', true]],
      ordre: ['Olga cherche sa clé partout.', 'Elle entend un drôle de bruit sur le pont.', 'Elle échange la clé contre un collier de coquillages.', 'Elle ouvre enfin son coffre.'],
      liaison: '{D\'abord|Enfin|Car}, Olga cherche sa clé partout. {Soudain|Parce que|Demain}, elle entend un bruit : gling, gling ! {Enfin|D\'abord|Car}, elle ouvre son coffre.',
      ponct: [{ qui: 'Olga pose une question à son crabe.', base: 'Tu as vu ma clé', bon: '?' }, { qui: 'Olga raconte calmement, sans crier.', base: 'Mon trésor, ce sont mes chaussettes', bon: '.' }],
      autres: ['Le crabe qui avait peur de l\'eau', 'Un trésor de pièces d\'or']
    },
    {
      id: 'etoiles', titre: 'Zélie compte les étoiles', c: '#5b6fb0',
      pages: [
        { t: 'Ce soir, Zélie la souris ne veut pas se coucher. Elle a décidé de compter toutes les étoiles du ciel. Elle grimpe sur le toit et commence : une, deux, trois…', s: { l: 'toit', c: 'nuit', a: [['souris', 210, 216, 1.1, 'joie']], o: [['filante', 150, 110, .8]] } },
        { t: 'À cent, elle bâille. À deux cents, ses yeux se ferment tout seuls.', s: { l: 'toit', c: 'nuit', a: [['souris', 210, 216, 1.1, 'dodo']], o: [['zzz', 285, 130, .6, true]] } },
        { t: 'Dame Plume la chouette, qui vole dans la nuit, l\'aperçoit. Sans faire de bruit, elle la porte délicatement jusqu\'à son lit.', s: { l: 'toit', c: 'nuit', a: [['chouette', 200, 140, 1.15, 'joie', false, { vol: true }], ['souris', 200, 196, .62, 'dodo', false, { vol: true }]] } },
        { t: 'Le lendemain matin, Zélie se réveille sous sa couette, bien au chaud.\n— Tiens, dit-elle, j\'ai dû compter jusqu\'au bout !', s: { l: 'chambre', a: [['souris', 180, 262, 1.2, 'surprise']], o: [LIT] } }
      ],
      questions: [
        { type: 'ou', q: 'Où Zélie s\'installe-t-elle pour compter ?', r: ['Sur le toit', 'Dans son lit', 'Dans le jardin'] },
        { type: 'pourquoi', q: 'Pourquoi Zélie ne veut-elle pas se coucher ?', r: ['Elle veut compter les étoiles', 'Elle a peur du noir', 'Elle attend Dame Plume'] },
        { type: 'qui', q: 'Qui met Zélie au lit ?', r: ['Dame Plume la chouette', 'Sa maman', 'Personne : elle y va seule'] },
        { type: 'quand', q: 'Quand Zélie se réveille-t-elle ?', r: ['Le lendemain matin', 'Au milieu de la nuit', 'Le soir même'] },
        { type: 'devine', q: 'Zélie a-t-elle vraiment compté toutes les étoiles ?', r: ['Non, elle s\'est endormie avant', 'Oui, jusqu\'à la dernière', 'Oui, avec l\'aide de Dame Plume'] }
      ],
      vf: [['Zélie compte les étoiles depuis son lit.', false], ['Zélie s\'endort sur le toit.', true], ['Dame Plume réveille Zélie en criant.', false], ['Zélie ne sait pas qui l\'a couchée.', true]],
      ordre: ['Zélie grimpe sur le toit.', 'Elle compte les étoiles et s\'endort.', 'Dame Plume la porte jusqu\'à son lit.', 'Zélie se réveille sous sa couette.'],
      liaison: 'Zélie monte sur le toit, {car|mais|enfin} elle veut compter les étoiles. Elle compte longtemps, {puis|car|d\'abord} elle s\'endort. {Enfin|D\'abord|Parce que}, elle se réveille dans son lit, le lendemain matin.',
      ponct: [{ qui: 'Zélie s\'écrie, très étonnée.', base: 'Je suis dans mon lit', bon: '!' }, { qui: 'Zélie pose une question à Dame Plume.', base: 'Tu sais compter les étoiles', bon: '?' }],
      autres: ['La chouette qui avait peur du noir', 'Un toit tout neuf']
    }
  ];

  /* ---------- L'atelier : les cartes ---------- */
  var HEROS = [
    { id: 'dragon', q: 'dragon', nom: 'Pimpon', g: 'm', carte: 'Pimpon le dragon', quoi: 'un petit dragon très curieux' },
    { id: 'renarde', q: 'renarde', nom: 'Nouka', g: 'f', carte: 'Nouka la renarde', quoi: 'une renarde très maligne' },
    { id: 'robot', q: 'robot', nom: 'Barnabé', g: 'm', carte: 'Barnabé le robot', quoi: 'un robot très gentil' },
    { id: 'sorciere', q: 'sorciere', nom: 'Mirette', g: 'f', carte: 'Mirette la sorcière', quoi: 'une petite sorcière très joyeuse' },
    { id: 'pirate', q: 'pirate', nom: 'Olga', g: 'f', carte: 'Olga la pirate', quoi: 'une pirate très courageuse' },
    { id: 'chevalier', q: 'chevalier', nom: 'Titus', g: 'm', carte: 'Titus le chevalier', quoi: 'un chevalier très poli' }
  ];
  var LIEUX = [
    { id: 'foret', l: 'foret', carte: 'La forêt', ou: 'dans la forêt', coin: 'derrière un gros chêne', abri: 'dans une cabane' },
    { id: 'ile', l: 'ile', carte: 'L\'île', ou: 'sur une île déserte', coin: 'sous le palmier', abri: 'dans une grotte' },
    { id: 'chateau', l: 'chateau', carte: 'Le château', ou: 'près du vieux château', coin: 'au pied de la tour', abri: 'dans la grande tour' },
    { id: 'lune', l: 'lune', carte: 'La Lune', ou: 'sur la Lune', coin: 'au fond d\'un cratère', abri: 'dans une fusée' },
    { id: 'montagne', l: 'montagne', carte: 'La montagne', ou: 'dans la montagne enneigée', coin: 'derrière un sapin tout blanc', abri: 'dans un chalet' },
    { id: 'jardin', l: 'jardin', carte: 'Le jardin', ou: 'dans un jardin fleuri', coin: 'derrière la barrière', abri: 'dans une cabane de jardin' }
  ];
  // t7 : le problème ; aide : ce que fait l'ami venu aider ; t4a et t4b : le problème et sa solution, sans ami (4 ans).
  var PROBLEMES = [
    {
      id: 'doudou', carte: 'Le doudou perdu', o: 'doudou', h: 'triste', os: [['quoi', 285, 190, .9]], os2: [['doudou', 225, 274, .62, true]],
      t7: 'Soudain, {h:il|elle} s\'arrête : son doudou a disparu ! {h:Il|Elle} cherche partout, mais {h:il|elle} ne trouve rien. {h} est très {h:inquiet|inquiète}.',
      aide: '{A.le} {a:regarde|regardent} partout et {a:retrouve|retrouvent} le doudou {l.coin} !',
      t4a: 'Oh non ! Son doudou a disparu. {h} est très {h:inquiet|inquiète}.',
      t4b: '{h:Il|Elle} cherche, cherche encore… Le voilà, {l.coin} !'
    },
    {
      id: 'orage', carte: 'L\'orage', o: 'orage', h: 'peur', c: 'pluie', os: [['orage', 290, 120, 1.2]], os2: [['arcenciel', 215, 214, 2.2]],
      t7: 'Soudain, de gros nuages arrivent et le tonnerre gronde. {h} n\'est pas {h:rassuré|rassurée} du tout : {h:il|elle} a très peur de l\'orage.',
      aide: '{A.le} lui {a:montre|montrent} un abri, {l.abri}. Bientôt, l\'orage s\'éloigne et un arc-en-ciel apparaît.',
      t4a: 'Tout à coup, le tonnerre gronde. Boum ! {h} a très peur.',
      t4b: '{h:Il|Elle} court se mettre à l\'abri {l.abri}. Ouf ! L\'orage s\'en va déjà.'
    },
    {
      id: 'faim', carte: 'Le ventre vide', o: 'panier', h: 'triste', os: [['panier', 285, 276, .85]], os2: [['fraises', 225, 276, .6, true]],
      t7: 'Soudain, son ventre gargouille très fort. {h:Il|Elle} ouvre son sac : plus rien à manger ! {h} est {h:affamé|affamée}.',
      aide: '{A.le} {a:partage|partagent} {a:son|leur} goûter : des tartines, des fraises et du chocolat. Quel régal !',
      t4a: 'Gargouilli ! {h} a très faim, mais son panier est vide.',
      t4b: '{h:Il|Elle} trouve des fraises bien rouges {l.coin}. Miam, quel régal !'
    },
    {
      id: 'perdu', carte: 'Le chemin perdu', o: 'panneau', h: 'peur', os: [['panneau', 265, 276, 1], ['panneau', 335, 276, .85, false, true]], os2: [['cailloux', 235, 286, 1.1, true]],
      t7: 'Soudain, {h:il|elle} regarde autour {h:de lui|d\'elle} : {h:il|elle} ne reconnaît plus rien. {h} est {h:perdu|perdue} !',
      aide: '{A.le} lui {a:indique|indiquent} le bon chemin, celui des petits cailloux blancs.',
      t4a: 'Oh là là ! {h} ne retrouve plus son chemin. {h:Il|Elle} est {h:perdu|perdue}.',
      t4b: '{h:Il|Elle} suit des petits cailloux blancs… et retrouve sa route. Ouf !'
    },
    {
      id: 'rocher', carte: 'Le gros rocher', o: 'rocher', h: 'triste', os: [['rocher', 300, 280, 1.6]], os2: [['rocher', 372, 284, .8]],
      t7: 'Soudain, un énorme rocher barre le chemin. {h} pousse de toutes ses forces, mais {h:il|elle} est trop {h:petit|petite} : le rocher ne bouge pas.',
      aide: '{A.le} {a:pousse|poussent} aussi. Un, deux, trois… le rocher roule sur le côté !',
      t4a: 'Un gros rocher bloque le chemin. {h} pousse, pousse… Rien ne bouge !',
      t4b: 'Alors {h:il|elle} a une idée : {h:il|elle} grimpe par-dessus. Hop, {h:il|elle} est {h:passé|passée} !'
    }
  ];
  var AIDES = [
    { id: 'chouette', q: 'chouette', n: 1, t: 1.15, g: 'f', carte: 'Une chouette savante', un: 'une chouette savante', le: 'la chouette' },
    { id: 'ours', q: 'ours', n: 1, t: 1.4, g: 'm', carte: 'Un ours très costaud', un: 'un ours très costaud', le: 'l\'ours' },
    { id: 'souris', q: 'souris', n: 3, t: .78, g: 'f', carte: 'Trois petites souris', un: 'trois petites souris', le: 'les trois souris' },
    { id: 'lutins', q: 'lutin', n: 2, t: 1, g: 'm', carte: 'Deux lutins farceurs', un: 'deux lutins farceurs', le: 'les deux lutins' },
    { id: 'crabe', q: 'crabe', n: 1, t: .85, g: 'm', carte: 'Un crabe rigolo', un: 'un crabe rigolo', le: 'le crabe' }
  ];
  var FINS = [
    {
      id: 'fete', carte: 'Une grande fête', o: 'gateau', os: [['gateau', 212, 278, .9, true]],
      t7: 'Pour dire merci, {h} prépare un énorme gâteau à la fraise. {A.le} {a:se régale|se régalent}, et tout le monde danse jusqu\'au soir. Quelle belle journée !',
      t4: 'Pour fêter ça, {h} mange un gros gâteau à la fraise. Miam ! Quelle belle journée !'
    },
    {
      id: 'tresor', carte: 'Un trésor', o: 'tresor', os: [['tresor', 215, 280, 1, true]],
      t7: 'Sur le chemin du retour, {h} trébuche sur un vieux coffre. Dedans brille un trésor ! {h:Il|Elle} le partage aussitôt avec {a:son nouvel ami|sa nouvelle amie|ses nouveaux amis|ses nouvelles amies}.',
      t4: 'Et là, surprise : un coffre plein de pièces d\'or ! {h} est très {h:content|contente}.'
    },
    {
      id: 'dodo', carte: 'Un gros dodo', o: 'zzz', dodo: true,
      t7: 'Le soir tombe déjà. {h} est {h:fatigué|fatiguée}, mais {h:heureux|heureuse}. {h:Il|Elle} rentre à la maison, se glisse dans son lit et rêve de {a:son nouvel ami|sa nouvelle amie|ses nouveaux amis|ses nouvelles amies} jusqu\'au matin.',
      t4: 'Le soir, {h} rentre à la maison. {h:Il|Elle} se couche et s\'endort tout de suite. Bonne nuit, {h} !'
    },
    {
      id: 'ballon', carte: 'Une partie de ballon', o: 'ballon', os: [['ballon', 212, 180, .5, true]],
      t7: 'Pour fêter ça, {h} sort son ballon rouge. {A.le} {a:joue|jouent} avec {h:lui|elle} jusqu\'au coucher du soleil. Vivement demain pour recommencer !',
      t4: 'Pour fêter ça, {h} joue au ballon jusqu\'au soir. Quelle belle journée !'
    },
    {
      id: 'etoiles', carte: 'Des étoiles filantes', o: 'etoile', c: 'nuit', os: [['filante', 240, 120, 1], ['filante', 110, 100, .7]],
      t7: 'La nuit venue, {h} et {a.le} s\'installent côte à côte pour regarder les étoiles filantes. {h} fait un vœu : que cette amitié dure toujours.',
      t4: 'Le soir, {h} regarde les étoiles filantes et fait un vœu. Chut, c\'est un secret !'
    }
  ];
  var MODELES = {
    intro7: 'Voici {h}, {h.quoi}. Ce matin, {h:il|elle} se promène {l.ou}, {h:heureux|heureuse} comme tout.',
    intro4: 'Voici {h}, {h.quoi}. Aujourd\'hui, {h:il|elle} se promène {l.ou}.',
    aide: 'Heureusement, {a.un} {a:passe|passent} par là. « Ne t\'inquiète pas, {a:dit-il|dit-elle|disent-ils|disent-elles}, {a:je vais|nous allons} t\'aider ! »',
    titre7: '{h} et {a.le}',
    titre4: '{h} {l.ou}'
  };

  /* ---------- L'atelier : assembler le texte et les images ---------- */
  var maj = function (s) { return s.charAt(0).toUpperCase() + s.slice(1); };
  var parId = function (t, id) { for (var i = 0; i < t.length; i++) if (t[i].id === id) return t[i]; return null; };
  // Un modèle : {h} le nom du héros ; {h:il|elle} masculin|féminin ; {a:passe|passent} singulier|pluriel ;
  // {a:ms|fs|mp|fp} les quatre formes ; {h.quoi}, {l.ou}, {l.coin}, {l.abri}, {a.un}, {a.le} (majuscule avec {A.le}).
  function ecrire(modele, h, l, a, marque) {
    return modele.replace(/\{([^}]+)\}/g, function (tout, x) {
      var deux = x.indexOf(':'), qui = x.charAt(0), mots, r;
      if (deux > 0) {
        mots = x.slice(deux + 1).split('|');
        if (qui === 'h') r = mots[h.g === 'f' ? 1 : 0];
        else r = mots.length === 4 ? mots[(a.n > 1 ? 2 : 0) + (a.g === 'f' ? 1 : 0)] : mots[a.n > 1 ? 1 : 0];
        return marque ? marque(r) : r;
      }
      if (x === 'h') return h.nom;
      r = ({ h: h, l: l, a: a, A: a })[qui][x.slice(2)];
      return qui === 'A' ? maj(r) : r;
    });
  }
  function composer(age, choix) {
    var h = parId(HEROS, choix.h), l = parId(LIEUX, choix.l), p = parId(PROBLEMES, choix.p), f = parId(FINS, choix.f), a = parId(AIDES, choix.a);
    if (!h || !l || !p || !f || (String(age) === '7' && !a)) return null;
    var e = function (m) { return ecrire(m, h, l, a); }, sept = String(age) === '7', cf = f.c || undefined;
    var heros = function (x, humeur) { return [h.q, x, l.l === 'riviere' ? 256 : 274, 1.5, humeur]; };
    var amis = function () {
      if (!sept) return [];
      var xs = a.n === 1 ? [305] : a.n === 2 ? [275, 350] : [258, 312, 366], r = [], i;
      for (i = 0; i < a.n; i++) r.push([a.q, xs[i], (a.q === 'crabe' ? 284 : 274) + (a.n === 3 && i === 1 ? 8 : 0), a.t, 'joie']);
      return r;
    };
    var fin = f.dodo ? { l: 'chambre', c: 'nuit', a: [[h.q, 180, 262, 1.25, 'dodo']], o: [LIT, ['zzz', 290, 140, .7, true]] }
      : { l: l.l, c: cf, a: [heros(sept ? 100 : 130, 'joie')].concat(amis()), o: sept ? f.os : f.os.map(function (o) { return [o[0], o[1] + 70, o[2], o[3], o[4]]; }) };
    var pages = sept ? [
      { t: e(MODELES.intro7), s: { l: l.l, a: [heros(200, 'joie')] } },
      { t: e(p.t7), s: { l: l.l, c: p.c, a: [heros(130, p.h)], o: p.os } },
      { t: e(MODELES.aide) + '\n' + e(p.aide), s: { l: l.l, a: [heros(100, 'joie')].concat(amis()), o: p.os2 } },
      { t: e(f.t7), s: fin }
    ] : [
      { t: e(MODELES.intro4), s: { l: l.l, a: [heros(200, 'joie')] } },
      { t: e(p.t4a), s: { l: l.l, c: p.c, a: [heros(130, p.h)], o: p.os } },
      { t: e(p.t4b), s: { l: l.l, a: [heros(130, 'joie')], o: p.os2.map(function (o) { return [o[0], o[1] + 60, o[2], o[3], o[4]]; }) } },
      { t: e(f.t4), s: fin }
    ];
    return { titre: e(sept ? MODELES.titre7 : MODELES.titre4), pages: pages };
  }

  var api = { PERSOS: PERSOS, HUMEURS: HUMEURS, LIVRES: { '4': Q4, '7': Q7 }, HEROS: HEROS, LIEUX: LIEUX, PROBLEMES: PROBLEMES, AIDES: AIDES, FINS: FINS, MODELES: MODELES, ecrire: ecrire, composer: composer };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else window.Histoires = api;
})();
