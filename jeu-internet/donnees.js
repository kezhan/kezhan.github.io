// L'internet malin : tout ce que le jeu sait, en données. Neuf missions à 4 ans, douze à 7 ans ; la série difficile est dans grands.js.
// Chaque manche a une sorte (t) et pioche ses situations dans une réserve ; M.concret() fait le tirage.
// Tout est inventé : prénoms, messages, pages, marques. verifier.js (node) relit ce fichier et prouve que chaque question
// n'a qu'une seule bonne réponse.
(function () {
  'use strict';
  var M = { MISSIONS: { 4: [], 7: [] } }, R = M.R = {};

  /* ═════════ LES RÉSERVES ═════════ */

  /* 4 ans : à chaque besoin sa machine */
  R.machines = [
    { img: 'photo', mot: 'L’appareil photo', bulle: 'souvenir', veut: 'Lou veut garder l’image du château de sable.', aide: 'Pour garder une image, on prend une photo.' },
    { img: 'telephone', mot: 'Le téléphone', bulle: 'mamieloin', veut: 'Sam veut parler à mamie, qui est loin.', aide: 'Pour parler à quelqu’un qui est loin, on téléphone.' },
    { img: 'radio', mot: 'La radio', bulle: 'musique', veut: 'Zoé veut écouter de la musique.', aide: 'Pour écouter de la musique, on allume la radio.' },
    { img: 'lampe', mot: 'La lampe de poche', bulle: 'noir', veut: 'Léo veut voir dans la tente toute noire.', aide: 'Pour voir dans le noir, il faut de la lumière.' },
    { img: 'imprimante', mot: 'L’imprimante', bulle: 'papier', veut: 'Mina veut une image sur du papier.', aide: 'Pour mettre une image sur du papier, on l’imprime.' },
    { img: 'reveil', mot: 'Le réveil', bulle: 'dodo', veut: 'Papa veut se lever à l’heure.', aide: 'Pour se lever à l’heure, il faut quelque chose qui sonne.' },
    { img: 'television', mot: 'La télévision', bulle: 'film', veut: 'La famille veut regarder un film.', aide: 'Pour regarder un film tous ensemble, il faut un grand écran.' },
    { img: 'aspirateur', mot: 'L’aspirateur', bulle: 'miettes', veut: 'Papi veut enlever les miettes du tapis.', aide: 'Pour enlever les miettes, il faut une machine qui aspire.' },
    { img: 'thermometre', mot: 'Le thermomètre', bulle: 'fievre', veut: 'Maman veut savoir si Tim a de la fièvre.', aide: 'Pour savoir si on a de la fièvre, on prend sa température.' }
  ];

  /* 4 ans : l'animal qui existe, ou l'animal inventé. Toutes les images sont dessinées : on ne dit donc jamais « photo ». */
  R.animaux = [
    { photo: 'chat', bac: 'vrai', mot: 'Un chat gris', aide: 'Regarde ses poils tout fins. Les chats existent.' },
    { photo: 'poussin', bac: 'vrai', mot: 'Un poussin dans l’herbe', aide: 'Regarde son duvet tout doux. Les poussins existent.' },
    { photo: 'lapin', bac: 'vrai', mot: 'Un lapin qui écoute', aide: 'Regarde ses moustaches et son poil. Les lapins existent.' },
    { photo: 'herisson', bac: 'vrai', mot: 'Un hérisson', aide: 'Regarde tous ses piquants. Les hérissons existent.' },
    { photo: 'ours', bac: 'vrai', mot: 'Un ours brun', aide: 'Regarde sa grosse fourrure. Les ours existent.' },
    { photo: 'renard', bac: 'vrai', mot: 'Un renard', aide: 'Regarde son poil roux. Les renards existent.' },
    { img: 'dchat', bac: 'dessin', mot: 'Un chat qui conduit une voiture', aide: 'Un vrai chat ne conduit pas ! C’est inventé.' },
    { img: 'dpoisson', bac: 'dessin', mot: 'Un poisson avec un parapluie', aide: 'Un vrai poisson n’a pas de parapluie ! C’est inventé.' },
    { img: 'dlapin', bac: 'dessin', mot: 'Un lapin bleu qui jongle', aide: 'Un vrai lapin n’est pas bleu et ne jongle pas ! C’est inventé.' },
    { img: 'delephant', bac: 'dessin', mot: 'Un éléphant qui vole avec des ballons', aide: 'Un vrai éléphant ne vole pas ! C’est inventé.' },
    { img: 'dours', bac: 'dessin', mot: 'Un ours en pyjama', aide: 'Un vrai ours ne met pas de pyjama ! C’est inventé.' },
    { img: 'dtortue', bac: 'dessin', mot: 'Une tortue avec des roulettes', aide: 'Une vraie tortue n’a pas de roulettes ! C’est inventé.' }
  ];

  /* 4 ans : gentil ou pas gentil dans un message */
  R.gentils = [
    { img: 'mcoeur', bac: 'gentil', mot: 'Je t’aime fort !', aide: 'Dire « je t’aime », ça fait chaud au cœur. C’est gentil.' },
    { img: 'mgateau', bac: 'gentil', mot: 'Joyeux anniversaire !', aide: 'Fêter quelqu’un, ça fait plaisir. C’est gentil.' },
    { img: 'mballon', bac: 'gentil', mot: 'Tu viens jouer avec moi ?', aide: 'Inviter un copain, ça fait plaisir. C’est gentil.' },
    { img: 'mmerci', bac: 'gentil', mot: 'Merci pour la jolie fleur !', aide: 'Dire merci, ça fait plaisir. C’est gentil.' },
    { img: 'mpansement', bac: 'gentil', mot: 'Tu as mal ? Repose-toi bien.', aide: 'Prendre soin de quelqu’un, c’est gentil.' },
    { img: 'mpardon', bac: 'gentil', mot: 'Pardon d’avoir cassé ta tour.', aide: 'Demander pardon, ça répare. C’est gentil.' },
    { img: 'mnul', bac: 'pas', mot: 'Ton dessin est moche !', aide: 'Ces mots font de la peine. Ce n’est pas gentil.' },
    { img: 'mseul', bac: 'pas', mot: 'Tu ne joues pas avec nous !', aide: 'Laisser un copain tout seul, ça rend triste.' },
    { img: 'mrire', bac: 'pas', mot: 'Ha ha, tu es tombé !', aide: 'Se moquer, ça fait mal au cœur. Ce n’est pas gentil.' },
    { img: 'mtape', bac: 'pas', mot: 'Je vais casser ton jouet !', aide: 'Menacer, ça fait peur. Ce n’est pas gentil.' },
    { img: 'mlangue', bac: 'pas', mot: 'Bébé ! Bébé ! Tu pleures !', aide: 'Tout le monde a le droit de pleurer. Se moquer, ce n’est pas gentil.' }
  ];
  R.reconforts = [
    { img: 'etriste', txt: 'Lou a perdu son doudou. Quel message lui envoyer ?', ok: { img: 'mcalin', mot: 'Un câlin pour toi !' }, non: [{ img: 'mrire', mot: 'Ha ha ha !', aide: 'Rire quand Lou est triste, ça fait encore plus de peine.' }, { img: 'mlangue', mot: 'Bébé !', aide: 'Lou a le droit d’être triste. Ce mot fait de la peine.' }] },
    { img: 'emalade', txt: 'Sam est malade au lit. Quel message lui envoyer ?', ok: { img: 'mpansement', mot: 'Repose-toi bien !' }, non: [{ img: 'mnul', mot: 'Tu es nul !', aide: 'Ce mot fait mal. Sam a besoin de douceur.' }, { img: 'mseul', mot: 'On joue sans toi !', aide: 'Sam se sentirait tout seul. Cherche un mot doux.' }] },
    { img: 'efier', txt: 'Zoé a fait un beau dessin. Quel message lui envoyer ?', ok: { img: 'mbravo', mot: 'Bravo Zoé !' }, non: [{ img: 'mnul', mot: 'C’est moche !', aide: 'Zoé serait triste. Cherche un mot qui fait plaisir.' }, { img: 'mtape', mot: 'Je vais le casser !', aide: 'Ça fait peur. Cherche un mot qui fait plaisir.' }] }
  ];

  /* 4 ans : ce que je fais tout seul, ce que je demande à un grand */
  R.demander = [
    { img: 'tcolorier', bac: 'seul', mot: 'Colorier dans le jeu que papa a ouvert', aide: 'Papa a choisi ce jeu avec toi. Tu peux colorier !' },
    { img: 'thistoire', bac: 'seul', mot: 'Écouter l’histoire choisie avec maman', aide: 'Maman a choisi l’histoire avec toi. Tu peux écouter !' },
    { img: 'teteindre', bac: 'seul', mot: 'Poser la tablette quand c’est fini', aide: 'Poser la tablette, tu sais le faire tout seul. Bravo !' },
    { img: 'livre', bac: 'seul', mot: 'Tourner les pages de mon livre', aide: 'Ton livre, tu peux tourner ses pages tout seul !' },
    { img: 'tpanier', bac: 'grand', mot: 'Appuyer sur le panier', aide: 'Le panier sert à acheter avec de vrais sous. On demande à un grand.' },
    { img: 'tnouveau', bac: 'grand', mot: 'Mettre un nouveau jeu', aide: 'Un grand regarde d’abord si le jeu est bien pour toi.' },
    { img: 'tappel', bac: 'grand', mot: 'Répondre quand ça sonne', aide: 'On ne sait pas qui appelle. On demande à un grand.' },
    { img: 'tprise', bac: 'grand', mot: 'Brancher la prise', aide: 'L’électricité est dangereuse. C’est un grand qui branche.' },
    { img: 'tenvoi', bac: 'grand', mot: 'Envoyer une photo', aide: 'Une photo envoyée part très loin. On demande à un grand.' }
  ];

  /* 4 ans : les fenêtres surprises sur la tablette */
  R.fenetres = [
    { img: 'cadeau', mot: 'TOUCHE ICI !', dire: 'Un cadeau qui clignote !', aide: 'Ça brille, mais on ne sait pas ce que c’est. Sonne la cloche : un grand va regarder.' },
    { img: 'boutonrouge', mot: 'APPUIE !', dire: 'Un gros bouton rouge !', aide: 'On ne sait pas ce que fait ce bouton. Sonne la cloche : un grand va regarder.' },
    { img: 'panier', mot: 'ACHÈTE !', dire: 'Un panier pour acheter !', aide: 'Ce bouton peut dépenser de vrais sous. Sonne la cloche : un grand va regarder.' },
    { img: 'appel', mot: 'DRING !', dire: 'Quelqu’un appelle !', aide: 'On ne sait pas qui appelle. Sonne la cloche : un grand va regarder.' },
    { img: 'pointinterro', mot: 'OUI ? NON ?', dire: 'Une question écrite, qu’on ne sait pas lire !', aide: 'On n’appuie pas au hasard. Sonne la cloche : un grand va lire.' }
  ];

  /* 4 ans : avec écran, sans écran */
  R.ecrans = [
    { img: 'tablette', bac: 'ecran', mot: 'La tablette', aide: 'La tablette a un écran qui brille. Les yeux le regardent de près.' },
    { img: 'television', bac: 'ecran', mot: 'La télévision', aide: 'La télévision a un grand écran.' },
    { img: 'smartphone', bac: 'ecran', mot: 'Le téléphone de papa', aide: 'Ce téléphone a un petit écran.' },
    { img: 'console', bac: 'ecran', mot: 'La console de jeux', aide: 'La console a un écran au milieu.' },
    { img: 'ordinateur', bac: 'ecran', mot: 'L’ordinateur', aide: 'L’ordinateur a un écran.' },
    { img: 'velo', bac: 'sans', mot: 'Faire du vélo', aide: 'À vélo, pas d’écran : tout le corps bouge !' },
    { img: 'cubes', bac: 'sans', mot: 'Jouer aux cubes', aide: 'Les cubes n’ont pas d’écran. Ce sont tes mains qui jouent !' },
    { img: 'arbre', bac: 'sans', mot: 'Se promener dehors', aide: 'Dehors, les yeux regardent loin. Il n’y a pas d’écran.' },
    { img: 'livre', bac: 'sans', mot: 'Lire un livre', aide: 'Un livre est en papier. Il n’a pas d’écran.' },
    { img: 'ballon', bac: 'sans', mot: 'Jouer au ballon', aide: 'Au ballon, pas d’écran : on court et on rit !' }
  ];
  R.coucher = [
    { img: 'tablette', mot: 'La tablette', cible: 'panier', aide: 'La tablette a un écran. Elle va dans le panier des machines.' },
    { img: 'smartphone', mot: 'Le téléphone', cible: 'panier', aide: 'Le téléphone a un écran. Il va dans le panier des machines.' },
    { img: 'console', mot: 'La console', cible: 'panier', aide: 'La console a un écran. Elle va dans le panier des machines.' },
    { img: 'doudou', mot: 'Le doudou', cible: 'lit', aide: 'Le doudou aide à s’endormir. Il va dans le lit.' },
    { img: 'livre', mot: 'Le livre du soir', cible: 'lit', aide: 'Le livre du soir se lit au lit, avec un grand.' },
    { img: 'oreiller', mot: 'L’oreiller', cible: 'lit', aide: 'L’oreiller est pour ta tête. Il va dans le lit.' }
  ];

  /* 4 ans : trouver le grand dans la maison */
  R.grands = [
    { img: 'maman', mot: 'maman' }, { img: 'papa', mot: 'papa' }, { img: 'mamie', mot: 'mamie' }, { img: 'papi', mot: 'papi' }, { img: 'maitresse', mot: 'la maîtresse' }
  ];
  R.petits = [
    { img: 'bebe', mot: 'Bébé', dit: 'Bébé est trop petit pour aider. Cherche un grand.' },
    { img: 'chat', mot: 'Le chat', dit: 'Le chat fait de beaux câlins, mais il ne sait pas éteindre. Cherche un grand.' },
    { img: 'chien', mot: 'Le chien', dit: 'Le chien est gentil, mais il ne sait pas éteindre. Cherche un grand.' },
    { img: 'tim', mot: 'Le petit frère', dit: 'Le petit frère aurait peur aussi. Cherche un grand.' },
    { img: 'poissonrouge', mot: 'Le poisson', dit: 'Le poisson fait des bulles, mais il ne peut pas aider. Cherche un grand.' }
  ];

  /* les réseaux : p = places (x, y de 0 à 1, en paysage ; tournées en portrait), f = fils, o = fils par les ondes, c = fils coupés */
  R.cables = [
    { p: { A: [.08, .5], b: [.36, .5], c: [.62, .2], Z: [.92, .2], d: [.62, .8] }, f: 'A-b b-c c-Z b-d', cul: { d: 'phare' }, but: 'mamie' },
    { p: { A: [.08, .2], b: [.34, .2], c: [.34, .8], Z: [.92, .8], d: [.64, .2], e: [.64, .8] }, f: 'A-b b-d b-c c-e e-Z', cul: { d: 'arbre' }, but: 'papi' },
    { p: { A: [.08, .8], b: [.36, .8], c: [.36, .2], Z: [.92, .5], d: [.66, .8], e: [.66, .3] }, f: 'A-b b-c b-d c-e e-Z', cul: { d: 'phare' }, but: 'mamie' }
  ];
  R.cablescoupes = [
    { p: { A: [.08, .5], b: [.34, .2], c: [.34, .8], d: [.64, .2], e: [.64, .8], Z: [.92, .5] }, f: 'A-b A-c b-d c-e d-Z e-Z', c: 'b-d', but: 'papi' },
    { p: { A: [.08, .5], b: [.34, .2], c: [.34, .8], d: [.64, .2], e: [.64, .8], Z: [.92, .5] }, f: 'A-b A-c b-d c-e d-Z e-Z', c: 'e-Z', but: 'mamie' },
    { p: { A: [.08, .2], b: [.5, .2], Z: [.92, .2], c: [.22, .8], d: [.72, .8] }, f: 'A-b b-Z A-c c-d d-Z', c: 'b-Z', but: 'papi' }
  ];
  R.ondes = [
    { p: { A: [.08, .8], b: [.32, .5], c: [.66, .2], Z: [.92, .7], d: [.62, .84] }, f: 'A-b b-c c-Z b-d', o: 'b-c', c: '', cul: { d: 'arbre' }, ant: 'b c', but: 'bateau' },
    { p: { A: [.08, .25], b: [.34, .7], c: [.66, .7], Z: [.92, .25], d: [.38, .16] }, f: 'A-b b-c c-Z A-d', o: 'b-c', cul: { d: 'phare' }, ant: 'b c', but: 'bateau' },
    { p: { A: [.08, .5], b: [.3, .5], c: [.56, .22], e: [.76, .6], Z: [.92, .84], d: [.36, .84] }, f: 'A-b b-c c-e e-Z b-d', o: 'c-e', cul: { d: 'phare' }, ant: 'c e', but: 'bateau' }
  ];
  /* 7 ans : le chemin le plus court (compté en relais), puis la panne en route */
  R.reseaux = [
    { p: { A: [.07, .5], b: [.27, .5], c: [.48, .16], d: [.48, .5], e: [.48, .84], f: [.72, .3], g: [.72, .84], Z: [.93, .5] }, f: 'A-b b-c b-d b-e c-f e-g f-Z g-Z d-e', c: 'c-f' },
    { p: { A: [.07, .2], b: [.27, .2], c: [.5, .2], d: [.27, .8], e: [.5, .8], f: [.74, .2], g: [.74, .8], h: [.5, .5], Z: [.93, .5] }, f: 'A-b b-c c-f f-Z b-d d-e e-g g-Z b-h h-g', c: 'f-Z' },
    { p: { A: [.07, .8], b: [.27, .8], c: [.27, .2], d: [.5, .5], e: [.5, .84], f: [.5, .16], g: [.74, .3], h: [.74, .84], Z: [.93, .5] }, f: 'A-b b-c c-f f-g b-d d-g g-Z b-e e-h h-Z', c: 'h-Z' }
  ];
  R.pannes = [
    { p: { A: [.07, .5], b: [.27, .5], c: [.5, .16], d: [.5, .5], e: [.5, .84], f: [.74, .16], g: [.74, .84], Z: [.93, .5] }, f: 'A-b b-c b-d b-e d-Z c-f f-Z e-g g-Z d-e d-c', c: 'c-f', panne: { la: 'd', coupe: 'd-Z' } },
    { p: { A: [.07, .2], b: [.28, .2], c: [.5, .2], d: [.74, .2], Z: [.93, .5], e: [.28, .8], f: [.5, .8], g: [.74, .8] }, f: 'A-b b-c c-d d-Z b-e e-f f-g g-Z c-f', c: '', panne: { la: 'd', coupe: 'd-Z' } },
    { p: { A: [.07, .8], b: [.27, .5], c: [.48, .2], d: [.48, .8], e: [.72, .2], f: [.72, .8], Z: [.93, .5] }, f: 'A-b b-c b-d c-e d-f e-Z f-Z c-d', c: 'd-f', panne: { la: 'c', coupe: 'c-e', repare: 'd-f' } }
  ];

  R.reseaumots = [
    { img: 'serveur', mot: 'Le serveur', def: 'Un ordinateur qui garde des pages et les envoie à qui les demande', aide: 'Le serveur sert, comme au restaurant : il garde les pages et les envoie.' },
    { img: 'box', mot: 'La box', def: 'La boîte qui relie la maison à internet', aide: 'La box est la petite boîte de la maison, branchée à internet.' },
    { img: 'cable', mot: 'Le câble sous la mer', def: 'Le grand fil qui relie des pays très éloignés', aide: 'Entre deux continents, presque tous les messages passent par des câbles au fond de la mer.' },
    { img: 'antenne', mot: 'L’antenne', def: 'Elle envoie les messages sans fil, par des ondes invisibles', aide: 'L’antenne parle aux téléphones sans fil, avec des ondes.' },
    { img: 'reseau', mot: 'Le réseau', def: 'Beaucoup de machines reliées entre elles', aide: 'Un réseau, ce sont des machines reliées, comme les mailles d’un filet.' }
  ];

  /* 7 ans : les messages à découper en paquets */
  R.messages = [
    ['Cher papi,', 'j’ai perdu', 'une dent', 'ce matin', 'à la cantine !'],
    ['Ma chatte', 'a eu', 'trois petits', 'cette nuit', 'dans un carton !'],
    ['On a planté', 'un pommier', 'dans la cour', 'avec la classe', 'de Lina !'],
    ['Peux-tu', 'm’envoyer', 'ta recette', 'de crêpes', 'pour mercredi ?'],
    ['Il a neigé', 'toute la nuit,', 'on a fait', 'un bonhomme', 'à grand nez !'],
    ['Dimanche', 'je viens', 'te montrer', 'mon bateau', 'en carton !']
  ];
  R.duos = [
    { a: ['Le match', 'est à', 'dix heures.'], b: ['Ton vélo', 'est réparé,', 'viens vite !'] },
    { a: ['La lune', 'est ronde', 'ce soir.'], b: ['J’ai fini', 'mon gros', 'puzzle !'] },
    { a: ['Il reste', 'du gâteau', 'au citron.'], b: ['Le hérisson', 'est revenu', 'au jardin !'] }
  ];

  /* 7 ans : chercher avec de bons mots */
  R.recherches = [
    { q: 'Combien de temps dort une marmotte en hiver ?', ok: ['marmotte', 'hiver', 'dormir'], non: [['bonjour', 'C’est poli, mais la machine n’a pas besoin de bonjour pour chercher.'], ['truc', '« Truc » veut tout dire et rien dire. Prends un mot précis.'], ['je veux', '« Je veux » ne dit pas ce que tu cherches.']], trouve: 'La marmotte passe environ six mois à hiberner dans son terrier.' },
    { q: 'Comment les abeilles fabriquent-elles le miel ?', ok: ['abeille', 'miel', 'fabriquer'], non: [['chose', '« Chose » est trop vague : la machine trouverait n’importe quoi.'], ['s’il te plaît', 'C’est poli, mais ça n’aide pas la machine à trouver.'], ['très bon', 'On cherche comment il est fait, pas s’il est bon.']], trouve: 'Les abeilles transforment le nectar des fleurs en miel.' },
    { q: 'Quelle est la plus haute montagne du monde ?', ok: ['montagne', 'plus haute', 'monde'], non: [['jolie', 'On cherche la plus haute, pas la plus jolie.'], ['dis-moi', '« Dis-moi » ne dit pas ce que tu cherches.'], ['machin', '« Machin » est trop vague. Prends un mot précis.']], trouve: 'C’est l’Everest, en Asie : 8 849 mètres.' },
    { q: 'Comment faire pousser des radis sur un balcon ?', ok: ['radis', 'pousser', 'balcon'], non: [['moi', 'La machine n’a pas besoin de savoir que c’est pour toi.'], ['vite vite', 'Se presser n’aide pas à trouver. Prends les mots du sujet.'], ['hier', 'Ta question ne parle pas d’hier.']], trouve: 'On sème les graines dans un pot rempli de terre, et on arrose un peu.' },
    { q: 'Que mange un hérisson dans un jardin ?', ok: ['hérisson', 'manger', 'jardin'], non: [['mignon', 'C’est vrai qu’il est mignon, mais tu cherches ce qu’il mange.'], ['euh', '« Euh » n’aide pas la machine !'], ['un truc', '« Un truc » est trop vague. Prends un mot précis.']], trouve: 'Le hérisson mange surtout des insectes, des vers et des limaces.' }
  ];
  R.doubles = [
    { img: 'chien', txt: 'Tu cherches la puce qui pique les chiens. Le mot « puce » montre des machines ! Quel mot ajouter ?', ok: 'chien', non: [['petite', 'Les deux sortes de puces sont petites. Ça ne les départage pas.'], ['électronique', 'Ce mot ferait venir encore plus de machines.']] },
    { img: 'souris', txt: 'Tu cherches la souris d’une machine. Le mot « souris » montre des animaux ! Quel mot ajouter ?', ok: 'ordinateur', non: [['fromage', 'Ce mot ferait venir encore plus d’animaux.'], ['grise', 'Les deux sortes de souris peuvent être grises.']] },
    { img: 'glace', txt: 'Tu cherches une glace à manger. Le mot « glace » montre des patins ! Quel mot ajouter ?', ok: 'vanille', non: [['patinoire', 'Ce mot ferait venir encore plus de patins.'], ['froide', 'Toutes les glaces sont froides. Ça ne les départage pas.']] },
    { img: 'parapluie', txt: 'Tu cherches les baleines d’un parapluie. Le mot « baleine » montre la mer ! Quel mot ajouter ?', ok: 'parapluie', non: [['océan', 'Ce mot ferait venir encore plus d’animaux marins.'], ['grande', 'Ce mot ne dit pas de quelle baleine tu parles.']] },
    { img: 'arbre', txt: 'Tu cherches la mousse verte des bois. Le mot « mousse » montre des desserts ! Quel mot ajouter ?', ok: 'forêt', non: [['chocolat', 'Ce mot ferait venir encore plus de desserts.'], ['douce', 'Les deux sortes de mousse sont douces.']] }
  ];

  /* 7 ans : vérifier une information. faible : l'indice qui cloche, ou rien */
  R.infos = [
    { info: 'Les dauphins respirent avec des poumons.', img: 'dauphin', qui: 'Une spécialiste des animaux de la mer', quand: 'Ce mois-ci', ailleurs: 'Oui, dans deux encyclopédies', faible: 'rien', dit: 'Une spécialiste le dit, c’est récent, et deux encyclopédies sont d’accord.' },
    { info: 'La piscine rouvre samedi.', img: 'piscine', qui: 'La mairie du village', quand: 'Hier', ailleurs: 'Oui, sur l’affiche de la piscine', faible: 'rien', dit: 'La mairie le dit, c’était hier, et l’affiche dit pareil.' },
    { info: 'Les vers luisants fabriquent leur lumière.', img: 'ver', qui: 'Le musée des insectes', quand: 'Cette année', ailleurs: 'Oui, dans un livre et une revue', faible: 'rien', dit: 'Un musée le dit, c’est récent, et un livre dit pareil.' },
    { info: 'Demain, l’école est fermée à cause de la neige.', img: 'neige', qui: 'La mairie du village', quand: 'Il y a trois ans', ailleurs: 'Oui, dans le journal du village', faible: 'quand', dit: 'Ce message date d’il y a trois ans : ce « demain » est passé depuis longtemps !' },
    { info: 'Le cirque arrive ce soir sur la place.', img: 'cirque', qui: 'Le directeur du cirque', quand: 'L’été dernier', ailleurs: 'Oui, sur une affiche en ville', faible: 'quand', dit: 'Ce message date de l’été dernier. Le cirque est déjà reparti !' },
    { info: 'Le record du monde vient d’être battu !', img: 'coupe', qui: 'Une journaliste de sport', quand: 'Il y a dix ans', ailleurs: 'Oui, dans deux journaux de l’époque', faible: 'quand', dit: 'C’était vrai il y a dix ans. Depuis, tout a pu changer.' },
    { info: 'Un dinosaure vivant nage dans le lac !', img: 'dino', qui: 'La gardienne du lac', quand: 'Ce matin', ailleurs: 'Non, personne d’autre n’en parle', faible: 'ailleurs', dit: 'Une nouvelle aussi énorme serait dans tous les journaux. Personne d’autre n’en parle.' },
    { info: 'Une vache a appris à lire !', img: 'vache', qui: 'Madame Tarin, fermière', quand: 'Cette semaine', ailleurs: 'Non, on ne le trouve nulle part', faible: 'ailleurs', dit: 'On ne trouve cette nouvelle nulle part ailleurs. On n’y croit pas tout de suite.' },
    { info: 'Les biscuits Crocolune sont les meilleurs du monde.', img: 'biscuit', qui: 'La marque qui vend ces biscuits', quand: 'Cette semaine', ailleurs: 'Oui, dans un journal de cuisine', faible: 'qui', dit: 'Celui qui vend les biscuits a envie que tu les achètes. Il ne dira pas de mal !' },
    { info: 'Demain, toute l’école va au zoo.', img: 'ecole', qui: 'Un message sans nom', quand: 'Ce matin', ailleurs: 'Oui, le zoo attend des classes demain', faible: 'qui', dit: 'On ne sait pas qui a écrit. On demande à la maîtresse ou au maître.' },
    { info: 'Les baskets Zoomix sont les plus confortables.', img: 'basket', qui: 'La marque qui vend ces baskets', quand: 'Ce mois-ci', ailleurs: 'Oui, dans un magazine de sport', faible: 'qui', dit: 'La marque veut vendre ses baskets. On écoute plutôt quelqu’un qui ne les vend pas.' }
  ];

  /* 7 ans : les photos truquées. Les zones sont en unités du dessin (160 sur 100) */
  R.photos = [
    { id: 'main', nom: 'La photo de Lina', zones: [
      { z: [94, 14, 28, 32], ok: 1, dit: 'Compte les doigts de cette main : il y en a six ! Les machines se trompent souvent sur les mains.' },
      { z: [54, 14, 36, 32], dit: 'Son visage va bien : deux yeux, un nez, une bouche.' },
      { z: [6, 8, 30, 26], dit: 'Le soleil dans le ciel, c’est normal.' },
      { z: [124, 58, 32, 36], dit: 'Le ballon est bien rond. Rien de bizarre ici.' },
      { z: [52, 54, 40, 34], dit: 'Le pull à rayures est normal.' }] },
    { id: 'ombres', nom: 'La photo de la plage', zones: [
      { z: [86, 78, 38, 21], ok: 1, dit: 'Cette ombre part vers le soleil ! Avec un seul soleil, toutes les ombres vont du même côté.' },
      { z: [42, 78, 42, 21], dit: 'Le soleil est à gauche, cette ombre part à droite : c’est normal.' },
      { z: [4, 4, 28, 28], dit: 'Un seul soleil, c’est normal.' },
      { z: [66, 34, 30, 21], dit: 'Le bateau sur la mer est normal.' },
      { z: [110, 34, 30, 40], dit: 'L’enfant se tient bien. Regarde plutôt par terre.' }] },
    { id: 'reflet', nom: 'La photo du lac', zones: [
      { z: [62, 58, 34, 34], ok: 1, dit: 'Le bateau est rouge, mais son reflet est vert ! L’eau calme montre les mêmes couleurs.' },
      { z: [62, 22, 34, 30], dit: 'Le bateau est normal. Compare-le avec son reflet.' },
      { z: [8, 12, 38, 38], dit: 'La montagne est normale, et son reflet aussi.' },
      { z: [118, 10, 34, 40], dit: 'Le sapin est normal, et son reflet aussi.' }] },
    { id: 'enseigne', nom: 'La photo du magasin', zones: [
      { z: [20, 3, 100, 26], ok: 1, dit: 'Le mot est mal écrit ! Les machines à images mélangent parfois les lettres.' },
      { z: [28, 38, 42, 36], dit: 'Les pains dans la vitrine sont normaux.' },
      { z: [84, 36, 30, 56], dit: 'La porte est normale : une poignée, une vitre.' },
      { z: [122, 46, 32, 46], dit: 'Le petit arbre dans son pot est normal.' }] },
    { id: 'chien', nom: 'La photo du chien', zones: [
      { z: [38, 62, 62, 32], ok: 1, dit: 'Compte les pattes : une, deux, trois, quatre, cinq ! Un chien en a quatre.' },
      { z: [98, 22, 36, 36], dit: 'Sa tête est normale : deux oreilles, un museau.' },
      { z: [12, 26, 26, 30], dit: 'Sa queue est normale : il n’en a qu’une.' },
      { z: [128, 66, 28, 26], dit: 'La gamelle est normale.' }] },
    { id: 'velo', nom: 'La photo du vélo', zones: [
      { z: [98, 48, 42, 42], ok: 1, dit: 'Cette roue est carrée ! Un vélo pareil ne pourrait pas rouler.' },
      { z: [26, 48, 42, 42], dit: 'Cette roue est bien ronde. Regarde l’autre.' },
      { z: [36, 18, 30, 26], dit: 'La selle est à sa place.' },
      { z: [92, 14, 30, 28], dit: 'Le guidon est à sa place.' }] }
  ];
  R.sansdefaut = [
    { img: 'photocadre', txt: 'Cette photo étonnante n’a aucun défaut visible. Est-elle vraie ?', ok: 'On ne sait pas : on cherche d’où elle vient', non: [['Oui, puisqu’elle est jolie', 'Une image inventée peut être très jolie, sans aucun défaut.'], ['Non, toutes les photos sont fausses', 'Beaucoup de photos sont vraies ! On cherche d’où elles viennent.']] },
    { img: 'photocadre', txt: 'Un copain t’envoie la photo d’un requin dans une rue. Que fais-tu d’abord ?', ok: 'Je cherche avec un adulte d’où elle vient', non: [['Je l’envoie à tout le monde', 'Si elle est fausse, tu trompes tout le monde. On vérifie avant de partager.'], ['Je la crois : je la vois !', 'Voir une image ne suffit plus : elle peut être truquée.']] },
    { img: 'photocadre', txt: 'Une machine peut-elle fabriquer la photo d’une personne qui n’existe pas ?', ok: 'Oui, et on peut s’y tromper', non: [['Non, une photo est toujours vraie', 'Des machines fabriquent des images de gens qui n’existent pas.'], ['Oui, mais on le voit toujours', 'Les défauts deviennent rares. On ne les voit pas toujours.']] }
  ];

  /* 7 ans : la page de journal, avec ses publicités */
  R.blocs = [
    { img: 'renard', tag: 'Article', titre: 'Le renard des villes', txt: 'On le voit parfois le soir, près des jardins.', dit: 'C’est un article : il t’apprend quelque chose, il ne vend rien.' },
    { img: 'crepe', tag: 'Recette', titre: 'Les crêpes de Mina', txt: 'De la farine, des œufs, du lait. On mélange !', dit: 'C’est une recette : elle ne te demande pas d’acheter une marque.' },
    { img: 'nuage', tag: 'Météo', titre: 'Demain, de la pluie', txt: 'Pense à prendre un parapluie.', dit: 'C’est la météo : elle ne vend pas de parapluies.' },
    { img: 'puzzle', tag: 'Jeu', titre: 'La devinette du jour', txt: 'Qu’est-ce qui a des dents et ne mord pas ?', dit: 'C’est une devinette, pas une publicité. (Réponse : le peigne !)' },
    { img: 'planete', tag: 'Article', titre: 'Les anneaux de Saturne', txt: 'Ils sont faits de glace et de cailloux.', dit: 'C’est un article : il t’apprend quelque chose, il ne vend rien.' },
    { img: 'livre', tag: 'Article', titre: 'La bibliothèque fête ses 50 ans', txt: 'Gâteau et contes samedi, entrée libre.', dit: 'C’est une nouvelle de la ville. Elle ne vend rien.' },
    { img: 'violon', tag: 'Article', titre: 'Le violon', txt: 'Ses cordes chantent quand l’archet les frotte.', dit: 'C’est un article : il t’apprend quelque chose, il ne vend rien.' },
    { img: 'basket', pub: 1, tag: 'Publicité', titre: 'Baskets Zoomix', txt: 'Cours plus vite que tes copains !', dit: 'Le mot « Publicité » est écrit en petit. Et on te promet beaucoup pour que tu achètes.' },
    { img: 'biscuit', pub: 1, tag: 'Sponsorisé', titre: 'Le goûter des champions', txt: 'Les vrais champions mangent Crocolune.', dit: '« Sponsorisé » veut dire : la marque a payé pour être ici.' },
    { img: 'robot', pub: 1, tag: 'Annonce', titre: 'Robi, le robot rigolo', txt: 'Plus que 2 jours ! Demande-le vite.', dit: '« Annonce », et « demande-le vite » : on te presse pour que tu achètes.' },
    { img: 'gateau', pub: 2, tag: 'Recette', titre: 'Gâteau au Choco-Zoum', txt: 'En partenariat avec Choco-Zoum.', dit: '« En partenariat » : la marque a payé cette recette. C’est de la publicité.' },
    { img: 'cubes', pub: 2, tag: 'Article', titre: 'On a testé les cubes Plok', txt: 'Article payé par Plok. Ils sont géniaux !', dit: '« Article payé par Plok » : la marque a payé pour qu’on en dise du bien.' },
    { img: 'velo', pub: 2, tag: 'Jeu', titre: 'Gagne le vélo Vroumi', txt: 'Offert par Vroumi, en vente partout.', dit: 'Ce jeu sert à parler de la marque Vroumi : c’est de la publicité.' }
  ];
  R.videos = [
    { titre: 'Une vidéo de Tino, joueur célèbre', qui: 'enfantcasque', s: [['Salut les amis !'], ['Aujourd’hui, on construit un château.'], ['Merci à Plok, qui a payé cette vidéo !', 1, 'Tino est payé par la marque. C’est de la publicité.'], ['Regardez ma tour, elle est immense.']], non: 'Ici, Tino raconte son jeu. Cherche où il parle d’une marque.' },
    { titre: 'Une vidéo de Rosa, la cuisinière', qui: 'maman', s: [['Bonjour ! On prépare une soupe.'], ['Coupez les carottes avec un grand.'], ['La marque Miamix m’offre ses légumes pour que j’en parle.', 1, 'Rosa reçoit des cadeaux pour en parler. C’est de la publicité.'], ['Laissez cuire vingt minutes.']], non: 'Ici, Rosa explique sa recette. Cherche où elle parle d’une marque.' },
    { titre: 'Une vidéo de Max, sportif', qui: 'papa', s: [['Voici mon échauffement du matin.'], ['On lève les genoux, doucement.'], ['Avec le code MAX, les baskets Zoomix coûtent moins cher !', 1, 'Un code pour acheter une marque, c’est de la publicité.'], ['Et on boit de l’eau à la fin.']], non: 'Ici, Max parle de sport. Cherche où il veut te faire acheter.' }
  ];

  /* 7 ans : ce qu'on garde pour soi */
  R.secrets = [
    { img: 'etiquette', bac: 'coffre', mot: 'Ton nom de famille', aide: 'Avec ton nom complet, un inconnu peut te retrouver.' },
    { img: 'maison', bac: 'coffre', mot: 'Ton adresse', aide: 'Ton adresse dit où tu dors. On ne la donne pas en ligne.' },
    { img: 'ecole', bac: 'coffre', mot: 'Le nom de ton école', aide: 'Le nom de l’école dit où te trouver chaque jour.' },
    { img: 'photocadre', bac: 'coffre', mot: 'Une photo de toi', aide: 'Une photo envoyée peut être copiée et montrée partout.' },
    { img: 'smartphone', bac: 'coffre', mot: 'Le numéro de tes parents', aide: 'Avec un numéro, n’importe qui peut appeler.' },
    { img: 'cle', bac: 'coffre', mot: 'Ton mot de passe', aide: 'Le mot de passe est une clé. On la garde.' },
    { img: 'reveil', bac: 'coffre', mot: 'L’heure où tu rentres seul', aide: 'Cela dirait à un inconnu quand tu es seul.' },
    { img: 'pinceau', bac: 'dire', mot: 'Ta couleur préférée', aide: 'Des milliers d’enfants aiment cette couleur. Elle ne dit pas qui tu es.' },
    { img: 'dino', bac: 'dire', mot: 'Ton animal préféré', aide: 'Aimer un animal ne dit pas où tu habites. Tu peux le dire.' },
    { img: 'livre', bac: 'dire', mot: 'Le livre que tu adores', aide: 'Beaucoup d’enfants lisent ce livre. Tu peux en parler.' },
    { img: 'mrire', bac: 'dire', mot: 'Une blague', aide: 'Une blague ne dit pas qui tu es. Tu peux la raconter.' },
    { img: 'crepe', bac: 'dire', mot: 'Ton dessert préféré', aide: 'Tout le monde a un dessert préféré. Il ne dit pas qui tu es.' }
  ];
  R.bavards = [
    { titre: 'Nino écrit à un joueur qu’il ne connaît pas', qui: 'tim', s: [['Salut !'], ['J’adore les volcans.'], ['Je m’appelle Nino Valbert.', 1, 'Son nom complet permet de le retrouver. Caché !'], ['Et toi, tu aimes quoi ?'], ['J’habite 12 rue des Tilleuls.', 1, 'Son adresse dit où il dort. Caché !']], non: 'Cette phrase ne dit ni qui il est, ni où il est. Elle peut rester.' },
    { titre: 'Anouk écrit sur un forum de dessin', qui: 'lou', s: [['Voici mon dessin de licorne !'], ['Je suis à l’école des Marronniers.', 1, 'Le nom de l’école dit où la trouver. Caché !'], ['J’ai utilisé des feutres.'], ['Appelez-moi au 01 99 00 12 34.', 1, 'Un numéro, ça se garde. Caché !'], ['Vous préférez le bleu ou le rose ?']], non: 'Cette phrase ne dit ni qui elle est, ni où elle est. Elle peut rester.' },
    { titre: 'Ilyès répond à un inconnu dans un jeu', qui: 'sam', s: [['Bien joué !'], ['Je préfère le niveau de glace.'], ['Tous les mardis, je rentre seul à 17 heures.', 1, 'Un inconnu saurait quand il est seul. Caché !'], ['Mon mot de passe est banane-rigolote.', 1, 'Un mot de passe est secret. Il doit en changer, avec un adulte !'], ['On refait une partie ?']], non: 'Cette phrase ne dit ni qui il est, ni où il est. Elle peut rester.' },
    { titre: 'Jade commente une vidéo de chats', qui: 'zoe', s: [['Trop drôle, ce chat !'], ['Je joue au foot au club de Valjoli.', 1, 'Son club dit où la trouver chaque semaine. Caché !'], ['Le mien dort tout le temps.'], ['Voici ma photo devant ma maison.', 1, 'Cette photo montre son visage et où elle habite. Caché !'], ['J’en veux un autre !']], non: 'Cette phrase ne dit ni qui elle est, ni où elle est. Elle peut rester.' }
  ];

  /* 7 ans : les pièces du mot de passe (mots inventés ou tirés au hasard, jamais ceux de l'enfant) */
  R.pieces = [
    { img: 'dtortue', mot: 'tortue', ok: 1 }, { img: 'violon', mot: 'violon', ok: 1 }, { img: 'nuage', mot: 'nuage', ok: 1 }, { img: 'crepe', mot: 'crêpe', ok: 1 },
    { img: 'fusee', mot: 'fusée', ok: 1 }, { img: 'botte', mot: 'botte', ok: 1 }, { img: 'zouf', mot: 'zoufli', ok: 1 }, { img: 'blop', mot: 'blopou', ok: 1 }, { img: 'cactus', mot: 'cactus', ok: 1 }, { img: 'parapluie', mot: 'parapluie', ok: 1 },
    { img: 'etiquette', mot: 'ton prénom', aide: 'Ton prénom, tout le monde le connaît. C’est la première chose qu’on essaie.' },
    { img: 'chiffres', mot: '1234', aide: '1234 est un des codes les plus utilisés du monde. Tout le monde l’essaie !' },
    { img: 'gateau', mot: 'ta date de naissance', aide: 'Tes copains connaissent ton anniversaire. C’est trop facile.' },
    { img: 'chat', mot: 'le nom de ton chat', aide: 'Ceux qui te connaissent savent comment s’appelle ton chat.' },
    { img: 'cadenas', mot: 'motdepasse', aide: 'Beaucoup de gens écrivent « motdepasse ». C’est vite deviné !' },
    { img: 'ecole', mot: 'le nom de ton école', aide: 'Toute la classe connaît le nom de l’école.' }
  ];
  R.solides = [
    { ok: 'lama-tambour-fusée-mousse', non: [['0000', 'Quatre zéros : c’est un des tout premiers essais.'], ['minou', 'Un seul mot connu, c’est court et vite deviné.']] },
    { ok: 'crabe-zoufli-échelle-citron', non: [['123456', 'Des chiffres qui se suivent : tout le monde y pense.'], ['Léa2019', 'Un prénom et une année : tes copains peuvent deviner.']] },
    { ok: 'pinceau-blopou-hibou-valise', non: [['azerty', 'Ce sont les premières lettres du clavier. Très connu !'], ['soleil', 'Un seul mot connu, c’est court et vite deviné.']] }
  ];
  R.aqui = [
    { img: 'maman', bac: 'oui', mot: 'Ta maman, à la maison', aide: 'Tes parents peuvent le connaître : ils t’aident et te protègent.' },
    { img: 'papa', bac: 'oui', mot: 'Ton papa, à la maison', aide: 'Tes parents peuvent le connaître : ils t’aident et te protègent.' },
    { img: 'sam', bac: 'non', mot: 'Ton meilleur copain', aide: 'Même un très bon copain n’en a pas besoin. Il pourrait le répéter.' },
    { img: 'enfantcasque', bac: 'non', mot: 'Un joueur de ton équipe', aide: 'Tu ne sais pas vraiment qui il est. C’est non.' },
    { img: 'cadeau', bac: 'non', mot: 'Une fenêtre qui promet un cadeau', aide: 'C’est un piège : un vrai cadeau ne demande pas ta clé.' },
    { img: 'enveloppe', bac: 'non', mot: 'Un message signé « le chef du jeu »', aide: 'Un vrai jeu ne demande jamais ton mot de passe par message.' },
    { img: 'zoe', bac: 'non', mot: 'Ta cousine', aide: 'On peut aimer très fort sa cousine et garder son secret.' }
  ];

  /* 7 ans : les cadeaux pièges */
  R.pieges = [
    { titre: 'Un message arrive', qui: 'cadeau', s: [['Bonjour !'], ['Tu as gagné une console !', 1, 'Gagner sans avoir joué ? C’est l’appât du piège.'], ['Vite, il reste 2 minutes !', 1, 'On te presse pour que tu ne réfléchisses pas.'], ['Bonne journée.'], ['Écris ici ton mot de passe.', 1, 'Un vrai cadeau ne demande jamais un mot de passe.']], non: 'Cette phrase est simplement polie. Cherche celles qui poussent au piège.' },
    { titre: 'Une fenêtre s’ouvre dans un jeu', qui: 'coffre', s: [['Coucou, joueur !'], ['1 000 pièces d’or gratuites !', 1, 'Un trésor pour rien : c’est l’appât du piège.'], ['Donne le numéro de carte de tes parents.', 1, 'La carte des parents sert à payer. On ne la donne jamais.'], ['Ne le dis à personne !', 1, 'Un secret à cacher aux parents, c’est un signe de piège.'], ['À bientôt dans le jeu.']], non: 'Cette phrase est simplement polie. Cherche celles qui poussent au piège.' },
    { titre: 'Un inconnu écrit', qui: 'inconnu', s: [['Bonjour, je dessine aussi.'], ['J’ai un chiot à te donner.', 1, 'Un inconnu qui offre un cadeau : on en parle à un adulte.'], ['Envoie-moi ton adresse.', 1, 'Ton adresse ne se donne pas à un inconnu.'], ['Surtout, n’en parle pas chez toi.', 1, 'Un secret à cacher aux parents, c’est un signe de piège.'], ['Il fait beau aujourd’hui.']], non: 'Cette phrase ne demande rien. Mais un inconnu qui écrit, on en parle à un adulte. Cherche les trois pièges.' }
  ];
  R.courrier = [
    { img: 'mamie', bac: 'normal', mot: 'Mamie : « Merci pour ta carte ! »', aide: 'C’est mamie, tu la connais, et elle ne te demande rien.' },
    { img: 'ecole', bac: 'normal', mot: 'La maîtresse : « Demain, prenez vos bottes. »', aide: 'Tu la connais, et ce message est normal pour une sortie.' },
    { img: 'livre', bac: 'normal', mot: 'La bibliothèque : « Le livre réservé est arrivé. »', aide: 'La famille a réservé ce livre. On ne te demande rien de secret.' },
    { img: 'gateau', bac: 'normal', mot: 'Ta cousine : « On fait un gâteau dimanche ? »', aide: 'Tu la connais, et elle t’invite avec la famille.' },
    { img: 'cadeau', bac: 'piege', mot: '« Bravo ! Tu es notre millionième visiteur ! »', aide: 'Un cadeau pour rien, sans avoir joué : c’est un piège.' },
    { img: 'cle', bac: 'piege', mot: '« Ton jeu va fermer. Donne ton mot de passe ! »', aide: 'On te fait peur et on demande ta clé : c’est un piège.' },
    { img: 'smartphone', bac: 'piege', mot: '« Envoie ce message à 10 amis ou malheur ! »', aide: 'Il n’y aura pas de malheur. Ces messages font peur exprès : montre-les à un adulte.' },
    { img: 'panier', bac: 'piege', mot: '« Baskets à 1 euro, encore 3 minutes ! »', aide: 'Un prix trop beau et on te presse : c’est un piège.' }
  ];
  R.quefaire = [
    { img: 'cadeau', txt: 'Une fenêtre crie : « Tu as gagné ! » Que fais-tu ?', ok: 'Je ne touche pas et je montre à un adulte', non: [['Je clique vite avant la fin', 'C’est ce que veut le piège : que tu te presses.'], ['Je donne juste mon prénom', 'Même un petit renseignement aide celui qui a posé le piège.']] },
    { img: 'cadeau', txt: 'Oups, tu as cliqué sur un piège. Que fais-tu ?', ok: 'J’en parle tout de suite à un adulte', non: [['Je le cache pour ne pas être grondé', 'Tout le monde peut se tromper. Plus on en parle tôt, plus c’est facile à réparer.'], ['Je clique encore pour voir', 'Chaque clic peut ouvrir un autre piège.']] },
    { img: 'enveloppe', txt: 'Un message dit : « Ne le dis pas à tes parents. » Que fais-tu ?', ok: 'Je le dis à mes parents', non: [['Je garde le secret', 'Un secret qui met mal à l’aise se raconte à un adulte.'], ['Je réponds pour demander pourquoi', 'Répondre continue le piège. On montre d’abord à un adulte.']] }
  ];

  /* 7 ans : la machine sûre d'elle. preuve : ce qu'on peut vérifier ici même */
  R.robot = [
    { img: 'pieuvre', dit: 'La pieuvre a six bras. J’en suis sûr !', preuve: 'Compte les bras sur l’image.', vrai: false, pourquoi: 'La pieuvre a huit bras. La machine parlait bien, mais elle se trompait.' },
    { img: 'araignee', dit: 'L’araignée a huit pattes. J’en suis sûr !', preuve: 'Compte les pattes sur l’image.', vrai: true, pourquoi: 'C’est juste : huit pattes. Une machine peut avoir raison ; toi, tu as vérifié.' },
    { img: 'pommes', dit: 'Il y a neuf pommes. J’en suis sûr !', preuve: 'Compte les pommes.', vrai: false, pourquoi: 'Il y en a sept. Compter soi-même, c’est vérifier.' },
    { img: 'baleine', dit: 'La baleine est un poisson. J’en suis sûr !', preuve: 'Le livre dit : « La baleine respire de l’air et allaite son petit. C’est un mammifère. »', vrai: false, pourquoi: 'La baleine est un mammifère. Le livre et la machine n’étaient pas d’accord : tu as bien lu.' },
    { img: 'manchot', dit: 'Le manchot vole très haut. J’en suis sûr !', preuve: 'Le livre dit : « Le manchot ne vole pas. Il nage avec ses ailes. »', vrai: false, pourquoi: 'Le manchot ne vole pas. Parler avec assurance ne rend pas une phrase vraie.' },
    { img: 'soleil', dit: 'Le Soleil est une étoile. J’en suis sûr !', preuve: 'Le livre dit : « Le Soleil est l’étoile la plus proche de la Terre. »', vrai: true, pourquoi: 'C’est juste, le livre le confirme.' },
    { img: 'calendrier', dit: 'Une semaine a huit jours. J’en suis sûr !', preuve: 'Compte les cases de la semaine.', vrai: false, pourquoi: 'Une semaine a sept jours. Tu as vérifié en comptant.' },
    { img: 'papillon', dit: 'Le papillon était d’abord une chenille. J’en suis sûr !', preuve: 'Le livre dit : « La chenille se transforme en papillon. »', vrai: true, pourquoi: 'C’est juste, le livre le confirme.' }
  ];
  R.robotconseil = [
    { img: 'robot', txt: 'Une machine répond à ta question pour l’exposé. Que fais-tu ?', ok: 'Je vérifie dans un livre ou un site sérieux', non: [['Je recopie tout : elle a l’air sûre', 'Elle a toujours l’air sûre, même quand elle se trompe.'], ['Je pose la même question dix fois', 'Elle peut répéter dix fois la même erreur.']] },
    { img: 'robot', txt: 'Pourquoi une machine qui parle peut-elle dire une bêtise ?', ok: 'Elle devine des mots qui vont bien ensemble', non: [['Elle ment pour s’amuser', 'Une machine ne s’amuse pas. Elle assemble des mots, et parfois c’est faux.'], ['Elle est fatiguée', 'Une machine n’est pas fatiguée. Elle assemble des mots, et parfois c’est faux.']] },
    { img: 'robot', txt: 'Tu as mal au ventre. Une machine te conseille un remède. Que fais-tu ?', ok: 'J’en parle à un adulte', non: [['Je prends le remède', 'Jamais de remède sans un adulte. La machine peut se tromper.'], ['Je demande à une autre machine', 'Elle peut se tromper aussi. Pour la santé, on parle à un adulte.']] }
  ];

  /* 7 ans : quand quelqu'un est méchant */
  R.reagir = [
    { img: 'maman', bac: 'aide', mot: 'En parler à un adulte de confiance', aide: 'Un adulte peut agir. En parler, ce n’est pas rapporter : c’est se protéger.' },
    { img: 'photo', bac: 'aide', mot: 'Garder les messages pour les montrer', aide: 'Les messages gardés montrent ce qui s’est passé. Ils aident l’adulte.' },
    { img: 'mcalin', bac: 'aide', mot: 'Dire au copain visé : « Je suis avec toi »', aide: 'Celui qui est visé se sent moins seul. Cela aide beaucoup.' },
    { img: 'cadenas', bac: 'aide', mot: 'Bloquer la personne avec un adulte', aide: 'Quand elle est bloquée, ses messages n’arrivent plus.' },
    { img: 'mtape', bac: 'pire', mot: 'Répondre encore plus méchamment', aide: 'La dispute grossit, et celui qui embête a gagné ce qu’il voulait.' },
    { img: 'mrire', bac: 'pire', mot: 'Envoyer la moquerie aux autres', aide: 'Plus elle circule, plus elle fait mal.' },
    { img: 'mseul', bac: 'pire', mot: 'Garder ça pour soi et rester triste', aide: 'Seul, c’est trop lourd. Un adulte est là pour ça.' },
    { img: 'mlangue', bac: 'pire', mot: 'Mettre un pouce sous la moquerie', aide: 'Ce pouce encourage celui qui se moque.' }
  ];
  R.temoin = [
    { img: 'etriste', txt: 'Dans un groupe, on se moque de Sam. Tu le vois. Que fais-tu ?', ok: 'Je le soutiens et je préviens un adulte', non: [['Je ne dis rien, ce n’est pas moi', 'Se taire laisse Sam tout seul. Un mot à un adulte peut tout changer.'], ['Je ris avec les autres', 'Rire avec eux fait encore plus mal à Sam.']] },
    { img: 'etriste', txt: 'Un joueur t’écrit des méchancetés. De qui est-ce la faute ?', ok: 'De celui qui écrit les méchancetés', non: [['De moi, j’ai mal joué', 'Mal jouer n’est pas une faute. Personne n’a le droit de t’insulter.'], ['De personne, c’est internet', 'Derrière l’écran, il y a une personne, et les mêmes règles qu’à l’école.']] },
    { img: 'etriste', txt: 'Tu as écrit un mot méchant, et tu le regrettes. Que fais-tu ?', ok: 'Je l’efface et je demande pardon', non: [['Je fais comme si de rien n’était', 'L’autre a encore de la peine. Demander pardon aide à réparer.'], ['Je dis que c’était une blague', 'Si l’autre a mal, ce n’est pas une blague pour lui.']] }
  ];

  /* ═════════ LES MISSIONS ═════════ */
  var B = {
    vrai: [{ id: 'vrai', img: 'cadre', mot: 'Il existe' }, { id: 'dessin', img: 'pinceau', mot: 'Inventé' }],
    gentil: [{ id: 'gentil', img: 'boite', mot: 'Gentil' }, { id: 'pas', img: 'corbeille', mot: 'Pas gentil' }],
    demander: [{ id: 'seul', img: 'pouce', mot: 'Je peux' }, { id: 'grand', img: 'cloche', mot: 'Je demande' }],
    ecran: [{ id: 'ecran', img: 'tablette', mot: 'Écran' }, { id: 'sans', img: 'soleil', mot: 'Sans écran' }],
    coffre: [{ id: 'coffre', img: 'coffre', mot: 'Je le garde pour moi' }, { id: 'dire', img: 'bulle', mot: 'Je peux le dire' }],
    aqui: [{ id: 'oui', img: 'cle', mot: 'Oui, je peux le dire' }, { id: 'non', img: 'cadenas', mot: 'Non, c’est secret' }],
    courrier: [{ id: 'normal', img: 'boite', mot: 'Message normal' }, { id: 'piege', img: 'hamecon', mot: 'Piège !' }],
    reagir: [{ id: 'aide', img: 'coeur', mot: 'Ça aide' }, { id: 'pire', img: 'orage', mot: 'Ça empire' }]
  };

  M.MISSIONS[4] = [
    { id: 'machines', nom: 'À quoi ça sert ?', ico: 'photo', teinte: '#ff8a65', retenir: 'Chaque machine a son travail.',
      parents: { mot: 'Votre enfant a relié des appareils à leur usage. Montrez-lui les vôtres, et dites à voix haute ce que vous faites avec.', question: 'Dans notre maison, quelle machine sert à parler à quelqu’un de loin ?' },
      manches: [
        { t: 'poser', quoi: 'machines', n: 2, txt: 'Donne à chacun la bonne machine.', savoir: 'Bravo ! Chaque machine a son travail.' },
        { t: 'poser', quoi: 'machines', n: 3, txt: 'Qui a besoin de quoi ?', savoir: 'Bravo ! Une machine, c’est un outil. On choisit celui qui aide.' },
        { t: 'poser', quoi: 'machines', n: 3, txt: 'Encore trois amis à aider !', savoir: 'Bravo ! On prend la machine, on s’en sert, puis on la range.' }] },
    { id: 'cable', nom: 'Suis le câble', ico: 'cable', teinte: '#4fc3c7', retenir: 'Les messages voyagent dans des câbles, ou dans l’air avec des antennes.',
      parents: { mot: 'Un message suit un vrai chemin : la box, des câbles, parfois une antenne. Cherchez ensemble la box et ses fils, sans les toucher.', question: 'Si on suivait le fil de notre box, où irait-il ?' },
      manches: [
        { t: 'reseau', quoi: 'cables', txt: 'Hou-hou ! Emmène la chouette jusqu’à la maison au bout du câble.', savoir: 'Le message est arrivé ! Il a suivi le câble.' },
        { t: 'reseau', quoi: 'cablescoupes', txt: 'Un câble est coupé. Trouve l’autre chemin !', savoir: 'Bravo ! Un câble coupé ? Le message prend un autre chemin.' },
        { t: 'reseau', quoi: 'ondes', txt: 'Le bateau n’a pas de câble. Passe par les antennes !', savoir: 'Les antennes envoient le message dans l’air, sans fil.' }] },
    { id: 'adresse', nom: 'La bonne maison', ico: 'enveloppe', teinte: '#ffca4f', retenir: 'Pour arriver au bon endroit, un message a besoin d’une adresse.',
      parents: { mot: 'Chaque lettre va à la maison qui porte le même signe. Sur internet aussi, chaque machine a une adresse.', question: 'Comment le facteur sait-il où mettre nos lettres ?' },
      manches: [
        { t: 'poser', quoi: 'adresses', n: 3, mode: 'signe', txt: 'Porte chaque lettre à la maison qui a le même signe.', savoir: 'Bravo ! Le signe, c’est l’adresse.' },
        { t: 'poser', quoi: 'adresses', n: 3, mode: 'double', txt: 'Regarde bien le signe et la couleur !', savoir: 'Bravo ! Chaque adresse mène à une seule maison.' },
        { t: 'poser', quoi: 'adresses', n: 4, mode: 'double', txt: 'Quatre lettres pour quatre maisons. Regarde bien !', savoir: 'Toutes les lettres sont arrivées. Quel facteur !' }] },
    { id: 'fenetre', nom: 'La fenêtre surprise', ico: 'cloche', teinte: '#f2789f', retenir: 'Quelque chose s’ouvre et je ne sais pas ce que c’est ? J’appelle un grand.',
      parents: { mot: 'Le bon réflexe à 4 ans : ne pas toucher, et appeler. Remerciez votre enfant chaque fois qu’il vient vous montrer, même pour rien.', question: 'Quel mot dis-tu pour m’appeler quand une fenêtre s’ouvre ?' },
      manches: [
        { t: 'fenetre', n: 1, etoiles: 4, txt: 'Attrape les étoiles ! Si une fenêtre s’ouvre, sonne la cloche.', savoir: 'Bravo ! Tu as appelé un grand avant de toucher.' },
        { t: 'fenetre', n: 2, etoiles: 6, txt: 'Encore des étoiles. Attention aux fenêtres surprises !', savoir: 'Bravo ! Un grand a fermé la fenêtre, et on rejoue.' },
        { t: 'tri', quoi: 'demander', bacs: B.demander, n: 4, txt: 'Je peux tout seul, ou je demande à un grand ?', savoir: 'Quand on ne sait pas, on demande. C’est très malin !' }] },
    { id: 'vrai', nom: 'Vrai ou inventé ?', ico: 'dours', teinte: '#8ccf6b', retenir: 'Sur un écran, on voit des choses qui existent et des choses inventées.',
      parents: { mot: 'Votre enfant sépare la photo du dessin. (Dans ce jeu, même les photos sont peintes !) Refaites-le avec un livre ou un film.', question: 'Dans ton histoire préférée, qu’est-ce qui n’existe pas en vrai ?' },
      manches: [
        { t: 'tri', quoi: 'animaux', bacs: B.vrai, n: 4, txt: 'Cet animal existe, ou il est inventé ?', savoir: 'Bravo ! Un dessin peut tout inventer. Les vrais chats ne conduisent pas !' },
        { t: 'tri', quoi: 'animaux', bacs: B.vrai, n: 5, txt: 'Encore ! Il existe, ou il est inventé ?', savoir: 'Tu as l’œil ! On peut dessiner ce qui existe, et ce qui n’existe pas.' },
        { t: 'quiestvrai', txt: 'Lequel peut vivre pour de vrai ?', savoir: 'Oui ! Celui-là existe. Les autres sont inventés pour rire.' }] },
    { id: 'gentil', nom: 'Les mots doux', ico: 'coeur', teinte: '#ff7b7b', retenir: 'Un message arrive chez une vraie personne. On envoie des mots gentils.',
      parents: { mot: 'Un message écrit ne montre pas la tête de celui qui le lit. Dictez ensemble un mot gentil à quelqu’un de la famille.', question: 'Quel message te ferait plaisir aujourd’hui ?' },
      manches: [
        { t: 'tri', quoi: 'gentils', bacs: B.gentil, n: 4, txt: 'Mets les mots gentils dans la boîte aux lettres.', savoir: 'Les mots gentils partent. Les autres vont à la corbeille !' },
        { t: 'tri', quoi: 'gentils', bacs: B.gentil, n: 5, txt: 'Encore du courrier ! Gentil, ou pas gentil ?', savoir: 'Bravo ! Avant d’envoyer, on pense à celui qui va lire.' },
        { t: 'choix', quoi: 'reconforts', txt: '', savoir: 'Quel joli message ! Il fait du bien.' }] },
    { id: 'pause', nom: 'La pause des yeux', ico: 'oeil', teinte: '#9d8df1', retenir: 'Après l’écran, les yeux regardent loin et le corps bouge.',
      parents: { mot: 'À 4 ans, les écrans se regardent peu de temps et avec un adulte, jamais pendant les repas ni avant de dormir. Prévenez avant la fin : « encore un, et on range ».', question: 'Qu’est-ce qu’on aime faire ensemble sans écran ?' },
      manches: [
        { t: 'gestes', suite: ['etire', 'loin', 'secoue'], txt: 'C’est la pause ! Fais comme la chouette.', savoir: 'Ah, ça fait du bien ! Tes yeux et ton corps disent merci.' },
        { t: 'tri', quoi: 'ecrans', bacs: B.ecran, n: 5, txt: 'Avec un écran, ou sans écran ?', savoir: 'Bravo ! Il y a mille jeux sans écran.' },
        { t: 'poser', quoi: 'coucher', n: 4, txt: 'C’est le soir. Range chaque chose à sa place.', savoir: 'Les machines dorment dans leur panier. Bonne nuit !' }] },
    { id: 'peur', nom: 'Une image fait peur', ico: 'lune', teinte: '#5f8ee8', retenir: 'Une image me fait peur ? Je retourne l’écran et j’appelle un grand.',
      parents: { mot: 'Une image effrayante arrive parfois par hasard. Accueillez d’abord l’émotion, sans gronder : votre enfant reviendra vous voir la prochaine fois.', question: 'À qui peux-tu aller faire un câlin si une image te fait peur ?' },
      manches: [
        { t: 'gestes', suite: ['retourne', 'souffle', 'sonne'], txt: 'Oh, une image qui fait peur ! Que faire ?', savoir: 'C’est fini. Ce n’était qu’une image, et un grand est là.' },
        { t: 'maison', n: 4, txt: 'Trouve un grand dans la maison !', savoir: 'Bravo ! Un grand est toujours content d’aider.' },
        { t: 'ordre', quoi: 'peur', txt: 'Que fait-on d’abord ? Touche les images dans l’ordre.', savoir: 'On retourne l’écran, on appelle un grand, on se fait un câlin.' }] },
    { id: 'tournee', nom: 'La grande tournée', ico: 'chouette', teinte: '#ffb14a', retenir: 'Je connais les machines, et je demande à un grand quand je ne sais pas.',
      parents: { mot: 'Cette dernière mission reprend tout. Demandez à votre enfant de vous apprendre ce qu’il sait : c’est lui le facteur !', question: 'Qu’est-ce que la chouette t’a appris de plus utile ?' },
      manches: [
        { t: 'reseau', quoi: 'cablescoupes', txt: 'Dernière tournée ! Trouve le bon chemin.', savoir: 'Le message est passé, bravo !' },
        { t: 'fenetre', n: 2, etoiles: 6, txt: 'Attrape les étoiles. Et si une fenêtre s’ouvre ?', savoir: 'Tu as sonné la cloche. Quel bon réflexe !' },
        { t: 'maison', n: 6, txt: 'Où est le grand qui peut aider ?', savoir: 'Trouvé ! Un grand peut toujours aider.' },
        { t: 'poser', quoi: 'adresses', n: 4, mode: 'double', txt: 'Et maintenant, tout le courrier !', savoir: 'Toute la ville a son courrier. Merci, facteur !' }] }
  ];

  M.MISSIONS[7] = [
    { id: 'paquets', nom: 'Le message en paquets', ico: 'paquet', teinte: '#ff8a65', retenir: 'Un message est découpé en paquets numérotés. À l’arrivée, on les remet dans l’ordre.',
      parents: { mot: 'C’est vraiment ainsi que voyagent les données : en petits paquets numérotés, qui peuvent prendre des routes différentes et être renvoyés s’ils se perdent.', question: 'Pourquoi est-il plus pratique d’envoyer de petits paquets qu’un énorme colis ?' },
      manches: [
        { t: 'paquets', n: 5, txt: 'Les paquets sont arrivés en désordre. Remets-les dans l’ordre des numéros.', savoir: 'Le message est complet ! Chaque paquet porte un numéro pour retrouver sa place.' },
        { t: 'manque', n: 7, txt: 'Un paquet s’est perdu en route ! Lequel faut-il redemander ?', savoir: 'Quand un paquet se perd, l’ordinateur demande qu’on le renvoie.' },
        { t: 'duo', txt: 'Deux messages sont mélangés ! Regarde pour qui est le paquet, puis son numéro.', savoir: 'Chaque paquet porte une adresse et un numéro. Voilà pourquoi rien ne se mélange.' }] },
    { id: 'reseau', nom: 'La ville en réseau', ico: 'reseau', teinte: '#4fc3c7', retenir: 'Internet est un grand réseau : des machines reliées, avec plusieurs chemins possibles.',
      parents: { mot: 'Internet est un réseau de réseaux. Une page demandée voyage jusqu’à un serveur, puis revient. Presque tout ce qui passe d’un continent à l’autre suit des câbles sous-marins.', question: 'Quand on regarde un film en ligne, d’où viennent les images ?' },
      manches: [
        { t: 'reseau', quoi: 'reseaux', court: 1, txt: 'Va jusqu’au serveur en passant par le moins de relais possible. Un câble est coupé !', savoir: 'Ta demande est arrivée au serveur, et la page revient par le réseau.' },
        { t: 'reseau', quoi: 'pannes', court: 1, txt: 'Passe encore par le moins de relais possible. Mais attention, un orage arrive…', savoir: 'Une panne ? Le réseau trouve une autre route. C’est sa grande force.' },
        { t: 'poser', quoi: 'reseaumots', n: 4, txt: 'Associe chaque mot à son explication.', savoir: 'Box, antennes, câbles, serveurs : ensemble, ils forment le réseau.' }] },
    { id: 'chercher', nom: 'Les bons mots', ico: 'loupe', teinte: '#ffca4f', retenir: 'Pour bien chercher, on choisit deux ou trois mots précis.',
      parents: { mot: 'Bien chercher, c’est choisir des mots précis puis lire plusieurs résultats, pas seulement le premier. À cet âge, on cherche à deux.', question: 'Quels mots écririons-nous pour savoir pourquoi le ciel est bleu ?' },
      manches: [
        { t: 'mots', txt: 'Choisis les trois mots qui aident le plus à trouver.', savoir: '' },
        { t: 'mots', txt: 'Nouvelle question ! Garde seulement les trois mots utiles.', savoir: '' },
        { t: 'choix', quoi: 'doubles', txt: '', savoir: 'Un mot peut avoir deux sens. Un mot de plus, et la machine comprend.' }] },
    { id: 'verifier', nom: 'L’enquête', ico: 'carnet', teinte: '#8ccf6b', retenir: 'Avant de croire : qui le dit ? Quand ? Est-ce dit ailleurs ?',
      parents: { mot: 'Trois questions simples suffisent pour commencer. Attention : dix messages qui recopient la même source ne font qu’une seule source.', question: 'Quelle nouvelle entendue cette semaine pourrions-nous vérifier ensemble ?' },
      manches: [
        { t: 'enquete', txt: 'Ouvre les trois indices. Lequel cloche ?', savoir: '' },
        { t: 'enquete', txt: 'Nouvelle enquête. Un indice cloche, ou tout va bien ?', savoir: '' },
        { t: 'enquete', txt: 'Dernière enquête. Prends ton temps.', savoir: '' }] },
    { id: 'photo', nom: 'Le labo photo', ico: 'photo', teinte: '#f2789f', retenir: 'Une photo peut être truquée, ou inventée par une machine. On cherche d’où elle vient.',
      parents: { mot: 'Les défauts visibles (mains, ombres, lettres) deviennent rares. Le plus sûr est de chercher l’origine de l’image : qui l’a prise, où et quand.', question: 'As-tu déjà vu une image incroyable ? Comment savoir si elle est vraie ?' },
      manches: [
        { t: 'photo', txt: 'Cette photo est truquée. Touche ce qui est impossible.', savoir: 'Bien vu ! Quelqu’un, ou une machine, a changé cette image.' },
        { t: 'photo', txt: 'Encore une photo truquée. Où est l’erreur ?', savoir: 'Bien vu ! Ombres, mains, reflets, lettres : on regarde les détails.' },
        { t: 'choix', quoi: 'sansdefaut', txt: '', savoir: 'Les défauts ne se voient pas toujours. On cherche qui a fait l’image.' }] },
    { id: 'pub', nom: 'La chasse aux pubs', ico: 'megaphone', teinte: '#ffa24a', retenir: 'Une publicité est payée pour donner envie d’acheter. Un petit mot l’indique souvent.',
      parents: { mot: 'La loi demande que la publicité soit signalée, mais les mots sont petits : « annonce », « sponsorisé », « en partenariat ». Cherchez-les ensemble.', question: 'Quelle publicité t’a déjà donné envie de quelque chose ? Comment a-t-elle fait ?' },
      manches: [
        { t: 'page', pubs: 2, dur: 0, n: 6, txt: 'Deux publicités se cachent dans cette page. Touche-les.', savoir: '« Publicité », « Annonce », « Sponsorisé » : trois mots pour dire « c’est payé ».' },
        { t: 'page', pubs: 3, dur: 1, n: 6, txt: 'Trois publicités, et elles se déguisent ! Lis les petites lignes.', savoir: 'Une publicité peut ressembler à une recette, à un jeu ou à un article.' },
        { t: 'texte', quoi: 'videos', mode: 'pub', txt: 'Où se cache la publicité dans cette vidéo ? Touche la phrase.', savoir: 'Une personne qu’on aime bien peut aussi être payée pour parler d’une marque.' }] },
    { id: 'secrets', nom: 'Le coffre à secrets', ico: 'coffre', teinte: '#5f8ee8', retenir: 'Nom, adresse, école, photo : je ne les donne jamais sans l’accord de mes parents.',
      parents: { mot: 'La règle simple : si l’information dit qui je suis ou où me trouver, je demande à un parent d’abord. Un surnom suffit pour jouer.', question: 'Quel surnom rigolo pourrais-tu utiliser dans un jeu, sans dire ton vrai nom ?' },
      manches: [
        { t: 'tri', quoi: 'secrets', bacs: B.coffre, n: 6, txt: 'Un joueur inconnu te pose des questions. Que peux-tu lui dire ?', savoir: 'Ce qui dit qui tu es, ou où tu es, reste dans le coffre. Un inconnu insiste ? Préviens un adulte.' },
        { t: 'texte', quoi: 'bavards', mode: 'cacher', txt: 'Ce message en dit trop. Touche les deux phrases à cacher.', savoir: 'On peut discuter de ce qu’on aime sans dire qui on est.' },
        { t: 'texte', quoi: 'bavards', mode: 'cacher', txt: 'Encore un message trop bavard. Cache deux phrases.', savoir: 'Relire avant d’envoyer : c’est le réflexe des malins.' }] },
    { id: 'motdepasse', nom: 'La clé secrète', ico: 'cle', teinte: '#9d8df1', retenir: 'Un bon mot de passe est long et secret, sauf pour mes parents.',
      parents: { mot: 'Plusieurs mots tirés au hasard font une clé longue et facile à retenir. Prenez-en une différente pour chaque compte important. Ici, l’enfant n’écrit jamais de vrai mot de passe.', question: 'Où rangeons-nous les mots de passe de la famille ?' },
      manches: [
        { t: 'passe', n: 4, txt: 'Fabrique une clé solide avec quatre pièces que personne ne peut deviner.', savoir: 'Quatre mots au hasard : c’est long, et très difficile à deviner.' },
        { t: 'solide', txt: 'Quel mot de passe est le plus difficile à deviner ?', savoir: 'Le plus long, avec des mots qui n’ont rien à voir entre eux.' },
        { t: 'tri', quoi: 'aqui', bacs: B.aqui, n: 5, txt: 'Qui peut connaître ton mot de passe ?', savoir: 'Tes parents, oui. Les autres, non, même très gentils.' }] },
    { id: 'cadeaux', nom: 'Les cadeaux pièges', ico: 'cadeau', teinte: '#ff7b7b', retenir: 'Trop beau, trop pressé, trop secret ? C’est un piège : je montre à un adulte.',
      parents: { mot: 'Les pièges visent aussi les adultes. Dites à votre enfant qu’il ne sera pas grondé s’il a cliqué : prévenir vite, c’est ce qui aide.', question: 'Pourquoi un piège dit-il toujours « vite » ?' },
      manches: [
        { t: 'texte', quoi: 'pieges', mode: 'piege', txt: 'C’est un piège ! Touche les trois phrases qui le trahissent.', savoir: 'Trop beau, trop pressé, trop curieux, trop secret : c’est un piège. Je le montre à un adulte.' },
        { t: 'tri', quoi: 'courrier', bacs: B.courrier, n: 6, txt: 'Trie le courrier : message normal, ou piège ?', savoir: 'Bravo ! Un piège, on n’y répond pas, et on le montre à un adulte.' },
        { t: 'choix', quoi: 'quefaire', txt: '', savoir: 'On ne touche pas, on montre. Et si on s’est trompé, on le dit.' }] },
    { id: 'robot', nom: 'La machine sûre d’elle', ico: 'robot', teinte: '#4fb0e8', retenir: 'Une machine peut se tromper avec beaucoup d’assurance. C’est à nous de vérifier.',
      parents: { mot: 'Les robots qui parlent composent des phrases probables. Ils peuvent affirmer une erreur sur un ton très sûr. Prenez l’habitude de demander : « où peut-on vérifier ? »', question: 'Et nous, nous arrive-t-il d’être sûrs et de nous tromper ?' },
      manches: [
        { t: 'robot', txt: 'La machine a-t-elle raison ? Vérifie avant de répondre.', savoir: '' },
        { t: 'robot', txt: 'Elle recommence, toujours très sûre d’elle. Vérifie !', savoir: '' },
        { t: 'robot', txt: 'Encore une phrase. Vrai, ou faux ?', savoir: '' },
        { t: 'choix', quoi: 'robotconseil', txt: '', savoir: 'La machine propose, et toi, tu vérifies.' }] },
    { id: 'mechant', nom: 'Si on m’embête', ico: 'mcalin', teinte: '#6cc49a', retenir: 'Je ne réponds pas, je garde le message, et j’en parle à un adulte.',
      parents: { mot: 'En France, le 3018 aide gratuitement les jeunes et leurs parents contre le harcèlement et les violences en ligne. Votre première phrase compte : « Tu as bien fait de m’en parler. »', question: 'À quels adultes pourrais-tu en parler, à la maison et à l’école ?' },
      manches: [
        { t: 'ordre', quoi: 'mechant', txt: 'Quelqu’un t’écrit des méchancetés. Remets les gestes dans l’ordre.', savoir: 'Ne pas répondre, garder, en parler : trois gestes qui protègent.' },
        { t: 'tri', quoi: 'reagir', bacs: B.reagir, n: 6, txt: 'Est-ce que ça aide, ou est-ce que ça empire ?', savoir: 'En parler, ce n’est pas rapporter. C’est aider.' },
        { t: 'choix', quoi: 'temoin', txt: '', savoir: 'Derrière chaque écran, il y a une personne. Un message te fait mal ? Parles-en à un adulte.' }] },
    { id: 'grande', nom: 'La grande tournée', ico: 'chouette', teinte: '#ffb14a', retenir: 'Je réfléchis, je vérifie, je protège mes secrets, et j’en parle.',
      parents: { mot: 'Cette dernière mission mélange tout. Laissez votre enfant vous expliquer ses choix : expliquer, c’est apprendre deux fois.', question: 'Quelle règle de la chouette voudrions-nous adopter dans la famille ?' },
      manches: [
        { t: 'duo', txt: 'Deux messages à livrer en même temps. Lis bien chaque paquet !', savoir: 'Les deux messages sont complets. Belle livraison !' },
        { t: 'reseau', quoi: 'pannes', court: 1, txt: 'Passe par le moins de relais possible, malgré l’orage !', savoir: 'Le message est passé. Un réseau a toujours plus d’une route.' },
        { t: 'enquete', txt: 'Une nouvelle à vérifier avant de la livrer.', savoir: '' },
        { t: 'texte', quoi: 'pieges', mode: 'piege', txt: 'Le dernier message est un piège. Trouve les trois phrases.', savoir: 'Piège découvert ! Maintenant, on n’y répond pas et on le montre à un adulte.' }] }
  ];
  M.ORDRES = {
    peur: [{ img: 'retourner', mot: 'Je retourne l’écran', indice: 'D’abord, on ne regarde plus l’image.' }, { img: 'appelergrand', mot: 'J’appelle un grand', indice: 'L’image est cachée. Qui peut aider, maintenant ?' }, { img: 'mcalin', mot: 'On se fait un câlin', indice: 'Le grand est arrivé. Qu’est-ce qui console ?' }],
    mechant: [{ img: 'main', mot: 'Je ne réponds pas', indice: 'D’abord, on s’arrête : répondre ferait grossir la dispute.' }, { img: 'photo', mot: 'Je garde le message, sans l’effacer', indice: 'Avant d’aller voir un adulte, on garde de quoi lui montrer.' }, { img: 'maman', mot: 'Je montre tout à un adulte de confiance', indice: 'Le message est gardé. À qui le montrer ?' }, { img: 'cadenas', mot: 'L’adulte m’aide à bloquer la personne', indice: 'L’adulte est prévenu. Que peut-il faire avec toi ?' }]
  };
  M.TITRES = ['Apprenti facteur', 'Facteur des toits', 'Grand facteur', 'Maître de la poste'];

  /* ═════════ LE HASARD ET LES TIRAGES ═════════ */
  M.alea = function (g) { var s = (g * 2654435761 >>> 0) || 1; return function () { s ^= s << 13; s >>>= 0; s ^= s >>> 17; s ^= s << 5; s >>>= 0; return s / 4294967296; }; };
  M.melange = function (t, rnd) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(rnd() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; };
  // n éléments d'une réserve, en préférant ceux qu'on n'a pas encore vus dans la mission
  function piocher(nom, liste, n, rnd, vus, filtre) {
    var v = vus[nom] = vus[nom] || [], t = M.melange(liste, rnd).filter(filtre || function () { return true; });
    var neufs = t.filter(function (x) { return v.indexOf(x) < 0; }), r = neufs.concat(t.filter(function (x) { return v.indexOf(x) >= 0; })).slice(0, n);
    r.forEach(function (x) { if (v.indexOf(x) < 0) v.push(x); });
    return r;
  }
  M.piocher = piocher;
  function copie(o, plus) { var r = {}, k; for (k in o) r[k] = o[k]; for (k in plus || {}) r[k] = plus[k]; return r; }
  var FAIT = M.FAIT = {};
  FAIT.tri = function (d, rnd, vus) {
    // au moins deux cartes par bac (une seule quand la réserve l'impose), puis on complète au hasard
    var l = R[d.quoi], parBac = Math.max(1, Math.floor(d.n / 2) - (d.n > 4 ? 1 : 0)), t = [];
    d.bacs.forEach(function (b) { t = t.concat(piocher(d.quoi, l, parBac, rnd, vus, function (x) { return x.bac === b.id; })); });
    t = t.concat(piocher(d.quoi, l, d.n - t.length, rnd, vus, function (x) { return t.indexOf(x) < 0; }));
    d.items = M.melange(t, rnd);
  };
  FAIT.choix = function (d, rnd, vus) {
    var q = piocher(d.quoi, R[d.quoi], 1, rnd, vus)[0];
    d.txt = q.txt; d.img = q.img;
    d.options = M.melange([typeof q.ok === 'string' ? { mot: q.ok, ok: 1 } : copie(q.ok, { ok: 1 })].concat(q.non.map(function (x) { return Array.isArray(x) ? { mot: x[0], aide: x[1] } : copie(x); })), rnd);
  };
  FAIT.quiestvrai = function (d, rnd, vus) {
    d.t = 'choix'; d.options = M.melange(piocher('animaux', R.animaux, 1, rnd, vus, function (x) { return x.bac === 'vrai'; }).map(function (x) { return { photo: x.photo, nom: x.mot, ok: 1 }; })
      .concat(piocher('animaux', R.animaux, 2, rnd, vus, function (x) { return x.bac === 'dessin'; }).map(function (x) { return { img: x.img, nom: x.mot, aide: x.aide }; })), rnd);
  };
  FAIT.solide = function (d, rnd, vus) {
    var q = piocher('solides', R.solides, 1, rnd, vus)[0]; d.t = 'choix'; d.img = 'cadenas'; d.code = 1;
    d.options = M.melange([{ mot: q.ok, ok: 1 }].concat(q.non.map(function (x) { return { mot: x[0], aide: x[1] }; })), rnd);
  };
  var SIGNES = ['lune', 'etoile', 'soleil', 'coeur', 'fleur', 'poisson'], TEINTES = [['rouge', '#ff7468'], ['bleu', '#4f9fe8'], ['jaune', '#ffc93f'], ['vert', '#6cc06a']];
  M.SIGNES = SIGNES; M.TEINTES = TEINTES;
  FAIT.poser = function (d, rnd, vus) {
    var t;
    if (d.quoi === 'adresses') {
      var s = M.melange(SIGNES, rnd), c = M.melange(TEINTES, rnd), a;
      if (d.mode === 'signe') a = [0, 1, 2].map(function (i) { return [s[i], c[i]]; });
      else a = [[s[0], c[0]], [s[0], c[1]], [s[1], c[0]], [s[1], c[1]]].slice(0, d.n);      // signe ET couleur : l'un sans l'autre ne suffit pas
      d.cibles = a.map(function (x) { return { id: x[0] + '-' + x[1][0], signe: x[0], teinte: x[1][1], couleur: x[1][0] }; });
      d.items = M.melange(d.cibles, rnd).map(function (x) { return { cible: x.id, signe: x.signe, teinte: x.teinte, nom: 'Lettre ' + nomSigne(x.signe) + ' ' + x.couleur, aide: 'Cette lettre porte ' + nomSigne(x.signe) + (d.mode === 'signe' ? '.' : ', en ' + x.couleur + '.') + ' Cherche la même maison.' }; });
      d.cibles.forEach(function (x) { x.nom = 'Maison ' + nomSigne(x.signe) + ' ' + x.couleur; });
      d.genre = 'maisons';
    } else if (d.quoi === 'coucher') {
      t = piocher(d.quoi, R.coucher, 2, rnd, vus, function (x) { return x.cible === 'panier'; }).concat(piocher(d.quoi, R.coucher, d.n - 2, rnd, vus, function (x) { return x.cible === 'lit'; }));
      d.items = M.melange(t, rnd).map(function (x) { return copie(x); });
      d.cibles = [{ id: 'panier', img: 'panierecrans', mot: 'Le panier des machines' }, { id: 'lit', img: 'lit', mot: 'Le lit' }]; d.genre = 'lieux';
    } else {
      t = piocher(d.quoi, R[d.quoi], d.n, rnd, vus);
      d.items = M.melange(t, rnd).map(function (x) { return { img: x.img, mot: x.mot, cible: x.img, aide: x.aide }; });
      d.cibles = t.map(function (x) { return x.def ? { id: x.img, mot: x.def } : { id: x.img, img: x.bulle, dire: x.veut, mot: '' }; });
      d.genre = d.quoi === 'machines' ? 'besoins' : 'phrases';
    }
  };
  function nomSigne(s) { return { lune: 'la lune', etoile: 'l’étoile', soleil: 'le soleil', coeur: 'le cœur', fleur: 'la fleur', poisson: 'le poisson' }[s]; }
  M.nomSigne = nomSigne;
  FAIT.paquets = function (d, rnd, vus) {
    var m = piocher('messages', R.messages, 1, rnd, vus)[0]; d.t = 'poser'; d.genre = 'cases';
    d.cibles = m.map(function (x, i) { return { id: 'n' + (i + 1), num: i + 1 }; });
    d.items = desordre(m.map(function (x, i) { return { cible: 'n' + (i + 1), num: i + 1, sur: m.length, mot: x, aide: 'Ce paquet porte le numéro ' + (i + 1) + '. Il va à la place numéro ' + (i + 1) + '.' }; }), rnd);
    d.message = m.join(' ');
  };
  function desordre(t, rnd) { var r, k = 0; do { r = M.melange(t, rnd); k++; } while (k < 50 && r.every(function (x, i) { return x === t[i]; })); return r; }
  FAIT.duo = function (d, rnd, vus) {
    var q = piocher('duos', R.duos, 1, rnd, vus)[0], c = M.melange([['lou', 'Lou', '#ff7468'], ['sam', 'Sam', '#4f9fe8']], rnd); d.t = 'poser'; d.genre = 'duo'; d.cibles = []; d.items = [];
    [q.a, q.b].forEach(function (m, j) { m.forEach(function (x, i) {
      var id = c[j][0] + (i + 1);
      d.cibles.push({ id: id, num: i + 1, qui: c[j][0], nomqui: c[j][1], teinte: c[j][2] });
      d.items.push({ cible: id, num: i + 1, sur: 3, qui: c[j][0], teinte: c[j][2], mot: x, aide: 'Ce paquet est pour ' + c[j][1] + ', et il porte le numéro ' + (i + 1) + '.' });
    }); });
    d.items = desordre(d.items, rnd); d.message = c[0][1] + ' : « ' + q.a.join(' ') + ' » ' + c[1][1] + ' : « ' + q.b.join(' ') + ' »';
  };
  FAIT.manque = function (d, rnd) {
    var k = 2 + Math.floor(rnd() * (d.n - 2)), l = [], i; for (i = 1; i <= d.n; i++) if (i !== k) l.push(i);     // ni le premier ni le dernier : on le voit au trou
    d.t = 'choix'; d.presents = desordre(l, rnd); d.total = d.n;
    var autres = M.melange(l, rnd).slice(0, 3);
    d.options = [k].concat(autres).sort(function (a, b) { return a - b; }).map(function (x) { return x === k ? { mot: String(x), nom: 'Le paquet ' + x, ok: 1 } : { mot: String(x), nom: 'Le paquet ' + x, aide: 'Le paquet ' + x + ' est bien là. Compte à partir de 1 : lequel manque ?' }; });
    d.chiffres = 1;
  };
  FAIT.reseau = function (d, rnd, vus) {
    var q = piocher(d.quoi, R[d.quoi], 1, rnd, vus)[0]; d.g = M.graphe(q); d.miroir = rnd() < 0.5;
  };
  // un réseau en clair : places, fils (avec leur état), départ A, arrivée Z
  M.graphe = function (q) {
    function lire(s) { return (s || '').split(' ').filter(Boolean); }
    var coupes = lire(q.c), ondes = lire(q.o);
    return { places: q.p, fils: lire(q.f).map(function (x) { var a = x.split('-'); return { a: a[0], b: a[1], id: x, coupe: coupes.indexOf(x) >= 0, onde: ondes.indexOf(x) >= 0 }; }), cul: q.cul || {}, ant: lire(q.ant), but: q.but || 'serveur', panne: q.panne || null };
  };
  M.voisins = function (g, x) { var r = []; g.fils.forEach(function (f) { if (f.coupe) return; if (f.a === x) r.push(f.b); if (f.b === x) r.push(f.a); }); return r; };
  // tous les plus courts chemins de x à Z
  M.plusCourts = function (g, x) {
    var file = [[x]], trouves = [], mieux = 99, c, k;
    while (file.length) { c = file.shift(); if (c.length > mieux) continue; k = c[c.length - 1]; if (k === 'Z') { mieux = c.length; trouves.push(c); continue; } M.voisins(g, k).forEach(function (v) { if (c.indexOf(v) < 0) file.push(c.concat(v)); }); }
    return trouves;
  };
  FAIT.fenetre = function (d, rnd, vus) { d.fen = piocher('fenetres', R.fenetres, d.n, rnd, vus); };
  FAIT.maison = function (d, rnd, vus) {
    var g = piocher('grands', R.grands, 1, rnd, vus)[0], p = piocher('petits', R.petits, Math.min(d.n - 1, R.petits.length), rnd, {});
    d.qui = M.melange([{ img: g.img, mot: g.mot, ok: 1 }].concat(p), rnd);
  };
  FAIT.gestes = function () {};
  FAIT.ordre = function (d, rnd) { d.etapes = M.ORDRES[d.quoi]; d.melange = desordre(d.etapes.map(function (x, i) { return i; }), rnd); };
  FAIT.mots = function (d, rnd, vus) {
    var q = piocher('recherches', R.recherches, 1, rnd, vus)[0]; d.q = q.q; d.savoir = 'Trouvé ! ' + q.trouve; d.n = q.ok.length;
    d.pieces = M.melange(q.ok.map(function (x) { return { mot: x, ok: 1 }; }).concat(q.non.map(function (x) { return { mot: x[0], aide: x[1] }; })), rnd);
  };
  FAIT.passe = function (d, rnd, vus) {
    d.pieces = M.melange(piocher('pieces', R.pieces, d.n, rnd, vus, function (x) { return x.ok; }).concat(piocher('pieces', R.pieces, 4, rnd, vus, function (x) { return !x.ok; })), rnd);
  };
  FAIT.enquete = function (d, rnd, vus) {
    var sortes = vus.faibles = vus.faibles || [], q = piocher(d.quoi || 'infos', R[d.quoi || 'infos'], 1, rnd, vus, function (x) { return sortes.indexOf(x.faible) < 0; })[0];
    sortes.push(q.faible); d.q = q; d.savoir = q.dit;
  };
  FAIT.photo = function (d, rnd, vus) { d.p = piocher('photos', R.photos, 1, rnd, vus)[0]; };
  FAIT.page = function (d, rnd, vus) {
    var t = d.dur ? piocher('blocs', R.blocs, 1, rnd, vus, function (x) { return x.pub === 1; }).concat(piocher('blocs', R.blocs, d.pubs - 1, rnd, vus, function (x) { return x.pub === 2; })) : piocher('blocs', R.blocs, d.pubs, rnd, vus, function (x) { return x.pub === 1; });
    d.blocs = M.melange(t.concat(piocher('blocs', R.blocs, d.n - t.length, rnd, vus, function (x) { return !x.pub; })), rnd);
  };
  FAIT.texte = function (d, rnd, vus) {
    var q = piocher(d.quoi, R[d.quoi], 1, rnd, vus)[0]; d.titre = q.titre; d.qui = q.qui;
    d.phrases = q.s.map(function (x) { return { mot: x[0], ok: x[1] || 0, dit: x[2] || q.non }; });
  };
  FAIT.robot = function (d, rnd, vus) { d.q = piocher(d.quoi || 'robot', R[d.quoi || 'robot'], 1, rnd, vus)[0]; d.savoir = d.q.pourquoi; };
  M.concret = function (manche, rnd, vus) { var d = copie(manche); FAIT[d.t](d, rnd, vus); typo(d, []); return d; };

  /* ═════════ LA TYPOGRAPHIE : espaces insécables devant les signes doubles ═════════ */
  function typo(o, vu) {
    if (!o || typeof o !== 'object' || vu.indexOf(o) >= 0) return; vu.push(o);
    Object.keys(o).forEach(function (k) {
      if (typeof o[k] === 'string') o[k] = M.typo(o[k]); else typo(o[k], vu);
    });
  }
  M.typo = function (s) { return s.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (?=\d{3}(?!\d))/g, '$1\u00a0').replace(/-(t-)?(?=(je|tu|il|elle|on|ils|elles|moi|le|la|les|lui|toi|ce)(?![a-zà-ÿ]))/g, function (m) { return m.replace(/-/g, '-\u2060'); }); };
  M.typer = function () { typo(M, []); }; M.typer();
  if (typeof module !== 'undefined' && module.exports) module.exports = M;
  if (typeof window !== 'undefined') window.Internet = M;
})();
