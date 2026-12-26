// Le château fort — ce qu'on y apprend : les noms, les vues, et les vingt-quatre missions (huit par série ; la difficile est dans donnees9.js).
// Tous les faits ont été relus un par un ; les idées reçues (huile bouillante, armures trop lourdes, couronne du
// seigneur…) sont écartées ou expliquées.
// Une mission est une suite d'étapes. Types d'étape :
//   touche  : toucher une partie du château (zone, ou zones acceptées)       perso : toucher un personnage
//   choix   : choisir une réponse                                           pont / herse : manœuvrer en touchant
//   range   : porter un objet au bon endroit                                tour : remonter la tour pièce par pièce
//   ordre   : remettre les travaux du chantier dans l'ordre                 frise : du plus ancien au plus récent
//   info    : une histoire à lire, puis « Continuer »
// Chaque mission a son « retiens » : la phrase à garder en tête, montrée (et dite aux petits) sur l'écran de fin.
// Repère des positions : x vers l'est, z vers le sud (la porte du château est en z = +23).

export const NOMS = {
  donjon: 'le donjon', tour: 'une tour', rempart: 'le rempart', chatelet: 'la porte du château', pont: 'le pont-levis', herse: 'la herse',
  douves: 'les douves', logis: 'le logis du seigneur', puits: 'le puits', forge: 'la forge', ecurie: 'l’écurie', cour: 'la cour',
  village: 'le village', champs: 'les champs', hourds: 'les hourds', siege: 'le camp des ennemis'
};
export const GENS = {
  seigneur: 'le seigneur', dame: 'la dame du château', chevalier: 'le chevalier', forgeron: 'le forgeron', paysan: 'le paysan', paysanne: 'la paysanne', cheval: 'le cheval'
};

// les points de vue : az (tour autour du château, 0 = face à la porte), el (hauteur), dist, cible [x, y, z] ;
// « debout » : ce qui change quand l'écran est plus haut que large
export const VUES = {
  general: { az: .5, el: .36, dist: 122, cible: [0, 8, 3], debout: { el: .62, dist: 66, cible: [0, 6, 6] } },
  accueil: { az: .62, el: .3, dist: 128, cible: [0, 9, 4], debout: { el: .55, dist: 72, cible: [0, 8, 4] } },
  entree: { az: .2, el: .16, dist: 50, cible: [0, 5, 27], debout: { az: .05, el: .3, dist: 34 } },
  porte: { az: .12, el: .12, dist: 40, cible: [0, 4, 26], debout: { az: .04, el: .2, dist: 27 } },
  cour: { az: .3, el: .82, dist: 66, cible: [0, 3, -1], debout: { dist: 58 } },
  gens: { az: .06, el: .15, dist: 22, cible: [0, 3, 41] },
  creneaux: { az: -.75, el: .34, dist: 44, cible: [-13, 10, 18] },
  meurtrieres: { az: .7, el: .12, dist: 36, cible: [15, 6, 21] },
  douves: { az: .95, el: .42, dist: 96, cible: [8, 2, 10], debout: { el: .62, dist: 64 } },
  tours: { az: .78, el: .26, dist: 60, cible: [18, 11, 18] },
  tourjeu: { az: .7, el: .3, dist: 66, cible: [19, 9, 19] },
  hourds: { az: -.55, el: .13, dist: 38, cible: [-12, 9.5, 21] },
  siege: { az: -.1, el: .24, dist: 46, cible: [33, 5, 33], debout: { az: -.5, el: .26, dist: 26, cible: [38, 5, 38] } },
  village: { az: .25, el: .42, dist: 96, cible: [0, 3, 52] },
  alerte: { az: .28, el: .5, dist: 120, cible: [0, 3, 34] },
  refuge: { az: .22, el: .42, dist: 54, cible: [0, 3, 53], debout: { az: .1, el: .6, dist: 34, cible: [0, 3, 52] } },
  donjon: { az: .55, el: .3, dist: 78, cible: [-6, 14, -6] },
  chantier: { az: .5, el: .4, dist: 126, cible: [7, 0, 17], debout: { el: .7, dist: 92, cible: [0, 0, 6] } },
  frise: { az: 0, el: .2, dist: 150, cible: [0, 7, 0], debout: { el: .65, dist: 116, cible: [0, 6, 10] } },
  defi: { az: -.25, el: .2, dist: 56, cible: [-5, 7, 25], debout: { az: -.3, el: .3, dist: 36, cible: [-7, 7, 24] } }
};

const P4 = (id, modele, x, z, rot = 0) => ({ id, modele, x, z, rot });

export const MISSIONS = {
  4: [
    {
      titre: 'Le tour du château', retiens: 'Le donjon est la plus haute tour. L’eau autour du château, ce sont les douves.', image: ['donjon', 'toit_donjon'], decor: { vue: 'general' },
      etapes: [
        { t: 'touche', zone: 'donjon', dis: 'Touche le donjon : c’est la plus haute tour !', aide: 'Le donjon, c’est la tour carrée, la plus haute de toutes.', fait: 'Bravo ! Le donjon est la plus haute tour.' },
        { t: 'touche', zones: ['tour', 'chatelet'], dis: 'Touche une tour ronde, au coin du château.', aide: 'Les tours rondes ont un toit pointu et bleu.', fait: 'Oui ! Les tours sont rondes et solides.' },
        { t: 'touche', zone: 'pont', dis: 'Touche le pont, devant la porte.', aide: 'Le pont est en bois. Il passe par-dessus l’eau.', fait: 'C’est le pont-levis : il peut se lever !', vue: 'entree' },
        { t: 'touche', zone: 'douves', dis: 'Touche l’eau tout autour du château.', aide: 'L’eau est bleue. Elle fait le tour des murs.', fait: 'Cette eau, ce sont les douves.', vue: 'general' }
      ]
    },
    {
      titre: 'Le pont-levis', retiens: 'Le pont-levis se lève et la herse se baisse : le château est fermé.', image: ['chatelet', 'toit_go', 'toit_ge', 'pont'],
      decor: { vue: 'entree', pont: 1, herse: 0, persos: [P4('chevalier', 'chevalier', 1.4, 41, Math.PI), P4('cheval', 'cheval', -1.6, 42.5, Math.PI)] },
      etapes: [
        { t: 'pont', vers: 0, dis: 'Le chevalier veut rentrer. Touche le pont-levis pour le baisser !', aide: 'Le pont-levis est levé, tout droit devant la porte. Touche-le encore !', fait: 'Le pont est baissé !' },
        { t: 'herse', vers: 1, dis: 'Touche la grille pour l’ouvrir : c’est la herse.', aide: 'La herse est la grande grille, dans la porte.', fait: 'La herse monte. Le chevalier peut entrer !', apres: 'entreChevalier+soir' },
        { t: 'pont', vers: 1, dis: 'Le soir tombe. Touche le pont-levis pour le remonter.', aide: 'Touche le pont de bois, devant la porte.', fait: 'Le château est bien fermé. Bonne nuit !' }
      ]
    },
    {
      titre: 'Qui vit ici ?', retiens: 'Le seigneur est le chef du château. Le chevalier le protège.', image: ['@seigneur'],
      decor: { vue: 'gens', persos: [P4('forgeron', 'forgeron', -5.4, 41.5), P4('seigneur', 'seigneur', -1.8, 41), P4('paysan', 'paysan', 1.8, 41), P4('chevalier', 'chevalier', 5.4, 41.5)] },
      etapes: [
        { t: 'perso', qui: 'seigneur', dis: 'Touche le seigneur. C’est le chef du château.', aide: 'Le seigneur porte un chapeau rouge et un col de fourrure blanche.', fait: 'Bonjour, seigneur !' },
        { t: 'perso', qui: 'chevalier', dis: 'Touche le chevalier.', aide: 'Le chevalier porte un casque, une épée et un bouclier.', fait: 'Le chevalier protège le château.' },
        { t: 'perso', qui: 'forgeron', dis: 'Touche le forgeron.', aide: 'Le forgeron tient un marteau. Il a un tablier.', fait: 'Le forgeron tape sur le fer : toc, toc !' },
        { t: 'perso', qui: 'paysan', dis: 'Touche le paysan.', aide: 'Le paysan a un chapeau de paille et une fourche.', fait: 'Le paysan fait pousser le blé.' }
      ]
    },
    {
      titre: 'Chacun à sa place', retiens: 'Le forgeron travaille à la forge. Le cheval dort à l’écurie. Le paysan habite au village.', image: ['@forgeron'],
      decor: { vue: 'cour', persos: [P4('forgeron', 'forgeron', -2, 4)] },
      etapes: [
        { t: 'touche', zone: 'forge', montre: 'forgeron', dis: 'Où travaille le forgeron ? Touche sa forge.', aide: 'La forge est contre le mur. Sa cheminée fume.', fait: 'Le forgeron travaille à la forge, près du feu.', apres: 'va:forgeron:-11.5:8.5' },
        { t: 'touche', zone: 'ecurie', montre: 'cheval', dis: 'Où dort le cheval ? Touche l’écurie.', aide: 'L’écurie a un toit de paille jaune. Il y a du foin devant.', fait: 'Le cheval dort à l’écurie.', apres: 'va:cheval:9.5:9' },
        { t: 'touche', zone: 'logis', montre: 'seigneur', dis: 'Où habite le seigneur ? Touche sa grande maison au toit rouge.', aide: 'La maison du seigneur a un grand toit rouge, à côté du donjon.', fait: 'Le seigneur habite le logis.', apres: 'va:seigneur:6:-9.5' },
        { t: 'touche', zones: ['village', 'champs'], montre: 'paysan', ou: [-2, 39], dis: 'Où habite le paysan ? Touche son village, dehors.', aide: 'Le village est dehors, devant le château : de petites maisons au toit de paille.', fait: 'Le paysan habite au village.', vue: 'alerte', apres: 'va:paysan:3:47' }
      ]
    },
    {
      titre: 'Range les objets', retiens: 'On tire l’eau du puits avec un seau.', image: ['#marteau'], decor: { vue: 'cour' },
      etapes: [
        { t: 'range', objet: 'marteau', zone: 'forge', dis: 'Où va le marteau ? Touche le bon endroit.', aide: 'Le marteau est l’outil du forgeron. Cherche la forge et son feu.', fait: 'Le marteau est rangé à la forge.' },
        { t: 'range', objet: 'foin', zone: 'ecurie', dis: 'Le foin est pour le cheval. Où le portes-tu ?', aide: 'Le cheval mange son foin à l’écurie, sous le toit de paille.', fait: 'Miam ! Du foin pour le cheval.' },
        { t: 'range', objet: 'seau', zone: 'puits', dis: 'Où va le seau ? Il sert à tirer l’eau.', aide: 'On tire l’eau du puits : un rond de pierre avec un petit toit.', fait: 'Le seau va au puits.' },
        { t: 'range', objet: 'fanion', zone: 'donjon', dis: 'Où va le drapeau ? Tout en haut !', aide: 'Le drapeau flotte en haut du donjon, la plus haute tour.', fait: 'Le drapeau flotte sur le donjon.', vue: 'general' }
      ]
    },
    {
      titre: 'Reconstruis la tour', retiens: 'Une tour se bâtit de bas en haut : le toit vient en dernier.', image: ['tourjeu_0', 'tourjeu_1', 'tourjeu_2', 'tourjeu_3'], decor: { vue: 'tourjeu', tourCassee: true },
      etapes: [
        { t: 'tour', dis: 'Il manque une tour ! Choisis les morceaux, du bas vers le haut.',
          aides: ['D’abord le pied de la tour : le morceau le plus large.', 'Maintenant le mur rond, tout droit.', 'Puis le haut, avec les créneaux qui font comme des dents.', 'Et pour finir, le toit pointu !'],
          fait: 'La tour est reconstruite. Bravo, maçon !' }
      ]
    },
    {
      titre: 'Cherche bien', retiens: 'Le rempart est le grand mur qui protège le château.', image: ['puits'], decor: { vue: 'cour', herse: 0 },
      etapes: [
        { t: 'touche', zone: 'puits', dis: 'Touche le puits. On y tire l’eau.', aide: 'Le puits est un rond de pierre, au milieu de la cour, avec un petit toit.', fait: 'Voilà le puits !' },
        { t: 'touche', zone: 'herse', dis: 'Touche la herse : la grande grille de la porte.', aide: 'La herse est une grille, juste derrière le pont.', fait: 'La herse ferme la porte.', vue: 'porte' },
        { t: 'touche', zone: 'rempart', dis: 'Touche le rempart : le grand mur.', aide: 'Le rempart est le grand mur entre deux tours.', fait: 'Le rempart protège le château.', vue: 'general' },
        { t: 'touche', zones: ['village'], dis: 'Touche le village, avec ses petites maisons.', aide: 'Le village est dehors, au bout du chemin.', fait: 'Les paysans habitent au village.', vue: 'alerte' }
      ]
    },
    {
      titre: 'Tous à l’abri !', retiens: 'Quand il y a du danger, tout le monde se met à l’abri dans le château.', image: ['@paysan'],
      decor: { vue: 'refuge', persos: [P4('paysan', 'paysan', -4.5, 52, .4), P4('paysanne', 'paysanne', 5, 57, -.3), P4('paysan2', 'paysan', 1.5, 66, 0)] },
      etapes: [
        { t: 'perso', qui: ['paysan', 'paysanne', 'paysan2'], tous: true, dis: 'Alerte ! Touche les paysans pour les mettre à l’abri dans le château.', aide: 'Les paysans sont au village, près du chemin. Touche-les un par un.', fait: 'Tout le monde est dans le château !', apresChacun: 'refuge' },
        { t: 'pont', vers: 1, dis: 'Vite ! Touche le pont-levis pour le lever.', aide: 'Touche le pont de bois, devant la porte.', fait: 'Le pont est levé !', vue: 'entree' },
        { t: 'fin4', dis: 'Le château protège tout le monde. Bravo !' }
      ]
    }
  ],

  7: [
    {
      titre: 'La visite du château', retiens: 'Donjon, remparts, tours, châtelet, douves, logis : ce sont les six grandes parties d’un château fort.', image: ['donjon', 'toit_donjon'], decor: { vue: 'general' },
      etapes: [
        { t: 'touche', zone: 'donjon', dis: 'Touche le donjon.', aide: 'Le donjon est la tour la plus haute et la plus solide du château.', fait: 'Le donjon : la plus haute tour. De là-haut, les guetteurs voient loin. C’est aussi le dernier refuge si l’ennemi entre dans la cour.' },
        { t: 'touche', zone: 'rempart', dis: 'Touche un rempart.', aide: 'Les remparts sont les grands murs qui relient les tours.', fait: 'Les remparts (on dit aussi les courtines) : de hauts murs épais. En haut, les gardes marchent sur le chemin de ronde.' },
        { t: 'touche', zone: 'tour', dis: 'Touche une tour d’angle.', aide: 'Les tours d’angle sont rondes, aux quatre coins du château.', fait: 'Les tours dépassent du mur : depuis leurs fenêtres de tir, on surveille tout le pied du rempart.' },
        { t: 'touche', zones: ['chatelet', 'herse'], dis: 'Touche le châtelet : l’entrée fortifiée.', aide: 'Le châtelet, c’est la porte du château, serrée entre deux tours.', fait: 'Le châtelet : la porte est l’endroit le plus fragile, alors on la protège avec deux tours, une herse et un pont-levis.', vue: 'entree' },
        { t: 'touche', zone: 'douves', dis: 'Touche les douves.', aide: 'Les douves sont le large fossé rempli d’eau, tout autour.', fait: 'Les douves : un large fossé qui empêche d’approcher des murs.', vue: 'general' },
        { t: 'touche', zone: 'logis', dis: 'Touche le logis.', aide: 'Le logis est la grande maison au toit de tuiles, dans la cour.', fait: 'Le logis : c’est là que vivent le seigneur et sa famille. Sa grande salle sert à manger, à recevoir et à rendre la justice.', vue: 'cour' }
      ]
    },
    {
      titre: 'À quoi ça sert ?', retiens: 'On tire par les créneaux, on s’abrite derrière les merlons, et les archers visent par les meurtrières.', image: ['rempart'], decor: { vue: 'creneaux' },
      etapes: [
        { t: 'choix', vue: 'creneaux', dis: 'En haut des murs alternent des creux et des pleins. À quoi servent-ils ?',
          options: [{ txt: 'À tirer par les creux et à s’abriter derrière les pleins', ok: 1 }, { txt: 'À décorer le château', aide: 'C’est joli, mais ce n’est pas pour cela. Regarde : un défenseur peut se cacher derrière un plein.' }, { txt: 'À laisser couler la pluie', aide: 'La pluie s’écoule par de petites gouttières de pierre. Imagine plutôt un archer là-haut…' }],
          fait: 'Les creux sont les créneaux, les pleins sont les merlons. Le défenseur tire par le créneau, puis se met à l’abri derrière le merlon.' },
        { t: 'choix', vue: 'meurtrieres', dis: 'Pourquoi ces fentes si étroites dans les murs ?',
          options: [{ txt: 'Pour regarder passer les oiseaux', aide: 'On voit bien mal par une fente aussi fine ! Elle sert à la défense.' }, { txt: 'Pour tirer des flèches sans être touché', ok: 1 }, { txt: 'Pour faire entrer beaucoup de lumière', aide: 'Au contraire, il en entre très peu. Pense aux archers.' }],
          fait: 'Ce sont des meurtrières, ou archères. À l’intérieur, la fente s’élargit : l’archer vise à son aise. De l’extérieur, elle est très difficile à atteindre.' },
        { t: 'choix', vue: 'douves', dis: 'À quoi servent les douves ?',
          options: [{ txt: 'À faire flotter des bateaux de guerre', aide: 'Elles sont bien trop petites pour cela. Imagine un ennemi qui veut poser une échelle contre le mur…' }, { txt: 'À décorer le château', aide: 'Elles sont belles, mais elles ont été creusées pour la défense.' }, { txt: 'À empêcher les ennemis d’approcher des murs', ok: 1 }],
          fait: 'Avec ce large fossé, il est très difficile d’appuyer une échelle ou une tour d’assaut contre le mur, ou de creuser un tunnel par-dessous. Beaucoup de châteaux avaient des fossés secs, sans eau.' },
        { t: 'choix', vue: 'porte', decor: { herse: 0 }, dis: 'Le pont-levis est baissé, mais une grille ferme encore la porte. Comment s’appelle-t-elle ?',
          options: [{ txt: 'La herse', ok: 1 }, { txt: 'La palissade', aide: 'Une palissade est une clôture de pieux en bois plantés dans le sol.' }, { txt: 'Le merlon', aide: 'Le merlon est la partie pleine entre deux créneaux, en haut du mur.' }],
          fait: 'La herse est une lourde grille de bois renforcée de fer. Elle glisse de haut en bas dans des rainures : on la lâche et la porte est fermée en un instant.' },
        { t: 'choix', vue: 'tours', decor: { herse: 1 }, dis: 'Pourquoi a-t-on construit des tours rondes plutôt que carrées ?',
          options: [{ txt: 'Parce qu’elles sont plus faciles à bâtir', aide: 'C’est le contraire : tailler des pierres courbes demande plus de travail.' }, { txt: 'Pour que le vent glisse autour', aide: 'Le vent ne fait pas peur à d’aussi gros murs. Pense plutôt aux coins d’une tour carrée…' }, { txt: 'Une tour ronde n’a pas de coin fragile, et on voit tout autour', ok: 1 }],
          fait: 'Les coins d’une tour carrée sont ses points faibles : les ennemis creusaient dessous pour la faire tomber. Une tour ronde résiste mieux aux pierres des machines, et ses défenseurs voient de tous les côtés.' }
      ]
    },
    {
      titre: 'Les gens du château', retiens: 'Le seigneur commande et protège. En échange, les paysans, neuf personnes sur dix, lui donnent une part de leurs récoltes.', image: ['@chevalier'],
      decor: { vue: 'gens', persos: [P4('forgeron', 'forgeron', -6.4, 41.8), P4('dame', 'dame', -3.2, 41.2), P4('seigneur', 'seigneur', 0, 41), P4('paysan', 'paysan', 3.2, 41.2), P4('chevalier', 'chevalier', 6.4, 41.8)] },
      etapes: [
        { t: 'perso', qui: 'seigneur', dis: '« Je commande le château et je protège les habitants de mes terres. En échange, ils me donnent une part de leurs récoltes. » Qui suis-je ?', aide: 'Celui qui commande porte un riche habit bordé de fourrure.', fait: 'Le seigneur. Il rend aussi la justice. Il ne porte pas de couronne comme un roi.' },
        { t: 'perso', qui: 'forgeron', dis: '« Je frappe le fer rougi au feu sur mon enclume : fers à cheval, outils, clous, pointes de flèches. » Qui suis-je ?', aide: 'Cherche celui qui tient un marteau et porte un tablier de cuir.', fait: 'Le forgeron. Son tablier de cuir le protège des étincelles. Sans lui, pas d’outils ni d’armes !' },
        { t: 'perso', qui: 'dame', dis: '« Quand le seigneur est absent, c’est moi qui dirige le château, ses comptes et ses réserves. » Qui suis-je ?', aide: 'Elle porte une longue robe et un voile.', fait: 'La dame du château, ou châtelaine. Elle sait souvent lire et compter, et commande le château en l’absence du seigneur.' },
        { t: 'perso', qui: 'chevalier', dis: '« Je combats à cheval. J’ai appris mon métier pendant des années : page vers 7 ans, puis écuyer vers 14 ans. » Qui suis-je ?', aide: 'Il porte un casque, une cotte de mailles, une épée et un écu.', fait: 'Le chevalier. Il le devient vers 18 à 21 ans, lors d’une cérémonie : l’adoubement. Son cheval et ses armes coûtent très cher.' },
        { t: 'perso', qui: 'paysan', dis: '« Je cultive les champs autour du château. Au Moyen Âge, neuf personnes sur dix font mon métier. » Qui suis-je ?', aide: 'Il porte un chapeau de paille et tient une fourche.', fait: 'Le paysan. Il nourrit tout le monde. En cas d’attaque, il se réfugie avec sa famille et ses bêtes dans la cour du château.' }
      ]
    },
    {
      titre: 'Le chantier', retiens: 'On bâtit de bas en haut : les fondations, les murs, puis les toits. Il fallait plusieurs années.', image: ['fondations'], decor: { vue: 'chantier', chantier: true },
      etapes: [
        { t: 'info', dis: 'Bâtir un château fort en pierre demande plusieurs années et des centaines d’ouvriers. Le maître d’œuvre a tracé le plan au sol. À toi de diriger le chantier !', bouton: 'Au travail !' },
        { t: 'ordre', dis: 'Par quoi commence-t-on ? Touche les travaux dans le bon ordre.',
          cartes: [
            { id: 'toits', txt: 'Poser les charpentes et les toits', avant: ['murs'], aide: 'Pas encore : un toit a besoin de murs pour le porter.', fait: 'Les charpentiers assemblent les poutres, puis les couvreurs fixent les ardoises et les tuiles.' },
            { id: 'creuser', txt: 'Creuser le fossé et les fondations', avant: [], fait: 'Les terrassiers creusent à la pioche et à la pelle. Les fondations sont la base enterrée qui portera les murs.' },
            { id: 'eau', txt: 'Faire entrer l’eau dans les douves', avant: ['creuser', 'murs'], aide: 'Pas encore : si l’eau arrive maintenant, les maçons ne pourront plus travailler au pied des murs.', fait: 'On détourne l’eau d’une rivière ou d’une source vers le fossé : les douves sont remplies.' },
            { id: 'murs', txt: 'Monter les murs et les tours', avant: ['creuser'], aide: 'Pas encore : sans fondations, les murs s’enfonceraient et se fendraient.', fait: 'Les tailleurs de pierre taillent les blocs ; les maçons les lient avec du mortier, un mélange de chaux, de sable et d’eau. Une grande roue de bois où marchent des hommes, la « cage à écureuil », soulève les pierres.' },
            { id: 'portes', txt: 'Installer la herse et le pont-levis', avant: ['murs'], aide: 'Pas encore : il faut d’abord la porte et ses murs pour y accrocher la herse et les chaînes.', fait: 'La herse est glissée dans ses rainures, le pont-levis est accroché à ses chaînes.' }
          ],
          fait: 'Le château est terminé ! Sur un vrai chantier, il fallait plusieurs années.' }
      ]
    },
    {
      titre: 'La vie au château', retiens: 'Un château a besoin d’un puits : sans eau, il ne résiste pas longtemps à un siège.', image: ['logis'], decor: { vue: 'cour', persos: [P4('dame', 'dame', 4, -8, .3), P4('forgeron', 'forgeron', -11.5, 8.5, 1.2), P4('cheval', 'cheval', 9.5, 9, -1.4)] },
      etapes: [
        { t: 'touche', zone: 'puits', dis: 'Le château est entouré d’ennemis, personne ne peut sortir. Où trouve-t-on de l’eau à boire ? Touche l’endroit.', aide: 'L’eau des douves est sale. Cherche, dans la cour, un rond de pierre avec une corde et un seau.', fait: 'Au puits ! On recueille aussi l’eau de pluie dans une citerne. Sans eau, un château ne peut pas résister longtemps.' },
        { t: 'choix', dis: 'Dans la grande salle, c’est l’heure du repas. Sur quoi pose-t-on souvent sa viande ?',
          options: [{ txt: 'Dans une assiette en porcelaine', aide: 'La porcelaine est presque inconnue en Europe à cette époque. Pense à quelque chose qui se mange…' }, { txt: 'Sur une épaisse tranche de pain : le tranchoir', ok: 1 }, { txt: 'Dans une boîte en plastique', aide: 'Le plastique n’existe pas encore : il sera inventé des centaines d’années plus tard.' }],
          fait: 'Le tranchoir est une tranche de pain rassis. On mange avec ses doigts, un couteau et une cuillère : la fourchette n’est presque pas utilisée en France avant la Renaissance.' },
        { t: 'choix', dis: 'Le verre coûte très cher : la plupart des fenêtres n’ont pas de vitres. Comment se protège-t-on du froid ?',
          options: [{ txt: 'Avec des volets de bois, des toiles huilées et des tentures aux murs', ok: 1 }, { txt: 'On ne fait rien : il ne fait jamais froid', aide: 'Les hivers sont rudes ! Et les murs de pierre gardent le froid.' }, { txt: 'On bouche les fenêtres avec des pierres chaque hiver', aide: 'Ce serait bien trop de travail. On ferme plutôt avec quelque chose de léger.' }],
          fait: 'On se chauffe aussi devant de grandes cheminées. Malgré cela, un château est souvent froid, sombre et plein de courants d’air.' },
        { t: 'touche', zone: 'forge', dis: 'Un cheval a perdu un fer. Où l’emmènes-tu ? Touche l’endroit.', aide: 'Il faut du feu, une enclume et un marteau pour fabriquer un fer.', fait: 'À la forge ! Celui qui ferre les chevaux s’appelle le maréchal-ferrant.' },
        { t: 'touche', zone: 'ecurie', dis: 'Puis le cheval retourne se reposer. Touche l’endroit.', aide: 'Cherche le bâtiment au toit de chaume, avec des stalles et du foin.', fait: 'À l’écurie. Le cheval de guerre du chevalier s’appelle le destrier : il vaut une fortune.' },
        { t: 'choix', dis: 'La nuit tombe. Comment s’éclaire-t-on ?',
          options: [{ txt: 'On ne s’éclaire jamais', aide: 'On a tout de même besoin d’y voir un peu ! Quelle lumière peut-on faire avec du feu ?' }, { txt: 'Avec des lampes à gaz', aide: 'L’éclairage au gaz n’existera que bien plus tard, au XIXe siècle.' }, { txt: 'Avec des chandelles, des lampes à huile et le feu de la cheminée', ok: 1 }],
          fait: 'Les chandelles de suif (de la graisse) fument et sentent mauvais ; celles en cire d’abeille coûtent cher. Alors on se couche tôt !' }
      ]
    },
    {
      titre: 'Défends le château', retiens: 'Assiéger un château, c’est l’entourer et attendre que ses habitants n’aient plus rien à manger ni à boire.', image: ['siege'], decor: { vue: 'alerte', siege: true, persos: [P4('paysan', 'paysan', -4.5, 52, .4), P4('paysanne', 'paysanne', 5, 57, -.3)] },
      etapes: [
        { t: 'info', dis: 'Alerte ! Le guetteur du donjon a vu des ennemis. Les paysans du village courent se réfugier dans la cour, avec leurs bêtes.', bouton: 'Aux remparts !', apres: 'refugeTous' },
        { t: 'choix', vue: 'entree', dis: 'Tout le monde est rentré. Que fais-tu d’abord ?',
          options: [{ txt: 'J’envoie les chevaliers se promener', aide: 'Ce n’est pas le moment ! Il faut d’abord empêcher les ennemis d’entrer.' }, { txt: 'Je lève le pont-levis et je baisse la herse', ok: 1 }, { txt: 'J’ouvre grand la porte', aide: 'Surtout pas : les ennemis entreraient tout droit dans la cour !' }],
          fait: 'Le pont-levis se lève, la herse tombe : la porte est doublement fermée.', apresOk: 'ferme' },
        { t: 'touche', zones: ['rempart', 'tour', 'hourds', 'chatelet', 'donjon'], vue: 'general', dis: 'Où places-tu tes archers ? Touche l’endroit.', aide: 'Il faut être en hauteur et à l’abri : pense aux créneaux.', fait: 'En haut des remparts et des tours, sur le chemin de ronde, à l’abri derrière les merlons.' },
        { t: 'touche', zone: 'hourds', vue: 'hourds', dis: 'Des ennemis sont arrivés au pied du mur : d’en haut, on ne les voit plus. Touche la galerie de bois qui permet de les atteindre.', aide: 'C’est une galerie en bois accrochée en haut du rempart, qui dépasse au-dessus du vide.', fait: 'Ce sont les hourds. Par les trous de leur plancher, on lâche des pierres sur les assaillants. Plus tard, on les construira en pierre : ce seront les mâchicoulis.' },
        { t: 'choix', dis: 'Du haut des murs, que jetait-on le plus souvent sur les assaillants ?',
          options: [{ txt: 'De l’huile bouillante', aide: 'C’est surtout une légende : l’huile était bien trop précieuse pour être jetée par-dessus les murs !' }, { txt: 'Des pierres', ok: 1 }, { txt: 'Des pièces d’or', aide: 'Les ennemis en auraient été ravis !' }],
          fait: 'Des pierres, tout simplement : elles ne coûtent rien. Parfois aussi de l’eau bouillante ou du sable brûlant. L’huile bouillante, elle, est presque une légende.' },
        { t: 'choix', vue: 'siege', dis: 'Les ennemis ont installé un trébuchet. Que fait cette machine ?',
          options: [{ txt: 'Elle lance de grosses pierres contre les murs', ok: 1 }, { txt: 'Elle creuse des tunnels', aide: 'Creuser sous les murs, c’est le travail des sapeurs, à la pioche. Regarde la longue poutre du trébuchet…' }, { txt: 'Elle sert de pont pour franchir les douves', aide: 'Non : regarde sa longue poutre et sa grosse caisse pleine de pierres.' }],
          fait: 'Le trébuchet est une grande balance : quand sa lourde caisse de pierres retombe, la longue poutre se relève et lance un boulet de pierre à plus de cent mètres.' },
        { t: 'choix', vue: 'alerte', dis: 'Les ennemis n’arrivent pas à entrer. Ils campent autour du château pendant des semaines. Comment s’appelle cette façon de faire la guerre ?',
          options: [{ txt: 'Un tournoi', aide: 'Un tournoi est une fête où les chevaliers s’affrontent pour s’entraîner et se faire admirer.' }, { txt: 'Une récolte', aide: 'La récolte, c’est le travail des paysans dans les champs.' }, { txt: 'Un siège', ok: 1 }],
          fait: 'Un siège. Le plus souvent, on ne prend pas un château par la force : on attend que ses habitants n’aient plus rien à manger ni à boire. Grâce au puits et aux réserves, le château a tenu : les ennemis repartent !', apresOk: 'leveSiege' }
      ]
    },
    {
      titre: 'De la motte au château', retiens: 'D’abord la motte de terre et de bois (vers l’an 1000), puis le donjon de pierre, enfin le château fort (vers 1200).', image: ['%motte'], decor: { vue: 'frise', frise: true },
      etapes: [
        { t: 'frise', dis: 'Voici trois châteaux d’époques différentes. Touche-les du plus ancien au plus récent.',
          ordre: ['motte', 'vieux_donjon', 'mini'],
          aides: ['Les tout premiers châteaux sont en terre et en bois : on les bâtit vite, avec ce qu’on trouve sur place.', 'Après le bois vient la pierre : d’abord une seule grosse tour carrée, derrière un mur simple.', 'Il ne reste que le plus récent !'],
          faits: ['Vers l’an 1000 : la motte castrale. Une butte de terre entourée d’un fossé, une tour et des palissades en bois. On la bâtit en quelques semaines ou quelques mois.',
            'Au XIe et au XIIe siècle : les seigneurs les plus puissants font bâtir de grands donjons carrés en pierre, aux murs très épais.',
            'À partir de 1200 environ : des tours rondes, de hauts remparts à créneaux, un châtelet d’entrée. C’est le château fort.'],
          dates: ['vers l’an 1000', 'vers 1100', 'vers 1200'] },
        { t: 'choix', dis: 'Pourquoi a-t-on remplacé le bois par la pierre ?',
          options: [{ txt: 'Parce que la pierre est plus légère', aide: 'La pierre est bien plus lourde que le bois ! Pense à ce que craint une palissade…' }, { txt: 'Le bois brûle et pourrit ; la pierre résiste', ok: 1 }, { txt: 'Parce qu’il n’y avait plus d’arbres', aide: 'Les forêts étaient immenses. Le bois a un autre défaut : approche une torche…' }],
          fait: 'Le feu est le grand ennemi des châteaux de bois, et l’humidité les fait pourrir. La pierre dure des siècles… mais elle coûte beaucoup plus cher.' },
        { t: 'choix', dis: 'Combien de temps fallait-il pour bâtir un grand château fort en pierre ?',
          options: [{ txt: 'Une semaine', aide: 'Il faut tailler et monter des milliers de pierres, une par une…' }, { txt: 'Plusieurs années', ok: 1 }, { txt: 'Mille ans', aide: 'Personne n’aurait attendu aussi longtemps pour se protéger !' }],
          fait: 'Plusieurs années, avec des centaines d’ouvriers. À la fin du Moyen Âge, les canons deviennent assez puissants pour percer les plus hauts murs : peu à peu, on cesse de bâtir des châteaux forts.' }
      ]
    },
    {
      titre: 'Le défi du bâtisseur', retiens: 'Tous les châteaux n’avaient pas de douves, et presque tout le monde vivait au village, pas au château.', image: ['chatelet', 'toit_go', 'toit_ge', 'herse'], decor: { vue: 'general', herse: 0 },
      etapes: [
        { t: 'touche', zone: 'herse', vue: 'entree', dis: 'Touche ce qui ferme la porte en glissant de haut en bas.', aide: 'C’est une lourde grille de bois et de fer, dans le passage de la porte.', fait: 'La herse !' },
        { t: 'touche', zone: 'donjon', vue: 'cour', dis: 'L’ennemi est entré dans la cour ! Touche le dernier refuge des défenseurs.', aide: 'C’est la tour la plus haute, aux murs les plus épais.', fait: 'Le donjon. Regarde sa porte : elle est en hauteur ! On y monte par un escalier de bois, qu’on peut retirer en cas de danger.' },
        { t: 'choix', dis: 'Vrai ou faux ? « Un chevalier en armure est si lourd qu’il ne peut pas monter à cheval tout seul. »',
          options: [{ txt: 'Vrai', aide: 'On le voit dans certains films, mais c’est une idée fausse. Avec une armure pareille, comment se battre ?' }, { txt: 'Faux', ok: 1 }],
          fait: 'Faux ! Une armure complète pèse 20 à 25 kilos, bien répartis sur tout le corps. Un chevalier entraîné court, saute et monte en selle sans aide.' },
        { t: 'touche', zone: 'hourds', vue: 'defi', dis: 'Touche ce qui permet de défendre le pied des murs.', aide: 'C’est une galerie de bois accrochée en haut d’un rempart, près de la porte.', fait: 'Les hourds, avec leur plancher percé.' },
        { t: 'choix', dis: 'Vrai ou faux ? « Tous les châteaux forts étaient entourés de douves pleines d’eau. »',
          options: [{ txt: 'Vrai', aide: 'Pense à un château bâti tout en haut d’un rocher : comment y garder de l’eau ?' }, { txt: 'Faux', ok: 1 }],
          fait: 'Faux ! Beaucoup de châteaux sont perchés sur une colline ou un rocher, protégés par la pente ou par un fossé sec.' },
        { t: 'touche', zone: 'logis', vue: 'cour', dis: 'Touche le bâtiment où le seigneur prend ses repas et reçoit ses invités.', aide: 'Il a de hautes fenêtres et un grand toit de tuiles.', fait: 'Le logis, avec sa grande salle.' },
        { t: 'choix', dis: 'Vrai ou faux ? « Au Moyen Âge, la plupart des gens vivaient dans un château. »',
          options: [{ txt: 'Vrai', aide: 'Regarde autour du château : où habitent ceux qui cultivent les champs ?' }, { txt: 'Faux', ok: 1 }],
          fait: 'Faux ! Presque tout le monde vit à la campagne, dans des villages. Le château est la maison fortifiée du seigneur… et un abri pour tous en cas de danger. Te voilà maître bâtisseur !' }
      ]
    }
  ]
};
