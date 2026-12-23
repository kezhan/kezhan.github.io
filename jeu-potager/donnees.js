/* Le potager des saisons : les missions et tout ce qu'on y apprend.
 * Chaque mission est une suite d'étapes ; chaque étape nomme sa mécanique (voir jeu.js). */
window.Potager = (function () {
  'use strict';

  /* Les fruits et légumes du jeu : « le » sert dans les phrases dites et écrites. */
  const C = {
    carotte: { le: 'la carotte' }, radis: { le: 'le radis' }, pdt: { le: 'la pomme de terre' }, tomate: { le: 'la tomate' },
    salade: { le: 'la salade' }, fraise: { le: 'la fraise' }, pomme: { le: 'la pomme' }, poire: { le: 'la poire' },
    cerise: { le: 'la cerise' }, citrouille: { le: 'la citrouille' }, courgette: { le: 'la courgette' }, asperge: { le: "l'asperge" },
    epinard: { le: "l'épinard" }, brocoli: { le: 'le brocoli' }, petitpois: { le: 'les petits pois' }, haricot: { le: 'les haricots secs' },
    poireau: { le: 'le poireau' }
  };

  const PLANTES = {
    radis: { les: 'Les radis', prets: 'prêts' }, tomate: { les: 'Les tomates', prets: 'prêtes' }, carotte: { les: 'Les carottes', prets: 'prêtes' }
  };

  const SAISONS = [
    { id: 'printemps', nom: 'Printemps', dessin: 'printemps' }, { id: 'ete', nom: 'Été', dessin: 'ete' },
    { id: 'automne', nom: 'Automne', dessin: 'automne' }, { id: 'hiver', nom: 'Hiver', dessin: 'hiver' }
  ];

  const QUATRE = [
    { id: 'semer', titre: 'Je sème des radis', plante: 'radis',
      appris: "Une graine a besoin de terre, d'eau et de soleil pour devenir une plante.",
      etapes: [{ type: 'soin', plante: 'radis', n: 3, phases: ['semer', 'arroser', 'soleil', 'arroser', 'soleil', 'recolter'],
        fin: "Bravo ! Tu as semé, arrosé, donné du soleil, et tes radis ont poussé." }] },

    { id: 'soif', titre: "De l'eau ou du soleil ?", plante: 'tomate',
      appris: "Une plante a besoin d'eau et de lumière. Il lui faut les deux !",
      etapes: [{ type: 'soin', plante: 'tomate', n: 3, depart: 1, besoins: ['eau', 'soleil', 'eau', 'soleil'],
        fin: "Avec de l'eau et du soleil, les graines sont devenues de belles tomates." }] },

    { id: 'grandit', titre: 'La graine grandit', plante: 'tournesol',
      appris: "D'abord la graine, puis la petite pousse, puis les fleurs, et enfin les fruits.",
      etapes: [{ type: 'ordre', q: "Que voit-on en premier ? Touche les images dans l'ordre.", ensuite: 'Et après ? Touche la suite.',
        cartes: [
          { nom: 'La graine', dessin: { plante: 'tomate', stade: 1 }, tot: "Pas encore. Tout commence par la petite graine, cachée dans la terre." },
          { nom: 'La petite pousse', dessin: { plante: 'tomate', stade: 2 }, tot: "Pas encore. La petite pousse sort de la graine. Cherche d'abord la graine." },
          { nom: 'Les fleurs', dessin: { plante: 'tomate', stade: 4 }, tot: "Pas encore. Les fleurs arrivent quand la plante est déjà grande. Cherche une image plus petite." },
          { nom: 'Les tomates', dessin: { plante: 'tomate', stade: 5 }, tot: "Pas encore. Les tomates viennent tout à la fin, après les fleurs." }
        ],
        fin: "Oui ! La graine, la petite pousse, les fleurs, et enfin les tomates." }] },

    { id: 'quiestce', titre: 'Qui est-ce ?', plante: 'carotte',
      appris: 'Tu sais reconnaître la carotte, la tomate, la salade, la fraise, la pomme et la citrouille.',
      etapes: [{ type: 'trouve', tours: [
        { cible: 'carotte', choix: ['carotte', 'salade', 'pomme'], indice: 'elle est orange et pointue.', bravo: "Oui, c'est la carotte ! Elle est orange et pointue." },
        { cible: 'tomate', choix: ['tomate', 'carotte', 'salade'], indice: 'elle est rouge et toute ronde.', bravo: "Oui, c'est la tomate ! Elle est rouge et toute ronde." },
        { cible: 'salade', choix: ['salade', 'citrouille', 'cerise'], indice: 'elle a plein de feuilles vertes.', bravo: "Oui, c'est la salade ! Elle a plein de feuilles vertes." },
        { cible: 'fraise', choix: ['fraise', 'poire', 'salade'], indice: 'elle est rouge, avec de tout petits grains.', bravo: "Oui, c'est la fraise ! Elle est rouge, avec de tout petits grains." },
        { cible: 'pomme', choix: ['pomme', 'poire', 'citrouille'], indice: 'elle est ronde, avec une petite queue.', bravo: "Oui, c'est la pomme ! Elle est ronde, avec une petite queue." },
        { cible: 'citrouille', choix: ['citrouille', 'carotte', 'fraise'], indice: 'elle est très grosse, ronde et orange.', bravo: "Oui, c'est la citrouille ! Elle est très grosse et orange." }
      ] }] },

    { id: 'ouca', titre: 'Sous la terre ou sur un arbre ?', plante: 'carotte',
      appris: "La carotte, le radis et la pomme de terre poussent sous la terre. La pomme, la poire et la cerise poussent sur un arbre.",
      etapes: [{ type: 'tri', q: 'Où pousse {le} ? Sous la terre, ou sur un arbre ?',
        bacs: [{ id: 'terre', nom: 'Sous la terre', dessin: 'bacterre' }, { id: 'arbre', nom: 'Sur un arbre', dessin: 'bacarbre' }],
        items: [
          { id: 'carotte', bac: 'terre', fait: 'Oui ! La carotte pousse cachée sous la terre.', aide: "La carotte ne pousse pas sur un arbre. Elle grandit cachée sous la terre : on ne voit que ses feuilles." },
          { id: 'pomme', bac: 'arbre', fait: 'Oui ! La pomme pousse sur un arbre : le pommier.', aide: "La pomme ne pousse pas sous la terre. Elle pousse en hauteur, sur un arbre : le pommier." },
          { id: 'radis', bac: 'terre', fait: 'Oui ! Le radis pousse sous la terre.', aide: "Le radis ne pousse pas sur un arbre. Il grossit sous la terre." },
          { id: 'cerise', bac: 'arbre', fait: 'Oui ! La cerise pousse sur un arbre : le cerisier.', aide: "La cerise ne pousse pas sous la terre. Elle pousse sur un arbre : le cerisier." },
          { id: 'pdt', bac: 'terre', fait: 'Oui ! La pomme de terre pousse sous la terre.', aide: "La pomme de terre porte bien son nom : elle pousse sous la terre." },
          { id: 'poire', bac: 'arbre', fait: 'Oui ! La poire pousse sur un arbre : le poirier.', aide: "La poire ne pousse pas sous la terre. Elle pousse sur un arbre : le poirier." }
        ],
        fin: "Bravo ! Certains poussent sous la terre, d'autres sur un arbre." }] },

    { id: 'fruitlegume', titre: 'Fruit ou légume ?', plante: 'fraisier',
      appris: 'La pomme, la fraise et la cerise sont des fruits. La carotte, la salade et le radis sont des légumes.',
      etapes: [{ type: 'tri', q: '{Le} : est-ce un fruit, ou un légume ?',
        bacs: [{ id: 'fruit', nom: 'Les fruits', dessin: 'coupe' }, { id: 'legume', nom: 'Les légumes', dessin: 'marmite' }],
        items: [
          { id: 'pomme', bac: 'fruit', fait: 'Oui ! La pomme est un fruit.', aide: "La pomme est un fruit. Elle est sucrée, on la croque au goûter." },
          { id: 'carotte', bac: 'legume', fait: 'Oui ! La carotte est un légume.', aide: "La carotte est un légume. On la mange râpée, ou dans la soupe." },
          { id: 'fraise', bac: 'fruit', fait: 'Oui ! La fraise est un fruit.', aide: "La fraise est un fruit. Elle est sucrée, on la mange au dessert." },
          { id: 'salade', bac: 'legume', fait: 'Oui ! La salade est un légume.', aide: "La salade est un légume. On mange ses feuilles vertes." },
          { id: 'cerise', bac: 'fruit', fait: 'Oui ! La cerise est un fruit.', aide: "La cerise est un fruit. Elle est sucrée, avec un noyau dedans." },
          { id: 'radis', bac: 'legume', fait: 'Oui ! Le radis est un légume.', aide: "Le radis est un légume. Il croque, et il pique un petit peu." }
        ],
        fin: 'Bravo ! Tu as rangé les fruits et les légumes.' }] },

    { id: 'abeilles', titre: "L'abeille et les fleurs", plante: 'fraisier',
      appris: "L'abeille va de fleur en fleur. Grâce à elle, les fleurs deviennent des fruits.",
      etapes: [{ type: 'abeille', decor: 'fraisier', q: "Touche une fleur : l'abeille ira la voir. Envoie-la sur toutes les fleurs !",
        fleurs: [{ x: 17, y: 46 }, { x: 34, y: 24 }, { x: 55, y: 40 }, { x: 72, y: 20 }, { x: 86, y: 48 }],
        fin: "L'abeille a porté le pollen de fleur en fleur. Regarde : les fleurs deviennent des fraises !" }] },

    { id: 'recolte', titre: 'La grande récolte', plante: 'tomate',
      appris: "On cueille les fruits et les légumes quand ils sont mûrs. La tomate verte doit encore attendre : elle deviendra rouge.",
      etapes: [
        { type: 'recolte', q: 'Cueille les tomates rouges. Les vertes ne sont pas encore mûres !',
          fruits: [{ x: 9, y: 42, mur: 1 }, { x: 25, y: 62, mur: 0 }, { x: 24, y: 24, mur: 1 }, { x: 43, y: 36, mur: 1 }, { x: 58, y: 54, mur: 0 }, { x: 42, y: 72, mur: 1 }, { x: 77, y: 32, mur: 1 }, { x: 91, y: 52, mur: 0 }],
          fin: 'Quel beau panier de tomates bien mûres !' },
        { type: 'soin', plante: 'carotte', n: 5, depart: 5, phases: ['recolter'], compter: true,
          fin: 'Cinq belles carottes ! Elles étaient cachées sous la terre.' }
      ] }
  ];

  const SEPT = [
    { id: 'germer', titre: 'Le réveil de la graine', plante: 'radis',
      appris: ["Pour germer, une graine a besoin d'eau et de chaleur (et aussi d'air, comme tous les êtres vivants).",
        "Elle n'a besoin ni de terre ni de lumière pour démarrer : elle contient ses propres réserves de nourriture."],
      etapes: [
        { type: 'experience', sujet: 'graine', temoin: 'germe', temoinNom: 'Le témoin', temoinDetail: 'Coton mouillé, au chaud, à la lumière.',
          tests: [
            { cond: 'sec', nom: 'Sans eau', detail: 'Le coton reste sec.', q: 'À ton avis, que va faire la graine de haricot ?', choix: ['Elle germe', 'Elle ne germe pas'], bon: 1, etat: 'rien',
              expl: "Sans eau, la graine reste endormie. C'est l'eau qui la fait gonfler et qui la réveille." },
            { cond: 'noir', nom: 'Dans le noir', detail: 'Coton mouillé, au chaud, dans un placard fermé.', q: 'À ton avis, que va faire la graine ?', choix: ['Elle germe', 'Elle ne germe pas'], bon: 0, etat: 'germe',
              expl: "Elle germe, même dans le noir ! Pour démarrer, la graine utilise les réserves de nourriture qu'elle contient. Mais sa pousse est toute pâle : la lumière deviendra indispensable dès que les feuilles sortiront." },
            { cond: 'froid', nom: 'Au froid', detail: 'Coton mouillé, dans le réfrigérateur.', q: 'À ton avis, que va faire la graine ?', choix: ['Elle germe', 'Elle ne germe pas'], bon: 1, etat: 'rien',
              expl: "Dans le froid du réfrigérateur, la graine ne germe pas : elle attend la chaleur. C'est pour cela qu'on sème les haricots au printemps, quand la terre s'est réchauffée." }
          ] },
        { type: 'coche', q: 'Conclusion : de quoi la graine de haricot a-t-elle eu besoin pour germer ? Choisis les 2 bonnes réponses.',
          options: [
            { id: 'eau', nom: "De l'eau", dessin: 'goutte', bon: 1, aide: "Il manque quelque chose. Souviens-toi : sur le coton sec, la graine est restée endormie." },
            { id: 'chaleur', nom: 'De la chaleur', dessin: 'thermo', bon: 1, aide: "Il manque quelque chose. Souviens-toi : au réfrigérateur, rien n'a bougé." },
            { id: 'lumiere', nom: 'De la lumière', dessin: 'soleil', bon: 0, aide: "Souviens-toi du placard : dans le noir, la graine a germé quand même. La lumière ne sert pas à germer." },
            { id: 'terre', nom: 'De la terre', dessin: 'terre', bon: 0, aide: "Notre graine a germé sur du coton, sans terre ! Ses réserves lui suffisent pour démarrer." }
          ],
          fin: "Exactement : de l'eau et de la chaleur. La terre et la lumière serviront ensuite, pour que la jeune plante grandisse." }
      ] },

    { id: 'besoins', titre: 'Les besoins de la plante', plante: 'tomate',
      appris: ["Pour bien pousser, une plante verte a besoin d'eau, de lumière, d'air et des sels minéraux de la terre.",
        "Trop d'eau est aussi dangereux que pas assez : les racines ont besoin d'air pour respirer."],
      etapes: [
        { type: 'experience', sujet: 'plante', temoin: 'belle', temoinNom: 'Le témoin', temoinDetail: 'Bonne terre, arrosée, à la lumière.',
          tests: [
            { cond: 'sec', nom: 'Sans eau', detail: "On n'arrose plus du tout.", q: 'À ton avis, que va-t-il arriver à la plante ?',
              choix: ['Elle fane et se dessèche', 'Elle continue de grandir', 'Elle devient plus verte'], bon: 0, etat: 'fanee',
              expl: "Sans eau, la plante ramollit, fane, puis se dessèche. L'eau monte des racines jusqu'aux feuilles : la plante ne peut pas vivre sans elle." },
            { cond: 'noir', nom: 'Sans lumière', detail: 'Arrosée, mais enfermée dans un placard.', q: 'À ton avis, que va-t-il arriver à la plante ?',
              choix: ["Elle s'allonge, toute pâle et fragile", 'Elle reste petite et bien verte', 'Rien ne change'], bon: 0, etat: 'etiolee',
              expl: "Dans le noir, la plante s'étire comme pour chercher la lumière. Elle devient longue, jaune pâle et fragile. Sans lumière, ses feuilles ne peuvent pas fabriquer sa nourriture : elle finira par mourir." },
            { cond: 'coton', nom: 'Sans terre', detail: "Dans du coton, arrosée à l'eau claire, à la lumière.", q: 'À ton avis, que va-t-il arriver à la plante ?',
              choix: ['Elle reste petite et pâle', 'Elle pousse aussi bien que le témoin', 'Elle fleurit plus vite'], bon: 0, etat: 'chetive',
              expl: "Au début tout va bien, puis la plante reste chétive. Dans la terre, les racines trouvent de l'eau, mais aussi des sels minéraux dont la plante a besoin pour bien grandir." },
            { cond: 'noye', nom: "Trop d'eau", detail: "Le pot baigne dans l'eau, la terre est toujours détrempée.", q: 'À ton avis, que va-t-il arriver à la plante ?',
              choix: ['Ses feuilles jaunissent, ses racines pourrissent', 'Elle pousse deux fois plus vite', 'Rien ne change'], bon: 0, etat: 'noyee',
              expl: "Trop d'eau, c'est trop ! Dans une terre noyée, il n'y a plus d'air. Or les racines respirent : privées d'air, elles pourrissent et la plante dépérit." }
          ] },
        { type: 'coche', q: 'Conclusion : de quoi une plante verte a-t-elle besoin pour bien pousser ? Trouve les 4 bonnes réponses.',
          options: [
            { id: 'eau', nom: "De l'eau", dessin: 'goutte', bon: 1, aide: "Il manque quelque chose. Souviens-toi de la plante qu'on n'arrosait plus : elle a fané." },
            { id: 'lumiere', nom: 'De la lumière', dessin: 'soleil', bon: 1, aide: "Il manque quelque chose. Souviens-toi du placard : sans lumière, la plante est devenue pâle et fragile." },
            { id: 'air', nom: "De l'air", dessin: 'air', bon: 1, aide: "Il manque quelque chose : l'air ! Les feuilles y prennent un gaz, le dioxyde de carbone, pour fabriquer la nourriture de la plante. Et les racines respirent." },
            { id: 'terre', nom: 'Une terre riche', dessin: 'terre', bon: 1, aide: "Il manque quelque chose. Souviens-toi de la plante dans le coton : sans les sels minéraux de la terre, elle est restée chétive." },
            { id: 'noir', nom: "De l'obscurité", dessin: 'lune', bon: 0, aide: "Pas l'obscurité : dans le placard, la plante est devenue pâle et fragile." },
            { id: 'gel', nom: 'Du gel', dessin: 'flocon', bon: 0, aide: "Pas le gel : il abîme la plupart des plantes du potager, comme la tomate ou le haricot." }
          ],
          fin: "Bravo : de l'eau, de la lumière, de l'air et une terre riche en sels minéraux. Voilà les quatre besoins d'une plante verte." }
      ] },

    { id: 'parties', titre: 'Les parties de la plante', plante: 'tournesol',
      appris: ['Une plante à fleurs a des racines, une tige, des feuilles, des fleurs, puis des fruits qui contiennent des graines.',
        'Chaque partie a son rôle : les racines boivent, la tige transporte, les feuilles fabriquent la nourriture, la fleur donne le fruit.'],
      etapes: [
        { type: 'parties', parties: [
          { id: 'racine', le: 'les racines', indice: 'Les racines sont cachées sous la terre.', role: "Les racines fixent la plante dans le sol. Elles y puisent l'eau et les sels minéraux." },
          { id: 'tige', le: 'la tige', indice: 'La tige monte tout droit, du sol vers le ciel.', role: 'La tige porte les feuilles, les fleurs et les fruits. Elle transporte la sève dans toute la plante.' },
          { id: 'feuille', le: 'une feuille', indice: 'Les feuilles sont vertes et plates, accrochées à la tige.', role: 'Les feuilles captent la lumière du soleil. Grâce à elle, elles fabriquent la nourriture de la plante.' },
          { id: 'fleur', le: 'la fleur', indice: 'La fleur est jaune, tout en haut de la plante.', role: 'La fleur sert à la reproduction : une fois pollinisée, elle se transforme en fruit.' },
          { id: 'fruit', le: 'le fruit', indice: 'Le fruit est rouge et rond : il a pris la place d\'une fleur.', role: 'Le fruit vient de la fleur. Il protège les graines qu\'il contient.' },
          { id: 'graine', le: 'les graines', indice: 'Les graines sont à l\'intérieur du fruit : regarde la tomate coupée.', role: 'Les graines sont rangées dans le fruit. Chacune peut donner une nouvelle plante.' }
        ] },
        { type: 'qcm', questions: [
          { q: "Quelle partie de la plante puise l'eau dans la terre ?", choix: [
            { t: 'Les racines', bon: 1 }, { t: 'Les feuilles', aide: "Les feuilles captent la lumière. Cherche la partie qui se trouve dans la terre." }, { t: 'Les fleurs', aide: "Les fleurs servent à faire les fruits. Cherche la partie qui se trouve dans la terre." }],
            expl: "Oui : les racines puisent l'eau et les sels minéraux, puis la tige les fait monter jusqu'aux feuilles." },
          { q: 'À quoi sert la fleur ?', choix: [
            { t: 'À donner les fruits et les graines', bon: 1 }, { t: 'À tenir la plante debout', aide: "C'est la tige et les racines qui tiennent la plante. Pense à ce que la fleur devient." }, { t: "À puiser l'eau de la terre", aide: "Ce sont les racines qui puisent l'eau. Pense à ce que la fleur devient." }],
            expl: 'Oui : la fleur se transforme en fruit, et le fruit contient les graines.' }
        ] }
      ] },

    { id: 'mange', titre: 'Dans mon assiette', plante: 'salade',
      appris: ['On mange des racines (carotte), des tiges (asperge), des feuilles (salade), des fleurs (brocoli), des fruits (tomate) et des graines (petits pois).',
        "La pomme de terre n'est pas une racine : c'est un tubercule, une tige souterraine gonflée de réserves."],
      etapes: [{ type: 'tri', q: '{Le} : quelle partie de la plante mange-t-on ?', dernier: 'pdt',
        bacs: [{ id: 'racine', nom: 'Racine', dessin: 'pracine' }, { id: 'tige', nom: 'Tige', dessin: 'ptige' }, { id: 'feuille', nom: 'Feuille', dessin: 'pfeuille' },
          { id: 'fleur', nom: 'Fleur', dessin: 'pfleur' }, { id: 'fruit', nom: 'Fruit', dessin: 'pfruit' }, { id: 'graine', nom: 'Graine', dessin: 'pgraine' }],
        items: [
          { id: 'carotte', bac: 'racine', fait: 'La carotte est une grosse racine, gonflée de réserves.' },
          { id: 'asperge', bac: 'tige', fait: "L'asperge est une jeune tige, cueillie dès qu'elle sort de terre." },
          { id: 'salade', bac: 'feuille', fait: 'Dans la salade, on mange les feuilles.' },
          { id: 'epinard', bac: 'feuille', fait: "Dans l'épinard, on mange les feuilles." },
          { id: 'brocoli', bac: 'fleur', fait: 'Le brocoli est un bouquet de boutons de fleurs, cueilli avant qu\'ils ne s\'ouvrent.' },
          { id: 'tomate', bac: 'fruit', fait: "Pour les scientifiques, la tomate est un fruit : elle vient d'une fleur et contient des graines. En cuisine, on la prépare comme un légume." },
          { id: 'courgette', bac: 'fruit', fait: "La courgette vient d'une fleur et contient des graines : pour les scientifiques, c'est un fruit." },
          { id: 'citrouille', bac: 'fruit', fait: "La citrouille est un très gros fruit : elle est pleine de graines, les pépins." },
          { id: 'petitpois', bac: 'graine', fait: 'Les petits pois sont des graines, bien rangées dans leur cosse.' },
          { id: 'haricot', bac: 'graine', fait: 'Les haricots secs sont des graines : semés en terre, ils germent.' },
          { id: 'pdt', bac: 'tige', fait: "Bien vu ! La pomme de terre est un tubercule : une tige souterraine gonflée de réserves.",
            aide: "C'est un piège ! La pomme de terre pousse sous la terre, mais ce n'est ni une racine ni un fruit : c'est un tubercule, une tige souterraine gonflée de réserves." }
        ],
        fin: 'Racines, tiges, feuilles, fleurs, fruits, graines : on mange toutes les parties des plantes !' }] },

    { id: 'cycle', titre: 'De la graine à la graine', plante: 'tomate',
      appris: ['Le cycle de vie : graine, germination, jeune plante, fleurs, fruits, puis de nouvelles graines… et tout recommence.',
        "Quand une graine germe, c'est la petite racine qui sort en premier."],
      etapes: [
        { type: 'ordre', boucle: true, q: 'Remets la vie du plant de tomate dans l\'ordre. Par quoi tout commence-t-il ?', ensuite: 'Et ensuite ? Touche l\'étape suivante.',
          cartes: [
            { nom: 'La graine', dessin: { plante: 'tomate', stade: 1 }, tot: "Tout commence par une graine semée dans la terre." },
            { nom: 'La germination', dessin: { plante: 'tomate', stade: 2 }, tot: "Pour germer, il faut d'abord une graine semée et arrosée." },
            { nom: 'La jeune plante', dessin: { plante: 'tomate', stade: 3 }, tot: "La jeune plante se développe après la germination : il faut d'abord que la graine s'ouvre." },
            { nom: 'Les fleurs', dessin: { plante: 'tomate', stade: 4 }, tot: "Les fleurs n'apparaissent que sur une plante déjà bien développée, avec sa tige et ses feuilles." },
            { nom: 'Les fruits', dessin: { plante: 'tomate', stade: 5 }, tot: "Pas de fruit sans fleur ! Chaque tomate prend la place d'une fleur pollinisée." },
            { nom: 'Les nouvelles graines', dessin: 'pfruit', tot: "Les nouvelles graines se forment à l'intérieur du fruit : elles arrivent tout à la fin." }
          ],
          fin: 'Et le cycle recommence : semées, les nouvelles graines donneront de nouveaux plants de tomate.' },
        { type: 'qcm', questions: [
          { q: "Quand une graine germe, qu'est-ce qui en sort en premier ?", choix: [
            { t: 'Une petite racine', bon: 1 }, { t: 'Une fleur', aide: "La fleur n'arrive que bien plus tard, sur une plante déjà grande. La graine doit d'abord boire." }, { t: 'Un fruit', aide: "Le fruit arrive en dernier, après la fleur. La graine doit d'abord boire." }],
            expl: "Oui : la petite racine sort la première et s'enfonce dans la terre pour y puiser l'eau. Ensuite, la tige se déplie vers la lumière." }
        ] }
      ] },

    { id: 'pollen', titre: 'Le travail des abeilles', plante: 'fraisier',
      appris: ["La pollinisation, c'est le transport du pollen d'une fleur à une autre. Elle permet à la fleur de devenir un fruit avec des graines.",
        "En butinant pour se nourrir, les abeilles transportent le pollen de fleur en fleur."],
      etapes: [
        { type: 'abeille', decor: 'courgette',
          q: "Le plant de courgette a deux sortes de fleurs. Les fleurs mâles, sur une tige fine, fabriquent le pollen. Les fleurs femelles portent une mini-courgette. Envoie l'abeille chercher du pollen !",
          fleurs: [{ x: 15, y: 30, g: 'm' }, { x: 34, y: 56, g: 'f' }, { x: 50, y: 24, g: 'f' }, { x: 68, y: 52, g: 'm' }, { x: 85, y: 30, g: 'f' }],
          aideF: "L'abeille n'a pas encore de pollen à déposer ici. Le pollen se trouve dans les fleurs mâles : celles qui sont au bout d'une tige fine, sans mini-courgette.",
          apresM: "L'abeille est couverte de pollen ! Porte-le maintenant sur les fleurs femelles : celles qui ont une mini-courgette.",
          fin: 'Les fleurs femelles ont reçu du pollen : leurs mini-courgettes peuvent grossir et former des graines.' },
        { type: 'qcm', questions: [
          { q: "Que vient chercher l'abeille dans les fleurs ?", choix: [
            { t: 'Du nectar et du pollen pour se nourrir', bon: 1 }, { t: 'De l\'eau pour se laver', aide: "L'abeille ne se lave pas dans les fleurs. Elle y trouve de quoi nourrir la ruche." }, { t: 'Des pétales pour son nid', aide: "L'abeille ne ramasse pas les pétales. Elle trouve dans la fleur de quoi nourrir la ruche." }],
            expl: "Oui : l'abeille récolte le nectar, un liquide sucré, et le pollen. En passant de fleur en fleur, elle transporte du pollen sans le savoir : c'est la pollinisation." },
          { q: 'Une fleur femelle de courgette ne reçoit aucun pollen. Que devient sa mini-courgette ?', choix: [
            { t: 'Elle jaunit et tombe', bon: 1 }, { t: 'Elle grossit quand même', aide: "Sans pollen, les graines ne peuvent pas se former et le fruit ne grossit pas." }, { t: 'Elle se change en fleur', aide: "Un fruit ne redevient pas une fleur. Sans pollen, il ne peut pas se développer." }],
            expl: "Oui : sans pollen, pas de graines, et la mini-courgette jaunit puis tombe. Voilà pourquoi les insectes pollinisateurs sont si précieux au potager." }
        ] }
      ] },

    { id: 'calendrier', titre: 'Le calendrier du jardinier', plante: 'citrouille',
      appris: ['Chaque plante a sa saison : on sème la citrouille au printemps et on la récolte en automne.',
        "Radis et petits pois au printemps, tomates et courgettes en été, citrouilles et pommes en automne, poireaux en hiver."],
      etapes: [
        { type: 'tri', saisons: true, melange: false, q: "L'année de la citrouille. {Le} : en quelle saison ?", bacs: SAISONS,
          items: [
            { nom: 'Semer les graines', dessin: 'sachet', bac: 'printemps', fait: "On sème la citrouille au printemps, en avril ou en mai, quand il ne gèle plus.", aide: "La graine de citrouille craint le gel et aime la chaleur : on la sème quand l'hiver est fini et que les jours rallongent." },
            { nom: 'Arroser les longues tiges', dessin: 'arrosoir', bac: 'ete', fait: "En été, il fait chaud : la citrouille s'étale sur le sol, fleurit et boit beaucoup.", aide: "C'est pendant la saison la plus chaude que la plante grandit le plus et a le plus soif." },
            { nom: 'Récolter les citrouilles', dessin: 'citrouille', bac: 'automne', fait: "Les citrouilles sont mûres en automne, en septembre et octobre. On les rentre avant les gelées.", aide: "Semée au printemps, la citrouille met tout l'été à grossir. Elle est mûre quand les feuilles des arbres roussissent." },
            { nom: 'Couvrir la terre de feuilles', dessin: 'feuilles', bac: 'hiver', fait: "En hiver, le potager se repose. Une couverture de feuilles mortes protège la terre du froid et la nourrit.", aide: "C'est pendant la saison froide, quand presque rien ne pousse, qu'on protège la terre." }
          ] },
        { type: 'tri', saisons: true, q: '{Le} : en quelle saison se fait la récolte au potager ?', bacs: SAISONS,
          items: [
            { id: 'radis', bac: 'printemps', fait: "Les radis poussent très vite : semés en mars, ils se récoltent environ un mois plus tard.", aide: "Le radis pousse très vite : c'est l'une des premières récoltes de l'année, quand la nature se réveille." },
            { id: 'petitpois', bac: 'printemps', fait: 'Les petits pois se récoltent à la fin du printemps, en mai et en juin.', aide: "Les petits pois n'aiment pas les grosses chaleurs : on les récolte avant l'été." },
            { id: 'tomate', bac: 'ete', fait: 'La tomate a besoin de beaucoup de chaleur : elle mûrit en été.', aide: "La tomate a besoin de beaucoup de soleil et de chaleur pour rougir." },
            { id: 'courgette', bac: 'ete', fait: "La courgette donne tout l'été, tant qu'il fait chaud.", aide: "La courgette aime la chaleur : pense à la saison la plus chaude." },
            { id: 'citrouille', bac: 'automne', fait: "La citrouille se récolte en automne : on la retrouve dans les soupes d'octobre.", aide: "La citrouille met tout l'été à grossir. Elle est mûre quand les feuilles des arbres roussissent." },
            { id: 'pomme', bac: 'automne', fait: 'La plupart des pommes se cueillent en automne.', aide: "Le pommier fleurit au printemps, ses pommes grossissent tout l'été : elles sont mûres à la saison suivante." },
            { id: 'poireau', bac: ['hiver', 'automne'], fait: "Le poireau résiste au froid : on le récolte de l'automne jusqu'à la fin de l'hiver.", aide: "Le poireau ne craint pas le froid : c'est un légume de la mauvaise saison." }
          ],
          fin: 'Tu connais le calendrier du jardinier : à chaque saison ses récoltes.' }
      ] },

    { id: 'compost', titre: 'Le compost et les petites bêtes', plante: 'citrouille',
      appris: ["Le compost transforme les déchets du jardin et de la cuisine en terreau, grâce aux vers et à des êtres vivants minuscules.",
        "Au potager, le ver de terre, la coccinelle, l'abeille et le hérisson sont des alliés du jardinier."],
      etapes: [
        { type: 'tri', q: '{Le} : est-ce que cela va au compost ?',
          bacs: [{ id: 'oui', nom: 'Au compost', dessin: 'compost' }, { id: 'non', nom: 'Pas au compost', dessin: 'poubelle' }],
          items: [
            { nom: 'Les épluchures', dessin: 'epluchures', bac: 'oui', fait: 'Les épluchures de fruits et de légumes se décomposent : elles vont au compost.' },
            { nom: 'Les feuilles mortes', dessin: 'feuilles', bac: 'oui', fait: 'Les feuilles mortes se décomposent : elles vont au compost.' },
            { nom: 'Le marc de café', dessin: 'cafe', bac: 'oui', fait: 'Le marc de café va au compost, avec son filtre en papier.' },
            { nom: "Les coquilles d'œufs", dessin: 'coquille', bac: 'oui', fait: "Les coquilles d'œufs vont au compost, bien écrasées." },
            { nom: "L'herbe tondue", dessin: 'herbe', bac: 'oui', fait: "L'herbe tondue va au compost, en couches fines." },
            { nom: 'La bouteille en plastique', dessin: 'plastique', bac: 'non', fait: 'Le plastique ne se décompose pas dans le compost : la bouteille se recycle avec les emballages.' },
            { nom: 'Le bocal en verre', dessin: 'verre', bac: 'non', fait: 'Le verre ne se décompose pas : il se recycle dans le conteneur à verre.' },
            { nom: 'La boîte de conserve', dessin: 'conserve', bac: 'non', fait: 'Le métal ne se décompose pas dans le compost : la boîte se recycle avec les emballages.' }
          ] },
        { type: 'qcm', questions: [
          { q: 'Qui transforme les déchets du compost en terreau ?', dessin: 'compost', choix: [
            { t: 'Des vers et des êtres vivants minuscules', bon: 1 }, { t: 'Le vent et la pluie', aide: "Le vent et la pluie ne suffisent pas. Dans le tas de compost, quelqu'un mange les déchets…" }, { t: 'Le jardinier, avec sa pelle', aide: "Le jardinier remue le tas, mais ce n'est pas lui qui transforme les déchets. Dans le compost, quelqu'un les mange…" }],
            expl: "Oui : des vers, des cloportes, et des bactéries et champignons minuscules mangent les déchets. En plusieurs mois, ils les transforment en terreau, qui nourrit la terre du potager." }
        ] },
        { type: 'tri', q: '{Le} : une aide pour le jardinier, ou un danger pour ses plantes ?',
          bacs: [{ id: 'ami', nom: 'Aide le jardinier', dessin: 'bacami' }, { id: 'gourmand', nom: 'Grignote les plantes', dessin: 'bacgourmand' }],
          items: [
            { nom: 'Le ver de terre', dessin: 'ver', bac: 'ami', fait: 'Le ver de terre creuse des galeries qui aèrent la terre, et il enrichit le sol.' },
            { nom: 'La coccinelle', dessin: 'coccinelle', bac: 'ami', fait: 'La coccinelle dévore les pucerons : une alliée du jardinier !' },
            { nom: "L'abeille", dessin: 'abeille', bac: 'ami', fait: "L'abeille pollinise les fleurs : grâce à elle, elles donnent des fruits." },
            { nom: 'Le hérisson', dessin: 'herisson', bac: 'ami', fait: 'Le hérisson sort la nuit et se régale de limaces et d\'insectes.' },
            { nom: 'Le puceron', dessin: 'puceron', bac: 'gourmand', fait: 'Les pucerons piquent les plantes pour aspirer leur sève : ils les affaiblissent.' },
            { nom: 'La limace', dessin: 'limace', bac: 'gourmand', fait: 'La limace grignote les jeunes pousses et les salades.' },
            { nom: 'La chenille de la piéride', dessin: 'chenille', bac: 'gourmand', fait: 'La chenille de la piéride du chou dévore les feuilles de chou.' }
          ],
          fin: 'Un bon jardinier accueille les animaux qui l\'aident : ils protègent le potager.' }
      ] }
  ];

  return { C: C, PLANTES: PLANTES, MISSIONS: { 4: QUATRE, 7: SEPT } };
})();
