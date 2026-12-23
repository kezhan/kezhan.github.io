/* Le potager des saisons : les missions et tout ce qu'on y apprend.
 * Chaque mission est une suite d'étapes ; chaque étape nomme sa mécanique (voir jeu.js). */
window.Potager = (function () {
  'use strict';

  /* Les fruits et légumes du jeu : « le » sert dans les phrases dites et écrites. */
  const C = {
    carotte: { le: 'la carotte' }, radis: { le: 'le radis' }, pdt: { le: 'la pomme de terre' }, tomate: { le: 'la tomate' },
    salade: { le: 'la salade' }, fraise: { le: 'la fraise' }, pomme: { le: 'la pomme' }, poire: { le: 'la poire' },
    cerise: { le: 'la cerise' }, citrouille: { le: 'la citrouille' }, courgette: { le: 'la courgette' }, asperge: { le: "l’asperge" },
    epinard: { le: "l’épinard" }, brocoli: { le: 'le brocoli' }, petitpois: { le: 'les petits pois' }, haricot: { le: 'les haricots secs' },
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
      appris: "Une graine a besoin de terre, d’eau et de soleil pour devenir une plante.",
      etapes: [{ type: 'soin', plante: 'radis', n: 3, phases: ['semer', 'arroser', 'soleil', 'arroser', 'soleil', 'recolter'],
        fin: "Bravo\u00a0! Tu as semé, arrosé, donné du soleil, et tes radis ont poussé." }] },

    { id: 'soif', titre: "De l’eau ou du soleil\u00a0?", plante: 'tomate',
      appris: "Une plante a besoin d’eau et de lumière. Il lui faut les deux\u00a0!",
      etapes: [{ type: 'soin', plante: 'tomate', n: 3, depart: 1, besoins: ['eau', 'soleil', 'eau', 'soleil'], hasard: true,
        fin: "Avec de l’eau et du soleil, les graines sont devenues de belles tomates." }] },

    { id: 'grandit', titre: 'La graine grandit', plante: 'tournesol',
      appris: "D’abord la graine, puis la petite pousse, puis les fleurs, et enfin les fruits.",
      etapes: [{ type: 'ordre', q: "Que voit-on en premier\u00a0? Touche les images dans l’ordre.", ensuite: 'Et après\u00a0? Touche la suite.',
        cartes: [
          { nom: 'La graine', dessin: { plante: 'tomate', stade: 1 }, tot: "Pas encore. Tout commence par la petite graine, cachée dans la terre." },
          { nom: 'La petite pousse', dessin: { plante: 'tomate', stade: 2 }, tot: "Pas encore. La petite pousse sort de la graine. Cherche d’abord la graine." },
          { nom: 'Les fleurs', dessin: { plante: 'tomate', stade: 4 }, tot: "Pas encore. Les fleurs arrivent quand la plante est déjà grande. Cherche une image plus petite." },
          { nom: 'Les tomates', dessin: { plante: 'tomate', stade: 5 }, tot: "Pas encore. Les tomates viennent tout à la fin, après les fleurs." }
        ],
        fin: "Oui\u00a0! La graine, la petite pousse, les fleurs, et enfin les tomates." }] },

    { id: 'quiestce', titre: 'Qui est-ce\u00a0?', plante: 'citrouille',
      appris: 'Tu sais reconnaître la carotte, la tomate, la salade, la fraise, la pomme et la citrouille.',
      etapes: [{ type: 'trouve', tours: [
        { cible: 'carotte', intrus: ['salade', 'pomme', 'fraise', 'poire', 'cerise', 'tomate', 'citrouille'], indice: 'elle est orange et pointue.', bravo: "Oui, c’est la carotte\u00a0! Elle est orange et pointue." },
        { cible: 'tomate', intrus: ['carotte', 'salade', 'citrouille', 'poire', 'fraise'], indice: 'elle est rouge et toute ronde.', bravo: "Oui, c’est la tomate\u00a0! Elle est rouge et toute ronde." },
        { cible: 'salade', intrus: ['citrouille', 'cerise', 'carotte', 'tomate', 'pomme', 'fraise', 'poire'], indice: 'elle a plein de feuilles vertes.', bravo: "Oui, c’est la salade\u00a0! Elle a plein de feuilles vertes." },
        { cible: 'fraise', intrus: ['poire', 'salade', 'carotte', 'citrouille', 'pomme', 'tomate', 'cerise'], indice: 'elle est rouge, avec de tout petits grains.', bravo: "Oui, c’est la fraise\u00a0! Elle est rouge, avec de tout petits grains." },
        { cible: 'pomme', intrus: ['poire', 'citrouille', 'carotte', 'salade', 'fraise'], indice: 'elle est ronde, avec une petite queue.', bravo: "Oui, c’est la pomme\u00a0! Elle est ronde, avec une petite queue." },
        { cible: 'citrouille', intrus: ['carotte', 'fraise', 'salade', 'poire', 'cerise', 'pomme'], indice: 'elle est très grosse, ronde et orange.', bravo: "Oui, c’est la citrouille\u00a0! Elle est très grosse, ronde et orange." }
      ] }] },

    { id: 'ouca', titre: 'Sous la terre ou sur un arbre\u00a0?', plante: 'carotte',
      appris: "La carotte, le radis et la pomme de terre poussent sous la terre. La pomme, la poire et la cerise poussent sur un arbre.",
      etapes: [{ type: 'tri', q: 'Où pousse {le}\u00a0? Sous la terre, ou sur un arbre\u00a0?',
        bacs: [{ id: 'terre', nom: 'Sous la terre', dessin: 'bacterre' }, { id: 'arbre', nom: 'Sur un arbre', dessin: 'bacarbre' }],
        items: [
          { id: 'carotte', bac: 'terre', fait: 'Oui\u00a0! La carotte pousse cachée sous la terre.', aide: "La carotte ne pousse pas sur un arbre. Elle grandit cachée sous la terre\u00a0: on ne voit que ses feuilles." },
          { id: 'pomme', bac: 'arbre', fait: 'Oui\u00a0! La pomme pousse sur un arbre\u00a0: le pommier.', aide: "La pomme ne pousse pas sous la terre. Elle pousse en hauteur, sur un arbre\u00a0: le pommier." },
          { id: 'radis', bac: 'terre', fait: 'Oui\u00a0! Le radis pousse sous la terre.', aide: "Le radis ne pousse pas sur un arbre. Il grossit sous la terre." },
          { id: 'cerise', bac: 'arbre', fait: 'Oui\u00a0! La cerise pousse sur un arbre\u00a0: le cerisier.', aide: "La cerise ne pousse pas sous la terre. Elle pousse sur un arbre\u00a0: le cerisier." },
          { id: 'pdt', bac: 'terre', fait: 'Oui\u00a0! La pomme de terre pousse sous la terre.', aide: "La pomme de terre porte bien son nom\u00a0: elle pousse sous la terre." },
          { id: 'poire', bac: 'arbre', fait: 'Oui\u00a0! La poire pousse sur un arbre\u00a0: le poirier.', aide: "La poire ne pousse pas sous la terre. Elle pousse sur un arbre\u00a0: le poirier." }
        ],
        fin: "Bravo\u00a0! Certains poussent sous la terre, d’autres sur un arbre." }] },

    { id: 'fruitlegume', titre: 'Fruit ou légume\u00a0?', plante: 'salade',
      appris: 'La pomme, la fraise et la cerise sont des fruits. La carotte, la salade et le radis sont des légumes.',
      etapes: [{ type: 'tri', q: '{Le}\u00a0: est-ce un fruit, ou un légume\u00a0?',
        bacs: [{ id: 'fruit', nom: 'Les fruits', dessin: 'coupe' }, { id: 'legume', nom: 'Les légumes', dessin: 'marmite' }],
        items: [
          { id: 'pomme', bac: 'fruit', fait: 'Oui\u00a0! La pomme est un fruit.', aide: "La pomme est un fruit. Elle est sucrée, on la croque au goûter." },
          { id: 'carotte', bac: 'legume', fait: 'Oui\u00a0! La carotte est un légume.', aide: "La carotte est un légume. On la mange râpée, ou dans la soupe." },
          { id: 'fraise', bac: 'fruit', fait: 'Oui\u00a0! La fraise est un fruit.', aide: "La fraise est un fruit. Elle est sucrée, on la mange au dessert." },
          { id: 'salade', bac: 'legume', fait: 'Oui\u00a0! La salade est un légume.', aide: "La salade est un légume. On mange ses feuilles vertes." },
          { id: 'cerise', bac: 'fruit', fait: 'Oui\u00a0! La cerise est un fruit.', aide: "La cerise est un fruit. Elle est sucrée, avec un noyau dedans." },
          { id: 'radis', bac: 'legume', fait: 'Oui\u00a0! Le radis est un légume.', aide: "Le radis est un légume. Il croque, et il pique un petit peu." }
        ],
        fin: 'Bravo\u00a0! Tu as rangé les fruits et les légumes.' }] },

    { id: 'abeilles', titre: "L’abeille et les fleurs", plante: 'fraisier',
      appris: "L’abeille va de fleur en fleur. Grâce à elle, les fleurs deviennent des fruits.",
      etapes: [{ type: 'abeille', decor: 'fraisier', q: "Touche une fleur\u00a0: l’abeille ira la voir. Envoie-la sur toutes les fleurs\u00a0!",
        fleurs: [{ x: 17, y: 46 }, { x: 34, y: 24 }, { x: 55, y: 40 }, { x: 72, y: 20 }, { x: 86, y: 48 }],
        fin: "L’abeille a porté le pollen de fleur en fleur. Regarde\u00a0: les fleurs deviennent des fraises\u00a0!" }] },

    { id: 'recolte', titre: 'La grande récolte', plante: 'tomate',
      appris: "On cueille les fruits et les légumes quand ils sont mûrs. La tomate verte doit encore attendre\u00a0: elle deviendra rouge.",
      etapes: [
        { type: 'recolte', q: 'Cueille les tomates rouges. Les vertes ne sont pas encore mûres\u00a0!',
          vertes: 3, fruits: [{ x: 9, y: 42 }, { x: 25, y: 62 }, { x: 24, y: 24 }, { x: 43, y: 36 }, { x: 58, y: 54 }, { x: 42, y: 72 }, { x: 77, y: 32 }, { x: 91, y: 52 }],
          fin: 'Quel beau panier de tomates bien mûres\u00a0!' },
        { type: 'soin', plante: 'carotte', n: 5, depart: 5, phases: ['recolter'], compter: true,
          fin: 'Cinq belles carottes\u00a0! Elles étaient cachées sous la terre.' }
      ] }
  ];

  const SEPT = [
    { id: 'germer', titre: 'Le réveil de la graine', plante: 'radis',
      appris: ["Pour germer, une graine a besoin d’eau et de chaleur (et aussi d’air, comme tous les êtres vivants).",
        "Elle n’a besoin ni de terre ni de lumière pour démarrer\u00a0: elle contient ses propres réserves de nourriture."],
      etapes: [
        { type: 'experience', sujet: 'graine', hasard: true, temoin: 'germe', temoinNom: 'Le témoin', temoinDetail: 'Coton mouillé, au chaud, à la lumière.',
          tests: [
            { cond: 'sec', nom: 'Sans eau', detail: 'Le coton reste sec.', q: 'À ton avis, que va faire la graine de haricot\u00a0?', choix: ['Elle germe', 'Elle ne germe pas'], bon: 1, etat: 'rien',
              expl: "Sans eau, la graine reste endormie. C’est l’eau qui la fait gonfler et qui la réveille." },
            { cond: 'noir', nom: 'Dans le noir', detail: 'Coton mouillé, au chaud, dans un placard fermé.', q: 'À ton avis, que va faire la graine de haricot\u00a0?', choix: ['Elle germe', 'Elle ne germe pas'], bon: 0, etat: 'germe',
              expl: "Elle germe, même dans le noir\u00a0! Pour démarrer, la graine utilise les réserves de nourriture qu’elle contient. Mais sa pousse est toute pâle\u00a0: la lumière deviendra indispensable dès que les feuilles sortiront." },
            { cond: 'froid', nom: 'Au froid', detail: 'Coton mouillé, dans le réfrigérateur.', q: 'À ton avis, que va faire la graine de haricot\u00a0?', choix: ['Elle germe', 'Elle ne germe pas'], bon: 1, etat: 'rien',
              expl: "Dans le froid du réfrigérateur, la graine ne germe pas\u00a0: elle attend la chaleur. C’est pour cela qu’on sème les haricots au printemps, quand la terre s’est réchauffée." }
          ] },
        { type: 'coche', q: 'Conclusion\u00a0: de quoi la graine de haricot a-t-elle eu besoin pour germer\u00a0? Choisis les 2 bonnes réponses.',
          options: [
            { id: 'eau', nom: "De l’eau", dessin: 'goutte', bon: 1, aide: "Il manque quelque chose. Souviens-toi\u00a0: sur le coton sec, la graine est restée endormie." },
            { id: 'chaleur', nom: 'De la chaleur', dessin: 'thermo', bon: 1, aide: "Il manque quelque chose. Souviens-toi\u00a0: au réfrigérateur, rien n’a bougé." },
            { id: 'lumiere', nom: 'De la lumière', dessin: 'soleil', bon: 0, aide: "Souviens-toi du placard\u00a0: dans le noir, la graine a germé quand même. La lumière ne sert pas à germer." },
            { id: 'terre', nom: 'De la terre', dessin: 'terre', bon: 0, aide: "Notre graine a germé sur du coton, sans terre\u00a0! Ses réserves lui suffisent pour démarrer." }
          ],
          fin: "Exactement\u00a0: de l’eau et de la chaleur. La terre et la lumière serviront ensuite, pour que la jeune plante grandisse." }
      ] },

    { id: 'besoins', titre: 'Les besoins de la plante', plante: 'tournesol',
      appris: ["Pour bien pousser, une plante verte a besoin d’eau, de lumière, d’air et des sels minéraux de la terre.",
        "Trop d’eau est aussi dangereux que pas assez\u00a0: les racines ont besoin d’air pour respirer."],
      etapes: [
        { type: 'experience', sujet: 'plante', hasard: true, temoin: 'belle', temoinNom: 'Le témoin', temoinDetail: 'Bonne terre, arrosée, à la lumière.',
          tests: [
            { cond: 'sec', nom: 'Sans eau', detail: "On n’arrose plus du tout.", q: 'À ton avis, que va-t-il arriver à la plante\u00a0?',
              choix: ['Elle fane et se dessèche', 'Elle continue de grandir', 'Elle devient plus verte'], bon: 0, etat: 'fanee',
              expl: "Sans eau, la plante ramollit, fane, puis se dessèche. L’eau monte des racines jusqu’aux feuilles\u00a0: la plante ne peut pas vivre sans elle." },
            { cond: 'noir', nom: 'Sans lumière', detail: 'Arrosée, mais enfermée dans un placard.', q: 'À ton avis, que va-t-il arriver à la plante\u00a0?',
              choix: ["Elle s’allonge, toute pâle et fragile", 'Elle reste petite et bien verte', 'Rien ne change'], bon: 0, etat: 'etiolee',
              expl: "Dans le noir, la plante s’étire comme pour chercher la lumière. Elle devient longue, jaune pâle et fragile. Sans lumière, ses feuilles ne peuvent pas fabriquer sa nourriture\u00a0: elle finira par mourir." },
            { cond: 'coton', nom: 'Sans terre', detail: "Dans du coton, arrosée à l’eau claire, à la lumière.", q: 'À ton avis, que va-t-il arriver à la plante\u00a0?',
              choix: ['Elle reste petite et pâle', 'Elle pousse aussi bien que le témoin', 'Elle fleurit plus vite'], bon: 0, etat: 'chetive',
              expl: "Au début tout va bien, puis la plante reste chétive. Dans la terre, les racines trouvent de l’eau, mais aussi des sels minéraux dont la plante a besoin pour bien grandir." },
            { cond: 'noye', nom: "Trop d’eau", detail: "Le pot baigne dans l’eau, la terre est toujours détrempée.", q: 'À ton avis, que va-t-il arriver à la plante\u00a0?',
              choix: ['Ses feuilles jaunissent, ses racines pourrissent', 'Elle pousse deux fois plus vite', 'Rien ne change'], bon: 0, etat: 'noyee',
              expl: "Trop d’eau, c’est trop\u00a0! Dans une terre noyée, il n’y a plus d’air. Or les racines respirent\u00a0: privées d’air, elles pourrissent et la plante dépérit." }
          ] },
        { type: 'coche', q: 'Conclusion\u00a0: de quoi une plante verte a-t-elle besoin pour bien pousser\u00a0? Trouve les 4 bonnes réponses.',
          options: [
            { id: 'eau', nom: "De l’eau", dessin: 'goutte', bon: 1, aide: "Il manque quelque chose. Souviens-toi de la plante qu’on n’arrosait plus\u00a0: elle a fané." },
            { id: 'lumiere', nom: 'De la lumière', dessin: 'soleil', bon: 1, aide: "Il manque quelque chose. Souviens-toi du placard\u00a0: sans lumière, la plante est devenue pâle et fragile." },
            { id: 'air', nom: "De l’air", dessin: 'air', bon: 1, aide: "Il manque quelque chose\u00a0: l’air\u00a0! Les feuilles y prennent un gaz, le dioxyde de carbone, pour fabriquer la nourriture de la plante. Et les racines respirent." },
            { id: 'terre', nom: 'Une terre riche', dessin: 'terre', bon: 1, aide: "Il manque quelque chose. Souviens-toi de la plante dans le coton\u00a0: sans les sels minéraux de la terre, elle est restée chétive." },
            { id: 'noir', nom: "De l’obscurité", dessin: 'lune', bon: 0, aide: "Pas l’obscurité\u00a0: dans le placard, la plante est devenue pâle et fragile." },
            { id: 'gel', nom: 'Du gel', dessin: 'flocon', bon: 0, aide: "Pas le gel\u00a0: il abîme la plupart des plantes du potager, comme la tomate ou le haricot." }
          ],
          fin: "Bravo\u00a0: de l’eau, de la lumière, de l’air et une terre riche en sels minéraux. Voilà les quatre besoins d’une plante verte." }
      ] },

    { id: 'parties', titre: 'Les parties de la plante', plante: 'tomate',
      appris: ['Une plante à fleurs a des racines, une tige, des feuilles, des fleurs, puis des fruits qui contiennent des graines.',
        'Chaque partie a son rôle\u00a0: les racines boivent, la tige transporte, les feuilles fabriquent la nourriture, la fleur donne le fruit.'],
      etapes: [
        { type: 'parties', hasard: true, parties: [
          { id: 'racine', le: 'les racines', indice: 'Les racines sont cachées sous la terre.', role: "Les racines fixent la plante dans le sol. Elles y puisent l’eau et les sels minéraux." },
          { id: 'tige', le: 'la tige', indice: 'La tige monte tout droit, du sol vers le ciel.', role: 'La tige porte les feuilles, les fleurs et les fruits. Elle transporte la sève dans toute la plante.' },
          { id: 'feuille', le: 'une feuille', indice: 'Les feuilles sont vertes et plates, accrochées à la tige.', role: 'Les feuilles captent la lumière du soleil. Grâce à elle, elles fabriquent la nourriture de la plante.' },
          { id: 'fleur', le: 'la fleur', indice: 'La fleur est jaune, tout en haut de la plante.', role: 'La fleur sert à la reproduction\u00a0: une fois pollinisée, elle se transforme en fruit.' },
          { id: 'fruit', le: 'le fruit', indice: 'Le fruit est rouge et rond\u00a0: il a pris la place d’une fleur.', role: 'Le fruit vient de la fleur. Il protège les graines qu’il contient.' },
          { id: 'graine', le: 'les graines', indice: 'Les graines sont à l’intérieur du fruit\u00a0: regarde la tomate coupée.', role: 'Les graines sont rangées dans le fruit. Chacune peut donner une nouvelle plante.' }
        ] },
        { type: 'qcm', tire: 2, questions: [
          { q: "Quelle partie de la plante puise l’eau dans la terre\u00a0?", choix: [
            { t: 'Les racines', bon: 1 }, { t: 'Les feuilles', aide: "Les feuilles captent la lumière. Cherche la partie qui se trouve dans la terre." }, { t: 'Les fleurs', aide: "Les fleurs servent à faire les fruits. Cherche la partie qui se trouve dans la terre." }],
            expl: "Oui\u00a0: les racines puisent l’eau et les sels minéraux, puis la tige les fait monter jusqu’aux feuilles." },
          { q: 'À quoi sert la fleur\u00a0?', choix: [
            { t: 'À donner les fruits et les graines', bon: 1 }, { t: 'À tenir la plante debout', aide: "C’est la tige et les racines qui tiennent la plante. Pense à ce que la fleur devient." }, { t: "À puiser l’eau de la terre", aide: "Ce sont les racines qui puisent l’eau. Pense à ce que la fleur devient." }],
            expl: 'Oui\u00a0: la fleur se transforme en fruit, et le fruit contient les graines.' },
          { q: 'Quelle partie de la plante fabrique sa nourriture grâce à la lumière\u00a0?', choix: [
            { t: 'Les feuilles', bon: 1 }, { t: 'Les racines', aide: "Les racines sont dans le noir, sous la terre\u00a0: elles puisent l’eau. Cherche la partie verte et plate, tournée vers le soleil." }, { t: 'Les graines', aide: "Les graines servent à donner de nouvelles plantes. Cherche la partie verte et plate, tournée vers le soleil." }],
            expl: "Oui\u00a0: les feuilles captent la lumière du soleil et s’en servent pour fabriquer la nourriture de la plante." },
          { q: 'Où se trouvent les graines de la tomate\u00a0?', choix: [
            { t: 'Dans le fruit', bon: 1 }, { t: 'Dans les racines', aide: "Les racines puisent l’eau, elles ne portent pas de graines. Souviens-toi de la tomate coupée en deux." }, { t: 'Dans les feuilles', aide: "Les feuilles captent la lumière, elles ne portent pas de graines. Souviens-toi de la tomate coupée en deux." }],
            expl: "Oui\u00a0: les graines sont à l’intérieur du fruit. Ce sont les pépins de la tomate." },
          { q: 'Quelle partie porte les feuilles et fait circuler la sève\u00a0?', choix: [
            { t: 'La tige', bon: 1 }, { t: 'La fleur', aide: "La fleur donne le fruit. Cherche la partie qui monte du sol et relie tout le reste." }, { t: 'Le fruit', aide: "Le fruit protège les graines. Cherche la partie qui monte du sol et relie tout le reste." }],
            expl: 'Oui\u00a0: la tige porte les feuilles, les fleurs et les fruits, et la sève y circule.' }
        ] }
      ] },

    { id: 'mange', titre: 'Dans mon assiette', plante: 'salade',
      appris: ['On mange des racines (carotte), des tiges (asperge), des feuilles (salade), des fleurs (brocoli), des fruits (tomate) et des graines (petits pois).',
        "La pomme de terre n’est pas une racine\u00a0: c’est un tubercule, une tige souterraine gonflée de réserves."],
      etapes: [{ type: 'tri', q: '{Le}\u00a0: quelle partie de la plante mange-t-on\u00a0?', dernier: 'pdt',
        bacs: [{ id: 'racine', nom: 'Racine', dessin: 'pracine' }, { id: 'tige', nom: 'Tige', dessin: 'ptige' }, { id: 'feuille', nom: 'Feuille', dessin: 'pfeuille' },
          { id: 'fleur', nom: 'Fleur', dessin: 'pfleur' }, { id: 'fruit', nom: 'Fruit', dessin: 'pfruit' }, { id: 'graine', nom: 'Graine', dessin: 'pgraine' }],
        items: [
          { id: 'carotte', bac: 'racine', fait: 'La carotte est une grosse racine, gonflée de réserves.' },
          { id: 'asperge', bac: 'tige', fait: "L’asperge est une jeune tige, cueillie dès qu’elle sort de terre." },
          { id: 'salade', bac: 'feuille', fait: 'Dans la salade, on mange les feuilles.' },
          { id: 'epinard', bac: 'feuille', fait: "Dans l’épinard, on mange les feuilles." },
          { id: 'brocoli', bac: 'fleur', fait: 'Le brocoli est un bouquet de boutons de fleurs, cueilli avant qu’ils ne s’ouvrent.' },
          { id: 'tomate', bac: 'fruit', fait: "Pour les scientifiques, la tomate est un fruit\u00a0: elle vient d’une fleur et contient des graines. En cuisine, on la prépare comme un légume." },
          { id: 'courgette', bac: 'fruit', fait: "La courgette vient d’une fleur et contient des graines\u00a0: pour les scientifiques, c’est un fruit." },
          { id: 'citrouille', bac: 'fruit', fait: "La citrouille est un très gros fruit\u00a0: elle est pleine de graines, les pépins." },
          { id: 'petitpois', bac: 'graine', fait: 'Les petits pois sont des graines, bien rangées dans leur cosse.' },
          { id: 'haricot', bac: 'graine', fait: 'Les haricots secs sont des graines\u00a0: semés en terre, ils germent.' },
          { id: 'pdt', bac: 'tige', fait: "Bien vu\u00a0! La pomme de terre est un tubercule\u00a0: une tige souterraine gonflée de réserves.",
            aide: "C’est un piège\u00a0! La pomme de terre pousse sous la terre, mais ce n’est ni une racine ni un fruit\u00a0: c’est un tubercule, une tige souterraine gonflée de réserves." }
        ],
        fin: 'Racines, tiges, feuilles, fleurs, fruits, graines\u00a0: on mange toutes les parties des plantes\u00a0!' }] },

    { id: 'cycle', titre: 'De la graine à la graine', plante: 'tomate',
      appris: ['Le cycle de vie\u00a0: graine, germination, jeune plante, fleurs, fruits, puis de nouvelles graines… et tout recommence.',
        "Quand une graine germe, c’est la petite racine qui sort en premier."],
      etapes: [
        { type: 'ordre', boucle: true, q: 'Remets la vie du plant de tomate dans l’ordre. Par quoi tout commence-t-il\u00a0?', ensuite: 'Et ensuite\u00a0? Touche l’étape suivante.',
          cartes: [
            { nom: 'La graine', dessin: { plante: 'tomate', stade: 1 }, tot: "Tout commence par une graine semée dans la terre." },
            { nom: 'La germination', dessin: { plante: 'tomate', stade: 2 }, tot: "Pour germer, il faut d’abord une graine semée et arrosée." },
            { nom: 'La jeune plante', dessin: { plante: 'tomate', stade: 3 }, tot: "La jeune plante se développe après la germination\u00a0: il faut d’abord que la graine s’ouvre." },
            { nom: 'Les fleurs', dessin: { plante: 'tomate', stade: 4 }, tot: "Les fleurs n’apparaissent que sur une plante déjà bien développée, avec sa tige et ses feuilles." },
            { nom: 'Les fruits', dessin: { plante: 'tomate', stade: 5 }, tot: "Pas de fruit sans fleur\u00a0! Chaque tomate prend la place d’une fleur pollinisée." },
            { nom: 'Les nouvelles graines', dessin: 'pfruit', tot: "Les nouvelles graines se forment à l’intérieur du fruit\u00a0: elles arrivent tout à la fin." }
          ],
          fin: 'Et le cycle recommence\u00a0: semées, les nouvelles graines donneront de nouveaux plants de tomate.' },
        { type: 'qcm', tire: 2, questions: [
          { q: "Quand une graine germe, qu’est-ce qui en sort en premier\u00a0?", choix: [
            { t: 'Une petite racine', bon: 1 }, { t: 'Une fleur', aide: "La fleur n’arrive que bien plus tard, sur une plante déjà grande. La graine doit d’abord boire." }, { t: 'Un fruit', aide: "Le fruit arrive en dernier, après la fleur. La graine doit d’abord boire." }],
            expl: "Oui\u00a0: la petite racine sort la première et s’enfonce dans la terre pour y puiser l’eau. Ensuite, la tige se déplie vers la lumière." },
          { q: "D’où viennent les graines qui donneront de nouveaux plants de tomate\u00a0?", choix: [
            { t: 'Des fruits', bon: 1 }, { t: 'Des racines', aide: "Les racines ne fabriquent pas de graines. Souviens-toi de la dernière image du cycle." }, { t: 'Des feuilles', aide: "Les feuilles ne fabriquent pas de graines. Souviens-toi de la dernière image du cycle." }],
            expl: 'Oui\u00a0: les graines se forment dans le fruit. Semées, elles recommencent le cycle.' },
          { q: 'Sur un plant de tomate, que voit-on juste avant les fruits\u00a0?', choix: [
            { t: 'Les fleurs', bon: 1 }, { t: 'Les racines', aide: "Les racines sont là depuis la germination, cachées sous la terre. Pense à ce qui se transforme en fruit." }, { t: 'Les nouvelles graines', aide: "Les nouvelles graines sont dans le fruit\u00a0: elles arrivent après lui. Pense à ce qui se transforme en fruit." }],
            expl: "Oui\u00a0: chaque tomate prend la place d’une fleur. Pas de fleur, pas de fruit\u00a0!" }
        ] }
      ] },

    { id: 'pollen', titre: 'Le travail des abeilles', plante: 'fraisier',
      appris: ["La pollinisation, c’est le transport du pollen d’une fleur à une autre. Elle permet à la fleur de devenir un fruit avec des graines.",
        "En butinant pour se nourrir, les abeilles transportent le pollen de fleur en fleur."],
      etapes: [
        { type: 'abeille', decor: 'courgette',
          q: "Le plant de courgette a deux sortes de fleurs. Les fleurs mâles, sur une tige fine, fabriquent le pollen. Les fleurs femelles portent une mini-courgette. Envoie l’abeille chercher du pollen\u00a0!",
          hasard: true, fleurs: [{ x: 15, y: 30, g: 'm' }, { x: 34, y: 56, g: 'f' }, { x: 50, y: 24, g: 'f' }, { x: 68, y: 52, g: 'm' }, { x: 85, y: 30, g: 'f' }],
          aideF: "L’abeille n’a pas encore de pollen à déposer ici. Le pollen se trouve dans les fleurs mâles\u00a0: celles qui sont au bout d’une tige fine, sans mini-courgette.",
          apresM: "L’abeille est couverte de pollen\u00a0! Porte-le maintenant sur les fleurs femelles\u00a0: celles qui ont une mini-courgette.",
          fin: 'Les fleurs femelles ont reçu du pollen\u00a0: leurs mini-courgettes peuvent grossir et former des graines.' },
        { type: 'qcm', tire: 2, questions: [
          { q: "Que vient chercher l’abeille dans les fleurs\u00a0?", choix: [
            { t: 'Du nectar et du pollen pour se nourrir', bon: 1 }, { t: 'De l’eau pour se laver', aide: "L’abeille ne se lave pas dans les fleurs. Elle y trouve de quoi nourrir la ruche." }, { t: 'Des pétales pour son nid', aide: "L’abeille ne ramasse pas les pétales. Elle trouve dans la fleur de quoi nourrir la ruche." }],
            expl: "Oui\u00a0: l’abeille récolte le nectar, un liquide sucré, et le pollen. En passant de fleur en fleur, elle transporte du pollen sans le savoir\u00a0: c’est la pollinisation." },
          { q: 'Une fleur femelle de courgette ne reçoit aucun pollen. Que devient sa mini-courgette\u00a0?', choix: [
            { t: 'Elle jaunit et tombe', bon: 1 }, { t: 'Elle grossit quand même', aide: "Sans pollen, les graines ne peuvent pas se former et le fruit ne grossit pas." }, { t: 'Elle se change en fleur', aide: "Un fruit ne redevient pas une fleur. Sans pollen, il ne peut pas se développer." }],
            expl: "Oui\u00a0: sans pollen, pas de graines, et la mini-courgette jaunit puis tombe. Voilà pourquoi les insectes pollinisateurs sont si précieux au potager." },
          { q: 'Sur le plant de courgette, quelles fleurs fabriquent le pollen\u00a0?', choix: [
            { t: 'Les fleurs mâles', bon: 1 }, { t: 'Les fleurs femelles', aide: "Les fleurs femelles portent la mini-courgette\u00a0: elles reçoivent le pollen. Cherche celles qui le fabriquent." }, { t: 'Les feuilles', aide: "Les feuilles fabriquent la nourriture de la plante, pas le pollen. Le pollen vient d’une fleur." }],
            expl: 'Oui\u00a0: les fleurs mâles fabriquent le pollen. Les fleurs femelles le reçoivent, et leur mini-courgette peut alors grossir.' }
        ] }
      ] },

    { id: 'calendrier', titre: 'Le calendrier du jardinier', plante: 'citrouille',
      appris: ['Chaque plante a sa saison\u00a0: on sème la citrouille au printemps et on la récolte en automne.',
        "Radis et petits pois au printemps, tomates et courgettes en été, citrouilles et pommes en automne, poireaux en hiver."],
      etapes: [
        { type: 'tri', saisons: true, q: "L’année de la citrouille. {Le}\u00a0: en quelle saison\u00a0?", bacs: SAISONS,
          items: [
            { nom: 'Semer les graines', dessin: 'sachet', bac: 'printemps', fait: "On sème la citrouille au printemps, en avril ou en mai, quand il ne gèle plus.", aide: "La graine de citrouille craint le gel et aime la chaleur\u00a0: on la sème quand l’hiver est fini et que les jours rallongent." },
            { nom: 'Arroser les longues tiges', dessin: 'arrosoir', bac: 'ete', fait: "En été, il fait chaud\u00a0: la citrouille s’étale sur le sol, fleurit et boit beaucoup.", aide: "C’est pendant la saison la plus chaude que la plante grandit le plus et a le plus soif." },
            { nom: 'Récolter les citrouilles', dessin: 'citrouille', bac: 'automne', fait: "Les citrouilles sont mûres en automne, en septembre et octobre. On les rentre avant les gelées.", aide: "Semée au printemps, la citrouille met tout l’été à grossir. Elle est mûre quand les feuilles des arbres roussissent." },
            { nom: 'Couvrir la terre de feuilles', dessin: 'feuilles', bac: 'hiver', fait: "En hiver, le potager se repose. Une couverture de feuilles mortes protège la terre du froid et la nourrit.", aide: "C’est pendant la saison froide, quand presque rien ne pousse, qu’on protège la terre." }
          ] },
        { type: 'tri', saisons: true, q: 'En quelle saison récolte-t-on surtout {le}\u00a0?', bacs: SAISONS,
          items: [
            { id: 'radis', bac: 'printemps', fait: "Les radis poussent très vite\u00a0: semés en mars, ils se récoltent environ un mois plus tard. C’est l’une des premières récoltes de l’année.", aide: "On peut semer des radis presque toute l’année, mais c’est surtout l’une des toutes premières récoltes\u00a0: pense à la saison où la nature se réveille." },
            { id: 'petitpois', bac: 'printemps', fait: 'Les petits pois se récoltent à la fin du printemps, en mai et en juin.', aide: "Les petits pois n’aiment pas les grosses chaleurs\u00a0: on les récolte avant l’été." },
            { id: 'tomate', bac: 'ete', fait: 'La tomate a besoin de beaucoup de chaleur\u00a0: elle mûrit en été.', aide: "La tomate a besoin de beaucoup de soleil et de chaleur pour rougir." },
            { id: 'courgette', bac: 'ete', fait: "La courgette donne tout l’été, tant qu’il fait chaud.", aide: "La courgette aime la chaleur\u00a0: pense à la saison la plus chaude." },
            { id: 'citrouille', bac: 'automne', fait: "La citrouille se récolte en automne\u00a0: on la retrouve dans les soupes d’octobre.", aide: "La citrouille met tout l’été à grossir. Elle est mûre quand les feuilles des arbres roussissent." },
            { id: 'pomme', bac: 'automne', fait: 'La plupart des pommes se cueillent en automne.', aide: "Le pommier fleurit au printemps, ses pommes grossissent tout l’été\u00a0: elles sont mûres à la saison suivante." },
            { id: 'poireau', bac: ['hiver', 'automne'], fait: "Le poireau résiste au froid\u00a0: on le récolte de l’automne jusqu’à la fin de l’hiver.", aide: "Le poireau ne craint pas le froid\u00a0: c’est un légume de la mauvaise saison." }
          ],
          fin: 'Tu connais le calendrier du jardinier\u00a0: à chaque saison ses récoltes.' }
      ] },

    { id: 'compost', titre: 'Le compost et les petites bêtes', plante: 'carotte',
      appris: ["Dans le compost, des vers et des êtres vivants minuscules transforment les épluchures et les feuilles mortes en une matière brune qui nourrit la terre.",
        "Au potager, le ver de terre, la coccinelle, l’abeille et le hérisson sont des alliés du jardinier."],
      etapes: [
        { type: 'tri', q: '{Le}\u00a0: est-ce que cela va au compost\u00a0?',
          bacs: [{ id: 'oui', nom: 'Au compost', dessin: 'compost' }, { id: 'non', nom: 'Pas au compost', dessin: 'poubelle' }],
          items: [
            { nom: 'Les épluchures', dessin: 'epluchures', bac: 'oui', fait: 'Les épluchures de fruits et de légumes se décomposent\u00a0: elles vont au compost.' },
            { nom: 'Les feuilles mortes', dessin: 'feuilles', bac: 'oui', fait: 'Les feuilles mortes se décomposent\u00a0: elles vont au compost.' },
            { nom: 'Le marc de café', dessin: 'cafe', bac: 'oui', fait: 'Le marc de café va au compost, avec son filtre en papier.' },
            { nom: "Les coquilles d’œufs", dessin: 'coquille', bac: 'oui', fait: "Les coquilles d’œufs vont au compost, bien écrasées." },
            { nom: "L’herbe tondue", dessin: 'herbe', bac: 'oui', fait: "L’herbe tondue va au compost, en couches fines." },
            { nom: 'La bouteille en plastique', dessin: 'plastique', bac: 'non', fait: 'Le plastique ne se décompose pas dans le compost\u00a0: la bouteille se recycle avec les emballages.' },
            { nom: 'Le bocal en verre', dessin: 'verre', bac: 'non', fait: 'Le verre ne se décompose pas\u00a0: il se recycle dans le conteneur à verre.' },
            { nom: 'La boîte de conserve', dessin: 'conserve', bac: 'non', fait: 'Le métal ne se décompose pas dans le compost\u00a0: la boîte se recycle avec les emballages.' }
          ] },
        { type: 'qcm', tire: 1, questions: [
          { q: 'Dans le compost, qui transforme les épluchures en bonne terre brune\u00a0?', dessin: 'compost', choix: [
            { t: 'Des vers et des êtres vivants minuscules', bon: 1 }, { t: 'Le vent et la pluie', aide: "Le vent et la pluie ne suffisent pas. Dans le tas de compost, quelqu’un mange les déchets…" }, { t: 'Le jardinier, avec sa pelle', aide: "Le jardinier remue le tas, mais ce n’est pas lui qui transforme les déchets. Dans le compost, quelqu’un les mange…" }],
            expl: "Oui\u00a0: des vers, des cloportes, et des bactéries et champignons minuscules mangent les déchets. En plusieurs mois, ils les transforment en compost mûr\u00a0: une matière brune qui sent la forêt et qui nourrit la terre du potager." },
          { q: 'À quoi sert le compost mûr\u00a0?', dessin: 'compost', choix: [
            { t: 'À nourrir la terre du potager', bon: 1 }, { t: 'À arroser les plantes', aide: "Le compost n’est pas de l’eau\u00a0: c’est une matière brune, qui ressemble à de la terre. Pense à ce que les racines trouvent dans le sol." }, { t: 'À éloigner les abeilles', aide: "On ne veut surtout pas éloigner les abeilles\u00a0: elles pollinisent les fleurs\u00a0! Pense à ce que les racines trouvent dans le sol." }],
            expl: 'Oui\u00a0: le compost mûr est riche en sels minéraux. Mélangé à la terre, il nourrit les plantes du potager.' }
        ] },
        { type: 'tri', q: '{Le}\u00a0: une aide pour le jardinier, ou un danger pour ses plantes\u00a0?',
          bacs: [{ id: 'ami', nom: 'Aide le jardinier', dessin: 'bacami' }, { id: 'gourmand', nom: 'Abîme les plantes', dessin: 'bacgourmand' }],
          items: [
            { nom: 'Le ver de terre', dessin: 'ver', bac: 'ami', fait: 'Le ver de terre creuse des galeries qui aèrent la terre, et il enrichit le sol.' },
            { nom: 'La coccinelle', dessin: 'coccinelle', bac: 'ami', fait: 'La coccinelle dévore les pucerons\u00a0: une alliée du jardinier\u00a0!' },
            { nom: "L’abeille", dessin: 'abeille', bac: 'ami', fait: "L’abeille pollinise les fleurs\u00a0: grâce à elle, elles donnent des fruits." },
            { nom: 'Le hérisson', dessin: 'herisson', bac: 'ami', fait: 'Le hérisson sort la nuit et se régale de limaces et d’insectes.' },
            { nom: 'Le puceron', dessin: 'puceron', bac: 'gourmand', fait: 'Les pucerons piquent les plantes pour aspirer leur sève\u00a0: ils les affaiblissent.' },
            { nom: 'La limace', dessin: 'limace', bac: 'gourmand', fait: 'La limace grignote les jeunes pousses et les salades.' },
            { nom: 'La chenille de la piéride', dessin: 'chenille', bac: 'gourmand', fait: 'La chenille de la piéride du chou dévore les feuilles de chou.' }
          ],
          fin: 'Un bon jardinier accueille les animaux qui l’aident\u00a0: ils protègent le potager.' }
      ] }
  ];

  return { C: C, PLANTES: PLANTES, MISSIONS: { 4: QUATRE, 7: SEPT } };
})();
