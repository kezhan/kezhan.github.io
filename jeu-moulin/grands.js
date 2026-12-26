// Le moulin à mots, la série difficile : sept sacs de trois niveaux. Conjugaison, accords, mots qui se prononcent pareil,
// sens des mots et expressions, analyse de la phrase, orthographe et grands mots à devinettes.
// Une question : [phrase, bonne réponse, pièges, règle rappelée après la réponse, indice après une erreur].
// ___ est le mot à trouver ; [mot] est un mot à regarder. Les pièges sont toujours de vrais mots français.
(function (racine) {
  'use strict';
  var noeud = typeof module !== 'undefined' && module.exports, M = noeud ? require('./donnees.js') : racine.MOULIN_DONNEES;

  var FUTUR = 'Au futur, les fins sont : -rai, -ras, -ra, -rons, -rez, -ront.', IMPARFAIT = 'À l’imparfait, les fins sont : -ais, -ais, -ait, -ions, -iez, -aient.';
  var PASSE = 'Au passé simple, « il » et « elle » finissent par -a, -it, -ut ou -int ; « ils » et « elles » finissent par -èrent, -irent, -urent ou -inrent.';
  var QUI = 'Cherche qui fait l’action, puis regarde la fin du verbe.';
  var VERBES = {
    1: [['Demain, nous ___ à la mer. (partir)', 'partirons', ['partirez', 'partons']], ['Quand tu seras grand, tu ___ le train tout seul. (prendre)', 'prendras', ['prendra', 'prends']],
      ['La semaine prochaine, les élèves ___ le château. (visiter)', 'visiteront', ['visiterons', 'visitent']], ['Plus tard, je ___ vétérinaire. (être)', 'serai', ['serais', 'seras']],
      ['Samedi prochain, vous ___ un gâteau. (faire)', 'ferez', ['faites', 'ferons']], ['Bientôt, il y ___ de la neige sur les toits. (avoir)', 'aura', ['auras', 'a']],
      ['Ce soir, mes cousins ___ dormir à la maison. (venir)', 'viendront', ['viendrons', 'viennent']], ['L’an prochain, ma sœur ___ au collège. (aller)', 'ira', ['iras', 'va']],
      ['Dans une heure, je ___ mes devoirs. (finir)', 'finirai', ['finirais', 'finis']], ['Demain, tu ___ la vérité. (savoir)', 'sauras', ['saura', 'sais']]],
    2: [['Autrefois, le meunier ___ tous les matins. (chanter)', 'chantait', ['chantais', 'chantaient']], ['Quand j’étais petit, je ___ avec une veilleuse. (dormir)', 'dormais', ['dormait', 'dors']],
      ['Avant, nous ___ près de la rivière. (habiter)', 'habitions', ['habitons', 'habitiez']], ['En ce temps-là, les gens ___ à cheval. (voyager)', 'voyageaient', ['voyageait', 'voyagent']],
      ['L’été dernier, vous ___ chaque jour. (nager)', 'nagiez', ['nagez', 'nagions']], ['Hier encore, tu ___ avec moi. (jouer)', 'jouais', ['jouait', 'joues']],
      ['Jadis, les moulins ___ jour et nuit. (tourner)', 'tournaient', ['tournait', 'tournent']], ['Il y a longtemps, ce lac ___ une forêt. (être)', 'était', ['étais', 'étaient']],
      ['Autrefois, nous ___ de la luge ici. (faire)', 'faisions', ['faisons', 'faisiez']], ['Avant l’électricité, on ___ à la bougie. (lire)', 'lisait', ['lisais', 'lisaient']]],
    3: [['Soudain, le loup ___ de la forêt. (sortir)', 'sortit', ['sortirent', 'sortis']], ['Les deux frères ___ le chemin de la montagne. (prendre)', 'prirent', ['prit', 'pris']],
      ['La princesse ___ la porte secrète. (ouvrir)', 'ouvrit', ['ouvrirent', 'ouvris']], ['Les pirates ___ vers l’île au trésor. (naviguer)', 'naviguèrent', ['navigua', 'naviguai']],
      ['Le vieux roi ___ très longtemps. (vivre)', 'vécut', ['vécurent', 'vécus']], ['Ce jour-là, les oiseaux ___ trois fois. (chanter)', 'chantèrent', ['chanta', 'chantai']],
      ['Tout à coup, la sorcière ___ derrière lui. (apparaître)', 'apparut', ['apparurent', 'apparus']], ['Les chevaliers ___ au château avant la nuit. (venir)', 'vinrent', ['vint', 'vins']],
      ['Le petit prince ___ à l’étoile. (parler)', 'parla', ['parlèrent', 'parlai']], ['Enfin, les enfants ___ la lumière au loin. (voir)', 'virent', ['vit', 'vis']]]
  };

  var ADJ = 'L’adjectif s’accorde avec le nom : un e au féminin, un s ou un x au pluriel.', ETRE = 'Avec « être », le participe s’accorde avec le sujet.', AVOIR = 'Avec « avoir », le participe ne s’accorde pas avec le sujet.';
  var NOM = 'Trouve le nom dont on parle : est-il masculin ou féminin ? un seul ou plusieurs ?';
  var ACCORDS = {
    1: [['La sorcière porte une robe ___.', 'noire', ['noir', 'noires']], ['J’ai cueilli des fleurs ___.', 'blanches', ['blancs', 'blanche']], ['Les ___ maisons du village sont en pierre.', 'vieilles', ['vieux', 'vieille']],
      ['Mon chat a les yeux ___.', 'verts', ['vert', 'vertes']], ['La soupe est trop ___.', 'salée', ['salé', 'salées']], ['Ces histoires sont ___.', 'drôles', ['drôle', 'drôlement']],
      ['Il a trouvé deux ___ cailloux.', 'beaux', ['beau', 'belles']], ['La nuit est ___ et calme.', 'douce', ['doux', 'douces']], ['Les routes de montagne sont ___.', 'dangereuses', ['dangereux', 'dangereuse']],
      ['Voici une ___ tarte aux pommes.', 'bonne', ['bon', 'bonnes']]],
    2: [['Les filles sont ___ à l’heure.', 'parties', ['partis', 'partie']], ['Ma tante est ___ hier soir.', 'arrivée', ['arrivé', 'arrivées']], ['Les feuilles sont ___ de l’arbre.', 'tombées', ['tombés', 'tombée']],
      ['Le facteur est ___ ce matin.', 'passé', ['passée', 'passés']], ['Mes frères sont ___ au cinéma.', 'allés', ['allé', 'allées']], ['La lettre est ___ à l’encre bleue.', 'écrite', ['écrit', 'écrites']],
      ['Les fenêtres sont ___ la nuit.', 'fermées', ['fermés', 'fermée']], ['Les gâteaux sont ___ au four.', 'cuits', ['cuit', 'cuites']], ['Ma grand-mère est ___ en été.', 'née', ['né', 'nées']],
      ['Les oiseaux sont ___ au printemps.', 'revenus', ['revenu', 'revenues']]],
    3: [['Les filles ont ___ toute la journée.', 'dansé', ['dansées', 'dansés'], AVOIR], ['Les danseuses sont ___ sur la scène.', 'montées', ['monté', 'montés'], ETRE], ['Mes sœurs ont ___ une cabane.', 'construit', ['construites', 'construits'], AVOIR],
      ['Mes sœurs sont ___ dans la cabane.', 'entrées', ['entré', 'entrés'], ETRE], ['Les élèves ont ___ leur leçon.', 'appris', ['apprise', 'apprises'], AVOIR], ['La meunière a ___ du blé.', 'moulu', ['moulue', 'moulus'], AVOIR],
      ['La farine est ___ dans le sac.', 'versée', ['versé', 'versées'], ETRE], ['Les voisines ont ___ des crêpes.', 'mangé', ['mangées', 'mangés'], AVOIR], ['Les bougies sont ___ sur le gâteau.', 'allumées', ['allumé', 'allumés'], ETRE],
      ['Ma cousine a ___ son sac.', 'perdu', ['perdue', 'perdus'], AVOIR]]
  };

  var H = {
    ces: '« ces » montre plusieurs choses : au singulier, on dit « ce » ou « cette ».', ses: '« ses » veut dire « les siens » : au singulier, on dit « son » ou « sa ».',
    'c’est': '« c’est » : on peut dire « cela est ».', 's’est': '« s’est » se place devant un participe : je me suis, il s’est.', sait: '« sait », c’est le verbe savoir : on peut dire « savait ».',
    ou: '« ou » donne un choix : on peut dire « ou bien ».', 'où': '« où » avec un accent parle d’un lieu ou d’un moment.', la: '« la » se place devant un nom féminin : on peut dire « une ».', 'là': '« là » avec un accent montre un endroit : on peut dire « ici ».',
    'l’a': '« l’a », c’est le verbe avoir : on peut dire « l’avait ».', peu: '« peu » veut dire « pas beaucoup ».', peut: '« peut », c’est le verbe pouvoir avec « il » ou « elle » : on peut dire « pouvait ».', peux: '« peux », c’est le verbe pouvoir avec « je » ou « tu ».',
    leur: '« leur » devant un verbe veut dire « à eux » : il ne prend jamais de s.', leurs: '« leurs » devant un nom au pluriel : plusieurs choses sont à eux.', quand: '« quand » parle du moment : on peut dire « lorsque ».', 'qu’en': '« qu’en », c’est « que » et « en ».',
    sans: '« sans » est le contraire de « avec ».', 's’en': '« s’en » se place devant un verbe : je m’en vais, il s’en va.', 'c’en': '« c’en » veut dire « cela en ».', tout: '« tout » s’emploie avec un nom masculin au singulier.', tous: '« tous » s’emploie avec un nom masculin au pluriel.', toute: '« toute » s’emploie avec un nom féminin au singulier.', 'plutôt': '« plutôt » en un mot veut dire « de préférence ».', 'plus tôt': '« plus tôt » en deux mots est le contraire de « plus tard ».'
  };
  var HOMO = {
    1: [['Regarde ___ étoiles qui brillent là-haut !', 'ces', ['c’est', 's’est']], ['Le chien a perdu ___ poils sur mon lit.', 'ses', ['c’est', 's’est']], ['Écoute : ___ le vent dans les arbres.', 'c’est', ['ces', 's’est']],
      ['Le chat ___ caché sous la table.', 's’est', ['c’est', 'ces']], ['Mon frère ___ déjà nager.', 'sait', ['c’est', 'ses']], ['Demain, ___ mon anniversaire !', 'c’est', ['s’est', 'ses']],
      ['Elle ___ levée très tôt ce matin.', 's’est', ['c’est', 'sait']], ['Mamie cherche ___ lunettes partout.', 'ses', ['s’est', 'sait']], ['La maîtresse ___ tous nos prénoms.', 'sait', ['s’est', 'ces']]],
    2: [['Veux-tu une pomme ___ une poire ?', 'ou', ['où']], ['Dis-moi ___ tu as rangé les clés.', 'où', ['ou']], ['Le jour ___ il a neigé, nous avons fait un bonhomme.', 'où', ['ou']],
      ['Pose ton sac ___, près de la porte.', 'là', ['la', 'l’a']], ['Ce livre, mon père ___ lu deux fois.', 'l’a', ['la', 'là']], ['Le vent fait tourner ___ girouette.', 'la', ['là', 'l’a']],
      ['Il reste un ___ de soupe.', 'peu', ['peut', 'peux']], ['Un escargot ne ___ pas courir.', 'peut', ['peu', 'peux']], ['Si tu veux, tu ___ venir avec nous.', 'peux', ['peut', 'peu']],
      ['La clé ? Le gardien ___ perdue !', 'l’a', ['la', 'là']]],
    3: [['Les enfants rangent ___ jouets.', 'leurs', ['leur']], ['Le maître ___ raconte une histoire.', 'leur', ['leurs']], ['Je rentre ___ il fait nuit.', 'quand', ['qu’en']],
      ['Ce dessin, ___ penses-tu ?', 'qu’en', ['quand']], ['Il est parti ___ son manteau.', 'sans', ['s’en', 'c’en']], ['Le voleur ___ va sur la pointe des pieds.', 's’en', ['sans', 'c’en']],
      ['Il a mangé ___ le gâteau.', 'tout', ['tous', 'toute']], ['Il range ___ ses livres.', 'tous', ['tout', 'toute']], ['J’ai lu ___ la page.', 'toute', ['tout', 'tous']],
      ['Prends le vélo ___ que la voiture.', 'plutôt', ['plus tôt']], ['Ce soir, couche-toi ___ que d’habitude.', 'plus tôt', ['plutôt']]]
  };

  var SENS = {
    1: [['Le contraire de « courageux »', 'peureux', ['brave', 'fort']], ['Le contraire de « avancer »', 'reculer', ['marcher', 'pousser']], ['Le contraire de « généreux »', 'avare', ['gentil', 'riche']],
      ['Le contraire de « ancien »', 'moderne', ['antique', 'âgé']], ['Le contraire de « construire »', 'démolir', ['bâtir', 'dessiner']], ['Le contraire de « rare »', 'fréquent', ['précieux', 'unique']],
      ['Le contraire de « triste »', 'joyeux', ['malheureux', 'pleureur']], ['Le contraire de « accepter »', 'refuser', ['permettre', 'recevoir']], ['Le contraire de « mouillé »', 'sec', ['trempé', 'humide']],
      ['Le contraire de « visible »', 'invisible', ['visiteur', 'clair']]],
    2: [['Presque le même sens que « bateau »', 'navire', ['avion', 'port']], ['Presque le même sens que « rapide »', 'véloce', ['lent', 'solide']], ['Presque le même sens que « effrayé »', 'apeuré', ['rassuré', 'fatigué']],
      ['Presque le même sens que « bâtir »', 'construire', ['détruire', 'peindre']], ['Presque le même sens que « tranquille »', 'paisible', ['bruyant', 'agité']], ['Presque le même sens que « réparer »', 'raccommoder', ['casser', 'abîmer']],
      ['Presque le même sens que « immense »', 'gigantesque', ['minuscule', 'étroit']], ['Presque le même sens que « médecin »', 'docteur', ['malade', 'boulanger']], ['Presque le même sens que « regarder »', 'observer', ['écouter', 'toucher']],
      ['Presque le même sens que « amusant »', 'drôle', ['ennuyeux', 'sérieux']]],
    3: [['« Avoir un chat dans la gorge »', 'être enroué', ['avoir faim', 'aimer les chats']], ['« Donner sa langue au chat »', 'renoncer à deviner', ['crier très fort', 'tirer la langue']], ['« Avoir la tête dans les nuages »', 'rêver', ['voyager', 'être très grand']],
      ['« Il pleut des cordes »', 'il pleut très fort', ['il fait beau', 'une corde tombe']], ['« Poser un lapin »', 'ne pas venir', ['offrir un animal', 'gagner un prix']], ['« Avoir le cœur sur la main »', 'être généreux', ['être malade', 'avoir froid']],
      ['« Tomber dans les pommes »', 's’évanouir', ['aimer les fruits', 'grimper à l’arbre']], ['« Avoir les yeux plus gros que le ventre »', 'se servir trop', ['porter des lunettes', 'voir très loin']], ['« Prendre la mouche »', 'se vexer', ['chasser un insecte', 'courir très vite']],
      ['« Dormir comme un loir »', 'dormir profondément', ['faire un cauchemar', 'dormir dehors']]]
  };

  var NATURES = {
    nom: 'Un nom désigne une personne, un animal ou une chose : on peut mettre « un », « une » ou « des » devant.', verbe: 'Un verbe se conjugue : il change avec « hier » et « demain ».', adjectif: 'Un adjectif dit comment est le nom.',
    'déterminant': 'Un déterminant se place devant le nom : le, une, mon, ces, trois…', pronom: 'Un pronom remplace un nom : il, elle, nous, les…', adverbe: 'Un adverbe ne change jamais : il précise comment, quand ou combien.',
    sujet: 'Le sujet fait l’action : on le trouve avec « Qui est-ce qui… ? ».', 'complément d’objet': 'Le complément d’objet répond à « quoi ? » ou « qui ? » après le verbe.', 'complément de lieu': 'Le complément de lieu répond à « où ? ».', 'complément de temps': 'Le complément de temps répond à « quand ? ».'
  };
  var T3 = ['nom', 'verbe', 'adjectif'], T4 = ['déterminant', 'pronom', 'adverbe', 'adjectif'], F4 = ['sujet', 'complément d’objet', 'complément de lieu', 'complément de temps'];
  var ANALYSE = {
    1: [['Le vent [souffle] sur la colline.', 'verbe', T3], ['La [petite] souris grignote.', 'adjectif', T3], ['Un [moulin] domine le village.', 'nom', T3], ['Les enfants [courent] vite.', 'verbe', T3], ['Il porte un sac [lourd].', 'adjectif', T3],
      ['Le [courage] est une qualité.', 'nom', T3], ['Le soleil [brille] ce matin.', 'verbe', T3], ['Une [vieille] roue tourne encore.', 'adjectif', T3], ['J’aime le [silence] de la nuit.', 'nom', T3], ['Nous [mangeons] du pain.', 'verbe', T3]],
    2: [['[Mon] âne est têtu.', 'déterminant', T4], ['[Elles] chantent dans la cour.', 'pronom', T4], ['L’escargot avance [lentement].', 'adverbe', T4], ['Ce boulanger est [gentil].', 'adjectif', T4], ['[Ces] pommes sont mûres.', 'déterminant', T4],
      ['[Nous] irons au marché.', 'pronom', T4], ['Il pleut [souvent] en automne.', 'adverbe', T4], ['Le chaton est [curieux].', 'adjectif', T4], ['Elle a cueilli [trois] roses.', 'déterminant', T4], ['Mes amis arrivent, je [les] vois !', 'pronom', T4]],
    3: [['[Le meunier] remplit les sacs.', 'sujet', F4], ['Le meunier remplit [les sacs].', 'complément d’objet', F4], ['Les canards nagent [sur l’étang].', 'complément de lieu', F4], ['[Chaque matin], le coq chante.', 'complément de temps', F4],
      ['Dans la forêt vit [un vieux hibou].', 'sujet', F4], ['Ma sœur dessine [un dragon].', 'complément d’objet', F4], ['[Derrière la maison], il y a un puits.', 'complément de lieu', F4], ['Nous partirons [après le repas].', 'complément de temps', F4],
      ['Le facteur apporte [une lettre].', 'complément d’objet', F4], ['Au loin tournent [les ailes du moulin].', 'sujet', F4]]
  };

  var MBP = 'Devant m, b et p, on écrit m au lieu de n.', EXC = 'Exception à retenir : bonbon garde son n devant b.';
  var DOUBLE = 'Ces lettres doubles ne s’entendent pas : on apprend le mot par cœur.', SS = 'Entre deux voyelles, il faut deux s pour faire « sss » ; un seul s fait « zzz ».';
  function muette(ami) { return 'Pour trouver la lettre muette, cherche un mot de la famille : « ' + ami + ' ».'; }
  // [avant le trou, bonnes lettres, après, pièges, règle] : seules les lettres sont proposées, le mot mal écrit n'est jamais affiché
  var LETTRES = {
    1: [['le ta', 'm', 'bour', ['n'], MBP], ['la bala', 'n', 'çoire', ['m'], 'On garde le n devant un ç : le m ne vient que devant m, b et p.'], ['le cha', 'm', 'pion', ['n'], MBP], ['la mo', 'n', 'tagne', ['m'], 'On garde le n devant un t : le m ne vient que devant m, b et p.'], ['le bo', 'n', 'bon', ['m'], EXC],
      ['la ja', 'm', 'be', ['n'], MBP], ['le pri', 'n', 'temps', ['m'], 'On garde le n devant un t : le m ne vient que devant m, b et p.'], ['le ti', 'm', 'bre', ['n'], MBP], ['le ma', 'n', 'teau', ['m'], 'On garde le n devant un t : le m ne vient que devant m, b et p.'], ['la co', 'm', 'pote', ['n'], MBP]],
    2: [['le poi', 'ss', 'on qui nage', ['s', 'ç'], SS], ['la mai', 's', 'on', ['ss', 'z'], SS], ['le cou', 'ss', 'in du lit', ['s', 'ç'], SS], ['la po', 'mm', 'e', ['m'], DOUBLE], ['la ca', 'r', 'otte', ['rr'], '« carotte » : un seul r, mais deux t.'],
      ['le ba', 'll', 'on', ['l'], DOUBLE], ['la co', 'l', 'ère', ['ll'], '« colère » : un seul l.'], ['le ga', 'r', 'age', ['rr'], '« garage » : un seul r.'], ['l’a', 'pp', 'étit', ['p'], '« appétit » : deux p, puis un seul t.'], ['la bai', 'ss', 'e', ['s', 'ç'], SS]],
    3: [['le galo', 'p', '', ['t', 's'], muette('galoper')], ['du lai', 't', ' de vache', ['d', 's'], muette('laitier')], ['le ran', 'g', '', ['t', 'd'], muette('rangée')], ['le refu', 's', '', ['t', 'd'], muette('refuser')], ['le dra', 'p', '', ['t', 's'], muette('drapeau')],
      ['un bon', 'd', ' de lapin', ['t', 'p'], muette('bondir')], ['le sau', 't', '', ['p', 'd'], muette('sauter')], ['le plom', 'b', '', ['p', 'd'], muette('plombier')], ['le tapi', 's', '', ['t', 'd'], muette('tapisser')], ['le regar', 'd', '', ['t', 's'], muette('regarder')], ['le déba', 't', '', ['s', 'd'], muette('débattre')]]
  };

  var MOTS = {
    1: [['hirondelle', ['hi', 'ron', 'del', 'le'], 'Oiseau noir et blanc qui annonce le printemps.'], ['dictionnaire', ['dic', 'tion', 'nai', 're'], 'Gros livre qui explique tous les mots.'], ['astronaute', ['as', 'tro', 'nau', 'te'], 'Il voyage dans l’espace en fusée.'], ['microscope', ['mi', 'cros', 'co', 'pe'], 'On y voit des choses minuscules.'],
      ['calendrier', ['ca', 'len', 'dri', 'er'], 'On y compte les jours et les mois.'], ['labyrinthe', ['la', 'by', 'rin', 'the'], 'On s’y perd avant de trouver la sortie.'], ['thermomètre', ['ther', 'mo', 'mè', 'tre'], 'Il mesure la température.'], ['spectaculaire', ['spec', 'ta', 'cu', 'lai', 're'], 'Tellement beau qu’on en reste bouche bée.']],
    2: [['imagination', ['i', 'ma', 'gi', 'na', 'tion'], 'Elle nous permet d’inventer des histoires.'], ['mathématiques', ['ma', 'thé', 'ma', 'ti', 'ques'], 'La science des nombres et des formes.'], ['extraordinaire', ['ex', 'tra', 'or', 'di', 'nai', 're'], 'Bien plus surprenant que d’habitude.'], ['électricité', ['é', 'lec', 'tri', 'ci', 'té'], 'Elle allume les lampes de la maison.'],
      ['hippopotame', ['hip', 'po', 'po', 'ta', 'me'], 'Il passe ses journées dans la rivière.'], ['respiration', ['res', 'pi', 'ra', 'tion'], 'L’air entre et sort des poumons.'], ['bibliothécaire', ['bi', 'bli', 'o', 'thé', 'cai', 're'], 'Cette personne prête et range les livres.'], ['archéologue', ['ar', 'ché', 'o', 'lo', 'gue'], 'Cette personne fouille la terre pour comprendre le passé.']],
    3: [['métamorphose', ['mé', 'ta', 'mor', 'pho', 'se'], 'La chenille devient papillon : c’est une…'], ['planétarium', ['pla', 'né', 'ta', 'rium'], 'On y admire les étoiles, assis sous un dôme.'], ['parallélogramme', ['pa', 'ral', 'lé', 'lo', 'gram', 'me'], 'Une figure dont les côtés opposés sont parallèles.'], ['multiplication', ['mul', 'ti', 'pli', 'ca', 'tion'], 'Trois fois quatre en est une.'],
      ['hélicoptère', ['hé', 'li', 'cop', 'tè', 're'], 'Il décolle tout droit et peut rester immobile en l’air.'], ['préhistorique', ['pré', 'his', 'to', 'ri', 'que'], 'Comme le mammouth ou l’homme des cavernes.'], ['ponctuation', ['ponc', 'tu', 'a', 'tion'], 'Le point et la virgule en font partie.'], ['démocratie', ['dé', 'mo', 'cra', 'tie'], 'Un pays où le peuple vote.']]
  };

  M.activites[9] = [
    { id: 'verbes', titre: 'Le verbe voyage', quoi: 'Futur, imparfait, passé simple', pain: 'baguette' },
    { id: 'accords', titre: 'Tout s’accorde', quoi: 'Adjectifs et participes', pain: 'brioche' },
    { id: 'homo', titre: 'Pareils à l’oreille', quoi: 'ces, ses, c’est, où, leur…', pain: 'tartelette' },
    { id: 'lettres', titre: 'Les lettres pièges', quoi: 'Doubles, muettes, m ou n', pain: 'eclair' },
    { id: 'sens', titre: 'Le sens des mots', quoi: 'Contraires et expressions', pain: 'cookie' },
    { id: 'analyse', titre: 'La phrase en morceaux', quoi: 'Nom, verbe, sujet…', pain: 'bretzel' },
    { id: 'grandsmots', titre: 'Les grands mots', quoi: 'Une devinette, des syllabes', pain: 'croissant' }
  ];
  M.longueur[9] = 6;

  function question(genre, phrase, bon, choix, consigne, regle, aide, dite, alea) {
    return { t: 'qcm', forme: 'grand', genre: genre, phrase: phrase, bon: bon, choix: M.melanger(choix, alea), consigne: consigne, regle: regle, aide: 'Indice : ' + aide.charAt(0).toLowerCase() + aide.slice(1), dite: dite };
  }
  function avec(p, mot) { return p.replace('___', mot).replace(/ \([^)]*\)/, ''); }
  var CONSIGNES = { verbes: { 1: 'Quelle forme convient, au futur ?', 2: 'Quelle forme convient, à l’imparfait ?', 3: 'Quelle forme convient, au passé simple ?' }, sens: { 1: 'Trouve le contraire.', 2: 'Trouve le mot qui veut dire presque la même chose.', 3: 'Que veut dire cette expression ?' } };
  var F = {
    verbes: function (n, alea) { return M.prendre(VERBES[n], 6, alea).map(function (x) { return question('trou', x[0], x[1], [x[1]].concat(x[2]), CONSIGNES.verbes[n], [0, FUTUR, IMPARFAIT, PASSE][n], QUI, avec(x[0], x[1]), alea); }); },
    accords: function (n, alea) { return M.prendre(ACCORDS[n], 6, alea).map(function (x) { return question('trou', x[0], x[1], [x[1]].concat(x[2]), 'Quel mot est bien accordé ?', x[3] || [0, ADJ, ETRE][n], x[3] ? 'regarde l’auxiliaire : « être » ou « avoir » ? Avec « avoir », pas d’accord avec le sujet.' : NOM, avec(x[0], x[1]), alea); }); },
    homo: function (n, alea) {
      return M.prendre(HOMO[n], 6, alea).map(function (x) { var q = question('trou', x[0], x[1], [x[1]].concat(x[2]), 'Ces mots se prononcent pareil. Lequel va dans la phrase ?', H[x[1]], '', avec(x[0], x[1]), alea); q.aides = {}; x[2].forEach(function (y) { q.aides[y] = 'Indice : ' + H[y] + ' Est-ce que ça marche ici ?'; }); q.aide = q.aides[x[2][0]]; return q; });
    },
    lettres: function (n, alea) {
      return M.prendre(LETTRES[n], 6, alea).map(function (x) { var mot = x[0] + x[1] + x[2]; return question('trou', x[0] + '___' + x[2], x[1], [x[1]].concat(x[3]), n === 3 ? 'Quelle lettre muette finit ce mot ?' : 'Quelles lettres manquent ?', x[4], n === 1 ? 'regarde bien la lettre qui suit le trou.' : n === 2 ? 'imagine le mot écrit. L’as-tu déjà vu dans un livre ?' : 'cherche un mot de la même famille, où la lettre s’entend.', mot, alea); });
    },
    sens: function (n, alea) { return M.prendre(SENS[n], 6, alea).map(function (x) { return question('mot', x[0], x[1], [x[1]].concat(x[2]), CONSIGNES.sens[n], x[0] + (n === 3 ? ', c’est ' : ' : ') + x[1] + '.', n === 1 ? 'cherche un mot qui dit tout l’inverse.' : n === 2 ? 'remplace le mot dans une phrase : le sens doit rester le même.' : 'c’est une image ! Ne la prends pas au mot : dans quel moment dit-on cela ?', '', alea); }); },
    analyse: function (n, alea) { return M.prendre(ANALYSE[n], 6, alea).map(function (x) { return question('mot', x[0], x[1], x[2], n === 3 ? 'Quel est le rôle du groupe en couleur ?' : 'Quelle est la nature du mot en couleur ?', NATURES[x[1]], n === 3 ? 'pose les questions : qui est-ce qui ? quoi ? où ? quand ?' : n === 2 ? 'est-il devant un nom ? remplace-t-il un nom ? précise-t-il comment ?' : 'désigne-t-il une chose, dit-il ce qu’on fait, ou comment c’est ?', x[0].replace(/[[\]]/g, ''), alea); }); },
    grandsmots: function (n, alea) {
      return M.prendre(MOTS[n], 6, alea).map(function (d) {
        var autres = []; if (n > 1) M.melanger(MOTS[n], alea).forEach(function (x) { x[1].forEach(function (y) { if (autres.length < 1 && d[1].length < 6 && d[1].indexOf(y) < 0) autres.push(y); }); });
        return { t: 'ordre', forme: 'syllabes', mot: null, texte: d[0], indice: d[2], solution: d[1].slice(), pieces: M.brouiller(d[1].concat(autres), alea) };
      });
    }
  };
  var avant = M.fabriquer;
  M.fabriquer = function (id, niveau, alea) { return F[id] ? F[id](niveau, alea || Math.random) : avant(id, niveau, alea); };
  M.grands = { VERBES: VERBES, ACCORDS: ACCORDS, HOMO: HOMO, H: H, LETTRES: LETTRES, SENS: SENS, ANALYSE: ANALYSE, NATURES: NATURES, MOTS: MOTS };
  if (noeud) module.exports = M;
})(typeof window !== 'undefined' ? window : this);
