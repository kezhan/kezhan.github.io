// La fabrique des syllabes : une marche par année d'école (ticket K52). Ce fichier ajoute les machines qui manquaient, puis range toutes les machines en six marches :
// ★ (grande section), 1 (CP), 2 (CE1), 3 (CE2), 4 (CM1), 5 (CM2). Le cours anglais, avec ses sons à lui, est dans english.js.
// Chaque machine garde sa case (série, memo) dans la sauvegarde : une machine réparée autrefois le reste, sur quelque marche qu'elle soit rangée.
(function (racine) {
  'use strict';
  var L = typeof module !== 'undefined' && module.exports ? require('./grands.js') : racine.Lecture, O = L.G9, melange = L.melange, choix = O.choix, questions = O.questions;

  /* ───────── CE1 : ail, eil, euil, ouil ───────── */
  L.COMME.ail = 'travail'; L.COMME.eil = 'soleil'; L.COMME.euil = 'fauteuil'; L.COMME.aille = 'paille'; L.COMME.eille = 'abeille'; L.COMME.euille = 'feuille'; L.COMME.ouille = 'grenouille';
  var M = ['ail', 'eil', 'euil'], F = ['aille', 'eille', 'euille', 'ouille'];
  function autres(l, x) { return l.filter(function (y) { return y !== x; }).slice(0, 3); }
  var AIL = [['travail', 'ail', 'Le maçon le finit le soir.'], ['portail', 'ail', 'On le pousse pour entrer dans le jardin.'], ['épouvantail', 'ail', 'Il fait peur aux oiseaux du champ.'], ['soleil', 'eil', 'Il brille dans le ciel.', 'soleil'], ['réveil', 'eil', 'Il sonne le matin.'], ['orteil', 'eil', 'Un doigt de pied.'],
    ['fauteuil', 'euil', 'On s’y assoit bien au fond.'], ['écureuil', 'euil', 'Il cache des noisettes.'], ['abeille', 'eille', 'Elle fait du miel.'], ['bouteille', 'eille', 'On y met de l’eau.'], ['corbeille', 'eille', 'On y pose les fruits.'], ['grenouille', 'ouille', 'Elle saute dans la mare.'], ['citrouille', 'ouille', 'Un gros légume orange.'], ['médaille', 'aille', 'Le champion la porte au cou.']]
    .map(function (d) { return [d[0], d[1], d[0] === 'grenouille' ? ['eille', 'euille'] : autres(/e$/.test(d[1]) ? F : M, d[1]), d[2], d[3] || '']; });

  /* ───────── CE2 : les liaisons. [ce qu'on lit, le son qui relie, pourquoi] ───────── */
  var Z = 'z', T = 't', N = 'n', RIEN = 'aucun son', DE = { z: 'À la fin du petit mot, le « s » ou le « x » se réveille et se lit z.', t: 'À la fin du premier mot, le « t » ou le « d » se réveille et se lit t.', n: 'À la fin du petit mot, le « n » se réveille devant la voyelle.' };
  DE[RIEN] = 'Ce mot commence par un h qui interdit la liaison : on sépare bien les deux mots.';
  var LIAISONS = [['les amis', Z], ['deux enfants', Z], ['aux arbres', Z], ['vous aimez', Z], ['un petit ours', T], ['un grand arbre', T], ['quand il pleut', T], ['un avion', N], ['mon école', N], ['en hiver', N], ['son oncle', N], ['les hiboux', RIEN], ['un héros', RIEN], ['les haricots', RIEN], ['un hamster', RIEN]];
  function liaisons(h) {
    return LIAISONS.map(function (d) {
      return { id: 'liaison-' + d[0].replace(/ /g, '_'), k: 'choix', groupe: d[1], court: 'Quel son relie les mots ?', dit: 'Lis ces mots à voix haute. Quel son entends-tu entre les deux derniers ?', ecrit: 'Lis à voix haute. Quel son entends-tu entre les deux derniers mots ?', montre: { phrase: d[0] },
        options: choix('idee', d[1], [Z, T, N, RIEN].filter(function (x) { return x !== d[1]; }), h), aide: function () { return 'Dis « ' + d[0] + ' » doucement, puis vite. ' + DE[d[1]]; }, fin: { phrase: d[0], note: DE[d[1]], dit: d[0] + '. ' + DE[d[1]] } };
    });
  }
  /* ───────── les textes : [texte, question, bonne réponse, deux autres, l'indice à regarder] ───────── */
  // CE2 : pourquoi ?
  var POURQUOI = [['Lina a mis ses bottes. Le chemin était plein de boue.', 'Pourquoi met-elle des bottes ?', 'À cause de la boue.', 'À cause de la neige.', 'Pour aller danser.', 'Relis la deuxième phrase : elle parle du chemin.'],
    ['Tom parle tout bas. Sa petite sœur vient de s’endormir.', 'Pourquoi parle-t-il tout bas ?', 'Pour ne pas réveiller sa sœur.', 'Parce qu’il a mal à la gorge.', 'Pour dire un secret.', 'Que fait sa petite sœur ?'],
    ['Le chien aboie. Quelqu’un a sonné à la porte.', 'Pourquoi le chien aboie-t-il ?', 'On a sonné.', 'Il a faim.', 'Il veut jouer.', 'Que s’est-il passé juste avant qu’il aboie ?'],
    ['Papi a planté une perche près du jeune arbre. Le vent le penchait.', 'À quoi sert la perche ?', 'À tenir l’arbre droit.', 'À cueillir les fruits.', 'À pêcher.', 'Que faisait le vent à l’arbre ?'],
    ['Nour a rendu le livre ce matin. Samedi, la bibliothèque sera fermée.', 'Pourquoi n’attend-elle pas samedi ?', 'Ce sera fermé.', 'Le livre est déchiré.', 'Elle déteste lire.', 'Que dit-on de la bibliothèque ?'],
    ['Les hirondelles volent vers le sud. Ici, il n’y a presque plus d’insectes.', 'Pourquoi partent-elles ?', 'Pour trouver à manger.', 'Pour voir la mer.', 'Parce qu’on les chasse.', 'Que mangent les hirondelles, et que se passe-t-il ici ?'],
    ['Hugo a éteint la lampe. Il voulait mieux voir les étoiles.', 'Pourquoi a-t-il éteint ?', 'Pour voir les étoiles.', 'Pour dormir.', 'La lampe était cassée.', 'La deuxième phrase dit ce qu’il voulait.'],
    ['Maman goûte la soupe et grimace. Elle a versé le sel deux fois.', 'Pourquoi grimace-t-elle ?', 'La soupe est trop salée.', 'La soupe est trop froide.', 'Elle est fâchée.', 'Qu’a-t-elle mis deux fois ?'],
    ['Le bus n’est pas passé. Sami est venu à l’école à pied.', 'Pourquoi est-il venu à pied ?', 'Il n’y a pas eu de bus.', 'Il habite à côté.', 'Il aime courir.', 'La première phrase donne la raison.'],
    ['On arrose les salades le soir. En plein soleil, l’eau sèche trop vite.', 'Pourquoi arroser le soir ?', 'L’eau sèche moins vite.', 'Les salades dorment.', 'L’eau est plus froide.', 'Que fait l’eau en plein soleil ?']];
  // CM1 : la phrase qui le prouve
  var PREUVES = [['Le vent se leva. Les vitres tremblaient. Léo se cacha sous la couette.', 'Qu’est-ce qui prouve que Léo a peur ?', 'Il se cache sous la couette.', 'Le vent se lève.', 'Les vitres tremblent.', 'Une preuve doit parler de Léo lui-même.'],
    ['Anna a ouvert la lettre. Elle a sauté de joie. Son frère lisait.', 'Qu’est-ce qui prouve que la nouvelle est bonne ?', 'Anna saute de joie.', 'Anna ouvre la lettre.', 'Son frère lit.', 'Cherche ce que fait Anna après avoir lu.'],
    ['Il faisait nuit. Le château avait cent salles. De la poussière couvrait les tables.', 'Qu’est-ce qui prouve que personne n’y vit ?', 'La poussière sur les tables.', 'Les cent salles.', 'La nuit.', 'Qu’est-ce qui disparaîtrait si quelqu’un habitait là ?'],
    ['Le renard avait le ventre creux. La neige tombait. Il fouilla la poubelle.', 'Qu’est-ce qui prouve qu’il a faim ?', 'Il fouille la poubelle.', 'La neige tombe.', 'C’est un renard.', 'Cherche une action : que fait-il pour manger ?'],
    ['Le bateau était bleu. L’eau montait dans la cale. Le capitaine lança une fusée.', 'Qu’est-ce qui prouve que le bateau coule ?', 'L’eau monte dans la cale.', 'Le bateau est bleu.', 'Il y a un capitaine.', 'Que se passe-t-il à l’intérieur du bateau ?'],
    ['Zoé arrive à huit heures. Elle range les livres et corrige les cahiers des élèves.', 'Qu’est-ce qui prouve que Zoé est maîtresse ?', 'Elle corrige les cahiers.', 'Elle arrive à huit heures.', 'Elle range des livres.', 'Beaucoup de gens rangent des livres. Cherche ce que fait seulement une maîtresse.'],
    ['Les feuilles étaient rousses. Le matin, on voyait son souffle. Max mit un pull.', 'Qu’est-ce qui prouve que c’est l’automne ?', 'Les feuilles sont rousses.', 'Max met un pull.', 'C’est le matin.', 'On peut mettre un pull en hiver aussi. Que voit-on surtout en automne ?'],
    ['Le coffre était ouvert. Une vitre était brisée. Le chat dormait.', 'Qu’est-ce qui prouve qu’on est entré par la fenêtre ?', 'La vitre brisée.', 'Le coffre ouvert.', 'Le chat qui dort.', 'La question parle de la fenêtre.'],
    ['Yanis lit l’étiquette deux fois. Il repose le gâteau : il contient des noix.', 'Qu’est-ce qui prouve qu’il évite les noix ?', 'Il repose le gâteau.', 'Il lit l’étiquette.', 'Il est au magasin.', 'Que fait-il après avoir lu « noix » ?']];
  // CM1 : ce que ressent le personnage
  var SENTIMENTS = [['Inès serra la coupe contre elle. Elle n’arrêtait pas de sourire.', 'Que ressent Inès ?', 'De la fierté.', 'De la honte.', 'De l’ennui.', 'Qu’a-t-elle gagné ? Et que fait son visage ?'],
    ['Paul regarda le train s’éloigner. Il garda longtemps la main levée.', 'Que ressent Paul ?', 'De la tristesse.', 'De la colère.', 'De la fierté.', 'Qui fait signe à un train qui part ?'],
    ['Lou relut la consigne, soupira, puis regarda l’horloge pour la dixième fois.', 'Que ressent Lou ?', 'De l’ennui.', 'De la peur.', 'De la joie.', 'Quand regarde-t-on sans cesse l’horloge ?'],
    ['« Encore toi ! » cria-t-il en tapant du pied. Son visage devint rouge.', 'Que ressent-il ?', 'De la colère.', 'De la honte.', 'De la surprise.', 'Il crie et il tape du pied.'],
    ['Le plancher craqua. Sara retint son souffle et n’osa plus bouger.', 'Que ressent Sara ?', 'De la peur.', 'De la joie.', 'De la fierté.', 'Que fait son corps quand elle entend le bruit ?'],
    ['Adam avait cassé le vase de Mamie. Il n’osait plus lever les yeux vers elle.', 'Que ressent Adam ?', 'De la honte.', 'De la colère.', 'De l’ennui.', 'Il a fait une bêtise, et il évite un regard.'],
    ['Elle ouvrit la porte : tous ses amis étaient là, avec un gâteau. Elle resta bouche bée.', 'Que ressent-elle ?', 'De la surprise.', 'De la colère.', 'De l’ennui.', 'S’attendait-elle à les voir ?'],
    ['Le nouveau restait seul sous le préau. Il regardait les autres jouer.', 'Que ressent-il ?', 'De la solitude.', 'De la fierté.', 'De la colère.', 'Avec qui joue-t-il ?'],
    ['Son petit frère avait le même vélo, mais tout neuf. Louis ne lui parla pas de la journée.', 'Que ressent Louis ?', 'De la jalousie.', 'De la peur.', 'De la joie.', 'Que possède son frère, et pas lui ?']];
  // CM1 : qui raconte ?
  var HORS = 'Quelqu’un hors de l’histoire.', RACONTE = [['Ma maîtresse lance la balle, et je cours la chercher. Ma queue bat de joie.', 'Qui raconte ?', 'Le chien.', 'La maîtresse.', HORS, 'Celui qui dit « je » a une queue.'],
    ['Léa ferma son sac. Elle ne savait pas encore que le voyage serait long.', 'Qui raconte ?', HORS, 'Léa.', 'Le conducteur.', 'Personne ne dit « je », et l’on sait une chose que Léa ne sait pas.'],
    ['J’ai épluché cent pommes de terre. Le chef est content de moi.', 'Qui raconte ?', 'Un aide de cuisine.', 'Le chef.', HORS, 'Le chef est content de celui qui parle.'],
    ['On m’ouvre, on me lit, puis on me repose sur l’étagère.', 'Qui raconte ?', 'Un livre.', 'Un lecteur.', HORS, 'Qui est posé sur une étagère ?'],
    ['Le roi bâilla. Dans la cour, les gardes riaient sans qu’il les entende.', 'Qui raconte ?', HORS, 'Le roi.', 'Un garde.', 'Celui qui raconte voit le roi et la cour en même temps. Dit-il « je » ?'],
    ['Maman dit que je suis trop petit pour traverser seul. Ma sœur, elle, a le droit.', 'Qui raconte ?', 'Le petit frère.', 'La maman.', 'La sœur.', 'Qui est trop petit ?'],
    ['L’hiver, je perds mes feuilles. Les oiseaux dorment dans mes branches.', 'Qui raconte ?', 'Un arbre.', 'Un oiseau.', HORS, 'À qui sont les branches ?'],
    ['Emma courait. Derrière elle, le loup avait faim, et il pensait à son dîner.', 'Qui raconte ?', HORS, 'Emma.', 'Le loup.', 'On connaît les pensées du loup, mais personne ne dit « je ».'],
    ['Ce matin, mes élèves étaient agités. J’ai sorti ma flûte, et le calme est revenu.', 'Qui raconte ?', 'L’enseignant.', 'Un élève.', HORS, 'Qui dit « mes élèves » ?']];
  // CM2 : les images des poètes
  var COMP = 'Une comparaison', META = 'Une métaphore', PERSO = 'Une personnification', IM_ = 'Quelle image le poète fait-il ?';
  var IMAGES = [['La lune est une faucille d’or.', META], ['Ses yeux brillent comme deux étoiles.', COMP], ['Le vent murmure et raconte ses voyages.', PERSO], ['La mer est un grand miroir bleu.', META], ['Il court tel un lièvre.', COMP], ['La nuit étend ses bras sur la ville.', PERSO], ['Cette classe est une fourmilière.', META], ['La neige tombe, pareille à du coton.', COMP], ['Le vieux pont se plaint sous les roues.', PERSO], ['Ses cheveux sont une rivière d’or.', META], ['Le lac ressemble à un œil ouvert.', COMP], ['Les fleurs bavardent dans le jardin.', PERSO]];
  var DIT_IMAGE = {}; DIT_IMAGE[COMP] = 'Un mot sert d’outil pour comparer : comme, tel, pareil à, ressembler à.'; DIT_IMAGE[META] = 'On rapproche deux choses sans « comme » : on dit que l’une est l’autre.'; DIT_IMAGE[PERSO] = 'On fait agir une chose comme une personne.';
  function images(h) {
    return IMAGES.map(function (d, i) {
      return { id: 'image-' + i, k: 'choix', groupe: d[1], court: IM_, dit: 'Lis la phrase. ' + IM_, ecrit: IM_, montre: { recit: d[0] }, options: choix('idee', d[1], [COMP, META, PERSO].filter(function (x) { return x !== d[1]; }), h),
        aide: function (v) { return v + ' ? ' + DIT_IMAGE[v] + ' Ce n’est pas le cas ici.'; }, fin: { recit: d[0], phrase: d[1], note: DIT_IMAGE[d[1]], dit: d[1] + '. ' + DIT_IMAGE[d[1]] } };
    });
  }
  // CM2 : presque pareils. [phrase, le bon mot, son presque jumeau, un autre, le sens]
  var PARO = [['Le volcan est entré en ___.', 'éruption', 'irruption', 'érosion', 'La lave jaillit : c’est une éruption. Faire irruption, c’est entrer brusquement.'], ['Ce champignon est ___ : n’y touche pas.', 'vénéneux', 'venimeux', 'généreux', 'Une plante est vénéneuse. Un animal qui pique ou qui mord est venimeux.'],
    ['L’avion ___ sur la piste.', 'atterrit', 'attendrit', 'aplatit', 'Atterrir, c’est se poser à terre. Attendrir, c’est toucher le cœur.'], ['Elle a une belle ___ de timbres.', 'collection', 'collation', 'correction', 'Une collation est un petit repas.'],
    ['Il a payé une ___ pour excès de vitesse.', 'amende', 'amande', 'offrande', 'L’amende se paie. L’amande, avec un a, se mange.'], ['Nous allons ___ la fenêtre cassée.', 'réparer', 'repérer', 'repartir', 'Repérer, c’est trouver la place de quelque chose.'],
    ['Sur la place, une ___ montre le roi à cheval.', 'statue', 'stature', 'tortue', 'La statue est en pierre. La stature est la taille d’une personne.'], ['Le témoin a fait une ___ à la police.', 'déposition', 'disposition', 'composition', 'Une déposition, c’est ce que raconte un témoin.'],
    ['Grand-mère a beaucoup d’___ pour nous.', 'affection', 'infection', 'affectation', 'L’affection est un sentiment tendre. Une infection est une maladie.'], ['La maîtresse nous a ___ du danger.', 'prévenus', 'parvenus', 'provenus', 'Prévenir, c’est avertir. Parvenir, c’est arriver à.']];
  function paro(h) {
    return PARO.map(function (d) {
      var phrase = d[0].replace('___', d[1]);
      return { id: 'paro-' + d[1], k: 'choix', court: 'Quel mot convient ?', dit: 'Lis la phrase. Ces mots se ressemblent, mais un seul convient.', ecrit: 'Quel mot convient ? Ils se ressemblent !', montre: { recit: d[0] }, options: choix('mot', d[1], [d[2], d[3]], h), phrase: phrase,
        aide: function (v) { return 'Pas « ' + v + ' ». ' + d[4]; }, fin: { recit: phrase, note: d[4], dit: phrase + ' ' + d[4] } };
    });
  }
  // CM2 : la même scène, deux voix
  var VOIX = [['« Quelle belle averse ! » dit l’une. « Ma lessive est trempée ! » dit l’autre.', 'Qui parle en premier ?', 'Une jardinière.', 'Celle qui lave le linge.', 'Une marchande de glaces.', 'À qui la pluie fait-elle plaisir ?'],
    ['Nina dit : « Il m’a volé mon ballon. » Jules dit : « Je l’ai trouvé dans l’herbe. »', 'Sur quoi sont-ils d’accord ?', 'Jules a eu le ballon.', 'Jules est un voleur.', 'Nina a perdu le ballon.', 'Cherche ce que disent les deux phrases, sans rien juger.'],
    ['« Encore des travaux ! » grogne un voisin. « Enfin une piste cyclable ! » dit une autre.', 'Que pense la deuxième personne ?', 'Elle est contente.', 'Elle est gênée par le bruit.', 'Elle veut une route.', 'Le petit mot « enfin » en dit long.'],
    ['Le loup dit : « J’ai seulement éternué. » Le cochon dit : « Il a soufflé ma maison ! »', 'Qui cherche une excuse ?', 'Le loup.', 'Le cochon.', 'Les deux.', 'Qui dit « seulement » ?'],
    ['« Il a plongé sans hésiter », dit l’entraîneur. « J’avais si peur ! » dit le plongeur.', 'Que ne savait pas l’entraîneur ?', 'Que le plongeur avait peur.', 'Que le plongeur a sauté.', 'Que l’eau est froide.', 'Un seul des deux connaît ce qui se passe dans sa tête.'],
    ['Affiche : « Le cirque le plus drôle ! » Lina : « J’ai ri une seule fois. »', 'Pourquoi ces avis diffèrent-ils ?', 'L’affiche veut vendre.', 'Lina n’y est pas allée.', 'Il y a deux cirques.', 'À quoi sert une affiche ?'],
    ['« La ville nous a pris nos champs », dit le fermier. « Nous avons un toit », dit la famille.', 'Qui regrette le passé ?', 'Le fermier.', 'La famille.', 'Les deux.', 'Qui parle de ce qu’on lui a pris ?'],
    ['« Mon fils range tout », dit le père. Le fils pense : « S’il ouvrait le placard… »', 'Que cache le fils ?', 'Le placard est en désordre.', 'Il a rangé la cuisine.', 'Il a perdu la clé.', 'Que verrait le père dans le placard ?']];
  // CM2 : le récit à l'envers
  var ENV = 'Que s’est-il passé en premier ?', ENVERS = [['Assis dans le train, Marc souriait. Une heure plus tôt, il courait encore sur le quai.', ENV, 'Marc court sur le quai.', 'Marc s’assoit.', 'Marc sourit.', '« Une heure plus tôt » nous ramène en arrière.'],
    ['La porte était réparée. Le voleur l’avait forcée la veille.', ENV, 'Le voleur force la porte.', 'On répare la porte.', 'On attrape le voleur.', '« Avait forcée » et « la veille » parlent d’un moment plus ancien.'],
    ['Avant de goûter le gâteau, Léa mit la table. Elle avait déjà lavé les fraises.', ENV, 'Léa lave les fraises.', 'Léa met la table.', 'Léa goûte le gâteau.', '« Avait déjà » annonce une action finie avant les autres.'],
    ['Le navire rentra au port. Il avait quitté l’île dès que la tempête s’était calmée.', ENV, 'La tempête se calme.', 'Le navire quitte l’île.', 'Le navire rentre au port.', '« Dès que » : il part après quoi ?'],
    ['Grand-père rit en voyant la photo. On l’avait prise le jour où il apprit à nager.', ENV, 'Il apprend à nager.', 'Il rit.', 'Il voit la photo.', 'La photo montre un jour passé. Lequel ?'],
    ['Nour posa le stylo. La lettre, commencée à midi, était enfin finie.', ENV, 'Elle commence la lettre.', 'Elle finit la lettre.', 'Elle pose le stylo.', 'Cherche l’heure.'],
    ['Le roi pardonna au chevalier, qui avait perdu l’épée reçue de la reine.', ENV, 'La reine donne l’épée.', 'Le chevalier perd l’épée.', 'Le roi pardonne.', 'Pour perdre une épée, il faut d’abord l’avoir.'],
    ['Après avoir nourri le poney, Lou partit. Elle avait d’abord curé ses sabots.', ENV, 'Elle cure les sabots.', 'Elle nourrit le poney.', 'Elle part.', 'Le mot « d’abord » se cache à la fin du texte.'],
    ['Le village fêtait le puits. Sans la sécheresse, personne ne l’aurait creusé.', ENV, 'La sécheresse arrive.', 'On creuse le puits.', 'On fait la fête.', 'Pourquoi a-t-on creusé ?']];
  // CM2 : vérifier une information
  var OUI = 'Le texte le dit.', NON = 'Le texte dit le contraire.', PAS = 'Le texte n’en parle pas.', VERIF = [['Le guépard court plus vite que les autres animaux terrestres, mais pas longtemps.', '« Il peut courir très longtemps. »', NON], ['La baleine bleue est le plus gros animal du monde. Elle mange du krill.', '« Elle mange de tout petits animaux. »', OUI, 'Le krill, ce sont de toutes petites crevettes.'],
    ['Le bambou pousse très vite. Le panda géant s’en nourrit.', '« Le bambou sert à bâtir des maisons. »', PAS], ['La tour Eiffel a été construite pour l’Exposition de 1889.', '« Elle a été construite au XIXe siècle. »', OUI, '1889 est dans le XIXe siècle.'],
    ['Les manchots ne volent pas. Ils nagent très bien.', '« Les manchots volent au-dessus de l’eau. »', NON], ['Le miel se garde des années dans un pot bien fermé.', '« Le miel soigne la toux. »', PAS],
    ['La Lune tourne autour de la Terre en un peu plus de vingt-sept jours.', '« La Lune fait le tour en un seul jour. »', NON], ['Le chocolat est fait avec les graines du cacaoyer, un arbre des pays chauds.', '« Le chocolat vient d’un arbre. »', OUI, 'Le cacaoyer est un arbre.'],
    ['Léonard de Vinci a peint la Joconde. Le tableau est au Louvre, à Paris.', '« Léonard de Vinci aimait la musique. »', PAS], ['La chauve-souris dort le jour et chasse la nuit.', '« Elle chasse quand il fait sombre. »', OUI, 'La nuit, il fait sombre.'],
    ['L’autruche est un oiseau, mais elle est trop lourde pour voler.', '« L’autruche est légère. »', NON], ['Ce pont de pierre a deux mille ans. Il porte encore des piétons.', '« Ce pont a coûté très cher. »', PAS]];
  function verifs(h) {
    return VERIF.map(function (d, i) {
      var q = d[1] + ' Que dit le texte ?', p = { }; p[OUI] = 'Une phrase du texte le dit, parfois avec d’autres mots. ' + (d[3] || ''); p[NON] = 'Le texte en parle, et il affirme autre chose.'; p[PAS] = 'C’est peut-être vrai, mais rien dans ce texte ne permet de le savoir.';
      return { id: 'verif-' + i, k: 'choix', groupe: d[2], court: q, dit: 'Lis le texte. ' + q, ecrit: q, montre: { recit: d[0] }, options: choix('idee', d[2], [OUI, NON, PAS].filter(function (x) { return x !== d[2]; }), h),
        aide: function () { return 'Cherche dans le texte les mots qui parlent de cela. En trouves-tu ? Disent-ils la même chose ?'; }, fin: { recit: d[0], phrase: d[2], note: p[d[2]].trim(), dit: d[2] + ' ' + p[d[2]].trim() } };
    });
  }
  // CM2 : l'essentiel en une phrase
  var RES = 'Quelle phrase résume tout ?', RESUMES = [['Les castors coupent des branches, les empilent et bouchent la rivière pour loger leur famille.', RES, 'Le castor bâtit un barrage.', 'Le castor coupe du bois.', 'La rivière est large.', 'Couper du bois n’est que le début. À quoi cela sert-il ?'],
    ['Nina a cherché sa chatte partout. Le soir, elle l’a trouvée endormie dans le panier à linge.', RES, 'Nina retrouve sa chatte.', 'Nina lave le linge.', 'La chatte dort.', 'Il faut le début et la fin de l’histoire.'],
    ['Autrefois, on s’éclairait à la bougie, puis au gaz. Aujourd’hui, une ampoule suffit.', RES, 'L’éclairage a changé.', 'La bougie éclaire mal.', 'Le gaz est dangereux.', 'Trois époques, une seule chose : laquelle ?'],
    ['Le lièvre, sûr de gagner, s’endormit. La tortue avança sans s’arrêter et arriva la première.', RES, 'La tortue bat le lièvre.', 'Le lièvre fait la sieste.', 'La tortue est lente.', 'Comment finit la course ?'],
    ['L’abeille butine, et le pollen voyage avec elle. Sans elle, bien des fruits manqueraient.', RES, 'L’abeille aide les plantes.', 'L’abeille pique.', 'Les fruits sont sucrés.', 'Que permet l’abeille ?'],
    ['On a planté des arbres, ouvert une fontaine et fermé la rue aux voitures. Les enfants y jouent.', RES, 'La rue est devenue agréable.', 'La fontaine est ouverte.', 'Les voitures sont bruyantes.', 'Quel est l’effet de tous ces changements réunis ?'],
    ['Le coureur tomba, se releva, puis dépassa ses rivaux un à un. Il finit troisième.', RES, 'Il tombe, mais ne renonce pas.', 'Il gagne la course.', 'Il se blesse.', 'Troisième, est-ce gagner ? Que montre sa course ?'],
    ['L’eau gèle dans les fissures, gonfle et fait éclater la roche. Peu à peu, la montagne s’use.', RES, 'Le gel use la montagne.', 'L’eau gèle en hiver.', 'La montagne est haute.', 'Le gel n’est que la cause. Quel est le résultat ?']];
  // CM2 : qui se cache là ?
  var CACHE = [['Molière jouait ses propres pièces. L’auteur du Malade imaginaire mourut en 1673.', 'Qui est mort en 1673 ?', 'Molière.', 'Un malade.', 'Un acteur inconnu.', 'Qui a écrit cette pièce ?'],
    ['Paris attire des millions de visiteurs. La capitale en accueille toute l’année.', 'Que remplace le petit « en » ?', 'Des visiteurs.', 'Paris.', 'Des années.', 'La capitale accueille des… ?'],
    ['Le chien et son maître entrent. Le premier secoue ses poils, le second son manteau.', 'Qui secoue son manteau ?', 'Le maître.', 'Le chien.', 'Tous les deux.', 'Relis dans quel ordre ils sont nommés.'],
    ['Lise écrit à Manon, dont le père est pilote.', 'Le père de qui est pilote ?', 'De Manon.', 'De Lise.', 'De toutes les deux.', '« Dont » reprend le nom placé juste avant.'],
    ['Hugo voulait voir la mer. Il y pensait chaque soir.', 'À quoi pensait-il ?', 'À la mer.', 'Au soir.', 'À Hugo.', '« Y » remplace quelque chose de la première phrase.'],
    ['Tes crayons sont taillés, les miens sont cassés. Prête-m’en un.', 'Que demande-t-on ?', 'Un crayon taillé.', 'Un crayon cassé.', 'Un taille-crayon.', 'À qui sont « les miens » ?'],
    ['L’ogre appela sa femme. Le géant avait faim, et la pauvre tremblait.', 'Qui est « la pauvre » ?', 'La femme de l’ogre.', 'Une voisine.', 'La faim.', 'Qui peut avoir peur de l’ogre ?'],
    ['Le chat que poursuivait le chien sauta sur le mur.', 'Qui saute sur le mur ?', 'Le chat.', 'Le chien.', 'Tous les deux.', 'Cache les mots « que poursuivait le chien ». Que reste-t-il ?'],
    ['Zoé a vu Inès et lui a rendu le livre que Léa lui avait prêté.', 'Qui avait prêté le livre ?', 'Léa.', 'Zoé.', 'Inès.', 'Cherche qui fait l’action de prêter.']];

  var G = O.G, N9 = { liaisons: liaisons, pourquoi: questions('pourquoi', POURQUOI), preuves: questions('preuve', PREUVES), sentiments: questions('sentiment', SENTIMENTS), raconte: questions('raconte', RACONTE), images: images, paro: paro, voix: questions('voix', VOIX), envers: questions('envers', ENVERS), verifs: verifs, resumes: questions('resume', RESUMES), cache: questions('cache', CACHE) };
  function melee(sources, n) { return function (h) { var out = []; sources.forEach(function (f) { out = out.concat(melange(f(h), h).slice(0, n)); }); return out.map(function (e) { delete e.groupe; return e; }); }; }
  function ajoute(serie, e) { e.memo = L.ETAPES[serie].length; L.ETAPES[serie].push(e); }
  ajoute(7, { titre: 'ail, eil, euil, ouille', signe: 'eil', but: 6, lecon: 'Un i et un l à la fin font le petit son de la fin de soleil. Avant eux, la voyelle change tout : un travail, un réveil, un fauteuil, une grenouille.', retiens: 'Un soleil, avec un seul l ; une abeille, avec deux l et un e.', reserve: L.trous('ail', AIL) });
  [{ titre: 'Les liaisons', signe: 'les‿amis', but: 6, lecon: 'Devant une voyelle, une lettre muette se réveille souvent : les amis se lit « lé zami ». Lis à voix haute pour l’entendre.', retiens: 'Dans une liaison, s et x se lisent z, et d se lit t.', reserve: liaisons },
    { titre: 'Pourquoi ?', signe: 'parce que', but: 6, lecon: 'Un texte dit souvent ce qui arrive, puis la raison, sans écrire « parce que ». À toi de relier les deux phrases.', retiens: 'Pour trouver la cause, on se demande : qu’est-ce qui a fait arriver cela ?', reserve: N9.pourquoi },
    { titre: 'La preuve', signe: '« … »', but: 6, lecon: 'Tu as une idée sur le texte ? Trouve dans le texte ce qui la prouve. Une preuve, c’est un détail qui montre que tu as raison.', retiens: 'Une bonne réponse s’appuie sur un passage du texte.', reserve: N9.preuves },
    { titre: 'Dans son cœur', signe: '♥', but: 6, lecon: 'Un auteur écrit rarement « il est triste ». Il montre des gestes, un visage, une voix. Devine le sentiment.', retiens: 'Les gestes d’un personnage disent ce qu’il ressent.', reserve: N9.sentiments },
    { titre: 'Qui raconte ?', signe: 'je, il', but: 6, lecon: 'Si quelqu’un dit « je », il est dans l’histoire : cherche qui c’est. Sinon, celui qui raconte regarde tout du dehors.', retiens: 'Avec « je », un personnage raconte. Sans « je », le narrateur est hors de l’histoire.', reserve: N9.raconte },
    { titre: 'Les images des poètes', signe: 'comme…', but: 6, lecon: 'Une comparaison utilise un outil, comme le mot « comme ». Une métaphore s’en passe. Une personnification fait agir une chose comme une personne.', retiens: 'Avec « comme », c’est une comparaison ; sans outil, c’est une métaphore.', reserve: images },
    { titre: 'Presque jumeaux', signe: 'a/e', but: 6, lecon: 'Une éruption n’est pas une irruption ! Certains mots se ressemblent beaucoup sans avoir le même sens. Choisis celui qui convient.', retiens: 'Une seule lettre peut changer tout le sens d’un mot.', reserve: paro },
    { titre: 'Deux voix', signe: '« » « »', but: 5, lecon: 'Deux personnes peuvent vivre la même chose et la raconter autrement. Demande-toi ce que chacune voit, sait et veut.', retiens: 'Un point de vue dépend de celui qui parle.', reserve: N9.voix },
    { titre: 'Le récit à l’envers', signe: '3 1 2', but: 6, lecon: 'Un récit ne suit pas toujours l’ordre des évènements. Des mots comme « la veille » ou « il avait » nous ramènent en arrière.', retiens: 'L’ordre du récit n’est pas toujours l’ordre des évènements.', reserve: N9.envers },
    { titre: 'Vérifier', signe: 'vrai ?', but: 6, lecon: 'On te donne une information. Le texte la dit-il, dit-il le contraire, ou n’en parle-t-il pas ? Ne réponds pas de mémoire : vérifie dans le texte.', retiens: 'Une phrase peut être vraie sans être dans le texte.', reserve: verifs },
    { titre: 'L’essentiel', signe: '1 phrase', but: 5, lecon: 'Résumer, c’est garder l’idée qui tient tout le texte et laisser les détails.', retiens: 'Un résumé dit ce qui se passe, sans les détails.', reserve: N9.resumes },
    { titre: 'Qui se cache là ?', signe: 'dont, y', but: 6, lecon: 'En, y, dont, le premier, le second : ces mots reprennent quelqu’un ou quelque chose. Retrouve qui.', retiens: 'Devant « en », « y » ou « dont », on cherche le nom qu’ils remplacent.', reserve: N9.cache },
    { titre: 'Le grand atelier', signe: '★', but: 8, lecon: 'Comparer, vérifier, résumer, deviner : on mélange tout !', retiens: 'Un grand lecteur vérifie, relie et imagine.', reserve: melee([images, paro, N9.voix, N9.envers, verifs, N9.resumes, N9.cache], 2) },
    { titre: 'Le grand atelier', signe: '★', but: 8, lecon: 'Familles, morceaux, liaisons, petits mots qui relient : on mélange tout !', retiens: 'Un bon lecteur regarde dans les mots, et entre les mots.', reserve: melee([G.familles, G.morceaux, liaisons, G.qui, G.liens, N9.pourquoi, G.contexte, G.expressions], 2) }
  ].forEach(function (e) { ajoute(9, e); });
  L.ETAPES[9][11].reserve = melee([G.savantes, G.lignes, G.racines, G.titres, N9.preuves, N9.sentiments, N9.raconte], 2);      // le grand atelier du CM1 : rien que ce qu'on y apprend

  /* ═════════════════════════ les six marches ═════════════════════════ */
  function rang(serie, memo) { return L.ETAPES[serie].filter(function (e) { return e.memo === memo; })[0]; }
  L.ranger = function (plan) { return plan.map(function (m) { return m.map(function (x) { var e = rang(x[0], x[1]); e.serie = x[0]; return e; }); }); };
  L.MARCHES = L.ranger([
    [[4, 0], [4, 6], [4, 1], [4, 2], [4, 3], [4, 4], [4, 5]],
    [[4, 7], [4, 8], [4, 9], [4, 10], [7, 0], [7, 1], [7, 2], [7, 3], [7, 9], [7, 10], [4, 11]],
    [[7, 4], [7, 12], [7, 6], [7, 5], [7, 8], [7, 7], [9, 0], [7, 11]],
    [[9, 12], [9, 1], [9, 3], [9, 4], [9, 5], [9, 13], [9, 7], [9, 8], [9, 25]],
    [[9, 2], [9, 14], [9, 6], [9, 15], [9, 16], [9, 9], [9, 10], [9, 11]],
    [[9, 17], [9, 18], [9, 23], [9, 19], [9, 20], [9, 21], [9, 22], [9, 24]]
  ]);
  L.ANNEES = { liaisons: LIAISONS, AIL: AIL, MELEE: melee };
  if (typeof module !== 'undefined' && module.exports) module.exports = L;
  // la page est en anglais : on charge le cours de lecture anglais et ses dessins, juste avant le moteur
  else if (racine.Joueurs && racine.Joueurs.langue && racine.Joueurs.langue() === 'en') racine.document.write(['../jeu-anglais/mots.js', 'english.js', 'dessins-en.js'].map(function (f) { return '<script src="' + f + '"><\/script>'; }).join(''));
})(typeof window !== 'undefined' ? window : globalThis);
