/* Français, CE2, France (même forme que fr-ce1-francais.js) : les lignes du programme de français du cycle 2, année de CE2. Les exercices : exos-fr-ce2.js ; les mots et les textes : mots-fr-ce2.js.
 * Le texte entier n'a pas pu être ouvert depuis cette session : toutes les lignes viennent d'extraits (outils-jeux/sources.md), d'où extrait: true partout.
 * « À relire dans le texte officiel : … » : l'idée est dans le programme ou dans les repères de l'année, mais les mots exacts n'ont pas été vus ; ce n'est pas une citation. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-ce2-francais', pays: 'France', classe: 'CE2', matiere: 'Français', dessins: true,
  carte: { dit: 'On lit de vrais textes, on conjugue, on écrit, on corrige.', dessin: '<svg viewBox="0 0 80 60" aria-hidden="true"><path fill="#fff" stroke="#2b3358" stroke-width="2.500" stroke-linejoin="round" d="M40 14C31 7 18 6 6 9v41c12-3 25-2 34 5 9-7 22-8 34-5V9C62 6 49 7 40 14z"/><path d="M40 14v41" stroke="#2b3358" stroke-width="2.500"/><path d="M13 19c7-1 14 0 20 3M13 29c7-1 14 0 20 3M13 39c7-1 14 0 20 3" fill="none" stroke="#8fb4d8" stroke-width="3.200" stroke-linecap="round"/><path d="M47 22c6-3 13-4 20-3M47 32c6-3 13-4 20-3" fill="none" stroke="#e2543b" stroke-width="3.200" stroke-linecap="round"/><path fill="#f2a52b" stroke="#2b3358" stroke-width="2" stroke-linejoin="round" d="M57 36h9v17l-4.500-4-4.500 4z"/></svg>' },
  suite: 'Lire à voix haute devant quelqu’un, écrire à la main un texte d’une dizaine de lignes et parler devant la classe ne se font pas à l’écran : l’essai en vrai de chaque ligne sert à cela.',
  source: { titre: 'Programme de français du cycle 2, annexe 3 du Bulletin officiel n° 41 du 31 octobre 2024',
    url: 'https://www.education.gouv.fr/sites/default/files/document/Annexe%203%20%E2%80%93%20Programme%20de%20fran%C3%A7ais%20du%20cycle%202-403818.pdf' },
  parties: [
    { nom: 'Lire à voix haute', dessin: 'sons', extrait: true, lignes: [
      ['liaisonsF', 'Les liaisons', 'À relire dans le texte officiel : respecter les liaisons quand on lit à voix haute.', 'liaisonsF', 'jeu-lecture', 'Dis « les amis », puis « les hiboux ». Pourquoi le deuxième ne fait-il pas de bruit entre les mots ?'],
      ['tonF', 'Le ton', 'À relire dans le texte officiel : lire avec le ton qui convient, en suivant la ponctuation et le sens.', 'tonF', 'jeu-histoires', 'Lis la même phrase comme un géant, comme une souris, puis comme un robot. Laquelle est la plus drôle ?'],
      ['traite2F', 'Lire d’une traite', 'À relire dans le texte officiel : lire de plus en plus vite, sans perdre le sens (90 mots par minute à la fin du CE2).', 'traite2F', 'jeu-lecture', 'Lis une page à voix haute pendant une minute et compte les mots. Recommence demain avec la même page.'],
      ['groupeeclairF', 'Plusieurs mots d’un coup d’œil', 'À relire dans le texte officiel : lire les mots par groupes, sans s’arrêter à chacun.', 'groupeeclairF', 'jeu-lecture', 'Dehors, regarde un panneau une seconde, puis ferme les yeux. Qu’y avait-il d’écrit ?'],
      ['poemeF', 'Un poème et ses rimes', 'À relire dans le texte officiel : lire et dire des poèmes.', 'poemeF', 'jeu-histoires', 'Choisis quatre vers, apprends-les, et dis-les ce soir à table. On peut faire les gestes !'],
      ['lisfaisF', 'Lire, et faire', 'À relire dans le texte officiel : lire seul une consigne et l’appliquer.', 'lisfaisF', 'jeu-histoires', 'Écris trois ordres sur trois papiers, et cache-les. Celui qui les trouve doit faire ce qui est écrit.']
    ] },
    { nom: 'Comprendre un texte', dessin: 'texte', extrait: true, lignes: [
      ['conteF', 'Un conte de trois cents ans', 'À relire dans le texte officiel : comprendre un mot inconnu grâce au texte, et découvrir des œuvres du passé.', 'conteF', 'jeu-histoires', 'Demande à un grand un mot qu’on disait quand il était petit, et qu’on ne dit plus. Que voulait-il dire ?'],
      ['preuveF', 'La phrase qui le prouve', 'À relire dans le texte officiel : justifier sa réponse en montrant le passage du texte.', 'preuveF', 'jeu-enquetes', 'Pose une question sur ton livre du soir. La réponse ne compte que si on montre la phrase du doigt.'],
      ['devineouF', 'Ce que le texte ne dit pas', 'À relire dans le texte officiel : comprendre ce qui n’est pas écrit, en reliant les indices.', 'devineouF', 'jeu-enquetes', 'Décris un endroit de la maison sans le nommer : ce qu’on y entend, ce qu’on y sent. Qui devine ?'],
      ['pourquoiF', 'Pourquoi ?', 'À relire dans le texte officiel : trouver la cause d’un évènement ou la raison d’un personnage.', 'pourquoiF', 'jeu-histoires', 'Dans ton livre, choisis un personnage et demande-toi : pourquoi fait-il cela ? Cherche deux raisons.'],
      ['memequiF', 'Qui est qui ?', 'À relire dans le texte officiel : suivre un personnage nommé de plusieurs façons.', 'memequiF', 'jeu-histoires', 'Combien de noms as-tu ? Le petit frère, la championne, le voisin… Écris toutes les façons de te nommer.'],
      ['recitordreF', 'Dans quel ordre ?', 'À relire dans le texte officiel : retrouver l’ordre des évènements d’un récit.', 'recitordreF', 'jeu-histoires', 'Raconte ta journée à l’envers : le diner, le gouter, l’école, le réveil. Attention à ne rien oublier !'],
      ['ficheF', 'La fiche', 'À relire dans le texte officiel : prendre des informations dans un texte documentaire.', 'ficheF', 'jeu-vivant', 'Fais la fiche d’un animal de ton quartier : où il vit, ce qu’il mange, ce qu’il fait la nuit.'],
      ['renardF', 'Une image avec des mots', 'À relire dans le texte officiel : comprendre et gouter une image poétique.', 'renardF', 'jeu-histoires', 'Regarde un objet de la cuisine et trouve à quoi il ressemble. Dis l’image sans dire le nom : qui trouve ?']
    ] },
    { nom: 'Les mots et leurs familles', dessin: 'mots', extrait: true, lignes: [
      ['famillesmotsF', 'Des mots de la même famille', 'À relire dans le texte officiel : regrouper des mots de la même famille.', 'famillesmotsF', 'jeu-moulin', 'Prends le mot « main » et cherche sa famille : manuel, manche… Combien en trouves-tu à deux ?'],
      ['prefixes2F', 'Un début qui change tout', 'À relire dans le texte officiel : comprendre et utiliser les préfixes les plus courants.', 'prefixes2F', 'jeu-moulin', 'Parapluie, parasol, parachute : invente un « para… » pour protéger des chatouilles, et dessine-le.'],
      ['suffixes2F', 'Une fin qui change tout', 'À relire dans le texte officiel : comprendre et utiliser les suffixes les plus courants.', 'suffixes2F', 'jeu-moulin', 'Qu’est-ce qui est lavable, mangeable, pliable ? Trouve un objet pour chacun dans la maison.'],
      ['entreeF', 'Sous quel mot chercher ?', 'À relire dans le texte officiel : chercher un mot dans le dictionnaire.', 'entreeF', 'jeu-orthographe', 'Prends un mot dans un livre et cours le chercher dans un dictionnaire. Était-il écrit pareil ?'],
      ['alphabet2F', 'L’ordre du dictionnaire', 'À relire dans le texte officiel : ranger des mots dans l’ordre alphabétique, même s’ils commencent pareil.', 'alphabet2F', 'jeu-orthographe', 'Range dix livres par ordre alphabétique de titre. Que fait-on quand deux titres commencent pareil ?'],
      ['articleF', 'Lire un article', 'À relire dans le texte officiel : lire un article de dictionnaire et choisir le bon sens.', 'articleF', 'jeu-origines', 'Ouvre un dictionnaire au hasard. Trouve un mot qui a au moins trois sens, et lis-les à quelqu’un.']
    ] },
    { nom: 'Le sens des mots', dessin: 'mots', extrait: true, lignes: [
      ['forceF', 'Du plus faible au plus fort', 'À relire dans le texte officiel : ranger des mots selon leur intensité.', 'forceF', 'jeu-emotions', 'Marche, trotte, galope : fais les trois dans le couloir. Et entre content et fou de joie, que mets-tu ?'],
      ['remplacerF', 'Le verbe précis', 'À relire dans le texte officiel : remplacer un mot trop vague par un mot précis.', 'remplacerF', 'jeu-histoires', 'Pendant tout le repas, interdiction de dire « faire » ! Celui qui se trompe débarrasse la table.'],
      ['contraire2F', 'Le contraire, ça dépend', 'À relire dans le texte officiel : trouver le contraire d’un mot selon la phrase.', 'contraire2F', 'jeu-grammaire', 'Un vieux monsieur, un vieux pull : quel est le contraire ? Cherche un autre mot à deux contraires.'],
      ['propreF', 'Pour de vrai, ou en image', 'À relire dans le texte officiel : distinguer le sens propre et le sens figuré.', 'propreF', 'jeu-origines', 'Dessine « il pleut des cordes » pour de vrai. Fais deviner l’expression à quelqu’un.'],
      ['expressionsF', 'Les expressions', 'À relire dans le texte officiel : comprendre des expressions imagées courantes.', 'expressionsF', 'jeu-origines', 'Demande à un grand son expression préférée, et ce qu’elle veut dire. Dans une autre langue, ça marche ?'],
      ['registreF', 'Avec les amis, ou à la directrice', 'À relire dans le texte officiel : reconnaitre un mot familier et un mot courant.', 'registreF', 'jeu-poste', 'Dis à ton doudou « j’ai faim » de trois façons : à un ami, à un voisin, à une reine.']
    ] },
    { nom: 'La phrase', dessin: 'phrase', extrait: true, lignes: [
      ['typesphraseF', 'Raconter, demander, ordonner', 'À relire dans le texte officiel : reconnaitre les phrases déclaratives, interrogatives et impératives.', 'typesphraseF', 'jeu-grammaire', 'Pendant une minute, on ne se parle qu’avec des questions. Le premier qui répond a perdu !'],
      ['motquestionF', 'Le mot qui interroge', 'À relire dans le texte officiel : poser une question avec le mot qui convient.', 'motquestionF', 'jeu-enquetes', 'Joue au journaliste : pose à quelqu’un une question avec où, quand, pourquoi et combien.'],
      ['nonplusF', 'Jamais, plus, rien, personne', 'À relire dans le texte officiel : construire une phrase négative.', 'nonplusF', 'jeu-grammaire', 'Trouve une chose que tu ne fais jamais, une que tu ne fais plus, et un endroit où il n’y a personne.'],
      ['exclamationF', 'Quelle surprise !', 'À relire dans le texte officiel : reconnaitre et construire une phrase exclamative.', 'exclamationF', 'jeu-grammaire', 'Regarde par la fenêtre et dis trois phrases qui commencent par « quel » ou « quelle ».'],
      ['ponctuerF', 'Poser les signes', 'À relire dans le texte officiel : utiliser le point, la virgule et le point d’interrogation.', 'ponctuerF', 'jeu-grammaire', 'Lis tout haut une phrase sans t’arrêter aux virgules, puis en t’arrêtant. Qu’est-ce qui change ?'],
      ['roleF', 'Le sujet et le verbe', 'À relire dans le texte officiel : trouver le sujet et le verbe de la phrase.', 'roleF', 'jeu-grammaire', 'Écris une phrase et découpe-la en morceaux. Où est le verbe ? Et de qui parle-t-on ?'],
      ['complementsF', 'Où, quand, comment', 'À relire dans le texte officiel : trouver les compléments, et ceux qu’on peut enlever.', 'complementsF', 'jeu-grammaire', 'Commence par « Le chat dort ». Chacun ajoute à son tour où, quand ou comment. Jusqu’où irez-vous ?'],
      ['autredebutF', 'Commencer autrement', 'À relire dans le texte officiel : déplacer un complément dans la phrase.', 'autredebutF', 'jeu-grammaire', 'Dis « je bois un chocolat le matin » en commençant par la fin. Et maintenant, avec une autre phrase ?']
    ] },
    { nom: 'Les sortes de mots', dessin: 'accords', extrait: true, lignes: [
      ['crayonsF', 'Une couleur par sorte de mot', 'À relire dans le texte officiel : reconnaitre le nom, le verbe, le déterminant, l’adjectif et le pronom.', 'crayonsF', 'jeu-grammaire', 'Recopie une phrase d’un livre et souligne chaque sorte de mot avec sa couleur.'],
      ['pronomsF', 'Il, elle, ils, elles', 'À relire dans le texte officiel : remplacer le sujet par un pronom.', 'pronomsF', 'jeu-grammaire', 'Parle de quelqu’un de la pièce en disant seulement « il » ou « elle ». Les autres trouvent-ils qui c’est ?'],
      ['adverbesF', 'Lentement, doucement', 'À relire dans le texte officiel : reconnaitre un adverbe, et savoir qu’il ne change pas.', 'adverbesF', 'jeu-grammaire', 'Lave-toi les dents lentement, joyeusement, puis sérieusement. Les autres devinent l’adverbe.'],
      ['enrichirF', 'La place de l’adjectif', 'À relire dans le texte officiel : enrichir un groupe du nom avec un adjectif.', 'enrichirF', 'jeu-grammaire', 'Décris ton gouter avec cinq adjectifs. Lesquels vont devant le nom ? Lesquels vont derrière ?']
    ] },
    { nom: 'Les accords', dessin: 'accords', extrait: true, lignes: [
      ['transformerF', 'La phrase se transforme', 'À relire dans le texte officiel : repérer tout ce qui change quand le nom ou le sujet change.', 'transformerF', 'jeu-grammaire', 'Dis « le petit chat noir dort », puis mets-en deux, puis cent. Combien de mots as-tu changés ?'],
      ['adjectifecritF', 'Accorder l’adjectif', 'À relire dans le texte officiel : accorder l’adjectif avec le nom.', 'adjectifecritF', 'jeu-orthographe', 'Écris une étiquette pour trois objets de ta chambre, chacune avec un adjectif bien accordé.'],
      ['sujetverbeF', 'Accorder le verbe', 'À relire dans le texte officiel : accorder le verbe avec son sujet, même quand un autre nom se glisse entre les deux.', 'sujetverbeF', 'jeu-orthographe', 'Écris « le chien des voisins aboie ». Qui aboie ? Souligne-le. Et si c’étaient les chiens du voisin ?']
    ] },
    { nom: 'Le verbe : le présent et ses modèles', dessin: 'temps', extrait: true, lignes: [
      ['groupeverbesF', 'Comme chanter, ou pas', 'À relire dans le texte officiel : reconnaitre les verbes en « -er » du premier groupe.', 'groupeverbesF', 'jeu-grammaire', 'Cite dix verbes de ce que tu as fait aujourd’hui. Combien se conjuguent comme « chanter » ?'],
      ['tracesF', 'Quel est ce verbe ?', 'À relire dans le texte officiel : trouver l’infinitif d’un verbe conjugué.', 'tracesF', 'jeu-grammaire', 'Dis un verbe conjugué, l’autre répond « il faut… » et l’infinitif. Dix verbes en une minute ?'],
      ['irrpresentF', 'Les grands verbes au présent', 'À relire dans le texte officiel : conjuguer au présent faire, aller, dire, venir, pouvoir, voir, vouloir, prendre.', 'irrpresentF', 'jeu-grammaire', 'Lance un dé : un pour je, deux pour tu… Conjugue « aller » avec la personne qui sort.']
    ] },
    { nom: 'Le verbe et le temps', dessin: 'temps', extrait: true, lignes: [
      ['moment2F', 'Passé, présent, futur', 'À relire dans le texte officiel : dire si un verbe est au passé, au présent ou au futur.', 'moment2F', 'jeu-grammaire', 'Écoute ce que disent les gens à table : parlent-ils d’avant, de maintenant, ou de demain ?'],
      ['irrimparfaitF', 'L’imparfait', 'À relire dans le texte officiel : conjuguer les verbes fréquents à l’imparfait.', 'irrimparfaitF', 'jeu-grammaire', 'Demande à un grand : « Quand tu étais petit, que faisais-tu le mercredi ? » Écoute la fin des verbes.'],
      ['irrfuturF', 'Le futur', 'À relire dans le texte officiel : conjuguer les verbes fréquents au futur.', 'irrfuturF', 'jeu-grammaire', 'Écris trois choses que tu feras cet été et cache le papier. Tu le reliras à la rentrée.'],
      ['pcavoirF', 'Le passé composé', 'À relire dans le texte officiel : conjuguer au passé composé avec « avoir ».', 'pcavoirF', 'jeu-grammaire', 'Ce soir, raconte ta journée avec cinq phrases qui commencent par « j’ai ».'],
      ['auxiliaireF', 'Être ou avoir ?', 'À relire dans le texte officiel : choisir « être » ou « avoir » au passé composé.', 'auxiliaireF', 'jeu-grammaire', 'Venir, tomber, manger, partir, rire : avec « je suis » ou avec « j’ai » ? Dis-les tout haut.'],
      ['pcetreF', 'Elles sont parties', 'À relire dans le texte officiel : accorder le participe passé employé avec « être ».', 'pcetreF', 'jeu-orthographe', 'Écris « je suis allé » ou « je suis allée » : et ta sœur, et tes cousins, comment l’écriraient-ils ?'],
      ['quatretempsF', 'Les quatre temps', 'À relire dans le texte officiel : reconnaitre et écrire un verbe à chacun des quatre temps.', 'quatretempsF', 'jeu-grammaire', 'Prends la phrase « je mange une pomme » et fais-la voyager : hier, autrefois, demain.']
    ] },
    { nom: 'Les petits mots qui se ressemblent', dessin: 'lettres', extrait: true, lignes: [
      ['cesF', 'Ces, ses', 'À relire dans le texte officiel : distinguer à l’écrit des mots qui se prononcent pareil.', 'cesF', 'jeu-orthographe', 'Montre « ces chaussures-là », puis dis « ses chaussures » en regardant quelqu’un. Vois-tu la différence ?'],
      ['cestF', 'C’est, s’est', 'À relire dans le texte officiel : distinguer à l’écrit des mots qui se prononcent pareil.', 'cestF', 'jeu-orthographe', 'Écris un secret qui commence par « c’est », et une bêtise du chat qui commence par « il s’est ».'],
      ['ouF', 'Ou, où', 'À relire dans le texte officiel : distinguer à l’écrit des mots qui se prononcent pareil.', 'ouF', 'jeu-orthographe', 'Écris une question avec les deux : où veux-tu aller, à la mer ou à la montagne ? Qui répond ?'],
      ['mesmaisF', 'Mes, mais', 'À relire dans le texte officiel : distinguer à l’écrit des mots qui se prononcent pareil.', 'mesmaisF', 'jeu-orthographe', 'Finis cette phrase de trois façons : « J’adore mes chaussettes, mais… »'],
      ['peuxF', 'Peu, peut, peux', 'À relire dans le texte officiel : distinguer à l’écrit des mots qui se prononcent pareil.', 'peuxF', 'jeu-orthographe', 'Écris un mot doux qui commence par « je peux » et un autre où il y a « un peu ».'],
      ['motsjumeauxF', 'Ver, verre, vert, vers', 'À relire dans le texte officiel : écrire autrement des mots qui se disent pareil.', 'motsjumeauxF', 'jeu-orthographe', 'Dessine un ver vert qui va vers un verre. Dis-le vite trois fois, puis écris-le dessous.']
    ] },
    { nom: 'Écrire les mots', dessin: 'lettres', extrait: true, lignes: [
      ['muettefinaleF', 'La lettre qui se tait', 'À relire dans le texte officiel : trouver une lettre muette grâce à un mot de la même famille.', 'muettefinaleF', 'jeu-orthographe', 'Un corps, une dent, un doigt : cherche sur toi un mot qui cache une lettre muette.'],
      ['vieuxsF', 'Le secret du chapeau', 'À relire dans le texte officiel : relier des mots de la même famille pour retenir leur orthographe.', 'vieuxsF', 'jeu-origines', 'En anglais, forêt se dit « forest » et hôpital « hospital ». Que vois-tu sous le chapeau ?'],
      ['accentdoubleF', 'Accent, ou lettre double', 'À relire dans le texte officiel : écrire le bon accent, ou aucun devant une consonne double.', 'accentdoubleF', 'jeu-orthographe', 'Cherche dans la cuisine une assiette, une crème, une poubelle. Lesquelles ont un accent ?'],
      ['pluriel2F', 'Des pluriels bizarres', 'À relire dans le texte officiel : écrire le pluriel des noms, même particuliers.', 'pluriel2F', 'jeu-orthographe', 'Invente une histoire avec un hibou, des bijoux, des cailloux et des genoux. Écris la fin.'],
      ['invariables2F', 'Les mots qui ne changent jamais', 'À relire dans le texte officiel : écrire de mémoire des mots invariables fréquents.', 'invariables2F', 'jeu-ecriture', 'Écris « aujourd’hui » sur un papier et colle-le sur le frigo. Demain, écris-le sans regarder.'],
      ['copieF', 'Copier de mémoire', 'À relire dans le texte officiel : copier des mots et des groupes de mots sans erreur.', 'copieF', 'jeu-ecriture', 'Lis une phrase, ferme le livre et écris-la. Rouvre : combien de mots sont exactement pareils ?']
    ] },
    { nom: 'Écrire un texte', dessin: 'ecrire', extrait: true, lignes: [
      ['dictee2F', 'La dictée à étiquettes', 'À relire dans le texte officiel : écrire une phrase sous la dictée.', 'dictee2F', 'jeu-ecriture', 'Dicte trois phrases à un grand. Choisis des pièges : c’est toi qui corriges !'],
      ['corriger2F', 'Je relis et je corrige', 'À relire dans le texte officiel : relire et améliorer ce qu’on a écrit.', 'corriger2F', 'jeu-poste', 'Relis un vieux cahier avec un crayon vert. Que saurais-tu corriger aujourd’hui ?'],
      ['repetitionF', 'Ne pas se répéter', 'À relire dans le texte officiel : éviter les répétitions avec un pronom.', 'repetitionF', 'jeu-histoires', 'Raconte une histoire de loup en disant une seule fois « le loup ». Comment l’appelles-tu après ?'],
      ['connecteursF', 'Car, donc, mais', 'À relire dans le texte officiel : relier ses phrases avec les mots qui conviennent.', 'connecteursF', 'jeu-histoires', 'Explique une recette avec « d’abord », « ensuite » et « enfin ». Quelqu’un la suit sans rien ajouter.'],
      ['lettreF', 'Écrire une lettre', 'À relire dans le texte officiel : écrire un texte en respectant sa forme, comme une lettre.', 'lettreF', 'jeu-poste', 'Écris une vraie lettre à quelqu’un que tu aimes, colle un timbre, et attends la réponse.']
    ] }
  ]
});
