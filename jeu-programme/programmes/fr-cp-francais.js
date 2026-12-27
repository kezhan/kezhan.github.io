/* Français, CP, France (même forme que fr-cp-maths.js) : les lignes du programme de français du cycle 2, année de CP.
 * Le texte entier n'a pas pu être ouvert depuis cette session : toutes les lignes viennent d'extraits (outils-jeux/sources.md), d'où extrait: true partout.
 * « À relire dans le texte officiel : … » : l'idée est dans le programme, mais les mots exacts n'ont pas été vus ; ce n'est pas une citation.
 * Les parties 2 à 6 suivent la progression des sons de mots-fr.js (cinq étapes) : un mot à lire n'emploie que des lettres déjà vues. dessins : chaque ligne a son dessin. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-cp-francais', pays: 'France', classe: 'CP', matiere: 'Français', dessins: true,
  carte: { dit: 'On écoute les sons, on lit ses premiers mots, on écrit.', dessin: '<svg viewBox="0 0 80 60" aria-hidden="true"><path fill="#fff" stroke="#2b3358" stroke-width="2.500" stroke-linejoin="round" d="M40 15C31 8 18 8 6 11v40c12-3 25-3 34 4 9-7 22-7 34-4V11C62 8 49 8 40 15z"/><path d="M40 15v40" stroke="#2b3358" stroke-width="2.500"/><g font-size="25" font-weight="800" text-anchor="middle"><text x="23" y="40" fill="#e2543b">ch</text><text x="57" y="40" fill="#2f74b8">ou</text></g></svg>' },
  suite: 'Le français du CE1 et du CE2 n’est pas encore dans le cahier. Quelques écritures plus rares (soleil, fauteuil, addition, taxi) ne sont pas encore travaillées ici.',
  source: { titre: 'Programme de français du cycle 2, annexe 3 du Bulletin officiel n° 41 du 31 octobre 2024',
    url: 'https://www.education.gouv.fr/sites/default/files/document/Annexe%203%20%E2%80%93%20Programme%20de%20fran%C3%A7ais%20du%20cycle%202-403818.pdf' },
  parties: [
    { nom: 'J’écoute les sons', dessin: 'sons', extrait: true, lignes: [
      ['syllabesF', 'Le tambour des syllabes', 'À relire dans le texte officiel : découper un mot entendu en syllabes.', 'syllabesF', 'jeu-moulin', 'Frappe dans tes mains les syllabes de ton prénom, puis celles de tout ce qu’il y a sur la table.'],
      ['debutF', 'Ça commence pareil', 'À relire dans le texte officiel : repérer le son qui commence un mot.', 'debutF', 'jeu-orthographe', 'À table, cherche trois choses qui commencent comme « pomme ». Et une autre qui commence comme « salade ».'],
      ['rimesF', 'Ça rime', 'À relire dans le texte officiel : repérer des mots qui finissent par les mêmes sons.', 'rimesF', 'jeu-grammaire', 'Invente une phrase bête qui rime : « Le chat a mis du chocolat sur… » À toi de finir.'],
      ['presentF', 'Où est le son ?', 'À relire dans le texte officiel : dire si un son est dans un mot, et à quel endroit.', 'presentF', 'jeu-moulin', 'Choisis un son avec un grand. Le premier qui l’entend dans la conversation lève la main.']
    ] },
    { nom: 'Lire, étape 1 : a, i, o, l, m, ch…', dessin: 'lettres', extrait: true, lignes: [
      ['sons1F', 'Les premiers sons', 'À relire dans le texte officiel : associer une lettre, ou un groupe de lettres, au son qu’il écrit. Les plus fréquents et les plus réguliers d’abord.', 'sons1F', 'jeu-lecture', 'Cherche la lettre « m » sur trois emballages de la cuisine. Entends-tu le début de « moto » à chaque fois ?'],
      ['fondre1F', 'Coller les lettres', 'À relire dans le texte officiel : fusionner les sons pour lire une syllabe.', 'fondre1F', 'jeu-lecture', 'Écris « l » et « a » sur deux papiers. Rapproche-les tout doucement en lisant. Puis change le « a » en « i ».'],
      ['mots1F', 'Mes premiers mots', 'À relire dans le texte officiel : lire des mots formés de lettres et de sons déjà étudiés.', 'mots1F', 'jeu-lecture', 'Un grand écrit « mur » et « lune » sur des papiers. Lis-les, et va toucher le mur.'],
      ['ecrire1F', 'J’écris mes premiers mots', 'À relire dans le texte officiel : encoder des syllabes et des mots avec les lettres et les sons étudiés.', 'ecrire1F', 'jeu-orthographe', 'Écris « lama » avec des lettres découpées dans un journal. Et si tu enlèves une syllabe ?']
    ] },
    { nom: 'Lire, étape 2 : p, t, f, b, ou…', dessin: 'lettres', extrait: true, lignes: [
      ['sons2F', 'D’autres sons', 'À relire dans le texte officiel : associer une lettre, ou un groupe de lettres, au son qu’il écrit.', 'sons2F', 'jeu-lecture', 'Dans la rue, cherche « ou » sur les enseignes et les panneaux. Combien en trouves-tu ?'],
      ['fondre2F', 'Des syllabes plus longues', 'À relire dans le texte officiel : lire et écrire des syllabes de plus en plus longues.', 'fondre2F', 'jeu-lecture', 'Lis la première syllabe des mots d’une boite de céréales. Laquelle est la plus longue ?'],
      ['outilsF', 'Les petits mots', 'À relire dans le texte officiel : mémoriser les mots fréquents, pour les lire et les écrire sans chercher.', 'outilsF', 'jeu-poste', 'Prends un livre. Combien de fois trouves-tu « les » sur une page ? Devine avant de compter.'],
      ['mots2F', 'Des mots à lire', 'À relire dans le texte officiel : lire des mots de plus en plus vite, sans erreur.', 'mots2F', 'jeu-poste', 'Un grand cache un papier « Regarde sous le lit ». Trouve-le, lis-le, et regarde !'],
      ['phrases2F', 'Des phrases à lire', 'À relire dans le texte officiel : lire et comprendre des phrases.', 'phrases2F', 'jeu-lecture', 'Pose ton doudou sous la table, puis sur la table. Un grand écrit la phrase : est-elle vraie ?'],
      ['ecrire2F', 'J’écris des mots', 'À relire dans le texte officiel : écrire sous la dictée des syllabes et des mots.', 'ecrire2F', 'jeu-orthographe', 'Écris la liste des courses avec un grand : tomate, radis, pomme. Raye chaque mot au magasin.']
    ] },
    { nom: 'Lire, étape 3 : on, an, oi, c, g…', dessin: 'lettres', extrait: true, lignes: [
      ['sons3F', 'Deux lettres pour un son', 'À relire dans le texte officiel : associer un groupe de lettres au son qu’il écrit.', 'sons3F', 'jeu-moulin', 'Cherche « on » dans les prénoms de ta famille et de tes amis. Qui en a un ?'],
      ['fondre3F', 'Des syllabes à coller', 'À relire dans le texte officiel : fusionner les sons pour lire une syllabe.', 'fondre3F', 'jeu-lecture', 'Dis « r », puis « oi », comme dans « roi ». Quels autres mots riment avec « roi » ? Trouves-en trois.'],
      ['mots3F', 'Des mots à lire', 'À relire dans le texte officiel : lire des mots de plus en plus vite, sans erreur.', 'mots3F', 'jeu-lecture', 'Colle une étiquette sur cinq objets de ta chambre. Mélange-les, puis remets-les à leur place.'],
      ['phrases3F', 'Des phrases à lire', 'À relire dans le texte officiel : lire et comprendre des phrases.', 'phrases3F', 'jeu-histoires', 'Lis à voix haute une phrase de ton livre du soir. Recommence comme un loup, puis comme une souris.'],
      ['ecrire3F', 'J’écris des mots', 'À relire dans le texte officiel : écrire sous la dictée des mots, avec leurs lettres muettes.', 'ecrire3F', 'jeu-orthographe', 'Écris un mot sur une vitre pleine de buée. Quelqu’un arrive-t-il à le lire avant qu’il s’efface ?']
    ] },
    { nom: 'Lire, étape 4 : in, eau, ai, eu, gn…', dessin: 'lettres', extrait: true, lignes: [
      ['sons4F', 'Le même son, d’autres lettres', 'À relire dans le texte officiel : connaitre plusieurs façons d’écrire un même son.', 'sons4F', 'jeu-orthographe', 'Moto, gâteau, chaud : le même son s’écrit de trois façons. Cherche-les sur la carte d’un restaurant.'],
      ['fondre4F', 'Des syllabes à coller', 'À relire dans le texte officiel : fusionner les sons pour lire une syllabe.', 'fondre4F', 'jeu-lecture', 'Invente un mot qui n’existe pas, écris-le, et fais-le lire à un grand. Que veut-il dire ?'],
      ['mots4F', 'Des mots plus longs', 'À relire dans le texte officiel : lire des mots de plus en plus longs, avec leurs lettres muettes.', 'mots4F', 'jeu-lecture', 'Au magasin, trouve une étiquette que tu sais lire tout seul. Vérifie en regardant ce qu’il y a dessous.'],
      ['phrases4F', 'Des phrases à lire', 'À relire dans le texte officiel : lire et comprendre des phrases.', 'phrases4F', 'jeu-histoires', 'Écris une devinette sur un animal et glisse-la dans la poche de quelqu’un.'],
      ['ecrire4F', 'J’écris des mots', 'À relire dans le texte officiel : écrire sous la dictée des mots, avec leurs lettres muettes.', 'ecrire4F', 'jeu-orthographe', 'Écris « le château » sur un carton, plante-le devant ta construction, et fais visiter.']
    ] },
    { nom: 'Lire, étape 5 : ph, ç, h, y…', dessin: 'lettres', extrait: true, lignes: [
      ['sons5F', 'Les lettres qui changent', 'À relire dans le texte officiel : connaitre les lettres qui changent de son selon leurs voisines.', 'sons5F', 'jeu-orthographe', 'Dans « garage », la lettre « g » se dit de deux façons. Les entends-tu ? Cherche un autre mot comme ça.'],
      ['fondre5F', 'Des syllabes à coller', 'À relire dans le texte officiel : fusionner les sons pour lire une syllabe.', 'fondre5F', 'jeu-moulin', 'Écris « ca » et « ce ». Lis-les à voix haute. Pourquoi la lettre « c » ne se dit-elle pas pareil ?'],
      ['mots5F', 'Presque tous les mots', 'À relire dans le texte officiel : avoir étudié, à la fin du CP, toutes les correspondances fréquentes entre les lettres et les sons.', 'mots5F', 'jeu-lecture', 'Lis le nom de la rue où tu passes, puis celui de la prochaine. Lequel est le plus difficile ?'],
      ['phrases5F', 'Des phrases à lire', 'À relire dans le texte officiel : lire et comprendre des phrases, sans hésiter sur les mots.', 'phrases5F', 'jeu-histoires', 'Lis une page à quelqu’un. Relis-la le lendemain : vas-tu plus vite, et avec le ton ?'],
      ['ecrire5F', 'J’écris des mots', 'À relire dans le texte officiel : écrire sous la dictée des mots et de courtes phrases.', 'ecrire5F', 'jeu-ecriture', 'Écris un petit mot gentil à quelqu’un, avec un dessin, et pose-le sur son oreiller.']
    ] },
    { nom: 'La phrase', dessin: 'phrase', extrait: true, lignes: [
      ['ordrephraseF', 'Les mots en ordre', 'À relire dans le texte officiel : reconnaitre une phrase simple, et ranger des mots pour qu’elle ait un sens.', 'ordrephraseF', 'jeu-grammaire', 'Un grand écrit une phrase et découpe les mots. Remets-les en ordre. Y a-t-il une deuxième solution ?'],
      ['pointF', 'La majuscule et le point', 'À relire dans le texte officiel : repérer la majuscule et la ponctuation, et s’en servir en écrivant.', 'pointF', 'jeu-grammaire', 'Ouvre un livre : combien de points sur cette page ? Et combien de majuscules juste après ?'],
      ['typesF', 'Raconter, demander, ordonner', 'À relire dans le texte officiel : reconnaitre les phrases qui déclarent, qui questionnent et qui ordonnent.', 'typesF', 'jeu-grammaire', 'Dis « tu viens » de trois façons : pour raconter, pour demander, pour donner un ordre.'],
      ['verbeF', 'Le verbe', 'À relire dans le texte officiel : trouver le verbe dans une phrase simple.', 'verbeF', 'jeu-grammaire', 'Mime un verbe : nager, dormir, tricoter. Quelqu’un devine. Puis changez de rôle.'],
      ['sujetF', 'Qui est-ce qui… ?', 'À relire dans le texte officiel : trouver le sujet du verbe dans une phrase simple.', 'sujetF', 'jeu-grammaire', 'Au repas, demande « qui est-ce qui… ? » pour tout ce qui se passe. Qui est-ce qui met la table ?'],
      ['pronomF', 'Il, elle, ils, elles', 'À relire dans le texte officiel : remplacer le groupe sujet par un pronom.', 'pronomF', 'jeu-grammaire', 'Raconte ta journée sans dire un seul prénom : rien que « il », « elle », « ils », « elles ». Qui comprend ?']
    ] },
    { nom: 'Les accords', dessin: 'accords', extrait: true, lignes: [
      ['nombreF', 'Un seul, ou plusieurs', 'À relire dans le texte officiel : distinguer le singulier et le pluriel, et marquer le pluriel du nom.', 'nombreF', 'jeu-grammaire', 'Dis « un verre, des verres ». Entends-tu une différence à la fin du mot ? Et sur le papier ?'],
      ['genreF', 'Un ou une', 'À relire dans le texte officiel : distinguer le masculin et le féminin.', 'genreF', 'jeu-grammaire', 'Range dix jouets en deux tas : ceux où l’on dit « un », ceux où l’on dit « une ».'],
      ['accordF', 'Tout le groupe s’accorde', 'À relire dans le texte officiel : comprendre l’accord entre le déterminant, le nom et l’adjectif.', 'accordF', 'jeu-grammaire', 'Choisis un objet et une couleur : « un pull vert ». Maintenant, dis-le avec « une robe », puis « des robes ».'],
      ['verbeplurielF', 'Il danse, ils dansent', 'À relire dans le texte officiel : comprendre que le verbe s’accorde avec son sujet.', 'verbeplurielF', 'jeu-orthographe', 'Trouve dans un livre un verbe qui finit par « ent ». Qui sont ceux qui font l’action ?'],
      ['etreF', 'Être et avoir', 'À relire dans le texte officiel : connaitre « être » et « avoir » au présent.', 'etreF', 'jeu-moulin', 'Lance une balle en disant « je suis ». Celui qui l’attrape dit « tu es », et ainsi de suite.']
    ] },
    { nom: 'Les mots', dessin: 'mots', extrait: true, lignes: [
      ['categoriesF', 'Ranger les mots', 'À relire dans le texte officiel : ranger des mots par catégories.', 'categoriesF', 'jeu-orthographe', 'Trouve cinq choses qui roulent, sans te répéter. Un grand en cherche cinq qui volent.'],
      ['contrairesF', 'Les contraires', 'À relire dans le texte officiel : trouver le contraire d’un mot.', 'contrairesF', 'jeu-grammaire', 'Pendant un moment, dis le contraire de ce que tu penses. Qui s’en aperçoit ?'],
      ['voisinsF', 'Presque la même chose', 'À relire dans le texte officiel : trouver un mot de sens voisin.', 'voisinsF', 'jeu-moulin', 'La soupe est « bonne ». Trouve trois autres mots pour le dire, chacun un peu plus fort.'],
      ['famillesF', 'Les familles de mots', 'À relire dans le texte officiel : reconnaitre des mots de la même famille.', 'famillesF', 'jeu-orthographe', 'Qui vend le lait ? Qui soigne les dents ? Qui fait du vélo dans une course ? Le mot est caché dedans.'],
      ['muettesF', 'La lettre cachée', 'À relire dans le texte officiel : s’aider d’un mot de la même famille pour trouver une lettre muette.', 'muettesF', 'jeu-orthographe', 'Demande à un grand d’écrire « petit ». Comment sait-il qu’il y a un « t » ? Dis « petite ».']
    ] },
    { nom: 'Comprendre ce qu’on lit', dessin: 'texte', extrait: true, lignes: [
      ['consigneF', 'Je lis, et je fais', 'À relire dans le texte officiel : lire une consigne et la suivre.', 'consigneF', 'jeu-poste', 'Un grand t’écrit un ordre rigolo : « Saute trois fois ». Lis-le, fais-le, et écris-en un pour lui.'],
      ['texteF', 'C’est écrit dans l’histoire', 'À relire dans le texte officiel : trouver dans un texte une réponse écrite, et montrer où elle est.', 'texteF', 'jeu-histoires', 'Après une histoire, pose une question à celui qui l’a lue. La réponse est-elle écrite ? Montrez-la du doigt.'],
      ['devinerF', 'Ce n’est pas écrit', 'À relire dans le texte officiel : comprendre ce qu’un texte ne dit pas, avec les indices qu’il donne.', 'devinerF', 'jeu-lecture', 'Quelqu’un entre avec un parapluie mouillé. Que sais-tu, sans regarder dehors ?'],
      ['quiF', '« Il », c’est qui ?', 'À relire dans le texte officiel : comprendre de qui parlent les mots comme « il » ou « elle ».', 'quiF', 'jeu-histoires', 'Dans ton livre du soir, montre un « il » ou un « elle ». De qui parle-t-on ? Vérifie une page avant.'],
      ['chronoF', 'L’histoire en ordre', 'À relire dans le texte officiel : retrouver l’ordre des évènements d’un récit.', 'chronoF', 'jeu-histoires', 'Raconte comment on fait des crêpes, mais en mélangeant l’ordre. Quelqu’un le remet-il droit ?'],
      ['devinetteF', 'Les devinettes', 'À relire dans le texte officiel : mettre ensemble plusieurs indices pour comprendre.', 'devinetteF', 'jeu-lecture', 'Invente une devinette avec deux indices sur un objet de la pièce. Il en faut un troisième ?']
    ] }
  ]
});
