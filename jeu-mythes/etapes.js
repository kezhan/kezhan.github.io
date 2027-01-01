/* Les six marches du théâtre (★ 1 2 3 4 5 à l'écran ; 4, 6, 7, 8, 9, 11 dans le code). Le récit est toujours joué en quatre scènes ; la marche choisit ce que l'on fait ensuite :
 * 4 : phrases très courtes, puis « qu'est-ce qui vient en premier ? » entre deux images ; 6 : compter du doigt, puis remettre les images dans l'ordre ; 7 : lire une phrase (jamais dite) et trouver son image ;
 * 8 : un calcul et un pourquoi ; 9 : le sens, les mots, la question, raconter, trois questions ; 11 : trier ce que le récit raconte et ce que l'on peut vérifier, puis la question ouverte.
 * petit : [consigne, suite] par scène ; lis : ce que montre chaque image ; compte : n objets, dont moins barrés, ou plus à part ; tri : 0 le récit le raconte, 1 on peut le vérifier. « Imagine » : le nombre est inventé pour le calcul. */
(function (racine) {
  'use strict';
  var MARCHES = [[4, '★'], [6, '1'], [7, '2'], [8, '3'], [9, '4'], [11, '5']];
  var E = {
    ariane: {
      petit: [['Thésée part en bateau. Touche le bateau !', 'Il arrive ! Ariane lui donne un fil.'], ['Mène Thésée jusqu’au monstre.', 'Il a gagné ! Mais où est la sortie ?'], ['Suis le fil rouge !', 'Il est sorti ! Merci, le fil.'], ['Tire la corde : change la voile !', 'La voile blanche dit : tout va bien !']],
      lis: ['Le bateau est tout seul sur la mer.', 'Thésée entre dans le labyrinthe.', 'Il fait noir, mais le fil brille.', 'Un homme attend le bateau, en haut.'],
      compte: { q: 'Il y a 7 bateaux sur la mer. 3 sont rentrés. Combien en reste-t-il ?', img: 'mer', n: 7, moins: 3, choix: [3, 4, 10], dit: '7 moins 3, cela fait 4.' },
      calcul: { q: 'Imagine : le couloir fait 45 pas. Thésée en a fait 28. Combien de pas lui reste-t-il ?', bon: 17, aide: 'De 28 à 30, il y a 2 pas. Et de 30 à 45 ?', dit: '45 − 28 = 17 pas.' },
      cause: { q: 'Pourquoi le père de Thésée croit-il que son fils est mort ?', bon: 'La voile du bateau est restée noire', faux: ['Le bateau n’est jamais revenu', 'Ariane le lui a dit'], dit: 'Thésée avait promis une voile blanche, s’il était vivant. Il a oublié.' },
      tri: [['Le Minotaure est mi-homme, mi-taureau.', 0], ['Un dédale est un endroit où l’on se perd.', 1], ['Ariane donne un fil à Thésée.', 0], ['Plutarque a écrit une vie de Thésée.', 1]] },
    isis: {
      petit: [['Qui rentre dans le coffre ? Essaie !', 'Oh ! C’était un piège.'], ['Isis cherche Osiris. Touche les roseaux !', 'Isis a tout retrouvé.'], ['Remets Osiris en entier.', 'Osiris est réparé !'], ['Enlève les pierres.', 'Le cœur est léger comme une plume !']],
      lis: ['Un beau coffre est ouvert à la fête.', 'Isis est sur une barque.', 'Osiris est en morceaux.', 'On pèse un cœur sur une balance.'],
      compte: { q: 'Il y a 5 cadeaux à la fête. On en apporte encore 2. Combien de cadeaux en tout ?', img: 'cadeau', n: 5, plus: 2, choix: [3, 7, 8], dit: '5 et encore 2, cela fait 7.' },
      calcul: { q: 'Imagine : il y a 14 morceaux. Isis met 3 jours pour trouver chacun. Combien de jours en tout ?', bon: 42, aide: '3 fois 10, puis 3 fois 4. Ajoute les deux.', dit: '14 × 3 = 42 jours.' },
      cause: { q: 'Pourquoi le coffre va-t-il juste à Osiris, et à personne d’autre ?', bon: 'Seth l’a fait à sa taille, exprès', faux: ['Osiris a beaucoup grandi', 'Les autres ont refusé d’essayer'], dit: 'Le cadeau était un piège, préparé d’avance.' },
      tri: [['Osiris devient le roi du monde des morts.', 0], ['Un Grec, Plutarque, a écrit ce récit.', 1], ['Isis retrouve les morceaux d’Osiris.', 0], ['La balance est encore l’image de la justice.', 1]] },
    yi: {
      petit: [['Trop de soleils ! Touche-les.', 'Il en reste un seul. Ouf !'], ['Aide Yi à monter.', 'Yi a une boisson magique.'], ['Mène la dame jusqu’à la lune.', 'Elle habite sur la lune.'], ['C’est la fête ! Mets la table.', 'Regarde : un lapin dans la lune !']],
      lis: ['Il y a trop de soleils dans le ciel.', 'Un chemin monte sur la montagne.', 'Chang’e vole vers la lune.', 'La table est prête pour la fête.'],
      compte: { q: 'Il y a 10 soleils. 9 tombent. Combien en reste-t-il ?', img: 'soleil', n: 10, moins: 9, choix: [1, 2, 9], dit: '10 moins 9, cela fait 1.' },
      calcul: { q: 'Imagine : 4 gâteaux de lune, coupés en 8 parts chacun. Combien de parts en tout ?', bon: 32, aide: '2 gâteaux font 16 parts. Et 4 gâteaux ?', dit: '4 × 8 = 32 parts.' },
      cause: { q: 'Pourquoi Yi laisse-t-il un soleil dans le ciel ?', bon: 'Sans soleil, les plantes et les gens ne vivent pas', faux: ['Il n’a plus de bras pour tirer', 'Le dernier soleil est trop loin'], dit: 'Trop de soleil brûle, mais sans soleil, rien ne pousse.' },
      tri: [['Il y avait dix soleils dans le ciel.', 0], ['Un robot nommé Yutu a roulé sur la lune.', 1], ['Un lapin de jade vit sur la lune.', 0], ['On mange des gâteaux à la fête de la Mi-Automne.', 1]] },
    hanuman: {
      petit: [['Fais grandir Hanuman : la flèche verte !', 'Il a réussi !'], ['Où est Sita ? Touche les arbres.', 'Sita a la bague. Elle est contente !'], ['Fais un pont avec les rochers.', 'Le pont est fini !'], ['Cherche l’herbe qui brille.', 'Il porte toute la montagne !']],
      lis: ['Hanuman saute au-dessus de la mer.', 'Le jardin est plein d’arbres.', 'Des rochers sont prêts pour le pont.', 'Une herbe brille sur la montagne.'],
      compte: { q: 'On allume 6 lampes, puis encore 4. Combien de lampes en tout ?', img: 'lampe', n: 6, plus: 4, choix: [2, 9, 10], dit: '6 et encore 4, cela fait 10.' },
      calcul: { q: 'Le pont est fini en 5 jours. Imagine : on pose 30 rochers par jour. Combien de rochers en tout ?', bon: 150, aide: '5 fois 3, cela fait 15. Et 5 fois 30 ?', dit: '5 × 30 = 150 rochers.' },
      cause: { q: 'Pourquoi Hanuman apporte-t-il toute la montagne ?', bon: 'Il ne sait pas quelle herbe choisir, et le temps presse', faux: ['Il veut montrer sa force', 'Il veut décorer le palais'], dit: 'Lakshmana doit être soigné avant le matin : mieux vaut tout apporter.' },
      tri: [['Hanuman soulève une montagne.', 0], ['Des marionnettes de cuir jouent ce récit en Inde.', 1], ['Des singes font un pont en cinq jours.', 0], ['Il existe beaucoup de versions du Ramayana.', 1]] },
    ananse: {
      petit: [['Ananse est une araignée. Verse l’eau !', 'Les frelons sont attrapés !'], ['Tire la queue du serpent !', 'Le serpent est attaché !'], ['Creuse un trou !', 'Le léopard est dans le trou !'], ['Aide Ananse à monter au ciel.', 'Les histoires sont pour tout le monde !']],
      lis: ['Ananse verse de l’eau.', 'Le python est long comme la branche.', 'Ananse creuse un trou.', 'Un fil monte jusqu’au ciel.'],
      compte: { q: 'Il y a 9 histoires dans le coffret. 4 s’envolent. Combien en reste-t-il ?', img: 'livre', n: 9, moins: 4, choix: [4, 5, 13], dit: '9 moins 4, cela fait 5.' },
      calcul: { q: 'Une araignée a 8 pattes. Combien de pattes ont 6 araignées ?', bon: 48, aide: '5 araignées ont 40 pattes. Ajoute encore une araignée.', dit: '6 × 8 = 48 pattes.' },
      cause: { q: 'Pourquoi le python se laisse-t-il attacher à la branche ?', bon: 'Il veut prouver qu’il est long', faux: ['Il a très sommeil', 'Il a peur d’Ananse'], dit: 'Ananse se sert de sa fierté : c’est cela, la ruse.' },
      tri: [['Ananse attache un python à une branche.', 0], ['En langue akan, ananse veut dire araignée.', 1], ['Le dieu du ciel gardait toutes les histoires.', 0], ['En Jamaïque, on raconte les histoires d’Anancy.', 1]] },
    thor: {
      petit: [['Le marteau a disparu ! Fais voler Loki.', 'Un géant l’a pris !'], ['Déguise Thor.', 'Quelle belle mariée !'], ['Donne à manger à Thor. Cache-le vite avec le voile !', 'Il a tout mangé !'], ['Touche le marteau !', 'Boum ! Thor a son marteau.']],
      lis: ['Loki vole au-dessus des montagnes.', 'Thor met une robe de mariée.', 'Il y a un grand repas sur la table.', 'Le marteau est sur les genoux de la mariée.'],
      compte: { q: 'Il y a 8 saumons sur la table. Thor en mange 5. Combien en reste-t-il ?', img: 'poisson', n: 8, moins: 5, choix: [3, 4, 13], dit: '8 moins 5, cela fait 3.' },
      calcul: { q: 'La mariée mange 8 saumons. Imagine : chacun pèse 5 kilos. Combien de kilos en tout ?', bon: 40, aide: 'Compte de 5 en 5 : 5, 10, 15…', dit: '8 × 5 = 40 kilos.' },
      cause: { q: 'Pourquoi Thor met-il une robe de mariée ?', bon: 'Pour entrer chez le géant et reprendre son marteau', faux: ['Parce qu’il veut se marier', 'Parce que ses habits sont mouillés'], dit: 'Le géant veut épouser Freyja : Thor prend sa place.' },
      tri: [['Thor mange un bœuf entier et huit saumons.', 0], ['Ce poème est gardé dans un vieux livre d’Islande.', 1], ['Un géant a volé le marteau de Thor.', 0], ['En anglais, jeudi est le jour de Thor.', 1]] },
    jumeaux: {
      petit: [['Le moustique pique ! Touche les seigneurs.', 'Aïe ! Ils ont dit leurs noms.'], ['Mets les plumes et les lucioles.', 'On dirait du feu !'], ['Renvoie la balle !', 'Ils jouent très bien !'], ['Fais monter le jumeau dans le ciel.', 'Voilà le soleil et la lune !']],
      lis: ['Un moustique vole vers les seigneurs.', 'La maison est toute noire.', 'Les jumeaux jouent à la balle.', 'Un jumeau monte vers le ciel.'],
      compte: { q: 'Il y a 6 épis de maïs. On en cueille encore 3. Combien d’épis en tout ?', img: 'mais', n: 6, plus: 3, choix: [3, 8, 9], dit: '6 et encore 3, cela fait 9.' },
      calcul: { q: 'Imagine : les jumeaux marquent 27 points, puis 35 points. Combien de points en tout ?', bon: 62, aide: '20 et 30, cela fait 50. Ajoute 7, puis 5.', dit: '27 + 35 = 62 points.' },
      cause: { q: 'Pourquoi les jumeaux mettent-ils des lucioles au bout des rouleaux ?', bon: 'De loin, on croit qu’ils brûlent', faux: ['Pour se réchauffer', 'Pour faire peur au moustique'], dit: 'Il fallait tout rendre entier au matin : rien n’a brûlé.' },
      tri: [['Les jumeaux deviennent le soleil et la lune.', 0], ['Des Mayas parlent k’iche’ aujourd’hui.', 1], ['Un moustique pique les seigneurs de la nuit.', 0], ['Un prêtre a recopié ce récit au Guatemala.', 1]] },
    maui: {
      petit: [['Fais une corde avec Māui.', 'La corde est solide !'], ['Pose la corde. Cache les frères !', 'Chut ! Le soleil arrive.'], ['Tire les cordes !', 'Le soleil ira doucement.'], ['Mène le soleil, tout doucement.', 'Quelle longue journée !']],
      lis: ['Māui et son frère font une corde.', 'Il y a un trou qui brille, la nuit.', 'Le soleil est très grand.', 'Le soleil se lève près de la maison.'],
      compte: { q: 'Il y a 7 poissons qui sèchent. On en mange 3. Combien en reste-t-il ?', img: 'poisson', n: 7, moins: 3, choix: [3, 4, 10], dit: '7 moins 3, cela fait 4.' },
      calcul: { q: 'Imagine : le soleil se lève à 7 heures et se couche à 19 heures. Combien d’heures dure le jour ?', bon: 12, aide: 'De 7 à 10, il y a 3 heures. Et de 10 à 19 ?', dit: '19 − 7 = 12 heures.' },
      cause: { q: 'Pourquoi Māui et ses frères marchent-ils la nuit ?', bon: 'Pour que le soleil ne les voie pas', faux: ['Parce qu’ils ont perdu la corde', 'Parce qu’il pleut le jour'], dit: 'Ils veulent le surprendre quand il sort de son trou.' },
      tri: [['Māui attrape le soleil avec des cordes.', 0], ['Le mot tabou vient des îles du Pacifique.', 1], ['Le soleil promet de marcher lentement.', 0], ['On raconte aussi Māui à Hawaï.', 1]] }
  };
  /* la première marche montrée : elle suit le niveau, jamais l'âge écrit ; tout reste ouvert */
  function marche0(n, finie) { if (n < 5 || n < 6 && !finie) return 4; return n < 7 ? 6 : n < 8 ? 7 : n < 9 ? 8 : n < 10.5 ? 9 : 11; }
  var API = { MARCHES: MARCHES, de: E, marche0: marche0 };
  if (typeof module !== 'undefined' && module.exports) module.exports = API; else racine.Etapes = API;
})(typeof window !== 'undefined' ? window : globalThis);
