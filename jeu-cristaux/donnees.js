/* Les missions, les recettes et tout ce que le jeu dit. Les faits viennent de sources notées dans outils-jeux/sources.md ; verifier.js refait les comptes. */
(function (racine, faire) { if (typeof module === 'object' && module.exports) module.exports = faire(); else racine.Donnees = faire(); })(this, function () {
  'use strict';
  var D = {};
  D.CHAPITRES = [['verre', 'Dans le verre'], ['grand', 'Le grand cristal'], ['savant', 'Comme un savant'], ['bout', 'Tout au bout']];
  D.MISSIONS = [
    { id: 'plein', ch: 'verre', sorte: 'plein', nom: 'Trop plein !', dit: 'Mets du sel dans l’eau, cuillère après cuillère. Regarde bien le fond du verre.' },
    { id: 'range', ch: 'verre', sorte: 'range', nom: 'Range les particules', dit: 'À côté d’une violette, toujours une verte. Quelle particule va à la place qui brille ?' },
    { id: 'eau', ch: 'verre', sorte: 'pousse', nom: 'L’eau s’en va', libre: ['chaleur'], fixe: { germe: 'un', jours: 7 }, dit: 'L’eau est pleine de sel. Où poses-tu ton verre ? Choisis, puis touche « Pousse ! ».' },
    { id: 'duel', ch: 'grand', sorte: 'duel', nom: 'Vite ou doucement ?', a: { chaleur: 'frais', germe: 'un' }, b: { chaleur: 'chaud', germe: 'un' }, jours: 21, bon: 'a', dit: 'Le même sel, le même germe. Un verre au frais, un verre au chaud. Où sera le plus gros cristal ? Touche ton idée.',
      q: 'Pourquoi le verre au frais a-t-il le plus gros cristal ?', choix: ['L’eau part doucement : les particules ont le temps de rejoindre le même cristal.', 'Il y avait plus de sel dedans.', 'Le froid gonfle le sel.'], fin: 'Doucement, les particules vont toutes sur le même cristal. Vite, elles se rangent partout à la fois : beaucoup de petits.' },
    { id: 'germe', ch: 'grand', sorte: 'pousse', nom: 'Un seul cristal', libre: ['germe'], fixe: { chaleur: 'frais', jours: 21 }, but: { compte: 1 }, vise: 'Un seul cristal', dit: 'Je voudrais un seul cristal dans le verre. Un germe, c’est un tout petit cristal pour commencer. Combien en mets-tu ?' },
    { id: 'defi', ch: 'grand', sorte: 'pousse', nom: 'Le plus gros possible', libre: ['chaleur', 'jours', 'germe'], fixe: {}, but: { compte: 1, cote: 6.7 }, vise: 'Un seul, énorme', dit: 'Fais pousser un seul cristal, énorme. Tu choisis tout !' },
    { id: 'pilote', ch: 'grand', sorte: 'pilote', nom: 'Pilote ton cristal', jours: 9, dit: 'Neuf jours seulement ! Chauffe pour aller plus vite. Mais si l’eau est trop pleine, d’autres cristaux naissent. Reste dans le vert.' },
    { id: 'sucre', ch: 'savant', sorte: 'pousse', nom: 'Le sirop qui refroidit', matiere: 'sucre', libre: ['chaleur', 'germe'], fixe: { jours: 21 }, but: { compte: 1, cote: 6 }, vise: 'Un gros cristal de sucre', dit: 'Le sucre, c’est autre chose : l’eau chaude en tient beaucoup plus. En refroidissant, elle le rend. Fais un gros cristal.' },
    { id: 'une', ch: 'savant', sorte: 'quiz', nom: 'Une seule chose à la fois', dit: 'Un savant change une seule chose à la fois. Comme ça, il sait ce qui a tout changé.', questions: [
      { q: 'Est-ce que la chaleur change la taille du cristal ? Choisis le deuxième verre.', de: { chaleur: 'frais', germe: 'un', matiere: 'sel' }, v: [{ chaleur: 'chaud', germe: 'un', matiere: 'sel' }, { chaleur: 'chaud', germe: 'poignee', matiere: 'sel' }, { chaleur: 'frais', germe: 'un', matiere: 'sel' }], change: 'chaleur' },
      { q: 'Est-ce que le nombre de germes change le résultat ? Choisis le deuxième verre.', de: { chaleur: 'tiede', germe: 'un', matiere: 'sel' }, v: [{ chaleur: 'frais', germe: 'poignee', matiere: 'sel' }, { chaleur: 'tiede', germe: 'poignee', matiere: 'sel' }, { chaleur: 'tiede', germe: 'un', matiere: 'sucre' }], change: 'germe' },
      { q: 'Le sel et le sucre font-ils la même forme ? Choisis le deuxième verre.', de: { chaleur: 'frais', germe: 'un', matiere: 'sel' }, v: [{ chaleur: 'chaud', germe: 'un', matiere: 'sucre' }, { chaleur: 'frais', germe: 'aucun', matiere: 'sel' }, { chaleur: 'frais', germe: 'un', matiere: 'sucre' }], change: 'matiere' },
      { q: 'Ces deux verres donnent des cristaux différents. Peut-on savoir pourquoi ?', paire: [{ chaleur: 'frais', germe: 'un', matiere: 'sel' }, { chaleur: 'chaud', germe: 'poignee', matiere: 'sel' }], choix: ['Non : deux choses ont changé.', 'Oui : c’est la chaleur.', 'Oui : c’est le germe.'], oui: 'Oui ! La chaleur et le germe ont changé : on ne sait pas lequel des deux a agi.', non: 'Regarde bien : la chaleur a changé, et le germe aussi.' }] },
    { id: 'calcul', ch: 'savant', sorte: 'quiz', nom: 'Combien de cristaux ?', dit: 'Avec deux nombres, un savant sait déjà ce qui va pousser.', questions: [
      { q: 'Dans 100 grammes d’eau froide, on peut dissoudre 36 grammes de sel. Et dans 200 grammes d’eau ?', barres: [['100 g d’eau', 36, 80, '36 g'], ['200 g d’eau', 72, 80, '?']], choix: ['72 grammes', '36 grammes', '236 grammes'], oui: 'Oui : deux fois plus d’eau, deux fois plus de sel. 36 plus 36, 72.', non: 'Deux fois plus d’eau tient deux fois plus de sel.' },
      { q: 'Tu verses 50 grammes de sel dans 100 grammes d’eau froide. Combien reste-t-il au fond ?', barres: [['Tu verses', 50, 80, '50 g'], ['L’eau tient', 36, 80, '36 g']], choix: ['14 grammes', '86 grammes', 'Rien du tout'], oui: 'Oui : 50 moins 36, il reste 14 grammes. L’eau est pleine.', non: 'L’eau en prend 36. Enlève 36 de 50.' },
      { q: 'La moitié de l’eau s’en va. Il y avait 72 grammes de sel ; l’eau qui reste n’en tient que 36. Combien de grammes de cristaux ?', barres: [['Au début', 72, 80, '72 g'], ['L’eau tient', 36, 80, '36 g']], choix: ['36 grammes', '72 grammes', '108 grammes'], oui: 'Oui : 72 moins 36. Le sel ne part pas dans l’air avec l’eau : il se range en cristaux.', non: 'Tout le sel est encore dans le verre. L’eau en garde 36 : le reste se range en cristaux.' },
      { q: 'Dans 100 grammes d’eau très chaude, à 80 degrés, on dissout environ 360 grammes de sucre. À 20 degrés, environ 200. On refroidit : combien de cristaux de sucre ?', barres: [['À 80 °C', 360, 400, '360 g'], ['À 20 °C', 200, 400, '200 g']], choix: ['Environ 160 grammes', 'Environ 560 grammes', 'Environ 20 grammes'], oui: 'Oui : 360 moins 200, environ 160 grammes. Refroidir suffit pour le sucre.', non: 'L’eau froide en garde 200. Enlève 200 de 360.' },
      { q: 'Et le sel ? 38 grammes à 80 degrés, 36 grammes à 20 degrés. Combien de cristaux si l’on refroidit ?', barres: [['À 80 °C', 38, 80, '38 g'], ['À 20 °C', 36, 80, '36 g']], choix: ['2 grammes : presque rien', '74 grammes', '36 grammes'], oui: 'Oui, 2 grammes ! Voilà pourquoi, pour le sel, on laisse partir l’eau.', non: 'Enlève 36 de 38 : c’est tout petit.' }] },
    { id: 'flocon', ch: 'bout', sorte: 'flocon', nom: 'Le flocon à six branches', dit: 'La glace est un cristal d’eau. Touche les six places autour de la particule d’eau.',
      q: 'Combien de branches a un flocon en étoile ?', choix: ['Six', 'Cinq', 'Huit'], oui: 'Six ! Dans la glace, les particules d’eau se rangent en hexagones, des formes à six côtés. Le flocon garde cette forme en grandissant.', non: 'Compte les branches de ton flocon, une par une.' },
    { id: 'diamant', ch: 'bout', sorte: 'diamant', nom: 'Le diamant et le crayon', dit: 'Ces deux-là sont faits de la même chose : du carbone. Seul le rangement change. Appuie sur chacun !', questions: [
      { q: 'Lequel laisse une trace sur le papier, comme la mine d’un crayon ?', choix: ['Le graphite : ses feuilles glissent.', 'Le diamant : tout se tient.'], oui: 'Oui, le graphite ! Ses feuilles glissent et restent sur le papier. Dans le diamant, chaque atome en tient quatre autres : c’est très dur.', non: 'Regarde encore : lequel a glissé quand tu as appuyé ?' },
      { q: 'Où naissent la plupart des diamants des bijoux ?', choix: ['À plus de 150 kilomètres sous la terre', 'Au fond de la mer, dans les coquillages', 'Dans la neige, en haut des montagnes'], oui: 'Oui ! Très profond, là où tout est chaud et serré. Ensuite, des volcans d’autrefois les ont remontés.', non: 'Il faut un endroit très chaud, où tout est très serré.' }] },
    { id: 'ecran', ch: 'bout', sorte: 'ecran', nom: 'L’écran à cristaux liquides', dit: 'Beaucoup d’écrans ont des cristaux liquides. Touche les points pour refaire le dessin.', dessin: ['00100', '01110', '11111', '01110', '00100'],
      questions: [{ q: 'Un cristal liquide, qu’est-ce que c’est ?', choix: ['Des bâtonnets qui coulent, mais qui restent tournés du même côté', 'De la glace en train de fondre', 'Un cristal de sel dans un verre d’eau'], oui: 'Oui ! Entre le liquide et le cristal. Avec du courant, les bâtonnets se redressent, et la lumière ne passe plus.', non: 'Regarde les bâtonnets bleus : ils ressemblent à des crayons tournés avec leurs voisins.' },
        { q: 'Dans les ordinateurs, il y a aussi des puces, taillées dans un énorme cristal de silicium. Comment le fait-on pousser ?', choix: ['Avec un seul germe, qu’on tire tout doucement', 'En secouant très fort', 'Avec une poignée de germes, le plus vite possible'], oui: 'Oui ! Un germe touche le silicium fondu, et on le tire lentement. Comme toi avec ton sel : un seul germe, et de la patience.', non: 'Souviens-toi de ton plus gros cristal : combien de germes, et à quelle vitesse ?' }] }
  ];

  /* ---------- les réglages ---------- */
  D.REGLAGES = {
    chaleur: { nom: 'La chaleur', v: { frais: 'Au frais', tiede: 'Tiède', chaud: 'Au chaud' } },
    froid: { nom: 'Le sirop refroidit', v: { couverture: 'Bien couvert', table: 'Sur la table', frigo: 'Au frigo' } },
    jours: { nom: 'Le temps', v: { 2: '2 jours', 7: '1 semaine', 21: '3 semaines' } },
    germe: { nom: 'Le germe', v: { aucun: 'Aucun', un: 'Un seul', poignee: 'Une poignée' } }
  };
  function pluriel(n) { return n + (n > 1 ? ' cristaux' : ' cristal'); }
  // ce qui s'est passé dans le verre, dit simplement ; r : { matiere, chaleur, germe, jours }, n : combien de cristaux, c : la taille du plus gros
  D.raconte = function (r, n, c) {
    var vite = r.chaleur === 'chaud' || r.chaleur === 'frigo', moyen = r.chaleur === 'tiede' || r.chaleur === 'table', sucre = r.matiere === 'sucre', quoi = sucre ? 'Le sirop a refroidi' : 'L’eau est partie';
    if (!n) return 'Rien encore ! Sans germe, il faut plus de temps pour qu’un cristal naisse.';
    if (n === 1 && c >= (sucre ? 6 : 6.7)) return 'Un seul cristal, énorme ! ' + quoi + ' doucement : toutes les particules sont allées sur lui.';
    if (n === 1) return 'Un seul cristal, bien rangé, mais encore petit. Il lui faut plus de temps.';
    if (r.germe === 'poignee') return pluriel(n) + ', tous petits. Tu as mis plein de germes : ils se sont partagé les particules.';
    if (vite) return pluriel(n) + ' ! ' + quoi + ' trop vite : les particules se sont rangées partout à la fois.';
    if (r.germe === 'aucun') return pluriel(n) + ', nés tout seuls au fond. Sans germe, ils poussent où ils veulent, et ils partagent.';
    return moyen ? pluriel(n) + '. ' + quoi + ' un peu trop vite : d’autres cristaux sont nés à côté du tien.' : pluriel(n) + '. Ils se sont partagé les particules.';
  };
  D.reussi = function (but, n, c) { return !but || (n === but.compte && (!but.cote || c >= but.cote)); };
  D.noterPilote = function (n, c) { return n === 1 && c >= 6.7 ? 3 : n >= 1 && n <= 3 && c >= 5.9 ? 2 : 1; };
  D.etoiles = function (fautes) { return fautes < 1 ? 3 : fautes < 3 ? 2 : 1; };

  /* ---------- en vrai ---------- */
  D.RECETTES = {
    sel: { nom: 'Le sel, sans rien chauffer', temps: 'De quelques jours à deux semaines', etapes: [
      ['grand', 'Demande à un grand : cette expérience se fait à deux.'],
      ['', 'Verse de l’eau du robinet, à peine tiède, dans un verre. L’eau très chaude ne sert à rien : elle ne tient presque pas plus de sel.'],
      ['', 'Ajoute du sel, cuillère après cuillère, et remue. Arrête quand il reste des grains au fond.'],
      ['', 'Attends que l’eau soit claire. Verse-la doucement dans deux petites assiettes, sans les grains du fond.'],
      ['', 'Change une seule chose : une assiette au frais, l’autre dans une pièce plus chaude. Jamais près d’une plaque ou d’une flamme.'],
      ['', 'Ne les bouge plus. Regarde chaque jour avec une loupe, et dessine dans ton carnet.'],
      ['stop', 'On ne goûte pas : c’est une expérience, pas un goûter. Et on se lave les mains après.']] },
    sucre: { nom: 'Le sucre, avec un grand', temps: 'De trois à huit jours', etapes: [
      ['stop', 'Le sirop bouillant brûle très fort. C’est un grand qui chauffe et qui verse. Toi, tu regardes de loin.'],
      ['', 'Mouille un bâton en bois, roule-le dans le sucre, et laisse-le sécher. Les grains collés sont tes germes.'],
      ['grand', 'Le grand fait chauffer un peu d’eau, avec trois fois son poids de sucre, et remue jusqu’à ce que l’eau soit claire.'],
      ['grand', 'Le grand laisse refroidir longtemps. Puis il verse le sirop dans un verre solide, et vérifie qu’il n’est plus chaud.'],
      ['', 'Pose le bâton dans le sirop, sans toucher le fond ni les bords.'],
      ['', 'Laisse le verre tranquille, et dessine chaque jour. Secouer fait naître plein de petits cristaux.'],
      ['stop', 'On ne goûte pas : le verre est resté ouvert des jours. Et on se lave les mains après.']] }
  };
  D.PARENTS = 'Pour les grands. Un liquide très chaud peut brûler un enfant en une seconde : gardez-le loin de la casserole et du bord de la table. En cas de brûlure : tout de suite sous l’eau du robinet, ni chaude ni glacée, pendant au moins 15 minutes, et appelez les secours si elle est étendue ou profonde.';

  /* ---------- le carnet ---------- */
  D.CARNET = {
    change: ['Ce que je change', { chaleur: 'La chaleur', germe: 'Le germe', matiere: 'Sel ou sucre' }],
    idee: ['Mon idée : le plus gros sera…', { doux: 'Celui qui pousse doucement', vite: 'Celui qui pousse vite', pareil: 'Ils seront pareils' }],
    trouve: ['Ce que j’ai trouvé', { doux: 'Celui qui pousse doucement est le plus gros', vite: 'Celui qui pousse vite est le plus gros', pareil: 'Ils sont pareils', attend: 'Je regarde encore' }]
  };
  D.bilan = function (idee, trouve) { return !trouve || trouve === 'attend' ? 'Un savant prend son temps. Regarde encore demain.' : !idee ? 'Bien observé ! La prochaine fois, écris ton idée avant.' : idee === trouve ? 'Ton idée était la bonne. Refais-le une fois : un savant vérifie toujours.' : 'Ce n’est pas ce que tu pensais ? Bravo de l’avoir vu ! C’est comme ça que les savants apprennent.'; };
  return D;
});
