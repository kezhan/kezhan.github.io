/* Wenzhou: Jiangxin island in the Ou River, its two pagodas, and the old quay of the city on the south bank, with a ferry between them. Everything of this city is in this file.
 * Facts: outils-jeux/sources.md, « Curiopolis : Wenzhou ». What is drawn by us (the pagodas, placed on footprints that the map leaves without a name) is said there too. */
export default {
  nom: 'Wenzhou', pays: 'Chine', iso: 'cn', langues: ['zh'], gauche: false, centre: [28.027788, 120.644779], arrivee: [28.03000, 120.64429], regard: [28.03029, 120.64483],
  dit: 'une île dans le fleuve et un vieux port', hop: 'Hop ! Wenzhou. Ici, bonjour se dit 你好 : « ni hao ».', portail: 'shanghai',
  credit: 'Terrain Tiles',
  drapeau: ['0 0 30 20', '<path fill="#EE1C25" d="M0 0h30v20H0z"/><path fill="#FFFF00" d="M5.00 2.00L5.67 4.07L7.85 4.07L6.09 5.35L6.76 7.43L5.00 6.15L3.24 7.43L3.91 5.35L2.15 4.07L4.33 4.07zM9.14 2.51L9.62 1.97L9.25 1.34L9.91 1.63L10.39 1.08L10.33 1.80L11.00 2.09L10.29 2.25L10.22 2.97L9.85 2.35zM11.01 4.14L11.66 3.82L11.56 3.10L12.07 3.62L12.72 3.30L12.38 3.95L12.88 4.47L12.17 4.34L11.83 4.99L11.73 4.27zM11.04 6.73L11.76 6.70L11.96 6.00L12.21 6.68L12.94 6.66L12.37 7.10L12.62 7.79L12.01 7.38L11.44 7.83L11.64 7.13zM9.22 8.38L9.90 8.63L10.35 8.06L10.32 8.79L11.00 9.05L10.30 9.24L10.26 9.96L9.87 9.36L9.16 9.55L9.62 8.98z"/>'],
  // an island, a pagoda, the river
  dessin: '<path d="M8 50c8-6 38-6 48 0z" fill="#7fb36a" stroke="#1d2340" stroke-width="2" stroke-linejoin="round"/><path d="M27 47V12h10v35z" fill="#f4efe4" stroke="#1d2340" stroke-width="2" stroke-linejoin="round"/><path d="M21 40h22l-3-4H24zM22 32h20l-3-4H25zM23 24h18l-3-4H26zM24 16h16l-3-4H27z" fill="#5a5560" stroke="#1d2340" stroke-width="1.6" stroke-linejoin="round"/><path d="M32 12V4" stroke="#1d2340" stroke-width="2.4" stroke-linecap="round"/><path d="M2 50h60v10H2z" fill="#4f9fd6" stroke="#1d2340" stroke-width="2.2" stroke-linejoin="round"/><path d="M8 56q3-2 6 0t6 0M42 56q3-2 6 0t6 0" stroke="#fff" stroke-width="1.6" fill="none" stroke-linecap="round"/>',
  // the ferry: what is said when one steps aboard and when it lands (bac.js)
  bac: { monte: 'Tu es sur le bac ! Il passe le fleuve Ou. Regarde l’île et ses deux pagodes.', arrive: 'Le bac est à quai. Tu peux descendre.' },
  monuments: [
    ['colonne', 28.03004, 120.64178, 'La pagode de l’Ouest', 969, 'Une des deux pagodes de l’île. Elles ont plus de mille ans.'],
    ['colonne', 28.03026, 120.64483, 'La pagode de l’Est', 869, 'Six côtés, sept étages. Elle a plus de mille ans.'],
    ['dome', 28.02996, 120.64231, 'Le temple de Jiangxin', 1137, 'Le temple du milieu de l’île, entre les deux pagodes.'],
    ['chateau', 28.03012, 120.64410, 'La maison du consul', 1894, 'Bâtie en 1894 au pied de la pagode de l’Est, pour le consul britannique.'],
    ['musee', 28.02644, 120.64812, 'Le vieux port de Shuomen', 2021, 'Un port d’il y a sept cents à mille ans, retrouvé sous la terre à la fin de 2021.']
  ],
  loin: [],
  panneaux: {
    'wz-nom': { ou: [28.02630, 120.64417], t: 'Wenzhou s’écrit 温州', q: 'Le premier signe, 温, se dit « wen ». Que veut-il dire ?', c: ['Tiède, doux', 'Glacé', 'Salé'], ok: 0, r: 'Tiède ! Wenzhou, « la préfecture tiède » : ici, l’hiver est doux. La ville porte ce nom depuis l’an 675. Devant toi coule le fleuve Ou, 瓯江.' },
    'wz-bac': { ou: [28.02644, 120.64381], t: 'Le bac de l’île', q: 'Regarde l’île, au milieu du fleuve. Aucun pont n’y mène. Comment y va-t-on ?', c: ['En bateau', 'En voiture', 'En train'], ok: 0, r: 'En bateau, en vrai aussi ! Le bac met à peu près cinq minutes. Avance sur le quai : il t’attend, et il part tout seul.' },
    'wz-port': { ou: [28.02657, 120.64783], t: 'Un port sous la terre', q: 'En creusant ici, à la fin de 2021, on a retrouvé un très vieux port. Qu’y avait-il dans la terre ?', c: ['Des quais, des bateaux, de la porcelaine', 'Des rails et une gare', 'Les murs d’un palais'], ok: 0, r: 'Des quais, des bateaux coulés et plus de dix tonnes de morceaux de porcelaine ! Ce port de Shuomen s’étire sur 340 mètres. Il servait il y a sept cents à mille ans. Les bateaux partaient d’ici vers d’autres pays.' },
    'wz-celadon': { ou: [28.02671, 120.64681], t: 'Le céladon', q: 'Le céladon est une porcelaine que l’on chargeait ici sur les bateaux. De quelle couleur est-il ?', c: ['Vert pâle, comme le jade', 'Rouge vif', 'Noir'], ok: 0, r: 'Vert pâle. On le fabriquait à Longquan, dans la même région. Il arrivait à Wenzhou, puis on le chargeait sur des bateaux qui partaient vers d’autres pays. Un bol se casse : il fallait bien le ranger !' },
    'wz-ile': { ou: [28.03005, 120.64351], t: 'L’île au cœur du fleuve', q: 'L’île s’appelle Jiangxin, 江心. 江 veut dire « fleuve ». Et 心 ?', c: ['Le cœur', 'Le pont', 'Le poisson'], ok: 0, r: '心, « xin » : le cœur. Jiangxin : « au cœur du fleuve ». Autrefois, il y avait ici deux petites îles. En 1137, un moine nommé Qingliao les a fait réunir en une seule, avec un temple au milieu.' },
    'wz-ouest': { ou: [28.02987, 120.64193], t: 'La pagode de l’Ouest', q: 'Une pagode à l’ouest, une autre à l’est. Pourquoi deux ?', c: ['Il y avait deux îles, une pagode sur chacune', 'Une pour le jour, une pour la nuit', 'La seconde remplace la première, tombée'], ok: 0, r: 'Chaque petite île avait sa pagode. Elles ont toutes deux plus de mille ans : les livres donnent les années 869 et 969, sans s’accorder sur laquelle est la plus vieille. On raconte qu’elles guidaient les bateaux sur le fleuve.' },
    'wz-est': { ou: [28.03014, 120.64470], t: 'La pagode de l’Est', q: 'Compte les toits de la pagode, de bas en haut. Combien d’étages ?', c: ['Trois', 'Sept', 'Douze'], ok: 1, r: 'Sept étages, et six côtés. Dans le jeu, les deux pagodes sont dessinées pareilles, et leur place est choisie par nous : la carte ne dit pas quel bâtiment est la pagode.' },
    'wz-consulat': { ou: [28.02999, 120.64417], t: 'La maison du consul', q: 'En 1894, on a bâti ici une maison pour le consul britannique. Un consul, c’est…', c: ['Quelqu’un qui représente son pays dans une ville étrangère', 'Un pêcheur', 'Un gardien de pagode'], ok: 0, r: 'Il représente son pays, et aide ses marchands et ses marins. S’il y avait un consul ici, c’est que des bateaux venaient de loin pour faire du commerce à Wenzhou.' } },
  // The mission one does (faire2.js, « charger »): load the boat with the crane, mast upright, down to the red line. The boat and its numbers are imagined (sources.md) ; the bank is not walkable, so one is carried 4,5 m forward to look
  faire: { sorte: 'charger', qui: 'archimede', nom: 'Archimède', fait: 'wenzhou-bateau', ici: [-80, -238.5], vers: [0, 1], loin: 15.5, eau: 1.5, pres: 4.5, chez: [-74, -242],
    textes: {
      demande: 'Ce bateau doit emporter des caisses. Trop d’un côté, il penche, et l’eau entre par le bord. Trop lourd, il s’enfonce sous le trait rouge. Monte sur le rond jaune : c’est toi qui tiens la grue.',
      deja: 'Un bateau chargé s’enfonce ; chargé d’un seul côté, il penche. On met autant à gauche qu’à droite, et on s’arrête au trait.',
      barre: 'Charge le bateau',
      grue0: 'Pousse le rond à gauche ou à droite : la caisse change de côté. Tire le rond vers le bas : elle se pose. Regarde le mât : il doit rester droit !',
      grue: 'Le rond, à gauche ou à droite, promène la caisse. Vers le bas : elle se pose. Charge jusqu’au trait rouge, le mât bien droit. Puis pousse le rond vers le haut : le bateau part.',
      grue2: 'Voici de grosses caisses : une grosse pèse comme deux petites. Garde le mât droit !',
      grue11: 'La grosse caisse est à gauche, à 1 pas du mât : les traits blancs comptent les pas. Pose la petite à droite, là où tu l’as parié.',
      droit: 'Le mât est droit : deux fois plus léger, deux fois plus loin. Charge le reste, jusqu’au trait rouge, puis pousse le rond vers le haut.',
      penche11: 'Le mât penche : regarde de quel côté. Charge le reste pour le redresser, jusqu’au trait rouge, puis pousse le rond vers le haut.',
      penche: 'Trop d’un côté : le bord touche l’eau, et la caisse glisse ! La grue la reprend. Pose-la de l’autre côté.',
      trop: 'Trop lourd : l’eau passe le trait rouge. La grue reprend la caisse. Le bateau est plein : pousse le rond vers le haut.',
      travers: 'Le bateau est plein, mais son mât penche. La grue reprend la dernière caisse : pose-la mieux.',
      travers2: 'Pas encore : le mât penche.',
      defait: 'Encore trop d’un côté. La grue reprend aussi la caisse d’avant : essaie autrement.',
      place: 'Pas encore : le trait rouge est au-dessus de l’eau. Il reste de la place.',
      mat: 'Pas au milieu : le mât est là.',
      merci1: 'Il part bien droit, l’eau juste au trait ! Un autre bateau arrive, et ses caisses ne sont pas toutes pareilles.', oui1: 'Je charge le suivant',
      fin0: 'Deux caisses à gauche, deux à droite : le mât est droit, et le bateau part ! Chargé d’un seul côté, il penche.',
      fin1: 'Plus on charge un bateau, plus il s’enfonce. Et une grosse caisse d’un côté en demande deux petites de l’autre, ou une petite posée deux fois plus loin du mât.',
      chezToi: 'Chez toi, dans une bassine, charge une boîte vide avec des cailloux : d’un seul côté, puis des deux.',
      pari: 'Une grosse caisse pèse comme deux petites. J’en ai posé une grosse à gauche, à 1 pas du mât. Où poser une petite, à droite, pour que le mât reste droit ? Fais ton pari.',
      p0: 'À 1 pas, comme la grosse', p1: 'À 2 pas du mât', p2: 'Tout contre le mât',
      mesure: 'Ton bateau part, le mât penché d’un nombre de degrés égal à :', loi: 'Une grosse caisse à 1 pas pèse sur le bateau comme une petite à 2 pas : 2 fois 1 égale 1 fois 2.',
      pariJuste: 'Ton pari était le bon.', pariFaux: 'Ton pari disait autre chose.',
      sens: 'C’est la règle du levier : le poids compte, et la distance au milieu aussi. Et plus un bateau est lourd, plus il pousse d’eau pour flotter.' } },
  // where the names of the streets come from: r the names (as in wenzhou-rues.json), q, c, ok, d what is told, p one step further. Here the names are read sign by sign: old trades of a port town
  rues: [
    { r: ['卖糖巷'], q: '卖糖巷 : 卖 veut dire « vendre », 巷 « ruelle ». Et 糖, « tang » ?', c: ['Le sucre', 'Le sel', 'Le fer'], ok: 0, d: 'Le sucre. 卖糖巷, « mai tang xiang » : la ruelle où l’on vend du sucre.', p: 'Beaucoup de ruelles d’ici portent le nom d’un métier ou d’une marchandise : c’est une ville de marchands.' },
    { r: ['打绳巷', '打绳巷114弄'], q: '打绳巷 : 绳, « sheng », veut dire « corde ». Que faisait-on dans cette ruelle ?', c: ['Des cordes', 'Des gâteaux', 'Des chapeaux'], ok: 0, d: 'Des cordes : 打绳, « da sheng », fabriquer des cordes.', p: 'Un port a besoin de beaucoup de cordes : pour attacher les bateaux au quai, et pour tenir les voiles.' },
    { r: ['皮坊巷'], q: '皮坊巷 : 坊, « fang », veut dire « atelier ». Et 皮, « pi » ?', c: ['Le cuir, la peau', 'Le verre', 'Le papier'], ok: 0, d: 'Le cuir. 皮坊巷 : la ruelle de l’atelier du cuir.', p: 'Avec le cuir, on fait des chaussures, des sacs, des ceintures.' },
    { r: ['望江东路'], q: '望江东路 : 江 veut dire « fleuve », 东 « est », 路 « route ». Et 望, « wang » ?', c: ['Regarder au loin', 'Traverser à la nage', 'Dormir'], ok: 0, d: 'Regarder au loin. 望江 : « qui regarde le fleuve ». C’est la route du bord de l’eau, côté est.', p: '东, « dong », l’est : le même signe que dans Pudong, à Shanghai.' },
    { r: ['瓯江南岸步道'], q: '瓯江南岸步道 : 瓯江 est le fleuve Ou, 岸 la rive, 步道 un chemin pour marcher. Et 南, « nan » ?', c: ['Le sud', 'Le nord', 'Le milieu'], ok: 0, d: 'Le sud : le chemin de la rive sud du fleuve Ou.', p: '南, « nan », le sud ; 北, « bei », le nord. Pékin s’écrit 北京 : « la capitale du nord ».' }
  ]
};
