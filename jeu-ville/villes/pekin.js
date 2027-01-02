/* Beijing: the Forbidden City, the gate of Tian'anmen, and the lanes (hutongs) east of the palace. Everything of this city is in this file: monuments, panels, street stories.
 * Every fact was found in a source: outils-jeux/sources.md, « Curiopolis : Pékin ». What is imagined (the lane houses, the heights nobody wrote down) is said there too. */
export default {
  nom: 'Pékin', pays: 'Chine', iso: 'cn', langues: ['zh'], gauche: false, centre: [39.91396, 116.39303], arrivee: [39.91338, 116.39135], regard: [39.91390, 116.39088],      // one arrives inside the palace, in the court before the gate of the middle line (the map's own start is 480 m east, outside the walls)
 
  dit: 'la Cité interdite et les ruelles', hop: 'Hop ! Pékin. Ici, bonjour se dit 你好 : « ni hao ».', portail: 'paris',
  credit: 'Terrain Tiles',
  // drawn by us, from the construction sheet of the flag: a large star and four small ones turned towards it
  drapeau: ['0 0 30 20', '<path fill="#EE1C25" d="M0 0h30v20H0z"/><path fill="#FFFF00" d="M5.00 2.00L5.67 4.07L7.85 4.07L6.09 5.35L6.76 7.43L5.00 6.15L3.24 7.43L3.91 5.35L2.15 4.07L4.33 4.07zM9.14 2.51L9.62 1.97L9.25 1.34L9.91 1.63L10.39 1.08L10.33 1.80L11.00 2.09L10.29 2.25L10.22 2.97L9.85 2.35zM11.01 4.14L11.66 3.82L11.56 3.10L12.07 3.62L12.72 3.30L12.38 3.95L12.88 4.47L12.17 4.34L11.83 4.99L11.73 4.27zM11.04 6.73L11.76 6.70L11.96 6.00L12.21 6.68L12.94 6.66L12.37 7.10L12.62 7.79L12.01 7.38L11.44 7.83L11.64 7.13zM9.22 8.38L9.90 8.63L10.35 8.06L10.32 8.79L11.00 9.05L10.30 9.24L10.26 9.96L9.87 9.36L9.16 9.55L9.62 8.98z"/>'],
  // the great hall on its terrace of white stone
  dessin: '<path d="M4 58h56v-5H8z" fill="#f4efe4" stroke="#1d2340" stroke-width="2" stroke-linejoin="round"/><path d="M9 53h46v-5H13z" fill="#f4efe4" stroke="#1d2340" stroke-width="2" stroke-linejoin="round"/><path d="M15 48V36h34v12z" fill="#b8342a" stroke="#1d2340" stroke-width="2.2" stroke-linejoin="round"/><path d="M21 48V38M27 48V38M37 48V38M43 48V38" stroke="#1d2340" stroke-width="1.6"/><path d="M29 48v-8h6v8z" fill="#5a2a1c" stroke="#1d2340" stroke-width="1.6"/><path d="M5 37c7-1 11-4 14-9h26c3 5 7 8 14 9z" fill="#f0b63a" stroke="#1d2340" stroke-width="2.4" stroke-linejoin="round"/><path d="M19 28v-5h26v5z" fill="#b8342a" stroke="#1d2340" stroke-width="2"/><path d="M10 24c6-1 10-5 13-11h18c3 6 7 10 13 11z" fill="#f0b63a" stroke="#1d2340" stroke-width="2.4" stroke-linejoin="round"/><path d="M22 13h20" stroke="#1d2340" stroke-width="3" stroke-linecap="round"/>',
  monuments: [
    ['chateau', 39.91583, 116.3908, 'La Cité interdite', 1420, 'Le palais des empereurs de Chine, bâti de 1406 à 1420. Vingt-quatre empereurs y ont habité. Depuis 1925, c’est un musée.'],
    ['arc', 39.90737, 116.3913, 'Tian’anmen', 1417, 'La grande porte rouge au sud du palais. Son nom veut dire « porte de la Paix céleste ».']
  ],
  loin: [],
  panneaux: {
    cite: { ou: [39.91018, 116.39139], t: 'La Cité interdite', q: 'Combien d’empereurs ont habité ce palais ?', c: ['4', '24', '64'], ok: 1, r: '24 : quatorze de la dynastie Ming, puis dix de la dynastie Qing. On a bâti le palais de 1406 à 1420. Depuis 1925, c’est un musée : tout le monde peut entrer.' },
    tiananmen: { ou: [39.90762, 116.39162], t: 'Tian’anmen', q: 'Tian’anmen s’écrit 天安门. Comment traduit-on ce nom ?', c: ['La porte de la Paix céleste', 'La porte du Palais d’été', 'La porte de la Grande Muraille'], ok: 0, r: 'La porte a reçu ce nom vers 1651. Devant elle, des ponts de marbre blanc passent une petite rivière. Celui du milieu était réservé à l’empereur.' },
    midi: { ou: [39.91176, 116.39127], t: 'La porte du Midi', q: 'Cette porte est l’entrée sud du palais. Combien de pavillons porte-t-elle ?', c: ['Un', 'Cinq', 'Douze'], ok: 1, r: 'Cinq. On les appelle « les cinq tours du phénix ». Le phénix est un oiseau de légende.' },
    harmonie: { ou: [39.91504, 116.39116], t: 'La salle de l’Harmonie suprême', q: 'En quoi est bâtie la plus grande salle du palais ?', c: ['En bois', 'En pierre', 'En brique'], ok: 0, r: 'En bois ! C’est le plus grand bâtiment ancien en bois encore debout en Chine. Il est posé sur trois étages de marbre blanc. On y fêtait le Nouvel An, et l’arrivée d’un nouvel empereur.' },
    toitsjaunes: { ou: [39.91765, 116.39092], t: 'Les toits jaunes', q: 'Pourquoi tant de toits jaunes ici ?', c: ['C’était la couleur de l’empereur', 'Pour ressembler au soleil couchant', 'Le jaune résiste mieux à la pluie'], ok: 0, r: 'Les tuiles jaunes étaient réservées aux palais de l’empereur. On raconte que le palais a 9 999 pièces : c’est une légende. Ceux qui ont compté en ont trouvé moins de 9 000.' },
    fosse: { ou: [39.92115, 116.3908], t: 'Le fossé plein d’eau', q: 'Un fossé plein d’eau entoure le palais. Quelle est sa largeur ?', c: ['5 mètres', '52 mètres', '500 mètres'], ok: 1, r: '52 mètres : à peu près la moitié d’un terrain de football. Et derrière l’eau, un mur haut de presque 8 mètres.' },
    hutong: { ou: [39.91086, 116.39849], t: 'Les hutongs', q: 'À Pékin, un hutong, c’est…', c: ['Une ruelle entre des maisons basses', 'Un marché couvert', 'Une porte de la ville'], ok: 0, r: 'Une ruelle étroite. Les maisons y sont rangées autour d’une cour carrée : on les appelle siheyuan, « la cour entourée des quatre côtés ». Dans le jeu, les maisons des ruelles sont imaginées : la carte n’en donne que le contour.' }
  },
  // what this city teaches best: north and south, the straight line of the palace and its two like sides, three first characters. The mission needs the compass: no arrow is drawn
  // The mission one does (faire2.js, « cap »): keep the needle on north, and one walks into the middle door. « axe »: x of the middle line, in the city's metres ; each leg: from the disc (z) to the line where the eyes lift (z), then the place one walks to
  faire: { sorte: 'cap', qui: 'alkhwarizmi', nom: 'Al-Khwarizmi', fait: 'pekin-axe', axe: -184.5, chez: [-178, 79], legs: [{ de: 75, a: 31, porte: [-184, -36] }, { de: -36, a: -121, porte: [-187, -124.5] }],
    textes: {
      demande: 'Ce palais est bâti sur une ligne droite, du sud au nord : toutes ses grandes portes sont dessus. Je ne l’ai pas tracée. Monte sur le rond jaune : la boussole, autour de la carte ronde, te mènera à la porte.',
      deja: 'Du sud au nord, une seule ligne : les grandes portes et les grandes salles. À gauche et à droite, les toits se répondent.',
      barre: 'Droit vers le nord',
      marche0: 'Tourne-toi jusqu’à voir le N en haut de la boussole. Puis marche tout droit : un ruban rouge suit tes pas.',
      marche: 'Tes yeux regardent le sol. Tourne avec le rond jusqu’à voir le N en haut de la boussole, puis pousse le rond vers le haut. Garde le N en haut !',
      marche2: 'Cette cour est deux fois plus longue, et je t’ai fait tourner. Retrouve le N, et garde-le en haut jusqu’au grand escalier.',
      loin: 'Tu es loin de la ligne. Reviens sur le rond jaune.',
      bon0: 'Regarde : la porte du milieu est juste devant toi ! Passe-la.',
      bon: 'Lève les yeux : la lanterne est sur la ligne du milieu, et tu es tout près d’elle. Avance jusqu’à l’étoile.',
      est0: 'La porte du milieu est un peu plus à gauche : tu avais tourné vers l’est. Va jusqu’à l’étoile.', ouest0: 'La porte du milieu est un peu plus à droite : tu avais tourné vers l’ouest. Va jusqu’à l’étoile.',
      est: 'Lève les yeux : la lanterne est loin sur ta gauche. Ton aiguille penchait vers l’est, et ton ruban aussi.', ouest: 'Lève les yeux : la lanterne est loin sur ta droite. Ton aiguille penchait vers l’ouest, et ton ruban aussi.',
      encore: 'On recommence, du rond jaune',
      merci1: 'Tu as passé la porte du milieu sans la chercher ! Est-ce que la ligne continue ? La cour suivante est deux fois plus longue.', oui1: 'Je continue vers le nord',
      fin0: 'Tu as gardé le N en haut, et te voilà dans la porte du milieu. Tout le palais est rangé sur cette ligne, du sud au nord.',
      fin1: 'Deux cours, une seule ligne : en gardant le nord, tu es arrivé au milieu de la porte, puis au pied du grand escalier. À gauche et à droite de la ligne, les toits sont pareils.',
      chezToi: 'Chez toi, cherche le nord avec une boussole, et regarde vers où donne ta fenêtre.',
      pari: 'Tu vas marcher 44 mètres, les yeux au sol. Si ton aiguille est tournée de 10 degrés seulement, de combien manqueras-tu le milieu de la porte ? Fais ton pari.',
      p0: 'D’un mètre à peine', p1: 'De 7 à 8 mètres', p2: 'De plus de 20 mètres',
      mesure: 'Ton écart à la ligne du milieu, en mètres :', angle: 'Sur 44 mètres, ton aiguille était donc tournée, en degrés, de :', dix: 'Pour 10 degrés, le calcul donne presque 8 mètres.',
      pariJuste: 'Ton pari était le bon.', pariFaux: 'Ton pari disait autre chose.',
      sens: 'Un petit angle, sur une longue marche, fait un grand écart. Les bâtisseurs ont tenu la même ligne d’un bout à l’autre du palais.' } },
  rues: [
    { r: ["东厂胡同 · Dongchang Alley", "丰富胡同 · Fengfu Hutong", "北口袋胡同", "南口袋胡同", "南湾子胡同 · Nanwanzi Hutong", "后宅胡同", "大宴乐胡同", "大甜水井胡同 · Big Sweet Well Alley", "大石作胡同", "大草厂胡同", "大阮府胡同", "小草厂胡同 · Xiaocaochang Hutong", "康健胡同 · Kangjian Hutong", "缎库胡同", "翠花胡同", "菜厂胡同", "银闸胡同 · Yinzha Hutong", "锡拉胡同", "飞龙桥胡同"], q: 'Ce nom finit par 胡同, « hutong ». D’où vient ce mot ?', c: ['Peut-être d’un mot mongol', 'D’un mot français', 'D’un nom de dragon'], ok: 0, d: 'Peut-être du mongol, où un mot proche voulait dire « puits ». Les savants en discutent encore.', p: 'Les premiers hutongs de Pékin ont plus de sept cents ans. On habitait près du puits, et le mot serait resté pour la ruelle.' }
  ]
};
