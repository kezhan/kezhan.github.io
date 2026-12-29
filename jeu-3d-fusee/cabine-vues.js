/* D'où l'on regarde chaque chose, dans la cabine : l'œil, le point visé, et ce qu'il faut voir (l × h), en cm. debout : le siège du milieu est rangé.
 * Les mêmes vues servent à la 3D (cabine-monde.js), aux images de secours (outils/cabine/images.js) et aux gestes (cabine.js). */
export const VUES = {
  accueil: { oeil: [2, 186, 96], vers: [0, 172, -40], l: 128, h: 128 },
  siege: { oeil: [0, 214, 92], vers: [0, 146, 8], l: 84, h: 96 },
  range: { oeil: [8, 216, 78], vers: [-14, 128, 2], l: 120, h: 112, debout: 1 },
  coin: { oeil: [2, 198, 14], vers: [-8, 184, -84], l: 120, h: 96, debout: 1 },
  mur: { oeil: [-54, 163, -44], vers: [-70.6, 152, -82.4], l: 26, h: 18, debout: 1 },
  calendrier: { oeil: [-70.4, 156.4, -67], vers: [-70.62, 154.5, -82.4], l: 9.6, h: 4.6, debout: 1 },
  clavier: { oeil: [-32.4, 181, 66], vers: [-32.6, 211.4, 53.2], l: 21, h: 23 },
  tableau: { oeil: [0, 172, 80], vers: [0, 214, 62], l: 112, h: 60 },
  dodo: { oeil: [30, 212, 70], vers: [-42, 122, 14], l: 130, h: 100, debout: 1 },
  epaule: { oeil: [0, 188, 70], vers: [62, 150, 10], l: 100, h: 80 },
  etoiles: { oeil: [6, 204, -28], vers: [6, 210, -74], l: 52, h: 34, debout: 1 },
  message: { oeil: [-10, 210, -48], vers: [-9.5, 220.5, -67], l: 21, h: 13, debout: 1 },
  dechets: { oeil: [-90, 153, -62], vers: [-94, 146, -84], l: 15, h: 13, debout: 1 },
  secours: { oeil: [62, 186, -28], vers: [107, 180, -34], l: 40, h: 34 },
  tunnel: { oeil: [0, 196, 24], vers: [0, 282, -12], l: 74, h: 74 },
  porte: { oeil: [0, 184, 34], vers: [0, 178, 140], l: 120, h: 96 },
  boule: { oeil: [-37, 184, 84], vers: [-39.6, 217, 75], l: 24, h: 24 },
  manette: { oeil: [2, 200, 72], vers: [-31, 184, 30], l: 40, h: 40 }
};
