/* Académia en 3D : la place des pièces du décor et leurs points utiles, en unités 3D.
   RECULS : du pied du dessin 2D (bas de l'emprise au sol) au milieu de la pièce, vers le nord ; decor3d.js l'applique déjà.
   POINTS3D : porte [x, y, z, largeur, hauteur] (le bas de l'ouverture, sur la façade), les autres [x, y, z], depuis le pied du dessin. */
export const RECULS = {
  maison_dojo: 1.5, maison_albion: 1.5, maison_germania: 1.5, maison_duche: 1.5, maison_jardin: 1, maison_observatoire: 1, rochers: 1.4,
  puits: 1, potager: 1, banc: .5, pl_fontaine: 1, pl_fontaine_seche: 1, tonneaux: .5, barque: .5, marchand_etal_fond: 1, marchand_etal_devant: 1,
  // what the game lays on them (hands, stars, drawings of the missions, balls) comes just in front
  pl_horloge: .16, pl_horloge_arretee: .16, pl_panneau_missions: .12, pl_sapin_noel: .9, planchette_dojo: .11, panneau_dojo: .05,
  panneau_albion: .12, panneau_germania: .12, panneau_duche: .12, panneau_jardin: .12, panneau_observatoire: .12,
  barque_quai: .5, terrain: 1.5, tas_planches: .5, brouette: .4
};
["boulangerie", "phare", "moulin", "bibliotheque", "serre", "kiosque"].forEach(n => [1, 2, 3, 4].forEach(k => { RECULS[`ch_${n}_${k}`] = 1.5; }));
["belvedere", "bosquet", "carriere", "damier", "falaise", "grotte", "source"].forEach(n => { RECULS["ch_lieu_" + n] = 1; });
Object.entries({ecole: ["cartable", "cloche", "crayons", "tableau"], ferme: ["cochon", "mouton", "poule", "vache"], foret: ["chouette", "fourmiliere", "papillon", "souche"], marche: ["fromage", "fruits", "legumes", "miel"], plage: ["coquillage", "manche", "seau", "tortue"]})
  .forEach(([q, l]) => l.forEach(n => { RECULS[`mi_chose_${q}_${n}`] = .5; }));
// from the middle of the piece
const M = {
  maison_dojo: {porte: [0, .26, 1, 1.04, 1.24], fenetre: [-1.12, .97, .975], lanterne_g: [-1.68, .78, 1.24], lanterne_d: [1.68, .78, 1.24]},
  maison_albion: {porte: [0, .17, 1.005, .66, 1.16], fenetre: [-1.2, 1.02, 1.005], phare: [1.55, 3.33, .1]},
  maison_germania: {porte: [0, .17, 1.145, .68, 1.2], fenetre: [.94, 1.06, 1.13], fumee: [.98, 3.98, -.35]},
  maison_duche: {porte: [0, .2, .975, .68, 1], fenetre: [1.02, 1.09, .945], fumee: [1.02, 3.4, -.45], drapeau: [-1.52, 4.3, .9]},
  maison_jardin: {porte: [0, .2, .78, 1.1, 1.4], eclat: [0, 3.42, 0], fontaine: [1.18, .62, .82]},
  maison_observatoire: {porte: [0, .19, .87, .56, 1.06], etoile: [0, 2.99, 0]},
  lanterne: {lumiere: [0, 1.06, 0]}, pl_lanterne_eteinte: {lumiere: [0, 1.06, 0]}
};
export const POINTS3D = Object.fromEntries(Object.entries(M).map(([n, l]) => [n, Object.fromEntries(Object.entries(l).map(([k, [x, y, z, ...q]]) => [k, [x, y, z - (RECULS[n] || 0), ...q]]))]));
