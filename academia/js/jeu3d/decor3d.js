/* Académia en 3D : les pièces du décor, d'après les dessins du village (assets/hd). Le nom d'une pièce est celui de la table
   (decor_village_hd_pieces.js, decor_ile_hd_pieces.js) ou la clé de sa texture quand elle n'a pas de table (pl_…, marchand_…, qv_…, ch_…).
   creerPiece(nom) : un Object3D neuf, y = 0 au sol, façade vers +z, géométries et matières partagées ; null si le nom est inconnu.
   geometriePiece(nom) : {geometrie, matiere} quand la pièce tient en un seul maillage (à répéter en InstancedMesh), sinon null.
   L'origine d'une pièce est le pied du dessin 2D : (o.x / 16, 0, o.y / 16) suffit pour la poser. Une maison de 4 x 3 cases s'étend donc
   de z = -3 à z = 0, un puits de z = -2 à 0 ; un arbre ou une fleur a son pied à l'origine (decor3d_points.js, RECULS).
   POINTS3D[nom] : points utiles depuis cette origine (porte : [x, y, z, largeur, hauteur], fumee, drapeau, lumiere...).
   porte_…_brume, porte_…_ouverte, fenetre_… et drapeau se posent au même endroit que leurs dessins et tombent juste sur la maison en 3D.
   Les maillages s'appellent « mat », « lueur » (ce qui éclaire : ni ombre portée, ni lumière reçue) et « clair » (verre, eau, transparents). */
import {THREE} from "./commun3d.js";
import {Atelier} from "./decor3d_outils.js";
import {NATURE} from "./decor3d_nature.js";
import {MAISONS} from "./decor3d_maisons.js";
import {LIEUX} from "./decor3d_lieux.js";
import {ILE} from "./decor3d_ile.js";
import {QUARTIERS3D} from "./decor3d_quartiers.js";
import {PORTES} from "./decor3d_portes.js";
import {RECULS, POINTS3D} from "./decor3d_points.js";
export {POINTS3D};
const TABLE = {...NATURE, ...MAISONS, ...LIEUX, ...PORTES, ...ILE, ...QUARTIERS3D}, faites = new Map();
export const PIECES3D = Object.keys(TABLE);
function parties(nom){
  if (!Object.hasOwn(TABLE, nom)) return null;
  if (!faites.has(nom)) { const A = new Atelier(), o = TABLE[nom](A); const l = A.fin(o && !(o instanceof Atelier) ? o : {}), z = RECULS[nom] || 0; if (z) l.forEach(p => p.geometrie.translate(0, 0, -z)); faites.set(nom, l); }
  return faites.get(nom);
}
export function geometriePiece(nom){
  const p = parties(nom); return p && p.length === 1 ? {geometrie: p[0].geometrie, matiere: p[0].matiere} : null;
}
export function creerPiece(nom){
  const p = parties(nom); if (!p) return null;
  const mailles = p.map(({geometrie, matiere, sorte}) => {
    const m = new THREE.Mesh(geometrie, matiere); m.name = sorte;
    m.castShadow = sorte === "mat"; m.receiveShadow = sorte === "mat"; if (sorte === "clair") m.renderOrder = 2;
    return m;
  });
  const o = new THREE.Group(); o.add(...mailles); o.name = nom; return o;
}
export const trianglesPiece = nom => (parties(nom) || []).reduce((s, p) => s + p.geometrie.index.count / 3, 0);
