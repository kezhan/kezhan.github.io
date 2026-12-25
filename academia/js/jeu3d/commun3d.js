/* Académia en 3D : ce que partagent les créatures, les personnages, le décor et le moteur (js/jeu3d/).
   La bibliothèque est celle de l'île des jeux ; rien de ce dossier n'est téléchargé tant que l'enfant reste en 2D.
   Mesures : 1 unité = une case du village (16 unités du jeu 2D), y vers le haut, un personnage regarde vers +z, ses pieds à y = 0.

   Contrat d'un personnage (creerCreature, creerHumain) :
     {objet: THREE.Object3D, hauteur: nombre, temps(dt), jouer(geste), geste()}
     gestes : "repos" (respire, cligne des yeux), "marche" (en boucle), "console" (heureux et apaisé, jusqu'au geste suivant), "joie", "parle", "touche", "fatigue", "attaque" ;
     joie, touche et attaque durent moins d'une seconde puis reviennent au repos.
   Contrat d'une pièce du décor : creerPiece(nom) rend un Object3D neuf (géométries et matières partagées), le pied au centre, ou null. */
import * as THREE from "../../../ile-des-jeux/lib/three.module.min.js";
import {GLTFLoader} from "../../../ile-des-jeux/lib/GLTFLoader.js";
import {mergeGeometries} from "../../../ile-des-jeux/lib/BufferGeometryUtils.js";
export {THREE, mergeGeometries};
const MODELES = new URL("../../assets/3d/", import.meta.url).href, memo = {};
export const calme3D = () => (typeof window.calme === "function" ? window.calme() : matchMedia("(prefers-reduced-motion: reduce)").matches);
// a sculpted model, downloaded once; a failure is forgotten, so that it can be asked again
export function charger(nom){
  return memo[nom] || (memo[nom] = new GLTFLoader().loadAsync(MODELES + nom + ".glb").catch(e => { delete memo[nom]; throw e; }));
}
// soft matt material, one per setting: shared by every object that uses it
const matieres = new Map();
export function matiere(o = {}){
  const cle = JSON.stringify(o);
  if (!matieres.has(cle)) matieres.set(cle, new THREE.MeshStandardMaterial({roughness: .72, metalness: 0, ...o}));
  return matieres.get(cle);
}
// une Ombre prend la couleur de sa maison, ou l'or des brillantes (js/jeu/ombres_regions.js) : ses couleurs sont refaites une fois
const teintees = new Map();
export function teinter(m, hd){
  const f = typeof OMBRES_REGIONS !== "undefined" && OMBRES_REGIONS.teinteDe(hd); if (!f) return m;
  const cle = String(hd).replace("~p", ""), c = new THREE.Color(), change = k => { c.copy(k).convertLinearToSRGB(); const v = f([c.r * 255, c.g * 255, c.b * 255]); return k.setRGB(v[0] / 255, v[1] / 255, v[2] / 255, THREE.SRGBColorSpace); };
  m.objet.traverse(x => {
    if (!x.isMesh) return;
    const u = x.material.userData.u; if (u && u.uPeau) { change(u.uPeau.value); return; }
    const a = x.geometry.attributes.color; if (!a) return;
    const n = cle + ">" + x.geometry.uuid; let g = teintees.get(n);
    if (!g) {
      g = x.geometry.clone(); const b = g.attributes.color, k = new THREE.Color(), vus = new Map();
      for (let i = 0; i < b.count; i++) { k.setRGB(b.getX(i), b.getY(i), b.getZ(i)); const h = k.r.toFixed(3) + k.g.toFixed(3) + k.b.toFixed(3); let v = vus.get(h); if (!v) vus.set(h, v = change(k).clone()); b.setXYZ(i, v.r, v.g, v.b); }
      teintees.set(n, g);
    }
    x.geometry = g;
  });
  return m;
}
