// Les matières des modèles : le nom donné dans Blender (outils/atelier.py) choisit le rendu.
export function matieres(T) {
  const S = (o) => new T.MeshStandardMaterial(Object.assign({ vertexColors: true, roughness: .6, metalness: 0 }, o));
  return {
    peint: S({ roughness: .5 }),
    metal: S({ roughness: .35, metalness: .75 }),
    feuille: S({ roughness: .3, metalness: .85, flatShading: true }),
    or: S({ roughness: .18, metalness: 1, side: T.DoubleSide }),
    verre: S({ roughness: .08, metalness: .6 }),
    visiere: S({ roughness: .05, metalness: .3, transparent: true, opacity: .28, depthWrite: false }),
    panneau: S({ roughness: .22, metalness: .7 }),
    lum: new T.MeshBasicMaterial({ vertexColors: true, toneMapped: false }),
    sol: new T.MeshLambertMaterial({ vertexColors: true }),
    beton: S({ roughness: .9 }),
    nuage: new T.MeshLambertMaterial({ vertexColors: true, emissive: 0x556070 }),
    mur: new T.MeshLambertMaterial({ vertexColors: true }),          // les parois de la station : mates, donc au plus simple
    coiffe: S({ roughness: .5, side: T.DoubleSide })
  };
}
