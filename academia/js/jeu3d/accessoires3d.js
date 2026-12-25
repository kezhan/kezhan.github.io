/* Les accessoires du marchand (js/jeu/accessoires.js), en 3D, sur les vingt-deux compagnons de creatures3d.js.
     const enlever = habiller(creature, "matty2", "chapeau");   // remplace ce qui est porté ; enlever() le retire
     habiller(creature, "matty2", null);                         // rien ne reste
     ancres("matty2")                                            // les places, dans les coordonnées de l'os qui les porte
   Rien n'est téléchargé : les formes sont créées ici, une fois, et partagées. Le chapeau, les couronnes, le nœud, le bonnet et les lunettes sont
   posés sur l'os de la tête. L'écharpe, le nœud papillon et la cape sont taillés sur mesure : on mesure la peau du modèle autour du cou et du dos, on
   coud l'étoffe un peu au-dessus, et elle suit les mêmes os que la peau. La cape ondule et se soulève quand le compagnon avance ou saute.
   Les places (PLACES) sont mesurées sur les modèles puis réglées à l'œil. Un ou deux appels de dessin par accessoire. */
import {THREE, calme3D} from "./commun3d.js";
export const ACCESSOIRES3D = ["chapeau", "couronne", "couronne_or", "noeud", "bonnet", "lunettes", "echarpe", "papillon", "cape"];

/* ---------- les places de chaque compagnon, dans les unités de son modèle, depuis l'os ---------- */
// tete [y, z, largeur, inclinaison] depuis l'os tete ; cou [y, z, inclinaison, rayon au plus] depuis l'os cou (là où passe l'écharpe) ;
// dos [z de l'ourlet depuis l'os torse, ouverture en haut, en bas, et entre les ailes], en angles autour du
// corps ; pelerine [longueur derrière, sur les côtés, devant, tour] pour qui a un dos de roches : une cape courte sur les épaules ; et les retouches d'un accessoire : {x, y, z, e (taille), rx, rz}
const PLACES = {
  matty1: {tete: [.235, .05, .27, .15], cou: [0, .01, .6], dos: [-.3, 1.7, 1.3], tendu: 10},
  matty2: {tete: [.165, .03, .19, .2], cou: [.03, .02, .5], dos: [-.34, 1.6, 1.25], tendu: 10},
  matty3: {tete: [.195, .05, .22, .15], cou: [.08, .04, .5], dos: [0, 1.7, 1.4], pelerine: [.03, .16, .2, 2.4], plafond: .24},
  matty4: {tete: [.195, .05, .22, .15], cou: [.08, .04, .5], dos: [0, 1.7, 1.4], pelerine: [.03, .16, .2, 2.4], plafond: .24},
  plumix1: {tete: [.292, .07, .28, .2], cou: [.02, .01, .5], dos: [-.2, 1.7, 1.5], chapeau: {e: 1.18}, noeud: {y: -.14, z: .34}},
  plumix2: {tete: [.185, .025, .2, .32], cou: [.05, .03, .5], dos: [-.28, 1.7, 1.5], chapeau: {e: 1.1}, noeud: {y: -.12, z: .3}},
  plumix3: {tete: [.225, .025, .22, .32], cou: [.07, .04, .5], dos: [-.28, 1.4, 1.3, .55], chapeau: {e: 1.2}, bonnet: {e: 1.08}, noeud: {y: -.12, z: .34}},
  plumix4: {tete: [.225, .025, .22, .32], cou: [.07, .04, .5], dos: [-.28, 1.4, 1.3, .55], chapeau: {e: 1.2}, bonnet: {e: 1.08}, noeud: {y: -.12, z: .34}},
  barli1: {tete: [.3, .06, .32, .2], cou: [.02, .02, .5], dos: [-.25, 1.7, 1.4], noeud: {y: -.12, z: .3}},
  barli2: {tete: [.205, .05, .24, .25], cou: [.04, .03, .5], dos: [0, 1.7, 1.4], pelerine: [.02, .05, .25, 2.5], plafond: .2},
  barli3: {tete: [.23, .06, .24, .16], cou: [.04, .04, .5], dos: [0, 1.7, 1.4], pelerine: [.02, .05, .27, 2.5], plafond: .27, chapeau: {e: 1.3}, bonnet: {e: 1.12}, noeud: {y: -.12, z: .34}},
  barli4: {tete: [.23, .06, .24, .16], cou: [.04, .04, .5], dos: [0, 1.7, 1.4], pelerine: [.02, .05, .27, 2.5], plafond: .27, chapeau: {e: 1.3}, bonnet: {e: 1.12}, noeud: {y: -.12, z: .34}},
  leiwchen1: {tete: [.28, .04, .27, .15], cou: [.02, .01, .5], dos: [-.22, 1.7, 1.5]},
  leiwchen2: {tete: [.205, .04, .21, .22], cou: [.03, .02, .5], dos: [-.28, 1.7, 1.5], plafond: .16},
  leiwchen3: {tete: [.155, .04, .2, .2], cou: [.04, .02, .5], dos: [-.32, 1.4, 1.3, .6], plafond: .16, noeud: {y: -.03}},
  leiwchen4: {tete: [.155, .04, .2, .2], cou: [.04, .02, .5], dos: [-.32, 1.4, 1.3, .6], plafond: .16, noeud: {y: -.03}},
  cavalin1: {tete: [.285, 0, .23, .15], cou: [.04, .01, .5], dos: [-.22, 1.7, 1.5]},
  cavalin2: {tete: [.215, 0, .17, .3], cou: [.05, .03, .5], dos: [-.28, 1.7, 1.5]},
  cavalin3: {tete: [.14, -.01, .16, .2], cou: [.05, .03, .5], dos: [-.3, 1.6, 1.1], etoffe: "criniere"},
  cavalin4: {tete: [.14, -.01, .16, .2], cou: [.05, .03, .5], dos: [-.3, 1.6, 1.1], etoffe: "criniere"},
  poussik1: {tete: [.262, .06, .25, .22], cou: [.03, .01, .5], dos: [-.24, 1.5, 1.1]},
  poussik2: {tete: [.18, .05, .18, .3], cou: [.06, .02, .4], dos: [-.24, 1.4, 1.3, .7], plafond: .2},
  poussik3: {tete: [.15, .05, .18, .35], cou: [.07, .03, .5], dos: [-.24, 1.4, 1.3, .6]},
  poussik4: {tete: [.15, .05, .18, .35], cou: [.07, .03, .5], dos: [-.24, 1.4, 1.3, .6]},
  long1: {tete: [.27, .08, .26, .25], cou: [.02, .01, .5], dos: [-.22, 1.6, 1.3]},
  long2: {tete: [.25, .1, .25, .3], cou: [.03, .02, .5], dos: [-.22, 1.6, 1.3]},
  long3: {tete: [.265, .11, .26, .3], cou: [.04, .02, .5], dos: [-.22, 1.5, 1.2]},
  long4: {tete: [.285, .12, .28, .3], cou: [.04, .02, .5], dos: [-.22, 1.4, 1.2]}
};
// ce que la mesure des modèles donne, écrit ici pour que ancres() réponde sans attendre un modèle : yeux [y, z, écart], cou (le devant) [y, z, largeur], dos [y, z du haut, largeur, longueur]
const MESURES = {
  matty1: {yeux: [0.124, 0.176, 0.193], cou: [-0.062, 0.1, 0.319], dos: [0.152, 0.046, 0.319, 0.346]},
  matty2: {yeux: [0.073, 0.136, 0.152], cou: [-0.022, 0.115, 0.221], dos: [0.199, 0.123, 0.221, 0.463]},
  matty3: {yeux: [0.09, 0.162, 0.169], cou: [-0.023, 0.229, 0.335], dos: [0.323, 0.172, 0.335, 0.172]},
  matty4: {yeux: [0.09, 0.162, 0.169], cou: [-0.023, 0.229, 0.323], dos: [0.322, 0.172, 0.323, 0.172]},
  plumix1: {yeux: [0.128, 0.178, 0.206], cou: [-0.067, 0.168, 0.394], dos: [0.184, 0.014, 0.394, 0.214]},
  plumix2: {yeux: [0.072, 0.135, 0.157], cou: [-0.042, 0.199, 0.294], dos: [0.263, 0.033, 0.294, 0.313]},
  plumix3: {yeux: [0.089, 0.159, 0.168], cou: [-0.048, 0.256, 0.485], dos: [0.323, 0.036, 0.485, 0.316]},
  plumix4: {yeux: [0.089, 0.16, 0.169], cou: [-0.048, 0.256, 0.495], dos: [0.323, 0.036, 0.495, 0.316]},
  barli1: {yeux: [0.143, 0.183, 0.221], cou: [-0.069, 0.183, 0.526], dos: [0.256, -0.069, 0.526, 0.181]},
  barli2: {yeux: [0.088, 0.182, 0.169], cou: [-0.048, 0.192, 0.445], dos: [0.285, 0.061, 0.445, 0.061]},
  barli3: {yeux: [0.106, 0.217, 0.181], cou: [-0.092, 0.281, 0.623], dos: [0.373, 0.082, 0.623, 0.082]},
  barli4: {yeux: [0.106, 0.217, 0.181], cou: [-0.075, 0.25, 0.627], dos: [0.372, 0.085, 0.627, 0.085]},
  leiwchen1: {yeux: [0.135, 0.174, 0.198], cou: [-0.059, 0.155, 0.335], dos: [0.222, -0.036, 0.335, 0.184]},
  leiwchen2: {yeux: [0.092, 0.156, 0.162], cou: [-0.042, 0.151, 0.286], dos: [0.24, 0.056, 0.286, 0.336]},
  leiwchen3: {yeux: [0.064, 0.159, 0.141], cou: [-0.059, 0.201, 0.369], dos: [0.279, 0.071, 0.369, 0.391]},
  leiwchen4: {yeux: [0.063, 0.159, 0.14], cou: [-0.056, 0.196, 0.408], dos: [0.285, 0.059, 0.408, 0.379]},
  cavalin1: {yeux: [0.096, 0.142, 0.187], cou: [-0.021, 0.121, 0.252], dos: [0.175, 0.022, 0.252, 0.242]},
  cavalin2: {yeux: [0.063, 0.116, 0.167], cou: [-0.016, 0.151, 0.238], dos: [0.209, 0.096, 0.238, 0.376]},
  cavalin3: {yeux: [0.049, 0.118, 0.142], cou: [-0.012, 0.144, 0.259], dos: [0.22, 0.124, 0.259, 0.424]},
  cavalin4: {yeux: [0.05, 0.118, 0.143], cou: [-0.014, 0.147, 0.305], dos: [0.224, 0.117, 0.305, 0.417]},
  poussik1: {yeux: [0.142, 0.166, 0.208], cou: [-0.028, 0.115, 0.218], dos: [0.181, 0.009, 0.218, 0.249]},
  poussik2: {yeux: [0.097, 0.124, 0.158], cou: [0.005, 0.149, 0.206], dos: [0.185, 0.06, 0.206, 0.3]},
  poussik3: {yeux: [0.088, 0.116, 0.14], cou: [-0.012, 0.18, 0.377], dos: [0.276, 0.055, 0.377, 0.295]},
  poussik4: {yeux: [0.088, 0.116, 0.14], cou: [-0.011, 0.179, 0.365], dos: [0.276, 0.056, 0.365, 0.296]},
  long1: {yeux: [0.145, 0.165, 0.194], cou: [-0.061, 0.158, 0.347], dos: [0.149, -0.029, 0.347, 0.191]},
  long2: {yeux: [0.131, 0.152, 0.175], cou: [-0.037, 0.143, 0.3], dos: [0.283, 0.064, 0.3, 0.284]},
  long3: {yeux: [0.139, 0.161, 0.187], cou: [-0.036, 0.159, 0.346], dos: [0.37, -0.029, 0.346, 0.191]},
  long4: {yeux: [0.15, 0.173, 0.202], cou: [-0.061, 0.204, 0.415], dos: [0.544, -0.032, 0.415, 0.188]}
};

/* ---------- couleurs et matières ---------- */
const C = {rouge: "#f0556b", rougeF: "#c93d55", blanc: "#fff6f4", or: "#ffcf3a", orF: "#ffae1c", orC: "#ffe27a", bleu: "#4c5bd6", bleuF: "#3642a8", ciel: "#4fb8f0", cielF: "#2f93d0", rose: "#ff6fb8", roseF: "#dd4a97", eau: "#2fb8cb", eauF: "#1f93a6", vert: "#4dbb68", vertF: "#2f8f4c", neige: "#ffffff"};
const teintes = {}, rvb = c => teintes[c] || (teintes[c] = new THREE.Color(c).toArray());
const etoffe = new THREE.MeshStandardMaterial({vertexColors: true, roughness: .58, metalness: 0});
const metal = new THREE.MeshStandardMaterial({vertexColors: true, roughness: .3, metalness: .12});
const verre = new THREE.MeshStandardMaterial({color: "#bfefff", roughness: .08, transparent: true, opacity: .17, depthWrite: false, side: THREE.DoubleSide});
for (const m of [etoffe, metal]){   // le même liseré de lumière que la peau des créatures
  m.onBeforeCompile = s => { s.fragmentShader = s.fragmentShader.replace("#include <opaque_fragment>", `float bord = 1. - clamp(dot(normalize(vViewPosition), normal), 0., 1.);
    outgoingLight += (diffuseColor.rgb * .55 + .1) * pow(bord, 3.) * (.55 + .45 * normal.y) + diffuseColor.rgb * .06;
    #include <opaque_fragment>`); };
  m.customProgramCacheKey = () => "accessoire";
}

/* ---------- la pâte : des surfaces en grille, toujours fermées, réunies en une seule géométrie ---------- */
const V = (x = 0, y = 0, z = 0) => new THREE.Vector3(x, y, z), PI = Math.PI, TAU = PI * 2, sin = Math.sin, cos = Math.cos;
const doux = (a, b, x) => { x = Math.min(1, Math.max(0, (x - a) / (b - a))); return x * x * (3 - 2 * x); }, mixe = (a, b, t) => a + (b - a) * t;
const pose = (p, rx = 0, ry = 0, rz = 0, e = 1) => new THREE.Matrix4().compose(p, new THREE.Quaternion().setFromEuler(new THREE.Euler(rx, ry, rz)), e.isVector3 ? e : V(e, e, e));
class Pate {
  constructor(){ this.p = []; this.n = []; this.c = []; this.s = []; this.i = []; this.groupes = []; }
  // des points et des faces [a, b, c, couleur] ; sens : "dehors" (volume fermé) ou un vecteur vers lequel regarder
  mailles(P, F, sens = null, souple = null){
    const cle = new Map(), id = P.map(p => { const k = `${Math.round(p.x * 2e4)},${Math.round(p.y * 2e4)},${Math.round(p.z * 2e4)}`; if (!cle.has(k)) cle.set(k, cle.size); return cle.get(k); });
    const N = Array.from({length: cle.size}, () => V()), a = V(), b = V(), n = V(), c0 = P.reduce((s, p) => s.add(p), V()).multiplyScalar(1 / P.length);
    let vol = 0; const vus = new Map();
    F = F.filter(f => id[f[0]] !== id[f[1]] && id[f[1]] !== id[f[2]] && id[f[0]] !== id[f[2]]);
    for (const f of F){ n.crossVectors(a.subVectors(P[f[1]], P[f[0]]), b.subVectors(P[f[2]], P[f[0]])); vol += sens ? n.dot(sens) : n.dot(a.subVectors(P[f[0]], c0)); for (let k = 0; k < 3; k++) N[id[f[k]]].add(n); }
    const sg = vol < 0 ? -1 : 1; N.forEach(q => q.normalize().multiplyScalar(sg));
    for (const f of F) for (const k of sg > 0 ? [0, 1, 2] : [0, 2, 1]){
      const v = f[k], ref = id[v] + f[3];
      if (!vus.has(ref)){ vus.set(ref, this.p.length / 3); this.p.push(P[v].x, P[v].y, P[v].z); this.n.push(...N[id[v]].toArray()); this.c.push(...rvb(f[3])); this.s.push(souple ? souple[v] : 0); }
      this.i.push(vus.get(ref));
    }
    return this;
  }
  // pos(u, v) -> Vector3 ; col : une couleur ou (iu, iv) -> couleur ; M : une matrice
  grille(nu, nv, pos, col, M = null, souple = null){
    const P = [], F = [], S = souple && [];
    for (let j = 0; j <= nv; j++) for (let i = 0; i <= nu; i++){ const p = pos(i / nu, j / nv); P.push(M ? p.applyMatrix4(M) : p); if (S) S.push(souple(i / nu, j / nv)); }
    for (let j = 0; j < nv; j++) for (let i = 0; i < nu; i++){ const a = j * (nu + 1) + i, c = typeof col === "string" ? col : col(i, j); F.push([a, a + 1, a + nu + 2, c], [a, a + nu + 2, a + nu + 1, c]); }
    return this.mailles(P, F, null, S);
  }
  boule(p, r, col, nu = 10, nv = 6, M = null){ const R = r.isVector3 ? r : V(r, r, r); return this.grille(nu, nv, (u, v) => V(p.x + R.x * sin(v * PI) * cos(u * TAU), p.y - R.y * cos(v * PI), p.z + R.z * sin(v * PI) * sin(u * TAU)), col, M); }
  // un tour : profil [[rayon, hauteur, couleur du morceau qui commence là]…]
  tour(prof, nu, M = null, ride = null){ return this.grille(nu, prof.length - 1, (u, v) => { const q = prof[Math.round(v * (prof.length - 1))], a = u * TAU, r = q[0] * (ride ? ride(a, q) : 1); return V(r * sin(a), q[1], r * cos(a)); }, (i, j) => prof[j][2], M); }
  // un tube le long de points ; r : rayon ou (t) -> rayon ; boucle : fermé sur lui-même
  tube(pts, r, col, nu = 6, boucle = false, M = null){
    const n = pts.length, T = pts.map((_, i) => V().subVectors(pts[boucle ? (i + 1) % n : Math.min(n - 1, i + 1)], pts[boucle ? (i + n - 1) % n : Math.max(0, i - 1)]).normalize());
    const A = [], g = Math.abs(T[0].y) > .8 ? V(1, 0, 0) : V(0, 1, 0); T.forEach((t, i) => A.push((i ? A[i - 1].clone() : g).addScaledVector(t, -(i ? A[i - 1] : g).dot(t)).normalize()));
    const nv = boucle ? n : n + 1;
    return this.grille(nu, nv, (u, v) => { let k = Math.round(v * nv), f = 1; if (boucle) k %= n; else { if (k === 0 || k === nv) f = 0; k = Math.min(n - 1, Math.max(0, k - 1)); }
      const a = u * TAU, R = (typeof r === "function" ? r(k / (n - 1)) : r) * f, b = V().crossVectors(T[k], A[k]); return pts[k].clone().addScaledVector(A[k], R * cos(a)).addScaledVector(b, R * sin(a)); }, col, M);
  }
  // un ruban : points {p, l (demi-largeur, vecteur), n (demi-épaisseur, vecteur)} ; col(iv, it) : le long du ruban, et la bande dans sa largeur
  ruban(q, col, bandes = 3, boucle = false, souple = null){
    const n = q.length, nu = bandes * 2 + 2, nv = boucle ? n : n + 1;
    return this.grille(nu, nv, (u, v) => { let k = Math.round(v * nv), f = 1; if (boucle) k %= n; else { if (k === 0 || k === nv) f = 0; k = Math.min(n - 1, Math.max(0, k - 1)); }
      const i = Math.round(u * nu) % nu, dessus = i <= bandes, t = dessus ? i / bandes * 2 - 1 : 1 - (i - bandes - 1) / bandes * 2, m = (dessus ? 1 : -1) * (1 - .62 * t * t) * f, w = t * (f ? 1 : .97); return q[k].p.clone().addScaledVector(q[k].l, w).addScaledVector(q[k].n, m); },
      (i, j) => typeof col === "string" ? col : col(Math.min(n - 1, Math.max(0, j - (boucle ? 0 : 1))), i < bandes ? i : i === bandes ? bandes - 1 : i === nu - 1 ? 0 : bandes - 1 - (i - bandes - 1)), null, souple);
  }
  // un motif plat cousu sur une surface pos(u, v) : contour en mesures vraies, centré en (u0, v0) ; il épouse la surface
  motif(pos, u0, v0, pts, ep, col, M = null, souple = null, tours = 1){
    const h = 1e-3, o = pos(u0, v0), du = pos(u0 + h, v0).sub(o), dv = pos(u0, v0 + h).sub(o), lu = du.length() / h, lv = dv.length() / h, n = V().crossVectors(du, dv).normalize(), P = [], F = [], S = [], L = pts.length;
    const centre = this.centre || V(0, o.y, 0); if (n.dot(V().subVectors(o, centre)) < 0) n.negate();
    const met = (a, b, k) => { const u = u0 + a / lu, v = v0 + b / lv, q = pos(u, v).addScaledVector(n, k); P.push(M ? q.applyMatrix4(M) : q); S.push(souple ? souple(u, v) : 0); };
    met(0, 0, ep * 1.8); for (let t = 1; t <= tours; t++) for (const [a, b] of pts) met(a * t / tours, b * t / tours, ep * mixe(1.7, 1, t / tours)); for (const [a, b] of pts) met(a * 1.04, b * 1.04, -ep * .8);
    for (let i = 0; i < L; i++){ const j = (i + 1) % L; F.push([0, 1 + i, 1 + j, col]); for (let t = 0; t < tours; t++){ const a = 1 + t * L; F.push([a + i, a + L + i, a + L + j, col], [a + i, a + L + j, a + j, col]); } }
    return this.mailles(P, F, M ? n.clone().transformDirection(M) : n, S);
  }
  groupe(m){ this.groupes.push([this.i.length, m]); return this; }
  fin(){
    const g = new THREE.BufferGeometry(), at = (n, t, k) => g.setAttribute(n, new THREE.BufferAttribute(new Float32Array(t), k));
    at("position", this.p, 3); at("normal", this.n, 3); at("color", this.c, 3); g.setIndex(this.i);
    this.groupes.forEach(([d, m], i) => g.addGroup(d, (this.groupes[i + 1] ? this.groupes[i + 1][0] : this.i.length) - d, m));
    g.computeBoundingSphere(); g.boundingSphere.radius *= 1.3; return g;
  }
}
const etoile = (r, creux = .5, rot = 0) => Array.from({length: 10}, (_, i) => { const a = rot + i * PI / 5, q = i % 2 ? r * creux : r; return [q * sin(a), q * cos(a)]; });
const rond = (r, n = 10) => Array.from({length: n}, (_, i) => [r * sin(i / n * TAU), r * cos(i / n * TAU)]);

/* ---------- les accessoires de la tête : largeur de la tête = 1, posés à y = 0 ---------- */
const TETE = {
  // le chapeau de magicien : bord souple, ruban jaune, pointe recourbée, étoiles et lune
  chapeau(m){
    m.tour([[.36, .03, C.bleuF], [.5, .0, C.bleuF], [.63, .02, C.bleuF], [.665, .045, C.bleu], [.64, .075, C.bleu], [.52, .062, C.bleu], [.4, .085, C.bleu]], 28);
    const axe = v => { const k = Math.max(0, v - .55) / .45; return V(.02 * v + .3 * k * k, .06 + .98 * v - .14 * k * k * k, -.05 * v); };
    const cone = (u, v) => { const a = u * TAU, c = axe(v), r = mixe(.43, .045, Math.pow(v, .82)), k = Math.max(0, v - .55) / .45 * 1.0; return V(c.x + r * sin(a) * cos(k), c.y - r * sin(a) * sin(k), c.z + r * cos(a)); };
    m.grille(20, 11, cone, C.bleu);
    m.grille(24, 5, (u, v) => { const a = u * TAU, r = [.4, .458, .462, .447, .4, .4][Math.round(v * 5)]; return V(r * sin(a), .055 + [0, 0, .05, .13, .14, .14][Math.round(v * 5)], r * cos(a)); }, (i, j) => j < 2 ? C.orF : C.or);
    m.boule(axe(1).add(V(.045, -.03, 0)), .088, C.or, 12, 8);
    for (const [u, v, r, c] of [[.02, .33, .1, C.or], [.12, .5, .062, C.or], [.86, .53, .055, C.orC], [.13, .24, .05, C.orC], [.45, .36, .09, C.or], [.58, .28, .055, C.orC], [.32, .3, .075, C.or], [.52, .56, .055, C.or], [.72, .4, .06, C.or]]) m.motif(cone, u, v, etoile(r, .48, u * 9), .009, c);
    const lune = []; for (let i = 0; i <= 8; i++){ const a = -.35 + i / 8 * (PI + .7); lune.push([-.09 * sin(a), .09 * cos(a)]); } for (let i = 7; i > 0; i--){ const a = -.1 + i / 8 * (PI + .2); lune.push([-.052 * sin(a) + .028, .075 * cos(a)]); }
    m.motif(cone, .9, .27, lune.map(([a, b]) => [a - 0, b]), .008, C.orC);
  },
  // la couronne de fleurs : une tige, des feuilles, des fleurs rondes
  couronne(m){
    const R = .47, anneau = a => V(R * sin(a), .05 + .014 * sin(a * 5), R * cos(a));
    m.tube(Array.from({length: 30}, (_, i) => anneau(i / 30 * TAU)), .034, C.vertF, 6, true);
    const fleur = (a, r, col, coeur, dy = 0, dr = 0) => {
      const p = anneau(a).add(V(sin(a) * (.04 + dr), .035 + dy, cos(a) * (.04 + dr))), M = new THREE.Matrix4().makeBasis(V(cos(a), 0, -sin(a)), V(-.42 * sin(a), .907, -.42 * cos(a)), V(.907 * sin(a), .42, .907 * cos(a))).setPosition(p);
      for (let i = 0; i < 5; i++){ const b = i / 5 * TAU + .3; m.boule(V(sin(b) * r * .58, cos(b) * r * .58, 0), V(r * .5, r * .5, r * .26), col, 6, 3, M); }
      m.boule(V(0, 0, r * .16), V(r * .34, r * .34, r * .22), coeur, 8, 4, M);
    };
    const T = [[C.rose, C.or, .165], [C.ciel, C.or, .14], [C.rouge, C.orF, .15], [C.or, C.orF, .14], [C.rose, C.or, .15], [C.ciel, C.or, .135], [C.rouge, C.orF, .15], [C.or, C.orF, .14]];
    T.forEach(([c, k, r], i) => fleur(i / 8 * TAU, r, c, k));
    for (let i = 0; i < 8; i++){ const a = (i + .5) / 8 * TAU, p = anneau(a), s = i % 2 ? 1 : -1; m.boule(V(), V(.045, .1, .02), i % 2 ? C.vert : C.vertF, 6, 4, pose(p.add(V(sin(a) * .045, -.02 * s, cos(a) * .045)), .3, a, s * 2.1)); }
  },
  // la couronne d'or : huit pointes, une boule sur chacune, pierres et velours
  couronne_or(m){
    const n = 8, NU = 48, ouvre = y => .43 + .16 * y;
    const haut = u => { const f = Math.abs(((u * n + .5) % 1) - .5) * 2; return .17 + .31 * Math.pow(1 - f, .95) * (Math.round(u * n) % 2 ? .82 : 1); };
    m.grille(NU, 7, (u, v) => { const j = Math.round(v * 7), a = u * TAU, y = [.13, .13, .6, 1, 1, .6, .13, .13][j], h = y === .13 ? .12 : mixe(.12, haut(u), y === 1 ? 1 : .5), r = ouvre(h) + [0, 0, .004, -.004, -.026, -.034, -.034, 0][j]; return V(r * sin(a), h, r * cos(a)); }, (i, j) => j >= 4 ? C.orF : C.or);
    m.tour([[.4, 0, C.orF], [.44, -.005, C.orF], [.458, .012, C.orF], [.462, .12, C.orC], [.448, .14, C.or], [.4, .13, C.orF], [.4, 0, C.orF]], 24);
    for (let i = 0; i < n; i++){ const a = i / n * TAU, h = haut(i / n), r = ouvre(h) - .012; m.boule(V(r * sin(a), h + .035, r * cos(a)), i % 2 ? .05 : .06, i % 2 ? C.neige : C.or, 8, 5); }
    ["#ff4d63", "#2fae62", "#ffffff", "#4c5bd6", "#ff4d63", "#2fae62", "#ffffff", "#4c5bd6"].forEach((c, i) => { const a = i / 8 * TAU; m.boule(V(), i % 2 ? V(.04, .036, .022) : V(.052, .042, .026), c === "#ffffff" ? "#ffe9a8" : c, 7, 4, pose(V(.462 * sin(a), .066, .462 * cos(a)), 0, a, 0)); });
    m.grille(18, 5, (u, v) => { const a = u * TAU, t = v * PI / 2; return V(.405 * cos(t) * sin(a), .09 + .23 * sin(t), .405 * cos(t) * cos(a)); }, C.rougeF);
  },
  // le nœud rose à pois : deux coques, un cœur, deux pans
  noeud(m){
    for (const s of [-1, 1]){
      const M = pose(V(s * .04, .16, 0), 0, 0, s * .3), g = s < 0 ? .92 : 1.05;
      const coque = (u, v) => { const a = u * TAU, t = v, l = Math.pow(sin(Math.min(1, .1 + t * .9) * PI * .62 + (t > .8 ? (t - .8) * .4 : 0)), .9), f = t > .72 ? Math.sqrt(Math.max(0, 1 - Math.pow((t - .72) / .28, 2))) : 1; return V(s * g * (.02 + .42 * t), g * .215 * l * f * sin(a) + .02 * t, g * .115 * Math.pow(l, .7) * f * cos(a)); };
      m.grille(14, 10, coque, (i, j) => C.rose, M); m.centre = V(s * .2, 0, 0);
      for (const [u, v, r] of [[.05, .42, .036], [.11, .72, .034], [.93, .74, .034], [.45, .42, .036], [.39, .72, .034], [.57, .74, .034]]) m.motif(coque, u, v, rond(r, 9), .006, C.neige, M);
      const pan = []; for (let i = 0; i <= 5; i++){ const t = i / 5; pan.push({p: V(s * (.03 + .16 * t), .1 - .25 * t, .05 + .03 * sin(t * PI)), l: V(.05 + .03 * t, .02 * s, 0), n: V(0, 0, .016)}); }
      m.ruban(pan, C.roseF, 2);
    }
    m.centre = null; m.boule(V(0, .16, .015), V(.085, .1, .11), C.rose, 12, 8);
  },
  // le bonnet : côtes bleues, bande blanche, pompon
  bonnet(m){
    m.tour([[.4, .02, C.cielF], [.47, .0, C.cielF], [.515, .03, C.ciel], [.525, .1, C.ciel], [.515, .185, C.ciel], [.47, .215, C.ciel], [.42, .2, C.ciel]], 48, null, (a, q) => q[0] > .46 ? 1 + .018 * cos(a * 24) : 1);
    const pr = []; for (let i = 0; i <= 10; i++){ const t = i / 10 * PI / 2; pr.push([.475 * Math.pow(cos(t), .8), .16 + .53 * sin(t), i === 3 || i === 4 ? C.neige : C.rouge]); } m.tour(pr, 24);
    m.grille(14, 9, (u, v) => { const a = u * TAU, b = v * PI, r = .145 * (1 + .09 * cos(a * 5 + (Math.round(v * 9) % 2) * PI) * sin(b)); return V(r * sin(b) * sin(a), .765 - r * cos(b), r * sin(b) * cos(a)); }, C.neige);
  }
};

/* ---------- la peau d'un modèle, mesurée une fois ---------- */
const mesures = {};
function peauDe(creature){ let m = null, y = null, l = null; creature.objet.traverse(o => { if (o.isSkinnedMesh && !o.userData.accessoire && o.name !== "poil"){ if (!m) m = o; else l = o; } if (o.isMesh && !y && o.geometry.attributes.oeilUv && !o.isSkinnedMesh && o.material.userData.u) y = o; }); return {m, y, l}; }
function mesurer(creature, cle){
  if (mesures[cle]) return mesures[cle];
  const {m, y, l} = peauDe(creature), noms = m.skeleton.bones.map(b => b.name), os = {}, S = [];
  m.skeleton.boneInverses.forEach((b, i) => { os[noms[i]] = V(-b.elements[12], -b.elements[13], -b.elements[14]); });
  for (const x of [m, l]) if (x) for (let i = 0, g = x.geometry.attributes, e = x.bindMatrix.elements[0]; i < g.position.count; i++){
    const w = {}; let k = 0, q = ""; for (let j = 0; j < 4; j++){ const p = g.skinWeight.getComponent(i, j), n = noms[g.skinIndex.getComponent(i, j)]; w[n] = (w[n] || 0) + p; if (p > k){ k = p; q = n; } }
    S.push({x: g.position.getX(i) * e, y: g.position.getY(i) * e, z: g.position.getZ(i) * e, q, w});
  }
  const E = y.scale.x, yeux = [], P = y.geometry.attributes.position, N = y.geometry.attributes.normal; for (let i = 0; i < P.count; i++) if (P.getX(i) > 0) yeux.push([V(P.getX(i) * E, P.getY(i) * E, P.getZ(i) * E), V(N.getX(i), N.getY(i), N.getZ(i))]);
  const est = r => S.filter(s => r.test(s.q)), M = {os, noms, yeux, cou: est(/^(torse|cou|tete)$/), corps: est(/^(torse|cou|av[GD]|ar[GD])$/), criniere: est(/^(torse|cou|av[GD]|ar[GD]|meche\d)$/), tete: est(/^(tete|cou)$/), poids: S.filter((s, i) => /^(torse|cou|tete)$/.test(s.q) && !(i % 2))};
  return mesures[cle] = M;
}
// jusqu'où va la peau depuis o dans la direction d (unitaire), dans un tube de rayon r ; sinon : la valeur par défaut
function portee(S, o, d, r, sinon){
  let m = -1e9; const r2 = r * r;
  for (const s of S){ const x = s.x - o.x, y = s.y - o.y, z = s.z - o.z, t = x * d.x + y * d.y + z * d.z; if (t > m && t > 0 && x * x + y * y + z * z - t * t < r2) m = t; }
  return m > -1e9 ? m : sinon;
}
const COULISSE = 40;
// le tour du cou : un anneau incliné, tendu sur la peau
function tourDeCou(M, cle){
  if (M.anneau) return M.anneau;
  const [dy, dz, a, max] = PLACES[cle].cou, c = M.os.cou.clone().add(V(0, dy, dz)), n = V(0, sin(a), -cos(a)), axe = V(0, cos(a), sin(a)), x = V(1, 0, 0), R = [];
  for (let i = 0; i < COULISSE; i++){ const t = i / COULISSE * TAU; R.push(portee(M.cou, c, n.clone().multiplyScalar(cos(t)).addScaledVector(x, sin(t)), .026, NaN)); }
  const tri = R.filter(r => r === r).sort((p, q) => p - q), med = tri[tri.length >> 1], borne = max || med * 1.3;
  let T = R.map((r, i) => Math.min(borne, ((r === r ? r : med) + (R[(COULISSE - i) % COULISSE] === R[(COULISSE - i) % COULISSE] ? R[(COULISSE - i) % COULISSE] : med)) / 2));
  const v = (t, i) => t[(i + COULISSE) % COULISSE]; for (let k = 0; k < 14; k++) T = T.map((r, i) => Math.max(r, (v(T, i - 1) + v(T, i + 1)) / 2 * 1.002 - .0002)); for (let k = 0; k < 4; k++) T = T.map((r, i) => (v(T, i - 1) + r * 2 + v(T, i + 1)) / 4 + .0006);
  const rayon = t => { const f = ((t / TAU % 1) + 1) % 1 * COULISSE, i = Math.floor(f); return mixe(v(T, i), v(T, i + 1), f - i); }, dir = t => n.clone().multiplyScalar(cos(t)).addScaledVector(x, sin(t));
  return M.anneau = {c, n, axe, a, rayon, dir, largeur: rayon(PI / 2) * 2, point: (t, ep = 0, h = 0) => c.clone().addScaledVector(dir(t), rayon(t) + ep).addScaledVector(axe, h)};
}
// une bande autour du cou : demi-hauteur h, épaisseur ep, couleurs de haut en bas
function bande(m, A, h, ep, couleurs, evase = 0){
  const q = []; for (let i = 0; i < COULISSE; i++){ const t = i / COULISSE * TAU, d = A.dir(t); q.push({p: A.point(t, ep * .9), l: A.axe.clone().multiplyScalar(h).addScaledVector(d, -h * evase), n: d.multiplyScalar(ep)}); }
  m.ruban(q, (j, i) => couleurs[i], couleurs.length, true);
}
// un pan d'étoffe qui tombe sur le poitrail, depuis p
function pan(M, p, biais, l, w, ep, nb = 9){
  const q = [], S = M.corps; let z = p.z, x = p.x, y = p.y;
  for (let i = 0; i < nb; i++){ const f = portee(S, V(x, y, 0), V(0, 0, 1), .03, -9) + ep * 1.6; if (i) z = Math.max(z - l / (nb - 1) * .4, f); q.push({p: V(x, y, z), w: w * mixe(.8, 1.08, i / (nb - 1))}); x += sin(biais) * l / (nb - 1); y -= cos(biais) * l / (nb - 1); }
  for (let k = 0; k < 2; k++) q.forEach((o, i) => { if (i && i < nb - 1) o.p.z = Math.max(o.p.z, (q[i - 1].p.z + q[i + 1].p.z) / 2); });
  q.forEach((o, i) => { const t = V().subVectors(q[Math.min(nb - 1, i + 1)].p, q[Math.max(0, i - 1)].p).normalize(), c = V(1, 0, 0).addScaledVector(t, -t.x).normalize(); o.t = t; o.l = c.clone().multiplyScalar(o.w); o.n = V().crossVectors(c, t).negate().normalize().multiplyScalar(ep); if (o.n.z < 0) o.n.negate(); });
  return q;
}
// le devant du cou : une base posée sur la poitrine à l'angle t
function devant(A, t, ep){ const p = A.point(t, ep), z = A.dir(t), y = A.axe.clone(), x = V().crossVectors(y, z).normalize(); return new THREE.Matrix4().makeBasis(x, y, z).setPosition(p); }

const COU = {
  echarpe(m, M, cle, A){
    const L = Math.min(A.largeur, .34), h = L * .125, ep = L * .055, court = /1$/.test(cle) ? .72 : 1, W = [C.rouge, C.blanc, C.rouge, C.blanc, C.rouge];
    bande(m, A, h, ep, W, .12);
    const t = PI - .42, B = devant(A, t, ep * 1.4), p = V().setFromMatrixPosition(B);
    for (const [b, l, dx, dz] of [[.12, .5 * court, .07, -.02], [-.14, .68 * court, -.03, .04]]){
      const q = pan(M, p.clone().add(V(dx * L, -h * .5, dz * L)), b, L * l, L * .105, L * .036 , 11);
      m.ruban(q, j => j === 4 || j === 8 ? C.blanc : C.rouge, 2);
      const f = q[q.length - 1]; for (let i = 0; i < 4; i++){ const a = f.p.clone().addScaledVector(f.l, (i - 1.5) / 1.9); m.tube([a, a.clone().addScaledVector(f.t, L * .05), a.clone().addScaledVector(f.t, L * .1)], L * .014, C.rougeF, 5); }
    }
    m.grille(14, 9, (u, v) => { const a = u * TAU, b = v * PI, k = (x, e) => Math.sign(x) * Math.pow(Math.abs(x), e); return V(L * .125 * k(sin(b), .6) * k(sin(a), .7), -L * .14 * k(cos(b), .7), L * .085 * k(sin(b), .6) * k(cos(a), .8)); }, C.rouge, B);
  },
  papillon(m, M, cle, A){
    const L = Math.min(A.largeur, .34); bande(m, A, L * .042, L * .026, [C.eauF, C.eau, C.eauF]);
    const B = devant(A, PI, L * .07);
    for (const s of [-1, 1]){
      const aile = (u, v) => { const a = u * TAU, t = Math.min(1, v * 1.12), f = v > .88 ? 1 - Math.pow((v - .88) / .12, 2) : 1, k = (x, e) => Math.sign(x) * Math.pow(Math.abs(x), e), hh = mixe(.075, .185, Math.pow(t, .9)), rec = v > .88 ? .0 : 0; return V(s * L * (.03 + .37 * t - rec), L * hh * (.4 + .6 * f) * k(sin(a), .75), L * (.06 * (1 - .35 * t) * f * k(cos(a), .9) + .015 * cos(a) * f * cos(sin(a) * 6) - .05 * t * t)); };
      m.grille(16, 9, aile, C.eau, B); m.centre = V(s * L * .2, 0, -1);
      for (const [u, v, r] of [[.1, .45, .026], [.9, .62, .028], [.09, .78, .028]]) m.motif(aile, u, v, rond(L * r, 9), L * .006, C.neige, B);
    }
    m.centre = null;
    m.grille(14, 8, (u, v) => { const a = u * TAU, b = v * PI, k = (x, e) => Math.sign(x) * Math.pow(Math.abs(x), e); return V(L * .075 * k(sin(b), .5) * k(sin(a), .7), -L * .1 * k(cos(b), .8), L * .08 * k(sin(b), .5) * k(cos(a), .8)); }, C.eauF, B);
  },
  cape(m, M, cle, A){
    const [fin, ha, hb, serre] = PLACES[cle].dos, pel = PLACES[cle].pelerine, o = M.os.torse, z1 = o.z + fin, NU = 20, NV = 14, R = [], L = Math.min(A.largeur, .34), ep = L * .035;
    // une tranche v de la cape, à l'écart u (-1 à 1) : d'où elle part, et vers où. La grande cape va du cou à la croupe ; la pèlerine descend du cou sur les épaules
    let c, dir, ouv;
    if (pel){
      const [db, dc, dd, tour] = pel, chute = t => { t = Math.abs(t); return t < 1.4 ? mixe(db, dc, doux(.3, 1.4, t)) : mixe(dc, dd, doux(1.4, 2.1, t)); };
      ouv = () => tour; dir = t => A.dir(t); c = (v, t) => A.c.clone().addScaledVector(A.axe, -chute(t) * v);
    } else {
      // des tranches droites, du point de l'attache jusqu'à l'ourlet : elles ne se croisent jamais
      ouv = v => serre ? mixe(mixe(ha, serre, doux(0, .3, v)), hb, doux(.45, 1, v)) : mixe(ha, hb, v);
      c = (v, t) => V(0, mixe(A.c.y, o.y, doux(0, .7, v)), mixe(A.point(t).z, z1, v)); dir = t => V(sin(t), cos(t), 0);
    }
    const S = M[PLACES[cle].etoffe || "corps"], plafond = PLACES[cle].plafond, tend = PLACES[cle].tendu || 6;
    for (let j = 0; j <= NV; j++){ const l = [], v = j / NV; for (let i = 0; i <= NU; i++){ const t = (i / NU * 2 - 1) * ouv(v); l.push(portee(S, c(v, t), dir(t, v), .036, NaN)); } const ok = l.filter(r => r === r).sort((p, q) => p - q), med = ok[ok.length >> 1] || .12; R.push(l.map(r => Math.min(plafond || med * 1.9, r === r ? r : med))); }
    const lis = f => { const Q = R.map(r => r.slice()); for (let j = 0; j <= NV; j++) for (let i = 0; i <= NU; i++){ const g = (a, b) => Q[Math.min(NV, Math.max(0, a))][Math.min(NU, Math.max(0, b))]; R[j][i] = f(Q[j][i], (g(j - 1, i) + g(j + 1, i) + g(j, i - 1) + g(j, i + 1)) / 4, Q[j][NU - i]); } };
    lis((r, b, s) => Math.max(r, s)); for (let k = 0; k < tend; k++) lis((r, b) => Math.max(r, b)); for (let k = 0; k < 3; k++) lis((r, b) => (r + b) / 2 + .0015);
    const plis = pel ? 7 : 5;
    const surf = (u, v, e) => { const jj = Math.min(.9999, Math.max(0, v)) * NV, ii = Math.min(.9999, Math.max(0, u)) * NU, j = Math.floor(jj), i = Math.floor(ii), a = mixe(R[j][i], R[j][i + 1], ii - i), b = mixe(R[j + 1][i], R[j + 1][i + 1], ii - i), t = (u * 2 - 1) * ouv(v), r0 = mixe(a, b, jj - j);
      const r = r0 + .012 + e + v * (.01 + L * .045 * (1 + cos(u * PI * 2 * plis))) + (pel ? .03 * v * v : 0), w = v + .035 * Math.abs(sin(u * PI * plis)) * doux(.6, 1, v), q = c(w, t).addScaledVector(dir(t, v), r); return v < .12 ? q.lerp(A.point(t, ep * .6 + e), 1 - doux(0, .12, v)) : q; };
    let long = 0; for (let j = 0; j < NV; j++) long += surf(.5, j / NV, 0).distanceTo(surf(.5, (j + 1) / NV, 0));
    const vl = v => .97 * v, souple = (u, v) => doux(.15, 1, v), dehors = (u, v) => surf(u, vl(v), ep);
    m.grille(NU * 2 + 2, NV, (u, v) => { const k = Math.round(u * (NU * 2 + 2)), haut = k <= NU || k === NU * 2 + 2, uu = haut ? (k % (NU * 2 + 2)) / NU : 1 - (k - NU - 1) / NU, f = v > .999 ? .3 : 1; return surf(uu, vl(v), haut ? ep * f : 0); }, (i, j) => i < NU ? j >= NV - 1 || j < 1 ? C.or : C.rouge : i > NU && i < NU * 2 + 1 ? C.rougeF : C.or, null, (u, v) => souple(u, v));
    m.centre = pel ? A.c.clone().add(V(0, -.1, 0)) : c(.55, 0).add(V(0, -.2, 0));
    for (const u of pel ? [.16, .84] : [.5]) m.motif(dehors, u, pel ? .56 : .52, etoile(pel ? L * .13 : Math.min(L * .24, long * .25), .48, PI), ep * .5, C.or, null, souple, pel ? 2 : 3); m.centre = null;
    // l'attache : un col, et une médaille
    bande(m, A, L * .062, L * .035, [C.rougeF, C.rouge, C.rougeF]);
    const B = devant(A, PI, L * .07), K = B.clone().multiply(pose(V(), PI / 2, 0, 0));
    m.tour([[0, -.02 * L, C.orF], [.12 * L, -.02 * L, C.orF], [.135 * L, .01 * L, C.or], [.12 * L, .04 * L, C.orF], [.1 * L, .032 * L, C.or], [0, .036 * L, C.or]], 20, K);
    m.centre = V(0, -9, 0); m.motif((u, v) => V((u - .5), .034 * L, (v - .5)), .5, .5, etoile(.075 * L, .5, 0), .01 * L, C.orC, K); m.centre = null;
  }
};

// les lunettes : une étoile devant chaque œil, un pont au-dessus du museau, des branches jusqu'aux oreilles (repère de l'os tete)
function lunettes(m, M, cle){
  const T = M.os.tete, S = M.tete, reg = PLACES[cle].lunettes || {}, c = V(), n = V(); M.yeux.forEach(([p, q]) => { c.add(p); n.add(q); }); c.multiplyScalar(1 / M.yeux.length); n.y *= .5; n.normalize();
  const lacet = Math.min(1.1, Math.atan2(n.x, n.z)) * (reg.tourne || .8), pique = 0; n.set(sin(lacet), pique, cos(lacet)).normalize();
  let hy = 0, d = 0; for (const [p] of M.yeux){ hy = Math.max(hy, Math.abs(p.y - c.y)); d = Math.max(d, V().subVectors(p, c).dot(n)); }
  const r = hy * (reg.e || 1.62), tub = r * .13; c.addScaledVector(n, d + tub * (reg.recul || .6)); c.x = Math.max(c.x, r * .93 * cos(lacet) + tub * .5);
  const coins = etoile(r, .64), contour = []; coins.forEach(([a, b], i) => { const [a1, b1] = coins[(i + 1) % 10], [a0, b0] = coins[(i + 9) % 10], k = .16; contour.push([mixe(a, a0, k), mixe(b, b0, k)], [mixe(a, (a0 + a1) / 2, .09), mixe(b, (b0 + b1) / 2, .09)], [mixe(a, a1, k), mixe(b, b1, k)]); });
  const bases = [1, -1].map(s => new THREE.Matrix4().makeRotationY(s * lacet).setPosition(V(s * c.x, c.y, c.z).sub(T)));
  m.groupe(0);
  for (const B of bases) m.tube(contour.map(([a, b]) => V(a, b, 0)), tub, C.rose, 7, true, B);
  const pi = V(-r * .72, r * .28, 0).applyMatrix4(bases[0]), nez = portee(S, V(0, pi.y + T.y, T.z), V(0, 0, 1), .022, 0) + tub * 1.1, zp = Math.max(pi.z, nez), pont = [];
  for (let i = 0; i <= 8; i++){ const t = i / 8 * 2 - 1; pont.push(V(pi.x * t, pi.y + r * .1 * (1 - t * t), mixe(zp, pi.z, Math.pow(Math.abs(t), 2.2)))); } m.tube(pont, t => tub * (1.15 - .25 * Math.abs(t * 2 - 1)), C.roseF, 7);
  for (const s of [0, 1]){ const g = s ? -1 : 1, q = V(r * .86, r * .3, 0).applyMatrix4(bases[0]), fin = reg.branche || -.02, b = []; let x = q.x;
    for (let i = 0; i <= 7; i++){ const t = i / 7, z = mixe(q.z, fin, t), y = q.y + r * .12 * t; if (i) x = Math.max(x - .02, portee(S, V(0, y + T.y, z + T.z), V(1, 0, 0), .02, x) + tub * .5); b.push(V(g * x, y, z)); } for (let i = 1; i < 7; i++) b[i].x = g * Math.max(Math.abs(b[i].x), Math.abs(b[i - 1].x + b[i + 1].x) / 2); m.tube(b, tub * .72, C.roseF, 6); }
  m.groupe(1);
  for (const B of bases){ const P = [V(0, 0, tub * .5)], F = []; contour.forEach(([a, b]) => P.push(V(a, b, 0))); contour.forEach((_, i) => F.push([0, i + 1, (i + 1) % contour.length + 1, C.neige])); m.mailles(P.map(p => p.applyMatrix4(B)), F, V(0, 0, 1)); }
}

/* ---------- l'étoffe suit les os de la peau ---------- */
function coudre(g, M){
  const p = g.attributes.position, n = p.count, I = new Uint16Array(n * 4), W = new Float32Array(n * 4), memo = new Map(), s2 = 1 / (2 * .035 * .035);
  for (let i = 0; i < n; i++){
    const x = p.getX(i), y = p.getY(i), z = p.getZ(i), k = `${Math.round(x * 90)},${Math.round(y * 90)},${Math.round(z * 90)}`; let r = memo.get(k);
    if (!r){ const t = {}; let pres = 1e9; for (const s of M.poids) pres = Math.min(pres, (s.x - x) ** 2 + (s.y - y) ** 2 + (s.z - z) ** 2);
      for (const s of M.poids){ const d = (s.x - x) ** 2 + (s.y - y) ** 2 + (s.z - z) ** 2 - pres; if (d * s2 < 5){ const f = Math.exp(-d * s2); for (const o of ["torse", "cou", "tete"]) if (s.w[o]) t[o] = (t[o] || 0) + s.w[o] * f; } }
      const tot = (t.torse || 0) + (t.cou || 0) + (t.tete || 0) || 1; r = ["torse", "cou", "tete"].map(o => (t[o] || 0) / tot); memo.set(k, r); }
    ["torse", "cou", "tete"].forEach((o, j) => { I[i * 4 + j] = M.noms.indexOf(o); W[i * 4 + j] = r[j]; });
  }
  g.setAttribute("skinIndex", new THREE.BufferAttribute(I, 4)); g.setAttribute("skinWeight", new THREE.BufferAttribute(W, 4)); return g;
}
// la cape vit : elle ondule, se soulève quand le compagnon avance, gonfle quand il retombe
function matiereCape(){
  const m = etoffe.clone(), u = {uTemps: {value: 0}, uElan: {value: 0}, uVague: {value: 1}}; m.userData.u = u;
  m.onBeforeCompile = s => { etoffe.onBeforeCompile(s); Object.assign(s.uniforms, u);
    s.vertexShader = "attribute float souple; uniform float uTemps, uElan, uVague;\n" + s.vertexShader.replace("#include <begin_vertex>", `#include <begin_vertex>
      float onde = .5 + .5 * sin(uTemps * 3.4 - souple * 4.2 + position.x * 9.); transformed += vec3(0., .75, -.5) * souple * souple * (uVague * onde * .022 + uElan * (.8 + .2 * onde));`); };
  m.customProgramCacheKey = () => "accessoire-cape"; return m;
}
function animer(mesh){
  const u = mesh.material.userData.u, p = V(), av = V(), d = V(); let t0 = 0, v = 0, calme = calme3D(), temps = Math.random() * 9;
  mesh.onBeforeRender = () => {
    const t = performance.now() / 1000, dt = t - t0; if (dt < .004) return; t0 = t;
    const o = mesh.skeleton.bones[0]; p.setFromMatrixPosition(o.matrixWorld);
    if (dt > .3){ av.copy(p); calme = calme3D(); return; }
    d.subVectors(p, av).divideScalar(dt); av.copy(p); const vite = Math.hypot(d.x, d.z), but = calme ? 0 : Math.min(.09, vite * .035 + Math.max(0, -d.y) * .05 + Math.abs(d.y) * .02);
    v += (but - v) * (1 - Math.exp(-dt * (but > v ? 9 : 3.5))); temps += dt * (1 + Math.min(2.2, vite * 1.4 + Math.abs(d.y))); u.uTemps.value = temps; u.uElan.value = v; u.uVague.value = calme ? .3 : 1 + Math.min(1, v * 14);
  };
}

/* ---------- habiller ---------- */
const formes = {}, porte = new WeakMap(), DECALE = {noeud: {x: .14, y: -.1, z: .14, rz: -.18, rx: -.45}};
function formeTete(id){ if (!formes[id]){ const m = new Pate(); TETE[id](m); formes[id] = m.fin(); } return formes[id]; }
function formeMesure(id, creature, cle){
  const k = id + "|" + cle; if (formes[k]) return formes[k];
  const M = mesurer(creature, cle), m = new Pate();
  if (id === "lunettes"){ lunettes(m, M, cle); return formes[k] = m.fin(); }
  COU[id](m, M, cle, tourDeCou(M, cle)); const g = coudre(m.fin(), M); if (id === "cape") g.setAttribute("souple", new THREE.BufferAttribute(new Float32Array(m.s), 1)); return formes[k] = g;
}
export function habiller(creature, cle, id){
  const avant = creature && porte.get(creature); if (avant) avant();
  if (!creature || !id || !PLACES[cle] || !ACCESSOIRES3D.includes(id)) return () => {};
  let mesh;
  if (TETE[id]){
    const [y, z, l, inc] = PLACES[cle].tete, r = {x: 0, y: 0, z: 0, e: 1, rx: 0, rz: 0, ...DECALE[id], ...(PLACES[cle][id] || {})};
    mesh = new THREE.Mesh(formeTete(id), id === "couronne_or" ? metal : etoffe); mesh.position.set(r.x * l, y + r.y * l, z + r.z * l); mesh.rotation.set((inc || 0) + r.rx, 0, r.rz); mesh.scale.setScalar(l * r.e);
    creature.objet.getObjectByName("tete").add(mesh);
  } else if (id === "lunettes"){
    mesh = new THREE.Mesh(formeMesure(id, creature, cle), [etoffe, verre]); creature.objet.getObjectByName("tete").add(mesh);
  } else {
    const {m} = peauDe(creature); mesh = new THREE.SkinnedMesh(formeMesure(id, creature, cle), id === "cape" ? matiereCape() : etoffe);
    mesh.boundingSphere = m.boundingSphere.clone(); m.parent.add(mesh); mesh.bind(m.skeleton, new THREE.Matrix4()); if (id === "cape") animer(mesh);
  }
  mesh.name = "accessoire_" + id; mesh.userData.accessoire = id; mesh.castShadow = true; mesh.receiveShadow = id !== "lunettes";
  const enlever = () => { if (porte.get(creature) !== enlever) return; porte.delete(creature); mesh.removeFromParent(); if (id === "cape") mesh.material.dispose(); };
  porte.set(creature, enlever); return enlever;
}

/* ---------- les places, pour les dessins ---------- */
// p et devant : dans le repère local de l'os (les unités du modèle ; l'os porte déjà l'échelle de la créature)
export function ancres(cle){
  const P = PLACES[cle], m = MESURES[cle]; if (!P || !m) return null;
  return {tete: {os: "tete", p: [0, P.tete[0], P.tete[1]], largeur: P.tete[2]}, yeux: {os: "tete", p: [0, m.yeux[0], m.yeux[1]], ecart: m.yeux[2]},
    cou: {os: "cou", p: [0, P.cou[0], P.cou[1]], devant: [0, m.cou[0], m.cou[1]], largeur: m.cou[2]}, dos: {os: "torse", p: [0, m.dos[0], m.dos[1]], largeur: m.dos[2], longueur: m.dos[3]}};
}
// refait MESURES d'après un modèle (à recopier plus haut quand un modèle a changé)
export function mesuresDe(creature, cle){
  const M = mesurer(creature, cle), A = tourDeCou(M, cle), f = x => +x.toFixed(3), T = M.os.tete, c = V(); M.yeux.forEach(([p]) => c.add(p)); c.multiplyScalar(1 / M.yeux.length);
  const d = A.point(PI, .01).sub(M.os.cou), h = A.point(0, .01).sub(M.os.torse), z = PLACES[cle].dos[0];
  return {yeux: [f(c.y - T.y), f(c.z - T.z), f(c.x * 2)], cou: [f(d.y), f(d.z), f(A.largeur)], dos: [f(h.y), f(h.z), f(A.largeur), f(h.z - z)]};
}
