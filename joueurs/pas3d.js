// Des pattes qui se posent vraiment, pour tout animal à squelette d'un jeu en 3D (safari, dinosaures).
// Le pied choisit un point du sol, y reste tant que le corps avance ou tourne, puis se lève et va se poser plus loin ; la hanche et le genou plient ce qu'il faut pour l'atteindre.
//   import { creePas } from '../joueurs/pas3d.js';
//   const pas = creePas(THREE, corps, peau, { decale: (av, dr) => dr * .5 + av * .25, appui: .62 });     // au repos, avant toute animation
//   const baisse = pas.pose(dt, { ph, T, m, devant, sol });      // à chaque image, après l'animation et après avoir placé le corps ; rend de combien (mètres du modèle) baisser le tronc
// corps : l'objet qui porte le modèle, tourné vers +X, Y en haut. peau : son SkinnedMesh. Os attendus : haut_arG, bas_arG, (pied_arG), et _arD, _avG, _avD ; une patte sans os est ignorée.
// ph : le temps du pas (1 = un pas complet), T : la durée d'un pas complet en secondes, m : l'élan, de 0 (arrêt) à 1. devant(s) : la matrice du corps dans s secondes. sol(x, z) : la hauteur du sol (sinon, le sol du corps).
// ecarte : des pattes courtes, écartées sur les côtés (crocodiles, lézards) : la patte tourne d'un bloc autour de la hanche, sans plier le genou.
// roule(avant) : de combien le pied se replie en l'air (radians). Un pied posé garde aussi sa direction : il ne pivote pas quand le corps tourne au-dessus de lui.
// souple : de combien le pied bascule autour de sa pointe pour suivre la hanche (0 : il reste à plat ; 1 : il suit toute l'inclinaison de la patte, comme un sabot).
// ne : les pattes à laisser à l'animation (les bras d'un bipède). Contrôle : node outils-jeux/pieds3d.js
export function creePas(THREE, corps, peau, { decale, appui = .62, leve = .13, ne = null, ecarte = false, roule: repli = () => .35, souple = 0 } = {}) {
  const V3 = THREE.Vector3, Q4 = THREE.Quaternion, M4 = THREE.Matrix4, X = new V3(1, 0, 0), Z = new V3(0, 0, 1);
  corps.updateMatrixWorld(true); peau.skeleton.update();
  const inv = new M4().copy(corps.matrixWorld).invert(), qi = corps.getWorldQuaternion(new Q4()).invert(), os = {};
  for (const b of peau.skeleton.bones) os[b.name] = b;
  const ou = o => o.getWorldPosition(new V3()).applyMatrix4(inv), tour = o => o.getWorldQuaternion(new Q4()).premultiply(qi), ang = (x, y) => Math.atan2(y, x), tasse = a => Math.atan2(Math.sin(a), Math.cos(a)), doux = t => t * t * (3 - 2 * t);
  const g = peau.geometry, si = g.attributes.skinIndex, sw = g.attributes.skinWeight, sous = {}, p = new V3();
  for (let i = 0; i < si.count; i++) { let j = 0; for (let k = 1; k < 4; k++) if (sw.getComponent(i, k) > sw.getComponent(i, j)) j = k; const n = peau.skeleton.bones[si.getComponent(i, j)].name; if (!/^(bas|pied)_/.test(n)) continue; peau.getVertexPosition(i, p); p.applyMatrix4(peau.matrixWorld).applyMatrix4(inv); (sous[n] = sous[n] || []).push(p.clone()); }
  const L = [];
  for (const av of [0, 1]) for (const dr of [0, 1]) {
    const n = (av ? '_av' : '_ar') + (dr ? 'D' : 'G'), haut = os['haut' + n], bas = os['bas' + n], pied = os['pied' + n]; if (!haut || !bas || (ne && ne.test(n))) continue;
    const S = sous[(pied ? 'pied' : 'bas') + n] || sous['bas' + n]; if (!S) continue;
    const H = ou(haut), K = ou(bas), y0 = Math.min(...S.map(q => q.y)), dessous = S.filter(q => q.y < y0 + H.y * .05), sole = dessous.reduce((a, q) => a.add(q), new V3()).multiplyScalar(1 / dessous.length); sole.y = y0;
    const E = pied ? ou(pied) : sole, k = K.clone().sub(H), f = E.clone().sub(K), qh = tour(haut.parent), qb = tour(haut);
    L.push({ haut, bas, pied, sens: av ? 1 : -1, off: decale(av, dr), sole, chev: E.clone().sub(sole), dir: E.clone().sub(H).normalize(), portee: E.distanceTo(H), l1: Math.hypot(k.x, k.y), l2: Math.hypot(f.x, f.y), ak: ang(k.x, k.y), d0: tasse(ang(f.x, f.y) - ang(k.x, k.y)), z0: k.z + f.z, H: H.y,
      rh: haut.quaternion.clone(), rb: bas.quaternion.clone(), rp: pied && tour(pied), qh, qhi: qh.clone().invert(), qb, qbi: qb.clone().invert(), pose: null, de: new V3(), but: new V3(), vole: false, repli: repli(!!av), a0: Math.atan2(H.x - sole.x, H.y - sole.y), qp: new Q4(), qde: new Q4(), qbut: new Q4() });
  }
  const P = new V3(), E = new V3(), W = new V3(), A = new M4(), q = new Q4(), q2 = new Q4(), qP = new Q4(), qC = new Q4(), s = new V3(); let baisse = 0;
  const a_plat = (J, roule) => { q.copy(qP).multiply(J.haut.quaternion).multiply(J.bas.quaternion).invert(); q2.copy(J.qp).multiply(qP.setFromAxisAngle(Z, roule)).multiply(J.rp); J.pied.quaternion.copy(q).multiply(q2); };      // le pied, tourné comme il s'est posé
  return {
    pattes: L.length,
    pose(dt, { ph, T, m = 1, devant, sol = null }) {
      corps.updateWorldMatrix(true, false); corps.matrixWorld.decompose(W, qC, s); const ech = s.x; let manque = -1e9;
      for (const J of L) {
        const u = ((ph + J.off) % 1 + 1) % 1, ici = (M, v) => { v.copy(J.sole).applyMatrix4(M); if (sol) { const e = J.H * ech * .18; v.y = Math.max(v.y - e * 1.4, Math.min(v.y + e * 2, sol(v.x, v.z))); } return v; };      // ni dans un trou, ni au fond de l'eau
        ici(corps.matrixWorld, E); if (!J.pose || Math.hypot(J.pose.x - E.x, J.pose.z - E.z) > J.H * ech * 1.1) { J.pose = E.clone(); J.qp.copy(qC); J.vole = false; }
        let l = 0;
        if (u < appui) { if (J.vole) { J.pose.copy(J.but); J.qp.copy(J.qbut); } J.vole = false; P.copy(J.pose); }
        else {
          if (!J.vole) { J.vole = true; J.de.copy(J.pose); J.qde.copy(J.qp); } const w = (u - appui) / (1 - appui); ici(A.copy(devant((1 - u + appui / 2) * T)), J.but); A.decompose(s, J.qbut, s); J.qp.copy(J.qde).slerp(J.qbut, doux(w));
          l = Math.sin(w * Math.PI) * m; P.lerpVectors(J.de, J.but, doux(w)); J.pose.copy(P); P.y += l * leve * J.H * ech;
        }
        // l'os d'attache, puis la patte en deux morceaux : le triangle hanche, genou, bout
        J.haut.parent.updateWorldMatrix(true, false); J.haut.parent.matrixWorld.decompose(W, qP, s); W.copy(J.haut.position).applyMatrix4(J.haut.parent.matrixWorld);
        let roule = J.pied ? -l * J.repli : 0; if (J.pied && souple) { E.copy(W).sub(P).applyQuaternion(q.copy(J.qp).invert()); const a = Math.atan2(E.x, E.y) - J.a0; roule -= Math.max(-.5, Math.min(.7, a * souple * (a < 0 && souple < .6 ? .5 : 1))); } if (J.pied) P.add(E.copy(J.chev).applyAxisAngle(Z, roule).multiplyScalar(ech).applyQuaternion(J.qp));
        E.copy(P).sub(W).divideScalar(ech).applyQuaternion(q.copy(qP).invert()).applyQuaternion(J.qh);
        if (ecarte) { J.haut.scale.setScalar(Math.max(.75, Math.min(1.3, E.length() / J.portee))); J.haut.quaternion.copy(J.qhi).multiply(q.setFromUnitVectors(J.dir, E.normalize())).multiply(J.qh).multiply(J.rh); if (J.pied) { J.pied.scale.setScalar(1 / J.haut.scale.x); a_plat(J, roule); } continue; }
        const r = Math.max(1e-4, Math.sqrt(Math.max(0, E.y * E.y + E.z * E.z - J.z0 * J.z0))), y = -r, rx = tasse(ang(E.y, E.z) - ang(y, J.z0)), long = (J.l1 + J.l2) * .998, D = Math.hypot(E.x, y);
        if (u < appui) manque = Math.max(manque, r - Math.sqrt(Math.max(0, long * long - E.x * E.x)));
        const d = Math.min(long, Math.max(Math.abs(J.l1 - J.l2) + 1e-3, D)), pli = J.sens * Math.acos(Math.max(-1, Math.min(1, (d * d - J.l1 * J.l1 - J.l2 * J.l2) / (2 * J.l1 * J.l2)))), al = ang(E.x, y) - Math.atan2(J.l2 * Math.sin(pli), J.l1 + J.l2 * Math.cos(pli)) - J.ak;
        J.haut.scale.setScalar(Math.max(1, Math.min(1.06, D / long)));          // une patte un peu trop courte s'allonge à peine, plutôt que de traîner
        J.haut.quaternion.copy(J.qhi).multiply(q.setFromAxisAngle(X, rx)).multiply(q.setFromAxisAngle(Z, al)).multiply(J.qh).multiply(J.rh);
        J.bas.quaternion.copy(J.qbi).multiply(q.setFromAxisAngle(Z, pli - J.d0)).multiply(J.qb).multiply(J.rb);
        if (J.pied) a_plat(J, roule);
      }
      const vise = L.length && !ecarte ? Math.min(Math.max(0, baisse + manque + L[0].H * .012), L[0].H * .13) : 0; baisse += (vise - baisse) * Math.min(1, dt * (vise > baisse ? 22 : 5)); return baisse;
    }
  };
}
