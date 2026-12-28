// Le musée des dinosaures — le paysage vivant : une forêt humide d'autrefois, différente pour chaque époque, et le désert où l'on fouille aujourd'hui.
// Le sol et les deux creux d'eau viennent de modeles/decor (outils/decor.py) ; tout le reste pousse ici, avec ../joueurs/nature3d.js.
// Ce qui pousse quand (sources dans outils-jeux/sources.md, « Safari et dinosaures en 3D ») :
//   aux trois époques   fougères, prêles, cycas, conifères en cône
//   au Jurassique       en plus : araucarias, fougères arborescentes, ginkgos
//   au Crétacé          en plus : des plantes à fleurs, arbres et buissons à larges feuilles ; des palmiers
//   jamais d'herbe      les prairies arrivent bien après les grands dinosaures ; à la fin du Crétacé, les graminées existent à peine
// Quand des animaux d'époques différentes sont réunis pour être comparés, seules poussent les plantes communes aux trois époques.
// Tout est rangé en cercles (mètres du paysage) : la clairière (r < 9) et la piste où l'animal marche (13,6 à 19) n'ont que de la mousse et de petites fougères.
import { graine } from '../joueurs/nature3d.js';

const LAC = [8, -62, 36, 13, -.32], MARE = [30, 40, 8, 5, -.22];        // centre x, z, demi-axes, niveau
const TAU = Math.PI * 2, doux = t => { t = Math.max(0, Math.min(1, t)); return t * t * (3 - 2 * t); };

// l'heure : un matin humide, le soleil derrière les arbres
export const HEURES = {
  foret: { haut: '#5aa2cc', bas: '#a8c6ae', lueur: '#eae4ac', nuage: '#fafff4', ombre: '#a4bcb8', nuages: .52, relief: [[.17, '#6a9488'], [.085, '#467452']], soleil: [.72, .56, -.55], eau: '#2a5a50', reflet: '#34593a' },
  fouille: { haut: '#3f86cc', bas: '#f2dfbc', lueur: '#ffe0a0', nuage: '#ffffff', ombre: '#ccb8a8', nuages: .3, relief: [[.12, '#b88468'], [.055, '#c49468']], soleil: [.7, .62, -.3], eau: '#3a6a70', reflet: '#8a7050' }
};

export function creeForet(THREE, N, paysage, sol) {
  // ---- le relief, lu dans le maillage du sol : une grille de hauteurs
  const n = 200, D = 152, grille = new Float32Array(n * n).fill(0), ps = sol.geometry.attributes.position, ix = sol.geometry.index, T = ix ? ix.count : ps.count;
  const som = i => { const k = ix ? ix.getX(i) : i; return [(ps.getX(k) + D) / (2 * D) * (n - 1), ps.getY(k), (ps.getZ(k) + D) / (2 * D) * (n - 1)]; };
  for (let t = 0; t < T; t += 3) { const a = som(t), b = som(t + 1), c = som(t + 2), d = (b[2] - c[2]) * (a[0] - c[0]) + (c[0] - b[0]) * (a[2] - c[2]); if (Math.abs(d) < 1e-9) continue;
    for (let j = Math.max(0, Math.floor(Math.min(a[2], b[2], c[2]))); j <= Math.min(n - 1, Math.ceil(Math.max(a[2], b[2], c[2]))); j++) for (let i = Math.max(0, Math.floor(Math.min(a[0], b[0], c[0]))); i <= Math.min(n - 1, Math.ceil(Math.max(a[0], b[0], c[0]))); i++) {
      const u = ((b[2] - c[2]) * (i - c[0]) + (c[0] - b[0]) * (j - c[2])) / d, v = ((c[2] - a[2]) * (i - c[0]) + (a[0] - c[0]) * (j - c[2])) / d; if (u > -.02 && v > -.02 && u + v < 1.02) grille[j * n + i] = u * a[1] + v * b[1] + (1 - u - v) * c[1];
    } }
  const hauteur = (x, z) => { const u = Math.max(0, Math.min(n - 1.001, (x + D) / (2 * D) * (n - 1))), v = Math.max(0, Math.min(n - 1.001, (z + D) / (2 * D) * (n - 1))), i = Math.floor(u), j = Math.floor(v), f = u - i, g = v - j, q = (a, b) => grille[b * n + a]; return (q(i, j) * (1 - f) + q(i + 1, j) * f) * (1 - g) + (q(i, j + 1) * (1 - f) + q(i + 1, j + 1) * f) * g; };
  const mouille = (x, z, k = 1.25) => [LAC, MARE].some(e => Math.hypot((x - e[0]) / e[2], (z - e[1]) / e[3]) < k);

  // ---- le sol : mousse, terre et feuilles mortes ; ou le sable et l'argile du chantier de fouilles
  const g = sol.geometry, sorte = new Float32Array(ps.count * 3), vert = new Float32Array(ps.count * 3), sable = new Float32Array(ps.count * 3), k = new THREE.Color(), al0 = graine(3);
  const C = c => new THREE.Color(c), v1 = C('#77754a'), v2 = C('#566a3c'), t1 = C('#7d6043'), s1 = C('#d8b080'), s2 = C('#c48a60'), v = C('#6d7a4a');
  const onde = (x, z) => .5 + .25 * Math.sin(x * .21 + Math.sin(z * .13) * 2) + .25 * Math.sin(z * .27 + Math.sin(x * .17) * 1.7);
  for (let i = 0; i < ps.count; i++) { const x = ps.getX(i), z = ps.getZ(i), o = onde(x, z), bord = mouille(x, z, 1.35) ? .8 : 0, r = Math.hypot(x, z); k.copy(v1).lerp(v2, o).lerp(t1, Math.max(bord, doux((onde(z + 40, x) - .58) * 3.4) * .75)); if (r > 13 && r < 19.6) k.lerp(t1, .3); k.multiplyScalar(.94 + al0() * .1); vert.set([k.r, k.g, k.b], i * 3); k.copy(s1).lerp(s2, o).lerp(v, onde(z, x + 20) * .15); sable.set([k.r, k.g, k.b], i * 3); sorte.set([0, 0, .75], i * 3); }
  const aV = new THREE.BufferAttribute(vert, 3), aS = new THREE.BufferAttribute(sable, 3); g.setAttribute('color', aV); g.setAttribute('sorte', new THREE.BufferAttribute(sorte, 3));
  // Blender a pu tourner les faces vers le bas : on les remet toutes vers le ciel
  { const I = Array.from({ length: T }, (_, i) => ix ? ix.getX(i) : i); for (let t = 0; t < T; t += 3) { const [a, b, c] = [I[t], I[t + 1], I[t + 2]], ny = (ps.getZ(b) - ps.getZ(a)) * (ps.getX(c) - ps.getX(a)) - (ps.getX(b) - ps.getX(a)) * (ps.getZ(c) - ps.getZ(a)); if (ny < 0) { I[t + 1] = c; I[t + 2] = b; } } g.setIndex(I); }
  g.deleteAttribute('normal'); g.computeVertexNormals();        // les normales du fichier sont en nombres trop courts pour être refaites sur place

  // ---- l'eau
  const eaux = [LAC, MARE].map(e => { const c = new THREE.RingGeometry(.01, 1.32, 48, 9).rotateX(-Math.PI / 2).scale(e[2], 1, e[3]).translate(e[0], 0, e[1]), m = N.eau(c, (x, z) => e[4] - hauteur(x, z), { vague: .55 }); m.position.y = e[4]; paysage.add(m); return m; });

  // ---- les plantes : un groupe commun, un par époque
  const P = N.plantes, G = { commun: new THREE.Group(), jurassique: new THREE.Group(), cretace: new THREE.Group(), fouille: new THREE.Group() }; for (const q of Object.values(G)) paysage.add(q);
  const al = graine(29);
  /** n plantes entre les rayons r0 et r1, en quatre quartiers : ceux qui sont hors du regard ne sont pas dessinés. */
  const seme = (ou, geo, nb, [r0, r1], [e0, e1], teintes, { ombre = false, allege = false, allee = 3.6, piste = true, bouquets = 0, un = false } = {}) => {
    const Q = un ? [[]] : [[], [], [], []]; let essais = 0, reste = nb;
    while (reste > 0 && essais++ < nb * 30) {
      const a = al() * TAU, r = Math.sqrt(r0 * r0 + (r1 * r1 - r0 * r0) * al()), x = Math.cos(a) * r, z = Math.sin(a) * r;
      if ((piste && r > 13 && r < 19.6) || (r < 14 && Math.abs(z) < allee) || mouille(x, z)) continue; if (bouquets && onde(x * 2.3, z * 2.3) < bouquets) continue;
      const e = e0 + (e1 - e0) * al(); Q[un ? 0 : Math.floor(((a + Math.PI / 4) % TAU) / TAU * 4)].push({ x, y: hauteur(x, z) - .04 * e, z, e, r: al() * TAU, c: teintes[Math.floor(al() * teintes.length)] }); reste--;
    }
    for (const L of Q) if (L.length) G[ou].add(N.seme(geo, L, { ombre, allege, nom: ou }));
  };
  const V = ['#ffffff', '#e6ffd0', '#cfe8b8', '#f4ffd8'];
  // la clairière et son bord : mousses, petites fougères, prêles basses
  seme('commun', P.fougere({ g: 14, n: 5, long: .5, c: '#6a9c44' }), 620, [3.6, 34], [.55, 1.3], V, { allege: true, piste: false, allee: 2.9, bouquets: .3, un: true });
  seme('commun', P.fougere({ g: 4, n: 7, long: 1.05, c: '#5a9040' }), 210, [7, 66], [.75, 1.7], V, { ombre: true, allege: true });
  seme('commun', P.prele({ g: 9, n: 7, haut: 1.7 }), 60, [9, 64], [.5, 1.25], V, { allege: true, bouquets: .45 });
  seme('commun', P.cycas({ g: 6 }), 20, [20.5, 70], [.95, 1.7], V, { ombre: true });
  seme('commun', P.cycas({ g: 16, tronc: 1.5, n: 13, long: 1.9, c: '#547f40' }), 11, [24, 84], [.9, 1.5], V, { ombre: true });
  seme('commun', P.conifere({ g: 11, haut: 15, c: '#4a7a44' }), 46, [44, 128], [.8, 1.5], V);
  seme('jurassique', P.araucaria({ g: 10, haut: 18, c: '#3f7048' }), 22, [44, 122], [.8, 1.35], V);
  seme('jurassique', P.fougereArbre({ g: 8, haut: 3.4 }), 16, [21, 78], [.9, 1.5], V, { ombre: true });
  seme('jurassique', P.feuillu({ g: 23, haut: 9, r: 2.2, c: '#9aa844', cas: 2, boules: 5, n: 14, t: 1.5 }), 10, [42, 96], [.8, 1.25], ['#ffffff', '#fff4c0']);
  seme('cretace', P.feuillu({ g: 12, haut: 10, r: 3.1, c: '#b4d88e', cas: 7, boules: 6, n: 17, t: 2 }), 20, [40, 108], [.8, 1.3], ['#ffffff', '#eaf8d8']);
  seme('cretace', P.buisson({ g: 5, r: 1.15, c: '#b4d88e', cas: 7, n: 20, t: 1.05 }), 26, [20.5, 62], [.7, 1.4], ['#ffffff', '#e4f4d0'], { ombre: true });
  seme('cretace', P.palmier({ g: 7, haut: 6, penche: .5, long: 2.6, c: '#5f9440' }), 12, [30, 86], [.8, 1.25], V, { ombre: true });
  // le chantier de fouilles, aujourd'hui : là, l'herbe existe
  seme('fouille', P.herbe({ brins: 8, haut: .5, large: .03, ecart: .2, penche: .6, c: ['#a08c58', '#e4d29a'], g: 7 }), 260, [7, 60], [.6, 1.4], ['#ffffff', '#f4e6b8'], { allege: true, bouquets: .45, un: true });
  seme('fouille', P.buisson({ g: 5, r: .7, c: '#98a070', n: 18, t: .6 }), 34, [16, 80], [.6, 1.4], ['#ffffff', '#e8e0b8'], { ombre: true });

  // ---- l'air : des rais de lumière, du pollen, des insectes, une averse de temps en temps
  const rs = []; for (let i = 0; i < 13; i++) { const x = (i - 6) * 4.6 + (al() - .5) * 3, z = -8 - al() * 26; rs.push({ x, y: hauteur(x, z), z, l: .8 + al() * 1.7, h: 19 + al() * 8 }); }
  const rais = N.rais(rs, { force: .13 }), air = { pollen: N.air('pollen', { n: 110 }), insectes: N.air('insectes', { n: 26, base: .2 }), pluie: N.pluie(380) }; paysage.add(rais);
  for (const m of Object.values(air)) paysage.parent.add(m);
  const F = { rais, air, eaux, averse: 0, nom: '', hauteur };
  /** Change d'époque : 'trias', 'jurassique', 'cretace', 'mixte' (des animaux de plusieurs époques, réunis pour comparer) ou 'fouille' (aujourd'hui). */
  F.epoque = nom => {
    F.nom = nom; const f = nom === 'fouille'; G.commun.visible = !f; G.jurassique.visible = nom === 'jurassique'; G.cretace.visible = nom === 'cretace'; G.fouille.visible = f; eaux.forEach(e => { e.visible = !f; });
    g.setAttribute('color', f ? aS : aV); N.heure(f ? HEURES.fouille : HEURES.foret);
  };
  F.echelle = e => { for (const m of Object.values(air)) m.userData.echelle(e); };
  /** `oui` : on est dans le paysage. L'averse passe toutes les deux minutes, un quart de minute. */
  F.image = (t, oui) => { const f = F.nom === 'fouille'; F.averse = oui && !f ? doux((Math.sin(t * .055 - 1.4) - .86) / .1) : 0; rais.userData.force(oui && !f ? 1 - F.averse * .8 : 0); air.pollen.userData.force(oui && !f ? 1 - F.averse : 0); air.insectes.userData.force(oui && !f ? .7 * (1 - F.averse) : 0); air.pluie.userData.force(F.averse); };
  F.epoque('mixte'); return F;
}
