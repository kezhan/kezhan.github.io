/* Académia en 3D : la nature. Arbres ronds et en fleurs, sapins, forêt du bord, hautes herbes, fleurs, trèfles, champignons,
   souche, pierres, rochers, roseaux. Chaque pièce tient en un seul maillage : le moteur peut la répéter (InstancedMesh).
   Table NATURE : nom → fonction qui remplit un Atelier (decor3d_outils.js). */
import {THREE, mergeGeometries} from "./commun3d.js";
import {V, PI, hasard3D, melange, surNuage, touffe, champignon} from "./decor3d_outils.js";
const VERT = {bas: "#178050", base: "#2DB872", haut: "#5FDD95"}, VIF = {bas: "#1C8449", base: "#33B663", haut: "#6ADB82"}, PIN = {bas: "#1A7A58", base: "#289E6A", haut: "#55CC8F"},
  FORET = {bas: "#12693F", base: "#259460", haut: "#46C07E"}, SOMBRE = {bas: "#0E523B", base: "#1D7F58", haut: "#38A878"},
  ROSE = {bas: "#D9609E", base: "#F99CC6", haut: "#FFD0E4"}, ROSEVIF = {bas: "#DE4F92", base: "#FF8ABD", haut: "#FFC2DC"};
// the crown of a round tree in balls [x, y, z, r] for a tree one unit wide
const COURONNE = [[-.02, .06, 0, .36], [-.3, -.07, .05, .24], [.3, -.06, .03, .245], [-.05, .28, -.03, .235], [.2, .17, .06, .25], [-.05, -.12, .25, .25], [.05, -.1, -.26, .24], [-.23, .14, .13, .22]];
const tronc = (A, r, h, c = "#B8714A", n = 7) => A.tour(0, 0, 0, [[r * 1.75, 0], [r * 1.12, r * .7], [r * .95, h * .5], [r * 1.1, h]], n, [melange(c, "#5a2f1c", .4), c, melange(c, "#5a2f1c", .25)]);
// directions where flowers and fruit show: mostly towards the camera (south, and above)
const vues = (n, g) => Array.from({length: n}, (_, i) => { const a = i * 2.41903 + g, y = -.3 + 1.15 * (((i + .5) * .295 + g * .13) % 1), s = Math.sqrt(Math.max(.1, 1 - y * y)); const z = Math.cos(a) * s * (Math.cos(a) < -.3 ? .4 : 1); return [Math.sin(a) * s, y * .92 + z * .39, z * .92 - y * .39]; });
function arbre(L, H, k, o = {}){
  return A => {
    const B = COURONNE.slice(0, o.boules || 8).map(([x, y, z, r]) => [x * L, H - L * .44 + y * L * .92, z * L * .92, r * L]);
    tronc(A, L * .085, H - L * .55, o.tronc, o.nt || 7);
    A.nuage(B, k, {n: o.n === undefined ? 1 : o.n, sy: .92});
    vues(o.fleurs || 0, o.g || 5).forEach((d, i) => { const s = surNuage(B, d, .92); A.fleurette(s.p, s.n, L * (o.tf || .062) * (i % 3 ? 1 : 1.2), "#FFFFFF", o.coeur || "#FFE9A8"); });
    vues(o.fruits || 0, o.g || 3).forEach(d => { const s = surNuage(B, d, .92), p = V(...s.p).addScaledVector(V(...s.n), .02).toArray();
      A.boule(...p, .105, o.fruit, {n: o.nf === undefined ? 1 : o.nf, haut: melange(o.fruit, "#ffffff", .25)}); A.tige([p[0], p[1] + .07, p[2]], [p[0] + .03, p[1] + .16, p[2]], .012, "#6B4226", {n: 3, ouvert: true}); });
  };
}
// a fir: skirts of branches with drooping points ; neige: white on top of each skirt
function sapin(L, H, etages, k, o = {}){
  return A => {
    const h0 = H * .13, n = o.n || 11, pas = (H - h0) / (etages + .55);
    A.tour(0, 0, 0, [[L * .075, 0], [L * .055, h0 + .15]], 6, "#A5633E");
    for (let e = 0; e < etages; e++) {
      const t = e / (etages - 1 || 1), R = L / 2 * (1 - t * .68), y0 = h0 + e * pas, top = Math.min(H, y0 + pas * (e === etages - 1 ? 1.55 : 1.75)), pos = [], nor = [], tri = [], col = [];
      const anneaux = o.neige ? [[.06, top - y0, "#FFFFFF"], [.72, (top - y0) * .2, "#F4FBFF"], [.72, (top - y0) * .2 - .004, k.haut], [1, 0, k.base]] : [[.04, top - y0, k.haut], [.55, (top - y0) * .36, k.base], [1, 0, melange(k.base, k.haut, .35)]];
      const m = 2 * n, tour = m + 1;
      anneaux.forEach(([f, h, c]) => { for (let i = 0; i <= m; i++) { const [x, y, z, a] = (() => { const aa = (i / m + e * .13) * 2 * PI, p = i % 2, r = R * f * (1 + (p ? -.13 : .04) * f); return [Math.sin(aa) * r, y0 + h + (p ? .055 : -.03) * f, Math.cos(aa) * r, aa]; })();
        pos.push(x, y, z); const nn = V(Math.sin(a), .75, Math.cos(a)).normalize(); nor.push(nn.x, nn.y, nn.z); col.push(c); } });
      const lie = (r0, r1) => { for (let i = 0; i < m; i++) { const a = r0 * tour + i, b = r1 * tour + i; tri.push(a, b, b + 1, a, b + 1, a + 1); } };
      if (o.neige) { lie(0, 1); lie(2, 3); } else { lie(0, 1); lie(1, 2); }
      // the dark underside
      const q = pos.length / 3, der = (anneaux.length - 1) * tour; pos.push(0, y0 + .12, 0); nor.push(0, -1, 0); col.push(k.bas);
      for (let i = 0; i <= m; i++) { pos.push(pos[(der + i) * 3], pos[(der + i) * 3 + 1], pos[(der + i) * 3 + 2]); nor.push(0, -1, 0); col.push(k.bas); }
      for (let i = 0; i < m; i += 1) tri.push(q, q + 2 + i, q + 1 + i);
      A.brut(pos, nor, tri, col);
    }
  };
}
const SV = {bas: "#125A40", base: "#1F9464", haut: "#3FC68C"}, SS = {bas: "#0E4636", base: "#1B7557", haut: "#30A47E"}, SN = {bas: "#0F5A50", base: "#20A088", haut: "#2FB89C"};
function buisson(k, fl, fr){
  return A => {
    const B = [[-.85, .3, 0, .42], [.88, .28, .02, .4], [-.3, .62, -.05, .55], [.35, .56, 0, .5], [0, .3, .2, .5]];
    A.nuage(B, k, {n: 1, sol: .02});
    vues(fl, 8).forEach(d => { const s = surNuage(B, [d[0] * 1.4, Math.abs(d[1]) * .8 + .05, Math.abs(d[2])]); A.fleurette(s.p, s.n, .1, "#FFFFFF", "#FFD54A"); });
    vues(fr, 4).forEach(d => { const s = surNuage(B, [d[0] * 1.4, Math.abs(d[1]) * .8 + .05, Math.abs(d[2])]); A.boule(...s.p, .075, "#E8405A", {n: 0, haut: "#FF8C96"}); });
  };
}
// the tall grass of each region: [foot, middle, tip of the short tuft], [same, the tall one], flower
const HERBES = {
  dojo: [["#2A8F7C", "#6FCDB0"], ["#1F6F6B", "#3DB28E"], "#FF9A4D"], albion: [["#3B9E50", "#86D08F"], ["#246E46", "#4DB061"], "#6EC0FF"], germania: [["#3B9E50", "#84CC85"], ["#246E40", "#48AC58"], "#FFFFFF"],
  duche: [["#3B9E50", "#86D08F"], ["#246E40", "#4DB061"], "#FF5C66"], jardin: [["#3E9E58", "#8BD296"], ["#266F46", "#50B364"], "#FF8CC8"], observatoire: [["#2F8F72", "#79C7A6"], ["#1F6560", "#3BA17B"], "#7CB2FF"]};
const herbe = (r, fond, v) => A => {
  const [bas, haut] = HERBES[r][fond ? 1 : 0], H = hasard3D(v * 31 + (fond ? 7 : 3)), n = fond ? 13 : 12, L = fond ? .5 : .6, h = fond ? .86 : .58;
  for (let i = 0; i < n; i++) {
    const t = i / (n - 1) * 2 - 1, x = t * L * .8 + (H() - .5) * .06, z = (H() - .5) * (fond ? .34 : .26), g = h * (1 - .42 * t * t) * (.78 + H() * .34);
    A.brin([x, 0, z], [t * L * .42 + (H() - .5) * .08, (H() - .3) * .2, (H() - .5) * 1.1], g, fond ? .19 : .22, bas, i % 3 ? haut : melange(haut, "#ffffff", .16));
  }
  if (fond && v === 1) { A.tige([-.1, 0, .14], [-.12, .74, .2], .018, "#3E9C4A", {n: 4, ouvert: true}); fleurRonde(A, [-.12, .76, .22], [0, .55, 1], .13, HERBES[r][2], "#FFE27A"); }
};
// a plump flower: five round petals and a heart
export function fleurRonde(A, p, n, r, c, coeur = "#FFE27A"){
  const N = V(...n).normalize(), X = V(0, 1, 0).cross(N).normalize(), Y = N.clone().cross(X), clair = melange(c, "#ffffff", .22);
  for (let i = 0; i < 5; i++) {
    const a = PI / 2 + i * 2 * PI / 5, D = X.clone().multiplyScalar(Math.cos(a)).addScaledVector(Y, Math.sin(a)), T = N.clone().cross(D), pos = [], nor = [], tri = [], col = [], o = V(...p).addScaledVector(D, r * .55);
    const pt = (q, m, k) => { pos.push(q.x, q.y, q.z); nor.push(m.x, m.y, m.z); col.push(k); };
    pt(o.clone().addScaledVector(N, r * .2), N, clair);
    for (let j = 0; j < 7; j++) { const b = j / 7 * 2 * PI, e = D.clone().multiplyScalar(Math.cos(b) * .52).addScaledVector(T, Math.sin(b) * .44); pt(o.clone().addScaledVector(e, r).addScaledVector(N, r * -.02), N.clone().addScaledVector(e, .9).normalize(), c); }
    for (let j = 0; j < 7; j++) tri.push(0, 1 + j, 1 + (j + 1) % 7);
    // the back, for whoever turns around it
    const q = pos.length / 3; for (let j = 0; j < 7; j++) { pos.push(...pos.slice(3 + j * 3, 6 + j * 3)); nor.push(-N.x, -N.y, -N.z); col.push(c); } for (let j = 1; j < 6; j++) tri.push(q, q + j + 1, q + j);
    A.brut(pos, nor, tri, col);
  }
  const m = V(...p).addScaledVector(N, r * .14); A.boule(m.x, m.y, m.z, r * .3, coeur, {n: 0});
}
const bouquet = (c, coeur = "#FFF0A0") => A => {
  [[-.24, .36, .04, .135], [0, .54, -.04, .155], [.24, .38, .05, .135]].forEach(([x, h, z, r]) => { A.tube([[x * .15, 0, z * .3], [x * .75, h * .5, z], [x, h, z]], .017, "#3FA34D", {n: 4, seg: 3}); fleurRonde(A, [x, h + .02, z + .02], [x * .8, .8, 1], r, c, coeur); });
  [[-1, .1], [1, .1], [-.45, .5], [.5, -.4]].forEach(([s, z]) => feuille(A, [0, .02, 0], [s * .3, .1, z * .3 + .05], .055, "#3E9E49", "#6CC65A"));
};
export function feuille(A, p, d, w, c, haut){   // a pointed leaf, both sides
  const P = V(...p), D = V(...d), t = V(-D.z, 0, D.x).normalize().multiplyScalar(w), m = P.clone().addScaledVector(D, .5).add(V(0, D.length() * .22, 0)), e = P.clone().add(D), pos = [], nor = [], col = [];
  [[P, c], [m.clone().add(t), c], [m.clone().sub(t), c], [m.clone().add(V(0, -w * .25, 0)), haut], [e, haut]].forEach(([q, k]) => { pos.push(q.x, q.y, q.z); nor.push(0, 1, 0); col.push(k); });
  const T = [[0, 1, 3], [0, 3, 2], [1, 4, 3], [3, 4, 2]].flatMap(l => [...l, l[0], l[2], l[1]]);
  A.brut(pos, nor, T, col);
}
const trefle = (A, x, z, r, n, g) => { const H = hasard3D(g), l = []; for (let i = 0; i < n; i++) { const a = i / n * 2 * PI + H(), d = r * (i % 2 ? .95 : .45); l.push([x + Math.cos(a) * d, .1 + (i % 2 ? 0 : .09), z + Math.sin(a) * d * .8, r * .42]); }
  l.forEach(([a, b, c, q]) => A.boule(a, b, c, [q, q * .8, q], "#3F9A3E", {n: 0, haut: "#8ADB66"})); };
const pompon = (A, x, y, z, r) => { A.tige([x, 0, z], [x, y, z], .016, "#3F9A3E", {n: 4, ouvert: true}); A.boule(x, y, z, r, "#F3D7EA", {n: 0, haut: "#FFFFFF"}); A.boule(x, y + r * .3, z + r * .2, r * .75, "#FBE6F3", {n: 0, haut: "#FFFFFF", r: [.5, .5, .2]}); };
const galet = (A, x, z, w, d, h, c) => A.tour(x, 0, z, [[.5, 0], [.5, h * .45], [.41, h * .85], [.2, h], [0, h]], 12, [c, melange(c, "#ffffff", .15), melange(c, "#ffffff", .4), melange(c, "#ffffff", .5)], {pli: .3, ex: w, ez: d});
// a boulder with broad facets: a leaning prism whose top is cut
export function roche(A, x, z, w, d, h, c, o = {}){
  const H = hasard3D(o.g || Math.round(Math.abs(x * 71 + z * 31 + h * 17)) + 3), n = o.n || 6, a0 = H() * 2, pt = [];
  const an = [[1, 0], [.96, .5], [.6, .9], [o.pic === undefined ? .28 : o.pic, 1]];
  an.forEach(([f, y], j) => { const l = []; for (let i = 0; i < n; i++) { const a = a0 + (i + (H() - .5) * .35) / n * 2 * PI, k = f * (.92 + H() * .16); l.push([x + Math.sin(a) * w / 2 * k + (o.dx || 0) * y, h * y * (j === 3 ? .95 + H() * .08 : .94 + H() * .12) , z + Math.cos(a) * d / 2 * k]); } pt.push(l); });
  const pos = [], tri = [], col = [], f = (a, b, c1, k) => { const q = pos.length / 3; [a, b, c1].forEach(p => { pos.push(...p); col.push(k); }); tri.push(q, q + 1, q + 2); };
  for (let j = 0; j < 3; j++) for (let i = 0; i < n; i++) { const b = (i + 1) % n, k = o.neige && j === 2 ? "#FFFFFF" : melange(c, "#ffffff", j * .1 + (i % 2) * .05); f(pt[j][i], pt[j][b], pt[j + 1][b], k); f(pt[j][i], pt[j + 1][b], pt[j + 1][i], k); }
  const m = pt[3].reduce((s, p) => [s[0] + p[0] / n, s[1] + p[1] / n, s[2] + p[2] / n], [0, 0, 0]); m[1] += h * .02;
  for (let i = 0; i < n; i++) f(pt[3][i], pt[3][(i + 1) % n], m, o.neige ? "#FFFFFF" : melange(c, "#ffffff", .4));
  A.brut(pos, null, tri, col);
}
const roseaux = (l, r) => A => {
  l.forEach(([x, z, h, dx, q]) => { A.tige([x, 0, z], [x + dx, h, z], .022, "#4A9E44", {n: 4, r2: .012, ouvert: true});
    if (q) { const k = h - q; A.tour(x + dx * .93, k, z, [[0, 0], [.055, .03], [.055, q * .75], [0, q * .85]], 7, ["#7A4A2A", "#99613A", "#B27848"]); } });
  const H = hasard3D(9); for (let i = 0; i < 9; i++) { const a = H() * 6.3; A.brin([Math.cos(a) * r * .7, 0, Math.sin(a) * r * .4], [Math.cos(a) * .22, Math.sin(a) * .1, H() - .5], .3 + H() * .32, .05, "#3E8E3E", "#86CC5C"); }
  A.tour(0, 0, 0, [[r * 1.25, .012], [0, .02]], 14, "#74B8C8", {ez: .5});
};
export const NATURE = {
  arbre_rond: arbre(2.5, 3, VERT), arbre_pommier: arbre(2.5, 2.95, VIF, {fruits: 13, fruit: "#EF4550"}), arbre_oranger: arbre(2.5, 2.95, PIN, {fruits: 15, fruit: "#FF9B2E", g: 6}),
  arbre_fleuri: arbre(2.5, 3, ROSE, {fleurs: 26}), grand_arbre: arbre(3.5, 3.7, VERT, {n: 2}), grand_cerisier: arbre(3.5, 3.7, ROSE, {n: 2, fleurs: 44, tf: .05}),
  sapin: sapin(2.1, 3.4, 5, SV), sapin_haut: sapin(2.1, 3.75, 6, SV), sapin_sombre: sapin(2.1, 3.4, 5, SS),
  foret_sapin: sapin(2.3, 4, 5, SV, {n: 8}), foret_sapin_sombre: sapin(2.3, 3.8, 5, {bas: "#0D4238", base: "#1B7462", haut: "#2FA288"}, {n: 8}),
  foret_sapin_neige: sapin(2.3, 4, 5, SN, {n: 8, neige: true}), foret_sapin_neige_sombre: sapin(2.3, 3.8, 5, {bas: "#0D4A42", base: "#1A7F70", haut: "#2A9E8A"}, {n: 8, neige: true}),
  foret_rond: arbre(2.6, 3.15, FORET, {nt: 6}), foret_rond_sombre: arbre(2.6, 3.15, SOMBRE, {nt: 6}),
  foret_cerisier: arbre(2.6, 3.15, ROSE, {boules: 6, fleurs: 6, nt: 6, tf: .07}), foret_cerisier_vif: arbre(2.6, 3.15, ROSEVIF, {boules: 6, fleurs: 6, nt: 6, tf: .07, coeur: "#FFD54A", g: 9}),
  foret_bas: arbre(2.45, 2.1, FORET, {nt: 6}), foret_bas_sombre: arbre(2.45, 2.1, SOMBRE, {nt: 6}), foret_buisson: buisson({bas: "#1A7848", base: "#2FA868", haut: "#5FD690"}, 6, 0), foret_buisson_sombre: buisson(FORET, 0, 6),
  fleurs_rouge: bouquet("#FF6464"), fleurs_jaune: bouquet("#FFD23F", "#FF9A3A"), fleurs_rose: bouquet("#FF86C2"), fleurs_violet: bouquet("#A585FF"), fleurs_bleu: bouquet("#6CBFFF"), fleurs_blanc: bouquet("#FFFFFF", "#FFC933"),
  trefles: A => { trefle(A, -.05, 0, .24, 9, 3); pompon(A, .24, .38, -.05, .085); },
  tapis_trefles: A => { trefle(A, -.45, -.02, .25, 8, 3); trefle(A, .02, .16, .25, 8, 5); trefle(A, .45, .02, .24, 8, 7); trefle(A, .05, -.2, .22, 7, 8); pompon(A, -.24, .27, -.12, .085); pompon(A, .32, .25, .16, .085); },
  paquerettes: A => [[-.22, .13, .05, .1], [.1, .1, .16, .1], [.22, .2, -.12, .085]].forEach(([x, h, z, r]) => { A.tige([x, 0, z], [x, h, z], .013, "#3E9E49", {n: 4, ouvert: true});
    A.dans({x, y: h, z, r: [.5, 0, 0]}, () => { A.geo(petales(r), "#FFFFFF", {}); A.boule(0, .025, 0, [r * .36, r * .24, r * .36], "#FFC933", {n: 0}); });
    [-1, 1].forEach(s => feuille(A, [x, .01, z], [s * .13, .05, .05], .035, "#3E9E49", "#6CC65A")); }),
  champignons: A => { champignon(A, .02, 0, -.03, 1.75, "#EE4B4B"); champignon(A, -.27, 0, .06, 1.1, "#FF6A5A"); champignon(A, .29, 0, .1, .85, "#EE4B4B"); touffe(A, -.42, .05, .1, 4, .22); },
  souche: A => { A.tour(-.05, 0, 0, [[.5, 0], [.42, .08], [.37, .22], [.38, .36], [.35, .4]], 13, ["#8E5432", "#A9683F", "#B97A4C", "#D9A56A"]); [[.35, "#E8BE86"], [.27, "#D6A466"], [.24, "#E8BE86"], [.15, "#D6A466"], [.115, "#E8BE86"], [.05, "#CB955A"]].forEach(([r, c], i) => A.tour(-.05, .4 + i * .004, 0, [[r, 0], [0, .001]], 13, c));
    [[.3, .35], [-.42, .25], [-.5, -.2]].forEach(([x, z]) => A.tige([x * .6 - .05, .1, z * .6], [x * 1.25 - .05, .0, z * 1.25], .1, "#9A5E38", {n: 5, r2: .02}));
    A.boule(-.32, .1, .3, [.16, .07, .1], "#5DAE4C", {n: 0, haut: "#86D068"}); A.boule(.2, .07, .36, [.14, .06, .08], "#5DAE4C", {n: 0, haut: "#86D068"}); champignon(A, .53, 0, .22, .95); },
  pierres_plates: A => { galet(A, -.36, .05, .68, .5, .1, "#BDB6CE"); galet(A, .2, -.2, .58, .42, .1, "#A9A2BE"); galet(A, .5, .16, .52, .36, .09, "#BDB6CE"); },
  rochers: A => { const c = "#8F87A6"; roche(A, -.05, -.5, 1.7, 1.35, 3.45, c, {n: 7, pic: .1, neige: true, g: 5}); roche(A, -1.25, -.7, 1.15, 1.1, 2.2, "#9A92B0", {g: 8}); roche(A, 1.2, -.65, 1.2, 1.1, 2.05, "#8F87A6", {g: 11}); roche(A, -1.35, .35, 1.15, 1.05, 1.25, "#A8A0BC", {g: 14}); roche(A, 1.35, .4, 1.15, 1.05, 1.3, "#9A92B0", {g: 17});
    roche(A, -.35, .75, .75, .65, .55, "#B2ABC4", {g: 20}); roche(A, .45, .8, .8, .65, .7, "#A8A0BC", {g: 23});
    [[-.8, .95, .3], [.05, .3, .32], [.9, 1.05, .3]].forEach(([x, z, r]) => A.boule(x, .06, z, [r, .13, r * .75], "#5DAE4C", {n: 1, haut: "#8AD36A"}));
    [[-1.7, 1.15], [.1, 1.25], [1.7, 1.2], [1.05, 1.3]].forEach(([x, z]) => touffe(A, x, z, .12, 5, .26)); [[-.05, 1.2, "#FFFFFF"], [.8, 1.28, "#C0A0FF"]].forEach(([x, z, k]) => { A.tige([x, 0, z], [x, .2, z], .013, "#3E9E49", {n: 4, ouvert: true}); fleurRonde(A, [x, .22, z], [0, .8, 1], .085, k); }); },
  roseaux: roseaux([[-.28, .02, .98, -.1, .34], [-.1, -.06, .8, -.03, 0], [.05, .04, .86, .0, .34], [.2, -.05, 1, .06, 0], [.27, .06, .72, .1, .32]], .38),
  roseaux_petits: roseaux([[-.1, 0, .85, -.06, .4], [.02, .06, .6, 0, 0], [.18, -.02, .8, .08, .4]], .36)
};
// a daisy's ten thin petals, lying flat

function petales(r){
  const l = []; for (let i = 0; i < 10; i++) { const a = i / 10 * 2 * PI, c = Math.cos(a), s = Math.sin(a), g = new THREE.BufferGeometry(), w = r * .2, P = (d, t, y) => [c * d - s * t, y, s * d + c * t];
    g.setAttribute("position", new THREE.Float32BufferAttribute([...P(0, 0, 0), ...P(r * .7, -w, .012), ...P(r, 0, .02), ...P(r * .7, w, .012)], 3)); g.setAttribute("normal", new THREE.Float32BufferAttribute([0, 1, 0, 0, 1, 0, 0, 1, 0, 0, 1, 0], 3)); g.setIndex([0, 2, 1, 0, 3, 2]); l.push(g); }
  return mergeGeometries(l);
}
Object.keys(HERBES).forEach(r => [0, 1, 2].forEach(v => { NATURE[`herbe_${r}_${v}`] = herbe(r, false, v); NATURE[`herbe_${r}_fond_${v}`] = herbe(r, true, v); }));
