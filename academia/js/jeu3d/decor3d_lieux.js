/* Académia en 3D : les petits lieux du village et de la place, d'après assets/hd/{village,place,marchand,quartiers} : puits,
   lanternes, poteau, banc, potager, tonneaux, barque, canard, Arbre-Monde, fontaine, horloge, bacs, panneaux, étal du marchand,
   plan du village, sapin de Noël. Table LIEUX : nom → fonction qui remplit un Atelier (decor3d_outils.js). */
import {THREE} from "./commun3d.js";
import {V, PI, melange, hasard3D, surNuage, fanions, touffe, arche, rond, rect, etoile} from "./decor3d_outils.js";
import {fleurRonde, feuille} from "./decor3d_nature.js";
import {tonneau} from "./decor3d_maisons.js";
const BOIS = "#B4754A", FONCE = "#8A5636", PIERRE = "#BDB6CE";
export const LIEUX = {};

LIEUX.puits = A => {
  const n = 14, r = .78, ton = ["#C9C3D8", "#B7B0C9", "#D3CEE0", "#ADA6C0"];
  for (let i = 0; i < 4; i++) A.tour(0, i * .17, 0, [[r + .02, 0], [r + .02, .15], [r, .17]], n, (k, s) => s ? "#918AA8" : ton[(k * 3 + i * 2 + (k * i) % 3) % 4], {facettes: true, a0: i % 2 ? PI / n : 0});
  A.tour(0, .66, 0, [[r + .02, 0], [r + .08, .02], [r + .08, .1], [r + .04, .13], [r - .14, .13], [r - .17, .1], [r - .17, -.12]], n * 2, ["#A59EB8", "#C9C3D8", "#DDD8E8", "#DDD8E8", "#C9C3D8", "#8C85A2"]);
  A.surface((u, v) => { const a = u * 2 * PI; return [Math.sin(a) * .62 * (1 - v), .6, Math.cos(a) * .62 * (1 - v)]; }, 20, 2, (u, v) => v > .6 ? "#6FA6E4" : v ? "#3F78C4" : "#2D4F96");
  A.surface((u, v) => [-.3 + u * .3, .612, .2 + v * .05], 1, 1, "#BFE0FA");
  [-.68, .68].forEach(x => A.boite(x, .5, 0, .11, 1.72, .11, "#A9683F", {haut: "#C98A58"})); A.boite(0, 1.62, 0, 1.5, .1, .1, "#A9683F", {haut: "#C98A58"});
  A.tige([-.6, 1.67, .0], [.6, 1.67, 0], .085, "#C98A58", {n: 8}); [-.12, 0, .12].forEach(x => A.anneau(x, 1.67, 0, .09, .022, "#EAD2A0", {n: 4, seg: 8, r: [0, PI / 2, 0]}));
  A.tige([0, 1.6, .06], [0, 1.02, .06], .014, "#EAD2A0", {n: 4, ouvert: true});
  A.tour(0, .72, .06, [[0, 0], [.09, 0], [.1, .06], [.1, .09], [.115, .19], [.1, .19], [.09, .1], [0, .1]], 10, ["#A9683F", "#A9683F", "#5B5470", "#A9683F", "#C98A58", "#7A4A2B", "#5F9BDC"]); A.anneau(0, .91, .06, .1, .012, "#5B5470", {n: 4, seg: 8, arc: PI});
  A.tige([.72, 1.67, 0], [.9, 1.67, 0], .025, "#4C466B", {n: 5}); A.tige([.9, 1.69, 0], [.93, 1.42, 0], .025, "#4C466B", {n: 5}); A.tige([.91, 1.42, 0], [1.03, 1.42, 0], .032, "#4C466B", {n: 6});
  // a little gabled roof whose ridge runs from front to back
  [[.42, .05], [-.47, .05]].forEach(([z, e]) => A.forme([[-.74, 2.14], [.74, 2.14], [0, 2.55]], "#F1D3A6", {z, ep: e}));
  [-1, 1].forEach(s => { A.tuiles(s > 0 ? [.95, 2.04, .58] : [-.95, 2.04, -.58], s > 0 ? [.95, 2.04, -.58] : [-.95, 2.04, .58], [0, 2.62, s > 0 ? -.58 : .58], [0, 2.62, s > 0 ? .58 : -.58], 4, 5, s > 0 ? "#D94B40" : "#F0604F", {ep: .05});
    const P = [[0, 2.52], [s * .95, 1.95], [s * .96, 2.04], [0, 2.63]]; if (s < 0) P.reverse(); A.forme(P, s > 0 ? "#C23F38" : "#E5574A", {z: .5, ep: .09}); A.surface((u, v) => { const x = s * .94 * (s > 0 ? u : 1 - u); return [x, 2.58 - Math.abs(x) * .61, -.57 + v * 1.14]; }, 1, 1, "#C98A58"); });
  A.tige([0, 2.63, -.6], [0, 2.63, .61], .055, "#F47C6A", {n: 6});
  [[-.95, .55, "#FF6A6A"], [-.78, .78, "#FFFFFF"], [.93, .62, "#FFD23F"]].forEach(([x, z, c]) => { A.tige([x, 0, z], [x, .2, z], .014, "#3E9E49", {n: 4, ouvert: true}); fleurRonde(A, [x, .22, z], [0, .8, 1], .09, c, "#FFF0A0"); feuille(A, [x, .01, z], [.12, .05, .04], .035, "#3E9E49", "#6CC65A"); });
};

const lanterne = allumee => A => {
  const N = "#4C466B", N2 = "#6A6390";
  A.boite(-.02, 0, 0, .34, .19, .34, "#A9A2BE", {haut: "#C9C3D8"}); A.cyl(-.02, .19, 0, .05, .7, N, {n: 8, haut: N2, b: 0}); A.tour(-.02, .3, 0, [[.05, 0], [.1, .03], [.1, .08], [.05, .11]], 8, N2);
  A.tour(-.02, .84, 0, [[.05, 0], [.19, .03], [.2, .09], [.16, .11], [0, .11]], 10, [N, N, N2, N2]);
  A.tour(-.02, .95, 0, [[.12, 0], [.155, .27]], 6, allumee ? "#FFE27A" : "#A7A0C2", {facettes: true, mat: allumee ? "lueur" : "mat"});
  if (allumee) A.boule(-.02, 1.06, 0, .07, "#FFFBE0", {n: 0, mat: "lueur"});
  for (let i = 0; i < 6; i++) { const a = i * PI / 3; A.tige([-.02 + Math.sin(a) * .125, .95, Math.cos(a) * .125], [-.02 + Math.sin(a) * .16, 1.23, Math.cos(a) * .16], .014, N, {n: 4, ouvert: true}); }
  A.tour(-.02, 1.21, 0, [[0, -.01], [.27, 0], [.25, .05], [.13, .2], [.12, .23], [0, .24]], 6, [N, N, N2, N2, N2], {facettes: true, pli: .2}); A.boule(-.02, 1.47, 0, .04, N2, {n: 0});
  A.tour(.3, 0, .14, [[0, 0], [.09, 0], [.115, .16], [.135, .16], [.135, .21], [.11, .21], [.1, .17], [0, .17]], 10, ["#C96A40", "#DE7C4C", "#DE7C4C", "#EE9462", "#EE9462", "#7A4426", "#7A4426"]);
  [[-.07, .3, .02, "#FF6A7A"], [.07, .3, -.01, "#FF8CC8"], [0, .33, .07, "#FFD23F"], [.01, .34, -.07, "#FF6A7A"]].forEach(([x, y, z, c], i) => { A.boule(.3 + x, y - .06, .14 + z, .075, "#3FA653", {n: 0, haut: "#6CCB62"}); A.boule(.3 + x, y, .14 + z, .06, c, {n: 0, haut: melange(c, "#ffffff", .35)}); });
};
LIEUX.lanterne = lanterne(true); LIEUX.pl_lanterne_eteinte = lanterne(false);

LIEUX.poteau = A => {
  A.tige([0, 0, 0], [0, 2.05, 0], .062, "#B0703F", {n: 8, r2: .052}); A.tour(0, 2.03, 0, [[.09, 0], [.09, .04], [0, .2]], 8, "#8A4F2C");
  const fl = (y, s, c, ry, dessin) => A.dans({y, r: [0, ry, 0]}, () => { const P = [[-.12, -.14], [.62, -.14], [.8, 0], [.62, .14], [-.12, .14]].map(([x, z]) => [s * x, z]); if (s < 0) P.reverse(); A.forme(P, c, {z: .06, ep: .08, b: .015, cote: melange(c, "#000030", .22)});
    A.forme(P.map(([x, z]) => [x * .93 + s * .02, z * .25 + .085]), melange(c, "#ffffff", .28), {ep: 0, z: .143}); A.dans({x: s * .36, z: .145}, dessin); });
  fl(1.72, -1, "#FF8FC4", .1, () => fleurRonde(A, [0, 0, 0], [0, 0, 1], .085, "#FFFFFF", "#FFD23F"));
  fl(1.34, 1, "#3F84D8", -.06, () => { const m = "#FFFFFF"; A.boite(0, -.07, 0, .025, .14, .012, m, {b: 0}).boite(0, .03, 0, .08, .02, .012, m, {b: 0}).anneau(0, .085, .005, .02, .009, m, {n: 4, seg: 8}).anneau(0, -.01, .005, .065, .012, m, {n: 4, seg: 8, arc: PI, r: [0, 0, PI]}); });
  fl(.96, -1, "#83B46E", .16, () => A.forme([[-.13, -.06], [.13, -.06], [.06, .05], [.03, .01], [-.03, .08]], "#FFFFFF", {ep: .012}));
  touffe(A, 0, .02, .2, 9, .3);
};

LIEUX.banc = A => {
  const N = "#4C466B", b = "#B4704A", b2 = "#CE8E60";
  [-.78, .78].forEach(x => { A.boite(x, 0, .22, .09, .46, .09, N).boite(x, 0, -.26, .09, .5, .09, N); A.dans({x, y: .46, z: -.24, r: [-.14, 0, 0]}, () => A.boite(0, 0, 0, .08, .78, .07, N)); A.boite(x, .4, 0, .07, .06, .56, N); });
  [-.21, 0, .21].forEach(z => A.boite(0, .46, z, 2.05, .08, .185, b, {haut: b2})); [.09, .33, .57].forEach(y => A.dans({y: .46, z: -.24, r: [-.14, 0, 0]}, () => A.boite(0, y, .07, 2, .17, .07, b, {haut: b2})));
  // the ginger cat, asleep
  A.dans({x: .34, y: .54, z: .02}, () => { const c = "#F6A052", r = "#D97B34"; A.boule(.12, .12, 0, [.27, .15, .18], c, {n: 1, haut: "#FFBE7C"}); A.boule(-.17, .13, .07, [.13, .12, .12], c, {n: 1, haut: "#FFBE7C"});
    [-1, 1].forEach(s => { A.tige([-.17 + s * .07, .2, .06], [-.17 + s * .09, .31, .06], .045, c, {n: 4, r2: .002}); A.tube([[-.17 + s * .075, .145, .175], [-.17 + s * .05, .13, .187], [-.17 + s * .025, .145, .185]], .008, "#6B3A1C", {n: 3, seg: 4}); });
    A.boule(-.17, .1, .19, .018, "#F27A8A", {n: 0}); [0, .1, .2].forEach(x => A.tube([[x + .02, .08, .165], [x + .03, .2, .14], [x + .02, .27, .02]], .016, r, {n: 4, seg: 5})); A.tube([[.36, .08, -.02], [.4, .05, .14], [.22, .045, .22], [.02, .045, .21]], .04, c, {n: 6, seg: 9}); });
};

LIEUX.potager = A => {
  const W = 3.05, D = 2.0, t = "#8A5636";
  A.boite(0, 0, 0, W - .14, .1, D - .14, "#7E4B2F", {haut: "#94603E"});
  const cloture = (x, z, l, r) => A.dans({x, z, r: [0, r, 0]}, () => { const n = Math.round(l / .24); [.14, .32].forEach(y => A.boite(0, y, -.03, l, .05, .035, "#E6E3F0", {b: 0})); for (let i = 0; i < n; i++) A.forme([[-.06, 0], [.06, 0], [.06, .42], [0, .52], [-.06, .42]], "#FFFFFF", {x: (i - (n - 1) / 2) * l / n, ep: .045, z: -.01}); });
  cloture(0, -D / 2, W, 0); cloture(0, D / 2, W, 0); cloture(-W / 2, 0, D, -PI / 2); cloture(W / 2, 0, D, PI / 2);
  [-.58, 0, .58].forEach(z => A.tour(0, .06, z, [[1.36, 0], [1.3, .09], [1.1, .13], [0, .13]], 18, ["#A5704A", "#B98258", "#C08A60"], {ez: .19, pli: .1}));
  for (let i = 0; i < 6; i++) { const x = (i - 2.5) * .45; A.tour(x, .15, -.58, [[.05, 0], [.055, .05], [.03, .08]], 7, "#FF9340"); touffe(A, x, -.58, .13, 5, .46, "#2F8E3E", "#6CC65A", i); }
  for (let i = 0; i < 5; i++) { const x = (i - 2) * .58, g = i % 2 ? .1 : .15; A.boule(x, .2 + g * .5, 0, g, "#4DA84E", {n: 1, haut: "#A6E08A"}); for (let k = 0; k < 5; k++) { const a = k * PI * .4 + i; A.boule(x + Math.sin(a) * g * .75, .2 + g * .15, Math.cos(a) * g * .75, [g * .6, g * .45, g * .6], "#54B256", {n: 0, haut: "#9ADB7E"}); } }
  [-.92, .42].forEach(x => { for (let k = 0; k < 6; k++) { const a = k * PI / 3; A.boule(x + Math.sin(a) * .09, .31, .58 + Math.cos(a) * .09, [.09, .13, .09], k % 2 ? "#F58A2E" : "#FF9F43", {n: 0}); } A.tige([x, .4, .58], [x + .04, .52, .58], .025, "#3E9C4A", {n: 5}); feuille(A, [x, .42, .58], [.2, .02, .08], .07, "#3E9C4A", "#7CCB5E"); });
  A.boule(-.25, .27, .58, .11, "#4DA84E", {n: 1, haut: "#A6E08A"});
  A.dans({x: 1.02, y: .18, z: .56}, () => { const b = "#5AA7E8"; A.tour(0, 0, 0, [[0, 0], [.14, 0], [.12, .24], [.1, .24], [.09, .2], [0, .2]], 12, [b, b, "#9CD0F6", "#3A7FC0", "#3A7FC0"]); A.tige([.1, .08, 0], [.33, .28, 0], .03, b, {r2: .02}); A.tige([.31, .265, 0], [.37, .32, 0], .03, "#9CD0F6", {r2: .055, n: 8}); A.anneau(0, .24, 0, .12, .018, "#3A7FC0", {n: 5, seg: 9, arc: PI}); });
};

LIEUX.tonneaux = A => {
  A.dans({x: -.3, z: -.16, r: [0, .06, 0]}, () => { A.boite(0, 0, 0, .66, .72, .6, "#C98A55", {haut: "#DDA06C"}); [0, .62].forEach(y => A.boite(0, y, .3, .68, .1, .05, "#A9683F")); [-.3, .3].forEach(x => A.boite(x, .02, .3, .09, .7, .055, "#A9683F")); A.dans({y: .36, z: .315, r: [0, 0, .78]}, () => A.boite(0, -.36, 0, .08, .72, .03, "#B4754A", {b: 0})); });
  tonneau(A, -.22, .34, .23, .6); tonneau(A, .37, .3, .25, .66); tonneau(A, .42, -.16, .25, .66); A.dans({x: .42, y: .66, z: -.16}, () => tonneau(A, 0, 0, .21, .4)); 
};

// a boat, its bow towards +x: the hull is a loft between the keel and the rim
export function coque(A, L, l, h, o = {}){
  const f = t => l / 2 * Math.pow(Math.sin(PI * Math.min(.98, .24 + t * .76)), .72) * (t > .55 ? 1 - Math.pow((t - .55) / .45, 2.4) * .96 : 1);
  const y = t => h * (1 + .3 * Math.pow(Math.max(0, t - .4) / .6, 2) + .1 * Math.pow(Math.max(0, .3 - t) / .3, 2)), X = t => (t - .5) * L;
  const bandes = [[0, .35], [.3, .72], [.55, .88], [.75, .97], [1, 1]], ks = o.couleurs || ["#EF5350", "#FFFFFF", "#6FB1F0", "#3E7FD8"], n = 12;
  [-1, 1].forEach(s => { for (let b = 0; b < 4; b++) { const [y0, w0] = bandes[b], [y1, w1] = bandes[b + 1];
    A.surface((u, v) => { const t = s > 0 ? u : 1 - u, w = w0 + (w1 - w0) * v, q = y0 + (y1 - y0) * v; return [X(t) - (1 - w) * .12 * (t - .4), y(t) * q, s * f(t) * w]; }, n, 1, ks[b]); }
    A.surface((u, v) => { const t = s > 0 ? 1 - u : u; return [X(t) * .97, y(t) + (h * .38 - y(t)) * v, s * f(t) * (.9 - v * .16)]; }, n, 1, (u, v) => v ? "#C98A55" : "#EEF2FA");
    A.tube(Array.from({length: 9}, (_, i) => { const t = i / 8; return [X(t), y(t) + .015, s * f(t) * .96]; }), .045, "#2F66B4", {n: 5, seg: 14}); });
  A.surface((u, v) => [X(0) + (u ? .02 : .0), h * 1.1 * (1 - v) + .0, (u - .5) * 0 + (.5 - u) * 0], 1, 1, "#3E7FD8");
  const w0 = f(0); A.forme([[-w0 * .5, 0], [w0 * .5, 0], [w0 * .96, y(0)], [-w0 * .96, y(0)]], "#3E7FD8", {ep: .05, x: X(0) + .02, r: [0, -PI / 2, 0]}); A.tige([X(0), y(0) + .015, -w0 * .96], [X(0), y(0) + .015, w0 * .96], .045, "#2F66B4", {n: 5});
  A.surface((u, v) => { const t = .02 + u * .93; return [X(t), h * .42, (.5 - v) * 2 * f(t) * .8]; }, n, 2, (u, v) => "#D59A62"); 
  [.24, .6].forEach(t => A.boite(X(t), h * .74, 0, .2, .05, f(t) * 1.84, "#EFC48E", {haut: "#F8D8AC"}));
  [-.1, .08].forEach(z => { A.tige([X(.1), h * .84, z], [X(.72), h * .84, z * 1.4], .02, "#A9683F", {n: 5}); });
}
LIEUX.barque = A => {
  A.dans({x: .12, r: [0, .06, 0]}, () => coque(A, 1.72, .92, .42));
  A.dans({x: -.86, z: .32}, () => { A.cyl(0, 0, 0, .062, .5, "#A9683F", {n: 7}); A.cyl(0, .47, 0, .075, .07, "#6E4630", {n: 7}); }); A.anneau(-.7, .32, .3, .05, .013, "#9A94AE", {n: 4, seg: 8, r: [0, .5, 0]}); A.tube([[-.86, .38, .33], [-.82, .1, .38], [-.74, .12, .36], [-.7, .29, .31]], .018, "#E2B878", {n: 4, seg: 8});
};
LIEUX.canard = A => {
  const j = "#FFD23F", c = "#FFE680"; A.boule(-.05, .13, 0, [.25, .16, .17], "#F6BE2E", {n: 2, haut: c}); A.tige([-.22, .16, 0], [-.35, .32, 0], .08, j, {n: 6, r2: .01, haut: c}); A.boule(.12, .33, 0, .125, j, {n: 2, haut: c});
  A.tige([.22, .32, 0], [.35, .3, 0], .045, "#FF9340", {n: 6, r2: .008}); [-1, 1].forEach(s => { A.boule(.175, .365, s * .095, .026, "#2B2348", {n: 0}); A.boule(.188, .375, s * .112, .009, "#FFFFFF", {n: 0}); A.boule(-.08, .16, s * .155, [.14, .07, .035], "#F0B021", {n: 0, haut: j}); });
  A.tour(0, .012, 0, [[.36, 0], [.24, .002]], 18, "#CFEFFA", {ez: .7}); return {ombre: 0};
};
LIEUX.drapeau = A => {   // posed where its drawing is (73 units above the house's foot): brought back to the top of the tower
  A.dans({x: -.014, y: 4.3, z: 4.575 - .6}, () => { const b = (y0, y1, c) => A.surface((u, v) => [u * .69, -(y0 + (y1 - y0) * (1 - v)) - .02 + Math.sin(u * 5.2) * .025, Math.sin(u * 6) * .05 * u], 8, 1, c, {dos: melange(c, "#30305a", .12)});
  b(0, .145, "#EF4B5C"); b(.145, .29, "#FFFFFF"); b(.29, .435, "#5CC3F2"); }); return {ombre: 0};
};

/* ---------- the Arbre-Monde: grey and asleep (0), a step greener for each chief consoled, awake in feast (6) ---------- */
const arbreMonde = e => A => {
  const gris = e === 0 ? 1 : e === 1 ? .55 : 0, ec = melange("#C07A4E", "#A8A0B4", gris), fonce = melange("#8A5030", "#7C748C", gris);
  const R = e === 0 ? .88 : e === 1 ? .93 : 1;
  // the trunk with its flare and its roots
  A.surface((u, v) => { const a = u * 2 * PI, y = v * 1.95, f = .27 + .3 * Math.pow(1 - v, 3.2) * (1 + .3 * Math.cos(a * 5 + .4)) + .05 * v * v; return [Math.sin(a) * f, y, Math.cos(a) * f]; }, 20, 7, (u, v) => { const d = Math.cos(u * 2 * PI + 1.1); return v > .93 ? melange(fonce, "#6b3f55", .4) : d > .3 ? melange(ec, "#ffffff", .13) : d < -.45 ? fonce : ec; });
  [[1, .3], [-1.05, .45], [2.4, 0], [-2.3, .1], [.1, .5]].forEach(([a, k], i) => { const s = Math.sin(a), c = Math.cos(a), l = .86 + (i % 2) * .14; if (i < 4) A.tube([[s * .22, .2, c * .22], [s * .5, .09, c * .5], [s * l, -.03, c * l]], .1, i % 2 ? ec : fonce, {n: 6, seg: 5}); });
  // bark lines
  [[-.5, .2, .55], [.55, .16, .5], [.35, 1.35, 1.7], [-.75, 1.25, 1.62]].forEach(([a, y0, y1]) => A.tube([0, .5, 1].map(t => { const y = y0 + (y1 - y0) * t, v = y / 1.95, f = .278 + .3 * Math.pow(1 - v, 3.2) * 1.05 + .05 * v * v; return [Math.sin(a) * f, y, Math.cos(a) * f]; }), .016, fonce, {n: 4, seg: 4}));
  // its face
  const F = (a, y) => { const v = y / 1.95, f = .272 + .3 * Math.pow(1 - v, 3.2) + .05 * v * v; return [Math.sin(a) * f, y, Math.cos(a) * f]; };
  A.dans({z: .012}, () => {
    [-1, 1].forEach(s => { const a = s * .42, q = F(a, 1.02);
      if (e < 6) A.tube([[-.24, .02], [-.12, -.03], [.12, -.03], [.24, .02]].map(([d, h]) => F(a + d, 1.03 + h)), .015, "#4A2C28", {n: 4, seg: 6});
      else { A.boule(q[0], 1.05, q[2] - .01, [.052, .075, .03], "#2B1A18", {n: 1, r: [0, a, 0]}); A.boule(q[0] - .012, 1.08, q[2] + .02, .017, "#FFFFFF", {n: 0}); }
      const j = F(s * .72, .9); A.boule(j[0], .9, j[2] - .005, [.075, .042, .02], "#F08C96", {n: 1, r: [0, s * .72, 0]}); });
    if (e < 6) A.tube([[-.13, .015], [0, -.02], [.13, .015]].map(([d, h]) => F(d, .87 + h)), .013, "#4A2C28", {n: 4, seg: 5});
    else { const q = F(0, .88); A.dans({x: 0, y: .88, z: q[2]}, () => { A.forme([[-.085, .05], [-.06, -.02], [0, -.055], [.06, -.02], [.085, .05]], "#7A2A2A", {ep: .015}); A.forme([[-.04, -.028], [0, -.045], [.04, -.028], [0, -.008]], "#FF8C96", {ep: .008, z: .015}); }); }
  });
  // the crown, a wide cloud
  const B = [[0, 2.75, 0, .95], [-.95, 2.6, .1, .68], [.95, 2.58, .08, .7], [-.55, 3.15, -.1, .62], [.55, 3.12, -.08, .62], [0, 3.38, -.05, .55], [-1.3, 2.3, .1, .48], [1.3, 2.32, .05, .5], [-.65, 2.25, .5, .55], [.62, 2.22, .52, .55], [0, 2.2, .62, .52], [-.5, 2.35, -.65, .6], [.55, 2.35, -.65, .6]]
    .map(([x, y, z, r]) => [x * R, 2.0 + (y - 2) * (.94 + R * .06), z * R, r * R]);
  const vert = e === 6 ? {bas: "#159A4C", base: "#27C466", haut: "#4FDD80"} : {bas: "#178050", base: "#2BB470", haut: "#4CCB84"}, G = {bas: "#8780A0", base: "#B3ADC8", haut: "#CDC8DC"};
  if (e === 1) { A.nuage(B, G, {n: 2}); A.nuage([[-.95, 2.55, .32, .56], [-.62, 2.95, .3, .55], [-.1, 3.2, .3, .5], [-1.0, 2.2, .42, .4], [.95, 2.85, .42, .3]], vert, {n: 2}); }
  else A.nuage(B, e ? vert : G, {n: 2});
  const H = hasard3D(17); let rang = 0; const vue = (y0, y1, i, n) => { const a = ((i * .7548777 + rang * .37) % 1 - .5) * 4, y = y0 + ((i * .5698403 + rang * .21 + H() * .06) % 1) * (y1 - y0), s = Math.sqrt(1 - y * y); const z = Math.cos(a) * s; return [Math.sin(a) * s * 1.5, y * .88 + z * .47, z * .88 - y * .47]; }   // turned up towards who looks from above;
  const poser = (n, y0, y1, fn) => { rang++; for (let i = 0; i < n; i++) { const q = surNuage(B, vue(y0, y1, i, n)); fn(q.p, q.n, i); } };
  if (e === 1) poser(12, -.2, .8, (p, n) => feuille(A, p, [n[0] * .12 + .06, .16, n[2] * .12], .04, "#7ACB4E", "#B4EE82"));
  if (e >= 3) poser(34, -.3, .92, (p, n, i) => fleurRonde2(A, p, n, i));
  if (e >= 5) poser(13, -.3, .8, (p, n) => { const q = V(...p).addScaledVector(V(...n), .07); A.boule(q.x, q.y, q.z, .1, "#FFA826", {n: 1, haut: "#FFD15C"}); feuille(A, [q.x, q.y + .09, q.z], [.11, .04, .03], .035, "#3E9C4A", "#7CCB5E"); });
  if (e >= 4) [[-1.25, 2.1], [-.68, 1.92], [0, 1.82], [.68, 1.92], [1.25, 2.1], [-.72, 2.75], [.72, 2.75], [0, 3.1]].forEach(([x, y], i) => { const c = ["#FFD84D", "#FF9CC8", "#7FD3FF", "#FFD84D", "#FF9CC8", "#FFE680", "#B9F27A", "#FFD84D"][i], z = zNuage(B, x, y) + (i < 5 ? .02 : .05);
    A.tige([x, y + .2, z - .03], [x, y + .06, z], .01, "#4C3A5E", {n: 3, ouvert: true}); A.cyl(x, y + .05, z, .03, .05, "#4C3A5E", {n: 6, b: 0}); A.boule(x, y, z, .075, c, {n: 1, haut: melange(c, "#ffffff", .35), mat: "lueur"}); });
  if (e === 6) { const ligne = (x0, y0, d, n) => { const pts = []; for (let i = 0; i <= 8; i++) { const t = i / 8 * 2 - 1, x = x0 * t, y = y0 - d * (1 - t * t); pts.push([x, y, zNuage(B, x, y) + .05]); } fanions(A, pts, ["#FFFFFF", "#27A5E8", "#FFD23F", "#FF8CC8", "#8FE06A", "#EF4550"], {n, t: .17, seg: 20, dz: .02, corde: "#4C3A5E"}); }; ligne(1.0, 3.05, .24, 7); ligne(1.32, 2.55, .3, 10);
    poser(7, 0, .9, (p, n) => { const q = V(...p).addScaledVector(V(...n), .06); A.forme(etoile(.085, 4, .28), "#FFF6C0", {x: q.x, y: q.y, z: q.z, ep: .012, mat: "lueur"}); }); }
  return {hOmbre: .3, ombre: .15};
};
const fleurRonde2 = (A, p, n, i) => A.fleurette(p, n, i % 3 ? .1 : .115, i % 5 < 3 ? "#FFA9D2" : "#FFFFFF", "#FFD54A");
// how far forward the cloud comes at (x, y)
const zNuage = (B, x, y) => B.reduce((m, b) => { const d = b[3] * b[3] - (x - b[0]) ** 2 - (y - b[1]) ** 2; return d > 0 ? Math.max(m, b[2] + Math.sqrt(d)) : m; }, .3);
for (let e = 0; e < 7; e++) LIEUX["pl_arbre_monde_" + e] = arbreMonde(e);

const fontaine = pleine => A => {
  const p = "#C6C0D8", c = "#E4E0EE", o = "#A49DBA", n = 24, r = .92;
  A.tour(0, 0, 0, [[r + .03, 0], [r + .03, .06], [r - .02, .1], [r - .02, .34], [r + .05, .38], [r + .05, .46], [r + .01, .5], [r - .12, .5], [r - .15, .46], [r - .15, .3]], n, [o, p, p, c, c, c, "#F2EFF8", c, o]);
  for (let i = 0; i < 12; i++) { const a = i / 12 * 2 * PI + .13; A.dans({r: [0, a, 0]}, () => A.boite(0, .11, r - .018, .02, .23, .012, "#9A93B2", {b: 0})); }
  if (pleine) A.surface((u, v) => { const a = u * 2 * PI, k = (1 - v) * (r - .13); return [Math.sin(a) * k, .4 + (v ? .012 * Math.sin(u * 12 * PI) * (1 - v) : 0), Math.cos(a) * k]; }, 24, 3, (u, v) => v > .9 ? "#9BDCFB" : v > .4 ? "#6CC4F8" : v ? "#4DAEF2" : "#3C9BE6");
  else { A.tour(0, .32, 0, [[r - .13, 0], [.4, .02], [0, .02]], 20, ["#C2AE90", "#B09B7C"]); [[-.4, .45, .5], [.45, .4, -.6], [.1, .62, 1.4]].forEach(([x, z, a], i) => { feuille(A, [x, .345, z], [Math.cos(a) * .17, .01, Math.sin(a) * .17], .05, i % 2 ? "#B9733A" : "#D59040", "#E8AC5C"); }); A.tige([-.3, .35, .55], [-.12, .36, .62], .012, "#6E4630", {n: 3}); }
  A.tour(0, .3, 0, [[.24, 0], [.24, .1], [.13, .16], [.1, .2], [.1, .78], [.13, .84], [.38, .95], [.46, 1.05], [.46, 1.1], [.42, 1.11], [.36, 1.05], [0, 1.02]], 16, [o, p, p, c, p, p, c, "#F2EFF8", c, o, o]);
  if (pleine) A.tour(0, 1.375, 0, [[.4, 0], [0, .015]], 16, "#6CC4F8");
  A.cyl(0, 1.32, 0, .06, .2, c, {n: 8, b: 0}); A.boule(0, 1.6, 0, .115, p, {n: 2, haut: "#FFFFFF"});
  if (pleine) { for (let i = 0; i < 6; i++) { const a = i / 6 * 2 * PI + .5, s = Math.sin(a), k = Math.cos(a); A.tube([[s * .42, 1.4, k * .42], [s * .56, 1.38, k * .56], [s * .65, 1.1, k * .65], [s * .68, .42, k * .68]], .036, "#6CC8FF", {n: 5, seg: 8, haut: "#C6ECFF"}); A.tour(s * .68, .42, k * .68, [[.1, 0], [.05, .015], [0, .015]], 9, ["#E8F8FF", "#C6ECFF"]); }
    for (let i = 0; i < 3; i++) { const a = i / 3 * 2 * PI; A.tube([[0, 1.7, 0], [Math.sin(a) * .06, 1.88, Math.cos(a) * .06], [Math.sin(a) * .14, 1.82, Math.cos(a) * .14]], .026, "#8AD6FF", {n: 4, seg: 5}); } }
};
LIEUX.pl_fontaine = fontaine(true); LIEUX.pl_fontaine_seche = fontaine(false);

// the hands belong to the game (pl_aiguille_…) ; the stopped clock has its own
const horloge = marche => A => {
  const v = marche ? "#3E9B80" : "#A29BB6", v2 = marche ? "#6CC2A6" : "#C2BCD0", or = marche ? "#E8AC3C" : "#B9B3CA", f = marche ? "#FFF8E8" : "#DAD6E4", N = marche ? "#2B2348" : "#8780A0", y = 1.87, R = .44;
  A.boite(0, 0, 0, .44, .2, .4, "#A9A2BE", {haut: "#C9C3D8"}); A.tour(0, .19, 0, [[.13, 0], [.1, .06], [.065, .1], [.062, 1.06], [.1, 1.12], [.16, 1.22], [.1, 1.24]], 10, [v, v2, v, v2, v2, v]); A.tour(0, .38, 0, [[.06, 0], [.11, .03], [.11, .08], [.06, .11]], 10, v2);
  A.geo(new THREE.CylinderGeometry(R, R, .22, 24), or, {r: [PI / 2, 0, 0], y}); [1, -1].forEach(s => { A.anneau(0, y, s * .11, R - .03, .045, marche ? "#F6C25A" : "#CBC5D8", {n: 6, seg: 24});
    A.dans({y, z: s * .115, r: [0, s < 0 ? PI : 0, 0]}, () => { A.forme(rond(R - .055, 24), f, {ep: 0, z: .004}); for (let i = 0; i < 12; i++) { const g = i % 3 === 0; A.dans({r: [0, 0, i * PI / 6]}, () => A.boite(0, g ? .245 : .28, .008, g ? .036 : .022, g ? .1 : .06, .012, N, {b: 0})); }
      if (!marche) { A.dans({r: [0, 0, -.6]}, () => A.boite(0, -.03, .02, .035, .22, .012, N, {b: 0})); A.dans({r: [0, 0, PI]}, () => A.boite(0, -.03, .03, .026, .3, .012, N, {b: 0})); A.boule(0, 0, .03, .035, N, {n: 0}); } }); });
  A.tour(0, y + R - .13, 0, [[.33, 0], [.33, .05], [.25, .17], [.12, .25], [0, .27]], 14, [v, v, v2, v2], {ez: .62, pli: .3}); A.boule(0, y + R + .19, 0, .045, or, {n: 1});
};
LIEUX.pl_horloge = horloge(true); LIEUX.pl_horloge_arretee = horloge(false);

const bac = fleuri => A => {
  const b = "#B4754A"; A.tour(0, 0, 0, [[-.05, 0], [0, .33], [.045, .33], [.045, .42], [0, .42], [-.04, .34]], 4, [b, "#C98A5C", "#C98A5C", "#D89A6A", "#8A5636"], {carre: [.86, .56]}); A.surface((u, v) => [(u - .5) * .82, .36, (.5 - v) * .52], 1, 1, "#7A4426");
  [.11, .21].forEach(y => A.tour(0, y, 0, [[-.05 + y * .15, 0], [-.035 + y * .15, .005], [-.035 + y * .15, .02], [-.05 + y * .15, .025]], 4, "#8A5636", {carre: [.86, .56]}));
  if (!fleuri) { [[-.18, .02, -.09], [.2, -.05, .06]].forEach(([x, z, d]) => A.tube([[x, .35, z], [x + d * .4, .48, z], [x + d, .6, z + .02]], .02, "#A5805C", {n: 5, seg: 4})); return; }
  [[-.24, .5, 0, .17], [.22, .5, .02, .17], [0, .56, -.05, .2]].forEach(([x, y, z, r], i) => A.boule(x, y, z, [r * 1.2, r, r], "#2F8E3E", {n: 1, haut: "#6CC65A"}));
  [[-.36, .56, .12, "#FF6A8A"], [-.22, .78, .02, "#FFFFFF"], [0, .86, -.04, "#6CC4F8"], [.21, .82, .0, "#FF5F8A"], [.35, .68, .02, "#FF9CC8"], [.4, .52, .12, "#FF8A3A"], [.14, .6, .16, "#A585FF"], [-.12, .62, .17, "#FFD23F"]].forEach(([x, y, z, c]) => fleurRonde(A, [x, y, z], [x * .7, .45 + y * .3, .9], .125, c, c === "#FFD23F" ? "#FF9A3A" : "#FFE27A"));
};
LIEUX.pl_bac_fleurs = bac(true); LIEUX.pl_bac_fleurs_vide = bac(false);

LIEUX.pl_panneau_missions = A => {
  const b = "#A9683F"; [-.48, .48].forEach(x => A.boite(x, 0, 0, .11, .85, .1, "#8E5636", {haut: "#B4754A"}));
  A.boite(0, .66, 0, 1.34, 1, .12, b, {haut: "#C08052"}); A.boite(0, .74, .05, 1.18, .84, .04, "#8E5636", {b: 0}); [-1, 1].forEach(s => A.boite(s * .63, .66, .04, .1, .98, .1, "#C08052")); [.66, 1.56].forEach(y => A.boite(0, y, .04, 1.34, .1, .1, "#C08052"));
  A.dans({r: [0, 0, -.015]}, () => A.forme([[-.5, .82], [.48, .82], [.5, 1.47], [-.5, 1.47]], "#FFF3D2", {z: .075, ep: .02}));
  [-.344, 0, .344].forEach(x => { A.forme(rond(.145, 18, x, 1.05), "#F6E3B8", {z: .096, ep: .006}); for (let i = 0; i < 10; i++) { const a = i / 10 * 2 * PI; A.dans({x: x + Math.cos(a) * .145, y: 1.05 + Math.sin(a) * .145, z: .1, r: [0, 0, a]}, () => A.boite(0, -.025, .004, .014, .05, .008, "#D9BE8A", {b: 0})); } });
  [-.43, .43].forEach(x => A.boule(x, 1.42, .11, .036, "#F2506A", {n: 1, haut: "#FF9CAA"}));
  [-1, 1].forEach(s => { const P = [[0, 1.86], [s * .82, 1.52], [s * .84, 1.62], [0, 1.99]]; if (s < 0) P.reverse(); A.forme(P, s < 0 ? "#E4554E" : "#C23F42", {z: -.2, ep: .42, b: .02, cote: s < 0 ? "#EE6A60" : "#CC4848"}); });
  A.forme([[-.62, 1.6], [.62, 1.6], [0, 1.87]], b, {z: -.03, ep: .08}); A.forme(etoile(.17, 5, .5, 0, 2.03), "#FFCF45", {z: .18, ep: .07, b: .02, mat: "lueur"});
};

/* ---------- the merchant's stall: behind him the awning, before him the counter (two pieces, as in the drawing) ---------- */
LIEUX.marchand_etal_fond = A => {
  const T = "#2FB4C6", C = "#FFF6E4", n = 9, w = 2.9 / n, y0 = 2.55, y1 = 2.95, z0 = .52, z1 = -.62;
  [-1.27, 1.27].forEach(x => { A.boite(x, 0, z1 + .08, .1, y1 - .1, .1, "#A9683F", {haut: "#C98A58"}); A.boite(x, 1.1, z0 - .12, .09, y0 - 1.06, .09, "#A9683F", {haut: "#C98A58"}); });
  for (let i = 0; i < n; i++) { const x = (i - (n - 1) / 2) * w, c = i % 2 ? C : T;
    A.surface((u, v) => [x + (u - .5) * w, y0 + (y1 - y0) * v + .05 * Math.sin(v * PI), z0 + (z1 - z0) * v], 1, 4, c, {dos: melange(c, "#30406a", .22)});
    A.forme([[-w / 2, 0], ...Array.from({length: 7}, (_, k) => [-Math.cos(k * PI / 6) * w / 2, -.16 - Math.sin(k * PI / 6) * .1]), [w / 2, 0]], c, {x, y: y0, z: z0 - .015, ep: .03}); }
  A.boite(0, y0 - .02, z0, 2.94, .05, .05, "#E8F4F6", {b: .012}); A.boite(0, y1 - .03, z1, 2.94, .07, .07, "#2693A4");
  A.dans({y: y0 + .08, z: z0 + .03, r: [-.15, 0, 0]}, () => { A.forme(rond(.27, 22), "#F2A93B", {ep: .07, b: .015}); A.forme(rond(.215, 20), "#FFF3D2", {z: .07, ep: .012}); A.forme(etoile(.16, 4, .34), "#FFC83D", {z: .08, ep: .025, b: .008}); });
};
LIEUX.marchand_etal_devant = A => {
  const b = "#B4754A", h = 1.0, W = 2.7, z = .62, T = "#2FB4C6";
  A.boite(0, 0, z, W, h - .06, .5, "#A5683F", {haut: b}); [.16, .3].forEach(y => A.boite(0, y, z + .25, W - .1, .02, .012, "#7E4B2F", {b: 0})); [-1, 1].forEach(s => A.boite(s * (W / 2 - .07), 0, z + .02, .15, h - .05, .53, "#C98A5C"));
  A.boite(0, h - .06, z, W + .12, .09, .66, "#D59A66", {haut: "#E4B07C"});
  const n = 9, w = (W + .04) / n; A.boite(0, h - .1, z + .33, W + .06, .05, .03, "#8FDCE6", {b: 0});
  for (let i = 0; i < n; i++) A.forme([[-w / 2, 0], ...Array.from({length: 5}, (_, k) => [-Math.cos(k * PI / 4) * w / 2, -.2 - Math.sin(k * PI / 4) * .1]), [w / 2, 0]], i % 2 ? "#4CC6D6" : T, {x: (i - (n - 1) / 2) * w, y: h - .06, z: z + .305, ep: .03});
  for (let i = 0; i <= n; i++) A.boule((i - n / 2) * w, h - .29, z + .34, .03, "#FFD95E", {n: 0});
  A.boite(0, h - .4, z + .33, .4, .27, .04, "#E8B53D").boite(0, h - .37, z + .345, .33, .21, .035, "#FFF6E0", {b: .01}); A.forme(etoile(.085, 4, .34, 0, h - .265), "#FFC83D", {z: z + .38, ep: .012});
  // the wares: potions, an owl, flowers, an hourglass, a striped box, the wizard's hat
  A.dans({y: h + .03, z}, () => {
    [["#F06AA8", -1.12, .05], ["#6CC4F8", -.93, -.08], ["#F06AA8", -.74, .06]].forEach(([c, x, zz], i) => { A.boule(x, .1, zz, .09, c, {n: 1, haut: melange(c, "#ffffff", .5)}); A.cyl(x, .17, zz, .032, .09, melange(c, "#ffffff", .5), {n: 7, b: 0}); A.cyl(x, .25, zz, .038, .045, "#B4754A", {n: 7}); });
    A.boule(-.5, .13, 0, [.095, .14, .085], "#8A5636", {n: 1}); A.boule(-.5, .1, .035, [.065, .09, .07], "#E8CFA6", {n: 1}); [-1, 1].forEach(s => { A.boule(-.5 + s * .038, .2, .07, .034, "#FFFFFF", {n: 0}); A.boule(-.5 + s * .036, .2, .1, .015, "#2B2348", {n: 0}); A.tige([-.5 + s * .06, .24, 0], [-.5 + s * .085, .31, 0], .03, "#8A5636", {n: 4, r2: .002}); });
    A.boite(.1, 0, .08, .42, .07, .13, "#3FA653", {haut: "#6CC65A"}); [["#FFD23F", -.05], ["#FF6A7A", .1], ["#FFFFFF", .25]].forEach(([c, x]) => fleurRonde(A, [x, .11, .12], [0, .9, .7], .06, c));
    A.dans({x: .47}, () => { [0, .27].forEach(y => A.cyl(0, y, 0, .075, .03, "#8A5636", {n: 8, b: 0})); A.tour(0, .03, 0, [[.06, 0], [.055, .06], [.014, .12], [.055, .18], [.06, .24]], 8, ["#FFD98A", "#FFD98A", "#FFF6E0", "#FFF6E0"]); [0, 1, 2].forEach(i => A.tige([Math.sin(i * 2.1) * .07, .03, Math.cos(i * 2.1) * .07], [Math.sin(i * 2.1) * .07, .27, Math.cos(i * 2.1) * .07], .01, "#8A5636", {n: 3, ouvert: true})); });
    for (let i = 0; i < 5; i++) A.boite(.67 + i * .055, 0, .06, .055, .17, .18, i % 2 ? "#FFFFFF" : "#EF5350", {b: 0});
    A.dans({x: 1.1, z: -.03}, () => { A.cyl(0, 0, 0, .1, .03, "#8A5636", {n: 8}); A.cyl(0, .02, 0, .02, .09, "#8A5636", {n: 5, b: 0}); A.tour(0, .1, 0, [[0, 0], [.23, 0], [.22, .025], [.125, .035], [.075, .2]], 12, ["#3A3FA0", "#4C52C0", "#4C52C0", "#4C52C0"]); A.tige([0, .29, 0], [.08, .5, 0], .078, "#4C52C0", {n: 10, r2: .012}); A.tour(0, .135, 0, [[.128, 0], [.118, .045]], 12, "#FFD23F"); });
  });
};

LIEUX.qv_plan_village = A => {
  const t = "#7E4B32"; [-.72, .72].forEach(x => A.boite(x, 0, 0, .17, .75, .13, t, {haut: "#95603F"}));
  A.forme(rect(2.02, 1.44, .14), "#2B2348", {y: 1.37, z: -.04, ep: .13, b: .02}); A.forme(rect(1.88, 1.3, .1), "#FFF3DC", {y: 1.37, z: .09, ep: .02}); A.forme(rect(1.62, 1.1, .08), "#8FD27A", {y: 1.37, z: .11, ep: .012});
  A.dans({y: 1.4, z: .122}, () => { const s = "#EFC98A", z = 0; A.boite(0, -.035, z, 1.62, .08, .008, s, {b: 0}); A.boite(0, -.58, z, .08, 1.1, .009, s, {b: 0}); A.boite(-.32, -.58, z, .08, .56, .01, s, {b: 0}); A.forme(rect(.36, .34, .05), "#F6DDA8", {ep: .016}); A.boule(0, 0, .03, [.1, .1, .05], "#2FA85C", {n: 1, haut: "#6CD88A"});
    [[-.47, .3, "#EF4550"], [.45, .3, "#3E7FD8"], [-.52, -.25, "#FFC83D"], [.5, -.3, "#8A6AC8"]].forEach(([x, y, c]) => { A.boite(x, y - .1, .012, .17, .13, .05, c, {b: 0}); A.forme([[-.13, .03], [.13, .03], [0, .15]], melange(c, "#30204a", .22), {x, y, ep: .06}); });
    A.boule(.56, .1, .035, .06, "#FF5F5F", {n: 1}); A.tige([.56, .06, .03], [.56, -.06, .02], .014, "#C23F42", {n: 4}); });
  A.tour(0, 2.02, .0, [[.0, 0], [.03, .0], [.03, .08], [-.13, .32], [-.24, .33]], 4, ["#8E2F2B", "#9E3630", "#C4473F", "#D65A50"], {carre: [2.36, .56]}); A.surface((u, v) => [(u - .5) * 2.05, 2.35, (.5 - v) * .14], 1, 1, "#D65A50"); A.surface((u, v) => [(u - .5) * 2.36, 2.021, (v - .5) * .56], 1, 1, "#8E2F2B");
};

/* ---------- the signs planted before the houses (same frame, same board of four hollows) and on the way out ---------- */
const FRISES = {albion: ["#3E88DA", "#2F6BC0"], duche: ["#DB4250", "#B8303F"], jardin: ["#FF9CCB", "#EE79AF"]};
const enseigne = r => A => {
  const b = "#8E5636", y = .76, h = .8, w = 1.56, b0 = .525;
  A.tige([0, 0, -.02], [0, 1, -.02], .085, "#B0703F", {n: 8, haut: "#C98A5C"}); touffe(A, 0, .03, .2, 9, .3); A.boule(0, .04, .03, [.19, .07, .13], "#4CA64C", {n: 0, haut: "#7CCB5E"});
  A.forme(rect(w, h, .1), b, {y: y + h / 2 - .02, z: -.05, ep: .12, b: .02}); A.forme(rect(w - .16, h - .16, .06), "#FFF6E0", {y: y + h / 2 - .02, z: .07, ep: .012});
  // the little board of stars
  A.forme(rect(1.24, .28, .06), b, {y: b0, z: -.02, ep: .1, b: .015}); A.forme(rect(1.17, .21, .04), "#E4B07C", {y: b0, z: .08, ep: .012}); [-.55, .55].forEach(x => A.tige([x * .87, b0 + .1, .06], [x * .87, b0 + .3, .04], .018, "#6E4630", {n: 5}));
  [-.425, -.1375, .1375, .425].forEach(x => A.forme(etoile(.1, 5, .5, x, b0), "#8E5A38", {z: .092, ep: .006}));
  A.dans({y: y + h / 2 - .065, z: .084, e: [.9, .9, 1]}, () => symboles[r](A));
  A.dans({y: -.345}, () => {
  if (FRISES[r]) { const [c, c2] = FRISES[r], n = 7, L = 1.76, yt = 1.87;
    A.surface((u, v) => { const x = (u - .5) * L * (1 + .04 * (1 - v)), t = v * PI / 2; return [x, yt + Math.sin(t) * (.05 + .29 * (1 - (2 * u - 1) ** 2)), .17 * Math.cos(t) - .02]; }, 14, 4, (u, v) => u < .5 && v > .4 && v < .9 && u > .12 ? melange(c, "#ffffff", .3) : c);
    A.surface((u, v) => { const x = (.5 - u) * L * (1 + .04 * (1 - v)), t = v * PI / 2; return [x, yt + Math.sin(t) * (.05 + .29 * (1 - (2 * u - 1) ** 2)), -.24 * Math.cos(t)]; }, 14, 3, c2);
    for (let i = 0; i < n; i++) { const W = L / n, x = (i - (n - 1) / 2) * W; A.forme([[-W / 2, 0], ...Array.from({length: 7}, (_, k) => [-Math.cos(k * PI / 6) * W / 2, -.05 - Math.sin(k * PI / 6) * .1]), [W / 2, 0]], i % 2 ? c : melange(c, c2, .45), {x, y: yt + .01, z: .125, ep: .035}); }
    A.surface((u, v) => [(u - .5) * L, yt, -.23 + v * .38], 1, 1, c2); if (r === "jardin") A.boule(0, yt + .36, 0, .075, "#F6BA3F", {n: 1, haut: "#FFE08A"}); }
  else if (r === "germania") [-1, 1].forEach(s => { const P = [[0, 2.12], [s * .9, 1.8], [s * .92, 1.88], [0, 2.26]]; if (s < 0) P.reverse(); A.forme(P, s < 0 ? "#FFFFFF" : "#E2E8F8", {z: -.24, ep: .48, b: .03, cote: "#F4F7FF"}); const Q = [[0, 1.98], [s * .84, 1.76], [s * .86, 1.82], [0, 2.14]]; if (s < 0) Q.reverse(); A.forme(Q, "#A9683F", {z: -.2, ep: .4}); [.3, .62].forEach(x => A.tige([s * x, 1.9 - x * .16, .2], [s * x, 1.76 - x * .16, .2], .028, "#D2F0FF", {r2: .002, n: 4})); });
  else { A.tour(0, 1.84, 0, [[.0, 0], [.03, .02], [.03, .08], [0, .1]], 4, ["#8E83B8", "#A398CC", "#C3BBE0"], {carre: [1.7, .34]}); A.surface((u, v) => [(u - .5) * 1.7, 1.94, (.5 - v) * .34], 1, 1, "#C3BBE0"); A.surface((u, v) => [(u - .5) * 1.7, 1.841, (v - .5) * .34], 1, 1, "#8E83B8"); A.surface((u, v) => { const x = (u - .5) * 1.56, k = Math.sqrt(Math.max(0, 1 - (x / .8) ** 2)), t = v * PI; return [x, 1.92 + Math.sin(t) * .3 * k, Math.cos(t) * .16 * k]; }, 12, 8, (u, v) => u > .15 && u < .35 && v < .5 ? "#D5CFEA" : "#B3AAD4"); A.forme(etoile(.13, 5, .5, 0, 2.31), "#FFD94E", {z: -.03, ep: .06, b: .015}); }
  });
};
// a flag in a speech bubble: flat colours laid one over the other
const bulle = (A, fn) => { A.forme([...rect(1.14, .62, .16)].concat([]), "#FFFFFF", {ep: .02, b: 0}); A.forme([[-.36, -.42], [-.14, -.29], [-.34, -.27]], "#FFFFFF", {ep: .02}); fn(); };
const bande = (A, y0, y1, c, z, W = 1.02, r = .1) => { const P = []; const bas = y0 <= -.245, haut = y1 >= .245, n = 3;
  const coin = (sx, sy, a, y) => { for (let i = 0; i <= n; i++) P.push([sx * (W / 2 - r) + Math.cos(a + PI / 2 * i / n) * r, y - sy * r + Math.sin(a + PI / 2 * i / n) * r]); };
  if (bas) coin(1, -1, -PI / 2, y0); else P.push([W / 2, y0]); if (haut) coin(1, 1, 0, y1); else P.push([W / 2, y1]); if (haut) coin(-1, 1, PI / 2, y1); else P.push([-W / 2, y1]); if (bas) coin(-1, -1, PI, y0); else P.push([-W / 2, y0]);
  A.forme(P, c, {z, ep: .008}); };
const symboles = {
  duche: A => bulle(A, () => { bande(A, .085, .25, "#EF4B5C", .02); bande(A, -.085, .085, "#FFFFFF", .02); bande(A, -.25, -.085, "#27A9E1", .02); A.forme([[-.31, -.36], [-.18, -.249], [-.29, -.249]], "#27A9E1", {z: .02, ep: .008}); }),
  germania: A => bulle(A, () => { bande(A, .085, .25, "#3B3447", .02); bande(A, -.085, .085, "#E03A3A", .02); bande(A, -.25, -.085, "#FFC72E", .02); A.forme([[-.31, -.36], [-.18, -.249], [-.29, -.249]], "#FFC72E", {z: .02, ep: .008}); }),
  albion: A => bulle(A, () => { bande(A, -.25, .25, "#2F55A8", .02); A.forme([[-.31, -.36], [-.18, -.249], [-.29, -.249]], "#2F55A8", {z: .02, ep: .008});
    [[1, 1], [1, -1]].forEach(([, s], k) => { const t = .055, P = [[-.5, -.2 * s - t], [-.42, -.24 * s], [.5, .2 * s - (s > 0 ? 0 : 0)], [.42, .24 * s]]; const D = (e, c, z) => A.forme(s > 0 ? [[-.5 + e, -.245], [-.5, -.245 + e * .5], [.5 - e, .245], [.5, .245 - e * .5]].sort(() => 0) && [[-.5, -.245 + e * .5], [-.5, -.245], [-.5 + e, -.245], [.5, .245 - e * .5], [.5, .245], [.5 - e, .245]] : [[-.5, .245], [-.5, .245 - e * .5], [.5 - e, -.245], [.5, -.245], [.5, -.245 + e * .5], [-.5 + e, .245]], c, {z, ep: .003}); D(.16, "#FFFFFF", .028 + k * .001); D(.07, "#E8404A", .0325 + k * .001); });
    A.boite(0, -.25, .034, .2, .5, .006, "#FFFFFF", {b: 0}); A.boite(0, -.1, .034, 1.02, .2, .0065, "#FFFFFF", {b: 0}); A.boite(0, -.25, .04, .11, .5, .007, "#E8404A", {b: 0}); A.boite(0, -.055, .04, 1.02, .11, .0075, "#E8404A", {b: 0}); }),
  jardin: A => { A.boule(-.44, .02, .03, [.19, .19, .08], "#E63946", {n: 2, haut: "#FF7A80"}); A.boite(0, -.16, .03, .36, .36, .1, "#3E9BEA", {b: .04, haut: "#6CB8F6"}); A.forme([[.25, -.17], [.7, -.17], [.475, .23]], "#FFC72E", {ep: .08, b: .025}); },
  observatoire: A => { A.boule(0, 0, .05, [.25, .25, .13], "#8A74EE", {n: 3, haut: "#B4A4FF"}); A.geo(new THREE.TorusGeometry(.41, .032, 5, 26), "#F2A93B", {r: [1.22, .0, .28], z: .08, e: [1, 1, .55], haut: "#FFCF6A"}); [[-.53, .2, .08], [.56, -.2, .065]].forEach(([x, y, q]) => A.forme(etoile(q, 5, .5, x, y), "#FFD23F", {ep: .025, b: .006})); }
};
Object.keys(symboles).forEach(r => { LIEUX["panneau_" + r] = enseigne(r); });
// the digits of the Dojo, in rounded sticks
const CHIFFRES = {1: [[-.09, .13], [.03, .22], [.03, -.2]], 2: [[-.12, .12], [-.06, .21], [.06, .21], [.12, .11], [.04, -.02], [-.12, -.19], [.13, -.19]], 3: [[-.11, .17], [.0, .22], [.11, .13], [.0, .02], [.12, -.09], [.0, -.21], [-.12, -.15]], 5: [[.12, .2], [-.1, .2], [-.11, .03], [.05, .05], [.12, -.08], [.03, -.2], [-.12, -.16]]};
export const chiffre = (A, n, x, y, z, c, e = 1, r = .038) => { const l = CHIFFRES[n].map(([a, b]) => [x + a * e, y + b * e, z]); if (n === 1) { A.tige(l[0], l[1], r, c, {n: 6}); A.tige([l[1][0], l[1][1] + r * .6, z], l[2], r, c, {n: 6}); } else A.tube(l, r, c, {n: 6, seg: 16}); };
LIEUX.panneau_dojo = A => {
  [-.62, .62].forEach(x => A.boite(x, 0, 0, .12, .6, .12, "#8E5636")); A.boite(0, .4, 0, 1.72, .8, .13, "#6B3F30"); A.boite(0, .46, .04, 1.58, .54, .06, "#FFF6E0", {b: .01, haut: "#FFFDF4"});
  chiffre(A, 1, -.47, .71, .09, "#F25A5A", .95, .046); chiffre(A, 2, 0, .71, .09, "#3E9BEA", .95, .046); chiffre(A, 3, .47, .71, .09, "#3BB268", .95, .046);
  // its curved roof
  const f = s => (u, v) => { const x = (u - .5) * 2.16 * (1 - v * .1) * s, k = Math.abs(u - .5) * 2; return [x, 1.2 + v * .34 * (1 - k * .55) + k * k * .06 * (1 - v), s * .17 * (1 - v) - .03]; };
  [1, -1].forEach(s => { A.surface((u, v) => { const p = f(s)(u, v); if (Math.round(u * 24) % 2) p[1] += .03; return p; }, 24, 4, u => Math.round(u * 24) % 2 ? "#5E68A4" : "#3B4274"); A.surface((u, v) => { const p = f(s)(u, 0); return v ? p : [p[0] * .99, p[1] - .08, p[2] * .97]; }, 10, 1, "#343A66"); A.surface((u, v) => { const p = f(s)(1 - u, 0); return v ? [p[0] * .99, p[1] - .08, p[2] * .97] : [p[0] * .9, 1.17, -.03]; }, 10, 1, "#4A3A48"); });
  A.tube([[-.97, 1.38, -.03], [-.5, 1.47, -.03], [0, 1.57, -.03], [.5, 1.47, -.03], [.97, 1.38, -.03]], .045, "#414A80", {n: 6, seg: 10}); A.boite(0, 1.54, -.03, .26, .09, .12, "#343A66", {haut: "#5E68A4"});
};
LIEUX.planchette_dojo = A => { A.forme(rect(1.12, .26, .06), "#8E5636", {y: .24, z: .0, ep: .08, b: .015}); A.forme(rect(1.05, .19, .04), "#E4B07C", {y: .24, z: .08, ep: .012}); [-.35, -.119, .119, .35].forEach(x => A.forme(etoile(.085, 5, .5, x, .25), "#8E5A38", {z: .092, ep: .006})); [-.4, .4].forEach(x => A.tige([x, .32, .04], [x, .46, .04], .016, "#6E4630", {n: 4})); };

/* the signs on the way to the quarters: the picture of the quarter, sculpted, in its round window */
const RONDS = {ecole: "#FFE7A0", ferme: "#BEE8A6", foret: "#A8DBBE", marche: "#FFD9C6", plage: "#A8DCF8"};
const oeil = (A, x, y, z, r, c = "#2B2348") => { A.boule(x, y, z, [r, r, r * .6], c, {n: 0}); A.boule(x - r * .3, y + r * .35, z + r * .5, r * .34, "#FFFFFF", {n: 0}); };
const IMAGES = {
  ecole: A => { [-.2, .2].forEach(x => { A.boite(x, -.3, .03, .045, .56, .05, "#8A5636", {b: .01}); A.boite(x, -.33, .03, .12, .05, .08, "#8A5636", {b: .01}); }); A.boite(0, .23, .03, .52, .06, .07, "#C98A5C"); A.tour(0, -.17, .08, [[.19, 0], [.18, .04], [.13, .09], [.11, .24], [.07, .32], [0, .35]], 12, ["#D79A24", "#F6BA3F", "#F6BA3F", "#FFD97A", "#FFD97A"], {ez: .6, pli: .3}); A.boule(0, -.2, .09, .045, "#C98A1E", {n: 0}); },
  ferme: A => { A.boule(.03, -.05, .04, [.2, .13, .08], "#FFFFFF", {n: 2}); A.boule(.1, .0, .1, [.07, .06, .02], "#3B3038", {n: 1}); A.boule(-.03, -.09, .11, [.05, .045, .015], "#3B3038", {n: 1}); [-.1, 0, .1, .18].forEach(x => { A.boite(x, -.28, .04, .045, .16, .04, "#FFFFFF", {b: 0}); A.boite(x, -.3, .04, .05, .04, .045, "#3B3038", {b: 0}); }); A.boule(-.13, .13, .1, [.12, .11, .07], "#FFFFFF", {n: 2}); A.boule(-.13, .07, .15, [.095, .06, .04], "#FFAFC0", {n: 1}); [-1, 1].forEach(s => { oeil(A, -.13 + s * .055, .15, .165, .02); A.boule(-.13 + s * .035, .07, .19, .011, "#D9708A", {n: 0}); A.boule(-.13 + s * .14, .17, .09, [.055, .03, .02], "#FFFFFF", {n: 0}); A.tige([-.13 + s * .06, .22, .09], [-.13 + s * .08, .3, .09], .02, "#F0DDB4", {n: 5, r2: .006}); }); A.tube([[.22, 0, .04], [.28, -.03, .04], [.29, -.12, .04]], .013, "#FFFFFF", {n: 4, seg: 5}); A.boule(.29, -.14, .04, .028, "#3B3038", {n: 0}); },
  foret: A => { A.tige([-.3, -.27, .05], [.3, -.27, .05], .03, "#8A5636", {n: 6}); A.boule(0, -.03, .05, [.18, .24, .09], "#9A6440", {n: 2, haut: "#B07A50"}); A.boule(0, -.08, .1, [.12, .16, .06], "#F2DDB8", {n: 2}); [-1, 1].forEach(s => { A.tige([s * .12, .12, .05], [s * .19, .3, .05], .06, "#7A4A2E", {n: 4, r2: .004}); A.boule(s * .07, .1, .12, [.075, .075, .03], "#FFF6E0", {n: 1}); A.boule(s * .07, .1, .145, [.05, .05, .015], "#FFC72E", {n: 1}); oeil(A, s * .07, .1, .16, .026); A.boule(s * .17, -.06, .06, [.045, .16, .07], "#7A4A2E", {n: 1}); A.boule(s * .24, -.23, .07, [.07, .03, .03], "#4CAF5A", {n: 0}); }); A.tige([0, .06, .14], [0, .0, .16], .025, "#FF9340", {n: 4, r2: .003}); },
  marche: A => { A.boite(0, -.29, .04, .46, .22, .1, "#A5683F", {haut: "#B4754A"}); A.boite(0, -.09, .045, .5, .04, .12, "#D59A66", {b: .01}); [-.21, .21].forEach(x => A.boite(x, -.06, .03, .035, .28, .035, "#8A5636", {b: 0})); for (let i = 0; i < 6; i++) A.dans({x: (i - 2.5) * .085, y: .2}, () => A.forme([[-.0425, .09], [-.0425, -.02], [-.02, -.055], [.02, -.055], [.0425, -.02], [.0425, .09]], i % 2 ? "#FFFFFF" : "#EF4550", {ep: .11})); [[-.14, "#EF4550"], [-.05, "#8FD06A"], [.05, "#FF9B2E"], [.14, "#FFB04A"], [-.09, "#EF4550", 1], [.095, "#FF9B2E", 1]].forEach(([x, c, h]) => A.boule(x, h ? .04 : -.02, .08, .05, c, {n: 1, haut: melange(c, "#ffffff", .3)})); },
  plage: A => { A.boule(0, -.24, .03, [.27, .05, .06], "#F6DDA0", {n: 1}); for (let i = 0; i < 7; i++) { const a = (i - 3) * .3; A.tige([Math.sin(a) * .04, -.2, .05], [Math.sin(a) * .28, -.2 + Math.cos(a) * .4, .05], .03, "#FF9C88", {n: 6, r2: .065, haut: "#FFC2B2"}); A.boule(Math.sin(a) * .28, -.2 + Math.cos(a) * .4, .05, .064, "#FFC2B2", {n: 0}); } A.boite(0, -.25, .05, .12, .07, .07, "#F58A78"); A.forme(etoile(.06, 5, .5, .23, -.17), "#FF8A3A", {z: .06, ep: .03}); }
};
const sortie = q => A => {
  A.tige([0, 0, -.02], [0, 1.1, -.02], .08, "#A5683F", {n: 8, haut: "#C08052"}); A.forme(rect(1.42, 1.42, .24, 0, 0, 4), "#2B2348", {y: 1.72, z: -.06, ep: .13, b: .03}); A.forme(rect(1.31, 1.31, .2, 0, 0, 4), "#C08A54", {y: 1.72, z: .07, ep: .03, b: .01, haut: "#DDA76E"});
  A.dans({y: 1.72, z: .095}, () => { A.forme(rond(.55, 26), "#2B2348", {ep: .015}); A.forme(rond(.515, 26), "#FFFFFF", {ep: .028}); A.forme(rond(.46, 26), RONDS[q], {ep: .036}); A.dans({z: .03, e: 1.22}, () => IMAGES[q](A)); });
  touffe(A, 0, .03, .18, 7, .24);
};
Object.keys(RONDS).forEach(q => { LIEUX["qv_panneau_" + q] = sortie(q); });

/* ---------- Christmas ---------- */
LIEUX.pl_sapin_noel = A => {
  A.tour(0, 0, 0, [[0, 0], [.27, 0], [.34, .36], [.37, .36], [.37, .42], [.3, .42], [0, .38]], 12, ["#8A5636", "#A9683F", "#C08052", "#C98A5C", "#C98A5C", "#6E4630"]); [.08, .24].forEach(y => A.tour(0, y, 0, [[.29 + y * .16, 0], [.295 + (y + .06) * .16, .06]], 12, "#D93A46"));
  const H = hasard3D(4), et = [[1.02, .42, .95], [.82, .98, .82], [.62, 1.5, .74], [.42, 1.98, .72]], c = ["#FFD23F", "#FF6A7A", "#6CC4F8", "#FF9CC8", "#FFFFFF"];
  et.forEach(([R, y, h], e) => { const n = 16; A.tour(0, y, 0, [[0, .08], [R, 0], [R * .58, h * .36], [.03, h]], n, ["#125A40", (k, s) => k % 2 ? "#1F8F5E" : "#2AA56C", "#35B87C"], {pli: .2, a0: e * .2});
    const m = 13 - e * 2; for (let i = 0; i < m; i++) { const a = i / m * 2 * PI + e; A.boule(Math.sin(a) * R * .97, y + .0, Math.cos(a) * R * .97, .042, c[(i + e) % 5], {n: 0, mat: "lueur"}); }
    if (e < 3) A.tube(Array.from({length: 13}, (_, i) => { const a = i / 12 * 2 * PI; return [Math.sin(a) * R * .72, y + h * .27 - .05 * Math.abs(Math.sin(a * 2.5)), Math.cos(a) * R * .72]; }), .028, "#FFCF45", {n: 4, seg: 30}); });
  A.forme(etoile(.2, 5, .5, 0, 2.82), "#FFD94E", {z: -.05, ep: .1, b: .03, mat: "lueur"});
};
const cadeau = (A, x, z, w, h, c, r, ry) => A.dans({x, z, r: [0, ry, 0]}, () => { A.boite(0, 0, 0, w, h, w, c, {b: .02}); A.boite(0, h, 0, w + .06, h * .24, w + .06, melange(c, "#ffffff", .22), {b: .02}); [[w + .012, w * .16], [w * .16, w + .012]].forEach(([a, b]) => { A.boite(0, .005, 0, a, h, b, r, {b: 0}); A.boite(0, h - .002, 0, a + .06, h * .24 + .01, b + (b > a ? .06 : 0), r, {b: 0}); });
  [-1, 1].forEach(s => A.boule(s * w * .19, h * 1.33, 0, [w * .2, w * .09, w * .08], r, {n: 1, r: [0, 0, s * .45], haut: melange(r, "#ffffff", .3)})); A.boule(0, h * 1.28, 0, w * .07, r, {n: 0}); });
LIEUX.pl_cadeaux_noel = A => { cadeau(A, .08, -.18, .55, .52, "#4A86E8", "#FFFFFF", .1); cadeau(A, -.42, .08, .46, .36, "#EF4550", "#FFD23F", -.18); cadeau(A, .5, .14, .42, .3, "#FFC72E", "#EF4550", .25); };
