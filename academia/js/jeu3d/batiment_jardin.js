/* Académia en 3D : le Jardin des Éclats. Les lapins de verdure, le labyrinthe de haies (le plan : DEDALE, js/jeu/grand_batiment.js), la porte
   ronde fermée par une rose géante, le grand échiquier dont les pièces s'écartent à leur façon, les fleurs-marches qui poussent dans l'ordre
   d'une suite, puis la terrasse aux cristaux et le kiosque. Quand le trésor est gagné : un arc-en-ciel et des papillons. */
import {THREE, melange, hasard3D, PI, piece, coffre, plein, porteChef, prix, eau, modele, etoile} from "./batiment_outils.js";
import {parterre} from "./batiment_parterre.js";
export const THEME = {ciel: "#CDEBFB", mur: "#FFF1F4", bois: "#9A6240", boisClair: "#D29A68", vif: "#F07FB4", planche: ["#E8BE92", "#DEB284", "#F0CAA0"], pierre: "#E7DCEC", or: "#F2BC3D", haie: "#4E9F58", haieC: "#86CB6C", rose: "#FF8DBF", violet: "#A98BEA", sable: "#F6E2C6"};
const TAU = PI * 2, blanc = "#FFFFFF", noir = "#2B2733", FLEURS = ["#FF7FB6", "#FFD54A", "#FFFFFF", "#B79CFF", "#FF9A5C"];
const VERT = {bas: "#3C8A4E", base: "#5BB061", haut: "#A5DB83"}, ROSE = {bas: "#E070A8", base: "#F9A2CA", haut: "#FFD9EA"};
// a flower seen from above: its petals, its heart
function fleur(A, x, y, z, r, c, o = {}){ const n = o.n || 6; for (let i = 0; i < n; i++) { const a = i * TAU / n + (o.a || 0); A.boule(x + Math.cos(a) * r * .55, y, z + Math.sin(a) * r * .55, [r * .5, r * (o.h || .16), r * .36], c, {n: 1, r: [0, -a, 0], haut: melange(c, blanc, .35)}); } A.boule(x, y + r * .06, z, [r * .3, r * .2, r * .3], o.coeur || "#FFD54A", {n: 1, haut: "#FFE99A"}); }
const arbre = (A, x, z, e, c = VERT, y = 0) => A.dans({x, y, z, e}, () => { A.cyl(0, 0, 0, .13, 1.1, "#9A6240", {n: 7}); A.nuage([[0, 1.65, 0, .72], [-.5, 1.35, .1, .45], [.5, 1.4, 0, .47], [0, 1.35, .42, .42]], c, {n: 1}); });
// a rabbit cut out of a bush, its bow of flowers
function lapin(A, c){
  A.boule(0, .55, 0, [.78, .6, .6], VERT.base, {n: 2, haut: VERT.haut}).boule(0, 1.18, .28, [.48, .42, .42], VERT.base, {n: 2, haut: VERT.haut}).boule(0, .5, -.62, .2, "#D6F2B8", {n: 1});
  [-1, 1].forEach(s => { A.boule(s * .2, 1.78, .16, [.13, .42, .1], VERT.base, {n: 2, haut: VERT.haut, r: [0, 0, -s * .16]}).boule(s * .2, 1.78, .24, [.07, .3, .05], "#FFB9D6", {n: 1, r: [0, 0, -s * .16]}).boule(s * .19, 1.26, .66, [.055, .075, .035], noir, {n: 1}).boule(s * .175, 1.29, .69, .02, blanc, {n: 0}).boule(s * .42, .16, .42, [.24, .16, .32], VERT.haut, {n: 1}); });
  A.boule(0, 1.12, .7, [.06, .045, .04], "#FF7FB6", {n: 1}); [-1, 0, 1].forEach(i => A.boule(i * .24, .83, .52 - Math.abs(i) * .06, .1, i ? c : "#FFD54A", {n: 1}));
}
// a chess piece; each one keeps its own shape
export function piecesEchecs(A, sorte, c, x, y, z, e = 1){
  const s = melange(c, noir, .18), h = melange(c, blanc, .3);
  A.dans({x, y, z, e}, () => {
    const pion = sorte === "pion", H = pion ? .8 : 1.05; A.tour(0, 0, 0, [[.6, 0], [.62, .14], [.48, .24], [.5, .3], [.3, .44], [.23, H - .1], [.38, H], [.36, H + .08], [0, H + .1]], 18, [s, c, h, c, c, c, h, c]);
    if (pion) A.boule(0, 1.1, 0, .3, c, {n: 2, haut: h});
    if (sorte === "tour") { A.tour(0, 1.1, 0, [[.3, 0], [.46, .22], [.46, .48], [.32, .48], [.3, .4], [0, .4]], 18, [c, c, h, s, s]); for (let i = 0; i < 6; i++) { const a = i * TAU / 6; A.dans({x: Math.sin(a) * .39, y: 1.56, z: Math.cos(a) * .39, r: [0, a, 0]}, () => A.boite(0, 0, 0, .24, .18, .14, h, {b: .02})); } }
    if (sorte === "fou") A.tour(0, 1.1, 0, [[.2, 0], [.33, .2], [.3, .42], [.08, .72]], 16, [c, c, h]).boule(0, 1.9, 0, .1, h, {n: 1}).boite(.1, 1.42, .24, .07, .3, .14, s, {b: 0});
    if (sorte === "dame" || sorte === "roi") { A.tour(0, 1.1, 0, [[.2, 0], [.28, .3], [.44, .66], [.36, .66], [0, .6]], 16, [c, c, h, s]); if (sorte === "dame") { for (let i = 0; i < 8; i++) { const a = i * TAU / 8; A.boule(Math.sin(a) * .4, 1.8, Math.cos(a) * .4, .09, "#FFD54A", {n: 1}); } A.boule(0, 1.86, 0, .17, h, {n: 1}); } else { A.boule(0, 1.76, 0, [.32, .2, .32], h, {n: 1}).boite(0, 1.9, 0, .11, .42, .11, "#FFD54A", {b: .02}).boite(0, 2.05, 0, .34, .11, .11, "#FFD54A", {b: .02}); } }
    if (sorte === "cavalier") { A.boule(0, 1.35, -.02, [.27, .42, .32], c, {n: 2, haut: h}).boule(0, 1.72, .12, [.24, .26, .3], c, {n: 2, haut: h}).boule(0, 1.62, .4, [.18, .17, .26], h, {n: 2}); [-1, 1].forEach(k => A.tour(k * .13, 1.9, .02, [[.09, 0], [0, .24]], 6, h).boule(k * .22, 1.78, .24, [.03, .05, .045], noir, {n: 1}).boule(k * .1, 1.63, .62, .025, noir, {n: 0})); for (let i = 0; i < 5; i++) A.boule(0, 1.95 - i * .16, -.14 - Math.sin(i * .7) * .14, [.08, .12, .12], "#FFD54A", {n: 1}); }
  });
}

export const CHOSES = {
  // a chessboard on its little table
  echiquier(A, T){
    A.cyl(0, 0, 0, .5, .08, T.boisClair, {n: 16}).cyl(0, .08, 0, .12, .5, T.bois, {n: 8}).boite(0, .56, 0, 1.5, .1, 1.24, T.bois, {b: .03}); for (let i = 0; i < 8; i++) for (let j = 0; j < 8; j++) A.boite(-.56 + i * .16, .655, -.56 + j * .16, .16, .02, .16, (i + j) % 2 ? "#C77BA8" : "#FFF6EA", {b: 0});
    [["tour", -.56, -.56, 1], ["dame", -.08, -.4, 1], ["cavalier", .4, -.24, 1], ["roi", .08, .4, 0], ["fou", -.4, .24, 0], ["pion", .4, .24, 0], ["pion", -.08, .08, 0]].forEach(([s, x, z, k]) => piecesEchecs(A, s, k ? "#8D6CD8" : "#FFF0DC", x, .67, z, .2 + (s === "roi" || s === "dame" ? .03 : 0)));
  },
  // the solids: a cube, a cone, a ball, a cylinder
  solides(A, T){
    A.boite(0, 0, 0, 1.7, .16, 1, T.pierre, {b: .04}); A.dans({x: -.5, y: .16, z: .1, r: [0, .4, 0]}, () => A.boite(0, 0, 0, .52, .52, .52, "#F06A78", {b: .02, haut: "#FF9AA4"})); A.tour(.06, .16, -.16, [[.32, 0], [0, .86]], 22, "#FFC83D"); A.boule(.24, .4, .28, .24, "#4FB4EE", {n: 3, haut: "#A8DEFF"}); A.cyl(.62, .16, -.12, .2, .66, "#69C06A", {n: 22, dessus: "#A3E09A"}); A.tour(-.12, .16, .36, [[.18, 0], [0, .3]], 4, "#A98BEA");
  },
  // the string of beads, always in the same order
  perles(A, T){
    [-1, 1].forEach(s => A.cyl(s * .72, 0, 0, .2, .07, T.pierre, {n: 12}).cyl(s * .72, .05, 0, .045, 1.35, T.or, {n: 8}).boule(s * .72, 1.45, 0, .09, T.or, {n: 1})); const c = ["#F0596E", "#FFD03E", "#4FB4EE"], P = t => [-.72 + t * 1.44, 1.34 - Math.sin(t * PI) * .82, .04]; A.tube([0, .2, .4, .6, .8, 1].map(P), .018, "#8E8AA8", {n: 5, seg: 24}); for (let i = 1; i < 15; i++) A.boule(...P(i / 15), i % 3 === 1 ? .1 : .085, c[(i - 1) % 3], {n: 2, haut: melange(c[(i - 1) % 3], blanc, .4)});
  },
  // the nesting dolls, in order
  poupees(A){
    A.boite(0, 0, 0, 1.75, .1, .72, "#D29A68", {b: .03}); [[-.58, .92, "#F0596E", "#FFD54A"], [-.03, .7, "#4FA9DF", "#FF9FCB"], [.38, .5, "#69B86A", "#FFFFFF"], [.68, .33, "#A98BEA", "#FFD54A"]].forEach(([x, e, c, f]) => A.dans({x, y: .1, z: .05, e}, () => {
      A.tour(0, 0, 0, [[.3, 0], [.38, .22], [.38, .5], [.27, .76], [.29, .96], [.22, 1.18], [0, 1.28]], 18, [c, melange(c, blanc, .15), c, c, melange(c, blanc, .25), c]).boule(0, .98, .17, [.18, .18, .12], "#FFE1C4", {n: 2}); [-1, 1].forEach(s => A.boule(s * .07, 1, .285, [.02, .03, .01], noir, {n: 1}).boule(s * .115, .93, .265, .03, "#FF9FB0", {n: 0})); A.boule(0, 1.13, .17, [.16, .06, .1], "#7A4A33", {n: 1}); for (let i = 0; i < 5; i++) A.boule(Math.cos(i * TAU / 5) * .09, .4 + Math.sin(i * TAU / 5) * .09, .365, .05, f, {n: 1}); A.boule(0, .4, .39, .04, "#FFB03D", {n: 0}); }));
  }
};

export async function construire(B){
  const {G, T, poser, sensible, part} = B, H = 2.4, R = hasard3D(21);
  const flocon = (A, x, z, y, r) => { const c = FLEURS[Math.floor(R() * 5)]; A.fleurette([x, y, z], [0, 1, .5], r, c, c === "#FFD54A" ? "#FFFFFF" : "#FFD54A"); };
  campagne(B); parterre(B);
  /* the ground of each part, and the garden around it */
  poser(piece(A => {
    A.boite(22, -.03, 45.6, 4, .025, 7, T.sable, {b: 0}).boite(22, -.02, 39.5, 2.2, .018, 5.4, T.sable, {b: 0}); for (let i = 0; i < 26; i++) { const z = 37 + R() * 11.6, l = z > 42 ? 3.4 : 1.7; A.boule(22 + (R() - .5) * l, 0, z, [.14, .02, .1], melange(T.sable, "#D9B98F", R()), {n: 1}); }
    A.boite(22, -.3, 49.5, 2.4, .3, 1, T.pierre, {b: .03}).boite(22, .005, 49.45, 1.7, .05, .8, T.vif, {b: .02}).forme([[-.25, .1], [.25, .1], [0, -.2]], blanc, {ep: .02, x: 22, y: .06, z: 49.45, r: [-PI / 2, 0, 0]});
    // the great flower beds of the entrance
    for (const s of [-1, 1]) { for (let r = 0; r < (s < 0 ? 3 : 0); r++) { const z = 43.2 + r * 1.9; A.boite(22 + s * 8, -.02, z, 10.6, .16, 1, "#9C6B4A", {b: .05}); for (let i = 0; i < 17; i++) for (const d of [-.24, .24]) { const x = 22 + s * (3.05 + i * .61), c = FLEURS[(r + (i % 3)) % 5]; A.boule(x, .2, z + d, [.27, .16, .2], VERT.base, {n: 0, haut: VERT.haut}); A.fleurette([x, .42, z + d + .06], [0, 1, .55], .19, c, c === "#FFD54A" ? blanc : "#FFD54A"); } }
      // the lawn where the rabbits land, a low hedge behind it
      for (let i = 0; i < 9; i++) flocon(A, 22 + s * (2 + R() * 4.6), 37.4 + R() * 4, .06, .15); for (let i = 0; i < 6; i++) A.boule(22 + s * (8 + i * 1.15), .4, 39.4 + (i % 2) * .5, [.8, .62, .95], VERT.base, {n: 1, haut: VERT.haut}); }
  }));
  labyrinthe(B, R);
  lapins(B);

  /* the round gate in the hedge; all of it steps down when the hero is behind it */
  const F = new THREE.Group(), Fh = new THREE.Group(); F.position.z = 24.2; F.add(Fh); poser(F); let e = 1; B.suivre(o => { e = o.va(e, o.heros.z < 24.2 && o.heros.z > 12 ? .16 : 1, 7); F.scale.y = e; Fh.visible = e > .5; });
  F.add(piece(A => {
    for (const [a, b] of [[8.4, 20.3], [23.7, 35.6]]) { const n = Math.round((b - a) / .85); A.boite((a + b) / 2, 0, 0, b - a, 2.1, .7, VERT.base, {b: .12, haut: VERT.haut}); for (let i = 0; i <= n; i++) { const x = a + (b - a) * i / n; if (Math.abs(x - 27) < 1.7) continue; A.boule(x, 2.1, 0, [.62, .42, .52], VERT.base, {n: 1, haut: VERT.haut}); for (let k = 0; k < 2; k++) { const c = [T.rose, "#FFC3DE", "#F0596E"][Math.floor(R() * 3)]; A.boule(x + (R() - .5) * .6, .5 + R() * 1.7, .4, [.13, .13, .09], c, {n: 1, haut: melange(c, blanc, .4)}); } } }
    [20.3, 23.7].forEach(x => A.boite(x, 0, 0, .5, .4, 1, T.pierre, {b: .05}));
  }));
  Fh.add(piece(A => {
    A.anneau(22, 1.42, 0, 1.62, .26, T.mur, {n: 10, seg: 40}).anneau(22, 1.42, .16, 1.62, .15, T.rose, {n: 8, seg: 40}); for (let i = 0; i < 13; i++) { const a = PI * i / 12; fleur3(A, 22 + Math.cos(a) * 1.75, 1.42 + Math.sin(a) * 1.75, .34, .2, [T.rose, blanc, "#FFD54A"][i % 3]); }
    // two little pink domes on each side
    [13.6, 30.6].forEach(x => { [[-.7, -.5], [.7, -.5], [-.7, .5], [.7, .5]].forEach(([a, b]) => A.cyl(x + a, 2, b, .08, 1.3, blanc, {n: 8})); A.tour(x, 3.3, 0, [[1.18, -.1], [1.2, .05], [1.05, .5], [.6, .92], [.1, 1.12]], 20, i => i % 2 ? T.rose : "#FFC3DE").boule(x, 4.5, 0, .15, T.or, {n: 1}); });
  }));
  porteChef(B, F, 27, .4);
  // the great rose that shuts the gate: its petals fold away
  const petales = []; [[8, 1.02, .5, "#F587B8"], [7, .66, .42, "#FF9FCB"], [5, .32, .34, "#FFC3DE"]].forEach(([n, d, l, c], j) => { for (let i = 0; i < n; i++) { const a = i * TAU / n + j * .4, g = piece(A => A.boule(0, d, 0, [l, l * 1.15, .13], c, {n: 2, haut: melange(c, blanc, .3)}).boule(0, d + l * .5, .07, [l * .6, l * .42, .1], melange(c, blanc, .4), {n: 1})), m = new THREE.Group(); m.add(g); m.position.set(22, 1.42, .05 + j * .12); m.rotation.z = a; F.add(m); petales.push({g, m, a, j, i}); } });
  const coeur = piece(A => A.boule(0, 0, 0, [.3, .3, .18], "#FFD54A", {n: 2, haut: "#FFF0A8"})); coeur.position.set(22, 1.42, .45); F.add(coeur); let kr = 0;
  B.suivre(o => { kr = o.va(kr, part("porte"), 1.7); petales.forEach(({g, m, a, j, i}) => { const k = Math.min(1, Math.max(0, kr * 1.5 - (2 - j) * .22)); m.rotation.z = a + k * 1.1; g.scale.setScalar(Math.max(.001, 1 - k)); g.position.y = k * 1.2; m.visible = k < .97; m.rotation.x = o.calme ? 0 : Math.sin(o.t * 1.3 + i) * .03; }); coeur.scale.setScalar(Math.max(.001, 1 - kr * 1.6)); coeur.visible = kr < .6; });
  plein(B, F, "porte", 2.8, 2.6, .3, 22, 1.4, .2);
  echiquierGeant(B, R);

  /* the flowers that grow into steps, in the order of a pattern */
  poser(piece(A => { A.boite(22, -.02, 10.5, 4, .04, 3, "#9C6B4A", {b: 0}); for (let i = 0; i < 14; i++) A.boule(20.3 + R() * 3.4, .02, 9.3 + R() * 2.4, [.22, .06, .16], "#B98460", {n: 1});
    A.boite(22, 0, 4.4, 16, H - .02, 9, "#E9CFE0", {b: 0}); [[14, 20], [24, 30]].forEach(([a, b]) => { A.boite((a + b) / 2, 0, 10.4, b - a, H - .02, 3, "#E9CFE0", {b: 0}); for (let j = 0; j < 4; j++) for (let x = a - (j % 2) * .8; x < b; x += 1.6) { const x0 = Math.max(a, x), x1 = Math.min(b, x + 1.6); if (x1 - x0 > .1) A.boite((x0 + x1) / 2, j * .59, 11.95, x1 - x0 - .04, .56, .2, melange("#EBD3E4", blanc, R() * .7), {b: .04}); }
      for (let i = 0; i < 7; i++) { const x = a + .5 + i * .85; A.boule(x, H - .05, 12.02, [.5, .26, .3], VERT.base, {n: 1, haut: VERT.haut}).boule(x + .2, H - .4, 12.1, [.28, .34, .16], VERT.base, {n: 1}); flocon(A, x, 12.3, H - .1, .2); flocon(A, x + .3, 12.26, H - .45, .16); } });
    // the terrace: pale squares, low hedges around
    for (let z = 0; z < 12; z++) for (let x = 14; x < 30; x++) { if (z > 8 && x > 19 && x < 24) continue; A.boite(x + .5, H - .06, z + .5, .95, .06, .95, (x + z) % 2 ? "#FFF3F6" : "#F6DCEA", {b: .015}); }
    const bord = (x0, z0, x1, z1) => { const l = Math.hypot(x1 - x0, z1 - z0); A.boite((x0 + x1) / 2, H, (z0 + z1) / 2, x1 === x0 ? .4 : l, .48, x1 === x0 ? l : .4, VERT.base, {b: .1, haut: VERT.haut}); for (let i = 0; i < l; i += .8) flocon(A, x0 + (x1 - x0) * i / l, z0 + (z1 - z0) * i / l + .05, H + .52, .15); };
    [[14, 11.8, 19.8, 11.8], [24.2, 11.8, 30, 11.8], [19.8, 9.2, 19.8, 11.8], [24.2, 9.2, 24.2, 11.8], [13.95, .3, 13.95, 11.8], [30.05, .3, 30.05, 11.8]].forEach(q => bord(...q));
  }));
  const suite = [T.rose, "#FFD54A", "#8FC8FF"], n = 6, tiges = Array.from({length: n}, (_, i) => { const h = (i + 1) * H / n - .02, z = 12 - (i + .5) * .5, g = piece(A => [-1.35, 0, 1.35].forEach((d, k) => { A.cyl(d, 0, -.12, .1, h - .06, "#5BB061", {n: 7}); if (h > .7) A.boule(d + .2, h * .45, -.1, [.26, .05, .12], "#86CB6C", {n: 1, r: [0, 0, .5]}); A.cyl(d, h - .1, 0, .5, .08, melange(suite[i % 3], noir, .06), {n: 14}); fleur(A, d, h - .05, 0, .76, suite[i % 3], {n: 8, h: .08, coeur: i % 3 === 1 ? blanc : "#FFE27A", a: k * .3}); })); g.position.set(22, 0, z); poser(g); return {g, k: 0}; });
  B.suivre(o => tiges.forEach((b, i) => { b.k = o.va(b.k, i < Math.round(part("escalier") * n) ? 1 : 0, 2 + (i % 3) * .4); b.g.scale.set(.25 + .75 * b.k, Math.max(.001, b.k), 1); b.g.visible = b.k > .02; }));
  plein(B, G, "escalier", 4, .3, 3, 22, .15, 10.5);

  /* the terrace: two crystals to light, the star that shuts the way */
  const gemme = (A, x, y, z, r, h, c) => A.tour(x, y, z, [[0, 0], [r, h * .32], [r * .82, h * .62], [0, h]], 6, [melange(c, noir, .08), c, melange(c, blanc, .45)]);
  const cristal = (id, x, c) => { const q = passage(id, B.region); sensible(poser(piece(A => { A.boite(x, H, 6.4, 1, .2, .8, blanc, {b: .05}).tour(x, H + .2, 6.4, [[.34, 0], [.2, .2], [.2, .4], [.42, .6], [.36, .62], [0, .56]], 12, [T.pierre, blanc, T.pierre, T.or]); })), q.x, q.y);
    const g = piece(A => gemme(A, 0, -.55, 0, .36, 1.1, c)), l = piece(A => { gemme(A, 0, -.55, 0, .37, 1.12, melange(c, blanc, .35));}, {jette: false}), eclat = piece(A => { for (let i = 0; i < 6; i++) { const a = i * TAU / 6; A.dans({x: Math.cos(a) * .72, y: Math.sin(a * 2) * .2, z: Math.sin(a) * .72}, () => A.forme(etoile(.12, 4, .35), "#FFF2A8", {ep: .03, mat: "lueur"})); } }, {jette: false});
    for (const m of [g, l, eclat]) { m.position.set(x, H + 1.4, 6.4); poser(m); sensible(m, q.x, q.y); } let k = 0, r = 0;
    B.suivre(o => { k = o.va(k, part(id) >= 1 ? 1 : 0, 2); if (!o.calme) r += o.dt * (.4 + k * 1.6); const y = H + 1.42 + (o.calme ? 0 : Math.sin(o.t * 2 + x) * .06); for (const m of [g, l, eclat]) { m.position.y = y; m.rotation.y = m === eclat ? -r : r; } l.visible = eclat.visible = k > .5; g.visible = k <= .5; });
    plein(B, G, id, 1.5, 2.2, 1.1, x, H + 1.1, 6.5);
    // its beam runs along the ground to the star
    const s = x < 22 ? 1 : -1, f = piece(A => A.boite(.5, 0, 0, 1, .05, .13, melange(c, blanc, .35), {b: 0, mat: "lueur"}), {jette: false}); f.position.set(x + s * .5, H + .04, 5.95); poser(f); B.suivre(() => { const L = Math.max(.001, k * (Math.abs(22 - x) - 1.6)); f.scale.x = s * L; f.visible = k > .02; }); };
  cristal("levier_g", 15.5, "#FF6FAF"); cristal("levier_d", 28.5, "#4FA9F0");
  poser(piece(A => { for (const [a, b] of [[14.2, 20.8], [23.2, 29.8]]) for (let x = a + .3; x < b; x += .55) { const h = .5 + R() * .5, c = [T.rose, T.violet, "#8FC8FF"][Math.floor(R() * 3)]; A.dans({x, y: H - .04, z: 5.45, r: [0, R(), (R() - .5) * .3]}, () => A.tour(0, 0, 0, [[.2, 0], [.24, h * .7], [0, h]], 6, [c, melange(c, blanc, .4)])); } [20.7, 23.3].forEach(x => { A.boite(x, H, 5.5, .5, .5, .5, blanc, {b: .05}); gemme(A, x, H + .5, 5.5, .3, 1.35, T.violet); }); }));
  [["levier_g", -1, "#FF8DBF"], ["levier_d", 1, "#7FC4FA"]].forEach(([id, s, c]) => { const g = new THREE.Group(); g.position.set(22, H + .95, 5.5); g.add(piece(A => { for (const a of [-s * PI / 2, PI / 6, -PI / 6]) A.dans({x: s * Math.cos(a) * .1, y: Math.sin(a) * .1, r: [0, 0, s * (a - PI / 2)]}, () => A.tour(0, 0, 0, [[0, 0], [.22, .3], [.18, .6], [0, .95]], 6, [c, melange(c, blanc, .25), melange(c, blanc, .5)])); })); poser(g); sensible(g, 21, 5); let k = 0; B.suivre(o => { k = o.va(k, part(id) >= 1 ? 1 : 0, 2.4); g.position.x = 22 + s * k * 1.25; g.position.y = H + .95 + k * .1; g.rotation.z = -s * k * 1.2; g.scale.setScalar(1 - k * .55); }); }); plein(B, G, "grille", 2.2, 1.9, .3, 22, H + .95, 5.5);
  // the pavilion at the very end
  poser(piece(A => {
    const z = -2.6, r = 3.1; A.tour(22, H - .05, z, [[r + .5, 0], [r + .5, .2], [r + .35, .26], [0, .26]], 32, [T.pierre, blanc, "#F6DCEA"]); for (let i = 0; i < 10; i++) { const a = i * TAU / 10 + PI / 10, x = 22 + Math.sin(a) * r, Z = z + Math.cos(a) * r; A.cyl(x, H + .4, Z, .13, 2.5, blanc, {n: 10}).boite(x, H + .2, Z, .42, .2, .42, T.pierre, {b: .03}).boite(x, H + 2.86, Z, .4, .16, .4, blanc, {b: .03}); fleur3(A, x, H + 2.75, Z + .2, .2, i % 2 ? T.rose : "#FFD54A"); }
    A.tour(22, H + 3, z, [[r + .45, 0], [r + .5, .16], [r + .3, .3]], 40, [blanc, T.or]); A.surface((u, v) => { const a = u * TAU, k = Math.cos(v * PI / 2 * .98) ** .8; return [22 + Math.sin(a) * (r + .3) * k, H + 3.3 + Math.sin(v * PI / 2) * 2.3, z + Math.cos(a) * (r + .3) * k]; }, 40, 8, u => Math.floor(u * 20 - .01) % 2 ? "#FF9FCB" : "#FFC9E0"); A.tour(22, H + 5.5, z, [[.4, 0], [.2, .14], [.08, .24]], 12, T.or); gemme(A, 22, H + 5.7, z, .36, 1.2, "#FFE27A");
    for (let i = 0; i < 9; i++) A.surface((u, v) => { const a = PI * (.62 + (i + u) / 9 * .76); return [22 + Math.sin(a) * r * .97, H + .3 + v * 2.6, z + Math.cos(a) * r * .97]; }, 2, 1, (u, v) => v ? "#FFC6DF" : "#FFE8F2", {dos: "#FFD9EA"});
  }));
  prix(B, (i, c) => piece(A => { const x = 19.6 + i * .8, y = H + 3.12, z = .85 - Math.abs(i - 3) ** 2 * .12; rose(A, x, y, z, .33, c); }));
  // the singing fountain
  sensible(poser(piece(A => { const x = 28.2, z = 2.2; A.cyl(x, H, z, 1.05, .4, T.pierre, {n: 24, dessus: "#8FD9F7"}).anneau(x, H + .42, z, 1, .11, blanc, {r: [PI / 2, 0, 0], n: 7, seg: 28}).cyl(x, H + .3, z, .14, .9, blanc, {n: 10}).tour(x, H + 1.1, z, [[.1, 0], [.52, .16], [.55, .26], [0, .2]], 18, [blanc, T.pierre, "#8FD9F7"]); for (let i = 0; i < 8; i++) { const a = i * TAU / 8; A.tube([[x, H + 1.75, z], [x + Math.sin(a) * .35, H + 1.8, z + Math.cos(a) * .35], [x + Math.sin(a) * .72, H + .45, z + Math.cos(a) * .72]], .028, "#C9EFFF", {n: 4, seg: 8}); } gemme(A, x, H + 1.5, z, .16, .5, T.rose); })), 27, 2);
  const zone = new THREE.Mesh(new THREE.BoxGeometry(2.2, 2.1, 1.8).translate(28.2, H + 1.05, 2.2), new THREE.MeshBasicMaterial({visible: false})); poser(zone); sensible(zone, 27, 2);
  fete(B, H);
  (await Promise.all([coffre(B, "coffre_g", "chest", 15.5, 29.4, 0, .6), coffre(B, "coffre_d", "chest", 31.5, 29.4, 0, .6), coffre(B, "tresor", "chest-gold", 22, 2.3, H, 1.15), modele("coin-stack-medium", 20.6, H, 2, 1.3), modele("coin-stack-medium", 23.5, H, 2.2, 1.6, 1)])).forEach(o => o && G.add(o));
}
// a flower facing us, and a rose
function fleur3(A, x, y, z, r, c){ for (let i = 0; i < 5; i++) { const a = i * TAU / 5 + .3; A.boule(x + Math.cos(a) * r * .55, y + Math.sin(a) * r * .55, z, [r * .45, r * .45, r * .2], c, {n: 1}); } A.boule(x, y, z + r * .15, r * .3, c === "#FFD54A" ? blanc : "#FFD54A", {n: 0}); }
function rose(A, x, y, z, r, c){ [-1, 1].forEach(s => A.boule(x + s * r * .85, y - r * .3, z - .03, [r * .5, r * .22, r * .12], "#5BB061", {n: 1, r: [0, 0, s * .5]})); [[7, .66, .42], [5, .36, .36]].forEach(([n, d, l], j) => { for (let i = 0; i < n; i++) { const a = i * TAU / n + j * .5; A.boule(x + Math.cos(a) * r * d, y + Math.sin(a) * r * d, z + j * r * .16, [r * l, r * l, r * .2], melange(c, j ? blanc : noir, j ? .2 : .07), {n: 1}); } }); A.boule(x, y, z + r * .36, [r * .26, r * .26, r * .16], melange(c, blanc, .4), {n: 1}); }

/* the hedges of the maze: one volume each tile, joined to its neighbours, low enough to see the paths behind them */
function labyrinthe(B, R){
  const {T, poser} = B, D = B.plan.dedale, X0 = 9, Z0 = 25, W = D[0].length, h = .56, haie = (x, y) => D[y] && D[y][x] === "#", chose = new Set(); GRANDS[B.region].plan.choses.forEach(([x, y]) => { chose.add(x + "," + y); chose.add((x + 1) + "," + y); });
  const pleine = (x, y) => haie(x, y) && !chose.has((x + X0) + "," + (y + Z0));
  poser(piece(A => {
    A.boite(X0 + W / 2, -.03, Z0 + 6, W + .6, .024, 12.4, T.sable, {b: 0}); for (let i = 0; i < 90; i++) A.boule(X0 + R() * W, 0, Z0 + R() * 12, [.13, .018, .09], melange(T.sable, "#D9B98F", R()), {n: 0});
    const bloc = (x, z, w, d) => A.boite(x, 0, z, w, h, d, VERT.base, {b: .1, haut: VERT.haut});
    for (let y = 0; y < 12; y++) for (let x = 0; x < W; x++) if (pleine(x, y)) { let l = 1; if (!pleine(x - 1, y)) { while (pleine(x + l, y)) l++; if (l > 1 || !pleine(x, y - 1) && !pleine(x, y + 1)) bloc(X0 + x + l / 2, Z0 + y + .5, l - .3, .66); } if (pleine(x, y) && !pleine(x, y - 1) && pleine(x, y + 1)) { let k = 1; while (pleine(x, y + k)) k++; bloc(X0 + x + .5, Z0 + y + k / 2, .7, k - .3); }
      if (R() < .55) { const a = X0 + x + .3 + R() * .4, b = Z0 + y + .35 + R() * .4, c = FLEURS[Math.floor(R() * 5)]; A.fleurette([a, h + .05, b], [0, 1, .45], .16, c, c === "#FFD54A" ? blanc : "#FFD54A"); } if ((x + y) % 5 === 0) A.boule(X0 + x + .5, h, Z0 + y + .5, [.32, .24, .3], VERT.base, {n: 1, haut: VERT.haut}); }
    chose.forEach(k => { const [x, z] = k.split(",").map(Number); A.boite(x + .5, -.01, z + .5, 1, .03, .96, "#F9D5E4", {b: 0}); });
    // round trees at the four corners
    [[8.2, 26.4], [36, 26.4], [8.2, 35.4], [36, 35.4]].forEach(([x, z]) => { A.boite(x, 0, z, .9, .5, .9, blanc, {b: .05}).boite(x, .12, z + .46, .64, .26, .02, T.rose, {b: 0}); arbre(A, x, z, .9, ROSE, .36); });
  }));
}
/* four rabbits of leaves sleep on the way; each answer wakes some of them, and they hop aside */
function lapins(B){
  const {G, poser, part, sensible} = B, l = [0, 1, 2, 3].map(i => { const g = new THREE.Group(), s = i % 2 ? 1 : -1; g.add(piece(A => lapin(A, FLEURS[[0, 3, 4, 2][i]]))); g.position.set(22, 0, 41.1 - i * 1.15); poser(g); sensible(g, 21, 41); return {g, s, k: 0, i}; });
  B.suivre(o => l.forEach(b => { const va = b.i < Math.round(part("lapins") * 4) ? 1 : 0; b.k = o.calme ? va : va > b.k ? Math.min(va, b.k + o.dt * .75) : va < b.k ? va : b.k; const k = b.k, saut = Math.abs(Math.sin(k * PI * 2)); b.g.position.x = 22 + b.s * k * (3 + (b.i > 1 ? .5 : 0)); b.g.position.y = saut * .9; b.g.rotation.y = b.s * (k < 1 ? Math.min(1, k * 6) * 1.3 : .35); const r = o.calme ? 0 : Math.sin(o.t * 2 + b.i) * .025; b.g.scale.set(1.12 - saut * .1, (k ? 1.12 : 1) + saut * .12 + r, 1.05); }));
  plein(B, G, "lapins", 2.2, 1.8, 5, 22, .9, 39.5);
}
/* the great chessboard: the rook goes straight, the knight jumps, the queen goes far, the bishop goes across */
function echiquierGeant(B, R){
  const {G, T, poser, part, sensible} = B, clair = "#FFF6EA", fonce = "#C98AB4", mauve = "#8D6CD8", creme = "#FFEBCF";
  poser(piece(A => { A.boite(22, -.03, 18, 16.6, .02, 12.4, T.pierre, {b: 0}); for (let i = 0; i < 8; i++) for (let j = 0; j < 5; j++) A.boite(15 + i * 2, -.06, 14 + j * 2, 1.96, .06, 1.96, (i + j) % 2 ? fonce : clair, {b: .02}); A.boite(22, -.05, 12.5, 16, .05, .96, "#F6DCEA", {b: 0}).boite(22, -.05, 23.5, 16, .05, .96, "#F6DCEA", {b: 0});
    for (const x of [13.55, 30.45]) { A.boite(x, 0, 18, .6, .56, 11.8, VERT.base, {b: .1, haut: VERT.haut}); for (let z = 12.6; z < 23.6; z += .8) { const c = FLEURS[Math.floor(R() * 5)]; A.fleurette([x, .62, z], [0, 1, .45], .17, c, c === "#FFD54A" ? blanc : "#FFD54A"); } }
    [["pion", mauve, 15, 16], ["roi", mauve, 15, 14], ["pion", creme, 29, 16], ["roi", creme, 29, 14], ["pion", creme, 27, 16]].forEach(([s, c, x, z]) => piecesEchecs(A, s, c, x, 0, z, 1.12)); }));
  const l = [["tour", mauve, 21, 16, 19, 16], ["cavalier", creme, 21, 14, 17, 16], ["dame", mauve, 23, 14, 27, 14], ["fou", creme, 23, 16, 25, 14]].map(([s, c, x, z, x1, z1], i) => { const g = piece(A => piecesEchecs(A, s, c, 0, 0, 0, 1.18)); g.position.set(x, 0, z); poser(g); sensible(g, 21, 16); return {g, x, z, x1, z1, i, k: 0, saute: s === "cavalier"}; });
  B.suivre(o => l.forEach(b => { b.k = o.va(b.k, b.i < Math.round(part("pieces") * 4) ? 1 : 0, 2.2); const k = b.k; b.g.position.set(b.x + (b.x1 - b.x) * k, b.saute ? Math.sin(k * PI) * 1.9 : 0, b.z + (b.z1 - b.z) * k); })); plein(B, G, "pieces", 3.6, 1.9, 3.2, 22, .95, 15.4);
}
/* the day the treasure is won: a rainbow, butterflies; every day, a few petals in the wind */
function fete(B, H){
  const {T, poser, part} = B, arc = piece(A => ["#F0596E", "#FF9A4A", "#FFD54A", "#69C06A", "#4FB4EE", "#8D6CD8"].forEach((c, i) => A.surface((u, v) => { const a = PI * u, r = 15 - i * .6 - v * .62; return [22 - Math.cos(a) * r, -1 + Math.sin(a) * r * .72, -9]; }, 40, 1, c, {mat: "lueur", dos: c})), {jette: false}); poser(arc); let k = 0; B.suivre(o => { k = o.va(k, part("tresor") >= 1 ? 1 : 0, 1.2); arc.visible = k > .02; arc.scale.y = Math.max(.001, k); });
  const ailes = ["#FF8DBF", "#7FC4FA", "#FFD54A", "#A98BEA", "#FF9A5C"].map((c, i) => { const g = new THREE.Group(), a = [-1, 1].map(s => { const m = piece(A => A.boule(s * .17, 0, -.05, [.17, .02, .14], c, {n: 1}).boule(s * .13, 0, .12, [.12, .02, .1], melange(c, blanc, .4), {n: 1}), {jette: false}); g.add(m); return m; }); g.add(piece(A => A.boule(0, 0, 0, [.025, .025, .17], noir, {n: 1}), {jette: false})); poser(g); return {g, a, i}; });
  B.suivre(o => ailes.forEach(({g, a, i}) => { const v = (o.calme ? 1 : o.t * .35) + i * 1.3, pres = part("tresor") >= 1 && o.heros.z < 9, cx = pres ? 22 : 13 + i * 4.5, cz = pres ? 3.4 : 30 + (i % 2) * 14 - (i === 3 ? 26 : 0), y = pres || cz < 9 ? H + 1.7 : 1.5; g.position.set(cx + Math.cos(v) * (pres ? 2.6 : 2.2), y + Math.sin(v * 2.3) * .35, cz + Math.sin(v) * 1.5); g.rotation.y = -v; const b = o.calme ? .4 : Math.sin(o.t * 11 + i) * .9; a[0].rotation.z = -b; a[1].rotation.z = b; }));
  const n = 46, p = new THREE.InstancedMesh(new THREE.CircleGeometry(.085, 5), new THREE.MeshBasicMaterial({color: "#FFB3D2", side: THREE.DoubleSide}), n), O = new THREE.Object3D(); p.frustumCulled = false; poser(p);
  B.suivre(o => { const t = o.calme ? 3 : o.t; for (let i = 0; i < n; i++) { const v = (t * (.05 + (i % 5) * .008) + i * .137) % 1; O.position.set(o.heros.x - 9 + ((i * 7.3 + t * .5) % 18), 6.5 * (1 - v) + (o.heros.z < 10 ? H : 0), o.heros.z - 8 + (i * 3.7) % 13); O.rotation.set(t * 1.4 + i, t + i * 2, 0); O.updateMatrix(); p.setMatrixAt(i, O.matrix); } p.instanceMatrix.needsUpdate = true; });
}
/* around: lawns, cherry trees, round hills, three balloons */
function campagne(B){
  const {T, poser} = B, H = hasard3D(12), h = "#A3D984";
  poser(piece(A => {
    A.boite(22, -.6, 20, 150, .54, 130, h, {b: 0});
    for (let i = 0; i < 40; i++) { const x = i % 2 ? 38.5 + H() * 14 : 5.5 - H() * 14, z = -6 + H() * 56; arbre(A, x, z, 1.4 + H() * 1.1, i % 3 ? VERT : ROSE); } [[11, 21, 1.5], [33, 21, 1.5], [10.8, 15, 1.6], [33.2, 14, 1.7], [11, 8, 1.8], [33.4, 7, 1.7], [11.6, 1, 1.6], [32.8, 0, 1.8]].forEach(([x, z, e], i) => arbre(A, x, z, e, i % 2 ? ROSE : VERT));
    [[-20, -26, 20], [4, -34, 17], [36, -36, 20], [64, -26, 21], [-36, 10, 14], [80, 10, 14]].forEach(([x, z, r], i) => A.boule(x, -4, z, [r, r * .5, r * .6], melange("#8CCB78", "#C1E6A4", (i % 3) / 2), {n: 2}));
    for (let i = 0; i < 90; i++) { const x = i % 2 ? 31.5 + H() * 14 : 12.5 - H() * 14, z = -2 + H() * 26; A.fleurette([x, .02, z], [0, 1, .3], .18, FLEURS[i % 5], i % 5 === 1 ? blanc : "#FFD54A"); }
  }));
  eau(B, 40.5, 40, 8, 5, -.03, "#7FD0F2");
  [[6, 9, -16, "#FF8DBF", "#FFF1F4"], [31, 11, -20, "#7FC4FA", "#FFE27A"], [44, 8, -13, "#FFD54A", "#FF9A5C"]].forEach(([x, y, z, a, b], i) => { const g = piece(A => { A.surface((u, v) => { const t = u * TAU, r = Math.sin(Math.min(1, v * 1.02) * PI) ** .75 * (v < .5 ? 1.25 + v * .9 : 1.7) + .2; return [Math.sin(t) * r, v * 4.4, Math.cos(t) * r]; }, 24, 10, u => Math.floor(u * 12 - .01) % 2 ? a : b); A.boite(0, -1.3, 0, .8, .6, .8, "#B5794C", {b: .06}); [[-.3, -.3], [.3, -.3], [-.3, .3], [.3, .3]].forEach(([p, q]) => A.tige([p, -.75, q], [p * .8, .15, q * .8], .025, "#8A5A3C", {n: 4})); }); poser(g); B.suivre(o => g.position.set(x + (o.calme ? 0 : Math.sin(o.t * .1 + i * 2) * 2), y + (o.calme ? 0 : Math.sin(o.t * .5 + i) * .4), z)); });
}
