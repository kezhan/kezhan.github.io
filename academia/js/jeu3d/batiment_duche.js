/* Académia en 3D : le château du Duché. Les vignes, le pont-levis sur les douves, la cour, la salle des fêtes et sa herse ; puis on
   descend dans les casemates, où les lanternes s'allument, et l'on remonte sur la terrasse, devant le donjon et le viaduc.
   Quand le grand coffre est ouvert, un feu d'artifice éclate au-dessus du château. */
import {THREE, melange, hasard3D, PI, piece, planches, rampe, coffre, plein, porteChef, prix, eau, modele} from "./batiment_outils.js";
import {balance} from "./batiment_balance.js";
export const THEME = {ciel: "#BFE3F7", mur: "#FFEBE9", bois: "#7A4A33", boisClair: "#B0764A", vif: "#4FA9DF", planche: ["#DDB07C", "#D3A36E", "#E6BC8A"], pierre: "#DCCBCA", or: "#F2BC3D", rouge: "#DB4250", rougeS: "#B5303F", bleu: "#5FB9EA", roche: "#9C8E86"};
const TAU = PI * 2, blanc = "#FFFFFF", noir = "#2B2733";
const ecu = (e, x = 0, y = 0) => [[-.8, .9], [-.8, -.1], [-.55, -.65], [0, -1], [.55, -.65], [.8, -.1], [.8, .9]].map(([a, b]) => [x + a * e, y + b * e]);
const couronne = (A, x, y, z, r, c) => { A.cyl(x, y, z, r, r * .5, c, {n: 14}); for (let i = 0; i < 6; i++) { const a = i * TAU / 6; A.tour(x + Math.sin(a) * r * .82, y + r * .45, z + Math.cos(a) * r * .82, [[r * .24, 0], [0, r * .6]], 5, c).boule(x + Math.sin(a) * r * .82, y + r * 1.1, z + Math.cos(a) * r * .82, r * .14, "#FFE9A0", {n: 0}); } };
// a round tower: its stones, its slits, its pointed roof
function tour(A, T, x, z, r, h, o = {}){
  A.tour(x, o.y || 0, z, [[r * 1.12, 0], [r, .5], [r, h - .35], [r * 1.18, h - .1], [r * 1.18, h + .3]], 20, [T.pierre, T.mur, T.pierre, T.pierre]);
  A.cyl(x, (o.y || 0) + h + .05, z, r * 1.1, .05, melange(T.pierre, noir, .25), {n: 20});
  const H = hasard3D(Math.round(x * 3 + z)); for (let i = 0; i < 10; i++) { const a = H() * PI - PI / 2, y = (o.y || 0) + .7 + H() * (h - 1.4); A.dans({x: x + Math.sin(a) * r, y, z: z + Math.cos(a) * r, r: [0, a, 0]}, () => A.boite(0, 0, 0, .42, .2, .05, melange(T.pierre, T.mur, H()), {b: .02})); }
  [-.5, .5].forEach((a, i) => A.dans({x: x + Math.sin(a) * r, y: (o.y || 0) + h * (.4 + i * .22), z: z + Math.cos(a) * r, r: [0, a, 0]}, () => A.boite(0, 0, 0, .3, .62, .08, T.pierre, {b: .03}).boite(0, .08, .04, .16, .46, .03, "#FFE3A0", {b: 0, mat: "lueur"})));
}
const chapeau = (A, T, x, y, z, r, h, c) => { A.tour(x, y, z, [[r * 1.32, -.06], [r * 1.28, .06], [r * .7, h * .45], [0, h]], 20, (i) => i % 2 ? c : melange(c, noir, .12)).boule(x, y + h + .06, z, .11, T.or, {n: 1}); };
const drapeau = (A, x, y, z, e = 1) => { A.cyl(x, y, z, .045 * e, 1.7 * e, "#E7ECF6", {n: 6}).boule(x, y + 1.74 * e, z, .08 * e, "#F2BC3D", {n: 1}); ["#5FB9EA", blanc, "#DB4250"].forEach((c, i) => A.surface((u, v) => { const X = u * 1.1 * e; return [x + .04 + X, y + (.95 + (i + v) * .23) * e + Math.sin(u * 5) * .05 * e, z + Math.sin(u * 5) * .08 * e]; }, 6, 1, c, {dos: c})); };
const arbreRond = (A, x, z, e, y = 0, c = {bas: "#3E9152", base: "#62B566", haut: "#A6DB87"}) => A.dans({x, y, z, e}, () => { A.cyl(0, 0, 0, .13, 1.1, "#8A5A3C", {n: 7}); A.nuage([[0, 1.65, 0, .72], [-.5, 1.35, .1, .45], [.5, 1.4, 0, .47], [0, 1.35, .42, .42]], c, {n: 1}); });

export const CHOSES = {
  // the red lion and its crown, sitting on a stone
  lion(A, T){
    A.boite(0, 0, 0, 1.5, .26, .95, T.pierre, {b: .05}).boite(0, .26, 0, 1.3, .06, .8, T.bleu, {b: .02}); const r = "#E2485A", c = "#F0707E", m = "#B5303F", cr = "#FFE1C4";
    A.boule(0, .78, -.1, [.42, .5, .4], r, {n: 2, haut: c}).boule(0, .74, .18, [.26, .34, .18], cr, {n: 2}); for (let i = 0; i < 11; i++) { const a = i * TAU / 11; A.boule(Math.cos(a) * .4, 1.42 + Math.sin(a) * .38, -.02, [.19, .19, .2], m, {n: 1}); } A.boule(0, 1.42, .08, [.4, .37, .34], r, {n: 2, haut: c}).boule(0, 1.31, .36, [.21, .15, .14], cr, {n: 2}).boule(0, 1.39, .49, [.075, .05, .045], noir, {n: 1});
    [-1, 1].forEach(s => { A.boule(s * .16, 1.49, .375, [.05, .066, .03], noir, {n: 1}).boule(s * .148, 1.515, .4, .018, blanc, {n: 1}).boule(s * .33, 1.72, .02, [.12, .12, .07], c, {n: 1}).boule(s * .19, .46, .3, [.13, .2, .15], r, {n: 1}).boule(s * .19, .37, .42, [.14, .08, .16], c, {n: 1}).boule(s * .37, .45, .05, [.19, .17, .32], r, {n: 1}); });
    A.tube([[.3, .42, -.35], [.7, .5, -.3], [.78, .95, -.2], [.62, 1.2, -.2]], .055, r, {n: 7, seg: 14}).boule(.6, 1.27, -.2, [.14, .17, .13], m, {n: 1}); couronne(A, 0, 1.76, .02, .25, T.or);
  },
  // the potatoes in their crate, and the golden cakes in the pan
  pommes_de_terre(A, T){
    for (const [y, z] of [[.05, .42], [.28, .42], [.05, -.42], [.28, -.42]]) A.boite(-.42, y, z, 1.05, .19, .06, T.boisClair, {b: .015}); [-.93, .09].forEach(x => [.05, .28].forEach(y => A.boite(x, y, 0, .06, .19, .86, T.boisClair, {b: .015}))); A.boite(-.42, 0, 0, 1, .3, .8, T.bois, {b: 0});
    const H = hasard3D(6); for (let i = 0; i < 17; i++) A.boule(-.42 + (H() - .5) * .8, .46 + H() * .16 + (i > 11 ? .1 : 0), (H() - .5) * .6, [.17, .12, .13], melange("#C99A5E", "#E3BF86", H()), {n: 1, r: [0, H() * 3, H()]});
    A.cyl(.55, 0, .02, .36, .3, "#6A6488", {n: 16}); for (let i = 0; i < 5; i++) { const a = i * TAU / 5; A.tour(.55 + Math.cos(a) * .2, .3, .02 + Math.sin(a) * .2, [[.08, 0], [.05, .12], [0, .22]], 6, i % 2 ? "#FF9A3C" : "#FFD257", {mat: "lueur"}); }
    A.tour(.55, .46, .02, [[.05, 0], [.42, .02], [.48, .14], [.44, .14], [.38, .05], [0, .05]], 20, "#4A4F66").tige([.98, .55, .1], [1.5, .66, .3], .045, T.bois); [[-.17, -.1], [.17, -.08], [0, .19]].forEach(([x, z]) => A.cyl(.55 + x, .52, .02 + z, .155, .06, "#D9902F", {n: 11, dessus: "#F2B650"}));
  },
  // three school books, one for each language, an apple and a pencil
  ecole(A, T){
    A.boite(0, .5, 0, 1.6, .09, .95, T.boisClair, {b: .03}).boite(0, .12, .05, 1.3, .06, .5, T.bois, {b: .01}); [[-.66, -.34], [.66, -.34], [-.66, .34], [.66, .34]].forEach(([x, z]) => A.boite(x, 0, z, .1, .52, .1, T.bois, {b: .02}));
    [["#4FA9DF", 0], ["#F2BC3D", -.14], ["#DB4250", .12]].forEach(([c, r], i) => A.dans({x: -.3, y: .59 + i * .17, z: 0, r: [0, r, 0]}, () => { A.boite(0, 0, 0, .8, .035, .58, c, {b: .01}).boite(.015, .03, 0, .75, .1, .53, "#FFFAEA", {b: 0}).boite(0, .125, 0, .8, .035, .58, c, {b: .01}).boite(-.39, 0, 0, .035, .16, .58, c, {b: .01}); }));
    A.dans({x: -.3, y: 1.105, r: [-PI / 2, 0, .12]}, () => A.forme(ecu(.16), blanc, {ep: .02})); A.boule(.4, .72, .08, [.15, .14, .15], "#E2433C", {n: 2, haut: "#F47C6C"}).tige([.4, .84, .08], [.43, .95, .08], .015, T.bois).boule(.5, .93, .08, [.08, .02, .045], "#4FA35A", {n: 1}); A.tige([.15, .61, .34], [.68, .61, .28], .03, "#F2BC3D").tige([.68, .61, .28], [.76, .61, .27], .03, "#FFE1C4", {r2: .004});
  },
  // the clever fox, sitting, its tail around its feet
  renard(A){
    A.cyl(0, 0, 0, .82, .14, "#7DBD60", {n: 20}); const r = "#EE8238", c = "#F8A45C", n = "#4A2E2A"; A.boule(0, .62, -.06, [.35, .5, .36], r, {n: 2, haut: c}).boule(0, .62, .2, [.21, .36, .17], blanc, {n: 2}); [-1, 1].forEach(s => A.cyl(s * .15, .12, .24, .085, .4, n, {n: 8}).boule(s * .15, .17, .32, [.1, .07, .13], n, {n: 1}));
    A.boule(0, 1.26, .06, [.4, .31, .34], r, {n: 2, haut: c}).boule(0, 1.17, .36, [.17, .12, .2], blanc, {n: 2}).boule(0, 1.22, .55, .055, noir, {n: 1}); [-1, 1].forEach(s => { A.boule(s * .24, 1.15, .2, [.17, .13, .16], blanc, {n: 1}).tour(s * .25, 1.42, .02, [[.15, 0], [.09, .2], [0, .38]], 8, [r, n], {ez: .6}).tour(s * .25, 1.44, .07, [[.08, 0], [0, .24]], 8, blanc, {ez: .5}).boule(s * .16, 1.32, .345, [.045, .058, .03], noir, {n: 1}).boule(s * .148, 1.342, .368, .016, blanc, {n: 1}); });
    A.tube([[.2, .28, -.3], [.62, .27, -.12], [.6, .28, .3]], .17, r, {n: 9, seg: 12}).boule(.58, .29, .4, [.17, .16, .22], blanc, {n: 1});
  }
};

export async function construire(B){
  const {G, T, poser, sensible, part, cotes} = B, H = 1.6, C = -1.6;
  campagne(B); pontLevis(B); balance(B);
  const R = hasard3D(5), dalles = (A, x0, x1, z0, z1, y, c = T.pierre) => { let n = 0; for (let z = z0; z < z1 - .05; z += 1, n++) for (let x = x0 - (n % 2) * .8; x < x1; x += 1.6) { const a = Math.max(x0, x), b = Math.min(x1, x + 1.6); if (b - a > .1) A.boite((a + b) / 2, y - .12, z + .5, b - a - .05, .12, .95, melange(c, R() > .5 ? blanc : "#A89C94", R() * .32), {b: .02}); } };
  /* the ground: the hall, the casemates below, the terrace above */
  poser(piece(A => {
    planches(A, T, 14, 30, 20, 24.4, 0, .5); planches(A, T, 14, 20, 17, 20, 0, .5); planches(A, T, 24, 30, 17, 20, 0, .5); [[1.8, T.rouge], [1.5, "#F6D58E"], [1.3, T.rouge]].forEach(([l, c], i) => A.boite(22, .005 + i * .004, 22.2, l, .03, 4.3, c, {b: 0}));
    // the way down: solid steps, a carpet on them
    for (let i = 0; i < 6; i++) A.boite(22, C - .3, 20 - (i + .5) * .5, 4, .3 - (i + 1) * C / -6 - C, .5, melange(T.pierre, blanc, i % 2 ? .1 : .35), {b: .025});
    [[14, 20], [24, 30]].forEach(([a, b]) => A.boite((a + b) / 2, C, 17, b - a, -C - .4, .12, T.roche, {b: 0})); [19.95, 24.05].forEach(x => A.boite(x, C, 18.5, .1, -C - .45, 3, T.roche, {b: 0}));
    // the casemates: a floor of worn stones, walls cut in the rock, arches, barrels of apples
    A.boite(22, C - .5, 14.5, 16, .475, 5, "#7C6F6A", {b: 0}); dalles(A, 14.2, 29.8, 12, 17, C, "#B5A79C");
    for (const s of [-1, 1]) { for (let i = 0; i < 9; i++) A.boule(22 + s * (6.6 + R() * .5), C + .35 + (i % 3) * .55, 12.6 + Math.floor(i / 3) * 1.6 + R() * .4, [.8, .62, .95], melange(T.roche, "#C7B9AF", R()), {n: 1, haut: "#CFC2B8"}); }
    [13.05, 16.05].forEach(z => [19.55, 24.45].forEach(x => { for (let i = 0; i < 4; i++) A.boite(x, C + i * .42, z, .62, .4, .5, melange(T.pierre, "#8D8078", (i % 2) * .25 + .1), {b: .05}); A.boite(x, C + 1.66, z, .8, .18, .66, T.pierre, {b: .04}); }));
    // the terrace: its stones, its front, its rail of stone
    dalles(A, 14, 30, 0, 9, H); dalles(A, 14, 20, 9, 12, H); dalles(A, 24, 30, 9, 12, H); A.boite(22, H - .6, 4.5, 16, .575, 9, "#A89C94", {b: 0}); [[14, 20], [24, 30]].forEach(([a, b]) => A.boite((a + b) / 2, H - .6, 10.5, b - a, .575, 3, "#A89C94", {b: 0}));
    for (const [a, b] of [[14, 20], [24, 30]]) A.boite((a + b) / 2, C, 11.8, b - a, H - C - .1, .1, "#8D8078", {b: 0}); for (const [a, b] of [[14, 20], [24, 30]]) for (let j = 0; j < 5; j++) for (let i = -1; i < 4; i++) { const l = 1.6, x0 = Math.max(a, a + i * l + (j % 2) * .8), x1 = Math.min(b, a + (i + 1) * l + (j % 2) * .8); if (x1 - x0 > .1) A.boite((x0 + x1) / 2, C + j * .62, 11.95, x1 - x0 - .03, .6, .22, melange(T.roche, "#D5C8BE", R() * .75), {b: .05}); }
    [13.8, 30.2].forEach(x => { for (let i = 0; i < 6; i++) for (let j = 0; j < 5; j++) A.boite(x, C + j * .64, 1 + i * 2, .5, .62, 1.94, melange(T.roche, "#D5C8BE", ((i + j * 2) % 4) * .2), {b: .05}); });
    const balustre = (x0, z0, x1, z1, y) => { const l = Math.hypot(x1 - x0, z1 - z0), n = Math.round(l / .42); for (let i = 0; i <= n; i++) A.tour(x0 + (x1 - x0) * i / n, y, z0 + (z1 - z0) * i / n, [[.1, 0], [.06, .12], [.11, .3], [.05, .5], [.09, .56]], 7, "#F6EBDD"); A.boite((x0 + x1) / 2, y + .56, (z0 + z1) / 2, x1 === x0 ? .26 : l + .2, .11, x1 === x0 ? l + .2 : .26, blanc, {b: .03}); };
    [[14.1, 11.8, 19.7, 11.8], [24.3, 11.8, 29.9, 11.8], [19.7, 9.2, 19.7, 11.8], [24.3, 9.2, 24.3, 11.8], [14.1, .5, 14.1, 11.8], [29.9, .5, 29.9, 11.8]].forEach(r => balustre(...r, H)); [[14.2, 17.1, 19.7, 17.1], [24.3, 17.1, 29.8, 17.1]].forEach(r => rampe(A, T, ...r, 0)); [[19.7, 17.1, 19.7, 19.9], [24.3, 17.1, 24.3, 19.9]].forEach(r => rampe(A, T, ...r, 0));
    // the feast: a long table on each side, its cloth, its dishes
    [[17, 21.4], [27, 21.4]].forEach(([x, z], k) => { A.boite(x, .72, z, 2.6, .08, 1, blanc, {b: .02}).boite(x, .42, z + .49, 2.6, .34, .03, blanc, {b: 0}); for (let i = 0; i < 8; i++) A.boite(x - 1.13 + i * .325, .42, z + .51, .16, .34, .02, i % 2 ? T.bleu : T.rouge, {b: 0}); [-1.1, 1.1].forEach(d => A.boite(x + d, 0, z, .14, .72, .7, T.bois, {b: .02}));
      A.cyl(x, .8, z, .1, .1, T.or, {n: 10}); [-.26, 0, .26].forEach(d => A.cyl(x + d, .98, z, .04, .3, "#FFF6E0", {n: 7}).boule(x + d, 1.34, z, [.035, .07, .035], "#FFD257", {n: 1, mat: "lueur"}).tige([x, .88, z], [x + d, .99, z], .025, T.or)); 
      A.cyl(x - .75, .8, z + .1, .27, .03, "#DCE6F2", {n: 16}); if (k) [0, 1, 2, 3].forEach(i => A.boule(x - .75 + (i % 2 ? .1 : -.1), .9 + (i > 1 ? .1 : 0), z + .1 + (i % 2 ? .06 : -.04), .11, ["#E2433C", "#8CC152", "#F6C445", "#9A5BC0"][i], {n: 1})); else A.cyl(x - .75, .83, z + .1, .22, .16, "#C98A4B", {n: 14, dessus: "#7A3A5C"});
      A.cyl(x + .75, .8, z + .05, .28, .03, "#DCE6F2", {n: 16}); [0, 1, 2, 3, 4].forEach(i => A.cyl(x + .75 + Math.cos(i * 1.3) * .12, .83 + i * .035, z + .05 + Math.sin(i * 1.3) * .1, .13, .045, "#E0992F", {n: 9})); });
    A.boite(22, -.3, 49.5, 2.4, .3, 1, T.pierre, {b: .03}).boite(22, .005, 49.45, 1.7, .05, .8, T.vif, {b: .02}).forme([[-.25, .1], [.25, .1], [0, -.2]], blanc, {ep: .02, x: 22, y: .06, z: 49.45, r: [-PI / 2, 0, 0]});
    // the court, wide and paved, its well, its trees in tubs
    A.boite(22, -.5, 30.3, 28, .475, 12.4, "#A89C94", {b: 0}); dalles(A, 8, 36, 24.4, 36.4, 0);
    A.cyl(31.5, 0, 30, 1.25, .55, T.pierre, {n: 24, dessus: "#8FD3F2"}).anneau(31.5, .55, 30, 1.2, .13, "#EFE6DC", {r: [PI / 2, 0, 0], n: 7, seg: 28}).cyl(31.5, .4, 30, .2, 1, T.pierre, {n: 12}).tour(31.5, 1.35, 30, [[.1, 0], [.6, .12], [.62, .24], [0, .18]], 18, ["#EFE6DC", "#EFE6DC", "#8FD3F2"]).boule(31.5, 1.72, 30, .16, T.or, {n: 1});
    [[10.5, 26], [10.5, 30], [33.7, 26], [10.5, 33.6], [33.6, 33.6]].forEach(([x, z]) => { A.boite(x, 0, z, .95, .55, .95, blanc, {b: .05}).boite(x, .12, z + .48, .7, .3, .02, T.vif, {b: 0}); arbreRond(A, x, z, .95, .4); });
    // the baker's stall
    A.dans({x: 11.6, z: 28}, () => 0); A.dans({x: 31.4, z: 26}, () => { A.boite(0, 0, 0, 2.2, .85, .8, T.boisClair, {b: .03}).boite(0, .85, 0, 2.4, .08, 1, T.bois, {b: .02}); [-1, 1].forEach(s => A.boite(s * 1.1, .9, -.35, .1, 1.35, .1, T.bois, {b: .01})); A.surface((u, v) => [(u - .5) * 2.7, 2.05 + v * .28, .65 - v * 1.15], 9, 1, (u) => Math.round(u * 9) % 3 === 0 ? T.rouge : Math.round(u * 9) % 3 === 1 ? blanc : T.bleu, {dos: true}); [-.75, -.2, .35].forEach((x, i) => A.boule(x, 1.02, .05, [.23, .13, .15], "#C9803F", {n: 1, haut: "#EDB777", r: [0, .5, 0]})); A.cyl(.85, .93, .05, .2, .12, "#D9902F", {n: 12, dessus: "#F2B650"}); });
  }));
  // the side walls of the hall, and their hangings
  cotes.push(...[[14, PI / 2, -1], [30, -PI / 2, 1]].map(([x, r, s]) => ({s, x, g: poser(piece(A => A.dans({x: x + s * .18, z: s < 0 ? 24 : 17, r: [0, r, 0]}, () => {
    A.boite(3.5, 0, 0, 7, 3.1, .34, T.mur, {b: 0}).boite(3.5, 0, 0, 7, .5, .46, T.pierre, {b: .03}).boite(3.5, 3.1, 0, 7.2, .2, .6, T.pierre, {b: .04}); [.15, 3.5, 6.85].forEach(X => A.boite(X, 0, 0, .34, 3.1, .56, T.pierre, {b: .04}));
    [[1.83, T.rouge], [5.17, T.vif]].forEach(([X, c], i) => { A.boite(X, 2.62, .24, 1.6, .07, .07, T.or, {b: .01}).forme([[-.65, 1.9], [-.65, .15], [-.33, .4], [0, .15], [.33, .4], [.65, .15], [.65, 1.9]], c, {ep: .05, x: X, y: .75, z: .2}); if (i) couronne(A, X, 1.75, .3, .28, T.or); else A.forme(ecu(.46, X, 1.85), blanc, {ep: .04, z: .26}).forme(ecu(.34, X, 1.85), T.bleu, {ep: .03, z: .3}); });
  })))})));

  /* the front of the castle; it steps down when the hero is inside */
  const abaisse = (z, prof) => { const g = new THREE.Group(), haut = new THREE.Group(); g.position.z = z; g.add(haut); poser(g); let e = 1; B.suivre(o => { e = o.va(e, o.heros.z < z && o.heros.z > z - prof ? .18 : 1, 7); g.scale.y = e; haut.visible = e > .5; }); return [g, haut]; };
  const [F, Fh] = abaisse(24.2, 12);
  F.add(piece(A => {
    for (const [a, b] of [[13.8, 20.9], [23.1, 30.2]]) { A.boite((a + b) / 2, 0, 0, b - a, 2.9, .44, T.mur, {b: 0}).boite((a + b) / 2, 0, 0, b - a, .5, .6, T.pierre, {b: .04}); for (let i = 0; i < 6; i++) A.boite(a < 20 ? a + .2 : b - .2, .5 + i * .4, 0, i % 2 ? .4 : .56, .38, .56, T.pierre, {b: .04}); }
    [-1, 1].forEach(s => { for (let i = 0; i < 6; i++) A.boite(22 + s * 1.18, i * .45, .06, i % 2 ? .4 : .54, .43, .66, melange(T.pierre, blanc, i % 2 ? .4 : .15), {b: .04}); }); A.boite(22, 2.6, .06, 2.9, .3, .66, T.pierre, {b: .05});
    [15.6, 17.7].forEach(x => { A.boite(x, .95, .2, .95, 1.45, .1, blanc, {b: .02}).surface((u, v) => [x + (u - .5) * .72, 1.05 + v * 1.24, .27], 1, 2, (u, v) => v > .5 ? "#FFF6D6" : "#FFE3A0", {mat: "lueur"}).boite(x, 1.05, .28, .06, 1.24, .04, blanc, {b: 0}).boite(x, 1.72, .28, .72, .06, .04, blanc, {b: 0}); [-1, 1].forEach(s => A.boite(x + s * .66, .95, .26, .34, 1.45, .08, T.vif, {b: .02})); A.boite(x, .74, .42, 1.2, .22, .32, T.pierre, {b: .03}); for (let i = 0; i < 4; i++) A.boule(x - .42 + i * .28, 1.03, .44, [.16, .14, .16], i % 2 ? "#E2433C" : "#4FA35A", {n: 1}); });
  }));
  Fh.add(piece(A => {
    A.boite(22, 2.9, 0, 16.4, 1.7, .44, T.mur, {b: 0}).boite(22, 2.88, .04, 16.6, .16, .62, T.pierre, {b: .03}).boite(22, 4.55, .04, 16.8, .2, .7, T.pierre, {b: .04});
    [-1, 1].forEach(s => A.surface((u, v) => [13.2 + (s > 0 ? u : 1 - u) * 17.6 + (1 - 2 * (s > 0 ? u : 1 - u)) * v * 1.4, 4.7 + v * 1.9, s * (.75 - v * .75)], 34, 6, (u, v) => (Math.round(u * 34) + Math.round(v * 6)) % 2 ? T.rouge : "#E45B66", {dos: T.rougeS})); A.boite(22, 6.55, 0, 14.9, .16, .24, T.rougeS, {b: .03});
    [15.6, 17.7, 26.3, 28.4].forEach(x => A.boite(x, 3.15, .2, .85, 1.15, .1, blanc, {b: .02}).surface((u, v) => [x + (u - .5) * .64, 3.24 + v * .96, .27], 1, 1, "#FFEFC0", {mat: "lueur"}).boite(x, 3.24, .28, .05, .96, .04, blanc, {b: 0}));
    // the balcony of the great days, and the arms above it
    A.boite(22, 3, .6, 3.2, .16, .9, T.pierre, {b: .04}); for (let i = 0; i < 9; i++) A.tour(20.6 + i * .35, 3.16, 1, [[.07, 0], [.1, .2], [.05, .4]], 6, "#F6EBDD"); A.boite(22, 3.56, 1, 3.2, .08, .16, blanc, {b: .02});
    A.boite(22, 3.15, .2, 1, 1.25, .08, T.vif, {b: .02}); A.forme([[-1.5, 0], [1.5, 0], [0, 1.5]], T.mur, {ep: .3, x: 22, y: 4.7, z: .5}); [-1, 1].forEach(s => A.surface((u, v) => { const t = s > 0 ? u : 1 - u; return [22 + s * t * 1.75, 6.42 - t * 1.76, 1 - v * 1.1]; }, 5, 2, T.rouge, {dos: T.rougeS})); A.forme(ecu(.44, 22, 5.35), T.or, {ep: .06, z: .8}); for (let i = 0; i < 4; i++) A.boite(22, 5.02 + i * .16, .87, .5 - (i === 0 ? .2 : 0), .15, .02, i % 2 ? blanc : T.bleu, {b: 0}); A.boule(22, 5.36, .9, [.15, .17, .04], T.rouge, {n: 1}); couronne(A, 22, 5.8, .84, .2, T.or); drapeau(A, 22, 6.5, .1, 1.1);
  }));
  // its two corner towers
  F.add(piece(A => [13.2, 30.8].forEach(x => tour(A, T, x, .1, 1.05, 4.6)))); Fh.add(piece(A => [13.2, 30.8].forEach(x => chapeau(A, T, x, 4.9, .1, 1.05, 2.6, T.vif)))); porteChef(B, F, 27, .24);
  // the portcullis goes up
  const herse = piece(A => { for (let i = 0; i < 6; i++) A.cyl(21.1 + i * .36, .12, 0, .06, 2.5, "#7A7F98", {n: 7}).tour(21.1 + i * .36, .14, 0, [[.06, 0], [0, -.14]].reverse(), 7, "#7A7F98"); [.5, 1.15, 1.8, 2.4].forEach(y => A.boite(22, y, 0, 2.1, .13, .15, T.bois, {b: .02})); A.forme(ecu(.42, 22, 1.45), T.or, {ep: .06, z: .1}).forme(ecu(.32, 22, 1.45), T.rouge, {ep: .04, z: .15}); }); F.add(herse); sensible(herse, 21, 24);
  B.suivre(o => { herse.position.y = o.va(herse.position.y, part("porte") * 2.6, 2); herse.visible = herse.position.y < 2.4; }); plein(B, F, "porte", 2, 2.5, .3, 22, 1.25, 0);

  /* the casemates: it is all dark; each answer lights lanterns, and the darkness goes */
  const nuit = new THREE.Mesh(piece(A => A.nuage([[16.6, C + .5, 14.5, 1.15], [18.2, C + .75, 14.8, 1.3], [20, C + .7, 14.4, 1.35], [22, C + .85, 14.6, 1.45], [24, C + .7, 14.4, 1.35], [25.8, C + .75, 14.8, 1.3], [27.4, C + .5, 14.5, 1.15]], {bas: "#2A2148", base: "#3A2F63", haut: "#5A4C8C"}, {n: 2})).children[0].geometry, new THREE.MeshLambertMaterial({vertexColors: true, transparent: true})); poser(nuit);
  const yeux = piece(A => [[18.4, 1.25, 16.05], [25.4, 1.35, 16.05]].forEach(([x, y, z]) => [-.16, .16].forEach(d => A.boule(x + d, C + y, z, [.09, .11, .05], "#FFF3B8", {n: 1, mat: "lueur"}).boule(x + d, C + y, z + .045, [.035, .05, .02], noir, {n: 1, mat: "lueur"}))), {jette: false}); poser(yeux);
  let kn = 0; B.suivre(o => { kn = o.va(kn, part("lanternes"), 2); nuit.material.opacity = .96 * (1 - kn); nuit.visible = kn < .97; nuit.position.y = o.calme ? 0 : Math.sin(o.t * .9) * .05; yeux.visible = kn < .3; yeux.position.y = !o.calme && o.t % 4 < .12 ? -5 : 0; });
  const LANT = [[19.55, 16.05], [24.45, 16.05], [19.55, 13.05], [24.45, 13.05], [17, 14.6], [27, 14.6]].map(([x, z], i) => { poser(piece(A => { const y = i < 4 ? C + 1.84 : C; if (i > 3) A.cyl(x, C, z, .3, .3, T.pierre, {n: 10}).cyl(x, C + .28, z, .07, .8, "#4C4560", {n: 7}); const Y = i < 4 ? y : C + 1.05; A.boite(x, Y, z, .34, .06, .34, "#4C4560", {b: .01}).tour(x, Y + .48, z, [[.27, 0], [.05, .2]], 4, "#4C4560"); [[-1, -1], [1, -1], [-1, 1], [1, 1]].forEach(([a, b]) => A.boite(x + a * .13, Y + .05, z + b * .13, .04, .44, .04, "#4C4560", {b: 0})); })); const Y = (i < 4 ? C + 1.84 : C + 1.05) + .26, f = piece(A => A.boule(x, Y, z, [.15, .22, .15], "#FFDF7A", {n: 1, mat: "lueur"}), {jette: false}); poser(f); return f; });
  B.suivre(() => LANT.forEach((f, i) => { f.visible = i < Math.round(part("lanternes") * 6); })); plein(B, G, "lanternes", 9, 1.8, 3, 22, C + .9, 14.5);
  // two mice, by their cheese
  poser(piece(A => { A.forme([[-.35, 0], [.35, 0], [.35, .3]], "#F6C94A", {ep: .34, x: 26.4, y: C, z: 11.95 + .3}); [[25.7, 12.6, .9, "#B9B2C6"], [27, 12.8, -.9, "#D9CFC4"]].forEach(([x, z, r, c]) => A.dans({x, y: C, z, r: [0, r, 0]}, () => { A.boule(0, .15, 0, [.14, .14, .2], c, {n: 1}).boule(0, .24, .19, [.11, .1, .12], c, {n: 1}).boule(0, .23, .31, .025, "#F08CA0", {n: 0}); [-1, 1].forEach(s => A.boule(s * .09, .36, .15, [.07, .07, .03], "#F3B1BE", {n: 1}).boule(s * .05, .27, .28, .018, noir, {n: 0})); A.tube([[0, .1, -.18], [.1, .06, -.4], [-.05, .08, -.58]], .018, "#F3B1BE", {n: 4}); })); }));

  /* the way up: great blocks slide out of the walls, from the left and from the right */
  const n = 6, blocs = Array.from({length: n}, (_, i) => { const h = (i + 1) * (H - C) / n, g = piece(A => { A.boite(0, h - .56, 0, 3.98, .55, .52, i % 2 ? T.mur : melange(T.pierre, blanc, .3), {b: .04}).boite(0, h - .03, 0, 1.6, .04, .52, [T.rouge, blanc, T.bleu][i % 3], {b: .01}); if (h > .6) A.boite(0, 0, -.02, 3.9, h - .5, .46, melange(T.roche, "#D5C8BE", .4), {b: .02}); }); g.position.set(22, C, 12 - (i + .5) * .5); poser(g); return {g, k: 0, s: i % 2 ? 1 : -1}; });
  B.suivre(o => blocs.forEach((b, i) => { b.k = o.va(b.k, i < Math.round(part("escalier") * n) ? 1 : 0, 2 + (i % 3) * .5); b.g.position.x = 22 + b.s * (1 - b.k) * 4.3; b.g.visible = b.k > .02; }));
  const fond = poser(piece(A => { A.boite(22, C, 8.9, 4.2, H - C - .06, .1, "#8D8078", {b: 0}); A.boite(22, C - .06, 10.5, 4, .075, 3, "#7C6F6A", {b: 0}); for (let j = 0; j < 5; j++) for (let i = 0; i < 3; i++) A.boite(20.7 + i * 1.33, C + j * .62, 9.05, 1.3, .6, .12, melange(T.roche, "#D5C8BE", ((i + j) % 3) * .3), {b: .04}); [19.93, 24.07].forEach(x => A.boite(x, C, 10.5, .12, H - C - .06, 3, T.roche, {b: 0})); })); sensible(fond, 21, 10); plein(B, G, "escalier", 4, .3, 3, 22, C + .1, 10.5);

  /* the terrace: two winches, and the great shield that opens in two */
  const treuil = (id, x, c) => { const q = passage(id, B.region), y = H + .95; sensible(poser(piece(A => { [-.42, .42].forEach(d => A.boite(x + d, H, 6.4, .16, 1.25, .5, T.bois, {b: .03})); A.boite(x, H, 6.4, 1.2, .14, .8, T.boisClair, {b: .03}).cyl(x - .4, y, 6.4, .2, .8, "#E9D9B0", {n: 12, r: [0, 0, -PI / 2]}); for (let i = 0; i < 5; i++) A.anneau(x - .28 + i * .14, y, 6.4, .2, .045, "#D9C394", {r: [0, PI / 2, 0], n: 5, seg: 14}); })), q.x, q.y);
    const g = new THREE.Group(); g.position.set(x, y, 6.72); g.add(piece(A => { A.anneau(0, 0, 0, .48, .07, c, {n: 7, seg: 22}).boule(0, 0, .02, .13, T.or, {n: 1}); for (let i = 0; i < 6; i++) { const a = i * PI / 3; A.tige([0, 0, 0], [Math.cos(a) * .68, Math.sin(a) * .68, 0], .04, T.bois); } })); poser(g); sensible(g, q.x, q.y); plein(B, G, id, 1.4, 1.9, .9, x, H + .95, 6.5); let k = 0; B.suivre(o => { k = o.va(k, part(id) >= 1 ? 1 : 0, 1.6); g.rotation.z = -k * TAU; }); };
  treuil("levier_g", 15.5, T.vif); treuil("levier_d", 28.5, T.rouge);
  poser(piece(A => { for (const [a, b] of [[14.1, 20.7], [23.3, 29.9]]) { A.boite((a + b) / 2, H, 5.5, b - a, .55, .4, T.pierre, {b: .04}); for (let x = a + .35; x < b; x += .9) A.boite(x, H + .54, 5.5, .5, .32, .42, melange(T.pierre, blanc, .3), {b: .04}); } [20.75, 23.25].forEach(x => { A.boite(x, H, 5.5, .5, 1.7, .5, T.mur, {b: .04}).boite(x, H + 1.7, 5.5, .64, .14, .64, T.pierre, {b: .03}); chapeau(A, T, x, H + 1.86, 5.5, .3, .6, T.vif); }); }));
  [["levier_g", -1], ["levier_d", 1]].forEach(([id, s]) => { const g = new THREE.Group(); g.position.set(22 + s, H, 5.5); g.add(piece(A => { const X = a => -s * (1 - a), demi = [[0, 1.75], [0, .1], [.5, .34], [.84, .78], [.99, 1.25], [.99, 1.75]].map(([a, b]) => [X(a), b]); if (s < 0) demi.reverse(); A.forme(demi, T.or, {ep: .1, z: -.05});
      for (let i = 0; i < 7; i++) { const y = .32 + i * .2, l = i < 1 ? .3 : i < 2 ? .55 : i < 3 ? .74 : .88; A.boite(X(l / 2 + .03), y, .065, l, .19, .03, i % 2 ? blanc : T.bleu, {b: 0}); }
      // half of a red lion's head on each leaf
      const cx = X(.02); for (let i = 0; i < 6; i++) { const a = PI / 2 - (i + .5) * PI / 6; A.boule(cx + s * Math.cos(a) * .36, 1.12 + Math.sin(a) * .36, .1, [.15, .15, .06], T.rougeS, {n: 1}); } A.boule(cx + s * .17, 1.12, .12, [.19, .33, .07], "#E2485A", {n: 1}).boule(cx + s * .1, 1.02, .18, [.11, .1, .05], "#FFE1C4", {n: 1}).boule(cx + s * .17, 1.2, .185, .04, noir, {n: 1}).boite(cx + s * .13, 1.44, .13, .25, .13, .05, T.or, {b: .01}); })); poser(g); sensible(g, 21, 5);
    B.suivre(o => { g.rotation.y = o.va(g.rotation.y, part(id) >= 1 ? s * 1.75 : 0, 2.6); }); }); plein(B, G, "grille", 2, 1.5, .3, 22, H + .8, 5.5);

  /* the keep, its towers, its banners, the horns of the heralds */
  poser(piece(A => {
    A.boite(22, H, .1, 6.6, 4.6, 1, T.mur, {b: .03}); [0, 1, 2, 3, 4, 5, 6].forEach(i => A.boite(19 + i, H + 4.6, .1, .62, .5, 1.1, T.pierre, {b: .04})); A.boite(22, H + 4.4, .12, 6.9, .22, 1.2, T.pierre, {b: .04}); for (let i = 0; i < 16; i++) A.boite(18.95 + R() * 6, H + .3 + R() * 3.8, .6, .5, .22, .04, melange(T.pierre, T.mur, .4), {b: .02});
    A.dans({x: 22, y: H, z: .62}, () => { A.forme([[-.7, 0], [-.7, 1.2], [-.45, 1.65], [0, 1.85], [.45, 1.65], [.7, 1.2], [.7, 0]], T.pierre, {ep: .06}).forme([[-.52, 0], [-.52, 1.15], [-.32, 1.5], [0, 1.65], [.32, 1.5], [.52, 1.15], [.52, 0]], T.bois, {ep: .05, z: .05}); }); A.boite(22, H + 2.2, .66, 6.2, .07, .07, T.or, {b: .01});
  }));
  poser(piece(A => { [17.9, 26.1].forEach(x => { tour(A, T, x, .3, 1, 5.4, {y: H}); chapeau(A, T, x, H + 5.7, .3, 1, 2.7, T.rouge); }); drapeau(A, 17.9, H + 8.3, .3); drapeau(A, 26.1, H + 8.3, .3); }));
  prix(B, (i, c) => piece(A => { const x = 19.3 + i * .9, y = H + 4.25; A.boite(x, y, .68, .66, .06, .06, T.or, {b: .01}).forme([[-.27, 0], [-.27, -1.35], [0, -1.12], [.27, -1.35], [.27, 0]], c, {ep: .04, x, y: y + .02, z: .64}).forme(ecu(.13, x, y - .5), c === "#F7F3EA" ? T.vif : blanc, {ep: .02, z: .69}); }));
  sensible(poser(piece(A => { [-1, 1].forEach(s => A.boite(28.2 + s * .95, H, 2.2, .16, 1.25, .16, T.bois, {b: .02}).boite(28.2 + s * .95, H, 2.2, .3, .12, .7, T.boisClair, {b: .02})); A.boite(28.2, H + 1.2, 2.2, 2.2, .14, .2, T.vif, {b: .03});
    [-.62, 0, .62].forEach((d, i) => A.dans({x: 28.2 + d, y: H + 1.35, z: 2.1, r: [-.3, -.75, 0]}, () => { A.cyl(0, .06, -.6, .035, .05, T.or, {n: 8}).tige([0, .08, -.7], [0, .08, .55], .045, T.or, {n: 8}).tour(0, .08, .5, [[.05, 0], [.09, .18], [.24, .36], [.2, .36]], 14, "#FFDD7A", {r: [PI / 2, 0, 0], dessous: true}); A.boite(0, -.42, .1, .04, .44, .5, [T.rouge, blanc, T.bleu][i], {b: 0}); })); })), 27, 2);
  const zone = new THREE.Mesh(new THREE.BoxGeometry(2.4, 2, 1.4).translate(28.2, H + 1, 2.2), new THREE.MeshBasicMaterial({visible: false})); poser(zone); sensible(zone, 27, 2);
  // the fireworks of the great day
  const feux = [["#FFD257", 19.6, 6.6], ["#FF7A8A", 24.6, 7.2], ["#7FD0FF", 22.2, 8]].map(([c, x, y], i) => { const g = piece(A => { for (let k = 0; k < 34; k++) { const v = 1 - 2 * (k + .5) / 34, a = k * 2.4, r = Math.sqrt(1 - v * v); [1, .72].forEach((e, j) => A.boule(Math.cos(a) * r * e, v * e, Math.sin(a) * r * e, j ? .025 : .045, j ? blanc : c, {n: 0, mat: "lueur"})); } }, {jette: false}); g.position.set(x, H + y - 2.6, -1.2); poser(g); return {g, i}; });
  B.suivre(o => feux.forEach(({g, i}) => { const v = o.calme ? .75 : (o.t * .42 + i / 3) % 1; g.visible = part("tresor") >= 1 && v < .92; g.scale.setScalar(.15 + 2.1 * (1 - (1 - v) ** 3)); g.rotation.y = i; }));
  const reste = await Promise.all([coffre(B, "coffre_g", "chest", 15.5, 18.6, 0, .75, .4), coffre(B, "coffre_d", "chest", 28.5, 18.6, 0, .75, -.4), coffre(B, "tresor", "chest-gold", 22, 2.3, H, 1.15),
    modele("coin-stack-medium", 20.6, H, 2, 1.3), modele("coin-stack-medium", 23.5, H, 2.2, 1.6, 1), modele("barrel-large", 17, C, 12.6, .5), modele("barrel-small", 17.7, C, 12.4, .5), modele("crates-stacked", 27.6, C, 16.2, .45, -.3), modele("keg", 16.6, C, 16.3, .45, .4)]);
  reste.forEach(o => o && G.add(o));
}

/* the drawbridge between its two towers: it comes down with each answer */
function pontLevis(B){
  const {G, T, poser, part} = B, z0 = 37;
  eau(B, 22, 39.5, 60, 5.2, -.55, "#56BDE6"); poser(piece(A => { A.boite(22, -2, 39.5, 60, .2, 5.4, "#2E7FA3", {b: 0}); const H = hasard3D(4); [[36.75, .1], [42.2, -.1]].forEach(([z, d]) => { for (let j = 0; j < 2; j++) for (let x = -6; x < 50; x += 1.5) A.boite(x + (j % 2) * .7, -1.25 + j * .62, z + d, 1.46, .6, .5, melange(T.roche, "#D5C8BE", H() * .8), {b: .05}); });
    // the low wall of the court, with its battlements
    [[8, 17.4], [26.6, 36]].forEach(([a, b]) => { A.boite((a + b) / 2, 0, 36.25, b - a, .85, .55, T.mur, {b: .03}); for (let x = a + .4; x < b; x += .95) A.boite(x, .84, 36.25, .56, .4, .6, T.pierre, {b: .04}); });
    [[10.4, 38.4], [14.3, 40.7], [25.4, 38.4], [30.3, 40.9]].forEach(([x, z], i) => A.tour(x, -.5, z, [[0, 0], [.5, .02], [.52, .06], [0, .05]], 14, i % 2 ? "#57B25A" : "#6CC366", {a0: i, arc: 5.7})); }));
  const g = new THREE.Group(), haut = new THREE.Group(); g.position.z = 36.1; g.add(haut); poser(g); let e = 1; B.suivre(o => { e = o.va(e, o.heros.z < 36 && o.heros.z > 26 ? .2 : 1, 7); g.scale.y = e; haut.visible = e > .5; });
  g.add(piece(A => [18.6, 25.4].forEach(x => tour(A, T, x, 0, 1.2, 4.1))));
  haut.add(piece(A => { [18.6, 25.4].forEach(x => { chapeau(A, T, x, 4.4, 0, 1.2, 2.6, T.rouge); drapeau(A, x, 6.9, 0, .9); }); A.boite(22, 3, 0, 4.6, 1.1, .8, T.mur, {b: .03}); for (let i = 0; i < 5; i++) A.boite(20.2 + i * .9, 4.08, 0, .5, .42, .86, T.pierre, {b: .04}); A.boite(22, 2.88, .02, 4.7, .16, .94, T.pierre, {b: .03}).forme(ecu(.42, 22, 3.55), T.or, {ep: .06, z: .42}).forme(ecu(.33, 22, 3.55), T.rouge, {ep: .04, z: .47}); couronne(A, 22, 3.52, .56, .16, "#FFE08A"); }));
  const pont = new THREE.Group(); pont.position.set(22, 0, z0); poser(pont); pont.add(piece(A => { for (let i = 0; i < 10; i++) A.boite(0, -.12, .27 + i * .53, 2.5, .12, .5, T.planche[i % 3], {b: .02}); [-1.1, 1.1].forEach(x => A.boite(x, -.22, 2.65, .2, .12, 5.2, T.bois, {b: .02})); [.5, 2.6, 4.8].forEach(z => A.boite(0, .001, z, 2.4, .03, .12, "#6A6488", {b: 0})); [-1.1, 1.1].forEach(x => A.anneau(x, .1, 4.7, .13, .035, "#6A6488", {r: [0, PI / 2, 0], n: 5, seg: 12})); })); B.sensible(pont, 21, 41);
  const chaines = [-1, 1].map(s => { const c = piece(A => { for (let i = 0; i < 16; i++) A.anneau(0, 0, (i + .5) / 16, .045, .014, "#8A8FA8", {n: 4, seg: 8, r: [i % 2 ? PI / 2 : 0, PI / 2, 0], e: [1, 1, 1]}); A.tige([0, 0, 0], [0, 0, 1], .014, "#8A8FA8", {n: 4}); }, {jette: false}); poser(c); return {c, s}; }), a = new THREE.Vector3(), b = new THREE.Vector3();
  let k = 0; B.suivre(o => { k = o.va(k, part("pont"), 1.6); const r = (1 - k) * 1.42; pont.rotation.x = -r; chaines.forEach(({c, s}) => { a.set(22 + s * 1.15, 3.1 * e, 36.5); b.set(22 + s * 1.1, .1 + Math.sin(r) * 4.7, z0 + Math.cos(r) * 4.7); c.position.copy(a); c.lookAt(b); c.scale.set(1, 1, a.distanceTo(b)); c.visible = e > .5; }); }); plein(B, G, "pont", 4, .4, 5, 22, -.25, 39.5);
  // two swans on the moat
  [0, 1].forEach(i => { const c = piece(A => { A.boule(0, .1, 0, [.26, .22, .46], blanc, {n: 2}).tube([[0, .16, .34], [0, .5, .52], [0, .78, .42], [0, .82, .56]], .07, blanc, {n: 7, seg: 12}).boule(0, .82, .58, [.1, .09, .13], blanc, {n: 1}).tour(0, .8, .68, [[.05, 0], [0, .15]], 6, "#F08A3C", {r: [PI / 2, 0, 0]}); [-1, 1].forEach(s => A.boule(s * .2, .22, -.06, [.09, .17, .36], "#EEF3FA", {n: 1}).boule(s * .08, .85, .63, .02, noir, {n: 0})); }); poser(c); B.suivre(o => { const v = (o.calme ? 1 : o.t * .22) + i * 2.4, x = (i ? 27.6 : 13) + Math.cos(v) * (i ? 2.2 : 3), z = 39.5 + Math.sin(v) * 1.1; c.position.set(x, -.55, z); c.rotation.y = Math.atan2(-Math.sin(v) * 3, Math.cos(v) * 1.1); }); });
}

/* the country: the vines of the near bank, hills, the viaduct and its tram */
function campagne(B){
  const {T, poser} = B, H = hasard3D(8), h = "#9BD37C", h2 = "#8CC96F";
  poser(piece(A => {
    A.boite(22, -.5, 63, 130, .47, 41.6, h, {b: 0}); [[-24.5, 61], [68.5, 61]].forEach(([x, l]) => { A.boite(x, -.5, 8.5, l, .47, 56, h2, {b: 0}); A.boite(x, -.5, 39.6, l, .47, 5.4, h2, {b: 0}); }); [[10, 8], [34, 8]].forEach(([x, l]) => A.boite(x, -.5, 12, l, .47, 24.6, h2, {b: 0})); A.boite(22, -.5, -10, 32, .47, 20, h2, {b: 0});
    // the path and the rows of vines on each side
    for (let z = 42.5; z < 49; z += 1) [-.55, .55].forEach((d, i) => A.boite(22 + d, -.03, z + (i ? .3 : .1), 1.04, .07, .94, melange(T.pierre, blanc, H() * .4), {b: .03}));
    // (the great scales stand in the place of those on the right: batiment_balance.js)
    [[9.5, 18.5]].forEach(([a, b]) => [43.6, 45.6, 47.6].forEach(z => { for (let x = a; x <= b + .01; x += 1.8) A.boite(x, -.03, z, .1, 1.15, .1, T.bois, {b: .01}); [.55, .95].forEach(y => A.tige([a, y, z], [b, y, z], .014, "#C9C3D8", {n: 4})); for (let x = a + .5; x < b; x += .9) { A.tige([x, -.03, z], [x + .06, .55, z], .04, "#8A5A3C").boule(x, .8, z, [.48, .32, .24], H() > .5 ? "#5BAE55" : "#76C05F", {n: 1, haut: "#B2DD7E"}); [0, 1, 2, 3].forEach(k => A.boule(x + .12 + (k % 2) * .09, .62 - Math.floor(k / 2) * .1, z + .24, .06, z === 45.6 ? "#B9D65A" : "#7A4FA8", {n: 0})); } }));
    // sheep hills, trees, far round hills
    for (let i = 0; i < 34; i++) { const x = i % 2 ? 38.5 + H() * 13 : 5.5 - H() * 13, z = -5 + H() * 54; if (z > 35 && z < 44) continue; arbreRond(A, x, z, 1.4 + H() * 1, 0, i % 3 ? undefined : {bas: "#C77A34", base: "#E8A045", haut: "#F8CF74"}); }
    [[11.2, 22, 1.4], [32.8, 21, 1.4], [11.4, 14, 1.5], [32.6, 14, 1.6], [11, 6, 1.6], [33, 5, 1.5]].forEach(([x, z, e]) => arbreRond(A, x, z, e)); [[-18, -26, 20], [6, -34, 17], [34, -34, 20], [62, -26, 21], [-34, 10, 14], [78, 10, 14]].forEach(([x, z, r], i) => A.boule(x, -4, z, [r, r * .55, r * .6], melange("#7DBB72", "#A9D99A", (i % 3) / 2), {n: 2}));
    // the viaduct
    const z = -9, Y = 3.4; A.boite(22, Y, z, 84, .4, 1.8, T.pierre, {b: 0}).boite(22, Y + .4, z + .85, 84, .3, .14, T.mur, {b: 0}); for (let i = 0; i < 15; i++) { const x = -19.5 + i * 6; A.boite(x, -.5, z, 1, Y + .5, 1.4, T.mur, {b: .03}); const P = [[-2.55, 0], [-2.55, 1.9]]; for (let k = 0; k <= 10; k++) { const a = PI - k * PI / 10; P.push([Math.cos(a) * 2.5, -.75 + Math.sin(a) * 2.3]); } P.push([2.55, 1.9], [2.55, 0]); A.forme([[-2.55, 1.95], [-2.55, -.7], ...Array.from({length: 11}, (_, k) => { const a = PI - k * PI / 10; return [Math.cos(a) * 2.5, -.75 + Math.sin(a) * 2.3]; }), [2.55, -.7], [2.55, 1.95]], T.mur, {ep: 1.1, x: x + 3, y: Y - 1.9, z: z - .5}); }
    for (let i = 0; i < 40; i++) { const x = i % 2 ? 37 + H() * 9 : 7 - H() * 9, z = 4 + H() * 46; if (z > 36 && z < 43) continue; A.fleurette([x, .05, z], [0, 1, .3], .16, ["#FFFFFF", "#FFD54A", "#DB4250"][i % 3]); }
  }));
  const tram = piece(A => { for (let i = 0; i < 3; i++) { A.boite(-3.3 + i * 3.3, .25, 0, 3.15, 1.5, 1.3, blanc, {b: .14}).boite(-3.3 + i * 3.3, .3, 0, 3.18, .35, 1.34, [T.bleu, T.or, T.rouge][i], {b: .05}); for (let k = 0; k < 4; k++) A.surface((u, v) => [-4.55 + i * 3.3 + k * .68 + u * .54, .85 + v * .6, .67], 1, 1, "#BFE6F9"); } });
  poser(tram); B.suivre(o => { tram.position.set(o.calme ? 26 : 22 + ((o.t * 3.2) % 76) - 38, 3.8, -9); });
}
