/* Académia en 3D : la Montagne de Germania. Une gare de montagne et ses deux petits trains, une maison-horloge et son coucou,
   l'atelier de l'horlogère, la fosse aux engrenages, et là-haut la tour, son grand cadran et son carillon.
   Les deux cadrans donnent l'heure qu'il est vraiment. Locomotives et wagon de bois : Kenney Train Kit, CC0 (assets/3d/train_*.glb). */
import {THREE, melange, hasard3D, rond, PI, piece, planches, rampe, coffre, marches, plein, porteChef, prix, modele} from "./batiment_outils.js";
import {charger, mergeGeometries} from "./commun3d.js";
import {horloge} from "./batiment_horloge.js";
export const THEME = {ciel: "#B9E2F8", mur: "#FBEFD8", bois: "#6B4029", boisClair: "#A8683C", vif: "#2F8F6B", planche: ["#D9A36B", "#CF975E", "#E1AE78"], pierre: "#B7B4C4", or: "#F0B93A", cuivre: "#D9814A", acier: "#8FA3C4", rouge: "#D8463C"};
const TAU = PI * 2, blanc = "#FFFFFF";
// a toothed wheel, standing, facing +z: its outline, then its rings
function engrenage(A, r, n, c, o = {}){
  const P = [], h = o.dent || Math.min(.3, r * .16), pas = TAU / n; for (let i = 0; i < n; i++) [[-.3, 0], [-.19, h], [.19, h], [.3, 0]].forEach(([a, d]) => { const t = (i + a) * pas; P.push([Math.cos(t) * (r + d), Math.sin(t) * (r + d)]); });
  const ep = o.ep || .22, z = o.z || 0; A.forme(P, c, {ep, b: .03, z, cote: melange(c, "#3a2430", .25)});
  A.forme(rond(r * .82, 36, 0, 0), melange(c, "#3a2430", .18), {ep: 0, z: z + ep + .004}).forme(rond(r * .74, 36, 0, 0), melange(c, blanc, .22), {ep: 0, z: z + ep + .008});
  const k = o.rayons || 5; for (let i = 0; i < k; i++) A.forme(rond(r * .17, 16, Math.cos(i * TAU / k) * r * .48, Math.sin(i * TAU / k) * r * .48), melange(c, "#3a2430", .38), {ep: 0, z: z + ep + .012});
  A.forme(rond(r * .2, 20, 0, 0), melange(c, blanc, .55), {ep: .05, z: z + ep});
}
const sapin = (A, x, z, e = 1, y = 0) => A.dans({x, y, z, e}, () => { A.cyl(0, 0, 0, .16, .6, "#7B4B3A", {n: 7}); [[.95, .45, 1.15], [.75, 1.1, 1.05], [.52, 1.7, .95]].forEach(([r, h, l], i) => { A.tour(0, h, 0, [[r * .5, .06], [r, 0], [0, l]], 9, [i % 2 ? "#2F7F55" : "#2A7350", i % 2 ? "#3C9A66" : "#358D5D"]).tour(0, h + l * .5, 0, [[r * .56, -.03], [0, l * .54]], 9, blanc); }); });
const coeur = (x, y, e) => [[0, -.9], [-.75, -.15], [-.95, .3], [-.7, .72], [-.32, .75], [0, .42], [.32, .75], [.7, .72], [.95, .3], [.75, -.15]].map(([a, b]) => [x + a * e, y + b * e]);
// a dial and its two hands; it gives the true hour
function cadran(B, parent, x, y, z, r){
  const g = new THREE.Group(); g.position.set(x, y, z); parent.add(g);
  g.add(piece(A => { A.forme(rond(r * 1.12, 44, 0, 0), B.T.or, {ep: .14, b: .04}).forme(rond(r, 44, 0, 0), "#FFFDF3", {ep: 0, z: .15}).forme(rond(r * .62, 40, 0, 0), "#D6ECF7", {ep: 0, z: .155}); for (let i = 0; i < 60; i++) { const a = i * TAU / 60, g5 = i % 5 === 0, L = g5 ? r * .2 : r * .06; A.dans({r: [0, 0, a]}, () => A.boite(0, r * .95 - L, .165, r * (g5 ? (i % 15 ? .06 : .1) : .022), L, .02, "#2F3A5C", {b: 0})); } }));
  const aig = (L, l, c) => { const q = piece(A => A.forme([[-l, -L * .18], [l, -L * .18], [l * .8, L * .62], [l * 2.1, L * .62], [0, L], [-l * 2.1, L * .62], [-l * .8, L * .62]], c, {ep: .05, b: .012})); g.add(q); return q; }, h = aig(r * .56, r * .05, "#2F3A5C"), m = aig(r * .86, r * .036, B.T.rouge); h.position.z = .2; m.position.z = .27; g.add(piece(A => A.boule(0, 0, .34, r * .08, B.T.or, {n: "s"})));
  B.suivre(() => { const d = new Date(), mi = d.getMinutes() + d.getSeconds() / 60; m.rotation.z = -mi / 60 * TAU; h.rotation.z = -(d.getHours() % 12 + mi / 60) / 12 * TAU; });
  return g;
}

export const CHOSES = {
  // a table, a round loaf, a bretzel
  pain(A, T){
    A.boite(0, .62, 0, 1.7, .1, .95, T.boisClair, {b: .03}); [[-.7, -.34], [.7, -.34], [-.7, .34], [.7, .34]].forEach(([x, z]) => A.boite(x, 0, z, .13, .64, .13, T.bois, {b: .02}));
    for (let i = 0; i < 6; i++) for (let j = 0; j < 4; j++) A.boite(-.6 + i * .24, .715, -.33 + j * .22, .24, .012, .22, (i + j) % 2 ? "#E2574C" : blanc, {b: 0});
    A.boule(-.36, .92, -.1, [.4, .26, .33], "#C9803F", {n: 2, haut: "#EDB777"}); [-.2, 0, .2].forEach(d => A.tige([-.36 + d - .07, 1.15 - Math.abs(d) * .16, .02], [-.36 + d + .07, 1.13 - Math.abs(d) * .16, -.24], .028, "#FFEBC4", {n: 5}));
    A.dans({x: .42, y: 1.12, z: .02, r: [-.5, 0, 0]}, () => { A.tube([[-.1, -.3, .02], [.2, 0, .05], [.36, .22, 0], [.2, .4, 0], [.02, .2, 0], [-.02, .2, .06], [-.2, .4, 0], [-.36, .22, 0], [-.2, 0, 0], [.1, -.3, .06]], .068, "#A9602C", {n: 8, seg: 44}); [[.3, .3], [-.3, .3], [.12, -.06], [-.12, -.06], [.33, .15], [-.33, .15]].forEach(([x, y]) => A.boite(x, y, .07, .035, .035, .035, blanc, {b: 0})); });
  },
  // a bear sitting on a stump, a pot of honey between its paws
  ours(A, T){
    A.cyl(0, 0, 0, .74, .3, T.bois, {n: 16, dessus: "#E6BE86"}).anneau(0, .305, 0, .45, .018, "#B98850", {r: [PI / 2, 0, 0], n: 4});
    const b = "#9A623A", c = "#B77B4B", m = "#F1D3A6"; A.boule(0, .78, -.05, [.5, .52, .45], b, {n: 2, haut: c}).boule(0, .74, .24, [.33, .37, .2], m, {n: 2}).boule(0, 1.48, 0, [.42, .38, .38], b, {n: 2, haut: c}).boule(0, 1.39, .3, [.2, .15, .16], m, {n: 2}).boule(0, 1.46, .45, [.075, .055, .05], "#2B2733", {n: 1});
    [-1, 1].forEach(s => { A.boule(s * .32, 1.8, -.02, [.15, .15, .1], b, {n: 1}).boule(s * .32, 1.8, .05, [.09, .09, .06], m, {n: 1}).boule(s * .15, 1.56, .335, [.045, .058, .03], "#2B2733", {n: 1}).boule(s * .138, 1.58, .36, .016, blanc, {n: 1}); A.boule(s * .36, .42, .42, [.18, .17, .26], b, {n: 1}).boule(s * .36, .43, .65, [.11, .11, .04], m, {n: 1}).boule(s * .42, .92, .26, [.14, .3, .16], b, {n: 1, r: [-.8, 0, s * .4]}); });
    A.tour(0, .62, .56, [[.13, 0], [.2, .08], [.19, .24], [.14, .3], [.16, .33]], 14, ["#5C8FD6", "#5C8FD6", "#4A7BC2", "#FFD257"]).cyl(0, .92, .56, .13, .05, "#FFB92E", {n: 12});
  },
  // a book of tales: a castle and its firs stand up from its pages
  contes(A, T){
    A.boite(0, 0, 0, 1.3, .5, .8, T.boisClair, {b: .04}).boite(0, .5, 0, 1.76, .06, 1.1, "#B8324A", {b: .02}); [-1, 1].forEach(s => A.surface((u, v) => { const t = s > 0 ? u : 1 - u; return [s * (.01 + t * .82), .58 + Math.sin(t * PI) * .08, .5 - v]; }, 8, 1, "#FFFAEA"));
    [-.24, .24].forEach(x => { A.boite(x, .64, -.16, .2, .74, .06, "#F5C6D6", {b: 0}); A.forme([[-.15, 0], [.15, 0], [0, .3]], "#5C8FD6", {ep: .06, x, y: 1.38, z: -.19}); A.boite(x, 1.12, -.125, .06, .12, .02, "#7A4A8C", {b: 0}); }); A.boite(0, .64, -.17, .34, .48, .06, "#FBDDE7", {b: 0}).forme([[-.09, 0], [-.09, .16], [0, .25], [.09, .16], [.09, 0]], "#7A4A2C", {ep: .02, y: .64, z: -.14}); A.tige([0, 1.1, -.17], [0, 1.6, -.17], .012, T.bois).forme([[0, 0], [.22, .07], [0, .14]], "#F6C445", {ep: .02, y: 1.45, z: -.17});
    [[-.56, .05], [.55, 0], [.68, .2]].forEach(([x, z]) => { A.forme([[-.15, 0], [.15, 0], [0, .46]], "#3C9A66", {ep: .04, x, y: .62, z}); }); [[-.4, .3], [.32, .32]].forEach(([x, z]) => { for (let k = 0; k < 3; k++) A.boite(x, .665, z - .1 + k * .1, .4 - k * .08, .012, .028, "#B9A98C", {b: 0}); });
  },
  // the mountain in a snow globe
  neige(A, T){
    A.tour(0, 0, 0, [[.78, 0], [.78, .12], [.62, .22], [.58, .4]], 24, [T.bois, T.boisClair, T.bois]).cyl(0, .4, 0, .6, .04, "#EFF7FF", {n: 24});
    A.tour(-.05, .44, -.05, [[.5, 0], [.22, .46], [0, .84]], 7, ["#7F8FB5", blanc], {facettes: true}).tour(.3, .44, .02, [[.26, 0], [.12, .24], [0, .44]], 6, ["#95A4C6", blanc], {facettes: true}); [[-.38, .2, .24], [.05, .38, .22], [.38, .26, .2]].forEach(([x, z, e]) => sapin(A, x, z, e, .43));
    const H = hasard3D(12); for (let i = 0; i < 22; i++) { const a = H() * TAU, h = .6 + H() * .85, r = Math.sqrt(Math.max(0, .74 ** 2 - (h - .95) ** 2)) * H(); A.boule(Math.cos(a) * r, h, Math.sin(a) * r, .024, blanc, {n: 0}); }
    A.boule(0, .98, 0, .8, "#DDF3FF", {n: "s", mat: "clair", seg: 24, seg2: 16});
  }
};

export async function construire(B){
  const {G, T, poser, sensible, part, cotes} = B, H = 2.4;
  alpes(B); await gare(B); horloge(B);

  /* the ground of the house: the yard, the workshop, the pit, the high terrace */
  poser(piece(A => {
    const R = hasard3D(5), dalles = (x0, x1, z0, z1, y) => { let n = 0; for (let z = z0; z < z1 - .05; z += 1, n++) for (let x = x0 - (n % 2) * .8; x < x1; x += 1.6) { const a = Math.max(x0, x), b = Math.min(x1, x + 1.6); if (b - a > .1) A.boite((a + b) / 2, y - .12, z + .5, b - a - .05, .12, .95, melange(T.pierre, R() > .5 ? blanc : "#8D88A4", R() * .3), {b: .02}); } };
    A.boite(22, -.5, 27.98, 17.6, .475, 7.96, "#8D88A4", {b: 0}); dalles(13.2, 30.8, 24.4, 31.4, 0);
    planches(A, T, 14, 30, 19, 24.4, 0, .5); planches(A, T, 14, 30, 12, 15, 0, .5); A.boite(22, .005, 21.6, 1.7, .03, 5, T.rouge, {b: .01}).boite(22, .008, 21.6, 1.4, .03, 5, "#F2C9A0", {b: .01}).boite(22, .011, 21.6, 1.2, .03, 5, T.rouge, {b: .01});
    planches(A, T, 14, 20, 9, 12, H, .5); planches(A, T, 24, 30, 9, 12, H, .5); dalles(14, 30, 0, 9, H); A.boite(22, H - .6, 4.5, 16, .575, 9, "#8D88A4", {b: 0}); [19.93, 24.07].forEach(x => A.boite(x, 0, 10.5, .14, H - .08, 3, T.boisClair, {b: 0}));
    // under the terrace: logs and beams, small round windows
    for (const [a, b] of [[14, 20], [24, 30]]) { for (let i = 0; i < 6; i++) A.tige([a, .2 + i * .38, 11.95], [b, .2 + i * .38, 11.95], .2, i % 2 ? T.boisClair : melange(T.boisClair, T.bois, .3), {n: 9}); [a + .1, b - .1].forEach(x => A.boite(x, 0, 12, .26, H, .3, T.bois, {b: .03})); A.forme(rond(.42, 22, (a + b) / 2, 1.25), "#FFE3A0", {ep: 0, z: 12.17, mat: "lueur"}).anneau((a + b) / 2, 1.25, 12.17, .44, .07, T.bois, {n: 6, seg: 22}).boite((a + b) / 2, .84, 12.19, .05, .84, .04, T.bois, {b: 0}).boite((a + b) / 2, 1.22, 12.19, .84, .05, .04, T.bois, {b: 0}); }
    [13.8, 30.2].forEach(x => { for (let i = 0; i < 6; i++) for (let j = 0; j < 3; j++) A.boite(x, .02 + j * .78, 1 + i * 2, .5, .75, 1.94, melange(T.pierre, "#6A6488", ((i + j * 2) % 4) * .1), {b: .05}); });
    // rails
    [[14.2, 18.95, 20.8, 18.95, 0], [23.2, 18.95, 29.8, 18.95, 0], [14.2, 15.05, 20.8, 15.05, 0], [23.2, 15.05, 29.8, 15.05, 0], [14.1, 11.8, 19.7, 11.8, H], [24.3, 11.8, 29.9, 11.8, H], [19.7, 9.1, 19.7, 11.8, H], [24.3, 9.1, 24.3, 11.8, H], [14.1, .4, 14.1, 11.8, H], [29.9, .4, 29.9, 11.8, H]].forEach(r => rampe(A, T, ...r));
    // the pit: its walls, its bottom
    A.boite(22, -4.3, 17, 16, .2, 4.4, "#4A3A4E", {b: 0}); [14.96, 19.04].forEach(z => A.boite(22, -4.2, z, 16, 3.75, .1, "#7A5A54", {b: 0})); [14, 30].forEach(x => A.boite(x, -4.2, 17, .1, 4.2, 4, "#6E504C", {b: 0})); for (let i = 0; i < 9; i++) A.boite(14.2 + i * 1.95, -4.2, 15.06, .2, 3.8, .14, T.bois, {b: .02});
    // the benches of the workshop: a clock being made, tools, wooden toys
    [[17.5, 21], [26, 21]].forEach(([x, z], i) => { A.boite(x, .78, z, 2.1, .12, .9, T.boisClair, {b: .03}); [-.88, .88].forEach(d => A.boite(x + d, 0, z, .16, .8, .7, T.bois, {b: .02})); A.boite(x, .5, z, 1.7, .1, .6, T.boisClair, {b: .02});
      if (!i) { A.dans({x: x - .5, y: 1.42, z}, () => engrenage(A, .4, 12, T.or, {ep: .1})); A.boite(x + .1, .9, z + .15, .34, .06, .34, T.cuivre, {b: .02}).dans({x: x + .65, y: .92, z: z + .1, r: [-PI / 2, 0, .5]}, () => engrenage(A, .22, 9, T.acier, {ep: .07})); A.tige([x - .1, .93, z + .34], [x + .4, .93, z + .3], .035, T.rouge); }
      else { [[-.6, "#E2574C"], [0, "#5C8FD6"], [.6, "#F6C445"]].forEach(([d, c], k) => A.dans({x: x + d, y: .9, z}, () => { A.boite(0, 0, 0, .4, .4 + k * .1, .26, c, {b: .03}).forme([[-.3, 0], [.3, 0], [0, .3]], T.bois, {ep: .32, y: .38 + k * .1, z: -.16}).forme(rond(.13, 16, 0, .24 + k * .05), blanc, {ep: .02, z: .13}).boite(0, .24 + k * .05, .155, .02, .1, .01, "#2B2733", {b: 0}); })); } });
    // the doormat, by the way in
    A.boite(22, -.3, 49.5, 2.4, .3, 1, T.pierre, {b: .03}).boite(22, .005, 49.45, 1.7, .05, .8, T.rouge, {b: .02}).forme([[-.25, .1], [.25, .1], [0, -.2]], blanc, {ep: .02, x: 22, y: .06, z: 49.45, r: [-PI / 2, 0, 0]});
    [[13.6, 20.6], [23.4, 30.4]].forEach(([a, b]) => { A.boite((a + b) / 2, -.1, 31.4, b - a, .6, .42, T.pierre, {b: .05}).boite((a + b) / 2, .48, 31.4, b - a, .22, .5, T.bois, {b: .03}); for (let x = a + .3; x < b; x += .42) A.boule(x, .78, 31.4 + (R() - .5) * .14, [.2, .17, .2], "#4FA35A", {n: 1}).boule(x + (R() - .5) * .16, .94, 31.4 + (R() - .5) * .2, .12, ["#E2433C", "#F48FB1", blanc][Math.floor(R() * 3)], {n: 1}); });
  }));

  // the side walls of the workshop, hung with clocks whose pendulums swing
  cotes.push(...[[14, PI / 2, -1], [30, -PI / 2, 1]].map(([x, r, s]) => { const g = new THREE.Group(); g.position.set(x + s * .18, 0, s < 0 ? 24 : 12); g.rotation.y = r; poser(g);
    g.add(piece(A => { A.boite(6, 0, 0, 12, 3.2, .34, T.mur, {b: 0}).boite(6, 0, 0, 12, .8, .42, T.boisClair, {b: .02}).boite(6, 3.2, 0, 12.2, .2, .6, T.bois, {b: .03}); [.1, 3, 6, 9, 11.9].forEach(X => A.boite(X, 0, 0, .28, 3.2, .5, T.bois, {b: .03})); }));
    [1.55, 4.5, 7.5, 10.45].forEach((X, i) => { const c = [T.rouge, "#4F86D6", T.vif, "#8A5CC0"][(i + (s > 0 ? 2 : 0)) % 4], q = new THREE.Group(); q.position.set(X, 1.62, .2); g.add(q);
      q.add(piece(A => { A.boite(0, 0, .16, .95, .82, .34, c, {b: .04}).forme([[-.72, 0], [.72, 0], [0, .62]], T.bois, {ep: .46, b: .03, y: .76, z: -.02}).forme(rond(.31, 24, 0, .43), "#FFFDF3", {ep: .03, z: .33}).anneau(0, .43, .35, .32, .04, T.or, {n: 5, seg: 22}); for (let k = 0; k < 12; k++) A.boite(Math.sin(k * TAU / 12) * .25, .41 + Math.cos(k * TAU / 12) * .25, .365, .03, .04, .01, "#2F3A5C", {b: 0}); const h = i * 1.3 + 1; A.tige([0, .43, .375], [Math.sin(h) * .14, .43 + Math.cos(h) * .14, .375], .018, "#2F3A5C").tige([0, .43, .385], [Math.sin(h * 3) * .22, .43 + Math.cos(h * 3) * .22, .385], .013, T.rouge); A.forme(coeur(0, .98, .12), T.rouge, {ep: .04, z: .45}); }));
      const p = new THREE.Group(); p.position.set(0, .05, .2); p.add(piece(A => A.tige([0, 0, 0], [0, -.62, 0], .018, T.or).cyl(0, -.7, 0, .13, .04, T.or, {n: 16, r: [PI / 2, 0, 0], dessous: true}))); q.add(p); B.suivre(o => { p.rotation.z = o.calme ? 0 : Math.sin(o.t * (3 + i * .22) + i) * .3; }); });
    return {s, x, g}; }));

  /* the front of the house is a cuckoo clock; it steps down when the hero is behind it */
  const F = new THREE.Group(); F.position.z = 24.2; poser(F); let fe = 1; B.suivre(o => { fe = o.va(fe, o.heros.z < 24.2 && o.heros.z > 11 ? .16 : 1, 7); F.scale.y = fe; });
  const haut = new THREE.Group(); F.add(haut); B.suivre(() => { haut.visible = fe > .5; });      // the roof, the dial, the cuckoo: out of sight from inside
  F.add(piece(A => {
    for (const [a, b] of [[13.8, 21], [23, 30.2]]) { for (let i = 0; i < 9; i++) A.tige([a, .2 + i * .38, 0], [b, .2 + i * .38, 0], .21, i % 2 ? T.boisClair : melange(T.boisClair, T.bois, .28), {n: 9}); [a + .12, b - .12].forEach(x => A.boite(x, 0, .05, .34, 3.5, .54, T.bois, {b: .04})); }
    // a window and its shutters
    A.surface((u, v) => [16.6 + u * 1.5, 1.05 + v * 1.15, .27], 1, 2, (u, v) => v > .5 ? "#FFF6D6" : "#FFE3A0", {mat: "lueur"}).boite(17.35, 1.05, .28, .07, 1.15, .06, blanc, {b: 0}).boite(17.35, 1.6, .28, 1.5, .07, .06, blanc, {b: 0}); [16.2, 18.5].forEach(x => { A.boite(x, 1, .3, .7, 1.26, .1, T.vif, {b: .03}).forme(coeur(x, 1.65, .16), "#FFF6D6", {ep: .02, z: .35}); }); A.boite(17.35, .76, .48, 1.9, .26, .4, T.bois, {b: .03}); for (let i = 0; i < 6; i++) A.boule(16.6 + i * .3, 1.1, .5, [.18, .15, .18], "#4FA35A", {n: 1}).boule(16.6 + i * .3, 1.24, .56, .11, i % 2 ? "#E2433C" : "#F48FB1", {n: 1});
    // the frame of the way in
    [-1, 1].forEach(s => A.boite(22 + s * 1.13, 0, .1, .28, 2.75, .7, T.vif, {b: .04})); A.boite(22, 2.62, .1, 2.6, .24, .74, T.vif, {b: .04});
  }));
  haut.add(piece(A => {
    A.boite(22, 2.55, 0, 2.1, .95, .4, T.bois, {b: .03}).forme([[13.6, 3.4], [30.4, 3.4], [22, 8]], T.mur, {ep: .34, z: -.17}); for (let i = 1; i < 6; i++) [-1, 1].forEach(s => { const x = i * 1.4; A.boite(22 + s * x, 3.4, .2, .18, 4.45 - x * .545, .08, T.bois, {b: 0}); });
    [-1, 1].forEach(s => { A.surface((u, v) => { const t = s > 0 ? u : 1 - u; return [22 + s * t * 9.4, 8.35 - t * 5.15 + .02, 1.1 - v * 2.4]; }, 14, 4, (u, v) => (Math.round(u * 14) + Math.round(v * 4)) % 2 ? "#7D4A34" : "#8C5640", {dos: T.bois}); const P = []; for (let i = 0; i <= 26; i++) { const t = i / 26; P.push([22 + s * t * 9.4, 8.35 - t * 5.15 - (i % 2 ? .52 : .3)]); } const Q = [[22, 8.42], [22 + s * 9.4, 3.27], ...P.reverse()]; A.forme(s > 0 ? Q.reverse() : Q, blanc, {ep: .1, z: 1.08}); });
    // carved leaves and hearts, the shelf under the dial
    [-1, 1].forEach(s => { [[2.6, 5.4], [3.7, 4.7]].forEach(([d, y], i) => A.boule(22 + s * d, y, .26, [.62 - i * .1, .26, .1], "#4FA35A", {n: 1, r: [0, 0, s * (i ? -.5 : .5)]})); A.forme(coeur(22 + s * 5.4, 4.15, .3), T.rouge, {ep: .1, z: .2}); }); A.boite(22, 3.36, .35, 4.6, .16, .7, T.bois, {b: .03});
    // the cuckoo's window
    A.boite(22, 5.98, .12, 1.3, 1.16, .2, T.bois, {b: .03}).boite(22, 6.05, .2, .98, .92, .06, "#3A2430", {b: 0});
  }));
  cadran(B, haut, 22, 4.72, .22, 1.02); porteChef(B, F, 27, .24);
  const volets = [-1, 1].map(s => { const g = new THREE.Group(); g.position.set(22 + s * .5, 6.05, .3); g.add(piece(A => A.boite(-s * .25, 0, 0, .49, .92, .06, T.vif, {b: .02}).boule(-s * .4, .46, .06, .05, T.or, {n: 1}))); haut.add(g); return {g, s}; });
  const oiseau = new THREE.Group(); haut.add(oiseau); oiseau.add(piece(A => { A.boule(0, 0, 0, [.25, .27, .36], "#4F9BE0", {n: 2, haut: "#7CC0F5"}).boule(0, -.06, .16, [.18, .18, .22], blanc, {n: 1}).boule(0, .3, .22, .23, "#4F9BE0", {n: 2, haut: "#7CC0F5"}).tour(0, .27, .42, [[.08, 0], [0, .24]], 7, "#F6A23C", {r: [PI / 2, 0, 0]}); [-1, 1].forEach(s => A.boule(s * .13, .36, .38, .045, "#2B2733", {n: 1}).boule(s * .26, .03, -.04, [.06, .17, .27], "#3B7FC4", {n: 1})); A.boite(0, -.32, -.3, .2, .07, 1.1, T.boisClair, {b: .01}); }));
  let kc = 0; B.suivre(o => { kc = o.va(kc, part("porte") >= 1 ? 1 : 0, 3); volets.forEach(v => { v.g.rotation.y = v.s * kc * 1.9; }); oiseau.visible = kc > .05; oiseau.position.set(22, 6.42, -.1 + kc * (1 + (o.calme ? 0 : Math.max(0, Math.sin(o.t * 2.6)) * .3))); oiseau.rotation.x = o.calme ? 0 : Math.max(0, Math.sin(o.t * 2.6)) * .3; });
  const battants = [-1, 1].map(s => { const g = new THREE.Group(); g.position.set(22 + s, 0, 0); g.add(piece(A => { A.boite(-s * .5, .02, 0, .998, 2.56, .14, T.boisClair, {b: .03}); [.25, 2.2].forEach(y => A.boite(-s * .5, y, 0, .96, .14, .19, T.bois, {b: .02})); A.forme(coeur(-s * .5, 1.5, .26), T.rouge, {ep: .05, z: .07}).boule(-s * .86, 1.1, .12, .08, T.or); })); F.add(g); sensible(g, 21, 24); return {g, s}; });
  B.suivre(o => battants.forEach(b => { b.g.rotation.y = o.va(b.g.rotation.y, part("porte") ? -b.s * 1.75 : 0, 3); })); plein(B, F, "porte", 2, 2.5, .3, 22, 1.25, 0);

  /* the pit: wheels that turn, and the great one, which comes up like a screw */
  const roues = [[16.2, -.95, 17.2, 1.75, 18, T.cuivre, 0], [27.8, -.95, 16.9, 1.75, 18, T.acier, 0], [18.6, -2.2, 16.2, 1.5, 15, T.or, 0], [25.4, -2.2, 17.8, 1.5, 15, T.rouge, 0], [15.4, -2, 15.35, 1.15, 13, T.or, 1], [19.2, -1.75, 15.3, .95, 11, "#4F86D6", 1], [25, -1.75, 15.3, .95, 11, T.vif, 1], [28.7, -2, 15.35, 1.15, 13, T.or, 1]].map(([x, y, z, r, n, c, debout], i) => { const g = new THREE.Group(); g.position.set(x, y, z); const q = new THREE.Group(); q.add(piece(A => engrenage(A, r, n, c))); if (!debout) g.rotation.x = -PI / 2; g.add(q); poser(g); return {q, v: (i % 2 ? -1 : 1) * 1.2 / r}; });
  B.suivre(o => { if (!o.calme) roues.forEach(r => { r.q.rotation.z = o.t * r.v * .35; }); });
  const grande = new THREE.Group(), tourne = new THREE.Group(); grande.position.set(22, 0, 17); grande.add(tourne); tourne.add(piece(A => { A.dans({y: -.34, r: [-PI / 2, 0, 0]}, () => engrenage(A, 2.06, 22, T.or, {ep: .32, dent: .22, rayons: 6})); A.cyl(0, -4.2, 0, .55, 3.86, "#9AA9C6", {n: 18}); for (let i = 0; i < 30; i++) { const a = i * .62; A.boule(Math.cos(a) * .55, -4 + i * .12, Math.sin(a) * .55, [.13, .07, .13], "#D5DEEE", {n: 0}); } })); poser(grande);
  let kg = 0; B.suivre(o => { kg = o.va(kg, part("pont"), 1.7); grande.position.y = -2.7 * (1 - kg); tourne.rotation.y = kg * PI * 2; }); plein(B, G, "pont", 4, .3, 4, 22, -.2, 17);

  /* the stairs: six wooden steps with brass teeth */
  marches(B, "escalier", 22, 12, 3, 0, H, 4, (A, h, p, l, i) => { A.boite(0, 0, 0, l, h, p, i % 2 ? T.boisClair : melange(T.boisClair, blanc, .14), {b: .025}); for (let k = 0; k < 8; k++) A.boite(-1.75 + k * .5, h - .17, p / 2 + .02, .26, .13, .06, T.or, {b: .015}); });
  const trappe = poser(piece(A => { A.boite(22, -.06, 10.5, 4, .07, 3, "#7A5A54", {b: 0}).boite(22, 0, 9.05, 4, H - .1, .08, "#7A5A54", {b: 0}); [.9, 1.7, 2.5].forEach((y, i) => A.dans({x: 20.7 + i * 1.3, y: 1.15, z: 9.1}, () => engrenage(A, .55, 11, [T.or, T.cuivre, T.acier][i], {ep: .08}))); })); sensible(trappe, 21, 10);

  /* the terrace: two weights to pull, the hands that bar the way */
  const poids = (id, x, c) => { const q = passage(id, B.region); sensible(poser(piece(A => { A.boite(x, H, 6.3, 1, .16, .8, T.bois, {b: .03}).boite(x, H + .1, 6.05, .2, 2.75, .2, T.boisClair, {b: .03}).boite(x, H + 2.05, 6.2, .95, .75, .5, c, {b: .04}).forme([[-.72, 0], [.72, 0], [0, .55]], T.bois, {ep: .7, b: .03, x, y: H + 2.75, z: 5.86}).forme(rond(.29, 22, x, H + 2.43), "#FFFDF3", {ep: .03, z: 6.45}).tige([x, H + 2.43, 6.49], [x + .12, H + 2.55, 6.49], .02, "#2F3A5C").tige([x, H + 2.43, 6.5], [x - .02, H + 2.65, 6.5], .016, T.rouge); })), q.x, q.y);
    const pomme = s => { const g = new THREE.Group(); g.position.set(x + s * .26, H, 6.35); g.add(piece(A => A.tige([0, 0, 0], [0, 1, 0], .022, T.or, {n: 5})), piece(A => { for (let k = 0; k < 6; k++) A.tour(0, -.62 + k * .115, 0, [[[.08, .17, .2, .19, .15, .09][k], 0], [[.13, .2, .215, .2, .16, .1][k], .07], [.03, .15]], 9, [c, melange(c, blanc, .25)], {a0: k * .35}); })); poser(g); return g; }, a = pomme(-1), b = pomme(1); sensible(a, q.x, q.y); sensible(b, q.x, q.y); plein(B, G, id, 1.1, 2.6, .8, x, H + 1.3, 6.3); let k = 0;
    B.suivre(o => { k = o.va(k, part(id) >= 1 ? 1 : 0, 2.6); a.position.y = H + 1.62 - k * .95; b.position.y = H + .67 + k * .95; [a, b].forEach(g => { g.children[0].scale.y = H + 2.2 - g.position.y; }); }); };
  poids("levier_g", 15.5, "#4F86D6"); poids("levier_d", 28.5, T.cuivre);
  poser(piece(A => { for (const [a, b] of [[14.1, 20.8], [23.2, 29.9]]) { const n = Math.round((b - a) / .5); for (let i = 0; i <= n; i++) { const x = a + (b - a) * i / n; A.boite(x, H, 5.5, .2, .78, .08, i % 2 ? T.boisClair : melange(T.boisClair, blanc, .2), {b: .02}).tour(x, H + .76, 5.5, [[.13, 0], [0, .16]], 4, T.boisClair); } [.2, .52].forEach(y => A.boite((a + b) / 2, H + y, 5.44, b - a, .1, .06, T.bois, {b: 0})); } [20.9, 23.1].forEach(x => A.boite(x, H, 5.5, .3, 1.25, .3, T.vif, {b: .04}).boule(x, H + 1.36, 5.5, .17, T.or)); }));
  const aiguilles = [["levier_g", 20.9, 1, 1.75, "#2F3A5C", .72], ["levier_d", 23.1, -1, 1.2, T.rouge, 1]].map(([id, x, s, L, c, y], i) => { const g = new THREE.Group(); g.position.set(x, H + y, 5.68 + i * .08); g.add(piece(A => { const P = [[-.18, -.08], [L * .62, -.06], [L * .62, -.2], [L, 0], [L * .62, .2], [L * .62, .06], [-.18, .08]].map(([a, b]) => [a * s, b]); A.forme(s > 0 ? P : P.reverse(), c, {ep: .07, b: .015}).boule(0, 0, .08, .11, T.or, {n: "s"}); })); poser(g); sensible(g, 21, 5); return {g, id, s}; });
  B.suivre(o => aiguilles.forEach(a => { a.g.rotation.z = o.va(a.g.rotation.z, part(a.id) >= 1 ? a.s * PI / 2 : 0, 2.4); })); plein(B, G, "grille", 2, 1.1, .3, 22, H + .6, 5.5);

  /* the tower, its great dial, its little dancers when the treasure is won */
  poser(piece(A => {
    const x0 = 18.9, x1 = 25.1; A.boite(22, H, .1, x1 - x0, 6.2, 1, T.mur, {b: .03}); [x0, x1].forEach(x => { for (let i = 0; i < 8; i++) A.boite(x, H + i * .78, .15, i % 2 ? .62 : .46, .76, 1.14, melange(T.pierre, blanc, i % 2 ? .25 : .05), {b: .04}); }); A.boite(22, H + 6.2, .1, x1 - x0 + .8, .24, 1.5, T.bois, {b: .04}); A.tour(22, H + 6.42, .1, [[4.6, 0], [1.2, 1.9], [0, 3.6]], 4, ["#B5483C", "#C9584A"], {facettes: true, a0: PI / 4, ez: .35}).boule(22, H + 10.1, .1, .25, T.or);
    for (let i = 0; i < 7; i++) A.boite(19.4 + i * .87, H, .64, .12, .95, .06, T.boisClair, {b: .01}); A.boite(22, H + .95, .66, 6, .12, .12, T.bois, {b: .02});
    A.cyl(16.9, H, 1.9, 1.25, .5, T.bois, {n: 26, dessus: "#F7D9A6"}).cyl(16.9, H + .46, 1.9, .16, 1.95, T.or, {n: 12}).tour(16.9, H + 2.3, 1.9, [[1.4, 0], [1.36, .1], [.5, .62], [0, .95]], 18, (i) => i % 2 ? T.rouge : blanc, {facettes: true}).boule(16.9, H + 3.3, 1.9, .14, T.or);
  }));
  cadran(B, G, 22, H + 3.55, .62, 1.95);
  const manege = new THREE.Group(); manege.position.set(16.9, H + .5, 1.9); poser(manege);
  manege.add(piece(A => [["#E2574C", "#7A4A2C"], ["#4F86D6", "#F6C445"], ["#2F8F6B", "#B5532F"], ["#8A5CC0", "#3A2430"]].forEach(([c, ch], i) => { const a = i * PI / 2; A.dans({x: Math.sin(a) * .8, z: Math.cos(a) * .8, r: [0, a, 0]}, () => { if (i % 2) A.tour(0, 0, 0, [[.3, 0], [.12, .42]], 12, c); else [-.08, .08].forEach(x => A.boite(x, 0, 0, .11, .32, .13, "#5A3A2A", {b: .02})); A.boite(0, i % 2 ? .4 : .3, 0, .28, .32, .2, i % 2 ? blanc : c, {b: .05}).boule(0, .84, 0, [.16, .17, .16], "#FBD3B0", {n: 2}).boule(0, .92, -.04, [.18, .14, .17], ch, {n: 1}); [-1, 1].forEach(s => { A.boule(s * .06, .85, .145, .022, "#2B2733", {n: 0}); A.tige([s * .15, .66, 0], [s * .32, .86, .05], .045, i % 2 ? blanc : c); }); if (!(i % 2)) A.cyl(0, .98, 0, .22, .03, "#2F8F6B", {n: 14}).tour(0, 1, 0, [[.13, 0], [.09, .16]], 10, "#2F8F6B"); }); })));
  let tm = 0; B.suivre(o => { if (part("tresor") >= 1 && !o.calme) tm += o.dt; manege.rotation.y = tm * .8 + .4; });

  /* the chimes, the bells of the tours, the chests */
  sensible(poser(piece(A => { [-1, 1].forEach(s => A.boite(27 + s * 1.02, H, 2.4, .2, 2.4, .26, T.bois, {b: .03}).boite(27 + s * 1.02, H, 2.4, .34, .14, .8, T.boisClair, {b: .03})); A.boite(27, H + 2.35, 2.4, 2.6, .22, .36, T.vif, {b: .04}); })), 26, 2);
  const tubes = [1.75, 1.55, 1.35, 1.15, .95].map((l, i) => { const g = new THREE.Group(); g.position.set(26.26 + i * .37, H + 2.32, 2.4); g.add(piece(A => A.tige([0, 0, 0], [0, -.14, 0], .02, "#E9D9B0", {n: 4}).cyl(0, -.12 - l, 0, .095, l, [T.or, T.cuivre, "#C9D6EA", T.or, T.cuivre][i], {n: 12, dessous: true}))); poser(g); sensible(g, 26, 2); return g; });
  const zone = new THREE.Mesh(new THREE.BoxGeometry(2, 2.2, .4).translate(27, H + 1.2, 2.4), new THREE.MeshBasicMaterial({visible: false})); poser(zone); sensible(zone, 26, 2);      // the finger never slips between two tubes
  B.suivre(o => tubes.forEach((g, i) => { g.rotation.z = o.calme ? 0 : Math.sin(o.t * 1.7 + i * .8) * .05; }));
  poser(piece(A => { [25.4, 29.6].forEach(x => A.cyl(x, H, .9, .09, 3.9, T.boisClair, {n: 8}).boule(x, H + 3.98, .9, .14, T.or)); A.tube([[25.4, H + 3.85, .9], [27.5, H + 3.5, .9], [29.6, H + 3.85, .9]], .025, "#E9D9B0", {seg: 12}); }));
  prix(B, (i, c) => piece(A => { const x = 25.85 + i * .55, y = H + 3.8 - Math.sin((x - 25.4) / 4.2 * PI) * .33; A.tour(x, y - .46, .9, [[.24, 0], [.22, .05], [.17, .3], [.06, .38]], 10, [T.or, c, c], {ez: .7}).boule(x, y - .47, .9, .06, "#6B4029", {n: 1}).anneau(x, y - .04, .9, .06, .016, T.or, {n: 4, seg: 10}); }));
  const reste = await Promise.all([coffre(B, "coffre_g", "chest", 15.5, 22.5, 0, .75, .5), coffre(B, "coffre_d", "chest", 28.5, 22.5, 0, .75, -.5), coffre(B, "tresor", "chest-gold", 22, 2.3, H, 1.15),
    modele("barrel-large", 14.7, 0, 19.7, .5), modele("crates-stacked", 29.2, 0, 19.9, .5, -.3), modele("coin-stack-medium", 20.6, H, 2, 1.3), modele("coin-stack-medium", 23.5, H, 2.2, 1.6, 1), modele("stool", 18.9, 0, 21.6, .6)]);
  reste.forEach(o => o && G.add(o));
}

/* the mountains all around, the meadow, the firs */
function alpes(B){
  B.poser(piece(A => {
    const h = "#A5D67F", H = hasard3D(8); A.boite(22, -.5, 34.2, 130, .47, 5.6, h, {b: 0}).boite(22, -.5, 63, 130, .47, 42, h, {b: 0}); [[-20, 66], [64, 66]].forEach(([x, l]) => A.boite(x, -.5, 6, l, .47, 51, h, {b: 0})); A.boite(22, -.5, -10, 19, .47, 20, h, {b: 0});
    [[-12, -14, 15, 19], [4, -20, 13, 17], [22, -24, 17, 24], [39, -19, 13, 16], [55, -14, 16, 20], [-24, 6, 14, 15], [66, 6, 14, 15], [-26, 28, 13, 13], [70, 28, 13, 13]].forEach(([x, z, r, k], i) => { const c = melange("#8093BD", "#A8B4D4", (i % 3) / 2.4); A.tour(x, -.5, z, [[r, 0], [r * .55, k * .45], [r * .26, k * .75]], 8, ["#7FAE86", c], {facettes: true, a0: i}).tour(x, -.5, z, [[r * .33, k * .67], [r * .16, k * .86], [0, k]], 8, [blanc, "#F2F8FF"], {facettes: true, a0: i}); });
    for (let i = 0; i < 40; i++) { const g = i % 2, x = g ? 38.5 + H() * 14 : 5.5 - H() * 14, z = -4 + H() * 54; if (z > 34.8 && z < 44) continue; sapin(A, x, z, 1.1 + H() * .9); } for (let i = 0; i < 9; i++) if (i !== 4) sapin(A, 12.5 + i * 2.3, -2.6 - H() * 2.5, 1.5 + H() * .7);
    [[11.5, 27], [11.8, 21], [11.4, 14], [32.4, 26], [32.3, 19], [32.6, 13], [11.6, 7], [32.5, 6]].forEach(([x, z], i) => sapin(A, x, z, 1.35 + (i % 3) * .2));
  }));
}
/* the little station: two tracks in a cutting, a train on each. An answer brings the first, whose flat wagon fills half of the gap; then the other */
async function gare(B){
  const {G, T, poser, part} = B, H = hasard3D(33), Y = -1.35;
  poser(piece(A => {
    const pave = (x0, x1, z0, z1) => { let n = 0; for (let z = z0; z < z1 - .05; z += 1.06, n++) for (let x = x0 - (n % 2) * .9; x < x1; x += 1.8) { const a = Math.max(x0, x), b = Math.min(x1, x + 1.8); if (b - a > .1) A.boite((a + b) / 2, -.12, z + .53, b - a - .05, .12, 1.01, melange(T.pierre, H() > .5 ? blanc : "#8D88A4", H() * .32), {b: .02}); } };
    pave(8, 36, 32, 36.9); pave(8, 36, 42.1, 49.6); [[34.45, 4.9], [45.85, 7.5]].forEach(([z, d]) => A.boite(22, -.3, z, 28, .275, d, "#8D88A4", {b: 0}));
    // the cutting: its walls, its gravel, its rails
    A.boite(22, Y - .5, 39.5, 130, .36, 5.4, "#A79C94", {b: 0}); [36.98, 42.02].forEach((z, i) => { A.boite(22, Y - .3, z + (i ? .1 : -.1), 130, -Y + .16, .2, "#9A8F9E", {b: 0}); for (let x = 8; x < 36; x += 1.2) A.boite(x + .6, -.1, z + (i ? .1 : -.1), 1.14, .17, .4, i || Math.floor(x) % 2 ? "#E8E3EC" : "#F6C445", {b: .04}); });
    [38.25, 40.75].forEach(z => { for (let x = -14; x < 58; x += .85) A.boite(x, Y - .16, z, .3, .1, 1.9, T.bois, {b: 0}); [-.68, .68].forEach(d => A.boite(22, Y - .06, z + d, 90, .09, .1, "#8FA3C4", {b: 0})); });
    // chalets on the far bank
    const chalet = (x, z, l, h, c) => { A.boite(x, 0, z, l, h * .5, 2.6, "#FBEFD8", {b: .04}).boite(x, h * .5, z, l + .1, h * .5, 2.7, c, {b: .04}); A.forme([[-l / 2, 0], [l / 2, 0], [0, l * .42]], c, {ep: 2.6, x, y: h, z: z - 1.3}); [-1, 1].forEach(s => { A.surface((u, v) => { const t = s > 0 ? u : 1 - u; return [x + s * t * (l / 2 + .5), h + l * .42 + .1 - t * (l * .42 + .42), z + 1.75 - v * 3.5]; }, 6, 4, blanc, {dos: T.bois}); });
      A.boite(x, h * .5 - .06, z + 1.5, l + .2, .12, .5, T.bois, {b: .02}); for (let i = 0; i <= 7; i++) A.boite(x - l / 2 + i * l / 7, h * .5, z + 1.7, .1, .45, .06, T.boisClair, {b: .01}); A.boite(x, h * .5 + .42, z + 1.7, l + .2, .08, .1, T.bois, {b: .01}); for (let i = 0; i < 7; i++) A.boule(x - l / 2 + .2 + i * l / 7, h * .5 + .54, z + 1.72, .14, ["#E2433C", "#F48FB1", "#F6C445"][i % 3], {n: 1});
      [-1, 1].forEach(s => { const X = x + s * l * .27; A.surface((u, v) => [X + (u - .5) * .55, h * .62 + v * .62, z + 1.37], 1, 1, "#FFE9B0", {mat: "lueur"}); [-1, 1].forEach(k => A.boite(X + k * .4, h * .6, z + 1.38, .24, .7, .06, T.vif, {b: .01})); }); A.boite(x, 0, z + 1.3, .7, 1.25, .08, T.bois, {b: .02}).boule(x + .22, .65, z + 1.37, .05, T.or, {n: 1}); A.boite(x + l * .3, h + .2, z - .5, .4, 1.3, .4, "#A9A3BE", {b: .02}).boite(x + l * .3, h + 1.48, z - .5, .5, .12, .5, blanc, {b: .03}); };
    chalet(10.6, 33.5, 3.6, 2.9, "#A8683C"); chalet(33.4, 33.5, 3.6, 2.9, "#8C5640");
    // the station on the near bank: a shelter with its clock, a bench, milk churns, a cow, a stall of bretzels
    A.dans({x: 11.2, z: 44.6}, () => { [[-1.5, -.7], [1.5, -.7], [-1.5, .9], [1.5, .9]].forEach(([x, z]) => A.boite(x, 0, z, .18, 2.1, .18, T.vif, {b: .02})); A.boite(0, 0, -.75, 3, 1.7, .1, T.boisClair, {b: .02}); [-1, 1].forEach(s => A.surface((u, v) => { const t = s > 0 ? v : 1 - v; return [(u - .5) * 3.7 * s, 2.75 - t * .7, .1 + s * t * 1.15]; }, 8, 2, (u) => Math.round(u * 8) % 2 ? T.rouge : blanc, {dos: T.bois})); A.boite(0, .5, -.3, 2.2, .1, .55, T.bois, {b: .02}); [-.9, .9].forEach(x => A.boite(x, 0, -.3, .12, .5, .5, T.bois, {b: .01})); });
    [[13.6, 45.6, 0], [14.2, 45.3, 1]].forEach(([x, z]) => A.tour(x, 0, z, [[.24, 0], [.25, .5], [.13, .68], [.17, .8], [.16, .86]], 14, ["#C9D6EA", "#DDE6F3", "#B4C2DA", "#B4C2DA"]));
    vache(A, 38, 45, -2.4); vache(A, 5.9, 46.6, -.5, "#B5713F");
    A.dans({x: 16, z: 44}, () => { A.boite(0, 0, 0, 2, .85, .8, T.boisClair, {b: .03}).boite(0, .85, 0, 2.2, .08, 1, T.bois, {b: .02}); [-1, 1].forEach(s => A.boite(s * 1, .9, -.35, .1, 1.35, .1, T.bois, {b: .01})); A.surface((u, v) => [(u - .5) * 2.5, 2.35 - v * -.25 - .3, .65 - v * 1.15], 8, 1, (u) => Math.round(u * 8) % 2 ? "#5C8FD6" : blanc, {dos: true}); [-.65, 0, .65].forEach(x => A.dans({x, y: 1.12, z: .08, r: [-.5, 0, 0], e: .62}, () => A.tube([[-.1, -.3, .02], [.2, 0, .05], [.36, .22, 0], [.2, .4, 0], [.02, .2, 0], [-.02, .2, .06], [-.2, .4, 0], [-.36, .22, 0], [-.2, 0, 0], [.1, -.3, .06]], .075, "#A9602C", {n: 6, seg: 30}))); });
    // lamps, a signpost of the mountain
    [[18.5, 33.5], [25.5, 33.5], [18.5, 43.5], [18.5, 47.5], [35.5, 47.5]].forEach(([x, z]) => { A.cyl(x, 0, z, .18, .24, T.bois).cyl(x, .2, z, .07, 2.4, T.bois).boite(x, 2.55, z, .38, .42, .38, "#FFE39A", {b: 0, mat: "lueur"}).tour(x, 2.96, z, [[.36, 0], [.05, .28]], 4, T.vif).tour(x, 1.9, z, [[.1, 0], [.3, .1], [.3, .16]], 10, T.bois); for (let k = 0; k < 5; k++) A.boule(x + Math.cos(k * 1.26) * .2, 2.12, z + Math.sin(k * 1.26) * .2, .12, k % 2 ? "#E2433C" : "#F48FB1", {n: 1}); });
    [[8, 20.5], [23.5, 36]].forEach(([a, b]) => { for (let x = a; x <= b + .01; x += .5) A.boite(x, 0, 49.6, .16, .7, .1, T.boisClair, {b: .02}); [.2, .48].forEach(y => A.boite((a + b) / 2, y, 49.55, b - a, .09, .07, T.bois, {b: 0})); });
    for (let i = 0; i < 46; i++) { const x = i % 2 ? 37 + H() * 9 : 7 - H() * 9, z = 26 + H() * 24; if (z > 36 && z < 43) continue; A.fleurette([x, .05, z], [0, 1, .3], .16, ["#FFFFFF", "#FFD54A", "#7FA8F0"][i % 3]); }
  }));
  const [l1, l2, bois] = await Promise.all(["train_loco1", "train_loco2", "train_bois"].map(charger));
  const train = (z, s, loco, c, de) => { const g = new THREE.Group(); g.position.z = z; poser(g);
    // the engine and its two wagons of logs, melted into one mesh: one drawing for the tablet
    const l = []; let mat = null; [[loco, 4.5], [bois, -4.6], [bois, -9.3]].forEach(([o, x]) => { const place = new THREE.Matrix4().compose(new THREE.Vector3(s * x, Y, 0), new THREE.Quaternion().setFromEuler(new THREE.Euler(0, s * PI / 2, 0)), new THREE.Vector3(1.62, 1.62, 1.62)); o.scene.updateMatrixWorld(true);
      o.scene.traverse(m => { if (!m.isMesh) return; mat = mat || m.material; const q = new THREE.BufferGeometry(); ["position", "normal", "uv"].forEach(a => q.setAttribute(a, m.geometry.attributes[a].clone())); q.setIndex(m.geometry.index.clone()); q.applyMatrix4(m.matrixWorld).applyMatrix4(place); l.push(q); }); });
    const corps = new THREE.Mesh(mergeGeometries(l), mat); corps.castShadow = corps.receiveShadow = true; g.add(corps);
    // the flat wagon one walks on
    g.add(piece(A => { for (let i = 0; i < 9; i++) A.boite(-2.08 + i * .52, -.1, 0, .49, .1, 2.44, T.planche[i % 3], {b: .02}); [-1.24, 1.24].forEach(d => A.boite(0, -.4, d * .93, 4.7, .3, .14, c, {b: .03})); A.boite(0, -.42, 0, 4.6, .3, 1.9, melange(c, "#2B2733", .35), {b: 0}); [-1.4, 1.4].forEach(x => [-.72, .72].forEach(d => A.cyl(x, Y + .42, d - .06, .42, .14, "#3B4470", {n: 18, r: [PI / 2, 0, 0], dessous: true}))); A.boite(s * 2.5, Y + .55, 0, .6, .12, .2, "#3B4470", {b: .02}).boite(-s * 2.5, Y + .55, 0, .6, .12, .2, "#3B4470", {b: .02}); }));
    const bouffees = [0, 1, 2].map(() => { const b = piece(A => A.boule(0, 0, 0, .3, blanc, {n: 1}), {jette: false}); g.add(b); return b; }); let k = 0;
    B.suivre(o => { const but = Math.max(0, Math.min(1, part("train") * 2 - de)); k = o.va(k, but, 1.3); g.position.x = 22 - s * (1 - k) * 13.5; bouffees.forEach((b, i) => { const v = ((o.calme ? .4 : o.t * .5) + i / 3) % 1; b.position.set(s * (5.7 - v * 1.6), Y + 2.9 + v * 1.5, 0); b.scale.setScalar(.4 + v * .9); b.visible = v < .92; }); });
  };
  train(40.75, 1, l1, T.rouge, 0); train(38.25, -1, l2, "#4F86D6", 1);
  plein(B, G, "train", 4, .4, 5, 22, -.25, 39.5);
}
function vache(A, x, z, r, tache = "#4A3A44"){
  A.dans({x, z, r: [0, r, 0]}, () => { A.boule(0, .85, 0, [.78, .46, .44], blanc, {n: 2}); [[.25, 1.05, .32, .24], [-.35, .95, .36, .2], [-.1, 1.22, -.1, .26]].forEach(([a, b, c, e]) => A.boule(a, b, c, [e, e * .8, e * .5], tache, {n: 1})); [[-.45, -.22], [-.45, .22], [.45, -.22], [.45, .22]].forEach(([a, b]) => A.cyl(a, 0, b, .1, .6, blanc, {n: 8}).cyl(a, 0, b, .11, .13, "#5A4650", {n: 8}));
    A.boule(.92, 1.2, 0, [.3, .28, .25], blanc, {n: 2}).boule(1.12, 1.1, 0, [.18, .17, .21], "#F5B6BE", {n: 1}); [-1, 1].forEach(s => A.boule(.98, 1.32, s * .17, .045, "#2B2733", {n: 1}).boule(.78, 1.38, s * .32, [.07, .08, .16], tache, {n: 1}).tour(.82, 1.42, s * .14, [[.05, 0], [0, .17]], 6, "#F0DDB0").boule(1.29, 1.13, s * .08, .025, "#A85A68", {n: 0}));
    A.anneau(.68, 1.06, 0, .25, .045, "#D8463C", {r: [0, PI / 2, .3], n: 5}).tour(.8, .6, 0, [[.13, 0], [.12, .04], [.09, .19], [.03, .23]], 8, "#F0B93A").tube([[-.74, 1, 0], [-.95, .85, 0], [-.92, .5, 0]], .03, blanc).boule(-.92, .45, 0, .08, tache, {n: 1}); });
}
