/* Académia en 3D : le Dojo des Nombres. Un hall, un bassin et son pont, une salle haute à deux leviers, la salle du trésor. */
import {THREE, melange, etoile, rond, PI, piece, modele, mur, portique, planches, natte, lanterne, cerisier, bambou, rampe, coffre, levier, marches, plein, porteChef, prix, eau} from "./batiment_outils.js";
export const THEME = {mur: "#FFF3DC", bois: "#7A4A33", boisClair: "#A56B45", vif: "#E0503C", planche: ["#DDA76E", "#D49B60", "#E3B07A"], natte: "#CBD08C", bord: "#4F7A4A", pierre: "#B9B2C6", papier: "#FFF1CC"};
export const CHOSES = {
  boulier(A, T){
    A.boite(0, 0, 0, 1.8, .14, .7, T.bois); [-.82, .82].forEach(x => A.boite(x, .1, 0, .14, 1.85, .16, T.boisClair, {b: .03})); A.boite(0, 1.86, 0, 1.9, .16, .2, T.boisClair, {b: .03});
    ["#EF4F3C", "#F6C445", "#4A82F0", "#4CB46A", "#9A6BE0"].forEach((c, i) => { const y = .42 + i * .31; A.tige([-.8, y, 0], [.8, y, 0], .025, "#8E8AA8"); const g = 6 - i; for (let k = 0; k < 6; k++) A.boule((k < g ? -.68 : -.28) + k * .185, y, 0, [.085, .135, .135], c, {n: 1, haut: melange(c, "#ffffff", .3)}); });
  },
  balance(A, T){
    A.cyl(0, 0, 0, .55, .14, T.bois, {n: 16}).cyl(0, .14, 0, .09, 1.5, "#E2AE3A", {n: 10}).boule(0, 1.72, 0, .13, "#F6C445");
    A.dans({y: 1.6, r: [0, 0, .16]}, () => A.boite(0, 0, 0, 1.8, .09, .1, "#E2AE3A", {b: .03}));
    [[-.86, 1.46, 3], [.86, 1.74, 1]].forEach(([x, y, n]) => { [[-.3, 0], [.15, .26], [.15, -.26]].forEach(([a, b]) => A.tige([x, y, 0], [x + a, y - .62, b], .014, "#8E8AA8", {n: 4})); A.tour(x, y - .72, 0, [[.05, 0], [.3, .03], [.38, .12], [.34, .12], [.26, .06], [0, .05]], 16, "#F6C445"); for (let k = 0; k < n; k++) A.boule(x + (n > 1 ? Math.cos(k * 2.1) * .13 : 0), y - .55, n > 1 ? Math.sin(k * 2.1) * .13 : 0, .11, n > 1 ? "#4A82F0" : "#EF4F3C", {n: 1}); });
  },
  gateau(A, T){
    A.cyl(0, 0, 0, .8, .5, T.boisClair, {n: 20}).cyl(0, .5, 0, .78, .06, "#FFFFFF", {n: 20});
    // six parts, one of them drawn aside
    for (let k = 0; k < 6; k++) { const a = k * PI / 3, d = k === 0 ? .2 : 0, x = Math.sin(a + PI / 6) * d, z = Math.cos(a + PI / 6) * d;
      A.tour(x, .56, z, [[0, 0], [.6, 0], [.6, .2]], 6, "#E9B872", {a0: a + .02, arc: PI / 3 - .04}).tour(x, .76, z, [[.62, 0], [.62, .1]], 6, "#F48FB1", {a0: a + .02, arc: PI / 3 - .04}).tour(x, .86, z, [[.62, 0], [.6, .2], [0, .22]], 6, ["#E9B872", "#FFF3E2"], {a0: a + .02, arc: PI / 3 - .04});
      [a + .02, a + PI / 3 - .02].forEach((b, i) => A.surface((u, v) => { const r = (i ? u : 1 - u) * .6; return [x + Math.sin(b) * r, .56 + v * .5, z + Math.cos(b) * r]; }, 1, 3, (u, v) => v > .3 && v < .7 ? "#F48FB1" : "#E9B872", {dos: "#E9B872"}));
      A.boule(x + Math.sin(a + PI / 6) * .42, 1.14, z + Math.cos(a + PI / 6) * .42, .08, "#E2433C", {n: 1}); }
    A.cyl(0, 1.08, 0, .035, .3, "#7EC4EC", {n: 6}).boule(0, 1.44, 0, [.05, .09, .05], "#FFD95E", {n: 1, mat: "lueur"});
  },
  des(A){
    const de = (x, y, z, t, c, r, vus) => A.dans({x, y, z, r: [0, r, 0]}, () => { A.boite(0, 0, 0, t, t, t, c, {b: t * .1});
      const P = {1: [[0, 0]], 2: [[-1, -1], [1, 1]], 3: [[-1, -1], [0, 0], [1, 1]], 4: [[-1, -1], [1, 1], [-1, 1], [1, -1]], 5: [[-1, -1], [1, 1], [-1, 1], [1, -1], [0, 0]], 6: [[-1, -1], [-1, 0], [-1, 1], [1, -1], [1, 0], [1, 1]]}, q = t * .26, e = t / 2 + .004;
      const pt = (p, s) => A.boule(...p, s, "#FFFFFF", {n: 1}); const b = t * .085, f = .012;
      P[vus[0]].forEach(([u, v]) => pt([u * q, t / 2 + v * q, e], [b, b, f])); P[vus[1]].forEach(([u, v]) => pt([u * q, t + .004, v * q], [b, f, b])); P[vus[2]].forEach(([u, v]) => pt([e, t / 2 + v * q, u * q], [f, b, b])); P[7 - vus[2]].forEach(([u, v]) => pt([-e, t / 2 + v * q, u * q], [f, b, b])); });
    de(-.5, 0, 0, .95, "#E2433C", .35, [3, 6, 2]); de(.55, 0, .1, .8, "#3F7FE0", -.3, [5, 4, 1]);
  }
};

export async function construire(B){
  const {G, poser, sensible, part, T, bas, cotes} = B, X0 = 14, X1 = 30, H2 = 2, H4 = 4;
  /* what never moves */
  poser(piece(A => {
    planches(A, T, X0, X1, 24, 31, 0, .5); natte(A, T, 19, 25, 26, 30, .015);
    planches(A, T, 14, 20, 21, 24, H2, 2.5); planches(A, T, 24, 30, 21, 24, H2, 2.5); planches(A, T, X0, X1, 19, 21, H2, 4.4); planches(A, T, X0, X1, 12, 15, H2, 4.4);
    planches(A, T, 14, 20, 9, 12, H4, 2.2); planches(A, T, 24, 30, 9, 12, H4, 2.2); planches(A, T, X0, X1, 5, 9, H4, 2.2); planches(A, T, X0, X1, 0, 5, H4, 2.2);
    natte(A, T, 16, 28, 6.2, 8.8, H4 + .015); natte(A, T, 17, 27, 2.9, 4.7, H4 + .015);
    // the first stairs, wide and solid
    for (let i = 0; i < 6; i++) A.boite(22, 0, 24 - (i + .5) * .5, 4, (i + 1) * H2 / 6, .5, i % 2 ? T.boisClair : melange(T.boisClair, "#ffffff", .12), {b: .025});
    A.boite(22, .005, 26.5, 1.6, .03, 5, T.vif, {b: .01});
    // the fronts of the high floors
    for (const [a, b] of [[14, 20], [24, 30]]) { A.boite((a + b) / 2, H2, 12.02, b - a, H4 - H2 - .1, .1, melange(T.mur, T.bois, .12), {b: 0}); for (let i = 0; i <= 3; i++) A.boite(a + (b - a) * i / 3, H2, 12.06, .2, H4 - H2, .14, T.bois, {b: .02}); A.boite((a + b) / 2, H4 - .16, 12.08, b - a, .16, .2, T.vif, {b: .02}); }
    A.boite(22, 0, 19.02, 16, H2 - .06, .06, T.pierre, {b: 0});
    // rails: along the balconies, the banks, the high room
    [[19.7, 21.1, 19.7, 23.7, H2], [24.3, 21.1, 24.3, 23.7, H2], [14.1, 18.95, 20.8, 18.95, H2], [23.2, 18.95, 29.9, 18.95, H2], [14.1, 15.05, 20.8, 15.05, H2], [23.2, 15.05, 29.9, 15.05, H2], [14.1, 11.8, 19.7, 11.8, H4], [24.3, 11.8, 29.9, 11.8, H4], [19.7, 9.1, 19.7, 11.8, H4], [24.3, 9.1, 24.3, 11.8, H4]].forEach(r => rampe(A, T, ...r));
    // the pool: its stone sides, its bed, water lilies and stones
    A.boite(22, -2.2, 17, 16, .2, 4, "#2E6F94", {b: 0}); [15.02, 18.98].forEach((z, i) => { for (let k = 0; k < 8; k++) for (let j = 0; j < 3; j++) A.boite(15 + k * 2 + (j % 2 ? .3 : -.2), -.9 + j * .92, z + (i ? -.05 : .05), 1.9, .86, .16, melange(T.pierre, "#6A6488", ((k * 3 + j * 5) % 4) * .09), {b: .05}); });
    [[15.6, 17.8, .42], [17.4, 16.2, .34], [18.9, 17.9, .3], [25.3, 16, .4], [27, 17.6, .36], [28.8, 16.4, .44]].forEach(([x, z, r], i) => { A.tour(x, -.62, z, [[0, 0], [r, .02], [r * 1.04, .06], [0, .05]], 14, i % 2 ? "#57B25A" : "#6CC366", {a0: i, arc: 5.7}); if (i % 2) [0, 1, 2, 3, 4].forEach(k => A.boule(x + Math.sin(k * 1.26) * .09, -.5, z + Math.cos(k * 1.26) * .09, [.07, .1, .07], "#FFB7CF", {n: 1, haut: "#FFFFFF"})); });
    [[16.6, 15.7], [24.6, 18.2], [28.2, 18.3]].forEach(([x, z], i) => A.boule(x, -.7, z, [.5, .34, .4], "#8E8AA8", {n: 1, haut: "#C9C3D8"}));
    lanterne(A, 14.6, H2, 20.4); lanterne(A, 29.4, H2, 20.4); lanterne(A, 14.6, H2, 12.6); lanterne(A, 29.4, H2, 12.6); lanterne(A, 14.6, H4, 6.6); lanterne(A, 29.4, H4, 6.6);
    bambou(A, 18.5, H2, 12.6); bambou(A, 25.5, H2, 12.6); cerisier(A, 18.5, H4, 6.6, .95); cerisier(A, 25.5, H4, 6.6, .95); bambou(A, 14.6, H4, 1.6); bambou(A, 29.4, H4, 1.6); bambou(A, 14.6, 0, 30.4);
    // the low front wall, the doormat between its two parts
    [[13.6, 21], [23, 30.4]].forEach(([a, b]) => { A.boite((a + b) / 2, -.1, 31.35, b - a, .72, .4, T.mur, {b: .02}).boite((a + b) / 2, .6, 31.35, b - a + .1, .16, .56, T.vif, {b: .04}); });
    A.boite(22, -.3, 31.5, 2, .3, 1, T.pierre, {b: .03}).boite(22, .005, 31.45, 1.7, .05, .8, "#B98850", {b: .02}); A.forme([[-.25, .1], [.25, .1], [0, -.2]], "#FFF1CC", {ep: .02, x: 22, y: .06, z: 31.45, r: [-PI / 2, 0, 0]});
    // the back of the treasure room: a great round window on the evening sun
    A.dans({x: 13.6, y: H4, z: .8}, () => mur(A, T, 16.8, 4.2, {nu: true}));
    A.forme(rond(1.45, 40, 22, H4 + 2.25), "#FFE9B8", {ep: 0, z: 1.05, mat: "lueur"}).forme(rond(.75, 32, 22, H4 + 2.1), "#FF8A5C", {ep: 0, z: 1.06, mat: "lueur"}).anneau(22, H4 + 2.25, 1.06, 1.48, .1, T.vif, {n: 8, seg: 40});
    [-.72, 0, .72].forEach(d => { const L = Math.sqrt(1.45 ** 2 - d * d) * 2; A.boite(22 + d, H4 + 2.25 - L / 2, 1.08, .06, L, .05, T.bois, {b: 0}).boite(22, H4 + 2.22 + d, 1.08, L, .06, .05, T.bois, {b: 0}); });
    // the rail of the belts
    A.boite(17.9, H4 + 2.9, 1.12, 4.7, .12, .14, T.bois, {b: .03});
  }));

  // the side walls, one by one, so that each can step aside
  cotes.push(...[[14, PI / 2, -1], [30, -PI / 2, 1]].map(([x, r, s]) => ({s, x, g: poser(piece(A => {
    for (const [z0, z1, y, h] of [[24, 31.5, 0, 3.3], [12, 24, H2, 3.3], [.6, 12, H4, 3.3]]) A.dans({x: x + s * .18, y, z: s < 0 ? z1 : z0, r: [0, r, 0]}, () => mur(A, T, z1 - z0, h));
    A.boite(x + s * .18, -2.4, 18, .36, 4.4, 12, T.pierre, {b: 0}).boite(x + s * .18, 0, 6.3, .36, H4, 11.4, T.pierre, {b: 0});
  }))})));

  /* the inner walls, lowered when the hero walks behind them */
  const muret = (z, y, fn) => { const g = new THREE.Group(); g.position.set(0, y, z); g.add(piece(A => { A.dans({x: 13.8}, () => mur(A, T, 16.4, 3, {trou: [7.2, 9.2], linteau: 2.55})); portique(A, T, 22, 2, 2.6); if (fn) fn(A); })); G.add(g); bas.push({g, z, e: 1}); return g; };
  const m1 = muret(24.5, 0), m2 = muret(5.5, H4);
  // the great door: two leaves
  const battants = [-1, 1].map(s => { const g = new THREE.Group(); g.position.set(22 + s, 0, 0); g.add(piece(A => { A.boite(-s * .5, .02, 0, .998, 2.5, .13, T.boisClair, {b: .03}); [.3, 1.2, 2.1].forEach(y => A.boite(-s * .5, y, 0, .96, .12, .18, T.bois, {b: .02})); A.boule(-s * .82, 1.3, .12, .09, "#F6C445"); A.forme(etoile(.2, 5, .45, -s * .5, 1.75), "#F6C445", {z: .07, ep: .03}); })); m1.add(g); sensible(g, 21, 24); return {g, s}; });
  B.suivre(o => battants.forEach(b => { b.g.rotation.y = o.va(b.g.rotation.y, part("porte") ? -b.s * 1.75 : 0, 3); }));
  porteChef(B, m1, 27, .2);
  // the gate: bars that go up
  const grille = piece(A => { for (let i = 0; i < 7; i++) A.cyl(21.14 + i * .287, .05, 0, .055, 2.5, "#6A6488", {n: 8}); [.5, 1.3, 2.1].forEach(y => A.boite(22, y, 0, 1.96, .1, .13, "#8E8AA8", {b: .02})); }); m2.add(grille); sensible(grille, 21, 5);
  B.suivre(o => { grille.position.y = o.va(grille.position.y, part("grille") * 2.45, 2); grille.visible = grille.position.y < 2.3; });
  plein(B, m1, "porte", 2, 2.5, .3, 22, 1.25, 0); plein(B, m2, "grille", 2, 2.5, .3, 22, 1.25, 0);

  /* the bridge: its ropes wait, its planks fall into place */
  const cordes = poser(piece(A => { [-1, 1].forEach(s => { [15, 19].forEach(z => A.cyl(22 + s * 1.08, H2, z, .1, 1.05, T.vif, {n: 8}).boule(22 + s * 1.08, H2 + 1.1, z, .13, "#F6C445")); A.tube([[22 + s * 1.08, H2 + .92, 15], [22 + s * 1.08, H2 + .62, 17], [22 + s * 1.08, H2 + .92, 19]], .035, "#E9D9B0", {seg: 12}); A.tube([[22 + s * .96, H2 - .1, 15], [22 + s * .96, H2 - .16, 17], [22 + s * .96, H2 - .1, 19]], .04, "#E9D9B0", {seg: 12}); }); })); void cordes;
  const uneP = piece(A => A.boite(0, -.12, 0, 2, .12, .42, T.boisClair, {b: .03, haut: melange(T.boisClair, "#ffffff", .15)}));
  const lattes = Array.from({length: 8}, (_, i) => { const g = uneP.clone(); g.position.set(22, H2, 18.75 - i * .5); G.add(g); return {g, k: 0}; });
  B.suivre(o => lattes.forEach((l, i) => { l.k = o.va(l.k, i < Math.round(part("pont") * lattes.length) ? 1 : 0, 2.6 + (i % 4) * .8); l.g.visible = l.k > .02; l.g.position.y = H2 + (1 - l.k) * 2.4; l.g.rotation.x = (1 - l.k) * 1.6; }));
  plein(B, G, "pont", 2, .3, 4, 22, H2 - .15, 17);
  marches(B, "escalier", 22, 12, 3, H2, H4, 4, (A, h, p, l, i) => A.boite(0, 0, 0, l, h, p, i % 2 ? T.boisClair : melange(T.boisClair, "#ffffff", .12), {b: .025}).boite(0, h - .02, 0, 1.6, .04, p, T.vif, {b: .01}));
  const trappe = poser(piece(A => A.boite(22, H2 - .06, 10.5, 4, .07, 3, "#6A6488", {b: 0}).boite(22, H2, 9.03, 4, H4 - H2 - .06, .06, melange(T.mur, T.bois, .2), {b: 0}))); sensible(trappe, 21, 10);
  eau(B, 22, 17, 16, 4, -.6);
  const carpes = [["#F08A3C", 0], ["#FFFFFF", 2.1], ["#E2433C", 4.2]].map(([c, a]) => { const g = piece(A => { A.boule(0, 0, 0, [.13, .09, .34], c, {n: 1}); A.boule(0, .03, -.38, [.03, .09, .16], melange(c, "#ffffff", .3), {n: 1}); A.boule(0, .06, .1, [.08, .05, .12], "#FFFFFF", {n: 1}); }, {jette: false}); G.add(g); return {g, a}; });
  B.suivre(({t, calme}) => carpes.forEach((c, i) => { if (calme) return c.g.position.set(17 + i * 5, -.72, 17); const a = c.a + t * (.25 + i * .06), rx = 6.6 - i * 1.1, rz = 1.2 - i * .2; c.g.position.set(22 + Math.cos(a) * rx, -.72, 17 + Math.sin(a) * rz); c.g.rotation.y = Math.atan2(-Math.sin(a) * rx, Math.cos(a) * rz); }));

  /* chests, levers, the gong, the belts */
  levier(B, "levier_g", 15.5, 9.5, H4, "#4A82F0"); levier(B, "levier_d", 28.5, 9.5, H4, "#F08A3C");
  const gong = new THREE.Group(); gong.position.set(27, H4 + 1.62, 2.4); gong.add(piece(A => A.cyl(0, 0, 0, .72, .1, "#D79A2E", {n: 28, dessous: true, r: [PI / 2, 0, 0]}).anneau(0, 0, .05, .66, .07, "#F6C445", {seg: 30}).boule(0, 0, .09, [.2, .2, .1], "#F6C445", {n: "s"}))); G.add(gong); sensible(gong, 26, 2);
  sensible(poser(piece(A => { [-1, 1].forEach(s => A.boite(27 + s * 1.02, H4, 2.4, .18, 2.7, .3, T.vif, {b: .03}).boite(27 + s * 1.02, H4, 2.4, .32, .16, .8, T.bois, {b: .03})); A.boite(27, H4 + 2.7, 2.4, 2.7, .2, .36, T.vif, {b: .04}); [-.4, .4].forEach(s => A.tige([27 + s, H4 + 2.7, 2.4], [27 + s, H4 + 2.18, 2.4], .02, "#E9D9B0", {n: 4})); })), 26, 2);
  B.suivre(o => { if (!o.calme) gong.rotation.x = Math.sin(o.t * 1.3) * .035; });
  prix(B, (i, c) => piece(A => { const x = 19.85 - i * .65, t = c === "#F7F3EA" ? "#E3DBC8" : melange(c, "#000000", .22); A.boite(x, H4 + 2.86, 1.22, .3, .2, .26, c, {b: .03}); [[-.08, 1.5, .03], [.08, 1.2, -.03]].forEach(([d, l, r]) => A.dans({x: x + d, y: H4 + 2.9 - l, z: 1.26, r: [0, 0, r]}, () => A.boite(0, 0, 0, .15, l, .05, d < 0 ? c : t, {b: .01}))); }));
  const reste = await Promise.all([coffre(B, "coffre_g", "chest", 15.5, 22.5, H2, .75, .5), coffre(B, "coffre_d", "chest", 28.5, 22.5, H2, .75, -.5), coffre(B, "tresor", "chest-gold", 22, 2.3, H4, 1.15),
    modele("bookcase-double", 24.7, 0, 25.25, .62), modele("barrel-large", 29.4, 0, 25.5, .52), modele("barrel-small", 29.4, 0, 30.4, .6), modele("crates-stacked", 28.9, H2, 21.6, .5, -.3), modele("keg", 14.7, H2, 21.6, .5, PI / 2),
    modele("coin-stack-medium", 20.6, H4, 2, 1.3), modele("coin-stack-medium", 23.5, H4, 2.2, 1.6, 1), modele("candle-triple", 19.6, H4, 1.5, 1.1), modele("candle-triple", 24.5, H4, 1.5, 1.1), modele("stool", 17.2, 0, 26.2, .6), modele("box-small", 24.4, H4, 10.6, .4, .4)]);
  reste.forEach(o => o && G.add(o));
}
