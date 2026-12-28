/* Académia en 3D : la Maison d'Albion. Dehors, au bord de la mer : le quai, le bateau que la barre rapproche de l'île, la plage,
   les marches du rocher et le phare. Quand le grand coffre est ouvert, le phare s'allume et son rayon balaie le large. */
import {THREE, melange, etoile, PI, piece, modele, rampe, coffre, levier, marches, plein, porteChef, prix, eau, hasard3D} from "./batiment_outils.js";
import {bac} from "./batiment_bac.js";
export const THEME = {ciel: "#A9DCF7", mur: "#F7FAFF", bois: "#6E4A35", boisClair: "#B0794C", vif: "#2F5FB3", planche: ["#D9A873", "#CD9A64", "#E2B580"], pierre: "#AEB4C8", sable: "#F2DBA6", herbe: "#74C465", roche: "#9A94AE"};

export const CHOSES = {
  // a cat, sitting, its tail around its feet
  chat(A){
    const g = "#8E93AC", c = "#C6CADB", b = "#FFFFFF";
    A.cyl(0, 0, 0, .8, .16, "#3E68C0", {n: 20}).cyl(0, .15, 0, .68, .1, "#F2E4C6", {n: 20});
    A.boule(0, .68, -.05, [.42, .5, .44], g, {n: 2, haut: c}).boule(0, .6, .22, [.26, .36, .22], b, {n: 2}).boule(0, 1.32, .08, [.42, .36, .36], g, {n: 2, haut: c}).boule(0, 1.22, .36, [.2, .14, .12], b, {n: 2});
    [-1, 1].forEach(s => { A.tour(s * .25, 1.52, .06, [[.16, 0], [.09, .18], [0, .32]], 8, g).tour(s * .25, 1.54, .1, [[.09, 0], [.05, .14], [0, .22]], 8, "#F3B1BE"); A.boule(s * .15, 1.36, .4, [.065, .085, .04], "#2B2733", {n: 1}).boule(s * .13, 1.39, .435, .022, "#FFFFFF", {n: 1}); A.boule(s * .19, .3, .38, [.13, .1, .18], b, {n: 1}); [-.05, .03].forEach(d => A.tige([s * .16, 1.22 + d, .42], [s * .48, 1.24 + d * 2.4, .36], .008, "#FFFFFF", {n: 3})); });
    A.boule(0, 1.26, .48, [.05, .035, .03], "#F08CA0", {n: 1}); A.tube([[.3, .34, -.3], [.62, .32, 0], [.5, .32, .42], [.12, .32, .58]], .085, g, {n: 7, seg: 14});
  },
  livre(A, T){
    A.cyl(0, 0, 0, .42, .12, T.bois, {n: 14}).cyl(0, .1, 0, .1, .82, T.boisClair, {n: 8});
    A.dans({y: .95, z: .05, r: [.62, 0, 0]}, () => { A.boite(0, 0, 0, 1.36, .07, .95, T.bois); [-1, 1].forEach(s => { A.surface((u, v) => [s * (.02 + (s > 0 ? u : 1 - u) * .6), .09 + Math.sin((s > 0 ? u : 1 - u) * PI) * .09, .4 - v * .8], 8, 1, (u, v) => "#FFFBEF"); for (let i = 0; i < 4; i++) A.boite(s * .32, .155, -.26 + i * .16, .4 - (i % 2) * .1, .012, .025, "#8E93AC", {b: 0}); }); A.boite(0, .07, 0, 1.28, .03, .86, "#C24C43", {b: 0}); });
  },
  poisson(A, T){
    A.boite(0, 0, 0, 1.5, .5, .95, T.boisClair, {b: .04}).boite(0, .44, 0, 1.36, .08, .82, "#DDF2FB", {b: 0}); [-.5, 0, .5].forEach(x => A.boite(x, 0, .49, .1, .5, .04, T.bois, {b: 0}));
    const h = hasard3D(4); for (let i = 0; i < 12; i++) A.boite((h() - .5) * 1.2, .48, (h() - .5) * .7, .16, .12, .15, "#F3FBFF", {r: [h(), h() * 3, 0], b: .02});
    [[-.1, .72, .1, "#F08A3C", .15], [.2, .68, -.22, "#4A9FE0", -.2]].forEach(([x, y, z, c, r]) => A.dans({x, y, z, r: [0, r, .12]}, () => { A.boule(0, 0, 0, [.52, .24, .15], c, {n: 2, haut: melange(c, "#ffffff", .45)}); A.forme([[-.44, 0], [-.8, .24], [-.7, 0], [-.8, -.24]], c, {ep: .05, z: -.025}); A.forme([[-.15, .2], [.15, .2], [-.05, .38]], melange(c, "#000000", .12), {ep: .04, z: -.02}); A.boule(.34, .05, .11, .05, "#FFFFFF", {n: 1}).boule(.355, .05, .15, .025, "#2B2733", {n: 1}); }));
  },
  lait(A, T){
    A.cyl(0, .82, 0, .85, .08, T.boisClair, {n: 22}); [0, 1, 2].forEach(i => { const a = i * 2.1 + .5; A.tige([Math.sin(a) * .5, .84, Math.cos(a) * .5], [Math.sin(a) * .7, 0, Math.cos(a) * .7], .05, T.bois); });
    A.tour(-.2, .92, .12, [[.05, 0], [.36, .02], [.4, .05]], 18, "#FFFFFF").tour(-.2, .95, .12, [[.12, 0], [.24, .1], [.28, .3], [.25, .3], [.22, .22], [0, .22]], 18, ["#FFFFFF", "#7FB4F0", "#FFFFFF", "#FFFFFF", "#C98A55"]).anneau(.1, 1.1, .12, .09, .025, "#FFFFFF");
    A.tour(.4, .92, -.12, [[.17, 0], [.2, .2], [.12, .38], [.16, .5], [.12, .5], [.1, .4]], 14, "#7FB4F0").anneau(.6, 1.18, -.12, .11, .028, "#7FB4F0").cyl(.4, 1.36, -.12, .13, .02, "#FFFFFF", {n: 12});
  }
};

export async function construire(B){
  const {G, T, poser, sensible, part} = B, H1 = 1.2, H3 = 3.2;
  // the open sea, its bed, and what floats far away
  eau(B, 22, 26, 120, 112, -.85, "#46B4DC", {houle: 2.4, opacite: .88}); poser(piece(A => A.boite(22, -3, 26, 140, .3, 130, "#2C7FB0", {b: 0}), {jette: false}));
  const planchesDe = (A, x0, x1, z0, z1, y, c = T.planche) => { const H = hasard3D(Math.round(x0 * 5 + z0)); A.boite((x0 + x1) / 2, y - .26, (z0 + z1) / 2, x1 - x0, .2, z1 - z0, T.bois, {b: 0}); let n = 0; for (let z = z0; z < z1 - .01; z += .5, n++) { let x = x0, k = 0; while (x < x1 - .01) { const f = Math.min(x1, x + (k++ ? 2.6 : 1 + (n % 3) * .8)); A.boite((x + f) / 2, y - .07, z + .25, f - x - .025, .07, .475, c[Math.floor(H() * 3)], {b: 0}); x = f; } } };

  port(B); bac(B);      // the little ferry beside the turning bridge
  /* the quay */
  poser(piece(A => {
    A.boite(22, -2.6, 27.9, 17.4, 2.5, 7.9, T.pierre, {b: 0}); const H = hasard3D(9);
    for (let z = 0; z < 8; z++) for (let x = 0; x < 11; x++) { const l = 1.6, X = 13.4 + (x + .5) * l + (z % 2 ? .4 : -.4), a = Math.max(13.3, X - l / 2), b = Math.min(30.7, X + l / 2); if (b > a) A.boite((a + b) / 2, -.12, 24.5 + z * .98, b - a - .05, .12, .93, melange(T.pierre, H() > .5 ? "#ffffff" : "#8088A4", H() * .3), {b: .02}); }
    for (let i = 0; i < 9; i++) for (let j = 0; j < 2; j++) A.boite(14.3 + i * 1.93 + (j ? -.4 : 0), -1.3 + j * .62, 23.93, 1.86, .57, .14, melange(T.pierre, "#6A7290", ((i + j) % 3) * .14), {b: .04});
    // bollards and their rope, a lamp, the ways in
    [14.6, 17, 19.6, 24].forEach((x, i) => { A.cyl(x, 0, 24.35, .2, .5, "#3B4470", {n: 10}).cyl(x, .48, 24.35, .27, .14, "#4C5894", {n: 10}); if (i < 2) A.tube([[x, .4, 24.35], [x + 1.2, .16, 24.35], [x + (i ? 2.6 : 2.4), .4, 24.35]], .04, "#E9D9B0", {seg: 10}); });
    A.cyl(14.5, 0, 25.5, .16, .22, "#3B4470").cyl(14.5, .2, 25.5, .06, 2.4, "#3B4470").boite(14.5, 2.6, 25.5, .34, .4, .34, "#FFE39A", {b: 0, mat: "lueur"}).tour(14.5, 3, 25.5, [[.3, 0], [.06, .22]], 6, "#3B4470");
    [[13.6, 20.6], [23.4, 30.4]].forEach(([a, b]) => { A.boite((a + b) / 2, -.1, 31.4, b - a, .66, .4, T.pierre, {b: .04}).boite((a + b) / 2, .54, 31.4, b - a + .1, .14, .54, "#FFFFFF", {b: .04}); });
    A.boite(22, -.3, 49.5, 2.4, .3, 1, T.pierre, {b: .03}).boite(22, .005, 49.45, 1.7, .05, .8, T.vif, {b: .02}).forme([[-.25, .1], [.25, .1], [0, -.2]], "#FFFFFF", {ep: .02, x: 22, y: .06, z: 49.45, r: [-PI / 2, 0, 0]});
    // lobster pots, a life buoy
    [[29.4, 0, 30.4, .1], [29.45, .56, 30.4, .5]].forEach(([x, y, z, r]) => A.dans({x, y, z, r: [0, r, 0]}, () => { A.boite(0, 0, 0, .86, .08, .62, T.bois).boite(0, .46, 0, .86, .06, .62, T.bois); for (let i = 0; i < 5; i++) [-.29, .29].forEach(d => A.boite(-.38 + i * .19, .06, d, .05, .42, .05, T.boisClair, {b: 0})); }));
    for (let i = 0; i < 8; i++) A.geo(new THREE.TorusGeometry(.3, .1, 7, 5, PI / 4), i % 2 ? "#FFFFFF" : "#E2433C", {x: 14.5, y: .42, z: 30.3, r: [0, PI / 5, i * PI / 4]});
  }));
  // the captain's house, on the quay; it steps down when the hero is on the ship
  const maison = new THREE.Group(); maison.position.z = 24.2; maison.add(piece(A => {
    A.boite(27, 0, -.35, 5.2, 2.75, 1.1, "#F7FAFF", {b: .03, haut: "#FFFFFF"}); for (let i = 0; i < 9; i++) A.boite(27, .12 + i * .29, .2, 5.22, .03, .04, "#D3DDF0", {b: 0}); [-2.6, 2.6].forEach(s => A.boite(27 + s, 0, .15, .18, 2.8, .2, T.vif, {b: .02}));
    [25.1, 28.9].forEach(x => { A.surface((u, v) => [x + (u - .5) * .75, 1 + v * .85, .24], 1, 1, (u, v) => v > .5 ? "#FFF6D6" : "#FFE3A0", {mat: "lueur"}); A.boite(x, .92, .26, .92, .09, .1, T.vif).boite(x, 1.84, .26, .92, .09, .1, T.vif).boite(x, 1, .26, .05, .85, .06, T.vif, {b: 0}).boite(x, 1.4, .26, .8, .05, .06, T.vif, {b: 0}); });
    A.surface((u, v) => [24.1 + u * 5.8, 2.6 + v * 1.25, .55 - v * .9], 12, 5, (u, v) => (Math.round(u * 12) + Math.round(v * 5)) % 2 ? "#3E74C8" : "#2F5FB3", {dos: "#25488C"}); A.surface((u, v) => [29.9 - u * 5.8, 2.6 + v * 1.25, -1.25 + v * .9], 12, 5, "#2F5FB3", {dos: "#25488C"});
    A.boite(27, 3.8, -.35, 5.9, .14, .2, "#25488C").boite(28.6, 3.3, -.35, .5, 1.1, .5, "#C2604A").boite(28.6, 4.36, -.35, .62, .12, .62, "#E7ECF6");
  })); poser(maison); B.bas.push({g: maison, z: 24.2, e: 1}); porteChef(B, maison, 27, .22);

  /* the gangway: it stands up against the ship, then comes down onto the quay */
  const pass = new THREE.Group(); pass.position.set(22, H1, 21.95); pass.add(piece(A => { const l = Math.hypot(2.1, H1), a = Math.atan2(H1, 2.1); A.dans({r: [a, 0, 0]}, () => { for (let i = 0; i < 6; i++) A.boite(0, -.08, (i + .5) * l / 6, 2, .09, l / 6 - .03, T.planche[i % 3], {b: .02}); for (let i = 1; i < 5; i++) A.boite(0, .01, i * l / 5, 1.7, .05, .08, T.bois, {b: 0}); [-1, 1].forEach(s => { [.12, l - .12].forEach(z => A.boite(s * .98, -.05, z, .1, .8, .1, T.vif, {b: .02})); A.tige([s * .98, .68, .12], [s * .98, .68, l - .12], .035, "#E9D9B0"); }); }); })); poser(pass);
  B.suivre(o => { pass.rotation.x = o.va(pass.rotation.x, part("passerelle") ? 0 : -1.75, 3); }); plein(B, G, "passerelle", 2, 2.2, .5, 22, 1.7, 22.1);

  /* the ship */
  poser(piece(A => {
    const X0 = 14.6, X1 = 29, zm = 19, coque = (u, y) => { const x = X0 + u * (X1 + 2.6 - X0), t = Math.max(0, (x - 25.5) / 6.1), D = 3.05 * Math.pow(1 - Math.min(1, t) ** 2.1, .62) * (1 - (1 - y) * .16); return [x - (1 - y) * .5 * t, D]; };
    [1, -1].forEach(s => { A.surface((u, v) => { const [x, d] = coque(s > 0 ? u : 1 - u, v); return [x, -1.5 + v * 3.3 + Math.max(0, x - 26) ** 2 * .02, zm + s * d]; }, 34, 28, (u, v) => v > .86 ? "#F7FAFF" : v > .7 ? "#F6C445" : v > .4 ? "#2F5FB3" : "#C24C43", {dos: "#8A5A3C"}); });
    A.surface((u, v) => [X0, -1.5 + v * 3.3, zm - 3.05 * (1 - (1 - v) * .16) + u * 6.1 * (1 - (1 - v) * .16)], 6, 28, (u, v) => v > .86 ? "#F7FAFF" : v > .7 ? "#F6C445" : v > .4 ? "#2F5FB3" : "#C24C43", {dos: "#8A5A3C"});
    planchesDe(A, 14.7, 27.4, 16.05, 21.95, H1); planchesDe(A, 27.4, 29.2, 16.8, 21.2, H1); planchesDe(A, 29.2, 30.6, 17.8, 20.2, H1);
    // bulwarks, open where one comes and goes
    [[14.7, 21], [23, 27]].forEach(([a, b]) => [16.12, 21.88].forEach(z => rampe(A, {...T, vif: "#F7FAFF"}, a, z, b, z, H1)));
    // masts, yards, furled sails, shrouds, a crow's nest, flags
    [[18.5, 5.4], [26.5, 4.8]].forEach(([x, h], i) => { A.cyl(x, H1, 17.5, .2, h, T.boisClair, {n: 10, r2: .13}).cyl(x, H1, 17.5, .32, .25, T.bois, {n: 10}); A.tige([x - 1.7, H1 + h - .9, 17.5], [x + 1.7, H1 + h - .9, 17.5], .07, T.bois); for (let k = 0; k < 7; k++) A.boule(x - 1.35 + k * .45, H1 + h - .98, 17.6, [.27, .19 + (k % 2) * .03, .2], "#FFF7E3", {n: 1, haut: "#FFFFFF"}); [-1, 1].forEach(s => A.tige([x, H1 + h - .4, 17.5], [x + s * 1.9, H1 + .7, 16.15], .02, "#E9D9B0", {n: 4})); A.forme([[0, 0], [.9, .22], [0, .46]], i ? "#F6C445" : "#E2433C", {ep: .03, x: x + .1, y: H1 + h - .15, z: 17.5}); });
    A.cyl(18.5, H1 + 3.5, 17.5, .46, .42, T.bois, {n: 12, r2: .55}); A.tige([29, H1 + .5, 19], [33.4, H1 + 1.7, 19], .13, T.boisClair, {r2: .05});
    // the figurehead's star, a hatch, coiled ropes, the wheel's stand
    A.forme(etoile(.35, 5, .45, 31.2, H1 + 1.15), "#F6C445", {ep: .1, z: 19.16}); [[19.7, 20.9], [25.2, 20.9]].forEach(([x, z]) => [0, 1, 2].forEach(k => A.anneau(x, H1 + .07 + k * .1, z, .27 - k * .03, .06, "#E9D9B0", {r: [PI / 2, 0, 0], n: 5, seg: 14})));
    A.boite(24.5, H1, 18.45, .5, .95, .34, T.bois, {b: .04}).boite(24.5, H1, 18.45, .8, .12, .6, T.boisClair, {b: .03});
  }));
  const roue = new THREE.Group(); roue.position.set(24.5, H1 + 1.2, 18.72); roue.add(piece(A => { A.anneau(0, 0, 0, .52, .07, T.boisClair, {n: 7, seg: 22}).boule(0, 0, .03, [.15, .15, .1], "#F6C445", {n: 1}); for (let i = 0; i < 8; i++) { const a = i * PI / 4; A.tige([0, 0, 0], [Math.cos(a) * .78, Math.sin(a) * .78, 0], .038, T.bois); } })); poser(roue); sensible(roue, 24, 18); let tour = 0;
  B.suivre(o => { tour = o.va(tour, part("barre") * PI * 3, 1.4); roue.rotation.z = -tour; });

  /* the island: it comes nearer with the wheel */
  const I = new THREE.Group(); G.add(I); let k = 0; const ileDe = g => { I.add(g); return g; };
  B.suivre(o => { k = o.va(k, part("barre"), 1.5); I.position.set(0, 0, -(1 - k) * 9); });
  const J = {...B, G: I, poser: ileDe};
  ileDe(piece(A => {
    // the beach, the rock, the grass on top
    A.surface((u, v) => { const x = 11.5 + u * 21; v = 1 - v; const b = v * v; return [x, H1 - b * 2.9, 13.7 + v * 2.2 * (1 + .2 * Math.sin(x * 1.3)) - (Math.abs(x - 22) < 1.6 ? .1 : 0)]; }, 40, 6, (u, v) => v < .45 ? "#D9BB84" : v < .7 ? "#E8CE98" : T.sable, {dos: T.sable}); A.boite(22, H1 - 2.6, 11.4, 21, 2.6, 4.8, T.sable, {b: 0});
    const H = hasard3D(21);
    for (const [a, b] of [[11.6, 20], [24, 32.4]]) for (let x = a; x < b - .2; x += 1.05) for (let j = 0; j < 2; j++) A.boule(Math.min(b - .45, x + .5), H1 + .4 + j * .86, 8.75 - j * .12 + H() * .15, [.72, .66, .5], melange(T.roche, "#C9C3D8", H() * .6), {n: 1, haut: "#D9D4E6"});
    A.boite(22, H1 - 1, 4.4, 21, H3 - H1 + .92, 8.8, T.roche, {b: 0}); A.boite(22, H3 - .09, 4.45, 21, .09, 9, T.herbe, {b: 0, haut: "#8FD67A"}); A.boite(22, H3 - .02, 6.6, 2.4, .03, 4.6, "#EBD5A2", {b: .01}).boite(22, H3 - .02, 3.4, 9, .03, 1.5, "#EBD5A2", {b: .01});
    A.boite(22, H1, 9.04, 4, H3 - H1 - .02, .1, melange(T.roche, "#6A6488", .4), {b: 0}); [19.7, 24.3].forEach(x => [9.4, 10.4, 11.4].forEach((z, i) => A.boule(x, H1 + (2 - i) * .55 + .1, z, [.5, .75 - i * .08, .62], T.roche, {n: 1, haut: "#D0CADF"})));
    // palms, rocks, shells, a starfish, grass
    [[14.5, 13.4, 1], [29.5, 13.4, -1]].forEach(([x, z, s]) => { const p = [[x, H1, z], [x + s * .1, H1 + 1.2, z], [x + s * .35, H1 + 2.4, z - .1]]; A.tube(p, .15, "#A9784E", {n: 7, seg: 8}); for (let i = 0; i < 7; i++) { const a = i * .9; A.surface((u, v) => { const r = v * 1.5, y = H1 + 2.45 + Math.sin(v * 2.4) * .42 - v * v * .75, L = (u - .5) * .5 * Math.sin(Math.min(1, v * 1.1 + .1) * PI); return [x + s * .35 + Math.cos(a) * r - Math.sin(a) * L, y - Math.abs(u - .5) * .2, z - .1 + Math.sin(a) * r + Math.cos(a) * L]; }, 2, 6, (u, v) => v > .6 ? "#7FCB63" : "#4FA94C", {dos: "#4FA94C"}); } [0, 2, 4].forEach(i => A.boule(x + s * .35 + Math.cos(i) * .16, H1 + 2.32, z - .1 + Math.sin(i) * .16, .13, "#7B4B3A", {n: 1})); });
    [[14.5, 9.6], [29.5, 9.6], [18.5, 9.5], [25.5, 9.5]].forEach(([x, z], i) => A.boule(x, H1 + .2, z, [.55, .5, .45], "#8E8AA8", {n: 1, haut: "#C9C3D8"}).boule(x + .3, H1 + .1, z + .35, [.28, .24, .24], "#A9A3BE", {n: 1, haut: "#D9D4E6"}));
    [[17.4, 13.3, "#F2795B"], [26.4, 12.4, "#F7B24A"]].forEach(([x, z, c]) => A.forme(etoile(.24, 5, .4), c, {ep: .07, r: [-PI / 2, 0, .4], x, y: H1 + .02, z})); [[16, 12.6], [27.6, 13.4], [19.4, 13]].forEach(([x, z]) => A.boule(x, H1 + .03, z, [.14, .08, .11], "#FFE3E8", {n: 1}));
    for (let i = 0; i < 26; i++) { const x = 14.3 + H() * 15.4, z = .6 + H() * 7.6; if (Math.abs(x - 22) < 1.5 || z > 2.3 && z < 4.4) continue; A.fleurette([x, H3 + .1, z], [0, 1, .3], .13, ["#FFFFFF", "#FFD54A", "#F48FB1"][i % 3]); }
    // the white fence
    for (const [a, b] of [[13.8, 20.9], [23.1, 30.2]]) { const n = Math.round((b - a) / .42); for (let i = 0; i <= n; i++) { const x = a + (b - a) * i / n; A.boite(x, H3, 5.5, .15, .78, .08, "#FFFFFF", {b: .02}).tour(x, H3 + .76, 5.5, [[.1, 0], [0, .14]], 4, "#FFFFFF"); } [.22, .54].forEach(y => A.boite((a + b) / 2, H3 + y, 5.44, b - a, .09, .06, "#E6ECF8", {b: 0})); }
    [20.95, 23.05].forEach(x => A.boite(x, H3, 5.5, .24, 1.15, .24, T.vif, {b: .03}).boule(x, H3 + 1.25, 5.5, .15, "#F6C445"));
    // the lighthouse
    const X = 18, Z = 2.5, r = [1.75, 1.62, 1.5, 1.38, 1.27, 1.17]; A.cyl(X, H3, Z, 2.05, .35, T.pierre, {n: 24}); for (let i = 0; i < 5; i++) A.tour(X, H3 + .35 + i * 1.02, Z, [[r[i], 0], [r[i + 1], 1.02]], 28, i % 2 ? "#E2433C" : "#FFFFFF");
    A.cyl(X, H3 + 5.45, Z, 1.6, .16, "#3B4470", {n: 24}).anneau(X, H3 + 6.05, Z, 1.5, .045, "#3B4470", {r: [PI / 2, 0, 0], seg: 28}); for (let i = 0; i < 14; i++) { const a = i / 14 * 2 * PI; A.tige([X + Math.cos(a) * 1.5, H3 + 5.6, Z + Math.sin(a) * 1.5], [X + Math.cos(a) * 1.5, H3 + 6.05, Z + Math.sin(a) * 1.5], .03, "#3B4470", {n: 4}); }
    A.cyl(X, H3 + 5.6, Z, .95, .2, "#FFFFFF", {n: 18}); for (let i = 0; i < 6; i++) { const a = i / 6 * 2 * PI; A.tige([X + Math.cos(a) * .85, H3 + 5.75, Z + Math.sin(a) * .85], [X + Math.cos(a) * .85, H3 + 7, Z + Math.sin(a) * .85], .045, "#3B4470"); } A.tour(X, H3 + 6.95, Z, [[1.05, 0], [1.1, .1], [.6, .6], [0, .85]], 20, "#E2433C").boule(X, H3 + 7.9, Z, .13, "#F6C445");
    A.dans({x: X, y: H3 + .35, z: Z + 1.66}, () => { A.forme([[-.5, 0], [-.5, 1.1], [-.3, 1.45], [0, 1.58], [.3, 1.45], [.5, 1.1], [.5, 0]], T.vif, {ep: .12, b: .02}).boule(.3, .7, .16, .06, "#F6C445"); }); [[1.6, 2.35], [3.6, 2.12]].forEach(([y, d]) => A.forme([[-.2, 0], [.2, 0], [.2, .45], [0, .62], [-.2, .45]], "#7EC4EC", {ep: .06, x: X, y: H3 + y + .5, z: Z + d - .82}));
  }));
  // its two shutters, its lamp, and the beam that sweeps the open sea, behind the island (never over the screen)
  const lampe = piece(A => A.boule(18, H3 + 6.35, 2.5, .5, "#FFE680", {n: 2, mat: "lueur"}), {jette: false}); ileDe(lampe);
  const volets = [-1, 1].map(s => { const g = new THREE.Group(); g.position.set(18, H3 + 5.8, 2.5); g.add(piece(A => A.surface((u, v) => { const a = s > 0 ? u * PI / 2 : u * PI / 2 - PI / 2; return [Math.sin(a) * .93, v * 1.15, Math.cos(a) * .93]; }, 6, 1, "#2F5FB3", {dos: "#25488C"}))); ileDe(g); return {g, s}; });
  B.suivre(o => volets.forEach(v => { v.g.rotation.y = o.va(v.g.rotation.y, part(v.s < 0 ? "levier_g" : "levier_d") ? v.s * 1.7 : 0, 3); }));
  const rayon = new THREE.Group(); rayon.position.set(18, H3 + 6.35, 2.5); [PI].forEach(r => { const g = new THREE.ConeGeometry(2.4, 15, 20, 1, true); g.rotateX(-PI / 2); g.translate(0, 0, 7.5); const m = new THREE.Mesh(g, new THREE.MeshBasicMaterial({color: "#FFF2A8", transparent: true, opacity: .24, depthWrite: false, side: THREE.DoubleSide, blending: THREE.AdditiveBlending})); m.name = "clair"; m.rotation.y = r; rayon.add(m); }); ileDe(rayon);
  B.suivre(o => { rayon.visible = part("tresor") >= 1; rayon.rotation.y = o.calme ? .5 : Math.sin(o.t * .5) * .95; });
  // the way ashore, the steps in the rock, the gate
  const ponton = poser(piece(A => { for (let i = 0; i < 4; i++) A.boite(22, H1 - .11, 15.75 - i * .5, 2, .1, .46, T.planche[i % 3], {b: .02}); [-1, 1].forEach(s => A.boite(22 + s * .85, H1 - .24, 15, .14, .14, 2, T.bois)); }));
  B.suivre(() => { ponton.visible = k > .97; }); plein(B, I, "ponton", 2.4, .3, 2, 22, H1 - .15, 15);
  marches(J, "escalier", 22, 12, 3, H1, H3, 3.6, (A, h, p, l, i) => A.boite(0, 0, 0, l, h, p, melange(T.roche, "#ffffff", .25 + (i % 2) * .12), {b: .05}));
  const trappe = piece(A => A.boite(22, H1 + .01, 10.5, 3.6, .03, 3, "#CDB07A", {b: .01})); ileDe(trappe); sensible(trappe, 21, 11);
  const barr = new THREE.Group(); barr.position.set(21.05, H3, 5.5); barr.add(piece(A => { for (let i = 0; i < 5; i++) A.boite(.2 + i * .37, .08, 0, .15, .8, .08, "#FFFFFF", {b: .02}); [.24, .58].forEach(y => A.boite(.95, y, .05, 1.85, .1, .06, T.vif, {b: .02})); })); ileDe(barr); sensible(barr, 21, 5);
  B.suivre(o => { barr.rotation.y = o.va(barr.rotation.y, part("grille") >= 1 ? 1.7 : 0, 3); }); plein(B, I, "grille", 2, 1.1, .3, 22, H3 + .55, 5.5);

  /* levers, the bell, the flags, chests */
  levier(J, "levier_g", 15.5, 6.5, H3, "#4A82F0"); levier(J, "levier_d", 28.5, 6.5, H3, "#F08A3C");
  sensible(ileDe(piece(A => { [-1, 1].forEach(s => A.boite(27 + s * .75, H3, 2.4, .2, 2.2, .24, T.bois, {b: .03}).boite(27 + s * .75, H3, 2.4, .34, .14, .7, T.boisClair, {b: .03})); A.boite(27, H3 + 2.15, 2.4, 2, .2, .34, T.vif, {b: .04}); })), 26, 2);
  const cloche = new THREE.Group(); cloche.position.set(27, H3 + 2.12, 2.4); cloche.add(piece(A => A.cyl(0, -.2, 0, .04, .2, "#8E8AA8").tour(0, -1.05, 0, [[.52, 0], [.5, .1], [.36, .34], [.3, .66], [.16, .84], [0, .88]], 18, ["#E2AE3A", "#F6C445", "#F6C445", "#FFDD7A", "#FFDD7A"]).boule(0, -1.08, 0, .12, "#8A5A3C"))); ileDe(cloche); sensible(cloche, 26, 2);
  B.suivre(o => { if (!o.calme) cloche.rotation.z = Math.sin(o.t * 1.6) * .07; });
  ileDe(piece(A => { A.cyl(24.2, H3, 1.2, .09, 4.2, "#FFFFFF", {n: 8}).boule(24.2, H3 + 4.28, 1.2, .14, "#F6C445").cyl(29.4, H3, 1.2, .09, 4.2, "#FFFFFF", {n: 8}).boule(29.4, H3 + 4.28, 1.2, .14, "#F6C445"); A.tube([[24.2, H3 + 4.1, 1.2], [26.8, H3 + 3.75, 1.2], [29.4, H3 + 4.1, 1.2]], .025, "#E9D9B0", {seg: 12}); }));
  prix(J, (i, c) => piece(A => { const x = 24.6 + i * .68, y = H3 + 4.05 - Math.sin((x - 24.2) / 5.2 * PI) * .34; A.forme([[0, 0], [.56, 0], [.56, -.62], [.28, -.46], [0, -.62]], c, {ep: .04, x, y, z: 1.2}); }));
  const reste = await Promise.all([coffre(B, "coffre_g", "chest", 16.5, 19.5, H1, .72, .5), coffre(B, "coffre_d", "chest", 27.5, 19.5, H1, .72, -.5), coffre(J, "tresor", "chest-gold", 22, 2.3, H3, 1.15),
    modele("barrel-large", 16.5, H1, 17.4, .5), modele("barrel-small", 27.4, H1, 17.4, .55), modele("barrel-large", 14.8, H1, 17.2, .5)]); reste.forEach(o => o && G.add(o));
  const or = await Promise.all([modele("coin-stack-medium", 20.7, H3, 2.2, 1.3), modele("coin-stack-medium", 23.4, H3, 2.3, 1.5, 1)]); or.forEach(o => I.add(o));

  /* gulls in the sky, a fish that jumps */
  const mouettes = [0, 1, 2].map(i => { const g = new THREE.Group(), ailes = [-1, 1].map(s => { const a = new THREE.Group(); a.add(piece(A => A.surface((u, v) => [s * (s > 0 ? u : 1 - u) * .62, 0, (v - .5) * .24 * (1 - (s > 0 ? u : 1 - u) * .7)], 3, 1, (u) => (s > 0 ? u : 1 - u) > .7 ? "#5B6078" : "#FFFFFF", {dos: true}), {jette: false})); g.add(a); return a; }); g.add(piece(A => A.boule(0, 0, 0, [.1, .1, .28], "#FFFFFF", {n: 1}).boule(0, .03, .27, .085, "#FFFFFF", {n: 1}).tour(0, .02, .35, [[.03, 0], [0, .01]], 5, "#F6A23C"), {jette: false})); G.add(g); return {g, ailes, i}; });
  B.suivre(o => mouettes.forEach(m => { const a = (o.calme ? 1 : o.t * .22) + m.i * 2.1, r = 6 + m.i * 1.7; m.g.position.set(22 + Math.cos(a) * r, 6.4 + m.i * .5, 12 + Math.sin(a) * r * .8); m.g.rotation.y = -a; m.ailes.forEach((w, k) => { w.rotation.z = (k ? 1 : -1) * (o.calme ? .2 : Math.sin(o.t * 5 + m.i) * .4); }); }));
}

/* the port before the quay: warehouses, a crane at work, a red bus and a red telephone box, and the bridge that turns over the dock */
function port(B){
  const {G, poser, part, T} = B, H = hasard3D(33), rouge = "#D8342C";
  poser(piece(A => {
    // the two banks, paved, their edges of cut stone
    const pave = (x0, x1, z0, z1) => { A.boite((x0 + x1) / 2, -2.8, (z0 + z1) / 2, x1 - x0, 2.68, z1 - z0, melange(T.pierre, "#6A7290", .25), {b: 0}); let n = 0; for (let z = z0; z < z1 - .05; z += 1.06, n++) for (let x = x0 - (n % 2) * .9; x < x1; x += 1.8) { const a = Math.max(x0, x), b = Math.min(x1, x + 1.8); if (b - a > .1) A.boite((a + b) / 2, -.12, z + .53, b - a - .05, .12, 1.01, melange(T.pierre, H() > .5 ? "#ffffff" : "#8088A4", H() * .3), {b: .02}); } };
    pave(4, 40, 31.7, 37); pave(4, 40, 42, 50.2);
    [37, 42].forEach((z, i) => { for (let x = 4.6; x < 40; x += 1.2) A.boite(x, -.06, z + (i ? .12 : -.12), 1.14, .16, .34, melange("#D9DEEA", "#9AA3BC", H() * .5), {b: .04}); });
    // bollards and lamps
    [[13, 36.4], [17, 36.4], [13, 42.6], [17, 42.6]].forEach(([x, z]) => A.cyl(x, 0, z, .2, .5, "#3B4470", {n: 10}).cyl(x, .48, z, .27, .14, "#4C5894", {n: 10}));
    [[18.5, 33.5], [25.5, 33.5], [18.5, 43.5], [18.5, 47.5], [36.5, 47.5]].forEach(([x, z]) => { A.cyl(x, 0, z, .18, .24, "#3B4470").cyl(x, .2, z, .07, 2.6, "#3B4470").boite(x, 2.8, z, .36, .42, .36, "#FFE39A", {b: 0, mat: "lueur"}).tour(x, 3.22, z, [[.32, 0], [.06, .24]], 6, "#3B4470").tige([x - .4, 2.3, z], [x + .4, 2.3, z], .03, "#3B4470"); });
    // houses of the port, tall and coloured, side by side
    const maison = (x, z, l, h, c, toit) => { A.boite(x, 0, z, l, h, 2.4, c, {b: .04}); A.surface((u, v) => [x + (u - .5) * (l + .2), h - .05 + v * 1.1, z + 1.32 - v * 1.32], 8, 4, (u, v) => (Math.round(u * 8) + Math.round(v * 4)) % 2 ? toit : melange(toit, "#000000", .12), {dos: T.bois}); A.surface((u, v) => [x + (.5 - u) * (l + .2), h - .05 + v * 1.1, z - 1.32 + v * 1.32], 4, 2, toit, {dos: T.bois});
      [-1, 1].forEach(s => A.forme([[-1.2, 0], [1.2, 0], [0, 1]], c, {ep: .1, x: x + s * (l / 2 - .06), y: h - .05, z, r: [0, PI / 2, 0]}));
      const n = Math.max(1, Math.round(l / 1.3)); for (let f = 0; f < Math.floor(h / 1.5); f++) for (let i = 0; i < n; i++) { const X = x + (i + .5 - n / 2) * l / n, Y = .5 + f * 1.45; if (!f && i === n - 1) { A.boite(X, 0, z + 1.2, .74, 1.45, .08, melange(toit, "#ffffff", .1), {b: .03}).boule(X + .24, .72, z + 1.27, .05, "#F6C445", {n: 1}); continue; }
        A.boite(X, Y - .06, z + 1.2, .8, .98, .07, "#FFFFFF", {b: .02}).surface((u, v) => [X + (u - .5) * .64, Y + v * .8, z + 1.25], 1, 1, (u, v) => v > .5 ? "#FFF6D6" : "#FFE3A0", {mat: "lueur"}).boite(X, Y, z + 1.26, .05, .8, .03, "#FFFFFF", {b: 0}).boite(X, Y + .38, z + 1.26, .66, .05, .03, "#FFFFFF", {b: 0}); if (f === 1) { A.boite(X, Y - .24, z + 1.34, .8, .16, .24, T.boisClair, {b: .02}); [0, 1, 2].forEach(k => A.boule(X - .25 + k * .25, Y - .02, z + 1.36, .11, ["#F48FB1", "#FFD54A", "#FFFFFF"][k], {n: 1})); } }
      A.boite(x - l * .28, h + .3, z - .5, .42, 1.15, .42, "#C2604A", {b: .02}); };
    [[6.6, 3, 4.4, "#8FC1E8", "#3E5C9A"], [9.7, 2.8, 5.2, "#F7C7A0", "#B4513F"], [12.6, 2.6, 4.2, "#F9E3A2", "#4C8A6A"], [31.4, 2.7, 4.4, "#F4A9A0", "#3E5C9A"], [34.4, 2.9, 5.4, "#BFE0B0", "#8A4B7A"], [37.4, 2.8, 4.2, "#D8C4EE", "#3E5C9A"]].forEach(([x, l, h, c, t]) => maison(x, 33.4, l, h, c, t));
    // the red bus with its two decks, on the near bank
    A.dans({x: 11.5, y: 0, z: 45}, () => { A.boite(0, .32, 0, 4.4, 2.75, 1.5, rouge, {b: .16, haut: "#F0564C"}).boite(0, 1.68, 0, 4.44, .14, 1.54, "#FFF3DC", {b: .02}); [.95, 2].forEach((y, k) => { for (let i = 0; i < 5; i++) { if (!k && i === 4) continue; A.surface((u, v) => [-1.8 + i * .82 + u * .66, y + v * .56, .77], 1, 1, (u, v) => v > .5 ? "#E8F7FF" : "#9FD4F2"); } }); A.boite(1.75, .42, .74, .62, 1.18, .06, "#A9241E", {b: .02}); [-1.4, 1.35].forEach(x => { A.cyl(x, .36, .56, .38, .26, "#2B2733", {n: 18, r: [PI / 2, 0, 0], dessous: true}).cyl(x, .36, .72, .18, .13, "#D9DEEA", {n: 12, r: [PI / 2, 0, 0], dessous: true}); }); A.boule(2.2, .75, .5, .11, "#FFF2A8", {n: 1}); });
    // the telephone box and the letter box
    A.dans({x: 15.5, z: 46.5}, () => { A.boite(0, 0, 0, .95, 2.3, .95, rouge, {b: .04}).boite(0, 2.3, 0, 1.05, .16, 1.05, rouge, {b: .05}).boule(0, 2.44, 0, [.44, .16, .44], "#F0564C", {n: 2}).boite(0, 2.02, .48, .74, .18, .03, "#FFFFFF", {b: 0}); for (let i = 0; i < 3; i++) for (let j = 0; j < 4; j++) A.boite(-.25 + i * .25, .42 + j * .39, .48, .2, .32, .02, j > 1 ? "#E8F7FF" : "#BFE4F7", {b: 0}); });
    // crates and barrels waiting at the foot of the crane, its cabin and its mast
    [[15.3, 0, 43.6, "#E0A65C"], [16.3, 0, 43.7, "#7FB4F0"], [15.8, .8, 43.6, "#F2795B"]].forEach(([x, y, z, c]) => A.boite(x, y, z, .84, .8, .84, c, {b: .04}).boite(x, y + .32, z, .88, .1, .88, melange(c, "#000000", .2), {b: .01}));
    A.boite(15.6, 0, 44.6, 1.6, .4, 1, "#3B4470", {b: .05});
    // a rowing boat asleep in the dock
    A.dans({x: 12.5, y: -.62, z: 39.6, r: [0, .2, 0]}, () => { [1, -1].forEach(s => A.surface((u, v) => { const x = (s > 0 ? u : 1 - u) * 2 - 1; return [x * 1.7, v * .55 + x * x * .16, s * .62 * (1 - x * x) ** .6 * (.55 + v * .45)]; }, 16, 6, (u, v) => v > .7 ? "#FFFFFF" : "#2F9C8E", {dos: T.boisClair})); [-.6, .4].forEach(x => A.boite(x, .32, 0, .3, .07, 1.05, T.boisClair, {b: .01})); A.surface((u, v) => [(u - .5) * 2.9, .1, (v - .5) * .9], 1, 1, T.bois, {dos: T.bois}); });
    // the round pier the bridge turns on
    A.cyl(22, -2.6, 39.5, .95, 2.36, "#8E95AE", {n: 20}).cyl(22, -.26, 39.5, 1.05, .1, "#C9CEDD", {n: 20});
  }));
  // the crane swings a crate from the ship to the quay
  const grue = new THREE.Group(); grue.position.set(15.6, .4, 44.6); G.add(grue);
  grue.add(piece(A => { A.boite(0, 0, 0, 1.1, .95, .9, "#F6C445", {b: .06}).surface((u, v) => [-.3 + u * .6, .35 + v * .42, .46], 1, 1, "#BFE4F7"); [[-.22, -.22], [.22, -.22], [-.22, .22], [.22, .22]].forEach(([a, b]) => A.tige([a, .9, b], [a * .5, 4.6, b * .5], .05, "#E0A21E")); for (let i = 0; i < 6; i++) A.tige([i % 2 ? -.2 : .2, 1.1 + i * .6, .2], [i % 2 ? .18 : -.18, 1.7 + i * .55, .18], .03, "#E0A21E"); A.tige([0, 4.5, 0], [0, 5.3, -3.6], .09, "#F6C445").tige([0, 4.5, 0], [0, 4.2, 1.3], .09, "#F6C445").boite(0, 3.7, 1.3, .6, .6, .5, "#3B4470", {b: .04}); }));
  const charge = new THREE.Group(); charge.position.set(0, 5.25, -3.5); grue.add(charge); charge.add(piece(A => A.tige([0, 0, 0], [0, -2.2, 0], .022, "#3B4470").tige([0, -2.2, 0], [-.38, -2.6, 0], .018, "#3B4470").tige([0, -2.2, 0], [.38, -2.6, 0], .018, "#3B4470").boite(0, -3.35, 0, .84, .78, .84, "#4CB46A", {b: .04}).boite(0, -3.02, 0, .88, .1, .88, "#338A4C", {b: .01})));
  B.suivre(o => { const a = o.calme ? .5 : Math.sin(o.t * .28); grue.rotation.y = -.5 + a * .75; charge.rotation.x = o.calme ? 0 : Math.cos(o.t * 1.5) * .05; charge.rotation.z = o.calme ? 0 : Math.sin(o.t * 1.2) * .06; });
  // the turning bridge: across the dock it lets the boats by; each answer brings it round
  const pont = new THREE.Group(); pont.position.set(22, 0, 39.5); G.add(pont);
  pont.add(piece(A => { for (let i = 0; i < 11; i++) A.boite(0, -.11, -2.28 + i * .456, 2.1, .1, .43, T.planche[i % 3], {b: .02}); [-1, 1].forEach(s => { A.boite(s * 1.05, -.26, 0, .16, .3, 5.05, T.vif, {b: .03}); [-2.4, -1.2, 0, 1.2, 2.4].forEach(z => A.boite(s * 1.05, 0, z, .12, .78, .12, "#FFFFFF", {b: .02})); [.4, .74].forEach(y => A.boite(s * 1.05, y, 0, .07, .07, 4.9, "#FFFFFF", {b: .02})); A.boule(s * 1.05, .86, 0, .12, "#F6C445", {n: 1}); }); }));
  B.suivre(o => { pont.rotation.y = o.va(pont.rotation.y, (1 - part("tournant")) * PI / 2, 1.8); });
  plein(B, G, "tournant", 5, .5, 5, 22, -.2, 39.5);
}
