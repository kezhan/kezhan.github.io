/* Académia en 3D : les grands bâtiments (la carte et les règles : js/jeu/grand_batiment.js ; le moteur : monde3d.js).
   Quatre salles en volume, l'une plus haute et plus loin que l'autre : sols, murs des quatre côtés, escaliers, bassin.
   creerBatiment(scene) rend {objet, sols (ce qui se marche, pour le doigt), touchables, choses3D, haut(x, z), maj(dt, heros, camera)}.
   Ce qui bouge suit la partie (partPassage) : la porte s'ouvre, les planches tombent en place, les marches montent, la grille se lève.
   Un mur qui passerait devant le héros s'abaisse ; un mur de côté disparaît quand la vue tourne derrière lui.
   Coffres, tonneaux, caisses, livres : KayKit Dungeon, de Kay Lousberg, CC0 (assets/3d/salle_*.glb). Le reste est fait ici. */
import {THREE, charger, calme3D} from "./commun3d.js";
import {Atelier, melange, etoile, rond, touffe, hasard3D, PI} from "./decor3d_outils.js";

const THEMES = {
  dojo: {mur: "#FFF3DC", bois: "#7A4A33", boisClair: "#A56B45", vif: "#E0503C", planche: ["#DDA76E", "#D49B60", "#E3B07A"], natte: "#CBD08C", bord: "#4F7A4A", pierre: "#B9B2C6", papier: "#FFF1CC"}
};
const V = (x, y, z) => new THREE.Vector3(x, y, z);
const lisser = (a, b, v, dt) => a + (b - a) * (1 - Math.exp(-v * dt));
// a piece of its own: what fn puts in a workshop, as a group ready to move
function piece(fn, o = {}){
  const A = new Atelier(); fn(A); const g = new THREE.Group();
  A.fin({ombre: o.ombre || 0}).forEach(p => { const m = new THREE.Mesh(p.geometrie, p.matiere); m.name = p.sorte; m.castShadow = p.sorte === "mat" && o.jette !== false; m.receiveShadow = p.sorte === "mat"; if (p.sorte === "clair") m.renderOrder = 2; g.add(m); });
  return g;
}
// a sculpted model, its one picture shared by all of them
let image = null;
async function modele(nom, x, y, z, e, r = 0){
  const o = (await charger("salle_" + nom)).scene.clone(true); o.position.set(x, y, z); o.rotation.y = r; o.scale.setScalar(e);
  o.traverse(m => { if (!m.isMesh) return; image = image || m.material; m.material = image; m.castShadow = m.receiveShadow = true; });
  return o;
}

/* ---------- the walls: seen from +z, the foot at 0, from x = 0 to l ---------- */
function mur(A, T, l, h, o = {}){
  const trous = o.trou ? [[0, o.trou[0]], [o.trou[1], l]] : [[0, l]], ep = .36;
  trous.forEach(([a, b]) => {
    const w = b - a, c = (a + b) / 2; if (w <= .05) return;
    A.boite(c, 0, 0, w, h, ep, T.mur, {b: 0, haut: melange(T.mur, "#ffffff", .35)});
    A.boite(c, 0, 0, w, .34, ep + .1, T.bois, {b: .02}).boite(c, h * .63, 0, w, .13, ep + .06, T.bois, {b: .01});
    const n = Math.max(1, Math.round(w / 2.6)), p = w / n;
    for (let i = 0; i <= n; i++) A.boite(a + i * p, 0, 0, .26, h, ep + .14, T.bois, {b: .03});
    for (let i = 0; i < n; i++) {      // a paper window between two posts, lit from behind
      const x = a + (i + .5) * p, L = Math.min(1.5, p - .7), y = .62, H = h * .63 - .8; if (o.nu || L < .5 || H < .5) continue;
      A.surface((u, v) => [x + (u - .5) * L, y + v * H, ep / 2 + .02], 1, 1, (u, v) => v > .5 ? "#FFF9E6" : T.papier, {mat: "lueur"});
      for (let k = 0; k <= 3; k++) A.boite(x + (k / 3 - .5) * L, y - .03, ep / 2 + .03, .05, H + .06, .05, T.boisClair, {b: 0});
      for (let k = 0; k <= 2; k++) A.boite(x, y + k / 2 * H - .025, ep / 2 + .03, L + .05, .05, .05, T.boisClair, {b: 0});
    }
  });
  if (o.trou && o.linteau !== false) { const [a, b] = o.trou, y = o.linteau || 2.5; A.boite((a + b) / 2, y, 0, b - a, h - y, ep, T.mur, {b: 0}); }
  A.boite(l / 2, h, 0, l + .2, .2, ep + .3, T.vif, {b: .04, haut: melange(T.vif, "#ffffff", .15)});
}
// a red gate around an opening
function portique(A, T, x, w, h){
  [-1, 1].forEach(s => { A.boite(x + s * (w / 2 + .14), 0, .05, .3, h, .62, T.vif, {b: .04}); A.boite(x + s * (w / 2 + .14), 0, .05, .42, .26, .74, "#4A4159", {b: .03}); });
  A.boite(x, h, .05, w + 1.3, .26, .66, T.vif, {b: .05, haut: melange(T.vif, "#ffffff", .2)}).boite(x, h - .42, .05, w + .5, .16, .4, T.vif, {b: .03});
}
function planches(A, T, x0, x1, z0, z1, y, ep){
  A.boite((x0 + x1) / 2, y - ep, (z0 + z1) / 2, x1 - x0, ep - .06, z1 - z0, melange(T.bois, T.planche[1], .35), {b: 0});
  const H = hasard3D(Math.round(x0 * 7 + z0 * 13)); let n = 0;
  for (let z = z0; z < z1 - .01; z += .5, n++) { let x = x0, c = 0; const pas = 2.7; while (x < x1 - .01) { const f = Math.min(x1, x + (c++ ? pas : pas * (.4 + (n % 3) * .3))); A.boite((x + f) / 2, y - .07, z + .25, f - x - .025, .07, .475, T.planche[Math.floor(H() * 3)], {b: 0}); x = f; } }
}
function natte(A, T, x0, x1, z0, z1, y){
  A.boite((x0 + x1) / 2, y, (z0 + z1) / 2, x1 - x0, .035, z1 - z0, T.bord, {b: .01});
  const n = Math.round((x1 - x0) / 2), p = (x1 - x0) / n;
  for (let i = 0; i < n; i++) for (let k = 0; k < 2; k++) { const d = (z1 - z0) / 2; A.boite(x0 + (i + .5) * p, y + .02, z0 + (k + .5) * d, p - .14, .03, d - .14, (i + k) % 2 ? T.natte : melange(T.natte, "#ffffff", .16), {b: .008}); }
}
function lanterne(A, x, y, z, e = 1){
  A.dans({x, y, z, e}, () => { const g = "#B4ADC6";
    A.boite(0, 0, 0, .62, .18, .62, "#9D95B2").cyl(0, .18, 0, .15, .72, g, {n: 8}).boite(0, .88, 0, .54, .13, .54, g).boite(0, 1.01, 0, .36, .34, .36, "#FFD95E", {b: 0, mat: "lueur"});
    [[-1, -1], [1, -1], [-1, 1], [1, 1]].forEach(([a, b]) => A.boite(a * .185, 1.01, b * .185, .07, .34, .07, g, {b: 0}));
    A.tour(0, 1.34, 0, [[.06, -.02], [.52, -.06], [.5, .04], [.24, .15], [.1, .26]], 8, [g, g, "#C9C3D8"]).boule(0, 1.66, 0, .09, "#C9C3D8"); });
}
function cerisier(A, x, y, z, e = 1){
  A.dans({x, y, z, e}, () => {
    A.cyl(0, 0, 0, .62, .34, "#8E8AA8", {n: 10}).cyl(0, .3, 0, .5, .08, "#6FBF5B", {n: 10});
    A.tube([[0, .3, 0], [.08, .9, .02], [-.06, 1.4, 0], [.05, 1.9, 0]], .13, "#7B4B3A", {n: 7, seg: 8});
    A.tige([-.03, 1.25, 0], [-.55, 1.85, .1], .07, "#7B4B3A").tige([0, 1.45, 0], [.55, 1.95, -.05], .07, "#7B4B3A");
    A.nuage([[0, 2.35, 0, .72], [-.62, 2.05, .1, .5], [.62, 2.1, 0, .52], [.1, 2.1, .45, .48], [-.1, 2.15, -.42, .46]], {bas: "#E889AE", base: "#F7AFC9", haut: "#FFE0EB"}, {n: 1}); });
}
const bambou = (A, x, y, z) => A.dans({x, y, z}, () => {
  A.cyl(0, 0, 0, .42, .36, "#4A5388", {n: 10, r2: .46});
  [[-.18, 2.3, .05], [.05, 2.8, -.1], [.22, 2, .1], [-.02, 1.6, .22]].forEach(([a, h, c]) => { for (let k = 0; k < h / .4; k++) A.cyl(a, .3 + k * .4, c, .065, .385, k % 2 ? "#6DBB57" : "#7FCB63", {n: 7}); [0, 1, 2].forEach(k => A.boule(a + Math.sin(k * 2 + h) * .22, h - k * .3 + .3, c + Math.cos(k * 2 + h) * .22, [.24, .05, .1], "#55A84A", {n: 1, haut: "#96DB74", r: [0, k * 1.4, .4]})); });
});

/* ---------- the things of the house, in volume (the others keep their drawing) ---------- */
const CHOSES = {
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

export async function creerBatiment(scene){
  const region = scene.interieur, T = THEMES[region], G = new THREE.Group(), touchables = [], choses3D = new Set();
  const sensible = (g, x, y) => { g.userData.tuile = [x, y]; touchables.push(g); return g; }, poser = g => { G.add(g); return g; };
  const X0 = 14, X1 = 30, H2 = GB.H2, H4 = GB.H4;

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
    [[14, 20, 21, 0], [24, 30, 21, 0]].forEach(() => {});
    for (const [a, b] of [[14, 20], [24, 30]]) { A.boite((a + b) / 2, H2, 12.02, b - a, H4 - H2 - .1, .1, melange(T.mur, T.bois, .12), {b: 0}); for (let i = 0; i <= 3; i++) A.boite(a + (b - a) * i / 3, H2, 12.06, .2, H4 - H2, .14, T.bois, {b: .02}); A.boite((a + b) / 2, H4 - .16, 12.08, b - a, .16, .2, T.vif, {b: .02}); }
    A.boite(22, 0, 19.02, 16, H2 - .06, .06, T.pierre, {b: 0});
    // rails: along the balconies, the banks, the high room
    const rampe = (x0, z0, x1, z1, y) => { const l = Math.hypot(x1 - x0, z1 - z0), n = Math.max(1, Math.round(l / 1.1)); for (let i = 0; i <= n; i++) A.boite(x0 + (x1 - x0) * i / n, y, z0 + (z1 - z0) * i / n, .13, .74, .13, T.bois, {b: .02}); [.34, .68].forEach(h => A.boite((x0 + x1) / 2, y + h, (z0 + z1) / 2, x1 === x0 ? .1 : l, .09, x1 === x0 ? l : .1, h > .5 ? T.vif : T.boisClair, {b: .02})); };
    [[19.7, 21.1, 19.7, 23.7, H2], [24.3, 21.1, 24.3, 23.7, H2], [14.1, 18.95, 20.8, 18.95, H2], [23.2, 18.95, 29.9, 18.95, H2], [14.1, 15.05, 20.8, 15.05, H2], [23.2, 15.05, 29.9, 15.05, H2], [14.1, 11.8, 19.7, 11.8, H4], [24.3, 11.8, 29.9, 11.8, H4], [19.7, 9.1, 19.7, 11.8, H4], [24.3, 9.1, 24.3, 11.8, H4]].forEach(r => rampe(...r));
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
  const cotes = [[14, PI / 2, -1], [30, -PI / 2, 1]].map(([x, r, s]) => ({s, x, g: poser(piece(A => {
    for (const [z0, z1, y, h] of [[24, 31.5, 0, 3.3], [12, 24, H2, 3.3], [.6, 12, H4, 3.3]]) A.dans({x: x + s * .18, y, z: s < 0 ? z1 : z0, r: [0, r, 0]}, () => mur(A, T, z1 - z0, h));
    A.boite(x + s * .18, -2.4, 18, .36, 4.4, 12, T.pierre, {b: 0}).boite(x + s * .18, 0, 6.3, .36, H4, 11.4, T.pierre, {b: 0});
  }))}));

  /* the inner walls, lowered when the hero walks behind them */
  const bas = [];
  const muret = (z, y, fn) => { const g = new THREE.Group(); g.position.set(0, y, z); g.add(piece(A => { A.dans({x: 13.8}, () => mur(A, T, 16.4, 3, {trou: [7.2, 9.2], linteau: 2.55})); portique(A, T, 22, 2, 2.6); if (fn) fn(A); })); G.add(g); bas.push({g, z, e: 1}); return g; };
  const m1 = muret(24.5, 0), m2 = muret(5.5, H4);
  sensible(m1, 21, 24); m1.userData.tuile = null;
  // the great door: two leaves
  const battants = [-1, 1].map(s => { const g = new THREE.Group(); g.position.set(22 + s, 0, 0); g.add(piece(A => { A.boite(-s * .5, .02, 0, .998, 2.5, .13, T.boisClair, {b: .03}); [.3, 1.2, 2.1].forEach(y => A.boite(-s * .5, y, 0, .96, .12, .18, T.bois, {b: .02})); A.boule(-s * .82, 1.3, .12, .09, "#F6C445"); A.forme(etoile(.2, 5, .45, -s * .5, 1.75), "#F6C445", {z: .07, ep: .03}); })); m1.add(g); sensible(g, 21, 24); return {g, s}; });
  // the chief's door, in the wall of the hall: its mist, or its light
  const chef = [["#8D6CF0", "#5B3FB8"], ["#FFE9A0", "#FFC95E"]].map(([a, b], i) => { const g = piece(A => { A.dans({x: 27, z: .2}, () => {
    A.forme([[-1.05, 0], [-1.05, 1.5], [-.8, 2.05], [0, 2.4], [.8, 2.05], [1.05, 1.5], [1.05, 0]], "#6A6488", {ep: .22, b: .03}); A.surface((u, v) => [(u - .5) * 1.5, v * (1.95 - Math.abs(u - .5) * 1.1), .24], 8, 4, (u, v) => melange(b, a, v), {mat: "lueur"});
    if (!i) [[-.4, .5], [.1, 1], [.35, .4], [-.15, 1.4]].forEach(([x, y]) => A.boule(x, y, .26, [.32, .12, .05], "#B7A2F6", {n: 1, mat: "lueur"})); A.boite(0, 0, .35, 2.1, .1, .5, "#8E8AA8"); }); }, {jette: false}); m1.add(g); sensible(g, 27, 24); return g; });
  // the gate: bars that go up
  const grille = piece(A => { for (let i = 0; i < 7; i++) A.cyl(21.14 + i * .287, .05, 0, .055, 2.5, "#6A6488", {n: 8}); [.5, 1.3, 2.1].forEach(y => A.boite(22, y, 0, 1.96, .1, .13, "#8E8AA8", {b: .02})); }); m2.add(grille); sensible(grille, 21, 5);

  // a door or a gate answers all over, even between two bars; once open, the finger goes through
  const pleins = [[m1, "porte", 24], [m2, "grille", 5]].map(([g, id, y]) => { const b = new THREE.Mesh(new THREE.BoxGeometry(2, 2.5, .3).translate(22, 1.25, 0), new THREE.MeshBasicMaterial({visible: false})); g.add(b); sensible(b, 21, y); return {b, id}; });

  /* the bridge: its ropes wait, its planks fall into place */
  const cordes = poser(piece(A => { [-1, 1].forEach(s => { [15, 19].forEach(z => A.cyl(22 + s * 1.08, H2, z, .1, 1.05, T.vif, {n: 8}).boule(22 + s * 1.08, H2 + 1.1, z, .13, "#F6C445")); A.tube([[22 + s * 1.08, H2 + .92, 15], [22 + s * 1.08, H2 + .62, 17], [22 + s * 1.08, H2 + .92, 19]], .035, "#E9D9B0", {seg: 12}); A.tube([[22 + s * .96, H2 - .1, 15], [22 + s * .96, H2 - .16, 17], [22 + s * .96, H2 - .1, 19]], .04, "#E9D9B0", {seg: 12}); }); })); void cordes;
  const uneP = piece(A => A.boite(0, -.12, 0, 2, .12, .42, T.boisClair, {b: .03, haut: melange(T.boisClair, "#ffffff", .15)}));
  const lattes = Array.from({length: 8}, (_, i) => { const g = uneP.clone(); g.position.set(22, H2, 18.75 - i * .5); G.add(g); return {g, k: 0}; });
  // the second stairs: steps that rise out of the floor
  const degres = Array.from({length: 6}, (_, i) => { const h = (i + 1) * (H4 - H2) / 6, g = piece(A => { A.boite(0, 0, 0, 4, h, .5, i % 2 ? T.boisClair : melange(T.boisClair, "#ffffff", .12), {b: .025}); A.boite(0, h - .02, 0, 1.6, .04, .5, T.vif, {b: .01}); }); g.position.set(22, H2, 12 - (i + .5) * .5); G.add(g); return {g, h, k: 0}; });
  const trappe = poser(piece(A => A.boite(22, H2 - .06, 10.5, 4, .07, 3, "#6A6488", {b: 0}).boite(22, H2, 9.03, 4, H4 - H2 - .06, .06, melange(T.mur, T.bois, .2), {b: 0}))); sensible(trappe, 21, 10);
  sensible(poser(new THREE.Mesh(new THREE.BoxGeometry(2, .3, 4).translate(22, H2 - .15, 17), new THREE.MeshBasicMaterial({visible: false}))), 21, 17);
  const eau = new THREE.Mesh(new THREE.PlaneGeometry(16, 4, 32, 8), new THREE.MeshLambertMaterial({color: "#52C3E8", transparent: true, opacity: .78})); eau.rotation.x = -PI / 2; eau.position.set(22, -.6, 17); eau.receiveShadow = true; eau.name = "clair"; G.add(eau);
  const carpes = [["#F08A3C", 0], ["#FFFFFF", 2.1], ["#E2433C", 4.2]].map(([c, a]) => { const g = piece(A => { A.boule(0, 0, 0, [.13, .09, .34], c, {n: 1}); A.boule(0, .03, -.38, [.03, .09, .16], melange(c, "#ffffff", .3), {n: 1}); A.boule(0, .06, .1, [.08, .05, .12], "#FFFFFF", {n: 1}); }, {jette: false}); G.add(g); return {g, a}; });

  /* chests, levers, the gong, the belts */
  const coffre = async (id, nom, x, z, y, e, r, tx, ty) => { const g = await modele(nom, x, y, z, e, r); let c = null; g.traverse(m => { if (/lid/.test(m.name) && !c) c = m; }); G.add(g); sensible(g, tx, ty); return {id, c, k: 0}; };
  const [cg, cd, ct, ...reste] = await Promise.all([coffre("coffre_g", "chest", 15.5, 22.5, H2, .75, .5, 15, 22), coffre("coffre_d", "chest", 28.5, 22.5, H2, .75, -.5, 28, 22), coffre("tresor", "chest-gold", 22, 2.3, H4, 1.15, 0, 21, 2),
    modele("bookcase-double", 24.7, 0, 25.25, .62), modele("barrel-large", 29.4, 0, 25.5, .52), modele("barrel-small", 29.4, 0, 30.4, .6), modele("crates-stacked", 28.9, H2, 21.6, .5, -.3), modele("keg", 14.7, H2, 21.6, .5, PI / 2),
    modele("coin-stack-medium", 20.6, H4, 2, 1.3), modele("coin-stack-medium", 23.5, H4, 2.2, 1.6, 1), modele("candle-triple", 19.6, H4, 1.5, 1.1), modele("candle-triple", 24.5, H4, 1.5, 1.1), modele("stool", 17.2, 0, 26.2, .6), modele("box-small", 24.4, H4, 10.6, .4, .4)]);
  reste.forEach(o => G.add(o));
  const coffres = [cg, cd, ct];
  const leviers = [["levier_g", 15.5, "#4A82F0"], ["levier_d", 28.5, "#F08A3C"]].map(([id, x, c]) => { const g = new THREE.Group(), b = new THREE.Group(); g.position.set(x, H4, 9.5); g.add(piece(A => { A.boite(0, 0, 0, .95, .32, .75, "#6A6488", {b: .05, haut: "#A9A3BE"}); A.boite(0, .3, 0, .5, .08, .14, "#2B2733", {b: 0}); })); b.position.y = .32; b.add(piece(A => A.tige([0, 0, 0], [0, 1.05, 0], .07, "#C9C3D8", {n: 8}).boule(0, 1.12, 0, .2, c, {n: "s"}))); g.add(b); G.add(g); sensible(g, x - .5, 9); return {id, b, k: 0}; });
  const gong = new THREE.Group(); gong.position.set(27, H4 + 1.62, 2.4); gong.add(piece(A => A.cyl(0, 0, 0, .72, .1, "#D79A2E", {n: 28, dessous: true, r: [PI / 2, 0, 0]}).anneau(0, 0, .05, .66, .07, "#F6C445", {seg: 30}).boule(0, 0, .09, [.2, .2, .1], "#F6C445", {n: "s"}))); G.add(gong); sensible(gong, 26, 2);
  sensible(poser(piece(A => { [-1, 1].forEach(s => A.boite(27 + s * 1.02, H4, 2.4, .18, 2.7, .3, T.vif, {b: .03}).boite(27 + s * 1.02, H4, 2.4, .32, .16, .8, T.bois, {b: .03})); A.boite(27, H4 + 2.7, 2.4, 2.7, .2, .36, T.vif, {b: .04}); [-.4, .4].forEach(s => A.tige([27 + s, H4 + 2.7, 2.4], [27 + s, H4 + 2.18, 2.4], .02, "#E9D9B0", {n: 4})); })), 26, 2);
  const uneCeinture = (i, c) => piece(A => { const x = 19.85 - i * .65, t = c === "#F7F3EA" ? "#E3DBC8" : melange(c, "#000000", .22); A.boite(x, H4 + 2.86, 1.22, .3, .2, .26, c, {b: .03}); [[-.08, 1.5, .03], [.08, 1.2, -.03]].forEach(([d, l, r]) => A.dans({x: x + d, y: H4 + 2.9 - l, z: 1.26, r: [0, 0, r]}, () => A.boite(0, 0, 0, .15, l, .05, d < 0 ? c : t, {b: .01}))); });
  const pendues = CEINTURES.map(([, c], i) => { const g = uneCeinture(i, c); g.visible = false; G.add(g); return g; });

  // the things of the house
  scene.carte.choses.forEach(c => { const f = CHOSES[c.id]; if (!f) return; choses3D.add(`mi_chose_${region}_${c.id}`); const g = piece(A => f(A, T)); g.position.set(c.x + 1, 0, c.y + .45); G.add(g); sensible(g, c.x, c.y); });
  // the star over the passage waited for
  const astre = piece(A => A.forme(etoile(.34, 5, .5), "#FFD54A", {ep: .14, b: .03, z: -.07, mat: "lueur"}), {jette: false}); G.add(astre);

  /* what the finger walks on */
  const nul = new THREE.MeshBasicMaterial({visible: false}), sols = [], plan = (x0, x1, z0, z1, y0, y1) => { const g = new THREE.BufferGeometry(); g.setAttribute("position", new THREE.Float32BufferAttribute([x0, y1, z0, x1, y1, z0, x0, y0, z1, x1, y0, z1], 3)); g.setIndex([0, 2, 1, 1, 2, 3]); const m = new THREE.Mesh(g, nul); sols.push(m); G.add(m); };
  plan(14, 30, 24, 32, 0, 0); plan(20, 24, 21, 24, 0, H2); plan(14, 20, 21, 24, H2, H2); plan(24, 30, 21, 24, H2, H2); plan(14, 30, 12, 21, H2, H2); plan(20, 24, 9, 12, H2, H4); plan(14, 20, 9, 12, H4, H4); plan(24, 30, 9, 12, H4, H4); plan(14, 30, 0, 9, H4, H4);

  let t = 0, neuf = true; const part = id => partPassage(passage(id), region);
  function maj(dt, heros, cam){
    const calme = calme3D(), v = neuf || calme ? 1e3 : 1; t += dt; const va = (a, b, k) => neuf || calme ? b : lisser(a, b, k, dt);
    // walls in the way step down
    bas.forEach(b => { b.e = va(b.e, heros.z < b.z && heros.z > b.z - 5 ? .24 : 1, 7); b.g.scale.y = b.e; });
    cotes.forEach(c => { c.g.visible = c.s < 0 ? cam.position.x > c.x - .4 : cam.position.x < c.x + .4; });
    battants.forEach(b => { b.g.rotation.y = va(b.g.rotation.y, part("porte") ? -b.s * 1.75 : 0, 3); });
    lattes.forEach((l, i) => { const vise = i < Math.round(part("pont") * lattes.length) ? 1 : 0; l.k = va(l.k, vise, 2.6 + (i % 4) * .8); l.g.visible = l.k > .02; l.g.position.y = H2 + (1 - l.k) * 2.4; l.g.rotation.x = (1 - l.k) * 1.6; });
    degres.forEach((d, i) => { const vise = i < Math.round(part("escalier") * degres.length) ? 1 : 0; d.k = va(d.k, vise, 1.6 + (i % 3) * .5); d.g.position.y = H2 - (1 - d.k) * (d.h + .1); d.g.visible = d.k > .01; });
    coffres.forEach(c => { c.k = va(c.k, part(c.id) >= 1 ? 1 : 0, 4); if (c.c) c.c.rotation.x = -c.k * 1.9; });
    leviers.forEach(l => { l.k = va(l.k, part(l.id) >= 1 ? 1 : 0, 6); l.b.rotation.z = .65 - l.k * 1.3; });
    grille.position.y = va(grille.position.y, part("grille") * 2.45, 2); grille.visible = grille.position.y < 2.3;
    const ouverte = scene.maison && scene.maison.ouverte && scene.maison.ouverte(); chef[0].visible = !ouverte; chef[1].visible = !!ouverte;
    pleins.forEach(p => { if (part(p.id) >= 1) p.b.layers.disableAll(); else p.b.layers.enable(0); });
    const n = ceintures(region); pendues.forEach((g, i) => { g.visible = i < n; });
    if (!calme) { gong.rotation.x = Math.sin(t * 1.3) * .035; carpes.forEach((c, i) => { const a = c.a + t * (.25 + i * .06), rx = 6.6 - i * 1.1, rz = 1.2 - i * .2; c.g.position.set(22 + Math.cos(a) * rx, -.72, 17 + Math.sin(a) * rz); c.g.rotation.y = Math.atan2(-Math.sin(a) * rx, Math.cos(a) * rz); }); const p = eau.geometry.attributes.position; for (let i = 0; i < p.count; i++) p.setZ(i, Math.sin(p.getX(i) * 1.7 + t * 1.6) * .035 + Math.cos(p.getY(i) * 2.3 + t * 1.2) * .03); p.needsUpdate = true; }
    else carpes.forEach((c, i) => c.g.position.set(17 + i * 5, -.72, 17));
    const s = passageSuivant(region); astre.visible = !!s; if (s) { const x = s.x + s.w / 2, z = s.y + s.h / 2, y = hauteurCase(s.x, s.y + s.h - .5); astre.position.set(x, y + (s.id === "porte" ? 3.7 : s.id === "tresor" ? 2.5 : 2.1) + (calme ? 0 : Math.sin(t * 2.4) * .12), z + (s.id === "porte" ? .4 : 0)); astre.rotation.y = calme ? 0 : Math.sin(t * 1.5) * .7; }
    neuf = false; void v;
  }
  return {objet: G, sols, touchables, choses3D, maj, haut: hauteurCase, fin(){ G.traverse(m => { if (m.isMesh && !String(m.name).startsWith("salle") && m.geometry && m.material !== image) m.geometry.dispose(); }); }};
}
