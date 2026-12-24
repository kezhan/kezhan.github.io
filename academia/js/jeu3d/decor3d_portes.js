/* Académia en 3D : ce qui vit dans l'entrée et la fenêtre d'une maison (js/jeu/portes_village.js), posé juste sur sa façade en 3D :
   la brume violette tant que la porte est fermée, la lumière dorée et le battant quand elle s'ouvre, la fenêtre allumée où passe
   l'ombre du chef. Table PORTES : nom → fonction qui remplit un Atelier (decor3d_outils.js). */
import {PI, melange, etoile} from "./decor3d_outils.js";
import {POINTS3D} from "./decor3d_points.js";
export const PORTES = {};
const BATTANT = {albion: "#2F4A93", germania: "#83502F", duche: "#63BCEB", observatoire: "#51439A"};
// the outline of the opening: height at x (an arch, or the straight lintel of the Dojo, the shallow one of the Jardin)
const linteau = (r, w, h) => x => r === "dojo" ? h : r === "jardin" ? h - .16 * (2 * x / w) ** 2 : h - w / 2 + Math.sqrt(Math.max(0, w * w / 4 - x * x));
const panneau = (A, w, haut, c, o) => A.surface((u, v) => { const x = (u - .5) * w; return [x, v * haut(x), o.bombe ? o.bombe * Math.sin(u * PI) * Math.sin(Math.min(1, v * 1.1) * PI) : 0]; }, 14, 8, c, o);
// the shadows of the chiefs: the height of their back at t (-1 to 1), and their horns
const OMBRES = {dojo: t => .62 + .2 * Math.exp(-((t - .45) ** 2) / .012), albion: t => .66 + .13 * Math.max(0, Math.cos(t * 9)), germania: t => .72 + .12 * Math.abs(Math.cos(t * 7)), duche: t => .95 - .55 * Math.abs(t),
  jardin: t => .6 + (Math.abs(t) < .16 ? .24 : 0), observatoire: t => .58 + (Math.abs(Math.abs(t) - .4) < .1 ? .26 : 0)};
const silhouette = (A, r, w, h, k, haut, bas = () => 0) => {   // k: 1 to 4, from left to right
  const cx = [-.42, -.14, .14, .42][k - 1] * w, l = w * .42, n = 18, c = r === "dojo" ? "#B79A97" : "#5B4A78";
  A.surface((u, v) => { const x = Math.min(w / 2, Math.max(-w / 2, cx + (u * 2 - 1) * l)), t = u * 2 - 1, y0 = bas(x), y1 = Math.max(y0, Math.min(haut(x), h * OMBRES[r](t) * Math.sqrt(Math.max(0, 1 - t ** 6)))); return [x, y0 + (y1 - y0) * v, .012]; }, n, 1, c, {mat: "lueur"});
};
["dojo", "albion", "germania", "duche", "jardin", "observatoire"].forEach(r => {
  const m = POINTS3D["maison_" + r], [x, y, z, w, h] = m.porte, haut = linteau(r, w, h), dz = r === "dojo" ? .2 : .055;
  PORTES[`porte_${r}_brume`] = A => { A.dans({x, y, z: z + dz}, () => {
    panneau(A, w * .98, haut, (u, v) => v > .7 ? melange("#8D6CF0", "#B7A2F6", (v - .7) * 3.3) : v > .45 ? "#8D6CF0" : "#7E5BEA", {mat: "lueur", bombe: .1});
    [[-.2, .8, .3], [.05, .7, .36], [.16, .88, .22]].forEach(([a, b, l]) => A.tube([[(a - l / 2) * w, b * h * .93, .12], [(a - l / 6) * w, b * h * .93 + .035, .13], [(a + l / 6) * w, b * h * .93 - .02, .13], [(a + l / 2) * w, b * h * .93 + .015, .12]], .014, "#D9CDFC", {n: 4, seg: 8, mat: "lueur"}));
    [[-.3, .86, .04], [.12, .95, .032], [.32, .6, .036]].forEach(([a, b, t]) => A.forme(etoile(t, 4, .3, a * w, Math.min(haut(a * w) - .06, b * h)), "#F1EBFF", {z: .13, ep: 0, mat: "lueur"}));
    // the mist that spills over the step
    const n = 7, W = w * 1.3; for (let i = 0; i < n; i++) { const t = i / (n - 1) * 2 - 1, q = .115 + .03 * (i % 2) + .02 * (1 - Math.abs(t)); A.boule(t * W / 2, q * .45 - .04, .2 + .1 * (1 - t * t), [q * 1.15, q, q], "#7650E2", {n: 1, haut: "#AE95F8", mat: "lueur"}); }
    [-.27, 0, .27].forEach((t, i) => A.boule(t * w, h * .47 + (i % 2) * .03, .06, [w * .13, .06, .05], "#A98EF7", {n: 1, mat: "lueur"}));
  }); };
  PORTES[`porte_${r}_ouverte`] = A => { A.dans({x, y, z: z + dz}, () => {
    panneau(A, w * .98, haut, (u, v) => { const d = Math.hypot(u - .5, v - .42) * 1.6; return v < .06 ? "#FFF6C8" : melange("#FFFBE2", "#FFD874", Math.min(1, d)); }, {mat: "lueur"});
    [-.28, .02, .27].forEach(t => A.forme([[(t - .04) * w, h * .12], [(t + .04) * w, h * .12], [(t * 1.05 + .06) * w, haut(t * w) - .06], [(t * 1.05 - .03) * w, haut(t * w) - .06]], "#FFF2B8", {z: .008, ep: 0, mat: "lueur"}));
    if (BATTANT[r]) A.dans({x: -w / 2, z: .01, r: [0, -1.15, 0]}, () => { const c = BATTANT[r], H = u => haut(-w / 2 + u * w * .98); A.surface((u, v) => [u * w * .98, v * H(u), .03], 8, 2, (u) => Math.round(u * 8) % 3 ? c : melange(c, "#000020", .2), {dos: melange(c, "#ffd070", .25)}); A.boule(w * .82, h * .4, .07, .04, "#FFD04A", {n: 0}); });
    if (r === "dojo") { A.tige([-w / 2, h - .1, .06], [w / 2, h - .1, .06], .085, "#3E72DE", {n: 8, haut: "#6A9BF5"}); [-.3, .3].forEach(t => { A.anneau(t * w, h - .1, .06, .095, .018, "#F6BA3F", {n: 4, seg: 10, r: [0, PI / 2, 0]}); A.boule(t * w, h - .22, .13, .035, "#F6BA3F", {n: 0}); }); }
    // its light on the step
    A.surface((u, v) => { const k = 1 + v * .1; return [(u - .5) * w * k, .012, .04 + v * .1]; }, 1, 1, "#FFE9A0", {dos: "#FFE9A0", mat: "clair"});
  }); return {ombre: 0}; };
  // the lit window (_0), the chief's shadow in it (_1 to _4) ; at the Jardin and the Observatoire, in the doorway itself
  const f = m.fenetre, T = {dojo: [.62, .74], albion: [.5, .5], germania: [.46, .52], duche: [.44, .5]}[r];
  for (let k = f ? 0 : 1; k < 5; k++) PORTES[`fenetre_${r}_${k}`] = A => {
    if (!f) { A.dans({x, y, z: z + dz + .02}, () => silhouette(A, r, w * .98, h, k, haut)); return; }
    const [fw, fh] = T, rd = r === "albion", ht = rd ? a => fh / 2 + Math.sqrt(Math.max(0, fw * fw / 4 - a * a)) : () => fh, bs = rd ? a => fh / 2 - Math.sqrt(Math.max(0, fw * fw / 4 - a * a)) : () => 0;
    A.dans({x: f[0], y: f[1] - fh / 2, z: f[2] + .032}, () => {
      A.surface((u, v) => { const a = (u - .5) * fw; return [a, bs(a) + (ht(a) - bs(a)) * v, 0]; }, rd ? 16 : 1, 2, (u, v) => v > .6 ? "#FFF3C6" : "#FFDD82", {mat: "lueur"});
      if (k) silhouette(A, r, fw, fh, k, ht, bs);
      if (r === "dojo") { [-.1, .1].forEach(d => A.boite(d, 0, .012, .025, fh, .02, "#8A5636", {b: 0})); [.24, .48].forEach(q => A.boite(0, q, .012, fw, .025, .02, "#8A5636", {b: 0})); }
    });
  };
});
