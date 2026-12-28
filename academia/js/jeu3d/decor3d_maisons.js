/* Académia en 3D : les six maisons du village, d'après la planche assets/hd/village/maisons.webp. L'origine est au milieu de
   l'emprise au sol (4 x 3 cases ; 3 x 2 pour le Jardin, 2 x 2 pour l'Observatoire), la porte au milieu de la façade (+z).
   Table MAISONS : nom → fonction qui remplit un Atelier (decor3d_outils.js). Portes et points utiles : decor3d_points.js. */
import {THREE} from "./commun3d.js";
import {V, PI, melange, fenetre, porte, socle, jardiniere, fanions, massif, touffe, surNuage, arche, rond, rect, etoile, coeur} from "./decor3d_outils.js";

/* ---------- the Dojo des Nombres ---------- */
function dojo(A){
  const pierre = "#C6C2D8", bois = "#7A4A33", mur = "#FBF6EC", nuit = "#4A5388", nuitClair = "#6670AC", nuitSombre = "#343A66", rouge = "#EF4F3C";
  socle(A, 3.9, .26, 2.9, pierre);
  A.boite(0, 0, 1.33, 1.3, .13, .32, melange(pierre, "#ffffff", .25));
  // walls and their timbers
  A.boite(0, .24, -.1, 3.3, 1.6, 2.1, mur, {b: 0, haut: "#EDE6E4"});
  [-1.62, 1.62].forEach(x => [-1.12, .92].forEach(z => A.boite(x, .24, z, .17, 1.6, .17, bois)));
  [[.24, .13], [1.56, .1]].forEach(([y, h]) => { [-1.15, 1.15].forEach(x => A.boite(x, y, .95, .86, h, .06, bois, {b: .01})); [-1, 1].forEach(s => A.boite(s * 1.65, y, -.1, .06, h, 1.95, bois, {b: .01})); A.boite(0, y, -1.15, 3.2, h, .06, bois, {b: 0}); });
  // paper windows, lit from inside
  [-1.12, 1.12].forEach(x => { A.surface((u, v) => [x + (u - .5) * .62, .6 + v * .74, .97], 1, 1, (u, v) => v > .5 ? "#FFF9E2" : "#FFEEC0", {mat: "lueur"});
    [-1, 1].forEach(s => A.boite(x + s * .32, .56, .98, .06, .82, .08, bois, {b: .01})); [.56, 1.32].forEach(y => A.boite(x, y, .98, .74, .06, .1, bois, {b: .01}));
    [-.1, .1].forEach(d => A.boite(x + d, .6, .975, .025, .74, .03, bois, {b: 0})); [.84, 1.08].forEach(y => A.boite(x, y, .975, .6, .025, .03, bois, {b: 0})); });
  // the entrance: the dark hall, its red gate, the three blue curtains
  A.boite(0, .24, .96, 1.06, 1.32, .02, "#382A45", {b: 0}); A.surface((u, v) => [(u - .5) * 1.04, .262, 1.36 - v * .36], 1, 1, "#E6D69A");
  [-.62, .62].forEach(x => { A.boite(x, .24, 1.1, .2, 1.46, .2, rouge, {haut: "#FF7058", b: .03}); A.boite(x, .24, 1.1, .28, .1, .28, "#4A4159"); });
  A.boite(0, 1.5, 1.1, 1.5, .17, .18, rouge, {haut: "#FF7058", b: .03});
  [-1, 0, 1].forEach(i => { const x = i * .345;
    A.surface((u, v) => [x + (u - .5) * .325, 1.5 - (1 - v) * .74, 1.1 + Math.sin(u * PI * 2) * .025 + (1 - v) * .04], 6, 2, (u, v) => v < .2 ? "#2F5CC4" : "#4A82F0", {dos: "#2F5CC4"});
    A.dans({x, y: 1.17, z: 1.165}, () => { if (i < 0) { A.boite(0, -.095, 0, .05, .19, .03, "#FFFFFF", {b: 0}); A.boite(0, -.025, 0, .19, .05, .032, "#FFFFFF", {b: 0}); } else if (i > 0) A.boite(0, -.025, 0, .19, .05, .03, "#FFFFFF", {b: 0});
      else [PI / 4, -PI / 4].forEach((r, k) => A.dans({r: [0, 0, r]}, () => A.boite(0, -.1, k * .002, .05, .2, .03, "#FFFFFF", {b: 0}))); }); });
  // the great curved roof: four slopes whose corners rise
  const E = [2, 1.5], R = [1.42, .1], y0 = 1.74, y1 = 3.06;
  const pente = (cote) => (u, v) => {   // v: 0 at the eave, 1 at the ridge
    const s = u * 2 - 1, k = Math.pow(v, 1.0), W = E[0] + (R[0] - E[0]) * (1 - Math.pow(1 - k, 1.6)), D = E[1] + (R[1] - E[1]) * k;
    const coin = Math.pow(Math.abs(s), 3.2) * .26 * (1 - v) * (1 - v), y = y0 + coin + (y1 - y0) * (.62 * v + .38 * v * v * v);
    return cote === 0 ? [s * W, y, D] : cote === 2 ? [-s * W, y, -D] : cote === 1 ? [W, y, -s * D] : [-W, y, s * D]; };
  [[0, 23], [1, 15], [2, 13], [3, 15]].forEach(([c, n]) => { const f = pente(c), m = n * 2;
    A.surface((u, v) => { const i = Math.round(u * m), p = f(u, v); if (i % 2) p[1] += .055; return p; }, m, c === 2 ? 4 : 6, (u, v) => { const i = Math.round(u * m); return v > .93 ? nuitSombre : i % 2 ? melange(nuitClair, nuit, v * .5) : nuitSombre; });
    // the thick edge under the eave
    A.surface((u, v) => { const p = f(u, 0); return v ? [p[0], p[1] + .03, p[2]] : [p[0] * .985, p[1] - .13, p[2] * .985]; }, 12, 1, melange(nuitSombre, "#000000", .1));
    A.surface((u, v) => { const p = f(1 - u, 0); return v ? [p[0] * .985, p[1] - .13, p[2] * .985] : [p[0] * .8, y0 - .06, p[2] * .72]; }, 10, 1, "#5A4152");
  });
  for (let i = 0; i < 17; i++) { const u = .14 + i / 16 * .72, p = pente(0)(u, 0); A.boule(p[0], p[1] - .045, p[2] + .015, .062, nuitClair, {n: 0, haut: "#A6AEE0"}); }
  // the front gable: warm wood, its sun, its own little roof
  const g0 = 2.62, g1 = 3.62, zf = .82, za = -.5;
  A.forme([[-.86, g0 - .1], [.86, g0 - .1], [0, g1 - .14]], "#EBD9AE", {z: zf - .16, ep: .06});
  [-.5, -.25, .25, .5].forEach(x => A.boite(x, g0 - .06, zf - .1, .02, (g1 - g0) * (1 - Math.abs(x) / .86) - .1, .012, "#CDB585", {b: 0}));
  A.forme(rond(.115, 16, 0, g0 + .3), "#F6C445", {z: zf - .1, ep: .04, b: .01}); A.forme(rond(.07, 14, 0, g0 + .3), "#FFE58A", {z: zf - .06, ep: .012});
  [-1, 1].forEach(s => {
    A.dans({}, () => A.forme(s > 0 ? [[0, g1 - .16], [.98, g0 - .16], [.98, g0 - .04], [0, g1 - .02]] : [[-.98, g0 - .16], [0, g1 - .16], [0, g1 - .02], [-.98, g0 - .04]], "#A06B45", {z: zf - .12, ep: .1}));
    const f = (u, v) => { const w = u * 1.12, y = g1 + .04 - (g1 - g0 + .06) * (u * 1.12 / 1.1) + u * u * .1; return [s * w, y, s > 0 ? zf + .02 - v * (zf + .02 - za) : za + v * (zf + .02 - za)]; };
    A.surface((u, v) => { const p = f(u, v); if (Math.round(v * 14) % 2) p[1] += .045; return p; }, 5, 14, (u, v) => Math.round(v * 14) % 2 ? nuitClair : nuitSombre);
    A.surface((u, v) => { const p = f(s > 0 ? u : 1 - u, s > 0 ? 0 : 1); return [p[0], p[1] - (1 - v) * .13 + .02, zf + .025]; }, 5, 1, "#3B4274");
    A.boule(s * 1.1, g0 - .02, zf - .02, [.09, .08, .1], nuitSombre, {n: 0});
  });
  // the ridge, its two raised horns
  A.boite(0, 3.02, 0, 2.95, .13, .26, "#414A80", {haut: nuitClair});
  A.boite(0, g1 + .02, (zf + za) / 2, .17, .11, zf - za + .06, "#414A80", {haut: nuitClair});
  A.boite(0, g1 + .1, zf - .1, .98, .13, .2, "#414A80", {haut: nuitClair});
  [-1, 1].forEach(s => { A.tige([s * .47, g1 + .16, zf - .1], [s * .58, g1 + .25, zf - .1], .065, nuitSombre, {r2: .05}); A.tige([s * .575, g1 + .235, zf - .1], [s * .62, g1 + .44, zf - .1], .05, nuitSombre, {r2: .008}); });
  // two stone lanterns
  [-1.68, 1.68].forEach(x => { const z = 1.24, g = "#B4ADC6";
    A.boite(x, .24, z, .3, .09, .3, "#9D95B2").cyl(x, .32, z, .07, .34, g, {n: 8}).boite(x, .64, z, .25, .07, .25, g).boite(x, .7, z, .17, .16, .17, "#FFD95E", {b: 0, mat: "lueur"});
    [[-1, -1], [1, -1], [-1, 1], [1, 1]].forEach(([a, b]) => A.boite(x + a * .085, .7, z + b * .085, .035, .16, .035, g, {b: 0}));
    A.tour(x, .85, z, [[.03, -.01], [.25, -.03], [.24, .02], [.12, .07], [.05, .12]], 8, [g, g, "#C9C3D8"]).boule(x, .99, z, .045, "#C9C3D8", {n: 0}); });
}

/* ---------- la Maison d'Albion: a seaside house and its lighthouse ---------- */
function albion(A){
  const blanc = "#F3F6FC", bleu = "#3E88DA", bleuSombre = "#2B5FAE", X0 = -1.82, X1 = 1.12, cx = (X0 + X1) / 2, L = X1 - X0, Z0 = -1.25, Z1 = .92, H = 1.72;
  socle(A, 3.08, .16, 2.42, "#A9B0CC", {x: cx, z: -.1});
  // clapboards all around: each board leans over the next
  const p = [], n = 9; for (let i = 0; i < n; i++) { const y = .14 + i * (H - .1) / n; const h = (H - .1) / n; p.push([.036, y], [.014, y + h * .74], [.004, y + h]); }
  A.tour(cx, 0, (Z0 + Z1) / 2, p, 4, p.map((_, i) => [blanc, "#C6D1E8", "#A9B8D8"][i % 3]), {carre: [L, Z1 - Z0]});
  [X0, X1].forEach(x => [Z0, Z1].forEach(z => A.boite(x, .14, z, .14, H - .08, .14, "#FFFFFF", {b: .02})));
  // the roof, its ridge along x, the gables of board
  const yb = 1.68, yh = 3.08, zb = 1.14, zd = -1.5, zm = -.13, xa = -2, xb = 1.24, hx = .13;
  [[X1 - .03, PI / 2], [X0 + .03, -PI / 2]].forEach(([x, r]) => A.dans({x, r: [0, r, 0]}, () => A.forme(r > 0 ? [[-Z1 , yb - .02], [-Z0, yb - .02], [-zm, yh - .1]] : [[Z0, yb - .02], [Z1, yb - .02], [zm, yh - .1]], "#E6ECF8", {ep: .03})));
  A.tuiles([xa, yb, zb], [xb, yb, zb], [xb - hx, yh, zm], [xa + hx, yh, zm], 6, 10, ["#3F8ADC", "#4691E2"], {ep: .06});
  A.tuiles([xb, yb, zd], [xa, yb, zd], [xa + hx, yh, zm], [xb - hx, yh, zm], 3, 5, "#3A80CF", {ep: .06});
  A.boite((xa + xb) / 2, yb - .1, zb - .03, xb - xa, .12, .1, bleuSombre, {haut: "#5E9FEA"});
  A.boite((xa + xb) / 2, yb - .1, zd + .03, xb - xa, .12, .1, bleuSombre);
  A.surface((u, v) => [xa + .02 + u * (xb - xa - .04), yb - .07, zd + .05 + v * (zb - zd - .1)], 1, 1, "#C6D2EA");
  [[xa, xa + hx], [xb, xb - hx]].forEach(([a, b]) => { [[zb, 1], [zd, -1]].forEach(([z]) => A.tige([a, yb - .03, z], [b, yh, zm], .055, "#2F6BC0", {n: 5})); });
  A.boite((xa + xb) / 2, yh - .05, zm, xb - xa - hx * 2 + .16, .13, .17, bleuSombre, {haut: "#5E9FEA"});
  // the gull on the ridge
  A.dans({x: -.6, y: yh + .1, z: zm, r: [0, .35, 0]}, () => {
    A.boule(0, .15, 0, [.2, .11, .11], "#FFFFFF").boule(.2, .28, 0, .085, "#FFFFFF").tige([.12, .18, 0], [.19, .27, 0], .06, "#FFFFFF").tige([.27, .275, 0], [.37, .26, 0], .03, "#F7A93B", {r2: .005, n: 5});
    [-1, 1].forEach(s => { A.boule(-.04, .17, s * .085, [.19, .075, .035], "#B9C4DB"); A.tige([.0, 0, s * .04], [.0, .08, s * .04], .012, "#F7A93B", {n: 3}); A.boule(.235, .3, s * .066, .016, "#22304F", {n: 0}); });
    A.tige([-.14, .16, 0], [-.33, .19, 0], .055, "#A2AFCB", {r2: .01, n: 4}); });
  // door, porthole, anchor, lifebuoy
  porte(A, 0, .17, Z1 + .035, .66, 1.16, {cadre: "#FFFFFF", c: "#2F4A93", planches: 4, hublot: .16, marche: "#9AA2C0"});
  A.dans({x: -1.2, y: 1.02, z: Z1 + .05}, () => { A.forme(rond(.27, 18), "#8FD2F4", {ep: .03, haut: "#B9E6FB"}); A.anneau(0, 0, .035, .27, .045, "#D99A3C", {n: 5, seg: 16}); A.forme([[-.17, -.06], [-.05, -.13], [.12, .12], [.02, .19]], "#D8F2FF", {ep: 0, z: .035});
    for (let i = 0; i < 4; i++) A.boule(Math.cos(i * PI / 2) * .27, Math.sin(i * PI / 2) * .27, .08, .014, "#8A5A20", {n: 0}); });
  A.dans({x: -.62, y: .5, z: Z1 + .04}, () => { A.forme(rond(.16, 16), "#FFFFFF", {ep: .05, b: .012}); const m = "#2B4C8F", z = .055;
    A.boite(0, -.09, z, .025, .17, .01, m, {b: 0}).boite(0, .035, z, .09, .022, .01, m, {b: 0}).anneau(0, .1, z, .022, .009, m, {n: 4, seg: 8}); A.anneau(0, -.015, z, .078, .012, m, {n: 4, seg: 8, arc: PI, r: [0, 0, PI]}); });
  A.dans({x: .72, y: 1.12, z: Z1 + .07}, () => { for (let i = 0; i < 8; i++) A.geo(tore(.17, .055, i * PI / 4 + PI / 8, PI / 4), i % 2 ? "#FFFFFF" : "#EF5350", {}); A.tube([[-.2, .02, .03], [0, -.03, .07], [.2, .02, .03]], .013, "#D9B27A", {n: 4}); });
  // the string of flags under the eave
  fanions(A, [[-1.98, 1.61, 1.17], [-.95, 1.5, 1.15], [0, 1.47, 1.15], [.75, 1.51, 1.15], [1.2, 1.61, 1.17]], ["#EF5350", "#FFFFFF", "#3E7FD8"], {n: 9, t: .19, dz: .01});
  // rope and barrel
  A.dans({x: -1.42, z: 1.18}, () => { [[.21, .05], [.19, .12], [.15, .18]].forEach(([r, y], i) => A.anneau(0, y, 0, r, .05, i % 2 ? "#E2B878" : "#CF9F5E", {n: 5, seg: 14, r: [PI / 2, 0, 0]})); A.boule(0, .14, 0, [.12, .05, .12], "#B98647", {n: 0}); });
  tonneau(A, .74, 1.2, .175, .46);
  phare(A, 1.55, .1, .42, 4.3);
}
const tore = (r, e, a, arc) => { const g = new THREE.TorusGeometry(r, e, 5, 2, arc); g.rotateZ(a); return g; };
export function tonneau(A, x, z, r, h, o = {}){
  const b = "#A9643A", f = "#75708F", R = t => r * (.84 + .16 * Math.sin(PI * t));
  A.tour(x, o.y || 0, z, [[0, 0], [R(0), 0], [R(.15), h * .15], [R(.29), h * .29], [R(.5), h * .5], [R(.71), h * .71], [R(.85), h * .85], [R(1), h], [R(1) * .84, h], [R(1) * .82, h * .92], [0, h * .92]], 11, [b, b, f, b, "#B87147", f, "#B87147", "#D18E5C", "#7A4426", "#8E5230"], {pli: .4});
}
// the lighthouse, red and white: x, z, radius of its foot, height
export function phare(A, x, z, r, H, o = {}){
  const R = o.rouge || "#EF5350", B = "#FFFFFF", N = "#46426B", h = H * .7, n = 14, bandes = [R, B, R, B, R], pr = [], cs = [], ray = t => r * (1 - .28 * t);
  A.tour(x, 0, z, [[r + .08, 0], [r + .08, .14], [r + .04, .18], [0, .18]], n, ["#8E88A8", "#A8A2BE", "#A8A2BE"]);
  bandes.forEach((c, i) => { pr.push([ray(i / 5), .16 + i / 5 * (h - .16)], [ray((i + 1) / 5), .16 + (i + 1) / 5 * (h - .16)]); cs.push(c, c); });
  A.tour(x, 0, z, pr, n, cs);
  A.dans({x, z}, () => {
    [[.2, .2, .5], [h * .52, .13, .23]].forEach(([y, w, H2]) => { const q = ray((y + H2 / 2) / h), a = Math.atan2(r * .28, h); A.dans({y, z: q - .015, r: [-a, 0, 0]}, () => A.forme(arche(w, H2, 6), N, {ep: .035})); });
    const rg = ray(1);
    A.tour(0, h - .03, 0, [[rg, 0], [rg + .13, .02], [rg + .13, .1], [0, .1]], n, [N, N, "#5C5888"]);
    for (let i = 0; i < 9; i++) { const a = i / 9 * 2 * PI; A.tige([Math.sin(a) * (rg + .1), h + .06, Math.cos(a) * (rg + .1)], [Math.sin(a) * (rg + .1), h + .24, Math.cos(a) * (rg + .1)], .011, N, {n: 3, ouvert: true}); }
    A.anneau(0, h + .24, 0, rg + .1, .016, N, {n: 4, seg: 18, r: [PI / 2, 0, 0]});
    const hl = H * .115; A.cyl(0, h + .07, 0, rg * .74, hl, "#FFE27A", {n: 8, b: 0, mat: "lueur", haut: "#FFF3BE"});
    for (let i = 0; i < 4; i++) { const a = PI / 4 + i * PI / 2; A.boite(Math.sin(a) * rg * .74, h + .07, Math.cos(a) * rg * .74, .035, hl, .035, N, {b: 0}); }
    A.tour(0, h + .07 + hl, 0, [[0, -.01], [rg + .03, -.01], [rg, .05], [rg * .8, .16], [rg * .45, .25], [0, .29]], n, [R, R, melange(R, "#ffffff", .1), melange(R, "#ffffff", .1), melange(R, "#ffffff", .1)], {pli: .5});
    A.tige([0, h + hl + .34, 0], [0, h + hl + .5, 0], .018, N, {n: 4}); A.boule(0, h + hl + .53, 0, .055, o.boule || N, {n: 1});
  });
}

/* ---------- le Chalet de Germania: logs, snow, balcony and hearts ---------- */
function germania(A){
  const rondin = "#BE7843", clair = "#E3A56B", bois = "#D99B5C", fonce = "#6E4632", X = 1.5, Z0 = -.95, Z1 = 1, r = .118;
  socle(A, 3.25, .16, 2.35, "#BDB6CE", {z: .03});
  A.boite(0, .14, .02, 2.86, 1.7, 1.86, "#8A5230", {b: 0});
  const buche = (a, b) => { A.tige(a, b, r, rondin, {n: 8, ouvert: true}); [a, b].forEach((p, i) => { const d = V(...b).sub(V(...a)).normalize().multiplyScalar(i ? 1 : -1), e = Math.abs(d.x) > .5 ? [0, d.x * PI / 2, 0] : [0, d.z > 0 ? 0 : PI, 0];
    A.dans({x: p[0], y: p[1], z: p[2], r: e}, () => { A.forme(rond(r, 9), clair, {ep: 0}); A.forme(rond(r * .5, 6), "#C98548", {ep: 0, z: .008}); }); }); };
  for (let i = 0; i < 7; i++) { const y = .27 + i * .225; [Z0, Z1].forEach(z => buche([-X - .16, y, z], [X + .16, y, z])); [-X, X].forEach(x => buche([x, y + .11, Z0 - .13], [x, y + .11, Z1 + .15])); }
  // the front gable, planks and a heart
  const yb = 1.58, yh = 3.42, bord = 1.92;
  A.forme([[-1.62, 1.8], [1.62, 1.8], [0, 3.26]], bois, {z: Z1 - .1, ep: .1, haut: "#E8AE70"}); A.forme([[-1.62, 1.8], [1.62, 1.8], [0, 3.26]], bois, {z: Z0 - .02, ep: .06});
  for (let i = -4; i <= 4; i++) if (i) { const x = i * .3; A.boite(x, 1.95, Z1 + .002, .018, 1.3 * (1 - Math.abs(x) / 1.62) - .02, .012, "#B97A42", {b: 0}); }
  A.forme(rond(.2, 18, 0, 2.62), "#7B4A2B", {z: Z1, ep: .05, b: .012}); A.forme(coeur(.115, 0, 2.62), "#FFD75A", {z: Z1 + .05, ep: .02, mat: "lueur"});
  // the balcony
  const zb = Z1 + .3; A.boite(0, 1.68, Z1 + .16, 3, .08, .36, "#7B4A2B"); A.boite(0, 1.96, zb, 3.04, .07, .09, "#8F5732");
  for (let i = 0; i < 12; i++) { const x = (i - 5.5) * .245; A.boite(x, 1.74, zb, .19, .24, .05, i % 2 ? "#C98850" : "#BC7A45", {b: .012}); A.forme(coeur(.045, x, 1.86), "#7B4A2B", {z: zb + .025, ep: .012}); }
  for (let i = 0; i < 11; i++) { const x = (i - 5) * .27; A.boule(x, 2.06, zb, [.09, .06, .07], "#3FA653", {n: 0, haut: "#6CCB62"}); A.boule(x + .02, 2.13, zb + .03, .055, i % 2 ? "#FF5A66" : "#FF8A92", {n: 0}); }
  // door, windows, shutters, flower boxes
  porte(A, 0, .17, Z1 + r - .02, .68, 1.2, {cadre: "#5C382A", c: "#83502F", planches: 5}); A.forme(coeur(.075, 0, 1.08), "#FF5F6E", {z: Z1 + r + .025, ep: .02});
  A.boite(0, .1, Z1 + .3, .95, .1, .34, "#CBC5DA");
  [-.94, .94].forEach(x => fenetre(A, x, .8, Z1 + r - .01, .46, .52, {cadre: "#FBF3E4", volets: "#3F9C5C", bac: true, t: .05}));
  // the great snowy roof, thick, seen from the front: two slabs meeting at the ridge, their ends dark
  const za = -1.2, zz = 1.37, ep = .2;
  [-1, 1].forEach(s => {
    const C = [[0, yh], [bord, yb], [bord + .02, yb + ep * .9], [0, yh + ep * 1.25]].map(([x, y]) => [s * x, y]), D = [[0, yh - .14], [bord - .02, yb - .14], [bord, yb + .01], [0, yh + .01]].map(([x, y]) => [s * x, y]); if (s < 0) { C.reverse(); D.reverse(); }
    A.forme(D, "#7A4F39", {z: za + .02, ep: zz - za - .06, cote: "#6A412F"});
    A.forme(C, s < 0 ? "#F1F4FC" : "#DDE3F6", {z: za, ep: zz - za, b: .035, cote: "#EEF2FC"});
    for (let i = 0; i < 7; i++) { const t = .1 + i * .13, x = s * bord * t * 1.02, y = yh - (yh - yb) * t - .13, h = i % 2 ? .13 : .2; A.tige([x, y, zz - .09], [x, y - h, zz - .09], .038, "#D2F0FF", {r2: .002, n: 4, haut: "#FFFFFF"}); }
    for (let i = 0; i < 5; i++) { const z = 1.15 - i * .5; A.tige([s * (bord - .04), yb - .1, z], [s * (bord - .04), yb - .1 - (i % 2 ? .12 : .19), z], .035, "#D2F0FF", {r2: .002, n: 4}); }
  });
  // the chimney under its snow
  A.boite(.98, 2.5, -.35, .3, 1.32, .3, "#857E99"); [2.95, 3.15, 3.35, 3.55].forEach((y, i) => A.boite(.98 + (i % 2 ? .05 : -.05), y, -.195, .22, .02, .012, "#6A6380", {b: 0}));
  A.boite(.98, 3.76, -.35, .4, .08, .4, "#6A6380").boite(.98, 3.83, -.35, .42, .11, .42, "#FFFFFF", {b: .045});
  [[-1.55, -1.12], [1.55, -1.12]].forEach(([x, z]) => A.dans({x, z, y: 0}, () => petitSapin(A, 3.35, .9)));
}
function petitSapin(A, H, L){   // a snowy fir behind the chalet
  A.cyl(0, 0, 0, .06, H * .3, "#A5633E", {n: 5, b: 0});
  for (let e = 0; e < 5; e++) { const y = H * (.12 + e * .165), R = L / 2 * (1 - e * .15), h = H * .29; A.tour(0, y, 0, [[0, .04], [R, 0], [R * .6, h * .3], [R * .6, h * .3], [.01, h]], 9, ["#14705F", "#22A48A", "#fff", "#FFFFFF"], {pli: .2, a0: e}); }
}

/* ---------- the Grand-Duché: a red roof, a stone tower ---------- */
function duche(A){
  const creme = "#FBEFD6", rouge = "#DB4250", sombre = "#A92C3B", X0 = -1.55, X1 = 1.7, Z0 = -1.2, Z1 = .92, cx = (X0 + X1) / 2, H = 1.62;
  socle(A, 3.5, .2, 2.4, "#DCCDA6", {x: .1, z: -.12});
  A.boite(cx, .18, (Z0 + Z1) / 2, X1 - X0, H, Z1 - Z0, creme, {b: .02, haut: "#F1E2C6"});
  [X0 + .02, X1 - .02].forEach(x => A.boite(x, .18, Z1, .14, H - .1, .06, "#EADBB8", {b: .015}));
  const yb = 1.64, yh = 3.05, zb = 1.12, zd = -1.46, zm = -.13, xa = -1.75, xb = 1.94, hx = .22;
  [[X1 - .02, PI / 2], [X0 + .02, -PI / 2]].forEach(([x, r]) => A.dans({x, r: [0, r, 0]}, () => A.forme(r > 0 ? [[-Z1, yb - .02], [-Z0, yb - .02], [-zm, yh - .3]] : [[Z0, yb - .02], [Z1, yb - .02], [zm, yh - .3]], creme, {ep: .02})));
  A.tuiles([xa, yb, zb], [xb, yb, zb], [xb - hx, yh, zm], [xa + hx, yh, zm], 6, 10, ["#DB4250", "#E24C58"], {ep: .06});
  A.tuiles([xb, yb, zd], [xa, yb, zd], [xa + hx, yh, zm], [xb - hx, yh, zm], 3, 5, "#CF3B49", {ep: .06});
  // the hipped ends
  A.tuiles([xb, yb, zb], [xb, yb, zd], [xb - hx, yh, zm], [xb - hx, yh, zm], 6, 4, "#D53E4C", {ep: .05}); A.tuiles([xa, yb, zd], [xa, yb, zb], [xa + hx, yh, zm], [xa + hx, yh, zm], 3, 3, "#D53E4C", {ep: .05});
  [[xa, xa + hx], [xb, xb - hx]].forEach(([a, b]) => [zb, zd].forEach(z => A.tige([a, yb + .02, z], [b, yh + .02, zm], .055, "#EE6470", {n: 5})));
  A.tour((xa + xb) / 2, yb - .1, (zb + zd) / 2, [[-.12, 0], [.02, 0], [.03, .1], [-.06, .13]], 4, [creme, sombre, "#EE6470"], {carre: [xb - xa, zb - zd]});
  A.surface((u, v) => [xa + u * (xb - xa), yb - .09, zd + v * (zb - zd)], 1, 1, "#E4D3B0");
  A.boite((xa + xb) / 2, yh - .05, zm, xb - xa - hx * 2 + .14, .13, .17, sombre, {haut: "#EE6470"});
  // chimney
  A.boite(1.02, 2.5, -.45, .3, .78, .3, "#C4654F"); [2.8, 2.95, 3.1].forEach((y, i) => A.boite(1.02 + (i % 2 ? .06 : -.05), y, -.295, .2, .02, .012, "#9A4638", {b: 0})); A.boite(1.02, 3.26, -.45, .4, .1, .4, "#7B7490", {haut: "#9A94AE"});
  // the dormer
  A.dans({x: .02, y: 1.94, z: .06}, () => { A.boite(0, 0, .42, .68, .68, .8, creme, {b: .015}); A.forme([[-.34, .67], [.34, .67], [0, .98]], creme, {z: .02, ep: .8});
    [-1, 1].forEach(s => { const P = [[0, 1.0], [s * .5, .58], [s * .5, .68], [0, 1.12]]; if (s < 0) P.reverse(); A.forme(P, rouge, {z: -.35, ep: 1.27, b: .015, cote: s < 0 ? "#EE6470" : sombre}); });
    fenetre(A, 0, .14, .82, .34, .42, {t: .045, appui: .06}); });
  // door and its shield
  porte(A, 0, .2, Z1 + .005, .68, 1.0, {cadre: "#FFFFFF", c: "#63BCEB", planches: 4, marche: "#B7B2CA"});
  A.dans({x: 0, y: 1.31, z: Z1 + .11, r: [-.12, 0, 0]}, () => { const E = k => [[-.12 * k, .12 * k], [-.12 * k, -.03 * k], [-.08 * k, -.1 * k], [0, -.15 * k], [.08 * k, -.1 * k], [.12 * k, -.03 * k], [.12 * k, .12 * k]]; A.forme(E(1.15), "#E8B53D", {ep: .04, b: .01});
    A.forme([[-.115, .045], [.115, .045], [.115, .115], [-.115, .115]], "#EF4B5C", {z: .04, ep: .01}); A.forme([[-.115, -.03], [.115, -.03], [.115, .045], [-.115, .045]], "#FFFFFF", {z: .04, ep: .01}); A.forme([[-.115, -.03], [-.075, -.1], [0, -.145], [.075, -.1], [.115, -.03]], "#5CC3F2", {z: .04, ep: .01}); });
  fenetre(A, -.78, .84, Z1 + .005, .32, .46, {bac: true, t: .045}); fenetre(A, 1.02, .84, Z1 + .005, .44, .5, {volets: "#5FB4E4", bac: true, t: .045});
  tour(A, -1.52, .9, .42);
}
function tour(A, x, z, r){   // the duchy's tower, stone by stone
  const p = "#EBDDB8", H = 2.72, n = 12, rangs = 10;
  A.dans({x, z}, () => {
    A.tour(0, 0, 0, [[r + .07, 0], [r + .07, .1], [r, .16]], n, ["#CDBF97", "#DACCA5"]);
    const h = (H - .14) / rangs, ton = ["#F0E4C3", "#E4D5AC", "#EADCB8", "#DDCDA2"];
    for (let i = 0; i < rangs; i++) { const y = .14 + i * h; A.tour(0, y, 0, [[r, 0], [r, h - .022]], n, (k) => ton[(k * 5 + i * 3 + (k * i) % 3) % 4], {facettes: true, a0: i % 2 ? PI / n : 0}); A.tour(0, y, 0, [[r, h - .022], [r - .015, h - .018], [r - .015, h]], n, "#C2B187", {a0: i % 2 ? PI / n : 0}); }
    A.tour(0, H, 0, [[r - .02, -.02], [r + .06, .03], [r + .06, .19], [r - .06, .21]], n, ["#CDBF97", "#F5EBCE", "#F5EBCE"]);
    // the cone and its rings
    const c = [], k = []; for (let i = 0; i < 4; i++) { const t = i / 4, u = (i + 1) / 4, R = r + .1; c.push([R * (1 - t) + .03, .17 + t * .98], [R * (1 - u) + .01, .17 + u * .98]); k.push(i % 2 ? "#E8505E" : "#DB4250", "#8E2432"); }
    A.tour(0, H, 0, [[0, .15], ...c], n, ["#8E2432", ...k], {pli: .9});
    A.tige([0, H + 1.05, 0], [0, H + 1.6, 0], .018, "#5B5470", {n: 5}); A.boule(0, H + 1.63, 0, .05, "#F2B53C", {n: 1});
    // arrow-slit window, red banner
    A.dans({y: 1.72, z: r - .03}, () => { A.forme(arche(.2, .36, 8, -.0), "#FFFFFF", {ep: .06}); A.forme(arche(.12, .28, 8, .03), "#8FD2F4", {z: .06, ep: .012}); A.boite(0, -.05, .05, .27, .05, .1, "#FFFFFF", {b: .012}); });
    A.dans({y: 1.02, z: r + .005}, () => { A.forme([[-.1, .56], [-.1, .02], [0, .1], [.1, .02], [.1, .56]], rouge2, {ep: .025}); A.forme([[-.1, .56], [-.1, .02], [-.03, .075], [-.03, .56]], "#F4707C", {ep: 0, z: .027}); A.tige([-.14, .57, .02], [.14, .57, .02], .025, "#E8B53D", {n: 6}); });
  });
}
const rouge2 = "#DB4250";

/* ---------- le Jardin des Éclats: a pink pavilion under its cherry trees ---------- */
function jardin(A){
  const RX = 1.28, RZ = .88, zc = 0, n = 32, rose = ["#FF9FCB", "#F587B8", "#FFC3DE", "#F587B8"], el = (a, k = 1) => [Math.sin(a) * RX * k, zc + Math.cos(a) * RZ * k];
  A.dans({z: zc}, () => {
    A.tour(0, 0, 0, [[1.3, 0], [1.3, .17], [1.26, .2], [0, .2]], 28, ["#CFC6E4", "#EFEAF8", "#F6D9E8"], {ex: 1.04, ez: .73}); A.boite(0, 0, .97, .9, .1, .2, "#DDD6EC");
    A.boite(0, .2, -.75, .3, .02, .1, "#F6D9E8", {b: 0});
  });
  // columns; the front stays open for the way in
  const P = [[-.98, .52], [.98, .52], [-.62, .73], [.62, .73], [-1.16, -.08], [1.16, -.08], [-.8, -.66], [.8, -.66], [0, -.86]];
  P.forEach(([x, z]) => { A.cyl(x, .28, z, .065, 1.46, "#FFFFFF", {n: 8, b: 0}); A.boite(x, .2, z, .2, .09, .2, "#D9D2E8", {b: .015}); A.boite(x, 1.66, z, .19, .08, .19, "#F3EEFA", {b: .015}); });
  // the rose veil behind, the railings, the bench, the roses
  A.surface((u, v) => { const a = PI * (.62 + u * .76), [x, z] = el(a, .9); return [x, .22 + v * 1.5, z]; }, 14, 1, (u, v) => v ? "#FFC6DF" : "#FFE3EF", {dos: "#FFD0E4"});
  const barre = (a, b) => { const m = 5; for (let i = 1; i < m; i++) { const t = i / m; A.boite(a[0] + (b[0] - a[0]) * t, .2, a[1] + (b[1] - a[1]) * t, .035, .42, .035, "#FFFFFF", {b: 0}); } A.tige([a[0], .62, a[1]], [b[0], .62, b[1]], .03, "#FFFFFF", {n: 5}); };
  barre(P[4], P[0]); barre(P[0], P[2]); barre(P[5], P[1]); barre(P[1], P[3]); barre(P[4], P[6]); barre(P[5], P[7]);
  A.boite(0, .5, -.02, .8, .08, .24, "#C98E58", {haut: "#E0AC74"}); [-.3, .3].forEach(x => A.boite(x, .2, -.02, .07, .33, .17, "#A96C3E", {b: .01}));
  [-1, 1].forEach(s => [[.8, .72, .64], [.72, .64, .74], [.9, .62, .6], [.79, .56, .73]].forEach(([x, y, z], i) => { A.boule(s * x, y, z, .075, i % 2 ? "#FF5FA0" : "#FF85B8", {n: 0, haut: "#FFB3D2"}); }));
  // the domed roof in gores, its scalloped valance
  const y0 = 1.76, H = 1.02, dome = (a, t) => { const k = Math.cos(t * PI / 2) ** .82, [x, z] = el(a, k * 1.13); return [x, y0 + Math.sin(t * PI / 2) ** 1.06 * H, z]; };
  A.surface((u, v) => { const a = u * 2 * PI, p = dome(a, v * .985), i = Math.round(u * 48) % 4; if (i === 0) { p[0] *= .985; p[2] *= .985; } return p; }, 48, 7, (u, v) => { const i = Math.round(u * 48); return i % 4 === 0 ? "#F3A9CC" : Math.floor(i / 4) % 2 ? "#F98FBE" : "#FFAFD3"; });
  A.surface((u, v) => { const a = u * 2 * PI, [x, z] = el(a, 1.13 + (v ? .0 : .035)), i = Math.round(u * 72) % 3; return [x, y0 + (v ? .03 : -.12 - (i ? .07 : 0)), z]; }, 72, 1, (u, v) => Math.floor(Math.round(u * 72 - .5) / 3) % 2 ? "#FF9FCB" : "#EE79AF", {dos: "#E272A8"});
  A.geo(new THREE.TorusGeometry(1, .035, 5, 32), "#FFC3DE", {r: [PI / 2, 0, 0], e: [RX * 1.14, RZ * 1.14, 1], y: y0 + .02});
  A.tour(0, y0 + H - .03, 0, [[.2, 0], [.1, .07], [.05, .1]], 10, "#F6BA3F").boule(0, y0 + H + .13, 0, .125, "#F6BA3F", {n: 2, haut: "#FFE08A"}); A.tour(0, y0 + H + .22, 0, [[.05, 0], [0, .34]], 6, "#F6BA3F");
  A.dans({y: y0 + H + .62}, () => { const e = etoile(.2, 4, .3); A.forme(e, "#FFE27A", {z: -.025, ep: .05, b: .015, mat: "lueur"}); });
  // cherry trees behind, the fountain, the flowers
  [[-1.16, -.68, .44, 2.05], [1.2, -.72, .4, 1.95]].forEach(([x, z, r, y], k) => { A.cyl(x, 0, z, .08, y - .3, "#A5633E", {n: 6, b: 0});
    const B = [[x, y, z, r], [x - .2, y - .24, z + .05, r * .75], [x + .2, y - .22, z, r * .78], [x, y - .16, z + .16, r * .7]]; A.nuage(B, {bas: "#E070A8", base: "#F9A2CA", haut: "#FFD0E4"}, {n: 2});
    for (let i = 0; i < 9; i++) { const a = i * 2.4, s = surNuage(B, [Math.sin(a), .2 + (i % 3) * .4, Math.cos(a) * .8 + .3]); A.fleurette(s.p, s.n, .075, "#FFFFFF", "#FFD9EA"); } });
  A.dans({x: 1.18, z: .82}, () => { A.cyl(0, 0, 0, .17, .06, "#CFC6E4", {n: 10}).cyl(0, .05, 0, .06, .24, "#E6E0F2", {n: 8, b: 0}); A.tour(0, .27, 0, [[.05, 0], [.24, .07], [.29, .13], [.25, .14], [.2, .11], [0, .1]], 14, ["#CFC6E4", "#E6E0F2", "#F6F2FC", "#D6EEFB", "#74CCF6"]);
    A.tour(0, .38, 0, [[.23, 0], [0, .012]], 14, "#7FD2F8"); A.cyl(0, .38, 0, .022, .2, "#A6E4FF", {n: 6, b: 0}); for (let i = 0; i < 5; i++) { const a = i / 5 * 2 * PI; A.tube([[0, .57, 0], [Math.sin(a) * .09, .62, Math.cos(a) * .09], [Math.sin(a) * .18, .4, Math.cos(a) * .18]], .014, "#A6E4FF", {n: 4, seg: 5}); } });
  massif(A, -1.18, .84, .24, ["#FF7FBE", "#FFD54A", "#FFFFFF", "#B79CFF", "#FF7FBE"]);
}

/* ---------- l'Observatoire: a lilac tower, its dome open on the telescope ---------- */
function observatoire(A){
  const m = "#D3CCEC", f = "#B5ABD8", R = .86;
  A.tour(0, 0, 0, [[.99, 0], [.99, .15], [.95, .19], [0, .19]], 24, ["#A79DCB", "#C3BBE0", "#C3BBE0"]); 
  // the round wall: long wavy courses
  const p = [], c = []; for (let i = 0; i < 6; i++) { const y = .17 + i * .24; p.push([R, y], [R, y + .215], [R - .014, y + .22]); c.push(i % 2 ? "#DDD7F2" : "#D0C8EA", f, f); } p.push([R - .014, 1.62]);
  A.tour(0, 0, 0, p, 26, c);
  A.tour(0, 1.56, 0, [[R - .02, 0], [R + .12, .05], [R + .12, .19], [R + .06, .22], [0, .22]], 26, ["#7F73A8", "#A398CC", "#C3BBE0", "#C3BBE0"]);
  for (let i = 0; i < 12; i++) { const a = i / 12 * 2 * PI; A.tige([Math.sin(a) * .94, 1.76, Math.cos(a) * .94], [Math.sin(a) * .94, 1.93, Math.cos(a) * .94], .015, "#8E83B8", {n: 4, ouvert: true}); } A.anneau(0, 1.93, 0, .94, .018, "#A398CC", {n: 4, seg: 24, r: [PI / 2, 0, 0]});
  // the dome and its night slit, turned a little to the right
  const r = .85, y0 = 1.78, a0 = .16, fente = .19;
  A.surface((u, v) => { const a = u * 2 * PI, t = v * PI / 2, k = Math.cos(t); return [Math.sin(a) * r * k, y0 + Math.sin(t) * r * 1.02, Math.cos(a) * r * k]; }, 32, 8, u => u > .5 ? "#F1F4FF" : "#DCE3F8");
  A.dans({y: y0, r: [0, a0, 0]}, () => { const s = (w, q, c2, z0) => A.surface((u, v) => { const t = .02 + v * (PI / 2 + .25), x = (u - .5) * w, k = Math.sqrt(Math.max(0, q * q - x * x)); return [x, Math.sin(t) * k * 1.02, Math.cos(t) * k]; }, 2, 12, c2); s(fente * 2 + .1, r + .018, "#C3CAE8"); s(fente * 2, r + .036, "#3C2F78"); });
  A.dans({x: .1, y: y0 + .55, z: .6, r: [.2, 0, -.72], e: 1.22}, () => { A.cyl(0, -.12, 0, .1, .74, "#F5B94B", {n: 12, r2: .125, haut: "#FFD583"}); A.cyl(0, .6, 0, .155, .2, "#E09A2E", {n: 12, dessus: "#8FD2F4"}); A.anneau(0, .3, 0, .117, .018, "#E09A2E", {n: 4, seg: 12, r: [PI / 2, 0, 0]}); A.boule(0, -.12, 0, .135, "#8E83B8", {n: 1}); });
  A.dans({y: y0 + r * 1.02}, () => { A.tige([0, -.03, 0], [0, .16, 0], .025, "#A398CC", {n: 5}); A.forme(etoile(.24, 5, .52, 0, .34), "#FFD94E", {z: -.05, ep: .1, b: .03, mat: "lueur"}); });
  // door, star, round windows
  porte(A, 0, .19, R - .04, .56, 1.06, {cadre: "#3A2D74", c: "#51439A", planches: 4, marche: "#A79DCB"});
  A.forme(etoile(.105, 5, .5, 0, 1.44), "#FFD94E", {z: R - .01, ep: .035, b: .01});
  [-.62, .62].forEach(a => A.dans({r: [0, a, 0]}, () => A.dans({y: .98, z: R - .015}, () => { A.forme(rond(.13, 14), "#FFD968", {ep: .025, mat: "lueur"}); A.anneau(0, 0, .02, .135, .035, "#8E83B8", {n: 5, seg: 14}); A.boule(-.04, .045, .03, .028, "#FFF3BE", {n: 0, mat: "lueur"}); })));
}
export const MAISONS = {maison_dojo: dojo, maison_albion: albion, maison_germania: germania, maison_duche: duche, maison_jardin: jardin, maison_observatoire: observatoire};
