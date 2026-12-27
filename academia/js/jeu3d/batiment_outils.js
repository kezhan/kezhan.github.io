/* Académia en 3D : ce que partagent les grands bâtiments (batiment3d.js) : murs, planchers, coffres, leviers, porte du chef, plantes.
   Coffres, tonneaux, caisses, livres : KayKit Dungeon, de Kay Lousberg, CC0 (assets/3d/salle_*.glb). Le reste est fait ici. */
import {THREE, charger} from "./commun3d.js";
import {Atelier, melange, etoile, rond, hasard3D, PI} from "./decor3d_outils.js";
export {THREE, Atelier, melange, etoile, rond, hasard3D, PI};

export const V = (x, y, z) => new THREE.Vector3(x, y, z);
export const lisser = (a, b, v, dt) => a + (b - a) * (1 - Math.exp(-v * dt));
// a piece of its own: what fn puts in a workshop, as a group ready to move
export function piece(fn, o = {}){
  const A = new Atelier(); fn(A); const g = new THREE.Group();
  A.fin({ombre: o.ombre || 0}).forEach(p => { const m = new THREE.Mesh(p.geometrie, p.matiere); m.name = p.sorte; m.castShadow = p.sorte === "mat" && o.jette !== false; m.receiveShadow = p.sorte === "mat"; if (p.sorte === "clair") m.renderOrder = 2; g.add(m); });
  return g;
}
// a sculpted model, its one picture shared by all of them
let image = null;
export async function modele(nom, x, y, z, e, r = 0){
  const o = (await charger("salle_" + nom)).scene.clone(true); o.position.set(x, y, z); o.rotation.y = r; o.scale.setScalar(e);
  o.traverse(m => { if (!m.isMesh) return; image = image || m.material; m.material = image; m.castShadow = m.receiveShadow = true; });
  return o;
}

/* ---------- the walls: seen from +z, the foot at 0, from x = 0 to l ---------- */
export function mur(A, T, l, h, o = {}){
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
export function portique(A, T, x, w, h){
  [-1, 1].forEach(s => { A.boite(x + s * (w / 2 + .14), 0, .05, .3, h, .62, T.vif, {b: .04}); A.boite(x + s * (w / 2 + .14), 0, .05, .42, .26, .74, "#4A4159", {b: .03}); });
  A.boite(x, h, .05, w + 1.3, .26, .66, T.vif, {b: .05, haut: melange(T.vif, "#ffffff", .2)}).boite(x, h - .42, .05, w + .5, .16, .4, T.vif, {b: .03});
}
export function planches(A, T, x0, x1, z0, z1, y, ep){
  A.boite((x0 + x1) / 2, y - ep, (z0 + z1) / 2, x1 - x0, ep - .06, z1 - z0, melange(T.bois, T.planche[1], .35), {b: 0});
  const H = hasard3D(Math.round(x0 * 7 + z0 * 13)); let n = 0;
  for (let z = z0; z < z1 - .01; z += .5, n++) { let x = x0, c = 0; const pas = 2.7; while (x < x1 - .01) { const f = Math.min(x1, x + (c++ ? pas : pas * (.4 + (n % 3) * .3))); A.boite((x + f) / 2, y - .07, z + .25, f - x - .025, .07, .475, T.planche[Math.floor(H() * 3)], {b: 0}); x = f; } }
}
export function natte(A, T, x0, x1, z0, z1, y){
  A.boite((x0 + x1) / 2, y, (z0 + z1) / 2, x1 - x0, .035, z1 - z0, T.bord, {b: .01});
  const n = Math.round((x1 - x0) / 2), p = (x1 - x0) / n;
  for (let i = 0; i < n; i++) for (let k = 0; k < 2; k++) { const d = (z1 - z0) / 2; A.boite(x0 + (i + .5) * p, y + .02, z0 + (k + .5) * d, p - .14, .03, d - .14, (i + k) % 2 ? T.natte : melange(T.natte, "#ffffff", .16), {b: .008}); }
}
export function lanterne(A, x, y, z, e = 1){
  A.dans({x, y, z, e}, () => { const g = "#B4ADC6";
    A.boite(0, 0, 0, .62, .18, .62, "#9D95B2").cyl(0, .18, 0, .15, .72, g, {n: 8}).boite(0, .88, 0, .54, .13, .54, g).boite(0, 1.01, 0, .36, .34, .36, "#FFD95E", {b: 0, mat: "lueur"});
    [[-1, -1], [1, -1], [-1, 1], [1, 1]].forEach(([a, b]) => A.boite(a * .185, 1.01, b * .185, .07, .34, .07, g, {b: 0}));
    A.tour(0, 1.34, 0, [[.06, -.02], [.52, -.06], [.5, .04], [.24, .15], [.1, .26]], 8, [g, g, "#C9C3D8"]).boule(0, 1.66, 0, .09, "#C9C3D8"); });
}
export function cerisier(A, x, y, z, e = 1){
  A.dans({x, y, z, e}, () => {
    A.cyl(0, 0, 0, .62, .34, "#8E8AA8", {n: 10}).cyl(0, .3, 0, .5, .08, "#6FBF5B", {n: 10});
    A.tube([[0, .3, 0], [.08, .9, .02], [-.06, 1.4, 0], [.05, 1.9, 0]], .13, "#7B4B3A", {n: 7, seg: 8});
    A.tige([-.03, 1.25, 0], [-.55, 1.85, .1], .07, "#7B4B3A").tige([0, 1.45, 0], [.55, 1.95, -.05], .07, "#7B4B3A");
    A.nuage([[0, 2.35, 0, .72], [-.62, 2.05, .1, .5], [.62, 2.1, 0, .52], [.1, 2.1, .45, .48], [-.1, 2.15, -.42, .46]], {bas: "#E889AE", base: "#F7AFC9", haut: "#FFE0EB"}, {n: 1}); });
}
export const bambou = (A, x, y, z) => A.dans({x, y, z}, () => {
  A.cyl(0, 0, 0, .42, .36, "#4A5388", {n: 10, r2: .46});
  [[-.18, 2.3, .05], [.05, 2.8, -.1], [.22, 2, .1], [-.02, 1.6, .22]].forEach(([a, h, c]) => { for (let k = 0; k < h / .4; k++) A.cyl(a, .3 + k * .4, c, .065, .385, k % 2 ? "#6DBB57" : "#7FCB63", {n: 7}); [0, 1, 2].forEach(k => A.boule(a + Math.sin(k * 2 + h) * .22, h - k * .3 + .3, c + Math.cos(k * 2 + h) * .22, [.24, .05, .1], "#55A84A", {n: 1, haut: "#96DB74", r: [0, k * 1.4, .4]})); });
});

// a rail with its posts, from one point to the other
export const rampe = (A, T, x0, z0, x1, z1, y) => { const l = Math.hypot(x1 - x0, z1 - z0), n = Math.max(1, Math.round(l / 1.1)); for (let i = 0; i <= n; i++) A.boite(x0 + (x1 - x0) * i / n, y, z0 + (z1 - z0) * i / n, .13, .74, .13, T.bois, {b: .02}); [.34, .68].forEach(h => A.boite((x0 + x1) / 2, y + h, (z0 + z1) / 2, x1 === x0 ? .1 : l, .09, x1 === x0 ? l : .1, h > .5 ? T.vif : T.boisClair, {b: .02})); };

/* ---------- what opens: made once for every building. B is the building being made (batiment3d.js) ---------- */
export async function coffre(B, id, nom, x, z, y, e, r = 0){
  const q = passage(id, B.region), g = await modele(nom, x, y, z, e, r); let c = null; g.traverse(m => { if (/lid/.test(m.name) && !c) c = m; }); B.poser(g); B.sensible(g, q.x, q.y);
  let k = 0; B.suivre(o => { k = o.va(k, B.part(id) >= 1 ? 1 : 0, 4); if (c) c.rotation.x = -k * 1.9; });
}
export function levier(B, id, x, z, y, couleur){
  const q = passage(id, B.region), g = new THREE.Group(), b = new THREE.Group(); g.position.set(x, y, z);
  g.add(piece(A => { A.boite(0, 0, 0, .95, .32, .75, "#6A6488", {b: .05, haut: "#A9A3BE"}); A.boite(0, .3, 0, .5, .08, .14, "#2B2733", {b: 0}); })); b.position.y = .32;
  b.add(piece(A => A.tige([0, 0, 0], [0, 1.05, 0], .07, "#C9C3D8", {n: 8}).boule(0, 1.12, 0, .2, couleur, {n: "s"}))); g.add(b); B.poser(g); B.sensible(g, q.x, q.y);
  let k = 0; B.suivre(o => { k = o.va(k, B.part(id) >= 1 ? 1 : 0, 6); b.rotation.z = .65 - k * 1.3; });
}
// steps that rise out of the ground, one answer after the other: from y0 up to y1, the first one at z, going away
export function marches(B, id, x, z, prof, y0, y1, larg, faire){
  const n = 6, p = prof / n, l = Array.from({length: n}, (_, i) => { const h = (i + 1) * (y1 - y0) / n, g = piece(A => faire(A, h, p, larg, i)); g.position.set(x, y0, z - (i + .5) * p); B.poser(g); return {g, h, k: 0}; });
  B.suivre(o => l.forEach((d, i) => { d.k = o.va(d.k, i < Math.round(B.part(id) * n) ? 1 : 0, 1.6 + (i % 3) * .5); d.g.position.y = y0 - (1 - d.k) * (d.h + .1); d.g.visible = d.k > .01; }));
}
// a passage answers all over, even between two bars; once open, the finger goes through
export function plein(B, parent, id, w, h, d, x, y, z){
  const q = passage(id, B.region), b = new THREE.Mesh(new THREE.BoxGeometry(w, h, d).translate(x, y, z), new THREE.MeshBasicMaterial({visible: false})); parent.add(b); B.sensible(b, q.x, q.y + q.h - 1);
  B.suivre(() => { if (B.part(id) >= 1) b.layers.disableAll(); else b.layers.enable(0); });
}
// the chief's door: its mist, or its light
export function porteChef(B, parent, x, z, y = 0){
  const l = [["#8D6CF0", "#5B3FB8"], ["#FFE9A0", "#FFC95E"]].map(([a, b], i) => { const g = piece(A => { A.dans({x, y, z}, () => {
    A.forme([[-1.05, 0], [-1.05, 1.5], [-.8, 2.05], [0, 2.4], [.8, 2.05], [1.05, 1.5], [1.05, 0]], "#6A6488", {ep: .22, b: .03}); A.surface((u, v) => [(u - .5) * 1.5, v * (1.95 - Math.abs(u - .5) * 1.1), .24], 8, 4, (u, v) => melange(b, a, v), {mat: "lueur"});
    if (!i) [[-.4, .5], [.1, 1], [.35, .4], [-.15, 1.4]].forEach(([x, y]) => A.boule(x, y, .26, [.32, .12, .05], "#B7A2F6", {n: 1, mat: "lueur"})); A.boite(0, 0, .35, 2.1, .1, .5, "#8E8AA8"); }); }, {jette: false}); parent.add(g); B.sensible(g, 26, 24); return g; });
  B.suivre(o => { l[0].visible = !o.ouverte; l[1].visible = o.ouverte; });
}
// the prizes of the great chest, one more for each tour
export function prix(B, faire){ const l = CEINTURES.map(([, c], i) => { const g = faire(i, c); g.visible = false; B.poser(g); return g; }); B.suivre(() => { const n = ceintures(B.region); l.forEach((g, i) => { g.visible = i < n; }); }); }
// water that breathes
export function eau(B, x, z, w, d, y, couleur = "#52C3E8", o = {}){
  const e = new THREE.Mesh(new THREE.PlaneGeometry(w, d, Math.min(48, Math.round(w * 1.5)), Math.min(32, Math.round(d * 1.5))), new THREE.MeshLambertMaterial({color: couleur, transparent: true, opacity: o.opacite || .78})); e.rotation.x = -PI / 2; e.position.set(x, y, z); e.receiveShadow = true; e.name = "clair"; B.poser(e);
  B.suivre(q => { if (q.calme) return; const p = e.geometry.attributes.position; for (let i = 0; i < p.count; i++) p.setZ(i, Math.sin(p.getX(i) * 1.7 + q.t * 1.6) * .035 * (o.houle || 1) + Math.cos(p.getY(i) * 2.3 + q.t * 1.2) * .03 * (o.houle || 1)); p.needsUpdate = true; }); return e;
}
