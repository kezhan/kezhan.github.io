/* Académia en 3D : la grande balance du marché, devant le château, et l'îlot du roi des grenouilles (les règles : js/jeu/epreuve_poids.js).
   À gauche, des sacs ; à droite, un poids de pierre et les poids de l'enfant. Le fléau penche du côté le plus lourd ; le panneau écrit la comparaison :
   > , < ou = . Quand les deux côtés sont égaux, des nénuphars montent de l'eau et mènent à l'îlot. */
import {THREE, melange, PI, piece} from "./batiment_outils.js";
import {plaque, ecrit, lesPoids} from "./batiment_monte.js";

export function balance(B){
  const E = epreuveDe(B.region); if (!E) return; const {G, T, poser} = B, or = "#F2BC3D", bleu = "#3E6FA8", cx = E.vue[0], cz = 44.2, Y = 2.55, L = 2.35;
  const viser = (w, h, d, x, y, z, t) => { const b = new THREE.Mesh(new THREE.BoxGeometry(w, h, d).translate(x, y, z), new THREE.MeshBasicMaterial({visible: false})); b.userData.avant = true; b.userData.tuile = t; G.add(b); B.sensible(b, ...t); };
  /* the foot, the post, the board above */
  poser(piece(A => {
    A.boite(cx, -.03, cz, 7.3, .1, 2.6, melange(T.pierre, "#ffffff", .25), {b: .04}).cyl(cx, .05, cz, .85, .2, T.pierre, {n: 24}).cyl(cx, .24, cz, .62, .16, T.or, {n: 24});
    A.tour(cx, .38, cz, [[.24, 0], [.15, .25], [.12, 1], [.17, 1.15], [.11, 1.35], [.12, 2.05], [.2, 2.12], [0, 2.3]], 18, [or, "#FFD978", or, "#FFE39A", or, or, or]);
    A.boite(cx, Y + .1, cz - .34, .16, .5, .1, T.bois, {b: .02}).boite(cx, Y + .5, cz - .34, 5, 1.06, .1, T.bois, {b: .05}); [-1, 1].forEach(s => A.boule(cx + s * 2.5, Y + 1.6, cz - .34, .13, or, {n: 1}));
    [[24.6, 45.4], [25.2, 46.3], [34.6, 45.2], [35.3, 46.6], [26.3, 49.1], [30.4, 49.4], [34.9, 48.8]].forEach(([x, z], i) => A.fleurette([x, .02, z], [0, 1, .3], .16, ["#FFFFFF", "#FFD54A", "#F7AFC9"][i % 3]));
  }));
  const mot = plaque(4.8, .9); mot.position.set(cx, Y + 1.03, cz - .27); G.add(mot);
  /* the beam, its needle, the two pans on their chains */
  const fleau = new THREE.Group(); fleau.position.set(cx, Y, cz + .16); G.add(fleau);
  fleau.add(piece(A => { A.tube([[-L, 0, 0], [-L * .5, .16, 0], [0, .07, 0], [L * .5, .16, 0], [L, 0, 0]], .085, or, {n: 9, seg: 30}).boule(0, .07, .02, .2, "#FFD978", {n: 2}).boule(0, .07, .19, .08, bleu, {n: 1}); [-1, 1].forEach(s => A.boule(s * L, 0, 0, .13, "#FFD978", {n: 1})); A.tour(0, .1, .02, [[.06, 0], [0, -.75]].reverse(), 6, "#DB4250"); }));
  const CORDE = 1.62, plats = [-1, 1].map(s => { const g = new THREE.Group(); G.add(g); g.add(piece(A => {
    A.tour(0, -CORDE, 0, [[0, -.1], [.75, -.08], [1.12, .06], [1.16, .12], [1.08, .1], [.7, 0], [0, 0]], 34, [or, or, "#FFE39A", "#FFD978", "#E7A92C", "#E7A92C"]);
    for (let i = 0; i < 4; i++) { const a = PI / 4 + i * PI / 2; A.tige([0, 0, 0], [Math.cos(a) * 1.08, -CORDE + .1, Math.sin(a) * 1.08], .018, "#8A8FA8", {n: 5}); } })); return {g, s}; });
  /* the sacks of the left, the stone weight of the right: each with its number */
  const charge = sac => { const g = new THREE.Group(), p = plaque(.62, .46); g.add(piece(A => sac ? A.tour(0, 0, 0, [[.32, 0], [.4, .12], [.36, .42], [.14, .58], [.2, .7], [0, .66]], 16, ["#C99A5E", "#DDB47A", "#DDB47A", "#B07F45", "#E8C795"]).anneau(0, .58, 0, .14, .035, T.rouge, {seg: 14, r: [PI / 2, 0, 0]}) : A.boite(0, 0, 0, .74, .56, .6, "#8E8AA8", {b: .08, haut: "#B5B0CB"}).anneau(0, .62, 0, .12, .04, "#5F5A7C", {seg: 14}))); p.position.set(0, .3, sac ? .42 : .34); p.rotation.x = -.3; g.add(p); G.add(g); return {g, p}; };
  const sacs = [charge(1), charge(1)], pierre = charge(0);
  viser(2.6, 2.1, 1.6, cx - L, 1.1, cz + .16, E.autre); viser(2.6, 2.1, 1.6, cx + L, 1.1, cz + .16, E.dalle);
  const poids = lesPoids(B, E); E.places.forEach(([x, y]) => { viser(.96, 1, 1, x + .5, .45, y + .5, [x, y]); poser(piece(A => A.cyl(x + .5, -.02, y + .5, .44, .06, T.pierre, {n: 18}))); });
  /* the islet: its grass, its reeds, the frog king on his stone; the lily pads that lead there */
  const [x0, x1, z0, z1] = E.haut, ix = (x0 + x1) / 2, iz = (z0 + z1) / 2;
  poser(piece(A => {
    A.tour(ix, -1.4, iz, [[1.75, 0], [1.72, .9], [1.6, 1.28], [1.45, 1.38], [0, 1.38]], 28, ["#B79A78", "#D8BE93", "#7DBD60", "#8FCB6E"]);
    [[-1.2, -.5], [-1, -.8], [1.15, -.6], [1.3, -.2]].forEach(([a, b], i) => { A.tige([ix + a, -.1, iz + b], [ix + a * 1.05, 1 + i % 2 * .3, iz + b], .025, "#4E9A4C", {n: 5}).cyl(ix + a * 1.05, .85 + i % 2 * .3, iz + b, .06, .3, "#8A5A3C", {n: 7}); });
    [[-.9, .5, "#FFFFFF"], [.95, .55, "#F7AFC9"], [-1.15, .1, "#FFD54A"]].forEach(([a, b, c]) => A.fleurette([ix + a, .05, iz + b], [0, 1, .3], .16, c)); A.cyl(E.cloche[0] + .5, -.03, E.cloche[1] + .5, .52, .3, T.pierre, {n: 14}).cyl(E.cloche[0] + .5, .26, E.cloche[1] + .5, .46, .06, T.rouge, {n: 14});
  }));
  const roi = new THREE.Group(); roi.position.set(E.cloche[0] + .5, .32, E.cloche[1] + .5); roi.add(piece(A => {
    const v = "#5DB85A", c = "#8FDB7E", n = "#2B2733"; A.boule(0, .3, 0, [.38, .32, .34], v, {n: 2, haut: c}).boule(0, .26, .14, [.27, .24, .24], "#F3F7D0", {n: 2}).boule(0, .66, .06, [.36, .25, .29], v, {n: 2, haut: c}); [-1, 1].forEach(s => { A.boule(s * .19, .87, .12, .125, v, {n: 2, haut: c}).boule(s * .19, .885, .19, .085, "#FFFFFF", {n: 2}).boule(s * .185, .885, .26, .045, n, {n: 1}).boule(s * .36, .14, .1, [.15, .13, .28], v, {n: 1, haut: c}).boule(s * .3, .05, .34, [.16, .05, .14], c, {n: 1}).boule(s * .24, .62, .27, [.05, .035, .03], "#F5A3A8", {n: 1}); });
    A.tube([[-.19, .62, .3], [0, .555, .35], [.19, .62, .3]], .018, "#2E6B33", {n: 5, seg: 10}).cyl(0, .9, 0, .15, .09, or, {n: 12}); for (let i = 0; i < 5; i++) { const a = i * PI * .4; A.tour(Math.sin(a) * .13, .98, Math.cos(a) * .13, [[.05, 0], [0, .13]], 5, "#FFE08A"); } })); G.add(roi); viser(1.3, 1.6, 1.1, roi.position.x, .8, roi.position.z, [E.cloche[0], E.cloche[1]]);
  const feuilles = [0, 1].map(i => { const g = piece(A => { A.tour(0, -.1, 0, [[0, 0], [.55, .02], [.66, .1], [.6, .1], [0, .07]], 22, ["#3F9448", "#57B25A", "#A5E08C", "#6CC366"]).tour(-.38, 0, -.3, [[0, 0], [.12, .06], [.05, .16], [0, .1]], 7, i ? "#F7AFC9" : "#FFFFFF"); }); g.position.set(E.monte[0] + .5, -.7, E.monte[2] + .5 + i * 1.02); G.add(g); return {g, k: 0}; });
  B.sols.push([ix - 1.4, ix + 1.4, z0 - .3, z1 + .1, () => 0], [E.monte[0] - .1, E.monte[1] + .1, E.monte[2], E.monte[3], () => 0]);
  let pente = 0, vit = 0;
  B.suivre(o => {
    const s = suiviPoids(B.region), petit = s.niv <= 1, n = sommePoids(), sur = POIDS.l.filter(p => p.sur).sort((a, b) => a.rang - b.rang), g = POIDS.gauche.reduce((a, b) => a + b, 0);
    // the beam: it leans by what is missing, swings a little, comes to rest
    const but = n === POIDS.but ? 0 : Math.sign(POIDS.but - n) * (.09 + .15 * Math.min(1, Math.abs(POIDS.but - n) / Math.max(1, g) * 1.6)); if (o.calme) { pente = but; vit = 0; } else { const d = Math.min(.04, o.dt); vit += ((but - pente) * 38 - vit * 5) * d; pente += vit * d; } fleau.rotation.z = pente;
    plats.forEach(({g, s}) => { g.position.set(cx + s * L * Math.cos(pente), Y + s * L * Math.sin(pente), cz + .16); }); const [pg, pd] = plats.map(p => p.g.position), y = -CORDE + .02;
    sacs.forEach((c, i) => { const v = POIDS.gauche[i], deux = POIDS.gauche.length > 1; c.g.visible = v !== undefined; if (!c.g.visible) return; c.g.position.set(pg.x + (deux ? (i ? .47 : -.47) : 0), pg.y + y, pg.z + .12); c.g.scale.setScalar(deux ? 1 : 1.25); marque(c.p, v, petit, "#C98A2E"); });
    pierre.g.visible = !!POIDS.fixe; if (POIDS.fixe) { pierre.g.position.set(pd.x - (sur.length ? .62 : 0), pd.y + y, pd.z + (sur.length > 1 ? -.25 : .1)); pierre.g.scale.setScalar(sur.length ? .85 : 1); marque(pierre.p, POIDS.fixe, petit, "#5F5A7C"); }
    poids(o, sur, petit, (r, m) => { const pas = Math.min(.66, 1.25 / Math.max(1, m)); return [pd.x + (POIDS.fixe ? .32 : 0) + (r - (m - 1) / 2) * pas, pd.y + y, pd.z + (m > 2 ? (r % 2 ? -.15 : .3) : .22)]; }, .9);
    feuilles.forEach((f, i) => { f.k = o.va(f.k, s.juste ? 1 : 0, 2.6 - i * -.6); f.g.position.y = -1 + f.k * 1.02 + (o.calme ? 0 : Math.sin(o.t * 1.8 + i * 2) * .015); f.g.visible = f.k > .02; });
    const d = POIDS.dong ? (performance.now() - POIDS.dong) / 1000 : 9, saut = o.calme || d > 1.8 ? 0 : Math.abs(Math.sin(d * PI / .6)); roi.position.y = .32 + saut * .7; const r = o.calme ? 0 : Math.max(0, Math.sin(o.t * 1.3)) * .03; roi.scale.set(1 + r, 1 - r + saut * .08, 1 + r);
    const [a, signe, b] = ecritureBalance(); mot.ecrire([a, signe, b].join("|"), (c, l, h) => { const j = signe === "=" && s.juste; c.fillStyle = j ? "#DDF5D8" : "#FFF8E8"; c.beginPath(); c.roundRect(3, 3, l - 6, h - 6, 16); c.fill(); ecrit(c, a, l * .23, h * .54, h * .7, l * .4, "#1D2342"); ecrit(c, signe, l / 2, h * .52, h * .86, l * .14, j ? "#1F7A3E" : "#C2432B"); ecrit(c, b, l * .77, h * .54, h * .7, l * .4, "#1D2342"); });
  });
}
function marque(p, v, petit, c){ p.ecrire(v + "|" + petit, (g, l, h) => { g.fillStyle = "#FFFFFF"; g.beginPath(); g.roundRect(3, 3, l - 6, h - 6, 12); g.fill(); const pt = petit && v <= 10; ecrit(g, nombrePoids(v), l / 2, h * (pt ? .37 : .55), h * (pt ? .68 : .86), l - 12, "#1D2342"); if (pt) for (let j = 0; j < v; j++) { g.fillStyle = c; g.beginPath(); g.arc(l / 2 + (j - (v - 1) / 2) * Math.min(9, 66 / v), h * .84, 3.4, 0, 7); g.fill(); } }); }
