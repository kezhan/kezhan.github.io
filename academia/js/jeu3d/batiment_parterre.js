/* Académia en 3D : le parterre du hérisson, au Jardin (les règles : js/jeu/epreuve_poids.js, parterre: true).
   Un talus de terre où l'on plante des rangées de fleurs, toutes pareilles : les boutons ajoutent ou enlèvent une rangée, une fleur à chaque rangée,
   ou font tourner le parterre (3 rangées de 4, 4 rangées de 3 : autant de fleurs). Au bout de chaque rangée, le compte jusque-là (4, 8, 12).
   Juste, une marguerite géante pousse, et porte le héros sur la butte du hérisson. */
import {THREE, melange, PI, piece} from "./batiment_outils.js";
import {plaque, ecrit} from "./batiment_monte.js";

export function parterre(B){
  const E = epreuveDe(B.region); if (!E) return; const {G, T, poser} = B, H = E.h, AV = "#2F7FD6", AR = "#F0813A", TV = "#8D6CD8", OR = "#F6C445", TERRE = "#8A5A3E", VE = "#5BB061", blanc = "#FFFFFF", L = 7, P = 2.95, X = 24.2, PENTE = .5, tx = 28.1, ty = 2.6, tz = 41.75, TAU = PI * 2;
  const TONS = ["#FF7FB6", "#FFD54A", "#FFFFFF", "#B79CFF", "#FF9A5C"].map(c => new THREE.Color(c));
  const viser = (w, h, d, x, y, z, t) => { const b = new THREE.Mesh(new THREE.BoxGeometry(w, h, d).translate(x, y, z), new THREE.MeshBasicMaterial({visible: false})); b.userData.avant = true; b.userData.tuile = t; G.add(b); B.sensible(b, ...t); return b; };
  /* the bank of earth, leaning towards the one who plants, its wooden edge; the board behind */
  const talus = new THREE.Group(); talus.position.set(X, .3, 44.7); talus.rotation.x = PENTE; G.add(talus);
  talus.add(piece(A => { const w = L + 1.15; A.boite(w / 2 - .1, -1.75, -P / 2, w, 1.75, P + .1, TERRE, {b: .04, haut: "#A06D4C"}); [[w / 2 - .1, .1, w + .24, .16], [w / 2 - .1, -P - .1, w + .24, .16]].forEach(([x, z, l, e]) => A.boite(x, -1.7, z, l, 1.8, e, T.boisClair, {b: .04})); [-.16, w - .04].forEach(x => A.boite(x, -1.7, -P / 2, .16, 1.8, P + .3, T.boisClair, {b: .04})); A.boite(L + .5, 0, -P / 2, .92, .03, P, "#F6E2C6", {b: .01}); }));
  poser(piece(A => {
    [-2.9, 2.9].forEach(s => A.cyl(tx + s, 0, tz - .1, .17, .2, T.pierre, {n: 12}).cyl(tx + s, .1, tz - .1, .09, 3.6, blanc, {n: 10}).boule(tx + s, 3.8, tz - .1, .17, T.vif, {n: 2})); A.dans({x: tx, y: ty, z: tz - .05, r: [-.24, 0, 0]}, () => A.boite(0, -.92, 0, 6, 1.84, .12, T.vif, {b: .05}));
    E.places.forEach(([x, y]) => A.cyl(x + .5, -.01, y + .5, .76, .12, T.pierre, {n: 26}).cyl(x + .5, .1, y + .5, .63, .14, "#8A5A3E", {n: 26}));
  }));
  viser(8.2, 1.9, 2.4, X + 4, .95, 43.4, E.dalle); viser(6.1, 2, .7, tx, ty, tz, E.dalle);
  const mot = plaque(5.8, 1.62); mot.position.set(tx, ty + .02, tz + .07); mot.rotation.x = -.24; G.add(mot);
  const comptes = plaque(.86, P, 150); comptes.rotation.x = -PI / 2; comptes.position.set(L + .5, .05, -P / 2); talus.add(comptes);
  /* a hundred flowers at most, in one drawing for the petals (a colour each row), one for the leaves and the hearts; the holes that wait; the fence */
  const lot = (fn, n) => { const m = piece(fn).children.find(q => q.name === "mat"), i = new THREE.InstancedMesh(m.geometry, m.material, n); i.frustumCulled = false; i.castShadow = false; i.count = n; talus.add(i); return i; }, O = new THREE.Object3D();
  const petales = lot(A => { for (let i = 0; i < 6; i++) { const a = i * TAU / 6; A.boule(Math.cos(a) * .27, .5, Math.sin(a) * .27, [.24, .07, .17], blanc, {n: 1, r: [0, -a, 0]}); } }, 100), tiges = lot(A => A.cyl(0, 0, 0, .045, .5, VE, {n: 5}).boule(.16, .13, 0, [.17, .06, .1], VE, {n: 1}).boule(-.16, .13, 0, [.17, .06, .1], "#7CCB6A", {n: 1}).boule(0, .56, 0, [.15, .1, .15], "#F2A93B", {n: 1, haut: "#FFE27A"}), 100);
  const trous = lot(A => A.boule(0, 0, 0, [.2, .035, .2], "#6B432D", {n: 1}), 100), haies = lot(A => { [-.3, 0, .3].forEach(x => A.boite(x, 0, 0, .15, .5, .08, blanc, {b: .02})); A.boite(0, .2, 0, .98, .09, .06, "#E3EAF5", {b: 0}); }, 40);
  /* the five buttons: a row less, a row more, turn, a flower less in each row, a flower more */
  const boutons = E.places.map(([x, y], i) => { const g = new THREE.Group(), p = plaque(1.04, .84), k = i === 2 ? TV : i === 0 || i === 3 ? AR : AV; g.add(piece(A => A.tour(0, 0, 0, [[.55, 0], [.55, .2], [.48, .27], [0, .28]], 28, [melange(k, "#1D2342", .25), k, melange(k, blanc, .22), melange(k, blanc, .22)]))); p.rotation.x = -PI / 2 + .3; p.position.set(0, .44, .02); g.add(p); g.position.set(x + .5, .2, y + .5); G.add(g); viser(1.5, .9, 1.4, x + .5, .4, y + .5, [x, y]);
    p.ecrire("b", (g, l, h) => { g.fillStyle = blanc; g.beginPath(); g.ellipse(l / 2, h / 2, l / 2 - 3, h / 2 - 3, 0, 0, 7); g.fill();
      if (i === 2) { g.strokeStyle = TV; g.lineWidth = 9; g.beginPath(); g.arc(l / 2, h * .38, h * .2, -.4, 4.6); g.stroke(); g.fillStyle = TV; g.beginPath(); g.moveTo(l / 2 + 22, h * .17); g.lineTo(l / 2 - 5, h * .05); g.lineTo(l / 2 - 5, h * .33); g.fill(); }
      else { ecrit(g, i === 0 || i === 3 ? "−" : "+", l * .27, h * .42, h * .6, l, "#1D2342"); g.fillStyle = k; for (let q = -1; q < 2; q++) { g.beginPath(); g.arc(l * .63 + (i < 2 ? q * l * .13 : 0), h * .38 + (i < 2 ? 0 : q * h * .17), l * .055, 0, 7); g.fill(); } }
      ecrit(g, i === 2 ? "tourner" : i < 2 ? "rangée" : "par rangée", l / 2, h * .75, h * .25, l * .82, "#1D2342"); });
    return {g, i, y: .2}; });
  /* the knoll of the hedgehog, and its giant daisy */
  const [x0, x1, z0, z1] = E.haut, [a0, a1, c0, c1] = E.monte, mx = (a0 + a1) / 2, mz = (c0 + c1) / 2;
  poser(piece(A => {
    A.boite((x0 + x1) / 2, 0, (z0 + z1) / 2, x1 - x0, H - .12, z1 - z0 - .04, "#A8744F", {b: .14, haut: "#C08A62"}).boite((x0 + x1) / 2, H - .16, (z0 + z1) / 2, x1 - x0 + .1, .15, z1 - z0 + .04, "#8ED06E", {b: .06});
    for (let i = 0; i < 9; i++) A.boule(x0 + .1 + i * .36, H - .14, z1 + .02, [.24, .2 + (i % 3) * .07, .12], i % 2 ? VE : "#7CCB6A", {n: 1}); [[33.2, .5], [34, .95], [34.9, .45], [35.6, 1]].forEach(([x, y], i) => A.boule(x, y, z1, [.2, .14, .08], ["#C99A74", "#8F6040"][i % 2], {n: 1}));
    [[33.3, 42.3, T.rose], [34, 42.2, "#FFD54A"], [35.75, 43.6, "#B79CFF"]].forEach(([x, z, c]) => A.boule(x, H + .06, z, [.22, .1, .16], VE, {n: 1}).fleurette([x, H + .26, z], [0, 1, .6], .2, c, c === "#FFD54A" ? blanc : "#FFD54A"));
    // tulips and a mushroom at its side
    [[35.45, 44.4, "#F0596E"], [35.75, 44.9, "#FFD54A"], [35.4, 45.4, T.rose], [35.8, 45.8, "#B79CFF"]].forEach(([x, z, c]) => A.cyl(x, 0, z, .04, .5, VE, {n: 5}).boule(x, .6, z, [.15, .2, .15], c, {n: 1, haut: melange(c, blanc, .35)}).boule(x + .1, .18, z, [.05, .2, .1], VE, {n: 1, r: [0, 0, -.5]}));
    A.cyl(36.75, 0, 43.4, .3, .8, "#FFF3DF", {n: 14}).tour(36.75, .72, 43.4, [[.3, -.06], [.86, 0], [.78, .32], [.42, .62], [0, .72]], 22, ["#FFE1C8", "#F0596E", "#F0596E", "#FF7F8E", "#FF7F8E"]); [[.4, .4, .5], [-.35, .5, .42], [.05, .64, .3]].forEach(([x, y, z]) => A.boule(36.75 + x, .72 + y, 43.4 + z, [.12, .1, .07], blanc, {n: 1}));
  }));
  const tige = piece(A => A.cyl(0, 0, 0, .17, 1, VE, {n: 12})), feuilles = piece(A => [-1, 1].forEach(s => A.boule(s * .55, .1, .1, [.52, .05, .26], VE, {n: 2, haut: "#8ED06E", r: [0, 0, s * .28]}))), tete = new THREE.Group(); [tige, feuilles, tete].forEach(o => { o.position.set(mx, 0, mz); G.add(o); });
  tete.add(piece(A => { for (let i = 0; i < 12; i++) { const a = i * TAU / 12; A.boule(Math.cos(a) * .74, -.07 - (i % 2) * .03, Math.sin(a) * .74, [.42, .07, .22], blanc, {n: 2, r: [0, -a, 0], haut: i % 2 ? "#FFF4FA" : blanc}); } A.tour(0, -.12, 0, [[.56, 0], [.6, .08], [.5, .15], [0, .17]], 26, ["#E89A2C", "#F6B93B", "#FFD54A", "#FFE27A"]); for (let i = 0; i < 14; i++) { const a = i * 2.4, r = .1 + i * .03; A.boule(Math.cos(a) * r, .045, Math.sin(a) * r, [.05, .02, .05], "#F2A93B", {n: 0}); } }));
  B.sols.push([x0 - .3, x1 + .3, z0 - .3, z1, () => H], [a0, a1, c0, c1, () => POIDS.h]);
  /* the hedgehog, a gardener: a straw hat, a watering can */
  const he = new THREE.Group(); he.position.set(E.cloche[0] + .5, H, E.cloche[1] + .55); he.rotation.y = -.45; G.add(he); const co = new THREE.Group(); he.add(co); const b1 = "#7A5238", b2 = "#B98A5E", cr = "#F6DFBD", noir = "#2B2733";
  co.add(piece(A => {
    A.boule(0, .42, 0, [.36, .42, .32], b2, {n: 3}).boule(0, .38, .13, [.26, .33, .24], cr, {n: 2}).boule(0, .9, .06, [.31, .28, .28], cr, {n: 3}); A.boule(0, .85, .34, [.11, .09, .14], cr, {n: 2}).boule(0, .88, .48, .052, noir, {n: 2});
    // the quills: small cones all over the back
    for (let j = 0; j < 7; j++) for (let i = 0; i < 9; i++) { const a = PI * .06 + (i + (j % 2) * .5) / 9 * PI * .94, y = .2 + j * .145, r = .33 + Math.sin(j / 6 * PI) * .06, x = Math.cos(a) * r, z = -Math.sin(a) * r * .9 + .02; A.tige([x * .8, y, z * .8], [x * 1.42, y + .1, z * 1.42 - .03], .06, (i + j) % 2 ? b1 : "#96694A", {n: 5, r1: .008}); }
    [-1, 1].forEach(s => A.boule(s * .13, .97, .3, .043, noir, {n: 2}).boule(s * .12, .99, .335, .015, blanc, {n: 1}).boule(s * .2, .87, .27, [.06, .04, .03], "#FFB3B8", {n: 1}).boule(s * .27, 1.1, .08, [.09, .1, .05], b2, {n: 2}).boule(s * .15, .05, .14, [.12, .07, .18], b2, {n: 2}));
    A.cyl(0, 1.13, .02, .46, .04, "#F2CF7C", {n: 24}).tour(0, 1.15, .02, [[.29, 0], [.27, .17], [.2, .23], [0, .25]], 22, "#F7DC97").cyl(0, 1.16, .02, .3, .06, T.vif, {n: 22}); A.fleurette([.2, 1.22, .26], [.4, .3, 1], .09, blanc);
  }));
  const bras = [-1, 1].map(s => { const g = new THREE.Group(); g.position.set(s * .31, .6, .08); g.add(piece(A => { A.boule(s * .03, -.11, .05, [.075, .17, .075], b2, {n: 2}); if (s < 0) { A.cyl(-.06, -.5, .16, .15, .24, "#4FB4EE", {n: 16}).tige([.0, -.44, .26], [.02, -.24, .5], .035, "#4FB4EE", {n: 6}).cyl(.02, -.25, .5, .07, .04, "#8FD9F7", {n: 10}); A.anneau(-.06, -.2, .16, .1, .02, "#2F7FD6", {n: 5, seg: 14}); } })); co.add(g); return {g, s}; }); viser(1.2, 1.7, 1.1, he.position.x, H + .75, he.position.z, [E.cloche[0], E.cloche[1]]);

  const e = Array(100).fill(0); let ouv = 0, mo = 0, cle = "", M0 = 0;
  B.suivre(o => {
    const s = suiviPoids(B.region), p = POIDS.p; if (!p) return; const M = p.M, dx = L / M, dz = P / M, g = Math.min(1, dx * 1.05, dz * 1.45); if (M !== M0) { M0 = M; e.fill(0); cle = ""; }
    // the flowers come up one after the other, and sway when the bed is right
    let change = false; for (let i = 0; i < 100; i++) { const r = Math.floor(i / 10), c = i % 10, but = r < p.r && c < p.c ? 1 : 0, a = e[i]; e[i] = Math.abs(but - a) < .01 ? but : o.va(a, but, 9 - Math.min(5, (r + c) * .3)); if (e[i] !== a) change = true; }
    const fete = s.juste && !o.calme, k = `${M}|${p.r}|${p.c}|${p.tour}`; if (change || fete || k !== cle) {
      for (let i = 0; i < 100; i++) { const r = Math.floor(i / 10), c = i % 10, q = Math.max(.0001, e[i] * g); O.position.set((c + .5) * dx, .01, -(r + .5) * dz); O.rotation.set(0, 0, fete ? Math.sin(o.t * 2.4 + c * .7 + r) * .14 : 0); O.scale.set(q, q * (fete ? 1.12 : 1), q); O.updateMatrix(); petales.setMatrixAt(i, O.matrix); tiges.setMatrixAt(i, O.matrix); O.rotation.z = 0; O.scale.setScalar(r < M && c < M ? g : .0001); O.updateMatrix(); trous.setMatrixAt(i, O.matrix); }
      if (k !== cle) { for (let i = 0; i < 100; i++) petales.setColorAt(i, TONS[Math.floor(i / 10) % 5]); if (petales.instanceColor) petales.instanceColor.needsUpdate = true;
        haies.visible = !!p.tour; if (p.tour) { let n = 0; const met = (x, z, ry, l) => { O.position.set(x, 0, z); O.rotation.set(0, ry, 0); O.scale.set(l, .62, 1); O.updateMatrix(); haies.setMatrixAt(n++, O.matrix); }; for (let c = 0; c < p.c; c++) { met((c + .5) * dx, .02, 0, dx * .94); met((c + .5) * dx, -p.r * dz - .02, 0, dx * .94); } for (let r = 0; r < p.r; r++) { met(.0, -(r + .5) * dz, PI / 2, dz * .94); met(p.c * dx, -(r + .5) * dz, PI / 2, dz * .94); } haies.count = n; haies.instanceMatrix.needsUpdate = true; } }
      cle = k; [petales, tiges, trous].forEach(m => { m.instanceMatrix.needsUpdate = true; }); }
    comptes.ecrire(k, (g, l, h) => { const d = h / M; for (let r = 0; r < p.r; r++) ecrit(g, String((r + 1) * p.c), l / 2, h - (r + .5) * d + 2, Math.min(74, d * .92), l * .92, r === p.r - 1 ? "#C2356F" : "#1D2342"); });
    const [a, b] = commandeFleurs(p); mot.ecrire(`${k}|${a}|${b}|${s.juste}`, (g, l, h) => { g.fillStyle = s.juste ? "#DDF5D8" : "#FFF8E8"; g.beginPath(); g.roundRect(3, 3, l - 6, h - 6, 16); g.fill(); g.fillStyle = "#FFE1EE"; g.beginPath(); g.roundRect(12, 12, l - 24, h * .53, 12); g.fill();
      ecrit(g, a, b ? l * .29 : l * .36, h * .32, h * .34, b ? l * .5 : l * .62, "#B02A66"); if (b) ecrit(g, b, l * .765, h * .32, h * .24, l * .42, "#1D2342"); else { const q = h * .42 / Math.max(3, p.vr); for (let r = 0; r < p.vr; r++) for (let c = 0; c < p.vc; c++) { g.fillStyle = "#F07FB4"; g.beginPath(); g.arc(l * .84 + (c - (p.vc - 1) / 2) * q, h * .32 + (r - (p.vr - 1) / 2) * q, q * .4, 0, 7); g.fill(); } }
      ecrit(g, `${p.r} × ${p.c} = ${p.r * p.c}` + (p.tour ? ` · ${2 * (p.r + p.c)} barrières` : ""), l / 2, h * .79, h * .29, l * .94, s.juste ? "#1F7A3E" : "#1D2342"); });
    const tq = POIDS.touche ? (performance.now() - POIDS.touche.t) / 1000 : 9; boutons.forEach(q => { q.y = o.va(q.y, tq < .18 && POIDS.touche.i === q.i ? .06 : .2, 20); q.g.position.y = q.y; });
    // the daisy: a small one while it waits, open and tall when the bed is right
    if (o.calme && Math.abs(POIDS.vers - POIDS.h) > 0) POIDS.h = POIDS.vers; avancerMonte(o.dt); ouv = o.va(ouv, s.juste ? 1 : 0, 3); const f = .34 + ouv * .66; tete.scale.set(f, 1, f); tete.position.y = POIDS.h + .02; tete.rotation.y = POIDS.h * .8; tige.scale.y = Math.max(.02, POIDS.h - .1); feuilles.visible = POIDS.h > .5; feuilles.scale.setScalar(.5 + ouv * .5); feuilles.position.y = .02 + POIDS.h * .35;
    const d = POIDS.dong ? (performance.now() - POIDS.dong) / 1000 : 9, saute = !o.calme && d < 2.2; mo = o.va(mo, saute || fete ? 1 : 0, 6); bras.forEach(({g, s: c}) => { g.rotation.x = c > 0 ? -mo * 2.5 : -mo * .5; g.rotation.z = c * (.12 + (c > 0 && saute ? Math.sin(d * 14) * .25 : 0)); }); co.position.y = saute ? Math.abs(Math.sin(d * 7)) * .2 : 0; co.rotation.y = o.calme ? 0 : Math.sin(o.t * .8) * .22;
  });
}
