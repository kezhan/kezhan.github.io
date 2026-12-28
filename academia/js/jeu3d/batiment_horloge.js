/* Académia en 3D : l'horloge de la gare de Germania (les règles : js/jeu/epreuve_poids.js, horloge: true).
   Le tableau donne l'heure du départ, en chiffres et en allemand ; chaque bouton fait tourner les aiguilles, en avant (bleu, +) ou en arrière (orange, −).
   La grande aiguille fait un tour entier par heure, et la petite avance d'un nombre : on le voit. À l'heure juste, la cabine monte au rocher de la marmotte. */
import {THREE, melange, PI, piece} from "./batiment_outils.js";
import {plaque, ecrit} from "./batiment_monte.js";

export function horloge(B){
  const E = epreuveDe(B.region); if (!E) return; const {G, T, poser} = B, H = E.h, AV = "#2F7FD6", AR = "#F0813A", OR = "#F6C445", TAU = PI * 2, cx = 25.75, cy = 2.5, cz = 43.55, R = 1.42, tx = 30.1, ty = 2.62;
  const viser = (w, h, d, x, y, z, t) => { const b = new THREE.Mesh(new THREE.BoxGeometry(w, h, d).translate(x, y, z), new THREE.MeshBasicMaterial({visible: false})); b.userData.avant = true; b.userData.tuile = t; G.add(b); B.sensible(b, ...t); return b; };
  /* the post of the clock and its little snowy roof, the board on two posts, the plinths */
  poser(piece(A => {
    A.cyl(cx, 0, cz - .25, .5, .28, "#3B4470", {n: 20}).cyl(cx, .26, cz - .25, .16, 1.2, T.vif, {n: 14}).cyl(cx, .8, cz - .25, .24, .1, OR, {n: 14}); [-1, 1].forEach(s => A.tige([cx + s * .12, .6, cz - .25], [cx + s * .62, 1.25, cz - .25], .055, OR, {n: 7}));
    [-1, 1].forEach(s => A.surface((u, v) => { const t = s > 0 ? u : 1 - u; return [cx + s * t * 1.95, cy + 2.3 - t * 1.08, cz + .5 - v * 1.1]; }, 6, 2, (u) => u > .2 && u < .8 ? T.rouge : "#FFFFFF", {dos: T.bois})); A.boule(cx, cy + 2.36, cz - .05, .15, OR, {n: 2});
    [-2.4, 2.4].forEach(s => A.cyl(tx + s, 0, cz - .1, .17, .2, "#3B4470", {n: 12}).cyl(tx + s, .1, cz - .1, .085, 3.55, T.boisClair, {n: 10}).boule(tx + s, 3.74, cz - .1, .15, OR, {n: 1})); A.dans({x: tx, y: ty, z: cz - .05, r: [-.24, 0, 0]}, () => A.boite(0, -.92, 0, 5, 1.84, .12, T.bois, {b: .04}));
    E.places.forEach(([x, y]) => A.cyl(x + .5, -.01, y + .5, .74, .12, melange(T.pierre, "#ffffff", .35), {n: 26}).cyl(x + .5, .1, y + .5, .62, .14, "#3B4470", {n: 26}));
  }));
  /* the dial: the numbers of the hours, the sixty minutes around them; the two hands are linked like in a real clock */
  const C = new THREE.Group(); C.position.set(cx, cy, cz); C.rotation.x = -.2; G.add(C); C.add(piece(A => A.cyl(0, 0, -.2, R + .13, .3, T.vif, {n: 48, r: [PI / 2, 0, 0], dessous: true}).anneau(0, 0, .1, R + .04, .09, OR, {n: 8, seg: 56})));
  const face = plaque(R * 2, R * 2, 150); face.position.z = .12; C.add(face);
  const aig = (L, l, c) => { const g = piece(A => A.forme([[-l, -L * .2], [l, -L * .2], [l * .85, L * .72], [l * 1.9, L * .72], [0, L], [-l * 1.9, L * .72], [-l * .85, L * .72]], c, {ep: .05, b: .012})); C.add(g); return g; }, ph = aig(.74, .075, "#1D2342"), pm = aig(1.2, .05, T.rouge); ph.position.z = .15; pm.position.z = .23; C.add(piece(A => A.boule(0, 0, .32, .1, OR, {n: 2}))); viser(3.1, 3.4, 1, cx, cy, cz, E.dalle);
  const mot = plaque(4.8, 1.6); mot.position.set(tx, ty + .02, cz + .06); mot.rotation.x = -.24; G.add(mot); viser(5.1, 2, .8, tx, ty, cz, E.dalle);
  /* the buttons */
  const boutons = E.places.map(([x, y], i) => { const g = new THREE.Group(), p = plaque(1, .8), c = [AV, AR].map(k => { const m = piece(A => A.tour(0, 0, 0, [[.54, 0], [.54, .2], [.47, .27], [0, .28]], 28, [melange(k, "#1D2342", .25), k, melange(k, "#ffffff", .22), melange(k, "#ffffff", .22)])); g.add(m); return m; }); p.rotation.x = -PI / 2 + .3; p.position.set(0, .43, .02); g.add(p); g.position.set(x + .5, .2, y + .5); G.add(g); viser(1.4, .9, 1.4, x + .5, .4, y + .5, [x, y]); return {g, p, c, i, y: .2}; });
  /* the rock of the marmot, and the red cabin that climbs to it */
  const [x0, x1, z0, z1] = E.haut, [a0, a1, c0, c1] = E.monte, mx = (a0 + a1) / 2, mz = (c0 + c1) / 2;
  poser(piece(A => {
    A.boite((x0 + x1) / 2, 0, (z0 + z1) / 2, x1 - x0, H - .1, z1 - z0 - .04, "#8E95B4", {b: .1}).boite((x0 + x1) / 2, H - .14, (z0 + z1) / 2, x1 - x0 + .06, .13, z1 - z0, "#A5D67F", {b: .05});
    [[33.2, .9, 0], [35.7, 1.2, 1], [34.5, .7, 2], [35.95, .8, 0], [33.05, 1.3, 1]].forEach(([x, h, k], i) => A.boule(x, i % 2 ? .45 : .3, i > 2 ? 42.8 : 43.9, [.55, h * .7, .3], ["#7F88AA", "#A3AAC6", "#959DBC"][k], {n: 1}));
    [[33.3, 42.25], [34.7, 42.2], [35.75, 43.6]].forEach(([x, z], i) => { for (let k = 0; k < 4; k++) A.boule(x + Math.cos(k * 1.6) * .14, H + .06, z + Math.sin(k * 1.6) * .1, [.11, .09, .11], "#4FA35A", {n: 1}); A.boule(x, H + .2, z, .08, [OR, "#F48FB1", "#7FA8F0"][i], {n: 1}); });
    // the rack on the face of the rock: the toothed wheels of the cabin climb it
    [-.5, .5].forEach(s => { A.boite(mx + s, 0, c0 + .03, .2, H - .1, .1, "#5F6B8C", {b: .02}); for (let y = .08; y < H - .2; y += .16) A.boite(mx + s, y, c0 + .1, .26, .07, .09, "#D5DEEE", {b: .01}); });
  }));
  const cab = new THREE.Group(); cab.position.set(mx, 0, mz); G.add(cab); cab.add(piece(A => {
    for (let i = 0; i < 4; i++) A.boite(-.72 + i * .48, -.12, 0, .46, .12, c1 - c0 - .06, T.planche[i % 3], {b: .02}); [-1, 1].forEach(s => { A.boite(s * .92, 0, 0, .08, .62, c1 - c0 - .16, T.rouge, {b: .03}).boite(s * .92, .62, 0, .13, .08, c1 - c0 - .1, "#FFFFFF", {b: .02}); A.forme([[-.16, .1], [.16, .1], [.16, .4], [-.16, .4]], "#FFFFFF", {ep: .02, x: s * .97, z: .3, r: [0, s * PI / 2, 0]}); });
  })); const dents = [-.5, .5].map(s => { const g = new THREE.Group(); g.position.set(s, .3, -(c1 - c0) / 2 + .34); g.rotation.y = PI / 2; g.add(piece(A => { A.cyl(0, 0, -.07, .2, .14, OR, {n: 16, r: [PI / 2, 0, 0], dessous: true}); for (let k = 0; k < 8; k++) A.dans({r: [0, 0, k * PI / 4]}, () => A.boite(0, .17, 0, .07, .09, .12, OR, {b: .01})); })); cab.add(g); return g; });
  B.sols.push([x0 - .3, x1 + .3, z0 - .3, z1, () => H], [a0, a1, c0, c1, () => POIDS.h]);
  /* the marmot, station master: a cap, a whistle */
  const ma = new THREE.Group(); ma.position.set(E.cloche[0] + .5, H, E.cloche[1] + .55); ma.rotation.y = -.5; G.add(ma); const b1 = "#9A6B45", b2 = "#C79A6B", cr = "#F3DDB8", co = new THREE.Group(); ma.add(co);
  co.add(piece(A => { A.boule(0, .42, 0, [.34, .44, .3], b1, {n: 3, haut: b2}).boule(0, .4, .14, [.24, .34, .2], cr, {n: 2}).boule(0, .98, .03, [.29, .26, .27], b1, {n: 3, haut: b2}); [-1, 1].forEach(s => A.boule(s * .13, .88, .23, [.11, .09, .09], cr, {n: 2}).boule(s * .12, 1.03, .265, .042, "#1D2342", {n: 2}).boule(s * .11, 1.05, .3, .014, "#FFFFFF", {n: 1}).boule(s * .27, 1.12, 0, [.07, .08, .05], b1, {n: 2}).boule(s * .15, .05, .16, [.12, .07, .18], b1, {n: 2}).boite(s * .03, .77, .3, .05, .09, .03, "#FFFFFF", {b: .008})); A.boule(0, .93, .32, [.05, .04, .035], "#3A2430", {n: 1}).boule(0, .1, -.32, [.12, .11, .28], b1, {n: 2}); A.cyl(0, 1.17, .02, .27, .15, "#2F5FB3", {n: 20}).cyl(0, 1.3, .02, .31, .06, "#2F5FB3", {n: 20}).cyl(0, 1.17, .02, .285, .05, OR, {n: 20}).boule(0, 1.18, .27, [.19, .025, .12], "#1D2342", {n: 2}); }));
  const bras = [-1, 1].map(s => { const g = new THREE.Group(); g.position.set(s * .29, .62, .06); g.add(piece(A => { A.boule(s * .03, -.13, .05, [.08, .2, .08], b1, {n: 2}); if (s > 0) A.cyl(.03, -.42, .1, .02, .3, "#FFFFFF", {n: 6}).cyl(.03, -.5, .1, .15, .04, "#4CB46A", {n: 18, r: [PI / 2, 0, 0], dessous: true}); })); co.add(g); return {g, s}; }); viser(1.2, 1.6, 1.1, ma.position.x, H + .75, ma.position.z, [E.cloche[0], E.cloche[1]]);

  let t = null, mo = 0; const but = () => POIDS.fixe + POIDS.but;
  B.suivre(o => {
    const s = suiviPoids(B.region), petit = s.niv <= 1, ici = POIDS.fixe + sommePoids(), f = but();
    // the hands go all the way round, slower at the end: one hour is a whole turn
    t = t === null || o.calme || Math.abs(ici - t) < .2 ? ici : t + Math.sign(ici - t) * Math.min(Math.abs(ici - t), Math.max(8, Math.min(75, Math.abs(ici - t) * 2.6)) * o.dt); if (o.va(0, 1, 1) === 1) t = ici;
    pm.rotation.z = -t / 60 * TAU; ph.rotation.z = -t / 720 * TAU;
    face.ecrire(petit ? "p" + f : "g", (g, l) => { const c = l / 2; g.fillStyle = "#FFFDF3"; g.beginPath(); g.arc(c, c, c - 1, 0, 7); g.fill(); if (petit) { const a = f / 720 * TAU; g.fillStyle = "#FFD54A"; g.beginPath(); g.arc(c + Math.sin(a) * c * .66, c - Math.cos(a) * c * .66, c * .17, 0, 7); g.fill(); }
      for (let i = 0; i < 60; i++) { g.save(); g.translate(c, c); g.rotate(i * TAU / 60); g.fillStyle = i % 5 ? "#8A93B8" : "#1D2342"; g.fillRect(i % 5 ? -1.2 : -3, -c + 6, i % 5 ? 2.4 : 6, i % 5 ? 11 : 19); g.restore(); } for (let i = 1; i < 13; i++) { const a = i * TAU / 12; ecrit(g, String(i), c + Math.sin(a) * c * .66, c - Math.cos(a) * c * .66 + 3, c * .29, c * .4, "#1D2342"); } });
    boutons.forEach(q => { const w = POIDS.l[q.i]; q.g.visible = !!w; if (!w) return; const plus = w.v > 0, [n, u] = dureeCourte(Math.abs(w.v)); q.c[0].visible = plus; q.c[1].visible = !plus; q.y = o.va(q.y, w.sur ? .06 : .2, 12); q.g.position.y = q.y;
      q.p.ecrire(`${w.v}|${w.sur}`, (g, l, h) => { g.fillStyle = w.sur ? "#FFE9A8" : "#FFFFFF"; g.beginPath(); g.ellipse(l / 2, h / 2, l / 2 - 3, h / 2 - 3, 0, 0, 7); g.fill(); ecrit(g, (plus ? "+" : "−") + n, l / 2, h * .41, h * .56, l * .76, "#1D2342"); ecrit(g, u, l / 2, h * .77, h * .28, l * .6, plus ? AV : "#B5531A"); }); });
    mot.ecrire(`${ecritureHeure()}|${f}|${s.juste}`, (g, l, h) => { g.fillStyle = s.juste ? "#DDF5D8" : "#FFF8E8"; g.beginPath(); g.roundRect(3, 3, l - 6, h - 6, 16); g.fill(); g.fillStyle = "#1F5A46"; g.beginPath(); g.roundRect(12, 12, l - 24, h * .55, 12); g.fill(); ecrit(g, "Abfahrt · départ", l * .27, h * .16, h * .13, l * .42, "#BFE8CF"); ecrit(g, heureDite(f), l * .27, h * .4, h * .32, l * .44, "#FFD54A"); ecrit(g, heureAllemande(f), l * .74, h * .32, h * .22, l * .42, "#FFFFFF"); ecrit(g, ecritureHeure(), l / 2, h * .8, h * .25, l * .94, s.juste ? "#1F7A3E" : "#1D2342"); });
    // the cabin and its wheels
    if (o.calme && Math.abs(POIDS.vers - POIDS.h) > 0) POIDS.h = POIDS.vers; avancerMonte(o.dt); cab.position.y = POIDS.h + .02; dents.forEach(g => { g.rotation.z = POIDS.h * 4; });
    // the marmot lifts its green disc and hops when it is greeted; it looks about the rest of the time
    const d = POIDS.dong ? (performance.now() - POIDS.dong) / 1000 : 9, fete = !o.calme && d < 2.2; mo = o.va(mo, fete || (s.juste && !o.calme) ? 1 : 0, 6); bras.forEach(({g, s: c}) => { g.rotation.x = c > 0 ? -mo * 2.4 : 0; g.rotation.z = c * (.12 + (c > 0 && fete ? Math.sin(d * 14) * .25 : 0)); }); co.position.y = fete ? Math.abs(Math.sin(d * 7)) * .2 : 0; co.rotation.y = o.calme ? 0 : Math.sin(o.t * .8) * .25;
  });
}
