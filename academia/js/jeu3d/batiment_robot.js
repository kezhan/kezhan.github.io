/* Académia en 3D : le champ de Lune et son robot, à l'Observatoire (les règles : js/jeu/epreuve_robot.js).
   Le tableau montre le programme, une case par commande ; la case lue s'allume pendant que le robot avance. Au cristal, une soucoupe monte au rocher de l'extraterrestre. */
import {THREE, melange, PI, piece, etoile} from "./batiment_outils.js";
import {plaque, ecrit} from "./batiment_monte.js";

// the arrow of a command, in a square of side c centred on x, y
export function fleche(g, quoi, x, y, c, k){
  g.save(); g.translate(x, y); g.strokeStyle = g.fillStyle = k; g.lineWidth = c * .15; g.lineCap = g.lineJoin = "round"; if (quoi === "D") g.scale(-1, 1);
  if (quoi === "A") { g.beginPath(); g.moveTo(0, c * .34); g.lineTo(0, -c * .1); g.stroke(); g.beginPath(); g.moveTo(0, -c * .4); g.lineTo(c * .27, -c * .04); g.lineTo(-c * .27, -c * .04); g.fill(); }
  else { g.beginPath(); g.moveTo(c * .24, c * .34); g.lineTo(c * .24, 0); g.quadraticCurveTo(c * .24, -c * .16, c * .06, -c * .16); g.lineTo(-c * .06, -c * .16); g.stroke(); g.beginPath(); g.moveTo(-c * .38, -c * .16); g.lineTo(-c * .04, -c * .42); g.lineTo(-c * .04, c * .1); g.fill(); }
  g.restore();
}
export function champDuRobot(B){
  const E = epreuveDe(B.region); if (!E) return; const {G, T, poser} = B, H = E.h, AV = "#2F7FD6", AR = "#F0813A", VE = "#3DAF62", OR = "#F6C445", blanc = "#FFFFFF", noir = "#1D2342", LUNE = "#C3C6DA", L = 7.8, P = 3.25, X = 24.15, PENTE = .5, tx = 28.1, ty = 2.75, tz = 41.5, TAU = PI * 2;
  const viser = (w, h, d, x, y, z, t) => { const b = new THREE.Mesh(new THREE.BoxGeometry(w, h, d).translate(x, y, z), new THREE.MeshBasicMaterial({visible: false})); b.userData.avant = true; b.userData.tuile = t; G.add(b); B.sensible(b, ...t); return b; };
  /* a piece of the Moon, leaning towards the one who plays; the board behind; the plinths */
  const sol = new THREE.Group(); sol.position.set(X, .3, 44.7); sol.rotation.x = PENTE; G.add(sol);
  sol.add(piece(A => { A.boite(L / 2, -1.75, -P / 2, L + .24, 1.75, P + .24, "#9FA3BE", {b: .12, haut: LUNE}); [[.05, -.2, .3], [L + .02, -1.2, .34], [.02, -2.6, .36], [L, -2.9, .28], [L - .1, -.1, .22]].forEach(([x, z, r]) => A.boule(x, -.05, z, [r, r * .55, r * .8], "#A9ADC8", {n: 1})); }));
  poser(piece(A => {
    [-3.1, 3.1].forEach(s => A.cyl(tx + s, 0, tz - .1, .17, .2, T.pierre, {n: 12}).cyl(tx + s, .1, tz - .1, .09, 3.8, T.or, {n: 10}).boule(tx + s, 4, tz - .1, .16, "#FFE9A8", {n: 2, mat: "lueur"})); A.dans({x: tx, y: ty, z: tz - .05, r: [-.24, 0, 0]}, () => A.boite(0, -.96, 0, 6.4, 1.92, .12, T.vif, {b: .05}));
    E.places.forEach(([x, y]) => A.cyl(x + .5, -.01, y + .5, .76, .12, T.pierre, {n: 26}).cyl(x + .5, .1, y + .5, .63, .14, "#3B4470", {n: 26}));
  }));
  viser(8.2, 1.9, 2.5, X + 4, .95, 43.3, E.dalle); viser(6.4, 2, .7, tx, ty, tz, E.dalle);
  const mot = plaque(6.2, 1.72); mot.position.set(tx, ty + .02, tz + .07); mot.rotation.x = -.24; G.add(mot);
  const carte = plaque(L, P, 120); carte.rotation.x = -PI / 2; carte.position.set(L / 2, .02, -P / 2); sol.add(carte);
  /* the craters, the stars to pick up, the crystal */
  const trous = [0, 1, 2, 3].map(() => { const g = piece(A => A.cyl(0, 0, 0, .3, .05, "#4A4E70", {n: 22}).cyl(0, .04, .05, .22, .025, "#34385A", {n: 20}).anneau(0, .03, 0, .34, .085, "#D9DCEC", {r: [PI / 2, 0, 0], n: 7, seg: 24})); sol.add(g); return g; });
  const etoiles = [0].map(() => { const g = piece(A => A.forme(etoile(.3, 5, .5), "#FFD54A", {ep: .12, b: .03, z: -.06, mat: "lueur"}), {jette: false}); sol.add(g); return g; });
  const but = new THREE.Group(), cri = piece(A => { [[0, .0, 0, .2, .92, 0], [-.21, 0, .05, .13, .56, .3], [.21, 0, .04, .13, .62, -.32]].forEach(([x, y, z, r, h, p]) => A.dans({x, y, z, r: [0, 0, p]}, () => A.tour(0, 0, 0, [[r * .7, 0], [r, h * .3], [r * .9, h * .72], [0, h]], 6, ["#6A2FE0", "#9A4DFF", "#E07BFF"]))); }), halo = piece(A => A.anneau(0, .03, 0, .4, .05, "#D07BFF", {r: [PI / 2, 0, 0], n: 5, seg: 30, mat: "lueur"}), {jette: false}); but.add(cri, halo); sol.add(but);
  /* the robot: it looks along +x */
  const rob = new THREE.Group(), roues = []; sol.add(rob);
  rob.add(piece(A => { A.boite(0, .13, 0, .5, .2, .36, "#F4F6FF", {b: .05}).boite(.0, .24, 0, .42, .05, .3, OR, {b: .02}); A.boite(.03, .33, 0, .34, .26, .32, "#5DB7F0", {b: .07, haut: "#A9DDFB"}).boite(.19, .38, 0, .05, .16, .25, noir, {b: .02}); [-1, 1].forEach(s => A.boule(.22, .47, s * .065, [.025, .042, .036], "#8CFFC1", {n: 2, mat: "lueur"}).cyl(.0, .42, s * .17, .05, .04, OR, {n: 10, r: [s * PI / 2, 0, 0]})); A.cyl(-.12, .58, 0, .014, .17, "#8E97B4", {n: 5}).boule(-.12, .78, 0, .042, "#FF6B7F", {n: 1, mat: "lueur"}); A.forme([[-.13, -.13], [.17, 0], [-.13, .13]], AR, {ep: .03, x: .03, y: .6, z: 0, r: [-PI / 2, 0, 0]}); }));
  [[-.17, 1], [.17, 1], [-.17, -1], [.17, -1]].forEach(([x, s]) => { const g = new THREE.Group(); g.position.set(x, .1, s * .2); g.add(piece(A => { A.cyl(0, 0, -.045, .1, .09, "#3B4470", {n: 14, r: [PI / 2, 0, 0], dessous: true}); for (let i = 0; i < 6; i++) A.dans({r: [0, 0, i * PI / 3]}, () => A.boite(0, .085, 0, .04, .03, .1, "#6B76A6", {b: 0})); A.boule(0, 0, s * .05, .035, OR, {n: 1}); })); rob.add(g); roues.push(g); });
  /* the five buttons */
  const NOMS = ["gauche", "avance", "droite", "efface", "départ"], TONS = [AV, AV, AV, AR, VE];
  const boutons = E.places.map(([x, y], i) => { const g = new THREE.Group(), p = plaque(1.04, .84), k = TONS[i]; g.add(piece(A => A.tour(0, 0, 0, [[.55, 0], [.55, .2], [.48, .27], [0, .28]], 28, [melange(k, noir, .25), k, melange(k, blanc, .22), melange(k, blanc, .22)]))); p.rotation.x = -PI / 2 + .3; p.position.set(0, .44, .02); g.add(p); g.position.set(x + .5, .2, y + .5); G.add(g); viser(1.5, .9, 1.4, x + .5, .4, y + .5, [x, y]);
    p.ecrire("b", (g, l, h) => { g.fillStyle = blanc; g.beginPath(); g.ellipse(l / 2, h / 2, l / 2 - 3, h / 2 - 3, 0, 0, 7); g.fill(); const cx = l / 2, cy = h * .37;
      if (i < 3) fleche(g, "GAD"[i], cx, cy, h * .56, AV); else if (i === 4) { g.fillStyle = VE; g.beginPath(); g.moveTo(cx - h * .15, cy - h * .22); g.lineTo(cx + h * .24, cy); g.lineTo(cx - h * .15, cy + h * .22); g.fill(); }
      else { g.fillStyle = AR; g.beginPath(); g.moveTo(cx - h * .34, cy); g.lineTo(cx - h * .14, cy - h * .19); g.lineTo(cx + h * .28, cy - h * .19); g.lineTo(cx + h * .28, cy + h * .19); g.lineTo(cx - h * .14, cy + h * .19); g.fill(); ecrit(g, "×", cx + h * .06, cy + 1, h * .36, l, blanc); }
      ecrit(g, NOMS[i], cx, h * .77, h * .25, l * .8, noir); });
    return {g, i, y: .2}; });
  /* the rock, the flying saucer */
  const [x0, x1, z0, z1] = E.haut, [a0, a1, c0, c1] = E.monte, mx = (a0 + a1) / 2, mz = (c0 + c1) / 2;
  poser(piece(A => {
    A.boite((x0 + x1) / 2, 0, (z0 + z1) / 2, x1 - x0, H, z1 - z0 - .04, "#9A9FC0", {b: .16, haut: "#D3D6E8"}); [[33.4, 1.2, .22], [34.4, .55, .3], [35.3, 1.35, .2], [35.5, .5, .16], [33.3, .45, .14]].forEach(([x, y, r]) => A.cyl(x, y, z1 - .05, r, .05, "#7F84A8", {n: 18, r: [PI / 2, 0, 0]}).anneau(x, y, z1 + .01, r, r * .2, "#C5C9E0", {n: 6, seg: 20})); [[33.5, 42.4, .3], [34.5, 43.3, .2]].forEach(([x, z, r]) => A.cyl(x, H - .01, z, r, .02, "#A4A9C8", {n: 18}).anneau(x, H + .01, z, r, .04, "#E6E8F4", {r: [PI / 2, 0, 0], n: 6, seg: 20}));
    // the crystals and the moon flowers at its side
    [[35.5, 44.4, .8, "#FF8DBF"], [35.8, 44.8, .55, "#FFD54A"], [35.35, 45.3, .6, "#7FE0B0"], [35.75, 45.7, .9, "#7FC4FA"]].forEach(([x, z, h, c], i) => A.dans({x, z, r: [0, 0, (i % 2 ? 1 : -1) * .12]}, () => A.tour(0, 0, 0, [[.1, 0], [.17, h * .3], [.15, h * .7], [0, h]], 6, [melange(c, noir, .2), c, melange(c, blanc, .4)])));
  }));
  B.sols.push([x0 - .3, x1 + .3, z0 - .3, z1, () => H], [a0, a1, c0, c1, () => POIDS.h]);
  const sou = new THREE.Group(); sou.scale.set(.94, 1, .94); sou.position.set(mx, 0, mz); G.add(sou); sou.add(piece(A => { A.tour(0, -.2, 0, [[.4, 0], [.95, .1], [1.06, .17], [.98, .21], [0, .22]], 34, ["#6E76A8", "#8F97C6", "#E9ECFA", "#C7CDEB", "#C7CDEB"]).cyl(0, .0, 0, .62, .03, "#8C7BD8", {n: 30}); A.forme(etoile(.36, 5, .5), "#FFE27A", {ep: .02, y: .04, r: [-PI / 2, 0, 0]}); }));
  const feux = Array.from({length: 10}, (_, i) => { const a = i * TAU / 10, g = piece(A => A.boule(0, 0, 0, .085, ["#FF8DBF", "#FFE27A", "#7FE0B0", "#7FC4FA", "#FFB067"][i % 5], {n: 1, mat: "lueur"}), {jette: false}); g.position.set(Math.cos(a) * 1.02, -.02, Math.sin(a) * 1.02); sou.add(g); return g; });
  const rayon = piece(A => A.surface((u, v) => { const a = u * TAU, r = .35 + v * .35; return [Math.sin(a) * r, -v, Math.cos(a) * r]; }, 24, 1, "#BFF3FF", {mat: "lueur", dos: "#BFF3FF"}), {jette: false}); rayon.traverse(m => { if (m.isMesh) { m.material = m.material.clone(); m.material.transparent = true; m.material.opacity = .35; m.material.depthWrite = false; } }); rayon.position.y = -.18; sou.add(rayon);
  /* the one from far away: two antennas, a big smile */
  const ho = new THREE.Group(); ho.position.set(E.cloche[0] + .5, H, E.cloche[1] + .55); ho.rotation.y = -.45; G.add(ho); const co = new THREE.Group(); ho.add(co); const v0 = "#6BCB77", v1 = "#A9EBA6";
  co.add(piece(A => { A.boule(0, .36, 0, [.27, .36, .24], "#8C7BD8", {n: 3, haut: "#B9ACF0"}).boule(0, .86, .02, [.38, .32, .32], v0, {n: 3, haut: v1}); A.forme(etoile(.1, 5, .5), "#FFE27A", {ep: .03, y: .42, z: .23}); [-1, 1].forEach(s => { A.boule(s * .15, .9, .27, [.1, .115, .06], blanc, {n: 2}).boule(s * .14, .9, .325, [.045, .06, .02], noir, {n: 2}).boule(s * .125, .925, .343, .015, blanc, {n: 1}).boule(s * .26, .79, .25, [.055, .035, .03], "#FF9FB0", {n: 1}).tige([s * .13, 1.12, 0], [s * .22, 1.42, 0], .022, v0, {n: 5}).boule(s * .22, 1.46, 0, .07, "#FFE27A", {n: 1, mat: "lueur"}).boule(s * .13, .05, .08, [.11, .07, .15], "#5C4FA0", {n: 2}); }); A.tube([[-.1, .76, .315], [0, .72, .33], [.1, .76, .315]], .016, noir, {n: 5, seg: 8}); }));
  const bras = [-1, 1].map(s => { const g = new THREE.Group(); g.position.set(s * .24, .54, .04); g.add(piece(A => A.boule(s * .03, -.11, .03, [.06, .16, .06], "#8C7BD8", {n: 2}).boule(s * .035, -.27, .05, .07, v0, {n: 1}))); co.add(g); return {g, s}; }); viser(1.2, 1.7, 1.1, ho.position.x, H + .75, ho.position.z, [E.cloche[0], E.cloche[1]]);

  const carre = (g, x, y, c, r, k) => { g.fillStyle = k; g.beginPath(); g.roundRect(x, y, c, c, r); g.fill(); }; let mo = 0, ouv = 0, dep = null, der = null, va = {x: 0, y: 0, d: 0};
  B.suivre(o => {
    const s = suiviPoids(B.region), p = POIDS.p; if (!p) return; const c = Math.min((L - .3) / p.W, (P - .16) / p.H), ox = (L - c * p.W) / 2, oz = (P - c * p.H) / 2, X = x => ox + (x + .5) * c, Z = y => -(oz + (y + .5) * c), u = Math.min(1.35, c * 1.12);
    // the run: one step after the other; the sinking in a crater, the bump on the edge, then the rules say what happened
    let i = 0, mort = 0, lu = -1, tour = 0; const r = p.run, D = r && r.pas.length > 11 ? .36 : .48;
    if (r) {
      r.t += o.calme ? 9 : o.dt; const n = r.pas.length - 1, q = Math.min(n, r.t / D), k = Math.min(n - 1, Math.floor(q)), f = Math.min(1, q - k), e = f * f * (3 - 2 * f), a = r.pas[k], b = r.pas[k + 1]; i = q >= n ? n : k; const bord = r.issue === "bord" && k === n - 1 ? .45 : 1;
      va = {x: a.x + (b.x - a.x) * e * bord, y: a.y + (b.y - a.y) * e * bord, d: a.d + (b.d - a.d) * e}; lu = b.c; tour = b.k; mort = r.issue === "trou" ? Math.max(0, Math.min(1, (r.t - n * D + .12) / .6)) : 0;
      if (r.t > n * D + (r.issue === "trou" ? .8 : .45)) { if (r.issue === "cristal") dep = {x: b.x, y: b.y, d: b.d}; der = o.t; finirRobot(B.region); }
    } else { const f = p.arrive ? dep || {x: p.bx, y: p.by, d: p.d} : p; va = {x: f.x, y: f.y, d: f.d}; }
    const saute = p.arrive && !o.calme ? Math.abs(Math.sin(o.t * 5)) * .12 : 0; rob.position.set(X(va.x), .02 + saute - mort * .3 * u, Z(va.y)); rob.rotation.set(0, va.d * PI / 2 + (p.arrive && !o.calme ? Math.sin(o.t * 2.5) * .5 : 0), mort * -.5); rob.scale.setScalar(u * 1.05 * (1 - mort * .55)); if (r && !o.calme) roues.forEach(g => { g.rotation.z -= o.dt * 9; }); if (!r && der !== null && !p.arrive && !o.calme && o.t - der < .4) rob.scale.multiplyScalar(.3 + (o.t - der) * 1.75);
    trous.forEach((g, k) => { const q = p.trous[k]; g.visible = !!q; if (q) { g.position.set(X(q[0]), 0, Z(q[1])); g.scale.setScalar(c * 1.02); } });
    etoiles.forEach((g, k) => { const q = p.etoiles[k], la = q && !p.arrive && !(r && r.pas.slice(0, i + 1).some(a => a.x === q[0] && a.y === q[1])); g.visible = !!la; if (la) { g.position.set(X(q[0]), .42 * u + (o.calme ? 0 : Math.sin(o.t * 2.6) * .05), Z(q[1])); g.scale.setScalar(u); g.rotation.set(-1.05, 0, o.calme ? 0 : Math.sin(o.t * 1.7) * .35); } });
    but.position.set(X(p.bx) + (p.arrive ? c * .3 : 0), 0, Z(p.by) - (p.arrive ? c * .22 : 0)); cri.scale.setScalar(u * (o.calme ? 1 : 1 + Math.sin(o.t * 2.4) * .04)); cri.rotation.y = o.calme ? 0 : o.t * .5; halo.scale.setScalar(u * (o.calme ? 1 : 1.05 + Math.sin(o.t * 3) * .1));
    carte.ecrire(`${p.W}|${p.x},${p.y},${p.d}|${p.bx},${p.by}|${r ? i : p.arrive ? "fin" : "-"}|${p.trous.join(";")}`, (g, l, h) => { const e = l / L, C = c * e; for (let y = 0; y < p.H; y++) for (let x = 0; x < p.W; x++) carre(g, (ox + x * c) * e + 3, h - (oz + (y + 1) * c) * e + 3, C - 6, C * .14, (x + y) % 2 ? "#DADDEC" : "#E8EAF5");
      const pt = q => [(ox + (q.x + .5) * c) * e, h - (oz + (q.y + .5) * c) * e], [a, b] = pt(p); g.strokeStyle = "#8C7BD8"; g.lineWidth = 5; g.setLineDash([12, 9]); g.beginPath(); g.arc(a, b, C * .4, 0, 7); g.stroke(); g.setLineDash([]); g.save(); g.translate(a, b); g.rotate(-p.d * PI / 2); g.fillStyle = "#F0813A"; g.beginPath(); g.moveTo(C * .47, 0); g.lineTo(C * .33, -C * .13); g.lineTo(C * .33, C * .13); g.fill(); g.restore();
      if (r && i) { g.strokeStyle = "#5DB7F0"; g.lineWidth = C * .1; g.lineCap = g.lineJoin = "round"; g.beginPath(); r.pas.slice(0, i + 1).forEach((q, k) => g[k ? "lineTo" : "moveTo"](...pt(q))); g.stroke(); } });
    mot.ecrire(`${p.prog.join("")}|${p.max}|${p.fois}|${lu}|${tour}|${s.juste}|${p.echec ? p.echec.c + p.echec.quoi : ""}`, (g, l, h) => { g.fillStyle = s.juste ? "#DDF5D8" : "#FFF8E8"; g.beginPath(); g.roundRect(3, 3, l - 6, h - 6, 16); g.fill(); ecrit(g, "Programme", l * .15, h * .19, h * .2, l * .26, "#5C4FA0"); ecrit(g, s.juste ? "le cristal est trouvé !" : p.fois > 1 ? (r ? `tour ${tour + 1} sur ${p.fois}` : `à lire ${p.fois} fois`) : `${p.prog.length} sur ${p.max}`, l * .66, h * .19, h * .19, l * .62, s.juste ? "#1F7A3E" : p.fois > 1 ? "#C2356F" : noir);
      const n = p.max, deux = n > 7, m = deux ? Math.ceil(n / 2) : n, k = deux ? h * .32 : Math.min(h * .52, (l - 34) / n - 6), x = (l - m * (k + 8) + 8) / 2; for (let j = 0; j < n; j++) { const q = p.prog[j], a = x + (j % m) * (k + 8), y = deux ? h * (.3 + Math.floor(j / m) * .345) : h * .63 - k / 2; carre(g, a, y, k, k * .18, !q ? "#E9E4F6" : j === lu ? "#FFD54A" : p.echec && p.echec.c === j ? "#FFB3B3" : "#FFFFFF"); g.strokeStyle = !q ? "#D0C8EA" : p.echec && p.echec.c === j ? "#D8344A" : "#8C7BD8"; g.lineWidth = 4; g.stroke(); if (q) fleche(g, q, a + k / 2, y + k / 2, k * .86, q === "A" ? AV : "#8C4FD0"); } });
    const tq = POIDS.touche ? (performance.now() - POIDS.touche.t) / 1000 : 9; boutons.forEach(q => { q.y = o.va(q.y, tq < .18 && POIDS.touche.i === q.i ? .06 : r && q.i === 4 ? .08 : .2, 20); q.g.position.y = q.y; });
    // the saucer wakes when the crystal is found: its lights turn, it floats a little
    if (o.calme && Math.abs(POIDS.vers - POIDS.h) > 0) POIDS.h = POIDS.vers; avancerMonte(o.dt); ouv = o.va(ouv, s.juste ? 1 : 0, 3); sou.position.y = POIDS.h + .02; feux.forEach((g, k) => g.scale.setScalar(.55 + ouv * (o.calme ? .5 : .35 + .45 * Math.max(0, Math.sin(o.t * 6 - k * 1.26))))); rayon.visible = POIDS.h > .25; rayon.scale.y = Math.max(.01, POIDS.h - .2);
    const d = POIDS.dong ? (performance.now() - POIDS.dong) / 1000 : 9, fete = !o.calme && d < 2.2; mo = o.va(mo, fete || (s.juste && !o.calme) ? 1 : 0, 6); bras.forEach(({g, s: c}) => { g.rotation.z = c * (.15 + mo * (2.2 + (o.calme ? 0 : Math.sin(o.t * 9 + c) * .25))); }); co.position.y = fete ? Math.abs(Math.sin(d * 7)) * .22 : 0; co.rotation.y = o.calme ? 0 : Math.sin(o.t * .8) * .22;
  });
}
