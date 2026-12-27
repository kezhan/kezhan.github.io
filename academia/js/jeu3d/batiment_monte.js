/* Académia en 3D : la tour, son monte-charge, la dalle et ses poids (les règles : js/jeu/epreuve_poids.js). monteCharge(B) les pose devant une maison.
   Les nombres sont écrits sur de petites toiles, face à la vue. La plate-forme suit POIDS.h ; les roues et le contrepoids tournent avec elle. */
import {THREE, melange, PI, piece, planches, rampe} from "./batiment_outils.js";

const COULEURS = ["#4F9BE8", "#5BBF6A", "#F2B632", "#E8654F", "#9B6BD8"];
// une plaque où l'on écrit : dessin(ctx, l, h) la remplit ; rien n'est refait tant que la clé ne change pas
export function plaque(l, h, px = 128){
  const c = document.createElement("canvas"); c.width = Math.round(l * px); c.height = Math.round(h * px); const tx = new THREE.CanvasTexture(c); tx.colorSpace = THREE.SRGBColorSpace; tx.anisotropy = 4;
  const m = new THREE.Mesh(new THREE.PlaneGeometry(l, h), new THREE.MeshBasicMaterial({map: tx, transparent: true})); m.name = "clair"; let cle = null;
  m.ecrire = (k, dessin) => { if (k === cle) return; cle = k; const g = c.getContext("2d"); g.clearRect(0, 0, c.width, c.height); g.textAlign = "center"; g.textBaseline = "middle"; dessin(g, c.width, c.height); tx.needsUpdate = true; };
  return m;
}
const POLICE = t => `800 ${Math.round(t)}px "Baloo 2", system-ui, sans-serif`;
export function ecrit(g, t, x, y, taille, large, c){ let k = taille; g.font = POLICE(k); while (k > 10 && g.measureText(t).width > large) g.font = POLICE(k -= 3); g.fillStyle = c; g.fillText(t, x, y); }

// the weights of the child: each at its place, or gone where lieu(rank, how many) says; the returned function moves them
export function lesPoids(B, E){
  const {G} = B, l = E.places.map(([x, y], i) => {
    const g = new THREE.Group(), c = COULEURS[i], corps = piece(A => { A.tour(0, 0, 0, [[.4, 0], [.42, .06], [.36, .5], [.3, .58], [0, .6]], 20, [melange(c, "#1d2342", .25), c, c, melange(c, "#ffffff", .3), melange(c, "#ffffff", .3)]).anneau(0, .68, 0, .13, .045, "#6A6488", {seg: 16}); });
    const p = plaque(.66, .5); p.position.set(0, .36, .43); p.rotation.x = -.32; g.add(corps, p); G.add(g); return {g, p, x: x + .5, z: y + .5, k: 0, but: 0, de: [x + .5, .09, y + .5], vers: [x + .5, .09, y + .5], cle: "", corps}; });
  return (o, sur, petit, lieu, serre = 1) => {
    l.forEach((q, i) => {
      const p = POIDS.l[i]; q.g.visible = !!p; if (!p) return; const r = sur.indexOf(p), m = sur.length, e = (petit ? .86 + .06 * i : .78 + .07 * i) * (r >= 0 ? (m > 3 ? .86 : 1) * serre : 1), vers = r < 0 ? [q.x, .09, q.z] : lieu(r, m), cle = `${POIDS.region}${p.sur}${r}${m}`;
      if (cle !== q.cle) { q.de = [q.g.position.x, q.g.position.y, q.g.position.z]; q.k = q.cle && !o.calme ? 0 : 1; q.cle = cle; } q.k = Math.min(1, q.k + o.dt * 2.1); const k = q.k * q.k * (3 - 2 * q.k), loin = Math.hypot(vers[0] - q.de[0], vers[2] - q.de[2]);
      q.g.position.set(q.de[0] + (vers[0] - q.de[0]) * k, q.de[1] + (vers[1] - q.de[1]) * k + Math.sin(PI * k) * Math.min(1.5, loin * .45), q.de[2] + (vers[2] - q.de[2]) * k); q.g.scale.setScalar(e);
      q.p.ecrire(nombrePoids(p.v) + petit, (g, l, h) => { g.fillStyle = "#FFFFFF"; g.beginPath(); g.roundRect(3, 3, l - 6, h - 6, 14); g.fill(); const pt = petit && p.v <= 9; ecrit(g, nombrePoids(p.v), l / 2, h * (pt ? .37 : .55), h * (pt ? .68 : .86), l - 14, "#1D2342"); if (pt) for (let j = 0; j < p.v; j++) { g.fillStyle = COULEURS[i]; g.beginPath(); g.arc(l / 2 + (j - (p.v - 1) / 2) * Math.min(9.5, 76 / p.v), h * .83, 4, 0, 7); g.fill(); } });
    });
  };
}

export function monteCharge(B){
  const E = epreuveDe(B.region); if (!E) return; const {G, T, poser} = B, H = E.h, [x0, x1, z0, z1] = E.haut, [a0, a1, c0, c1] = E.monte, mx = (a0 + a1) / 2, mz = (c0 + c1) / 2, bleu = "#4A5388", or = "#F2B632";
  const vise = (g, x, y) => { g.userData.tuile = [x, y]; B.sensible(g, x, y); return g; }, boite = (w, h, d, x, y, z, t) => { const b = new THREE.Mesh(new THREE.BoxGeometry(w, h, d).translate(x, y, z), new THREE.MeshBasicMaterial({visible: false})); b.userData.avant = true; G.add(b); return vise(b, ...t); };
  /* the tower: its deck, its posts and braces, its rails */
  const tour = poser(piece(A => {
    planches(A, T, x0 - .4, x1, z0 - .35, z1 + .3, H, .3); A.boite((x0 - .4 + x1) / 2, H - .34, z1 + .3, x1 - x0 + .4, .26, .16, T.vif, {b: .03}).boite((x0 - .4 + x1) / 2, H - .34, z0 - .35, x1 - x0 + .4, .26, .16, T.vif, {b: .03});
    const px = [x0 - .2, (x0 + x1) / 2 - .1, x1 - .2]; for (const x of px) for (const z of [z0 - .15, z1 + .1]) A.boite(x, 0, z, .26, H - .3, .26, T.bois, {b: .03}).boite(x, 0, z, .42, .16, .42, "#8E8AA8", {b: .03});
    for (let i = 0; i < 2; i++) A.tige([px[i], .2, z0 - .15], [px[i + 1], H - .45, z0 - .15], .07, T.boisClair).tige([px[i], H - .45, z0 - .15], [px[i + 1], .2, z0 - .15], .07, T.boisClair);
    rampe(A, T, x0 - .28, z0 - .25, x1 - .1, z0 - .25, H); rampe(A, T, x0 - .28, z0 - .25, x0 - .28, z1 + .2, H); rampe(A, T, x0 - .28, z1 + .2, x1 - .1, z1 + .2, H);
    // the gallows of the bell
    [-.72, .72].forEach(d => A.boite(x0 + .5, H, mz + d, .16, 1.75, .16, T.vif, {b: .02})); A.boite(x0 + .5, H + 1.75, mz, .3, .18, 2, T.vif, {b: .04, haut: melange(T.vif, "#ffffff", .2)});
    // the frame of the lift: two posts behind, a beam, its pulleys
    [a0 + .14, a1 - .14].forEach(x => A.boite(x, 0, c0 - .16, .2, H + 2.3, .2, bleu, {b: .03})); A.boite(mx, H + 2.2, c0 - .16, a1 - a0 + .3, .22, .3, bleu, {b: .04, haut: "#8C96CC"}); A.boite(mx, H + 2.2, mz - .1, .18, .16, 2, bleu, {b: .03});
    A.boite(mx, 0, mz, a1 - a0 - .02, .04, c1 - c0 - .02, "#6A6488", {b: .01});
  }));
  /* the platform and its ropes */
  const lift = new THREE.Group(); lift.position.set(mx, 0, mz); G.add(lift);
  lift.add(piece(A => { A.boite(0, -.16, 0, 1.94, .18, 1.94, or, {b: .04, haut: "#FFD978"}); for (let i = -2; i <= 2; i++) A.boite(i * .36, .015, 0, .3, .03, 1.7, i % 2 ? T.boisClair : T.planche[0], {b: 0}); [-1, 1].forEach(s => A.boite(s * .93, 0, -.93, .1, .55, .1, bleu, {b: .02})); A.boite(0, .5, -.93, 1.9, .08, .1, bleu, {b: .02}); }));
  const cordes = [-1, 1].map(s => { const g = piece(A => A.cyl(0, 0, 0, .025, 1, "#F3E3BE", {n: 5, b: 0}), {jette: false}); g.position.set(mx + s * .5, 0, c0 + .06); G.add(g); return g; });
  // a low bar while it does not work
  const barres = [[mx, c1 + .02, 1.9, .1], [a1 + .02, mz, .1, 1.9]].map(([x, z, w, d]) => { const g = piece(A => A.boite(0, .42, 0, w, .12, d, T.vif, {b: .02}).boite(w > 1 ? -.9 : 0, 0, w > 1 ? 0 : -.9, .12, .56, .12, "#FFF3DC", {b: .02}).boite(w > 1 ? .9 : 0, 0, w > 1 ? 0 : .9, .12, .56, .12, "#FFF3DC", {b: .02})); g.position.set(x, 0, z); G.add(g); return {g, k: 1}; });
  /* the two wheels under the deck, turning with it */
  const roues = [[13.35, 1.12, .82, 14, or], [15.05, 1.12, .82, 14, "#6FB6E8"]].map(([x, y, r, n, c], i) => {
    const g = piece(A => { A.cyl(0, 0, -.09, r - .1, .18, c, {n: 24, r: [PI / 2, 0, 0]}).anneau(0, 0, .1, r * .62, .06, melange(c, "#5b3a22", .35), {seg: 24}).cyl(0, 0, .02, .17, .24, "#6A6488", {n: 12, r: [PI / 2, 0, 0]}); for (let k = 0; k < n; k++) { const a = k / n * 2 * PI; A.boite(Math.cos(a) * r * .97, Math.sin(a) * r * .97 - .08, 0, .17, .17, .17, c, {b: .02}); } });
    g.position.set(x, y, z1 + .34); g.rotation.z = i ? PI / n : 0; G.add(g); return {g, s: i ? -1 : 1, o: g.rotation.z}; });
  /* the bell */
  const cloche = new THREE.Group(); cloche.position.set(x0 + .5, H + 1.72, mz); cloche.add(piece(A => { A.tour(0, -.98, 0, [[.5, 0], [.52, .08], [.4, .24], [.33, .55], [.24, .72], [0, .8]], 20, [or, "#FFD978", or, "#FFE39A", or]).boule(0, -.96, 0, .13, "#B07B1E", {n: 1}).cyl(0, -.2, 0, .05, .2, "#6A6488", {n: 6}); })); G.add(cloche);
  boite(1.3, 1.9, 2, x0 + .5, H + .95, mz, [E.cloche[0], E.cloche[1]]);
  /* the slab, in its stone frame, and the board behind it */
  const [dx, dz] = E.dalle, px = dx + 1, pz = dz + .5; poser(piece(A => { A.boite(px, -.02, pz, 2.5, .12, 1.36, "#8E8AA8", {b: .04, haut: "#C9C3D8"}); [-1, 1].forEach(s => A.boite(px + s * 1.02, 0, pz - .92, .13, 1.35, .13, T.bois, {b: .02})); A.boite(px, .62, pz - .95, 2.3, 1.12, .1, T.bois, {b: .04}); }));
  const dalle = new THREE.Group(); dalle.position.set(px, .24, pz); dalle.add(piece(A => A.boite(0, -.2, 0, 2.05, .2, 1.05, "#D9D2C0", {b: .05, haut: "#F7F0DC"}))); G.add(dalle);
  const but = plaque(2.12, .98); but.position.set(px, 1.18, pz - .885); G.add(but); boite(2.4, 1.9, 1.5, px, .85, pz - .3, E.dalle);
  /* the weights: one per place, whose value is on a plate turned to us */
  const socles = E.places.map(([x, y], i) => { const s = poser(piece(A => A.cyl(x + .5, 0, y + .5, .44, .07, "#8E8AA8", {n: 18}).cyl(x + .5, .06, y + .5, .36, .03, "#C9C3D8", {n: 18}))); boite(.96, 1, 1, x + .5, .45, y + .5, [x, y]); return s; });
  const poids = lesPoids(B, E);
  void tour; void socles;
  B.sols.push([x0 - .4, x1, z0 - .35, z1 + .3, () => H], [a0, a1, c0, c1, () => POIDS.h]);
  let enf = 0;
  B.suivre(o => {
    const juste = suiviPoids(B.region).juste, petit = suiviPoids(B.region).niv <= 1; if (o.calme && Math.abs(POIDS.vers - POIDS.h) > 0) POIDS.h = POIDS.vers; avancerMonte(o.dt);
    lift.position.y = POIDS.h; roues.forEach(r => { r.g.rotation.z = r.o + r.s * POIDS.h * 2.2; });
    cordes.forEach(c => { c.position.y = POIDS.h + .5; c.scale.y = Math.max(.05, H + 2.2 - POIDS.h - .5); });
    barres.forEach(b => { b.k = o.va(b.k, juste ? 0 : 1, 4); b.g.position.y = (b.k - 1) * .7; b.g.visible = b.k > .03; });
    const d = POIDS.dong ? (performance.now() - POIDS.dong) / 1000 : 9; cloche.rotation.x = o.calme || d > 4 ? 0 : Math.sin(d * 7) * .5 * Math.exp(-d);
    // the slab goes down with what it carries, a little too low when it is too much
    const n = sommePoids(), part = POIDS.but ? Math.min(1.25, n / POIDS.but) : 0; enf = o.va(enf, part, 5); dalle.position.y = .24 - enf * .15;
    const sur = POIDS.l.filter(p => p.sur).sort((a, b) => a.rang - b.rang);
    poids(o, sur, petit, (r, m) => { const pas = Math.min(.68, 1.9 / Math.max(1, m)); return [px + (r - (m - 1) / 2) * pas, dalle.position.y, pz + (m > 3 ? (r % 2 ? -.2 : .16) : .05)]; });
    but.ecrire(`${POIDS.but}|${n}|${juste}|${petit}`, (g, l, h) => {
      g.fillStyle = juste ? "#DDF5D8" : n > POIDS.but ? "#FFE1D6" : "#FFF8E8"; g.beginPath(); g.roundRect(2, 2, l - 4, h - 4, 16); g.fill();
      ecrit(g, nombrePoids(POIDS.but), l / 2, h * .37, h * .72, l * .8, "#1D2342"); ecrit(g, juste && sur.length < 2 ? "ça monte !" : sur.length ? sur.map(p => nombrePoids(p.v)).join(" + ") : "pose les poids", l / 2, h * .82, h * .27, l - 24, juste ? "#1F7A3E" : n > POIDS.but ? "#B53A22" : "#5A5F86");
    });
  });
}
