// La ruche en 3D — « Les grandes enquêtes » : ce que l'on voit. Le vrai rayon du jeu, regardé bien en face, et le sol du pré vu d'en haut, avec ce que l'on y pose
// pour compter et mesurer : angles, cadran, chemins, cartes de couleur. Les scènes viennent de grands.js (repères et sens y sont expliqués) ; les questions, d'enquetes.js.
// Les nombres écrits dans la scène sont de vrais mots de la page (#eqMarques), posés à chaque image : nets sur tous les écrans, et traduisibles.
import { coin, anneau, disque, nb, ecart } from './grands.js';

const RAD = Math.PI / 180, TAU = 2 * Math.PI, RETOUR = 1.5;      // RETOUR : le demi-tour de la danseuse, en secondes
const mel = (a, b, t) => a + (b - a) * t, doux = t => { t = Math.max(0, Math.min(1, t)); return t * t * (3 - 2 * t); };

export function creeReleves(monde, marques, calme) {
  const { T, PAS, R0 } = monde, V3 = T.Vector3, camera = monde.camera, v = new V3(), rayon = new T.Raycaster(), ptr = new T.Vector2();
  const plat = (c, plus = {}) => new T.MeshBasicMaterial({ color: c, side: T.DoubleSide, ...plus }), mat = (c, r = .7) => new T.MeshStandardMaterial({ color: c, roughness: r });
  const ROUGE = plat(0xe0321c), BLANC = plat(0xfff8e6), ORANGE = plat(0xff7a1a), FAIBLE = plat(0xfff8e6, { transparent: true, opacity: .75 }), SOLEIL = plat(0xffd21a), FEMELLE = plat(0xf7c04a), MALE = plat(0x8fc4e8), cire = mat(0xf7b733, .5), cire2 = mat(0xe89a22, .5), miel = new T.MeshStandardMaterial({ color: 0xf79a08, roughness: .55, emissive: 0xc05a00, emissiveIntensity: .5 });
  let S = null, G = null, zone = [0, 0, 300, 300], t0 = 0, montre = null, mots = [], vol = null, garde = null;
  const boite = new T.Group();      // tout ce qu'une scène ajoute ; vidé à la suivante

  // ---------------------------------------------------------------- le sol vu d'en haut : une petite scène à part, légère
  const sol = new T.Scene(); sol.background = new T.Color(0x67b944); sol.add(new T.HemisphereLight(0xf4fbff, 0x8fbf5a, 2.2)); { const l = new T.DirectionalLight(0xfff2d2, 2.4); l.position.set(-5, 12, 6); sol.add(l); }
  { let g = 7; const al = () => (g = (g * 16807) % 2147483647) / 2147483647, f = new T.Mesh(new T.PlaneGeometry(160, 160).rotateX(-Math.PI / 2), plat(0x67b944)); sol.add(f);
    const c = new T.CircleGeometry(1, 20).rotateX(-Math.PI / 2), im = new T.InstancedMesh(c, plat(0xffffff), 90), m = new T.Matrix4(), q = new T.Quaternion(), co = new T.Color(); for (let i = 0; i < 90; i++) { const e = 1 + al() * 3.4; im.setMatrixAt(i, m.compose(v.set((al() - .5) * 74, .004 + i * .0004, (al() - .5) * 60), q, new V3(e * 1.4, 1, e))); im.setColorAt(i, co.set(al() < .5 ? 0x71c24c : 0x5fb03e)); } im.frustumCulled = false; sol.add(im); }

  // ---------------------------------------------------------------- petites pièces
  const met = (o, x = 0, y = 0, z = 0) => { o.position.set(x, y, z); G.add(o); return o; };
  const pre = () => S.lieu === 'pre', P = (x, y, h = .1) => pre() ? new V3(x, h, y) : new V3(x, y, h);      // un point de la scène → un point du monde
  /** Une bande plate de a à b, posée sur le sol ou sur le rayon. */
  function bande(a, b, l, m, h = .1) { const d = Math.hypot(b[0] - a[0], b[1] - a[1]), g = new T.PlaneGeometry(d, l); const o = new T.Mesh(g, m), an = Math.atan2(b[1] - a[1], b[0] - a[0]); o.renderOrder = 4; if (pre()) { o.rotation.set(-Math.PI / 2, 0, -an); } else o.rotation.z = an; o.position.copy(P((a[0] + b[0]) / 2, (a[1] + b[1]) / 2, h)); G.add(o); return o; }
  const pointille = (a, b, l, m, h) => { const d = Math.hypot(b[0] - a[0], b[1] - a[1]), n = Math.max(1, Math.round(d / (l * 5))); for (let i = 0; i < n; i++) { const p = k => [mel(a[0], b[0], k), mel(a[1], b[1], k)]; bande(p((i + .18) / n), p((i + .82) / n), l, m, h); } };
  function rond(x, y, r, m, h = .1) { const o = new T.Mesh(new T.CircleGeometry(r, 32), m); if (pre()) o.rotation.x = -Math.PI / 2; o.renderOrder = 4; o.position.copy(P(x, y, h)); G.add(o); return o; }
  function bague(x, y, r, l, m, h = .2) { const o = new T.Mesh(new T.RingGeometry(r - l, r, 40), m); if (pre()) o.rotation.x = -Math.PI / 2; o.renderOrder = 5; o.position.copy(P(x, y, h)); G.add(o); return o; }
  function soleil(x, y, r, h = .3, m = SOLEIL) { for (let k = 0; k < 8; k++) { const a = k * TAU / 8; bande([x + Math.cos(a) * r * 1.25, y + Math.sin(a) * r * 1.25], [x + Math.cos(a) * r * 1.75, y + Math.sin(a) * r * 1.75], r * .24, m, h); } return rond(x, y, r, m, h); }
  /** Un mot posé dans la scène : il suit son point (un vecteur, ou ce que rend une fonction). */
  function mot(t, p, sorte = '') { const s = document.createElement('span'); s.textContent = t; if (sorte) s.className = sorte; marques.append(s); const o = { s, p }; mots.push(o); return o; }
  const nue = (nom, ech) => { const o = monde.copie(nom, false); o.scale.setScalar(ech); for (const n of ['pelote_g', 'pelote_d', 'langue']) { const p = monde.piece(o, n); if (p) p.visible = false; } return { o, ailes: [monde.piece(o, 'aile_g'), monde.piece(o, 'aile_d')] }; };
  const bat = (b, k) => { b.ailes[0].rotation.x = k; b.ailes[1].rotation.x = -k; };
  const ombre = (() => { let t = null; return (r) => { t = t || monde.texOmbre(); const o = new T.Mesh(new T.PlaneGeometry(r * 2, r * 2), new T.MeshBasicMaterial({ map: t, transparent: true, depthWrite: false, opacity: .7 })); o.rotation.x = -Math.PI / 2; o.renderOrder = 1; return o; }; })();
  const cap = a => [Math.sin(a * RAD), -Math.cos(a * RAD)];      // un cap du pré → une direction [u, v]

  // ---------------------------------------------------------------- le rayon
  const axe = cel => { const s = cel.r - R0, q = cel.c - 12 - Math.ceil(s / 2); return [q, s]; };
  const cellule = (q, s) => monde.cellule(12 + q + Math.ceil(s / 2), R0 + s), O = cellule(0, 0), lieuDe = (q, s) => { const c = cellule(q, s); return [c.x - O.x, c.y - O.y]; };
  function rayonScene(s) {
    const pose = s.pose || {}, fixes = ['miel', 'nectar', 'ferme', 'couvain', 'pollen', 'oeuf', 'larve'], etat = c => { const e = pose[axe(c).join()] || (s.pose ? s.fond : s.fond || 'vide') || 'vide'; return fixes.includes(e) ? e : 'vide'; };
    G.position.set(O.x, O.y, 0); monde.dedans.add(G); if (monde.lieu !== 'ruche') monde.allerA('ruche'); const k = JSON.stringify([s.pose, s.fond]); if (k !== garde) { monde.garnirAvec(s.chaud ? () => 'ferme' : etat); garde = k; }
    for (const c in pose) if (pose[c] === 'naissance') { const [q, t] = c.split(',').map(Number); monde.poser(cellule(q, t), 'naissance'); garde = ''; }
    if (s.formes || s.egales || s.galerie || s.arbre || s.parts) { const o = met(new T.Mesh(new T.PlaneGeometry(70, 50), mat(0x7a4716, .9)), 0, 0, .12); o.receiveShadow = true; }      // une planche de bois devant le rayon
    for (const c of s.rond || []) bague(...lieuDe(...c), 1.16, .2, ROUGE, .16);
    for (const m of s.marques || []) { const [x, y] = lieuDe(m.q, m.s); mot(m.t, P(x, y - (s.rond ? 1.25 : .1), .2)); }
  }
  /** Une alvéole à n côtés, creuse comme les vraies ; pts : ses coins. */
  function piece(pts, m, plein) {
    const c = pts.reduce((a, p) => [a[0] + p[0] / pts.length, a[1] + p[1] / pts.length], [0, 0]), f = new T.Shape(), t = new T.Path(), k = .84; pts.forEach((p, i) => { f[i ? 'lineTo' : 'moveTo'](p[0], p[1]); }); f.closePath();
    pts.slice().reverse().forEach((p, i) => { t[i ? 'lineTo' : 'moveTo'](c[0] + (p[0] - c[0]) * k, c[1] + (p[1] - c[1]) * k); }); t.closePath(); f.holes.push(t);
    const o = new T.Mesh(new T.ExtrudeGeometry(f, { depth: .5, bevelEnabled: true, bevelThickness: .04, bevelSize: .03, bevelSegments: 1 }), m); o.castShadow = true; met(o, 0, 0, .16);
    const b = new T.Shape(); pts.forEach((p, i) => { b[i ? 'lineTo' : 'moveTo'](c[0] + (p[0] - c[0]) * .86, c[1] + (p[1] - c[1]) * .86); }); met(new T.Mesh(new T.ShapeGeometry(b), plein || miel), 0, 0, .3); return c;
  }
  const regulier = (n, x, y, r, a0) => Array.from({ length: n }, (_, i) => [x + r * Math.cos(a0 + i * TAU / n), y + r * Math.sin(a0 + i * TAU / n)]);
  function formes({ n, k, ecrit, trou }) {
    const cote = n < 7 ? 3 : 2.3, r = cote / 2 / Math.sin(Math.PI / n), a = coin(n) * RAD, deb = -Math.PI / 2 + (TAU - k * a) / 2;      // le trou s'ouvre vers le bas
    for (let i = 0; i < k; i++) { const b = deb + (i + .5) * a, pts = regulier(n, Math.cos(b) * r, Math.sin(b) * r, r, b + Math.PI); piece(pts, i % 2 ? cire2 : cire); if (ecrit) mot(nb(coin(n)) + '°', P(Math.cos(b) * 1.25, Math.sin(b) * 1.25, .7), 'petit'); }
    if (trou && TAU - k * a > .01) { const m = plat(0xe0321c, { transparent: true, opacity: .55 }), l = Math.min(3.4, r * 2), f = new T.Shape(); f.moveTo(0, 0); for (let i = 0; i <= 12; i++) { const b = -Math.PI / 2 + (i / 12 - .5) * (TAU - k * a); f.lineTo(Math.cos(b) * l, Math.sin(b) * l); } f.closePath(); met(new T.Mesh(new T.ShapeGeometry(f), m), 0, 0, .2); mot('?', P(0, -l * .68, .3)); }
    rond(0, 0, .3, ROUGE, .78);
  }
  function rangee(l, aire, ecrit) {
    const pas = 4.9, x0 = -(l.length - 1) / 2 * pas;
    l.forEach((n, i) => { const r = Math.sqrt(aire / (n / 2 * Math.sin(TAU / n))), x = x0 + i * pas, pts = regulier(n, x, n === 3 ? -.45 : 0, r, n === 4 ? Math.PI / 4 : n % 2 || n === 6 ? Math.PI / 2 : Math.PI / 2 + Math.PI / n); piece(pts, i % 2 ? cire2 : cire); ecrit(n, x, pts); });
  }
  function danseuse(d, i) {
    const b = nue('abeille', 1.55), g = new T.Group(), x = d.x || 0, u = [Math.sin(d.a * RAD), Math.cos(d.a * RAD)], L = .9 + .32 * d.T; b.o.rotation.x = Math.PI / 2; g.add(b.o); G.add(g);
    const trace = bande([0, 0], [0, 1], .34, ORANGE, .22); S.vifs.push((t, dt) => {
      const T2 = RETOUR, k = (t + i * .7) % (2 * (d.T + T2)), cote = k < d.T + T2 ? 1 : -1, p = k % (d.T + T2); let px, py, c, w = 0; const fre = p < d.T;
      if (fre) { const s = -L + 2 * L * p / d.T; w = Math.sin(t * (calme ? 16 : 38)); px = u[0] * s + u[1] * w * .16; py = u[1] * s - u[0] * w * .16; c = Math.atan2(u[1], u[0]) + w * .32; }
      else { const a = (p - d.T) / T2 * Math.PI, q = Math.cos(a) * L, s = Math.sin(a) * L * .95 * cote; px = u[0] * q + u[1] * s; py = u[1] * q - u[0] * s; c = Math.atan2(-u[1] * Math.sin(a) - u[0] * Math.cos(a) * cote, -u[0] * Math.sin(a) + u[1] * Math.cos(a) * cote); }
      g.position.set(x + px, py, .5); g.rotation.z = c; bat(b, fre ? .5 + .3 * w : .1); const s = fre ? -L + 2 * L * p / d.T : -L; trace.visible = fre && s > -L + .1; if (trace.visible) { trace.scale.x = s + L; trace.position.set(x + u[0] * (s - L) / 2, u[1] * (s - L) / 2, .22); trace.rotation.z = Math.atan2(u[1], u[0]); }
      if (montre && montre.i === i) montre.fre = fre;
    }); S.danseuses = [...(S.danseuses || []), { x, y: 0, i }];
  }
  function cadranRayon(pas, a) {      // le haut est vers le soleil : des traits tous les « pas » degrés
    const r = 5; for (let k = 0; k < 360; k += pas) { const c = [Math.sin(k * RAD), Math.cos(k * RAD)], g = k % 90 === 0; bande([c[0] * (r - (g ? .75 : .45)), c[1] * (r - (g ? .75 : .45))], [c[0] * r, c[1] * r], g ? .2 : .13, k ? BLANC : SOLEIL, .24); }
    pointille([0, .4], [0, 4.1], .1, FAIBLE, .2); const c = [Math.sin(a * RAD), Math.cos(a * RAD)]; pointille([c[0] * 2, c[1] * 2], [c[0] * 4.4, c[1] * 4.4], .14, ORANGE, .21); soleil(0, 5.75, .34);
  }
  function arbre(rangs) {
    const h = 2.9, y0 = -(rangs.length - 1) * h / 2, X = []; rangs.forEach((r, k) => { X[k] = []; if (!k) X[0][0] = 0; else { const l = Math.max(...rangs.map(x => x.length)) * 2.4, p = r.length === 1 ? 0 : Math.min(3.4, l / r.length); r.forEach((_, i) => { X[k][i] = (i - (r.length - 1) / 2) * p; }); } });
    S.betes = []; rangs.forEach((r, k) => { let j = 0; if (k) rangs[k - 1].forEach((x, i) => { for (let m = 0; m < (x === 'F' ? 2 : 1); m++) bande([X[k - 1][i], y0 + (k - 1) * h + 1], [X[k][j++], y0 + k * h - .95], .13, FAIBLE, .2); });
      r.forEach((x, i) => { if (x === 'F') rond(X[k][i], y0 + k * h, 1.12, FEMELLE, .25); else { const c = met(new T.Mesh(new T.PlaneGeometry(1.9, 1.9), MALE), X[k][i], y0 + k * h, .25); c.renderOrder = 4; } const b = nue(x === 'F' ? 'reine' : 'faux_bourdon', x === 'F' ? 1.1 : 1.15), g = new T.Group(); b.o.rotation.x = Math.PI / 2; if (x === 'F') b.o.position.x = .15; g.add(b.o); g.rotation.z = Math.PI / 2; met(g, X[k][i], y0 + k * h, .6); b.ailes[0].rotation.y = .6; b.ailes[1].rotation.y = -.6; S.betes.push({ id: [k, i], x: X[k][i], y: y0 + k * h, g, joie: 0 }); }); });
    for (const b of S.betes) S.vifs.push((t, dt) => { if (b.joie > 0) b.joie -= dt; b.g.position.z = .6 + Math.max(0, b.joie) * Math.abs(Math.sin(t * 9)); });
  }
  function parts({ sucre, eau }) {      // des alvéoles d'un même poids : le sucre d'abord, l'eau ensuite
    const n = sucre + eau, c = n > 24 ? 7 : 6, E = new T.MeshStandardMaterial({ color: 0x3aa7ea, roughness: .15, emissive: 0x0f5f9a, emissiveIntensity: .4 }), l = Math.ceil(n / c); S.gouttes = [];
    for (let i = 0; i < n; i++) { const r = Math.floor(i / c), x = (i % c - (c - 1) / 2 + (r % 2 ? .25 : -.25)) * 1.95, y = ((l - 1) / 2 - r) * 1.68, g = new T.Group(); const o = new T.Mesh(new T.CircleGeometry(.84, 6), i < sucre ? miel : E); o.rotation.z = Math.PI / 6; o.position.z = .22; const b = new T.Mesh(new T.RingGeometry(.84, 1.06, 6, 1), i % 2 ? cire : cire2); b.rotation.z = Math.PI / 6; b.position.z = .2; g.add(o, b); met(g, x, y, 0); S.gouttes.push({ x, y, eau: i >= sucre, o, parti: 0, k: 1 }); }
    for (const q of S.gouttes) S.vifs.push((t, dt) => { q.k = mel(q.k, q.parti ? 0 : 1, Math.min(1, dt * 7)); q.o.scale.setScalar(Math.max(.001, q.k)); });
    S.large = [c * 1.95 + 1.6, l * 1.68 + 1.2];
  }

  // ---------------------------------------------------------------- le pré
  const fleur = (esp, u, w, e, r) => { const o = monde.copie(esp, false), c = monde.piece(o, 'corolle'); o.scale.set(e, e * .35, e); o.rotation.y = r; c.scale.set(1.5, 2.2, 1.5); met(ombre(e * 1.1), u, .03, w); return met(o, u, 0, w); };
  function preScene(s) {
    G.position.set(0, 0, 0); sol.add(G); if (monde.lieu !== 'pre') monde.allerA('pre');
    if (s.ruche) { const r = monde.copie('ruche', false); r.scale.setScalar(.5); met(ombre(2.1), 0, .03, 0); met(r, 0, 0, 0); }
    if (s.cadran) {
      const r = 4.6; for (let a = 0; a < 360; a += s.cadran) { const c = cap(a), g = a % 90 === 0; bande([c[0] * (r - (g ? .7 : .4)), c[1] * (r - (g ? .7 : .4))], [c[0] * r, c[1] * r], g ? .2 : .13, BLANC, .06); }
      const c = cap(s.soleil); soleil(c[0] * 8.6, c[1] * 8.6, .62); pointille([c[0] * 1.9, c[1] * 1.9], [c[0] * 7.2, c[1] * 7.2], .14, SOLEIL, .07);
      if (s.avant !== undefined) { const d = cap(s.avant), m = plat(0xffe9a0, { transparent: true, opacity: .55 }); soleil(d[0] * 8.6, d[1] * 8.6, .5, .2, m); }
      if (s.massifs.length === 1) { const d = cap(s.massifs[0].a); pointille([d[0] * 1.9, d[1] * 1.9], [d[0] * 6, d[1] * 6], .14, ORANGE, .07); }
      for (const m of s.massifs) { const d = cap(m.a), x = d[0] * 7.1, y = d[1] * 7.1; fleur(m.esp, x - .7, y + .4, 1.05, 1); fleur(m.esp, x + .75, y + .3, 1, 3); fleur(m.esp, x, y - .7, 1.05, 5); }
    }
    if (s.nid) {
      rond(...s.nid, .95, plat(0x9a6a40), .05); rond(...s.nid, .5, plat(0x4a2c14), .08); S.fl = s.fleurs.map((f, i) => { fleur(f.esp, f.u, f.v, 1.15, i); return [f.u, f.v]; });
      const b = nue('abeille', 1.05), g = new T.Group(); b.o.scale.set(1, 1.35, 1.45); b.o.traverse(o => { if (o.isMesh && o.material.vertexColors && !o.material.transparent) { o.material = o.material.clone(); o.material.color.set(0xa98a6a); } }); { const c = new T.Mesh(new T.SphereGeometry(.27, 12, 10), mat(0xffffff, .9)); c.position.set(-.62, -.02, 0); c.scale.set(.7, 1, 1); b.o.add(c); const j = new T.Mesh(new T.TorusGeometry(.25, .09, 8, 16), mat(0xffd21a, .9)); j.rotation.y = Math.PI / 2; j.position.set(.24, 0, 0); b.o.add(j); } g.add(b.o); G.add(g); const om = ombre(.9); G.add(om); S.bourdon = { u: s.nid[0], v: s.nid[1], a: 0, file: [] };
      S.vifs.push((t, dt) => { const q = S.bourdon, p = q.file[0]; if (p) { const dx = p[0] - q.u, dy = p[1] - q.v, d = Math.hypot(dx, dy), k = Math.min(d, dt * (calme ? 60 : 13)); if (d > .01) { q.u += dx / d * k; q.v += dy / d * k; q.a = Math.atan2(-dy, dx); } if (d <= k + .01) q.file.shift(); } g.position.set(q.u, 1.5 + Math.sin(t * 3) * .08, q.v); g.rotation.y = q.a; om.position.set(q.u + .2, .12, q.v + .2); bat(b, .3 + .8 * Math.sin(t * 60)); });
      S.route = new T.Group(); G.add(S.route); if (s.chemin) tracer(s.chemin, true);
    }
    if (s.cartes) cartes(s.cartes);
  }
  function tracer(l, retour) {      // le chemin du bourdon, avec la longueur de chaque morceau
    for (const m of mots.filter(m => m.route)) { m.s.remove(); mots.splice(mots.indexOf(m), 1); } const F = G, mis = [], pts = [S.nid, ...l, ...(retour ? [S.nid] : [])]; S.route.clear(); G = S.route;
    for (let i = 1; i < pts.length; i++) { const [a, b] = [pts[i - 1], pts[i]]; bande(a, b, .3, ORANGE, .14); const ou = k => [a[0] + (b[0] - a[0]) * k, a[1] + (b[1] - a[1]) * k], loin = q => Math.min(9, ...mis.map(m => Math.hypot(m[0] - q[0], m[1] - q[1]))), q = [.5, .36, .64, .26, .74].map(ou).find((q, i) => i > 3 || loin(q) > 1.7); mis.push(q); mot(String(ecart(a, b)), P(q[0], q[1], .2), 'petit').route = true; } G = F;      // deux longueurs ne se cachent pas, même là où le chemin se croise
  }
  function cartes(c) {
    const n = c.cote, pas = 12.4 / n, xy = i => [(i % n - (n - 1) / 2) * pas, (Math.floor(i / n) - (n - 1) / 2) * pas], K = n * n, k = pas * .9; const rang = c.teintes.filter(i => i !== c.bleu); S.bleu = xy(c.bleu);
    for (let i = 0; i < K; i++) {
      const g = 235 - rang.indexOf(i) * (205 / (K - 2)), co = i === c.bleu ? 0x2f6fe0 : c.blanches ? 0xf6f3ea : c.noires ? 0x1c1c1e : (g << 16 | g << 8 | g), [x, y] = xy(i), o = new T.Mesh(new T.BoxGeometry(k, .1, k), plat(Math.round(co))); met(o, x, .06, y);
      if (c.coupes === 'vides' || c.coupes === 'bleu' && i === c.bleu || c.coupes === 'gris' && i === (c.bleu + 1) % K) { const p = monde.copie('coupelle', false); p.scale.setScalar(k * .13 * (c.double ? 1.6 : 1)); monde.piece(p, 'eau').visible = c.coupes !== 'vides'; met(p, x, .1, y); }
    }
    const P0 = []; c.abeilles.forEach((m, i) => { const [x, y] = xy(i), e = k * .5; for (let j = 0; j < m; j++) { const r = m < 4 ? e * .58 : e * Math.sqrt((j + .9) / m) * .94, a = m < 4 ? j * TAU / m + i : j * 2.39996; P0.push([x + Math.cos(a) * r, y + Math.sin(a) * r, a + 2, m < 4 ? 1.5 : 1]); } });
    essaim(P0, k * .17);
  }
  /** Des abeilles par dizaines en trois dessins : le corps et les deux ailes, copiés par la carte graphique. */
  function essaim(l, e) {
    const o = nue('abeille', 1).o, N = l.length, pieces = []; o.updateMatrixWorld(true); o.traverse(m => { if (!m.isMesh || /langue|pelote/.test(m.name + (m.parent && m.parent.name))) return; const im = new T.InstancedMesh(m.geometry, m.material, N); im.frustumCulled = false; im.renderOrder = 5; G.add(im); pieces.push([im, m.matrixWorld.clone()]); });
    const M = new T.Matrix4(), M2 = new T.Matrix4(), q = new T.Quaternion(), Y = new V3(0, 1, 0), pos = new V3(), ech = new V3(e, e, e), dep = l.map((_, i) => [-11 - (i % 5) * .8, (i % 7 - 3) * 1.6]); const t1 = monde.temps; let pose = false;
    S.vifs.push(() => { if (pose) return; const t = monde.temps - t1; pose = true; l.forEach((p, i) => { const k = calme ? 1 : doux((t - i % 9 * .09) / 1.3), d = dep[i]; if (k < 1) pose = false; const x = mel(d[0], p[0], k), y = mel(d[1], p[1], k); M.compose(pos.set(x, .28 + Math.sin(k * Math.PI) * 1.6, y), q.setFromAxisAngle(Y, k < 1 ? Math.atan2(d[1] - p[1], p[0] - d[0]) : p[2]), ech.setScalar(e * p[3])); for (const [im, m] of pieces) im.setMatrixAt(i, M2.multiplyMatrices(M, m)); }); for (const [im] of pieces) im.instanceMatrix.needsUpdate = true; });
  }

  // ---------------------------------------------------------------- la flèche du pré, et l'abeille qui part
  function fleche(a) { if (!S.fl3) { const g = new T.Group(), F = G; G = g; const f = new T.Shape(); f.moveTo(-.17, 0); f.lineTo(.17, 0); f.lineTo(.17, 2.9); f.lineTo(.6, 2.9); f.lineTo(0, 4.1); f.lineTo(-.6, 2.9); f.lineTo(-.17, 2.9); f.closePath(); const o = new T.Mesh(new T.ShapeGeometry(f), ORANGE); o.rotation.x = -Math.PI / 2; o.position.y = .2; o.renderOrder = 6; g.add(o); G = F; G.add(g); S.fl3 = g; } S.fl3.rotation.y = -a * RAD; }
  function envoie(a) {      // rend une promesse : l'abeille est arrivée
    const b = nue('abeille', 1.2), g = new T.Group(), c = cap(a); g.add(b.o); G.add(g); let t = 0; if (S.part) G.remove(S.part); S.part = g; g.rotation.y = Math.atan2(-c[1], c[0]);
    return new Promise(ok => { vol = dt => { t += dt / (calme ? .3 : 1.1); const k = doux(t) * 7.1; g.position.set(c[0] * k, 2, c[1] * k); bat(b, .3 + .8 * Math.sin(monde.temps * 60)); if (t >= 1.15) { vol = null; ok(); } }; });
  }

  // ---------------------------------------------------------------- une scène, l'appareil, le doigt
  function vide() { for (const m of mots) m.s.remove(); mots = []; marques.textContent = ''; vol = null; montre = null; if (G) { G.removeFromParent(); G.traverse(o => { if (o.isMesh && !o.isInstancedMesh && o.geometry && o.geometry.type !== 'BufferGeometry') o.geometry.dispose(); }); } G = null; }
  const M = {
    scene: null, pret: 0, get s() { return S; }, temps: () => monde.temps - t0,
    montre(s) {
      vide(); S = { ...s, vifs: [] }; G = new T.Group(); t0 = monde.temps; monde.releve = M; M.scene = s.lieu === 'pre' ? sol : null;
      if (s.lieu === 'pre') preScene(s); else {
        rayonScene(s); if (s.formes) formes(s.formes);
        if (s.egales) rangee(s.egales, 9, (n, x, pts) => { mot(nb(s.cotes[n]) + '\u00a0mm', P((pts[0][0] + pts[1][0]) / 2 + (n === 4 ? 0 : -.1), (pts[0][1] + pts[1][1]) / 2 + .25, .8), 'petit'); }); if (s.galerie) rangee(s.galerie, 9, (n, x) => { if (s.ecrit) mot(nb(coin(n)) + '°', P(x, 0, .8)); });
        if (s.danses) { if (s.rapporteur) cadranRayon(s.rapporteur, s.danses[0].a); s.danses.forEach(danseuse); } if (s.arbre) arbre(s.arbre); if (s.parts) parts(s.parts); if (s.chaud) S.lus = {};
      }
      cadre();
    },
    ferme() { if (!monde.releve) return; vide(); S = null; garde = null; monde.releve = null; M.scene = null; camera.clearViewOffset(); camera.up.set(0, 1, 0); },
    libre(...z) { if (z[2] - z[0] > 40 && z[3] - z[1] > 40) { zone = z; if (S) cadre(); } },
    maj(dt) { if (!S) return; for (const f of S.vifs) f(monde.temps - t0, dt); if (vol) vol(dt); if (montre && montre.de !== null && montre.a === null) montre.vu = monde.temps - montre.de; cadre(); for (const m of mots) { const p = ecran(m.p); m.s.style.transform = `translate(${p.x.toFixed(1)}px,${p.y.toFixed(1)}px) translate(-50%,-50%)`; } },
    fleche, envoie, tracer(l, retour) { tracer(l, retour); },
    vole(p) { S.bourdon.file.push(p); }, nidBourdon() { S.bourdon.file = []; S.bourdon.u = S.nid[0]; S.bourdon.v = S.nid[1]; },
    // le chronomètre : à l'heure de la scène, pour qu'un appareil lent ne soit pas puni
    chrono(i) { montre = { i, de: null, a: null, vu: 0, fre: false }; return montre; }, lance() { montre.de = monde.temps; montre.a = null; montre.vu = 0; }, arrete() { montre.a = monde.temps; montre.vu = montre.a - montre.de; return montre.vu; },
    remplit(q, s, etat) { monde.poser(cellule(q, s), etat, { anime: true, niveau: .02, vers: .85 }); garde = ''; }, etat: (q, s) => (cellule(q, s) || {}).etat,
    signale(q, s) { bague(...lieuDe(q, s), 1.1, .18, SOLEIL, .25); }, signaleBete(id) { const b = S.betes.find(b => b.id.join() === id.join()); bague(b.x, b.y, 1.25, .1, ROUGE, .28); },
    joie(id) { const b = S.betes.find(b => b.id.join() === id.join()); b.joie = 1.2; bague(b.x, b.y, 1.2, .16, SOLEIL, .3); },
    goutte(i, parti) { const q = S.gouttes[i]; q.parti = parti; if (parti) monde.jetRuche(O.x + q.x, O.y + q.y, .8, 0xbfe6ff, 7, { force: .6, plat: true, poids: 0, monte: 1.5, taille: .3 }); }, get gouttes() { return S.gouttes; },
    degres(q, s) { const c = S.chaud; return c.haut - c.pente * anneau(q - c.foyer[0], s - c.foyer[1]); },
    mesure(q, s) { const k = q + ',' + s, t = M.degres(q, s), [x, y] = lieuDe(q, s); if (!S.lus[k]) { S.lus[k] = true; const f = Math.max(0, Math.min(1, (t - 12) / 23)), o = rond(x, y, .8, plat(new T.Color().setHSL(.6 - .6 * f, .85, .62)), .22); o.geometry.dispose(); o.geometry = new T.CircleGeometry(.84, 6); o.rotation.z = Math.PI / 6; mot(nb(t) + '°', P(x, y, .3)); } return t; },
    ouvre() { const c = S.chaud; for (const [q, s] of disque(Math.floor((c.haut - 33) / c.pente + 1))) { const a = q + c.foyer[0], b = s + c.foyer[1]; if (cellule(a, b) && !S.lus[a + ',' + b]) monde.poser(cellule(a, b), 'larve', { anime: true }); } garde = ''; },
    touche(px, py) {
      if (!S) return null; const p = auSol(px, py), x = pre() ? p.x : p.x - O.x, y = pre() ? p.z : p.y - O.y, pres = (l, r) => { let m = null, dm = r; l.forEach((q, i) => { const d = Math.hypot(q.x - x, q.y - y); if (d < dm) { dm = d; m = i; } }); return m; };
      const r = { x, y }; if (S.fl) r.fleur = pres([...S.fl, S.nid].map(f => ({ x: f[0], y: f[1] })), 1.9); if (S.cadran) r.cap = (Math.atan2(x, -y) / RAD + 360) % 360; if (S.betes) { const i = pres(S.betes, 1.5); r.bete = i === null ? null : S.betes[i].id; } if (S.danseuses) { const i = pres(S.danseuses, 3.6); r.danse = i; } if (S.gouttes) r.goutte = pres(S.gouttes, 1.1);
      if (!pre()) { let m = null, dm = 1.15; for (const c of monde.cellules) { const d = Math.hypot(c.x - p.x, c.y - p.y); if (d < dm) { dm = d; m = c; } } r.cel = m && axe(m); } return r;
    },
    /** Ce qui est posé, et un point de la scène → des pixels (pour les robots). */
    get reperes() { return S; }, get fretille() { return !!montre && montre.fre; },
    versEcran(x, y) { return ecran(P(x, y, 0)); }, lieuDe
  };
  const w = new V3(); function ecran(p) { w.copy(p); if (!pre()) { w.x += O.x; w.y += O.y; } w.project(camera); return { x: (w.x + 1) / 2 * monde.largeur, y: (1 - w.y) / 2 * monde.haut }; }
  function auSol(px, py) { ptr.set(px / monde.largeur * 2 - 1, 1 - py / monde.haut * 2); rayon.setFromCamera(ptr, camera); const o = rayon.ray.origin, d = rayon.ray.direction, k = pre() ? -o.y / d.y : -o.z / d.z; return new V3(o.x + d.x * k, o.y + d.y * k, o.z + d.z * k); }
  function cadre() {      // bien en face, au milieu de ce que le panneau laisse libre
    const [a, b, c, d] = zone, W = monde.largeur, H = monde.haut, [l, h] = S.large || [S.w, S.h], vue = Math.max(l * H / (c - a), h * H / (d - b)), dist = vue / 2 / Math.tan(camera.fov * RAD / 2);
    camera.setViewOffset(W, H, W / 2 - (a + c) / 2, H / 2 - (b + d) / 2, W, H); if (pre()) { camera.up.set(0, 0, -1); camera.position.set(0, dist, 0); camera.lookAt(0, 0, 0); } else { camera.up.set(0, 1, 0); camera.position.set(O.x, O.y, dist); camera.lookAt(O.x, O.y, 0); } camera.updateMatrixWorld(true);
  }
  return M;
}
