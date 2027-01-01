// Le grand safari — les relevés : le vrai terrain vu du ciel, avec ce que l'on y pose pour compter et mesurer (carreaux, mètres, empreintes, cartes).
// Un troupeau de cent bêtes en 3D serait bien trop lourd : chaque bête est un « tampon », l'animal du jeu lui-même, photographié d'en haut une seule fois, puis posé à plat (deux triangles).
// Repère d'une scène : en mètres, u vers la droite, v vers le bas, (0, 0) au milieu. Les scènes viennent de grands.js ; les questions, d'enquetes.js.
import { THREE, M, lieu, solVu, releve } from './monde.js';
import { centre } from './grands.js';

const V3 = THREE.Vector3, calme = matchMedia('(prefers-reduced-motion: reduce)').matches;
// k : le milieu ; dr, s : le centre ; tour : un quart de tour de plus (u le long de la piste) ; W, H : ce qu'il faut voir ; penche : 0, droit au-dessus ; plus, l'appareil se penche et l'on reconnaît mieux les animaux
const LIEUX = {
  plaine: { k: 0, dr: 4, s: 0, W: 41, H: 33, penche: .6 }, troupe: { k: 0, dr: 6, s: 2, W: 37, H: 29, penche: .8 }, course: { k: 0, dr: 4, s: 12, W: 40, H: 9, penche: .8 }, mare: { k: 0, dr: 22, s: 4, W: 36, H: 27, penche: .8 }, dunes: { k: 3, dr: 10, s: -1, W: 43, H: 35, penche: 0 },
  ombre: { k: 0, dr: 10, s: 0, tour: 1, W: 20, H: 9, penche: 1.05 }, berge: { k: 1, dr: 12, s: -4, W: 17.5, H: 13.5, penche: 0 }, mer: { k: 2, dr: 52, s: 0, W: 41.5, H: 33.5, penche: .45 }
};
const LUMIERES = [{ az: [-.5, .5], force: [1.5, 2.6], teinte: '#ffe0b4', bete: '#ffe6c8' }, { az: [.3, .95], force: [1.8, 3.2], teinte: '#fff2dc', bete: '#ffffff' }, { az: [1.2, 1.15], force: [1.9, 3.4], teinte: '#fffaf0', bete: '#ffffff' }, { az: [2.9, .2], force: [2.1, 1.9], teinte: '#e6b4a6', bete: '#dcbcb8' }];
const PLATE = new THREE.PlaneGeometry(1, 1).rotateX(-Math.PI / 2);
const o3 = new THREE.Object3D(), v1 = new V3(), rayon = new THREE.Raycaster(), plan = new THREE.Plane(new V3(0, 1, 0), 0);

// ------------------------------------------------------------------ les tampons : chaque animal vu par l'appareil, et son ombre vue de côté
const profils = {};
function pose(b, sc) {                                     // l'animal au repos, seul dans une petite scène ; rend de quoi tout remettre en place
  const parent = b.g.parent, p0 = b.g.position.clone(), r0 = b.g.rotation.clone(), vu = b.g.visible, os = b.noms.map(n => b.os[n].o.quaternion.clone()), y0 = b.arm.position.y;
  b.g.visible = true; sc.add(b.g); b.g.position.set(0, 0, 0); b.g.rotation.set(0, 0, 0); b.arm.position.y = b.armY;
  for (const n of b.noms) b.os[n].o.quaternion.copy(b.os[n].repos);
  b.g.updateMatrixWorld(true); b.peau.skeleton.update();
  const po = b.peau.geometry.attributes.position, bo = new THREE.Box3(); for (let i = 0; i < po.count; i += 3) bo.expandByPoint(b.peau.applyBoneTransform(i, v1.fromBufferAttribute(po, i)).applyMatrix4(b.peau.matrixWorld));
  return { bo, remet() { parent.add(b.g); b.g.position.copy(p0); b.g.rotation.copy(r0); b.g.visible = vu; b.arm.position.y = y0; b.noms.forEach((n, i) => b.os[n].o.quaternion.copy(os[i])); b.g.updateMatrixWorld(true); } };
}
function tire(sc, cam, l, h) {                            // dessine la petite scène sur une image transparente
  const r = M.rendu, cible = new THREE.WebGLRenderTarget(l, h, { samples: 4 }), px = new Uint8Array(l * h * 4), ombre = r.shadowMap.enabled, c0 = r.getClearColor(new THREE.Color()).clone(), a0 = r.getClearAlpha();
  r.shadowMap.enabled = false; r.setRenderTarget(cible); r.setClearColor(0, 0); r.clear(); r.render(sc, cam); r.readRenderTargetPixels(cible, 0, 0, l, h, px); r.setRenderTarget(null); r.setClearColor(c0, a0); r.shadowMap.enabled = ombre; cible.dispose();
  const t = document.createElement('canvas'); t.width = l; t.height = h; const x = t.getContext('2d'), im = x.createImageData(l, h), s = v => 255 * (v <= .0031308 ? 12.92 * v : 1.055 * Math.pow(v, 1 / 2.4) - .055);
  for (let j = 0; j < h; j++) for (let i = 0; i < l; i++) { const a = ((h - 1 - j) * l + i) * 4, b = (j * l + i) * 4, A = px[a + 3] / 255; for (let q = 0; q < 3; q++) im.data[b + q] = A ? s(Math.min(1, px[a + q] / 255 / A)) : 0; im.data[b + 3] = px[a + 3]; }
  x.putImageData(im, 0, 0); return t;
}
const toileVide = (l, h) => { const t = document.createElement('canvas'); t.width = l; t.height = h; return [t, t.getContext('2d')]; };
function texture(t) { const x = new THREE.CanvasTexture(t); x.colorSpace = THREE.SRGBColorSpace; x.anisotropy = 4; return x; }
function eclaire(sc) { sc.fog = new THREE.Fog(0xffffff, 900, 1000); sc.add(new THREE.HemisphereLight(0xffffff, 0xb0a080, 2.3)); const l = new THREE.DirectionalLight(0xfff4e0, 2.1); l.position.set(-4, 9, -5); sc.add(l); }
function silhouette(t, coul, flou, l, h, dx = 0, dy = 0) { const [a, x] = toileVide(l, h); x.drawImage(t, 0, 0); x.globalCompositeOperation = 'source-in'; x.fillStyle = coul; x.fillRect(0, 0, l, h); const [b, y] = toileVide(l, h); y.filter = `blur(${flou}px)`; y.drawImage(a, dx, dy); return b; }
// Une planche de seize cases : chaque animal y est photographié sous l'angle exact de l'appareil, allant un peu vers nous ou un peu au loin ; l'autre côté est son reflet.
const CASE = 256, CAPS = [.34, -.3]; let planche = null, prises = {}, nCases = 0;
function cliche(id, cap, penche) {
  const nom = [id, cap, penche].join(); if (prises[nom]) return prises[nom];
  if (!planche) { const [t] = toileVide(CASE * 4, CASE * 4); planche = texture(t); } if (nCases === 16) { nCases = 0; prises = {}; }
  const sc = new THREE.Scene(), b = M.betes[id]; eclaire(sc); const { bo, remet } = pose(b, sc); b.vif.vu(1); b.g.rotation.y = -cap; b.g.updateMatrixWorld(true);
  const c = bo.getCenter(new V3()), T = bo.getSize(new V3()).length() * 1.02, d = new V3(0, Math.cos(penche), Math.sin(penche)), cam = new THREE.OrthographicCamera(-T / 2, T / 2, T / 2, -T / 2, .1, 90); c.applyAxisAngle(new V3(0, 1, 0), -cap);
  cam.position.copy(c).addScaledVector(d, 40); cam.up.set(0, Math.sin(penche) + .001, -Math.cos(penche)); cam.lookAt(c); cam.updateMatrixWorld(true);
  const t = tire(sc, cam, CASE, CASE); remet(); const n = nCases++, x = planche.image.getContext('2d'); x.clearRect(n % 4 * CASE, (n >> 2) * CASE, CASE, CASE); x.drawImage(t, n % 4 * CASE, (n >> 2) * CASE); planche.needsUpdate = true;
  return prises[nom] = { tuile: [n % 4, 3 - (n >> 2)], taille: T, dec: c.addScaledVector(d, -c.dot(d)), long: bo.max.x - bo.min.x, haut: bo.max.y };
}
/** L'ombre de l'animal : sa silhouette vue de côté ; haut vers le haut de l'image. */
function profil(id) {
  if (profils[id]) return profils[id];
  const sc = new THREE.Scene(), b = M.betes[id]; eclaire(sc); const { bo, remet } = pose(b, sc), L = bo.max.x - bo.min.x, H = bo.max.y, h = 256, l = Math.max(32, Math.round(h * L / H));
  const cam = new THREE.OrthographicCamera(-L / 2, L / 2, H, 0, .1, 60); cam.position.set((bo.max.x + bo.min.x) / 2, 0, bo.max.z + 5); cam.updateMatrixWorld(true);
  const t = tire(sc, cam, l, h); remet(); return profils[id] = { carte: texture(silhouette(t, '#1c1830', 1.2, l, h)), l: L / H };
}

// ------------------------------------------------------------------ ce que l'on pose par terre
const G = new THREE.Group(); G.name = 'releve'; let scene = null, L = null, betes = [], marques = [], cles = {}, jette = [];
const R = { k: 0, lumiere: null, sansBlocs: false, garde: null, tient: null, cadre };
function mat(o, fond = false) { const m = new THREE.MeshBasicMaterial({ transparent: true, depthWrite: false, depthTest: fond, toneMapped: false, fog: false, side: THREE.DoubleSide, ...o }); jette.push(m); return m; }
function ajoute(geo, m, ordre, garder) { const x = new THREE.Mesh(geo, m); x.renderOrder = ordre; x.frustumCulled = false; if (!garder) jette.push(geo); G.add(x); return x; }
/** Une image posée à plat : centre, largeur, hauteur (mètres), angle. */
function colle(carte, u, v, l, h, r, ordre, o = {}, fond) { const x = ajoute(PLATE, mat({ map: carte, ...o }, fond), ordre, true); x.position.set(u, 0, v); x.rotation.y = -r; x.scale.set(l, 1, h); return x; }
/** Des traits épais : [u1, v1, u2, v2, largeur]. */
function traits(l, coul, opacite, ordre, fond) {
  const p = [], ix = []; for (const [a, b, c, d, e] of l) { const n = Math.hypot(c - a, d - b) || 1, x = -(d - b) / n * e / 2, y = (c - a) / n * e / 2, q = p.length / 3; p.push(a + x, 0, b + y, a - x, 0, b - y, c - x, 0, d - y, c + x, 0, d + y); ix.push(q, q + 1, q + 2, q, q + 2, q + 3); }
  const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.Float32BufferAttribute(p, 3)); g.setIndex(ix); return ajoute(g, mat({ color: coul, opacity: opacite }, fond), ordre);
}
function nuee(carte, n, ordre, coul) { const m = new THREE.InstancedMesh(PLATE, mat({ map: carte, ...(coul ? { color: coul } : {}) }), n); m.count = 0; m.frustumCulled = false; m.renderOrder = ordre; G.add(m); return m; }
/** Toutes les bêtes d'une scène en un seul dessin : dans l'ordre, de la plus lointaine à la plus proche. */
function troupe(n) {
  const geo = PLATE.clone(), t = new THREE.InstancedBufferAttribute(new Float32Array(n * 2), 2); geo.setAttribute('tuile', t); jette.push(geo);
  const m = new THREE.InstancedMesh(geo, mat({ map: planche, alphaTest: .05, ...(R.lumiere ? { color: R.lumiere.bete } : {}) }), n); m.material.onBeforeCompile = s => { s.vertexShader = s.vertexShader.replace('#include <common>', 'attribute vec2 tuile;\n#include <common>').replace('#include <uv_vertex>', 'vMapUv = (uv * .992 + .004 + tuile) * .25;'); }; m.material.customProgramCacheKey = () => 'tuile';
  m.count = 0; m.frustumCulled = false; m.renderOrder = 12; G.add(m); return m;
}
function dresse(m, i, b, k = 1, saute = 0) {               // pose la bête i debout, tournée comme le veut son cap
  const p = L.penche || 0, c = Math.cos(b.r), s = Math.sin(b.r), q = cliche(b.id, s > 0 ? CAPS[0] : CAPS[1], p), z = c < 0 ? -1 : 1; o3.position.set(b.u + q.dec.x * z * k, q.dec.y * k + saute, b.v + q.dec.z * k); o3.rotation.set(p, 0, 0); o3.scale.set(q.taille * z * k, 1, q.taille * k); o3.updateMatrix(); m.setMatrixAt(i, o3.matrix);
  m.geometry.attributes.tuile.setXY(i, ...q.tuile); m.geometry.attributes.tuile.needsUpdate = m.instanceMatrix.needsUpdate = true; m.count = Math.max(m.count, i + 1); return q;
}
function place(m, i, u, v, r, l, h = l) { o3.position.set(u, 0, v); o3.rotation.set(0, -r, 0); o3.scale.set(l, 1, h); o3.updateMatrix(); m.setMatrixAt(i, o3.matrix); m.count = Math.max(m.count, i + 1); m.instanceMatrix.needsUpdate = true; }
const images = {};
function dessin(nom, l, h, f) { if (!images[nom]) { const [t, x] = toileVide(l, h); x.lineCap = x.lineJoin = 'round'; f(x); images[nom] = texture(t); } return images[nom]; }
const anneau = () => dessin('anneau', 128, 128, x => { x.lineWidth = 15; x.strokeStyle = '#fff'; x.beginPath(); x.arc(64, 64, 52, 0, 7); x.stroke(); x.lineWidth = 9; x.strokeStyle = '#f07a1c'; x.beginPath(); x.arc(64, 64, 52, 0, 7); x.stroke(); });
const coche = () => dessin('coche', 96, 96, x => { x.fillStyle = '#fff'; x.beginPath(); x.arc(48, 48, 44, 0, 7); x.fill(); x.fillStyle = '#1f6f8b'; x.beginPath(); x.arc(48, 48, 36, 0, 7); x.fill(); x.strokeStyle = '#fff'; x.lineWidth = 11; x.beginPath(); x.moveTo(30, 50); x.lineTo(43, 63); x.lineTo(67, 35); x.stroke(); });
const loupe = () => dessin('loupe', 128, 128, x => { for (const [w, c] of [[17, '#fff'], [9, '#1f6f8b']]) { x.strokeStyle = c; x.lineWidth = w; x.beginPath(); x.arc(54, 54, 42, 0, 7); x.stroke(); x.beginPath(); x.moveTo(86, 86); x.lineTo(114, 114); x.stroke(); } });
const halo = (coul, nom) => dessin('halo' + nom, 256, 256, x => { const g = x.createRadialGradient(128, 128, 40, 128, 128, 126); g.addColorStop(0, coul); g.addColorStop(.72, coul); g.addColorStop(1, coul + '00'); x.fillStyle = g; x.fillRect(0, 0, 256, 256); });
const puce = (nom, coul, f) => dessin(nom, 128, 128, x => { x.fillStyle = '#fff'; x.beginPath(); x.arc(64, 64, 61, 0, 7); x.fill(); x.fillStyle = coul; x.beginPath(); x.arc(64, 64, 52, 0, 7); x.fill(); x.strokeStyle = x.fillStyle = '#fff'; x.lineWidth = 8; f(x); });
const SIGNES = {
  camp: () => puce('camp', '#d8563c', x => { x.beginPath(); x.moveTo(64, 30); x.lineTo(98, 92); x.lineTo(30, 92); x.closePath(); x.fill(); x.fillStyle = '#d8563c'; x.beginPath(); x.moveTo(64, 56); x.lineTo(78, 92); x.lineTo(50, 92); x.closePath(); x.fill(); }),
  puits: () => puce('puits', '#1f6f8b', x => { x.beginPath(); x.moveTo(64, 26); x.bezierCurveTo(64, 26, 94, 62, 94, 76); x.arc(64, 76, 30, 0, Math.PI); x.bezierCurveTo(34, 62, 64, 26, 64, 26); x.fill(); }),
  oasis: () => puce('oasis', '#3f8a3a', x => { x.beginPath(); x.moveTo(60, 100); x.quadraticCurveTo(66, 76, 64, 54); x.stroke(); for (const [a, b] of [[30, 58], [38, 32], [88, 32], [98, 58]]) { x.beginPath(); x.moveTo(64, 52); x.quadraticCurveTo((64 + a) / 2, Math.min(b, 40), a, b); x.stroke(); } }),
  croix: () => dessin('croix', 128, 128, x => { for (const [w, c] of [[38, '#fff'], [24, '#b3261e']]) { x.strokeStyle = c; x.lineWidth = w; x.beginPath(); x.moveTo(30, 30); x.lineTo(98, 98); x.moveTo(98, 30); x.lineTo(30, 98); x.stroke(); } })
};
/** Un mètre posé au sol, du premier au dernier point : un trait à chaque mètre, un nombre tous les « pas », et la longueur totale au bout. */
function metre([u1, v1, u2, v2, total], large, fond) {
  const l = Math.hypot(u2 - u1, v2 - v1), px = l > 12 ? 48 : l > 5 ? 80 : 160, e = large || 1, H = Math.round(px * e), [t, x] = toileVide(Math.round(l * px), H), petit = l < 4.5, pas = l > 24 ? 5 : l > 11 ? 2 : 1, fin = total || String(Math.round(l * 100) / 100).replace('.', ',') + ' m';
  x.fillStyle = '#ffd23c'; x.fillRect(0, 0, t.width, H); x.fillStyle = x.strokeStyle = '#2b2a22'; x.textBaseline = 'alphabetic'; x.lineWidth = H * .05;
  for (let c = 0; c <= l * (petit ? 10 : 2) + .01; c++) { const d = c / (petit ? 10 : 2), plein = Math.abs(d - Math.round(d)) < .001, X = Math.min(t.width - x.lineWidth / 2, Math.max(x.lineWidth / 2, d * px)); x.beginPath(); x.moveTo(X, 0); x.lineTo(X, H * (plein ? .34 : .18)); x.stroke(); }
  x.font = `800 ${Math.round(H * .5)}px "Baloo 2", sans-serif`; const wf = x.measureText(fin).width; x.textAlign = 'right'; if (wf < t.width * .94) x.fillText(fin, t.width - H * .1, H * .88);
  x.textAlign = 'center'; if (!/cm/.test(fin)) for (let d = pas; d < l; d += pas) { const w = x.measureText(d).width; if (d * px + w / 2 < t.width - wf - H * .9) x.fillText(d, d * px, H * .88); }
  const c = texture(t); jette.push(c); return colle(c, (u1 + u2) / 2, (v1 + v2) / 2, l, e, Math.atan2(v2 - v1, u2 - u1), 9, {}, fond);
}
// les empreintes : un creux sombre bordé de boue claire, assez plein pour cacher ce qu'il y a dessous ; l'avant vers la droite. Le caïman laisse aussi la trace de sa queue.
const EMPREINTES = {
  jaguar: (x, e) => { e(70, 64, 30, 34); for (const [a, b] of [[106, 30], [124, 52], [124, 78], [106, 100]]) e(a, b, 15, 12); },
  capucin: (x, e) => { e(58, 66, 30, 20); for (const [a, b, r] of [[98, 44, -.3], [110, 58, -.1], [112, 74, .1], [100, 90, .3]]) e(a, b, 20, 7, r); e(62, 34, 17, 8, -1.1); },
  caiman: (x, e) => { e(52, 64, 32, 21); for (const [a, b, r] of [[94, 32, -.55], [110, 50, -.2], [112, 76, .2], [96, 96, .55]]) e(a, b, 25, 8, r); },
  ranger: (x, e) => { e(88, 64, 34, 25); e(34, 64, 20, 21); }
};
const trace = (qui, pluie) => dessin('trace' + qui + (pluie ? 1 : 0), 148, 128, x => {
  const e = (g, c) => (a, b, r1, r2, r = 0) => { x.fillStyle = c; x.beginPath(); x.ellipse(a, b, r1 + g, r2 + g, r, 0, 7); x.fill(); };
  EMPREINTES[qui](x, e(9, '#c9a06a')); EMPREINTES[qui](x, e(2, '#3a2415')); EMPREINTES[qui](x, e(-3, '#54361f'));
  if (qui === 'ranger') { x.strokeStyle = '#a87a4c'; x.lineWidth = 6; for (const a of [70, 86, 102]) { x.beginPath(); x.moveTo(a, 46); x.lineTo(a + 8, 64); x.lineTo(a, 82); x.stroke(); } }
  if (pluie) { const d = [[40, 52], [58, 74], [70, 50], [34, 76], [82, 66], [100, 50], [104, 78], [62, 30], [88, 96], [118, 62], [46, 98], [110, 34]]; for (const [a, b] of d) { x.fillStyle = '#d9b27c'; x.beginPath(); x.arc(a, b, 8, 0, 7); x.fill(); x.fillStyle = '#7a5433'; x.beginPath(); x.arc(a + 1, b + 1, 5, 0, 7); x.fill(); } }
});

// ------------------------------------------------------------------ monter une scène
function vide() { if (cles.lache) cles.lache(); G.clear(); for (const x of jette) x.dispose(); jette = []; cles = {}; betes = []; marques = []; anim = null; suit = null; }
/** Monte une scène de grands.js sur le terrain. */
export function montre(s) {
  const memeLieu = scene && scene.lieu === s.lieu && !!scene.serre === !!s.serre; vide(); scene = s; L = { ...LIEUX[s.lieu] }; if (s.serre) { L.W = s.serre[0]; L.H = s.serre[1]; }
  const th = L.k * Math.PI / 2, c = lieu(L.k, L.dr, 0); c.x += -Math.sin(th) * L.s; c.z += Math.cos(th) * L.s;
  let y = .1; if (s.lieu === 'mer') y = .35; else for (let i = -3; i <= 3; i++) for (let j = -3; j <= 3; j++) { G.position.copy(c); G.rotation.y = -(th + (L.tour ? Math.PI / 2 : 0)); G.updateMatrixWorld(true); v1.set(i * L.W / 7, 0, j * L.H / 7).applyMatrix4(G.matrixWorld); y = Math.max(y, solVu(v1.x, v1.z)); }
  G.position.set(c.x, s.lieu === 'ombre' ? y + .05 : Math.min(y, 1.2), c.z); G.rotation.y = -(th + (L.tour ? Math.PI / 2 : 0)); G.updateMatrixWorld(true); plan.constant = -G.position.y; if (!G.parent) M.scene.add(G);
  R.k = L.k; R.sansBlocs = s.lieu === 'mer'; R.lumiere = s.heures ? LUMIERES[s.heure || 0] : null; R.garde = null; R.tient = null;
  if (s.glace) glace(s); if (s.lieu === 'berge') boue();
  if (s.savane) cles.terre = colle(halo('#8a5a30', 'terre'), 0, 0, 62, 54, 0, 1, { opacity: 0 });
  if (s.grille && !s.carte) grille(s.grille, s.clair); if (s.carte) carte(s);
  if (s.points) { const d = nuee(SIGNES_POINT(), s.points.length, 8); s.points.forEach(([u, v], i) => place(d, i, u, v, 0, 1.25)); }
  for (const r of s.regles || []) metre(r, s.lieu === 'berge' ? .62 : 1.5);
  if (s.ombre) ombre(s); if (s.traces) traces(s);
  const l = (s.vues ? s.vues[s.heure || 0] : s.betes) || []; if (l.length) poseBetes(l);
  if (s.savane) annee(s.an || 0);
  if (s.loupes) { const m = nuee(loupe(), s.loupes.length, 30); s.loupes.forEach(([u, v], i) => place(m, i, u + .85, v + .85, 0, 1.6)); cles.loupes = m; }
  cles.coche = nuee(coche(), 140, 29); M.releve === R || releve(R); cadrage(0, 0, L.W, L.H, !memeLieu);
}
const SIGNES_POINT = () => dessin('point', 64, 64, x => { x.fillStyle = '#fff'; x.beginPath(); x.arc(32, 32, 30, 0, 7); x.fill(); x.fillStyle = '#d8563c'; x.beginPath(); x.arc(32, 32, 21, 0, 7); x.fill(); });
function grille(g, clair) {
  const w = g.cols * g.cote / 2, h = g.rangs * g.cote / 2, l = []; for (let i = 0; i <= g.cols; i++) l.push([-w + i * g.cote, -h - .1, -w + i * g.cote, h + .1, .2]); for (let j = 0; j <= g.rangs; j++) l.push([-w - .1, -h + j * g.cote, w + .1, -h + j * g.cote, .2]);
  traits(l, '#fffdf4', .9, 6);
  if (clair && clair.length) { const sombre = []; for (let i = 0; i < g.cols * g.rangs; i++) if (!clair.includes(i)) { const [u, v] = centre(g, i); sombre.push([u - g.cote / 2, v, u + g.cote / 2, v, g.cote]); } traits(sombre, '#1c2414', .58, 12);
    const bord = []; for (const i of clair) { const [u, v] = centre(g, i), c = g.cote / 2; bord.push([u - c, v - c, u + c, v - c, .42], [u - c, v + c, u + c, v + c, .42], [u - c, v - c, u - c, v + c, .42], [u + c, v - c, u + c, v + c, .42]); } traits(bord, '#ffd23c', 1, 13); }
}
const couche = b => { const a = Math.sin(b.r) > 0 ? CAPS[0] : CAPS[1]; return Math.cos(b.r) < 0 ? Math.PI - a : a; };      // l'ombre suit le corps tel qu'on le voit
function poseBetes(l) {
  for (const b of l) for (const c of CAPS) cliche(b.id, c, L.penche || 0); betes = l.slice().sort((a, b) => a.v - b.v).map(b => ({ ...b }));
  const k = scene.glace ? 1.3 : scene.grille ? .84 : scene.lieu === 'course' ? 1.1 : 1.2, sol = cles.sol = nuee(halo('#1c1408', 'sol'), 64 > l.length ? 64 : l.length, 8); sol.material.opacity = .3; cles.betes = troupe(Math.max(64, l.length));
  betes.forEach((b, i) => { const q = dresse(cles.betes, i, b, k); b.haut = q.haut * k; b.long = q.long * k; place(sol, i, b.u, b.v, couche(b), q.long * k * 1.05, q.long * k * .42); });
  const r = betes.filter(b => b.marque); if (r.length) { const m = nuee(anneau(), r.length, 9); r.forEach((b, i) => place(m, i, b.u, b.v, 0, b.long * 1.5, b.long * 1.5)); }
}
function glace(s) {
  // chaque plaque remplit son carré (ou sa moitié), avec un bord cassé
  const g = s.grille || { cols: 5, rangs: 4, cote: 8 }, p = [], ix = [], al = i => { const x = Math.sin(i * 127.1) * 43758.5; return x - Math.floor(x); };
  colle(halo('#0f4a68', 'mer'), 0, 0, 130, 120, 0, 1, { opacity: .96 });
  s.glace.forEach((e, i) => { if (!e) return; const [u, v] = centre(g, i), c = g.cote / 2 - .1, P = []; const bord = (a, b, x, y) => { for (let k = 0; k < 6; k++) { const t = k / 6, d = k ? al(i * 31 + P.length) * .26 : .06, nx = Math.sign(y - b), ny = -Math.sign(x - a); P.push([a + (x - a) * t - nx * d, b + (y - b) * t - ny * d]); } };
    const x1 = e === 1 ? c : 0; bord(-c, -c, x1, -c); bord(x1, -c, x1, c); bord(x1, c, -c, c); bord(-c, c, -c, -c); const q = p.length / 3, m = (x1 - c) / 2; p.push(u + m, 0, v); for (const [a, b] of P) p.push(u + a, 0, v + b); for (let k = 0; k < P.length; k++) ix.push(q, q + 1 + k, q + 1 + (k + 1) % P.length); });
  for (const [dy, dx, coul, o] of [[.28, .2, '#5fa8cc', 2], [0, 0, '#f6fbff', 3]]) { const geo = new THREE.BufferGeometry(); geo.setAttribute('position', new THREE.Float32BufferAttribute(p, 3)); geo.setIndex(ix); const m = ajoute(geo, mat({ color: coul }), o); m.position.set(dx, 0, dy); }
  const i = s.glace.indexOf(1); if (M.betes.ours) { const [u, v] = centre(g, i); poseBetes([{ id: 'ours', u, v, r: .5 }]); betes = []; }
}
function boue() { colle(halo('#9a7048', 'boue'), 0, 0, 25, 20, 0, 1, { opacity: .84 }); }
function traces(s) {
  const par = {}; for (const t of s.traces) { const c = t.qui + (t.pluie ? 1 : 0); (par[c] = par[c] || []).push(t); }
  for (const c in par) { const l = par[c], m = nuee(trace(l[0].qui, l[0].pluie), l.length, 10 + l[0].z); l.forEach((t, i) => place(m, i, t.u, t.v, t.r, t.e, t.e * 128 / 148)); }
}
/** L'ombre mesurée : la vraie girafe du jeu, à l'échelle, un bâton, et leurs deux ombres couchées au sol vers la droite. */
function ombre(s) {
  const o = s.ombre, h = o.h / 100, oh = o.oh / 100, b = o.b / 100, ob = o.ob / 100, W = oh + 4.4, u0 = -W / 2 + 2.6, p = profil(o.id), tourne = .35; L.W = Math.max(W, 11); L.H = Math.max(h * 1.15 + 5.5, 8.5);
  const ecrit = x => (o.m ? String(x / 100).replace('.', ',') + ' m' : x + ' cm'), l = h * p.l * Math.cos(tourne);
  const e = ajoute(PLATE, mat({ map: p.carte, opacity: .62 }, true), 3, true); e.rotation.y = -Math.PI / 2; e.scale.set(l, 1, oh); e.position.set(u0 + oh / 2, 0, -1.4);      // la tête de l'ombre au bout, le ventre vers nous
  traits([[u0, 3.1, u0 + ob, 3.1, .13]], '#1c1830', .7, 3, true); const baton = ajoute(new THREE.CylinderGeometry(.06, .06, b, 10).translate(0, b / 2, 0), new THREE.MeshBasicMaterial({ color: '#d8563c', fog: false }), 0); baton.position.set(u0, 0, 3.1); jette.push(baton.material);
  metre([u0, 3.75, u0 + ob, 3.75, ecrit(o.ob)], .8, true); metre([u0, .9 + l * .12, u0 + oh, .9 + l * .12, ecrit(o.oh)], .8, true);
  const a = G.rotation.y; R.garde = o.id; R.lumiere = { az: [-a + Math.PI, Math.atan2(b, ob)], force: [2, 2.8] };
  const bete = M.betes[o.id]; bete.peau.castShadow = false; R.tient = x => { const k = x.def.ech * h / x.haut; x.fige = 1; x.g.scale.setScalar(k); v1.set(u0, 0, -1.4).applyMatrix4(G.matrixWorld); x.g.position.copy(v1); x.g.rotation.set(0, a - Math.PI / 2 + tourne, 0); };
  cles.lache = () => { bete.peau.castShadow = true; bete.g.scale.setScalar(bete.def.ech); };
}

// ------------------------------------------------------------------ la maquette du désert
const noeud = ([x, y]) => [(x - 2.5) * 8, (y - 2) * 8];
function carte(s) {
  const c = s.carte; grille(s.grille); const p = nuee(SIGNES_NOEUD(), 30, 7); let i = 0; for (let y = 0; y < 5; y++) for (let x = 0; x < 6; x++) { const [u, v] = noeud([x, y]); place(p, i++, u, v, 0, 1.5); }
  for (const f of c.fermes) colle(SIGNES.croix(), ...noeud(f), 3, 3, 0, 20); for (const q of ['camp', 'puits', 'oasis']) colle(SIGNES[q](), ...noeud(c[q]), 4.2, 4.2, 0, 21);
}
const SIGNES_NOEUD = () => dessin('noeud', 64, 64, x => { x.fillStyle = '#fffdf4'; x.beginPath(); x.arc(32, 32, 28, 0, 7); x.fill(); x.fillStyle = '#8a5a1c'; x.beginPath(); x.arc(32, 32, 15, 0, 7); x.fill(); });
/** Redessine le chemin choisi : une liste de croisements. */
export function chemin(l, fini) { if (cles.chemin) { G.remove(cles.chemin); cles.chemin = null; } if (l.length > 1) cles.chemin = traits(l.slice(1).map((q, i) => { const [a, b] = noeud(l[i]), [c, d] = noeud(q), e = Math.hypot(c - a, d - b) || 1, k = .45; return [a - (c - a) / e * k, b - (d - b) / e * k, c + (c - a) / e * k, d + (d - b) / e * k, .9]; }), fini ? '#3f9a52' : '#f07a1c', 1, 19); }

// ------------------------------------------------------------------ la plaine, année après année (sans les lions) ; la mare, heure après heure
const LIONS = [[-15, 11, .2], [-9, 13, .4], [13, 12, 3]];
const PLACES = (() => { const l = []; let x = 7; const al = () => (x = (x * 16807) % 2147483647) / 2147483647; while (l.length < 44) { const u = (al() - .5) * 37, v = (al() - .5) * 29; if (l.every(p => Math.hypot(p[0] - u, p[1] - v) > 3.6) && LIONS.every(p => Math.hypot(p[0] - u, p[1] - v) > 4)) l.push([u, v, al() * 6.28]); } return l; })();
export function annee(an) {
  const e = scene.savane[an]; cles.terre.material.opacity = scene.cachee ? 0 : Math.max(0, Math.min(.72, (62 - e.h) / 72));
  const n = scene.cachee ? scene.savane[0].z : e.z, l = PLACES.slice(0, n).map(([u, v, r]) => ({ id: 'zebre', u, v, r })); if (scene.cachee) l.push(...LIONS.map(([u, v, r]) => ({ id: 'lion', u, v, r }))); retire(); poseBetes(l); betes = [];
}
function retire() { for (const c of ['betes', 'sol']) if (cles[c]) { G.remove(cles[c]); delete cles[c]; } betes = []; decoche(); }
export function heure(i) { scene.heure = i; R.lumiere = LUMIERES[i]; retire(); if (scene.vues[i].length) poseBetes(scene.vues[i]); }

// ------------------------------------------------------------------ la course
let anim = null, suit = null;
/** Le lion poursuit le zèbre pendant « dure » secondes vraies ; l'appareil les suit. */
export function course(p) {
  return new Promise(ok => { const dure = Math.min(p.T, p.tient) + (p.tient < p.T ? 1.2 : 0); let t = 0;
    anim = dt => { t += dt * (calme || M.vite ? 3 : 1); const q = Math.min(t, dure), ul = -p.G / 2 + Math.min(q, p.tient) * p.lion + Math.max(0, q - p.tient) * p.lion * .35, uz = p.G / 2 + p.z * q;
      betes.forEach((b, i) => { const z = b.id === 'zebre', x = dresse(cles.betes, i, { ...b, u: z ? uz : ul, v: z ? 0 : .3, r: -.01 }, 1.1, calme ? 0 : Math.abs(Math.sin(t * (z ? 9 : 8))) * .28); place(cles.sol, i, z ? uz : ul, z ? 0 : .3, 0, x.long * 1.12, x.long * .5); }); suit = [(uz + ul) / 2, 0];
      if (t >= dure) { anim = null; ok(); } }; });
}

// ------------------------------------------------------------------ l'appareil : droit au-dessus (ou penché, pour les ombres) ; il plonge là où l'on touche
const cam = { u: 0, v: 0, d: 40, x: 0, y: 0, bu: 0, bv: 0, W: 40, H: 30, saut: true }; let zone = null;
function cadrage(u, v, W, H, saut) { cam.bu = u; cam.bv = v; cam.W = W; cam.H = H; if (saut) cam.saut = true; }
/** Le rectangle de l'écran que l'interface laisse libre, en pixels : le relevé s'y cadre. */
export function libre(x0, y0, x1, y1) { zone = [x0, y0, Math.max(x1, x0 + 80), Math.max(y1, y0 + 80)]; }
/** Le plus près possible : la distance d'où le rectangle W × H tient dans la zone libre, et de combien le décaler pour l'y centrer. */
function recul(fw, fh, f, p) {
  const c = Math.cos(p), s = Math.sin(p), haut = scene.ombre ? scene.ombre.h / 100 : p ? 1.6 : 0, W = cam.W / 2, H = cam.H / 2, vu = d => { const bas = d - H * s, loin = d + H * s; return bas < 1 ? null : [W / bas * 2, -(H * c) / loin - haut * s / loin, H * c / bas]; };
  let a = 1, b = 400; for (let i = 0; i < 26; i++) { const d = (a + b) / 2, q = vu(d); if (q && q[0] * f <= fw && (q[2] - q[1]) * f <= fh) b = d; else a = d; } const q = vu(b); return [b, (q[1] + q[2]) / 2 * f];
}
function cadre(dt) {
  if (!scene) return; if (anim) anim(dt); const w = innerWidth, h = innerHeight, [x0, y0, x1, y1] = zone || [0, 0, w, h], p = L.penche || 0, [d, dec] = recul((x1 - x0) * .97, (y1 - y0) * .97, h / 2 / Math.tan(THREE.MathUtils.degToRad(M.cam.fov / 2)), p);
  if (suit) { cam.bu = suit[0]; cam.bv = suit[1]; }
  const f = cam.saut || calme ? 1 : Math.min(1, dt * (suit ? 12 : 5)), m = (k, b) => { cam[k] += (b - cam[k]) * f; }; cam.saut = false;
  m('u', cam.bu); m('v', cam.bv); m('d', d); m('x', (x0 + x1) / 2 / w - .5); m('y', ((y0 + y1) / 2 - dec) / h - .5);
  const c = M.cam; v1.set(cam.u, 0, cam.v).applyMatrix4(G.matrixWorld); const cible = v1.clone(); v1.set(cam.u, Math.cos(p) * cam.d, cam.v + Math.sin(p) * cam.d).applyMatrix4(G.matrixWorld);
  c.position.copy(v1); c.up.set(0, 0, -1).transformDirection(G.matrixWorld); c.lookAt(cible); c.setViewOffset(w, h, -cam.x * w, -cam.y * h, w, h); c.updateMatrixWorld(true); if (cles.loupes) cles.loupes.visible = !pres();
}

// ------------------------------------------------------------------ le doigt
function sous(x, y) { rayon.setFromCamera({ x: x / innerWidth * 2 - 1, y: 1 - y / innerHeight * 2 }, M.cam); if (!rayon.ray.intersectPlane(plan, v1)) return null; G.worldToLocal(v1); return [v1.x, v1.z]; }
/** L'empreinte, en image, pour les étiquettes. */
export const empreinte = qui => trace(qui).image.toDataURL();
export const pres = () => cam.W < L.W - .1;                                                // est-on descendu voir de plus près ?
export function recule() { cadrage(0, 0, L.W, L.H); }
/** Où est un point de la scène sur l'écran (pixels) : pour les robots, et pour les étiquettes. */
export function versEcran(u, v, y = 0) { v1.set(u, y, v).applyMatrix4(G.matrixWorld).project(M.cam); return { x: (v1.x + 1) / 2 * innerWidth, y: (1 - v1.y) / 2 * innerHeight }; }
function decoche() { marques = []; if (cles.coche) cles.coche.count = 0; }
/** Le doigt touche le sol : rend { noeud } sur la maquette ; sinon plonge dans un carré ou une loupe, ou coche une bête pour ne pas la compter deux fois. */
export function touche(x, y) {
  const q = sous(x, y); if (!q || !scene) return null; const [u, v] = q, s = scene;
  if (s.carte) { const X = Math.round(u / 8 + 2.5), Y = Math.round(v / 8 + 2), [a, b] = noeud([X, Y]); return X >= 0 && Y >= 0 && X < 6 && Y < 5 && Math.hypot(a - u, b - v) < 3.9 ? { noeud: [X, Y] } : null; }
  if (s.loupes && !pres()) { const l = s.loupes.map(p => [Math.hypot(p[0] - u, p[1] - v), p]).sort((a, b) => a[0] - b[0])[0]; if (l[0] < 2.6) { cadrage(l[1][0], l[1][1], 3.6, 3.2); return { zoom: true }; } return null; }
  if (s.loupes) { recule(); return { zoom: false }; }
  if (s.grille && s.clair && !pres()) { const g = s.grille, i = s.clair.find(i => { const [a, b] = centre(g, i); return Math.max(Math.abs(a - u), Math.abs(b - v)) < g.cote / 2; }); if (i === undefined) return null; cadrage(...centre(g, i), g.cote * 1.12, g.cote * 1.12); return { zoom: true, carre: i }; }
  if (s.grille && s.clair && Math.max(Math.abs(u - cam.bu), Math.abs(v - cam.bv)) > s.grille.cote / 2) { recule(); return { zoom: false }; }
  if (s.poursuite || s.points || s.glace) return null; let m = -1, k = 1; betes.forEach((b, i) => { const e = versEcran(b.u, b.v, b.haut * .5), t = versEcran(b.u + b.long * .5, b.v), q = versEcran(b.u, b.v), d = Math.hypot(e.x - x, e.y - y) / (Math.max(20, t.x - q.x) + 8); if (d < k) { k = d; m = i; } }); if (m < 0) return null;
  marques = marques.includes(m) ? marques.filter(i => i !== m) : marques.concat(m); cles.coche.count = 0; marques.forEach((i, j) => { const b = betes[i], t = Math.min(1.5, b.long * .5), p = L.penche || 0; o3.position.set(b.u, b.haut * .5 + .1, b.v); o3.rotation.set(p, 0, 0); o3.scale.set(t, 1, t); o3.updateMatrix(); cles.coche.setMatrixAt(j, o3.matrix); cles.coche.count = j + 1; }); cles.coche.instanceMatrix.needsUpdate = true; return { coche: marques.includes(m), n: marques.length, sur: m };
}
/** Quitte le relevé : le safari reprend. */
export function ferme() { if (M.releve !== R) return; vide(); M.scene.remove(G); scene = null; releve(null); }
export const essai = { G, cam, get scene() { return scene; }, get betes() { return betes; } };
