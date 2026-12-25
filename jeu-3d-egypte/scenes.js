// Les secrets de la pyramide — les décors propres à chaque mission : les formes et les tuiles posées sur la table du scribe,
// la pyramide à degrés, les trois rampes, le musée et sa pierre, l'explorateur du labyrinthe, les trouvailles, les étincelles.
import { THREE, V3, M, FEUILLE, CARRE, axeNil, hauteur, pose, seme, pose1, boite, blanc, teinte, ciel2, solNu, plan, rampe, labyrinthe } from './monde.js';
import { toile, texture, alea, matiere } from './matieres.js';
import { peintSigne } from './signes.js';

const ombres = m => { m.castShadow = m.receiveShadow = true; return m; };
export function retire(o) { if (!o) return; if (o.parent) o.parent.remove(o); o.traverse(m => { if (m.isMesh && m.userData.aMoi) { m.geometry.dispose(); if (m.material.map) m.material.map.dispose(); if (m.userData.mat) m.material.dispose(); } }); M.ombreSale = 3; }

// ------------------------------------------------------------------ les photos des objets, pour les boutons
const photos = {};
function sceneDePhoto(proto, o) {                         // la petite scène d'une photo, et son appareil
  const s = new THREE.Scene(), g = proto.clone(), b = new THREE.Box3().setFromObject(g), c = b.getCenter(new V3()), d = b.getSize(new V3()).length() / 2; s.add(g);
  s.add(new THREE.HemisphereLight(0xffffff, 0xcaa070, 2.1)); const l = new THREE.DirectionalLight(0xfff0d0, 2.6); l.position.set(-2, 4, 4); s.add(l);
  const cam = new THREE.PerspectiveCamera(26, 1, d * .05, d * 20), az = o.az ?? .5, el = o.el ?? .28, D = d / Math.sin(.22) * .93; cam.position.set(c.x + D * Math.cos(el) * Math.sin(az), c.y + D * Math.sin(el), c.z + D * Math.cos(el) * Math.cos(az)); cam.lookAt(c);
  return [s, cam];
}
/** Prépare une photo sans bloquer : les shaders d'abord, puis un essai minuscule que la carte graphique dessine à son
 *  rythme (on ne le relit pas). La vraie photo ne fait plus attendre le doigt. */
export async function chauffe(nom) {
  const R = M.rendu, proto = M.proto[nom]; if (!proto || photos[nom]) return;
  const [s, cam] = sceneDePhoto(proto, {}), cib = new THREE.WebGLRenderTarget(8, 8, { samples: 4 });
  const dans = f => { const av = R.getRenderTarget(), ombre = R.shadowMap.enabled; R.shadowMap.enabled = false; R.setRenderTarget(cib); try { return f(); } finally { R.setRenderTarget(av); R.shadowMap.enabled = ombre; } };
  const avant = R.info.programs.length; dans(() => R.compile(s, cam)); if (R.info.programs.length === avant) { cib.dispose(); return; }      // rien de neuf à préparer
  await new Promise(ok => setTimeout(ok, 400));      // le temps que la carte les compile de son côté
  dans(() => R.render(s, cam)); cib.dispose();
}
export function vignette(nom, o = {}) {                   // rend l'adresse d'une petite image du modèle (fond transparent)
  const cle = nom + (o.az || ''); if (photos[cle]) return photos[cle];
  const T = 192, R = M.rendu, proto = M.proto[nom]; if (!proto) return '';
  const [s, cam] = sceneDePhoto(proto, o);
  const cib = new THREE.WebGLRenderTarget(T, T, { samples: 4 }), av = R.getRenderTarget(), ombre = R.shadowMap.enabled, fond = new THREE.Color(), al = R.getClearAlpha(); R.getClearColor(fond);
  R.shadowMap.enabled = false; R.setRenderTarget(cib); R.setClearColor(0x000000, 0); R.clear(); R.render(s, cam);
  const px = new Uint8Array(T * T * 4); R.readRenderTargetPixels(cib, 0, 0, T, T, px); R.setRenderTarget(av); R.shadowMap.enabled = ombre; R.setClearColor(fond, al); cib.dispose();
  const c2 = toile(T, T, x => { const im = x.createImageData(T, T); for (let j = 0; j < T; j++) for (let i = 0; i < T; i++) { const a = ((T - 1 - j) * T + i) * 4, k = (j * T + i) * 4, A = px[a + 3]; for (let q = 0; q < 3; q++) im.data[k + q] = A ? 255 * Math.pow(Math.min(1, px[a + q] / A), 1 / 2.2) : 0; im.data[k + 3] = A; } x.putImageData(im, 0, 0); });
  return photos[cle] = c2.toDataURL('image/png');
}

// ------------------------------------------------------------------ des formes et des tuiles en bois peint
const COULEUR = { triangle: '#d9562c', carre: '#2f79b8', rond: '#e8b02e', rectangle: '#3f9a62', etoile: '#8a5bb0' };
const lin = h => { const c = new THREE.Color(h); return [c.r, c.g, c.b]; };
function extrude(points, ep, couleur) {
  const s = new THREE.Shape(points.map(p => new THREE.Vector2(...p))), g = new THREE.ExtrudeGeometry(s, { depth: ep - .012, bevelEnabled: true, bevelSize: .008, bevelThickness: .006, bevelSegments: 2, curveSegments: 24 }); g.translate(0, 0, .006); g.rotateX(-Math.PI / 2); blanc(g, couleur);
  const m = ombres(new THREE.Mesh(g, matiere('uni'))); m.userData.aMoi = true; return m;
}
const TRI = { b: .32, h: .27 };                           // les triangles de la petite pyramide : base et hauteur
export function forme(nom, t = 1) {
  const c = lin(COULEUR[nom]), b = .16, p = { triangle: [[-b, -TRI.h / 2], [b, -TRI.h / 2], [0, TRI.h / 2]], carre: [[-b, -b], [b, -b], [b, b], [-b, b]], rectangle: [[-.2, -.09], [.2, -.09], [.2, .09], [-.2, .09]],
    rond: Array.from({ length: 36 }, (_, i) => [Math.cos(i / 36 * 6.2832) * .165, Math.sin(i / 36 * 6.2832) * .165]), etoile: Array.from({ length: 10 }, (_, i) => { const r = i % 2 ? .085 : .19, a = Math.PI / 2 + i * Math.PI / 5; return [Math.cos(a) * r, Math.sin(a) * r]; }) }[nom];
  const m = extrude(p, .026, c); m.scale.setScalar(t); m.name = nom; return m;
}
export const surTable = (x, z, h = .012) => new V3(x, FEUILLE.y + h, z);
// le patron de la pyramide : un carré au milieu, un triangle le long de chaque côté ; replie(k) relève les quatre faces
export function patron() {
  const g = new THREE.Group(), b = .16, faces = []; g.position.copy(surTable(0, -.2)); M.lieux.atelier.add(g);
  const trait = toile(256, 256, x => { x.strokeStyle = 'rgba(120,70,30,.75)'; x.lineWidth = 7; x.setLineDash([16, 12]); const c = 128, B = 48, H = 81; x.strokeRect(c - B, c - B, 2 * B, 2 * B); for (let i = 0; i < 4; i++) { x.save(); x.translate(c, c); x.rotate(i * Math.PI / 2); x.beginPath(); x.moveTo(-B, B); x.lineTo(0, B + H - 4); x.lineTo(B, B); x.stroke(); x.restore(); } });
  const tr = new THREE.Mesh(new THREE.PlaneGeometry(.854, .854), new THREE.MeshBasicMaterial({ map: texture(trait), transparent: true, depthWrite: false })); tr.rotation.x = -Math.PI / 2; tr.position.y = -.004; tr.renderOrder = 1; tr.userData.aMoi = tr.userData.mat = true; g.add(tr);
  for (let i = 0; i < 4; i++) { const pv = new THREE.Group(), q = new THREE.Group(); q.rotation.y = i * Math.PI / 2; pv.position.z = b; q.add(pv); g.add(q); faces.push(pv); }
  const plein = Math.PI - Math.acos(b / TRI.h);
  return { g, faces,
    case(n) { return n < 0 ? g.position.clone() : new V3(0, 0, b + TRI.h / 2).applyAxisAngle(new V3(0, 1, 0), n * Math.PI / 2).add(g.position); },
    pose(n, m) { m.scale.setScalar(1); if (n < 0) { m.position.set(0, 0, 0); m.rotation.set(0, 0, 0); g.add(m); } else { m.position.set(0, 0, TRI.h / 2); m.rotation.set(0, Math.PI, 0); faces[n].add(m); } M.ombreSale = 3; },
    replie(k) { tr.visible = k < .05; faces.forEach(f => { f.rotation.x = -plein * k; }); M.ombreSale = 2; } };
}
const FONDS = { soleil: '#f6d98c', ankh: '#bfe3dc', oeil: '#f4efe0', lotus: '#f7d3cf', scarabee: '#cfe0f4', pyramide: '#f0c89a' }, ENCRES = { soleil: '#c8431f', ankh: '#176f69', oeil: '#24559c', lotus: '#b8406a', scarabee: '#23477f', pyramide: '#8a4a1c' };
export function tuile(signe, t = 1) {                     // une tuile carrée émaillée, avec un signe peint
  const b = .15, r = .03, p = []; for (const [sx, sy, a] of [[1, 1, 0], [-1, 1, 1], [-1, -1, 2], [1, -1, 3]]) for (let i = 0; i <= 4; i++) { const u = (a + i / 4) * Math.PI / 2; p.push([sx * (b - r) + Math.cos(u) * r, sy * (b - r) + Math.sin(u) * r]); }
  const g = new THREE.Group(), m = extrude(p, .035, lin(signe ? FONDS[signe] : '#c9a86a')); g.add(m);
  const f = signe ? FONDS[signe] : '#ead9ac', c = toile(160, 160, x => { x.fillStyle = f; x.fillRect(0, 0, 160, 160); x.strokeStyle = signe ? ENCRES[signe] : '#a37b3c'; x.lineWidth = 6; x.strokeRect(9, 9, 142, 142); if (signe) peintSigne(x, signe, 25, 25, 110, ENCRES[signe], f); else { x.fillStyle = '#a37b3c'; x.font = '800 104px "Baloo 2", sans-serif'; x.textAlign = 'center'; x.textBaseline = 'middle'; x.fillText('?', 80, 88); } });
  const h = new THREE.Mesh(new THREE.PlaneGeometry(.275, .275), new THREE.MeshStandardMaterial({ map: texture(c), roughness: .35 })); h.rotation.x = -Math.PI / 2; h.position.y = .0425; h.receiveShadow = true; h.userData.aMoi = h.userData.mat = true; g.add(h); g.scale.setScalar(t); return g;
}

// ------------------------------------------------------------------ la place : une étendue de sable devant les pyramides
function lieuPlace() {
  if (M.lieux.place) return M.lieux.place; const g = M.lieux.place = new THREE.Group(); g.add(ciel2(), solNu(0, 200)); const r = alea(3);
  const loin = [[-34, -70, .8], [14, -96, 1]]; for (const [x, z, s] of loin) { const p = pose1(g, 'pyramide', x, -1, z, 0, s); p.traverse(m => { m.castShadow = false; }); }
  seme(g, M.proto.palmier, [[-13, -10], [-15.5, -6], [14, -11], [17, -7], [-19, -13], [20, -14]].map(([x, z]) => pose(x, -.05, z, r() * 6, .9 + r() * .3)));
  M.scene.add(g); return g;
}
// les étages d'une pyramide à degrés : du plus large (0) au plus petit (5)
export const ETAGES = [5.4, 4.5, 3.6, 2.75, 1.95, 1.2], HE = .62;
export function etages() {
  const g = new THREE.Group(); lieuPlace().add(g);
  const l = ETAGES.map(t => { const m = new THREE.Mesh(new THREE.CylinderGeometry(t / Math.SQRT2 * .955, t / Math.SQRT2, HE, 4, 1), matiere('calcaire')), q = m.geometry; q.rotateY(Math.PI / 4); q.translate(0, HE / 2, 0); m.geometry = q.toNonIndexed(); m.geometry.computeVertexNormals(); const n = m.geometry.attributes, k = n.uv; for (let i = 0; i < k.count; i++) { const a = Math.abs(n.normal.getX(i)), b = Math.abs(n.normal.getY(i)); b > .8 ? k.setXY(i, n.position.getX(i), n.position.getZ(i)) : k.setXY(i, a > .5 ? n.position.getZ(i) : n.position.getX(i), n.position.getY(i)); } blanc(m.geometry, [.9, .6, .3]); ombres(m); m.userData.aMoi = true; g.add(m); return m; });
  return { g, l };
}
// trois idées de rampes, en maquettes
export function rampes() {
  const g = new THREE.Group(), l = {}; lieuPlace().add(g); const degres = (n, b) => { const q = new THREE.Group(); for (let i = 0; i < n; i++) { const c = b * (1 - i / (n + 1)), m = boite(c, .3, c, 'calcaire'); teinte(m, [.86, .56, .28]); m.position.y = i * .3; q.add(m); } return q; };
  { const q = degres(8, 3); const r = rampe(2.1, 4.4, 1.0, .8); r.position.z = .55; q.add(r); l.droite = q; q.position.x = -4.6; }
  { const q = degres(8, 3); for (let k = 0; k < 7; k++) { const r = rampe(.3, 2.2 - k * .16, .42, .36), c = 1.5 - k * .17, a = k * Math.PI / 2; r.rotation.y = a; const u = new V3(c + .12, k * .3, -(1.05 - k * .1)).applyAxisAngle(new V3(0, 1, 0), a); r.position.copy(u); q.add(r); if (k) { const s = boite(.4, k * .3, 2.2 - k * .16, 'brique'); teinte(s, [.62, .34, .17]); s.rotation.y = a; s.position.copy(new V3(c + .12, 0, 0).applyAxisAngle(new V3(0, 1, 0), a)); q.add(s); } } l.tournante = q; }
  { const q = degres(8, 3); for (let k = 0; k < 5; k++) { const r = rampe(.42, 1.9 - k * .2, .4, .34); r.rotation.y = k % 2 ? Math.PI / 2 : -Math.PI / 2; const s = k % 2 ? -1 : 1, z = 1.74 - k * .24; r.position.set(s * (.95 - k * .1), k * .42, z); q.add(r); if (k) { const b = boite(1.9 - k * .2, k * .42, .36, 'brique'); teinte(b, [.62, .34, .17]); b.position.set(0, 0, z); q.add(b); } } l.zigzag = q; q.position.x = 4.6; }
  for (const k in l) { l[k].traverse(m => { if (m.isMesh) { m.userData.aMoi = true; if (m.parent !== l[k] && m.parent.parent === l[k]) blanc(m.geometry, [.66, .36, .18]); } }); g.add(l[k]); } return { g, l };
}

// ------------------------------------------------------------------ le musée : la pierre de Rosette et le panneau des deux cartouches
export const PTOLEMEE = [['tabouret', 'P'], ['pain', 'T'], ['lasso', 'O'], ['lion', 'L'], ['cote', 'M'], ['roseaux', 'Y'], ['etoffe', 'S']];
export const CLEOPATRE = [['colline', 'K'], ['lion', 'L'], ['roseau', 'E'], ['lasso', 'O'], ['tabouret', 'P'], ['vautour', 'A'], ['main', 'D'], ['bouche', 'R'], ['vautour', 'A']];
const PAN = { l: 2.5, h: 1.9, y: 1.55, x: 0, z: -.2 };
function graveRosette() {
  const L = 760, H = 800, r = alea(12);
  return toile(L, H, x => {
    const enc = '#efe6d2', ligne = (y, h, a, b, f) => { x.save(); x.beginPath(); x.rect(a, y - 2, b - a, h + 4); x.clip(); f(a, y, b, h); x.restore(); };
    // en haut, les hiéroglyphes (la pierre est cassée : les lignes sont incomplètes)
    const g = ['chouette', 'eau', 'bouche', 'roseau', 'pain', 'lion', 'jambe', 'etoffe', 'poussin', 'main', 'corbeille', 'tabouret', 'vipere', 'ankh', 'vautour', 'colline', 'roseaux', 'soleil', 'cobra', 'oeil'];
    const bg = [[270, 545], [255, 575], [235, 600], [215, 625], [195, 650], [60, 665]]; bg.forEach(([a, b], i) => { const y = 34 + i * 31; for (let u = a; u < b - 20; u += 17 + r() * 10) peintSigne(x, g[r() * g.length | 0], u, y, 26, enc, '#4a4a50'); });
    x.strokeStyle = enc; x.lineWidth = 2; x.lineCap = 'round';
    for (let i = 0; i < 13; i++) ligne(236 + i * 18, 16, 45, 712, (a, y, b, h) => { for (let u = a; u < b;) { const k = r(); x.beginPath(); if (k < .3) { x.moveTo(u, y + 4); x.lineTo(u + 9, y + 11 * r() + 1); } else if (k < .6) { x.moveTo(u, y + 10); x.quadraticCurveTo(u + 5, y - 2, u + 11, y + 8); } else if (k < .8) { x.moveTo(u + 4, y + 1); x.lineTo(u + 1, y + 13); } else { x.arc(u + 5, y + 7, 3.4, r() * 3, 3 + r() * 3); } x.stroke(); u += 8 + r() * 9; } });
    x.fillStyle = enc; x.font = '700 15px "DejaVu Sans", Arial, sans-serif'; const gr = 'ΑΒΓΔΕΖΗΘΙΚΛΜΝΞΟΠΡΣΤΥΦΧΨΩΑΕΙΟΥΝΣΤΟΣΤΗΝΚΑΙ';
    for (let i = 0; i < 17; i++) ligne(480 + i * 17.6, 16, 45, 712 - Math.max(0, i - 8) * 15, (a, y, b) => { for (let u = a; u < b; u += 11.4) x.fillText(gr[r() * gr.length | 0], u, y + 14); });
  });
}
function peintPanneau(trouves) {
  return toile(1000, 760, x => {
    x.fillStyle = '#f3ead6'; x.fillRect(0, 0, 1000, 760); x.strokeStyle = '#c79a3e'; x.lineWidth = 12; x.strokeRect(10, 10, 980, 740);
    const rang = (l, y, titre, lettres) => {
      x.fillStyle = '#5a3a1c'; x.textAlign = 'left'; x.font = '800 46px "Baloo 2", sans-serif'; x.fillText(titre, 40, y + 46);
      x.lineWidth = 9; x.strokeStyle = '#2b1d12'; x.fillStyle = '#fff9ea'; x.beginPath(); x.roundRect(CASE.x - 22, y + 66, l.length * CASE.p + 36, 190, 80); x.fill(); x.stroke(); x.beginPath(); x.moveTo(CASE.x + l.length * CASE.p + 20, y + 74); x.lineTo(CASE.x + l.length * CASE.p + 20, y + 248); x.stroke();
      l.forEach(([s, c], i) => { const u = CASE.x + i * CASE.p, ok = lettres || trouves.includes(i); if (!lettres && ok) { x.fillStyle = '#ffdf8e'; x.beginPath(); x.roundRect(u + 2, y + 84, CASE.p - 6, 150, 16); x.fill(); } peintSigne(x, s, u + 6, y + 92, CASE.p - 14, '#24406e', '#fff9ea'); if (ok) { x.fillStyle = '#c8431f'; x.textAlign = 'center'; x.font = '800 48px "Baloo 2", sans-serif'; x.fillText(c, u + CASE.p / 2, y + 232); } });
    };
    rang(PTOLEMEE, 36, 'Ptolémée', true); rang(CLEOPATRE, 394, 'Cléopâtre', false);
  });
}
const CASE = { x: 56, p: 98 };
export function musee() {
  let g = M.lieux.musee;
  if (!g) {
    g = M.lieux.musee = new THREE.Group(); M.scene.add(g); const sol = boite(12, .3, 8, 'calcaire'); teinte(sol, [.42, .36, .3]); sol.position.y = -.3; g.add(sol); const mur = boite(12, 5, .3, 'uni'); teinte(mur, [.13, .2, .27]); mur.position.set(0, 0, -1.4); g.add(mur); const pli = boite(12, .22, .06, 'or'); teinte(pli, [.6, .42, .16]); pli.position.set(0, 0, -1.22); g.add(pli);
    const a = new THREE.Group(); g.add(a); M.salleRosette = a; const soc = boite(2.1, .55, .9, 'pierre'); teinte(soc, [.34, .3, .27]); a.add(soc); const p = pose1(a, 'rosette', 0, .55, 0, 0, 1.6); const b = new THREE.Box3().setFromObject(p); M.rosette = { o: p, b };
    // la gravure s'arrête aux cassures de la pierre : on efface ce qui tomberait à côté
    const gr = graveRosette(), gx = gr.getContext('2d'), ray = new THREE.Raycaster(), nx = 90, ny = 95; p.updateWorldMatrix(true, true); for (let j = 0; j < ny; j++) for (let i = 0; i < nx; i++) { const de = new V3(b.min.x + (b.max.x - b.min.x) * (i + .5) / nx, b.max.y - (b.max.y - b.min.y) * (j + .5) / ny, 3); ray.set(de, new V3(0, 0, -1)); const h = ray.intersectObject(p, true)[0]; if (!h || h.point.z < .14 * 1.6 - .035) gx.clearRect(i * gr.width / nx - 3, j * gr.height / ny - 3, gr.width / nx + 6, gr.height / ny + 6); }
    const t = new THREE.Mesh(new THREE.PlaneGeometry(b.max.x - b.min.x, b.max.y - b.min.y), new THREE.MeshStandardMaterial({ map: texture(gr), transparent: true, roughness: 1, polygonOffset: true, polygonOffsetFactor: -2 })); t.position.set((b.min.x + b.max.x) / 2, (b.min.y + b.max.y) / 2, .14 * 1.6 + .004); t.renderOrder = 1; a.add(t);
    const c = new THREE.Group(); g.add(c); M.sallePanneau = c; const cad = boite(PAN.l + .14, PAN.h + .14, .1, 'bois'); cad.position.set(0, PAN.y - PAN.h / 2 - .07, PAN.z - .06); c.add(cad); const f = new THREE.Mesh(new THREE.PlaneGeometry(PAN.l, PAN.h), new THREE.MeshStandardMaterial({ roughness: .9 })); f.position.set(0, PAN.y, PAN.z + .045); f.receiveShadow = true; c.add(f); M.panneau = f;
  }
  const point = (i, haut) => { const u = CASE.x + (i + .5) * CASE.p, v = haut; return new V3((u / 1000 - .5) * PAN.l, PAN.y + (.5 - v / 760) * PAN.h, PAN.z + .05); };
  const peint = l => { if (M.panneau.material.map) M.panneau.material.map.dispose(); M.panneau.material.map = texture(peintPanneau(l)); M.panneau.material.needsUpdate = true; };
  const montre = n => { M.salleRosette.visible = n === 'pierre'; M.sallePanneau.visible = n === 'panneau'; M.ombreSale = 3; }; peint([]); montre('pierre');
  const bande = (a, b) => { const q = M.rosette.b, h = q.max.y - q.min.y, y = v => q.max.y - v * h, z = q.max.z; return [new V3(q.min.x + .15, y(a), z), new V3(q.max.x - .15, y(a), z), new V3(q.max.x - .15, y(b), z), new V3(q.min.x + .15, y(b), z)]; };
  const cadre = i => [[-1, -1], [1, -1], [1, 1], [-1, 1]].map(([a, b]) => point(i, 553).add(new V3(a * CASE.p / 2000 * PAN.l * .92, b * .19, 0)));
  return { peint, montre, cadre, bandes: { hiero: bande(.02, .27), demotique: bande(.3, .57), grec: bande(.61, .95) } };
}

// ------------------------------------------------------------------ l'explorateur du labyrinthe
export function explorateur(plan_) {
  const L = labyrinthe(plan_), g = new THREE.Group(); M.lieux.laby.add(g); const p = M.proto.archeologue.clone(); p.scale.setScalar(.46); g.add(p); g.userData.corps = p; return { ...L, g, p };
}
export function objetLaby(nom, pos, t = 1) { const o = M.proto[nom].clone(), b = new THREE.Box3().setFromObject(o), s = b.getSize(new V3()), k = .62 * t / Math.max(s.x, s.y, s.z), g = new THREE.Group(); o.position.set(-(b.min.x + b.max.x) / 2 * k, -b.min.y * k, -(b.min.z + b.max.z) / 2 * k); o.scale.setScalar(k); g.add(o); g.position.copy(pos); M.lieux.laby.add(g); return g; }
export function porte(pos, couche) { const m = boite(couche ? 1 : .16, .8, couche ? .16 : 1, 'bois'); teinte(m, [.62, .3, .1]); m.position.copy(pos); const c = boite(couche ? .16 : .2, .16, couche ? .2 : .16, 'or'); teinte(c, [.9, .62, .15]); c.position.y = .32; m.add(c); M.lieux.laby.add(m); m.traverse(o => { o.userData.aMoi = true; }); return m; }
export function fleche() { const s = [[-.12, -.3], [.12, -.3], [.12, .02], [.27, .02], [0, .34], [-.27, .02], [-.12, .02]], m = extrude(s, .03, [1, .6, .1]); m.material = new THREE.MeshBasicMaterial({ color: 0xffc23a }); m.userData.mat = true; m.castShadow = false; M.lieux.laby.add(m); return m; }

// ------------------------------------------------------------------ les objets enfouis dans le carré de fouille
export function enfouis(l) {                              // l : [{ nom, x, z, y, ry, t }] ; y : la profondeur du dessous de l'objet
  const g = new THREE.Group(); M.lieux.fouille.add(g);
  const o = l.map(e => { const m = M.proto[e.nom].clone(), b = new THREE.Box3().setFromObject(m), s = b.getSize(new V3()), k = (e.t || .55) / Math.max(s.x, s.y, s.z), q = new THREE.Group(); m.scale.setScalar(k); m.position.set(-(b.min.x + b.max.x) / 2 * k, -(b.min.y + b.max.y) / 2 * k, -(b.min.z + b.max.z) / 2 * k); q.add(m); const w = new THREE.Group(); q.rotation.set(e.rx || 0, e.ry || 0, e.rz || 0); w.add(q); w.position.set(e.x, 0, e.z); g.add(w); w.updateMatrixWorld(true); let b2 = new THREE.Box3().setFromObject(w); const trop = (b2.max.y - b2.min.y) / (e.y - .035); if (trop > 1) { w.scale.setScalar(1 / trop); w.updateMatrixWorld(true); b2 = new THREE.Box3().setFromObject(w); } w.position.y = -e.y - b2.min.y; w.updateMatrixWorld(true); w.userData = { ...e, haut: b2.max.y - b2.min.y }; return w; });
  return { g, o };
}
function plaque(t) { const c = toile(96, 96, x => { x.fillStyle = '#fff4d6'; x.fillRect(0, 0, 96, 96); x.strokeStyle = '#8a4a1c'; x.lineWidth = 8; x.strokeRect(4, 4, 88, 88); x.fillStyle = '#2b1d12'; x.font = '800 74px "Baloo 2", sans-serif'; x.textAlign = 'center'; x.textBaseline = 'middle'; x.fillText(t, 48, 54); }); const m = new THREE.Mesh(new THREE.PlaneGeometry(.46, .46), new THREE.MeshStandardMaterial({ map: texture(c), roughness: .9 })); m.receiveShadow = true; return m; }
export function reperes(on) {                             // A B C D le long du carré, 1 2 3 4 sur le côté
  let g = M.plaques; if (!g && on) { g = M.plaques = new THREE.Group(); M.lieux.fouille.add(g); const c = CARRE.cote / 4; 'ABCD'.split('').forEach((t, i) => { const m = plaque(t); m.position.set((i - 1.5) * c, .1, CARRE.cote / 2 + .4); m.rotation.x = -1.1; g.add(m); }); '1234'.split('').forEach((t, i) => { const m = plaque(t); m.position.set(-CARRE.cote / 2 - .4, .1, (i - 1.5) * c); m.rotation.x = -1.1; g.add(m); }); }
  if (g) g.visible = on; M.ombreSale = 3;
}

// ------------------------------------------------------------------ le bateau, les barques aux jarres et les hippopotames
export function escales() {
  const g = new THREE.Group(); M.lieux.dehors.add(g); const f = (d, z) => new V3(axeNil(z) + d, 0, z);
  const jar = [f(8, -21), f(-8.5, -3), f(8, 13)].map((p, i) => { const q = new THREE.Group(); q.position.copy(p); const b = M.proto.barque.clone(); b.scale.setScalar(1.25); b.rotation.y = [.5, -.4, .3][i]; q.add(b); const j = M.proto.t_pot.clone(), bx = new THREE.Box3().setFromObject(j).getSize(new V3()); j.scale.setScalar(2.2 / Math.max(bx.x, bx.y, bx.z)); j.position.y = .5; q.add(j); q.userData.jarre = j; g.add(q); return q; });
  const hip = [f(-1, -13), f(3, 4)].map((p, i) => { const h = M.proto.hippopotame.clone(); h.scale.setScalar(1.7); h.position.copy(p); h.position.y = -.95; h.rotation.y = [-1.9, 1.2][i]; g.add(h); h.userData.y = -.95; return h; });
  return { g, jar, hip, depart: f(0, -33) };
}

// ------------------------------------------------------------------ des étincelles, quand on réussit
let et = null;
export function eclats(p, t = 1) {
  if (!et) { const n = 46, g = new THREE.BufferGeometry(), a = new Float32Array(n * 3), r = alea(9); for (let i = 0; i < n; i++) { const u = r() * 6.283, v = r() * 1.7 - .6, k = .5 + r() * .5; a.set([Math.cos(u) * Math.cos(v) * k, Math.abs(Math.sin(v)) * k + .3, Math.sin(u) * Math.cos(v) * k], i * 3); } g.setAttribute('position', new THREE.BufferAttribute(a, 3));
    et = new THREE.Points(g, new THREE.ShaderMaterial({ transparent: true, depthWrite: false, depthTest: false, blending: THREE.AdditiveBlending, uniforms: { k: { value: 0 }, t: { value: 1 }, e: { value: 800 } }, vertexShader: 'uniform float k, t, e; varying float v; void main(){ vec3 p = position * t * (1.0 - pow(1.0 - k, 3.0)); p.y -= k * k * t * 0.8; v = 1.0 - k; vec4 m = modelViewMatrix * vec4(p, 1.0); gl_PointSize = e * 0.032 * (1.2 - k); gl_Position = projectionMatrix * m; }', fragmentShader: 'varying float v; void main(){ vec2 q = abs(gl_PointCoord - 0.5) * 2.0; float s = max(0.0, 1.0 - (q.x + q.y + 5.0 * q.x * q.y)); gl_FragColor = vec4(1.0, 0.82, 0.35, s * v * 1.6); }' }));
    et.frustumCulled = false; et.renderOrder = 9; et.visible = false; et.raycast = () => {}; M.scene.add(et); }
  et.position.copy(p); et.material.uniforms.t.value = t; et.material.uniforms.k.value = 0; et.material.uniforms.e.value = M.rendu.domElement.height; et.visible = true;
}
export function bougeEclats(dt) { if (!et || !et.visible) return; const u = et.material.uniforms.k; u.value += dt / 1.1; if (u.value >= 1) et.visible = false; }
export { lieuPlace };
export const hautSol = hauteur;
