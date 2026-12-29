/* La Défense, en vraie grandeur (1 = un mètre) : l'esplanade où l'on marche, le toit de la Grande Arche, et la ville autour (ville.js).
 * Vrai : la place, le contour et souvent la hauteur des tours ; les dimensions de l'Arche et son écart de 6 degrés avec l'axe ; les trois appuis de la voûte ; Paris au bout de la ligne.
 * Arrangé : l'esplanade est plate (en vrai elle descend vers la Seine), les façades sont simples, aucune œuvre d'art n'est copiée, aucune marque n'est montrée.
 * Repère : l'Arche en (0, 0), +z vers Paris (l'Arc de Triomphe est sur la ligne x = 0), +x vers le nord. */
import { THREE, V, borne, toile, tache, promenade } from '../joueurs/promenade3d.js?v=9';
import { charger } from './ville.js?v=3';
export { THREE, V };
const { sin, cos, min, max, PI, hypot, abs, pow } = Math;
export const ARCHE = { l: 106.9, h: 110.9, p: 112, mur: 18.4, angle: -6.33 * PI / 180 }, TOIT = 111.4;
export const LIEUX = { cube: V(-15, 0, 118), axe: V(0, 0, 205), verre: V(-26, 0, 300), trois: V(24, 0, 236) }, DEPART = V(6, 0, 262);
export const NIVEAUX = [{ nom: 'L’esplanade', court: 'En bas', y: 0 }, { nom: 'Le toit de l’Arche', court: 'Le toit', y: TOIT }];
const niveau = y => y > 50 ? 1 : 0;

/* ---------- la Grande Arche : un cube évidé, ses pans coupés, ses marches ---------- */
function arche(texture) {
  const g = new THREE.Group(), { l, h, p, mur } = ARCHE, L = l / 2, i = L - mur, blanc = new THREE.MeshLambertMaterial({ color: '#f1efe9' }), ch = 5.5;
  // des carreaux : 21 grandes fenêtres carrées par côté, chacune faite de petites
  const carreaux = (fond, verre, n) => { const t = toile(256, 256, (x, w) => { x.fillStyle = fond; x.fillRect(0, 0, w, w); for (let a = 0; a < n; a++) for (let b = 0; b < n; b++) { x.fillStyle = verre[(a * 7 + b * 13) % verre.length]; x.fillRect((a + .14) * w / n, (b + .14) * w / n, w / n * .72, w / n * .72); } x.strokeStyle = 'rgba(255,255,255,.75)'; x.lineWidth = 5; x.strokeRect(0, 0, w, w); }); t.wrapS = t.wrapT = THREE.RepeatWrapping; return t; };
  const dedans = new THREE.MeshLambertMaterial({ map: carreaux('#eceae4', ['#8596a3', '#7488a0', '#93a3ae'], 6), side: THREE.DoubleSide }), dehors = new THREE.MeshLambertMaterial({ map: carreaux('#a9b8c4', ['#5b7186', '#6b8195', '#7e94a6'], 5), side: THREE.DoubleSide }), pas = 21;
  const quad = (a, b, c, d, m) => { const G = new THREE.BufferGeometry(), u = a.distanceTo(b) / pas, v = b.distanceTo(c) / pas; G.setAttribute('position', new THREE.Float32BufferAttribute([a, b, c, d].flatMap(q => [q.x, q.y, q.z]), 3)); G.setAttribute('uv', new THREE.Float32BufferAttribute([0, 0, u, 0, u, v, 0, v], 2)); G.setIndex([0, 1, 2, 0, 2, 3]); G.computeVertexNormals(); const o = new THREE.Mesh(G, m); o.castShadow = o.receiveShadow = true; g.add(o); };
  const marbre = blanc.clone(); marbre.side = THREE.DoubleSide; const y0 = 4, sol = h - mur - 1;
  for (const s of [-1, 1]) { const z = s * p / 2, zi = z - s * ch; // la face : un cadre, puis un pan coupé vers le vide
    quad(V(-L, 0, z), V(-i - ch, 0, z), V(-i - ch, h, z), V(-L, h, z), marbre); quad(V(i + ch, 0, z), V(L, 0, z), V(L, h, z), V(i + ch, h, z), marbre); quad(V(-i - ch, sol + ch, z), V(i + ch, sol + ch, z), V(i + ch, h, z), V(-i - ch, h, z), marbre);
    quad(V(-i - ch, y0, z), V(-i, y0, zi), V(-i, sol, zi), V(-i - ch, sol + ch, z), dedans); quad(V(i, y0, zi), V(i + ch, y0, z), V(i + ch, sol + ch, z), V(i, sol, zi), dedans); quad(V(-i, sol, zi), V(i, sol, zi), V(i + ch, sol + ch, z), V(-i - ch, sol + ch, z), dedans);
    quad(V(s * L, 0, -p / 2), V(s * L, 0, p / 2), V(s * L, h, p / 2), V(s * L, h, -p / 2), dehors); quad(V(s * i, y0, -p / 2 + ch), V(s * i, y0, p / 2 - ch), V(s * i, sol, p / 2 - ch), V(s * i, sol, -p / 2 + ch), dedans); }
  quad(V(-i, sol, -p / 2 + ch), V(i, sol, -p / 2 + ch), V(i, sol, p / 2 - ch), V(-i, sol, p / 2 - ch), dedans);
  const un = (a, b, c, x, y, z, m) => { const o = new THREE.Mesh(new THREE.BoxGeometry(a, b, c), m); o.position.set(x, y, z); o.castShadow = o.receiveShadow = true; g.add(o); return o; };
  const dalle = new THREE.MeshLambertMaterial({ map: toile(256, 256, (x, w) => { x.fillStyle = '#d8d4cb'; x.fillRect(0, 0, w, w); x.strokeStyle = '#bcb7ac'; x.lineWidth = 4; for (let k = 0; k < 4; k++) { x.strokeRect(k * w / 4, 0, w / 4, w); x.strokeRect(0, k * w / 4, w, w / 4); } }) }); dalle.map.wrapS = dalle.map.wrapT = THREE.RepeatWrapping; dalle.map.repeat.set(14, 15);
  un(l - .4, .5, p - .4, 0, h + .2, 0, dalle); for (const s of [-1, 1]) { un(l, .3, .5, 0, h + .5, s * (p / 2 - .3), blanc); un(.5, .3, p, s * (L - .3), h + .5, 0, blanc); }
  // au bord du toit, un garde-corps fin : on voit l'esplanade à travers
  const fer = new THREE.MeshLambertMaterial({ color: '#8b959c' }), N = 28, mont = new THREE.InstancedMesh(new THREE.BoxGeometry(.05, 1.1, .05), fer, N * 4), m4 = new THREE.Matrix4(); for (const s of [-1, 1]) for (const [y, e] of [[1.6, .07], [1.1, .03]]) { un(l, e, e, 0, h + y, s * (p / 2 - .3), fer); un(e, e, p, s * (L - .3), h + y, 0, fer); }
  for (let k = 0; k < N; k++) { const u = -.5 + (k + .5) / N; [[u * l, p / 2 - .3], [u * l, .3 - p / 2], [L - .3, u * p], [.3 - L, u * p]].forEach(([x, z], j) => mont.setMatrixAt(k * 4 + j, m4.makeTranslation(x, h + 1.05, z))); } mont.frustumCulled = false; g.add(mont);
  un(i * 2, y0, p - 2, 0, y0 / 2, 0, blanc); for (let k = 0; k < 20; k++) un(i * 2 + 14, y0 / 20 * (20 - k), .62, 0, y0 / 40 * (20 - k), p / 2 - .6 + k * .62, blanc); // les marches
  for (const s of [-1, 1]) { const c = un(2.2, sol - y0, 2.2, s * 9, (sol + y0) / 2, -8, new THREE.MeshLambertMaterial({ color: '#c9d2d8', transparent: true, opacity: .55 })); c.castShadow = false; } // les ascenseurs de verre, simplifiés
  g.rotation.y = ARCHE.angle; return g;
}

/* ---------- la voûte sur trois points : la hauteur ne dépend que de la distance au coin le plus proche ---------- */
export const APPUIS = [[257.4, 229.8], [71.3, 122.5], [70.2, 335.4]];
function voute() {
  const g = new THREE.Group(), n = 42, P = [], C = [], H = 48, [A, B, D] = APPUIS, haut = (a, b, c) => { const t = max(a, b, c), k = (t - 1 / 3) / (2 / 3), autres = t === a ? [b, c] : t === b ? [a, c] : [a, b], s = (autres[0] - autres[1]) / (1 - t + 1e-6); return H * (1 - pow(k, 1.75)) + 1.1 * abs(sin(s * 14)) * (1 - k) * min(1, k * 4) + .4; };
  const pt = (i, j) => { let a = i / n, b = j / n, c = 1 - a - b; const m = min(a, b, c), bombe = 5 * sin(PI * borne(m < 1e-6 ? 1 : 0, 0, 1) / 2) * (1 - pow(abs(2 * (a < 1e-6 ? b : b < 1e-6 ? c : a) - 1), 2)); let x = a * A[0] + b * B[0] + c * D[0], z = a * A[1] + b * B[1] + c * D[1]; if (m < 1e-6) { const cx = 133, cz = 229, d = hypot(x - cx, z - cz) || 1; x += (x - cx) / d * bombe; z += (z - cz) / d * bombe; } return [x, haut(a, b, c), z]; };
  for (let i = 0; i < n; i++) for (let j = 0; j < n - i; j++) { const f = (...q) => q.forEach(([a, b]) => { const p = pt(a, b); P.push(...p); const k = .82 + .18 * min(1, p[1] / H); C.push(k, k, k); }); f([i, j], [i + 1, j], [i, j + 1]); if (i + j < n - 1) f([i + 1, j], [i + 1, j + 1], [i, j + 1]); }
  const G = new THREE.BufferGeometry(); G.setAttribute('position', new THREE.Float32BufferAttribute(P, 3)); G.setAttribute('color', new THREE.Float32BufferAttribute(C, 3)); G.computeVertexNormals(); const o = new THREE.Mesh(G, new THREE.MeshLambertMaterial({ color: '#e9e6de', vertexColors: true, side: THREE.DoubleSide, flatShading: true })); o.castShadow = o.receiveShadow = true; g.add(o);
  // les trois façades de verre, en retrait sous la voûte
  const t = toile(128, 128, (x, w) => { x.fillStyle = '#7f97a8'; x.fillRect(0, 0, w, w); for (let k = 0; k < 4; k++) { x.fillStyle = ['#8fa8b9', '#728a9c', '#9ab2c1', '#7c94a6'][k]; x.fillRect(k * w / 4 + 3, 3, w / 4 - 6, w - 6); } x.fillStyle = '#eef0ef'; x.fillRect(0, 0, w, 5); }); t.wrapS = t.wrapT = THREE.RepeatWrapping; const verre = new THREE.MeshLambertMaterial({ map: t, side: THREE.DoubleSide });
  [[A, B], [B, D], [D, A]].forEach(([a, b]) => { const p = [], uv = [], ix = [], m = 40, L = hypot(a[0] - b[0], a[1] - b[1]); for (let k = 0; k <= m; k++) { const f = .03 + .94 * k / m, x = (a[0] + (b[0] - a[0]) * f), z = (a[1] + (b[1] - a[1]) * f), X = x + (133 - x) * .05, Z = z + (229 - z) * .05, y = haut(f, 1 - f, 0) - .6; p.push(X, 0, Z, X, y, Z); uv.push(f * L / 12, 0, f * L / 12, y / 6); if (k) ix.push(k * 2 - 2, k * 2, k * 2 + 1, k * 2 - 2, k * 2 + 1, k * 2 - 1); } const F = new THREE.BufferGeometry(); F.setAttribute('position', new THREE.Float32BufferAttribute(p, 3)); F.setAttribute('uv', new THREE.Float32BufferAttribute(uv, 2)); F.setIndex(ix); F.computeVertexNormals(); g.add(new THREE.Mesh(F, verre)); });
  return g;
}

export async function ouvrir(cv, joueur, calme, dire) {
  const cite = await charger('defense'), { T } = cite, vers = V(...T.soleil).normalize(), loin = { arc: cite.vers(2.29504, 48.87378), obelisque: cite.vers(2.32113, 48.86548), tour: cite.vers(2.2945, 48.85826) }; let P = null, outil = null;
  P = await promenade(cv, joueur, calme, dire, ({ scene, texture }) => {
    const M = (c, r = .6, m = 0) => new THREE.MeshStandardMaterial({ color: c, roughness: r, metalness: m }), un = (g, G, m, x = 0, y = 0, z = 0) => { const o = new THREE.Mesh(G, m); o.position.set(x, y, z); o.castShadow = o.receiveShadow = true; g.add(o); return o; }, B = (a, b, c) => new THREE.BoxGeometry(a, b, c), C = (a, b, h, n = 20) => new THREE.CylinderGeometry(a, b, h, n), signes = {}, bois = M('#c08a4e'), rouge = M('#e5402f'), blanc = M('#ffffff'), acier = M('#5d6b78', .35, .5);
    // l'Arc de Triomphe et l'obélisque, au bout de la ligne : à leur vraie place et à leur vraie taille
    const pierre = new THREE.MeshLambertMaterial({ color: '#d9ccb0', emissive: '#6b6149', fog: false }), arc = new THREE.Group(), forme = new THREE.Shape(); forme.moveTo(-22.5, 0); forme.lineTo(-7.3, 0); forme.lineTo(-7.3, 22); forme.absarc(0, 22, 7.3, PI, 0, true); forme.lineTo(7.3, 0); forme.lineTo(22.5, 0); forme.lineTo(22.5, 50); forme.lineTo(-22.5, 50); arc.add(new THREE.Mesh(new THREE.ExtrudeGeometry(forme, { depth: 22, bevelEnabled: false }).translate(0, 0, -11), pierre)); arc.position.copy(loin.arc); scene.add(arc);
    const eiffel = new THREE.Group(), brun = new THREE.MeshLambertMaterial({ color: '#7d6148' }); // de loin : quatre pieds qui se rapprochent, deux planchers, puis une seule flèche
      const tronc = (x0, z0, w0, y0, x1, z1, w1, y1) => { const g = new THREE.BoxGeometry(1, 1, 1), p = g.attributes.position; for (let k = 0; k < p.count; k++) { const h = p.getY(k) > 0, w = h ? w1 : w0; p.setXYZ(k, (h ? x1 : x0) + p.getX(k) * w, h ? y1 : y0, (h ? z1 : z0) + p.getZ(k) * w); } g.computeVertexNormals(); eiffel.add(new THREE.Mesh(g, brun)); };
      for (const x of [-1, 1]) for (const z of [-1, 1]) for (const [a, w, y, b, v, u] of [[50, 24, 0, 38, 20, 28], [38, 20, 28, 28, 15, 57], [28, 15, 57, 19, 12, 86], [19, 12, 86, 13, 10, 115]]) tronc(x * a, z * a, w, y, x * b, z * b, v, u);
      for (const [w, y, h] of [[74, 56, 6], [41, 113, 6], [15, 274, 6]]) tronc(0, 0, w, y, 0, 0, w, y + h); for (const [a, y, b, u] of [[33, 118, 22, 150], [22, 150, 15, 190], [15, 190, 10, 235], [10, 235, 8, 276], [8, 280, 2, 303], [2, 303, .8, 330]]) tronc(0, 0, a, y, 0, 0, b, u);
    eiffel.position.copy(loin.tour); eiffel.rotation.y = (45.8 - T.tourne) * PI / 180; scene.add(eiffel);
    // les quatre signes
    const cube = signes.cube = new THREE.Group(), petits = new THREE.InstancedMesh(B(.29, .29, .29), bois, 24), m4 = new THREE.Matrix4(); let k = 0; for (let x = -1; x < 2; x++) for (let y = 0; y < 3; y++) for (let z = -1; z < 2; z++) if (x || y !== 1) petits.setMatrixAt(k++, m4.makeTranslation(x * .3, .5 + y * .3, z * .3)); petits.castShadow = true; petits.frustumCulled = false; cube.add(petits); un(cube, C(.12, .3, .34), acier, 0, .17, 0); cube.rotation.y = .5;
    const vifs = ['#e5402f', '#ffffff'].map(c => new THREE.MeshLambertMaterial({ color: c, emissive: c, emissiveIntensity: .4 })), jalon = (x, z, c = scene) => { const g = new THREE.Group(); for (let i = 0; i < 6; i++) un(g, C(.026, .026, .3, 10), vifs[i % 2], 0, .15 + i * .3, 0); g.position.set(x, 0, z); c.add(g); return g; }; signes.axe = new THREE.Group(); jalon(-.55, 0, signes.axe); jalon(0, .5, signes.axe); jalon(.5, -.2, signes.axe); const jal = [jalon(0, 212), jalon(.9, 216), jalon(0, 221)]; jal.forEach(j => { j.visible = false; });
    const immeuble = signes.verre = new THREE.Group(), vit = new THREE.MeshStandardMaterial({ color: '#9fd0e6', transparent: true, opacity: .45, roughness: .1, metalness: .2 }); un(immeuble, B(.34, 1.7, .34), M('#b9b4aa'), 0, .95, 0); for (let i = 0; i < 6; i++) un(immeuble, B(.96, .04, .96), blanc, 0, .12 + i * .33, 0); for (const [x, z, w, d] of [[0, .5, 1, .02], [.5, 0, .02, 1], [-.5, 0, .02, 1]]) { const o = un(immeuble, B(w, 1.68, d), vit, x, .95, z); o.castShadow = false; }
    const tab = signes.trois = new THREE.Group(); un(tab, C(.42, .42, .09, 30), bois, 0, .82, 0); for (let i = 0; i < 3; i++) { const a = i * 2 * PI / 3, o = un(tab, C(.035, .045, .86, 10), bois, cos(a) * .3, .41, sin(a) * .3); o.rotation.set(-sin(a) * .2, 0, cos(a) * .2); o.rotation.set(sin(a) * .2, 0, -cos(a) * -.2); }
    for (const n in signes) { signes[n].position.copy(LIEUX[n]); scene.add(signes[n]); const t = tache(.9); t.position.copy(LIEUX[n]).setY(.012); scene.add(t); }
    // ce que l'on essaie de faire passer sous l'Arche : une maison, l'Arc de Triomphe, la tour Eiffel, à leur vraie taille
    const essais = [new THREE.Group(), new THREE.Group(), new THREE.Group()], mur = new THREE.MeshLambertMaterial({ color: '#f0d9a8' }), tuile = new THREE.MeshLambertMaterial({ color: '#c4573a' }); un(essais[0], B(11, 6, 9), mur, 0, 3, 0); const to = un(essais[0], new THREE.CylinderGeometry(.1, 8.3, 4.4, 4), tuile, 0, 8.2, 0); to.rotation.y = PI / 4; essais[1].add(arc.children[0].clone()); essais[1].children[0].material = new THREE.MeshLambertMaterial({ color: '#dccba6' }); essais[2].add(...eiffel.clone().children); essais.forEach(e => { e.visible = false; e.rotation.y = ARCHE.angle; scene.add(e); });
    outil = { jalons: jal, essais };
    const passe = p => niveau(p.y);
    return { signes: LIEUX, depart: DEPART, lacet: 0, tangage: .02, objets: [cite.groupe, arche(texture), voute()], brume: [1500, 9000], etages: true, direct: true, premiere: { oeil: V(70, 46, 430), regard: V(0, 45, 0) }, ombre: { cadre: { left: -190, right: 190, top: 190, bottom: -190 }, distance: 500, centre: V(20, 20, 160) }, recul: k => V(k === 'trois' ? -2 : 2, 0, 5.5), jour: [2.6, 1.25, '#d3e6fb', '#a39d8d'],
      anime: (t) => { if (P) { cite.temps(t, P.vue()); const h = max(0, P.oeil() - 10); scene.fog.near = 1500 + h * 22; scene.fog.far = 9000 + h * 60; } }, borner: p => { if (passe(p)) { const a = ARCHE.angle, x = p.x * cos(a) - p.z * sin(a), z = p.x * sin(a) + p.z * cos(a), X = borne(x, -ARCHE.l / 2 + 1.2, ARCHE.l / 2 - 1.2), Z = borne(z, -ARCHE.p / 2 + 1.2, ARCHE.p / 2 - 1.2); p.x = X * cos(a) + Z * sin(a); p.z = -X * sin(a) + Z * cos(a); return; } const [x0, , x1, z1] = T.pres; p.x = borne(p.x, x0 + 3, x1 - 3); p.z = borne(p.z, 72, z1 - 3); },
      obstacles: (pos, dx, dz, p) => { if (passe(pos)) return; const libre = (x, z) => cite.marche(x, z) && !sousVoute(x, z); if (!libre(pos.x, pos.z)) { const x = pos.x - dx * p, z = pos.z - dz * p; if (libre(x, pos.z)) pos.x = x; else if (libre(pos.x, z)) pos.z = z; else { pos.x = x; pos.z = z; } } } };
  });
  P.eclairer(vers); const poserToit = () => P.poser({ p: V(1.6, TOIT, 55), lacet: PI - .16, tangage: -.36 });
  return Object.assign({}, P, { cite, T, loin, outil, NIVEAUX, niveau: () => niveau(P.ou().y), etage: i => { if (i === niveau(P.ou().y)) return false; if (i) poserToit(); else P.poser(null); return true; } });
}
/* le verre des façades arrête la marche */
function sousVoute(x, z) { let s = 0; for (let i = 0; i < 3; i++) { const a = APPUIS[i], b = APPUIS[(i + 1) % 3]; s += (b[0] - a[0]) * (z - a[1]) - (b[1] - a[1]) * (x - a[0]) > 0 ? 1 : -1; } return abs(s) === 3; }
