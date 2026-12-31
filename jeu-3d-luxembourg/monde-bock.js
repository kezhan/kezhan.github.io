/* Les casemates du Bock, à l'échelle (1 = un mètre). Rien n'est téléchargé : tout est calculé ici, à partir des mesures de secrets-bock.js.
 * Vrai : la grande galerie (110 m sur 7 m), les places de canon (13 au sud, 12 au nord), le puits de 47 m, la vallée tout autour. Arrangé : la place du puits, la hauteur de la voûte, la forme des ouvertures, les canons (presque tous sont partis), les lampes, le village en bas, le petit trou et le couloir noir.
 * La galerie suit x ; le sud est du côté z > 0 ; on marche à la hauteur 0, et la vallée est 38 m plus bas. */
import { THREE, V, borne, alea, toile, peindre, foret, tache, promenade } from '../joueurs/promenade3d.js?v=11';
export { THREE, V };
const S = window.Secrets, { sin, cos, abs, min, max, PI, hypot, floor } = Math, lisse = k => { k = borne(k, 0, 1); return k * k * (3 - 2 * k); };
const DL = S.LONG / 2, DZ = S.LARGE / 2, NAIT = 2.9, FLECHE = 2.3, FOND = 9, LC = 1.5, HC = 2.5, BAS = -38;      // DZ : la moitié de la largeur ; FOND : le mur du dehors ; LC, HC : une chambre de canon
const SUD = Array.from({ length: S.SUD }, (_, i) => -48 + 8 * i), NORD = Array.from({ length: S.NORD }, (_, i) => -44 + 8 * i), XT = 0, XM = 28, OEIL = 1.35;
export const LIEUX = { puits: V(-28, 0, 0), trou: V(XT, 0, 8.3), main: V(XM, 0, -5.2) }, DEPART = V(-45, 0, .6);
const LAMPES = [[-40, 1], [-24, -1], [-8, 1], [8, -1], [24, 1], [40, -1]].map(([x, s]) => V(x + (s > 0 ? 4 : 0), 2.35, s * (DZ - .28)));

/* la pierre : du grès en couches, avec la lueur des lampes et le jour qui entre par les ouvertures */
const uni = { feu: { value: V(0, -999, 0) }, lampes: { value: LAMPES } };
function roche() {
  const m = new THREE.MeshLambertMaterial({ color: '#ffffff', side: THREE.DoubleSide }); m.onBeforeCompile = s => {
    Object.assign(s.uniforms, uni); s.vertexShader = s.vertexShader.replace('#include <common>', '#include <common>\nvarying vec3 vM;').replace('#include <begin_vertex>', '#include <begin_vertex>\nvM = (modelMatrix * vec4(position, 1.)).xyz;');
    s.fragmentShader = s.fragmentShader.replace('#include <common>', `#include <common>
varying vec3 vM; uniform vec3 feu; uniform vec3 lampes[${LAMPES.length}]; float ha(vec2 p){ return fract(sin(dot(p, vec2(12.99, 78.23))) * 43758.5); } float br(vec2 p){ vec2 i = floor(p), f = fract(p); f = f*f*(3.-2.*f); return mix(mix(ha(i), ha(i+vec2(1,0)), f.x), mix(ha(i+vec2(0,1)), ha(i+vec2(1,1)), f.x), f.y); }`)
      .replace('#include <normal_fragment_begin>', '#include <normal_fragment_begin>\n{ vec3 q = vM * 1.7; vec3 b = vec3(br(q.yz), br(q.xz + 7.), br(q.xy + 3.)) - .5 + (vec3(br(q.zy * 4.), br(q.zx * 4.), br(q.yx * 4.)) - .5) * .6; normal = normalize(normal + (viewMatrix * vec4(b, 0.)).xyz * .62); }')
      .replace('#include <color_fragment>', `#include <color_fragment>
{ vec3 p = vM; float loin = exp(-length(fwidth(p)) * 1.6), pl = p.x + p.z * 1.3; float couche = br(vec2(p.y * 2.6 + br(vec2(pl * .16, 2.)) * 1.8, pl * .05)), gros = br(vec2(pl * .5, p.y * 1.1 + p.z)), fin = br(p.xy * 9. + p.zy * 5.) * .6 + br(p.xy * 31. + p.zy * 27.) * .4; vec3 c = mix(vec3(.66,.48,.28), vec3(.90,.73,.48), couche); c = mix(c, vec3(.66,.42,.22), smoothstep(.62, .9, gros) * .55); c *= 1. + (fin - .5) * .28 * loin; float joint = smoothstep(.05, .0, abs(fract(p.y * .9 + br(vec2(pl * .3, 5.)) * .5) - .5)) * loin; c *= 1. - joint * .28; if (p.y < .02 && p.y > -.1) c = mix(c, vec3(.50,.41,.30) * (.85 + .3 * br(p.xz * 3.)), .75); diffuseColor.rgb = c; }`)
      .replace('#include <emissivemap_fragment>', `#include <emissivemap_fragment>
{ float g = 0.; for (int i = 0; i < ${LAMPES.length}; i++) { vec3 d = vM - lampes[i]; g += 1. / (1. + dot(d, d) * .32); } float k = smoothstep(3.1, 9., abs(vM.z)); if (vM.z < 0. && abs(vM.x - ${XM}.) < 1.6) k = 0.; if (vM.z > 0. && abs(vM.x - ${XT}.) < 1.6) k *= .3; if (vM.y < -.5) { k = 0.; g = 0.; }
vec3 f = vM - feu; totalEmissiveRadiance += diffuseColor.rgb * (vec3(1.,.74,.42) * g * 1.5 + vec3(.62,.74,.88) * k * .8 + vec3(1.,.82,.5) * 1.5 / (1. + dot(f, f) * .5)); }`); };
  return m;
}
const mat = (c, r = .85, m = 0) => new THREE.MeshStandardMaterial({ color: c, roughness: r, metalness: m });
function ruban(P, nx = 1) { const G = new THREE.BufferGeometry(), I = [], n = nx + 1; for (let j = 0; j < P.length / 3 / n - 1; j++) for (let i = 0; i < nx; i++) { const a = j * n + i; I.push(a, a + 1, a + n, a + 1, a + n + 1, a + n); } G.setAttribute('position', new THREE.Float32BufferAttribute(P, 3)); G.setIndex(I); G.computeVertexNormals(); return G; }
/* le contour d'une ouverture voûtée, de demi-largeur l et de hauteur h, posée à y0 */
const bord = (i, l, h, n = 24) => { const y = h - l * .8, a = PI * (i - 1) / (n - 2); return i === 0 ? [-l, 0] : i === n ? [l, 0] : [-cos(a) * l, y + sin(a) * l * .8]; }, arche = (F, x, l, h, y0 = 0) => { for (let i = 0; i <= 24; i++) { const p = bord(i, l, h); F[i ? 'lineTo' : 'moveTo'](x + p[0], y0 + p[1]); } F.closePath(); return F; };

/* ---------- la grande galerie, ses chambres et son puits ---------- */
function galerie() {
  const g = new THREE.Group(), R = roche(), met = (G, x = 0, y = 0, z = 0) => { const o = new THREE.Mesh(G, R); o.position.set(x, y, z); o.castShadow = o.receiveShadow = true; g.add(o); return o; };
  const sol = new THREE.Shape(); sol.moveTo(-DL, -FOND); sol.lineTo(DL, -FOND); sol.lineTo(DL, FOND); sol.lineTo(-DL, FOND); const t = new THREE.Path(); t.absellipse(LIEUX.puits.x, 0, 1.15, 1.15, 0, PI * 2, true); sol.holes.push(t); const s = met(new THREE.ShapeGeometry(sol, 40).rotateX(PI / 2)); s.castShadow = false;
  // la voûte
  const P = [], nx = 60, na = 18; for (let j = 0; j <= na; j++) { const a = PI * j / na; for (let i = 0; i <= nx; i++) P.push(-DL + S.LONG * i / nx, NAIT + sin(a) * FLECHE, cos(a) * DZ); } met(ruban(P, nx));
  for (const c of [-1, 1]) {
    const X = c > 0 ? SUD : NORD, F = new THREE.Shape(); F.moveTo(-DL, 0); F.lineTo(DL, 0); F.lineTo(DL, NAIT); F.lineTo(-DL, NAIT); X.forEach(x => F.holes.push(arche(new THREE.Path(), x, LC, HC))); met(new THREE.ShapeGeometry(F, 10), 0, 0, c * DZ);
    X.forEach(x => { const Q = [], n = 24; for (const z of [DZ, FOND]) for (let i = 0; i <= n; i++) { const b = bord(i, LC, HC); Q.push(x + b[0], b[1], c * z); } met(ruban(Q, n));
      const noir = c < 0 && x === XM, trou = c > 0 && x === XT; if (noir) return; const M = arche(new THREE.Shape(), 0, LC + .28, HC + .28); const o = new THREE.Path(); if (trou) { o.moveTo(-S.TROU / 2, OEIL - S.TROUH / 2); o.lineTo(-S.TROU / 2, OEIL + S.TROUH / 2); o.lineTo(S.TROU / 2, OEIL + S.TROUH / 2); o.lineTo(S.TROU / 2, OEIL - S.TROUH / 2); } else arche(o, 0, .85, 1.5, .75); M.holes.push(o);
      const w = trou ? .02 : .7; met(new THREE.ExtrudeGeometry(M, { depth: w, bevelEnabled: false, curveSegments: 10 }), x, 0, c > 0 ? FOND : -FOND - w); });
    const B = new THREE.Shape(); B.moveTo(-DZ, 0); B.lineTo(DZ, 0); B.lineTo(DZ, NAIT); B.absellipse(0, NAIT, DZ, FLECHE, 0, PI, false); met(new THREE.ShapeGeometry(B, 16).rotateY(PI / 2), c * DL);
  }
  // le rocher autour : des blocs que l'on ne voit pas, pour que le soleil n'entre que par les ouvertures
  const blocs = [[0, 6.9, 0, S.LONG + 4, 2.6, 24], [0, -30, 6.9, S.LONG + 4, 59.6, 11]]; for (const c of [-1, 1]) { const X = c > 0 ? SUD : NORD; blocs.push([0, 4.2, c * 6.75, S.LONG + 4, 3.1, 6.3]); [-DL - 2 - LC, ...X, DL + 2 + LC].forEach((a, i, l) => { if (i === l.length - 1) return; const b = l[i + 1], g0 = a + LC + .06, d0 = b - LC - .06; blocs.push([(g0 + d0) / 2, 1.3, c * 6.75, d0 - g0, 2.8, 6.3]); }); }
  const roc = new THREE.InstancedMesh(new THREE.BoxGeometry(1, 1, 1), new THREE.MeshLambertMaterial({ color: '#2a1f14' }), blocs.length), mr = new THREE.Matrix4(); blocs.forEach((b, i) => { mr.makeScale(b[3], b[4], b[5]).setPosition(b[0], b[1], b[2]); roc.setMatrixAt(i, mr); }); roc.castShadow = true; roc.frustumCulled = false; g.add(roc);
  // le puits : un tube de 47 mètres, de l'eau au fond, une margelle de pierres
  const x = LIEUX.puits.x, tube = met(new THREE.CylinderGeometry(1.15, 1.15, S.PUITS, 28, 24, true), x, -S.PUITS / 2); tube.castShadow = false; const eau = new THREE.Mesh(new THREE.CircleGeometry(1.15, 28).rotateX(-PI / 2), new THREE.MeshBasicMaterial({ color: '#0c1f2c' })); eau.position.set(x, -S.PUITS + .1, 0); g.add(eau); const onde = new THREE.Mesh(new THREE.RingGeometry(.8, 1, 28).rotateX(-PI / 2), new THREE.MeshBasicMaterial({ color: '#bfe6ff', transparent: true })); onde.position.set(x, -S.PUITS + .25, 0); onde.visible = false; g.add(onde);
  const marge = [[1.18, 0], [1.42, 0], [1.42, .78], [1.36, .84], [1.24, .84], [1.18, .78], [1.18, 0]].map(p => new THREE.Vector2(...p)); met(new THREE.LatheGeometry(marge, 30), x);
  const bois = mat('#7b5532'), fer = mat('#3b3f45', .5, .6), un = (G, m, a, b, c, d = g) => { const o = new THREE.Mesh(G, m); o.position.set(a, b, c); o.castShadow = true; d.add(o); return o; }; for (const a of [-1, 1]) un(new THREE.BoxGeometry(.16, 2.3, .16), bois, x, 1.15, a * 1.36); un(new THREE.CylinderGeometry(.13, .13, 2.9, 12).rotateX(PI / 2), bois, x, 2.1, 0); un(new THREE.CylinderGeometry(.19, .19, .7, 14).rotateX(PI / 2), mat('#c7a670'), x, 2.1, -.5); un(new THREE.BoxGeometry(.05, .5, .05), fer, x, 2.3, 1.52); un(new THREE.CylinderGeometry(.2, .16, .34, 14), bois, x + 1.3, .98, .25); un(new THREE.IcosahedronGeometry(.13, 1), mat('#efe9dc'), x + .75, .95, 1.05);
  const pierre = un(new THREE.IcosahedronGeometry(.16, 1), new THREE.MeshBasicMaterial({ color: '#fff3d0' }), x, 1, 0); pierre.visible = false;
  // les lampes
  const verre = new THREE.MeshBasicMaterial({ color: '#ffd98a' }), halo = new THREE.SpriteMaterial({ map: toile(64, 64, (c, w) => { const d = c.createRadialGradient(w / 2, w / 2, 1, w / 2, w / 2, w / 2); d.addColorStop(0, 'rgba(255,205,120,.75)'); d.addColorStop(1, 'rgba(255,170,70,0)'); c.fillStyle = d; c.fillRect(0, 0, w, w); }), blending: THREE.AdditiveBlending, depthWrite: false, fog: false });
  LAMPES.forEach(l => { un(new THREE.CylinderGeometry(.09, .11, .24, 8), verre, l.x, l.y, l.z).castShadow = false; un(new THREE.ConeGeometry(.17, .14, 8), fer, l.x, l.y + .19, l.z); const h = new THREE.Sprite(halo); h.position.copy(l); h.scale.setScalar(1.7); g.add(h); });
  // la main peinte, à côté du couloir noir ; et le fond du couloir
  const main = new THREE.Mesh(new THREE.PlaneGeometry(.8, .8), new THREE.MeshBasicMaterial({ transparent: true, depthWrite: false, map: toile(256, 256, c => { c.strokeStyle = c.fillStyle = '#f08a2c'; c.lineCap = 'round'; c.beginPath(); c.ellipse(128, 168, 46, 50, 0, 0, 7); c.fill(); c.lineWidth = 25; [[96, 140, 78, 62], [118, 128, 112, 34], [142, 128, 148, 38], [163, 142, 182, 70], [92, 176, 40, 142]].forEach(l => { c.beginPath(); c.moveTo(l[0], l[1]); c.lineTo(l[2], l[3]); c.stroke(); }); }) })); main.position.set(XM - 2.15, 1.5, -DZ + .03); g.add(main);
  const fond = new THREE.Mesh(new THREE.PlaneGeometry(LC * 2, HC), new THREE.MeshBasicMaterial({ color: '#0b0806' })); fond.position.set(XM, HC / 2, -FOND + 1.8); g.add(fond);
  g.add(canons()); return { g, eau, onde, pierre };
}
/* un canon sur son affût, dans chaque chambre sauf deux */
function canons() {
  const l = []; SUD.forEach(x => { if (x !== XT) l.push([x, 1]); }); NORD.forEach(x => { if (x !== XM) l.push([x, -1]); }); const n = l.length, g = new THREE.Group(), M = new THREE.Matrix4(), T = new THREE.Matrix4(), q = new THREE.Quaternion(), Y = V(0, 1, 0);
  const piece = (G, m, P) => { const o = new THREE.InstancedMesh(G, m, n * P.length); l.forEach(([x, s], i) => { T.compose(V(x, 0, s * 6.9), q.setFromAxisAngle(Y, s > 0 ? 0 : PI), V(1, 1, 1)); P.forEach((p, k) => { M.makeTranslation(...p).premultiply(T); o.setMatrixAt(i * P.length + k, M); }); }); o.castShadow = o.receiveShadow = true; o.frustumCulled = false; g.add(o); };
  const tube = new THREE.LatheGeometry([[0, -1.1], [.07, -1.08], [.09, -1], [.05, -.95], [.21, -.92], [.22, -.8], [.19, -.76], [.185, -.2], [.17, -.18], [.15, .9], [.19, .98], [.18, 1.08], [.085, 1.1], [.085, .8]].map(p => new THREE.Vector2(...p)), 18).rotateX(PI / 2), fer = mat('#3f464c', .45, .55), bois = mat('#7d5230', .8);
  piece(tube, fer, [[0, .92, .55]]); piece(new THREE.BoxGeometry(.13, .5, 1.5), bois, [[-.25, .55, 0], [.25, .55, 0]]); piece(new THREE.BoxGeometry(.7, .12, 1.3), bois, [[0, .32, 0]]); piece(new THREE.CylinderGeometry(.22, .22, .12, 18).rotateZ(PI / 2), mat('#5e3d22'), [[-.42, .22, .5], [.42, .22, .5], [-.42, .22, -.5], [.42, .22, -.5]]); piece(new THREE.SphereGeometry(.09, 10, 8), fer, [[1.1, .09, -.9], [1.1, .09, -1.1], [1.28, .09, -1], [1.16, .23, -1]]); return g;
}

/* ---------- dehors : la vallée de l'Alzette, son village et ses collines ---------- */
const riviere = x => 62 + sin(x / 70) * 16, relief = (x, z) => { const d = abs(z); return BAS + 40 * lisse((d - 120) / 110) + (d > 125 ? sin(x * .05) * cos(z * .06) * 3 * lisse((d - 125) / 40) : 0) + 34 * lisse((26 - d) / 12) * (d < 26 ? 1 : 0); };
function vallee() {
  const nx = 70, nz = 90, P = [], I = [], X = i => { const t = i / nx * 2 - 1; return Math.sign(t) * (150 * abs(t) + 800 * abs(t) ** 3); }, Z = j => { const t = j / nz * 2 - 1; return Math.sign(t) * (190 * abs(t) + 700 * abs(t) ** 4); };
  for (let j = 0; j <= nz; j++) for (let i = 0; i <= nx; i++) { const x = X(i), z = Z(j); P.push(x, min(relief(x, z), abs(z) < 26 ? -70 : 99), z); if (i < nx && j < nz) { const a = j * (nx + 1) + i; I.push(a, a + nx + 1, a + 1, a + 1, a + nx + 1, a + nx + 2); } }
  const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.Float32BufferAttribute(P, 3)); g.setIndex(I); g.computeVertexNormals();
  const o = new THREE.Mesh(g, peindre(`float d = abs(p.y); c = mix(c, vec3(.24,.40,.14) * (.9 + .3 * n), smoothstep(118., 130., d)); c = mix(c, vec3(.58,.50,.36) * (.85 + .3 * br(p * .4)), 1. - smoothstep(20., 27., d)); float r = abs(p.y - 62. - sin(p.x / 70.) * 16.); c = mix(c, vec3(.52,.50,.44), dans(r, 9.)); c = mix(c, mix(vec3(.16,.33,.35), vec3(.36,.56,.60), br(vec2(p.x * .3, p.y * 1.2))), dans(r, 6.)); float rue = dans(abs(d - 92. - sin(p.x / 40.) * 4.), 3.); c = mix(c, vec3(.60,.57,.52), rue);`)); o.receiveShadow = false; return o;
}
function village() {
  const g = new THREE.Group(), l = []; for (const s of [-1, 1]) for (const [z, k] of [[44, 1], [80, 1], [104, 1], [116, .5]]) for (let x = -260; x < 270; x += 13) { if (alea() < .22) continue; const zz = s * (z + alea() * 4); if (s > 0 && abs(zz - riviere(x)) < 13) continue; l.push([x + alea() * 4, zz, 9 + alea() * 4, 8 + alea() * 3, 7 + alea() * 6 * k]); }
  const t = toile(128, 128, (x, w, h) => { x.fillStyle = '#fff'; x.fillRect(0, 0, w, h); for (let j = 0; j < 3; j++) for (let i = 0; i < 4; i++) { x.fillStyle = '#5b6670'; x.fillRect(i * w / 4 + 10, j * h / 3 + 10, 12, 22); } }), mur = new THREE.InstancedMesh(new THREE.BoxGeometry(1, 1, 1), new THREE.MeshLambertMaterial({ map: t }), l.length), geo = new THREE.CylinderGeometry(.12, .707, 1, 4, 1); geo.rotateY(PI / 4); const toit = new THREE.InstancedMesh(geo, new THREE.MeshLambertMaterial({ color: '#5a6471' }), l.length), M = new THREE.Matrix4(), q = new THREE.Quaternion(), c = new THREE.Color(), T = ['#f1e6cd', '#ead0a8', '#f5efe4', '#e2c0a0', '#ecd9cf'];
  l.forEach(([x, z, w, d, h], i) => { const y = relief(x, z); M.compose(V(x, y + h / 2, z), q, V(w, h, d)); mur.setMatrixAt(i, M); mur.setColorAt(i, c.set(T[floor(alea() * T.length)])); M.compose(V(x, y + h + 2, z), q, V(w * 1.05, 4, d * 1.05)); toit.setMatrixAt(i, M); });
  // l'église du bord de l'eau, simplifiée
  const p = mat('#efe2c4'), a = mat('#4d5762', .6), un = (G, m, x, y, z) => { const o = new THREE.Mesh(G, m); o.position.set(x, BAS + y, z); g.add(o); }; un(new THREE.BoxGeometry(12, 14, 26), p, -52, 7, 100); un(new THREE.BoxGeometry(7, 26, 7), p, -52, 13, 84); un(new THREE.ConeGeometry(5.2, 15, 4).rotateY(PI / 4), a, -52, 33.5, 84);
  const f = []; for (let i = 0; i < 420; i++) { const s = alea() < .5 ? -1 : 1, d = 126 + alea() * 110, x = -330 + alea() * 660; f.push([x, s * d, 8 + alea() * 7, relief(x, s * d) - .5]); } for (let i = 0; i < 60; i++) { const x = -200 + alea() * 400; f.push([x, riviere(x) + (alea() < .5 ? 11 : -11), 6 + alea() * 4, BAS]); } g.add(mur, toit, foret(f)); mur.frustumCulled = toit.frustumCulled = false; return g;
}
/* trois cerfs-volants à la hauteur de l'œil, à 40 mètres du petit trou */
function volants() {
  const g = new THREE.Group(), F = new THREE.Shape(); F.moveTo(0, S.RAYON); F.lineTo(S.RAYON, .2); F.lineTo(0, -S.RAYON); F.lineTo(-S.RAYON, .2); const G = new THREE.ShapeGeometry(F); ['#e5432f', '#f7c52f', '#2f74d8'].forEach((c, i) => { const v = new THREE.Group(), o = new THREE.Mesh(G, new THREE.MeshBasicMaterial({ color: c, side: THREE.DoubleSide, fog: false })); const croix = new THREE.Mesh(new THREE.PlaneGeometry(.1, S.RAYON * 2), new THREE.MeshBasicMaterial({ color: '#fff', side: THREE.DoubleSide })); croix.position.z = -.05; v.add(o, croix); for (let k = 1; k < 5; k++) { const n = new THREE.Mesh(new THREE.CircleGeometry(.24, 8), o.material); n.position.set(sin(k * 1.4) * .4, -S.RAYON - k * .55, 0); v.add(n); } v.position.set(XT - S.VOLANTS[i], OEIL + [1.2, -1, .4][i], FOND + S.CIEL); g.add(v); }); return g;
}

/* ---------- le couloir noir : un labyrinthe vu d'en haut, éclairé par une seule lampe ---------- */
const C = 2, LAB = V(0, 0, -900);
function labyrinthe() {
  const g = new THREE.Group(); g.position.copy(LAB); g.visible = false; const ici = { value: V() }, sombre = c => { const m = new THREE.MeshLambertMaterial({ color: c }); m.onBeforeCompile = s => { s.uniforms.ici = ici; s.vertexShader = s.vertexShader.replace('#include <common>', '#include <common>\nvarying vec3 vM;').replace('#include <project_vertex>', '#include <project_vertex>\n{ vec4 q = vec4(transformed, 1.);\n#ifdef USE_INSTANCING\nq = instanceMatrix * q;\n#endif\nvM = (modelMatrix * q).xyz; }'); s.fragmentShader = s.fragmentShader.replace('#include <common>', '#include <common>\nvarying vec3 vM; uniform vec3 ici; float hb(vec2 p){ return fract(sin(dot(floor(p), vec2(12.99, 78.23))) * 43758.5); }').replace('#include <opaque_fragment>', 'float d = length(vM.xz - ici.xz); outgoingLight = diffuseColor.rgb * (.86 + .2 * hb(vM.xz * 3. + vM.y * 5.)) * vec3(1.25, 1., .68) * mix(.035, 1.25, exp(-d * d * .045)) * (vM.y > 1.1 ? .62 : 1.);\n#include <opaque_fragment>'); }; return m; };
  const mur = new THREE.InstancedMesh(new THREE.BoxGeometry(C, 1.25, C), sombre('#c9a56c'), 99), sol = new THREE.Mesh(new THREE.PlaneGeometry(60, 60).rotateX(-PI / 2), sombre('#7c6243')), jour = new THREE.Mesh(new THREE.PlaneGeometry(C, C).rotateX(-PI / 2), new THREE.MeshBasicMaterial({ color: '#dff3ff' })), main = new THREE.Mesh(new THREE.SphereGeometry(.2, 14, 10), new THREE.MeshBasicMaterial({ color: '#ff8a1f' })), traits = new THREE.Group(); mur.frustumCulled = false; jour.position.y = .02; main.position.y = .9; g.add(mur, sol, jour, main, traits); let L = null, w = 0, h = 0; const M = new THREE.Matrix4(), craie = new THREE.MeshBasicMaterial({ color: '#ffffff' }), G = new THREE.BoxGeometry(.13, .03, .7), au = (x, y) => V((x - (w - 1) / 2) * C, 0, (y - (h - 1) / 2) * C);
  return { g, ouvrir: l => { L = l; h = l.plan.length; w = l.plan[0].length; let n = 0; l.plan.forEach((r, y) => [...r].forEach((c, x) => { const p = au(x, y); if (c === '#') { M.makeTranslation(p.x, .625, p.z); mur.setMatrixAt(n++, M); } if (c === 'S') jour.position.set(p.x, .02, p.z); })); mur.count = n; mur.instanceMatrix.needsUpdate = true; traits.clear(); }, au: (x, y) => au(x, y).add(LAB), lampe: (p, d, montrer) => { ici.value.copy(p); main.visible = montrer; const r = (d + 1) % 4; main.position.set(p.x - LAB.x + S.PAS[r][0] * .72, .8, p.z - LAB.z + S.PAS[r][1] * .72); },
    marquer: (x, y, d, n) => { const p = au(x, y), q = S.PAS[d]; const o = new THREE.Mesh(G, craie); o.position.set(p.x + q[0] * (1.05 + n * .3), .03, p.z + q[1] * (1.05 + n * .3)); if (!q[0]) o.rotation.y = PI / 2; traits.add(o); } };
}

export async function ouvrir(cv, joueur, calme, dire) {
  let G, L, ciels, scene, bouge = null; const dehors = new THREE.Group();
  const P = await promenade(cv, joueur, calme, dire, o => {
    scene = o.scene; G = galerie(); L = labyrinthe(); ciels = volants(); dehors.add(vallee(), village(), ciels); for (const x of [...SUD, ...NORD]) { const s = SUD.includes(x) ? 1 : -1; if (s < 0 && x === XM || s > 0 && x === XT) continue; const m = tache(1.3); m.position.set(x, .012, s * 6.9); G.g.add(m); }
    dehors.traverse(o => { if (o.material && o.material.isMeshLambertMaterial) o.material.emissive.set(o.isInstancedMesh ? '#22301a' : '#141c0c'); });
    dehors.children.forEach(o => { if (o !== ciels) o.traverse(q => { q.updateMatrix(); q.matrixAutoUpdate = false; }); });
    G.g.traverse(o => { o.updateMatrix(); if (![G.pierre, G.onde].includes(o)) o.matrixAutoUpdate = false; });
    const chambre = q => { const X = q.z > 0 ? SUD : NORD; return X.reduce((a, b) => abs(b - q.x) < abs(a - q.x) ? b : a); };
    return { foule: { lieu: 'bock', n: 26, chiens: 0, pigeons: 0, chats: 1 }, signes: LIEUX, depart: DEPART, objets: [G.g, L.g, dehors], brume: [260, 900], jour: [7.5, .7, '#ffe6c4', '#c08a4e'], lumiere: V(.34, .25, .9), lacet: PI / 2, tangage: .06, premiere: { oeil: V(-52, 2.2, 1), regard: V(0, 1.6, 0) }, ombre: { cadre: { left: -60, right: 60, top: 18, bottom: -18 }, distance: 150, centre: V(0, 2, 0) },
      recul: k => k === 'puits' ? V(-5, 0, 1.2) : k === 'trou' ? V(0, 0, -5.8) : V(-1.4, 0, 6.2),
      borner: q => { if (q.z < -500) return; q.x = borne(q.x, -DL + .6, DL - .6); if (abs(q.z) <= DZ - .5) return; const s = q.z > 0 ? 1 : -1, x = chambre(q), fond = s > 0 && x === XT ? 7.7 : s < 0 && x === XM ? 5 : 4.9, dx = abs(q.x - x) - (LC - .45); if (dx > 0 && dx > abs(q.z) - DZ + .5) q.z = s * (DZ - .5); else if (dx > 0) q.x = x + Math.sign(q.x - x) * (LC - .45); q.z = s * min(abs(q.z), fond); },
      obstacles: q => { const x = LIEUX.puits.x, d = hypot(q.x - x, q.z); if (d < 1.62) { q.x = x + (q.x - x) / (d || 1) * 1.62; q.z = q.z / (d || 1) * 1.62 + .01; } },
      tenirCamera: (o, pos) => { if (pos.z < -500) return; o.x = borne(o.x, -DL + .4, DL - .4); o.y = borne(o.y, .4, 4.4); const m = DZ - .35; if (abs(o.z) > m) { const x = chambre(o); if (abs(pos.z) > DZ && abs(pos.x - x) < LC) { o.x = borne(o.x, x - 1.1, x + 1.1); o.y = min(o.y, 2.1); o.z = borne(o.z, -FOND + .6, FOND - .6); } else o.z = borne(o.z, -m, m); } },
      anime: (t, dt, calme) => { if (bouge) bouge(dt); if (!calme) ciels.children.forEach((v, i) => { v.rotation.z = sin(t * .9 + i * 2) * .1; }); } };
  });
  scene.environmentIntensity = .42; P.heros.objet.traverse(o => { o.frustumCulled = false; });
  const animer = (s, f, fini) => { let k = 0; bouge = dt => { k = min(1, k + (s ? dt / s : 1)); f(k); if (k === 1) { bouge = null; if (fini) fini(); } }; };
  const x = LIEUX.puits.x;
  const puits = { vue: { vue: ({ W, H }) => ({ oeil: V(x - .62, 1.86, .3), vise: V(x + .1, -9, 0), f: W < H ? 74 : 62 }) },
    lacher: (tic, fini, vite) => { let t = 0, s = 0, eau = 0; G.pierre.visible = true; bouge = dt => { t += dt * (vite || 1); const y = 1 - S.chute(t); while (s + 1 <= min(t, S.temps)) tic(++s); G.pierre.position.y = max(-S.PUITS, y); uni.feu.value.set(x, max(-S.PUITS + 1, y), 0); if (y <= 1 - S.PUITS && !eau) { eau = t; G.pierre.visible = false; G.onde.visible = true; } if (eau) { const k = (t - eau) / 1.3; G.onde.scale.setScalar(.2 + k); G.onde.material.opacity = max(0, 1 - k); if (t - eau > S.PUITS / S.SON && !puits.dit) { puits.dit = 1; fini(); } if (k >= 1) { bouge = null; G.onde.visible = false; uni.feu.value.y = -999; } } }; puits.dit = 0; } };
  const trou = { vue: { d: 3.6, vue: ({ W, H }) => ({ oeil: V(XT, OEIL, FOND - trou.vue.d), vise: V(XT, OEIL, FOND + 40), f: W < H ? 76 : 52 }) } };
  const plan = { c: V(), d: V(0, 1, .42), l: 5.6, h: 4.4, f: 38 }; let ou = null;
  const laby = { ouvrir: l => { G.g.visible = dehors.visible = false; L.g.visible = true; L.ouvrir(l); ou = l.depart; const p = L.au(ou[0], ou[1]); laby.poser(p, ou[2]); P.plan(plan); P.sec(); }, poser: (p, d, main = laby.main) => { P.placer(p.x, p.z, Math.atan2(S.PAS[d][0], S.PAS[d][1])); plan.c.set(p.x, .4, p.z); L.lampe(p, d, main); }, main: true, marquer: L.marquer,
    marcher: (chemin, de, s, pas, fini) => { const Q = [L.au(de[0], de[1])].concat(chemin.map(c => L.au(c[0], c[1]))); let n = -1; P.guider(true); animer(s * chemin.length, k => { const v = min(chemin.length - 1e-6, k * chemin.length), i = floor(v), p = Q[i].clone().lerp(Q[i + 1], v - i); laby.poser(p, chemin[i][2]); if (i !== n) { n = i; pas(i, chemin[i][3]); } }, () => { P.guider(false); fini(); }); },
    fermer: () => { if (!L.g.visible) return; L.g.visible = false; G.g.visible = dehors.visible = true; P.guider(false); P.placer(XM - .2, -2.6, 0); P.plan(null); P.sec(); } };
  const repos = () => { bouge = null; laby.fermer(); G.pierre.visible = G.onde.visible = false; uni.feu.value.y = -999; };
  repos(); return Object.assign({}, P, { puits, trou, laby, animer, repos, debut: { oeil: V(-52, 2.3, 1.2), vise: V(0, 1.5, -.4) }, vueMain: { vue: ({ W, H }) => ({ oeil: V(XM - .6, 1.6, 2.4), vise: V(XM - 1, 1.35, -DZ), f: W < H ? 60 : 46 }) } });
}
