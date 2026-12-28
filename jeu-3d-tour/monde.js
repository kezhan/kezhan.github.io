/* La tour et ses alentours, en vraie grandeur (1 = un mètre). La tour n'est pas un modèle téléchargé : elle est calculée ici, barre par barre, à partir de ses mesures.
 * Vrai : les hauteurs, l'écart des pieds, les arches, les noms et leur place, la course du soleil. Arrangé : les rues voisines sont devenues un parc, pour voir l'ombre se poser ; les immeubles et le palais d'en face sont simples. */
import { THREE, nouveauRendu, studio, tache } from '../joueurs/perso3d.js';
import { entier } from '../joueurs/entier3d.js';
export { THREE };
const S = window.Secrets, V = (x, y, z) => new THREE.Vector3(x, y, z), { sin, cos, tan, abs, min, max, PI, hypot } = Math, borne = (x, a, b) => max(a, min(b, x)), lisse = k => { k = borne(k, 0, 1); return k * k * (3 - 2 * k); };
let g0 = 7; const alea = () => (g0 = (g0 * 16807) % 2147483647) / 2147483647;
export const LIEUX = { ombre: V(24, 0, 112), triangle: V(-26, 0, 108), noms: V(0, 0, 125) }, ARBRE = V(37, 0, 108), DEPART = V(4, 0, 142), ECHELLE = .72;

/* ---------- le profil : la demi-largeur à chaque hauteur, et l'épaisseur d'un pilier ---------- */
const courbe = P => y => { let i = 0; while (i < P.length - 2 && y > P[i + 1][0]) i++; const a = P[i], b = P[i + 1], k = borne((y - a[0]) / (b[0] - a[0]), 0, 1), pente = j => { const u = P[max(0, j - 1)], v = P[min(P.length - 1, j + 1)]; return (Math.log(v[1]) - Math.log(u[1])) / (v[0] - u[0]); }, h = b[0] - a[0], k2 = k * k, k3 = k2 * k;
  return Math.exp((2 * k3 - 3 * k2 + 1) * Math.log(a[1]) + (k3 - 2 * k2 + k) * h * pente(i) + (3 * k2 - 2 * k3) * Math.log(b[1]) + (k3 - k2) * h * pente(i + 1)); };
export const large = courbe([[0, S.PIED / 2], [57.63, 33.4], [115.73, 18.6], [155, 12.4], [196, 8.7], [276, 5]]);
const epais = courbe([[0, (S.PIED - S.ENTRE) / 2], [57.63, 15.2], [115.73, 9.9], [190, 9.1], [276, 5]]);

function charpente() {
  const l = [], p = (a, b, e) => l.push([a, b, e]);
  function treillis(A, B, C, D, e, fin) {      // un panneau entre deux montants : A-B en bas, D-C en haut
    p(A, C, e); p(B, D, e); p(D, C, e); if (!fin) return; const m = (u, v) => u.clone().lerp(v, .5), ab = m(A, B), bc = m(B, C), cd = m(C, D), da = m(D, A), f = e * .42; [[ab, bc], [bc, cd], [cd, da], [da, ab], [ab, cd], [da, bc]].forEach(q => p(q[0], q[1], f));
  }
  const coins = (y, sx, sz) => { const o = large(y), i = max(0, o - epais(y)); return [V(sx * o, y, sz * o), V(sx * i, y, sz * o), V(sx * i, y, sz * i), V(sx * o, y, sz * i)]; };
  for (const sx of [-1, 1]) for (const sz of [-1, 1]) for (let y = 3; y < 189;) { let h = max(4.6, epais(y) * .43); for (const e of [57, 115]) if (y < e && y + h * 1.5 > e) h = e - y; if (y + h * 1.5 > 189) h = 189.1 - y; const a = coins(y, sx, sz), b = coins(y + h, sx, sz), e = .28 + epais(y) * .017;
    for (let k = 0; k < 4; k++) { const n = (k + 1) % 4; p(a[k], b[k], e * 1.9); treillis(a[k], a[n], b[n], b[k], e, y < 116 || k === 0 || k === 3); } y += h; }
  for (let y = 189; y < 268;) { const h = min(5.4, 268 - y) < 3 ? 268 - y : min(5.4, 268.01 - y), q = Y => { const o = large(Y); return [V(-o, Y, -o), V(o, Y, -o), V(o, Y, o), V(-o, Y, o)]; }, a = q(y), b = q(y + h); for (let k = 0; k < 4; k++) { const n = (k + 1) % 4; p(a[k], b[k], .75); treillis(a[k], a[n], b[n], b[k], .4, true); } y += h; }
  // les quatre arches, et la grande poutre qui les coiffe
  const face = [(u, y, d) => V(u, y, d), (u, y, d) => V(-u, y, -d), (u, y, d) => V(d, y, -u), (u, y, d) => V(-d, y, u)];
  face.forEach(F => { const r = S.ENTRE / 2, n = 30, pt = (k, R) => { const a = PI * k / n, y = 2 + sin(a) * R; return F(cos(a) * R, y, large(y) - .2); }; for (let k = 0; k < n; k++) { p(pt(k, r), pt(k + 1, r), .8); p(pt(k, r + 3.4), pt(k + 1, r + 3.4), .8); p(pt(k, r), pt(k, r + 3.4), .3); p(pt(k, r), pt(k + 1, r + 3.4), .24); p(pt(k + 1, r), pt(k, r + 3.4), .24); }
    [[43.2, 52.4, 14], [106, 113, 8], [146, 149, 4]].forEach(([y0, y1, n2]) => { const a = large(y0) - .1, b = large(y1) - .1; for (let k = 0; k < n2; k++) { const u = -1 + 2 * k / n2, v = u + 2 / n2; p(F(u * a, y0, a), F(v * a, y0, a), .7); p(F(u * b, y1, b), F(v * b, y1, b), .7); treillis(F(u * a, y0, a), F(v * a, y0, a), F(v * b, y1, b), F(u * b, y1, b), .42, y0 < 100); } });
    // les galeries : des montants fins et une main courante
    [[58.2, 35.3, 40, 4.2], [116.4, 20.4, 26, 3.6], [276.7, 8.2, 12, 2.8]].forEach(([y, d, n2, h]) => { p(F(-d, y + h, d), F(d, y + h, d), .4); p(F(-d, y + 1.1, d), F(d, y + 1.1, d), .16); for (let k = 0; k <= n2; k++) { const u = -d + 2 * d * k / n2; p(F(u, y, d), F(u, y + h, d), .2); } }); });
  return l;
}
function mailles(l) {
  const m = new THREE.InstancedMesh(new THREE.BoxGeometry(1, 1, 1), new THREE.MeshStandardMaterial({ roughness: .62, metalness: .12 }), l.length), M = new THREE.Matrix4(), q = new THREE.Quaternion(), Y = V(0, 1, 0), d = V(), bas = new THREE.Color('#7d573a'), haut = new THREE.Color('#b18a63'), c = new THREE.Color();
  l.forEach(([a, b, e], i) => { d.subVectors(b, a); const L = d.length(); q.setFromUnitVectors(Y, d.divideScalar(L)); M.compose(a.clone().add(b).multiplyScalar(.5), q, V(e, L + e * .5, e)); m.setMatrixAt(i, M); m.setColorAt(i, c.lerpColors(bas, haut, min(1, a.y / 260)).multiplyScalar(.94 + alea() * .12)); });
  m.castShadow = true; m.frustumCulled = false; return m;
}
function toile(w, h, dessine) { const c = document.createElement('canvas'); c.width = w; c.height = h; dessine(c.getContext('2d'), w, h); const t = new THREE.CanvasTexture(c); t.colorSpace = THREE.SRGBColorSpace; t.anisotropy = 8; return t; }
function tour(net) {
  const g = new THREE.Group(), pieces = charpente(); g.add(mailles(pieces)); g.userData.pieces = pieces.length;
  const fer = new THREE.MeshStandardMaterial({ color: '#8d6646', roughness: .65 }), clair = new THREE.MeshStandardMaterial({ color: '#a98259', roughness: .6 }), verre = new THREE.MeshStandardMaterial({ color: '#4b5f70', roughness: .2, metalness: .3 }), pierre = new THREE.MeshStandardMaterial({ color: '#cfc2a8', roughness: .9 }), boite = (w, h, d, x, y, z, m) => { const o = new THREE.Mesh(new THREE.BoxGeometry(w, h, d), m); o.position.set(x, y, z); o.castShadow = true; g.add(o); return o; };
  for (const [y, d, l, h] of [[57.1, 35.4, 11, 1.1], [115.2, 20.5, 8, 1.1]]) for (const s of [-1, 1]) { boite(d * 2, h, l, 0, y, s * (d - l / 2), fer); boite(l, h, (d - l) * 2, s * (d - l / 2), y, 0, fer); }
  for (const s of [-1, 1]) { boite(38, 5, 9, 0, 60.8, s * 27, verre); boite(40, .7, 10.5, 0, 63.6, s * 27, clair); boite(9, 5, 38, s * 27, 60.8, 0, verre); boite(10.5, .7, 40, s * 27, 63.6, 0, clair); boite(26, 4, 26, 0, 118.6, 0, verre); boite(28, .6, 28, 0, 121, 0, clair); }
  for (const sx of [-1, 1]) for (const sz of [-1, 1]) { const c = (S.PIED - (S.PIED - S.ENTRE) / 2) / 2; boite(27.5, 1.4, 27.5, sx * c, .7, sz * c, pierre); boite(25.6, 3.4, 25.6, sx * c, 1.7, sz * c, pierre); }
  // le sommet : l'évasement, la cabine, le petit phare, l'antenne jusqu'à 330 mètres
  const ev = new THREE.Mesh(new THREE.CylinderGeometry(11.4, 7.2, 8, 4, 1), fer); ev.rotation.y = PI / 4; ev.position.y = 272; ev.castShadow = true; g.add(ev); boite(16.4, 1, 16.4, 0, 276.2, 0, fer); boite(12, 3.4, 12, 0, 278.6, 0, verre); boite(13.6, .8, 13.6, 0, 280.8, 0, clair); boite(8, 5, 8, 0, 283.6, 0, fer); boite(9, .6, 9, 0, 286.3, 0, clair);
  const dome = new THREE.Mesh(new THREE.SphereGeometry(3.6, 16, 10, 0, 2 * PI, 0, PI / 2), clair); dome.position.y = 293; dome.castShadow = true; g.add(dome); boite(5.6, 6.6, 5.6, 0, 289.8, 0, fer);
  [[2.2, 296, 304], [1.5, 304, 315], [.8, 315, 330]].forEach(([r, a, b]) => { const o = new THREE.Mesh(new THREE.CylinderGeometry(r * .8, r, b - a, 8), clair); o.position.y = (a + b) / 2; o.castShadow = true; g.add(o); });
  // la frise des noms, sous le premier étage : 18 par côté, des lettres de 60 centimètres
  const D = 35.5, W = D * 2, H = 3.1; [['champ', 0], ['bourdonnais', PI / 2], ['seine', PI], ['grenelle', -PI / 2]].forEach(([cote, a]) => {
    const t = toile(net, Math.round(net * H / W), (x, w, h) => { const m = w / W, pas = w / 18; x.fillStyle = '#7b583b'; x.fillRect(0, 0, w, h); x.fillStyle = '#94704c'; x.fillRect(0, 0, w, h * .1); x.fillRect(0, h * .9, w, h * .1); x.textAlign = 'center'; x.textBaseline = 'middle';
      S.NOMS[cote].forEach((n, i) => { x.fillStyle = '#6a4a31'; x.fillRect(i * pas + pas * .05, h * .2, pas * .9, h * .6); x.fillStyle = '#a98259'; x.fillRect(i * pas - 1.5, h * .1, 3, h * .8); x.font = '700 ' + .6 * m / .72 + 'px Arial, Helvetica, sans-serif'; x.fillStyle = '#ffcf4d'; x.save(); x.translate((i + .5) * pas, h * .51); const l = x.measureText(n).width; x.scale(min(1, pas * .84 / l), 1); x.fillText(n, 0, 0); x.restore(); }); });
    const o = new THREE.Mesh(new THREE.PlaneGeometry(W, H), new THREE.MeshStandardMaterial({ map: t, roughness: .5, emissive: '#ffffff', emissiveMap: t, emissiveIntensity: .25 })), p = new THREE.Group(); o.position.set(0, 54.9, D); p.rotation.y = a; p.add(o); g.add(p); });
  return g;
}

/* ---------- le sol, dessiné point par point : l'herbe, le parvis, les allées, la Seine ---------- */
function sol() {
  const m = new THREE.MeshLambertMaterial({ color: '#ffffff' }); m.onBeforeCompile = s => {
    s.vertexShader = s.vertexShader.replace('#include <common>', '#include <common>\nvarying vec2 vP;').replace('#include <begin_vertex>', '#include <begin_vertex>\nvP = (modelMatrix * vec4(position, 1.)).xz;');
    s.fragmentShader = s.fragmentShader.replace('#include <common>', `#include <common>
varying vec2 vP; float ha(vec2 p){ return fract(sin(dot(p, vec2(12.99, 78.23))) * 43758.5); } float br(vec2 p){ vec2 i = floor(p), f = fract(p); f = f*f*(3.-2.*f); return mix(mix(ha(i), ha(i+vec2(1,0)), f.x), mix(ha(i+vec2(0,1)), ha(i+vec2(1,1)), f.x), f.y); }
float dans(float v, float b){ float w = fwidth(v) + .02; return 1. - smoothstep(b - w, b + w, v); }`).replace('#include <color_fragment>', `#include <color_fragment>
{ vec2 p = vP, a = abs(p); float loin = exp(-length(fwidth(p)) * 2.), n = br(p * .09), f = (br(p * 2.3) * .6 + br(p * 11.) * .4 - .5) * loin; vec3 herbe = mix(vec3(.23,.44,.12), vec3(.36,.56,.18), n) * (1. + f * .5), sable = vec3(.78,.67,.50) * (1. + f * .16 + (n - .5) * .08), c = herbe;
float al = max(dans(abs(a.x - 39.), 6.), dans(abs(mod(p.y - 40., 96.) - 48.), 4.) * dans(a.x, 45.)); al *= step(88., p.y) * dans(p.y, 690.); float cour = dans(max(a.x, a.y), 88.); float tour = dans(abs(length(p - vec2(0., 20.)) - 205.), 4.) * step(-140., p.y);
c = mix(c, sable, max(max(al, cour), tour)); float dalle = max(dans(abs(p.x), 14.), dans(abs(p.y), 14.)) * cour; vec2 g = abs(fract(p / 2.4) - .5); c = mix(c, vec3(.63,.60,.56) * (1. - .22 * loin * step(.485, max(g.x, g.y)) + f * .06), dalle);
float ville = max(smoothstep(330., 336., a.x), max(step(700., p.y), step(p.y, -330.))); c = mix(c, vec3(.52,.50,.47), ville); float quai = dans(abs(p.y + 232.), 84.); c = mix(c, vec3(.66,.61,.53), quai);
float eau = dans(abs(p.y + 232.), 68.); c = mix(c, mix(vec3(.10,.25,.27), vec3(.20,.38,.40), br(vec2(p.x * .05, p.y * .16))), eau); float pont = dans(a.x, 17.) * quai; c = mix(c, mix(vec3(.42,.42,.43), vec3(.74,.69,.60), step(11., a.x)), pont); diffuseColor.rgb = c; }`); };
  const o = new THREE.Mesh(new THREE.CircleGeometry(2600, 64), m); o.rotation.x = -PI / 2; o.receiveShadow = true; return o;
}
function arbres() {
  const l = [], libre = (x, z) => Object.values(LIEUX).every(p => hypot(x - p.x, z - p.z) > 11) && hypot(x - ARBRE.x, z - ARBRE.z) > 11;
  for (let z = 100; z < 690; z += 10.5) for (const s of [-1, 1]) for (const x of [50, 60]) if (abs((z - 40) % 96 - 48) > 6) l.push([s * (x + alea() * 2), z + alea() * 2, 10 + alea() * 3]);
  for (let i = 0; i < 520; i++) { const x = (72 + alea() * 250) * (alea() < .5 ? -1 : 1), z = -135 + alea() * 800, r = hypot(x, z - 20); if (abs(r - 205) < 9 || max(abs(x), abs(z)) < 96 || x > 72 && abs(z - x * .55) < 24 + x * .12 || !libre(x, z)) continue; l.push([x, z, 8 + alea() * 7]); }
  const g = new THREE.Group(); const foret = (l, detail) => { const n = l.length, f = new THREE.IcosahedronGeometry(1, detail), P = f.attributes.position; for (let i = 0; i < P.count; i++) { const v = V().fromBufferAttribute(P, i), k = 1 + .13 * sin(v.x * 7 + v.y * 3) * cos(v.z * 6 + v.y * 5); P.setXYZ(i, v.x * k, v.y * k, v.z * k); } const N = f.attributes.normal; for (let i = 0; i < P.count; i++) { const v = V().fromBufferAttribute(P, i).normalize(); N.setXYZ(i, v.x, v.y, v.z); }
  const T = new THREE.InstancedMesh(new THREE.CylinderGeometry(.16, .26, 1, 6), new THREE.MeshLambertMaterial({ color: '#6b4d34' }), n), F = new THREE.InstancedMesh(f, new THREE.MeshLambertMaterial(), n * 2), M = new THREE.Matrix4(), q = new THREE.Quaternion(), c = new THREE.Color(), Y = V(0, 1, 0);
  l.forEach(([x, z, h], i) => { M.compose(V(x, h * .2, z), q.identity(), V(h / 11, h * .42, h / 11)); T.setMatrixAt(i, M); const r = h * .27; q.setFromAxisAngle(Y, alea() * 6); M.compose(V(x, h * .62, z), q, V(r, h * .38, r)); F.setMatrixAt(i * 2, M); M.compose(V(x + r * .4, h * .5, z + r * .3), q, V(r * .75, h * .22, r * .75)); F.setMatrixAt(i * 2 + 1, M); c.setHSL(.25 + alea() * .05, .42 + alea() * .1, .26 + alea() * .08); F.setColorAt(i * 2, c); F.setColorAt(i * 2 + 1, c.offsetHSL(0, 0, -.03)); });
  T.castShadow = F.castShadow = true; T.frustumCulled = F.frustumCulled = false; g.add(T, F); }; foret(l, 1); // l'arbre que l'on mesure est un sapin de 12 mètres : c'est sa pointe qui fait le bout de l'ombre (un feuillage rond la ferait plus longue que lui)
  const vert = new THREE.MeshLambertMaterial({ color: '#3f7a3a' }), tronc = new THREE.Mesh(new THREE.CylinderGeometry(.18, .26, 2, 10), new THREE.MeshLambertMaterial({ color: '#6b4d34' })); tronc.position.set(ARBRE.x, 1, ARBRE.z); tronc.castShadow = true; g.add(tronc);
  [[1.3, 6, 2.5], [4, 9, 2], [6.8, 12, 1.4]].forEach(([y0, y1, r]) => { const o = new THREE.Mesh(new THREE.ConeGeometry(r, y1 - y0, 18), vert); o.position.set(ARBRE.x, (y0 + y1) / 2, ARBRE.z); o.castShadow = true; g.add(o); }); return g;
}
function ville() {
  const g = new THREE.Group(), l = []; const met = (x, z, w, d, h) => l.push([x, z, w, d, h]);
  for (const s of [-1, 1]) for (let i = 0; i < 9; i++) for (let z = -120; z < 1000; z += 58) if (alea() < .94) met(s * (356 + i * 52), z + alea() * 6, 40, 46, 17 + alea() * 6);
  for (let x = -760; x < 780; x += 56) for (let i = 0; i < 5; i++) { if (abs(x) < 230 && i < 3) continue; met(x, -372 - i * 60, 44, 44, 17 + alea() * 7); }
  for (let x = -300; x < 320; x += 56) for (let i = 1; i < 4; i++) met(x, 790 + i * 56, 44, 40, 18 + alea() * 5);
  const t = toile(256, 256, (x, w, h) => { x.fillStyle = '#ddcfb4'; x.fillRect(0, 0, w, h); for (let j = 0; j < 5; j++) { x.fillStyle = '#c4b393'; x.fillRect(0, (j + 1) * h / 5 - 5, w, 4); for (let i = 0; i < 8; i++) { x.fillStyle = '#6f7880'; x.fillRect(i * w / 8 + 10, j * h / 5 + 12, 13, 30); x.fillStyle = '#efe6d2'; x.fillRect(i * w / 8 + 7, j * h / 5 + 9, 19, 3); } } });
  const mur = new THREE.InstancedMesh(new THREE.BoxGeometry(1, 1, 1), new THREE.MeshLambertMaterial({ map: t }), l.length), geo = new THREE.CylinderGeometry(.56, .707, 1, 4, 1); geo.rotateY(PI / 4); const toit = new THREE.InstancedMesh(geo, new THREE.MeshLambertMaterial({ color: '#75808d' }), l.length), M = new THREE.Matrix4(), q = new THREE.Quaternion();
  l.forEach(([x, z, w, d, h], i) => { M.compose(V(x, h / 2, z), q, V(w, h, d)); mur.setMatrixAt(i, M); M.compose(V(x, h + 2.4, z), q, V(w, 4.8, d)); toit.setMatrixAt(i, M); }); mur.frustumCulled = toit.frustumCulled = false; g.add(mur, toit);
  // le palais en face, ses deux ailes courbes ; l'École militaire au bout du jardin
  const clair = new THREE.MeshLambertMaterial({ color: '#e6dcc6' }), zinc = new THREE.MeshLambertMaterial({ color: '#6f7a86' }), b = (w, h, d, x, y, z, m, r = 0) => { const o = new THREE.Mesh(new THREE.BoxGeometry(w, h, d), m); o.position.set(x, y, z); o.rotation.y = r; g.add(o); };
  for (const s of [-1, 1]) { b(34, 32, 30, s * 48, 16, -540, clair); for (let k = 0; k < 9; k++) { const a = k / 9 * 1.15; b(25, 20, 18, s * (74 + sin(a) * 150), 10, -545 + (1 - cos(a)) * 150, clair, s * -a); } }
  b(150, 18, 26, 0, 9, 745, clair); b(154, 5, 20, 0, 20, 745, zinc); b(34, 26, 32, 0, 13, 742, clair); const d = new THREE.Mesh(new THREE.SphereGeometry(16, 20, 12, 0, 2 * PI, 0, PI / 2), zinc); d.scale.y = 1.25; d.position.set(0, 26, 742); g.add(d); return g;
}
function ciel(soleil) {
  return new THREE.Mesh(new THREE.SphereGeometry(2500, 32, 24), new THREE.ShaderMaterial({ side: THREE.BackSide, depthWrite: false, uniforms: { s: { value: soleil } }, vertexShader: 'varying vec3 v; void main(){ v = normalize(position); gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.); }',
    fragmentShader: `uniform vec3 s; varying vec3 v; float h(vec2 p){ return fract(sin(dot(p, vec2(127.1, 311.7))) * 43758.5453); } float b(vec2 p){ vec2 i = floor(p), f = fract(p); f = f*f*(3.-2.*f); return mix(mix(h(i), h(i+vec2(1,0)), f.x), mix(h(i+vec2(0,1)), h(i+vec2(1,1)), f.x), f.y); } float n(vec2 p){ return b(p) * .5 + b(p * 2.1) * .26 + b(p * 4.3) * .15 + b(p * 8.9) * .09; }
void main(){ vec3 d = normalize(v); float y = max(d.y, 0.); vec3 c = mix(vec3(.80,.90,.97), vec3(.25,.53,.86), pow(y, .55)); vec2 q = d.xz / (y + .16) * 1.5; float k = smoothstep(.5, .78, n(q)) * smoothstep(.02, .2, y); vec3 bl = mix(vec3(1.), vec3(.80,.85,.92), smoothstep(.55, .95, n(q + .12))); c = mix(c, bl, k * .85); float e = max(dot(d, s), 0.); c += vec3(1.,.93,.75) * (pow(e, 900.) * 2. + pow(e, 14.) * .16); gl_FragColor = vec4(c, 1.); #include <colorspace_fragment>
}`.replace(' #include', '\n#include') }));
}

export async function ouvrir(cv, joueur, calme, dire) {
  const rendu = nouveauRendu(cv, { alpha: false, powerPreference: 'high-performance' }); let net = min(devicePixelRatio || 1, 1.75); rendu.setPixelRatio(net); rendu.shadowMap.enabled = true; rendu.shadowMap.type = THREE.PCFSoftShadowMap; rendu.shadowMap.autoUpdate = false;
  const heros = await entier(joueur, { calme, maille: 1.6, ombres: false }), scene = new THREE.Scene(), cam = new THREE.PerspectiveCamera(55, 1, .3, 5000); scene.environment = studio(rendu); scene.environmentIntensity = .55; scene.fog = new THREE.Fog('#cfe3f0', 900, 2500);
  const vers = V(0, 1, 0), laTour = tour(min(4096, rendu.capabilities.maxTextureSize)), dome = ciel(vers); dome.renderOrder = -2; const lampe = new THREE.DirectionalLight('#fff1d6', 2.7), doux = new THREE.HemisphereLight('#cfe6ff', '#8c8a62', 1.1); lampe.castShadow = true; const finesse = min(navigator.maxTouchPoints ? 2048 : 4096, rendu.capabilities.maxTextureSize); lampe.shadow.mapSize.set(finesse, finesse); lampe.shadow.bias = -.0004; lampe.shadow.normalBias = .1; Object.assign(lampe.shadow.camera, { left: -175, right: 175, top: 190, bottom: -230, near: 50, far: 1400 });
  scene.add(dome, sol(), laTour, arbres(), ville(), doux, lampe, lampe.target, heros.objet); heros.objet.scale.setScalar(ECHELLE); const sousPieds = tache(.55); sousPieds.renderOrder = 1; scene.add(sousPieds);

  /* ---------- les trois signes ---------- */
  const signes = {}, bois = new THREE.MeshStandardMaterial({ color: '#c08a4e', roughness: .7 }), acier = new THREE.MeshStandardMaterial({ color: '#d9b04a', roughness: .3, metalness: .6 }), noir = new THREE.MeshBasicMaterial({ color: '#10240c', transparent: true, opacity: .55, depthWrite: false, polygonOffset: true, polygonOffsetFactor: -2, polygonOffsetUnits: -2 });
  const baton = new THREE.Group(), bande = [new THREE.MeshStandardMaterial({ color: '#e5402f' }), new THREE.MeshStandardMaterial({ color: '#ffffff' })]; for (let i = 0; i < 4; i++) { const o = new THREE.Mesh(new THREE.CylinderGeometry(.034, .034, .25, 12), bande[i % 2]); o.position.y = .125 + i * .25; baton.add(o); } const ombreB = new THREE.Mesh(new THREE.PlaneGeometry(1, 1).rotateX(-PI / 2).translate(.5, 0, 0), noir); signes.ombre = new THREE.Group(); signes.ombre.add(baton, ombreB); ombreB.position.y = .02;
  const cadre = new THREE.Group(), barres = [], C = 1.5; for (let i = 0; i < 4; i++) { const o = new THREE.Mesh(new THREE.BoxGeometry(.11, 1, .07), bois); cadre.add(o); barres.push(o); } const boulons = [0, 1, 2, 3].map(() => { const o = new THREE.Mesh(new THREE.CylinderGeometry(.1, .1, .14, 14).rotateX(PI / 2), acier); cadre.add(o); return o; }); signes.triangle = cadre;
  function tordre(k) { const a = k * .42, P = [[-C / 2, .1], [C / 2, .1], [C / 2 + sin(a) * C, .1 + cos(a) * C], [-C / 2 + sin(a) * C, .1 + cos(a) * C]]; P.forEach((p, i) => { const q = P[(i + 1) % 4], o = barres[i]; o.position.set((p[0] + q[0]) / 2, (p[1] + q[1]) / 2, i % 2 * .05); o.scale.y = C; o.rotation.z = Math.atan2(q[1] - p[1], q[0] - p[0]) - PI / 2; boulons[i].position.set(p[0], p[1], .03); }); }
  const vue = new THREE.Group(), gris = new THREE.MeshStandardMaterial({ color: '#4d6a86', roughness: .35, metalness: .5 }), pied = new THREE.Mesh(new THREE.CylinderGeometry(.09, .2, 1.15, 14), gris), tube = new THREE.Group(), corps = new THREE.Mesh(new THREE.CylinderGeometry(.17, .13, .8, 18).rotateX(-PI / 2), gris), bague = new THREE.Mesh(new THREE.TorusGeometry(.17, .03, 8, 20), acier); bague.position.z = -.4; tube.add(corps, bague); tube.position.y = 1.3; tube.rotation.x = .55; pied.position.y = .57; vue.add(pied, tube); signes.noms = vue;
  Object.keys(signes).forEach(k => { signes[k].position.copy(LIEUX[k]); scene.add(signes[k]); const t = tache(k === 'ombre' ? .2 : .9); t.position.set(LIEUX[k].x, .012, LIEUX[k].z); scene.add(t); }); cadre.rotation.y = .5;
  const ruban = new THREE.Mesh(new THREE.BoxGeometry(1, 1, 1).translate(.5, .5, 0), new THREE.MeshBasicMaterial({ color: '#ffd23f' })); ruban.visible = false; scene.add(ruban);
  const rond = new THREE.Mesh(new THREE.RingGeometry(.32, .45, 32).rotateX(-PI / 2), new THREE.MeshBasicMaterial({ color: '#ffffff', transparent: true, depthWrite: false })); rond.position.y = .03; rond.visible = false; scene.add(rond);
  const marques = new THREE.Group(); scene.add(marques); const matM = new THREE.MeshBasicMaterial({ color: '#7fe0ff', transparent: true, opacity: .4, depthWrite: false });

  let sun = S.soleil(0), tailleB = 1; function soleil(h) { sun = S.soleil(h); const e = cos(sun.el); vers.set(-sun.x * e, sin(sun.el), -sun.z * e).normalize(); lampe.target.position.set(0, 150, 0); lampe.position.copy(vers).multiplyScalar(700).add(lampe.target.position); ombreB.scale.set(sun.ombre * tailleB, 1, .075); ombreB.rotation.y = -Math.atan2(sun.z, sun.x); rendu.shadowMap.needsUpdate = true; return sun; }
  function long(m) { tailleB = m; baton.scale.y = m; }
  function mesurer(o, d, l, e) { ruban.visible = l > 0; ruban.position.set(o.x, .1, o.z); ruban.scale.set(max(.01, l), e * .1, e); ruban.rotation.y = -Math.atan2(d.z, d.x); }

  /* ---------- la caméra : derrière le personnage, ou posée quelque part pour un secret ---------- */
  let W = 1, H = 1, libre = { x: 0, y: 0, w: 1, h: 1 }, lacet = 0, tangage = .3, recul = 5, tenu = 0, plan = null, champ = 55; const pos = DEPART.clone(), but = V(), oeil = V(0, 60, 420), regard = V(0, 130, 0), dir = V(); let va = false, vite = 0, cap = PI, arrive = null, fixe = true, touches = {}; const clef = c => touches[c] ? 1 : 0;
  const PIED = (S.PIED - (S.PIED - S.ENTRE) / 2) / 2;
  function dimensions() { W = innerWidth; H = innerHeight; rendu.setSize(W, H, false); cam.aspect = W / H; }
  // un plan : ce qu'il faut voir (centre c, demi-largeur l, demi-hauteur h), et de quel côté (d) ; la distance vient de la place libre
  function cadrer({ c, d, l, h, f = 40 }) { const t = tan(f * PI / 360), k = max(h / (t * libre.h / H), l / (t * (W / H) * libre.w / W)); return { oeil: c.clone().addScaledVector(d.clone().normalize(), k), vise: c.clone(), f }; }
  function camera(dt) {
    let o, v, f; if (plan) { const p = plan.type === 'lunette' ? lunette() : cadrer(plan); o = p.oeil; v = p.vise; f = p.f; }
    else { const c = cos(tangage); dir.set(sin(lacet) * c, sin(tangage), -cos(lacet) * c); o = V(pos.x - dir.x * recul, max(.45, pos.y + 1.15 - dir.y * recul), pos.z - dir.z * recul); v = o.clone().addScaledVector(dir, 20); f = W < H ? 66 : 55; }
    const k = dt >= 1 ? 1 : 1 - Math.exp(-dt * (plan ? 3.2 : fixe ? 3 : 14)); if (!plan && fixe && oeil.distanceTo(o) < .4) fixe = false; oeil.lerp(o, k); regard.lerp(v, k); champ += (f - champ) * k; cam.fov = champ; cam.position.copy(oeil); cam.lookAt(regard);
    if (plan) cam.setViewOffset(W, H, W / 2 - (libre.x + libre.w / 2), H / 2 - (libre.y + libre.h / 2), W, H); else cam.clearViewOffset(); cam.updateProjectionMatrix(); dome.position.set(oeil.x, 0, oeil.z);
  }
  let visee = 0; function lunette() { const o = V(LIEUX.noms.x, 1.6, LIEUX.noms.z), d = o.distanceTo(V(0, 54.9, 35.5)), demi = min(8, 5 * W / H * libre.h / H + 2.5); return { oeil: o, vise: V(visee, 54.9, 35.5), f: 2 * Math.atan(demi / d / (W / H * libre.w / W)) * 180 / PI }; }
  const rayon = new THREE.Raycaster(), souris = new THREE.Vector2(), plat = new THREE.Plane(V(0, 1, 0), 0), mur = new THREE.Plane(V(0, 0, 1), -35.5), touche = V();
  function vise(x, y) { souris.set(x / W * 2 - 1, 1 - y / H * 2); rayon.setFromCamera(souris, cam); }
  function pointer(x, y) {
    vise(x, y); if (plan) { if (plan.type === 'lunette' && rayon.ray.intersectPlane(mur, touche) && abs(touche.y - 54.9) < 3 && abs(touche.x) < 35.5) return Math.floor((touche.x + 35.5) / 71 * 18); return null; }
    for (const k in signes) { const c = LIEUX[k].clone(); c.y = .8; if (rayon.ray.distanceSqToPoint(c) < 1.1) { aller(k); return k; } }
    if (!rayon.ray.intersectPlane(plat, touche)) return null; const d = hypot(touche.x - pos.x, touche.z - pos.z); if (d > 160) { touche.sub(pos).multiplyScalar(160 / d).add(pos); touche.y = 0; } marcher(touche); return null;
  }
  function marcher(p, fin) { but.set(borne(p.x, -325, 325), 0, borne(p.z, -145, 680)); arrive = fin || null; va = true; vite = pos.distanceTo(but) > 9 ? 7 : 2.6; rond.position.set(but.x, .03, but.z); rond.visible = true; rond.userData.t = 0; bloque = 0; }
  const devant = k => { const l = LIEUX[k], d = pos.clone().sub(l).setY(0); if (d.length() < .1) d.set(0, 0, 1); return l.clone().add(d.setLength(1.7)); };
  function aller(k, fin) { if (pos.distanceTo(LIEUX[k]) < 2.4) { if (fin) fin(); dire.touche(k); return; } marcher(devant(k), () => { if (fin) fin(); dire.touche(k); }); }
  function poser(k) { const p = k ? LIEUX[k].clone().add(V(k === 'triangle' ? 2 : -2, 0, 6)) : DEPART; pos.copy(p); va = false; rond.visible = false; lacet = k ? Math.atan2(LIEUX[k].x - p.x, p.z - LIEUX[k].z) : 0; tangage = k ? .12 : .3; cap = PI + -lacet; fixe = true; }
  let bloque = 0, avantPos = V();
  function bouger(dt) {
    const ax = clef('ArrowRight') + clef('KeyD') - clef('ArrowLeft') - clef('KeyA'), az = clef('ArrowUp') + clef('KeyW') - clef('ArrowDown') - clef('KeyS'); let dx = 0, dz = 0, v = 0;
    if (!plan && (ax || az)) { va = false; rond.visible = false; const n = hypot(ax, az), a = lacet + Math.atan2(ax, az); dx = sin(a); dz = -cos(a); v = touches.ShiftLeft ? 2.6 : 6; if (!n) v = 0; }
    else if (va) { dx = but.x - pos.x; dz = but.z - pos.z; const d = hypot(dx, dz); if (d < .12) { va = false; rond.visible = false; const f = arrive; arrive = null; if (f) f(); } else { dx /= d; dz /= d; v = min(vite, max(1.4, d * 3)); } }
    if (v) { avantPos.copy(pos); const p = min(v * dt, va ? hypot(but.x - pos.x, but.z - pos.z) : 9); pos.x = borne(pos.x + dx * p, -325, 325); pos.z = borne(pos.z + dz * p, -145, 680);
      for (const sx of [-1, 1]) for (const sz of [-1, 1]) { const x = pos.x - sx * PIED, z = pos.z - sz * PIED, b = 14.4; if (abs(x) < b && abs(z) < b) { if (b - abs(x) < b - abs(z)) { pos.x = sx * PIED + (x < 0 ? -b : b); if (abs(dz) < .5) pos.z += (dz < 0 ? -1 : 1) * p; } else { pos.z = sz * PIED + (z < 0 ? -b : b); if (abs(dx) < .5) pos.x += (dx < 0 ? -1 : 1) * p; } } }
      for (const k in LIEUX) { const d = hypot(pos.x - LIEUX[k].x, pos.z - LIEUX[k].z); if (d < .95) { pos.x = LIEUX[k].x + (pos.x - LIEUX[k].x) / (d || 1) * .95; pos.z = LIEUX[k].z + (pos.z - LIEUX[k].z) / (d || 1) * .95; } }
      if (avantPos.distanceTo(pos) < p * .15) { if ((bloque += dt) > 1.2) { va = false; rond.visible = false; arrive = null; } } else bloque = 0;
      const c = Math.atan2(dx, dz); let e = ((c - cap + PI) % (2 * PI) + 2 * PI) % (2 * PI) - PI; cap += e * min(1, dt * 11); heros.allure(v / ECHELLE); heros.jouer('marche');
      if (!tenu && !plan) { const L = Math.atan2(dx, -dz); let r = ((L - lacet + PI) % (2 * PI) + 2 * PI) % (2 * PI) - PI; if (abs(r) < 2.5) lacet += r * min(1, dt * 1.1); }
    } else if (heros.geste() === 'marche') heros.jouer('attend');
    heros.objet.position.copy(pos); heros.objet.rotation.y = cap; sousPieds.position.set(pos.x, .02, pos.z);
  }
  function tourner(k) { cap = Math.atan2(LIEUX[k].x - pos.x, LIEUX[k].z - pos.z); }

  let t = 0, avant = 0, lents = 0, tourne = false, proche = null, images = 0;
  function image(m) {
    if (document.hidden) { tourne = false; return; } const brut = (m - avant) / 1000, dt = min(.05, brut); avant = m; t += dt; images++;
    if (brut > .042 && brut < 1) { if (++lents > 40 && net > .75) { net = max(.75, net * .78); rendu.setPixelRatio(net); dimensions(); lents = 0; } } else if (lents) lents -= .5;      // tablette lente : une image moins fine, jamais moins de jeu
    if (tenu > 0) tenu = max(0, tenu - dt); bouger(dt); heros.temps(dt); if (!calme) tordre(sin(t * 1.7) * (.6 + .4 * sin(t * .5))); if (rond.visible) { rond.userData.t += dt; const k = 1 + .2 * sin(rond.userData.t * 7); rond.scale.set(k, 1, k); }
    let p = null; if (!plan) for (const k in LIEUX) if (hypot(pos.x - LIEUX[k].x, pos.z - LIEUX[k].z) < 6) p = k; if (p !== proche) { proche = p; dire.pres(p); }
    camera(dt); rendu.render(scene, cam); if (dire.image) dire.image(t); requestAnimationFrame(image);
  }
  function lancer() { if (!tourne) { tourne = true; avant = performance.now(); requestAnimationFrame(image); } }

  /* ---------- les doigts : toucher pour marcher, glisser pour regarder, pincer pour s'approcher ---------- */
  const doigts = new Map(); let bouge = 0, ecart = 0;
  cv.addEventListener('pointerdown', e => { cv.setPointerCapture(e.pointerId); doigts.set(e.pointerId, [e.clientX, e.clientY]); if (doigts.size === 1) bouge = 0; else { bouge = 99; const [a, b] = [...doigts.values()]; ecart = hypot(a[0] - b[0], a[1] - b[1]); } });
  cv.addEventListener('pointermove', e => { const d = doigts.get(e.pointerId); if (!d) return; const dx = e.clientX - d[0], dy = e.clientY - d[1]; doigts.set(e.pointerId, [e.clientX, e.clientY]);
    if (doigts.size === 2) { const [a, b] = [...doigts.values()], n = hypot(a[0] - b[0], a[1] - b[1]); if (ecart) recul = borne(recul * ecart / n, 2.4, 16); ecart = n; return; }
    bouge += abs(dx) + abs(dy); if (bouge < 9) return; if (plan) { if (plan.type === 'lunette') visee = borne(visee - dx * 16 / W, -33, 33); return; } tenu = 2.5; lacet += -dx * .0048; tangage = borne(tangage + dy * .0042, -1.1, 1.15); });
  const leve = e => { if (!doigts.delete(e.pointerId)) return; if (e.type === 'pointerup' && bouge < 9 && !doigts.size) { const r = pointer(e.clientX, e.clientY); if (typeof r === 'number') dire.nom(r); } }; cv.addEventListener('pointerup', leve); cv.addEventListener('pointercancel', leve);
  cv.addEventListener('wheel', e => { e.preventDefault(); if (plan) { if (plan.type === 'lunette') visee = borne(visee + (e.deltaY + e.deltaX) * .02, -33, 33); } else recul = borne(recul * (1 + e.deltaY * .001), 2.4, 16); }, { passive: false });
  addEventListener('keydown', e => { if (/^(Arrow|Key[WASD]|ShiftLeft)/.test(e.code) && !/INPUT|BUTTON/.test(document.activeElement.tagName)) { touches[e.code] = 1; if (/^Arrow/.test(e.code)) e.preventDefault(); if (plan && plan.type === 'lunette' && /Left|Right/.test(e.code)) visee = borne(visee + (/Left/.test(e.code) ? -3 : 3), -33, 33); } }); addEventListener('keyup', e => { delete touches[e.code]; }); addEventListener('blur', () => { touches = {}; });
  addEventListener('resize', dimensions); document.addEventListener('visibilitychange', () => { if (!document.hidden) lancer(); }); cv.addEventListener('webglcontextlost', e => e.preventDefault()); cv.addEventListener('webglcontextrestored', () => { rendu.shadowMap.needsUpdate = true; lancer(); });

  dimensions(); soleil(2.2); tordre(.6); poser(); libre = { x: 0, y: 0, w: W, h: H }; camera(1); heros.objet.position.copy(pos);
  const proj = V();
  return { heros, soleil, long, mesurer, aller, marcher, poser, tourner, lancer, pointer, arret: () => { va = false; rond.visible = false; arrive = null; },
    cadre: z => { libre = z; }, plan: p => { if (plan && !p) fixe = true; plan = p; if (p) { va = false; rond.visible = false; } }, viser: x => { if (x !== undefined) visee = x; return visee; }, sec: () => { camera(1); },
    marquer: (i, oui) => { if (i === null) { marques.clear(); return; } const o = marques.getObjectByName('n' + i); if (!oui) { if (o) marques.remove(o); return; } if (o) return; const m = new THREE.Mesh(new THREE.PlaneGeometry(3.6, 1.9), matM); m.name = 'n' + i; m.position.set(-35.5 + (i + .5) * 71 / 18, 54.9, 35.6); marques.add(m); },
    ecran: (x, y, z) => { proj.set(x, y, z).project(cam); return { x: (proj.x + 1) / 2 * W, y: (1 - proj.y) / 2 * H, devant: proj.z < 1 }; }, heure: () => sun, ou: () => pos.clone(), etat: () => ({ pieces: laTour.userData.pieces, triangles: rendu.info.render.triangles, appels: rendu.info.render.calls, net, images, va, plan: !!plan }) };
}
