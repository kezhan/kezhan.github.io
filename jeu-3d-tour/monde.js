/* La tour et ses alentours, en vraie grandeur (1 = un mètre). La tour n'est pas un modèle téléchargé : elle est calculée ici, barre par barre, à partir de ses mesures.
 * Vrai : les hauteurs, l'écart des pieds, les arches, les noms et leur place, la course du soleil. Arrangé : les rues voisines sont devenues un parc, pour voir l'ombre se poser ; les immeubles et le palais d'en face sont simples. Les étages où l'on monte : etages.js. */
import { THREE, V, borne, alea, toile, peindre, foret, tache, promenade } from '../joueurs/promenade3d.js?v=6';
import { NIVEAUX, HAUTS, ARRIVEES, RECULS, niveau, rester, gardes, planchers, objets } from './etages.js?v=3';
export { THREE };
const S = window.Secrets, { sin, cos, abs, min, max, PI, hypot } = Math;
export const LIEUX = { ...HAUTS, ombre: V(24, 0, 112), triangle: V(-26, 0, 108), noms: V(0, 0, 125) }, ARBRE = V(37, 0, 108), DEPART = V(4, 0, 142);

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
  gardes(p); return l;
}
function mailles(l) {
  const m = new THREE.InstancedMesh(new THREE.BoxGeometry(1, 1, 1), new THREE.MeshStandardMaterial({ roughness: .62, metalness: .12 }), l.length), M = new THREE.Matrix4(), q = new THREE.Quaternion(), Y = V(0, 1, 0), d = V(), bas = new THREE.Color('#7d573a'), haut = new THREE.Color('#b18a63'), c = new THREE.Color();
  l.forEach(([a, b, e], i) => { d.subVectors(b, a); const L = d.length(); q.setFromUnitVectors(Y, d.divideScalar(L)); M.compose(a.clone().add(b).multiplyScalar(.5), q, V(e, L + e * .5, e)); m.setMatrixAt(i, M); m.setColorAt(i, c.lerpColors(bas, haut, min(1, a.y / 260)).multiplyScalar(.94 + alea() * .12)); });
  m.castShadow = true; m.frustumCulled = false; return m;
}
function tour(net) {
  const g = new THREE.Group(), pieces = charpente(); g.add(mailles(pieces)); g.userData.pieces = pieces.length; g.userData.liste = pieces;
  const fer = new THREE.MeshStandardMaterial({ color: '#8d6646', roughness: .65 }), clair = new THREE.MeshStandardMaterial({ color: '#a98259', roughness: .6 }), verre = new THREE.MeshStandardMaterial({ color: '#4b5f70', roughness: .2, metalness: .3 }), pierre = new THREE.MeshStandardMaterial({ color: '#cfc2a8', roughness: .9 }), boite = (w, h, d, x, y, z, m) => { const o = new THREE.Mesh(new THREE.BoxGeometry(w, h, d), m); o.position.set(x, y, z); o.castShadow = true; g.add(o); return o; };
  for (const [y, d, l, h] of [[57.1, 35.4, 11, 1.1], [115.2, 20.5, 8, 1.1]]) for (const s of [-1, 1]) { boite(d * 2, h, l, 0, y, s * (d - l / 2), fer); boite(l, h, (d - l) * 2, s * (d - l / 2), y, 0, fer); }
  for (const s of [-1, 1]) { boite(9, 5, 38, s * 27, 60.8, 0, verre); boite(10.5, .7, 40, s * 27, 63.6, 0, clair); boite(6.4, 3.6, 12, s * 13.4, 117.5, 0, verre); boite(7.4, .4, 13, s * 13.4, 119.5, 0, clair); } g.add(planchers());
  for (const sx of [-1, 1]) for (const sz of [-1, 1]) { const c = (S.PIED - (S.PIED - S.ENTRE) / 2) / 2; boite(27.5, 1.4, 27.5, sx * c, .7, sz * c, pierre); boite(25.6, 3.4, 25.6, sx * c, 1.7, sz * c, pierre); }
  // le sommet : l'évasement, la cabine, le petit phare, l'antenne jusqu'à 330 mètres
  const ev = new THREE.Mesh(new THREE.CylinderGeometry(11.4, 7.2, 8, 4, 1), fer); ev.rotation.y = PI / 4; ev.position.y = 272; ev.castShadow = true; g.add(ev); boite(16.4, 1, 16.4, 0, 276.2, 0, fer); boite(12, 3.4, 12, 0, 278.6, 0, verre); boite(13.6, .8, 13.6, 0, 280.8, 0, clair); boite(8, 5, 8, 0, 283.6, 0, fer); boite(9, .6, 9, 0, 286.3, 0, clair);
  const dome = new THREE.Mesh(new THREE.SphereGeometry(3.6, 16, 10, 0, 2 * PI, 0, PI / 2), clair); dome.position.y = 293; dome.castShadow = true; g.add(dome); boite(5.6, 6.6, 5.6, 0, 289.8, 0, fer);
  [[2.2, 296, 304], [1.5, 304, 315], [.8, 315, 329.2]].forEach(([r, a, b]) => { const o = new THREE.Mesh(new THREE.CylinderGeometry(r * .8, r, b - a, 8), clair); o.position.y = (a + b) / 2; o.castShadow = true; g.add(o); });
  // la frise des noms, sous le premier étage : 18 par côté, des lettres de 60 centimètres
  const D = 35.5, W = D * 2, H = 3.1; [['champ', 0], ['bourdonnais', PI / 2], ['seine', PI], ['grenelle', -PI / 2]].forEach(([cote, a]) => {
    const t = toile(net, Math.round(net * H / W), (x, w, h) => { const m = w / W, pas = w / 18; x.fillStyle = '#7b583b'; x.fillRect(0, 0, w, h); x.fillStyle = '#94704c'; x.fillRect(0, 0, w, h * .1); x.fillRect(0, h * .9, w, h * .1); x.textAlign = 'center'; x.textBaseline = 'middle';
      S.NOMS[cote].forEach((n, i) => { x.fillStyle = '#6a4a31'; x.fillRect(i * pas + pas * .05, h * .2, pas * .9, h * .6); x.fillStyle = '#a98259'; x.fillRect(i * pas - 1.5, h * .1, 3, h * .8); x.font = '700 ' + .6 * m / .72 + 'px Arial, Helvetica, sans-serif'; x.fillStyle = '#ffcf4d'; x.save(); x.translate((i + .5) * pas, h * .51); const l = x.measureText(n).width; x.scale(min(1, pas * .84 / l), 1); x.fillText(n, 0, 0); x.restore(); }); });
    const o = new THREE.Mesh(new THREE.PlaneGeometry(W, H), new THREE.MeshStandardMaterial({ map: t, roughness: .5, emissive: '#ffffff', emissiveMap: t, emissiveIntensity: .25 })), p = new THREE.Group(); o.position.set(0, 54.9, D); p.rotation.y = a; p.add(o); g.add(p); });
  return g;
}

/* ---------- le sol, dessiné point par point : l'herbe, le parvis, les allées, la Seine ---------- */
function sol() {
  const o = new THREE.Mesh(new THREE.CircleGeometry(12000, 96), peindre(`float al = max(dans(abs(a.x - 39.), 6.), dans(abs(mod(p.y - 40., 96.) - 48.), 4.) * dans(a.x, 45.)); al *= step(88., p.y) * dans(p.y, 690.); float cour = dans(max(a.x, a.y), 88.); float tour = dans(abs(length(p - vec2(0., 20.)) - 205.), 4.) * step(-140., p.y);
c = mix(c, sable, max(max(al, cour), tour)); float dalle = max(dans(abs(p.x), 14.), dans(abs(p.y), 14.)) * cour; vec2 g = abs(fract(p / 2.4) - .5); c = mix(c, vec3(.63,.60,.56) * (1. - .22 * loin * step(.485, max(g.x, g.y)) + f * .06), dalle);
float ville = max(smoothstep(330., 336., a.x), max(step(700., p.y), step(p.y, -330.))); c = mix(c, vec3(.52,.50,.47), ville); float bout = max(step(810., a.x), max(step(1000., p.y), step(p.y, -640.))); if (bout > .5) { float w = length(fwidth(p)), an = floor(br(p * .0011) * 5.) * .5; vec2 q = mat2(cos(an), -sin(an), sin(an), cos(an)) * p / 62., k = floor(q), u = abs(fract(q) - .5); vec3 toit = mix(vec3(.50,.54,.60), vec3(.80,.75,.66), ha(k)); toit = mix(vec3(.46,.45,.44), toit, smoothstep(.44, .38, max(u.x, u.y))); c = mix(toit, vec3(.62,.62,.60), smoothstep(14., 60., w)); c = mix(c, vec3(.27,.42,.20), smoothstep(.70, .74, br(p * .0016 + 9.))); c = mix(c, vec3(.35,.48,.27), smoothstep(6500., 9000., length(p))); } float quai = dans(abs(p.y + 232.), 84.); c = mix(c, vec3(.66,.61,.53), quai);
float eau = dans(abs(p.y + 232.), 68.); c = mix(c, mix(vec3(.10,.25,.27), vec3(.20,.38,.40), br(vec2(p.x * .05, p.y * .16))), eau); float pont = dans(a.x, 17.) * quai; c = mix(c, mix(vec3(.42,.42,.43), vec3(.74,.69,.60), step(11., a.x)), pont);`)); o.rotation.x = -PI / 2; o.receiveShadow = true; return o;
}
function arbres() {
  const l = [], libre = (x, z) => Object.values(LIEUX).filter(p => p.y < 1).every(p => hypot(x - p.x, z - p.z) > 11) && hypot(x - ARBRE.x, z - ARBRE.z) > 11;
  for (let z = 100; z < 690; z += 10.5) for (const s of [-1, 1]) for (const x of [50, 60]) if (abs((z - 40) % 96 - 48) > 6) l.push([s * (x + alea() * 2), z + alea() * 2, 10 + alea() * 3]);
  for (let i = 0; i < 520; i++) { const x = (72 + alea() * 250) * (alea() < .5 ? -1 : 1), z = -135 + alea() * 800, r = hypot(x, z - 20); if (abs(r - 205) < 9 || max(abs(x), abs(z)) < 96 || x > 72 && abs(z - x * .55) < 24 + x * .12 || !libre(x, z)) continue; l.push([x, z, 8 + alea() * 7]); }
  const g = foret(l); // l'arbre que l'on mesure est un sapin de 12 mètres : c'est sa pointe qui fait le bout de l'ombre (un feuillage rond la ferait plus longue que lui)
  const vert = new THREE.MeshLambertMaterial({ color: '#3f7a3a' }), tronc = new THREE.Mesh(new THREE.CylinderGeometry(.18, .26, 2, 10), new THREE.MeshLambertMaterial({ color: '#6b4d34' })); tronc.position.set(ARBRE.x, 1, ARBRE.z); tronc.castShadow = true; g.add(tronc);
  [[1.3, 6, 2.5], [4, 9, 2], [6.8, 12, 1.4]].forEach(([y0, y1, r]) => { const o = new THREE.Mesh(new THREE.ConeGeometry(r, y1 - y0, 18), vert); o.position.set(ARBRE.x, (y0 + y1) / 2, ARBRE.z); o.castShadow = true; g.add(o); }); return g;
}function ville() {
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

export async function ouvrir(cv, joueur, calme, dire) {
  let laTour, scene, haut, visee = 0, sun = S.soleil(0), tailleB = 1; const mur = new THREE.Plane(V(0, 0, 1), -35.5), touche = V(), PIED = (S.PIED - (S.PIED - S.ENTRE) / 2) / 2; let baton, ombreB, tordre, ruban, marques, matM;
  let P = null; P = await promenade(cv, joueur, calme, dire, outils => { scene = outils.scene; laTour = tour(outils.texture);
  /* ---------- les trois signes ---------- */
  const signes = {}, bois = new THREE.MeshStandardMaterial({ color: '#c08a4e', roughness: .7 }), acier = new THREE.MeshStandardMaterial({ color: '#d9b04a', roughness: .3, metalness: .6 }), noir = new THREE.MeshBasicMaterial({ color: '#10240c', transparent: true, opacity: .55, depthWrite: false, polygonOffset: true, polygonOffsetFactor: -2, polygonOffsetUnits: -2 });
  baton = new THREE.Group(); const bande = [new THREE.MeshStandardMaterial({ color: '#e5402f' }), new THREE.MeshStandardMaterial({ color: '#ffffff' })]; for (let i = 0; i < 4; i++) { const o = new THREE.Mesh(new THREE.CylinderGeometry(.034, .034, .25, 12), bande[i % 2]); o.position.y = .125 + i * .25; baton.add(o); } ombreB = new THREE.Mesh(new THREE.PlaneGeometry(1, 1).rotateX(-PI / 2).translate(.5, 0, 0), noir); signes.ombre = new THREE.Group(); signes.ombre.add(baton, ombreB); ombreB.position.y = .02;
  const cadre = new THREE.Group(), barres = [], C = 1.5; for (let i = 0; i < 4; i++) { const o = new THREE.Mesh(new THREE.BoxGeometry(.11, 1, .07), bois); cadre.add(o); barres.push(o); } const boulons = [0, 1, 2, 3].map(() => { const o = new THREE.Mesh(new THREE.CylinderGeometry(.1, .1, .14, 14).rotateX(PI / 2), acier); cadre.add(o); return o; }); signes.triangle = cadre;
  tordre = k => { const a = k * .42, P = [[-C / 2, .1], [C / 2, .1], [C / 2 + sin(a) * C, .1 + cos(a) * C], [-C / 2 + sin(a) * C, .1 + cos(a) * C]]; P.forEach((p, i) => { const q = P[(i + 1) % 4], o = barres[i]; o.position.set((p[0] + q[0]) / 2, (p[1] + q[1]) / 2, i % 2 * .05); o.scale.y = C; o.rotation.z = Math.atan2(q[1] - p[1], q[0] - p[0]) - PI / 2; boulons[i].position.set(p[0], p[1], .03); }); }
  const vue = new THREE.Group(), gris = new THREE.MeshStandardMaterial({ color: '#4d6a86', roughness: .35, metalness: .5 }), pied = new THREE.Mesh(new THREE.CylinderGeometry(.09, .2, 1.15, 14), gris), tube = new THREE.Group(), corps = new THREE.Mesh(new THREE.CylinderGeometry(.17, .13, .8, 18).rotateX(-PI / 2), gris), bague = new THREE.Mesh(new THREE.TorusGeometry(.17, .03, 8, 20), acier); bague.position.z = -.4; tube.add(corps, bague); tube.position.y = 1.3; tube.rotation.x = .55; pied.position.y = .57; vue.add(pied, tube); signes.noms = vue;
  haut = objets(signes, scene, laTour.userData.liste); ['ombre', 'triangle', 'noms'].forEach(k => { signes[k].position.copy(LIEUX[k]); scene.add(signes[k]); const t = tache(k === 'ombre' ? .2 : .9); t.position.set(LIEUX[k].x, .012, LIEUX[k].z); scene.add(t); }); cadre.rotation.y = .5;
  ruban = new THREE.Mesh(new THREE.BoxGeometry(1, 1, 1).translate(.5, .5, 0), new THREE.MeshBasicMaterial({ color: '#ffd23f' })); ruban.visible = false; scene.add(ruban);
  marques = new THREE.Group(); scene.add(marques); matM = new THREE.MeshBasicMaterial({ color: '#7fe0ff', transparent: true, opacity: .4, depthWrite: false });
    return { signes: LIEUX, depart: DEPART, objets: [sol(), laTour, arbres(), ville()], brume: [900, 2500], etages: true, premiere: { oeil: V(0, 60, 420), regard: V(0, 130, 0) }, ombre: { cadre: { left: -175, right: 175, top: 190, bottom: -230 }, distance: 700, centre: V(0, 150, 0) }, recul: k => RECULS[k] || V(k === 'triangle' ? 2 : -2, 0, 6),
      anime: (t, dt, calme) => { haut.temps(dt); const a = max(0, P ? P.oeil() - 20 : 0); scene.fog.near = 900 + a * 9; scene.fog.far = 2500 + a * 34; if (!calme) tordre(sin(t * 1.7) * (.6 + .4 * sin(t * .5))); }, borner: p => { if (rester(p)) return; p.x = borne(p.x, -325, 325); p.z = borne(p.z, -145, 680); },
      obstacles: (pos, dx, dz, p) => { if (pos.y > 3) return; if (abs(pos.x + 49.8) < 1.35 && pos.z < 68.3 && pos.z > 64) pos.z = 68.3; for (const sx of [-1, 1]) for (const sz of [-1, 1]) { const x = pos.x - sx * PIED, z = pos.z - sz * PIED, b = 14.4; if (abs(x) < b && abs(z) < b) { if (b - abs(x) < b - abs(z)) { pos.x = sx * PIED + (x < 0 ? -b : b); if (abs(dz) < .5) pos.z += (dz < 0 ? -1 : 1) * p; } else { pos.z = sz * PIED + (z < 0 ? -b : b); if (abs(dx) < .5) pos.x += (dx < 0 ? -1 : 1) * p; } } } } };
  });
  function soleil(h) { sun = S.soleil(h); const e = cos(sun.el); P.eclairer(V(-sun.x * e, sin(sun.el), -sun.z * e)); ombreB.scale.set(sun.ombre * tailleB, 1, .075); ombreB.rotation.y = -Math.atan2(sun.z, sun.x); return sun; }
  function long(m) { tailleB = m; baton.scale.y = m; }
  function mesurer(o, d, l, e) { ruban.visible = l > 0; ruban.position.set(o.x, .1, o.z); ruban.scale.set(max(.01, l), e * .1, e); ruban.rotation.y = -Math.atan2(d.z, d.x); }
  // la longue-vue : on glisse le long de la frise, on touche un nom
  const lunette = { vue: ({ W, H, libre }) => { const o = V(LIEUX.noms.x, 1.6, LIEUX.noms.z), d = o.distanceTo(V(0, 54.9, 35.5)), demi = min(8, 5 * W / H * libre.h / H + 2.5); return { oeil: o, vise: V(visee, 54.9, 35.5), f: 2 * Math.atan(demi / d / (W / H * libre.w / W)) * 180 / PI }; }, glisse: dx => { visee = borne(visee - dx * 16, -33, 33); }, touche: r => r.intersectPlane(mur, touche) && abs(touche.y - 54.9) < 3 && abs(touche.x) < 35.5 ? Math.floor((touche.x + 35.5) / 71 * 18) : null };
  soleil(2.2); tordre(.6);
  const etage = i => { if (i === niveau(P.ou().y)) return false; P.poser(i ? ARRIVEES[i] : null); return true; };
  return Object.assign({}, P, { haut, etage, niveau: () => niveau(P.ou().y), soleil, long, mesurer, plan: p => P.plan(p && p.type === 'lunette' ? lunette : p), viser: x => { if (x !== undefined) visee = x; return visee; }, heure: () => sun, etat: () => Object.assign({ pieces: laTour.userData.pieces }, P.etat()),
    marquer: (i, oui) => { if (i === null) { marques.clear(); return; } const o = marques.getObjectByName('n' + i); if (!oui) { if (o) marques.remove(o); return; } if (o) return; const m = new THREE.Mesh(new THREE.PlaneGeometry(3.6, 1.9), matM); m.name = 'n' + i; m.position.set(-35.5 + (i + .5) * 71 / 18, 54.9, 35.6); marques.add(m); } });
}
