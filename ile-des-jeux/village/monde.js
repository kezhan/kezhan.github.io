/* The village in 3D: walking through it at the height of a child, and seeing it from above like a map.
 *   const m = await creerMonde(canvas, { joueur, calme, touche(id), arrive() });
 *   m.aller(x, z, then) ; m.allerA(id, then) ; m.vue('rue' | 'haut' | { oeil, vise, f }) ; m.ecran(x, y, z) ; m.porter('farine')
 * Shapes and light come from modeles/village.bin (outils/modeliser.py): the light of the sun was worked out once and is stored in the colours, so that a tablet has almost nothing to compute. */
import * as THREE from '../lib/three.module.min.js';
import { nouveauRendu, studio, tache } from '../../joueurs/perso3d.js';
import { entier } from '../../joueurs/entier3d.js';
const { sin, cos, tan, abs, min, max, PI, hypot, atan2, exp } = Math, V = (x, y, z) => new THREE.Vector3(x, y, z), P = window.VILLAGE, CH = window.Chemin, ICI = f => new URL(f, import.meta.url).href;
export { THREE };
const SOLEIL = V(-0.62, 0.92, 0.62).normalize(), CIEL = '#8ccbf2', BRUME = '#cfe8f5', T_HEROS = 0.66, VITESSE = 3.4;
const angle = a => ((a + PI) % (2 * PI) + 2 * PI) % (2 * PI) - PI;

/* ---------- the file ---------- */
export async function charger(nom) {
  if (typeof DecompressionStream !== 'function') throw new Error('gzip'); const r = await fetch(ICI('modeles/' + nom + '.gz')); if (!r.ok) throw new Error(nom + ' : ' + r.status);      // an old browser gets the drawn map (carte.js)
  const t = await new Response(r.body.pipeThrough(new DecompressionStream('gzip'))).arrayBuffer(); return CH.lire(t);
}
export function geometrie(f, nom) {
  const i = f.t.pieces[nom], g = new THREE.BufferGeometry(), o = f.base; if (!i) throw new Error('piece ' + nom);
  // positions come back to metres here: everything after (bounds, rays, copies) is simple
  const q = new Uint16Array(f.tampon, o + i.p, i.n * 4), p = new Float32Array(i.n * 3); for (let k = 0; k < i.n; k++) for (let a = 0; a < 3; a++) p[k * 3 + a] = i.bas[a] + q[k * 4 + a] * i.e;
  g.setAttribute('position', new THREE.BufferAttribute(p, 3)); g.setAttribute('color', new THREE.BufferAttribute(new Uint8Array(f.tampon, o + i.c, i.n * 4), 4, true));
  if (i.u !== undefined) g.setAttribute('uv', new THREE.BufferAttribute(new Uint16Array(f.tampon, o + i.u, i.n * 2), 2, true));
  if (i.nn !== undefined) g.setAttribute('normal', new THREE.BufferAttribute(new Int8Array(f.tampon, o + i.nn, i.n * 4), 4, true));
  g.setIndex(new THREE.BufferAttribute(i.g ? new Uint32Array(f.tampon, o + i.f, i.i) : new Uint16Array(f.tampon, o + i.f, i.i), 1)); g.computeBoundingSphere(); return g;
}

/* ---------- the paints ---------- */
const BRUIT = `float ha(vec2 p){ p = fract(p * vec2(.1031, .1130)); p += dot(p, p.yx + 33.33); return fract((p.x + p.y) * p.x); } float br(vec2 p){ vec2 i = floor(p), f = fract(p); f = f*f*(3.-2.*f); return mix(mix(ha(i), ha(i+vec2(1,0)), f.x), mix(ha(i+vec2(0,1)), ha(i+vec2(1,1)), f.x), f.y); }`;
const FOND = `uniform vec3 brume; uniform vec2 loin; varying vec3 vP; varying float vZ;`, FIN = `gl_FragColor = vec4(mix(c, brume, smoothstep(loin.x, loin.y, vZ) * .92), 1.);\n#include <tonemapping_fragment>\n#include <colorspace_fragment>`;
const commun = { brume: { value: new THREE.Color(BRUME) }, loin: { value: new THREE.Vector2(70, 330) }, temps: { value: 0 } };
function peinture(frag, plus = {}, o = {}) {
  return new THREE.ShaderMaterial(Object.assign({ uniforms: Object.assign({}, commun, plus), vertexShader: `attribute vec4 color; varying vec4 vC; varying vec2 vU; ${FOND}
void main(){ vC = color; vU = uv; vec4 w = modelMatrix * vec4(position, 1.); vP = w.xyz; vec4 q = viewMatrix * w; vZ = -q.z; gl_Position = projectionMatrix * q; }`, fragmentShader: `varying vec4 vC; varying vec2 vU; ${FOND} uniform float temps; ${BRUIT}\n${frag}` }, o));
}
const lumSol = `uniform sampler2D lum; uniform vec4 cadre; vec3 lumiere(vec2 p){ vec2 u = (p - cadre.xy) / (cadre.zw - cadre.xy); vec3 t = texture2D(lum, vec2(u.x, 1. - u.y)).rgb; t = t*t*ECH; vec2 e = min(u, 1. - u); return mix(vec3(1.13, 1.1, 1.0), t, smoothstep(0., .02, min(e.x, e.y))); }`;
// what the page itself lights: heroes aside, things that move or repeat; their colours are written as square roots
const vive = o => { const m = new THREE.MeshLambertMaterial(Object.assign({ vertexColors: true }, o)); m.onBeforeCompile = s => { s.fragmentShader = s.fragmentShader.replace('#include <color_fragment>', '#ifdef USE_INSTANCING_COLOR\n diffuseColor.rgb *= vColor.rgb;\n#else\n diffuseColor.rgb *= vColor.rgb * vColor.rgb;\n#endif'); s.vertexShader = s.vertexShader.replace('#include <color_vertex>', '#include <color_vertex>\n#ifdef USE_INSTANCING_COLOR\n vColor.rgb = color.rgb * color.rgb * instanceColor.rgb;\n#endif'); }; return m; };

export async function creerMonde(cv, o) {
  const rendu = nouveauRendu(cv, { alpha: false, antialias: true, powerPreference: 'high-performance' }); let net = min(devicePixelRatio || 1, 1.75); if (window.VITE) net = window.VITE === 1 ? .3 : 1;      // the robots do not look at the grain
  rendu.setPixelRatio(net);
  const scene = new THREE.Scene(), cam = new THREE.PerspectiveCamera(58, 1, .25, 900); scene.fog = new THREE.Fog(BRUME, 70, 330); scene.environment = studio(rendu); scene.environmentIntensity = .5;
  const soleil = new THREE.DirectionalLight('#ffebc8', 2.7), doux = new THREE.HemisphereLight('#cfe8ff', '#b9c088', 2.05); soleil.position.copy(SOLEIL); scene.add(soleil, doux);
  const image = (f, plan) => new THREE.TextureLoader().loadAsync(ICI('modeles/' + f)).then(t => { t.flipY = true; t.colorSpace = THREE.NoColorSpace; t.anisotropy = 4; if (plan) t.wrapS = t.wrapT = THREE.ClampToEdgeWrapping; return t; });
  const [f, tSol, tMurs, heros] = await Promise.all([charger('village.bin'), image('lumiere-sol.webp', true), image('lumiere-murs.webp'), entier(o.joueur, { calme: o.calme, maille: 1.5, ombres: false })]);
  const T = f.t, ech = T.echelle.toFixed(3), avecLum = { lum: { value: tSol }, cadre: { value: new THREE.Vector4(...T.cadre) } }, LS = lumSol.replace('ECH', ech), carte = CH.carte(f), mur = tMurs; mur.flipY = true;
  const ajoute = (g, m) => { const x = new THREE.Mesh(g, m); scene.add(x); return x; }, S = T.sortes;

  /* ---------- the ground, the walls, the small things ---------- */
  const herbe = `float l = exp(-vZ * .035), n = br(p * .11), g = br(p * 1.7) * .5 + br(p * 6.3) * .5; c *= .93 + .16 * n; c *= 1. + (g - .5) * .34 * l; c = mix(c, c * vec3(1.12, 1.06, .7), smoothstep(.55, .8, br(p * .31 + 7.)) * .35);`;
  ajoute(geometrie(f, 'sol'), peinture(`${LS} void main(){ vec2 p = vP.xz; vec3 c = vC.rgb * vC.rgb; ${herbe} c *= lumiere(p); ${FIN} }`, avecLum));
  ajoute(geometrie(f, 'loin'), peinture(`void main(){ vec2 p = vP.xz; vec3 c = vC.rgb * vC.rgb; c *= .95 + .1 * br(p * .12 + vP.y * .2); c *= vec3(1.13, 1.1, 1.0); ${FIN} }`));
  ajoute(geometrie(f, 'surf'), peinture(`${LS} float trait(float v, float e){ float w = fwidth(v) * .8 + .004; return 1. - smoothstep(e - w, e + w, abs(v)); }
void main(){ vec2 p = vP.xz; vec3 c = vC.rgb * vC.rgb; float k = vC.a * 255., l = exp(-vZ * .05), g = br(p * 9.) * .6 + br(p * 23.) * .4 - .5, n = br(p * .4) - .5;
 if (k > 195.) { c *= 1. + n * .1 + g * .22 * l; }
 else if (k > 155.) { vec2 q = p / 1.13; vec2 i = floor(q), d = abs(fract(q) - .5); c *= 1. + (ha(i) - .5) * .09 * l + g * .08 * l; c *= 1. - .22 * l * max(trait(d.x - .5, .018), trait(d.y - .5, .018)); }
 else if (k > 115.) { vec2 q = p * vec2(1.75, 2.1); q.x += .5 * mod(floor(q.y), 2.); vec2 i = floor(q), d = abs(fract(q) - .5); float r = length(max(d - .28, 0.)); c *= 1. + ((ha(i) - .5) * .22 + g * .08) * l; c = mix(c, c * vec3(.68, .66, .62), smoothstep(.12, .2, r) * .75 * l); }
 else if (k > 75.) { c *= 1. + n * .16 + g * .3 * l; c *= 1. - .28 * l * smoothstep(.72, .86, br(p * 5.)); }
 else if (k > 35.) { c *= .9 + .22 * sin(p.y * 7.) * l + g * .3 * l; }
 c *= lumiere(p); ${FIN} }`, avecLum, { polygonOffset: true, polygonOffsetFactor: -1 }));
  ajoute(geometrie(f, 'murs'), peinture(`uniform sampler2D lum; void main(){ vec3 c = vC.rgb * vC.rgb, t = texture2D(lum, vU).rgb; float l = exp(-vZ * .06); c *= 1. + (br(vec2(vP.x + vP.z, vP.y) * 5.) - .5) * .1 * l + (br(vec2(vP.x + vP.z, vP.y) * .7) - .5) * .07; c *= t * t * ${ech}; ${FIN} }`, { lum: { value: mur } }));
  const mPetits = peinture(`void main(){ vec3 c = vC.rgb * vC.rgb * ${ech}; ${FIN} }`), petits = []; for (let i = 0; i < 7; i++) petits.push(ajoute(geometrie(f, 'petits' + i), mPetits)); ajoute(geometrie(f, 'bas'), mPetits);

  /* ---------- the river, the sea, the sky ---------- */
  const riv = CH.courbe(P.riviere.pts), pr = [], uv = [], ix = []; let long = 0;
  riv.forEach((q, i) => { const a = riv[max(0, i - 1)], b = riv[min(riv.length - 1, i + 1)], d = hypot(b[0] - a[0], b[1] - a[1]); if (i) long += hypot(q[0] - riv[i - 1][0], q[1] - riv[i - 1][1]); const y = q[1] < 55 ? -.55 : max(-1.35, -.55 - (q[1] - 55) * .045); for (const s of [-1, 1]) { const w = P.riviere.l / 2 + .5; pr.push(q[0] - (b[1] - a[1]) / d * w * s, y, q[1] + (b[0] - a[0]) / d * w * s); uv.push(s * w, long); } if (i) { const k = i * 2; ix.push(k - 2, k, k - 1, k - 1, k, k + 1); } });
  const gR = new THREE.BufferGeometry(); gR.setAttribute('position', new THREE.Float32BufferAttribute(pr, 3)); gR.setAttribute('uv', new THREE.Float32BufferAttribute(uv, 2)); gR.setAttribute('color', new THREE.Float32BufferAttribute(new Array(pr.length / 3 * 4).fill(1), 4)); gR.setIndex(ix);
  const roueLieu = T.mobiles.m_roue || T.mobiles.roue;
  ajoute(gR, peinture(`${LS} uniform vec3 roue; void main(){ vec2 p = vP.xz; float t = temps * 1.5, b = abs(vU.x) / 4.4; float n = br(vec2(vU.x * 1.3, (vU.y - t * 1.15) * .42)) * .6 + br(vec2(vU.x * 3.1 + 5., (vU.y - t * 1.5) * .95)) * .4;
 vec3 c = mix(vec3(.035, .30, .50), vec3(.10, .52, .66), smoothstep(.25, .95, b)); c = mix(c, vec3(.42, .78, .86), smoothstep(.6, .72, n) * .55); c = mix(c, vec3(.93, .98, 1.), smoothstep(.745, .79, n) * .75);
 float e = smoothstep(.9, 1.0, b + (n - .5) * .16); c = mix(c, vec3(.85, .95, .97), e * .6); vec2 d = p - roue.xz; float m = smoothstep(2.8, .3, length(d * vec2(1.5, .62) - vec2(0., 1.0))) * roue.y; c = mix(c, vec3(1.), m * smoothstep(.35, .62, br(p * 3.1 - vec2(0., t * 1.6))));
 c *= lumiere(p); ${FIN} }`, Object.assign({ roue: { value: V(roueLieu[0], 1, roueLieu[2]) } }, avecLum), { side: THREE.DoubleSide }));
  const mer = ajoute(new THREE.CircleGeometry(620, 48).rotateX(-PI / 2), peinture(`void main(){ vec2 p = vP.xz; float n = br(p * .16 + temps * .12) * .6 + br(p * .5 - temps * .2) * .4; vec3 c = mix(vec3(.07, .42, .66), vec3(.16, .60, .74), n); c = mix(c, vec3(.9, .97, 1.), smoothstep(.74, .8, n) * .5 * exp(-vZ * .006)); c *= 1.1; ${FIN} }`)); mer.geometry.setAttribute('color', new THREE.Float32BufferAttribute(new Array(mer.geometry.attributes.position.count * 4).fill(1), 4)); mer.position.y = -1.5;
  const dome = ajoute(new THREE.SphereGeometry(700, 24, 12), new THREE.ShaderMaterial({ side: THREE.BackSide, depthWrite: false, uniforms: { a: { value: new THREE.Color(CIEL) }, b: { value: new THREE.Color(BRUME) }, s: { value: SOLEIL } }, vertexShader: 'varying vec3 d; void main(){ d = normalize(position); gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.); }', fragmentShader: 'uniform vec3 a, b, s; varying vec3 d; void main(){ vec3 n = normalize(d); vec3 c = mix(b, a, smoothstep(-.02, .42, n.y)); c = mix(c, a * .82, smoothstep(.4, 1., n.y)); c += vec3(1., .85, .55) * (pow(max(dot(n, s), 0.), 14.) * .25); gl_FragColor = vec4(c, 1.);\n#include <tonemapping_fragment>\n#include <colorspace_fragment>\n}' })); dome.renderOrder = -5; dome.frustumCulled = false;

  /* ---------- what repeats ---------- */
  const mVive = vive(), mBle = vive({ emissive: '#5a3c0c' }), mFeuille = vive({ emissive: '#16300a' }), M4 = new THREE.Matrix4(), Q = new THREE.Quaternion(), HAUT = V(0, 1, 0), coul = new THREE.Color(), G = {}, geo = n => G[n] || (G[n] = geometrie(f, 'm_' + n)); let h0 = 5; const alea = () => (h0 = h0 * 16807 % 2147483647) / 2147483647;
  mFeuille.onBeforeCompile = (avant => s => { avant(s); s.uniforms.temps = commun.temps; s.vertexShader = s.vertexShader.replace('#include <common>', '#include <common>\nuniform float temps;').replace('#include <begin_vertex>', '#include <begin_vertex>\n#ifdef USE_INSTANCING\n vec3 ou = instanceMatrix[3].xyz; float w = sin(temps * 1.3 + ou.x * .35 + ou.z * .2) + .5 * sin(temps * 2.7 + ou.x * .9); transformed.x += w * .018 * position.y * position.y / (1. + position.y * .35);\n#endif'); })(mVive.onBeforeCompile); mFeuille.customProgramCacheKey = () => 'feuille'; const mChamp = mFeuille.clone(); mChamp.emissive.set('#5a3c0c'); mChamp.onBeforeCompile = mFeuille.onBeforeCompile; mChamp.customProgramCacheKey = mFeuille.customProgramCacheKey;
  const TONS = { fleur: ['#ff6f7f', '#ffd64f', '#ffffff', '#b58ae0', '#ff9c4a'] }, troncs = [], repetes = {};
  Object.keys(T.plantes).forEach(k => {
    const l = T.plantes[k], n = l.length / 4; if (!n) return; const m = new THREE.InstancedMesh(geo(k), k === 'ble' ? mChamp : mFeuille, n);
    for (let i = 0; i < n; i++) { const [x, z, a, e] = l.slice(i * 4, i * 4 + 4); M4.compose(V(x, max(0, k.includes('loin') ? solLoin(x, z) : 0), z), Q.setFromAxisAngle(HAUT, a), V(e, e, e)); m.setMatrixAt(i, M4); if (TONS[k]) coul.set(TONS[k][i % 5]); else if (k === 'ble') coul.setRGB(1, 1, 1).multiplyScalar(.94 + alea() * .14); else coul.setHSL(.24 + alea() * .1, .35, .9 + alea() * .06).lerp(new THREE.Color(1, 1, 1), .55); m.setColorAt(i, coul); if (/^(arbre|fruitier|sapin|peuplier)$/.test(k)) troncs.push([x, z, k === 'peuplier' ? .9 * e : k === 'sapin' ? 1.2 * e : 1.75 * e, (k === 'arbre' ? 1.75 : 1.1) * e]); }
    m.frustumCulled = false; scene.add(m); repetes[k] = m; m.tout = { n, x: l.filter((v, i) => i % 4 === 0), z: l.filter((v, i) => i % 4 === 1), m: m.instanceMatrix.array.slice(), c: m.instanceColor.array.slice(), loin: { touffe: 34, fleur: 42, buisson: 80, ble: 95 }[k] || 1e9 };
  });
  // the height of the far hills, read under each far tree
  function solLoin(x, z) { if (!solLoin.g) { const g = geometrie(f, 'loin'), p = g.attributes.position.array, i = g.index.array, c = {}; for (let k = 0; k < i.length; k += 3) { const a = i[k] * 3, b = i[k + 1] * 3, d = i[k + 2] * 3, X = [p[a], p[b], p[d]], Z = [p[a + 2], p[b + 2], p[d + 2]]; for (let u = Math.floor(min(...X) / 10); u <= Math.floor(max(...X) / 10); u++) for (let v = Math.floor(min(...Z) / 10); v <= Math.floor(max(...Z) / 10); v++) (c[u + ',' + v] = c[u + ',' + v] || []).push([a, b, d]); } solLoin.g = { p, c }; }
    const { p, c } = solLoin.g; for (const [a, b, d] of c[Math.floor(x / 10) + ',' + Math.floor(z / 10)] || []) { const D = (p[b + 2] - p[d + 2]) * (p[a] - p[d]) + (p[d] - p[b]) * (p[a + 2] - p[d + 2]), u = ((p[b + 2] - p[d + 2]) * (x - p[d]) + (p[d] - p[b]) * (z - p[d + 2])) / D, v = ((p[d + 2] - p[a + 2]) * (x - p[d]) + (p[a] - p[d]) * (z - p[d + 2])) / D; if (u >= -.01 && v >= -.01 && u + v <= 1.01) return u * p[a + 1] + v * p[b + 1] + (1 - u - v) * p[d + 1]; } return 0; }

  // which plants does the camera see? Looked at again when it turns or moves: the others are not drawn at all
  let tri = [1e9, 0, 0, ''];
  function trier(force) {
    const e = cam.matrixWorld.elements, dx = -e[8], dz = -e[10], a = atan2(dx, dz), x = cam.position.x, z = cam.position.z, h = mode === 'haut'; if (!force && mode === tri[3] && hypot(x - tri[0], z - tri[1]) < 1.5 && abs(angle(a - tri[2])) < .1) return; tri = [x, z, a, mode];
    const L = hypot(dx, dz) || 1, vx = dx / L, vz = dz / L, demi = atan2(tan(cam.fov * PI / 360) * cam.aspect, 1) + .3, plonge = L < .75 || h, c = cos(min(PI, demi));
    for (const k in repetes) { const m = repetes[k], q = m.tout, M = m.instanceMatrix.array, C = m.instanceColor.array; let n = 0; if (h && (k === 'touffe' || k === 'fleur')) { m.count = 0; continue; }
      for (let i = 0; i < q.n; i++) { const u = q.x[i] - x, v = q.z[i] - z, d = hypot(u, v); if (!plonge && (d > q.loin || d > 9 && (u * vx + v * vz) < d * c)) continue; M.set(q.m.subarray(i * 16, i * 16 + 16), n * 16); C.set(q.c.subarray(i * 3, i * 3 + 3), n * 3); n++; }
      m.count = n; m.instanceMatrix.needsUpdate = m.instanceColor.needsUpdate = true; }
  }

  /* ---------- what moves ---------- */
  const pose = (n, x, z, a = 0, y = 0, e = 1) => { const m = new THREE.Mesh(geo(n), mVive); m.position.set(x, y, z); m.rotation.y = a; m.scale.setScalar(e); scene.add(m); return m; }, mob = {}, R = T.reperes;
  Object.keys(T.mobiles).forEach(n => { const [x, y, z, a] = T.mobiles[n]; mob[n] = pose(n, x, z, a, y); });
  const roue = mob.roue; if (roue) roue.rotation.order = 'YXZ';
  const bras = ['bras0', 'bras1'].map(n => { const [x, y, z, a] = R[n], m = pose('bras', x, z, a, y); m.rotation.order = 'YXZ'; m.rotation.z = 1.25; return m; });
  const nuages = []; for (let i = 0; i < 9; i++) { const a = i / 9 * 2 * PI + .4, r = 190 + 70 * alea(); const m = pose('nuage', cos(a) * r, sin(a) * r - 40, alea() * 3, 74 + 26 * alea(), 1.1 + alea() * .8); m.material = m.material === mVive ? (nuages.m = nuages.m || new THREE.MeshLambertMaterial({ color: '#ffffff', emissive: '#b9d3e6', emissiveIntensity: .55, fog: false })) : m.material; nuages.push(m); }
  const ligneVoie = CH.courbe(P.rail.pts), cumul = l => { const c = [0]; for (let i = 1; i < l.length; i++) c.push(c[i - 1] + hypot(l[i][0] - l[i - 1][0], l[i][1] - l[i - 1][1])); return c; }, voie = { l: ligneVoie, c: cumul(ligneVoie) }, rue = CH.courbe(P.routes.grande.pts), route = { l: rue, c: cumul(rue) };
  function sur(q, s, cote = 0) { const { l, c } = q; s = max(0, min(c[c.length - 1] - .01, s)); let a = 0, b = c.length - 1; while (b - a > 1) { const m = (a + b) >> 1; if (c[m] <= s) a = m; else b = m; } const k = (s - c[a]) / (c[b] - c[a]), dx = (l[b][0] - l[a][0]) / (c[b] - c[a]), dz = (l[b][1] - l[a][1]) / (c[b] - c[a]); return [l[a][0] + (l[b][0] - l[a][0]) * k - dz * cote, l[a][1] + (l[b][1] - l[a][1]) * k + dx * cote, atan2(dx, dz)]; }
  const abscisse = (q, x) => { let m = 0; q.l.forEach((p, i) => { if (abs(p[0] - x) < abs(q.l[m][0] - x)) m = i; }); return q.c[m]; };
  const train = ['locomotive', 'wagon', 'wagon'].map(n => pose(n, 0, 0)), GARE = abscisse(voie, -4), BOUT = voie.c[voie.c.length - 1]; let tr = GARE - 46, vt = 8, arret = 0;
  const auto = pose('voiture', 0, 0); let sa = abscisse(route, 60), va = 0; const FEUX = [abscisse(route, -15.6), abscisse(route, -1)];
  const poules = [[79, -11], [81, -9.6], [77.6, -9.8], [84.6, -10.6]].map(([x, z], i) => Object.assign(pose(i % 2 ? 'poule_rousse' : 'poule', x, z, i * 2, 0, 1.15), { u: { x, z, but: [x, z], t: i } })), vaches = [[94, -28, .6], [100, -25.4, -1.2], [97.6, -31, 2.4]].map(([x, z, a]) => pose('vache', x, z, a)), moutons = [[93.4, -23, 1], [101.6, -30, -2], [96.2, -22.4, 3], [103.6, -22.6, .4]].map(([x, z, a]) => pose('mouton', x, z, a, 0, 1.1));
  const canards = [0, 1, 2].map(i => Object.assign(pose('canard', 0, 0, 0, -.5, 1.4 - i * .28), { u: i })), chat = pose('chat', 25.6, -26.6, -.6, 0, 1.25), chien = pose('chien', 80.6, -14.6, -.5, 0, 1.2); const rq = { l: riv, c: cumul(riv) }, R0 = abscisse(rq, 38.6);
  const lampes = {}; ['feu_o', 'feu_e', 'feu_n', 'feu_s'].forEach(n => { const [x, y, z, a] = R[n]; lampes[n] = [0, 1, 2].map(i => { const m = new THREE.Mesh(lampes.g = lampes.g || new THREE.CircleGeometry(.115, 14), new THREE.MeshBasicMaterial()); m.position.set(x, y + i * .3 - .03, z).addScaledVector(V(sin(a), 0, cos(a)), .03); m.rotation.y = a; scene.add(m); return m; }); });
  const TEINTES = ['#38d46a', '#ffc233', '#ff4b3a']; let feu = 0, phase = ''; function feux(t, pieton) { const u = t % 22, a = pieton ? 'r' : u < 11 ? 'v' : u < 13 ? 'o' : 'r'; if (a === phase) return; phase = a; const b = a === 'r' && !pieton ? 'v' : 'r', met = (n, e) => lampes[n].forEach((m, i) => m.material.color.set(TEINTES[i]).multiplyScalar(('vor'[i] === e) ? 1 : .16)); met('feu_o', a); met('feu_e', a); met('feu_n', b); met('feu_s', b); }
  // smoke, and the water of the fountain: small soft balls
  const mBulle = new THREE.MeshLambertMaterial({ color: '#ffffff', emissive: '#ffffff', emissiveIntensity: .35, transparent: true, opacity: .75, depthWrite: false }), gB = new THREE.IcosahedronGeometry(1, 1), fumee = new THREE.InstancedMesh(gB, mBulle, 8), jet = new THREE.InstancedMesh(gB, new THREE.MeshLambertMaterial({ color: '#bfe9f7', emissive: '#7cc4e0', emissiveIntensity: .4 }), 26); fumee.frustumCulled = jet.frustumCulled = false; scene.add(fumee, jet);
  // the hands of the clocks show the real time
  const horloges = Object.keys(R).filter(n => /^h_/.test(n)).map(n => R[n]), mNoir = new THREE.MeshBasicMaterial({ color: '#2b2c36' }), aiguilles = new THREE.InstancedMesh(new THREE.BoxGeometry(1, 1, .02).translate(0, .5, 0), mNoir, horloges.length * 2); scene.add(aiguilles); let minute = -1;
  function heure() { const d = new Date(), m = d.getMinutes(); if (m === minute) return; minute = m; horloges.forEach(([x, y, z, a, r], i) => { [[(d.getHours() % 12 + m / 60) / 12, .46, .1], [m / 60, .7, .065]].forEach(([k, L, e], j) => { const q = new THREE.Quaternion().setFromEuler(new THREE.Euler(0, a, -k * 2 * PI, 'YXZ')); M4.compose(V(x + sin(a) * (.15 + j * .02), y, z + cos(a) * (.15 + j * .02)), q, V(r * e, r * L, 1)); aiguilles.setMatrixAt(i * 2 + j, M4); }); }); aiguilles.instanceMatrix.needsUpdate = true; aiguilles.computeBoundingSphere(); }

  /* ---------- the hero ---------- */
  const D = P.depart, pos = V(D[0], 0, D[1]); let cap = D[2] * PI / 180, chemin = null, fin = null, allure = 0, marche = false, porte = null; heros.objet.scale.setScalar(T_HEROS); scene.add(heros.objet); const ombre = tache(.5); ombre.renderOrder = 1; scene.add(ombre);
  const rond = new THREE.Mesh(new THREE.RingGeometry(.34, .5, 32).rotateX(-PI / 2), new THREE.MeshBasicMaterial({ color: '#fffdf2', transparent: true, depthWrite: false })); rond.position.y = .14; rond.visible = false; scene.add(rond);
  const fleche = new THREE.InstancedMesh(new THREE.CircleGeometry(.19, 16).rotateX(-PI / 2), new THREE.MeshBasicMaterial({ color: '#ffd23f', transparent: true, opacity: .95, depthWrite: false }), 60); fleche.count = 0; fleche.frustumCulled = false; fleche.renderOrder = 2; scene.add(fleche);      // small golden stones: the way to go, when the child asks for help
  const chariot = pose('charrette', 0, 0); chariot.visible = false; const charge = {}; ['gerbe', 'farine', 'panier'].forEach(n => { const m = new THREE.Mesh(geo(n), mVive); m.position.y = .5; m.visible = false; if (n === 'gerbe') { m.rotation.x = -1.45; m.position.set(0, .62, .42); } chariot.add(m); charge[n] = m; });
  function porter(n) { porte = n || null; chariot.visible = !!n; Object.keys(charge).forEach(k => { charge[k].visible = k === n; }); }
  function aller(x, z, apres, vite) { const r = carte.route(pos.x, pos.z, x, z); if (!r || r.length < 2) { if (r && apres) apres(); return !!r; } chemin = r.slice(1); fin = apres || null; allure = VITESSE; let L = 0; r.reduce((a, b) => { L += hypot(b[0] - a[0], b[1] - a[1]); return b; }); if (window.VITE) allure = 70; else if (vite || L > 34) allure = min(9, max(VITESSE, L / 9)); const q = r[r.length - 1]; rond.position.x = q[0]; rond.position.z = q[1]; rond.visible = true; return true; }
  const lieu = id => P.batiments.find(b => b.id === id) || P.lieux.find(l => l.id === id), seuil = id => { const l = lieu(id); return l.porte ? CH.porte(l) : l.p; };
  function allerA(id, apres) { const l = lieu(id), q = seuil(id); return aller(q[0], q[1], () => { if (l.porte) { cap = PI + l.a * PI / 180; face = 1.8; } else if (l.regard !== undefined) cap = l.regard; if (apres) apres(); }); }
  function guider(id) { if (!id) { fleche.count = 0; return; } const q = seuil(id), r = carte.route(pos.x, pos.z, q[0], q[1]); if (!r) return; let s = 1.2, n = 0; for (let i = 1; i < r.length && n < 60; i++) { const a = r[i - 1], b = r[i], L = hypot(b[0] - a[0], b[1] - a[1]); while (s < L && n < 60) { M4.makeTranslation(a[0] + (b[0] - a[0]) * s / L, .15, a[1] + (b[1] - a[1]) * s / L); fleche.setMatrixAt(n++, M4); s += 1.7; } s -= L; } fleche.count = n; fleche.instanceMatrix.needsUpdate = true; }

  /* ---------- the camera ---------- */
  let W = 1, H = 1, mode = 'rue', plan = null, lacet = cap, monte = .27, recul = 5.2, tenu = 0, libre = null, saute = true; const oeil = V(0, 40, 60), regard = V(0, 0, 0), eO = V(0, 0, 0), eR = V(0, 0, 0); let champ = 58;
  let vueP = 1, engin = null, garee = null, pn = false, ecartA = 1.4; const man = { x: 0, y: 0 }, OEIL = 1.08, borne1 = x => max(-1, min(1, x));      // vueP, as in the open city: 1 from behind, 2 through the hero's eyes, 0 free (the finger turns around the hero) ; man: the stick
  function dimensions() { W = cv.clientWidth || innerWidth; H = cv.clientHeight || innerHeight; rendu.setSize(W, H, false); cam.aspect = W / H; }
  const boites = P.batiments.map(b => { const a = b.a * PI / 180; return { id: b.id, x: b.c[0], z: b.c[1], c: cos(a), s: sin(a), l: b.l / 2 + .55, p: b.p / 2 + .6, h: b.genre === 'chantier' ? 3.6 : b.h + 2.4, plein: b.genre !== 'chantier' }; });
  function dansMur(x, y, z, m) { for (const b of boites) { if (!b.plein || y > b.h + m) continue; const dx = x - b.x, dz = z - b.z; if (abs(dx * b.c - dz * b.s) < b.l + m && abs(dx * b.s + dz * b.c) < b.p + m) return true; } for (const t of troncs) { if (y > t[3] - .3 && y < t[3] + 4 && hypot(x - t[0], z - t[1]) < t[2] + m * .5) return true; } return false; }
  let reculVrai = recul, cote = 0;      // cote: the camera steps aside when a lamp post would hide the hero
  function viserRue(dt) {      // behind the hero, a little above; closer if a wall stands there
    const yeux = vueP === 2, E = engin; heros.objet.visible = ombre.visible = !yeux && !E;
    if (E) { const d = angle(lacet - E.a); if (tenu <= 0 && vueP) lacet += angle(E.a - lacet) * min(1, dt * (yeux ? 5 : 3.2)); else if (yeux) lacet = E.a + max(-1.3, min(1.3, d)); }      // in a car the look comes back to the road
    if (E && yeux) { const e = E.oeil, ca = cos(E.a), sa = sin(E.a), p = max(-.4, min(.3, .27 - monte)) + .04; eO.set(E.x + ca * e.x + sa * e.z, e.y, E.z - sa * e.x + ca * e.z); eR.set(eO.x + sin(lacet) * 6, e.y + sin(p) * 6, eO.z + cos(lacet) * 6); return W < H ? 82 : 70; }      // at the wheel (jeu-ville/volant.js gives the place of the eyes)
    if (yeux) { const p = max(-.55, min(.45, .27 - monte)), cp = cos(p); eO.set(pos.x + sin(lacet) * .16, OEIL, pos.z + cos(lacet) * .16); eR.set(eO.x + sin(lacet) * cp * 4, OEIL + sin(p) * 4, eO.z + cos(lacet) * cp * 4); return W < H ? 76 : 66; }      // through the eyes: the hero is not drawn, the cart it pushes is
    const mo = monte + (W < H ? .04 : 0), c = cos(mo), s = sin(mo), d = recul * (W < H ? 1.12 : 1) * (E ? 1.5 : 1), hx = pos.x, hy = E ? 1.7 : 1.12, hz = pos.z; let r = d; for (let k = .8; k <= d; k += .3) if (dansMur(hx - sin(lacet) * c * k, hy + s * k, hz - cos(lacet) * c * k, .35)) { r = max(1.1, k - .3); break; }
    let veut = 0; const libreA = q => !dansMur(hx - sin(lacet) * c * d + cos(lacet) * q, hy + s * d, hz - cos(lacet) * c * d - sin(lacet) * q, .3); for (const [x, z] of T.poteaux || []) { const dx = x - hx, dz = z - hz, a = -(dx * sin(lacet) + dz * cos(lacet)), l = dx * cos(lacet) - dz * sin(lacet); if (a < .5 || a > d + .6 || abs(l) > .6) continue; const n = l > 0 ? -1 : 1, q = [n * min(1.9, (.6 - abs(l)) * d / a), -n * min(1.9, (.6 + abs(l)) * d / a)].find(libreA); if (q && abs(q) > abs(veut)) veut = q; } cote += (veut - cote) * (saute ? 1 : min(1, dt * 3));
    reculVrai = r < reculVrai ? reculVrai + (r - reculVrai) * min(1, dt * 14) : reculVrai + (r - reculVrai) * min(1, dt * 1.8); r = reculVrai; eO.set(hx - sin(lacet) * c * r + cos(lacet) * cote, max(.6, hy + s * r + (d - r) * .18), hz - cos(lacet) * c * r - sin(lacet) * cote); const av = W < H ? 1.2 : 2.2; eR.set(hx + sin(lacet) * av, W < H ? 1.05 : 1.25, hz + cos(lacet) * av); return W < H ? 68 : 56;
  }
  function viserHaut() {      // the whole village, leaning a little; upright screens see it with east at the top
    const debout = W / H < .95, a = debout ? PI / 2 : 0, cx = 14, cz = -3, f = 38, t = tan(f * PI / 360), i = debout ? 1.13 : 1.02, U = debout ? 45 : 71, L = debout ? 71 : 37, z = libre || { x: 0, y: 0, w: W, h: H }; const d = max(U / (t * W / H * z.w / W), L * sin(i) / (t * z.h / H)) + L * cos(i) * .55;
    eR.set(cx, 0, cz); eO.set(cx - sin(a) * cos(i) * d, sin(i) * d, cz + cos(a) * cos(i) * d); return f;
  }
  function camera(dt) {
    let f; if (mode === 'plan') { eO.copy(plan.oeil); eR.copy(plan.vise); f = plan.f || 45; if (W < H) f = min(78, f * (plan.debout || 1.35)); } else f = mode === 'haut' ? viserHaut() : viserRue(dt);
    const k = saute || o.calme || window.VITE && mode === 'rue' ? 1 : 1 - exp(-dt * (mode === 'rue' ? vueP === 2 ? 28 : passe > 0 ? 3 : 9 : 3.2)); saute = false; if (passe > 0) passe -= dt; oeil.lerp(eO, k); regard.lerp(eR, k); champ += (f - champ) * k; if (mode === 'rue' && oeil.y < 12 && dansMur(oeil.x, oeil.y, oeil.z, 0)) { oeil.copy(eO); }
    cam.position.copy(oeil); cam.fov = champ; cam.lookAt(regard); cam.near = mode === 'haut' ? 4 : mode === 'rue' && vueP === 2 ? .1 : .22; if (mode !== 'rue' && libre) cam.setViewOffset(W, H, W / 2 - (libre.x + libre.w / 2), H / 2 - (libre.y + libre.h / 2), W, H); else cam.clearViewOffset(); cam.updateProjectionMatrix(); dome.position.set(oeil.x, 0, oeil.z);
    const h = mode === 'haut'; commun.loin.value.set(h ? 260 : 70, h ? 640 : 330); scene.fog.near = h ? 260 : 70; scene.fog.far = h ? 640 : 330;
  }
  let passe = 0; function vue(v) { const n = typeof v === 'string' ? v : 'plan'; if (n === 'plan') plan = v; if (n !== mode || n === 'plan') passe = 1.6; if (n === 'rue' && mode !== 'rue') { lacet = cap; monte = .27; } mode = n; if (engin) { heros.objet.visible = ombre.visible = false; return; } chariot.visible = !!porte && n !== 'plan' || !!porte && plan && plan.heros; heros.objet.visible = n !== 'plan' || !!plan.heros; ombre.visible = heros.objet.visible; }

  /* ---------- fingers and arrows ---------- */
  const rayon = new THREE.Raycaster(), souris = new THREE.Vector2(), doigts = new Map(); let bouge = 0, ecart = 0, t0 = 0;
  // which building does the finger touch? else which place on the ground?
  function touche(x, y) {
    const r = cv.getBoundingClientRect(); souris.set((x - r.left) / W * 2 - 1, 1 - (y - r.top) / H * 2); rayon.setFromCamera(souris, cam); const O = rayon.ray.origin, d = rayon.ray.direction; let m = d.y < 0 ? -O.y / d.y : 1e9, id = null; const sol = m;
    for (const b of boites) { const ox = O.x - b.x, oz = O.z - b.z, u = ox * b.c - oz * b.s, v = ox * b.s + oz * b.c, du = d.x * b.c - d.z * b.s, dv = d.x * b.s + d.z * b.c; let a = 0, z = 1e9; for (const [q, w, e0, e1] of [[u, du, -b.l, b.l], [v, dv, -b.p, b.p], [O.y, d.y, 0, b.h]]) { if (abs(w) < 1e-6) { if (q < e0 || q > e1) a = 1e9; continue; } const t1 = (e0 - q) / w, t2 = (e1 - q) / w; a = max(a, min(t1, t2)); z = min(z, max(t1, t2)); } if (a <= z && a < m && a >= 0) { m = a; id = b.id; } }
    if (o.gens && mode === 'rue') { const i = o.gens(rayon.ray); if (i !== null) return { gens: i }; }
    if (id) return { id }; if (sol > (mode === 'haut' ? 900 : 90)) return null; return { x: O.x + d.x * sol, z: O.z + d.z * sol };
  }
  cv.addEventListener('pointerdown', e => { try { cv.setPointerCapture(e.pointerId); } catch (x) { /* a robot's finger */ } doigts.set(e.pointerId, [e.clientX, e.clientY]); t0 = performance.now(); if (doigts.size === 1) bouge = 0; else { bouge = 99; const [a, b] = [...doigts.values()]; ecart = hypot(a[0] - b[0], a[1] - b[1]); } if (o.doigt) o.doigt('bas', e.clientX, e.clientY); });
  cv.addEventListener('pointermove', e => { const d = doigts.get(e.pointerId); if (!d) return; const dx = e.clientX - d[0], dy = e.clientY - d[1]; doigts.set(e.pointerId, [e.clientX, e.clientY]); if (o.doigt && o.doigt('glisse', e.clientX, e.clientY)) return;
    if (doigts.size === 2) { const [a, b] = [...doigts.values()], n = hypot(a[0] - b[0], a[1] - b[1]); if (ecart && mode === 'rue') recul = max(2.6, min(8, recul * ecart / n)); ecart = n; return; } bouge += abs(dx) + abs(dy); if (bouge < 10 || mode !== 'rue' || autre) return; tenu = 2.5; lacet -= dx * .0052; monte = max(.06, min(.85, monte + dy * .0035)); });
  const leve = e => { if (!doigts.delete(e.pointerId)) return; if (o.doigt && o.doigt('leve', e.clientX, e.clientY)) return; if (e.type !== 'pointerup' || bouge >= 10 || doigts.size || mode === 'plan' || autre) return; const q = touche(e.clientX, e.clientY); if (q) o.touche(q); }; cv.addEventListener('pointerup', leve); cv.addEventListener('pointercancel', leve);
  let face = 0, touches = {}; const FLECHES = { ArrowUp: 'h', KeyW: 'h', ArrowDown: 'b', KeyS: 'b', ArrowLeft: 'g', KeyA: 'g', ArrowRight: 'd', KeyD: 'd' };
  addEventListener('keydown', e => { const k = FLECHES[e.code]; if (!k || mode !== 'rue' || autre || o.occupe && o.occupe() || /INPUT|SELECT|TEXTAREA/.test(document.activeElement.tagName)) return; touches[k] = 1; e.preventDefault(); }); addEventListener('keyup', e => { delete touches[FLECHES[e.code]]; }); addEventListener('blur', () => { touches = {}; });

  /* ---------- one step ---------- */
  function avancer(dt) {
    if (engin) { const pris = mode !== 'rue' || autre || o.occupe && o.occupe(); engin.pas(dt, pris ? 0 : borne1((touches.d ? 1 : 0) - (touches.g ? 1 : 0) + man.x), pris ? 0 : borne1((touches.h ? 1 : 0) - (touches.b ? 1 : 0) - man.y)); pos.x = engin.x; pos.z = engin.z; cap = engin.a; chemin = null; heros.objet.position.set(pos.x, 0, pos.z); return; }      // at the wheel: the car moves (tournee.js), the hero sits in it
    let v = 0, dx = 0, dz = 0, pas = 0; const pris = mode !== 'rue' || autre || o.occupe && o.occupe(), ax = pris ? 0 : borne1((touches.d ? 1 : 0) - (touches.g ? 1 : 0) + man.x), az = pris ? 0 : borne1((touches.h ? 1 : 0) - (touches.b ? 1 : 0) - man.y), n = hypot(ax, az) < .12 ? 0 : min(1, hypot(ax, az)), tour = n ? -ax : 0;
    // the stick and the arrows, as in the open city. From behind or through the eyes: up walks, left and right turn, down steps back. Free view: the hero goes where the stick points on the screen.
    if (n) { chemin = null; fin = null; rond.visible = false;
      if (!vueP) { const a = lacet - atan2(ax, az); dx = sin(a); dz = cos(a); pas = 1; v = VITESSE * 1.15 * max(.35, n); }
      else { lacet += tour * (.35 + .65 * abs(tour)) * dt * 2.1; pas = abs(az) < .25 ? 0 : az; if (pas) { const k = pas > 0 ? 1 : -1; dx = sin(lacet) * k; dz = cos(lacet) * k; v = pas > 0 ? VITESSE * 1.15 * max(.35, abs(pas)) : 1.8; } else cap += angle(lacet - cap) * min(1, dt * 10); } }
    else if (chemin) { const q = chemin[0]; dx = q[0] - pos.x; dz = q[1] - pos.z; const d = hypot(dx, dz); if (d < .1) { chemin.shift(); if (!chemin.length) { chemin = null; rond.visible = false; const a = fin; fin = null; if (a) a(); } return avancerFin(0, dt); } dx /= d; dz /= d; v = min(allure, chemin.length > 1 ? 99 : max(1.2, d * 4)); v = min(v, d / dt); }
    if (v) {
      const x = pos.x + dx * v * dt, z = pos.z + dz * v * dt, libreV = (x, z) => { if (!garee || chemin) return true; const ux = x - garee[0], uz = z - garee[1], c = cos(garee[2] || 0), s = sin(garee[2] || 0); return abs(ux * c - uz * s) > 1.25 || abs(ux * s + uz * c) > 2.5 || hypot(pos.x - garee[0], pos.z - garee[1]) < hypot(ux, uz); }, ok = (x, z) => carte.sorte(x, z) && libreV(x, z) && (!dansMur(x, 1, z, -.22) || dansMur(pos.x, 1, pos.z, -.22));      // with the stick one never steps into a wall, a tree or the parked van: through the eyes, the camera would be inside
      if (chemin || ok(x, z)) { pos.x = x; pos.z = z; } else if (ok(x, pos.z)) pos.x = x; else if (ok(pos.x, z)) pos.z = z; else v = 0;
      const c = atan2(dx, dz); cap += angle(c - cap) * min(1, dt * 10); if (mode === 'rue' && vueP && !tour && tenu <= 0 && pas >= 0) lacet += angle(cap - lacet) * min(1, dt * (vueP === 2 ? 6 : 1.5));
    } else if (face > 0) { face -= dt; if (tenu <= 0) lacet += angle(cap - lacet) * min(1, dt * (window.VITE ? 60 : 3)); } if (v) face = 0; else if (vueP === 2 && mode === 'rue' && !chemin && face <= 0) cap = lacet;      // through the eyes, the body follows the look
    avancerFin(v, dt);
  }
  function avancerFin(v, dt) { if (v > .2) { heros.allure(v / T_HEROS); if (!marche) { heros.jouer('marche'); marche = true; } } else if (marche) { marche = false; heros.jouer('attend'); } heros.objet.position.set(pos.x, 0, pos.z); heros.objet.rotation.y = cap; ombre.position.set(pos.x, .07, pos.z);
    if (porte) { chariot.position.set(pos.x + sin(cap) * 1.28, 0, pos.z + cos(cap) * 1.28); chariot.rotation.y = cap; } heros.temps(dt); }
  let t = 0, avant = 0, lents = 0, tourne = false, images = 0, eau = 1, tourRoue = 0;
  function vivre(dt) {
    commun.temps.value = t; if (o.calme) dt = 0; if (roue) { tourRoue -= dt * .75 * eau; roue.rotation.x = tourRoue; } if (mob.grue) mob.grue.rotation.y = T.mobiles.grue[3] + sin(t * .12) * 1.1; nuages.forEach(m => { m.position.x += dt * .5; if (m.position.x > 300) m.position.x = -300; });
    // the train: it slows down, stops at the station, leaves
    if (arret > 0) arret -= dt; else { const d = GARE + 9 - tr; vt = d > 0 && d < 40 ? max(.6, min(8, d * .32)) : min(8, vt + dt * 1.2); tr += vt * dt; if (d > 0 && d < .4) { tr = GARE + 9.5; arret = 9; vt = .5; } if (tr > BOUT + 30) tr = -45; } train.forEach((m, i) => { const s = tr - i * 6.1, q = sur(voie, s); m.visible = s > 1 && s < BOUT - 1; m.position.set(q[0], .12, q[1]); m.rotation.y = q[2]; });
    pn = tr > -10 && tr < abscisse(voie, -60) + 24; bras.forEach(b => { b.rotation.z += ((pn ? 0 : 1.25) - b.rotation.z) * min(1, dt * 1.6); });
    // the car: it stops at the red light, at the level crossing, and always for someone walking
    const pieton = !engin && abs(pos.z) < 6 && pos.x > -19 && pos.x < 1; feux(t + 4, pieton); { let veut = 1.4; if (garee) { const c = sur(route, sa, 0), gx = garee[0] - c[0], gz = garee[1] - c[1], dev = gx * sin(c[2]) + gz * cos(c[2]), dr = -gx * cos(c[2]) + gz * sin(c[2]); if (dev > -7 && dev < 14 && dr > -.4 && dr < 3.4) veut = max(-1.5, dr - 2.2); } ecartA += (veut - ecartA) * min(1, dt * 1.6); }      // a van parked on its side of the road: the car goes round it
    const q = sur(route, sa, ecartA), dHeros = hypot(pos.x - q[0], pos.z - q[1]), devant = (pos.x - q[0]) * sin(q[2]) + (pos.z - q[1]) * cos(q[2]), cote = abs((pos.x - q[0]) * cos(q[2]) - (pos.z - q[1]) * sin(q[2])); let but = 5; if (phase !== 'v') { const d = FEUX[0] - sa; if (d > 0 && d < 7) but = d < 1 ? 0 : d * .7; } if (dHeros < 11 && devant > -1 && cote < 3.4) but = 0; if (pn && abs(q[0] + 76) < 6) but = 0; va += (but - va) * min(1, dt * 3); sa += va * dt; if (sa > route.c[route.c.length - 1] - 2) sa = 1; auto.position.set(q[0], .05, q[1]); auto.rotation.y = q[2];
    poules.forEach(p => { const u = p.u; u.t -= dt; const dx = u.but[0] - p.position.x, dz = u.but[1] - p.position.z, d = hypot(dx, dz); if (d > .1 && u.t < 2.5) { p.position.x += dx / d * dt * .7; p.position.z += dz / d * dt * .7; p.rotation.y += angle(atan2(dx, dz) - p.rotation.y) * min(1, dt * 6); p.rotation.x = 0; p.position.y = abs(sin(t * 12 + u.x)) * .025; } else { p.rotation.x = u.t > 2.5 ? max(0, sin(t * 7 + u.x)) * .5 : 0; } if (u.t < 0) { u.t = 3 + alea() * 4; u.but = [u.x + alea() * 2.6 - 1.3, u.z + alea() * 2 - 1]; } });
    vaches.forEach((m, i) => { m.rotation.z = sin(t * .7 + i) * .012; m.rotation.x = max(0, sin(t * .23 + i * 2)) * .05; }); moutons.forEach((m, i) => { m.position.y = max(0, sin(t * .5 + i * 1.7) - .95) * 1.2; }); chien.rotation.z = sin(t * 9) * .012; chat.scale.y = 1.25 * (1 + sin(t * 1.6) * .012);
    canards.forEach((m, i) => { const s = R0 - 20 + 16 * sin(t * .05) - i * 1.1 * cos(t * .05), q = sur(rq, s, -1.6 + .5 * sin(t * .3 + i)); m.position.set(q[0], -.52 + sin(t * 1.6 + i) * .02, q[1]); m.rotation.y = q[2] + (cos(t * .05) < 0 ? PI : 0); });
    if (R.fumee) { const [x, y, z] = R.fumee; for (let i = 0; i < 8; i++) { const k = (t * .16 + i / 8) % 1, r = (.22 + k * .75) * min(1, (1 - k) * 3); M4.compose(V(x + k * 2.4 + sin(i * 2 + t * .4) * .2, y + k * 4.6, z - k * .8), Q.identity(), V(r, r, r)); fumee.setMatrixAt(i, M4); } fumee.instanceMatrix.needsUpdate = true; }
    if (R.jet) { const [x, y, z] = R.jet; for (let i = 0; i < 26; i++) { const k = (t * 1.1 + i / 26 * 3) % 1, a = i * 2.4, r = .055 * (1.2 - k * .5); M4.compose(V(x + cos(a) * k * .85, y + 1.5 * k - 2.6 * k * k, z + sin(a) * k * .85), Q.identity(), V(r, r * 1.3, r)); jet.setMatrixAt(i, M4); } jet.instanceMatrix.needsUpdate = true; }
    if (rond.visible) { const k = 1 + .14 * sin(t * 7); rond.scale.set(k, 1, k); }
  }
  const suivis = []; function image1(m) {
    if (document.hidden || !tourne) { tourne = false; return; } const brut = (m - avant) / 1000, dt = min(.05, max(.001, brut)); avant = m; pasA(dt); requestAnimationFrame(image1); images++;
    if (brut > .036 && brut < 1 && !window.VITE) { if (++lents > 45 && net > .8) { net = max(.8, net * .82); rendu.setPixelRatio(net); dimensions(); lents = 0; } } else if (lents) lents -= .5;      // a slow tablet gets a coarser picture, never less village
  }
  let autre = null;      // a small set of the story shown in place of the village: { scene, cam, pas(dt, t, W, H, libre) }
  function pasA(dt) { t += dt; if (autre) { commun.temps.value = t; commun.loin.value.set(70, 330); autre.pas(dt, t, W, H, libre); rendu.render(autre.scene, autre.cam); if (o.image) o.image(t); return; } if (tenu > 0) tenu -= dt; avancer(dt); vivre(dt); heure(); suivis.forEach(s => s(t, dt)); camera(dt); cam.updateMatrixWorld(); trier(); rendu.render(scene, cam); if (o.image) o.image(t); }
  function lancer() { if (!tourne) { tourne = true; avant = performance.now(); requestAnimationFrame(image1); } }
  addEventListener('resize', () => { dimensions(); }); document.addEventListener('visibilitychange', () => { if (!document.hidden) lancer(); }); cv.addEventListener('webglcontextlost', e => { e.preventDefault(); tourne = false; if (o.perdu) o.perdu(); });
  dimensions(); avancerFin(0, .01); heure(); const pj = V(0, 0, 0);
  return { scene, cam, heros, carte, T, f, mVive, mBle, geo, pos, lancer, aller, allerA, guider, porter, vue, seuil, suivis, vivante: vive, peinture, FIN_PEINTURE: FIN,
    arret() { chemin = null; fin = null; rond.visible = false; }, marche: () => !!chemin, mode: () => mode, cadre(z) { libre = z; }, montrer(a) { autre = a; saute = true; if (!a) { heros.objet.scale.setScalar(T_HEROS); scene.add(heros.objet); } }, commun, ajouter(x) { scene.add(x); return x; }, cap: () => cap, regarder(a) { lacet = a; }, tourner(a) { cap = a; heros.objet.rotation.y = a; }, taille: () => [W, H], placer(x, z, a) { pos.set(x, 0, z); if (a !== undefined) cap = a; lacet = cap; chemin = null; fin = null; rond.visible = false; saute = true; avancerFin(0, .001); }, tourner(a) { cap = a; }, eau(v) { eau = v; },
    ecran(x, y, z) { pj.set(x, y, z).project(cam); return { x: (pj.x + 1) / 2 * W, y: (1 - pj.y) / 2 * H, devant: pj.z < 1 }; }, touche, pas: pasA, sec() { saute = true; },
    manche(x, y) { man.x = x; man.y = y; }, conduire(e) { engin = e || null; passe = .6; tenu = 0; monte = .27; if (e) { lacet = e.a; chemin = null; fin = null; rond.visible = false; } else { lacet = cap; heros.objet.visible = ombre.visible = vueP !== 2; avancerFin(0, .001); } }, garer(p) { garee = p || null; }, trafic: () => ({ x: auto.position.x, z: auto.position.z, a: auto.rotation.y, pn, phase }),
    baliser(r) { let s = 2.5, n = 0; for (let i = 1; r && i < r.length && n < 60; i++) { const a = r[i - 1], b = r[i], L = hypot(b[0] - a[0], b[1] - a[1]); while (s < L && n < 60) { M4.makeTranslation(a[0] + (b[0] - a[0]) * s / L, .15, a[1] + (b[1] - a[1]) * s / L); fleche.setMatrixAt(n++, M4); s += 2.6; } s -= L; } fleche.count = n; fleche.instanceMatrix.needsUpdate = true; }, perso(n) { if (n !== undefined && n !== vueP) { vueP = n; passe = .5; tenu = 0; monte = .27; if (n) lacet = cap; if (mode === 'rue') { heros.objet.visible = ombre.visible = n !== 2; } } return vueP; },
    etat: () => ({ vueP, cap, lacet, triangles: rendu.info.render.triangles, appels: rendu.info.render.calls, textures: rendu.info.memory.textures, net, images, mode, marche: !!chemin, x: pos.x, z: pos.z, oeil: oeil.toArray(), dansMur: dansMur(oeil.x, oeil.y, oeil.z, -.3) }) };
}
