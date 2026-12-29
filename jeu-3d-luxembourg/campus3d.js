/* The Kinneksbond campus drawn on the page: modeles/campus.bin.gz (outils/kinneksbond/campus.py), its painted ground and its light, both worked out once.
 * campus(joueur 3D tools) gives { objets, sol(x, z), carte (chemin.js), toit(x, z), anime(t, dt, camera, hero), mobiles: { siege: [Mesh…], nid: […] }, piece(nom), vive }. 1 = one metre, x east, z south, 0 = 295 m above the sea. */
import { THREE, V } from '../joueurs/promenade3d.js?v=6';
const { sin, abs, min, max, floor, hypot, PI } = Math, ICI = f => new URL(f, import.meta.url).href;
export const SOLEIL = V(-.62, .92, .62).normalize(), BRUME = '#d3e6f2';
const BRUIT = `float ha(vec2 p){ p = fract(p * vec2(.1031, .1130)); p += dot(p, p.yx + 33.33); return fract((p.x + p.y) * p.x); } float br(vec2 p){ vec2 i = floor(p), f = fract(p); f = f*f*(3.-2.*f); return mix(mix(ha(i), ha(i+vec2(1,0)), f.x), mix(ha(i+vec2(0,1)), ha(i+vec2(1,1)), f.x), f.y); }`;
const FOND = 'uniform vec3 brume; uniform vec2 loin; varying vec3 vP; varying vec3 vN; varying float vZ;', FIN = `gl_FragColor = vec4(mix(c, brume, smoothstep(loin.x, loin.y, vZ) * .9), 1.);\n#include <tonemapping_fragment>\n#include <colorspace_fragment>`;
const commun = { brume: { value: new THREE.Color(BRUME) }, loin: { value: new THREE.Vector2(130, 620) } };
export function peinture(frag, plus = {}, o = {}) {
  return new THREE.ShaderMaterial(Object.assign({ uniforms: Object.assign({}, commun, plus), vertexShader: `attribute vec4 color; varying vec4 vC; varying vec2 vU; ${FOND}
void main(){ vC = color; vU = uv; vN = normal; vec4 w = modelMatrix * vec4(position, 1.); vP = w.xyz; vec4 q = viewMatrix * w; vZ = -q.z; gl_Position = projectionMatrix * q; }`, fragmentShader: `varying vec4 vC; varying vec2 vU; ${FOND} ${BRUIT}\n${frag}` }, o));
}
/* a file of shapes, and one shape out of it */
export async function charger(nom) {
  if (typeof DecompressionStream !== 'function') throw new Error('gzip'); const r = await fetch(ICI('modeles/' + nom + '.bin.gz')); if (!r.ok) throw new Error(nom + ' : ' + r.status);
  return window.Chemin.lire(await new Response(r.body.pipeThrough(new DecompressionStream('gzip'))).arrayBuffer());
}
export function geometrie(f, nom) {
  const i = f.t.pieces[nom], g = new THREE.BufferGeometry(), o = f.base; if (!i) throw new Error('piece ' + nom); const q = new Uint16Array(f.tampon, o + i.p, i.n * 4), p = new Float32Array(i.n * 3); for (let k = 0; k < i.n; k++) for (let a = 0; a < 3; a++) p[k * 3 + a] = i.bas[a] + q[k * 4 + a] * i.e;
  g.setAttribute('position', new THREE.BufferAttribute(p, 3)); g.setAttribute('color', new THREE.BufferAttribute(new Uint8Array(f.tampon, o + i.c, i.n * 4), 4, true)); if (i.u !== undefined) g.setAttribute('uv', new THREE.BufferAttribute(new Uint16Array(f.tampon, o + i.u, i.n * 2), 2, true)); if (i.nn !== undefined) g.setAttribute('normal', new THREE.BufferAttribute(new Int8Array(f.tampon, o + i.nn, i.n * 4), 4, true));
  g.setIndex(new THREE.BufferAttribute(i.g ? new Uint32Array(f.tampon, o + i.f, i.i) : new Uint16Array(f.tampon, o + i.f, i.i), 1)); g.computeBoundingSphere(); return g;
}
/* what the page lights itself: trees, seats, the fox. Colours are written as square roots. */
export const vive = o => { const m = new THREE.MeshLambertMaterial(Object.assign({ vertexColors: true }, o)); m.onBeforeCompile = s => { s.fragmentShader = s.fragmentShader.replace('#include <color_fragment>', '#ifdef USE_INSTANCING_COLOR\n diffuseColor.rgb *= vColor.rgb;\n#else\n diffuseColor.rgb *= vColor.rgb * vColor.rgb;\n#endif'); s.vertexShader = s.vertexShader.replace('#include <color_vertex>', '#include <color_vertex>\n#ifdef USE_INSTANCING_COLOR\n vColor.rgb = color.rgb * color.rgb * instanceColor.rgb;\n#endif'); }; return m; };
export const image = (f, plan) => new THREE.TextureLoader().loadAsync(ICI('modeles/' + f)).then(t => { t.flipY = true; t.colorSpace = THREE.NoColorSpace; t.anisotropy = 8; if (plan) t.wrapS = t.wrapT = THREE.ClampToEdgeWrapping; return t; });

export async function campus({ calme }) {
  const [f, tSol, tLum, tMurs] = await Promise.all([charger('campus'), image('sol.webp', true), image('lumiere-sol.webp', true), image('lumiere-murs.webp')]), T = f.t, ech = T.echelle.toFixed(3), G = {}, geo = n => G[n] || (G[n] = geometrie(f, n)), objets = [], ajoute = (g, m) => { const x = new THREE.Mesh(g, m); objets.push(x); return x; };
  const [x0, z0, x1, z1] = T.cadre, plan = { peint: { value: tSol }, lum: { value: tLum }, cadre: { value: new THREE.Vector4(x0, z0, x1, z1) } };
  // the painted ground: its colour says what it is made of (grass, chips, stone), and the page adds the grain
  const SOLS = `uniform sampler2D peint; uniform sampler2D lum; uniform vec4 cadre; float trait(float v, float e){ float w = fwidth(v) * .8 + .004; return 1. - smoothstep(e - w, e + w, abs(v)); }
void main(){ vec2 p = vP.xz, u = (p - cadre.xy) / (cadre.zw - cadre.xy); u.y = 1. - u.y; vec3 c = texture2D(peint, u).rgb, s = c; c = c * c; float l = exp(-vZ * .045), g = br(p * 9.) * .6 + br(p * 23.) * .4 - .5, n = br(p * .11), d = max(c.r, max(c.g, c.b)) - min(c.r, min(c.g, c.b));
 if (s.g > s.r + .06 && s.g > s.b + .12) { float h = br(p * 1.7) * .5 + br(p * 6.3) * .5; c *= .9 + .2 * n; c *= 1. + (h - .5) * .4 * l + g * .3 * l; c = mix(c, c * vec3(1.14, 1.06, .72), smoothstep(.5, .8, br(p * .31 + 7.)) * .4); }
 else if (s.r > s.b + .2 && s.r < s.g + .2) { c *= 1. + g * .42 * l + (br(p * 1.3) - .5) * .12; }
 else if (d < .13 && s.r > .6) { vec2 q = p * mat2(.86, .5, -.5, .86) / vec2(1.2, .6); q.x += .5 * mod(floor(q.y), 2.); vec2 i = floor(q), k = abs(fract(q) - .5); c *= 1. + ((ha(i) - .5) * .13 + g * .1) * l; c *= 1. - .2 * l * max(trait(k.x - .5, .012), trait(k.y - .5, .022)); }
 else c *= 1. + (n - .5) * .1 + g * .2 * l;
 vec3 t = texture2D(lum, u).rgb; c *= t * t * ${ech}; ${FIN} }`;
  const mSol = peinture(SOLS, plan); ajoute(geo('sol'), mSol); ajoute(geo('toits'), mSol); const plat = `void main(){ vec3 c = vC.rgb * vC.rgb; c *= .93 + .14 * br(vP.xz * .12 + vP.y * .2); GAIN ${FIN} }`; ajoute(geo('loin'), peinture(plat.replace('GAIN', 'c *= 1.12;'))); ajoute(geo('maisons'), peinture(plat.replace('GAIN', 'c *= 1.1;'), {}, { side: THREE.DoubleSide }));
  // walls: thin courses of brick where the wall is warm
  ajoute(geo('murs'), peinture(`uniform sampler2D lum; void main(){ vec3 c = vC.rgb * vC.rgb, t = texture2D(lum, vU).rgb; float l = exp(-vZ * .07), h = abs(dot(vP.xz, normalize(vec2(dFdx(vP.x), dFdx(vP.z)) + 1e-5))); if (c.r > c.b * 1.5) { vec2 q = vec2(h / .5, vP.y / .16); q.x += .5 * mod(floor(q.y), 2.); vec2 i = floor(q), k = fract(q); c *= 1. + (br(vec2(vP.x + vP.z, vP.y) * vec2(2.1, 6.2)) - .5) * .22 * l; c = mix(c, c * 1.22, l * step(.86, k.y)); } else c *= 1. - .1 * l * step(.985, fract(vP.y / 1.4)); c *= .96 + .08 * br(vec2(vP.x + vP.z, vP.y) * .5); c *= t * t * ${ech}; ${FIN} }`, { lum: { value: tMurs } }));
  // panes: the sky, a cloud, and something dark behind
  ajoute(geo('verres'), peinture(`void main(){ vec3 n = normalize(vN), e = normalize(vP - cameraPosition), r = reflect(e, n); float f = pow(1. - abs(dot(e, n)), 3.); vec3 ciel = mix(vec3(.72, .85, .95), vec3(.30, .55, .82), clamp(r.y * 1.4, 0., 1.)); ciel = mix(ciel, vec3(.95), smoothstep(.5, .75, br(r.xz / (abs(r.y) + .25) * 2.)) * .5); ciel = mix(vec3(.24, .36, .22), ciel, smoothstep(-.03, .05, r.y)); vec3 c = mix(vC.rgb * vC.rgb * .32, ciel, .34 + .6 * f); ${FIN} }`));
  const petit = peinture(`void main(){ vec3 c = vC.rgb * vC.rgb * ${ech}; ${FIN} }`); for (let i = 0; i < 5; i++) ajoute(geo('petits' + i), petit);

  /* ---------- the ground under the feet, the roofs, the ways ---------- */
  const R = T.relief, RD = new Uint16Array(f.tampon, f.base + R.o, R.l * R.h), haut = (i, j) => RD[j * R.l + i] / 200 - 20;
  function sol(x, z) { let u = (x - R.x) / R.pas, v = (z - R.z) / R.pas; const i = max(0, min(R.l - 2, floor(u))), j = max(0, min(R.h - 2, floor(v))); u = max(0, min(1, u - i)); v = max(0, min(1, v - j)); const a = haut(i, j), b = haut(i + 1, j), c = haut(i, j + 1); if (u + v <= 1) return a + (b - a) * u + (c - a) * v; const d = haut(i + 1, j + 1); return d + (c - d) * (1 - u) + (b - d) * (1 - v); }
  const K = T.toits, KD = new Uint8Array(f.tampon, f.base + K.o, K.l * K.h), toit = (x, z) => { const i = floor(x - K.x), j = floor(z - K.z), v = i < 0 || j < 0 || i >= K.l || j >= K.h ? 0 : KD[j * K.l + i]; return v ? v / 5 - 10 : -99; }, carte = window.Chemin.carte(f);

  /* ---------- trees and grass: fine near, simple far ---------- */
  const mFeuille = vive({ emissive: '#17290c' }), temps = { value: 0 }; mFeuille.onBeforeCompile = (avant => s => { avant(s); s.uniforms.temps = temps; s.vertexShader = s.vertexShader.replace('#include <common>', '#include <common>\nuniform float temps;').replace('#include <begin_vertex>', '#include <begin_vertex>\n#ifdef USE_INSTANCING\n vec3 ou = instanceMatrix[3].xyz; float w = sin(temps * 1.2 + ou.x * .35 + ou.z * .2) + .5 * sin(temps * 2.6 + ou.x * .9); transformed.x += w * .012 * position.y;\n#endif'); })(mFeuille.onBeforeCompile); mFeuille.customProgramCacheKey = () => 'feuille';
  const M4 = new THREE.Matrix4(), Q = new THREE.Quaternion(), Y = V(0, 1, 0), coul = new THREE.Color(), blanc = new THREE.Color(1, 1, 1); let h0 = 5; const alea = () => (h0 = h0 * 16807 % 2147483647) / 2147483647;
  const liste = (k, tons) => { const l = T.plantes[k], r = []; for (let i = 0; i < l.length; i += 6) { const [x, y, z, a, h, w] = l.slice(i, i + 6); M4.compose(V(x, y, z), Q.setFromAxisAngle(Y, a), k === 'touffe' || k === 'fleur' ? V(h, h, h) : V(w, h, w)); if (tons) coul.set(tons[(i / 6) % tons.length]); else coul.setHSL(.2 + alea() * .1, .4, .86 + alea() * .1).lerp(blanc, .5); r.push({ x, z, m: M4.toArray(), c: coul.toArray() }); } return r; };
  const lots = []; function semer(l, etages) { const lot = { l, e: etages.map(([nom, loin, cap]) => { const m = new THREE.InstancedMesh(geo('m_' + nom), mFeuille, cap); m.instanceColor = new THREE.InstancedBufferAttribute(new Float32Array(cap * 3), 3); m.frustumCulled = false; m.count = 0; objets.push(m); return { m, loin, cap }; }) }; lots.push(lot); }
  const A = liste('arbre'); semer(A, [['arbre', 34, 60], ['arbre_moyen', 120, 300], ['arbre_loin', 1e9, A.length]]); semer(liste('rougeatre'), [['rougeatre', 1e9, T.plantes.rougeatre.length / 6]]); semer(liste('buisson'), [['buisson', 1e9, T.plantes.buisson.length / 6]]); semer(liste('arbre_loin'), [['arbre_loin', 1e9, T.plantes.arbre_loin.length / 6]]); semer(liste('touffe'), [['touffe', 26, 260]]); semer(liste('fleur', ['#ffffff', '#ffd95e', '#ffffff', '#f3a7b8', '#c7a4e6']), [['fleur', 34, 160]]);
  let vuX = 1e9, vuZ = 1e9; function trier(x, z) { if (hypot(x - vuX, z - vuZ) < 5) return; vuX = x; vuZ = z; for (const { l, e } of lots) { const n = e.map(() => 0); for (const p of l) { const d = hypot(p.x - x, p.z - z); let k = 0; while (k < e.length && (d > e[k].loin || n[k] >= e[k].cap)) k++; if (k === e.length) continue; const i = n[k]++, m = e[k].m; m.instanceMatrix.array.set(p.m, i * 16); m.instanceColor.array.set(p.c, i * 3); } e.forEach((q, k) => { q.m.count = n[k]; q.m.instanceMatrix.needsUpdate = q.m.instanceColor.needsUpdate = true; }); } }

  /* ---------- swings: a real pendulum, 2 m of rope ---------- */
  const mVive = vive(), mobiles = {}; T.mobiles.forEach(([nom, x, y, z, a], i) => { const o = new THREE.Mesh(geo('m_' + nom), mVive); o.position.set(x, y, z); o.rotation.order = 'YXZ'; o.rotation.y = a; o.userData = { phase: i * 1.7, ampli: .05 + .03 * (i % 3) }; (mobiles[nom] = mobiles[nom] || []).push(o); objets.push(o); });
  function anime(t, dt, oeil) { temps.value = calme ? 0 : t; trier(oeil.x, oeil.z); for (const k in mobiles) for (const o of mobiles[k]) if (!o.userData.tenu) o.rotation.x = calme ? 0 : o.userData.ampli * sin(t * 2.24 + o.userData.phase); }
  return { objets, sol, carte, toit, anime, mobiles, geo, mVive, commun, T, trier };
}
