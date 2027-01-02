/* The hour in the city: the colour of the sky, of the sun and of the air from midnight to midnight, and what lights up at night. A whole day lasts 20 minutes.
 *   const H = heures(scene, voute, lampe, ambiance) ; H.lieu(latitude, day of the year) ; H.met(10.5) ; H.nuit: 0 in daylight, 1 at night ; H.soleil: where the sun is in the sky (soleil.js: due south at noon, at the height of that city on that day) ;
 *   H.lumiere: where the light and the shadows come from (the same side, never lower than 15 degrees). */
import { THREE, V } from '../joueurs/promenade3d.js';
import { soleil, lumiere } from './soleil.js?v=1';
const { sin, cos, PI, max, min, floor } = Math, BAS_FORT = 1.6;
//     hour, top of the sky, horizon and mist, sun, its strength, light from the sky, from the ground, their strength, night
const T = [[0, '#0c1738', '#2b3a63', '#9db7ff', .75, '#7f9ae0', '#4a4a6a', 1.55, 1], [5, '#14224d', '#46507c', '#9db7ff', .7, '#8aa0e0', '#54506a', 1.5, 1], [6.4, '#4d6cae', '#f2b48c', '#ffb27a', 1.5, '#d8cfe8', '#a08a84', 1.7, .55], [8, '#3f92e4', '#dfe8f0', '#ffe3b8', 2.6, '#dfeeff', '#b59f7c', 2, 0], [12, '#2f86ea', '#bfe0f8', '#fff0d2', 2.9, '#dfeeff', '#b59f7c', 2.1, 0], [16.5, '#3b8ae2', '#cfe3f2', '#ffe6bc', 2.8, '#e2ebfa', '#b59f7c', 2.05, 0], [19, '#5b74b8', '#f6b27c', '#ff9d58', 2.4, '#e6cfd8', '#a88468', 1.75, .3], [20.3, '#2f3c78', '#b0708a', '#e58ca0', 1.1, '#a9a4dc', '#6a5a72', 1.6, .8], [21.5, '#0f1c44', '#34406c', '#9db7ff', .75, '#7f9ae0', '#4a4a6a', 1.55, 1], [24, '#0c1738', '#2b3a63', '#9db7ff', .75, '#7f9ae0', '#4a4a6a', 1.55, 1]].map(l => l.map(x => typeof x === 'string' ? new THREE.Color(x) : x));
export function cielVivant() {
  const u = { s: { value: V(0, 1, 0) }, h: { value: new THREE.Color() }, b: { value: new THREE.Color() }, l: { value: new THREE.Color() }, n: { value: 0 }, t: { value: 0 } };
  const m = new THREE.Mesh(new THREE.SphereGeometry(2500, 32, 24), new THREE.ShaderMaterial({ side: THREE.BackSide, depthWrite: false, fog: false, uniforms: u, vertexShader: 'varying vec3 v; void main(){ v = normalize(position); gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.); }',
    fragmentShader: `uniform vec3 s, h, b, l; uniform float n, t; varying vec3 v; float r1(vec2 p){ return fract(sin(dot(p, vec2(127.1, 311.7))) * 43758.5453); } float g(vec2 p){ vec2 i = floor(p), f = fract(p); f = f*f*(3.-2.*f); return mix(mix(r1(i), r1(i+vec2(1,0)), f.x), mix(r1(i+vec2(0,1)), r1(i+vec2(1,1)), f.x), f.y); } float nu(vec2 p){ return g(p) * .5 + g(p * 2.1) * .26 + g(p * 4.3) * .15 + g(p * 8.9) * .09; }
void main(){ vec3 d = normalize(v); float y = max(d.y, 0.), e = max(dot(d, s), 0.); vec3 c = mix(b, h, pow(y, .55)); c += l * pow(e, 6.) * .22 * (1. - n);
  vec2 k = d.xz / (y + .16) * 1.5 + t * .006; float w = smoothstep(.5, .78, nu(k)) * smoothstep(.02, .2, y); vec3 bl = mix(mix(vec3(1.), l, .35), mix(vec3(.80,.85,.92), b, .5), smoothstep(.45, .95, nu(k + s.xz * .12))); bl = mix(bl, b * 1.15, n * .85); c = mix(c, bl, w * .8);
  vec2 q = d.xz / (y + .35) * 90.; float et = step(.985, r1(floor(q))) * smoothstep(.45, .1, length(fract(q) - .5)); c += vec3(.9,.93,1.) * et * smoothstep(.5, 1., n) * smoothstep(.05, .3, y) * (1. - w);
  c += l * (pow(e, 900.) * 2. * (1. - n) + pow(e, 14.) * .16) + vec3(1.,.98,.9) * smoothstep(.9994, .9996, e) * n; gl_FragColor = vec4(c, 1.);\n#include <colorspace_fragment>\n}` }));
  m.u = u; return m;
}
export function heures(scene, voute, lampe, ambiance) {
  const o = { h: 0, nuit: 0, lat: 48.86, jourAn: 172, soleil: V(.52, .72, .46).normalize(), lumiere: V(.52, .72, .46).normalize(), lieu(lat, j) { if (isFinite(lat)) o.lat = lat; if (isFinite(j)) o.jourAn = j; return o.met(o.h); }, met(h) {
    h = (h % 24 + 24) % 24; o.h = h; let i = 0; while (i < T.length - 2 && T[i + 1][0] <= h) i++; const a = T[i], b = T[i + 1], k = (h - a[0]) / (b[0] - a[0]), c = (j, q) => q.copy(a[j]).lerp(b[j], k), n = j => a[j] + (b[j] - a[j]) * k, u = voute.u; c(1, u.h.value); c(2, u.b.value); c(3, u.l.value); lampe.color.copy(u.l.value); lampe.intensity = n(4); c(5, ambiance.color); c(6, ambiance.groundColor); ambiance.intensity = n(7); o.nuit = u.n.value = n(8); scene.fog.color.copy(u.b.value); scene.background.copy(u.b.value);
    o.soleil.set(...soleil(h, o.lat, o.jourAn)); o.lumiere.set(...lumiere(h, o.lat, o.jourAn)); u.s.value.copy(o.soleil); lampe.intensity *= min(BAS_FORT, max(1, .62 / o.lumiere.y)) * (1 - o.nuit) + o.nuit;      /* a low sun lights the ground less: the lamp is made a little stronger, so that a winter noon stays bright */ return o; } }; return o;
}
export const DUREE = 20 * 60, moment = h => h < 5.7 || h >= 20.8 ? 'nuit' : h < 11.5 ? 'matin' : h < 18 ? 'jour' : 'soir', SAUT = { matin: 14, jour: 19.1, soir: 22.5, nuit: 8.5 };
