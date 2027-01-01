/* The weather of the city: rain now and then, a wet road, umbrellas, people who wait under the eaves, a longer braking distance ; then the sun, and a rainbow where it really is.
 *   const P = pluie(THREE, o) ; P.ville() when a city opens ; P.temps(dt) each step in the street ; P.dessin(dt, dehors) just before the image ; P.frein() : 1 on a dry road, .5 on a wet one
 *   o: { scene(), S(), pos, cam, jour(), voute(), lampe(), gens(), heros(), enAuto(), reflet(), dire, libre(), niveau(), gagner, piece, Son, leger }
 * Five drawing calls at most: the drops, the puddles, the umbrellas, the hero's umbrella, the rainbow. Nothing is kept, nothing is lost: the weather is a surprise, never a task.
 * The rainbow is a circle of 42 degrees around the point opposite the sun: it shows only when the sun is lower than 42 degrees (outils-jeux/sources.md). */
import { mergeGeometries } from '../ile-des-jeux/lib/BufferGeometryUtils.js';
const { sin, cos, PI, min, max, hypot, asin, random, floor } = Math;
const TOILES = ['#e5484d', '#2f7fd8', '#f2b632', '#2fa36b', '#8e5bd0', '#1d2340', '#ef7fb0', '#f4f6f8'];

export function pluie(THREE, o) {
  const N = o.leger ? 700 : 1500, NP = o.leger ? 20 : 36, NU = 64, C = new THREE.Color(), M4 = new THREE.Matrix4(), Q = new THREE.Quaternion(), P = new THREE.Vector3(), E = new THREE.Vector3(), Y = new THREE.Vector3(0, 1, 0), Z = new THREE.Vector3(0, 0, 1);
  let phase = 'sec', reste = 150 + random() * 200, force = 0, mouille = 0, arc = 0, ouvert = 0, scene = null, dit = {}, tAbri = 0, nUmb = 0, nAbri = 0, vuArc = 0, sols = [], ciel = null, son = null;

  // the drops: lines that fall in a box around the eye, moved by the vertex shader
  const gg = new THREE.BufferGeometry(), gp = new Float32Array(N * 6), gb = new Float32Array(N * 2); for (let i = 0; i < N; i++) { const x = random() * 46, y = random() * 30, z = random() * 46; gp.set([x, y, z, x, y, z], i * 6); gb[i * 2 + 1] = 1; }
  gg.setAttribute('position', new THREE.BufferAttribute(gp, 3)); gg.setAttribute('bout', new THREE.BufferAttribute(gb, 1));
  const gm = new THREE.ShaderMaterial({ transparent: true, depthWrite: false, fog: false, uniforms: { t: { value: 0 }, f: { value: 0 }, c: { value: new THREE.Vector3() } },
    vertexShader: 'attribute float bout; uniform float t, f; uniform vec3 c; varying float a; void main(){ vec3 q = position; q.y -= t * 19.; q.x += t * 2.4; q = mod(q - c, vec3(46., 30., 46.)) - vec3(23., 11., 23.) + c; q += bout * vec3(.14, 1.1, 0.); vec4 m = viewMatrix * vec4(q, 1.); a = f * smoothstep(.8, 5., -m.z); gl_Position = projectionMatrix * m; }',
    fragmentShader: 'varying float a; void main(){ gl_FragColor = vec4(.86, .9, .97, a * .6); }' });
  const gouttes = new THREE.LineSegments(gg, gm); gouttes.frustumCulled = false; gouttes.renderOrder = 6; gouttes.visible = false;

  // the puddles, on the road only: they mirror the sky
  const fm = new THREE.MeshStandardMaterial({ color: '#8fa3b5', roughness: .05, metalness: .9, transparent: true, opacity: 0, depthWrite: false, polygonOffset: true, polygonOffsetFactor: -3, polygonOffsetUnits: -3 });
  const flaques = new THREE.InstancedMesh(new THREE.CircleGeometry(1, 14).rotateX(-PI / 2), fm, NP); flaques.frustumCulled = false; flaques.count = 0; flaques.visible = false; const ouFlaques = new THREE.Vector3(1e9, 0, 0);
  function poserFlaques() { const S = o.S(), p = o.pos; ouFlaques.copy(p); fm.envMap = o.reflet() || null; fm.needsUpdate = true; let n = 0; for (let k = 0; k < 400 && n < NP; k++) { const a = random() * 6.283, d = 4 + random() * 44, x = p.x + sin(a) * d, z = p.z + cos(a) * d; if (S.case_(x, z) !== 2 || S.case_(x + 1.4, z) !== 2 || S.case_(x - 1.4, z) !== 2 || S.case_(x, z + 1.4) !== 2 || S.case_(x, z - 1.4) !== 2) continue; const y = S.haut(x, z, p.y); if (Math.abs(y - p.y) > 3) continue; Q.setFromAxisAngle(Y, random() * 3.14); M4.compose(P.set(x, y + .04, z), Q, E.set(.7 + random() * 1.1, 1, .45 + random() * .7)); flaques.setMatrixAt(n++, M4); } flaques.count = n; flaques.instanceMatrix.needsUpdate = true; }

  // the umbrellas: a dome and its stick, one instance above each walker who has one
  const dome = new THREE.SphereGeometry(.62, 10, 3, 0, 2 * PI, 0, 1.15).translate(0, -.25, 0), tige = new THREE.CylinderGeometry(.017, .017, .8, 5).translate(0, -.1, 0), ug = mergeGeometries([dome.toNonIndexed(), tige.toNonIndexed()]);
  const um = new THREE.MeshLambertMaterial({ side: THREE.DoubleSide }), parapluies = new THREE.InstancedMesh(ug, um, NU); parapluies.frustumCulled = false; parapluies.count = 0; parapluies.visible = false; for (let i = 0; i < NU; i++) parapluies.setColorAt(i, C.set(TOILES[i % TOILES.length]));
  const mien = new THREE.Mesh(ug, new THREE.MeshLambertMaterial({ color: '#f2b632', side: THREE.DoubleSide })); mien.visible = false;

  // the rainbow: a band between 40 and 42.5 degrees around the point opposite the sun, red outside
  const ag = new THREE.BufferGeometry(), ap = [], ak = [], ai = [], NA = 96; for (let j = 0; j <= NA; j++) { const f = j / NA * 2 * PI; for (const [t, k] of [[40.2, 0], [42.6, 1]]) { const r = t * PI / 180; ap.push(sin(r) * cos(f), sin(r) * sin(f), cos(r)); ak.push(k); } if (j < NA) ai.push(j * 2, j * 2 + 1, j * 2 + 2, j * 2 + 1, j * 2 + 3, j * 2 + 2); }
  ag.setAttribute('position', new THREE.Float32BufferAttribute(ap, 3)); ag.setAttribute('k', new THREE.Float32BufferAttribute(ak, 1)); ag.setIndex(ai);
  const am = new THREE.ShaderMaterial({ transparent: true, depthWrite: false, fog: false, side: THREE.DoubleSide, uniforms: { a: { value: 0 } }, vertexShader: 'attribute float k; varying float u; varying float h; void main(){ u = k; h = normalize(mat3(modelMatrix) * position).y; gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.); }',
    fragmentShader: 'uniform float a; varying float u; varying float h; vec3 r(float x){ vec3 c = mix(vec3(.56,.36,.9), vec3(.3,.52,1.), smoothstep(0., .2, x)); c = mix(c, vec3(.35,.85,.45), smoothstep(.2, .42, x)); c = mix(c, vec3(1.,.92,.35), smoothstep(.42, .6, x)); c = mix(c, vec3(1.,.6,.25), smoothstep(.6, .78, x)); return mix(c, vec3(.96,.3,.3), smoothstep(.78, 1., x)); }\nvoid main(){ float v = a * smoothstep(0., .1, u) * smoothstep(1., .9, u) * smoothstep(.0, .12, h) * .78; if (v < .004) discard; gl_FragColor = vec4(r(u), v);\n#include <colorspace_fragment>\n}' });
  const arche = new THREE.Mesh(ag, am); arche.frustumCulled = false; arche.renderOrder = -4; arche.visible = false; arche.scale.setScalar(2000);

  // the grey of the sky: what the hour wrote is kept, and what we wrote over it is known, so that nothing adds up from one image to the next
  const teinte = (c, vers, k) => ({ c, base: c.clone(), ecrit: c.clone(), vers: new THREE.Color(vers), k }), nombre = (lire, ecrire, f) => ({ lire, ecrire, f, base: lire(), ecrit: lire() });
  function voiler(f) { if (!ciel) return; const n = o.jour().nuit; for (const t of ciel.couleurs) { if (!t.c.equals(t.ecrit)) t.base.copy(t.c); t.c.copy(t.base).lerp(C.copy(t.vers).multiplyScalar(1 - n * .82), f * t.k); t.ecrit.copy(t.c); } for (const t of ciel.nombres) { const v = t.lire(); if (Math.abs(v - t.ecrit) > 1e-6) t.base = v; t.ecrit = t.f(t.base, f); t.ecrire(t.ecrit); } }
  const possible = () => { const j = o.jour(), h = asin(j.soleil.y) * 180 / PI; return j.nuit < .5 && h > 3 && h < 41; };
  const parle = (k, t, ms) => { if (dit[k] || !o.libre()) return; dit[k] = 1; o.dire(t, ms || 4500); };

  function bruit() { try { if (son || o.Son.muet) return; const K = window.AudioContext || window.webkitAudioContext; if (!K) return; const c = new K(), b = c.createBuffer(1, c.sampleRate * 2, c.sampleRate), d = b.getChannelData(0); for (let i = 0; i < d.length; i++) d[i] = random() * 2 - 1; const s = c.createBufferSource(); s.buffer = b; s.loop = true; const bas = c.createBiquadFilter(); bas.type = 'highpass'; bas.frequency.value = 1100; const haut = c.createBiquadFilter(); haut.type = 'lowpass'; haut.frequency.value = 7000; const g = c.createGain(); g.gain.value = 0; s.connect(bas); bas.connect(haut); haut.connect(g); g.connect(c.destination); s.start(); son = { c, g }; document.addEventListener('visibilitychange', () => { if (document.hidden) g.gain.value = 0; }); } catch (e) { son = null; } }
  const volume = v => { if (!son) return; try { if (v > 0 && son.c.state === 'suspended') son.c.resume(); son.g.gain.value = o.Son.muet ? 0 : v; } catch (e) { /* no sound */ } };

  const api = {
    ville() { scene = o.scene(); [gouttes, flaques, parapluies, mien, arche].forEach(m => scene.add(m)); ouFlaques.set(1e9, 0, 0); sols = []; scene.traverse(q => { const m = q.isMesh && q.material; if (m && m.isMeshLambertMaterial && m.map && m.map.anisotropy === 8 && m.map.wrapS === THREE.ClampToEdgeWrapping && !sols.includes(m)) sols.push(m); });
      const v = o.voute(), l = o.lampe(), f = scene.fog; let amb = null; scene.traverse(q => { if (q.isHemisphereLight) amb = q; });
      ciel = { couleurs: [teinte(v.u.h.value, '#77818d', .85), teinte(v.u.b.value, '#a7afb7', .85), teinte(f.color, '#a7afb7', .85), teinte(scene.background, '#a7afb7', .85)], sols: sols.map(m => teinte(m.color, '#8b95a3', 0)), nombres: [nombre(() => l.intensity, x => { l.intensity = x; }, (b, k) => b * (1 - .55 * k)), nombre(() => f.far, x => { f.far = x; }, (b, k) => b + (650 - b) * k), nombre(() => f.near, x => { f.near = x; }, (b, k) => b + (20 - b) * k)].concat(amb ? [nombre(() => amb.intensity, x => { amb.intensity = x; }, (b, k) => b * (1 - .15 * k))] : []) }; },
    fin() { volume(0); },
    frein: () => 1 - .5 * mouille,
    pleuvoir(s) { phase = 'pluie'; reste = s || 70 + random() * 60; dit = {}; bruit(); },
    finir() { if (phase === 'pluie') reste = 0; },
    // the weather goes on with the time of play, seen or not
    temps(dt) {
      reste -= dt; if (phase === 'sec' && reste <= 0) api.pleuvoir(); else if (phase === 'pluie' && reste <= 0) { phase = 'apres'; reste = 120; } else if (phase === 'apres' && reste <= 0) { phase = 'sec'; reste = 240 + random() * 360; }
      force = max(0, min(1, force + (phase === 'pluie' ? dt / 10 : -dt / 8))); mouille = max(0, min(1, mouille + (force > .3 ? dt / 12 : force < .05 ? -dt / 110 : 0))); ouvert = max(0, min(1, ouvert + (force > .12 ? dt * 1.6 : -dt * 1.2)));
      const beau = phase === 'apres' && force < .35 && possible(); arc = max(0, min(1, arc + (beau ? dt / 6 : -dt / 5)));
      if (phase === 'pluie' && force > .25) parle('pluie', 'Il pleut ! Les parapluies s’ouvrent.', 3500);
      if (mouille > .5 && o.enAuto() && o.niveau() > 0) parle('route', 'Route mouillée : il faut au moins deux fois plus de place pour s’arrêter. Roule doucement.', 6000);
      if (phase === 'apres' && force < .05 && !possible() && o.jour().nuit < .5) parle('soleil', 'Le soleil revient. Regarde comme la rue brille !', 4000);
      if (arc > .6) { parle('arc', o.niveau() > 0 ? 'Un arc-en-ciel ! Il est toujours à l’opposé du soleil : tourne le dos au soleil pour le voir.' : 'Un arc-en-ciel ! Cherche-le dans le ciel.', 6000);
        const s = o.jour().soleil, d = o.cam.getWorldDirection(P), hs = hypot(s.x, s.z) || 1; if (-(d.x * s.x + d.z * s.z) / hs / (hypot(d.x, d.z) || 1) > .75 && o.libre()) { vuArc += dt; if (vuArc > 1.2 && !dit.vu) { dit.vu = 1; o.gagner('arc-en-ciel', 0); o.piece(1); o.Son.bruit('fete'); o.dire(o.niveau() > 1 ? 'Tu l’as trouvé ! Le rouge est toujours dehors, le violet dedans.' : 'Tu l’as trouvé !', 5000); } } else vuArc = 0; }
      // those who have no umbrella wait under the eaves ; the others walk on ; nobody runs into the road
      if ((tAbri -= dt) < 0) { tAbri = .4; const l = o.gens(), S = o.S(); nAbri = 0; for (const b of l) { if (b.i % 5 < 3 || b.s && b.s.animal) { if (b.allure0) { b.allure = b.allure0; b.allure0 = 0; } continue; } if (force > .35) { if (!b.allure0) { b.allure0 = b.allure; b.allure = b.allure0 * 1.45; } if (!b.la) continue; let m = 99, cap = 0; for (let k = 0; k < 8 && m > 1.8; k++) { const u = sin(k * PI / 4), w = cos(k * PI / 4); for (let d = 1.2; d < min(m, 10); d += 1.2) { const c = S.case_(b.x + u * d, b.z + w * d); if (c === 2 || c === 4) break; if (c === 0) { m = d; cap = k * PI / 4; break; } } } if (m <= 1.8) { b.repos = max(b.repos || 0, 1.2); nAbri++; } else if (m < 99) { b.cap = cap; b.but = m - 1; b.repos = 0; } } else if (b.allure0) { b.allure = b.allure0; b.allure0 = 0; } } }
    },
    // what is seen: after the crowd has moved, just before the image
    dessin(dt, dehors, rue) {
      if (!scene || !dehors) { volume(0); return; } const p = o.pos, cam = o.cam.position; voiler(force); for (const t of ciel.sols) { if (!t.c.equals(t.ecrit)) t.base.copy(t.c); t.c.copy(t.base).lerp(t.vers, mouille * .75); t.ecrit.copy(t.c); }
      gouttes.visible = force > .01; if (gouttes.visible) { gm.uniforms.t.value = (gm.uniforms.t.value + dt) % 600; gm.uniforms.f.value = force; gm.uniforms.c.value.copy(cam); } volume(rue ? force * .07 : 0);
      flaques.visible = mouille > .03; if (flaques.visible) { fm.opacity = mouille * .62; if (hypot(p.x - ouFlaques.x, p.z - ouFlaques.z) > 20) poserFlaques(); }
      parapluies.visible = ouvert > .02; nUmb = 0; if (parapluies.visible) { for (const b of o.gens()) { if (nUmb >= NU) break; if (!b.la || b.i % 5 >= 3 || b.s && b.s.animal || hypot(b.x - p.x, b.z - p.z) > 80) continue; const k = (b.h || 1) * 1.25; M4.compose(P.set(b.x, b.y + (b.h || 1) * 1.98 + .04, b.z), Q.setFromAxisAngle(Z, .12), E.set(k * ouvert, k * (.35 + .65 * ouvert), k * ouvert)); parapluies.setMatrixAt(nUmb++, M4); } parapluies.count = nUmb; parapluies.instanceMatrix.needsUpdate = true; }
      const h = ouvert > .02 && o.heros(); mien.visible = !!h; if (h) { const k = h.h / 1.7; mien.position.set(p.x, h.y + h.h + .3 * k, p.z); mien.rotation.z = .12; mien.scale.set(k * ouvert, k * (.35 + .65 * ouvert), k * ouvert); }
      arche.visible = arc > .01; if (arche.visible) { am.uniforms.a.value = arc; arche.position.copy(cam); arche.quaternion.setFromUnitVectors(Z, P.copy(o.jour().soleil).negate().normalize()); }
    },
    get mouille() { return mouille; },
    get etat() { const s = o.jour().soleil; return { soleil: [s.x, s.y, s.z], phase, reste, force, mouille, arc, possible: possible(), hauteurSoleil: asin(s.y) * 180 / PI, gouttes: gouttes.visible, flaques: flaques.visible ? flaques.count : 0, parapluies: parapluies.visible ? nUmb : 0, abrites: nAbri, mien: mien.visible, sols: sols.length, arche: arche.visible, axe: arche.visible ? (() => { const a = Z.clone().applyQuaternion(arche.quaternion); return a.x * s.x + a.y * s.y + a.z * s.z; })() : null, brume: scene && scene.fog.far }; }
  };
  return api;
}
