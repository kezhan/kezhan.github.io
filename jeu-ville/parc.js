/* What lives and moves in a garden without cars (the Jardin d’Acclimatation): the little train on the track of the map, the rides that turn, the animals that walk about.
 * The city's small file (villes/ID.js) holds: parc: { animaux: [{ sorte, ou: [latitude, longitude], r: metres around, n: how many }] } ; the heading of villes/ID.bin.gz holds « voies » (the track) and « ronds » (the rides), made by outils/fabriquer.py.
 *   parc(THREE, { id, scene, v: the heading, S: the ground, donnees: VILLES[id].parc, metres(id, latitude, longitude), dire(text) }) → { temps(t, dt, pos), etat() }
 * Everything is drawn here, by us: no picture, no model, no brand. The animals never slide: their legs move as fast as they walk, and they turn their head the way they go. */
import { mergeGeometries } from '../ile-des-jeux/lib/BufferGeometryUtils.js';
const { sin, cos, abs, min, max, hypot, atan2, PI, random, floor, round } = Math;

// what is said the first time one comes close to an animal: its name, nothing more (the facts are on the panels, with their sources)
export const NOMS = { chevre: 'Des chèvres naines !', mouton: 'Des moutons !', ane: 'Des ânes !', alpaga: 'Des alpagas !', poney: 'Des poneys !', poule: 'Des poules !', canard: 'Des canards !', paon: 'Un paon !' };

export function parc(THREE, o) {
  const G = new THREE.Group(), S = o.S, mat = new THREE.MeshLambertMaterial({ vertexColors: true }), V3 = (x, y, z) => new THREE.Vector3(x, y, z);
  const BOITE = new THREE.BoxGeometry(1, 1, 1), BOULE = new THREE.SphereGeometry(.5, 14, 10), TUBE = new THREE.CylinderGeometry(.5, .5, 1, 12), CONE = new THREE.ConeGeometry(.5, 1, 12);
  // one mesh from several shapes: [shape, [x, y, z], colour, [sx, sy, sz], [rx, ry, rz]]
  function piece(l) {
    const gs = l.map(([g, p, c, s, r]) => { const q = g.clone().applyMatrix4(new THREE.Matrix4().compose(V3(...p), new THREE.Quaternion().setFromEuler(new THREE.Euler(...(r || [0, 0, 0]))), V3(...(s || [1, 1, 1])))), k = new THREE.Color(c), n = q.attributes.position.count, a = new Float32Array(n * 3); for (let i = 0; i < n; i++) { a[i * 3] = k.r; a[i * 3 + 1] = k.g; a[i * 3 + 2] = k.b; } q.setAttribute('color', new THREE.BufferAttribute(a, 3)); return q; });
    const m = new THREE.Mesh(mergeGeometries(gs), mat); gs.forEach(g => g.dispose()); return m;
  }
  const pivot = (x, y, z, m) => { const g = new THREE.Group(); g.position.set(x, y, z); if (m) g.add(m); return g; };
  const haut = (x, z) => S.haut(x, z), libre = (x, z) => S.ouvert(x, z) && (S.case_(x, z) === 1 || S.case_(x, z) === 3);

  // ---------- the animals. Front towards +z. h: the height of the hips, L: the length of the body
  const SORTES = {
    chevre: { h: .3, L: .6, l: .38, H: .4, robes: [['#f4efe4', '#f4efe4'], ['#8a5a3a', '#f4efe4'], ['#5a4a40', '#efe8da'], ['#c9a273', '#f4efe4']], cou: .16, tete: .2, museau: .16, oreille: .1, cornes: .12, barbe: 1, queue: 'courte', v: .8 },
    mouton: { h: .28, L: .74, l: .54, H: .52, robes: [['#f3eee2', '#3a3230'], ['#eee6d6', '#4a3d36']], cou: .1, tete: .2, museau: .15, oreille: .11, laine: 1, queue: 'courte', v: .55 },
    ane: { h: .58, L: 1, l: .52, H: .56, robes: [['#8e8a86', '#efe9df'], ['#7a6a5c', '#efe9df']], cou: .38, tete: .24, museau: .3, oreille: .3, criniere: '#4a423c', queue: 'longue', v: .75 },
    alpaga: { h: .56, L: .84, l: .52, H: .58, robes: [['#efe2c8', '#efe2c8'], ['#8a6242', '#8a6242'], ['#f6f1e6', '#f6f1e6']], cou: .62, tete: .2, museau: .14, oreille: .1, laine: 1, toupet: 1, queue: 'courte', v: .7 },
    poney: { h: .58, L: 1.05, l: .58, H: .6, robes: [['#8a5a34', '#2c2522'], ['#efe9df', '#cfc6b8'], ['#3b302b', '#1f1b19'], ['#c89a5e', '#f4efe4']], cou: .42, tete: .25, museau: .3, oreille: .11, criniere: 1, queue: 'longue', v: .9 },
    poule: { oiseau: 1, h: .16, L: .3, l: .22, H: .24, robes: [['#b4562c', '#d23a2a'], ['#f4efe4', '#d23a2a'], ['#2f2a28', '#d23a2a']], cou: .08, tete: .1, bec: ['#e8a33c', .06], crete: 1, queue: 'plumes', v: .5 },
    canard: { oiseau: 1, h: .09, L: .34, l: .2, H: .18, robes: [['#b9a58c', '#1f6a4a'], ['#f4efe4', '#f4efe4'], ['#8a6f58', '#8a6f58']], cou: .1, tete: .11, bec: ['#e8b03c', .09], queue: 'plumes', v: .45 },
    paon: { oiseau: 1, h: .3, L: .42, l: .24, H: .28, robes: [['#1c4fa8', '#1c4fa8']], cou: .3, tete: .09, bec: ['#cfc6b0', .05], aigrette: 1, queue: 'traine', v: .5 } };
  function animal(sorte, k) {
    const D = SORTES[sorte], [c1, c2] = D.robes[k % D.robes.length], sombre = new THREE.Color(c1).multiplyScalar(.72).getStyle(), racine = new THREE.Group(), y0 = D.h + D.H / 2, corps = [], pattes = [];
    if (D.oiseau) {
      corps.push([BOULE, [0, y0, 0], c1, [D.l, D.H, D.L]], [BOULE, [0, y0 + .01, -.02], sombre, [D.l * 1.04, D.H * .7, D.L * .8]]);
      if (D.queue === 'plumes') corps.push([CONE, [0, y0 + D.H * .3, -D.L * .55], sorte === 'canard' ? c1 : sombre, [D.l * .7, D.L * .6, D.l * .3], [-1.0, 0, 0]]);
      if (D.queue === 'traine') { corps.push([CONE, [0, y0 - .08, -D.L * .5 - .55], '#1f8a5a', [.5, 1.3, .1], [-PI / 2 - .12, 0, 0]]); for (let i = 0; i < 5; i++) corps.push([BOULE, [(i - 2) * .09, y0 - .13 + abs(i - 2) * .005, -D.L * .5 - .85 + abs(i - 2) * .12], '#2f5fc0', [.07, .03, .1]]); }
      for (const x of [-1, 1]) { const m = piece([[TUBE, [0, -D.h / 2, 0], D.bec[0], [.03, D.h, .03]], [BOITE, [0, -D.h + .012, .03], D.bec[0], [.07, .02, .1]]]), p = pivot(x * D.l * .22, D.h, 0, m); pattes.push(p); racine.add(p); }
    } else {
      corps.push([BOULE, [0, y0, 0], c1, [D.l, D.H, D.L]], [BOULE, [0, y0, D.L * .28], c1, [D.l * .96, D.H * .98, D.L * .5]]);
      if (D.laine) for (let i = 0; i < 7; i++) { const a = i * 2.4; corps.push([BOULE, [sin(a) * D.l * .24, y0 + D.H * .16 + cos(a * 1.7) * D.H * .1, (i / 6 - .5) * D.L * .7], c1, [D.l * .72, D.H * .72, D.L * .36]]); }
      if (D.queue === 'courte') corps.push([BOULE, [0, y0 + D.H * .22, -D.L * .5], c1, [.08, .1, .12]]);
      if (D.queue === 'longue') corps.push([CONE, [0, y0 - .06, -D.L * .5 - .03], D.criniere === 1 ? c2 : D.criniere || sombre, [.11, .5, .11], [PI + .18, 0, 0]]);
      for (const [x, z] of [[-1, 1], [1, 1], [-1, -1], [1, -1]]) { const e = D.laine ? .15 : .1 + D.h * .06, m = piece([[TUBE, [0, -D.h / 2 - .02, 0], D.laine && sorte === 'mouton' ? c2 : c1, [e, D.h + .06, e]], [TUBE, [0, -D.h + .03, 0], '#3a322e', [e * 1.05, .07, e * 1.05]]]), p = pivot(x * D.l * .27, D.h + .04, z * D.L * .3, m); pattes.push(p); racine.add(p); }
    }
    racine.add(piece(corps));
    // the neck and the head, on a hinge at the shoulders
    const cy = D.cou * (D.oiseau ? .95 : .8), cz = D.cou * (D.oiseau ? .3 : .6), T = D.tete, tete = [[TUBE, [0, cy / 2, cz / 2], D.oiseau || D.laine && sorte === 'alpaga' ? c1 : c1, [T * (D.oiseau ? .5 : .8), hypot(cy, cz) + T * .3, T * (D.oiseau ? .5 : .8)], [atan2(cz, cy), 0, 0]]];
    const tc = sorte === 'mouton' || sorte === 'canard' ? c2 : c1;
    tete.push([BOULE, [0, cy + T * .2, cz + T * .1], tc, [T, T * 1.02, T * 1.1]]);
    if (D.museau) tete.push([BOULE, [0, cy + T * .06, cz + T * .3 + D.museau * .4], sorte === 'ane' ? c2 : tc, [T * .68, T * .66, D.museau]], [BOULE, [0, cy + T * .02, cz + T * .3 + D.museau * .86], '#3a322e', [T * .3, T * .2, T * .16]]);
    if (D.bec) tete.push([CONE, [0, cy + T * .12, cz + T * .55 + D.bec[1] * .5], D.bec[0], sorte === 'canard' ? [T * .7, D.bec[1], T * .3] : [T * .45, D.bec[1], T * .45], [PI / 2, 0, 0]]);
    for (const x of [-1, 1]) { tete.push([BOULE, [x * T * .43, cy + T * .3, cz + T * .34], '#1d1b1a', [T * .17, T * .2, T * .17]]); if (D.oreille) tete.push([CONE, [x * T * .42, cy + T * .55 + D.oreille * .4, cz - T * .06], tc, [T * .34, D.oreille, T * .2], [-.2, 0, -x * (D.oreille > .2 ? .22 : .75)]]); if (D.cornes) tete.push([CONE, [x * T * .2, cy + T * .62 + D.cornes * .4, cz - T * .05], '#6a5a4a', [.045, D.cornes, .045], [-.5, 0, -x * .25]]); }
    if (D.barbe) tete.push([CONE, [0, cy - T * .45, cz + T * .42], c2, [.05, .13, .05], [PI, 0, 0]]);
    if (D.toupet) tete.push([BOULE, [0, cy + T * .66, cz + T * .05], c1, [T * .8, T * .6, T * .8]]);
    if (D.crete) tete.push([BOULE, [0, cy + T * .78, cz + T * .16], c2, [.03, .09, .13]], [BOULE, [0, cy - T * .3, cz + T * .5], c2, [.03, .07, .04]]);
    if (D.aigrette) for (let i = -1; i <= 1; i++) tete.push([TUBE, [i * .025, cy + T * .95, cz], '#1c4fa8', [.012, .12, .012]], [BOULE, [i * .025, cy + T * .95 + .07, cz], '#2fae8a', [.035, .035, .035]]);
    if (D.criniere) tete.push([BOITE, [0, cy * .55 + T * .2, cz * .5 - T * .3], D.criniere === 1 ? c2 : D.criniere, [.06, hypot(cy, cz) * 1.05, .14], [atan2(cz, cy), 0, 0]]);
    const cou = pivot(0, y0 + D.H * .22, D.L * (D.oiseau ? .3 : .42), piece(tete)); racine.add(cou);
    return { sorte, D, o: racine, cou, pattes, x: 0, z: 0, cap: random() * 6.28, but: null, pause: random() * 4, ph: random() * 6, v: 0, broute: 0 };
  }
  const betes = [], vus = {};
  for (const a of (o.donnees && o.donnees.animaux) || []) {
    const [X, Z] = o.metres(o.id, a.ou[0], a.ou[1]);
    for (let i = 0; i < a.n; i++) { let p = null; for (let e = 0; e < 40 && !p; e++) { const r = a.r * Math.sqrt(random()), t = random() * 6.28, x = X + sin(t) * r, z = Z + cos(t) * r; if (libre(x, z) && libre(x + .6, z) && libre(x - .6, z) && libre(x, z + .6) && libre(x, z - .6)) p = [x, z]; } if (!p) continue; const b = animal(a.sorte, i + floor(random() * 3)); b.x = p[0]; b.z = p[1]; b.chez = [X, Z, a.r]; b.o.position.set(b.x, haut(b.x, b.z), b.z); b.o.rotation.y = b.cap; b.o.scale.setScalar(.92 + random() * .16); G.add(b.o); betes.push(b); }
  }
  function vivre(b, dt, pos) {
    const D = b.D, dj = hypot(pos.x - b.x, pos.z - b.z); b.o.visible = dj < 130; if (!b.o.visible) return;
    if (dj < 1.25 && (!b.but || !b.fuit)) { const a = atan2(b.x - pos.x, b.z - pos.z) + (random() - .5), x = b.x + sin(a) * 2.6, z = b.z + cos(a) * 2.6; if (libre(x, z)) { b.but = [x, z]; b.fuit = 1; b.pause = 0; } }      // one steps aside for the child, without running
    if (!b.but) { b.pause -= dt; if (b.pause <= 0) { for (let e = 0; e < 8; e++) { const r = b.chez[2] * Math.sqrt(random()), t = random() * 6.28, x = b.chez[0] + sin(t) * r, z = b.chez[1] + cos(t) * r; let ok = hypot(x - b.x, z - b.z) > 1.2 && hypot(x - pos.x, z - pos.z) > 2; for (let k = 1; k <= 6 && ok; k++) ok = libre(b.x + (x - b.x) * k / 6, b.z + (z - b.z) * k / 6); if (ok) { b.but = [x, z]; b.fuit = 0; break; } } if (!b.but) b.pause = 1 + random() * 2; } }
    let but = 0;
    if (b.but) { const dx = b.but[0] - b.x, dz = b.but[1] - b.z, d = hypot(dx, dz); if (d < .15 || betes.some(q => q !== b && hypot(q.x + 0 - b.x - sin(b.cap) * .5, q.z - b.z - cos(b.cap) * .5) < .45)) { b.but = null; b.fuit = 0; b.pause = 2 + random() * 6; b.mange = !D.oiseau || random() < .6; } else { const c = atan2(dx, dz), e = atan2(sin(c - b.cap), cos(c - b.cap)); b.cap += max(-2.4 * dt, min(2.4 * dt, e)); but = abs(e) < .7 ? D.v * (b.fuit ? 1.5 : 1) : D.v * .25; } }
    b.v += max(-2 * dt, min(1.5 * dt, but - b.v)); const pas = b.v * dt, nx = b.x + sin(b.cap) * pas, nz = b.z + cos(b.cap) * pas; if (libre(nx, nz)) { b.x = nx; b.z = nz; } else { b.but = null; b.v = 0; b.pause = 1; }
    b.ph += pas / (D.h + .12) * 1.55; const k = min(1, b.v / (D.v * .5)) * (D.oiseau ? .55 : .42), s = sin(b.ph) * k;      // a step is as long as the leg allows: the feet do not slide
    if (D.oiseau) { b.pattes[0].rotation.x = s; b.pattes[1].rotation.x = -s; } else { b.pattes[0].rotation.x = s; b.pattes[3].rotation.x = s; b.pattes[1].rotation.x = -s; b.pattes[2].rotation.x = -s; }
    const bas = !b.but && b.mange && b.pause > .8 ? 1 : 0; b.broute += max(-2.5 * dt, min(2.5 * dt, bas - b.broute)); b.cou.rotation.x = b.broute * (D.oiseau ? 1.05 : D.cou > .5 ? 1.35 : .95) + (D.oiseau ? abs(s) * .5 : 0) + (bas ? sin(b.ph * 0 + performance.now() / 260 + b.x) * .05 : 0);
    b.o.position.set(b.x, haut(b.x, b.z) + abs(sin(b.ph * 2)) * .012 * k, b.z); b.o.rotation.y = b.cap;
    if (dj < 7 && !vus[b.sorte] && o.dire) { vus[b.sorte] = 1; o.dire(NOMS[b.sorte]); }
  }

  // ---------- the rides: horses that go round and up and down, or chairs that fly
  const maneges = [];
  for (const [x, z, r, h, y, sorte] of o.v.ronds || []) {
    if (!sorte) continue; const g = new THREE.Group(); g.position.set(x, y, z); const n = max(5, min(10, round(r * 1.25))), l = [];
    for (let i = 0; i < n; i++) {
      const a = i / n * 6.28, c = ['#f4efe4', '#8a5a34', '#2f2a28', '#c89a5e'][i % 4], s = ['#d23a2a', '#1c6fb8', '#e8a33c', '#2f9a6a'][i % 4];
      if (sorte === 2) {      // a seat at the end of two chains, leaning out as it turns
        const m = piece([[TUBE, [-.18, -h * .32, 0], '#8a8f96', [.02, h * .64, .02]], [TUBE, [.18, -h * .32, 0], '#8a8f96', [.02, h * .64, .02]], [BOITE, [0, -h * .66, 0], s, [.5, .06, .42]], [BOITE, [0, -h * .66 + .2, -.2], s, [.5, .4, .05]]]), p = pivot(sin(a) * r * .78, h, cos(a) * r * .78, m); p.rotation.y = a; l.push({ p, a }); g.add(p);
      } else {
        const m = piece([[TUBE, [0, h / 2 - .5, 0], '#e2b13c', [.05, h, .05]], [BOULE, [0, .28, 0], c, [.26, .3, .7]], [TUBE, [0, .48, .32], c, [.15, .38, .15], [.7, 0, 0]], [BOULE, [0, .64, .5], c, [.15, .17, .3], [.5, 0, 0]], [CONE, [0, .28, -.42], s, [.1, .34, .1], [PI + .4, 0, 0]], [BOITE, [0, .43, 0], s, [.28, .05, .3]], [BOITE, [0, .55, .3], s, [.04, .3, .1], [.7, 0, 0]],
          ...[[-1, 1], [1, 1], [-1, -1], [1, -1]].map(([u, w]) => [TUBE, [u * .08, .02, w * .24 + w * .06], c, [.06, .34, .06], [w * .45, 0, 0]])]), p = pivot(sin(a) * r * .66, .5, cos(a) * r * .66, m); p.rotation.y = a + PI / 2; m.scale.setScalar(1.45); m.position.y = -.2; l.push({ p, a }); g.add(p);
      }
    }
    maneges.push({ g, l, sorte, x, z, h, a: random() * 6 }); G.add(g);
  }

  // ---------- the little train: it comes in from the edge of the map, goes round the loop, stops at the station and leaves again
  let train = null;
  {
    const W = o.v.W, H = o.v.H, bord = p => W - abs(p[0]) < 12 || H - abs(p[1]) < 12, pres = (a, b) => hypot(a[0] - b[0], a[1] - b[1]) < 2.5, long = l => l.reduce((s, p, i) => s + (i ? hypot(p[0] - l[i - 1][0], p[1] - l[i - 1][1]) : 0), 0);
    const reste = (o.v.voies || []).map(l => l.slice()); let i0 = reste.findIndex(l => bord(l[0]) || bord(l[l.length - 1])), chemin = null;
    if (i0 >= 0) { let l = reste.splice(i0, 1)[0]; if (!bord(l[0])) l.reverse(); chemin = l.slice(); for (;;) { const fin = chemin[chemin.length - 1], c = reste.map((q, i) => pres(q[0], fin) ? [long(q), i, 0] : pres(q[q.length - 1], fin) ? [long(q), i, 1] : null).filter(Boolean).sort((a, b) => b[0] - a[0])[0]; if (!c) break; const q = reste.splice(c[1], 1)[0]; if (c[2]) q.reverse(); chemin.push(...q.slice(1)); if (bord(q[q.length - 1])) break; } }
    if (chemin && long(chemin) > 60) {
      const P = chemin, cum = [0]; for (let i = 1; i < P.length; i++) cum.push(cum[i - 1] + hypot(P[i][0] - P[i - 1][0], P[i][1] - P[i - 1][1])); const L = cum[cum.length - 1];
      const a = s => { s = max(0, min(L, s)); let i = 1; while (i < P.length - 1 && cum[i] < s) i++; const k = (s - cum[i - 1]) / (cum[i] - cum[i - 1] || 1), p = P[i - 1], q = P[i]; return [p[0] + (q[0] - p[0]) * k, p[1] + (q[1] - p[1]) * k, atan2(q[0] - p[0], q[1] - p[1])]; };
      const gare = (o.v.lieux || []).find(q => q.id === 'voyages'); let arret = L / 2; if (gare) { let m = 1e9; for (let s = 0; s < L; s += 2) { const p = a(s), d = hypot(p[0] - gare.x, p[1] - gare.z); if (d < m) { m = d; arret = s; } } }
      const vert = '#2f7a4f', rouge = '#c8402f', noir = '#2b2b30', creme = '#f3ead2', or = '#e2b13c', roues = (z, r = .2) => [-1, 1].map(x => [TUBE, [x * .3, r, z], rouge, [r * 2, .08, r * 2], [0, 0, PI / 2]]);
      const loco = piece([[BOITE, [0, .34, 0], noir, [.74, .16, 2.3]], [TUBE, [0, .78, .3], vert, [.62, 1.3, .62], [PI / 2, 0, 0]], [TUBE, [0, .78, .97], noir, [.66, .08, .66], [PI / 2, 0, 0]], [BOITE, [0, .92, -.72], vert, [.8, 1.0, .8]], [BOITE, [0, 1.46, -.72], rouge, [.94, .08, .98]], [BOITE, [0, 1.02, -.31], '#bfe0ea', [.5, .3, .02]],
        [TUBE, [0, 1.3, .72], noir, [.16, .5, .16]], [CONE, [0, 1.6, .72], noir, [.3, .2, .3], [PI, 0, 0]], [BOULE, [0, 1.14, .2], or, [.26, .26, .26]], [BOULE, [0, .78, 1.03], '#fff2b0', [.18, .18, .08]], [BOITE, [0, .3, 1.2], rouge, [.8, .12, .1]], ...roues(.7), ...roues(0), ...roues(-.7, .24)]);
      const wagon = k => piece([[BOITE, [0, .34, 0], noir, [.74, .12, 2.5]], [BOITE, [0, .62, 0], [vert, rouge, '#2b6ca8'][k % 3], [.86, .46, 2.5]], [BOITE, [0, .66, 0], creme, [.74, .42, 2.3]], [BOITE, [0, 1.72, 0], creme, [.98, .07, 2.7]], [BOITE, [0, 1.77, 0], [vert, rouge, '#2b6ca8'][k % 3], [.7, .05, 2.5]],
        ...[[-1, 1], [1, 1], [-1, -1], [1, -1], [-1, 0], [1, 0]].map(([x, z]) => [TUBE, [x * .4, 1.27, z * 1.18], or, [.04, .86, .04]]), ...[-.8, 0, .8].flatMap((z, i) => [[BOITE, [0, .9, z - .25], '#9a6a3c', [.7, .06, .3]], [BOULE, [(i % 2 ? .14 : -.14), 1.32, z - .22], ['#f1c9a5', '#c68a5c', '#8a5a3c'][(i + k) % 3], [.24, .26, .24]], [BOULE, [(i % 2 ? .14 : -.14), 1.08, z - .22], ['#e2543b', '#2f8fd0', '#f0b429', '#3fa66a'][(i * 2 + k) % 4], [.3, .34, .26]]]), ...roues(.85), ...roues(-.85)]);
      const GR = 1.3, v = [loco, wagon(0), wagon(1), wagon(2)].map((m, i) => ({ m, d: (i ? 2.75 + (i - 1) * 2.95 : 0) * GR })); v.forEach(q => { q.m.visible = false; q.m.scale.setScalar(GR); G.add(q.m); });
      train = { a, L, arret, v, s: arret, vit: 0, attend: -16, dehors: 0, long: (2.75 + 2 * 2.95 + 1.4) * GR };
    }
  }
  function rouler(dt, pos) {
    const T = train; if (T.dehors > 0) { T.dehors -= dt; if (T.dehors <= 0) { T.s = -2; T.fait = 0; } else return; }
    let but = 3.4; const dArret = T.arret - T.s; if (!T.fait && dArret < 14) but = dArret > .3 ? max(.5, dArret * .3) : 0;
    if (!T.fait && dArret <= .3) { T.attend += dt; if (T.attend > 9) { T.fait = 1; T.attend = 0; } }
    for (let e = 1.5; e < 9; e += 1.5) { const p = T.a(T.s + e); if (hypot(p[0] - pos.x, p[1] - pos.z) < 1.6) but = 0; }      // somebody stands on the track: the train waits
    T.vit += max(-2.2 * dt, min(.8 * dt, but - T.vit)); T.s += T.vit * dt; if (T.s - T.long > T.L) { T.dehors = 14 + random() * 10; T.vit = 0; T.v.forEach(q => { q.m.visible = false; }); return; }
    for (const q of T.v) { const s = T.s - q.d, vu = s > 0 && s < T.L; q.m.visible = vu; if (!vu) continue; const p = T.a(s), f = T.a(s + .9), r = T.a(s - .9); q.m.position.set(p[0], haut(p[0], p[1]) + .02, p[1]); q.m.rotation.y = atan2(f[0] - r[0], f[1] - r[1]); }
  }

  o.scene.add(G);
  return {
    objet: G,
    temps(t, dt, pos) { dt = min(dt, .1); for (const b of betes) vivre(b, dt, pos); for (const m of maneges) { const pres = hypot(m.x - pos.x, m.z - pos.z) < 160; m.g.visible = pres; if (!pres) continue; m.a += dt * (m.sorte === 2 ? .8 : .42); m.g.rotation.y = m.a; for (const q of m.l) { if (m.sorte === 2) q.p.rotation.z = 0, q.p.rotation.x = -.42 - sin(t * .7 + q.a) * .05; else q.p.position.y = .5 + sin(t * 1.6 + q.a * 2) * .16; } } if (train) rouler(dt, pos); },
    etat: () => ({ betes: betes.map(b => ({ sorte: b.sorte, x: b.x, z: b.z, cap: b.cap, v: b.v, ph: b.ph, vu: b.o.visible })), maneges: maneges.map(m => ({ x: m.x, z: m.z, a: m.a, n: m.l.length, sorte: m.sorte, vu: m.g.visible })), train: train && { get attend() { return train.attend; }, set attend(v) { train.attend = v; }, s: train.s, L: train.L, arret: train.arret, vit: train.vit, dehors: train.dehors, ou: train.v[0].m.visible ? [train.v[0].m.position.x, train.v[0].m.position.z] : null } }),
    fin() { G.removeFromParent(); }
  };
}
