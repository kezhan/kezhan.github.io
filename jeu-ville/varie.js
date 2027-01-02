/* No two shops alike. varie(id) draws a personality from the name of the shop on the map: the same shop always looks the same, two bakeries never do.
 *   const D = varie('b12')          D.murs([wall, foot]) ; D.sol(draw) the floor ; D.decor({ met, G, s, W, L, H, couleur }) lamps (not with sansLampes: the room has its own), rug, plant, garland or frieze, pictures ; D.table round or square ; D.k a number to shift the goods ; D.miroir: the furniture stands the other way round, left for right (boutiques.js)
 * Nothing here stands where one walks: what it adds is flat on the floor, high on the walls, on the ceiling, or in the place of the old plant. Without an id: the plain room, as before. */
import { THREE, toile } from '../joueurs/promenade3d.js';
const { PI, sin, cos, floor } = Math, GAI = ['#e2543b', '#f0b429', '#3f78cf', '#2f8f83', '#7a5cc4', '#f28a3c', '#e98bab', '#58a65c'];
function graine(id) { let h = 2166136261; for (const c of String(id)) h = Math.imul(h ^ c.charCodeAt(0), 16777619); h ^= h >>> 13; h = Math.imul(h, 1540483477); return ((h ^ h >>> 15) >>> 0) % 2147483646 + 1; }
function teinter(c, dh, dl) { const k = new THREE.Color(c), q = {}; k.getHSL(q); return '#' + k.setHSL((q.h + dh + 1) % 1, Math.min(.75, q.s * 1.05 + .03), Math.max(0, Math.min(.97, q.l + dl))).getHexString(); }

// what one sees in the picture frames: drawn by us, four scenes
const SCENES = [
  (g, w, h, c) => { g.fillStyle = '#cfe8fb'; g.fillRect(0, 0, w, h); g.fillStyle = c[0]; g.beginPath(); g.arc(w * .72, h * .3, h * .15, 0, 7); g.fill(); g.fillStyle = '#4f9a86'; g.beginPath(); g.moveTo(0, h * .8); g.lineTo(w * .3, h * .35); g.lineTo(w * .55, h * .75); g.lineTo(w * .75, h * .5); g.lineTo(w, h * .8); g.lineTo(w, h); g.lineTo(0, h); g.fill(); },
  (g, w, h, c) => { g.fillStyle = '#fff3d6'; g.fillRect(0, 0, w, h); g.fillStyle = '#3f8fc0'; g.fillRect(0, h * .62, w, h); g.fillStyle = c[1]; g.beginPath(); g.moveTo(w * .25, h * .62); g.lineTo(w * .75, h * .62); g.lineTo(w * .64, h * .78); g.lineTo(w * .34, h * .78); g.fill(); g.fillStyle = c[0]; g.beginPath(); g.moveTo(w * .5, h * .14); g.lineTo(w * .5, h * .58); g.lineTo(w * .74, h * .58); g.fill(); },
  (g, w, h, c) => { g.fillStyle = '#fdf1ea'; g.fillRect(0, 0, w, h); g.fillStyle = c[1]; g.beginPath(); g.moveTo(w * .38, h * .6); g.lineTo(w * .62, h * .6); g.lineTo(w * .57, h * .92); g.lineTo(w * .43, h * .92); g.fill(); for (let i = 0; i < 5; i++) { const x = w * (.3 + i * .1), y = h * (.3 + (i % 2) * .1); g.strokeStyle = '#3f8a44'; g.lineWidth = 6; g.beginPath(); g.moveTo(w * .5, h * .62); g.lineTo(x, y); g.stroke(); g.fillStyle = c[i % 2 ? 0 : 2]; g.beginPath(); g.arc(x, y, h * .08, 0, 7); g.fill(); } },
  (g, w, h, c) => { g.fillStyle = '#fffaf0'; g.fillRect(0, 0, w, h); [[.3, .35, .2, 0], [.62, .5, .26, 1], [.42, .72, .15, 2]].forEach(([x, y, r, i]) => { g.fillStyle = c[i]; g.globalAlpha = .85; g.beginPath(); g.arc(w * x, h * y, h * r, 0, 7); g.fill(); }); g.globalAlpha = 1; }];
// other floors, in the two colours of the room
const SOLS2 = [
  (g, n, a, b) => { g.fillStyle = a; g.fillRect(0, 0, 2 * n, 2 * n); g.fillStyle = b; for (let i = 0; i <= 4; i++) for (let j = 0; j <= 4; j++) { const x = i * n / 2, y = j * n / 2; g.beginPath(); g.moveTo(x - 16, y); g.lineTo(x, y - 16); g.lineTo(x + 16, y); g.lineTo(x, y + 16); g.fill(); } g.strokeStyle = 'rgba(40,25,10,.13)'; g.lineWidth = 2; for (let i = 0; i < 4; i++) { g.strokeRect(i * n / 2, -4, n / 2, 9 * n); g.strokeRect(-4, i * n / 2, 9 * n, n / 2); } },
  (g, n, a, b) => { const l = n / 4; for (let i = 0; i < 8; i++) for (let j = 0; j < 8; j++) { g.fillStyle = (i + j) % 4 < 2 ? a : b; g.fillRect(i * l, j * l, l, l); } g.strokeStyle = 'rgba(40,25,10,.12)'; g.lineWidth = 2; for (let i = 0; i < 8; i++) { g.strokeRect(i * l, -4, l, 9 * n); g.strokeRect(-4, i * l, 9 * n, l); } },
  (g, n, a, b) => { const h = n / 4; for (let r = 0; r < 8; r++) { g.fillStyle = r % 2 ? a : teinter(a, 0, -.035); g.fillRect(0, r * h, 2 * n, h); g.fillStyle = 'rgba(60,30,10,.22)'; g.fillRect(0, r * h, 2 * n, 2); g.fillRect((r * 3 % 5) * n * .4, r * h, 2, h); } g.fillStyle = b; }];

export function varie(id) {
  if (id === undefined || id === null) return null;
  let g0 = graine(id); const al = () => (g0 = g0 * 48271 % 2147483647) / 2147483647, n = k => floor(al() * k) % k; for (let i = 0; i < 4; i++) al();
  const dh = (al() - .5) * .16, dl = (al() - .5) * .07, sol = n(4), lampe = n(4), tapis = n(4), plante = n(4), haut = n(3), vif = [n(8), n(8), n(8)], scenes = [n(4), n(4)], carree = n(2) === 1, k = n(5), miroir = n(2) === 1; if (vif[1] === vif[0]) vif[1] = (vif[0] + 3) % 8; if (vif[2] === vif[1] || vif[2] === vif[0]) vif[2] = (vif[1] + 2) % 8; if (vif[2] === vif[0]) vif[2] = (vif[2] + 1) % 8; if (scenes[1] === scenes[0]) scenes[1] = (scenes[0] + 1) % 4;
  const C = vif.map(i => GAI[i]);
  return { k, miroir, table: carree ? 'carree' : 'ronde', signe: [dh.toFixed(3), sol, lampe, tapis, plante, haut, vif.join(''), scenes.join(''), miroir ? 'm' : ''].join('|'),
    murs: m => [teinter(m[0], dh, dl), teinter(m[1], dh, dl)],
    sol: (dessin, a, b) => sol === 0 ? dessin : (g, q) => SOLS2[sol - 1](g, q, a, b),
    decor({ met, G, s, W, L, H, couleur, sansLampes }) {
      // the lamps: cones, paper balls, a rail of small ones, wide bells
      const lampes = lampe === 2 ? [-1.5, -2.6, -3.7, -4.8, -5.9].map(z => [0, z]) : [[-1.9, -2.8], [1.9, -2.8], [-2.3, -5.6]]; if (lampe === 2 && !sansLampes) met(G.b(.05, .05, 5), '#33384a', 0, H - .25, -3.7);
      if (!sansLampes) lampes.forEach(([x, z], i) => { const fil = lampe === 2 ? .45 : 1; met(G.c(.012, .012, fil, 5), '#33384a', x, H - fil / 2, z); const y = H - fil;
        if (lampe === 0) { met(G.k(.34, .26, 20), couleur, x, y - .05, z); met(G.s(.11), '#fff3c4', x, y - .2, z); } else if (lampe === 1) { met(G.s(.3), ['#fff6dc', C[0], '#fff6dc'][i % 3], x, y - .28, z); [-.12, 0, .12].forEach(d => met(G.t(.29, .008, 20), '#e6d6b0', x, y - .28 + d, z, PI / 2)); } else if (lampe === 2) { met(G.c(.05, .13, .2, 14), C[i % 3], x, y - .1, z); met(G.s(.075), '#fff3c4', x, y - .2, z); } else { met(G.c(.1, .46, .2, 24), C[1], x, y - .1, z); met(G.s(.12), '#fff3c4', x, y - .2, z); } });
      // a rug at the door
      if (tapis) { const t = new THREE.Mesh(tapis === 1 ? new THREE.CircleGeometry(.85, 32) : new THREE.PlaneGeometry(2.1, 1.25), new THREE.MeshLambertMaterial({ map: toile(256, 256, (g, w, h) => { g.fillStyle = C[0]; g.fillRect(0, 0, w, h); if (tapis === 1) [110, 80, 48, 20].forEach((r, i) => { g.fillStyle = [C[1], '#fff6e4', C[2], C[0]][i]; g.beginPath(); g.arc(w / 2, h / 2, r, 0, 7); g.fill(); }); else if (tapis === 2) for (let i = 0; i < 8; i++) { g.fillStyle = [C[0], '#fff6e4', C[1], C[2]][i % 4]; g.fillRect(i * w / 8, 0, w / 8, h); } else { g.strokeStyle = '#fff6e4'; g.lineWidth = 12; g.strokeRect(18, 18, w - 36, h - 36); g.fillStyle = C[1]; for (let i = 0; i < 3; i++) { const x = w * (.27 + i * .23); g.beginPath(); g.moveTo(x - 24, h / 2); g.lineTo(x, h / 2 - 50); g.lineTo(x + 24, h / 2); g.lineTo(x, h / 2 + 50); g.fill(); } } }) })); t.rotation.x = -PI / 2; t.position.set(-.2, .012, -1.75); s.add(t); }
      // in the corner of the door, where the old plant stood: a bush, a cactus, tall leaves, an umbrella stand
      const X = 1.5, Z = -.9, pot = (a, b, h, c) => met(G.c(a, b, h, 18), c, X, h / 2, Z);
      if (plante === 0) { pot(.26, .2, .42, C[2]); for (let i = 0; i < 7; i++) met(G.s(.17, .5, 1.9, .3), ['#4f9a4a', '#5fae52', '#3f8a44'][i % 3], X + cos(i * .9) * .14, .75 + i % 3 * .1, Z + sin(i * .9) * .14, sin(i * .9) * .5, -i * .9, -cos(i * .9) * .5); }
      else if (plante === 1) { pot(.24, .19, .34, '#c8703f'); met(G.s(.15, 1, 2.3, 1), '#4f9a5a', X, .66, Z); met(G.s(.08, 1, 1.7, 1), '#5aa864', X + .2, .74, Z); met(G.s(.07, 1, 1.5, 1), '#5aa864', X - .18, .64, Z); met(G.s(.05), '#e98bab', X, 1.02, Z); }
      else if (plante === 2) { pot(.2, .16, .5, C[1]); for (let i = 0; i < 6; i++) met(G.s(.3, .16, 1.5, .05), i % 2 ? '#3f8a55' : '#58a865', X + cos(i * 1.05) * .12, .95 + i % 2 * .16, Z + sin(i * 1.05) * .12, sin(i * 1.05) * .34, 0, -cos(i * 1.05) * .34); }
      else { pot(.2, .18, .56, '#4a5570'); [0, 1, 2].forEach(i => { met(G.c(.045, .012, .7, 10), C[i], X + (i - 1) * .09, .6, Z, 0, 0, (i - 1) * -.16); met(G.t(.05, .014, 12), '#8a5c33', X + (i - 1) * .15, 1, Z); }); }
      // high on the walls: a garland, a painted frieze, or nothing ; and two pictures
      if (haut === 0) for (const q of [-1, 1]) for (let i = 0; i < 12; i++) met(G.b(.02, .24, .24), C[i % 3], q * (W - .04), 3.72 - sin(i % 6 / 5 * PI) * .16, -1 - i * .6, PI / 4);
      if (haut === 1) for (const q of [-1, 1]) { met(G.b(.02, .3, L), '#fffaf0', q * (W - .02), 3.62, -L / 2); for (let i = 0; i < 15; i++) met(G.b(.02, .17, .17), C[i % 3], q * (W - .035), 3.62, -.7 - i * .58, i % 2 ? PI / 4 : 0); }
      [-1, 1].forEach((q, i) => { const m = new THREE.Mesh(new THREE.PlaneGeometry(.72, .54), new THREE.MeshBasicMaterial({ map: toile(256, 192, (g, w, h) => SCENES[scenes[i]](g, w, h, C)) })); m.position.set(q * (W - .07), 3.05, -1.05); m.rotation.y = -q * PI / 2; s.add(m); met(G.b(.05, .64, .82), ['#8a5c33', '#fffaf0', '#33384a'][k % 3], q * (W - .03), 3.05, -1.05); });
    } };
}
