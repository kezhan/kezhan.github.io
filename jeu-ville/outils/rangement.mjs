#!/usr/bin/env node
/* The furniture of the room (rangement.js), checked without a screen:   node jeu-ville/outils/rangement.mjs
 * every room size has a usual arrangement where all fits ; whatever is accepted leaves each thing reachable and nothing overlapping ; the lengths are said right ; the way round the furniture never crosses a piece. Exit code 1 at the first trouble. */
import * as R from '../rangement.js';
let soucis = 0; const ok = (v, t) => { if (!v) { soucis++; console.log('  ! ' + t); } };
const SALLES = [[4, 8.8], [3, 7.2], [3.5, 8], [4.5, 10], [3, 6.4], [5, 9]];
for (const [W, L] of SALLES) {
  const xF = Math.min(.85, W - 1.6), p = R.defaut(W, L, xF); ok(p, 'no usual arrangement for a room of ' + W * 2 + ' by ' + L); if (!p) continue; ok(R.bon(p), W + ' ' + L + ': the usual arrangement does not fit'); ok(R.jouer(p).n >= 8, W + ' ' + L + ': no place to play');
  // a thousand moves at random, like a child who tries everything
  let r = 7 + W * 31 + L * 17, n = 0; const h = () => (r = (r * 16807) % 2147483647) / 2147483647;
  for (let i = 0; i < 1000; i++) { const id = R.ORDRE[Math.floor(h() * R.ORDRE.length)], avant = p.m[id]; p.m[id] = R.poser(p, id, (h() * 2 - 1) * W, -h() * L, Math.floor(h() * 4)); if (R.souci(p, id)) { p.m[id] = avant; continue; } n++;
    const B = R.ORDRE.filter(k => !R.MEUBLES[k].libre).map(k => R.boite(p, k)); ok(B.every((a, x) => B.every((b, y) => x >= y || a[2] <= b[0] + .001 || b[2] <= a[0] + .001 || a[3] <= b[1] + .001 || b[3] <= a[1] + .001)), W + ' ' + L + ': two pieces overlap after an accepted move'); ok(B.every(b => b[0] >= -W - .001 && b[2] <= W + .001 && b[1] >= -L - .001 && b[3] <= .001), W + ' ' + L + ': a piece stands in a wall'); ok(!R.acces(p).length, W + ' ' + L + ': something cannot be reached after an accepted move');
    if (i % 50 === 0) for (const q of R.points(p)) { const l = [[0, -1], ...R.chemin(p, [0, -1], [q.x, q.z]), [q.x, q.z]]; for (let k = 1; k < l.length; k++) for (let t = 0; t <= 1; t += .05) { const x = l[k - 1][0] + (l[k][0] - l[k - 1][0]) * t, z = l[k - 1][1] + (l[k][1] - l[k - 1][1]) * t; if (Math.hypot(x - q.x, z - q.z) > .25 && !R.libre(p, x, z, R.RAYON - .04)) { ok(false, W + ' ' + L + ': the way to ' + q.id + ' crosses a piece'); k = 99; break; } } } }
  ok(n > 60, W + ' ' + L + ': hardly any move is accepted (' + n + ')'); const k = R.relire(W, L, xF, JSON.parse(JSON.stringify(p.m))); ok(R.ORDRE.every(i => String(k.m[i]) === String(p.m[i])), W + ' ' + L + ': a kept arrangement is not read back as it was');
  ok(R.ORDRE.every(i => String(R.relire(W, L, xF, { lit: [99, 0, 0] }).m[i]) === String(R.defaut(W, L, xF).m[i])), 'a broken arrangement does not give way to the usual one');
}
ok(R.dit(2.8) === '1 m 40 cm' && R.dit(1.6) === '80 cm' && R.dit(8) === '4 m' && R.dit(2.1) === '1 m 5 cm', 'lengths: ' + [R.dit(2.8), R.dit(1.6), R.dit(8), R.dit(2.1)]);
{ const p = R.defaut(4, 8.8, .85), m = R.mesures(p), j = R.jouer(p); ok(m.piece === 17.6 && Math.abs(m.pris + m.reste - m.piece) < .001 && m.pour100 === Math.round(m.pris / m.piece * 100), 'areas: ' + JSON.stringify(m)); ok(j.n === j.a * j.c && j.n === 28, 'the place to play of the first room: ' + JSON.stringify(j));
  p.m.lit = [0, -1.5, 0]; ok(R.souci(p, 'lit').r === 'porte', 'a bed in front of the door is accepted'); p.m.lit = [.85, -7.3, 0]; ok(R.souci(p, 'lit').r === 'fenetre', 'a bed that bars the window is accepted'); p.m.lit = [3.2, -4.7, 0]; p.m.armoire = [.85, -8.4, 0]; ok(R.souci(p, 'armoire').r === 'lumiere', 'a wardrobe in front of the window is accepted'); p.m.armoire = [3, -8.4, 0];
  p.m.coin = [1.9, -4.7, 0]; ok((R.souci(p, 'coin') || {}).r === 'passage', 'toys that bar the way to the bed are accepted'); p.m.coin = [-.7, -8.3, 0]; p.m.coin = [.8, -4.7, 0]; p.m.bureau = [1.7, -4.7, 0]; const q = R.manque(p, 'bureau'); ok(R.souci(p, 'bureau').r === 'meuble' && q && q.sens === 'x' && Math.abs(q.place - 1.1) < .001 && Math.abs(q.manque - .3) < .001 && R.dit(q.manque) === '15 cm', 'the missing centimetres: ' + JSON.stringify(q)); }
console.log(soucis ? soucis + ' trouble(s).' : 'The room: everything fits.'); process.exit(soucis ? 1 : 0);
