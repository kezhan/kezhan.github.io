import { THREE, V, promenade } from '../joueurs/promenade3d.js?v=6';
import { campus, SOLEIL } from './campus3d.js?v=1';
const { max, min, hypot } = Math;
const LIEUX = { balancoire: [1.1, 121.1], glisse: [15.2, 125.4] };
export { V };
export async function ouvrir(cv, joueur, calme, dire) {
  let C = null; const signes = {}, P = await promenade(cv, joueur, calme, dire, async o => {
    C = await campus({ calme, scene: o.scene }); const { sol, carte, toit } = C; for (const k in LIEUX) signes[k] = V(LIEUX[k][0], sol(...LIEUX[k]), LIEUX[k][1]); const libre = (x, z) => carte.sorte(x, z) > 0, depart = V(-84, 0, 143); depart.y = sol(depart.x, depart.z); let bon = [depart.x, depart.z];
    return { signes, depart, objets: C.objets, brume: [130, 620], lumieres: false, lumiere: SOLEIL, jour: [2.4, 1.5], lacet: -.6, tangage: .2, premiere: { oeil: V(-160, 120, 300), regard: V(-70, 0, 100) }, ombre: { cadre: {}, distance: 300, centre: V(0, 0, 0) }, sol,
      chemin: (a, b) => carte.route(a[0], a[1], b[0], b[1]), borner: q => { if (!libre(q.x, q.z)) { const p = carte.proche(q.x, q.z); if (p) { q.x = p[0]; q.z = p[1]; } } },
      obstacles: (q, dx, dz, p) => { if (libre(q.x, q.z)) return; const x = q.x - dx * p, z = q.z - dz * p; if (libre(q.x, z)) q.z = z; else if (libre(x, q.z)) q.x = x; else { q.x = x; q.z = z; } },
      tenirCamera: (o, p) => { const a = p.x, b = p.y + 1.3, c = p.z, n = 16; for (let i = 1; i <= n; i++) { const k = i / n, x = a + (o.x - a) * k, y = b + (o.y - b) * k, z = c + (o.z - c) * k; if (toit(x, z) > y - .2) { const j = max(.12, (i - 1.6) / n); o.set(a + (o.x - a) * j, b + (o.y - b) * j + .25, c + (o.z - c) * j); return; } } },
      anime: (t, dt) => { if (P) C.anime(t, dt, P.ou(), max(0, P.oeil() - 12)); else C.anime(t, dt, depart, 60); } };
  });
  return Object.assign({}, P, { C });
}
