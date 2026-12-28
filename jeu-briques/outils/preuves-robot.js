// Les réponses du robot en briques (lois-robot.js), refaites avec un autre robot, écrit autrement (il marche en nombres complexes, et les répétitions sont écrites en toutes lettres). verifier.js l'appelle : preuvesRobot(ok).
// Ce qui est prouvé : où le robot s'arrête ; qu'une seule brique répare chaque rangée fausse ; que nulle rangée plus courte ne fait le même chemin (toutes sont essayées).
'use strict';
module.exports = ok => {
  const L = global.LoisRobot, S = global.Essais && global.Essais.robot; let g = 11; const h = () => { g = (g * 1103515245 + 12345) % 2147483648; return g / 2147483648; };
  // l'autre robot : la rangée devient un mot, sans rouge ni blanche ; une direction est un nombre complexe
  const plat = p => { let s = ' ' + p.join(' ') + ' '; for (let m; (m = s.match(/R(\d) ([^RF]*)F/));) s = s.replace(m[0], m[2].repeat(+m[1])); return s.split(' ').filter(Boolean); };
  const marche = (m, p) => { const libre = z => z[0] >= 0 && z[1] >= 0 && z[0] < m.w && z[1] < m.h && !(m.murs || []).some(c => c[0] === z[0] && c[1] === z[1]); let z = [m.x, m.y], v = [[0, -1], [1, 0], [0, 1], [-1, 0]][m.d], T = [z.join()], chocs = 0; const plus = () => [z[0] + v[0], z[1] + v[1]], va = () => { z = plus(); T.push(z.join()); };
    for (const o of plat(p)) { if (o === 'D') v = [-v[1], v[0]]; else if (o === 'G') v = [v[1], -v[0]]; else if (o === 'J') while (libre(plus())) va(); else if (o === 'C' && !libre(plus())) v = [-v[1], v[0]]; else if (libre(plus())) va(); else chocs++; } return { z, v, T, chocs }; };
  const pareil = (m, p, ou) => { const a = marche(m, p), b = L.fin(m, p); return ok(a.z.join() === [b.x, b.y].join() && a.v.join() === L.DIRS[b.d].join() && a.T.join('|') === L.cases(m, p).join('|') && a.chocs === L.jouer(m, p).filter(e => e.boum).length, ou + ' : les deux robots sont d’accord ' + p.join('')); };
  for (let i = 0; i < 1500; i++) { const p = []; while (p.length < 7) { const r = h(); if (r < 0.12) p.push('R' + (2 + Math.floor(h() * 4)), 'A', 'DGCA'[Math.floor(h() * 4)], 'F'); else p.push('AADGCJ'[Math.floor(h() * 6)]); } const m = { w: 5, h: 4, x: Math.floor(h() * 5), y: Math.floor(h() * 4), d: Math.floor(h() * 4), murs: [] }, c = [Math.floor(h() * 5), Math.floor(h() * 4)]; if (c[0] !== m.x || c[1] !== m.y) m.murs.push(c); pareil(m, p, 'au hasard'); }

  /* ---------- deviner ---------- */
  for (const niv of [0, 1, 2]) for (const genre of ['droit', 'libre', 'boum']) { const vus = new Set(); for (let i = 0; i < 300; i++) { const s = L.devine(niv, genre, h), t = niv + ' ' + genre; if (!s) { ok(false, t + ' : rien trouvé'); break; } pareil(s.m, s.p, t); const r = marche(s.m, s.p); ok(L.valide(s.p) && s.p.length <= 10, t + ' : rangée lisible ' + s.p.join('')); ok((r.chocs > 0) === (genre === 'boum'), t + ' : ' + r.chocs + ' choc(s)'); ok(r.z.join() !== [s.m.x, s.m.y].join(), t + ' : il part'); if (genre === 'boum') ok(marche({ ...s.m, murs: [] }, s.p).z.join() !== r.z.join() || r.chocs > 0, t + ' : le coussin compte'); if (!niv) ok(!s.p.some(o => o === 'G' || /R/.test(o)), 'petits : deux couleurs'); vus.add(JSON.stringify(s)); } ok(vus.size > (genre === 'droit' ? 20 : 80), niv + ' ' + genre + ' : ' + vus.size + ' tapis différents sur 300'); }

  /* ---------- réparer : on change chaque brique, par chaque autre brique ---------- */
  const place = {}; for (const niv of [0, 1, 2]) for (let i = 0; i < 300; i++) { const s = L.bug(niv, h); if (!s) { ok(false, 'bug ' + niv + ' : rien trouvé'); break; } const but = s.m.but.join(), bonnes = []; ok(marche(s.m, s.p).z.join() !== but, 'la rangée fausse rate l’étoile'); s.p.forEach((b, k) => { const A = /^R/.test(b) ? ['R2', 'R3', 'R4'] : b === 'F' ? [] : niv ? ['A', 'D', 'G'] : ['A', 'D']; A.forEach(o => { if (o === b) return; const q = s.p.slice(); q[k] = o; if (marche(s.m, q).z.join() === but) bonnes.push(k + o); }); }); ok(bonnes.length === 1 && bonnes[0] === s.i + s.o, 'bug ' + niv + ' ' + s.p.join('') + ' : une seule réparation ' + bonnes); place[s.i] = 1; }
  ok(Object.keys(place).length >= 5, 'la brique fausse n’est pas toujours à la même place');

  /* ---------- raccourcir : toutes les rangées, de la plus courte à la plus longue ---------- */
  // une rangée est une suite d'ordres et de blocs « rouge … blanche » (deux briques de plus). On n'écrit que ce qui suit le chemin : un pas de travers, et l'on abandonne
  const plusCourte = (m, but, max) => {
    const N = but.length - 1; let essais = 0;
    const un = (e, o) => { if (o === 'D') return { ...e, v: [-e.v[1], e.v[0]] }; if (o === 'G') return { ...e, v: [e.v[1], -e.v[0]] }; const z = [e.z[0] + e.v[0], e.z[1] + e.v[1]]; return z.join() === but[e.k + 1] ? { v: e.v, z, k: e.k + 1 } : null; };
    const corps = []; (function ecrire(c) { if (c.length) corps.push(c); if (c.length < max - 2) for (const o of 'ADG') ecrire(c + o); })('');
    let vue = [{ v: [[0, -1], [1, 0], [0, 1], [-1, 0]][m.d], z: [m.x, m.y], k: 0 }], par = [vue]; const cle = e => e.v + '|' + e.k;
    for (let n = 1; n <= max; n++) { const M = new Map(); par[n - 1].forEach(e => { for (const o of 'ADG') { essais++; const f = un(e, o); if (f) M.set(cle(f), f); } });
      corps.forEach(c => { const av = n - c.length - 2; if (av < 0) return; par[av].forEach(e => { let f = e; for (let r = 1; r <= 9 && f; r++) { for (const o of c) { essais++; f = f && un(f, o); } if (f && r > 1) M.set(cle(f), f); } }); });
      par[n] = [...M.values()]; if (par[n].some(e => e.k === N)) return [n, essais]; } return [Infinity, essais]; };
  Object.entries(L.COURTS).forEach(([k, c]) => { const T = marche(c.m, c.p).T; ok(marche(c.m, c.p).chocs === 0, k + ' : jamais dans le bord'); const [n, e] = plusCourte(c.m, T, c.mini); ok(n === c.mini, k + ' : ' + c.p.length + ' briques, ' + c.mini + ' au moins ; trouvé ' + n + ' après ' + e + ' essais');
    const bloc = c.p.slice(0, c.motif), tours = (c.p.length + (c.presque || 0)) / c.motif, court = ['R' + tours, ...bloc, 'F']; ok(court.length === c.mini && marche(c.m, court).T.join('|') === T.join('|'), k + ' : le modèle montré fait bien ce chemin ' + court.join('')); });
  ok(Object.values(L.COURTS).some(c => c.presque), 'un chemin que l’on arrondit, comme 10 × 8 moins 8');

  /* ---------- le tapis de la vraie rangée ---------- */
  for (let i = 0; i < 400; i++) { const p = []; while (p.length < 14) p.push('AADG'[Math.floor(h() * 4)]); const m = L.tapisPour(p); ok(marche(m, p).chocs === 0 && m.w >= 4 && m.h >= 4, 'la rangée recopiée ne touche jamais le bord'); }
  ok(L.valide(['R3', 'A', 'F']) && ![['R3'], ['F'], ['R3', 'F'], ['R2', 'A'], ['R2', 'A', 'R2', 'A', 'F', 'F']].some(L.valide), 'une rouge a sa blanche');

  /* ---------- deux moteurs : on fait rouler les deux roues, mille petits pas ---------- */
  [[1, 1], [1, 0], [0, 1], [1, -1], [-1, 1], [-1, -1], [0, 0]].forEach(([a, b]) => { let x = 0, y = 0, t = 0; for (let i = 0; i < 1000; i++) { const v = (a + b) / 2 / 1000, w = (a - b) / 1000; x += v * Math.sin(t); y += v * Math.cos(t); t += w; } const r = Math.abs(t) < 1e-9 ? y > 1e-9 ? 'devant' : y < -1e-9 ? 'derriere' : 'rien' : Math.hypot(x, y) < 1e-9 ? 'place' : t > 0 ? 'droite' : 'gauche'; ok(L.moteurs(a, b) === r, 'moteurs ' + a + ' et ' + b + ' : ' + r); });
  if (S) S.preuves(ok, { marche, plat });
};
