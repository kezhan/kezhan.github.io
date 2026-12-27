// node jeu-aeroport/verifier-air.js : l'air de « Pourquoi un avion vole ? » respecte-t-il les lois qu'on explique ?
(async () => {
  const A = await import('./air.js'); let n = 0, k = 0; const ok = (x, t) => { n++; if (!x) { k++; console.log('NON : ' + t); } };
  for (const d of [-4, 0, 5, 10, 14]) for (const c of [0, .5, 1]) for (const e of [.15, .5, 1]) {
    const w = A.aile(d, c, e), nom = [d, c, e].join('/'), p = w.pousse(); ok(Math.abs(p[1] - 2 * w.gamma) < .03 * Math.max(1, Math.abs(p[1])), nom + ' pression ≠ circulation ' + p[1] + ' ' + 2 * w.gamma); ok(Math.abs(p[0]) < .06 * Math.max(1, Math.abs(p[1])), nom + ' traînée ' + p[0]);
    const v = w.vitesse(-60, 20); ok(Math.abs(v[0] - 1) < .03 && Math.abs(v[1]) < .03, nom + ' loin ' + v);
    let div = 0; for (const [x, y] of [[-3, 1], [0, 1.6], [3, -.8], [-2.6, -.9]]) { const h = 1e-4, a = w.vitesse(x + h, y), b = w.vitesse(x - h, y), q = w.vitesse(x, y + h), r = w.vitesse(x, y - h); div = Math.max(div, Math.abs(a[0] - b[0] + q[1] - r[1]) / 2 / h); } ok(div < .01, nom + ' l’air se perd ' + div);
    for (let y = -2.5; y <= 2.5; y += .25) { const f = w.filet(-5, y); ok(f.every(q => q.every(isFinite)) && (f[f.length - 1][0] > 5 || d === 0 && c === 0 && y === 0 /* il bute pile sur le nez */), nom + ' filet ' + y + ' ' + f[f.length - 1]); }
  }
  const w = A.aile(8), r = A.course(w); console.log('course : dessus', r.dessus.t.toFixed(2), 'dessous', r.dessous.t.toFixed(2)); ok(r.dessus.t < r.dessous.t * .9, 'le dessus arrive avant');
  ok(Math.abs(A.rho(0) - 1.225) < .001 && Math.abs(A.rho(5000) - .736) < .004, 'densité ' + A.rho(5000)); ok(Math.abs(A.portance(28, 1.5) / 9810 - 1) < .02, 'à 28 m/s l’aile porte tout juste ' + A.portance(28, 1.5)); ok(Math.abs(A.portance(60, 1) / A.portance(30, 1) - 4) < 1e-9, 'quatre fois');
  console.log(n + ' contrôles, ' + k + ' échec(s)'); process.exit(k ? 1 : 0);
})();
