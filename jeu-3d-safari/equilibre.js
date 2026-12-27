// Un modèle très simple de la savane : l'herbe pousse, les zèbres la mangent, les lions mangent les zèbres. Un pas = un dixième d'année.
// node jeu-3d-safari/equilibre.js : vérifie que le modèle raconte ce que la page dit.
(function (g) {
  'use strict';
  const M = { depart: () => ({ h: .6, z: 20, l: 7, an: 0 }),
    pas: (e, d) => { const mange = e.z * e.h / (e.h + .45), chasse = e.l * e.z / (e.z + 14); e.h = Math.max(.02, Math.min(1, e.h + d * (1.1 * e.h * (1 - e.h) - .0224 * mange))); e.z = Math.max(0, e.z + d * (.95 * mange - .335 * e.z - .994 * chasse)); if (e.z < .5) e.z = 0; e.l = Math.max(0, e.l + d * (.30 * chasse - .1765 * e.l)); if (e.l < .5) e.l = 0; e.an += d; return e; },
    vivre: (e, ans) => { for (let i = 0; i < ans * 10; i++) M.pas(e, .1); return e; } };
  if (typeof module !== 'undefined') { module.exports = M; if (require.main === module) { let ko = 0, n = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } }, f = e => [e.h.toFixed(2), e.z.toFixed(1), e.l.toFixed(1)].join(' ');
    let e = M.vivre(M.depart(), 60); console.log('60 ans', f(e)); ok(e.z > 14 && e.z < 27 && e.l > 5 && e.l < 9 && e.h > .5, 'avec les lions, tout tient');
    e = M.depart(); e.l = 0; let mz = 0, mh = 1; const l = []; for (let a = 0; a < 40; a++) { M.vivre(e, 1); mz = Math.max(mz, e.z); mh = Math.min(mh, e.h); if (a % 3 === 0) l.push(f(e)); } console.log('sans lions', l.join(' | ')); ok(mz > 38, 'sans lions, deux fois plus de zèbres : ' + mz); ok(mh < .25, 'l’herbe s’use : ' + mh); ok(e.z < mz * .8, 'puis des zèbres meurent de faim');
    e = M.depart(); e.l = 14; M.vivre(e, 4); console.log('trop de lions', f(e)); ok(e.z < 12, 'trop de lions, moins de zèbres'); e = M.depart(); e.z = 0; M.vivre(e, 25); ok(e.l === 0 && e.h > .95, 'sans zèbres, plus de lions, et de l’herbe partout'); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0); } } else g.Equilibre = M;
})(typeof window === 'undefined' ? null : window);
