#!/usr/bin/env node
/* node jeu-programme/outils/tient.js [--classe=fr-cm1-francais] [--tirages=1] : sur un téléphone, une question à relier, ranger, trier, mettre dans l'ordre ou poser sur la frise tient dans l'écran
 * du début jusqu'au bouton « Vérifier », toutes les étiquettes posées. Toutes les classes, quatre tailles, hasard fixe ; une demi-minute par tirage. Code de sortie 1 au moindre défilement. */
'use strict';
const fs = require('fs'), path = require('path'), TOUS = require('../../outils-jeux/tous.js'), opt = (n, d) => (process.argv.find(a => a.startsWith('--' + n + '=')) || '=' + d).split('=')[1];
const TAILLES = [[390, 844], [360, 640], [844, 390], [667, 375]], TIRAGES = +opt('tirages', 1), CLASSE = opt('classe', '');
// dans la page : répondre juste, un toucher après l'autre, et retenir ce qui dépasse
async function remplir(T) {
  const D = document.documentElement, l = [], souffle = () => new Promise(r => { const c = new MessageChannel(); c.port1.onmessage = () => r(); c.port2.postMessage(0); }); let n = 0, vues = 0;
  for (const x of Cahier.lignes()) for (let d = 0; d < T; d++) for (let i = 0; i < 5; i++) {
    __graine(1000 + d * 77 + i * 13 + ++n * 7); Cahier.commencer(x.cle); if (i) Cahier.passer(i); const q = Cahier.question(); if (!/^(ranger|ordre|frise|relier|tri)$/.test(q.type)) continue;
    let g = 0; while (!Cahier.etat().pret && g++ < 300) await souffle(); const trop = () => Math.max(D.scrollHeight - D.clientHeight, D.scrollWidth - D.clientWidth); let m = trop(), perdu = 0; vues++;
    const suite = q.type === 'ordre' ? q.bon.map(k => '.reserve [data-k="' + k + '"]') : q.type === 'relier' ? q.bon.flatMap((b, a) => ['[data-k="g' + a + '"]', '[data-k="d' + b + '"]']) : q.items.map(o => '[data-k="' + o.b + '"]');
    for (const k of suite) { const b = document.querySelector('#scene ' + k); if (b) b.click(); else perdu++; await souffle(); m = Math.max(m, trop()); }
    const cible = [...document.querySelectorAll('#scene button')].some(b => { const r = b.getBoundingClientRect(); return !b.disabled && r.width && Math.min(r.width, r.height) < 43.5; });
    if (m > 1 || perdu || cible || document.querySelector('#ok').disabled) l.push(innerWidth + 'x' + innerHeight + ' ' + x.cle + ' ' + i + ' (' + q.type + ') : ' + (m > 1 ? 'défile de ' + m + ' px' : cible ? 'une cible de moins de 44 px' : 'une étiquette ne se pose pas'));
  }
  return [vues, l];
}
(async () => {
  const s = await TOUS.serveur(), nav = await require('playwright').chromium.launch(), t0 = Date.now(), maux = new Set(), file = fs.readdirSync(path.join(__dirname, '../programmes')).map(f => f.replace(/\.js$/, '')).filter(c => !CLASSE || c === CLASSE).flatMap(c => TAILLES.map(t => [c, t])); let vues = 0;
  await Promise.all([0, 1, 2].map(async () => { let x; while ((x = file.shift())) {
    const [c, t] = x, p = await nav.newPage({ viewport: { width: t[0], height: t[1] } }); p.on('pageerror', e => maux.add(c + ' : ' + e.message));
    await p.addInitScript(() => { let g = 1; window.__graine = x => { g = x; }; Math.random = () => { g = g * 16807 % 2147483647; return g / 2147483647; }; const st = window.setTimeout; window.setTimeout = (f, m, ...a) => st(f, m <= 400 ? 0 : m, ...a); });
    await p.goto('http://127.0.0.1:' + s.address().port + '/jeu-programme/?presse&classe=' + c); await p.waitForFunction(() => window.Cahier); await p.evaluate(() => document.fonts.ready);
    const r = await p.evaluate(remplir, TIRAGES); vues += r[0]; r[1].forEach(m => maux.add(m)); await p.close();
  } }));
  await nav.close(); s.close(); maux.forEach(m => console.log('✗ ' + m)); console.log(vues + ' questions remplies, ' + maux.size + ' échec(s), ' + Math.round((Date.now() - t0) / 1000) + ' s'); process.exit(maux.size ? 1 : 0);
})();
