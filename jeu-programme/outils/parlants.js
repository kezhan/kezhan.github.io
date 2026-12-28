#!/usr/bin/env node
/* node jeu-programme/outils/parlants.js [--captures=DOSSIER] : les gestes de parlants.css, au vrai doigt (touchers du navigateur), à cinq tailles.
 * Relier : on tire tous les fils, dans les deux sens, et c'est juste ; toucher puis toucher marche aussi ; un fil lâché à côté ne relie rien.
 * Ranger et trier : on glisse chaque étiquette dans son casier ; le signe reprend la dernière. L'ordre a son escalier ou sa frise. Chaque signe a son nom. */
'use strict';
const fs = require('fs'), path = require('path'), TOUS = require('../../outils-jeux/tous.js'), D = (process.argv.find(a => a.startsWith('--captures=')) || '').slice(11);
const T = [[360, 640], [390, 844], [844, 390], [768, 1024], [1024, 768]], CLASSES = ['fr-cp-francais', 'fr-gs-maths', 'fr-ce1-sciences', 'fr-ce1-maths', 'fr-cm1-histgeo', 'fr-cm2-francais'];
let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } };
(async () => {
  if (D) fs.mkdirSync(D, { recursive: true }); const s = await TOUS.serveur(), nav = await require('playwright').chromium.launch(), file = T.flatMap(t => CLASSES.map(c => [t, c]));
  await Promise.all([0, 1, 2].map(async () => { let x; while ((x = file.shift())) {
    const [[w, h], c] = x, cx = await nav.newContext({ viewport: { width: w, height: h }, hasTouch: true, isMobile: true, reducedMotion: 'reduce' }), p = await cx.newPage(), cdp = await cx.newCDPSession(p); p.setDefaultTimeout(4000); p.on('pageerror', e => ok(false, c + ' ' + e.message));
    await p.goto('http://127.0.0.1:' + s.address().port + '/jeu-programme/?presse&classe=' + c); await p.waitForFunction(() => window.Cahier); await p.evaluate(() => document.fonts.ready);
    const L = await p.evaluate(() => { const vus = {}, r = []; Cahier.lignes().forEach(l => [0, 2, 4].forEach(k => { Cahier.commencer(l.cle); Cahier.passer(k); const t = Cahier.question().type; if (/^(relier|ranger|tri|ordre)$/.test(t) && (vus[t] = (vus[t] || 0) + 1) < 3) r.push([l.cle, k, t]); })); return r; });
    const milieu = async q => { const l = p.locator(q).first(); await l.scrollIntoViewIfNeeded(); const b = await l.boundingBox(); return [b.x + b.width / 2, b.y + b.height / 2]; }, doigt = (t, a) => cdp.send('Input.dispatchTouchEvent', { type: t, touchPoints: a ? [{ x: a[0], y: a[1] }] : [] });
    const glisser = async (qa, qb, photo) => { const a = await milieu(qa), b = typeof qb === 'string' ? await milieu(qb) : qb; await doigt('touchStart', a); for (let i = 1; i <= 6; i++) { await doigt('touchMove', [a[0] + (b[0] - a[0]) * i / 6, a[1] + (b[1] - a[1]) * i / 6]); if (photo && i === 4) await p.screenshot({ path: photo }); } await doigt('touchEnd'); await p.waitForTimeout(30); };
    for (const [cle, k, type] of L) {
      const poser = () => p.evaluate(([a, b, t]) => { let q, i = 0; do { Cahier.commencer(a); Cahier.passer(b); q = Cahier.question(); } while (q.type !== t && ++i < 40); return { type: q.type, dit: q.dit, bon: q.bon, items: (q.items || []).map(o => o.b) }; }, [cle, k, type]), t = w + 'x' + h + ' ' + cle + ' ' + k + ' : ', juste = () => p.evaluate(() => document.querySelector('#aide').className === 'bien'), lies = () => p.locator('.relier > svg path:not(.bout)').count();
      let q = await poser(); await p.waitForTimeout(60);
      if (q.type === 'relier') {
        await glisser('[data-k=g0]', [w / 2, 4]); ok(await lies() === 0, t + 'un fil lâché à côté ne relie rien');
        for (let i = 0; i < q.bon.length; i++) { const a = '[data-k=g' + i + ']', b = '[data-k=d' + q.bon[i] + ']'; await glisser(i % 2 ? b : a, i % 2 ? a : b, D && i === 0 ? path.join(D, 'fil-' + cle.replace('/', '-') + k + '-' + w + '.png') : ''); ok(await lies() === i + 1, t + 'le fil ' + (i + 1) + ' tiré au doigt est noué'); }
        await p.tap('#ok'); await p.waitForTimeout(60); ok(await juste(), t + 'tous les fils tirés : juste');
        q = await poser(); await p.waitForTimeout(60); await p.tap('[data-k=g0]'); await p.tap('[data-k=d' + q.bon[0] + ']'); ok(await lies() === 1, t + 'toucher puis toucher relie toujours');
      } else if (q.type === 'ordre') {
        const e = await p.evaluate(() => { const z = document.querySelector('.places'); return [z.className, getComputedStyle(z.lastElementChild, '::after').content]; });
        if (/(lettres|epeler)/.test(e[0]) || !/suivi (monte|descend|frisee)/.test(e[0])) ok(/Écris|mot/.test(q.dit), t + 'l’ordre se voit (' + e[0] + ')'); else ok(e[1] !== 'none', t + 'les marches sont numérotées');
      } else {
        const rangees = () => p.evaluate(() => document.querySelectorAll('.boites button > span').length), avant = await rangees(); ok(!!await p.getAttribute('.signe', 'aria-label') && await p.isDisabled('.signe'), t + 'le signe a un nom, et dort au départ');
        await glisser('.etiquette', '.boites [data-k="' + q.items[0] + '"]', D ? path.join(D, 'casier-' + cle.replace('/', '-') + k + '-' + w + '.png') : ''); const un = await p.isDisabled('.signe'); ok(!un, t + 'l’étiquette glissée est rangée'); await p.tap('.signe'); ok(await p.isDisabled('.signe') && await rangees() === avant, t + 'le signe la reprend');
        for (let i = 0; i < q.items.length; i++) { const b = '.boites [data-k="' + q.items[i] + '"]'; if (i % 2) await p.tap(b); else await glisser('.etiquette', b); }
        await p.tap('#ok'); await p.waitForTimeout(60); ok(await juste(), t + 'glissées ou touchées, toutes rangées : juste');
      }
    }
    await cx.close();
  } }));
  console.log(n + ' contrôles, ' + ko + ' échec(s).'); await nav.close(); s.close(); process.exit(ko ? 1 : 0);
})();
