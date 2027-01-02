#!/usr/bin/env node
/* The small stories of the restaurant (ticket GR76, point 4), played in the game: jeu-ville/histoires-table.js.
 *   node jeu-ville/outils/histoires-table.js [--captures folder] [--ages 5,9] [--taille 1180x820] [--langue en]
 * What it checks: the counter of the restaurant offers a story ; each visit gives the next of the four ; a wrong answer is explained, greyed, and blocks nothing ; the right one ends the story ;
 * the two legends are told as legends (« on raconte », « légende », « preuve ») ; the card stays on screen ; « Continuer » goes back to the counter ; nothing leaves the device. */
const path = require('path'), arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : process.argv[i + 1]; };
const URL0 = arg('url', (process.env.SITE || 'http://localhost:8123') + '/jeu-ville/'), CAPT = arg('captures', ''), [LW, LH] = arg('taille', '1180x820').split('x').map(Number), LANGUE = arg('langue', ''), AGES = arg('ages', '5,9').split(',').map(Number), soucis = [];
const ok = (c, m) => { if (!c) soucis.push(m); return !!c; }, fin = () => { console.log(soucis.length ? soucis.length + ' souci(s) :\n' + soucis.map(s => '  · ' + s).join('\n') : 'Aucun souci.'); process.exit(soucis.length ? 1 : 0); };
(async () => {
  const { chromium } = require('playwright'), b = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  for (const age of AGES) {
    const nom = age + ' ans', c = await b.newContext({ viewport: { width: LW, height: LH }, hasTouch: true, isMobile: LW < 700 }), p = await c.newPage(); let ne = 0; p.on('pageerror', e => ne++ < 3 && ok(false, nom + ' : erreur : ' + e.message));
    const dehors = []; p.on('request', r => { const u = r.url(); if (!/^(http:\/\/localhost|data:|blob:)/.test(u)) dehors.push(u); });
    const photo = async n => { if (CAPT) await p.screenshot({ path: path.join(CAPT, 'histoire-' + age + '-' + n + (LANGUE ? '-' + LANGUE : '') + '.png') }); }, texte = () => p.evaluate(() => document.getElementById('texte').textContent.replace(/[\u00a0\u202f]/g, ' ')), etat = () => p.evaluate(() => ({ ...VILLE.aRaconter.etat, n: VILLE.aRaconter.M.histoire || 0 }));
    const dansEcran = async quoi => { const r = await p.evaluate(() => { const c = document.getElementById('carte').getBoundingClientRect(); return [c.left, c.top, c.right, c.bottom]; }); ok(r[0] >= -1 && r[1] >= -1 && r[2] <= LW + 1 && r[3] <= LH + 1, nom + ' · ' + quoi + ' : la carte sort de l’écran'); };
    try {
      await p.goto(URL0 + '?ville=paris&essai' + (LANGUE ? '&langue=' + LANGUE : '')); await p.waitForSelector('#accueil:not([hidden])', { timeout: 45000 }); await p.evaluate(a => { const i = document.getElementById('age'); i.value = a; i.oninput({ target: i }); }, age);
      await p.click('#villes .gros:not(.pale)'); await p.waitForFunction(() => VILLE.etat.ecran === 'rue', null, { timeout: 40000 }); await p.waitForTimeout(1500);
      await p.evaluate(() => { const b = VILLE.boutiques.find(q => q.g === 'resto'); return VILLE.entrer(b.id); }); await p.waitForFunction(() => VILLE.etat.ecran === 'salle', null, { timeout: 60000 }); await p.waitForTimeout(800);
      for (let k = 0; k < 4; k++) {
        await p.evaluate(() => VILLE.vendre()); await p.waitForTimeout(300); const ici = await p.evaluate(() => { const q = [...document.querySelectorAll('#suite button')].find(x => /histoire|story/i.test(x.textContent)); if (q) q.click(); return !!q; }); ok(ici, nom + ' : au comptoir, le bouton de l’histoire manque'); if (!ici) break; await p.waitForTimeout(300);
        let e = await etat(); ok(e.k === k && !e.fini, nom + ' : la visite ' + (k + 1) + ' donne l’histoire ' + e.k); const t0 = await texte(); ok(t0.length > 20, nom + ' · histoire ' + k + ' : rien n’est demandé'); await dansEcran('histoire ' + k); await photo(k + '-question');
        if (k !== 2) { // one wrong answer first: explained, greyed, nothing blocked
          await p.evaluate(() => [...document.querySelectorAll('#choix button')].find(x => !x.dataset.bon).click()); await p.waitForTimeout(200); ok((await etat()).faux === 1 && await texte() !== t0 && await p.evaluate(() => document.querySelectorAll('#choix button:disabled').length === 1), nom + ' · histoire ' + k + ' : une réponse fausse n’est pas expliquée, ou bloque'); await photo(k + '-non'); }
        else { await p.evaluate(() => document.querySelector('#choix button').click()); await p.waitForTimeout(200); const t = await texte(); if (!LANGUE) ok(/légende/.test(t) && /preuve/.test(t), nom + ' · la toque : la légende n’est pas dite comme une légende : ' + t); await photo('2-plis'); await dansEcran('la toque, les plis');
          const plis = await p.evaluate(() => document.querySelectorAll('svg.toque line').length), dit = await p.evaluate(() => document.querySelector('#choix button[data-bon="1"]').textContent.trim()); ok(String(plis) === dit, nom + ' · la toque : ' + plis + ' plis dessinés, la bonne réponse dit ' + dit); await p.evaluate(() => [...document.querySelectorAll('#choix button')].find(x => !x.dataset.bon).click()); await p.waitForTimeout(200); ok((await etat()).faux === 1, nom + ' · la toque : un mauvais compte passe'); }
        for (let i = 0; i < 4 && !(await etat()).fini; i++) { await p.evaluate(() => document.querySelector('#choix button[data-bon="1"]').click()); await p.waitForTimeout(250); }
        e = await etat(); ok(e.fini && e.n === k + 1, nom + ' · histoire ' + k + ' : elle ne finit pas, ou n’est pas comptée'); const tf = await texte(); if (!LANGUE && k === 0) ok(/On raconte/.test(tf) && /preuve/.test(tf), nom + ' · le mot : Boulanger n’est pas raconté comme une légende : ' + tf); ok(tf.length > 40, nom + ' · histoire ' + k + ' : rien n’est raconté à la fin'); await dansEcran('fin de l’histoire ' + k); await photo(k + '-fin');
        await p.click('#suite button'); await p.waitForTimeout(300); ok(await p.evaluate(() => document.querySelectorAll('#suite button').length >= 4), nom + ' · histoire ' + k + ' : « Continuer » ne ramène pas au comptoir');
      }
      ok(!dehors.length, nom + ' : quelque chose part de l’appareil : ' + dehors.slice(0, 3).join(', ')); console.log(nom + ' : quatre visites, quatre histoires');
    } catch (x) { ok(false, nom + ' : ' + String(x.message || x).split('\n')[0]); await photo('erreur').catch(() => 0); }
    await c.close();
  }
  await b.close(); fin();
})();
