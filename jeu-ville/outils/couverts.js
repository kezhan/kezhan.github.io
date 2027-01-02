#!/usr/bin/env node
/* At the restaurant, knife, fork and spoon by gesture (ticket GR76, point 1): the cards of jeu-ville/couverts.js played with a real finger in the game.
 *   node jeu-ville/outils/couverts.js [--captures folder] [--ages 4,7] [--taille 1180x820] [--langue en] [--resto 1: another restaurant of the city]
 * What it checks. The youngest: a wrong tool is explained and nothing is blocked, the right one goes on to the next dish, then to the carrot.
 * Cutting: without the fork the piece slides and is not cut ; pressing without moving does not cut ; to and fro cuts ; a piece too big is refused by the mouth and said ; small bites are eaten.
 * From 7: the knife arriving blade first is refused and said, handle first it is taken ; laid with its edge outwards it is refused, inwards it stays. Swapping hands swaps the sides.
 * Everywhere: the card stays on screen, no sentence scolds, nothing leaves the device. */
const path = require('path'), arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : process.argv[i + 1]; };
const URL0 = arg('url', (process.env.SITE || 'http://localhost:8123') + '/jeu-ville/'), CAPT = arg('captures', ''), [LW, LH] = arg('taille', '1180x820').split('x').map(Number), LANGUE = arg('langue', ''), AGES = arg('ages', '4,7').split(',').map(Number), soucis = [];
const ok = (c, m) => { if (!c) soucis.push(m); return !!c; }, fin = () => { console.log(soucis.length ? soucis.length + ' souci(s) :\n' + soucis.map(s => '  · ' + s).join('\n') : 'Aucun souci.'); process.exit(soucis.length ? 1 : 0); };
const INTERDIT = /mal élevé|tu dois|il faut que|interdit|pas bien|vilain|malpoli/i;

(async () => {
  const { chromium } = require('playwright'), b = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  for (const age of AGES) {
    const nom = age + ' ans', c = await b.newContext({ viewport: { width: LW, height: LH }, hasTouch: true, isMobile: LW < 700 }), p = await c.newPage(); let ne = 0; p.on('pageerror', e => ne++ < 3 && ok(false, nom + ' : erreur : ' + e.message));
    const dehors = []; p.on('request', r => { const u = r.url(); if (!/^(http:\/\/localhost|data:|blob:)/.test(u)) dehors.push(u); });
    const photo = async n => { if (CAPT) await p.screenshot({ path: path.join(CAPT, 'couverts-' + age + '-' + n + (LANGUE ? '-' + LANGUE : '') + '.png') }); }, texte = () => p.evaluate(() => document.getElementById('texte').textContent.replace(/[\u00a0\u202f]/g, ' ')), boutons = () => p.evaluate(() => [...document.querySelectorAll('#suite button')].map(x => x.textContent.trim()));
    const P = async (x, y) => p.evaluate(([x, y]) => { const q = document.querySelector('canvas.sous').getBoundingClientRect(); return [q.left + x / 600 * q.width, q.top + y / 400 * q.height]; }, [x, y]);
    const glisse = async (x0, y0, x1, y1) => { await p.mouse.move(...await P(x0, y0)); await p.mouse.down(); await p.mouse.move(...await P((x0 + x1) / 2, (y0 + y1) / 2), { steps: 3 }); await p.mouse.move(...await P(x1, y1), { steps: 3 }); await p.mouse.up(); await p.waitForTimeout(80); }, touche = async (x, y) => { await p.mouse.move(...await P(x, y)); await p.mouse.down(); await p.mouse.up(); await p.waitForTimeout(80); };
    const d = k => p.evaluate(k => document.querySelector('canvas.sous').dataset[k] || '', k), e = k => p.evaluate(k => VILLE.aTable.ouvert.e[k], k), H = k => p.evaluate(k => VILLE.aTable.ouvert[k], k), attends = (k, v) => p.waitForFunction(([k, v]) => { const q = document.querySelector('canvas.sous'); return q && q.dataset[k] === v; }, [k, v], { timeout: 90000 });
    const lu = async quoi => { const t = await texte() + ' ' + await p.evaluate(() => [...document.querySelectorAll('#carte .note')].map(x => x.textContent).join(' ')); if (!LANGUE) ok(!INTERDIT.test(t), nom + ' · ' + quoi + ' : une phrase gronde : ' + t); ok(t.trim().length > 10, nom + ' · ' + quoi + ' : rien n’est dit'); return t; };
    const dansEcran = async quoi => { const r = await p.evaluate(() => { const c = document.getElementById('carte').getBoundingClientRect(), v = document.querySelector('canvas.sous'), q = v && v.getBoundingClientRect(); return { c: [c.left, c.top, c.right, c.bottom], q: q && [q.left, q.top, q.right, q.bottom, q.width] }; }); ok(r.c[0] >= -1 && r.c[2] <= LW + 1 && r.c[3] <= LH + 1, nom + ' · ' + quoi + ' : la carte sort de l’écran'); if (r.q) ok(r.q[4] >= 240 && r.q[0] >= 0 && r.q[2] <= LW + 1 && r.q[3] <= LH + 1, nom + ' · ' + quoi + ' : le dessin est trop petit ou coupé (' + Math.round(r.q[4]) + ' px)'); };
    // the knife, taken where it rests, brought on the piece at x, then to and fro until the count of cuts moves (or twelve strokes)
    const scie = async (x, coups = 12) => { const K = await H('KR'), av = +await d('coupes'); await p.mouse.move(...await P(K[0], K[1])); await p.mouse.down(); await p.mouse.move(...await P(x, 236), { steps: 4 }); for (let i = 0; i < coups && +await d('coupes') === av; i++) await p.mouse.move(...await P(x, i % 2 ? 266 : 206), { steps: 4 }); await p.mouse.up(); await p.waitForTimeout(80); return +await d('coupes') - av; };
    const plante = async x => { const f = await e('f'); await glisse(f[0], f[1] + 40, x, 276); }, mange = async () => { const f = await e('f'); await glisse(f[0], f[1] + 40, 300, 106); };
    try {
      await p.goto(URL0 + '?ville=paris&essai' + (LANGUE ? '&langue=' + LANGUE : '')); await p.waitForSelector('#accueil:not([hidden])', { timeout: 45000 }); await p.evaluate(a => { const i = document.getElementById('age'); i.value = a; i.oninput({ target: i }); }, age);
      await p.click('#villes .gros:not(.pale)'); await p.waitForFunction(() => VILLE.etat.ecran === 'rue', null, { timeout: 40000 }); await p.waitForTimeout(1500);
      ok(await p.evaluate(() => VILLE.aTable.proposer('resto').length === 1 && !VILLE.aTable.proposer('pain').length), nom + ' : le restaurant ne propose pas les couverts, ou une autre boutique les propose');
      // inside the restaurant, at the counter: the button is there, and it opens the card
      await p.evaluate(n => { const l = VILLE.boutiques.filter(q => q.g === 'resto'), b = l[n % l.length]; return VILLE.entrer(b.id); }, +arg('resto', 0)); await p.waitForFunction(() => VILLE.etat.ecran === 'salle', null, { timeout: 60000 }); await p.waitForTimeout(800); await p.evaluate(() => VILLE.vendre()); await p.waitForTimeout(400); await photo('comptoir');
      const ici = await p.evaluate(() => { const q = [...document.querySelectorAll('#suite button')].find(x => /ourchette|fork/i.test(x.textContent)); if (q) q.click(); return !!q; }); ok(ici, nom + ' : au comptoir du restaurant, le bouton des couverts manque'); if (!ici) await p.evaluate(() => { VILLE.aTable.ouvrir(); }); await p.waitForTimeout(400); const petit = age < 7;
      if (petit) {
        // soup: knife, fork, then spoon ; peas: knife, then fork ; carrot: spoon, then knife
        for (const [k, essais] of [[0, [2, 1, 0]], [1, [2, 1]], [2, [0, 2]]]) { await attends('phase', 'choix' + k); await dansEcran('plat ' + k); const t0 = await lu('plat ' + k); const R = i => [170 + i * 130, 330];
          for (let j = 0; j < essais.length; j++) { const i = essais[j], dernier = j === essais.length - 1; await glisse(...R(i), 300, 206); if (dernier) ok(await d('bon') !== '', nom + ' · plat ' + k + ' : le bon couvert n’est pas accepté'); else { ok(+await d('faux') === j + 1 && await d('bon') === '', nom + ' · plat ' + k + ' : un couvert qui ne va pas est accepté'); ok(await lu('plat ' + k + ', mauvais couvert') !== t0, nom + ' · plat ' + k + ' : le mauvais couvert n’est pas expliqué'); if (!j) await photo('plat' + k + '-non'); } }
          await lu('plat ' + k + ', bon couvert'); await photo('plat' + k + '-oui'); }
      }
      await attends('phase', 'coupe'); await p.waitForTimeout(300); await dansEcran('couper'); await lu('couper'); await photo('couper');
      if (!petit) { // swapping hands: the sides change, and it is said that both are right
        const f0 = (await H('FR'))[0]; await p.click('#suite button'); await p.waitForTimeout(300); ok((await H('FR'))[0] === 600 - f0 && await p.evaluate(() => VILLE.aTable.M.gaucher === true), nom + ' : changer de main ne change pas les côtés'); await lu('changer de main'); await photo('gaucher'); await p.click('#suite button'); await p.waitForTimeout(300); ok((await H('FR'))[0] === f0, nom + ' : on ne revient pas à l’autre main'); }
      const a0 = petit ? 195 : 175;
      // without the fork: it slides, nothing is cut
      ok(await scie(a0 + 105, 4) === 0 && +await d('glisses') >= 1, nom + ' · couper : sans fourchette, le morceau est coupé ou ne glisse pas'); await lu('ça glisse'); await photo('glisse');
      // the fork planted ; the knife pressed without moving: nothing
      await plante(a0 + 40); ok(+await d('plante') === a0 + 40, nom + ' · couper : la fourchette ne se plante pas (' + await d('plante') + ')'); { const K = await H('KR'); await p.mouse.move(...await P(K[0], K[1])); await p.mouse.down(); await p.mouse.move(...await P(a0 + 105, 236), { steps: 4 }); await attends('dit', 'appuie').catch(() => null); ok(await d('dit') === 'appuie' && +await d('coupes') === 0, nom + ' · couper : appuyer sans bouger coupe, ou n’est pas expliqué'); await p.mouse.up(); }
      // a first cut far from the fork: the piece is too big for the mouth
      ok(await scie(a0 + 105) === 1 && +await d('segs') === 2, nom + ' · couper : le va-et-vient ne coupe pas'); await photo('coupe'); await mange(); ok(+await d('gros') === 1 && +await d('bouchees') === 0, nom + ' · couper : un morceau trop gros entre dans la bouche'); await lu('trop gros'); await photo('trop-gros');
      // cut smaller, eat ; then as many bites as asked
      ok(await scie(a0 + 66) === 1, nom + ' · couper : la deuxième coupe ne se fait pas'); await mange(); ok(+await d('bouchees') === 1, nom + ' · couper : une bouchée à la bonne taille n’est pas mangée'); await photo('bouchee');
      await plante(a0 + 86); await mange(); ok(+await d('bouchees') === 2, nom + ' · couper : la deuxième bouchée n’est pas mangée');
      if (!petit) { await plante(a0 + 140); ok(await scie(a0 + 170) === 1, nom + ' · couper : la troisième coupe ne se fait pas'); await mange(); ok(+await d('bouchees') === 3, nom + ' · couper : la troisième bouchée n’est pas mangée'); }
      await attends('fait', '1').catch(() => null); ok(await d('phase') === 'fin', nom + ' · couper : le repas ne finit pas'); await lu('fin de la coupe'); ok((await boutons()).length === 2, nom + ' · couper : il manque une suite'); await dansEcran('fin de la coupe'); await photo('fin-coupe');
      if (!petit) {
        await p.click('#suite button'); await attends('phase', 'passe'); await p.waitForTimeout(300); await dansEcran('passer'); const t0 = await lu('passer'); await glisse(170, 250, 490, 250); ok(+await d('faux') === 1 && await d('phase') === 'passe', nom + ' · passer : la lame en premier est acceptée'); ok(await lu('lame en premier') !== t0, nom + ' · passer : la lame en premier n’est pas expliquée'); await photo('passe-non');
        await touche(170, 250); ok(await d('sens') === '-1', nom + ' · passer : un toucher ne tourne pas le couteau'); await p.waitForTimeout(600); await glisse(170, 250, 490, 250); ok(await d('phase') === 'fin', nom + ' · passer : le manche en premier n’est pas accepté'); await lu('manche en premier'); await photo('passe-oui');
        await p.click('#suite button'); await attends('phase', 'pose'); await p.waitForTimeout(300); await dansEcran('poser'); const t1 = await lu('poser'); await glisse(500, 270, 332, 246); ok(+await d('faux') === 1 && await d('phase') === 'pose', nom + ' · poser : la lame vers le dehors est acceptée'); ok(await lu('lame dehors') !== t1, nom + ' · poser : la lame vers le dehors n’est pas expliquée'); await photo('pose-non');
        await touche(500, 270); ok(await d('cote') === '-1', nom + ' · poser : un toucher ne retourne pas le couteau'); await glisse(500, 270, 332, 246); ok(await d('phase') === 'fin', nom + ' · poser : la lame vers l’intérieur n’est pas acceptée'); await lu('lame dedans'); ok((await boutons()).length === 2, nom + ' · poser : il manque une suite'); await photo('pose-oui');
      }
      // « Continuer » goes back to the counter of the restaurant
      await p.evaluate(() => { const l = document.querySelectorAll('#suite button'); l[l.length - 1].click(); }); await p.waitForTimeout(400); ok(await p.evaluate(() => !document.querySelector('canvas.sous') && document.querySelectorAll('#suite button').length >= 4), nom + ' : « Continuer » ne ramène pas au comptoir');
      ok(!dehors.length, nom + ' : quelque chose part de l’appareil : ' + dehors.slice(0, 3).join(', ')); console.log(nom + (petit ? ' : trois plats, la carotte coupée' : ' : la galette coupée, le couteau passé et posé'));
    } catch (x) { ok(false, nom + ' : ' + String(x.message || x).split('\n')[0]); await photo('erreur').catch(() => 0); }
    await c.close();
  }
  await b.close(); fin();
})();
