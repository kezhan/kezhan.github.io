#!/usr/bin/env node
/* Plays the gestures of the jobs (jeu-ville/doigts.js) with a real pointer, as a child's finger would: every day of journees.js that has one, at three levels, in French and in English.
 *   python3 -m http.server 8123 &      (from the root of the site)
 *   node jeu-ville/outils/metiers.js [--captures folder] [--ages 5,8,11] [--taille 1180x820] [--langue fr|en] [--jours police,poste…] [--fin: the city drawn finely, slower] [--montre: « Montre-moi » alone does every gesture]
 * For each gesture: a wrong move first (it must explain, and block nothing), then the right one, then « Continuer » and the question. With --montre, « Montre-moi » alone must finish each gesture. Exit code 1 at the least trouble. */
'use strict';
const { chromium } = require('playwright'), arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : process.argv[i + 1]; };
const URL0 = (process.env.SITE || 'http://localhost:8123') + '/jeu-ville/', CAPT = arg('captures', ''), AGES = arg('ages', '5,8,11').split(',').map(Number), [W, H] = arg('taille', '1180x820').split('x').map(Number), LANGUE = arg('langue', 'fr'), JOURS = arg('jours', ''), MONTRE = process.argv.includes('--montre');
const T0 = Date.now(), soucis = [], ok = (v, t) => { if (!v) { soucis.push(t); console.log('  ! ' + t); } return v; };

(async () => {
  const b = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  for (const age of AGES) {
    const c = await b.newContext({ viewport: { width: W, height: H }, hasTouch: true, isMobile: true }), p = await c.newPage(); p.on('pageerror', e => ok(false, 'erreur : ' + e.message));
    await p.goto(URL0 + '?ville=paris' + (process.argv.includes('--fin') ? '' : '&essai') + (LANGUE === 'fr' ? '' : '&langue=' + LANGUE)); await p.waitForSelector('#accueil:not([hidden])', { timeout: 45000 }); await p.evaluate(a => { const i = document.getElementById('age'); i.value = a; i.oninput({ target: i }); }, age);
    await p.click('#villes .gros:not(.pale)'); await p.waitForFunction(() => VILLE.etat.ecran === 'rue', null, { timeout: 30000 }); await p.waitForTimeout(1500);
    const liste = await p.evaluate(async () => { const { JOURNEES } = await import('./journees.js?v=5'), { SORTES } = await import('./doigts.js?v=1'); return Object.entries(JOURNEES).flatMap(([id, J]) => J.l.map((s, k) => [id, k, s[5] && s[5][0]]).filter(q => SORTES.includes(q[2]))); });
    ok(liste.length >= 3, 'aucun geste au doigt dans les journées');
    // the place on the screen of a point of the drawing (400 × 240), or of the middle of a part
    const pt = (x, y) => p.evaluate(([x, y]) => { const r = document.querySelector('svg.doigt').getBoundingClientRect(), s = Math.min(r.width / 400, r.height / 240); return [r.left + r.width / 2 + (x - 200) * s, r.top + r.height / 2 + (y - 120) * s]; }, [x, y]);
    const milieu = k => p.evaluate(k => { const r = document.querySelector('svg.doigt [data-k="' + k + '"]').getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; }, k);
    const fait = () => p.evaluate(() => { const s = document.querySelector('svg.doigt'); return !!s && s.dataset.fait === '1'; }), dit = () => p.innerText('#texte'), attendre = (ms = 12000) => p.waitForFunction(() => document.querySelector('svg.doigt').dataset.fait === '1', null, { timeout: ms }).then(() => true, () => false);
    const glisser = async (a, z, n = 8) => { await p.mouse.move(...a); await p.mouse.down(); await p.mouse.move(...z, { steps: n }); await p.mouse.up(); };
    const tourner = async (k, sens, tours = .85) => { const [x, y] = await milieu(k), r = 34; await p.mouse.move(x + r, y); await p.mouse.down(); for (let i = 1; i <= 12; i++) { const a = sens * i / 12 * tours * 2 * Math.PI; await p.mouse.move(x + r * Math.cos(a), y + r * Math.sin(a)); } await p.mouse.up(); };
    const JOUER = {
      async traverser() { const m = await pt(200, 40), t0 = await dit(); await p.mouse.move(...m); await p.mouse.down(); await p.waitForTimeout(1900); await p.mouse.up(); await p.waitForTimeout(300); ok(await dit() !== t0, 'traverser : lâcher trop tôt n’explique rien'); await p.mouse.down(); await p.waitForTimeout(7000); await p.mouse.up(); },
      async casiers(n) { const L = await p.$$eval('svg.doigt [data-k^="lettre"]', l => l.map(e => +e.dataset.k.slice(6))), P = await p.$$eval('svg.doigt [data-k^="porte"]', l => l.map(e => +e.dataset.k.slice(5))), t0 = await dit(), faux = P.find(v => v !== L[0] && (!n || v % 2 !== L[0] % 2));
        await glisser(await milieu('lettre' + L[0]), await milieu('porte' + faux)); await p.waitForTimeout(200); ok(await dit() !== t0 && !(await fait()), 'casiers : une mauvaise porte n’explique rien'); for (const v of L) { await glisser(await milieu('lettre' + v), await milieu('porte' + v)); await p.waitForTimeout(120); } },
      async ecrous(n) { const t0 = await dit(); await tourner('ecrou0', 1, .6); await p.waitForTimeout(150); ok(await dit() !== t0, 'écrous : le mauvais sens n’explique rien'); for (const i of [0, 1, 2, 3]) await tourner('ecrou' + i, -1); if (!n) return; await p.waitForFunction(() => document.querySelector('svg.doigt').dataset.phase === 'serre', null, { timeout: 15000 }); await p.waitForTimeout(300);
        if (n > 1) { await tourner('ecrou0', 1); const t1 = await dit(); await tourner('ecrou1', 1); await p.waitForTimeout(150); ok(await dit() !== t1, 'écrous : le voisin au lieu d’en face n’explique rien'); for (const i of [2, 1, 3]) await tourner('ecrou' + i, 1); } else for (const i of [0, 1, 2, 3]) await tourner('ecrou' + i, 1); },
      async chrono() { const m = await pt(150, 110), t0 = await dit(); await p.mouse.move(...m); await p.mouse.down(); await p.waitForTimeout(600); await p.mouse.up(); await p.waitForTimeout(200); ok(await dit() !== t0, 'chrono : trop tôt n’explique rien'); for (let i = 0; i < 3; i++) { await p.mouse.down(); await p.waitForTimeout(2000 + i * 90); await p.mouse.up(); await p.waitForTimeout(700); }
        const M = await p.evaluate(() => document.querySelector('svg.doigt').dataset.mesures || ''); ok(M.split(' ').length === 6 && /^[12][.,]\d s/.test(M), 'chrono : des mesures étranges : ' + M); },
      async tempo() { const m = await milieu('tambour'); await p.mouse.move(...m); for (let i = 0; i < 14 && !(await fait()); i++) { const att = await p.evaluate(() => { const s = document.querySelector('svg.doigt'), P = +s.dataset.p * 1000, d = performance.now() - +s.dataset.t0; return P - d % P; }); await p.waitForTimeout(Math.max(0, att - 15)); await p.mouse.down(); await p.mouse.up(); await p.waitForTimeout(150); } },
      async bogue(n) { const t0 = await dit(); await p.mouse.click(...await milieu('lancer')); await p.waitForTimeout(3600); ok(await dit() !== t0 && !(await fait()), 'bogue : le programme faux n’explique rien'); for (const i of [[1], [2], [1, 4]][n]) for (let k = 0; k < 3; k++) await p.mouse.click(...await milieu('fleche' + i)); await p.mouse.click(...await milieu('lancer')); },
      async cadrer(n) { const t0 = await dit(); await p.mouse.click(...await milieu('photo')); await p.waitForTimeout(200); ok(await dit() !== t0 && !(await fait()), 'cadrer : une photo à côté n’explique rien'); const ax = 196 - n * 8, but = n ? [(ax + 14 + ax - 30) / 2, (62 + 116) / 2] : [ax + 14, 62]; await glisser(await milieu('cadre'), await pt(...but)); await p.mouse.click(...await milieu('photo')); },
      async balance(n) { const f = await p.$$eval('svg.doigt [data-k^="fruit"]', l => l.length), t0 = await dit(); for (let i = 0; i < f; i++) await p.mouse.click(...await milieu('fruit' + i)); await p.waitForTimeout(200); ok(await dit() !== t0, 'balance : trop lourd n’explique rien'); const oter = n > 1 ? [7, 5] : n ? [6, 5, 4] : [6, 5]; for (const i of oter) await p.mouse.click(...await milieu('fruit' + i)); await p.waitForTimeout(1600); }
    };
    for (const [id, k, sorte] of liste) {
      if (JOURS && !JOURS.split(',').includes(id)) continue; const n = age < 7 ? 0 : age < 11 ? 1 : 2, nom = id + '-' + sorte + '-' + age;
      await p.evaluate(([id, k]) => { window.finiGeste = 0; VILLE.fermer(); VILLE.tour.arrets(id)[k].f(() => { window.finiGeste = 1; VILLE.fermer(); }); }, [id, k]); await p.waitForTimeout(250); await p.click('#suite button'); await p.waitForSelector('svg.doigt', { timeout: 5000 }).catch(() => 0);
      if (!ok(await p.$('svg.doigt'), nom + ' : pas de dessin')) continue; await p.waitForTimeout(500);
      const place = await p.evaluate(() => { const c = document.getElementById('carte'), r = document.querySelector('svg.doigt').getBoundingClientRect(), b = document.querySelector('#suite button').getBoundingClientRect(); return { large: c.scrollWidth <= c.clientWidth + 1, dans: r.top >= 0 && r.bottom <= innerHeight && r.left >= 0 && r.right <= innerWidth, w: Math.round(r.width), h: Math.round(r.height), bouton: b.bottom <= innerHeight + 1 || c.scrollHeight > c.clientHeight }; });
      ok(place.large && place.dans && place.w >= 250, nom + ' : le dessin tient mal dans l’écran ' + JSON.stringify(place)); if (CAPT) await p.screenshot({ path: CAPT + '/' + nom + '-' + W + '-' + LANGUE + '-a.png' }); if (LANGUE !== 'fr') ok(!/[éèàçùê]/.test(await dit()), nom + ' : la consigne est restée en français : ' + (await dit()).slice(0, 60));
      if (MONTRE) {      // « Montre-moi » alone, as somebody who is stuck
        for (let i = 0; i < 60 && !(await fait()); i++) { await p.click('#suite button.pale:not([disabled])').catch(() => 0); await p.waitForTimeout(500); } ok(await fait(), nom + ' : « Montre-moi » ne finit pas le geste');
      } else { try { await JOUER[sorte](n); } catch (e) { ok(false, nom + ' : ' + e.message.split('\n')[0]); } ok(await attendre(), nom + ' : le geste fait au doigt ne finit pas (niveau ' + n + ')'); }
      await p.waitForTimeout(400); if (CAPT) await p.screenshot({ path: CAPT + '/' + nom + '-' + W + '-' + LANGUE + '-b.png' });
      ok(await p.$('#suite button.gros:not(.pale)'), nom + ' : pas de suite après le geste'); await p.click('#suite button.gros:not(.pale)').catch(() => 0); await p.waitForTimeout(300); ok((await p.$$('#choix button')).length >= 2, nom + ' : pas de question après le geste');
      if (LANGUE !== 'fr') ok(!/[éèàçù]/.test(await dit()), nom + ' : un texte resté en français : ' + (await dit()).slice(0, 60));
      console.log(nom + ' : joué (niveau ' + n + '), ' + Math.round((Date.now() - T0) / 1000) + ' s');
    }
    await c.close();
  }
  await b.close(); console.log(soucis.length ? soucis.length + ' souci(s).' : 'Aucun souci.'); process.exit(soucis.length ? 1 : 0);
})();
