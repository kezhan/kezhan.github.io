#!/usr/bin/env node
/* Plays « Le temps » of the wardrobe (jeu-ville/frileux.js) with a real pointer: the winter morning in Oslo, the rainy day, the summer afternoon in Seville, at three ages.
 *   python3 -m http.server 8123 &      (from the root of the site)
 *   node jeu-ville/outils/temps.js [--captures folder] [--ages 5,8,11] [--taille 1180x820] [--langue fr|en] [--montre: « Montre-moi » alone]
 * For each scene: going out badly dressed must explain and block nothing ; then the right clothes, the door, « Continuer », « Je sors comme ça » ; in Oslo in winter the child of the street shivers before and no longer after. Exit code 1 at the least trouble. */
'use strict';
const { chromium } = require('playwright'), arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : process.argv[i + 1]; };
const URL0 = (process.env.SITE || 'http://localhost:8123') + '/jeu-ville/', CAPT = arg('captures', ''), AGES = arg('ages', '5,8,11').split(',').map(Number), [W, H] = arg('taille', '1180x820').split('x').map(Number), LANGUE = arg('langue', 'fr'), MONTRE = process.argv.includes('--montre');
const soucis = [], ok = (v, t) => { if (!v) { soucis.push(t); console.log('  ! ' + t); } return v; };
// what to put on or take off, in order, by scene and level ; a leading '-' takes off
const BON = { froid: [['doudoune', 'bonnet'], ['pull', 'doudoune', 'bonnet', 'moufles'], ['pull', 'doudoune', 'bonnet', 'moufles']], pluie: [['impermeable'], ['impermeable', 'bottes'], ['impermeable', 'bottes']], soleil: [['-pull', '-bonnet'], ['-pull', '-bonnet', 'chapeau', 'short'], ['-pull', '-bonnet', '-sombre', 'chemise', 'chapeau']] };
const VILLES = { froid: 'oslo&saison=hiver', pluie: 'paris', soleil: 'seville&saison=ete' };

(async () => {
  const b = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  for (const age of AGES) for (const sc of Object.keys(BON)) {
    const n = age < 7 ? 0 : age < 10 ? 1 : 2, c = await b.newContext({ viewport: { width: W, height: H }, hasTouch: true, isMobile: true }), p = await c.newPage(); p.on('pageerror', e => ok(false, 'erreur : ' + e.message)); const nom = `${sc} à ${age} ans`;
    await p.goto(URL0 + '?ville=' + VILLES[sc] + '&essai' + (LANGUE === 'fr' ? '' : '&langue=' + LANGUE)); await p.waitForSelector('#accueil:not([hidden])', { timeout: 45000 }); await p.evaluate(a => { const i = document.getElementById('age'); i.value = a; i.oninput({ target: i }); }, age);
    await p.click('#villes .gros:not(.pale)'); await p.waitForFunction(() => VILLE.etat.ecran === 'rue', null, { timeout: 40000 }); await p.waitForTimeout(1500);
    const sens = () => p.evaluate(() => VILLE.perso && VILLE.perso.sens), veut = { froid: 'froid', pluie: '', soleil: 'chaud' }[sc];
    if (sc === 'froid') ok(await sens() === veut, `${nom} : dans la rue, l’enfant devrait avoir ${veut}, il a « ${await sens()} »`);
    await p.evaluate(() => VILLE.garde.meteo()); await p.waitForSelector('#choix button'); if (CAPT && age === AGES[0]) await p.screenshot({ path: `${CAPT}/onglet-${sc}-${W}.png` });
    await p.locator('#choix button').nth(Object.keys(BON).indexOf(sc)).click(); await p.waitForSelector('svg.doigt'); await p.waitForTimeout(400);
    const svg = p.locator('svg.doigt'), etat = () => svg.evaluate(e => e.dataset.etat), fait = () => svg.evaluate(e => e.dataset.fait === '1'), texte = () => p.locator('#texte').textContent();
    const toucher = async k => { const r = await p.locator(`svg.doigt [data-k="${k}"]`).boundingBox(); await p.touchscreen.tap(r.x + r.width / 2, r.y + r.height / 2); await p.waitForTimeout(250); };
    if (MONTRE) { for (let i = 0; i < 14 && !(await fait()); i++) { await p.locator('#suite button', { hasText: LANGUE === 'fr' ? 'Montre-moi' : 'Show me' }).click(); await p.waitForTimeout(1000); } }
    else {
      const t0 = await texte(); await toucher('sortir'); ok(!(await fait()) && await texte() !== t0, `${nom} : sortir mal habillé devrait expliquer`);
      if (sc === 'pluie' && n) { await toucher('h-impermeable'); await toucher('h-pull'); await toucher('h-pull'); const t1 = await texte(); await toucher('sortir'); ok(!(await fait()) && await texte() !== t1, `${nom} : le pull par-dessus l’imperméable devrait être mouillé`); await toucher('h-impermeable'); }
      for (const k of BON[sc][n]) { const q = k.replace('-', ''), mis = await p.locator(`svg.doigt [data-k="h-${q}"]`).getAttribute('data-mis'); if ((mis === '1') === (k[0] === '-') ) await toucher('h-' + q); }
      if (CAPT) await p.screenshot({ path: `${CAPT}/${sc}-${age}-${W}-${LANGUE}.png` }); ok(await etat() === 'bien', `${nom} : bien habillé, l’état est « ${await etat()} » (${await svg.evaluate(e => e.dataset.mis)})`); await toucher('sortir');
    }
    if (ok(await fait(), `${nom} : la scène n’est pas finie (${await svg.evaluate(e => e.dataset.mis)} ; ${await texte()})`)) {
      if (CAPT && MONTRE) await p.screenshot({ path: `${CAPT}/${sc}-${age}-${W}-montre.png` });
      await p.locator('#suite button').first().click(); await p.waitForTimeout(300); await p.locator('#suite button').first().click(); await p.waitForTimeout(1500);
      if (sc !== 'pluie') ok(await sens() === '', `${nom} : rhabillé, l’enfant de la rue a encore « ${await sens()} »`);
      await p.evaluate(() => document.getElementById('fermer').click()); await p.waitForTimeout(600); if (CAPT) await p.screenshot({ path: `${CAPT}/rue-${sc}-${age}-${W}.png` });
    }
    console.log(`${nom} : ${soucis.length ? soucis.length + ' souci(s)' : 'passe'}`); await c.close();
  }
  await b.close(); console.log(soucis.length ? `\n${soucis.length} souci(s)` : '\nAucun souci.'); process.exit(soucis.length ? 1 : 0);
})();
