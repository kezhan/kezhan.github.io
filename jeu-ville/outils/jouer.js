#!/usr/bin/env node
/* Joue « La ville ouverte » : marcher, entrer, un défi, la course, la voiture, le plan, le taxi, le portail, un jeu et le retour.
 *   python3 -m http.server 8123 &      (depuis la racine du site)
 *   node jeu-ville/outils/jouer.js [--captures dossier] [--url http://localhost:8123/jeu-ville/] [--parties gens,maison,auto,plan,petits]
 * Les parties ne dépendent pas l'une de l'autre ; elles se jouent deux par deux, une minute environ. Code de sortie 1 au moindre souci. */
'use strict';
const { chromium } = require('playwright'), arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : process.argv[i + 1]; };
const URL0 = arg('url', 'http://localhost:8123/jeu-ville/'), CAPT = arg('captures', ''), VOULUES = arg('parties', 'gens,maison,auto,plan,petits,foule').split(','), soucis = [];
const PARTIES = {
  async foule(o) {      // la foule : on rejoint quelqu'un, on parle, il répond ; puis en voiture, tout le monde s'écarte et personne n'est touché
    const { p, cap, ok } = await o(390, 844, true, 'paris', 30); await p.waitForFunction(() => VILLE.foule && VILLE.foule.etat().gens > 20, null, { timeout: 20000 });
    await p.evaluate(() => { const F = VILLE.foule, e = VILLE.etat, g = F.gens.filter(g => g.la && !/fuit|poursuit/.test(g.mode)).sort((a, b) => Math.hypot(a.x - e.x, a.z - e.z) - Math.hypot(b.x - e.x, b.z - e.z))[0], d = Math.hypot(g.x - e.x, g.z - e.z); if (d < 2.6) VILLE.rencontrer(g.i); else VILLE.allerA(g.x + (e.x - g.x) / d * 1.5, g.z + (e.z - g.z) / d * 1.5, () => VILLE.rencontrer(g.i)); });
    await avance(p, 9); await p.waitForSelector('#choix button', { timeout: 20000 }); await cap('rencontre'); const dit = await p.innerText('#texte'); await p.click('#choix button'); ok(await p.innerText('#texte') !== dit, 'personne ne répond'); await p.click('#suite button'); ok(await p.isHidden('#carte'), 'la rencontre ne se ferme pas'); ok(await p.evaluate(() => VILLE.foule.attend() === null), 'la personne reste plantée là');
    await p.evaluate(() => { window.PRES = 99; window.LIRE = setInterval(() => { const e = VILLE.etat; if (e.enAuto && Math.abs(e.vit) > 2) for (const g of VILLE.foule.gens) if (g.la) PRES = Math.min(PRES, Math.hypot(g.x - e.x, g.z - e.z)); }, 30); }); await p.click('#auto'); await avance(p, 1); await p.evaluate(() => { const q = VILLE.etat.portes.map(d => [Math.hypot(d.x - VILLE.etat.x, d.z - VILLE.etat.z), d]).sort((a, b) => a[0] - b[0]).find(d => d[0] > 40)[1]; VILLE.allerA(q.x, q.z); }); await avance(p, 12); await cap('voiture'); const r = await p.evaluate(() => PRES); ok(r > 1.3, 'quelqu’un est passé à ' + r.toFixed(2) + ' m de la voiture');
  },
  async gens(o) {
    const { p, cap, ok, E } = await o(390, 844, true, 'luxembourg', 30);
    await p.waitForFunction(() => VILLE.etat.donneurs[0] && VILLE.etat.donneurs[0].p, null, { timeout: 15000 }); await cap('rue');
    await p.evaluate(() => { const d = VILLE.etat.donneurs[0]; VILLE.allerA(d.x, d.z); });
    await avance(p, 9); ok(await p.evaluate(() => { const e = VILLE.etat, d = e.donneurs[0]; return Math.hypot(e.x - d.x, e.z - d.z) < 3; }), 'on n’arrive pas devant le premier passant'); await p.waitForTimeout(900); await cap('passant');
    await p.evaluate(() => VILLE.parler(VILLE.etat.donneurs[0])); await p.waitForSelector('#choix button'); await cap('defi');
    const faits = () => p.evaluate(() => Object.keys((JSON.parse(localStorage.getItem('ville-v1')) || { faits: {} }).faits).length);
    for (let q = 0; q < 14; q++) {      // le robot répond au hasard : seule une réponse juste du premier coup est gardée
      for (let i = 0; i < 4 && !(await p.$('#suite button')); i++) { const c = (await p.$$('#choix button'))[i]; if (c && await c.isEnabled()) await c.click(); await p.waitForTimeout(150); }
      if (!q) { ok(await p.$('#suite button'), 'un défi sans suite'); await cap('repondu'); } if (await faits() || q === 13) break; await p.click('#suite button'); await p.waitForTimeout(250);
    }
    ok(await faits(), 'le défi réussi n’est pas gardé'); await p.click('#suite button:last-child');
    await p.evaluate(() => VILLE.parler(VILLE.etat.donneurs.find(d => d.sorte === 'course'))); await p.waitForTimeout(400); await p.click('#suite button'); await avance(p, 1);
    const e = await E(); ok(e.course && e.reste > 5, 'la course ne part pas'); await cap('course');
  },
  async maison(o) {
    const { p, cap, ok, E } = await o(1024, 768, true, 'paris', 8);
    await p.evaluate(() => { const d = VILLE.etat.portes[2]; VILLE.poser(d.x + d.nx * 2, d.z + d.nz * 2, Math.atan2(-d.nx, -d.nz)); }); await p.waitForTimeout(1500); await cap('porte'); ok((await E()).proche, 'rien à faire devant une porte');
    await p.click('#agir'); await p.waitForFunction(() => VILLE.etat.ecran === 'salle', null, { timeout: 15000 }); await p.waitForTimeout(3000); await cap('salle');
    await p.evaluate(() => { const c = VILLE.etat.cadres[0]; VILLE.allerA(c.x + c.nx * 2.2, c.z + c.nz * 2.2); }); await avance(p, 6); await p.waitForTimeout(300); ok((await E()).proche, 'rien à faire devant un tableau');
    await p.click('#agir'); await p.waitForSelector('#suite .gros'); await cap('tableau'); await p.click('#suite .gros'); await p.waitForURL(u => !/jeu-ville/.test(String(u)), { timeout: 15000 }); await p.waitForLoadState('load'); await p.waitForTimeout(1200); await cap('jeu');
    const jeu = p.url(), r = await p.evaluate(() => { const a = document.querySelector('a[href*="jeu-ville"]'); return a && a.textContent.trim() + ' ' + a.href; }); ok(r, 'pas de retour vers la ville depuis ' + jeu); if (!r) return;
    await p.evaluate(() => { location.href = document.querySelector('a[href*="jeu-ville"]').href; }); await p.waitForFunction(() => window.VILLE && VILLE.etat.ecran === 'salle', null, { timeout: 20000 }).catch(() => ok(false, 'le retour ne ramène pas dans la maison')); await p.waitForTimeout(1500); await cap('retour');
  },
  async auto(o) {
    const { p, cap, ok, E } = await o(1024, 768, false, 'luxembourg', 14);
    await p.evaluate(() => VILLE.poser(...VILLE.rueLarge())); await p.waitForTimeout(800); await p.keyboard.press('KeyV'); await p.waitForTimeout(1200); const a = await E(); ok(a.enAuto, 'la voiture ne vient pas');
    await p.keyboard.down('ArrowUp'); await avance(p, 5); await p.waitForTimeout(1500); const b = await E(); ok(Math.hypot(a.x - b.x, a.z - b.z) > 6, 'la voiture n’avance pas'); await cap('roule'); await p.keyboard.up('ArrowUp'); await avance(p, 2);
    await p.keyboard.press('KeyV'); await p.waitForTimeout(800); ok(!(await E()).enAuto, 'on ne descend pas de la voiture');
    const c = await E(); await p.keyboard.down('ArrowDown'); await avance(p, 1.5); await p.keyboard.up('ArrowDown'); const d = await E(); ok(Math.hypot(c.x - d.x, c.z - d.z) > 1, 'les flèches ne font pas marcher');
  },
  async plan(o) {
    const { p, cap, ok, E } = await o(820, 1180, true, 'paris', 45);
    await p.click('#mini'); await p.waitForTimeout(700); await cap('plan'); await p.click('#planLieux button:nth-of-type(4)'); await p.click('#suite .gros'); await p.waitForTimeout(3000); ok((await E()).chemin > 1, 'pas de flèches au sol'); await cap('fleches');
    await p.click('#mini'); await p.click('#planLieux button:nth-of-type(6)'); await p.click('#suite .pale'); await p.waitForTimeout(3500); await cap('taxi'); ok((await E()).proche, 'le taxi ne dépose pas devant la porte');
    await p.evaluate(() => { const q = VILLE.etat.portail; VILLE.poser(q.x + 0.3, q.z + 2.8, Math.PI); }); await p.waitForTimeout(1200); await cap('portail'); await p.click('#agir');
    await p.waitForFunction(() => VILLE.etat.ville === 'luxembourg' && VILLE.etat.ecran === 'rue', null, { timeout: 20000 }).catch(() => ok(false, 'le portail ne mène nulle part'));
  },
  async petits(o) {
    for (const [w, h] of [[360, 640], [844, 390]]) {
      const { p, cap, ok } = await o(w, h, true, 'luxembourg', 16, (q, c) => c('accueil-' + w)); await cap('rue-' + w);
      await p.evaluate(() => VILLE.parler(VILLE.etat.donneurs[0])); await p.waitForSelector('#choix button'); await cap('defi-' + w);
      const r = await p.evaluate(() => [...document.querySelectorAll('#choix button')].filter(b => { const q = b.getBoundingClientRect(); return q.left < 0 || q.right > innerWidth + 1 || q.height < 36; }).length); ok(!r, w + ' : un bouton du défi sort de l’écran ou est trop petit'); await p.context().close();
    }
  }
};
const avance = (p, s) => p.evaluate(n => VILLE.avance(n), s);      // le jeu vit s secondes sans rien dessiner : le robot n'attend pas la carte graphique
(async () => {
  const b = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  const une = async nom => {
    const ouvertes = [];
    const ok = (v, t) => { if (!v) { soucis.push(nom); console.log('  ! ' + nom + ' : ' + t); } return v; };
    const o = async (w, h, tactile, ville, age, avant) => {
      const c = await b.newContext({ viewport: { width: w, height: h }, hasTouch: tactile, isMobile: tactile }), p = await c.newPage(); let n = 0; ouvertes.push(c);
      p.on('pageerror', e => n++ < 2 && ok(false, 'erreur : ' + e.message)); p.on('response', r => r.status() >= 400 && r.url().startsWith(new URL(URL0).origin) && ok(false, r.status() + ' ' + r.url()));
      const cap = k => CAPT ? p.screenshot({ path: CAPT + '/' + nom + '-' + k + '.png' }) : null;
      const E = () => p.evaluate(() => { const e = VILLE.etat; return { x: e.x, z: e.z, proche: e.proche, chemin: e.chemin, enAuto: e.enAuto, course: !!e.course, reste: e.course && e.course.reste }; });
      await p.goto(URL0 + '?ville=' + ville + (CAPT ? '' : '&essai')); await p.waitForSelector('#accueil:not([hidden])', { timeout: 15000 }); await p.evaluate(a => { const i = document.getElementById('age'); i.value = a; i.oninput({ target: i }); }, age);
      if (avant) { await p.waitForTimeout(800); await avant(p, cap); }
      await p.click('#villes .gros:not(.pale)'); await p.waitForFunction(() => VILLE.etat.ecran === 'rue', null, { timeout: 20000 }); await p.waitForTimeout(3500); return { p, cap, ok, E };
    };
    try { await PARTIES[nom](o); console.log(nom + ' : jouée'); } catch (e) { ok(false, e.message.split('\n')[0]); }
    for (const c of ouvertes) await c.close().catch(() => 0);      // une ville fermée ne dessine plus
  };
  const file = VOULUES.slice(), suite = async () => { while (file.length) await une(file.shift()); };
  await Promise.all([suite(), suite()]); await b.close(); console.log(soucis.length ? soucis.length + ' souci(s).' : 'Aucun souci.'); process.exit(soucis.length ? 1 : 0);
})();
