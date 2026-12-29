// node jeu-aeroport/outils/vitesse.js LxH [DOSSIER|-] [âge] : un enfant suit « C'est rapide comment ? », en se trompant une fois à chaque question. Serveur : python3 -m http.server 8811
// Contrôle : curseurs, boutons, bonne et mauvaise réponse, calcul, mesure au chronomètre, sommaire, rien hors de l'écran, touches assez grandes, progrès gardés.
'use strict';
const { chromium } = require('playwright'), [W, H] = (process.argv[2] || '390x844').split('x').map(Number), DOS = process.argv[3] && process.argv[3] !== '-' ? process.argv[3] : '', AGE = process.argv[4] || '9';
const soucis = new Set(), dit = (ok, t) => { if (!ok) soucis.add(t); };
function regarder() {                                             // dans la page
  const r = [], pa = document.getElementById('panneau').getBoundingClientRect(), som = !document.getElementById('sommaire').hidden;
  if (document.documentElement.scrollWidth > innerWidth + 1) r.push('page trop large');
  document.querySelectorAll(som ? 'header > *, #tuiles button' : 'header > *, #panneau button, #panneau h1, #panneau p').forEach(e => {
    const q = e.getBoundingClientRect(), t = (e.textContent || e.id).trim().slice(0, 25); if (!q.width) return;
    if (q.left < -1 || q.right > innerWidth + 1) r.push('dépasse : ' + t);
    if (['BUTTON', 'A'].includes(e.tagName) && Math.min(q.width, q.height) < 43) r.push('petite touche : ' + t);
    if (e.scrollWidth > e.clientWidth + 2) r.push('coupé : ' + t);
  });
  if (['undefined', 'NaN', 'Infinity'].some(x => document.body.innerText.includes(x))) r.push('texte cassé');
  const s = document.querySelector('#reponses:not(.fini):not(:empty)');
  if (s && !som && s.getBoundingClientRect().bottom > pa.bottom + 1) r.push('réponses sous le pli de ' + Math.round(s.getBoundingClientRect().bottom - pa.bottom));
  return r;
}
(async () => {
  const b = await chromium.launch(), p = await (await b.newContext({ viewport: { width: W, height: H }, hasTouch: true })).newPage(), U = 'http://localhost:8811/';
  p.on('pageerror', e => soucis.add('erreur : ' + e.message));
  p.on('response', r => { if (r.url().includes('localhost') && r.status() > 399) soucis.add('absent : ' + r.url()); });
  await p.route(u => !u.host.includes('localhost'), r => r.abort());
  const E = () => p.evaluate(() => JSON.parse(JSON.stringify(Vitesse.etat())));
  const photo = async n => { if (DOS) await p.screenshot({ path: DOS + '/vi-' + W + '-' + AGE + '-' + n + '.png' }); };
  const mesure = async ou => { await p.waitForTimeout(400); (await p.evaluate(regarder)).forEach(x => soucis.add(ou + ' : ' + x)); await photo(ou); };
  const regler = (id, v) => p.evaluate(([id, v]) => { const e = document.getElementById(id); e.value = v; e.dispatchEvent(new Event('input', { bubbles: true })); }, [id, v]);
  try {
    await p.goto(U + 'joueurs/');
    await p.evaluate(x => { Joueurs.choisir(Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: x }).id); localStorage.setItem('aeroport-v1-journal', '{"muet":true}'); }, AGE);
    await p.goto(U + 'jeu-aeroport/vol.html'); await p.waitForSelector('#versVitesse'); await p.waitForTimeout(400); await photo('00-vol');
    await p.click('#versVitesse'); await p.waitForURL('**/vitesse.html*'); await p.waitForFunction(() => window.Vitesse);
    const n = await p.evaluate(() => Vitesse.P.length);
    for (let i = 0; i < n; i++) {
      const id = (await E()).id, nom = (i + 1) + '-' + id; dit((await E()).k === i, nom + ' : mauvais ordre'); await mesure(nom);
      for (const g of await p.$$('#reglages input')) {
        const x = await g.evaluate(e => e.value); await g.focus(); await p.keyboard.press('ArrowRight');
        if (await g.evaluate(e => e.value) === x) await p.keyboard.press('ArrowLeft');
        dit(await g.evaluate(e => e.value) !== x, nom + ' : curseur ' + await g.evaluate(e => e.id));
      }
      if (id === 'terre') { await regler('r-lat', 75); await mesure(nom + '-nord'); }
      if (id === 'echelle') for (const z of [0, 5, 9]) { await regler('r-z', z); await p.waitForTimeout(900); await mesure(nom + '-z' + z); }
      if (await p.$('#action')) { await p.click('#action'); if (id === 'saut') await p.waitForTimeout(5200); await mesure(nom + '-action'); if (id === 'saut') await p.click('#action'); }
      if (id === 'moi') {
        await p.click('[data-d="20"]'); await p.click('#chrono'); await p.waitForTimeout(5000); await p.click('#chrono');
        const v = (await E()).V.moi; dit(v > 11 && v < 15, 'chrono : ' + v); await mesure(nom + '-mesure');
        await p.click('#chrono'); await p.waitForTimeout(700); await p.click('#chrono');
        dit((await p.locator('#explique').first().evaluate(e => e.textContent)).includes('recommence'), 'une vitesse impossible passe'); dit((await E()).V.moi === v, 'la mesure impossible est gardée'); break;
      }
      await p.click('[data-r="1"]'); dit(await p.isDisabled('[data-r="1"]'), nom + ' : erreur acceptée');
      await p.click('[data-r="0"]'); dit(!(await p.isHidden('#suite')), nom + ' : pas de suite');
      if (id === 'gaz') { await p.waitForTimeout(5000); await photo(nom + '-milieu'); await p.waitForFunction(() => Vitesse.etat().V.v === 900, null, { timeout: 60000 }); dit((await E()).V.n >= 3, 'personne n’est dépassé : ' + (await E()).V.n); }
      if (id === 'chemin') { await p.waitForTimeout(1500); await photo(nom + '-milieu'); await p.waitForFunction(() => Vitesse.etat().V.t >= 7.99, null, { timeout: 90000 }); }
      if (id === 'soleil') { await p.waitForTimeout(5000); const V = (await E()).V; dit(Math.abs(V.p - Math.PI) < .12, 'le Soleil ne s’arrête pas : ' + V.p); }
      await mesure(nom + '-ok');
      if (!(await p.isHidden('#voir'))) { await p.click('#voir'); dit(!(await p.isHidden('#calcul')), nom + ' : calcul'); await mesure(nom + '-calcul'); }
      await p.click('#apres');
    }
    await p.click('#liste'); await mesure('sommaire'); dit(await p.$$eval('#tuiles .fait', l => l.length) === n, 'sommaire');
    await p.click('[data-k="3"]'); dit((await E()).k === 3, 'sommaire : choix');
    await p.reload(); await p.waitForFunction(() => window.Vitesse); dit(Object.keys((await E()).faits).length === n, 'progrès perdus');
    dit(await p.evaluate(() => Joueurs.compte(Joueurs.actif().id).solde) > 0, 'aucun point');
    await p.evaluate(() => localStorage.setItem('aeroport-v1-vitesse', '{"faits":[3,')); await p.reload(); await p.waitForFunction(() => window.Vitesse);
  } catch (e) { soucis.add('PANNE ' + e.message.split('\n')[0]); await photo('panne'); }
  await b.close(); console.log(W + 'x' + H + ', ' + AGE + ' : ' + (soucis.size ? soucis.size + ' souci(s)\n  ' + [...soucis].join('\n  ') : 'tout va bien')); process.exit(soucis.size ? 1 : 0);
})();
