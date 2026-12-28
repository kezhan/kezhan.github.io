// node jeu-frise/outils/annees.js LxH [DOSSIER|-] [âge] : un enfant fait les douze années de « Pourquoi cette année-là ? », en se trompant à chaque fois, puis les retrouve de tête.
// Contrôle : les données (ordre, niveaux, textes), chaque écran (rien hors de l'écran, touches assez grandes), les progrès et les points, la mémoire abîmée. Serveur : python3 -m http.server 8811
'use strict';
const { chromium } = require('playwright'), A = require('../liste-annees.js'), fs = require('fs'), path = require('path');
const [W, H] = (process.argv[2] || '390x844').split('x').map(Number), DOS = process.argv[3] && process.argv[3] !== '-' ? process.argv[3] : '', AGE = process.argv[4] || '9';
const soucis = new Set(), dit = (ok, t) => { if (!ok) soucis.add(t); };
for (const x of A.liste) {
  const l = [...x.avant.map(q => q[0]), x.an, ...x.apres.map(q => q[0])];
  dit(l.length === 5 && l.every((v, i) => !i || v > l[i - 1]), x.id + ' : années en désordre ' + l.join());
  dit(x.pq.length === 3 && x.dit.length > 80 && x.dit.length < 330 && x.src.startsWith('https://') && x.truc && x.mvt, x.id + ' : fiche incomplète, ' + x.dit.length);
  dit(!x.q.includes(String(x.an)), x.id + ' : la réponse est dans la question'); dit(fs.existsSync(path.join(__dirname, '..', x.img)), x.id + ' : image');
}
function regarder() {                                             // dans la page
  const r = []; if (document.documentElement.scrollWidth > innerWidth + 1) r.push('page trop large');
  document.querySelectorAll('button, a, h1, #bulle, .file > div, .mvt, .truc').forEach(e => {
    if (e.closest('#frise')) return;                              // la grande frise défile
    const q = e.getBoundingClientRect(), t = (e.textContent || e.id).trim().slice(0, 28); if (!q.width) return;
    if (q.left < -1 || q.right > innerWidth + 1) r.push('dépasse : ' + t);
    if (['BUTTON', 'A'].includes(e.tagName) && Math.min(q.width, q.height) < 43) r.push('petite touche : ' + t);
    if (e.scrollWidth > e.clientWidth + 2) r.push('coupé : ' + t);
  });
  if (['undefined', 'NaN'].some(x => document.body.innerText.includes(x))) r.push('texte cassé');
  if (document.body.dataset.ecran !== 'accueil' && document.documentElement.scrollHeight > innerHeight + 2) r.push('il faut défiler de ' + (document.documentElement.scrollHeight - innerHeight));
  return r;
}
(async () => {
  const b = await chromium.launch(), p = await (await b.newContext({ viewport: { width: W, height: H }, hasTouch: true })).newPage(), U = 'http://localhost:8811/';
  p.setDefaultTimeout(15000); p.on('pageerror', e => soucis.add('erreur : ' + e.message));
  p.on('response', r => { if (r.url().includes('localhost') && r.status() > 399) soucis.add('absent : ' + r.url()); }); await p.route(u => !u.host.includes('localhost'), r => r.abort());
  const E = () => p.evaluate(() => PagesAnnees.etat()), photo = async n => { if (DOS) await p.screenshot({ path: DOS + '/an-' + W + '-' + AGE + '-' + n + '.png' }); };
  const mesure = async ou => { await p.waitForTimeout(250); (await p.evaluate(regarder)).forEach(x => soucis.add(ou + ' : ' + x)); await photo(ou); };
  const faux = async (sel) => { if (await p.locator(sel).count()) await p.locator(sel).first().click(); };
  try {
    await p.goto(U + 'joueurs/');
    await p.evaluate(x => { Joueurs.choisir(Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: x }).id); localStorage.setItem('frise-v1-journal', '{"muet":true}'); }, AGE);
    await p.goto(U + 'jeu-frise/'); await p.waitForSelector('#versAnnees'); await mesure('00-frise'); await p.click('#versAnnees'); await p.waitForFunction(() => window.PagesAnnees); await mesure('01-accueil');
    const petit = (await E()).petit; dit(petit === (+AGE < 7), 'petit : ' + petit);
    for (const x of A.liste) {
      await p.evaluate(id => PagesAnnees.ouvrir(id), x.id); await mesure(x.id + '-1');
      if (petit) { await faux('.rep [data-bon="0"]'); await p.click('.rep [data-bon="1"]'); }
      else { await p.evaluate(() => { const i = document.getElementById('curseur'); i.value = 1650; i.dispatchEvent(new Event('input')); }); await p.click('.regle button:last-child'); dit((await p.textContent('.vue .an')) === '1660', x.id + ' : curseur'); await p.click('.gros'); }
      dit((await p.textContent('#bulle')).includes(String(x.an)), x.id + ' : l’année n’est pas dite'); await mesure(x.id + '-2');
      await faux('.rep [data-bon="0"]'); await p.click('.rep [data-bon="1"]'); dit((await p.textContent('#bulle')).length > 80, x.id + ' : pas d’explication'); await mesure(x.id + '-3'); await p.click('.gros');
      const n = await p.locator('.ligne button').count(); dit(n === (petit ? 2 : 4), x.id + ' : ' + n + ' à ranger'); await mesure(x.id + '-4');
      await p.locator('.ligne [data-rang="' + (petit ? 2 : 4) + '"]').click(); dit(await p.locator('.ligne button').count() === n, x.id + ' : mauvais ordre accepté');
      for (let i = 0; i < n + 1; i++) if (await p.locator('.ligne [data-rang="' + i + '"]').count()) await p.click('.ligne [data-rang="' + i + '"]');
      await p.waitForSelector('.mvt'); await mesure(x.id + '-5'); dit((await E()).faits[x.id] === 1, x.id + ' : pas gardé');
    }
    await p.reload(); await p.waitForFunction(() => window.PagesAnnees); await p.click('#maison'); await mesure('02-accueil-plein');
    for (const x of A.liste) { await p.click('[data-id="' + x.id + '"]'); dit(await p.locator('.quatre button').count() === 4, x.id + ' : rappel'); if (x.id === 'vapeur') await mesure('03-rappel'); await faux('.rep [data-bon="0"]'); await p.click('.rep [data-bon="1"]'); await p.waitForSelector('.mvt'); await p.click('#maison'); }
    dit(await p.evaluate(() => Joueurs.compte(Joueurs.actif().id).solde) > 0, 'aucun point');
    await p.evaluate(() => localStorage.setItem('frise-v1-annees', '{"faits":[3,')); await p.reload(); await p.waitForFunction(() => window.PagesAnnees); dit(!Object.keys((await E()).faits).length, 'mémoire abîmée');
  } catch (e) { soucis.add('PANNE ' + e.message.split('\n')[0]); await photo('panne'); }
  await b.close(); console.log(W + 'x' + H + ', ' + AGE + ' : ' + (soucis.size ? soucis.size + ' souci(s)\n  ' + [...soucis].join('\n  ') : 'tout va bien')); process.exit(soucis.size ? 1 : 0);
})();
