// node jeu-mesures/outils/nombres.js LxH [DOSSIER|-] : les sept familles de « C'est combien, en vrai ? », aux trois marches : mauvaise idée, vérification trop courte, puis juste. Données, écrans, progrès, mémoire abîmée. Serveur : python3 -m http.server 8811
'use strict';
const { chromium } = require('playwright'), N = require('../nombres-donnees.js'), [W, H] = (process.argv[2] || '390x844').split('x').map(Number), DOS = process.argv[3] && process.argv[3] !== '-' ? process.argv[3] : '';
const soucis = new Set(), dit = (ok, t) => { if (!ok) soucis.add(t); };
const BUTS = { haut: [5, 60, 27], lourd: [5, 300, 25], papier: [3, 6, 9], temps: [20, 6, 9] };
for (const f of N.FAMILLES) { dit(f.marches.length === 3, f.id); f.marches.forEach((m, i) => { const b = N.but(f, m), s = N.sorte(f, m); dit(m.garde && m.vrai && m.q, f.id + i + ' : textes'); if (BUTS[f.id]) { dit(b === BUTS[f.id][i], f.id + i + ' : ' + b); dit(m.choix.length === 3 && (s === 'echelle' ? f.barreaux.length > b : m.max >= b * 1.25), f.id + i + ' : choix ou curseur'); } if (s === 'ligne') dit(m.liste.every(x => x > 0 && x < m.fin), f.id + i + ' : liste'); }); }
dit(Math.abs(1e6 / 86400 - 11.57) < .01 && Math.abs(1e9 / 86400 / 365.25 - 31.69) < .01 && 1e6 * .1 / 1000 === 100, 'calculs');
function regarder() {
  const r = []; if (document.documentElement.scrollWidth > innerWidth + 1) r.push('trop large'); const q = document.body.dataset.ecran === 'question';
  document.querySelectorAll('button, a, #dit, #titre, .garde, .vrai').forEach(e => { const z = e.getBoundingClientRect(), t = (e.textContent || e.id).trim().slice(0, 26); if (!z.width) return; if (z.left < -1 || z.right > innerWidth + 1 || q && (z.bottom > innerHeight + 1 || z.top < -1)) r.push('dépasse : ' + t); if (/^(A|BUTTON)$/.test(e.tagName) && Math.min(z.width, z.height) < 43) r.push('petit : ' + t); if (e.scrollWidth > e.clientWidth + 2) r.push('coupé : ' + t); });
  if (q) { const s = document.getElementById('scene').getBoundingClientRect(); if (s.height < innerHeight * .3) r.push('dessin trop petit : ' + Math.round(s.height)); document.querySelectorAll('#scene text').forEach(e => { const z = e.getBoundingClientRect(); if (z.left < s.left - 1 || z.right > s.right + 1 || z.top < s.top - 2 || z.bottom > s.bottom + 2) r.push('texte hors du dessin : ' + e.textContent.slice(0, 26)); if (z.height < 12) r.push('texte minuscule : ' + e.textContent.slice(0, 26)); }); }
  if (/undefined|NaN|Infinity/.test(document.body.innerHTML)) r.push('texte cassé'); return r;
}
(async () => {
  const b = await chromium.launch(), p = await (await b.newContext({ viewport: { width: W, height: H }, hasTouch: true })).newPage(), U = 'http://localhost:8811/'; p.setDefaultTimeout(12000); p.on('pageerror', e => soucis.add('erreur : ' + e.message)); p.on('response', r => { if (r.url().includes('localhost') && r.status() > 399) soucis.add('absent : ' + r.url()); }); await p.route(u => !u.host.includes('localhost'), r => r.abort());
  const E = () => p.evaluate(() => JSON.parse(JSON.stringify(PageNombres.etat()))), photo = async n => { if (DOS) await p.screenshot({ path: DOS + '/nb-' + W + '-' + n + '.png' }); }, mesure = async n => { await p.waitForTimeout(200); (await p.evaluate(regarder)).forEach(x => soucis.add(n + ' : ' + x)); await photo(n); };
  const regler = v => p.evaluate(v => { const e = document.getElementById('curseur'); e.value = v; e.dispatchEvent(new Event('input')); }, v);
  try {
    await p.goto(U + 'joueurs/'); await p.evaluate(() => { Joueurs.choisir(Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: '9' }).id); localStorage.setItem('mesures-v1-nombres', '{"muet":true}'); });
    await p.goto(U + 'jeu-mesures/'); await p.waitForTimeout(700); await photo('00-atelier'); await p.click('#versNombres'); await p.waitForFunction(() => window.PageNombres); await mesure('01-accueil');
    for (const f of N.FAMILLES) for (let i = 0; i < 3; i++) {
      const n = f.id + i; await p.evaluate(([a, b]) => PageNombres.ouvrir(a, b), [f.id, i]); let e = await E(); await mesure(n + '-1');
      if (e.but !== null) {
        await p.click('.choix [data-i="1"]'); await p.click('.fort'); dit(!(await E()).fini, n + ' : fini trop tôt'); await mesure(n + '-2'); await regler(Math.round(e.but / 2)); await mesure(n + '-3'); if (e.sorte !== 'echelle') { await regler(f.marches[i].max); await mesure(n + '-4'); await p.click('.fort'); dit(!(await E()).fini, n + ' : trop accepté'); }
        await regler(e.but - 1); await p.click('.regle button:last-child'); dit((await E()).V === e.but, n + ' : bouton plus'); await p.click('.fort');
      } else if (e.sorte === 'ligne') for (let j = 0; j < 3; j++) { e = await E(); dit(e.cible > 0, n); await regler(j ? e.cible : 0); await p.click('.fort'); await mesure(n + '-r' + j); if (j < 2) await p.click('.fort'); }
      else if (e.sorte === 'foule') { await regler(e.cible); await mesure(n + '-2'); await p.click('.fort'); }
      else { await p.click('#chrono'); await mesure(n + '-2'); await p.waitForTimeout(1100); await p.click('#chrono'); }
      e = await E(); dit(e.fini && e.faits[n] === 1, n + ' : pas fini'); await mesure(n + '-9');
    }
    await p.click('#maison'); await mesure('02-plein'); await p.click('[data-id="haut"]'); dit((await E()).id === 'haut', 'rejouer'); await p.reload(); await p.waitForFunction(() => window.PageNombres); dit(Object.keys((await E()).faits).length === 21, 'progrès');
    dit(await p.evaluate(() => Joueurs.compte(Joueurs.actif().id).solde) > 0, 'aucun point'); await p.evaluate(() => localStorage.setItem('mesures-v1-nombres', '{"faits":[')); await p.reload(); await p.waitForFunction(() => window.PageNombres); dit(!Object.keys((await E()).faits).length, 'mémoire abîmée');
  } catch (e) { soucis.add('PANNE ' + e.message.split('\n')[0]); await photo('panne'); }
  await b.close(); console.log(W + 'x' + H + ' : ' + (soucis.size ? soucis.size + ' souci(s)\n  ' + [...soucis].join('\n  ') : 'tout va bien')); process.exit(soucis.size ? 1 : 0);
})();
