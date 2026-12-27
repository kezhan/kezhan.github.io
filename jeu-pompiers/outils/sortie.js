// node jeu-pompiers/outils/sortie.js LxH [DOSSIER] : vit les trois sorties de « Au feu ! » avec de vrais gestes, en se trompant à chaque choix.
// Contrôle : une explication à chaque erreur, rien hors de l'écran, touches assez grandes, sorties et coches gardées, mémoire abîmée. Serveur : python3 -m http.server 8811
'use strict';
const { chromium } = require('playwright'), [W, H] = (process.argv[2] || '390x844').split('x').map(Number), DOS = process.argv[3] === '-' ? '' : process.argv[3], soucis = new Set();
(async () => {
  const b = await chromium.launch(), p = await (await b.newContext({ viewport: { width: W, height: H } })).newPage(), U = 'http://localhost:8811/', dit = (ok, t) => { if (!ok) soucis.add(t); };
  p.on('pageerror', e => soucis.add('erreur : ' + e.message)); await p.route(u => !/localhost/.test(u.host), r => r.abort());
  const attends = ms => p.waitForTimeout(ms), photo = async n => { if (DOS) await p.screenshot({ path: `${DOS}/so-${W}-${n}.png` }); };
  const mesure = async ou => (await p.evaluate(() => { const r = [], w = innerWidth, h = innerHeight, jeu = !document.getElementById('jeu').hidden; if (document.documentElement.scrollWidth > w + 1) r.push('la page déborde en largeur');
    document.querySelectorAll('button, a, h1, h2, #dit').forEach(e => { const q = e.getBoundingClientRect(), t = (e.getAttribute('aria-label') || e.textContent).trim().slice(0, 34); if (!q.width) return; if (q.left < -1 || q.right > w + 1 || jeu && (q.bottom > h + 1 || q.top < -1)) r.push('hors écran : ' + t); if (e.scrollWidth > e.clientWidth + 2 && e.tagName === 'BUTTON') r.push('texte trop long : ' + t); if (e.tagName === 'BUTTON' && Math.min(q.width, q.height) < 43.5) r.push('petite touche : ' + t); });
    const c = document.querySelector('.panneau'); if (jeu && c.scrollHeight > c.clientHeight + 2) r.push('panneau à faire défiler (' + c.scrollHeight + ' > ' + c.clientHeight + ')'); return r; })).forEach(x => soucis.add(ou + ' : ' + x));
  const point = (x, y) => p.evaluate(([x, y]) => { const s = document.querySelector('#scene svg'), q = s.createSVGPoint(); q.x = x; q.y = y; const r = q.matrixTransform(s.getScreenCTM()), z = document.getElementById('scene').getBoundingClientRect(); return [r.x, r.y, r.x >= z.left && r.x <= z.right && r.y >= z.top && r.y <= z.bottom]; }, [x, y]);
  const va = async (x, y, quoi) => { const q = await point(x, y); dit(q[2], 'geste hors de la scène : ' + quoi); await p.mouse.move(q[0], q[1], { steps: 3 }); };
  const fini = async (ou, ms) => { try { await p.waitForFunction(() => !document.getElementById('suite').hidden, null, { timeout: ms || 6000 }); } catch (e) { soucis.add(ou + ' : on ne peut pas continuer'); throw e; } };
  await p.goto(U + 'joueurs/'); await p.evaluate(() => Joueurs.choisir(Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: '7' }).id));
  await p.goto(U + 'jeu-pompiers/'); await p.evaluate(() => [...document.querySelectorAll('.porte')].find(e => e.offsetWidth).click()); await attends(400); await photo('00-caserne');
  dit(await p.evaluate(() => { const a = document.getElementById('auFeu').getBoundingClientRect(); return a.width > 80 && a.left >= 0 && a.right <= innerWidth && a.height >= 44; }), 'la porte « Au feu ! » ne va pas');
  await p.click('#auFeu'); await p.waitForURL(/sortie/); await attends(300); await mesure('menu'); await photo('01-menu');
  const erreurs = async (ou, sel) => { for (const k of await p.$$eval(sel, l => l.filter(e => e.dataset.ok === '0').map(e => e.dataset.k))) { await p.click(`${sel}[data-k="${k}"]`); dit(await p.evaluate(() => document.getElementById('consigne').className === 'non' && document.getElementById('dit').textContent.length > 20), ou + ' : erreur sans explication'); await mesure(ou + ', erreur'); } await p.click(`${sel}[data-ok="1"]`); };
  const H3 = await p.evaluate(() => Sortie.HISTOIRES.map(h => ({ id: h.id, e: h.etapes.map(e => [e[0], e[1]]) })));
  try { for (let i = 0; i < 3; i++) {
    await p.click(`.histoire[data-i="${i}"]`);
    for (let n = 0; n < H3[i].e.length; n++) {
      const [s, sc] = H3[i].e[n], ou = `${H3[i].id} ${n + 1} ${s}`; await attends(120); await mesure(ou); await photo(`${i + 1}${String(n + 1).padStart(2, '0')}-${s}`);
      if (s === 'choix') await erreurs(ou, '.carte');
      if (s === 'porte') await p.evaluate(() => document.querySelector('.porte').dispatchEvent(new MouseEvent('click', { bubbles: true })));
      if (s === 'rampe') { await va(200, 200, ou); await p.mouse.down(); await attends(450); dit(await p.evaluate(() => document.getElementById('consigne').className === 'non'), 'dans la fumée, rien ne se dit'); await photo(`${i + 1}${n + 1}-tousse`); await va(460, 440, ou); await fini(ou, 9000); await p.mouse.up(); }
      if (s === 'linge') { await va(270, 470, ou); await p.mouse.down(); await va(500, 420, ou); await p.mouse.up(); }
      if (s === 'appel') { for (const t of '115') await p.click(`[data-t="${t}"]`); await p.click('[data-t="Appeler"]'); dit(await p.evaluate(() => document.getElementById('consigne').className === 'non'), 'mauvais numéro accepté'); for (const t of '112') await p.click(`[data-t="${t}"]`); await p.click('[data-t="Appeler"]');
        for (let q = 0; q < 4; q++) { await mesure(ou + ', question'); if (!q) await photo(`${i + 1}${n + 1}-question`); await erreurs(ou, '.reponse'); } }
      if (s === 'echelle') { await va(210, 280, ou); await p.mouse.down(); for (let k = 0; k < 40; k++) await va(210 + k * 5, 280 - k * 5.5, ou); await p.mouse.up(); }
      if (s === 'lance') { await va(300, 380, ou); await p.mouse.down(); await attends(250); for (const [x, y] of [[300, 415], [500, 415], [330, 285], [512, 285]]) { await va(x, y, ou); await attends(1250); if (x === 500) await photo(`${i + 1}${n + 1}-eau`); } await p.mouse.up(); }
      await fini(ou); await attends(s === 'choix' && sc === 'sortie' ? 700 : 80); await mesure(ou + ', réussi'); await photo(`${i + 1}${String(n + 1).padStart(2, '0')}-${s}-ok`); await p.click('#suite');
    }
    await attends(150); await mesure('fin'); await photo(`${i + 1}99-fin`); if (!i) await p.click('.coche[data-i="0"]'); await p.click('#autre');
  }
  dit(await p.evaluate(() => JSON.parse(localStorage['pompiers-v1-sorties']).length === 3 && JSON.parse(localStorage['pompiers-v1-journal']).chez.length === 1), 'sorties ou coches pas gardées');
  await p.reload(); dit(await p.evaluate(() => document.querySelectorAll('.histoire.faite').length === 3), 'les sorties faites ne sont pas marquées');
  for (const x of ['"zut"', '[7,null]', '{"chez":3}', '{{{']) { await p.evaluate(v => { localStorage['pompiers-v1-journal'] = v; localStorage['pompiers-v1-sorties'] = v; }, x); await p.reload(); dit(await p.evaluate(() => document.querySelectorAll('.histoire').length === 3), 'mémoire abîmée : ' + x); }
  } catch (e) { soucis.add('arrêt : ' + e.message.split('\n')[0]); await photo('arret'); }
  await b.close(); console.log(`${W}x${H} : ` + ([...soucis].join('\n  ') || 'tout va bien')); process.exit(soucis.size ? 1 : 0);
})();
