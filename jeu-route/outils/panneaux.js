// node jeu-route/outils/panneaux.js LxH [DOSSIER] : parcourt le carnet des panneaux comme un enfant, à une taille d'écran : le carnet, chaque fiche,
// les quatre jeux (avec une erreur), la chasse, les autres pays, puis revient pour voir si tout est gardé. Mesure débordements et petites touches.
// Il faut un serveur à la racine du site : python3 -m http.server 8811
'use strict';
const { chromium } = require('playwright'), [L, H] = (process.argv[2] || '390x844').split('x').map(Number), D = process.argv[3] === '-' ? '' : process.argv[3], soucis = [];
(async () => {
  const b = await chromium.launch(), p = await (await b.newContext({ viewport: { width: L, height: H }, hasTouch: true })).newPage();
  p.on('pageerror', e => soucis.push('erreur : ' + e.message)); p.on('response', r => { if (r.status() >= 400 && /localhost/.test(r.url())) soucis.push(r.status() + ' ' + r.url()); });
  await p.route(u => !/localhost/.test(u.host), r => r.abort());
  const U = 'http://localhost:8811/', dit = (ok, t) => { if (!ok) soucis.push(t); };
  const mesure = async ou => { const m = await p.evaluate(() => { const r = [], w = innerWidth, fiche = document.querySelector('#fiche:not([hidden])'); if (document.documentElement.scrollWidth > w + 1) r.push('la page déborde');
    (fiche || document).querySelectorAll('button, a, h1, h2, img').forEach(e => { const q = e.getBoundingClientRect(), t = (e.getAttribute('aria-label') || e.textContent || e.src || '').trim().slice(-30); if (!q.width) return; if (q.left < -1 || q.right > w + 1) r.push('sort de l’écran : ' + t); if (e.scrollWidth > e.clientWidth + 1 && /BUTTON|H/.test(e.tagName)) r.push('texte trop long : ' + t); if (e.tagName === 'BUTTON' && Math.min(q.width, q.height) < 44) r.push('petite touche : ' + t); if (e.tagName === 'IMG' && !e.naturalWidth) r.push('image vide : ' + e.src); });
    if (fiche && fiche.scrollHeight > innerHeight + 1) r.push('la fiche ne tient pas : ' + document.getElementById('f-nom').textContent); return [...new Set(r)]; }); m.forEach(x => soucis.push(ou + ' : ' + x)); };
  const photo = async n => { if (D) await p.screenshot({ path: `${D}/pan-${L}-${n}.png` }); }, tape = s => p.evaluate(q => document.querySelector(q).click(), s);
  await p.goto(U + 'joueurs/'); await p.evaluate(() => Joueurs.choisir(Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: '8' }).id));
  await p.goto(U + 'jeu-route/'); await p.waitForTimeout(300); await photo('0-porte'); await p.evaluate(() => [...document.querySelectorAll('.versCarnet')].find(e => e.offsetWidth).click()); await p.waitForURL(/panneaux/); await p.waitForTimeout(400);
  await mesure('carnet'); await photo('1-carnet');
  const n = await p.evaluate(() => Object.keys(Panneaux.P).length); await tape('.signe');
  for (let i = 0; i < n; i++) { await mesure('fiche'); if (i === 5) await photo('2-fiche'); await tape('#f-apres'); }
  await tape('#f-vu'); await tape('#f-ferme'); dit(await p.evaluate(() => document.querySelectorAll('.signe.vu').length === 1), 'le panneau vu dehors n’est pas marqué');
  for (let f = 0; f < 4; f++) {
    await tape('#o-jeu'); if (!f) { await mesure('jeux'); await photo('3-jeux'); } await tape(`.facon[data-i="${f}"]`);
    for (let q = 0; q < 8; q++) { await mesure('jeu ' + f); if (q === 1) { await tape('.rep[data-ok="0"]'); dit(await p.evaluate(() => document.getElementById('mot').textContent.length > 8), 'erreur sans explication'); }
      await tape('.rep[data-ok="1"]'); if (q === 1) { await mesure('jeu ' + f + ' répondu'); await photo('4-jeu' + f); } await tape('#suite'); }
    dit(await p.evaluate(() => !!document.getElementById('encore')), 'pas de fin au jeu ' + f); await mesure('fin'); if (!f) await photo('5-fin'); }
  await tape('#o-chasse'); await tape('.case'); await tape('.case:nth-child(2)'); await mesure('chasse'); await photo('6-chasse'); await tape('#o-ailleurs'); await p.waitForTimeout(200); await mesure('ailleurs'); await photo('7-ailleurs');
  const avant = await p.evaluate(() => [localStorage['route-progres-panneaux'], localStorage['route-progres-journal']]); await p.reload(); await p.waitForTimeout(200);
  dit(JSON.parse(avant[0] || '[]').length >= 10, 'peu de panneaux retenus : ' + avant[0]); dit(await p.evaluate(a => localStorage['route-progres-journal'] === a, avant[1]), 'le journal a changé'); await tape('#o-chasse'); dit(await p.evaluate(() => document.querySelectorAll('.trouve').length === 2), 'la chasse n’est pas gardée');
  for (const x of ['"zut"', '[1,"rien",null]', '{"vus":7,"grille":["x"],"coches":{}}', '{{{']) { await p.evaluate(v => { localStorage['route-progres-journal'] = v; localStorage['route-progres-panneaux'] = v; }, x); await p.reload(); await tape('#o-chasse'); dit(await p.evaluate(() => document.querySelectorAll('.case').length === 9), 'mémoire abîmée mal reprise : ' + x); }
  await b.close(); console.log(`${L}x${H} : ` + ([...new Set(soucis)].join('\n') || 'tout va bien')); process.exit(soucis.length ? 1 : 0);
})();
