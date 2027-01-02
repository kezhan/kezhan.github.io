/* node joueurs/outils/cinema.js [LxH] : le petit cinéma. La page, un sujet, un de nos films du début à la fin, la fermeture, le cinéma fermé par un parent, et la petite carte
 * proposée au sommaire après une réussite. Dans une autre langue (outils-jeux/langues.js jouer joueurs/outils/cinema.js), la carte ne propose que nos films. Aucune vidéo de YouTube n'est ouverte. */
const http = require('http'), fs = require('fs'), path = require('path'), os = require('os'), { chromium } = require('playwright'), R = path.join(__dirname, '..', '..'), [w, h] = (process.argv[2] || '1180x820').split('x').map(Number), S = process.env.S || os.tmpdir();
const T = { html: 'text/html', js: 'text/javascript', css: 'text/css', json: 'application/json', svg: 'image/svg+xml', jpg: 'image/jpeg', png: 'image/png', webp: 'image/webp', woff2: 'font/woff2', mp4: 'video/mp4' };
let ko = 0; const ok = (v, t) => { console.log((v ? '✓ ' : '✗ ') + t); if (!v) ko++; };
(async () => {
  const s = http.createServer((q, r) => { let f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith(path.sep)) f += 'index.html'; fs.readFile(f, (e, d) => { r.writeHead(e ? 404 : 200, { 'Content-Type': T[f.split('.').pop()] || 'application/octet-stream' }); r.end(e ? '' : d); }); }).listen(0);
  const U = 'http://localhost:' + s.address().port, b = await chromium.launch(), c = await b.newContext({ viewport: { width: w, height: h } }), p = await c.newPage(), erreurs = []; p.on('pageerror', e => erreurs.push(e.message)); c.setDefaultTimeout(8000);
  await c.route(u => u.hostname !== 'localhost', r => r.abort());
  await p.goto(U + '/videos/?langue=' + (process.env.LANGUE_ROBOT || '')); await p.waitForSelector('#liste li'); await p.waitForTimeout(600);
  const anglais = await p.evaluate(() => !!(window.Langues && Langues.active)), nom = (anglais ? 'en' : 'fr') + w;
  const large = () => p.evaluate(() => document.documentElement.scrollWidth - innerWidth);
  ok(await p.evaluate(() => document.querySelectorAll('#liste li').length === VIDEOS.length), 'toutes les vidéos sont là'); ok(await large() <= 0, 'rien ne dépasse en largeur'); await p.screenshot({ path: S + '/cinema-' + nom + '-1.png' });
  await p.locator('#tri button').nth(1).click(); ok(await p.evaluate(() => [...document.querySelectorAll('#liste li')].filter(l => !l.hidden).every(l => l.dataset.theme === 'maths')), 'le sujet choisi est seul affiché'); await p.screenshot({ path: S + '/cinema-' + nom + '-2.png' });
  await p.evaluate(() => Cinema.lire(VIDEOS[0])); await p.waitForTimeout(700); await p.screenshot({ path: S + '/cinema-' + nom + '-3.png' });
  const mot = s => p.evaluate(s => { const e = document.querySelector('#cinema').shadowRoot.querySelector(s); return e ? e.textContent : ''; }, s);
  ok((await mot('h2')).length > 5 && (await mot('.s')).length > 5, 'le film s’ouvre avec son titre');
  await p.evaluate(() => { const v = document.querySelector('#cinema').shadowRoot.querySelector('video'); v.dispatchEvent(new Event('ended')); v.onended && document.querySelector('#cinema').shadowRoot.querySelector('video') && v.onended(); }); await p.waitForTimeout(300); await p.screenshot({ path: S + '/cinema-' + nom + '-4.png' });
  ok(!!(await mot('.encore')), 'à la fin : revenir ou revoir'); await p.evaluate(() => document.querySelector('#cinema').shadowRoot.querySelector('.e .oui').click()); ok(await p.evaluate(() => !document.querySelector('#cinema')), 'retour referme le film');
  await p.evaluate(() => localStorage.setItem('joueurs-videos', 'non')); await p.reload(); await p.waitForTimeout(700); ok(await p.evaluate(() => !document.querySelector('#liste li') && document.querySelector('#tri').hidden), 'un parent peut fermer le cinéma'); await p.screenshot({ path: S + '/cinema-' + nom + '-5.png' });
  await p.evaluate(() => { localStorage.removeItem('joueurs-videos'); const a = Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: '8' }); Joueurs.choisir(a.id); });
  for (const jeu of ['jeu-calcul', 'jeu-3d-volcan']) {
    await p.goto(U + '/videos/'); const id = await p.evaluate(jeu => { const j = Joueurs.actif(); if (!j) return ''; sessionStorage.setItem('joueurs-video-attente', JSON.stringify({ jeu, j: j.id, t: Date.now() })); return j.id; }, jeu); if (!id) { ok(false, 'pas de joueur'); break; }
    await p.goto(U + '/jeux/'); await p.waitForTimeout(3500); if (jeu === 'jeu-calcul' || !anglais) await p.waitForSelector('#cinema-carte', { state: 'attached', timeout: 9000 }).catch(() => 0); const carte = await p.evaluate(() => { const c = document.querySelector('#cinema-carte'); return c ? c.shadowRoot.querySelector('b').textContent : ''; }); await p.screenshot({ path: S + '/cinema-' + nom + '-carte-' + jeu + '.png' });
    if (jeu === 'jeu-calcul' || !anglais) ok(carte.length > 4, 'après ' + jeu + ', la carte propose : ' + carte); else ok(!carte, 'après ' + jeu + ', rien : ses vidéos sont en français');
  }
  ok(!erreurs.length, 'aucune erreur' + (erreurs.length ? ' : ' + erreurs.join(' | ') : '')); console.log(w + 'x' + h + ' : ' + ko + ' échec(s).'); await b.close(); s.close(); process.exit(ko ? 1 : 0);
})();
