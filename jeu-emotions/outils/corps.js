/* Joue « Mon corps est à moi » : chaque réponse de chaque situation, aux trois marches. Vérifie que tout tient à l'écran, que tout est dit, que rien n'est noté ni gardé.
 *   node jeu-emotions/outils/corps.js [360x640,667x375,390x844,1024x768] [dossier de captures] */
/* En anglais : node outils-jeux/langues.js jouer jeu-emotions/outils/corps.js [mêmes options] */
'use strict';
const { chromium } = require('playwright'), http = require('http'), fs = require('fs'), path = require('path');
const RACINE = path.join(__dirname, '../..'), tailles = (process.argv[2] || '360x640,667x375,390x844,1024x768').split(','), dir = process.argv[3] === '-' ? '' : process.argv[3], T = { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.json': 'application/json', '.woff2': 'font/woff2' };
const serveur = http.createServer((q, r) => { let f = path.join(RACINE, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; fs.readFile(f, (e, d) => { r.writeHead(e ? 404 : 200, { 'Content-Type': (T[path.extname(f)] || 'application/octet-stream') + '; charset=utf-8' }); r.end(e ? '' : d); }); });
function dansLaPage() {
  const vrai = performance.now.bind(performance); performance.now = () => vrai() * 8; window.__dit = [];
  Object.defineProperty(window, 'speechSynthesis', { value: { speak: u => window.__dit.push(u.text), cancel: () => { window.__dit = []; }, getVoices: () => [], addEventListener() {} } }); window.SpeechSynthesisUtterance = function (t) { this.text = t; };
  window.__voir = () => {
    const r = [], W = innerWidth, B = innerHeight, bo = e => e.getBoundingClientRect(), P = document.querySelector('#panneau'), jeu = P.offsetParent; if (jeu && P.scrollHeight > P.clientHeight + 2) r.push('le panneau défile de ' + (P.scrollHeight - P.clientHeight));
    [...document.querySelectorAll('button, #barre a, #panneau p, #panneau h2, #cadre')].filter(e => bo(e).width).forEach(e => { const b = bo(e), n = e.textContent.trim().slice(0, 30); if (b.left < -1 || b.right > W + 1 || jeu && (b.top < -1 || b.bottom > B + 1)) r.push('sort : ' + n); if (/A|BUTTON/.test(e.tagName) && (b.width < 44 || b.height < 44)) r.push('petit : ' + n); if (e.scrollWidth > e.clientWidth + 2) r.push('coupé : ' + n); });
    const c = bo(document.querySelector('#cadre')); if (jeu && c.width && c.width < 230) r.push('image petite ' + Math.round(c.width)); document.querySelectorAll('#scene .parole').forEach(e => { const b = bo(e); if (b.left < c.left - 1 || b.right > c.right + 1 || b.top < c.top - 1) r.push('bulle coupée'); });
    const net = t => t.replace(/[«»“”‘]/g, '').replace(/\s+/g, ' ').trim(), dit = net(window.__dit.join(' ')); if (jeu) P.querySelectorAll('.dit, .ask, .opt b, .ligne span').forEach(e => { if (!dit.includes(net(e.textContent))) r.push('pas dit : ' + e.textContent.slice(0, 40)); }); return r;
  };
}
(async () => {
  await new Promise(r => serveur.listen(0, r)); const U = 'http://localhost:' + serveur.address().port + '/', nav = await chromium.launch(), S = new Set(); let vus = 0;
  const jouer = async taille => {
    const [w, h] = taille.split('x').map(Number), c = await nav.newContext({ viewport: { width: w, height: h }, hasTouch: true, reducedMotion: 'reduce' }), p = await c.newPage(); let ou = taille, k = 0; const s = t => S.add(taille + ' ' + ou + ' : ' + t);
    p.on('pageerror', e => s('erreur ' + e.message)); p.on('response', r => { if (r.status() >= 400) s('absent ' + r.url()); });
    await c.route(u => u.hostname !== 'localhost', r => /fonts\.googleapis/.test(r.request().url()) ? r.fulfill({ contentType: 'text/css', body: '@font-face{font-family:"Baloo 2";font-weight:400 800;src:url(' + U + 'jeu-3d-ocean/moteur/baloo2-latin.woff2) format("woff2")}' }) : r.abort()); await p.addInitScript(dansLaPage);
    await p.goto(U + 'joueurs/'); await p.waitForFunction(() => window.Joueurs); await p.evaluate(() => { Joueurs.choisir(Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[1], age: '6' }).id); });
    await p.goto(U + 'jeu-emotions/corps.html'); await p.waitForSelector('.carte'); await p.waitForTimeout(400);
    const etat = () => p.evaluate(() => JSON.stringify([Joueurs.points && Joueurs.points(), localStorage.getItem('jeu-emotions'), Object.keys(localStorage).sort()])), avant = await etat();
    const regarde = async () => { await p.waitForTimeout(60); vus++; (await p.evaluate(() => window.__voir())).forEach(s); if (dir) await p.screenshot({ path: `${dir}/${taille}-${String(k++).padStart(3, '0')}.png` }); }, touche = async q => { await p.waitForTimeout(40); await p.locator(q).first().click({ timeout: 4000 }); };
    await regarde(); if (await p.locator('.prochaine').count() !== 1) s('pas de marche conseillée');
    for (const m of [1, 2, 3]) {
      await touche(`.carte[data-m="${m}"]`); const L = await p.evaluate(m => MonCorps[m].map(x => [x.id, x.c.map(c => !!c.ok)]), m);
      for (const [id, c] of L) { ou = m + ' ' + id; await regarde(); for (const faux of c.map((x, i) => x ? -1 : i).filter(i => i >= 0)) { await touche(`.opt[data-i="${faux}"]`); await regarde(); if (await p.locator('#panneau .suite').count()) s('on passe sans avoir trouvé'); await touche('.autre'); } await touche(`.opt[data-i="${c.indexOf(true)}"]`); await regarde(); if (await p.locator('.autre').count()) s('« autrement » reste'); await touche('.suite'); }
      ou = m + ' main'; await regarde(); await touche('.suite'); if (m > 1) { ou = 'aide'; await regarde(); if (await p.evaluate(() => [...document.querySelectorAll('.ligne b')].map(b => b.innerText).join('|')) !== '119|3018|116 111|0800 1111') s('un numéro d’aide a changé'); if (!await p.evaluate(() => __dit.join(' ').includes('1, 1, 6, 1, 1, 1'))) s('un numéro mal dit'); await touche('.suite'); } await p.waitForSelector('.carte');
    }
    ou = 'grands'; await touche('#grands'); await regarde(); await touche('#maison'); await touche('#aider'); await touche('#maison'); if (avant !== await etat()) s('quelque chose a été gardé ou compté');
    await p.click('#dis'); if (!await p.evaluate(() => __dit.length)) s('réécouter ne dit rien'); await p.click('#son'); if (await p.evaluate(() => __dit.length)) s('muet, il parle'); await c.close();
  };
  await Promise.all(tailles.map(t => jouer(t).catch(e => S.add(t + ' bloqué : ' + e.message.split('\n').slice(0, 3).join(' '))))); await nav.close(); serveur.close();
  console.log(vus + ' écrans, ' + S.size + ' souci(s)'); [...S].slice(0, 40).forEach(x => console.log('  ' + x)); process.exit(S.size ? 1 : 0);
})();
