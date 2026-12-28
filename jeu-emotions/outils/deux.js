/* Joue les huit histoires des « deux côtés », en commençant par l'un puis par l'autre : chaque loupe, chaque essai, chaque pensée. Vérifie que tout tient à l'écran,
 * que tout est dit, que rien n'est noté ni compté, que l'on peut revenir, et que la voix s'arrête quand on part. Au plus trois pages à la fois.
 *   node jeu-emotions/outils/deux.js [360x640,667x375,390x844,1024x768] [dossier de captures] */
const { chromium } = require('playwright'), http = require('http'), fs = require('fs'), path = require('path');
const RACINE = path.join(__dirname, '../..'), tailles = (process.argv[2] || '360x640,667x375,390x844,1024x768').split(','), dir = process.argv[3], T = { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.json': 'application/json', '.jpg': 'image/jpeg', '.svg': 'image/svg+xml', '.woff2': 'font/woff2' };
const serveur = http.createServer((q, r) => { let f = path.join(RACINE, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; fs.readFile(f, (e, d) => { r.writeHead(e ? 404 : 200, { 'Content-Type': (T[path.extname(f)] || 'application/octet-stream') + '; charset=utf-8' }); r.end(e ? '' : d); }); });
function dansLaPage() {
  // une fausse voix, qui note tout ce qui est dit
  const vrai = performance.now.bind(performance); performance.now = () => vrai() * 8;   // la garde contre le double toucher passe huit fois plus vite
  window.__dit = []; window.__stop = 0;
  Object.defineProperty(window, 'speechSynthesis', { value: { speak: u => window.__dit.push(u.text), cancel: () => { window.__dit = []; window.__stop++; }, getVoices: () => [], addEventListener() {} } });
  window.SpeechSynthesisUtterance = function (t) { this.text = t; };
  window.__voir = () => {
    const r = [], W = innerWidth, B = innerHeight, bo = e => e.getBoundingClientRect(), nom = e => (e.className.baseVal === undefined ? e.className : 'svg') + ' « ' + e.textContent.trim().slice(0, 24) + ' »';
    const p = document.querySelector('#panneau'); if (p.scrollHeight > p.clientHeight + 2) r.push('le panneau défile de ' + (p.scrollHeight - p.clientHeight) + ' px');
    const l = [...document.querySelectorAll('#panneau button, #panneau p, #panneau h2, #barre a, #barre button, #toi, #cadre, .loupe')].filter(e => bo(e).width);
    l.forEach(e => { const b = bo(e); if (b.left < -1 || b.right > W + 1 || b.top < -1 || b.bottom > B + 1) r.push(nom(e) + ' sort de l’écran'); if (/^(A|BUTTON)$/.test(e.tagName) && (b.width < 44 || b.height < 44)) r.push(nom(e) + ' trop petit'); if (e.scrollWidth > e.clientWidth + 2) r.push(nom(e) + ' coupé'); });
    const lo = [...document.querySelectorAll('.loupe')].map(bo); lo.forEach((a, i) => lo.slice(i + 1).forEach(b => { if (Math.hypot(a.x - b.x, a.y - b.y) < 42) r.push('deux loupes l’une sur l’autre'); }));
    const c = bo(document.querySelector('#cadre')); if (c.width < 240) r.push('image trop petite : ' + Math.round(c.width));
    document.querySelectorAll('#scene .pensee, #scene .parole').forEach(e => { const b = bo(e); if (b.left < c.left - 1 || b.right > c.right + 1 || b.top < c.top - 1) r.push('bulle coupée'); });
    // tout ce qui est écrit est dit
    const dit = window.__dit.join(' ').replace(/\s+/g, ' '), net = t => t.replace(/[«»]/g, '').replace(/\s+/g, ' ').trim();
    if (!document.body.classList.contains('muet')) document.querySelectorAll('#panneau .dit, #panneau .pense span, #panneau .choix:not(.penses) b, #panneau .idee > span:last-child, #panneau .vrai span').forEach(e => { if (e.textContent && !dit.includes(net(e.textContent).slice(0, 30))) r.push('pas dit : ' + e.textContent.slice(0, 40)); });
    return r;
  };
}
(async () => {
  await new Promise(r => serveur.listen(0, r)); const U = 'http://localhost:' + serveur.address().port + '/', nav = await chromium.launch(), S = []; let joues = 0;
  const jouer = async ([taille, histoires, vite]) => {
    const [w, h] = taille.split('x').map(Number), c = await nav.newContext({ viewport: { width: w, height: h }, hasTouch: true, reducedMotion: 'reduce' }), p = await c.newPage(); let ou = taille, k = 0;
    const s = t => S.push(ou + ' : ' + t);
    p.on('pageerror', e => s('erreur : ' + e.message)); p.on('response', r => { if (r.status() >= 400) s('absent : ' + r.url()); }); await c.route(u => u.hostname !== 'localhost', r => /fonts\.googleapis/.test(r.request().url()) ? r.fulfill({ contentType: 'text/css', body: '@font-face{font-family:"Baloo 2";font-weight:400 800;src:url(' + U + 'jeu-3d-ocean/moteur/baloo2-latin.woff2) format("woff2")}' }) : r.abort()); await p.addInitScript(dansLaPage);
    await p.goto(U + 'joueurs/'); await p.waitForFunction(() => window.Joueurs); await p.evaluate(() => Joueurs.choisir(Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[1], age: '6' }).id));
    await p.goto(U + 'jeu-emotions/deux.html'); const points = () => p.evaluate(() => JSON.stringify([Joueurs.points && Joueurs.points(), localStorage.getItem('jeu-emotions')])), avant = await points();
    const regarde = async () => { (await p.evaluate(() => window.__voir())).forEach(s); if (dir) await p.screenshot({ path: `${dir}/${taille}-${ou.replace(/\W+/g, '_')}-${String(k++).padStart(2, '0')}.png` }); };
    const touche = async q => { await p.waitForTimeout(50); await p.locator(q).first().click({ timeout: 4000 }); };
    const suite = () => touche('#panneau .suite');
    for (const i of histoires) for (const cote of [0, 1]) {
      ou = taille + ' histoire ' + i + (cote ? ' par b' : ' par a'); k = 0;
      const H = await p.evaluate(i => { const h = DeuxCotes[i]; return { a: h.a.pas.map(x => x.regarde ? 'r' : x.essaie ? 'e' : 'p'), b: h.b.pas.map(x => x.regarde ? 'r' : x.essaie ? 'e' : 'p'), n: h.ensemble.length }; }, i);
      await touche(`.carte[data-i="${i}"]`); await regarde(); await touche(`#panneau .opt[data-i="${cote}"]`);
      const essais = async () => { for (let j = 0; j < 3; j++) { if (j === 0 || !dir) await regarde(); await touche(`#panneau .opt[data-i="${j}"]`); await regarde(); if (j < 2) await touche('#panneau .autre'); } if (await p.locator('#panneau .autre').count()) s('tout est essayé, le bouton reste'); await suite(); };
      const unCote = async l => { for (const x of l) { if (x === 'p') { await regarde(); await suite(); } else if (x === 'e') await essais(); else { await regarde(); if (await p.locator('#panneau .suite').count()) s('on peut passer sans regarder'); for (let j = 0; j < 3; j++) { await touche(`.loupe[data-i="${j}"]`); await regarde(); if (j < 2) await touche('#panneau .autre'); } await suite(); } } };
      await unCote(cote ? H.b : H.a);
      await regarde(); await touche(`#panneau .opt[data-i="${(i + cote) % 3}"]`); await regarde();
      if (cote) { await touche('#panneau .revenir'); await touche('#panneau .opt'); } await suite();
      await unCote(cote ? H.a : H.b); await regarde(); await suite();
      for (let n = 0; n < H.n; n++) { if (!dir) await regarde(); if (await p.locator('#panneau .suite').count()) s('on peut passer sans écouter'); await touche('#panneau .opt[data-i="1"]'); await touche('#panneau .opt[data-i="0"]'); if (await p.locator('.pensee').count() !== 2) s('il manque une pensée'); await regarde(); await suite(); }
      await essais(); await regarde(); await suite(); await regarde(); await suite();
      if (!await p.locator(`.carte[data-i="${i}"] i`).count()) s('histoire vécue non marquée'); joues++;
    }
    ou = taille; if (avant !== await points()) s('une histoire a compté : ' + avant + ' puis ' + await points());
    // la liste tient en largeur ; réécouter redit ; couper le son fait taire ; partir aussi
    if (await p.evaluate(() => document.querySelector('#liste').scrollWidth > innerWidth)) s('la liste déborde'); if (dir) await p.screenshot({ path: `${dir}/${taille}-liste.png` });
    await p.evaluate(() => speechSynthesis.cancel()); await p.click('#dis'); if (!await p.evaluate(() => __dit.length)) s('réécouter ne redit rien'); await p.click('#son'); if (await p.evaluate(() => __dit.length)) s('le son coupé parle encore'); await touche('.carte'); if (await p.evaluate(() => __dit.length)) s('muet, il parle'); await p.click('#son');
    const n = await p.evaluate(() => { const n = __stop; dispatchEvent(new Event('pagehide')); return __stop - n; }); if (!n) s('la voix continue quand on part'); await c.close();
  };
  // chaque taille en trois parts, trois pages à la fois
  const file = tailles.flatMap(t => [[t, [0, 1, 2]], [t, [3, 4, 5]], [t, [6, 7]]]); await Promise.all([0, 1, 2].map(async () => { while (file.length) { const x = file.shift(); try { await jouer(x); } catch (e) { S.push(x[0] + ' ' + x[1] + ' : bloqué, ' + e.message.split('\n').slice(0, 3).join(' ')); } } }));
  await nav.close(); serveur.close(); const u = [...new Set(S)]; console.log(joues + ' parties jouées (chaque histoire des deux côtés), ' + u.length + ' souci(s)'); u.slice(0, 40).forEach(x => console.log('  ' + x)); process.exit(u.length ? 1 : 0);
})();
