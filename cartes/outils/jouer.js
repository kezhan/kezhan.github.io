// node cartes/outils/jouer.js LxH [dossier de captures] [un savoir, joué en entier] : les évolutions jouées pour de vrai. Un savoir monte, le pouvoir devient plus fort, la personne arrive et grandit ; l'erreur revient ; tout reste après rechargement.
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), [L, H] = (process.argv[2] || '1024x768').split('x').map(Number), D = process.argv[3];
const T = { js: 'text/javascript', css: 'text/css', html: 'text/html', webp: 'image/webp', woff2: 'font/woff2', json: 'application/json', svg: 'image/svg+xml' }; let ko = 0, n = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + L + 'x' + H + ' ' + t); } };
const s = http.createServer((q, r) => { let f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': T[f.split('.').pop()] || 'application/octet-stream' }); r.end(e ? '' : b); }); }).listen(0, async () => {
  const B = 'http://127.0.0.1:' + s.address().port + '/', nav = await require('playwright').chromium.launch(), c = await nav.newContext({ viewport: { width: L, height: H }, reducedMotion: 'reduce' }), p = await c.newPage(); p.setDefaultTimeout(6000);
  p.on('pageerror', e => ok(0, e.message)); p.on('response', r => { if (r.status() >= 400 && !/mesure|favicon/.test(r.url())) ok(0, 'absent ' + r.url()); });
  const photo = async t => { if (D) await p.screenshot({ path: path.join(D, 'evo-' + t + '-' + L + '.png') }); };
  const tient = async t => { const x = await p.evaluate(() => { const e = document.querySelector('.evo') || document.body, l = []; if (document.documentElement.scrollWidth > innerWidth + 1 || e.scrollWidth > e.clientWidth + 1) l.push('déborde'); document.querySelectorAll('main button, main a, .epreuve button, .fete button').forEach(b => { const r = b.getBoundingClientRect(); if (r.width && (r.height < 43 || r.width < 43)) l.push('petit ' + b.className + b.textContent.slice(0, 20)); if (b.scrollWidth > b.clientWidth + 2 && !b.querySelector('img,svg')) l.push('coupé ' + b.textContent.slice(0, 30)); }); return l; }); ok(!x.length, t + ' : ' + x.slice(0, 4).join(', ')); };
  // répondre : juste, ou faux une fois
  const repondre = async faux => { let k = 0; while (await p.locator('.epreuve').count() && k++ < 12) { if (faux) { faux = false; await p.click('.q-choix button[data-ok=""]'); await photo('erreur'); await p.click('.q-suite .gros'); } else await p.click('.q-choix button[data-ok="1"]'); await p.waitForTimeout(1000); } };
  try {
    await p.goto(B + 'joueurs/'); await p.evaluate(() => { const j = Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: '9' }); Joueurs.choisir(j.id); localStorage.setItem(Joueurs.album(j), JSON.stringify({ depart: 1, paquets: 0, cartes: { addition: { n: 1 }, x2: { n: 1 }, einstein: { n: 1, e: 1 }, soleil: { n: 1 }, 'baleine-bleue': { n: 1 } } })); });
    if (process.argv[4]) {      // un savoir entier, jusqu'à la dernière étape
      const x = process.argv[4]; await p.clock.install(); await p.goto(B + 'cartes/evolution.html#' + x); await p.waitForSelector('.va');
      while (await p.locator('.va').count()) { await p.click('.va'); while (await p.locator('.epreuve').count()) { await p.locator('.q-choix button[data-ok="1"]').click(); await p.clock.runFor(1000); } await p.click('.fete .gros'); }
      ok(await p.evaluate(h => Evoluer.ou(h) === 13 && Object.values(EVOLUTIONS.savoirs[h].gens).every(g => Album.lire().cartes[g[0]]), x), x + ' : au bout, et toutes ses personnes gagnées'); await photo(x);
      throw Object.assign(new Error('fini'), { fini: 1 });
    }
    await p.goto(B + 'cartes/evolution.html'); await p.waitForSelector('.savoir-tuile'); await p.waitForTimeout(400); ok(await p.locator('.savoir-tuile').count() === 3, 'trois savoirs'); await tient('accueil'); await photo('accueil');
    await p.click('.savoir-tuile >> nth=0'); await p.waitForSelector('.va'); await tient('savoir'); await p.click('.va'); await tient('question'); await photo('question'); await repondre(true); await p.waitForSelector('.fete'); await p.click('.fete .gros');
    ok(await p.evaluate(() => Evoluer.ou('addition')) === 1, 'première étape'); await photo('savoir');
    await p.click('.va'); await repondre(false); await p.waitForSelector('.fete'); await tient('fête'); await photo('fete');
    ok(/Al-Khwârizmî/.test(await p.evaluate(() => document.querySelector('.fete').textContent)), 'la personne du savoir arrive'); await p.click('.fete .gros');
    let e = await p.evaluate(() => ({ f: Album.parId.addition.effet.plus, nom: Album.parId.addition.nom, k: !!Album.lire().cartes.alkhwarizmi, s: Album.parId.soustraction.effet.bouclier })); ok(e.f === 300 && e.nom === 'Addition +300' && e.k && e.s === 400, 'le pouvoir suit ' + JSON.stringify(e));
    await p.goto(B + 'cartes/evolution.html#einstein'); await p.waitForSelector('.chemin'); await tient('vie'); await photo('vie'); const pv = await p.evaluate(() => Album.parId.einstein.pv);
    for (let i = 0; i < 3; i++) { await p.click('.va'); await repondre(false); await p.waitForSelector('.fete'); if (i === 0) await photo('mue'); await p.click('.fete .gros'); }
    e = await p.evaluate(() => ({ n: Evoluer.ou('einstein'), pv: Album.parId.einstein.pv, e: Album.lire().cartes.einstein.e })); ok(e.n === 3 && e.pv > pv && e.e === 1 && !await p.locator('.va').count(), 'Einstein au bout ' + JSON.stringify(e)); await photo('vie-fin');
    await p.goto(B + 'cartes/evolution.html#pakicetus'); await p.waitForSelector('.savoir-tuile'); ok(true, 'une carte non gagnée renvoie à l’accueil');
    // les points de vie sont pour les personnages seulement : un pouvoir dit ce qu'il fait
    const faux = await p.evaluate(() => CARTES.filter(c => { const d = document.createElement('div'); d.innerHTML = Album.carte(c); const pv = !!d.querySelector('.pv, .forces'); return c.sorte === 'perso' ? !pv : pv || !d.querySelector('.effet').textContent || /undefined/.test(d.textContent); }).map(c => c.id)); ok(!faux.length, 'des points de vie mal placés : ' + faux);
    await p.goto(B + 'cartes/'); await p.waitForSelector('.carte'); await p.waitForTimeout(400); await photo('album'); await p.click('.carte[data-id=einstein]'); ok(await p.locator('.fiche a[href="evolution.html#einstein"]').evaluate(x => x.textContent === 'Son histoire'), 'la fiche mène à l’évolution'); await photo('fiche');
    await p.goto(B + 'cartes/duel.html'); await p.waitForSelector('.lancer'); await photo('combat'); for (const f of ['defi', 'paires', 'progres', 'imprimer']) { await p.goto(B + 'cartes/' + f + '.html'); await p.waitForTimeout(500); }
  } catch (x) { if (!x.fini) { ok(0, x.message.split('\n')[0]); await photo('arret'); } }
  await nav.close(); s.close(); console.log(L + 'x' + H + ' : ' + n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
});
