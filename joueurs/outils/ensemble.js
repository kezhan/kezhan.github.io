#!/usr/bin/env node
// node joueurs/outils/ensemble.js [dossier] : « Jouer ensemble » et le signe « avec qui » de l'accueil des jeux, à quatre tailles et à plusieurs âges. Avec un dossier : une image de chaque page.
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), { chromium } = require('playwright'), R = path.join(__dirname, '../..'), D = process.argv[2], T = { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.svg': 'image/svg+xml', '.webp': 'image/webp', '.png': 'image/png', '.jpg': 'image/jpeg', '.woff2': 'font/woff2' };
const srv = http.createServer((q, r) => { let f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; fs.readFile(f, (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': T[path.extname(f)] || 'application/octet-stream' }); r.end(e ? '' : b); }); }); let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } };
if (D) fs.mkdirSync(D, { recursive: true });
srv.listen(0, async () => {
  const U = 'http://localhost:' + srv.address().port + '/', b = await chromium.launch();
  await Promise.all([[1024, 768], [768, 1024], [390, 844], [844, 390]].map(async ([w, h]) => {
    const c = await b.newContext({ viewport: { width: w, height: h }, hasTouch: true }), p = await c.newPage(), t = w + ' × ' + h + ' : '; p.on('pageerror', e => ok(false, t + e.message)); p.on('response', r => r.status() > 399 && ok(false, t + r.url()));
    const taille = async (ou, vis) => {
      const z = await p.evaluate(() => { const v = e => { const r = e.getBoundingClientRect(); return r.width && r.height && !e.closest('[hidden]') && !e.closest('[inert]'); }, pg = document.querySelector('.page:not([hidden])') || document.documentElement; return { large: pg.scrollWidth - pg.clientWidth, petits: [...document.querySelectorAll('main a, main button')].filter(v).map(e => [e.textContent.trim().slice(0, 20), e.getBoundingClientRect()]).filter(x => x[1].height < 44).map(x => x[0]), coupes: [...document.querySelectorAll('.avec, h3, #liste b')].filter(v).filter(e => e.scrollWidth > e.clientWidth + 1).map(e => e.textContent) }; });
      ok(z.large < 1, t + ou + ' déborde de ' + z.large); ok(!z.petits.length, t + ou + ' trop petit : ' + z.petits); ok(!z.coupes.length, t + ou + ' coupé : ' + z.coupes); if (D) await p.screenshot({ path: path.join(D, w + '-' + vis + '.png') });
    };
    // sans joueur : on choisit un âge
    await p.goto(U + 'joueurs/ensemble.html'); ok(await p.locator('#qui button').count() === 7, t + 'sept âges sans joueur'); ok(await p.locator('#idees li').count() === 3, t + 'trois idées sans joueur');
    await p.evaluate(() => { [['Léa', 4], ['Tom', 7], ['Zoé', 9]].forEach(x => Joueurs.creer({ nom: x[0], perso: 'panda', couleur: Joueurs.COULEURS[3], age: x[1] })); Joueurs.choisir(Joueurs.liste()[0].id); }); await p.reload();
    for (const [nom, age] of [['Léa', 4], ['Tom', 7], ['Zoé', 9]]) {
      await p.tap('#qui button:has-text("' + nom + '")'); const lire = () => p.locator('#idees li').evaluateAll(l => l.map(e => e.dataset.jeu)), un = await lire(), vus = new Set(un);
      const mal = await p.evaluate(a => { const net = t => (typeof t === 'string' ? t : t ? t.textContent : '').replace(/[\s\u00a0]+/g, ' ').trim(); return [...document.querySelectorAll('#idees li')].filter(e => { const x = AVEC_TEXTES[e.dataset.jeu]; return !x[1] || !x[3] || AVEC.ages(e.dataset.jeu)[0] > a || net(e.querySelector('.vous')) !== net('Et vous ?' + x[1]) || net(e.querySelector('.mots > p')) !== net(x[0]); }).map(e => e.dataset.jeu); }, age); ok(un.length === 3 && new Set(un).size === 3 && !mal.length, t + age + ' : trois idées justes ' + un + ' / ' + mal);
      for (let i = 0; i < 12; i++) { await p.tap('#autres'); const l = await lire(); ok(new Set(l).size === 3, t + age + ' : trois idées à chaque fois ' + l); if (i === 0) ok(!l.some(d => un.includes(d)), t + age + ' : d’autres idées, vraiment autres'); l.forEach(d => vus.add(d)); }
      if (w === 1024) console.log(age + ' ans : ' + vus.size + ' idées du soir différentes.');
      let total = 0; for (const niv of ['seul', 'cote', 'ensemble']) { await p.tap('#choix [data-n="' + niv + '"]'); const l = await p.locator('#liste li').count(); total += l; ok(l === +(await p.textContent('#choix [data-n="' + niv + '"] u')), t + niv + ' : le nombre est juste'); }
      ok(total === await p.evaluate(() => Object.keys(AVEC_LISTE).length), t + age + ' : tous les jeux y sont (' + total + ')'); await p.evaluate(() => scrollTo(0, 0)); await taille('ensemble, ' + age, 'ensemble-' + age); await p.evaluate(() => document.querySelector('#tous').scrollIntoView()); await taille('la liste, ' + age, 'liste-' + age);
    }
    // ouvrir un jeu d'ici : c'est pour cet enfant
    await p.tap('#qui button:has-text("Tom")'); await p.locator('#idees a').first().evaluate(a => { a.addEventListener('click', e => e.preventDefault()); a.click(); }); ok(await p.evaluate(() => Joueurs.actif().nom) === 'Tom', t + 'le jeu s’ouvre pour l’enfant choisi');
    // l'accueil des jeux : le signe suit l'âge
    for (const nom of ['Léa', 'Zoé']) {
      await p.goto(U + 'joueurs/ensemble.html'); await p.evaluate(x => Joueurs.choisir(Joueurs.liste().find(j => j.nom === x).id), nom); await p.goto(U + 'jeux/'); await p.waitForTimeout(400); await p.tap('[data-terre="arts"]'); await p.waitForTimeout(400); await p.tap('[data-vers="musique"]'); await p.waitForTimeout(700);
      const z = await p.evaluate(() => { const a = Joueurs.age(Joueurs.actif()); return [...document.querySelectorAll('#ilotJeux a[data-jeu], #liste a.jeu')].filter(e => { const d = e.dataset.jeu || e.getAttribute('href').split('/')[1], s = e.querySelector('.avec'), v = AVEC.pour(d, a); return v ? !s || s.textContent !== AVEC.MOTS[v] : !!s; }).map(e => e.getAttribute('href')); }); ok(!z.length, t + nom + ', signe faux : ' + z); await p.locator('#ilotJeux').evaluate(e => e.scrollIntoView()); await taille('l’île, ' + nom, 'ile-' + nom);
    }
    for (const x of ['joueurs/parents.html', 'jeux/programme.html']) { await p.goto(U + x); await p.waitForTimeout(300); ok(await p.locator('a[href$="ensemble.html"]').first().isVisible(), t + x + ' mène à « Jouer ensemble »'); if (D) await p.screenshot({ path: path.join(D, w + '-' + path.basename(x, '.html') + '.png') }); }
    await c.close();
  }));
  await b.close(); srv.close(); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
});
