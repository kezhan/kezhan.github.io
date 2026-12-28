// node univers/outils/cartes.js LxH [dossier] [--part=1/2] : joue toutes « Les grandes cartes », avec des erreurs. Chaque idée, chaque « et pourquoi ? », les ponts au doigt et en glissant, les quatre cartes à reconstruire, le papier.
// Contrôle : rien ne déborde, rien ne se couvre, chaque touche fait 44 px, les points ne tombent qu'une fois, la mémoire tient, et une mémoire abîmée ou refusée n'arrête rien.
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), G = require('../grandes-cartes-liste.js'), [L, H] = (process.argv[2] || '1024x768').split('x').map(Number), D = process.argv.slice(3).find(x => !/^--/.test(x)), PART = (process.argv.find(x => /^--part=/.test(x)) || '--part=0/1').slice(7).split('/').map(Number);
let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + L + 'x' + H + ' ' + t); } return v; };
const s = http.createServer((q, r) => { let f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': { js: 'text/javascript', css: 'text/css', html: 'text/html', webp: 'image/webp', jpg: 'image/jpeg', woff2: 'font/woff2' }[f.split('.').pop()] || 'application/octet-stream' }); r.end(b); }); }).listen(0, async () => {
  const B = 'http://127.0.0.1:' + s.address().port + '/univers/grandes-cartes.html', nav = await require('playwright').chromium.launch();
  const ouvrir = async o => { const c = await nav.newContext(Object.assign({ viewport: { width: L, height: H }, reducedMotion: 'reduce', hasTouch: L < 900 }, o)), p = await c.newPage(); p.setDefaultTimeout(6000); p.on('pageerror', e => ok(0, 'erreur ' + e.message)); p.on('response', r => { if (r.status() === 404) ok(0, 'introuvable ' + r.url()); }); return p; };
  let p = await ouvrir(); const photo = async t => { if (D) await p.screenshot({ path: path.join(D, 'gc-' + t + '-' + L + 'x' + H + '.png') }); }, etat = () => p.evaluate(() => { const e = GrandesCartes.etat(); return JSON.parse(JSON.stringify(e)); });
  const aller = async h => { await p.evaluate(h => { location.hash = h; }, h); await p.waitForFunction(h => GrandesCartes.etat().ici === h, h); await p.waitForTimeout(60); };
  const solde = () => p.evaluate(() => Joueurs.compte(Joueurs.actif().id).solde), joueur = (nom, age) => p.evaluate(a => { const j = Joueurs.creer({ nom: a[0], perso: 'renard', couleur: Joueurs.COULEURS[0], age: a[1] }); Joueurs.choisir(j.id); }, [nom, age]);
  const tient = async ou => {
    const m = await p.evaluate(() => {
      const f = [], vu = e => { const r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0; }, nom = e => (e.textContent || e.getAttribute('aria-label') || e.className).trim().slice(0, 30), defile = e => { for (e = e.parentElement; e; e = e.parentElement) if (/auto|scroll/.test(getComputedStyle(e).overflowY) && e.scrollHeight > e.clientHeight + 1) return true; return false; }, dessus = document.querySelector('.feuille');
      if (document.documentElement.scrollWidth > innerWidth) f.push('la page déborde');
      document.querySelectorAll('button, a, label.gros').forEach(e => { if (!vu(e) || dessus && !dessus.contains(e) && !e.closest('header')) return; const r = e.getBoundingClientRect(); if (Math.min(r.width, r.height) < 43.5) f.push('petite touche ' + nom(e) + ' ' + Math.round(r.width) + 'x' + Math.round(r.height)); if (r.left < -1 || r.right > innerWidth + 1) f.push('sort sur le côté ' + nom(e)); if ((r.top < -1 || r.bottom > innerHeight + 1) && !defile(e)) f.push('sort en hauteur ' + nom(e)); });
      document.querySelectorAll('h1, h2, #dit, .rep, button b, .gros, .choix button, .piece span:last-child').forEach(e => { if (vu(e) && e.scrollWidth > e.clientWidth + 2 && getComputedStyle(e).display !== 'inline') f.push('mot coupé ' + nom(e)); if (vu(e) && parseFloat(getComputedStyle(e).fontSize) < 14.9) f.push('écrit trop petit ' + nom(e)); });
      const N = [...document.querySelectorAll('.gc-branche, .gc-coeur')].map(e => ({ n: nom(e), v: e.querySelector('.gc-vue').getBoundingClientRect(), t: e.querySelector('.gc-nom').getBoundingClientRect() })), croise = (a, b, k) => a.left + k < b.right && b.left + k < a.right && a.top + k < b.bottom && b.top + k < a.bottom;
      N.forEach((a, i) => N.forEach((b, j) => { if (i < j) { if (croise(a.t, b.t, 0)) f.push('deux mots se couvrent ' + a.n + ' / ' + b.n); const ra = a.v.width / 2, rb = b.v.width / 2; if (a.v.width < 1.3 * a.v.height && b.v.width < 1.3 * b.v.height && Math.hypot(a.v.left + ra - b.v.left - rb, a.v.top + ra - b.v.top - rb) < (ra + rb) * .97) f.push('deux ronds se couvrent ' + a.n + ' / ' + b.n); } if (i !== j && croise(a.t, b.v, b.v.width * .16)) f.push('le mot ' + a.n + ' couvre ' + b.n); }));
      const page = document.querySelector('#page').getBoundingClientRect(), bas = document.querySelector('#bas').getBoundingClientRect(); if (page.bottom > bas.top + 1) f.push('le bas couvre la page'); document.querySelectorAll('#page img').forEach(i => { if (i.complete && !i.naturalWidth) f.push('image vide ' + i.src); }); document.querySelectorAll('.vue, .gc-dessin').forEach(e => { if (!e.innerHTML.trim()) f.push('sans dessin'); });
      return f;
    }); m.forEach(x => ok(0, ou + ' : ' + x)); n++;
  };
  const glisser = async (de, vers) => { const c = async x => p.evaluate(q => { const r = document.querySelector(q).getBoundingClientRect(); return [r.left + r.width / 2, r.top + Math.min(r.height, r.width) * .4]; }, x), a = await c(de), b = await c(vers); await p.mouse.move(...a); await p.mouse.down(); await p.mouse.move((a[0] + b[0]) / 2, (a[1] + b[1]) / 2, { steps: 4 }); await p.mouse.move(...b, { steps: 4 }); await p.mouse.up(); };
  const choisir = async ou => { await tient(ou); if (await p.locator('.choix').count()) { await p.locator('.choix [data-bon="0"]').click(); ok(await p.locator('.choix .non').count() === 1, ou + ' : l’erreur se voit'); await p.locator('.choix [data-bon="1"]').click(); } else await p.locator('.suite .gros').first().click(); };
  const idee = async (i, combien) => { for (let k = 0; k < combien; k++) { const ou = i.id + ' ' + (k + 1); await choisir(ou); ok((await p.locator('.rep').first().textContent()).replace(/\u00a0/g, ' ') === i.pq[k].r, ou + ' : la réponse'); await tient(ou + ', réponse'); ok(await p.locator('.suite a.gros').getAttribute('href') === i.lien, ou + ' : le lien'); if (k < i.pq.length - 1) await p.getByRole('button', { name: 'Et pourquoi ?' }).click(); } };
  try {
    await p.goto(B); await p.waitForTimeout(200); await tient('accueil, sans joueur'); await joueur('Lou', 9);
    await p.goto(B + '?1'); await p.waitForTimeout(300); await photo('accueil'); await tient('accueil'); ok(await p.locator('.tuile').count() === G.cartes.length, 'une tuile par carte');
    // par le doigt, de l'entrée à l'idée, puis retour, jusqu'en haut
    await p.locator('[data-id="geo"]').click(); await p.waitForTimeout(80); await p.locator('[data-id="geo.afrique"]').click(); await p.waitForTimeout(80); await p.locator('[data-id="geo.mali"]').click(); await p.waitForTimeout(80); ok((await etat()).ici === 'geo.mali', 'trois touches mènent au Mali'); for (const h of ['geo.afrique', 'geo', '']) { await p.click('#retour'); await p.waitForFunction(h => GrandesCartes.etat().ici === h, h); }
    await aller('geo'); const terre = await p.evaluate(() => { const r = document.querySelector('[data-terre="Afrique"]').getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height * .3]; }); await p.mouse.click(...terre); await p.waitForTimeout(80); ok((await etat()).ici === 'geo.afrique', 'le doigt sur la carte du monde ouvre l’Afrique');
    const miennes = G.cartes.filter((c, k) => k % PART[1] === PART[0] % PART[1]); let pts = await solde();
    for (const c of miennes) {
      await aller(c.id); await photo(c.id); await tient(c.id); await p.locator('#bas .gros').first().click(); await tient(c.id + ', le pourquoi'); ok((await p.textContent('#dit')).length > 30, c.id + ' : le pourquoi de la carte');
      for (const b of c.branches) {
        await aller(b.id); await tient(b.id); let k = 0;
        for (const i of b.idees) { await aller(i.id); await p.waitForTimeout(40); await idee(i, i.pq.length); if (k++ === 0) await photo(i.id); ok((await etat()).memo.idees[i.id], i.id + ' : allumée'); }
        const v = await solde(); ok(v === pts + 3, b.id + ' : trois points pour la branche, ' + (v - pts)); pts = v;
      }
      await aller(c.id); ok(await p.locator('.gc-pleine').count() === c.branches.length, c.id + ' : toute la carte est allumée'); await tient(c.id + ', allumée'); await photo(c.id + '-allumee');
      // construire : une erreur à chaque troisième pièce, deux de suite pour voir l'aide ; au doigt, puis en glissant
      await aller('construire-' + c.id); await photo('construire-' + c.id); let e, k = 0, tour = 0;
      while ((e = (await etat()).jeu) && !e.fini && tour++ < 60) {
        await tient('construire ' + c.id + ' ' + tour); const faux = c.branches.find(b => b.id !== e.cible).id, q = '.gc-branche[data-id="';
        if (k % 3 === 0) { await p.locator(q + faux + '"]').click(); ok((await etat()).jeu.cible === e.cible, 'une erreur ne fait pas avancer'); if (k % 6 === 0) { await p.locator(q + faux + '"]').click(); ok(await p.locator('.aide[data-id="' + e.cible + '"]').count() === 1, 'après deux erreurs, la place brille'); } }
        if (k % 2) await glisser('.piece .vue', q + e.cible + '"] .gc-vue'); else await p.locator(q + e.cible + '"]').click(); await p.waitForTimeout(30); if (++k === 7) await photo('construire-' + c.id + '-2');
      }
      ok(e && e.fini, 'construire ' + c.id + ' : on arrive au bout'); await tient('construite ' + c.id); await photo('construite-' + c.id); let v = await solde(); ok(v === pts + 3, 'construire ' + c.id + ' : trois points, ' + (v - pts)); pts = v;
      await p.getByRole('button', { name: 'De mémoire, sur papier' }).click(); await p.waitForTimeout(80); await tient('papier ' + c.id); await photo('papier-' + c.id);
      if (c.id === 'hist') await p.setInputFiles('#photo', path.join(R, 'jeux/apercus/jeu-dessin.jpg')); else await p.getByRole('button', { name: 'J’ai fini' }).click(); await p.waitForTimeout(120); await tient('comparer ' + c.id);
      for (const b of c.branches.slice(1)) await p.locator('.gc-branche[data-id="' + b.id + '"]').click(); await p.locator('.gc-branche[data-id="' + c.branches[1].id + '"]').click(); await photo('comparer-' + c.id); await p.getByRole('button', { name: 'Voilà' }).click(); ok((await etat()).memo.papier[c.id] === c.branches.length - 2, 'papier ' + c.id + ' : le compte'); await tient('comparé ' + c.id); ok(await solde() === pts, 'le papier ne donne pas de points');
    }
    // les ponts
    for (let t = 0; PART[0] % PART[1] === 0 && t < G.ponts.length / 3; t++) {
      if (t === 0) await aller('ponts'); const l = G.ponts.slice(t * 3, t * 3 + 3), r = k => '.rive[data-id="' + k + '"]'; ok((await etat()).jeu.ponts[0].id === l[0].id, 'planche ' + t); await tient('ponts ' + t); await photo('ponts' + t);
      await p.locator(r(l[0].a)).click(); await p.locator(r(l[1].b)).click(); ok(!(await etat()).jeu.pont, 'un faux pont ne tient pas'); await glisser(r(l[1].a) + ' .vue', r(l[2].b) + ' .vue'); ok(!(await etat()).jeu.pont, 'un faux pont glissé non plus'); ok(!await p.locator('.prise').count(), 'rien ne reste pris');
      for (let k = 0; k < 3; k++) { const q = l[k]; if (k === 1) await glisser(r(q.a) + ' .vue', r(q.b) + ' .vue'); else if (k === 2) { await p.locator(r(q.b)).click(); await p.locator(r(q.a)).click(); } else { await p.locator(r(q.a)).click(); await p.locator(r(q.b)).click(); } ok((await etat()).jeu.pont === q.id, 'pont ' + q.id + ' relié'); if (k === 0) await photo('feuille' + t); await choisir('pont ' + q.id); await tient('pont ' + q.id + ', expliqué'); if (k === 2) await photo('pont' + t); if (k < 2) await p.locator('.feuille .gros.oui').click(); }
      const v = await solde(); ok(v === pts + 3, 'planche ' + t + ' : trois points, ' + (v - pts)); pts = v; await p.locator('.feuille .gros.oui').click(); await p.waitForTimeout(60);
    }
    // la mémoire, puis tout refaire sans rien gagner
    const c = miennes[0], b = c.branches[0], i = b.idees[0]; await p.goto(B + '?2#' + b.id); await p.waitForTimeout(200); ok(await p.locator('.gc-pleine').count() === b.idees.length, 'la mémoire tient après un retour'); await aller(i.id); await idee(i, i.pq.length); await aller('construire-' + c.id); for (let e, k = 0; (e = (await etat()).jeu) && !e.fini && k < 40; k++) await p.locator('.gc-branche[data-id="' + e.cible + '"]').click(); ok(await solde() === pts, 'refaire ne redonne pas de points');
    // un petit : la première réponse allume, aucune phrase sur la façon de penser ; il a sa mémoire à lui
    await joueur('Tom', 4); await p.goto(B + '?3'); await p.waitForTimeout(200); let e = await etat(); ok(e.petit, 'Tom est petit'); ok(!Object.keys(e.memo.idees).length, 'chacun sa mémoire'); for (const i of b.idees) { await aller(i.id); await choisir(i.id + ', petit'); ok((await etat()).memo.idees[i.id], i.id + ' : allumée au premier pourquoi'); } ok(await p.locator('.rep').count() === 1, 'pas de grande phrase pour un petit');
    // le clavier
    await aller('geo'); await p.keyboard.press('Escape'); await p.waitForTimeout(80); ok((await etat()).ici === '', 'Échap remonte');
    // une mémoire abîmée, puis refusée
    for (const v of ['{', 'null', '[]', '{"idees":4,"ponts":"x","faites":null,"papier":[]}', '{"idees":{"rien.du.tout":1}}']) { await p.evaluate(v => localStorage.setItem('grandes-cartes-v1', v), v); await p.goto(B + '?4' + Math.random() + '#geo'); await p.waitForTimeout(120); ok(await p.locator('.gc-branche').count() === 5, 'mémoire abîmée ' + v); }
    await p.goto(B + '?5#nimporte-quoi'); await p.waitForTimeout(120); ok(await p.locator('.tuile').count() === 4, 'une adresse inconnue mène à l’entrée');
    p = await ouvrir(); await p.addInitScript(() => { Object.defineProperty(window, 'localStorage', { get() { throw new Error('refusé'); } }); }); await p.goto(B + '#geo.mali'); await p.waitForTimeout(150); await idee(G.idee['geo.mali'], 2); ok((await etat()).on['geo.mali'], 'sans mémoire, on joue quand même');
  } catch (e) { ok(0, 'arrêt : ' + e.message.split('\n').slice(0, 3).join(' ')); await photo('arret'); }
  console.log(L + 'x' + H + (PART[1] > 1 ? ' part ' + PART.join('/') : '') + ' : ' + n + ' contrôles, ' + ko + ' ratés'); await nav.close(); s.close(); process.exit(ko ? 1 : 0);
});
