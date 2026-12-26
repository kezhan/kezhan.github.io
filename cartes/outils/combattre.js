// node cartes/outils/combattre.js LxH [dossier de captures] [perdre] : un combat joué jusqu'au bout. Une erreur est expliquée et revient ; le robot se trompe et on le corrige ; « perdre » : battu, on répare et on gagne son paquet.
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), [L, H] = (process.argv[2] || '1024x768').split('x').map(Number), D = process.argv[3] && process.argv[3] !== '-' ? process.argv[3] : '', PERDRE = process.argv[4] === 'perdre';
const T = { js: 'text/javascript', css: 'text/css', html: 'text/html', webp: 'image/webp', woff2: 'font/woff2', json: 'application/json', svg: 'image/svg+xml' }; let ko = 0, n = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + L + 'x' + H + ' ' + t); } };
const s = http.createServer((q, r) => { let f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': T[f.split('.').pop()] || 'application/octet-stream' }); r.end(b); }); }).listen(0, async () => {
  const B = 'http://127.0.0.1:' + s.address().port + '/', nav = await require('playwright').chromium.launch(), p = await nav.newPage({ viewport: { width: L, height: H }, reducedMotion: 'reduce' }), vu = {}, limite = Date.now() + 80000; p.setDefaultTimeout(5000);
  p.on('pageerror', e => ok(0, e.message)); const photo = async t => { if (!vu[t]) { vu[t] = 1; if (D) await p.screenshot({ path: path.join(D, 'cb-' + t + (PERDRE ? '-p' : '') + '-' + L + '.png') }); const x = await p.evaluate(() => { const e = document.querySelector('.panneau, .fin'); return e && (e.scrollWidth > e.clientWidth + 2 ? 'large ' : '') + (document.documentElement.scrollWidth > innerWidth + 1 ? 'page' : ''); }); ok(!x, t + ' déborde ' + x); } };
  try {
    await p.goto(B + 'joueurs/'); await p.evaluate(() => { const j = Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: '9' }); Joueurs.choisir(j.id); localStorage.setItem(Joueurs.album(j), JSON.stringify({ depart: 1, paquets: 0, cartes: { alkhwarizmi: { n: 1 }, tyrannosaure: { n: 1 }, soleil: { n: 1 }, 'trou-noir': { n: 1 }, volcan: { n: 1 }, narval: { n: 1 }, addition: { n: 1 } }, evo: { addition: 2 } })); });
    const st = setInterval(() => 0, 1e6); clearInterval(st); await p.addInitScript(() => { const f = window.setTimeout; window.setTimeout = (g, ms, ...a) => f(g, Math.min(ms || 0, 60), ...a); });   // les pauses raccourcies
    await p.goto(B + 'cartes/duel.html'); await p.waitForSelector('.lancer'); await p.click('.lancer');
    let rate = 0, tours = 0;
    while (Date.now() < limite) {
      const e = await p.evaluate(() => { const v = x => document.querySelector(x), q = Question.enCours; return v('.reparer,.rejouer') ? 'fin' : v('.panneau .suite') ? 'suite' : v('.coups') ? 'coups' : v('[data-avis]') ? 'robot' : v('.q-rep:not(:disabled)') ? (q && q.calcul != null ? 'calcul' : q && q.reponse != null ? 'moteur' : 'carte') : 'attend'; });
      if (e === 'fin') { if (!await p.locator('.reparer').count()) break; await photo('bilan'); vu.reparable = 1; await p.click('.reparer'); }
      else if (e === 'suite') { await photo('explication'); await p.click('.panneau .suite'); }
      else if (e === 'coups') { await photo('coups'); tours++; if (await p.locator('.coup-revanche').count()) { vu.r = 1; await photo('revanche'); await p.click('.coup-revanche'); } else await p.click(tours % 3 ? '.coup-forte' : '.coup-rapide'); await p.waitForTimeout(80); }
      else if (e === 'robot') { await photo('robot'); vu.robotq = 1; const v = await p.evaluate(() => Question.enCours.robot); await p.click('[data-avis="' + (PERDRE ? (v ? '' : '1') : v ? '1' : '') + '"]'); }
      else if (e === 'attend') await p.waitForTimeout(30);
      else { await photo('question-' + e); const faux = await p.locator('.revoir').count() ? false : PERDRE ? true : !rate; const ici = await p.evaluate(({ faux, e }) => { const q = Question.enCours, l = [...document.querySelectorAll('.q-rep:not(:disabled)')], bon = b => e === 'calcul' ? +b.dataset.n === q.calcul : e === 'moteur' ? b.dataset.v === q.reponse : !!b.dataset.ok, x = l.find(b => bon(b) !== faux); if (x) x.click(); return !!x; }, { faux, e }); if (faux) rate++; ok(ici, 'un bouton pour répondre (' + e + ')'); await p.waitForTimeout(70); }
    }
    const f = await p.evaluate(() => ({ t: (document.querySelector('.fin') || {}).textContent || '', p: Album.lire().paquets })); await photo('fin');
    ok(/Citations|« /.test(f.t), 'une citation à la fin'); ok(f.p >= 1, 'un paquet gagné, ' + f.t.slice(0, 80)); ok(vu.robotq, 'le robot a affirmé quelque chose'); ok(rate, 'une erreur'); if (PERDRE) ok(vu.reparable, 'battu, on répare'); else ok(vu.r || vu.reparable, 'l’erreur est revenue');
  } catch (x) { ok(0, x.message.split('\n')[0]); await photo('arret'); }
  await nav.close(); s.close(); console.log(L + 'x' + H + (PERDRE ? ' perdre' : '') + ' : ' + n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
});
