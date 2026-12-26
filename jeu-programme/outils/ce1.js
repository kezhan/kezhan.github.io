#!/usr/bin/env node
// node jeu-programme/outils/ce1.js [--captures=DOSSIER] : on choisit le CE1, on joue chaque ligne avec de vrais clics (75 questions par taille), et rien ne déborde. Trois tailles.
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), D = (process.argv.find(a => /^--captures=/.test(a)) || '').slice(11); let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } };
const srv = http.createServer((q, r) => { let f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, (e, b) => { if (e) { r.writeHead(404); return r.end(); } r.writeHead(200, { 'content-type': { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.svg': 'image/svg+xml' }[path.extname(f)] || 'application/octet-stream' }); r.end(b); }); });
async function essai(nav, l, h, base) {
  const t = l + 'x' + h + ' ', p = await nav.newPage({ viewport: { width: l, height: h }, hasTouch: true }); p.setDefaultTimeout(8000); p.on('pageerror', e => ok(false, t + e.message)); const c = s => p.locator(s).first().click(), large = async x => ok(await p.evaluate(() => document.documentElement.scrollWidth <= innerWidth + 1), t + x + ' déborde');
  await p.goto(base + 'jeu-programme/?presse'); await p.click('[data-classe="fr-ce1-maths"]'); ok(await p.isVisible('#aVenir') && /CE1/.test(await p.textContent('#classe')), t + 'le cahier du CE1'); await large('cahier'); if (D) await p.screenshot({ path: path.join(D, l + '-cahier.png') }); const L = await p.evaluate(() => Cahier.lignes().map(x => [x.id, x.cle]));
  for (const [id, cle] of L) {
    await p.evaluate(c => Cahier.commencer(c), cle);
    for (let k = 0; k < 5; k++) {
      await p.waitForFunction(k => Cahier.etat().pret && Cahier.etat().k === k, k); const q = await p.evaluate(() => JSON.parse(JSON.stringify(Cahier.question()))), o = t + id + ' ' + k; await large(id + k); if (D && (k === 0 || k === 3)) await p.screenshot({ path: path.join(D, l + '-' + id + k + '.png') });
      if (q.type === 'choix') await c('.reponse [data-k="' + q.bon + '"]'); else if (q.type === 'touche') await c('.vue [data-k="' + q.bon + '"]'); else if (q.type === 'nombre') { for (const d of String(q.bon)) await c('[data-t="' + d + '"]'); await c('#ok'); } else if (q.type === 'ordre') { for (const i of q.bon) await c('.reserve [data-k="' + i + '"]'); await c('#ok'); }
      else if (q.type === 'construire') { const m = [Math.floor(q.bon / 100), Math.floor(q.bon / 10) % 10, q.bon % 10]; for (const j of [0, 1, 2]) for (let i = 0; i < m[j]; i++) await c('[data-k="' + 'cdu'[j] + '+"]'); if (D && k === 3) await p.screenshot({ path: path.join(D, l + '-construit.png') }); await c('#ok'); } else ok(false, o + ' type');
      await p.waitForSelector('#continuer'); ok(await p.locator('#aide.bien').count() === 1, o + ' juste'); await p.waitForFunction(() => Cahier.etat().pret); await c('#continuer');
    }
    ok(await p.evaluate(c => Cahier.memo.faits[c], cle) === 3, t + id + ' trois étoiles');
  }
  await p.reload(); ok(/CE1/.test(await p.textContent('#classe')) && /15 lignes réussies sur 15/.test(await p.textContent('#combien')), t + 'la classe et les étoiles sont gardées'); await p.click('[data-classe="fr-cp-maths"]'); ok(/^0 .*69/.test(await p.textContent('#combien')), t + 'le CP n’a pas bougé'); await p.goto(base + 'jeu-programme/?classe=fr-ce1-maths&ligne=relation'); ok(await p.evaluate(() => Cahier.etat().ligne) === 'fr-ce1-maths/relation', t + 'adresse directe'); await p.close();
}
srv.listen(0, async () => { if (D) fs.mkdirSync(D, { recursive: true }); const nav = await require('playwright').chromium.launch(), b = 'http://127.0.0.1:' + srv.address().port + '/'; await Promise.all([[390, 844], [844, 390], [1024, 768]].map(x => essai(nav, x[0], x[1], b).catch(e => ok(false, x + ' ' + e.message.slice(0, 400))))); await nav.close(); srv.close(); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0); });
