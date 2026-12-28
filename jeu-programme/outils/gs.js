#!/usr/bin/env node
/* node jeu-programme/outils/gs.js [--lignes=…] [--captures=DOSSIER] : la grande section, avec le robot du CE1 (ce1.js), ses gestes et ses contrôles, dans les cinq tailles.
 * Puis ce qui est propre à la maternelle : tout est dit, l'erreur s'explique à voix haute, chaque ligne a son dessin, et aucun contrôle noté. */
'use strict';
const cp = require('child_process'), http = require('http'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), a = process.argv.slice(2);
let reste = 3, n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } }, bout = () => { if (--reste) return; console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0); };
[1, 2].forEach(i => { const e = cp.spawn(process.execPath, [path.join(__dirname, 'ce1.js'), '--classe=fr-gs-maths', '--part=' + i + '/2', '--tailles=360x640,667x375', '--aussi=390x844,1024x768,844x390', ...a], { stdio: ['ignore', 'pipe', 'inherit'] }); let s = ''; e.stdout.on('data', d => { s += d; }); e.on('close', c => { const m = /(\d+) contrôles, (\d+) échec/.exec(s); n += m ? +m[1] : 0; ko += m ? +m[2] : 1; if (c) process.stdout.write(s.replace(/\d+ contrôles, .*\n$/, '')); bout(); }); });
const srv = http.createServer((q, r) => { let f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, (e, b) => { if (e) { r.writeHead(404); return r.end(); } r.writeHead(200, { 'content-type': { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.svg': 'image/svg+xml' }[path.extname(f)] || 'application/octet-stream' }); r.end(b); }); });
srv.listen(0, async () => {
  const nav = await require('playwright').chromium.launch(), p = await nav.newPage({ viewport: { width: 390, height: 844 }, hasTouch: true }); p.setDefaultTimeout(8000); p.on('pageerror', e => ok(false, e.message));
  await p.addInitScript(() => { window.DIT = []; window.SpeechSynthesisUtterance = function (t) { this.text = t; }; Object.defineProperty(window, 'speechSynthesis', { value: { speak: u => DIT.push(u.text), cancel() { }, getVoices: () => [], addEventListener() { } } }); });
  try {
    await p.goto('http://127.0.0.1:' + srv.address().port + '/jeu-programme/?presse&classe=fr-gs-maths'); const L = await p.evaluate(() => Cahier.lignes().map(l => l.cle));
    ok(await p.locator('.ligne .vignette svg').count() >= L.length, 'un dessin par ligne'); ok(await p.locator('.controler').count() === 0 && !await p.isVisible('#grand'), 'pas de contrôle noté'); ok(await p.evaluate(() => !document.querySelector('.vignette [data-k], .vignette [role]')), 'les dessins ne se touchent pas à part');
    for (const cle of L) {
      await p.evaluate(c => { DIT.length = 0; Cahier.commencer(c); }, cle); for (let k = 0; k < 5; k++) { await p.waitForFunction(k => Cahier.etat().pret && Cahier.etat().k === k, k); const x = await p.evaluate(() => { const q = Cahier.question(); return { dit: DIT[DIT.length - 1], texte: document.querySelector('#scene').innerText.replace(/\s+/g, ' ').trim(), type: q.type }; }); ok(x.dit && x.dit.length > 10, cle + ' ' + k + ' : la consigne est dite'); ok(!/[a-zà-ÿ]{2}/i.test(x.texte), cle + ' ' + k + ' : à lire dans la réponse : ' + x.texte); if (k < 4) await p.evaluate(([c, k]) => { void c; Cahier.passer(k); }, [cle, k + 1]); }
    }
    await p.evaluate(c => Cahier.commencer(c), L[0]); await p.waitForFunction(() => Cahier.etat().pret); await p.locator('.reponse [data-k]').nth(await p.evaluate(() => Cahier.question().bon ? 0 : 1)).click(); ok(/Pas encore/.test(await p.evaluate(() => DIT[DIT.length - 1])), 'l’erreur se dit'); await p.click('#redire'); ok(/Pas encore/.test(await p.evaluate(() => DIT[DIT.length - 1])), 'et se réécoute');
  } catch (e) { ok(false, e.message.slice(0, 300)); }
  await nav.close(); srv.close(); bout();
});
