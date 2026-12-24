#!/usr/bin/env node
// node jeu-3d-sentier/outils/jouer.js [--captures=DOSSIER] : joue une étape entière à 5, 7 et 11 ans, sur trois tailles d'écran, avec des erreurs. Code 1 au moindre échec.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), D = ((process.argv.filter(function (a) { return /^--captures=/.test(a); })[0]) || '').slice(11), n = 0, ko = 0;
var T = { html: 'text/html', js: 'text/javascript', css: 'text/css', woff2: 'font/woff2', glb: 'model/gltf-binary' };
var srv = http.createServer(function (q, r) { var f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, function (e, b) { if (e) { r.writeHead(404); return r.end(); } r.writeHead(200, { 'content-type': T[f.split('.').pop()] || 'application/octet-stream' }); r.end(b); }); });
function ok(v, t) { n++; if (!v) { ko++; console.log('✗ ' + t); } }
async function partie(nav, w, h, j, base, sans3d) {
  var t = w + 'x' + h + ' ' + j.age + ' ans' + (sans3d ? ' sans 3D' : '') + ' : ', c = await nav.newContext({ viewport: { width: w, height: h }, hasTouch: w < 1100 }), p = await c.newPage(), k = 0;
  await c.addInitScript(function (a) { if (!localStorage.getItem('joueurs-v1')) { localStorage.setItem('joueurs-v1', JSON.stringify({ actif: 'jessai', liste: [a.j] })); localStorage.setItem('joueurs-compte-jessai', JSON.stringify({ report: { n: 0, jeu: 40, plus: 0, moins: 0 }, lignes: [] })); } if (a.s) HTMLCanvasElement.prototype.getContext = function () { return null; }; }, { j: j, s: sans3d });
  p.on('pageerror', function (e) { ok(false, t + 'erreur ' + e.message); }); p.on('response', function (r) { if (r.status() >= 400) ok(false, t + 'manque ' + r.url()); });
  async function regarder(nom) {
    var m = await p.evaluate(function () { var l = []; document.querySelectorAll('button,a').forEach(function (e) { var r = e.getBoundingClientRect(); if (!r.width) return; if (r.height < 43.5 || r.width < 43.5) l.push('petite cible ' + (e.id || e.textContent)); if (r.right > innerWidth + 1 || r.left < -1 || r.bottom > innerHeight + 1) l.push('hors écran ' + (e.id || e.textContent)); }); document.querySelectorAll('#question,#aide,h1,h2,.panneau').forEach(function (e) { if (e.offsetParent !== null && e.scrollWidth > e.clientWidth + 2) l.push('texte coupé ' + (e.id || e.tagName)); }); var q = document.querySelector('.panneau:not([hidden])'); if (q.scrollHeight > q.clientHeight + 2) l.push('panneau qui défile ' + (q.scrollHeight - q.clientHeight)); return l; });
    ok(!m.length, t + nom + ' : ' + m.join(', ')); if (D) await p.screenshot({ path: path.join(D, w + '-' + j.age + '-' + (++k) + '-' + nom + '.png') });
  }
  await p.goto(base + 'jeu-3d-sentier/'); if (!sans3d) await p.waitForFunction(function () { return window.Sentier && Sentier.etat().monde; }, null, { timeout: 60000 }); await p.waitForTimeout(500); await regarder('accueil'); await p.click('#jouer');
  for (var i = 0; i < 10; i++) {
    await p.waitForFunction(function (i) { var e = Sentier.etat(); return e.phase === 'cherche' && e.n === i; }, i, { timeout: 40000 }); var q = await p.evaluate(function () { return Sentier.etat().q; }), faux = i === 2 || i === 5; if (i === 1 || i === 7) await regarder('question' + i);
    var taper = async function (v) { if (await p.isVisible('#choix')) await p.click('#choix [data-v="' + v + '"]'); else { for (var x of String(v)) await p.keyboard.press(x); await p.click('#clavier .ok'); } };
    if (faux) { var mauvais = await p.isVisible('#choix') ? await p.locator('#choix button').evaluateAll(function (l, b) { return +l.filter(function (x) { return +x.dataset.v !== b; })[0].dataset.v; }, q.bon) : q.bon + 1; await taper(mauvais); await p.waitForFunction(function () { return Sentier.etat().phase === 'refait'; }, null, { timeout: 15000 }); ok(await p.isVisible('#aide'), t + 'la méthode s’affiche'); if (i === 2) await regarder('erreur'); }
    await taper(q.bon);
  }
  await p.waitForSelector('#fin:not([hidden])', { timeout: 40000 }); if (!sans3d) await p.waitForTimeout(900); await regarder('fin');
  var c2 = await p.evaluate(function () { var c = Joueurs.compte('jessai'); return { juste: c.juste, solde: c.solde, jeu: c.jeu, faute: c.faute, texte: document.getElementById('comptes').textContent, bourse: document.getElementById('bourse').textContent }; });
  ok(c2.juste && c2.solde === c2.jeu - c2.faute && c2.jeu > 40, t + 'livre de comptes juste ' + JSON.stringify(c2)); ok(/^8 \/ 10/.test(c2.texte) && parseInt(c2.bourse, 10) === c2.solde && c2.texte.indexOf('+' + (c2.jeu - 40)) > 0, t + 'le bilan dit la même chose ' + JSON.stringify(c2)); console.log(t + c2.texte + ', solde ' + c2.solde);
  await p.click('#encore'); await p.waitForFunction(function () { return Sentier.etat().phase === 'cherche' && Sentier.etat().etape === 1; }); if (!sans3d) { await p.waitForTimeout(1200); await regarder('etape2'); } await c.close();
}
srv.listen(0, async function () {
  var nav = await require('playwright').chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] }), b = 'http://localhost:' + srv.address().port + '/', J = function (age, perso, couleur, tenue) { return { id: 'jessai', nom: 'Essai', perso: perso, couleur: couleur, age: age, tenue: tenue }; };
  var taille = ((process.argv.filter(function (a) { return /^--taille=/.test(a); })[0]) || '').slice(9);      // --taille=390x844 : une seule partie
  await Promise.all([[390, 844, J('7', 'renard', '#2f8fd0', { tete: 'casquette' })], [1024, 768, J('5', 'lapin', '#e2543b', { cou: 'noeud' })], [844, 390, J('11', 'panda', '#3fa66a', { dos: 'cape' })], [390, 700, J('9', 'chat', '#e2543b', {}), 1]].filter(function (x) { return !taille || taille === x[0] + 'x' + x[1]; }).map(function (x) { return partie(nav, x[0], x[1], x[2], b, x[3]).catch(function (e) { ok(false, x[0] + ' ' + e.message.slice(0, 500)); }); }));
  await nav.close(); srv.close(); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
});
