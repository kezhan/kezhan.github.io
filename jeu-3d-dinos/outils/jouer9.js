#!/usr/bin/env node
// node jeu-3d-dinos/outils/jouer9.js [largeur hauteur [dossier de captures [missions 1,2…]]]
// Joue la série difficile au doigt, à la vraie vitesse : une erreur exprès à chaque étape, son aide, puis la bonne réponse.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path'), pw; try { pw = require('playwright'); } catch (e) { pw = require('/opt/node22/lib/node_modules/playwright'); }
var W = +(process.argv[2] || 1024), H = +(process.argv[3] || 768), dossier = process.argv[4], racine = path.resolve(__dirname, '..', '..'), soucis = [], n = 0;
var quelles = (process.argv[5] || '1,2,3,4,5,6,7,8').split(',').map(Number);
var types = { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.woff2': 'font/woff2', '.jpg': 'image/jpeg' };
var srv = http.createServer(function (q, r) { var f = path.join(racine, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, function (e, d) { r.writeHead(e ? 404 : 200, { 'content-type': types[path.extname(f)] || 'application/octet-stream' }); r.end(e ? '' : d); }); });
(async function () {
  await new Promise(function (ok) { srv.listen(0, ok); }); if (dossier) fs.mkdirSync(dossier, { recursive: true });
  var nav = await pw.chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] }), p = await (await nav.newContext({ viewport: { width: W, height: H }, hasTouch: true, isMobile: Math.min(W, H) < 500 })).newPage();
  p.setDefaultTimeout(60000); p.on('pageerror', function (e) { soucis.push('erreur : ' + e.message); }); p.on('console', function (m) { if (m.type() === 'error') soucis.push('console : ' + m.text()); });
  var pause = function (ms) { return p.waitForTimeout(ms); }, tape = async function (s) { var b = await p.locator(s).first().boundingBox(); if (!b) { soucis.push('introuvable : ' + s); return; } await p.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); await pause(130); };
  var aide = async function (ou) { await pause(200); var t = await p.evaluate(function () { var a = document.getElementById('aide'); return a.hidden ? '' : a.textContent; }); if (!t) soucis.push(ou + ' : erreur sans aide'); else console.log('     aide : ' + t); };
  var vue = async function (nom) {      // tout tient dans l'écran, rien ne se chevauche, les boutons font 44 px
    await pause(500); var d = await p.evaluate(function () { var r = [], l = [].slice.call(document.querySelectorAll('#haut > :not(.pousse), #consigne, #aide, #frise, #choix > *, .cran, .palier, .salle, #suite, #fin button, #fin a')).filter(function (e) { return e.getClientRects().length; }).map(function (e) { return [e.id || e.className || e.textContent.slice(0, 20), e.getBoundingClientRect(), e.tagName]; });
      l.forEach(function (a, i) { if (a[1].left < -1 || a[1].top < -1 || a[1].right > innerWidth + 1 || a[1].bottom > innerHeight + 1) r.push('dépasse : ' + a[0]); if (a[2] === 'BUTTON' && (a[1].width < 44 || a[1].height < 44)) r.push('petit : ' + a[0]); l.slice(i + 1).forEach(function (b) { if ((/cran|moins|plus/.test(a[0] + b[0])) && !/palier/.test(a[0] + b[0])) return; if (Math.min(a[1].right, b[1].right) - Math.max(a[1].left, b[1].left) > 2 && Math.min(a[1].bottom, b[1].bottom) - Math.max(a[1].top, b[1].top) > 2) r.push(a[0] + ' sur ' + b[0]); }); }); return r; });
    d.forEach(function (x) { soucis.push(nom + ' : ' + x); }); if (dossier) await p.screenshot({ path: path.join(dossier, String(++n).padStart(3, '0') + '-' + nom + '.png') });
  };
  var base = 'http://localhost:' + srv.address().port + '/jeu-3d-dinos/', dernier = '';
  var ouvert = function () { return !document.getElementById('voile').classList.contains('vu'); };
  for (var i of quelles) {
    await p.goto(base + '?age=9&q=2&vite&m=' + i); await p.waitForFunction(function () { return window.__jeu && document.body.dataset.ecran === 'jeu'; });
    var etapes = await p.evaluate(async function (i) { var M = (await import('./donnees9.js')).M9[i - 1]; return JSON.parse(JSON.stringify(M.etapes)); }, i);
    for (var k = 0; k < etapes.length; k++) {
      var e = etapes[k], ou = 'm' + i + '-' + (k + 1) + '-' + e.t; await p.waitForFunction(function (a) { var t = document.getElementById('texte').textContent.replace(/[\s\u00a0\u202f]/g, ''); return __jeu.etat.etape === a[0] && t === a[1].replace(/\s/g, '') && !document.getElementById('voile').classList.contains('vu'); }, [e.t, e.q || e.manches[0].q]); await vue(ou);
      if (e.t === 'regle' || e.t === 'ligne') {
        await tape('#valide'); await aide(ou); var bon = await p.evaluate(function () { return __jeu.etat.bon; });
        for (var j = 0; j < 130; j++) { var v = await p.evaluate(function () { return +document.getElementById('reglage').value; }); if (v === bon) break; if (e.t === 'ligne' && Math.abs(v - bon) > 40) { var r = await p.locator('#reglage').boundingBox(); await p.touchscreen.tap(r.x + 10 + (bon / 252) * (r.width - 20), r.y + r.height / 2); await pause(100); if (Math.abs(await p.evaluate(function () { return +document.getElementById('reglage').value; }) - bon) > 40) soucis.push(ou + ' : le curseur ne suit pas le doigt'); continue; } await tape(v < bon ? '#plus' : '#moins'); }
        await vue(ou + '-bon'); await tape('#valide');
      } else if (e.t === 'chaine') { await tape('[data-rang="3"]'); await aide(ou); await vue(ou + '-aide'); for (var c = 0; c < 4; c++) await tape('[data-rang="' + c + '"]'); }
      else for (var juste of [false, true]) { var l = e.manches[0].options.find(function (o) { return !!o.ok === juste; }).t; await p.evaluate(function (l) { var net = function (t) { return t.replace(/[\s\u00a0\u202f]/g, ''); }; [].forEach.call(document.querySelectorAll('.option'), function (b) { b.id = net(b.lastChild.textContent) === net(l) ? 'larep' : ''; }); }, l); await tape('#larep'); if (!juste) { await aide(ou); await vue(ou + '-aide'); } }
      await p.locator('#suite').waitFor(); await vue(ou + '-reussi'); console.log('   ' + ou + ' → ' + await p.evaluate(function () { return document.getElementById('texte').textContent; })); await tape('#suite');
    }
    await p.waitForFunction(function (i) { return document.body.dataset.ecran === (i % 4 ? 'plan' : 'fin') && !document.getElementById('voile').classList.contains('vu'); }, i); if (i % 4 === 0) { await vue('m' + i + '-fin'); if (!await p.locator('#paquet').isVisible()) soucis.push('fin : pas de paquet'); await tape('#finSuite'); } console.log(' ✓ mission ' + i);
  }
  await p.waitForFunction(function () { return document.body.dataset.ecran === 'plan'; }); await pause(500); await vue('plan');
  await nav.close(); srv.close(); soucis = soucis.filter(function (x, i) { return soucis.indexOf(x) === i; }); console.log(soucis.length ? '✗ ' + soucis.length + ' souci(s)\n  ' + soucis.join('\n  ') : '✓ tout va bien'); process.exit(soucis.length ? 1 : 0);
})().catch(function (e) { console.log('✗ interrompu : ' + e.message + '\n  ' + soucis.join('\n  ')); process.exit(1); });
