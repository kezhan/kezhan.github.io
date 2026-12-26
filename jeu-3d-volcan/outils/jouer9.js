#!/usr/bin/env node
// node jeu-3d-volcan/outils/jouer9.js [largeur hauteur [dossier de captures [missions 1,2…]]]
// Joue la série difficile au doigt, à la vraie vitesse (les chronomètres se mesurent) : une erreur exprès à chaque pas, son aide, puis la bonne réponse.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path'), pw; try { pw = require('playwright'); } catch (e) { pw = require('/opt/node22/lib/node_modules/playwright'); }
var W = +(process.argv[2] || 1024), H = +(process.argv[3] || 768), dossier = process.argv[4], racine = path.resolve(__dirname, '..', '..'), soucis = [], n = 0;
var quelles = (process.argv[5] || '1,2,3,4,5,6').split(',').map(Number);
var types = { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.woff2': 'font/woff2', '.jpg': 'image/jpeg' };
var srv = http.createServer(function (q, r) { var f = path.join(racine, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, function (e, d) { r.writeHead(e ? 404 : 200, { 'content-type': types[path.extname(f)] || 'application/octet-stream' }); r.end(e ? '' : d); }); });
(async function () {
  await new Promise(function (ok) { srv.listen(0, ok); }); if (dossier) fs.mkdirSync(dossier, { recursive: true });
  var nav = await pw.chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] }), p = await (await nav.newContext({ viewport: { width: W, height: H }, hasTouch: true, isMobile: Math.min(W, H) < 500 })).newPage();
  p.setDefaultTimeout(60000); p.on('pageerror', function (e) { soucis.push('erreur : ' + e.message); }); p.on('console', function (m) { if (m.type() === 'error') soucis.push('console : ' + m.text()); });
  var pause = function (ms) { return p.waitForTimeout(ms); }, tape = async function (s) { var b = await p.locator(s).first().boundingBox(); if (!b) { soucis.push('introuvable : ' + s); return; } await p.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); await pause(130); };
  var aide = async function (ou) { await pause(200); var t = await p.evaluate(function () { var a = document.getElementById('aide'); return a.hidden ? '' : a.textContent; }); if (!t) soucis.push(ou + ' : erreur sans aide'); else console.log('     aide : ' + t); };
  var vue = async function (nom) {      // tout tient dans l'écran, rien ne se chevauche, les boutons font 44 px
    await pause(500); var d = await p.evaluate(function () { var r = [], l = [].slice.call(document.querySelectorAll('#haut > :not(.pousse), #consigne, #aide, #outils > *, #choix > *, #suite, #fin button, #fin a')).filter(function (e) { return e.getClientRects().length; }).map(function (e) { return [e.id || e.className || e.textContent.slice(0, 20), e.getBoundingClientRect(), e.tagName]; });
      l.forEach(function (a, i) { if (a[1].left < -1 || a[1].top < -1 || a[1].right > innerWidth + 1 || a[1].bottom > innerHeight + 1) r.push('dépasse : ' + a[0]); if (a[2] === 'BUTTON' && (a[1].width < 44 || a[1].height < 44)) r.push('petit : ' + a[0]); l.slice(i + 1).forEach(function (b) { if (Math.min(a[1].right, b[1].right) - Math.max(a[1].left, b[1].left) > 2 && Math.min(a[1].bottom, b[1].bottom) - Math.max(a[1].top, b[1].top) > 2) r.push(a[0] + ' sur ' + b[0]); }); }); return r; });
    d.forEach(function (x) { soucis.push(nom + ' : ' + x); }); if (dossier) await p.screenshot({ path: path.join(dossier, String(++n).padStart(3, '0') + '-' + nom + '.png') });
  };
  var base = 'http://localhost:' + srv.address().port + '/jeu-3d-volcan/';
  for (var i of quelles) {
    await p.goto(base + '?age=9&q=mini&m=' + i); await p.waitForFunction(function () { return window.__jeu && __jeu.etat.ecran === 'jeu'; });
    var pas = await p.evaluate(function (i) { return __jeu.MISSIONS[9][i - 1].pas.map(function (x) { return x.t; }); }, i);
    for (var k = 0; k < pas.length; k++) {
      var ou = 'm' + i + '-' + (k + 1) + '-' + pas[k]; await p.waitForFunction(function (k) { return __jeu.etat.pas === k && document.getElementById('texte').textContent && !document.getElementById('voile').classList.contains('vu') && (document.querySelector('#outils > *') || document.querySelector('#choix > *')); }, k); await vue(ou);
      if (pas[k] === 'chrono') {
        for (var tour = 0; tour < 4 && !await p.locator('#choix .rep').count(); tour++) {
          await tape('.outil'); await pause(tour ? 0 : 900); if (!tour) { await tape('.outil.stop'); await aide(ou); await vue(ou + '-tot'); continue; }
          if (tour === 1) { await pause(2500); await vue(ou + '-en-route'); }
          await p.waitForFunction(function () { return __jeu.etat.temps >= __jeu.etat.bon[0]; }, null, { polling: 30 }); await tape('.outil.stop'); await pause(500); if (!await p.locator('#choix .rep').count()) console.log('     (robot en retard : ' + await p.evaluate(function () { return __jeu.etat.temps + ' / ' + __jeu.etat.bon; }) + ')');
        }
        await vue(ou + '-question');
      }
      if (pas[k] === 'regle') {
        await tape('#valide'); await aide(ou); var bon = await p.evaluate(function () { return __jeu.etat.bon[0]; });
        for (var j = 0; j < 40; j++) { var v = await p.evaluate(function () { return +document.getElementById('reglage').value; }); if (v === bon) break; await tape(v < bon ? '#plus' : '#moins'); }
        await vue(ou + '-regle'); await tape('#valide');
      } else if (pas[k] === 'cartes') { await tape('[data-rang="3"]'); await aide(ou); for (var c = 0; c < 4; c++) { await tape('[data-rang="' + c + '"]'); if (c === 1) await vue(ou + '-milieu'); } }
      else {
        var t = await p.evaluate(function () { return document.getElementById('texte').textContent; }), m = await p.evaluate(function (a) { var q = __jeu.MISSIONS[9][a[0]].pas[a[1]]; if (q.question) q = q.question(__jeu.etat.bon[0]); return { faux: q.options[1].l, bon: q.options[0].l }; }, [i - 1, k]);
        var rep = function (l) { return p.evaluate(function (l) { [].forEach.call(document.querySelectorAll('.rep'), function (b) { b.id = b.textContent.replace(/[\s\u00a0\u202f]/g, '') === l.replace(/[\s\u00a0\u202f]/g, '') ? 'larep' : ''; }); }, l).then(function () { return tape('#larep'); }); };
        console.log('   ' + t); await rep(m.faux); await aide(ou); await vue(ou + '-aide'); await rep(m.bon);
      }
      await p.locator('#suite').waitFor(); await vue(ou + '-reussi'); console.log('   ' + ou + ' → ' + await p.evaluate(function () { return document.getElementById('texte').textContent; })); await tape('#suite');
    }
    await p.waitForFunction(function () { return __jeu.etat.ecran === 'fin' && !document.getElementById('voile').classList.contains('vu'); }); await vue('m' + i + '-fin'); console.log(' ✓ mission ' + i + (await p.locator('#paquet').isVisible() ? ' + paquet' : ''));
  }
  await tape('#finPlan'); await p.waitForFunction(function () { return __jeu.etat.ecran === 'plan'; }); await pause(700); if (dossier) await p.screenshot({ path: path.join(dossier, '999-plan.png') });
  await nav.close(); srv.close(); soucis = soucis.filter(function (x, i) { return soucis.indexOf(x) === i; }); console.log(soucis.length ? '✗ ' + soucis.length + ' souci(s)\n  ' + soucis.join('\n  ') : '✓ tout va bien'); process.exit(soucis.length ? 1 : 0);
})().catch(function (e) { console.log('✗ interrompu : ' + e.message + '\n  ' + soucis.join('\n  ')); process.exit(1); });
