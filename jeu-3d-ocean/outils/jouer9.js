#!/usr/bin/env node
// node jeu-3d-ocean/outils/jouer9.js [largeur hauteur [dossier de captures [missions 1,2…]]]
// Joue la série difficile au doigt, à la vraie vitesse (le sonar se chronomètre) : une erreur exprès par mission, son aide, puis la bonne réponse.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path'), pw; try { pw = require('playwright'); } catch (e) { pw = require('/opt/node22/lib/node_modules/playwright'); }
var W = +(process.argv[2] || 1024), H = +(process.argv[3] || 768), dossier = process.argv[4], racine = path.resolve(__dirname, '..', '..'), soucis = [], n = 0;
var quelles = (process.argv[5] || '1,2,3,4,5,6,7,8,9,10').split(',').map(Number), enchaine = !process.argv[5];
var types = { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.woff2': 'font/woff2', '.jpg': 'image/jpeg' };
var srv = http.createServer(function (q, r) { var f = path.join(racine, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, function (e, d) { r.writeHead(e ? 404 : 200, { 'content-type': types[path.extname(f)] || 'application/octet-stream' }); r.end(e ? '' : d); }); });
(async function () {
  await new Promise(function (ok) { srv.listen(0, ok); }); if (dossier) fs.mkdirSync(dossier, { recursive: true });
  var nav = await pw.chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] }), p = await (await nav.newContext({ viewport: { width: W, height: H }, hasTouch: true, isMobile: Math.min(W, H) < 500 })).newPage();
  p.setDefaultTimeout(60000); p.on('pageerror', function (e) { soucis.push('erreur : ' + e.message); }); p.on('console', function (m) { if (m.type() === 'error') soucis.push('console : ' + m.text()); });
  var pause = function (ms) { return p.waitForTimeout(ms); }, lit = function (s) { return p.evaluate(function (s) { var a = document.querySelector(s); return a && a.getClientRects().length ? a.textContent : ''; }, s); };
  var tape = async function (s) { var l = p.locator(s).first(); await l.scrollIntoViewIfNeeded(); var b = await l.boundingBox(); if (!b) { soucis.push('introuvable : ' + s); return; } await p.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); await pause(150); };
  var aide = async function (s, ou) { await pause(250); var t = await lit(s); if (!t) soucis.push(ou + ' : erreur sans aide'); else console.log('     aide : ' + t); };
  var vue = async function (nom) {
    await pause(500); var d = await p.evaluate(function () { var f = document.querySelector('.fenetre:not([hidden])'), r = [], l = [].slice.call(document.querySelectorAll(f ? '.fenetre button' : '#barre > *, #mission, #jauge, #aide, #outils button, #ici, #suivante')).filter(function (e) { return e.getClientRects().length; }).map(function (e) { return [e.id || e.textContent.slice(0, 20), e.getBoundingClientRect(), e.tagName]; });
      if (f && f.firstElementChild.scrollHeight > f.firstElementChild.clientHeight + 2) r.push('il faut faire défiler la fenêtre de ' + (f.firstElementChild.scrollHeight - f.firstElementChild.clientHeight) + ' px');
      l.forEach(function (a, i) { if (!f && (a[1].left < -1 || a[1].top < -1 || a[1].right > innerWidth + 1 || a[1].bottom > innerHeight + 1)) r.push('dépasse : ' + a[0]); if (a[2] === 'BUTTON' && (a[1].width < 43.5 || a[1].height < 43.5)) r.push('petit : ' + a[0]); l.slice(i + 1).forEach(function (b) { if (Math.min(a[1].right, b[1].right) - Math.max(a[1].left, b[1].left) > 2 && Math.min(a[1].bottom, b[1].bottom) - Math.max(a[1].top, b[1].top) > 2) r.push(a[0] + ' sur ' + b[0]); }); }); return r; });
    d.forEach(function (x) { soucis.push(nom + ' : ' + x); }); if (dossier) await p.screenshot({ path: path.join(dossier, String(++n).padStart(3, '0') + '-' + nom + '.png') });
  };
  // on touche l'eau du côté où l'on veut aller, comme un enfant ; une photo prise en passant est refermée
  var va = async function (x, y, tol) {
    for (var i = 0; i < 400; i++) {
      var r = await p.evaluate(function (a) { var m = __plongee.monde, s = m.sub, dx = a.x - s.x, dy = a.y - s.y, d = Math.hypot(dx, dy); if (__plongee.etat().bloque) return { bloque: 1 }; if (d < a.tol && s.vitesse < .8) return { fini: 1 }; if (d < a.tol) return {}; var t = document.querySelector('#toile'), a0 = Math.atan2(dy, dx), ici = document.querySelector('#ici').getBoundingClientRect(), pres = function (c) { return ici.width && c.x > ici.left - 30 && c.x < ici.right + 30 && c.y > ici.top - 30; };      // au ras du bouton, le navigateur donne le toucher au bouton
        for (var da of [0, .35, -.35, .7, -.7]) for (var f of a.i % 3 ? [1, .6, .35, .2] : [.5, .3, .2]) { var pas = Math.min(da ? Math.max(d, 4) : d, 13 * f), c = m.ecran({ x: s.x + Math.cos(a0 + da) * pas, y: s.y + Math.sin(a0 + da) * pas, z: 0 }); if (c.x > 6 && c.y > 6 && c.x < innerWidth - 6 && c.y < innerHeight - 6 && document.elementFromPoint(c.x, c.y) === t && !pres(c) && !m.viser(c.x, c.y).animal) return { x: c.x, y: c.y }; } return {}; }, { x: x, y: y, tol: tol, i: i });
      if (r.fini) return true; if (r.bloque) { await pause(400); if (await lit('#pSuite')) { await tape('#pSuite'); continue; } if (await lit('#carnet')) { await tape('#cFermer'); continue; } return false; } if (r.x) await p.touchscreen.tap(r.x, r.y); await pause(300);
    } if (dossier) await p.screenshot({ path: path.join(dossier, 'coince.png') }); throw new Error('le sous-marin n’arrive pas : ' + JSON.stringify([x, y, await p.evaluate(function () { var s = __plongee.monde.sub; return [s.x, s.y, s.vitesse, __plongee.etat()]; })])); };
  var D = await import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, '..', 'donnees.js')).toString('base64')), base = 'http://localhost:' + srv.address().port + '/jeu-3d-ocean/';
  for (var q = 0; q < quelles.length; q++) {
    var i = quelles[q]; if (!q || !enchaine) await p.goto(base + '?age=9&m=' + i);
    await p.waitForFunction(function (i) { var e = window.__plongee && __plongee.etat(); return e && e.ecran === 'jeu' && e.iMission === i - 1 && !e.bloque && document.getElementById('mTexte').textContent; }, i);
    var m = await p.evaluate(function (i) { return JSON.parse(JSON.stringify(__plongee.MISSIONS[9][i - 1])); }, i), ou = 'm' + i + '-' + m.type; await pause(700); await vue(ou);
    if (m.type === 'photo') for (var c of ['tortue', m.cible[0]]) {
      for (var t = 0; t < 60; t++) {
        var a = await p.evaluate(function (id) { var w = __plongee.monde, a = w.animaux.find(function (b) { return b.id === id; }), c = w.ecran(a.pos); return { x: a.pos.x, y: a.pos.y, cx: c.x, cy: c.y, vise: a.vu && document.elementFromPoint(c.x, c.y) === document.querySelector('#toile') && w.viser(c.x, c.y).animal === a, bloque: __plongee.etat().bloque }; }, c);
        if (a.bloque) { await pause(500); if ((await lit('#pNom')) === D.animal(c).nom) break; await tape('#pSuite'); } else if (a.vise) { await p.touchscreen.tap(a.cx, a.cy); await pause(1500); } else { await va(a.x, a.y - 1, 9); await pause(300); }
      }
      if (c !== m.cible[0]) await aide('#pAide', ou); await vue(ou + '-' + c); await tape('#pSuite');
    } else if (m.type === 'calcul') {
      await tape('#ici'); await aide('#aide', ou); await vue(ou + '-erreur'); var but = { x: m.juste > 700 ? 47 : 24, y: D.hauteur(m.juste) }; await tape('#redire'); if (await va(but.x, but.y, .7) !== true) soucis.push(ou + ' : interrompu'); await vue(ou + '-la'); await tape('#ici'); await p.locator('#suivante').waitFor(); await vue(ou + '-reussi'); console.log('   ' + ou + ' → ' + await lit('#aide')); await tape('#suivante'); continue;
    } else {
      for (t = 0; t < 8 && !await lit('#quiz'); t++) { await va(60, D.hauteur(m.sous) - 1.5, 1); await pause(400); } await p.locator('#quiz').waitFor(); await pause(700); await vue(ou + '-question'); var choix = m.choix;
      if (m.type === 'sonar') {
        await tape('.depart'); await pause(900); await tape('.stop'); await aide('#qAide', ou); await vue(ou + '-tot');
        for (t = 0; t < 4 && await p.locator('.depart').count(); t++) { await tape('.depart'); await pause(1200); if (!t) await vue(ou + '-en-route'); await p.waitForFunction(function () { return __plongee.mesure().temps >= __plongee.mesure().duree; }, null, { polling: 30 }); await tape('.stop'); await pause(300); }
        choix = await p.evaluate(function (i) { return __plongee.MISSIONS[9][i - 1].suite(__plongee.mesure().duree).choix; }, i); await vue(ou + '-calcul');
      }
      if (m.type === 'chaine') { await tape('[data-rang="3"]'); await aide('#qAide', ou); await vue(ou + '-erreur'); for (t = 0; t < 4; t++) await tape('[data-rang="' + t + '"]'); }
      else for (var bon of [false, true]) { var l = choix.find(function (c) { return !!c.ok === bon; }).t; await p.evaluate(function (l) { var net = function (t) { return t.replace(/[\s\u00a0\u202f]/g, ''); }; [].forEach.call(document.querySelectorAll('#qChoix button'), function (b) { b.id = net(b.textContent) === net(l) ? 'larep' : ''; }); }, l); await tape('#larep'); if (!bon) { await aide('#qAide', ou); await vue(ou + '-aide'); } }
      await p.locator('#qSuite').waitFor(); await vue(ou + '-reussi'); console.log('   ' + ou + ' → ' + await lit('#qAide')); await tape('#qSuite'); continue;
    }
    console.log('   ' + ou);
  }
  if (enchaine) { await p.waitForFunction(function () { return __plongee.etat().ecran === 'final'; }); await pause(600); if (dossier) await p.screenshot({ path: path.join(dossier, '999-fin.png') }); if (!await lit('#fLien') || !await lit('#final .plusFacile') || await lit('#final .plusDifficile')) soucis.push('fin : paquet ou paliers'); var g = await p.evaluate(function () { return JSON.parse(localStorage.getItem('jeu-3d-ocean')); }); if (g.finies[9] !== 10 || g.partie[9]) soucis.push('sauvegarde : ' + JSON.stringify([g.finies, g.partie])); }
  await nav.close(); srv.close(); soucis = soucis.filter(function (x, i) { return soucis.indexOf(x) === i; }); console.log(soucis.length ? '✗ ' + soucis.length + ' souci(s)\n  ' + soucis.join('\n  ') : '✓ tout va bien'); process.exit(soucis.length ? 1 : 0);
})().catch(function (e) { console.log('✗ interrompu : ' + e.message + '\n  ' + soucis.join('\n  ')); process.exit(1); });
