#!/usr/bin/env node
// node outils/apercu.js [--police dossier] [sortie.png] : compose l'affiche du jeu (640x360, rendue en double taille)
// avec les vrais dessins du jeu. L'image est ensuite réduite et enregistrée en apercu.jpg.
'use strict';
var fs = require('fs'), path = require('path'), chromium = require('playwright').chromium;
var ARG = process.argv.slice(2), ip = ARG.indexOf('--police'), POLICE = ip >= 0 ? ARG.splice(ip, 2)[1] : null;
var SORTIE = ARG[0] || path.join(__dirname, '..', 'apercu.png'), ICI = path.join(__dirname, '..');
global.window = {}; require('../dessins.js'); var D = global.window.Dessins;
function pose(x, y, w, dedans, plus) { return '<div style="position:absolute;left:' + x + 'px;top:' + y + 'px;width:' + w + 'px;' + (plus || '') + '">' + dedans + '</div>'; }
function carte(id, w) { return '<span style="display:block;width:' + w + 'px;height:' + (id === 'b' ? w * 0.6 : w * 1.2) + 'px">' + D.figure(id) + '</span>'; }
var police = POLICE ? fs.readFileSync(path.join(POLICE, 'baloo.css'), 'utf8').replace(/url\((https:[^)]+)\)/g, function (x, u) { return 'url(data:font/woff2;base64,' + fs.readFileSync(path.join(POLICE, path.basename(u))).toString('base64') + ')'; }) : '';
var html = '<!doctype html><html lang="fr"><meta charset="utf-8"><style>' + police + fs.readFileSync(path.join(ICI, 'style.css'), 'utf8') +
  'body{width:640px;height:360px;position:relative;--u:6.4px} svg{overflow:visible} .rue{height:17%!important}' +
  '.titre{position:absolute;left:50%;top:36px;transform:translateX(-50%);padding:2px 26px 0;border-radius:99px;background:#fffdf7;box-shadow:0 0 0 3px #6a3fb5,0 6px 0 #4b2a8a;font-size:35px;font-weight:800;color:#4b2a8a;white-space:nowrap;line-height:1.45}' +
  '.mes{position:absolute;display:flex;align-items:center;background:#fff;border-radius:10px;box-shadow:0 0 0 3px #6a3fb5,0 5px 10px rgba(46,33,71,.2);padding:0 4px}' +
  '</style><body><div id="decor"><i class="ciel"></i><i class="fanions"></i><i class="rue"></i></div>' +
  '<div class="titre">Le carnaval des rythmes</div>' +
  pose(22, 150, 132, D.bete('ours')) + pose(118, 222, 84, D.instrument('tambour')) +
  pose(232, 118, 176, D.perroquet(false)) +
  pose(408, 150, 214, D.char('grenouille')) +
  pose(392, 246, 60, D.instrument('maracas'), 'transform:rotate(-8deg)') +
  pose(196, 250, 58, D.instrument('cloche'), 'transform:rotate(8deg)') +
  '<div class="mes" style="left:20px;top:104px;transform:rotate(-5deg)">' + carte('n', 34) + carte('c', 34) + carte('s', 34) + '</div>' +
  '<div class="mes" style="left:512px;top:106px;transform:rotate(5deg)">' + carte('c', 34) + carte('n', 34) + '</div>' +
  '</body></html>';
(async function () {
  var nav = await chromium.launch(), page = await nav.newPage({ viewport: { width: 640, height: 360 }, deviceScaleFactor: 2 });
  await page.setContent(html); await page.evaluate(function () { return document.fonts.ready; });
  await page.screenshot({ path: SORTIE }); await nav.close();
  console.log(SORTIE);
})();
