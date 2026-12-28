#!/usr/bin/env node
// La part de l'écran vraiment occupée, sur une tablette debout et couchée : pour trouver les écrans pleins de vide.
//   node outils-jeux/vide.js                              tous les jeux, du plus vide au plus rempli
//   node outils-jeux/vide.js jeu-moulin jeu-raconter      seulement ceux-là
//   options : --captures=DOSSIER   --json=FICHIER   --part=1/3   --age=7   --ensemble=4 (pages à la fois)   --tailles=768x1024,1024x768
// Pour chaque jeu : l'accueil, puis la première activité (on touche comme un enfant). L'écran est coupé en carreaux de 16 px.
// Un carreau est occupé s'il est sur une chose à toucher, une image ou un champ, ou si quelque chose y est dessiné (les couleurs y changent) ; un fond uni ou un dégradé doux ne compte pas.
//   plein : la part de carreaux occupés.   trou : le plus grand rectangle sans rien, en part de l'écran.
// Tous les jeux : sept minutes environ (la 3D est lente) ; lancer --part=1/3, 2/3 et 3/3. Un jeu en 3D peut être pris pendant son chargement : regarder l'image avant de conclure.
// La liste est rangée par « trou », écran le plus vide de chaque jeu. C'est un tri, pas un jugement : un ciel, une feuille à dessin ou une scène 3D sont vides exprès. Regarder l'image.
'use strict';
var fs = require('fs'), path = require('path'), C = require('./tous.js'), option = C.option;
var CAPTURES = option('captures'), SORTIE = option('json'), AGE = +option('age') || 7, ENSEMBLE = +option('ensemble') || 4, CARREAU = 16;
var TAILLES = (option('tailles') || '768x1024,1024x768').split(',').map(function (t) { return t.split('x').map(Number); });
var NOMS = process.argv.slice(2).filter(function (a) { return a.slice(0, 2) !== '--'; });
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }

// dans la page : les rectangles des choses à toucher et des images (pas les décors qui couvrent presque tout)
function pleins() {
  return [].filter.call(document.querySelectorAll('button, a[href], input, textarea, select, img, [role="button"], [data-id]'), function (e) { return __tous.vu(e); }).map(function (e) { var r = e.getBoundingClientRect(); return [r.left, r.top, r.right, r.bottom]; })
    .filter(function (r) { return (r[2] - r[0]) * (r[3] - r[1]) < innerWidth * innerHeight * .5; });
}
// dans une page blanche : l'image de l'écran et les rectangles donnent les deux mesures
async function mesurer(q) {
  var i = new Image(); i.src = 'data:image/png;base64,' + q.png; await i.decode();
  var k = document.createElement('canvas'); k.width = i.width; k.height = i.height; var x = k.getContext('2d', { willReadFrequently: true }); x.drawImage(i, 0, 0);
  var d = x.getImageData(0, 0, i.width, i.height).data, P = q.pas, L = Math.floor(i.width / P), H = Math.floor(i.height / P), t = [], n = 0;
  for (var b = 0; b < H; b++) for (var a = 0; a < L; a++) {
    var bas = [255, 255, 255], haut = [0, 0, 0];
    for (var v = 0; v < P; v += 2) for (var u = 0; u < P; u += 2) { var o = ((b * P + v) * i.width + a * P + u) * 4; for (var c = 0; c < 3; c++) { if (d[o + c] < bas[c]) bas[c] = d[o + c]; if (d[o + c] > haut[c]) haut[c] = d[o + c]; } }
    var plein = Math.max(haut[0] - bas[0], haut[1] - bas[1], haut[2] - bas[2]) > 34, mx = a * P + P / 2, my = b * P + P / 2;
    if (!plein) plein = q.r.some(function (r) { return mx > r[0] && mx < r[2] && my > r[1] && my < r[3]; });
    t.push(plein ? 1 : 0); if (plein) n++;
  }
  // le plus grand rectangle vide (histogramme, ligne après ligne)
  var h = new Array(L).fill(0), mieux = 0, ou = null;
  for (b = 0; b < H; b++) { for (a = 0; a < L; a++) h[a] = t[b * L + a] ? 0 : h[a] + 1; for (a = 0; a < L; a++) { var m = h[a]; for (var e = a; e < L && m; e++) { m = Math.min(m, h[e]); var s = m * (e - a + 1); if (s > mieux) { mieux = s; ou = [a * P, (b - m + 1) * P, (e - a + 1) * P, m * P]; } } } }
  return { plein: Math.round(n / (L * H) * 100), trou: Math.round(mieux / (L * H) * 100), ou: ou };
}
async function un(nav, base, regle, jeu, sortie) {
  var ctx = await nav.newContext({ viewport: { width: TAILLES[0][0], height: TAILLES[0][1] }, hasTouch: true, reducedMotion: 'reduce' }), p = await ctx.newPage(), en3d = /WebGLRenderer|three(\.|-)/.test(C.source(jeu)); p.setDefaultTimeout(20000);
  try {
    await ctx.route(function (u) { return u.origin !== base; }, function (r) { r.abort(); });
    await p.addInitScript(C.outilsPage); await p.goto(base + '/joueurs/');
    await p.evaluate(function (a) { Joueurs.choisir(Joueurs.creer({ nom: 'Essai', perso: 'panda', couleur: Joueurs.COULEURS[3], age: a }).id); }, AGE);
    await p.goto(C.adresse(base, jeu), { waitUntil: 'load', timeout: 45000 }); await pause(en3d ? 3000 : 900);
    for (var ecran of ['accueil', 'activite']) {
      if (ecran === 'activite') for (var i = 0; i < 2; i++) { var c = await p.evaluate(function () { return __tous.suivant(); }); if (c) await p.touchscreen.tap(c.x, c.y); await pause(en3d ? 2000 : 900); if (p.url().indexOf(C.adresse(base, jeu)) !== 0) throw new Error('le toucher fait quitter le jeu'); }
      for (var t of TAILLES) {
        await p.setViewportSize({ width: t[0], height: t[1] }); await pause(en3d ? 900 : 350);
        var b = await p.screenshot({ timeout: 40000 }), m = await regle.evaluate(mesurer, { png: b.toString('base64'), r: await p.evaluate(pleins), pas: CARREAU });
        m.jeu = jeu; m.ecran = ecran; m.taille = t.join('x'); sortie.push(m);
        if (CAPTURES) fs.writeFileSync(path.join(CAPTURES, C.nomFichier(jeu) + '-' + ecran + '-' + m.taille + '.png'), b);
      }
    }
  } catch (e) { console.log('? ' + jeu + ' : ' + String(e.message).split('\n')[0]); }
  await ctx.close();
}
(async function () {
  var l = NOMS.length ? NOMS : C.dossiers(), part = option('part').split('/').map(Number), sortie = []; if (part[1]) l = l.filter(function (_, i) { return i % part[1] === part[0] - 1; });
  if (CAPTURES) fs.mkdirSync(CAPTURES, { recursive: true });
  var s = await C.serveur(), base = 'http://127.0.0.1:' + s.address().port, nav = await require('playwright').chromium.launch(), file = l.slice();
  await Promise.all(Array.from({ length: ENSEMBLE }, async function () { var regle = await nav.newPage(), j; while ((j = file.shift())) await un(nav, base, regle, j, sortie); }));
  await nav.close(); s.close(); if (SORTIE) fs.writeFileSync(SORTIE, JSON.stringify(sortie));
  var par = {}; sortie.forEach(function (m) { (par[m.jeu] = par[m.jeu] || []).push(m); });
  Object.keys(par).map(function (j) { return { j: j, l: par[j], pire: Math.max.apply(null, par[j].map(function (m) { return m.trou; })) }; }).sort(function (a, b) { return b.pire - a.pire; })
    .forEach(function (g) { console.log(g.j.padEnd(24) + g.l.map(function (m) { return m.ecran.slice(0, 3) + ' ' + m.taille + ' plein ' + m.plein + ' % trou ' + m.trou + ' %'; }).join('   ')); });
  console.log(Object.keys(par).length + ' jeux mesurés sur ' + l.length + '.');
})();
