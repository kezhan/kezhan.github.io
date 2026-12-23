// node essais.js [http://localhost:8123/jeu-chinois/] [dossier des captures]
// Joue vraiment au jeu avec Playwright (Chromium) : de vrais tracés au pointeur le long des médianes, chaque étape des deux âges
// jusqu'au bout ; un trait à l'envers et un trait dans le mauvais ordre doivent être refusés ; trois tailles d'écran ;
// processeur ralenti 4 fois ; aucune erreur dans la console. Il faut servir le site (n'importe quel serveur statique).
'use strict';
var chromium = require('playwright').chromium, path = require('path'), fs = require('fs');
var URL_JEU = process.argv[2] || 'http://localhost:8123/jeu-chinois/', SORTIE = process.argv[3] || path.join(__dirname, '..', '..', 'captures-chinois');
var soucis = 0, erreursConsole = [];
var PARTIES = (process.env.PARTIES || 'jeu,refus,tailles,ralenti,calme').split(',');   // pour ne rejouer qu'une partie des essais
function partie(p) { return PARTIES.indexOf(p) >= 0; }
function dit(ok, texte) { if (!ok) soucis++; console.log((ok ? '  ok    ' : '  ECHEC ') + texte); return ok; }
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }

async function ouvre(nav, taille, options) {
  options = options || {};
  var ctx = await nav.newContext({ viewport: taille, hasTouch: true, deviceScaleFactor: options.dpr || 1, reducedMotion: options.calme ? 'reduce' : 'no-preference' });
  var page = await ctx.newPage();
  page.on('console', function (m) { if (m.type() === 'error') erreursConsole.push(taille.width + 'x' + taille.height + ' : ' + m.text()); });
  page.on('pageerror', function (e) { erreursConsole.push(taille.width + 'x' + taille.height + ' : ' + e.message); });
  // la police vient de Google Fonts, hors d'atteinte ici : on répond une feuille vide
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.fulfill({ status: 200, contentType: 'text/css', body: '' }); });
  if (options.sansPaquet) await page.route(/cartes\/paquet\.js/, function (r) { r.fulfill({ status: 200, contentType: 'text/javascript', body: '' }); });
  await page.goto(URL_JEU);
  await page.waitForFunction('window.__pinceau');
  return page;
}
function etat(page) {
  return page.evaluate(function () {
    var P = window.__pinceau, a = P.J.liste[P.J.n] || {};
    return { ecran: document.body.getAttribute('data-ecran'), a: a, n: P.J.n, total: P.J.liste.length, i: P.T.i, erreurs: P.T.erreurs, fini: document.getElementById('tablette').classList.contains('fini'),
      suivant: !document.getElementById('suivant').disabled, bulle: document.getElementById('bulle').textContent };
  });
}
// trace une ligne au pointeur (souris ou doigt) en passant par tous les points
async function tracer(page, pts, tactile) {
  var fin = [], i, k;
  for (i = 0; i < pts.length - 1; i++) for (k = 0; k < 4; k++) fin.push([pts[i][0] + (pts[i + 1][0] - pts[i][0]) * k / 4, pts[i][1] + (pts[i + 1][1] - pts[i][1]) * k / 4]);
  fin.push(pts[pts.length - 1]);
  if (tactile) {
    var c = await page.context().newCDPSession(page);
    await c.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: fin[0][0], y: fin[0][1] }] });
    for (i = 1; i < fin.length; i++) await c.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: fin[i][0], y: fin[i][1] }] });
    await c.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    await c.detach();
  } else {
    await page.mouse.move(fin[0][0], fin[0][1]); await page.mouse.down();
    for (i = 1; i < fin.length; i++) await page.mouse.move(fin[i][0], fin[i][1]);
    await page.mouse.up();
  }
}
function attendu(page, j) { return page.evaluate(function (j) { return window.__pinceau.T.attendu(j); }, j == null ? null : j); }
// un enfant ne suit pas la médiane au millimètre : on décale et on fait trembler un peu le tracé
function tremble(pts, ampleur) { var dx = (Math.random() - 0.5) * ampleur, dy = (Math.random() - 0.5) * ampleur; return pts.map(function (p) { return [p[0] + dx + (Math.random() - 0.5) * ampleur * 0.3, p[1] + dy + (Math.random() - 0.5) * ampleur * 0.3]; }); }

// « Suivant » bat doucement (Playwright attendrait qu'il se tienne tranquille) et les quiz avancent aussi tout seuls : on clique dans la page
function suivant(page) { return page.evaluate(function () { var b = document.getElementById('suivant'); if (!b.disabled) b.click(); }); }
// joue l'activité en cours ; rend son type
async function joue(page, o) {
  o = o || {};
  var e = await etat(page), a = e.a, garde = 0;
  if (a.t === 'geste' || a.t === 'trace' || a.t === 'ton') {
    var cote = await page.evaluate(function () { return window.__pinceau.T.cote; });
    while (!(e = await etat(page)).fini) {
      if (++garde > 40) { dit(false, 'tracé bloqué : ' + JSON.stringify(a) + ' au trait ' + e.i + ' — ' + e.bulle); return 'bloque'; }
      var avant = e.i, pts = await attendu(page);
      await tracer(page, tremble(pts, cote * (o.ampleur == null ? 0.03 : o.ampleur)), o.tactile);
      e = await etat(page);
      if (e.i === avant && !e.fini) { o.refus = (o.refus || 0) + 1; await pause(350); }
    }
    if (o.capture && a.t === o.capture.t && (!o.capture.c || o.capture.c === a.c) && (!o.capture.m || o.capture.m === a.m)) { await pause(600); await page.screenshot({ path: o.capture.fichier }); o.capture = null; }
    await suivant(page);
  } else if (a.t === 'ou') { await page.click('#quiz .tuile[data-c="' + a.c + '"]'); await suivant(page); }
  else if (a.t === 'sens' || a.t === 'pinyin' || a.t === 'compte') {
    var v = await page.evaluate(function (a) { var k = window.LECONS.CAR[a.c]; return a.t === 'sens' ? k.s : a.t === 'pinyin' ? k.p : String(k.n); }, a);
    if (o.captureQuiz && o.captureQuiz[a.t]) { await pause(900); await page.screenshot({ path: o.captureQuiz[a.t] }); delete o.captureQuiz[a.t]; }
    await page.click('#quiz .tuile[data-v="' + v + '"]'); await suivant(page);
  } else if (a.t === 'regle') {
    var bon = await page.evaluate(function (a) { return window.LECONS.REGLES[a.r].a; }, a);
    await page.click('#quiz .tuile[data-v="' + bon + '"]');
    if (o.captureQuiz && o.captureQuiz.regle) { await pause(1600); await page.screenshot({ path: o.captureQuiz.regle }); delete o.captureQuiz.regle; }
    await suivant(page);
  } else if (a.t === 'relie') {
    for (var q = 0; q < a.cs.length; q++) {
      var s = await page.evaluate(function (c) { return window.LECONS.CAR[c].s; }, a.cs[q]);
      await page.click('#quiz .tuile[data-c="' + a.cs[q] + '"]');
      if (o.captureQuiz && o.captureQuiz.relie && q === 2) { await page.screenshot({ path: o.captureQuiz.relie }); delete o.captureQuiz.relie; }
      await page.click('#quiz .tuile[data-s="' + s + '"]:not(.oui)');
    }
    await suivant(page);
  } else if (a.t === 'tons') {
    for (var t = 1; t <= 4; t++) await page.click('#quiz .tuile[data-t="' + t + '"]');
    if (o.captureQuiz && o.captureQuiz.tons) { await pause(800); await page.screenshot({ path: o.captureQuiz.tons }); delete o.captureQuiz.tons; }
    await suivant(page);
  } else if (a.t === 'mot') {
    var cs = Array.from(a.m);
    for (var w = 0; w < cs.length; w++) await page.click('#quiz .tuile[data-c="' + cs[w] + '"]:not(.pose)');
    if (o.captureQuiz && o.captureQuiz.mot) { await pause(500); await page.screenshot({ path: o.captureQuiz.mot }); delete o.captureQuiz.mot; }
    await suivant(page);
  } else { dit(false, 'activité inconnue ' + JSON.stringify(a)); return 'bloque'; }
  return a.t;
}
// joue une étape entière depuis le chemin ; rend le compte des activités par type
async function joueEtape(page, i, o) {
  await page.click('.etape[data-i="' + i + '"]');
  var vus = {}, garde = 0, e;
  while ((e = await etat(page)).ecran === 'jeu') {
    if (++garde > 80) { dit(false, 'étape ' + i + ' sans fin'); break; }
    var t = await joue(page, o); if (t === 'bloque') break; vus[t] = (vus[t] || 0) + 1;
  }
  return vus;
}
function paquets(page, age) { return page.evaluate(function (age) { try { return (JSON.parse(localStorage.getItem('cartes-album-' + age) || '{}').paquets) || 0; } catch (e) { return -1; } }, age); }
async function debordement(page, nom) {
  var r = await page.evaluate(function () {
    var d = document.documentElement, soucis = [];
    if (d.scrollWidth > window.innerWidth + 1) soucis.push('page plus large que l’écran (' + d.scrollWidth + ')');
    Array.prototype.forEach.call(document.querySelectorAll('#barre > *, #jeu:not([hidden]) #tablette:not([hidden]), #jeu:not([hidden]) #outils button:not([hidden]), #jeu:not([hidden]) #bulle, #jeu:not([hidden]) #quiz:not([hidden]) .tuile, #jeu:not([hidden]) .carte-mot, #accueil:not([hidden]) .age, #fin:not([hidden]) .gros, #accueil:not([hidden]) h1'), function (el) {
      var b = el.getBoundingClientRect(); if (!b.width || el.hidden) return;
      if (b.left < -1 || b.right > window.innerWidth + 1 || b.top < -1 || (document.body.getAttribute('data-ecran') !== 'fin' && b.bottom > window.innerHeight + 1)) soucis.push((el.id || el.className) + ' sort de l’écran');
    });
    var bu = document.getElementById('bulle'); if (bu && bu.offsetParent && bu.scrollHeight > bu.clientHeight + 2) soucis.push('bulle coupée');
    return soucis;
  });
  dit(!r.length, nom + ' : rien ne déborde' + (r.length ? ' — ' + r.join(' ; ') : ''));
}

(async function () {
  fs.mkdirSync(SORTIE, { recursive: true });
  var nav = await chromium.launch(), page, e, i, vus;
  function cap(nom) { return path.join(SORTIE, nom + '.png'); }

  /* ---------- 1180 x 820 : tout le jeu, aux deux âges ---------- */
  for (var age of partie('jeu') ? ['4', '7'] : []) {
    console.log('\n' + age + ' ans, 1180 x 820, toutes les étapes');
    page = await ouvre(nav, { width: 1180, height: 820 });
    if (age === '4') { await pause(1200); await page.screenshot({ path: cap('accueil-1180') }); await debordement(page, 'accueil'); }
    await page.click('.age[data-age="' + age + '"]');
    var nb = await page.evaluate(function (age) { return window.LECONS.ETAPES[age].length; }, age), total = {}, refus = { refus: 0 };
    dit(nb >= 10, nb + ' étapes');
    await pause(500); await page.screenshot({ path: cap('chemin-' + age) });
    var captures = age === '4' ? { 'guide': 1 } : {};
    for (i = 0; i < nb; i++) {
      var avant = await paquets(page, age), o = { refus: 0, captureQuiz: {} };
      if (age === '7' && i === 3) o.captureQuiz = { tons: cap('quiz-tons'), regle: cap('quiz-regle'), relie: cap('quiz-relie') };
      if (age === '7' && i === 4) { o.captureQuiz = { mot: cap('quiz-mot'), compte: cap('quiz-compte'), pinyin: cap('quiz-pinyin') }; o.capture = { t: 'trace', m: 'memoire', fichier: cap('trace-memoire-7') }; }
      if (age === '7' && i === 3) o.capture = { t: 'ton', fichier: cap('ton-dessine') };
      if (age === '4' && i === 6) o.capture = { t: 'trace', m: 'guide', fichier: cap('trace-fini-4') };
      vus = await joueEtape(page, i, o);
      e = await etat(page);
      var apres = await paquets(page, age), faite = await page.evaluate(function (x) { var P = window.__pinceau, E = window.LECONS.ETAPES[x.age][x.i]; return P.etat.ages[x.age].faites[E.id] || 0; }, { age: age, i: i });
      dit(e.ecran === 'fin' && faite === 1 && apres === avant + 1, 'étape ' + (i + 1) + ' jouée jusqu’au bout (' + Object.keys(vus).map(function (k) { return vus[k] + ' ' + k; }).join(', ') + '), un paquet de cartes' + (o.refus ? ', ' + o.refus + ' tracé(s) repris' : ''));
      Object.keys(vus).forEach(function (k) { total[k] = (total[k] || 0) + vus[k]; }); refus.refus += o.refus;
      if (i === 0) { await pause(1800); await page.screenshot({ path: cap('fin-' + age) }); await debordement(page, 'fin d’étape'); }
      await page.click('#maison');
    }
    console.log('  activités : ' + JSON.stringify(total) + ', tracés repris : ' + refus.refus);
    // rejouer une étape déjà réussie ne redonne pas de paquet
    var p0 = await paquets(page, age); await joueEtape(page, 0, {}); var p1 = await paquets(page, age);
    dit(p0 === p1, 'rejouer une étape réussie ne redonne pas de paquet (' + p0 + ' → ' + p1 + ')');
    await page.click('#maison');
    // la progression est gardée après rechargement
    await page.reload(); await page.waitForFunction('window.__pinceau'); await page.click('.age[data-age="' + age + '"]');
    var faites = await page.evaluate(function () { return document.querySelectorAll('.etape.faite').length; });
    dit(faites === nb, 'progression gardée après rechargement : ' + faites + ' étapes cochées');
    // le carnet garde les caractères réussis, et « Le panda choisit » lance une révision
    await page.click('#versCarnet'); await pause(400);
    var feuillets = await page.evaluate(function () { return document.querySelectorAll('.feuillet').length; });
    var appris = await page.evaluate(function (age) { var n = {}; window.LECONS.ETAPES[age].forEach(function (e) { (e.neufs || []).forEach(function (c) { n[c] = 1; }); }); return Object.keys(n).length; }, age);
    dit(feuillets === appris, 'carnet : ' + feuillets + ' caractères gardés sur ' + appris + ' appris');
    await page.screenshot({ path: cap('carnet-' + age) });
    await page.click('.feuillet'); await pause(300); await page.screenshot({ path: cap('feuillet-' + age) }); await page.click('#panneauFerme');
    await page.click('#maison'); await page.click('#versRevision');
    var gr = 0; while ((await etat(page)).ecran === 'jeu' && ++gr < 20) await joue(page, {});
    dit((await etat(page)).ecran === 'fin', 'révision « Le panda choisit » jouée jusqu’au bout');
    // les caractères mal sus reviennent d'abord
    var ordre = await page.evaluate(function (age) {
      var P = window.__pinceau, S = P.etat.ages[age], cs = Object.keys(S.srs); S.srs[cs[3]].b = 0; S.srs[cs[3]].d = S.tour - 40;
      var l = P.derouler(window.LECONS.ETAPES[age][age === '4' ? 9 : 12]).filter(function (a) { return a.revu; }).map(function (a) { return a.c; });
      return { mal: cs[3], revus: l };
    }, age);
    dit(ordre.revus.indexOf(ordre.mal) === 0, 'répétition espacée : ' + ordre.mal + ', mal su, revient en premier (' + ordre.revus.join(' ') + ')');
    await page.close();
  }

  /* ---------- les refus : à l'envers, dans le mauvais ordre ---------- */
  if (partie('refus')) console.log('\nRefus d’un trait à l’envers et d’un trait dans le mauvais ordre');
  for (var cas of !partie('refus') ? [] : [{ age: '4', etape: 3, c: '十' }, { age: '7', etape: 1, c: '十' }, { age: '7', etape: 4, c: '木' }]) {
    page = await ouvre(nav, { width: 1180, height: 820 });
    await page.click('.age[data-age="' + cas.age + '"]'); await page.click('.etape[data-i="' + cas.etape + '"]');
    var g = 0; while (++g < 30) { e = await etat(page); if (e.a.t === 'trace' && e.a.c === cas.c) break; await joue(page, {}); }
    await pause(200);
    var pts = await attendu(page, 0);
    await tracer(page, pts.slice().reverse()); e = await etat(page);
    dit(e.i === 0 && e.erreurs === 1 && /autre sens|autre bout/.test(e.bulle), cas.age + ' ans, ' + cas.c + ' : premier trait tracé à l’envers → refusé (« ' + e.bulle + ' »)');
    await pause(1700);
    if (cas.age === '7' && cas.c === '十') await page.screenshot({ path: cap('refus-remontre') });
    await tracer(page, await attendu(page, 1)); e = await etat(page);
    dit(e.i === 0 && e.erreurs === 2 && /après|d’abord/.test(e.bulle), cas.age + ' ans, ' + cas.c + ' : deuxième trait tracé en premier → refusé (« ' + e.bulle + ' »)');
    await pause(400);
    await tracer(page, [[pts[0][0] + 150, pts[0][1] + 190], [pts[0][0] + 260, pts[0][1] + 120], [pts[0][0] + 150, pts[0][1] + 60]]); e = await etat(page);
    dit(e.i === 0 && e.erreurs === 3, cas.age + ' ans, ' + cas.c + ' : gribouillis ailleurs → refusé sans avancer (« ' + e.bulle + ' »)');
    await pause(300);
    await tracer(page, await attendu(page, 0)); e = await etat(page);
    dit(e.i === 1, cas.age + ' ans, ' + cas.c + ' : le bon trait dans le bon sens est accepté ensuite');
    var punition = await page.evaluate(function () { return /perdu|faux|raté|mauvais/i.test(document.getElementById('jeu').textContent); });
    dit(!punition, 'aucun mot de punition à l’écran');
    await page.close();
  }
  // le dessin des tons : un geste plat ne passe pas pour un ton creux
  page = await ouvre(nav, { width: 1180, height: 820 });
  var tons = await page.evaluate(function () {
    var q = window.__pinceau.quelTon;
    return [q([[200, 300], [500, 310], [820, 295]]), q([[220, 640], [800, 260]]), q([[200, 420], [430, 700], [820, 330]]), q([[220, 240], [800, 700]]), q([[800, 300], [200, 300]]), q([[400, 300], [430, 300]])];
  });
  dit(tons.join() === '1,2,3,4,-1,0', 'les quatre tons sont reconnus comme des gestes : ' + tons.join(' '));
  await page.close();

  /* ---------- tablette debout, téléphone, téléphone couché ---------- */
  for (var t of !partie('tailles') ? [] : [{ w: 820, h: 1180, nom: 'tablette debout' }, { w: 390, h: 844, nom: 'téléphone', dpr: 2 }, { w: 844, h: 390, nom: 'téléphone couché', dpr: 2 }]) {
    console.log('\n' + t.nom + ' ' + t.w + ' x ' + t.h);
    for (var ag of ['4', '7']) {
      page = await ouvre(nav, { width: t.w, height: t.h }, { dpr: t.dpr });
      if (ag === '4') { await pause(900); await page.screenshot({ path: cap('accueil-' + t.w) }); await debordement(page, 'accueil'); }
      await page.click('.age[data-age="' + ag + '"]'); await pause(400);
      if (ag === '7') await page.screenshot({ path: cap('chemin-' + t.w), fullPage: false });
      await debordement(page, 'chemin ' + ag + ' ans');
      var etapes = ag === '4' ? [0, 5] : [3, 4, 10];
      for (var n of etapes) {
        await page.click('.etape[data-i="' + n + '"]');
        var types = {}, gg = 0;
        while ((e = await etat(page)).ecran === 'jeu' && ++gg < 80) {
          if (!types[e.a.t]) { types[e.a.t] = 1; await pause(350); await debordement(page, ag + ' ans, ' + e.a.t + (e.a.m ? ' ' + e.a.m : '')); if (e.a.t === 'trace' || e.a.t === 'tons' || e.a.t === 'relie' || e.a.t === 'mot' || e.a.t === 'regle') await page.screenshot({ path: cap(e.a.t + '-' + ag + '-' + t.w) }); }
          await joue(page, { tactile: true });
        }
        dit(e.ecran === 'fin', ag + ' ans, étape ' + (n + 1) + ' jouée au doigt jusqu’au bout');
        if (n === etapes[0]) { await pause(1500); await page.screenshot({ path: cap('fin-' + ag + '-' + t.w) }); }
        await page.click('#maison');
      }
      await page.close();
    }
  }

  /* ---------- processeur ralenti 4 fois : le pinceau doit rester fluide ---------- */
  if (partie('ralenti')) {
  console.log('\nProcesseur ralenti 4 fois');
  page = await ouvre(nav, { width: 1180, height: 820 }, { dpr: 2 });
  var cdp = await page.context().newCDPSession(page); await cdp.send('Emulation.setCPUThrottlingRate', { rate: 4 });
  await page.click('.age[data-age="7"]'); await page.click('.etape[data-i="13"]');
  var gl = 0; while (++gl < 30) { e = await etat(page); if (e.a.t === 'trace') break; await joue(page, {}); }
  await pause(300);
  await page.evaluate(function () {
    window.__images = []; var d = performance.now(), cv = document.getElementById('vif');
    window.__moves = 0; cv.addEventListener('pointermove', function () { window.__moves++; });
    (function f(h) { window.__images.push(h - d); d = h; window.__raf = requestAnimationFrame(f); })(d);
  });
  var t0 = Date.now(), traits = 0;
  while (!(e = await etat(page)).fini && traits < 40) { await tracer(page, await attendu(page)); traits++; }
  var duree = Date.now() - t0;
  var mes = await page.evaluate(function () { cancelAnimationFrame(window.__raf); var a = window.__images.slice(2).sort(function (x, y) { return x - y; }); return { n: a.length, med: a[Math.floor(a.length / 2)], p95: a[Math.floor(a.length * 0.95)], max: a[a.length - 1], moves: window.__moves }; });
  dit(e.fini && mes.p95 < 50, '熊 (14 traits) tracé en ' + duree + ' ms ; images : médiane ' + mes.med.toFixed(1) + ' ms, 95 % sous ' + mes.p95.toFixed(1) + ' ms, pire ' + mes.max.toFixed(1) + ' ms (' + mes.moves + ' mouvements du pointeur)');
  await pause(900);
  // au repos, rien ne se redessine : le canvas ne tourne que quand ça bouge
  var repos = await page.evaluate(function () {
    return new Promise(function (res) {
      var n = 0, o = CanvasRenderingContext2D.prototype, noms = ['fill', 'stroke', 'clearRect', 'fillRect'], vieux = {};
      noms.forEach(function (k) { vieux[k] = o[k]; o[k] = function () { n++; return vieux[k].apply(this, arguments); }; });
      setTimeout(function () { noms.forEach(function (k) { o[k] = vieux[k]; }); res(n); }, 1500);
    });
  });
  dit(repos === 0, 'au repos, aucun dessin dans les canvas pendant 1,5 s (' + repos + ' appels)');
  await page.screenshot({ path: cap('xiong-ralenti') });
  await page.close();
  }

  /* ---------- mouvement réduit, et jeu ouvert sans ../cartes/paquet.js ---------- */
  if (partie('calme')) {
  console.log('\nMouvement réduit, et sans paquet.js');
  page = await ouvre(nav, { width: 1180, height: 820 }, { calme: true, sansPaquet: true });
  dit(await page.evaluate(function () { return !window.Paquet; }), 'paquet.js absent');
  await page.click('.age[data-age="7"]'); vus = await joueEtape(page, 4, {}); e = await etat(page);
  var cadeau = await page.evaluate(function () { return document.getElementById('cadeau').hidden; });
  dit(e.ecran === 'fin' && cadeau, 'étape jouée jusqu’au bout sans paquet.js et en mouvement réduit, sans cadeau annoncé');
  var anim = await page.evaluate(function () { return getComputedStyle(document.querySelector('.rouleau')).animationDuration; });
  dit(parseFloat(anim) <= 0.011, 'prefers-reduced-motion respecté (animations à ' + anim + ')');
  // réglages : la voix chinoise manque ici, et c'est dit
  await page.click('#reglage'); await pause(200);
  var reg = await page.evaluate(function () { return { zh: !!window.__pinceau.voix.zh, texte: document.getElementById('panneauCorps').textContent }; });
  dit(reg.zh ? /trouvée/.test(reg.texte) : /pas de voix chinoise sur cet appareil/.test(reg.texte), 'réglages : ' + (reg.zh ? 'voix chinoise trouvée' : 'l’absence de voix chinoise est dite clairement'));
  await page.screenshot({ path: cap('reglages') });
  await page.click('#panneauFerme');
  // le bouton son coupe tout
  await page.click('#son'); dit(await page.evaluate(function () { return window.__pinceau.etat.son === false && document.getElementById('son').getAttribute('aria-pressed') === 'true'; }), 'le bouton coupe le son');
  await page.close();
  }

  console.log('\nConsole : ' + (erreursConsole.length ? erreursConsole.length + ' erreur(s)\n  ' + erreursConsole.slice(0, 10).join('\n  ') : 'aucune erreur'));
  if (erreursConsole.length) soucis++;
  await nav.close();
  console.log(soucis ? '\n' + soucis + ' souci(s).' : '\nTout est en ordre.');
  process.exit(soucis ? 1 : 0);
})().catch(function (e) { console.error(e); process.exit(1); });
