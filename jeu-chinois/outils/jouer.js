// node outils/jouer.js [http://localhost:8731/jeu-chinois/] [dossier des captures]   (PARTIES=jeu,refus,mains,tailles,defauts,ralenti,calme pour n'en rejouer qu'une partie)
// Joue vraiment au jeu avec Playwright (Chromium) : de vrais tracés à la souris et au doigt le long des médianes, chaque étape des
// deux âges jusqu'au bout ; les refus (à l'envers, mauvais ordre, gribouillis) ; des mains d'enfant (maladresses acceptées,
// tapotement, paume, second doigt, toucher annulé) ; cinq tailles d'écran (rien ne déborde, cibles de 44 px, aucun texte coupé) ;
// sauvegarde abîmée, stockage interdit, rechargement en cours d'étape, voix absente ou sans mandarin, son coupé, paquet.js absent ;
// processeur ralenti 4 fois ; mouvement réduit ; aucune erreur dans la console.
// Il faut servir le site depuis la racine du dépôt (python3 -m http.server 8731). Compter une demi-heure pour tout rejouer.
'use strict';
var chromium = require('playwright').chromium, path = require('path'), fs = require('fs');
var URL_JEU = process.argv[2] || 'http://localhost:8731/jeu-chinois/', SORTIE = process.argv[3] || path.join(require('os').tmpdir(), 'captures-chinois');
var soucis = 0, erreursConsole = [];
var PARTIES = (process.env.PARTIES || 'jeu,refus,mains,tailles,defauts,ralenti,calme').split(',');   // pour ne rejouer qu'une partie des essais
function partie(p) { return PARTIES.indexOf(p) >= 0; }
function dit(ok, texte) { if (!ok) soucis++; console.log((ok ? '  ok    ' : '  ECHEC ') + texte); return ok; }
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }

async function ouvre(nav, taille, options) {
  options = options || {};
  var ctx = await nav.newContext({ viewport: taille, hasTouch: true, deviceScaleFactor: options.dpr || 1, reducedMotion: options.calme ? 'reduce' : 'no-preference' });
  var page = await ctx.newPage();
  page.on('console', function (m) { if (m.type() === 'error' && !(options.paquet404 && /404/.test(m.text()))) erreursConsole.push(taille.width + 'x' + taille.height + ' : ' + m.text()); });
  page.on('pageerror', function (e) { erreursConsole.push(taille.width + 'x' + taille.height + ' : ' + e.message); });
  // la police vient de Google Fonts, hors d'atteinte ici : on répond une feuille vide
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.fulfill({ status: 200, contentType: 'text/css', body: '' }); });
  if (options.sansPaquet) await page.route(/cartes\/paquet\.js/, function (r) { r.fulfill({ status: 200, contentType: 'text/javascript', body: '' }); });
  if (options.paquet404) await page.route(/cartes\/paquet\.js/, function (r) { r.fulfill({ status: 404, contentType: 'text/plain', body: 'absent' }); });
  if (options.avant) await page.addInitScript(options.avant, options.arg);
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
    // tout ce qui se touche fait au moins 44 px, et aucun texte n'est coupé dans sa boîte
    Array.prototype.forEach.call(document.querySelectorAll('button, a[href], input, label.coche'), function (el) {
      var b = el.getBoundingClientRect(); if (!b.width || !el.offsetParent || el.disabled) return;
      if (el.tagName === 'INPUT' && el.closest('label')) return;
      if (el.tagName === 'A' && el.closest('.petit')) return;   // un lien dans une phrase (la licence)
      if (b.width < 43.5 || b.height < 43.5) soucis.push('cible trop petite : ' + (el.id || el.className || el.tagName) + ' ' + Math.round(b.width) + '×' + Math.round(b.height));
    });
    Array.prototype.forEach.call(document.querySelectorAll('button, #bulle, #titre, .carte-mot p, .tuile, .etape b, .etape i, h1, h2, .histoire, .sur'), function (el) {
      if (!el.offsetParent) return; var st = getComputedStyle(el);
      if ((st.overflow !== 'visible' || st.textOverflow === 'ellipsis') && (el.scrollWidth > el.clientWidth + 2 || el.scrollHeight > el.clientHeight + 2)) soucis.push('texte coupé : ' + (el.id || el.className || el.tagName) + ' « ' + el.textContent.trim().slice(0, 24) + ' »');
    });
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
  for (var t of !partie('tailles') ? [] : [{ w: 1180, h: 820, nom: 'tablette couchée' }, { w: 820, h: 1180, nom: 'tablette debout' }, { w: 1024, h: 768, nom: 'petite tablette' }, { w: 844, h: 390, nom: 'téléphone couché', dpr: 2 }, { w: 390, h: 844, nom: 'téléphone', dpr: 2 }].filter(function (x) { return !process.env.TAILLES || process.env.TAILLES.split(',').indexOf(String(x.w)) >= 0; })) {   // TAILLES=390,844 pour n'en rejouer que certaines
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

  /* ---------- des mains d'enfant : tracés maladroits, tapotement, paume posée, second doigt ---------- */
  if (partie('mains')) {
    console.log('\nDes mains d’enfant : maladresses acceptées, tapotement, paume, second doigt');
    for (var cm of [{ age: '4', etape: 3 }, { age: '7', etape: 1 }]) {
      page = await ouvre(nav, { width: 1180, height: 820 }, { dpr: 2 });
      var tc = await page.context().newCDPSession(page);
      var touche = function (type, pts) { return tc.send('Input.dispatchTouchEvent', { type: type, touchPoints: pts.map(function (p) { return { x: p[0], y: p[1], id: p[2] || 0, radiusX: p[3] || 9, radiusY: p[3] || 9, force: 0.5 }; }) }); };
      await page.click('.age[data-age="' + cm.age + '"]'); await page.click('.etape[data-i="' + cm.etape + '"]');
      var g2 = 0; while (++g2 < 30) { e = await etat(page); if (e.a.t === 'trace' && e.a.c === '十') break; await joue(page, {}); }
      await pause(cm.age === '7' ? 2600 : 1500);
      var A = await attendu(page, 0), cote = await page.evaluate(function () { return window.__pinceau.T.cote; });
      var long = function (p, n) { var o = [], i, k; for (i = 0; i < p.length - 1; i++) for (k = 0; k < n; k++) o.push([p[i][0] + (p[i + 1][0] - p[i][0]) * k / n, p[i][1] + (p[i + 1][1] - p[i][1]) * k / n]); o.push(p[p.length - 1]); return o; };
      // 1. un tapotement : pas une faute, mais l'aide s'affiche
      await touche('touchStart', [A[0]]); await touche('touchEnd', []); await pause(500); e = await etat(page);
      var ind = await page.evaluate(function () { return window.__pinceau.T.indice; });
      dit(e.i === 0 && e.erreurs === 0 && ind && /Pose le pinceau/.test(e.bulle), cm.age + ' ans : un tapotement n’est ni accepté ni compté comme une faute, et l’aide montre le départ (« ' + e.bulle + ' »)');
      // 2. l'encre suit le doigt : juste après un mouvement, il y a de l'encre sous le doigt, et aucun trou entre deux points éloignés
      var B = long(A, 2);   // peu de points, donc de grands pas
      await touche('touchStart', [B[0]]);
      var trous = 0, sous = 0, vus2 = 0;
      for (i = 1; i < Math.min(B.length, 7); i++) {
        await touche('touchMove', [B[i]]);
        var enc = await page.evaluate(function (q) {
          var cv = document.getElementById('vif'), r = cv.getBoundingClientRect(), x = cv.getContext('2d'), k = cv.width / r.width;
          function noir(p) { var d = x.getImageData(Math.round((p[0] - r.left) * k), Math.round((p[1] - r.top) * k), 1, 1).data; return d[3] > 200; }
          var t = 0, n = 0, j; for (j = 0; j <= 10; j++) { n++; if (!noir([q.a[0] + (q.b[0] - q.a[0]) * j / 10, q.a[1] + (q.b[1] - q.a[1]) * j / 10])) t++; }
          return { sous: noir(q.b), trous: t };
        }, { a: B[i - 1], b: B[i] });
        vus2++; if (enc.sous) sous++; trous += enc.trous;
      }
      dit(sous === vus2 && trous === 0, cm.age + ' ans : l’encre est sous le doigt dès le mouvement (' + sous + '/' + vus2 + ') et sans trou entre deux points éloignés de ' + Math.round(Math.hypot(B[1][0] - B[0][0], B[1][1] - B[0][1])) + ' px (' + trous + ' manque)');
      if (cm.age === '7') await page.screenshot({ path: cap('encre-vive') });
      // 3. un second doigt se pose et bouge pendant le trait : le trait continue et il est accepté
      var autre = [A[0][0] + cote * 0.2, A[0][1] + cote * 0.35];
      await touche('touchStart', [B[6], [autre[0], autre[1], 1]]);
      for (i = 7; i < B.length; i++) await touche('touchMove', [B[i], [autre[0] + i * 3, autre[1] + i * 2, 1]]);
      await touche('touchEnd', [B[B.length - 1]]); await pause(60); e = await etat(page);   // CDP : les points cités sont ceux qui se lèvent
      dit(e.i === 1 && e.erreurs === 0, cm.age + ' ans : un second doigt posé en plein trait ne le casse pas (trait accepté, ' + e.erreurs + ' faute)');
      await touche('touchEnd', []); await pause(cm.age === '4' ? 1500 : 500); e = await etat(page);
      dit(e.i === 1 && e.erreurs === 0, cm.age + ' ans : quand ce second doigt se lève, rien ne bouge');
      // 4. la paume d'abord, qui roule un peu sur place, puis le doigt trace : c'est le contact qui glisse qui est le pinceau
      var V = long(await attendu(page, 1), 6), paume = [V[0][0] + cote * 0.3, V[V.length - 1][1] + cote * 0.02, 5, 30];
      await touche('touchStart', [paume]); await pause(80);
      await touche('touchStart', [paume, [V[0][0], V[0][1], 6]]);
      for (i = 1; i < V.length; i++) await touche('touchMove', [[paume[0] + (i % 3), paume[1], 5, 30], [V[i][0], V[i][1], 6]]);
      await touche('touchEnd', [[V[V.length - 1][0], V[V.length - 1][1], 6]]); await pause(80); e = await etat(page);
      dit(e.fini && e.erreurs === 0, cm.age + ' ans : la paume posée avant le doigt ne casse pas le tracé (caractère fini, ' + e.erreurs + ' faute)');
      await touche('touchEnd', []);
      // 5. recommencer ; une main posée sans bouger un instant plus tôt, puis le doigt trace : c'est le doigt qui compte
      await page.click('#efface'); await pause(200);
      A = long(await attendu(page, 0), 6);
      var pose = [A[0][0] + cote * 0.25, A[0][1] + cote * 0.3, 3, cm.age === '7' ? 60 : 9];   // à 7 ans : un très large contact, écarté d'emblée
      await touche('touchStart', [pose]); await pause(40);
      await touche('touchStart', [pose, [A[0][0], A[0][1], 4]]);
      for (i = 1; i < A.length; i++) await touche('touchMove', [pose, [A[i][0], A[i][1], 4]]);
      await touche('touchEnd', [[A[A.length - 1][0], A[A.length - 1][1], 4]]); await pause(80); e = await etat(page);
      dit(e.i === 1 && e.erreurs === 0, cm.age + ' ans : une main posée immobile, puis le doigt qui trace → le trait du doigt est accepté');
      await touche('touchEnd', []); await pause(cm.age === '4' ? 1500 : 300);
      // 6. le système annule le toucher en plein trait : pas de faute
      V = long(await attendu(page, 1), 6);
      await touche('touchStart', [V[0]]); for (i = 1; i < 8; i++) await touche('touchMove', [V[i]]);
      await touche('touchCancel', []); await pause(400); e = await etat(page);
      dit(e.i === 1 && e.erreurs === 0, cm.age + ' ans : un toucher annulé par le système n’est pas compté comme une faute');
      // 7. des tracés justes mais maladroits, au doigt : décalé, tremblé, plus petit, plus grand, penché
      var facons = {
        'décalé': function (p) { return p.map(function (q) { return [q[0] + cote * 0.05, q[1] - cote * 0.045]; }); },
        'tremblé': function (p) { return long(p, 10).map(function (q, n) { return [q[0] + Math.sin(n * 0.9) * cote * 0.012, q[1] + Math.cos(n * 1.3) * cote * 0.012]; }); },
        'plus petit': function (p) { var c = p[Math.floor(p.length / 2)]; return p.map(function (q) { return [c[0] + (q[0] - c[0]) * 0.72, c[1] + (q[1] - c[1]) * 0.72]; }); },
        'plus grand': function (p) { var a = p[0], b = p[p.length - 1], c = [(a[0] + b[0]) / 2, (a[1] + b[1]) / 2]; return p.map(function (q) { return [c[0] + (q[0] - c[0]) * 1.22, c[1] + (q[1] - c[1]) * 1.22]; }); },   // autour du milieu, pour rester sur l'écran
        'penché': function (p) { var c = p[Math.floor(p.length / 2)], r = 0.17; return p.map(function (q) { var x = q[0] - c[0], y = q[1] - c[1]; return [c[0] + x * Math.cos(r) - y * Math.sin(r), c[1] + x * Math.sin(r) + y * Math.cos(r)]; }); }
      };
      for (var nomF of Object.keys(facons)) {
        await page.click('#efface'); await pause(250);
        var okF = true;
        for (var tr = 0; tr < 2; tr++) { var av = (await etat(page)).i; await tracer(page, facons[nomF](await attendu(page)), true); await pause(cm.age === '4' ? 1400 : 250); e = await etat(page); if (!(e.i === av + 1 || e.fini)) okF = false; }
        dit(okF && e.fini && e.erreurs === 0, cm.age + ' ans : 十 tracé au doigt, ' + nomF + ' → accepté');
      }
      await tc.detach(); await page.close();
    }
  }

  /* ---------- les défauts habituels : sauvegarde abîmée, stockage interdit, rechargement, voix, paquet absent ---------- */
  if (partie('defauts')) {
    console.log('\nSauvegarde abîmée, stockage interdit, rechargement en cours de partie, voix, paquet absent');
    var ABIMEES = ['{', 'null', '[]', '"bonjour"', '{"ages":{"4":{},"7":{}}}', '{"age":4,"son":"non","ages":[]}',
      '{"age":"9","lire":"oui","ages":{"4":{"faites":"x","srs":{"山":null,"zz":{"b":99},"口":{"b":"a","d":null}},"carnet":{"山":{"t":"abc"},"口":{"t":[[1,2]]},"日":{"t":[[1,2,"x"]]},"月":null},"tour":"NaN","encours":{"id":"dix","n":1,"liste":[{"t":"inconnu"},{"t":"trace","c":"zz","m":"guide"}]}},"7":null}}',
      '{"age":"4","son":true,"lire":null,"ages":{"4":{"faites":{"gestes1":1},"srs":{"山":{"b":2,"d":1,"n":1},"一":{"b":1,"d":1,"n":1},"二":{"b":1,"d":1,"n":1}},"carnet":{"山":{"t":[[100,100,40,500,500,40]],"j":1}},"tour":3},"7":{"faites":{},"srs":{},"carnet":{},"tour":0}}}'];
    for (var na = 0; na < ABIMEES.length; na++) {
      var nbErr = erreursConsole.length;
      page = await ouvre(nav, { width: 1024, height: 768 }, { avant: function (v) { try { if (!sessionStorage.getItem('pose')) { localStorage.setItem('pinceau-panda-v1', v); sessionStorage.setItem('pose', '1'); } } catch (e) { } }, arg: ABIMEES[na] });
      await page.click('.age[data-age="4"]'); await pause(200);
      await page.click('#versCarnet'); await pause(200);
      var nf = await page.evaluate(function () { return document.querySelectorAll('.feuillet').length; });
      if (nf) { await page.click('.feuillet'); await pause(200); await page.click('#panneauFerme'); }
      await page.click('#maison'); await page.click('#reglage'); await pause(150); await page.click('#panneauFerme');
      if (await page.evaluate(function () { return !document.getElementById('versRevision').hidden; })) { await page.click('#versRevision'); var gr2 = 0; while ((await etat(page)).ecran === 'jeu' && ++gr2 < 20) await joue(page, {}); await page.click('#maison'); }
      vus = await joueEtape(page, 3, {}); e = await etat(page);
      var garde2 = await page.evaluate(function () { try { var o = JSON.parse(localStorage.getItem('pinceau-panda-v1')); return o.ages['4'].faites.dix === 1 && typeof o.ages['4'].tour === 'number' && !!o.ages['7']; } catch (er) { return false; } });
      dit(e.ecran === 'fin' && garde2 && erreursConsole.length === nbErr, 'sauvegarde abîmée n° ' + (na + 1) + ' (' + ABIMEES[na].slice(0, 34) + (ABIMEES[na].length > 34 ? '…' : '') + ') : carnet (' + nf + '), réglages, une étape jouée jusqu’au bout, sauvegarde saine ensuite');
      if (na === ABIMEES.length - 1) dit(nf === 1 && await page.evaluate(function () { return window.__pinceau.etat.ages['4'].faites.gestes1 === 1; }), 'une sauvegarde saine est gardée telle quelle (carnet et étapes)');
      await page.close();
    }
    // le stockage interdit (navigation privée stricte, réglage de l'appareil) : tout marche, rien n'est gardé
    page = await ouvre(nav, { width: 1024, height: 768 }, { avant: function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new DOMException('interdit', 'SecurityError'); } }); } });
    await page.click('.age[data-age="7"]'); vus = await joueEtape(page, 0, {}); e = await etat(page);
    dit(e.ecran === 'fin', 'localStorage interdit : une étape de 7 ans jouée jusqu’au bout');
    await page.click('#finCarnet'); await pause(200); dit(await page.evaluate(function () { return document.querySelectorAll('.feuillet').length === 3; }), 'localStorage interdit : le carnet de la séance marche quand même');
    await page.close();
    // rechargement au milieu d'une étape : on reprend à la même activité, avec la même liste
    page = await ouvre(nav, { width: 1024, height: 768 });
    await page.click('.age[data-age="7"]'); await page.click('.etape[data-i="4"]');
    for (i = 0; i < 4; i++) await joue(page, {});
    var avantR = await page.evaluate(function () { var J = window.__pinceau.J; return { n: J.n, l: JSON.stringify(J.liste) }; });
    await page.reload(); await page.waitForFunction('window.__pinceau');
    await page.click('.age[data-age="7"]'); await pause(200);
    await page.click('.etape[data-i="4"]'); await pause(200);
    var apresR = await page.evaluate(function () { var J = window.__pinceau.J; return { n: J.n, l: JSON.stringify(J.liste) }; });
    dit(avantR.n === 4 && apresR.n === 4 && apresR.l === avantR.l, 'rechargement en cours d’étape : on reprend à l’activité ' + (apresR.n + 1) + ' sur ' + JSON.parse(apresR.l).length + ', pas au début');
    var gq = 0; while ((await etat(page)).ecran === 'jeu' && ++gq < 80) await joue(page, {});
    dit((await etat(page)).ecran === 'fin' && await page.evaluate(function () { var S = window.__pinceau.etat.ages['7']; return S.faites.nature === 1 && !S.encours; }), 'l’étape reprise se termine, et la reprise est oubliée');
    await page.click('#maison'); await page.click('.etape[data-i="4"]'); await pause(200);
    dit(await page.evaluate(function () { return window.__pinceau.J.n === 0; }), 'une étape terminée repart bien du début');
    await page.close();
    // pas de synthèse vocale du tout
    page = await ouvre(nav, { width: 1024, height: 768 }, { avant: function () { try { delete Window.prototype.speechSynthesis; } catch (e) { } Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); } });
    await page.click('.age[data-age="4"]'); await page.click('.etape[data-i="3"]'); await pause(300);
    var sv = await page.evaluate(function () { var a = document.querySelector('#fiche .aide'); return { sans: document.body.classList.contains('sans-zh'), aide: !!a && getComputedStyle(a).display !== 'none' && a.textContent }; });
    dit(sv.sans && /à peu près/.test(sv.aide || ''), 'sans synthèse vocale : l’aide de prononciation est affichée (« ' + sv.aide + ' »)');
    await page.click('#ecoute'); await pause(100);
    dit(await page.evaluate(function () { return document.querySelector('#fiche .aide').classList.contains('vu'); }), 'sans voix, le bouton « écouter » fait ressortir l’aide écrite au lieu de rester muet');
    await page.screenshot({ path: cap('sans-voix') });
    await joue(page, {}); await page.click('#maison');
    await page.click('#reglage'); await pause(150);
    dit(await page.evaluate(function () { var t = document.getElementById('panneauCorps').textContent; return /pas de voix chinoise/.test(t) && /ne sait pas lire à voix haute/.test(t); }), 'réglages : l’absence de toute voix est dite clairement');
    await page.close();
    // des voix simulées : française seule ; française et mandarin ; cantonais seul (jamais pris pour du mandarin)
    var fausseVoix = function (langues) {
      var dits = window.__dits = [], vs = langues.map(function (l) { return { lang: l, name: 'Voix ' + l, default: false, localService: true, voiceURI: l }; });
      var faux = { getVoices: function () { return vs; }, speak: function (u) { dits.push({ lang: u.lang, texte: u.text, voix: u.voice && u.voice.lang }); if (window.__casse && /^zh/.test(u.lang) && u.onerror) setTimeout(function () { u.onerror({ error: 'synthesis-failed' }); }, 0); }, cancel: function () { }, addEventListener: function () { }, pause: function () { }, resume: function () { } };
      try { delete Window.prototype.speechSynthesis; } catch (e) { }
      Object.defineProperty(window, 'speechSynthesis', { value: faux, configurable: true });
      window.SpeechSynthesisUtterance = function (t) { this.text = t; };
    };
    for (var cv of [{ l: ['fr-FR', 'en-US'], zh: false }, { l: ['fr-FR', 'zh-CN'], zh: true }, { l: ['fr-FR', 'zh-HK', 'yue-HK'], zh: false }, { l: ['fr_FR', 'zh_TW'], zh: true }]) {
      page = await ouvre(nav, { width: 1024, height: 768 }, { avant: fausseVoix, arg: cv.l });
      await page.click('.age[data-age="7"]'); await page.click('.etape[data-i="4"]'); await pause(300);
      await page.click('#ecoute'); await pause(100);
      var rv = await page.evaluate(function () { return { sans: document.body.classList.contains('sans-zh'), zh: window.__dits.filter(function (d) { return /^zh/i.test(d.voix || ''); }).length, fr: window.__dits.filter(function (d) { return /à peu près/.test(d.texte); }).length }; });
      dit(rv.sans === !cv.zh && (cv.zh ? rv.zh > 0 && rv.fr === 0 : rv.zh === 0 && rv.fr > 0), 'voix ' + cv.l.join(', ') + ' : ' + (cv.zh ? 'le mandarin est dit avec la voix chinoise' : 'pas de mandarin → aide écrite affichée, et « écouter » dit l’aide en français, jamais avec une autre voix'));
      if (cv.zh && cv.l[1] === 'zh-CN') {   // la voix existe mais échoue (voix en ligne sans réseau) : on bascule sur l'aide écrite
        await page.evaluate(function () { window.__casse = true; }); await page.click('#ecoute'); await pause(200);
        dit(await page.evaluate(function () { return document.body.classList.contains('sans-zh'); }), 'une voix chinoise qui échoue fait basculer sur l’aide écrite');
      }
      await page.close();
    }
    // le son coupé : ni note ni voix
    page = await ouvre(nav, { width: 1024, height: 768 }, { avant: function () {
      window.__notes = 0; var A = window.AudioContext; if (A) { var c = A.prototype.createOscillator; A.prototype.createOscillator = function () { window.__notes++; return c.apply(this, arguments); }; }
      window.__paroles = 0; if (window.speechSynthesis) { var sp = speechSynthesis.speak.bind(speechSynthesis); speechSynthesis.speak = function (u) { window.__paroles++; return sp(u); }; }
    } });
    await page.click('#son'); await page.click('.age[data-age="4"]'); await page.click('.etape[data-i="3"]');
    await joue(page, {}); await joue(page, {});
    var muet = await page.evaluate(function () { return { n: window.__notes, p: window.__paroles, g: JSON.parse(localStorage.getItem('pinceau-panda-v1')).son }; });
    dit(muet.n === 0 && muet.p === 0 && muet.g === false, 'son coupé : aucune note (' + muet.n + ') ni parole (' + muet.p + ') pendant deux caractères, et le choix est gardé');
    await page.click('#son'); await joue(page, {});
    dit(await page.evaluate(function () { return window.__notes > 0; }), 'son remis : les notes reviennent');
    await page.close();
    // ../cartes/paquet.js introuvable (404) : le jeu marche, sans cadeau
    page = await ouvre(nav, { width: 1024, height: 768 }, { paquet404: true });
    await page.click('.age[data-age="4"]'); vus = await joueEtape(page, 2, {}); e = await etat(page);
    dit(e.ecran === 'fin' && await page.evaluate(function () { return document.getElementById('cadeau').hidden; }), 'paquet.js introuvable (404) : étape jouée jusqu’au bout, pas de cadeau annoncé');
    await page.close();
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
