#!/usr/bin/env node
// node outils/jouer.js [--vite] [--captures dossier] [--seul char] [--taille 390x844d,1366x768] [--age 4|7|9] [--lent] [--scenes]
// Joue vraiment au jeu dans Chromium (Playwright) : tous les chars, aux deux âges, du premier au dernier défi,
// au doigt et à la souris, aux quatre tailles d'écran (390x844, 844x390, 1024x768 tactiles, 1366x768 à la souris).
// Les frappes sont de vraies frappes, envoyées à l'heure du jeu : d'abord des erreurs voulues (trop tôt, trop tard,
// un coup de trop, une mauvaise carte), puis des frappes un peu en avance ou en retard qui doivent être acceptées.
// Puis les scènes « comme un enfant » : clavier, son coupé (repli visuel), rechargement, mémoire interdite ou abîmée,
// pas de paquet.js, moins de mouvement.
// À chaque défi : aucune erreur JavaScript, cibles tactiles >= 44 px, rien hors de l'écran, aucun texte coupé.
// Lance son propre serveur statique sur un port libre. Code de sortie 1 au moindre échec.
//   --vite      une seule taille (1024x768, souris)        --lent   sans ?presse : les vraies attentes entre deux défis
//   --police    un dossier où se trouvent baloo.css et ses .woff2, pour mesurer les textes avec la vraie police
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;
var R = require('../grands.js');

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(path.join(__dirname, '..', '..'));
var POLICE = option('police');
var CAPTURES = option('captures'), SEUL = option('seul'), LENT = !!option('lent'), GRAINE = +(option('graine') || 1);
var TAILLES = option('vite') ? [[1024, 768, false]] : [[390, 844, true], [844, 390, true], [1024, 768, true], [1366, 768, false]];
if (option('taille')) TAILLES = String(option('taille')).split(',').map(function (x) { var m = /^(\d+)x(\d+)(d?)$/.exec(x); return [+m[1], +m[2], !!m[3]]; });
var AGES = option('age') ? [+option('age')] : [4, 7, 9];
var MIN = 44, echecs = [], notes = { defis: 0, erreursVoulues: 0, frappes: 0 };
function echec(ou, quoi) { echecs.push(ou + ' : ' + quoi); console.log('  ÉCHEC ' + ou + ' : ' + quoi); }
function dort(ms) { return new Promise(function (r) { setTimeout(r, Math.max(0, ms)); }); }

var TYPES = { '.html': 'text/html; charset=utf-8', '.js': 'text/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.jpg': 'image/jpeg', '.png': 'image/png', '.svg': 'image/svg+xml' };
function serveur() {
  return new Promise(function (ok) {
    var s = http.createServer(function (q, r) {
      var u = decodeURIComponent(q.url.split('?')[0]); if (u.slice(-1) === '/') u += 'index.html';
      var f = path.join(RACINE, u);
      if (f.indexOf(RACINE) !== 0 || !fs.existsSync(f) || fs.statSync(f).isDirectory()) { r.writeHead(404); return r.end('rien'); }
      r.writeHead(200, { 'Content-Type': TYPES[path.extname(f)] || 'application/octet-stream', 'Cache-Control': 'no-store' }); fs.createReadStream(f).pipe(r);
    });
    s.listen(0, '127.0.0.1', function () { ok(s); });
  });
}

/* ───────── ce qu'on regarde à chaque défi ───────── */
function controle() {
  var vw = innerWidth, vh = innerHeight, pb = [];
  function vu(e) { var s = getComputedStyle(e); if (s.visibility === 'hidden' || s.display === 'none' || +s.opacity === 0) return false; var r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0; }
  function nom(e) { return e.tagName.toLowerCase() + (e.id ? '#' + e.id : '') + (e.className && e.className.baseVal === undefined && e.className ? '.' + String(e.className).trim().split(/\s+/).join('.') : ''); }
  if (document.documentElement.scrollWidth > vw + 1 || document.documentElement.scrollHeight > vh + 1) pb.push('la page déborde (' + document.documentElement.scrollWidth + 'x' + document.documentElement.scrollHeight + ')');
  Array.prototype.forEach.call(document.querySelectorAll('nav *, main *'), function (e) {
    if (e.closest('[hidden]') || !vu(e) || e.closest('svg') && e.tagName.toLowerCase() !== 'svg') return;
    var r = e.getBoundingClientRect(), st = getComputedStyle(e);
    if (r.left < -1.5 || r.top < -1.5 || r.right > vw + 1.5 || r.bottom > vh + 1.5) pb.push('hors écran : ' + nom(e) + ' [' + [r.left, r.top, r.right, r.bottom].map(Math.round) + ']');
    if (/^(button|a)$/i.test(e.tagName) && (r.width < 43.5 || r.height < 43.5)) pb.push('cible trop petite : ' + nom(e) + ' ' + Math.round(r.width) + 'x' + Math.round(r.height));
    var texte = Array.prototype.some.call(e.childNodes, function (n) { return n.nodeType === 3 && n.nodeValue.trim(); });
    if (texte && st.display !== 'inline' && (e.scrollWidth > e.clientWidth + 1.5 || e.scrollHeight > e.clientHeight + (st.overflowY === 'visible' ? parseFloat(st.fontSize) * 0.5 : 2.5)) && e.id !== 'titre') pb.push('texte coupé : ' + nom(e) + ' « ' + e.textContent.trim().slice(0, 40) + ' »');
    if (texte && e.parentElement) {                      // un texte qui sort de sa boîte
      var p = e.parentElement.getBoundingClientRect();
      if (e.parentElement.closest('main') && (r.left < p.left - 3 || r.right > p.right + 3) && st.position !== 'absolute' && st.position !== 'fixed') pb.push('texte qui dépasse : ' + nom(e) + ' « ' + e.textContent.trim().slice(0, 40) + ' »');
    }
  });
  // les grandes zones du défi ne se marchent pas dessus
  var zones = ['#barre a', '#maison', '#redire', '#son', '#consigne', '#scene', '#bas'].map(function (s) { return document.querySelector(s); }).filter(function (e) { return e && !e.closest('[hidden]') && vu(e); });
  zones.forEach(function (a, i) { zones.slice(i + 1).forEach(function (b) { var x = a.getBoundingClientRect(), y = b.getBoundingClientRect(); if (Math.min(x.right, y.right) - Math.max(x.left, y.left) > 2 && Math.min(x.bottom, y.bottom) - Math.max(x.top, y.top) > 2) pb.push('chevauchement : ' + nom(a) + ' / ' + nom(b)); }); });
  // dans la scène, les blocs voisins non plus
  var sc = document.querySelector('#scene');
  if (sc && !sc.closest('[hidden]')) {
    var blocs = Array.prototype.filter.call(sc.children, vu);
    blocs.forEach(function (a, i) { blocs.slice(i + 1).forEach(function (b) { var x = a.getBoundingClientRect(), y = b.getBoundingClientRect(); if (Math.min(x.right, y.right) - Math.max(x.left, y.left) > 3 && Math.min(x.bottom, y.bottom) - Math.max(x.top, y.top) > 3) pb.push('chevauchement dans la scène : ' + nom(a) + ' / ' + nom(b)); }); });
    var s = sc.getBoundingClientRect();
    Array.prototype.forEach.call(sc.querySelectorAll('button, .portee, .vedette, .danseur, .metro, .perro, .rideau, .grille, .fanfare, .route'), function (e) { if (!vu(e)) return; var r = e.getBoundingClientRect(); if (r.top < s.top - 14 || r.bottom > s.bottom + 14 || r.left < s.left - 14 || r.right > s.right + 14) pb.push('sort de la scène : ' + nom(e)); if (r.width < 20 || r.height < 20) pb.push('écrasé : ' + nom(e) + ' ' + Math.round(r.width) + 'x' + Math.round(r.height)); });
  }
  return pb;
}

/* ───────── le joueur ───────── */
function Joueur(page, doigt, ou) {
  var J = { page: page, n: 0 };
  J.etat = function () { return page.evaluate(function () { return window.Carnaval.etat(); }); };
  J.touche = async function (sel) {                       // un vrai geste, au milieu de l'élément
    var b = await page.locator(sel).first().boundingBox();
    if (!b) throw new Error('introuvable : ' + sel);
    if (doigt) await page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); else await page.mouse.click(b.x + b.width / 2, b.y + b.height / 2);
  };
  J.centre = async function (sel) { var b = await page.locator(sel).first().boundingBox(); return { x: b.x + b.width / 2, y: b.y + b.height / 2 }; };
  // frappe à un instant donné de l'horloge de la page (performance.now)
  J.frappeA = async function (c, quand, clavier) {
    var maintenant = await page.evaluate(function () { return performance.now(); });
    await dort(quand - maintenant - 9);
    if (clavier) await page.keyboard.press(clavier); else if (doigt) await page.touchscreen.tap(c.x, c.y); else { await page.mouse.move(c.x, c.y); await page.mouse.down(); await page.mouse.up(); }
    notes.frappes++;
  };
  J.attendre = async function (f, arg, ms, quoi) {
    try { await page.waitForFunction(f, arg, { timeout: ms || 20000, polling: 50 }); return true; } catch (e) { echec(ou + ' ' + (J.ici || ''), 'attente dépassée : ' + (quoi || '')); return false; }
  };
  J.controle = async function (nom) {
    await page.evaluate(function () {                    // on laisse finir les petits sauts avant de mesurer
      var a = document.getAnimations().filter(function (x) { var t = x.effect && x.effect.getComputedTiming(); return t && t.iterations !== Infinity && t.duration < 1000 && !(x.effect.target && x.effect.target.closest && x.effect.target.closest('.eclat, .piste, .maitre, .pad')); });
      return Promise.race([Promise.all(a.map(function (x) { return x.finished.catch(function () {}); })), new Promise(function (r) { setTimeout(r, 900); })]);
    });
    var pb = await page.evaluate(controle);
    pb.forEach(function (p) { echec(ou + ' ' + nom, p); });
    if (CAPTURES) { J.n++; await page.screenshot({ path: path.join(CAPTURES, ou.replace(/[^a-z0-9]+/gi, '-') + '-' + nom.replace(/[^a-z0-9]+/gi, '-') + '.png') }); }
  };

  J.defi = async function (fauter) {
    var e = await J.etat(), k = e.k, nom = e.act + '-' + (k + 1);
    J.ici = nom; notes.defis++;
    await dort(120);
    await J.controle(nom);
    if (e.t === 'pulsation') await J.pulsation(fauter, nom);
    else if (e.t === 'echo') await J.echo(fauter, nom);
    else if (e.t === 'choix') await J.choix(fauter, nom);
    else if (e.t === 'frappe') await J.frappe(fauter, nom);
    else if (e.t === 'ecrire') await J.ecrire(fauter, nom);
    else if (e.t === 'grille') await J.grille(fauter, nom);
    await J.attendre(function (k0) { var x = window.Carnaval.etat(); return x.ecran === 'fete' || x.k !== k0 && !x.bloque; }, k, 25000, 'le défi ' + nom + ' ne se termine pas');
  };

  J.pulsation = async function (fauter, nom) {
    await J.attendre(function () { return window.Carnaval.etat().temps0 != null; }, null, 30000, 'la musique ne démarre pas');
    var e = await J.etat(), c = await J.centre('#pad'), k, x, i, clavier = !doigt && e.k % 2 === 1 ? 'Space' : null;
    function prochain(e, marge) { return Math.ceil((e.maintenant + (marge || 150) - e.temps0) / e.per); }
    if (fauter) {                                          // deux frappes à contretemps : refusées, l'une trop tard, l'autre trop tôt
      k = prochain(e, 250);
      await J.frappeA(c, e.temps0 + (k + 0.44) * e.per); x = await J.etat();
      if (!x.dernier || x.dernier.ok || x.dernier.ecart < 0) echec(ou + ' ' + nom, 'une frappe très en retard devrait être « trop tard » : ' + JSON.stringify(x.dernier)); else notes.erreursVoulues++;
      await J.frappeA(c, e.temps0 + (k + 2 - 0.44) * e.per); x = await J.etat();
      if (!x.dernier || x.dernier.ok || x.dernier.ecart > 0) echec(ou + ' ' + nom, 'une frappe très en avance devrait être « trop tôt » : ' + JSON.stringify(x.dernier)); else notes.erreursVoulues++;
      if (x.compte !== 0 && e.but === 8) echec(ou + ' ' + nom, 'les frappes ratées ne doivent rien rapporter');
      await J.controle(nom + '-faute');
    }
    for (i = 0; i < 40; i++) {                             // puis de bonnes frappes, tour à tour un peu en avance et un peu en retard
      e = await J.etat(); if (e.bloque || e.ecran !== 'jeu' || e.temps0 == null) break;
      k = prochain(e);
      await J.frappeA(c, e.temps0 + (k + [0.1, -0.1, 0, 0.14, -0.14][i % 5]) * e.per, clavier);
      if (i === 2 && fauter) { await page.evaluate(function () { return new Promise(function (r) { setTimeout(r, 30); }); }); x = await J.etat(); if (x.dernier && !x.dernier.ok && !x.bloque) echec(ou + ' ' + nom, 'une frappe à 0,1 temps près devrait compter : ' + JSON.stringify(x.dernier)); }
    }
    if (i >= 40) echec(ou + ' ' + nom, 'quarante bonnes frappes n’ont pas suffi');
  };

  J.echo = async function (fauter, nom) {
    var e, c = await J.centre('#pad'), i, t0;
    async function repete(coups, per) {
      await J.attendre(function () { return window.Carnaval.etat().phase === 'frappe'; }, null, 30000, 'le perroquet ne rend pas la main');
      t0 = (await page.evaluate(function () { return performance.now(); })) + 250;
      for (i = 0; i < coups.length; i++) await J.frappeA(c, t0 + coups[i] * per);
    }
    e = await J.etat();
    if (fauter) {
      await page.evaluate(function () { return 0; });
      if ((await J.etat()).phase === 'ecoute') { if (doigt) await page.touchscreen.tap(c.x, c.y); else await page.mouse.click(c.x, c.y); }      // taper pendant que le perroquet joue : rien ne casse
      await repete(e.coups.slice(0, -1), e.per);           // un coup de moins : refusé
      await J.attendre(function () { return window.Carnaval.etat().rates >= 1; }, null, 8000, 'un coup en moins devrait être refusé');
      notes.erreursVoulues++;
      await J.controle(nom + '-faute');
      if (e.coups.length >= 3 && e.coups[1] - e.coups[0] !== e.coups[2] - e.coups[1]) notes.forme = true;
    }
    e = await J.etat();
    await repete(e.coups.map(function (x) { return x * 1.12 + (x ? 0.04 : 0); }), e.per);      // un peu plus lentement que le modèle : accepté
  };

  J.choix = async function (fauter, nom) {
    var e = await J.etat();
    await J.attendre(function () { return !document.querySelector('.rep:not(.faux)').disabled; }, null, 30000, 'les réponses restent fermées');
    if (fauter) {
      var faux = await page.evaluate(function (rep) { var b = Array.prototype.filter.call(document.querySelectorAll('.rep'), function (x) { return x.getAttribute('data-id') !== rep; })[0]; return b.getAttribute('data-id'); }, e.rep);
      await J.touche('.rep[data-id="' + faux + '"]');
      var x = await J.etat();
      if (x.rates !== 1 || x.bloque) echec(ou + ' ' + nom, 'une mauvaise réponse devrait être refusée'); else notes.erreursVoulues++;
      if (!(await page.locator('.rep[data-id="' + faux + '"]').isDisabled())) echec(ou + ' ' + nom, 'la mauvaise réponse devrait se griser');
      await J.controle(nom + '-faute');
      await J.attendre(function () { var b = document.querySelector('.rep:not(.faux)'); return !b.disabled && !window.Carnaval.etat().joue; }, null, 30000, 'la réécoute ne finit pas');
    }
    await J.touche('.rep[data-id="' + e.rep + '"]');
  };

  J.frappe = async function (fauter, nom) {
    var e, cg = (await page.locator('#padg').count()) ? await J.centre('#padg') : null, cd = await J.centre('#padd'), essais = 0;
    async function mesure(decale, clavier) {                // decale(coup, i) → décalage en temps
      await J.attendre(function () { var x = window.Carnaval.etat(); return x.temps0 != null && x.phase === 'compte' && x.maintenant < x.temps0 - x.per * 1.2; }, null, 40000, 'le décompte ne démarre pas');
      e = await J.etat();
      for (var i = 0; i < e.att.length; i++) { var a = e.att[i]; await J.frappeA(a.main === 'g' ? cg : cd, e.temps0 + (a.t + decale(a, i)) * e.per, clavier ? (cg ? (a.main === 'g' ? 'f' : 'j') : 'Space') : null); }
      await J.attendre(function () { var x = window.Carnaval.etat(); return x.bloque || x.phase === 'juge' || x.ecran !== 'jeu'; }, null, 15000, 'la mesure n’est pas jugée');
      return J.etat();
    }
    if (fauter) {
      e = await mesure(function (a, i) { return i === 1 ? 0.48 : 0; });        // le deuxième coup presque un demi-temps en retard
      if (e.bloque || e.rates !== 1) echec(ou + ' ' + nom, 'un coup très en retard devrait être refusé : ' + JSON.stringify(e.dernier)); else notes.erreursVoulues++;
      await J.controle(nom + '-faute');
      if (cg) {                                             // les mains inversées
        var x = cg; cg = cd; cd = x; e = await mesure(function () { return 0; });
        if (e.bloque || e.rates !== 2) echec(ou + ' ' + nom, 'les mains inversées devraient être refusées'); else notes.erreursVoulues++;
        x = cg; cg = cd; cd = x;
      } else {                                              // un coup de trop
        await J.attendre(function () { var x = window.Carnaval.etat(); return x.temps0 != null && x.phase === 'compte' && x.maintenant < x.temps0 - x.per * 1.2; }, null, 40000, 'le décompte ne reprend pas');
        e = await J.etat();
        var temps = e.att.map(function (a) { return a.t; }).concat([e.att[e.att.length - 1].t + 0.5]);
        for (var i = 0; i < temps.length; i++) await J.frappeA(cd, e.temps0 + temps[i] * e.per);
        await J.attendre(function () { var x = window.Carnaval.etat(); return x.phase === 'juge'; }, null, 15000, 'la mesure n’est pas jugée');
        e = await J.etat();
        if (e.bloque || e.rates !== 2) echec(ou + ' ' + nom, 'un coup de trop devrait être refusé : ' + JSON.stringify(e.dernier)); else notes.erreursVoulues++;
      }
      await J.attendre(function () { return window.Carnaval.etat().phase === 'demo'; }, null, 15000, 'après deux échecs, le perroquet devrait montrer');
    }
    var dec = [function () { return 0.13; }, function () { return -0.13; }, function (a, i) { return i % 2 ? 0.08 : -0.06; }][(await J.etat()).k % 3];     // tout en retard, tout en avance, ou un peu des deux
    for (essais = 0; essais < 3; essais++) { e = await mesure(dec, !doigt && (await J.etat()).k % 2 === 1); if (e.bloque || e.ecran !== 'jeu') break; }
    if (essais > 0) echec(ou + ' ' + nom, 'une mesure jouée à 0,13 temps près a été refusée ' + essais + ' fois : ' + JSON.stringify(e.dernier));
  };

  J.ecrire = async function (fauter, nom) {
    var e = await J.etat(), sol, i;
    async function pose(f) { await J.touche('.rep[data-f="' + f + '"]'); await dort(60); }
    if (e.genre === 'dictee') {
      sol = e.mesure;
      if (fauter) {
        var faux = sol.slice(); faux[faux.length - 1] = faux[faux.length - 1] === 'b' ? 'n' : faux[faux.length - 1] === 'n' ? 's' : 'n';
        if (faux[faux.length - 1] === 'n' && sol[sol.length - 1] === 'b') faux.push('s');
        for (i = 0; i < faux.length; i++) await pose(faux[i]);
        await J.attendre(function () { return window.Carnaval.etat().rates >= 1; }, null, 8000, 'une dictée fausse devrait être refusée');
        notes.erreursVoulues++;
        await J.controle(nom + '-faute');
        await J.attendre(function (n) { var x = window.Carnaval.etat(); return x.mis.length < n && !x.verifie && !document.querySelector('#trou .ko'); }, faux.length, 8000, 'les cartes fausses ne partent pas');
        e = await J.etat();
        e = await J.etat();
        if (sol.length - e.mis.length >= 2) {                   // trop long : refusé, rien ne déborde ; puis la gomme
          await pose('n'); for (i = 0; i < 3; i++) await pose('b');
          e = await J.etat(); if (R.duree(e.mis) > 4 || e.verifie) echec(ou + ' ' + nom, 'trop de cartes dans la mesure : ' + e.mis);
        }
        for (i = e.mis.length; i > 0; i--) await J.touche('#gomme');
        e = await J.etat(); if (e.mis.length) echec(ou + ' ' + nom, 'la gomme devrait tout enlever');
      }
      for (i = 0; i < sol.length; i++) await pose(sol[i]);
      return;
    }
    var toutes = R.solutions(e.trou, e.cartes, e.ids);
    if (!toutes.length) return echec(ou + ' ' + nom, 'aucune solution');
    if (fauter) {
      if (e.trou < 2) { await pose(e.ids && e.ids.indexOf('w') >= 0 ? 'w' : 'b'); var x = await J.etat(); if (x.mis.length) echec(ou + ' ' + nom, 'une blanche ne tient pas dans un trou d’un temps'); else notes.erreursVoulues++; }
      else if (e.trou >= 3) { await pose('n'); await J.touche('#gomme'); x = await J.etat(); if (x.mis.length) echec(ou + ' ' + nom, 'la gomme devrait enlever la carte'); }
      if (e.cartes) {
        var autre = R.solutions(e.trou, 0, e.ids).filter(function (s) { return s.length !== e.cartes; })[0];
        if (autre) {
          for (i = 0; i < autre.length; i++) await pose(autre[i]);
          await J.attendre(function () { return window.Carnaval.etat().rates >= 1; }, null, 8000, 'le mauvais nombre de cartes devrait être refusé');
          notes.erreursVoulues++;
          await J.controle(nom + '-faute');
          await J.attendre(function () { var x = window.Carnaval.etat(); return x.mis.length === 0 && !x.verifie; }, null, 8000, 'le trou ne se vide pas');
          await dort(150);
        }
      }
    }
    sol = toutes[(e.k + GRAINE) % toutes.length];
    for (i = 0; i < sol.length; i++) await pose(sol[i]);
  };

  J.grille = async function (fauter, nom) {
    var e = await J.etat(), r, i;
    async function regle(rang, cases) {
      e = await J.etat();
      for (i = 0; i < 8; i++) if (!!e.grille[rang][i] !== (cases.indexOf(i) >= 0)) await J.touche('.case[data-r="' + rang + '"][data-i="' + i + '"]');
    }
    async function fanfare() {
      await J.touche('#fanfarer');
      await J.attendre(function () { var x = window.Carnaval.etat(); return x.bloque || !x.joue; }, null, 15000, 'la fanfare ne finit pas');
    }
    if (fauter) {
      if (e.regle === 'libre') await J.touche('.case[data-r="tambour"][data-i="0"]');
      else await regle(e.rang, e.cases.slice(1).concat(e.cases[0] === 0 ? [1] : [0]));
      await J.controle(nom + '-avant');
      await fanfare();
      e = await J.etat();
      if (e.bloque || e.rates < 1) echec(ou + ' ' + nom, 'une grille fausse devrait être refusée'); else notes.erreursVoulues++;
      await J.controle(nom + '-faute');
      await J.touche('#vider');
    }
    if (e.regle === 'libre') { for (r in e.solution) await regle(r, e.solution[r]); } else await regle(e.rang, e.cases);
    if (CAPTURES) await J.controle(nom + '-pret');
    await fanfare();
  };
  return J;
}

async function ouvrir(nav, base, t, plus, init) {
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, hasTouch: t[2], isMobile: t[2] && t[0] < 900, deviceScaleFactor: 1, reducedMotion: plus && plus.calme ? 'reduce' : 'no-preference' });
  if (init) await ctx.addInitScript(init);
  if (plus && plus.sansPaquet) await ctx.route('**/cartes/paquet.js', function (r) { r.abort(); });
  await ctx.route(/fonts\.(googleapis|gstatic)\.com/, function (r) {      // --police dossier : la vraie police, servie depuis un dossier (baloo.css + ses .woff2)
    if (!POLICE) return r.abort();
    var u = r.request().url(), f = path.join(POLICE, /googleapis/.test(u) ? 'baloo.css' : path.basename(u.split('?')[0]));
    if (!fs.existsSync(f)) return r.abort();
    r.fulfill({ status: 200, contentType: /\.css$/.test(f) ? 'text/css' : 'font/woff2', headers: { 'Access-Control-Allow-Origin': '*' }, body: fs.readFileSync(f) });
  });
  var page = await ctx.newPage(), ou = t[0] + 'x' + t[1] + (t[2] ? ' doigt' : ' souris') + (plus && plus.nom ? ' ' + plus.nom : '');
  page.on('pageerror', function (e) { echec(ou, 'erreur JavaScript : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error' && !/ERR_FAILED|ERR_BLOCKED|Failed to load resource/.test(m.text())) echec(ou, 'console : ' + m.text()); });
  await page.goto(base + '/jeu-rythmes/index.html?essai&graine=' + GRAINE + (LENT || plus && plus.lent ? '' : '&presse') + (plus && plus.tout ? '&tout' : ''));
  await page.waitForFunction(function () { return window.Carnaval; });
  if (POLICE) { await page.waitForFunction(function () { return document.fonts.check('700 16px "Baloo 2"'); }, null, { timeout: 8000 }).catch(function () { echec(ou, 'la police Baloo 2 ne se charge pas'); }); }
  return { ctx: ctx, page: page, ou: ou };
}

function grand() { try { if (!localStorage.getItem('joueurs-v1')) localStorage.setItem('joueurs-v1', JSON.stringify({ actif: 'essai1', liste: [{ id: 'essai1', nom: 'Essai', perso: 'chat', couleur: '#e2543b', age: '12' }] })); } catch (e) { /* rien */ } }
async function partie(nav, base, t) {
  for (var a = 0; a < AGES.length; a++) {
    var age = AGES[a], o = await ouvrir(nav, base, t, { nom: age + ' ans', tout: !!SEUL }, age === 9 ? grand : null), J = Joueur(o.page, t[2], o.ou), liste = R.ACT[age], i, e;
    await J.controle('accueil');
    await J.touche(age === 9 ? '#age7' : '#age' + age);
    if (age === 9 && await o.page.evaluate(function () { return document.body.dataset.serie; }) !== '9') echec(o.ou, 'à 12 ans, la porte devrait ouvrir la série la plus difficile');
    await J.controle('defile');
    for (i = 0; i < liste.length; i++) {
      if (SEUL && liste[i].id !== SEUL) continue;
      var debut = Date.now();
      if (i === 0 || SEUL) await J.touche('.char[data-i="' + i + '"]');
      e = await J.etat();
      if (e.act !== liste[i].id) { echec(o.ou, 'on attendait le char ' + liste[i].id + ', on est dans ' + e.act); break; }
      while (e.ecran === 'jeu') { await J.defi(e.k === 0 || e.k === 2 && e.t !== 'frappe'); e = await J.etat(); }
      if (e.ecran !== 'fete') { echec(o.ou, liste[i].id + ' : pas de fête à la fin'); break; }
      await dort(500);
      await J.controle(liste[i].id + '-fete');
      var paquet = await o.page.locator('#fete .cadeau').count(), lien = await o.page.locator('#fete .cadeau a').count();
      if (!SEUL && ((i + 1) % 3 === 0) !== !!paquet) echec(o.ou, liste[i].id + ' : le paquet de cartes arrive tous les trois chars (ici ' + (i + 1) + ')');
      if (paquet && !lien) echec(o.ou, 'le paquet devrait avoir son lien vers l’album');
      console.log('  ' + o.ou + ' · ' + liste[i].id + ' : ' + ((Date.now() - debut) / 1000).toFixed(1) + ' s');
      if (SEUL) await J.touche('#versDefile'); else if (i < liste.length - 1) await J.touche('#suivant');
    }
    if (!SEUL) {
      if (await o.page.locator('#suivant').count()) echec(o.ou, 'après le dernier char, plus de « char suivant »');
      await J.touche('#versDefile');
      await J.controle('defile-fini');
      var faits = await o.page.locator('.char.fait').count();
      if (faits !== liste.length) echec(o.ou, 'tous les chars devraient avoir leur étoile (' + faits + '/' + liste.length + ')');
      var album = await o.page.evaluate(function (a) { return JSON.parse(localStorage.getItem('cartes-album-' + a) || '{}').paquets || 0; }, age === 9 ? 'essai1' : age);
      if (album !== Math.floor(liste.length / 3)) echec(o.ou, 'paquets dans l’album : ' + album + ' au lieu de ' + Math.floor(liste.length / 3));
      await o.page.reload(); await o.page.waitForFunction(function () { return window.Carnaval; });
      if (age !== 9) {
      var compte = await o.page.locator('#age' + age + ' .ou').textContent();
      if (compte.replace(/\s/g, '') !== liste.length + '/' + liste.length) echec(o.ou, 'après rechargement, le compte devrait être complet : ' + compte); }
    }
    await o.ctx.close();
  }
}

/* ───────── les scènes « comme un enfant » ───────── */
async function scenes(nav, base) {
  var o, J, e, x;
  // 1. le son coupé : rideau ouvert, rubans visibles, et tout reste jouable ; le réglage est retenu
  o = await ouvrir(nav, base, [844, 390, true], { nom: 'son coupé', tout: true }); J = Joueur(o.page, true, o.ou);
  await J.touche('#son'); await J.touche('#age4');
  await J.touche('.char[data-i="4"]');
  await J.attendre(function () { return document.querySelector('#rideau.ouvert'); }, null, 8000, 'son coupé : le rideau devrait s’ouvrir');
  if (await o.page.locator('#muet').isHidden()) echec(o.ou, 'son coupé : le bandeau devrait le dire');
  await J.controle('qui-muet');
  e = await J.etat(); if (!e.visuel) echec(o.ou, 'son coupé : le jeu devrait passer en repli visuel');
  await J.defi(false);
  await o.page.keyboard.press('Escape'); await J.touche('.char[data-i="5"]');
  await J.attendre(function () { return document.querySelector('#ruban.montre i'); }, null, 8000, 'son coupé : le ruban devrait montrer la durée du son');
  await J.controle('longcourt-muet');
  await o.page.keyboard.press('Escape'); await J.touche('.char[data-i="0"]');
  await J.defi(false);                                     // la pulsation se joue aux lumières
  await o.page.keyboard.press('Escape'); await J.touche('.char[data-i="3"]'); await J.defi(false);
  await o.page.reload(); await o.page.waitForFunction(function () { return window.Carnaval; });
  if ((await o.page.locator('#son').getAttribute('aria-pressed')) !== 'true') echec(o.ou, 'le son coupé devrait être retenu');
  await J.touche('#age7'); await J.touche('.char[data-i="3"]');
  await J.attendre(function () { return document.querySelector('#ruban.montre i'); }, null, 12000, 'son coupé : la dictée devrait se voir');
  await J.controle('dictee-muet');
  await J.defi(false);
  await J.touche('#son');                                  // on remet le son en plein défi : il repart
  e = await J.etat(); if (e.visuel || e.ecran !== 'jeu') echec(o.ou, 'le son devrait revenir : ' + JSON.stringify(e));
  await o.ctx.close();

  // 2. tout au clavier : Tab, Entrée, Espace, F et J, Échap
  o = await ouvrir(nav, base, [1366, 768, false], { nom: 'clavier', tout: true }); J = Joueur(o.page, false, o.ou);
  await o.page.keyboard.press('Tab'); await o.page.keyboard.press('Tab');
  x = await o.page.evaluate(function () { return document.activeElement.id; });
  for (var i = 0; i < 6 && x !== 'age7'; i++) { await o.page.keyboard.press('Tab'); x = await o.page.evaluate(function () { return document.activeElement.id; }); }
  if (x !== 'age7') echec(o.ou, 'Tab devrait atteindre la porte des 7 ans (on est sur ' + x + ')');
  await o.page.keyboard.press('Enter');
  if ((await J.etat()).ecran !== 'defile') echec(o.ou, 'Entrée devrait ouvrir le défilé');
  await o.page.locator('.char[data-i="6"]').focus(); await o.page.keyboard.press('Enter');
  e = await J.etat(); if (e.act !== 'deuxmains') echec(o.ou, 'Entrée devrait lancer le char choisi');
  await J.attendre(function () { var x = window.Carnaval.etat(); return x.temps0 != null && x.phase === 'compte'; }, null, 30000, 'clavier : décompte');
  e = await J.etat();
  for (i = 0; i < e.att.length; i++) await J.frappeA(null, e.temps0 + e.att[i].t * e.per, e.att[i].main === 'g' ? 'f' : 'j');
  await J.attendre(function () { return window.Carnaval.etat().k === 1; }, null, 15000, 'clavier : F et J devraient jouer la mesure');
  await o.page.keyboard.press('Escape');
  if ((await J.etat()).ecran !== 'defile') echec(o.ou, 'Échap devrait revenir au défilé');
  await o.page.locator('.char[data-i="1"]').focus(); await o.page.keyboard.press('Enter');
  e = await J.etat();
  await o.page.locator('.rep[data-id="' + e.rep + '"]').focus(); await o.page.keyboard.press('Space');
  await J.attendre(function () { return window.Carnaval.etat().k === 1; }, null, 8000, 'clavier : Espace devrait choisir la réponse');
  await o.page.keyboard.press('Escape'); await o.page.keyboard.press('Escape');
  if ((await J.etat()).ecran !== 'accueil') echec(o.ou, 'Échap deux fois devrait revenir à l’accueil');
  await o.ctx.close();

  // 3. un enfant pressé : il tape partout pendant les consignes, quitte en plein défi, revient
  o = await ouvrir(nav, base, [390, 844, true], { nom: 'pressé', tout: true, lent: true }); J = Joueur(o.page, true, o.ou);
  await J.touche('#age4'); await J.touche('.char[data-i="3"]');
  var c = await J.centre('#pad');
  for (i = 0; i < 12; i++) { await o.page.touchscreen.tap(c.x, c.y); await dort(40); }
  await J.touche('#tete'); await J.touche('#redire'); await J.touche('#reecoute'); await J.touche('#reecoute');
  await J.controle('echo-presse');
  await J.touche('#maison'); await J.touche('.char[data-i="6"]');
  c = await J.centre('#pad'); for (i = 0; i < 25; i++) { await o.page.touchscreen.tap(c.x, c.y); await dort(55); }
  await J.touche('#maison'); await J.touche('#maison');
  if ((await J.etat()).ecran !== 'accueil') echec(o.ou, 'la maison devrait ramener à l’accueil');
  await J.touche('#age7'); await J.touche('.char[data-i="7"]');
  for (i = 0; i < 8; i++) await J.touche('.case[data-r="maracas"][data-i="' + i + '"]');
  await J.touche('#fanfarer'); await J.touche('#fanfarer'); await J.touche('#vider'); await J.touche('#maison');
  await o.page.evaluate(function () { document.dispatchEvent(new Event('visibilitychange')); });
  await dort(300);
  await o.ctx.close();

  // 4. mémoire interdite, puis mémoire abîmée, puis pas de paquet.js : le jeu marche quand même
  o = await ouvrir(nav, base, [1024, 768, true], { nom: 'sans mémoire' }, function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); });
  J = Joueur(o.page, true, o.ou); await J.touche('#age4'); await J.touche('.char[data-i="0"]'); e = await J.etat(); if (e.ecran !== 'jeu') echec(o.ou, 'sans mémoire, le jeu devrait démarrer'); await o.ctx.close();
  o = await ouvrir(nav, base, [1024, 768, true], { nom: 'mémoire abîmée' }, function () { try { localStorage.setItem('rythmes-v1', '{"fait":{"4":["pulse","pulse","rien",3],"7":"non"},"paquets":[1],"muet":0,"boucle":{"tambour":[1]}}'); } catch (e) { /* rien */ } });
  J = Joueur(o.page, true, o.ou);
  x = await o.page.locator('#age4 .ou').textContent(); if (x.replace(/\s/g, '') !== '1/7') echec(o.ou, 'mémoire abîmée : on garde seulement les vrais chars (' + x + ')');
  await J.touche('#age7'); await J.controle('defile-abime'); await o.ctx.close();
  o = await ouvrir(nav, base, [1024, 768, true], { nom: 'sans paquet', sansPaquet: true }, function () { try { localStorage.setItem('rythmes-v1', '{"fait":{"4":["pulse","fortdoux"],"7":[]}}'); } catch (e) { /* rien */ } });
  J = Joueur(o.page, true, o.ou); await J.touche('#age4'); await J.touche('.char[data-i="2"]');
  e = await J.etat(); while (e.ecran === 'jeu') { await J.defi(false); e = await J.etat(); }
  await dort(300);
  if (!(await o.page.locator('#fete .cadeau').count()) || (await o.page.locator('#fete .cadeau a').count())) echec(o.ou, 'sans paquet.js : un bravo, mais pas de lien vers l’album');
  await J.controle('fete-sans-paquet'); await o.ctx.close();

  // 5. moins de mouvement : tout se joue encore, les lumières clignotent
  o = await ouvrir(nav, base, [1024, 768, true], { nom: 'calme', calme: true, tout: true }); J = Joueur(o.page, true, o.ou);
  await J.touche('#age7'); await J.touche('.char[data-i="0"]'); await J.defi(false);
  await o.page.keyboard.press('Escape'); await J.touche('.char[data-i="2"]'); await J.defi(false);
  await o.ctx.close();
}

if (require.main !== module) { module.exports = { Joueur: Joueur, echecs: echecs }; return; }      // ages.js s'en sert
(async function () {
  if (CAPTURES) fs.mkdirSync(CAPTURES, { recursive: true });
  var s = await serveur(), base = 'http://127.0.0.1:' + s.address().port;
  var nav = await chromium.launch({ args: ['--autoplay-policy=no-user-gesture-required'] });
  try {
    if (!option('scenes')) await Promise.all(TAILLES.map(function (t) { return partie(nav, base, t); }));
    if (!SEUL && !option('taille') || option('scenes')) await scenes(nav, base);
  } catch (e) { echec('essai', e.stack || e.message); }
  await nav.close(); s.close();
  console.log('\n' + notes.defis + ' défis joués, ' + notes.frappes + ' frappes, ' + notes.erreursVoulues + ' erreurs voulues bien refusées.');
  if (echecs.length) { console.log(echecs.length + ' ÉCHEC(S)'); process.exit(1); }
  console.log('Tout est bon.');
})();
