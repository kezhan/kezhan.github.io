// Socle commun des robots qui jouent un jeu du premier au dernier défi (jeu-…/outils/jouer.js). Il reprend les outils de tous.js
// (serveur, contrôle des écrans) et de voix.js (fausse voix, temps accéléré).
//   node jeu-…/outils/jouer.js [--age=4] [--taille=390x844] [--captures=DOSSIER] [--vitesse=3] [--ensemble=2] [--dessin] [--journal]
// Un robot fournit : { jeu, pret, partie(J, age), scenes: [...] }. Chaque partie est jouée aux trois tailles et aux deux âges.
//
// Les touchers sont de vrais touchers (Playwright, protocole de Chromium) : un bouton recouvert, hors de l'écran ou trop petit ne se laisse pas toucher.
// En 3D le rendu logiciel est très lent : une fois la page prête, les ordres de dessin sont ignorés entre deux captures (--dessin pour les garder).
// Le jeu, sa caméra, ses projections et ses lancers de rayon tournent comme d'habitude.
'use strict';
var fs = require('fs'), path = require('path'), C = require('./tous.js'), V = require('./voix.js');
var option = C.option, args = process.argv.slice(2);
var TAILLES = option('taille') ? [option('taille').split('x').map(Number)] : [[390, 844], [844, 390], [1024, 768]];
var AGES = option('age') ? [+option('age')] : [4, 7], CAPTURES = option('captures'), DESSIN = args.indexOf('--dessin') >= 0, JOURNAL = args.indexOf('--journal') >= 0;
var ERREUR_DITE = /(?![©®™↔↕])\p{Extended_Pictographic}|undefined|\bNaN\b|\bnull\b|\[object|<\/?[a-z]+[^>]*>/u;

function glMuet() {
  ['WebGLRenderingContext', 'WebGL2RenderingContext'].forEach(function (n) {
    var P = window[n] && window[n].prototype; if (!P) return;
    ['drawElements', 'drawArrays', 'drawElementsInstanced', 'drawArraysInstanced'].forEach(function (f) { var o = P[f]; if (o) P[f] = function () { if (window.__dessine !== false) return o.apply(this, arguments); }; });
  });
}
function plusDePage() {          // ce que tous.js ne regarde pas : un bouton qui sort par le haut ou par le bas sans qu'on puisse défiler jusqu'à lui
  window.__robot = { touche: false, hauteur: function () {
    var l = []; document.querySelectorAll('button, a[href], [role="button"]').forEach(function (e) {
      if (!__tous.vu(e) || e.disabled) return; var b = e.getBoundingClientRect(); if (b.top > -2 && b.bottom < innerHeight + 2) return;
      for (var p = e; p; p = p.parentElement) if (p.scrollHeight > p.clientHeight + 2 && (p === document.scrollingElement || /auto|scroll/.test(getComputedStyle(p).overflowY))) return;
      l.push('sort de l’écran en hauteur : ' + __tous.nom(e));
    }); return l; } };
}

/* ---------- un joueur ---------- */
function Joueur(o, p, ou, vite) {
  var J = { page: p, ou: ou, vite: vite, defis: 0, fautes: 0, repere: 0, age: 0, debut: Date.now() };
  J.pause = function (ms) { return C.pause(ms / vite); };                       // en temps du jeu
  J.echec = function (t) { o.echec(J.ou, t); };
  J.verifie = function (ok, t) { if (!ok) J.echec(t); return !!ok; };
  J.dis = function (t) { if (JOURNAL) console.log('  [' + J.ou + ', ' + Math.round((Date.now() - J.debut) / 1000) + ' s] ' + t); };
  J.eval = function (f, a) { return p.evaluate(f, a); };
  J.attendre = async function (f, a, quoi, ms) {                                // une chose qui n'arrive jamais arrête la partie, avec son nom
    try { await p.waitForFunction(f, a, { timeout: ms || 60000, polling: 60 }); return true; }
    catch (e) { if (!quoi) return false; await J.image('blocage', true); throw new Error('jamais arrivé : ' + quoi); }
  };
  J.texte = function (sel) { return p.evaluate(function (s) { var e = document.querySelector(s); return e && __tous.vu(e) ? e.innerText.replace(/[\s\u00a0\u202f]+/g, ' ').trim() : ''; }, sel); };
  J.voit = function (sel) { return p.evaluate(function (s) { return [].some.call(document.querySelectorAll(s), __tous.vu); }, sel); };
  J.point = async function (x, y) { await p.touchscreen.tap(x, y); };
  // glisser au doigt, d'un point au dernier en passant par les autres ; « garde » laisse le doigt posé
  J.doigt = async function (type, x, y) { J.cdp = J.cdp || await p.context().newCDPSession(p); await J.cdp.send('Input.dispatchTouchEvent', { type: type, touchPoints: type === 'touchEnd' ? [] : [{ x: x, y: y, id: 1 }] }); };
  J.glisser = async function (pts, pas, garde) {
    pas = pas || 8; await J.doigt('touchStart', pts[0].x, pts[0].y); await C.pause(30);
    for (var i = 1; i < pts.length; i++) for (var k = 1; k <= pas; k++) { await J.doigt('touchMove', pts[i - 1].x + (pts[i].x - pts[i - 1].x) * k / pas, pts[i - 1].y + (pts[i].y - pts[i - 1].y) * k / pas); await C.pause(16); }
    if (!garde) { await C.pause(30); await J.doigt('touchEnd'); }
  };
  // toucher un élément de la page : il doit se voir, être atteignable au doigt et faire 44 px (zone agrandie comprise)
  J.touche = async function (sel, facultatif) {
    var r, fin = Date.now() + (facultatif ? 800 : 8000);
    do {
      r = await p.evaluate(function (s) {
        var e = typeof s === 'string' ? [].filter.call(document.querySelectorAll(s), function (x) { return __tous.vu(x) && !x.disabled; })[0] : null; if (!e) return null;
        if (!__tous.atteint(e)) e.scrollIntoView({ block: 'center', inline: 'center' });
        var q = __tous.atteint(e); if (q) { __robot.touche = false; __robot.vise = e; e.addEventListener('click', function () { __robot.touche = true; }, { capture: true, once: true }); } return q && { x: q[0], y: q[1] };
      }, sel);
      if (!r) await C.pause(80);
    } while (!r && Date.now() < fin);
    if (!r) { if (!facultatif) { await J.image('introuvable', true); throw new Error('impossible à toucher : ' + sel); } return false; }
    // le bouton n'a pas reçu le clic : Chromium l'a pris pour un appui long (machine chargée), ou le jeu ignore les touchers juste après
    // l'ouverture d'un écran (garde contre le double toucher). On retouche alors, comme un enfant.
    for (var k = 0; k < 3; k++) {
      // le clic a pu arriver en retard et l'écran changer : on ne retouche que si le bouton est toujours sous le doigt
      if (k && !await p.evaluate(function (a) { var e = document.elementFromPoint(a.x, a.y), v = __robot.vise; return !__robot.touche && !!e && !!v && (v.contains(e) || e.contains(v)); }, r)) break;
      await p.touchscreen.tap(r.x, r.y);
      if (await p.waitForFunction(function () { return !window.__robot || __robot.touche; }, null, { timeout: 700, polling: 30 }).then(function () { return true; }, function () { return false; })) break; J.dis('toucher sans « click », on recommence : ' + sel);
    }
    return true;
  };
  J.image = async function (nom, force) {
    if (!CAPTURES) return; if (!DESSIN && o.en3d) { await p.evaluate(function () { window.__dessine = true; }); await C.pause(500); }
    await p.screenshot({ path: path.join(CAPTURES, (o.jeu + '-' + J.ou + '-' + nom).replace(/[^a-z0-9àâéèêîôû-]+/gi, '_') + '.jpg'), type: 'jpeg', quality: 60, timeout: 60000 }).catch(function () {});
    if (!DESSIN && o.en3d) await p.evaluate(function () { window.__dessine = false; });
  };
  // l'écran : cibles, débordements, textes coupés ; ce qui n'est vrai que pendant une animation d'entrée n'est pas compté
  J.controle = async function (nom) {
    var l; for (var i = 0; i < 6; i++) {
      l = await p.evaluate(function () { var r = __tous.examiner(); return r.graves.concat(r.doutes, __robot.hauteur()); });
      if (o.tolere) l = l.filter(function (t) { return !o.tolere.test(t); }); if (!l.length) break; await C.pause(250);
    }
    l.forEach(function (t) { o.echec(J.ou, t + ' (' + nom + ')'); }); await J.image(nom);
  };
  // la voix
  J.marque = async function () { J.repere = await p.evaluate(function () { return __voix.dit.length; }); };
  J.dit = function (n) { return p.evaluate(function (n) { return __voix.dit.slice(n).map(function (d) { return d.texte; }).join(' '); }, n === undefined ? J.repere : n); };
  // ce qui est écrit dans « sel » : jamais vide et, à 4 ans, dit depuis le dernier repère (dit : ce qui doit être entendu quand la voix raccourcit)
  J.consigne = async function (sel, quoi, part) {
    var fin = Date.now() + 6000, t, d; do { t = await J.texte(sel); d = await J.dit(); if (t && (J.age !== 4 || V.partage(t, d) >= (part || .5))) break; await C.pause(80); } while (Date.now() < fin);
    J.dis((quoi || sel) + ' : « ' + t + ' »'); J.verifie(t && !ERREUR_DITE.test(t.replace(/\p{Extended_Pictographic}/gu, '')), (quoi || sel) + ' : rien d’écrit, ou texte abîmé « ' + t + ' »');
    if (J.age === 4 && t) J.verifie(V.partage(t, d) >= (part || .5), (quoi || sel) + ' écrit mais pas dit : « ' + t.slice(0, 90) + ' » (entendu : « ' + d.slice(-90) + ' »)'); return t;
  };
  // un bouton pour réécouter doit redire quelque chose
  J.reecoute = async function (sel, quoi) { await J.marque(); await J.touche(sel); await C.pause(150); J.verifie((await J.dit()).length > 5, 'réécouter ne dit rien : ' + (quoi || sel)); };
  J.paroles = async function () { (await p.evaluate(function () { return __voix.dit.map(function (d) { return d.texte; }); })).forEach(function (t) { if (ERREUR_DITE.test(t)) J.echec('texte dit abîmé : « ' + t.slice(0, 90) + ' »'); }); };
  J.pret = async function () {
    await p.waitForFunction(o.pret, null, { timeout: 120000, polling: 100 });
    if (!DESSIN && o.en3d) await p.evaluate(function () { window.__dessine = false; });
    if (JOURNAL) J.dis('images par seconde de jeu : ' + await p.evaluate(function () { return new Promise(function (r) { var n = 0, d = performance.now(); (function f() { n++; if (n > 60) r(Math.round(60000 / (performance.now() - d))); else requestAnimationFrame(f); })(); }); }));
  };
  J.recharger = async function () { await J.paroles(); await p.reload({ waitUntil: 'load' }); J.repere = 0; await J.pret(); };
  // le lien vers l'étagère des jeux, touché pour de bon
  J.retour = async function () {
    await J.paroles(); var u = await p.evaluate(function () { var a = [].filter.call(document.querySelectorAll('a[href]'), function (a) { return /\/jeux\/(index\.html)?$/.test(a.href) && __tous.vu(a) && __tous.atteint(a); })[0]; if (!a) return null; var q = __tous.atteint(a); return { x: q[0], y: q[1] }; });
    if (!J.verifie(u, 'pas de retour vers ../jeux/ à portée du doigt')) return; J.parti = true; var parti = false;
    for (var k = 0; k < 3 && !parti; k++) {      // même règle que J.touche : un toucher sans effet se recommence
      if (k) J.dis('retour sans effet, on recommence'); await p.touchscreen.tap(u.x, u.y); parti = await p.waitForURL(/\/jeux\/(index\.html)?$/, { timeout: 10000, waitUntil: 'commit' }).then(function () { return true; }, function () { return false; });
    }
    J.verifie(parti, 'le lien de retour ne mène pas aux jeux');
  };
  return J;
}

/* ---------- lancer ---------- */
async function lancer(o) {
  var echecs = {}, total = { defis: 0, fautes: 0, parties: 0 }, vite = +option('vitesse') || o.vitesse || 3;
  o.echec = function (ou, t) { if (!echecs[t]) { echecs[t] = []; console.log('  ✗ ' + t + '  [' + ou + ']'); } if (echecs[t].indexOf(ou) < 0) echecs[t].push(ou); };
  if (CAPTURES) fs.mkdirSync(CAPTURES, { recursive: true });
  var s = await C.serveur(), base = 'http://127.0.0.1:' + s.address().port, pw = require('playwright');
  var nav = await pw.chromium.launch({ args: ['--autoplay-policy=no-user-gesture-required', '--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'].concat(o.en3d ? ['--disable-frame-rate-limit', '--disable-gpu-vsync'] : []) });   // sans dessin, les images peuvent se suivre plus vite que 60 par seconde
  async function ouvrir(ou, w, h, reglages) {
    reglages = reglages || {}; var ctx = await nav.newContext({ viewport: { width: w, height: h }, deviceScaleFactor: 1, hasTouch: true, isMobile: true, reducedMotion: reglages.calme ? 'reduce' : 'no-preference' });
    var p = await ctx.newPage(), J; p.setDefaultTimeout(30000);
    await ctx.route(function (u) { return u.origin !== base; }, function (r) {
      var u = r.request().url(); if (/fonts\.googleapis\.com/.test(u)) return r.fulfill({ contentType: 'text/css', body: '@font-face{font-family:"Baloo 2";font-weight:400 800;src:url(' + base + '/jeu-3d-ocean/moteur/baloo2-latin.woff2) format("woff2")}' });
      if (/^(data|blob):/.test(u)) return r.continue(); o.echec(ou, 'appelle un autre site : ' + new URL(u).host); r.abort();
    });
    p.on('pageerror', function (e) { if (!J || !J.parti) o.echec(J ? J.ou : ou, 'exception : ' + String(e.stack || e.message || e).split('\n').slice(0, 2).join(' ')); });
    p.on('console', function (m) { if (m.type() === 'error' && !/net::ERR_FAILED/.test(m.text()) && (!J || !J.parti)) o.echec(J ? J.ou : ou, 'console : ' + m.text().slice(0, 160)); });
    p.on('dialog', function (d) { o.echec(ou, 'boîte de dialogue du navigateur : ' + d.message().slice(0, 60)); d.dismiss().catch(function () {}); });
    if (vite > 1) { var cdp = await ctx.newCDPSession(p); await cdp.send('Animation.enable'); await cdp.send('Animation.setPlaybackRate', { playbackRate: vite }); await p.addInitScript(V.presser, vite); }
    if (o.en3d && !DESSIN) await p.addInitScript(glMuet);
    await p.addInitScript(function () { window.PLAN_DIRECT = true; });      // le plan des missions a son robot : joueurs/outils/plan.js
    await p.addInitScript(C.outilsPage); await p.addInitScript(V.fausseVoix); await p.addInitScript(V.regards); await p.addInitScript(plusDePage);
    await p.goto(base + '/' + o.jeu + '/' + (reglages.adresse || ''), { waitUntil: 'load', timeout: 60000 });
    J = Joueur(o, p, ou, vite); await J.pret(); return J;
  }
  var file = [];
  AGES.forEach(function (a) { TAILLES.forEach(function (t) { file.push({ ou: t.join('x') + ' ' + a + ' ans', age: a, t: t }); }); });
  if (!option('taille') || option('scenes')) (o.scenes || []).forEach(function (f, i) { file.push({ ou: 'scène ' + (f.name || i + 1), scene: f, t: [390, 844], calme: true }); });
  async function ouvrier() {
    while (file.length) {
      var x = file.shift(), J = null, d = Date.now();
      try {
        J = await ouvrir(x.ou, x.t[0], x.t[1], x); J.taille = x.t; J.age = x.age || 0;
        if (x.scene) await x.scene(J); else await o.partie(J, x.age); if (!J.parti) await J.paroles();
      } catch (e) { o.echec(x.ou, 'partie interrompue : ' + String(e.stack || e.message).split('\n').filter(function (l, i) { return !i || /jouer\.js/.test(l); }).slice(0, 4).join(' ')); if (J) await J.image('arret', true); }
      if (J) { total.defis += J.defis; total.fautes += J.fautes; total.parties++; console.log(x.ou + ' : ' + J.defis + ' défis joués, ' + J.fautes + ' erreurs voulues (' + Math.round((Date.now() - d) / 1000) + ' s)'); await J.page.context().close().catch(function () {}); }
    }
  }
  await Promise.all(Array.from({ length: Math.min(+option('ensemble') || 2, file.length) }, ouvrier)); await nav.close(); s.close();
  var l = Object.keys(echecs); console.log('\n' + o.jeu + ' : ' + total.parties + ' parties, ' + total.defis + ' défis joués, ' + total.fautes + ' erreurs voulues.');
  l.forEach(function (t) { console.log('✗ ' + t + '  [' + echecs[t].join(', ') + ']'); }); console.log(l.length ? l.length + ' ÉCHEC(S)' : 'Tout est bon.'); process.exit(l.length ? 1 : 0);
}
module.exports = { lancer: lancer, glMuet: glMuet };   // petits-ecrans.js s’en sert
