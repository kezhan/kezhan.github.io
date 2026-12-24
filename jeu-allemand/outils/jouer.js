#!/usr/bin/env node
// Joue vraiment au jeu dans Chromium, avec de vrais touchers et de vrais glissers (Playwright doit déjà être installé).
//   node outils/jouer.js                                    toutes les gares, aux deux âges, dans les quatre tailles, avec et sans voix, puis les scènes
//   node outils/jouer.js partie 844x390 7 voix [lent]       une seule partie (voix : voix | muet ; lent : à la vraie vitesse, avec les animations)
//   node outils/jouer.js scenes [nom]                       sauvegarde abîmée, deux doigts, double toucher, mouvement réduit, écran qui tourne…
// À chaque écran : rien hors du cadre, cibles d'au moins 44 px et touchables, texte jamais coupé, aucune erreur dans la console.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path'), cp = require('child_process'), RACINE = path.join(__dirname, '..', '..'), A = require('../donnees.js');
var TYPES = { html: 'text/html; charset=utf-8', js: 'text/javascript; charset=utf-8', css: 'text/css', jpg: 'image/jpeg', png: 'image/png', webp: 'image/webp' };
var TAILLES = ['1180x820', '820x1180', '844x390', '390x844'], CAPTURES = process.env.CAPTURES, echecs = [], notes = [];
function echec(t) { if (echecs.indexOf(t) < 0) { echecs.push(t); console.log('  ✗ ' + t); } }
function ok(v, t) { if (v) notes.push(t); else echec(t); return v; }

// de fausses voix, qui notent ce qu'on leur demande de lire
function voixFausses(langues) {
  var v = langues.map(function (l) { return { lang: l, name: l }; }); window.__dits = [];
  Object.defineProperty(window, 'SpeechSynthesisUtterance', { configurable: true, value: function (t) { this.text = t; } });
  Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: { speaking: false, pending: false, getVoices: function () { return v; }, speak: function (u) { window.__dits.push([u.lang, u.text, u.voice ? u.voice.lang : '']); }, cancel: function () { }, addEventListener: function () { } } });
}
function sansVoix() { Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: undefined }); }
function espion() { var P = window.Paquet; window.__cartes = []; if (P) { var d = P.donner; P.donner = function (a, r) { window.__cartes.push([a, r]); return d.apply(P, arguments); }; } }

// ───── ce qu'on vérifie sur chaque écran (dans la page) ─────
function inspecte() {
  var pb = [], W = innerWidth, H = innerHeight, e = TrainAllemand.ecran(), S = TrainAllemand.partie(), pann = document.getElementById('panneau');
  function visible(x) { var r = x.getBoundingClientRect(), s = getComputedStyle(x); return r.width > 0 && r.height > 0 && s.visibility !== 'hidden' && s.display !== 'none'; }
  function nom(x) { return x.id || x.getAttribute('data-a') || x.getAttribute('data-g') || x.className; }
  var defile = e === 'carte' ? '#monde' : e === 'livre' ? '#livre' : null;
  document.querySelectorAll('button, a, [data-a], [data-g]').forEach(function (x) {
    if (!visible(x) || x.closest('.vole')) return; var r = x.getBoundingClientRect(); if ((x.closest('.pop, .indice, .appel') ? Math.min(x.offsetWidth, x.offsetHeight) : Math.min(r.width, r.height)) < 43.5) pb.push('cible trop petite (' + Math.round(r.width) + '×' + Math.round(r.height) + ') : ' + nom(x));
    if (defile && x.closest(defile)) return; if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) pb.push('hors de l’écran : ' + nom(x)); if (x.disabled) return;
    if (!pann.hidden && x.closest('#scene') && !x.closest('#panneau')) return; var t = document.elementFromPoint(r.left + r.width / 2, r.top + r.height / 2); if (!t || !(x === t || x.contains(t) || t.contains(x) && t.id !== 'act' || t.closest('[data-a="-' + (x.dataset.a || '') + '"]') || x.dataset.a === '+retire')) pb.push('recouvert : ' + nom(x) + ' par ' + (t && (t.id || t.className.baseVal || t.className || t.tagName)));
  });
  function deborde(x) { return x.scrollWidth > x.clientWidth + 2 || x.scrollHeight > x.clientHeight + parseFloat(getComputedStyle(x).fontSize) * 0.36; }
  document.querySelectorAll('#act .opt.txt .fit').forEach(function (x) { if (visible(x) && x.offsetHeight > x.closest('.opt').clientHeight + 1) pb.push('texte plus haut que son bouton : ' + x.textContent.slice(0, 40)); });
  document.querySelectorAll('#act .fit, #act .nom, #panneau p, #quoi, #voix, #mot, .gare b, .gare small, .pages .de, .pages small, .enseigne h1').forEach(function (x) { if (visible(x) && x.clientWidth && deborde(x)) pb.push('texte coupé : « ' + x.textContent.slice(0, 40) + ' »'); });
  document.querySelectorAll('.pages button, .gare, .age').forEach(function (x) { if (visible(x) && x.scrollHeight > x.clientHeight + 9) pb.push('le texte sort de son carton : ' + x.textContent.slice(0, 30)); });
  if (e === 'jeu') {
    var z = document.getElementById('act').getBoundingClientRect(); document.querySelectorAll('#act .pose, #act .tuile, #act .place, #act svg, #act p, #act h3').forEach(function (x) { if (!visible(x) || x.closest('.vole') || x.closest('.tire') || x.closest('.caisse') || x.closest('.convoi') || (x.tagName === 'svg' && x.parentNode.closest('svg'))) return; var r = x.getBoundingClientRect(); if (r.left < z.left - 9 || r.right > z.right + 9 || r.top < z.top - 9 || r.bottom > z.bottom + 9) pb.push('sort de la zone : ' + (x.className.baseVal || x.className || x.tagName) + ' ' + x.textContent.slice(0, 20)); });
    ['bulle', 'habitant', 'consigne', 'panneau'].forEach(function (id) { var x = document.getElementById(id); if (!visible(x)) return; var r = x.getBoundingClientRect(); if (r.left < 0 || r.right > W || r.bottom > H) pb.push(id + ' sort de l’écran'); }); if (deborde(document.getElementById('titre')) && W > 600) pb.push('titre coupé'); var b = document.querySelector('#bulle .txt'); if (b && (b.scrollWidth > b.clientWidth + 2)) pb.push('bulle coupée : ' + b.textContent); var c = document.getElementById('consigne').getBoundingClientRect(), bb = document.getElementById('bulle').getBoundingClientRect(), zo = document.getElementById('zone').getBoundingClientRect(); if (bb.top < c.bottom - 8 && bb.left < c.right) pb.push('la bulle couvre la consigne'); if (bb.bottom > zo.top + 4 && bb.right > zo.left + 4) pb.push('la bulle couvre la zone');
    // deux boutons ne se chevauchent pas
    var L = [].filter.call(document.querySelectorAll('#act button'), function (x) { return visible(x) && !x.closest('[data-c="panier"]') && !x.closest('.vole'); }).map(function (x) { return [x, x.getBoundingClientRect()]; }); L.forEach(function (a, i) { L.slice(i + 1).forEach(function (b2) { var p = a[1], q = b2[1]; if (Math.min(p.right, q.right) - Math.max(p.left, q.left) > 3 && Math.min(p.bottom, q.bottom) - Math.max(p.top, q.top) > 3) pb.push('deux boutons se touchent : ' + nom(a[0]) + ' et ' + nom(b2[0])); }); });
  }
  return pb;
}
// ───── le prochain geste : { t: sélecteur à toucher } ou { t, vers: sélecteur où glisser } ; faux = faire exprès de se tromper ─────
function geste(faux) {
  var S = TrainAllemand.partie(), q, r, x, seul = 0; function a(id) { return '#act [data-a="' + id + '"]'; } function g(id) { return '#act [data-g="' + id + '"]'; } function c(id) { return '#act [data-c="' + id + '"]'; }
  if (TrainAllemand.ecran() !== 'jeu' || !S) return null;
  if (S.dec) { x = document.querySelector('#act .caisse:not(.ouverte)'); if (x) return { t: a(x.dataset.a) }; x = document.querySelector(a('+fin')) || document.querySelector(a('+apres')); return { t: a(x.dataset.a) }; }
  if (S.passe) return { t: '#panneau [data-suite]' }; if (S.verrou) return { rien: 1 }; q = S.q; r = S.r; function autre(l, bon) { return l.filter(function (y) { return y !== bon; })[0]; } var mauvais = q.opts && q.opts.map(function (o) { return o.id; }).filter(function (i) { return i !== q.bonne && r.faux.indexOf(i) < 0; })[0], id = faux ? mauvais : q.bonne;
  switch (q.type) {
    case 'charger': case 'peindre': return { t: g(id), vers: c('wagon') };
    case 'tunnel': return r.phase ? { t: a(id) } : { t: a('+route'), prep: 1 };
    case 'repondre': return r.choix === id ? { t: a('+ok') } : { t: a(id), prep: 1 };
    case 'compter': x = r.charge.length; if (faux ? x >= 1 : x === q.n) return { t: a('+cloche'), bon: x === q.n }; if (x > q.n) return { t: a('+retire'), prep: 1 }; return { t: g(document.querySelector('#act .jeton').dataset.g), vers: c('wagon'), prep: 1 };
    case 'pantin': x = q.ordre[r.pas]; if (faux && q.pieces.length - r.fait.length < 2) return { t: g(x), vers: c('pantin'), bon: 1 }; return { t: g(faux ? q.pieces.filter(function (y) { return y !== x && r.fait.indexOf(y) < 0; })[0] : x), vers: c('pantin') };
    case 'ordre': case 'phrase': case 'nbassembler': case 'semaine': case 'composer': x = q.suite[r.pas]; for (var i = 0; i < q.tuiles.length; i++) if (r.fait.indexOf(i) < 0 && (q.tuiles[i] === x) !== !!faux) return { t: g(i), vers: '#act .place.ici' }; break;
    case 'trier': case 'mein': x = q.objets[r.pas]; id = faux ? autre(q.bacs, x.bac) : x.bac; return { t: a(id), de: g(x.id), vers: c(id) };
    case 'etiquettes': x = r.sel; if (faux && q.cibles.length - r.fait.length < 2) faux = 0, seul = 1; id = faux ? q.cibles.filter(function (y) { return y !== x && r.fait.indexOf(y) < 0; })[0] : x; return { t: a(id), de: g(x), vers: c(id), bon: seul };
    case 'majuscule': return { t: a(faux ? (q.bonne ? 0 : 1) : q.bonne) };
    case 'panier': var L = Object.keys(q.commande); for (i = 0; i < L.length; i++) { var n = r.panier[L[i]] || 0; if (n > q.commande[L[i]]) return { t: a('-' + L[i]), prep: 1 }; if (n < q.commande[L[i]]) { if (faux && i) return { t: a('+cloche') }; return { t: g(L[i]), vers: c('panier'), prep: 1 }; } } return { t: a('+cloche') };
    case 'dialogue': x = q.lignes[r.ligne]; return { t: a(faux ? x.opts.filter(function (o) { return o.id !== x.id; })[0].id : x.id) };
    default: return { t: a(id) };
  }
}
function empreinte() { var S = TrainAllemand.partie(); if (!S) return TrainAllemand.ecran(); var r = S.r || {}; return [TrainAllemand.ecran(), S.k, S.dec ? S.dec.n + '/' + Object.keys(S.dec.ouvertes).length : '', r.pas, r.phase, r.choix, r.ligne, r.fini, (r.fait || []).length, (r.charge || []).length, (r.faux || []).length, r.fautes, JSON.stringify(r.panier || 0), !!S.passe].join('|'); }

async function ouvre(nav, o) {
  var t = (o.taille || '1180x820').split('x').map(Number), c = await nav.newContext({ viewport: { width: t[0], height: t[1] }, hasTouch: true, reducedMotion: o.calme ? 'reduce' : 'no-preference' }); if (o.avant) await c.addInitScript(o.avant, o.arg);
  if (o.voix) await c.addInitScript(voixFausses, o.voix); else await c.addInitScript(sansVoix); if (o.sansPaquet) await c.route('**/paquet.js', function (r) { r.fulfill({ status: 200, contentType: 'text/javascript', body: '' }); });
  var p = await c.newPage(); p.nom = o.nom; p.on('pageerror', function (e) { echec(o.nom + ' : erreur ' + (e.stack || e).toString().slice(0, 260)); }); p.on('console', function (m) { if (m.type() === 'error' && !/fonts\.g|ERR_/.test(m.text() + (m.location() || {}).url)) echec(o.nom + ' : console ' + m.text().slice(0, 200)); });
  await p.goto('http://localhost:' + o.port + '/jeu-allemand/' + (o.lent ? '' : '?presse')); await p.evaluate(espion); await p.evaluate(function () { return document.fonts && document.fonts.ready.then(function () { }); }); p.cdp = await c.newCDPSession(p); return p;
}
async function doigt(p, type, pts) { await p.cdp.send('Input.dispatchTouchEvent', { type: type, touchPoints: pts.map(function (q, i) { return { x: q[0], y: q[1], id: q[2] || i }; }) }); }
async function centre(p, sel) { return p.evaluate(function (s) { var x = document.querySelector(s); if (!x) return null; var r = x.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; }, sel); }
async function touche(p, sel) { var reste = 170 - (Date.now() - (p.glisse || 0)); if (reste > 0) await p.waitForTimeout(reste);      // Chrome avale un toucher qui suit de trop près un glisser rapide
  var c = await centre(p, sel); if (!c) { echec(p.nom + ' : introuvable ' + sel); return; } await p.touchscreen.tap(c[0], c[1]); }
async function glisse(p, de, vers) { var a = await centre(p, de), b = await centre(p, vers); if (!a || !b) { echec(p.nom + ' : introuvable ' + de + ' → ' + vers); return; } await doigt(p, 'touchStart', [a]); for (var i = 1; i <= 4; i++) await doigt(p, 'touchMove', [[a[0] + (b[0] - a[0]) * i / 4, a[1] + (b[1] - a[1]) * i / 4]]); await doigt(p, 'touchEnd', []); p.glisse = Date.now(); }
async function change(p, avant, ms) { try { await p.waitForFunction(function (x) { var S = TrainAllemand.partie(), r = (S && S.r) || {}; return window.__emp() !== x && !(S && S.verrou && !S.passe) && !document.querySelector('.vole'); }, avant, { timeout: ms || 5000, polling: 12 }); return true; } catch (e) { return false; } }
async function regarde(p, ou) { (await p.evaluate(inspecte)).forEach(function (x) { echec(p.nom + ', ' + ou + ' : ' + x); }); }
async function capture(p, nom) { if (CAPTURES) await p.screenshot({ path: path.join(CAPTURES, nom + '.png') }); }

// une gare entière ; une erreur volontaire la première fois qu'on voit chaque activité
async function gare(p, i, o, vus) {
  var tour = 0, k; await p.evaluate('window.__emp = ' + empreinte); if (o.lent) await p.waitForTimeout(400);
  while (tour++ < 260) {
    var e = await p.evaluate(function () { var S = TrainAllemand.partie(); return { ecran: TrainAllemand.ecran(), t: S && (S.dec ? 'decouverte' : S.q.type), k: S && S.k, passe: S && S.passe, emp: window.__emp() }; }); if (e.ecran === 'arrivee') return true;
    var ou = 'gare ' + (i + 1) + ', ' + e.t; if (k !== e.k || e.t === 'decouverte') { await regarde(p, ou); k = e.k; if (o.lent) await p.waitForTimeout(380); }
    var faux = e.t !== 'decouverte' && !e.passe && !vus[e.t], g = await p.evaluate(geste, faux); if (faux && !g) { faux = false; g = await p.evaluate(geste, false); } if (!g || g.rien) { await p.waitForTimeout(20); continue; }
    if (o.lent) await p.waitForTimeout(430); var tire = g.vers && (tour + i) % 3 === 1; if (tire) await glisse(p, g.de || g.t, g.vers); else await touche(p, g.t);
    if (!await change(p, e.emp)) { echec(p.nom + ', ' + ou + ' : le jeu ne réagit pas à ' + JSON.stringify(g) + (tire ? ' (glissé)' : ' (touché)') + ' ' + e.emp); await capture(p, 'bloque-' + p.nom.replace(/\W+/g, '-')); return false; }
    if (faux && !g.prep && !g.bon) { vus[e.t] = 1; var aide = await p.evaluate(function (k0) { var x = document.getElementById('panneau'), S = TrainAllemand.partie(); return { vu: !x.hidden && !x.classList.contains('bravo'), t: x.textContent.trim(), k: S.k === k0 }; }, e.k); ok(aide.vu && aide.t.length > 15 && aide.k, p.nom + ', ' + ou + ' : une erreur ouvre une aide'); await regarde(p, ou + ' (aide)'); await p.waitForTimeout(o.lent ? 430 : 70); }
  }
  echec(p.nom + ' : gare ' + (i + 1) + ' sans fin ' + await p.evaluate(function () { var S = TrainAllemand.partie() || {}; return JSON.stringify([window.__emp(), !!S.verrou, S.q && S.q.type, S.q && S.q.bonne, S.r, !document.getElementById('panneau').hidden, document.querySelectorAll('.vole').length, document.body.className]); })); return false;
}
async function partie(nav, port, taille, age, voix, lent) {
  var o = { port: port, taille: taille, nom: taille + ' ' + age + ' ans ' + (voix ? 'voix' : 'sans voix'), voix: voix ? ['fr-FR', 'de-DE', 'en-US'] : null, lent: lent }, p = await ouvre(nav, o), vus = {}, i; await regarde(p, 'accueil'); await touche(p, '#age' + age); await p.waitForTimeout(80);
  for (i = 0; i < 9; i++) {
    await p.waitForFunction(function () { return TrainAllemand.ecran() === 'carte'; }); await p.waitForTimeout(lent ? 4200 : 160); await regarde(p, 'carte'); var v = await p.evaluate(function (k) { var r = document.querySelector('[data-gare="' + k + '"]').getBoundingClientRect(); return r.left >= 0 && r.right <= innerWidth && r.bottom <= innerHeight; }, i); ok(v, o.nom + ' : le panneau de la gare ' + (i + 1) + ' est à l’écran');
    await touche(p, '[data-gare="' + i + '"]'); await p.waitForFunction(function () { return TrainAllemand.ecran() === 'jeu'; }, null, { timeout: 9000 }); if (!await gare(p, i, o, vus)) return;
    await regarde(p, 'arrivée ' + (i + 1)); if (i === 3 || i === 8) await capture(p, 'arrivee' + i + '-' + taille + '-' + age); if (i < 8 || lent) await touche(p, '[data-v="route"]');
  }
  var c = await p.evaluate(function () { return window.__cartes; }), at = A.GARES[age].map(function (g) { return [String(age), 'allemand-' + age + '-' + g.id].join(); }); ok(JSON.stringify(c.map(String)) === JSON.stringify(at), o.nom + ' : une carte par gare, une seule fois');
  if (!lent) await touche(p, '[data-v="route"]'); await p.waitForTimeout(100); await touche(p, '#dico'); await p.waitForTimeout(60); var on = await p.evaluate(function () { return [].map.call(document.querySelectorAll('[data-o]'), function (x) { return x.dataset.o; }); });
  for (i = 0; i < on.length; i++) { await p.evaluate(function (x) { document.querySelector('[data-o="' + x + '"]').click(); }, on[i]); await regarde(p, 'dictionnaire ' + on[i]); if (/composes|salut|nombres|presente/.test(on[i])) await capture(p, 'livre-' + on[i] + '-' + taille + '-' + age); } ok(on.length >= (age === 4 ? 6 : 12), o.nom + ' : le dictionnaire se remplit (' + on.length + ' pages)');
  if (voix) langues(await p.evaluate(function () { return window.__dits; }), o.nom, true); await p.context().close();
}
// chaque voix ne lit que sa langue
function langues(L, nom, deux) {
  ok(L.length > 20, nom + ' : les voix parlent (' + L.length + ')'); var noms = Object.keys(A.MOTS).filter(function (k) { return A.MOTS[k].nom && !/^(orange|banane|baby|oma|opa|mund|hand|ball)$/.test(k); }).map(function (k) { return A.MOTS[k].de; });
  L.forEach(function (x) { if (x[2] && x[0].slice(0, 2) !== x[2].slice(0, 2)) echec(nom + ' : mauvaise voix pour ' + x); if (/^de/.test(x[0])) { if (/[àâçéèêëîïôûœ’]|(^| )(le|la|les|est|avec|pour|dans|une)( |$)/i.test(x[1])) echec(nom + ' : français dit par la voix allemande « ' + x[1] + ' »'); } else if (/[äöüß]|(^| )(der|die|das|ist|und|ich|bitte|danke)( |$)/i.test(x[1]) || noms.some(function (n) { return x[1].split(/[^A-Za-zÀ-ÿ]+/).indexOf(n) >= 0; })) echec(nom + ' : allemand dit par la voix française « ' + x[1] + ' »'); }); if (deux) ok(L.some(function (x) { return /^de/.test(x[0]); }) && L.some(function (x) { return /^fr/.test(x[0]); }), nom + ' : les deux langues sont lues');
}

// ───── les scènes ─────
async function calme(nav, port, a, L, bouge) { var quoi = bouge ? 'vraie vitesse' : 'mouvement réduit', p = await ouvre(nav, { port: port, nom: quoi + ' ' + a, calme: !bouge, lent: true, voix: bouge ? ['de-DE', 'fr-FR'] : null }), v = {}; for (var i of L) { await p.evaluate(function (x) { TrainAllemand.entre(x[0], x[1]); }, [a, i]); ok(await gare(p, i, { lent: true }, v), quoi + ', ' + a + ' ans, gare ' + (i + 1) + ' : jouée jusqu’au bout' + (bouge ? ' avec les animations' : ' sans voix, à la vraie vitesse')); } await p.context().close(); }
var CLE = 'petit-train-allemand', SCENES = {
  sauvegardes: async function (nav, port) {
    var S = ['{', 'null', '[]', '42', '"x"', '{"fait":7,"mots":[1]}', '{"fait":{"4":{"lisiere":"abc"},"7":null},"mots":{"4":{"fuchs":null,"zzz":{"e":3}}}}', '{"son":"oui","fait":{"4":{"lisiere":99,"foret":-3,"lac":3}},"mots":{"4":{"fuchs":{"e":1e99,"v":"x"},"constructor":{"e":1}}}}', '{"fait":{"4":{"__proto__":3}},"mots":{"7":{"__proto__":{"e":2}}}}'];
    for (var i = 0; i < S.length; i++) { var p = await ouvre(nav, { port: port, nom: 'sauvegarde abîmée ' + i, avant: function (x) { try { if (!sessionStorage.deja) { sessionStorage.deja = 1; localStorage.setItem('petit-train-allemand', x); } } catch (e) { } }, arg: S[i] }); await touche(p, '#age4'); await p.waitForTimeout(100); ok(await p.evaluate(function () { return !!document.querySelector('.gare.ici') && !document.querySelector('[data-gare="8"]:not(.fermee)'); }), 'sauvegarde abîmée ' + i + ' : la carte s’ouvre, la dernière gare reste fermée'); await touche(p, '[data-gare="0"]'); await p.waitForTimeout(150); ok(await gare(p, 0, {}, {}), 'sauvegarde abîmée ' + i + ' : la gare se joue'); await p.context().close(); }
    var q = await ouvre(nav, { port: port, nom: 'stockage interdit', avant: function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); } }); await touche(q, '#age7'); await q.waitForTimeout(100); await touche(q, '[data-gare="0"]'); await q.waitForTimeout(150); ok(await gare(q, 0, {}, {}), 'localStorage interdit : la gare se joue'); await touche(q, '[data-v="route"]'); await q.waitForTimeout(150); ok(await q.evaluate(function () { return !document.querySelector('[data-gare="1"]').classList.contains('fermee'); }), 'localStorage interdit : la gare suivante s’ouvre'); await q.context().close();
    var g = await ouvre(nav, { port: port, nom: 'reprise' }); await touche(g, '#age4'); await g.waitForTimeout(80); await touche(g, '[data-gare="0"]'); await g.waitForTimeout(150); await gare(g, 0, {}, {}); await g.reload(); await touche(g, '#age4'); await g.waitForTimeout(100); ok(await g.evaluate(function () { return document.querySelector('.gare.ici').dataset.gare === '1'; }), 'la progression est gardée après rechargement'); await g.context().close();
  },
  paquet: async function (nav, port) {
    var p = await ouvre(nav, { port: port, nom: 'sans paquet', sansPaquet: true }); await touche(p, '#age4'); await p.waitForTimeout(80); await touche(p, '[data-gare="0"]'); await p.waitForTimeout(150); ok(await gare(p, 0, {}, {}), 'sans paquet.js : la gare se joue'); ok(!await p.evaluate(function () { return !!window.Paquet || !!document.querySelector('#arrivee a'); }), 'sans paquet.js : pas de lien vers les cartes'); await p.context().close();
    p = await ouvre(nav, { port: port, nom: 'rejouer' }); await touche(p, '#age4'); await p.waitForTimeout(80); await touche(p, '[data-gare="0"]'); await p.waitForTimeout(150); await gare(p, 0, {}, {}); await touche(p, '[data-v="encore"]'); await p.waitForTimeout(100); await gare(p, 0, {}, {}); ok((await p.evaluate(function () { return window.__cartes; })).length === 1, 'rejouer une gare ne redonne pas de carte'); var h = await p.evaluate(function () { var a = document.querySelector('#retour'); return a && a.getAttribute('href'); }); ok(h === '../jeux/', 'le lien « Jeux » mène à ../jeux/'); await p.context().close();
  },
  calme4: async function (nav, port) { await calme(nav, port, 4, [1]); }, calme4b: async function (nav, port) { await calme(nav, port, 4, [6]); }, calme4c: async function (nav, port) { await calme(nav, port, 4, [3]); }, calme7: async function (nav, port) { await calme(nav, port, 7, [0]); }, calme7b: async function (nav, port) { await calme(nav, port, 7, [7]); },
  vrai4: async function (nav, port) { await calme(nav, port, 4, [2], true); }, vrai4b: async function (nav, port) { await calme(nav, port, 4, [8], true); }, vrai7: async function (nav, port) { await calme(nav, port, 7, [1], true); }, vrai7b: async function (nav, port) { await calme(nav, port, 7, [4], true); },
  doigts: async function (nav, port) {
    var p = await ouvre(nav, { port: port, nom: 'doigts', lent: true, voix: ['de-DE', 'fr-FR'] }); async function va(a, i, t) { await p.evaluate(function (x) { for (var k = 0; k < 60; k++) { TrainAllemand.entre(x[0], x[1]); var S = TrainAllemand.partie(), n = S.etapes.findIndex(function (e) { return e.q && e.q.type === x[2]; }); if (n > 0) { S.etapes.splice(1, 0, S.etapes.splice(n, 1)[0]); S.dec.cartes.forEach(function (c) { S.dec.ouvertes[c] = 1; }); S.dec.n = S.dec.cartes.length - 1; window.dispatchEvent(new Event('resize')); return; } } }, [a, i, t]); await p.waitForTimeout(500); await p.evaluate(function () { document.querySelector('[data-a="+fin"]').click(); }); await p.waitForTimeout(450); }
    var st = function () { return p.evaluate(function () { var S = TrainAllemand.partie(); return { k: S.k, t: S.q && S.q.type, n: S.dec && S.dec.n, faux: S.r && S.r.faux.length, fautes: S.r && S.r.fautes, fini: S.r && !!S.r.gagne, pas: S.r && S.r.pas, charge: S.r && S.r.charge.length, choix: S.r && S.r.choix, tire: document.querySelectorAll('.tire').length }; }); }, s, c, b, w; await p.evaluate('window.__emp = ' + empreinte);
    await p.evaluate(function () { TrainAllemand.entre(7, 1); }); await p.waitForTimeout(400); c = await centre(p, '#act [data-a="+apres"]'); await p.touchscreen.tap(c[0], c[1]); await p.touchscreen.tap(c[0], c[1]); await p.waitForTimeout(60); ok((await st()).n === 1, 'double toucher sur « Suite » : une seule carte tournée');
    await va(4, 1, 'charger'); c = await centre(p, (await p.evaluate(geste)).t); await p.touchscreen.tap(c[0], c[1]); await p.touchscreen.tap(c[0], c[1]); await p.waitForTimeout(500); s = await st(); ok(s.fini && !s.fautes && s.k === 1, 'double toucher sur la bonne image : une seule réponse, pas d’erreur');
    await va(4, 1, 'charger'); c = await centre(p, (await p.evaluate(geste, true)).t); await p.touchscreen.tap(c[0], c[1]); await p.touchscreen.tap(c[0], c[1]); await p.waitForTimeout(80); ok((await st()).fautes === 1, 'double toucher sur une mauvaise image : une seule erreur');
    await va(4, 1, 'charger'); c = await centre(p, (await p.evaluate(geste)).t); await doigt(p, 'touchStart', [c]); await doigt(p, 'touchMove', [[c[0] + 9, c[1] + 6]]); await doigt(p, 'touchMove', [[c[0] + 19, c[1] - 9]]); await doigt(p, 'touchMove', [[c[0] + 8, c[1] - 4]]); await doigt(p, 'touchEnd', []); await p.waitForTimeout(450); ok((await st()).fini, 'un doigt qui tremble compte comme un toucher');
    await va(4, 1, 'charger'); s = await p.evaluate(geste); c = await centre(p, s.t); b = await centre(p, (await p.evaluate(geste, true)).t); w = await centre(p, s.vers); await doigt(p, 'touchStart', [[c[0], c[1], 1]]); await doigt(p, 'touchMove', [[c[0], c[1] + 40, 1]]); await doigt(p, 'touchStart', [[c[0], c[1] + 40, 1], [b[0], b[1], 2]]); await doigt(p, 'touchMove', [[w[0], w[1], 1], [b[0] + 30, b[1] + 60, 2]]); ok((await st()).tire === 1, 'deux doigts : une seule image se déplace'); await doigt(p, 'touchEnd', []); await p.waitForTimeout(450); s = await st(); ok(s.fini && !s.fautes, 'deux doigts : la première image arrive, l’autre ne compte pas');
    await va(4, 1, 'charger'); c = await centre(p, (await p.evaluate(geste)).t); await doigt(p, 'touchStart', [c]); await doigt(p, 'touchMove', [[c[0] + 60, 200]]); await doigt(p, 'touchMove', [[c[0] + 90, 110]]); await doigt(p, 'touchEnd', []); await p.waitForTimeout(60); s = await st(); ok(!s.fini && !s.fautes && !s.tire, 'lâcher à côté : l’image revient, sans erreur');
    await doigt(p, 'touchStart', [c]); await doigt(p, 'touchMove', [[c[0] + 60, c[1] + 60]]); await doigt(p, 'touchCancel', []); await p.waitForTimeout(60); s = await st(); ok(!s.fini && !s.tire, 'geste interrompu par la tablette : l’image revient'); await touche(p, (await p.evaluate(geste)).t); await p.waitForTimeout(450); ok((await st()).fini, 'et le jeu continue');
    await va(7, 0, 'dialogue'); c = await centre(p, (await p.evaluate(geste)).t); await p.touchscreen.tap(c[0], c[1]); await p.touchscreen.tap(c[0], c[1]); await p.waitForTimeout(80); ok(!(await st()).fautes, 'double toucher dans un dialogue : la réplique suivante n’est pas répondue par accident');
    // à la souris
    await va(4, 1, 'charger'); s = await p.evaluate(geste); c = await centre(p, s.t); w = await centre(p, s.vers); await p.mouse.move(c[0], c[1]); await p.mouse.down(); await p.mouse.move(w[0], w[1], { steps: 5 }); await p.mouse.up(); await p.waitForTimeout(450); ok((await st()).fini, 'glisser à la souris'); await va(4, 1, 'charger'); s = await p.evaluate(geste); await p.click(s.t); await p.waitForTimeout(450); ok((await st()).fini, 'cliquer à la souris'); await va(4, 1, 'charger'); s = await p.evaluate(geste); await p.focus(s.t); await p.keyboard.press('Enter'); await p.waitForTimeout(450); ok((await st()).fini, 'répondre au clavier'); await p.context().close();
  },
  tourne: async function (nav, port) {
    var p = await ouvre(nav, { port: port, nom: 'écran qui tourne', taille: '844x390' }), n = 0; await p.evaluate('window.__emp = ' + empreinte);
    for (var x of [[4, 1], [4, 3], [4, 6], [7, 1], [7, 4], [7, 7], [7, 8]]) { await p.evaluate(function (y) { TrainAllemand.entre(y[0], y[1]); }, x); for (var k = 0; k < 3; k++) { await p.setViewportSize([{ width: 390, height: 844 }, { width: 1180, height: 820 }, { width: 844, height: 390 }][n++ % 3]); await p.waitForTimeout(260); await regarde(p, 'gare ' + (x[1] + 1) + ' à ' + x[0] + ' ans après rotation'); for (var z = 0; z < 6; z++) { var g = await p.evaluate(geste); if (g && g.t) await touche(p, g.t); await p.waitForTimeout(70); } } ok(await gare(p, x[1], {}, {}), 'écran qui tourne : gare ' + (x[1] + 1) + ' à ' + x[0] + ' ans finie'); }
    await touche(p, '[data-v="route"]'); await p.waitForTimeout(100); await p.setViewportSize({ width: 390, height: 844 }); await p.waitForTimeout(300); await regarde(p, 'carte après rotation'); await p.context().close();
  },
  repos: async function (nav, port) {
    var p = await ouvre(nav, { port: port, nom: 'repos', lent: true, voix: ['de-DE', 'fr-FR'] }); async function calme(ou, ms) { await p.waitForTimeout(ms); var n = await p.evaluate(function () { return document.getAnimations().filter(function (a) { return a.playState === 'running'; }).map(function (a) { return a.animationName; }); }); ok(!n.length, 'rien ne bouge au repos : ' + ou + (n.length ? ' (' + n + ')' : '')); }
    await p.evaluate(function () { window.__raf = 0; var r = window.requestAnimationFrame; window.requestAnimationFrame = function (f) { window.__raf++; return r(f); }; }); await calme('accueil', 3200); await touche(p, '#age4'); await calme('carte', 4600); await p.evaluate(function () { TrainAllemand.entre(4, 1); }); await calme('découverte', 2200); await p.evaluate(function () { TrainAllemand.entre(7, 1); }); await calme('découverte 7 ans', 2200); var a = await p.evaluate(function () { return window.__raf; }); await p.waitForTimeout(700); ok(a === await p.evaluate(function () { return window.__raf; }), 'aucune boucle d’animation au repos');
    await p.evaluate(function () { Object.defineProperty(document, 'hidden', { configurable: true, get: function () { return true; } }); document.dispatchEvent(new Event('visibilitychange')); }); ok(await p.evaluate(function () { return document.body.classList.contains('pause'); }), 'onglet caché : tout s’arrête'); await p.context().close();
  },
  voix: async function (nav, port) {
    var p = await ouvre(nav, { port: port, nom: 'sans voix allemande', voix: ['fr-FR', 'en-GB'] }); ok(/Pas de voix allemande/.test(await p.textContent('#voix')), 'sans voix allemande : c’est dit à l’accueil'); await p.evaluate(function () { TrainAllemand.entre(4, 1); }); await gare(p, 1, {}, {}); await p.evaluate(function () { TrainAllemand.entre(7, 5); }); ok(await p.evaluate(function () { return !!document.querySelector('.fiche .pron'); }), 'sans voix allemande : la prononciation est écrite'); await gare(p, 5, {}, {}); var L = await p.evaluate(function () { return window.__dits; }); ok(!L.some(function (x) { return /^de/.test(x[0]); }), 'sans voix allemande : rien d’allemand n’est lu'); langues(L, 'sans voix allemande'); await p.context().close();
    p = await ouvre(nav, { port: port, nom: 'son coupé', voix: ['fr-FR', 'de-DE'] }); await touche(p, '#son'); await p.evaluate(function () { window.__dits.length = 0; TrainAllemand.entre(4, 0); }); ok(await gare(p, 0, {}, {}) && !(await p.evaluate(function () { return window.__dits.length; })), 'son coupé : la gare se joue en silence'); await p.reload(); ok(await p.getAttribute('#son', 'aria-pressed') === 'true', 'son coupé : gardé après rechargement'); await p.context().close();
  },
  memoire: async function (nav, port) {      // un mot manqué revient plus souvent
    var p = await ouvre(nav, { port: port, nom: 'mémoire', avant: function () { localStorage.setItem('petit-train-allemand', '{"fait":{"4":{"lisiere":3}},"mots":{"4":{"igel":{"e":6,"v":3}}}}'); } }), n = await p.evaluate(function () { var c = {}, i; for (i = 0; i < 400; i++) { TrainAllemand.entre(4, 1); TrainAllemand.partie().etapes.forEach(function (e) { if (e.q && e.q.bonne) c[e.q.bonne] = (c[e.q.bonne] || 0) + 1; }); } return c; }), autres = Object.keys(n).filter(function (x) { return x !== 'igel'; }), m = autres.reduce(function (s, x) { return s + n[x]; }, 0) / autres.length; ok(n.igel > 1.6 * m, 'un mot manqué revient plus souvent (' + n.igel + ' fois contre ' + Math.round(m) + ')'); await p.context().close();
  }
};

(async function () {
  var arg = process.argv.slice(2);
  if (!arg.length) {      // tout, en parallèle
    var L = []; TAILLES.forEach(function (t) { [4, 7].forEach(function (a) { ['voix', 'muet'].forEach(function (v) { L.push(['partie', t, a, v]); }); }); }); Object.keys(SCENES).forEach(function (s) { L.push(['scenes', s]); }); var rate = 0, n = 0;
    await Promise.all([0, 1, 2, 3, 4, 5].map(async function () { var x; while ((x = L.shift())) await new Promise(function (f) { var e = cp.spawn(process.execPath, [__filename].concat(x.map(String)), { stdio: ['ignore', 'pipe', 'inherit'] }), s = '', j = x.join(' '); e.stdout.on('data', function (d) { s += d; }); e.on('close', function (c) { n++; if (c) rate++; console.log((c ? '✗ ' : '✓ ') + j + '\n' + s.trimEnd()); f(); }); }); }));
    console.log(rate ? rate + ' essai(s) raté(s) sur ' + n : 'Tout passe : ' + n + ' essais.'); process.exit(rate ? 1 : 0);
  }
  var srv = http.createServer(function (q, r) { var f = decodeURIComponent(q.url.split('?')[0]); if (f.slice(-1) === '/') f += 'index.html'; f = path.join(RACINE, path.normalize(f)); fs.readFile(f, function (e, b) { if (e) { r.writeHead(404); r.end(); } else { r.writeHead(200, { 'content-type': TYPES[f.split('.').pop()] || 'application/octet-stream' }); r.end(b); } }); }); await new Promise(function (f) { srv.listen(0, f); });
  var port = srv.address().port, nav = await require('playwright').chromium.launch(), t0 = Date.now();
  try { if (arg[0] === 'partie') await partie(nav, port, arg[1], +arg[2], arg[3] === 'voix', arg[4] === 'lent'); else for (var s of arg[1] ? [arg[1]] : Object.keys(SCENES)) await SCENES[s](nav, port); } catch (e) { echec(arg.join(' ') + ' : ' + (e.stack || e).toString().slice(0, 500)); }
  console.log('  ' + notes.length + ' contrôles bons, ' + echecs.length + ' échec(s), ' + Math.round((Date.now() - t0) / 1000) + ' s'); if (arg[0] === 'scenes' && !echecs.length) notes.forEach(function (x) { console.log('    ' + x); }); await nav.close(); process.exit(echecs.length ? 1 : 0);
})();
