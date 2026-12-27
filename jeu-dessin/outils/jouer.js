// Joue réellement « J'apprends à dessiner » dans Chromium (Playwright), avec de vrais contacts tactiles un peu tremblés :
// toutes les leçons des trois séries jusqu'au bout, une erreur volontaire à chaque genre d'étape, à quatre tailles d'écran, puis des
// épreuves (rotation en plein trait, paume, deux doigts, stylet, sauvegarde abîmée, interdite ou pleine, mouvement réduit, repos…).
//   (depuis la racine du site)  python3 -m http.server 8811 &
//   node jeu-dessin/outils/jouer.js [dossier des captures]     options : --taille=390x844  --age=4  --epreuve=1 (à 5)  --sans-epreuves  --sans-parcours  --trois
// Tout d'un coup, c'est long : lancer les tailles, les âges et les épreuves en parallèle (voir outils/tout.sh).
// POLICES=dossier : sert Baloo 2 depuis ce dossier (b.css et ses fichiers) pour des captures fidèles sans réseau.
'use strict';
var fs = require('fs'), path = require('path'), chromium = require('playwright').chromium;
var URL_JEU = process.env.JEU_URL || 'http://localhost:8811/jeu-dessin/', POL = process.env.POLICES || '';
var args = process.argv.slice(2), dossier = args.filter(function (a) { return a[0] !== '-'; })[0] || '', TAILLES = [[1180, 820], [820, 1180], [844, 390], [390, 844]];
var une = (args.filter(function (a) { return /^--taille=/.test(a); })[0] || '').slice(9); if (une) TAILLES = [une.split('x').map(Number)];
var AGE = +((args.filter(function (a) { return /^--age=/.test(a); })[0] || '').slice(6)) || 0, EP = +((args.filter(function (a) { return /^--epreuve=/.test(a); })[0] || '').slice(10)) || 0;
var soucis = [], graine = 11; function hasard() { graine = (graine * 16807) % 2147483647; return graine / 2147483647; }
function souci(t) { if (soucis.indexOf(t) < 0) { soucis.push(t); console.error('  !! ' + t); } }
function verifie(v, t) { if (!v) souci(t); else console.log('  ok ' + t); }
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }

async function ouvrir(nav, o) {
  o = o || {}; var ctx = await nav.newContext({ viewport: { width: o.w || 1180, height: o.h || 820 }, deviceScaleFactor: o.dpr || 1, hasTouch: true, reducedMotion: o.calme ? 'reduce' : 'no-preference', acceptDownloads: true });
  var p = await ctx.newPage(); p.erreurs = [];
  p.on('pageerror', function (e) { p.erreurs.push('exception : ' + e.message); }); p.on('console', function (m) { if (m.type() === 'error' && !/Failed to load resource|net::ERR/i.test(m.text())) p.erreurs.push('console : ' + m.text()); });
  p.dehors = []; p.on('request', function (r) { if (!/^(http:\/\/localhost|data:|blob:|https:\/\/fonts\.)/.test(r.url())) p.dehors.push(r.url()); });
  await ctx.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { if (!POL) return r.abort(); var u = r.request().url(); r.fulfill({ path: path.join(POL, /css2/.test(u) ? 'b.css' : path.basename(u)), contentType: /css2/.test(u) ? 'text/css' : 'font/woff2', headers: { 'access-control-allow-origin': '*' } }).catch(function () { }); });
  if (o.sansPaquet) await ctx.route(/cartes\/paquet\.js/, function (r) { r.abort(); });
  if (o.avant) await p.addInitScript(o.avant, o.arg);
  await p.goto(URL_JEU, { waitUntil: 'load' }); await pause(200); p.cdp = await ctx.newCDPSession(p); return p;
}
async function fermer(p, ou) { p.erreurs.forEach(function (e) { souci(ou + ' : ' + e); }); p.dehors.forEach(function (e) { souci(ou + ' : requête externe ' + e); }); await p.context().close(); }
function doigt(p, type, pts) { return p.cdp.send('Input.dispatchTouchEvent', { type: type, touchPoints: pts.map(function (q) { return { x: q[0], y: q[1], id: q[2] || 0, radiusX: q[3] || 8, radiusY: q[3] || 8 }; }) }); }
async function ecran(p, pts) { var r = await p.evaluate(function () { var b = document.getElementById('vif').getBoundingClientRect(); return [b.left, b.top, b.width / 1000]; }); return pts.map(function (q) { return [r[0] + q[0] * r[2], r[1] + q[1] * r[2]]; }); }
function tremble(pts, force) {           // une main d'enfant : le trait dévie doucement, tremble un peu, et n'est pas tout à fait à sa place
  var a = hasard() * 6, b = hasard() * 6, dx = (hasard() - 0.5) * force, dy = (hasard() - 0.5) * force; return pts.map(function (q, i) { return [q[0] + dx + force * 0.5 * Math.sin(i / 7 + a) + (hasard() - 0.5) * force * 0.45, q[1] + dy + force * 0.5 * Math.cos(i / 6 + b) + (hasard() - 0.5) * force * 0.45]; });
}
async function trace(p, monde, garde) { var e = await ecran(p, monde), i; await doigt(p, 'touchStart', [e[0]]); for (i = 1; i < e.length; i += 6) await Promise.all(e.slice(i, i + 6).map(function (q) { return doigt(p, 'touchMove', [q]); })); if (!garde) await doigt(p, 'touchEnd', []); return e; }
async function touche(p, sel) { await p.locator(sel).first().tap({ timeout: 4000 }); }
function etat(p) {
  return p.evaluate(function () {
    var A = __atelier, S = A.S(); if (!S) return { mode: A.mode() }; var et = S.lecon.etapes[S.e], q = et.q || 'trace';
    return { mode: A.mode(), phase: S.phase, e: S.e, q: q, essais: S.essais, n: S.J.pieces.length, garde: Object.keys(S.garde).length, classe: et.classe, x: et.x, y: et.y, id: S.lecon.id, aide: document.getElementById('aide').hidden ? '' : document.getElementById('aide').textContent,
      bon: q === 'touche' && S.phase === 'dessin' ? et.bon(S.J) : null, clair: q === 'ombre' ? et.clair(S.J).filter(function (z) { return z[0] > 0; }).filter(function (_, i, l) { return i % Math.ceil(l.length / 12) === 0; }) : [], hach: q === 'ombre' && S.phase === 'dessin' ? et.hachures(S.J) : null, reste: S.phase === 'dessin' && (q === 'trace' || q === 'motif') ? A.restantes().map(function (x) { return x.c.pt ? [x.c.pt] : x.c.p; }) : [] };
  });
}
async function inspecter(p, ou) {        // ce qu'un œil verrait : débordement, bouton hors écran ou trop petit, texte coupé
  var l = await p.evaluate(function () {
    var r = [], W = innerWidth, H = innerHeight, d = document.documentElement; if (d.scrollWidth > W + 1) r.push('la page déborde en largeur'); if (document.body.dataset.ecran === 'atelier' && d.scrollHeight > H + 1) r.push('la page de l’atelier défile');
    document.querySelectorAll('button, a').forEach(function (e) { if (!e.getClientRects().length) return; var b = e.getBoundingClientRect(), n = e.id || e.className || e.textContent; if (b.width < 43.5 || b.height < 43.5) r.push('trop petit : ' + n + ' ' + Math.round(b.width) + 'x' + Math.round(b.height)); if (b.left < -1 || b.right > W + 1) r.push('hors écran en largeur : ' + n); if (document.body.dataset.ecran === 'atelier' && (b.top < -1 || b.bottom > H + 1)) r.push('hors écran : ' + n + ' (bas ' + Math.round(b.bottom) + ' sur ' + H + ')'); if (e.scrollWidth > e.clientWidth + 2) r.push('texte coupé : ' + n); });
    ['consigne', 'aide', 'compte'].forEach(function (i) { var e = document.getElementById(i); if (e.getClientRects().length && (e.scrollWidth > e.clientWidth + 2 || e.getBoundingClientRect().bottom > H)) r.push('texte coupé : ' + i); });
    if (document.body.dataset.ecran === 'atelier') { var f = document.getElementById('feuille').getBoundingClientRect(); if (f.left < 0 || f.top < 0 || f.right > W + 1 || f.bottom > H + 1) r.push('la feuille sort de l’écran'); ['barre', 'haut', 'bas'].forEach(function (i) { Array.prototype.forEach.call(document.getElementById(i).children, function (e) { if (!e.getClientRects().length || e.className === 'vide') return; var b = e.getBoundingClientRect(); if (b.right > f.left + 1 && b.left < f.right - 1 && b.bottom > f.top + 1 && b.top < f.bottom - 1) r.push((e.id || e.className) + ' passe sur la feuille'); }); }); var c = document.getElementById('bas'); if (c.scrollHeight > c.clientHeight + 2) r.push('le panneau défile de ' + (c.scrollHeight - c.clientHeight) + ' px'); }
    return r;
  }); l.forEach(function (x) { souci(ou + ' : ' + x); });
}
async function photo(p, nom) { if (dossier) await p.screenshot({ path: path.join(dossier, nom + '.png') }); }

async function jouerLecon(p, age, i, o) {
  if (await p.evaluate(function () { return __atelier.vie(); })) souci('leçon ' + i + ' : l’animation d’avant tourne encore sur la feuille');
  o = o || {}; var garde = 0, vus = {}, s, m = age === 4 ? 26 : 17, coince = 0, avant = '';
  while (garde++ < 90) {
    s = await etat(p); if (s.phase !== 'dessin') break; var cle = s.e + '-' + s.n; coince = cle === avant ? coince + 1 : 0; avant = cle; if (coince > 3) { souci('leçon ' + s.id + ' étape ' + s.e + ' : bloquée (' + s.aide + ')'); return; }
    if (o.rate && !vus[s.q]) {           // une erreur volontaire à la première étape de chaque genre
      vus[s.q] = 1;
      if (s.q === 'trace') await trace(p, tremble(tortille(s.reste[0]), 10)); else if (s.q === 'touche') await trace(p, [[30, 30], [30, 31]]); else if (s.q === 'motif') await trace(p, [[s.x, s.y - 40], [s.x, s.y], [s.x, s.y + 40]].concat(s.classe === 'trait' ? [[s.x + 40, s.y + 30], [s.x + 40, s.y - 30], [s.x, s.y - 40]] : [])); else await trace(p, s.clair.length ? s.clair : [[360, 330], [420, 290], [380, 350], [450, 300]]);
      await pause(60); var z = await etat(p); if (!(z.essais > s.essais) || !z.aide) souci('leçon ' + s.id + ' (' + s.q + ') : le tracé raté n’a pas déclenché d’aide');
      if (o.nom) { await pause(750); await photo(p, o.nom + '-aide-' + s.q); await inspecter(p, o.nom + ' aide'); } continue;
    }
    if (s.q === 'touche') await trace(p, [s.bon, [s.bon[0] + 3, s.bon[1] + 2]]);
    else if (s.q === 'ombre') { var h = [], T = require('../moteur.js'); s.hach.forEach(function (a, k) { h = h.concat(k % 2 ? a.slice().reverse() : a); }); await trace(p, tremble(T.reech(h, 14), 12)); }
    else { var c = s.reste[0], f = m * Math.min(1, taille(c) / 130 + 0.25); await trace(p, c.length < 2 ? tremble([c[0], [c[0][0] + 4, c[0][1] + 3]], 14) : tremble(c, f)); }
    if (o.nom && s.e === o.photo) { await pause(150); await photo(p, o.nom + '-etape' + s.e); await inspecter(p, o.nom + ' étape ' + s.e); o.photo = -1; }
  }
  s = await etat(p); if (s.phase === 'couleur') { await pause(80); if (o.nom) { await photo(p, o.nom + '-couleurs'); await inspecter(p, o.nom + ' couleurs'); } if (await p.locator('.pot').count() > 2) await p.locator('.pot').nth(i % 3).tap(); await touche(p, '#vie'); }
  s = await etat(p); if (s.mode !== 'fin') souci('leçon ' + i + ' à ' + age + ' ans : pas de fin (' + s.phase + ', étape ' + s.e + ')');
  if (o.nom) { await pause(1000); await photo(p, o.nom + '-fin'); await inspecter(p, o.nom + ' fin'); }
}
function taille(c) { var a = 1e9, b = -1e9, d = 1e9, e = -1e9; c.forEach(function (q) { a = Math.min(a, q[0]); b = Math.max(b, q[0]); d = Math.min(d, q[1]); e = Math.max(e, q[1]); }); return Math.max(b - a, e - d); }
function tortille(c) { var r = [], i, y0 = c[0][1] > 400 ? 90 : 620; for (i = 0; i < 60; i++) r.push([300 + 260 * Math.abs(Math.sin(i * 0.7)), y0 + 70 * Math.sin(i * 1.9)]); return r; }

// la série 9 n'a pas de porte à elle : on arrive par la porte 7, une fois la série 7 finie
async function porte(p, a) {
  if (a === 9) { await p.evaluate(function () { var m = JSON.parse(localStorage.getItem('atelier-du-peintre-1') || '{"son":true,"faits":{}}'); m.faits[7] = {}; Lecons[7].forEach(function (l) { m.faits[7][l.id] = 1; }); localStorage.setItem('atelier-du-peintre-1', JSON.stringify(m)); }); await p.reload(); await pause(300); }
  await touche(p, '.age[data-age="' + Math.min(a, 7) + '"]'); if (a === 9) { await pause(100); await touche(p, '#plusDifficile'); }
}
function paquets(p, a) { return p.evaluate(function (a) { return (JSON.parse(localStorage.getItem('cartes-album-' + a) || '{}').paquets) || 0; }, Math.min(a, 7)); }

// un même sujet, trois façons : on entre par la première, « Le même, en plus fourni » mène à la troisième, puis on revient à sa série
async function troisFacons(nav, w, h) {
  var nom = w + 'x' + h, p = await ouvrir(nav, { w: w, h: h }), sujet, i, l; await porte(p, 7); await pause(200); await inspecter(p, nom + ' carte trois'); await photo(p, 'trois-' + nom + '-carte');
  verifie(await p.locator('#trois .facon:enabled').count() === 12, nom + ' : les douze dessins sont ouverts');
  for (sujet = 0; sujet < 4; sujet++) {
    await touche(p, '#trois li:nth-child(' + (sujet + 1) + ') .facon');
    for (i = 0; i < 3; i++) { l = (await etat(p)).id; await jouerLecon(p, [4, 7, 9][i], sujet * 3 + i, { rate: i === 1, nom: 'trois-' + nom + '-' + l, photo: 2 + i }); await inspecter(p, nom + ' ' + l); if (i < 2) await touche(p, '#suivante'); }
    await touche(p, '#versCarte'); await pause(200); verifie(await p.evaluate(function () { return document.body.dataset.serie; }) === '7', nom + ' : retour à la série du joueur');
  }
  verifie(await p.locator('.facon.faite').count() === 12, nom + ' : les douze sont faits'); await photo(p, 'trois-' + nom + '-finie'); await fermer(p, nom);
}

async function parcours(nav, w, h) {
  var cumul = 0, nom = w + 'x' + h, p = await ouvrir(nav, { w: w, h: h }), age, i, ids; console.log('parcours ' + nom); await pause(1400); await photo(p, nom + '-accueil'); await inspecter(p, nom + ' accueil');
  for (age of [4, 7, 9]) {
    if (AGE && age !== AGE) continue; await porte(p, age); var deja = await paquets(p, age); await pause(150); if (age === 4) await photo(p, nom + '-carte'); await inspecter(p, nom + ' carte'); ids = await p.evaluate(function (a) { return Lecons[a].filter(function (l) { return !l.trois; }).map(function (l) { return l.id; }); }, age); verifie(await p.locator('.lecon:enabled:not(.facon)').count() === ids.length, nom + ' : toutes les leçons sont ouvertes');
    await touche(p, '.lecon[data-id="' + ids[0] + '"]');
    for (i = 0; i < ids.length; i++) { var t0 = Date.now(); await jouerLecon(p, age, i, { rate: true, nom: nom + '-' + age + '-' + ids[i], photo: 1 + i % 3 }); console.log('  ' + age + ' ans ' + ids[i] + ' ' + (Date.now() - t0) + ' ms'); if (i + 1 < ids.length) await touche(p, '#suivante'); }
    await touche(p, '#versCarte'); await pause(250); await photo(p, nom + '-carte-finie-' + age); var faits = await p.locator('.lecon.faite:not(.facon)').count(); verifie(faits === ids.length, nom + ' : ' + faits + ' leçons réussies à ' + age + ' ans');
    await touche(p, '#versGalerie'); await pause(250); await photo(p, nom + '-galerie-' + age); await inspecter(p, nom + ' galerie'); verifie(await p.locator('.tableau').count() === (cumul += ids.length), nom + ' : galerie complète à ' + age + ' ans');
    await p.locator('.tableau').nth(2).tap(); await pause(700); await photo(p, nom + '-vue-' + age); await inspecter(p, nom + ' vue'); await touche(p, '#maison');
    var n = await paquets(p, age) - deja; verifie(n === ids.length, nom + ' : ' + n + ' paquets, un par leçon');
    var octets = await p.evaluate(function (a) { return localStorage.getItem('atelier-du-peintre-dessins-' + a).length; }, age); console.log('  dessins gardés : ' + octets + ' caractères');
    if (age === 7) { await touche(p, '#lecons .lecon'); await jouerLecon(p, 7, 0, {}); verifie(await p.locator('#paquet').count() === 0, nom + ' : une leçon refaite ne redonne pas de paquet'); cumul++; await touche(p, '#maison'); }
    await touche(p, '#maison');
  }
  if (AGE === 4) return fermer(p, nom);
  await touche(p, '.age[data-age="7"]'); await touche(p, '#versLibre'); await pause(200); await dessinLibre(p); await photo(p, nom + '-libre'); await inspecter(p, nom + ' libre'); await fermer(p, nom);
}
function arc(cx, cy, rx, ry, a, b, n) { var r = [], i; for (i = 0; i <= n; i++) { var t = a + (b - a) * i / n; r.push([cx + rx * Math.cos(t), cy + ry * Math.sin(t)]); } return r; }
async function dessinLibre(p) {
  async function outil(o, c, t) { await touche(p, '#o-' + o); if (c) await touche(p, '.teinte[data-h="' + c + '"]'); if (o === 'gomme') await touche(p, '#o-gomme'); await touche(p, '.taille[data-t="' + t + '"]'); }
  await outil('pinceau', '#3f8fdc', 2); for (var i = 0; i < 3; i++) await trace(p, arc(500, 640 + i * 55, 440, 26, Math.PI, 3 * Math.PI, 8).slice(0, 1).concat([...Array(26)].map(function (_, k) { return [60 + k * 35, 620 + i * 60 + 22 * Math.sin(k * 0.8 + i)]; })));
  await outil('pinceau', '#ffc83d', 2); await trace(p, arc(780, 190, 70, 70, 0, 7, 24)); await outil('craie', '#ff8f3d', 1); for (i = 0; i < 9; i++) await trace(p, [[780 + 110 * Math.cos(i * 0.7), 190 + 110 * Math.sin(i * 0.7)], [780 + 140 * Math.cos(i * 0.7), 190 + 140 * Math.sin(i * 0.7)], [780 + 165 * Math.cos(i * 0.7), 190 + 165 * Math.sin(i * 0.7)]]);
  await outil('pinceau', '#e2473c', 1); await trace(p, arc(380, 470, 170, 100, 0, Math.PI, 26)); await trace(p, [[210, 470], [300, 468], [400, 472], [550, 470]]); await outil('crayon', '#2b2140', 1); await trace(p, [[380, 465], [382, 380], [379, 300], [380, 180]]); await outil('craie', '#5aae4c', 2); await trace(p, [[400, 200], [460, 270], [540, 370], [540, 420], [470, 422], [400, 420], [400, 330], [440, 320], [470, 390], [420, 390]]);
}

async function epreuves(nav) {
  var p, s, a, b, e; console.log('épreuves');
  if (!EP || EP === 1) {
  p = await ouvrir(nav, { w: 820, h: 1180 }); await touche(p, '.age[data-age="4"]'); await touche(p, '#lecons .lecon'); await pause(200); s = await etat(p); await trace(p, s.reste[0].slice(0, 30), true); await p.setViewportSize({ width: 1180, height: 820 }); await pause(250); e = await ecran(p, s.reste[0].slice(30)); for (a of e) await doigt(p, 'touchMove', [a]); await doigt(p, 'touchEnd', []); await pause(80); b = await etat(p); verifie(b.n === 1 && b.e === 1, 'rotation en plein trait : le rond est accepté'); await photo(p, 'epreuve-rotation'); await inspecter(p, 'après rotation');
  // rotation avec trait interrompu par le système
  s = await etat(p); await trace(p, s.reste[0].slice(0, 30), true); await doigt(p, 'touchCancel', []); await pause(60); b = await etat(p); verifie(b.essais === 0 && b.garde === 1, 'trait interrompu par le système : morceau gardé, aucune erreur comptée'); await trace(p, s.reste[0].slice(27)); await pause(60); b = await etat(p); verifie(b.e === 2, 'on reprend le trait et l’étape est finie');
  // annuler
  await touche(p, '#annule'); b = await etat(p); verifie(b.e === 1 && b.n === 1, 'annuler revient au rond précédent');
  // paume et deux doigts
  s = await etat(p); e = await ecran(p, s.reste[0]); await doigt(p, 'touchStart', [[e[0][0], e[0][1], 0, 60]]); await doigt(p, 'touchMove', [[e[20][0], e[20][1], 0, 60]]); await doigt(p, 'touchEnd', []); b = await etat(p); verifie(b.essais === 0 && b.garde === 0, 'une paume ne dessine pas');
  await doigt(p, 'touchStart', [[e[0][0], e[0][1], 0]]); for (a = 1; a < e.length; a++) await doigt(p, 'touchMove', a > 20 ? [[e[a][0], e[a][1], 0], [e[0][0] + 200, e[0][1] + 200 + (a % 5), 1]] : [[e[a][0], e[a][1], 0]]); await doigt(p, 'touchEnd', []); await pause(60); b = await etat(p); verifie(b.e === 2, 'un deuxième doigt posé pendant le trait est ignoré');
  await touche(p, '#annule'); await doigt(p, 'touchStart', [[e[0][0] + 150, e[0][1] + 200, 1]]); await pause(300); for (a = 0; a < e.length; a++) await doigt(p, a ? 'touchMove' : 'touchStart', [[e[0][0] + 150, e[0][1] + 200, 1], [e[a][0], e[a][1], 2]]); await doigt(p, 'touchEnd', []); await pause(60); b = await etat(p); verifie(b.e === 2 && b.essais === 0, 'une main posée immobile laisse dessiner l’autre doigt');
  // tapotements : jamais une faute, et on montre le geste
  await touche(p, '#annule'); e = await ecran(p, [[500, 600]]); for (a = 0; a < 3; a++) { await doigt(p, 'touchStart', [e[0]]); await doigt(p, 'touchEnd', []); } b = await etat(p); verifie(b.essais === 0 && b.aide, 'trois tapotements : pas de faute, une consigne claire');
  // six ratés de suite : Fusain trace avec l'enfant
  s = await etat(p); for (a = 0; a < 6; a++) await trace(p, tortille(s.reste[0])); await pause(60); b = await etat(p); verifie(b.n > s.n, 'après cinq ratés, Fusain trace le morceau et la leçon continue');
  await fermer(p, 'gestes');
  // souris, en partant d'ailleurs et dans l'autre sens
  p = await ouvrir(nav, {}); await p.click('.age[data-age="7"]'); await p.click('#lecons .lecon'); s = await etat(p); e = await ecran(p, s.reste[0].slice(30).concat(s.reste[0].slice(0, 32)).reverse()); await p.mouse.move(e[0][0], e[0][1]); await p.mouse.down(); for (a of e) await p.mouse.move(a[0], a[1]); await p.mouse.up(); b = await etat(p); verifie(b.e === 1, 'à la souris, dans l’autre sens et d’un autre départ');
  // stylet : la paume posée juste après ne compte pas
  await p.evaluate(function () { var v = document.getElementById('vif'), r = v.getBoundingClientRect(), k = r.width / 1000, A = __atelier; function ev(t, x, y, o) { v.dispatchEvent(new PointerEvent(t, Object.assign({ clientX: r.left + x * k, clientY: r.top + y * k, bubbles: true, cancelable: true, pressure: 0.7 }, o))); } var c = A.restantes()[0].c.p, st = { pointerId: 9, pointerType: 'pen' }; ev('pointerdown', 700, 700, { pointerId: 5, pointerType: 'touch', width: 20, height: 20 }); ev('pointerdown', c[0][0], c[0][1], st); c.forEach(function (q) { ev('pointermove', q[0], q[1], st); }); ev('pointerup', c[0][0], c[0][1], st); ev('pointerdown', 600, 700, { pointerId: 6, pointerType: 'touch', width: 20, height: 20 }); ev('pointermove', 700, 300, { pointerId: 6, pointerType: 'touch', width: 20, height: 20 }); ev('pointerup', 700, 300, { pointerId: 6, pointerType: 'touch' }); });
  b = await etat(p); verifie(b.e === 2 && b.essais === 0, 'le stylet l’emporte sur la main posée'); await fermer(p, 'souris et stylet');
  }
  if (!EP || EP === 2) {   // feuille libre
  p = await ouvrir(nav, {}); await touche(p, '.age[data-age="4"]'); await touche(p, '#versLibre'); await pause(150); await dessinLibre(p); a = await p.evaluate(function () { return __atelier.F.n; }); await photo(p, 'epreuve-libre');
  var encre = function () { return p.evaluate(function () { var c = document.getElementById('vif'), d = c.getContext('2d').getImageData(0, 0, c.width, c.height).data, n = 0, i, h = 0; for (i = 3; i < d.length; i += 4) if (d[i] > 40) { n++; h = (h * 31 + d[i - 3] + i) % 1000003; } return [n, h]; }); };
  var i0 = await encre(); for (b = 0; b < 4; b++) await touche(p, '#defait'); var i1 = await encre(); for (b = 0; b < 4; b++) await touche(p, '#refait'); var i2 = await encre(); verifie(i1[0] < i0[0] && Math.abs(i2[0] - i0[0]) < 40, 'annuler puis refaire rend le même dessin (' + i0[0] + ', ' + i1[0] + ', ' + i2[0] + ')');
  await touche(p, '#o-gomme'); await trace(p, [[100, 640], [400, 650], [700, 640]]); i1 = await encre(); verifie(i1[0] < i2[0], 'la gomme efface'); await touche(p, '#defait'); await trace(p, [...Array(120)].map(function (_, k) { return [500 + 300 * Math.sin(k), 400 + 200 * Math.cos(k * 1.7)]; })); verifie(await p.locator('#aide').isHidden(), 'un gribouillage est accepté tel quel sur la feuille libre');
  await touche(p, '#garde'); await pause(100); var dl = p.waitForEvent('download'); await touche(p, '#enregistre'); dl = await dl; b = await dl.path(); verifie(fs.statSync(b).size > 20000 && /\.png$/.test(dl.suggestedFilename()), 'l’image est enregistrée : ' + dl.suggestedFilename() + ', ' + fs.statSync(b).size + ' octets'); if (dossier) fs.copyFileSync(b, path.join(dossier, 'image-enregistree.png'));
  await touche(p, '#papier'); await pause(100); await photo(p, 'epreuve-ardoise'); await touche(p, '#papier'); await touche(p, '#neuve'); i1 = await encre(); await touche(p, '#defait'); i2 = await encre(); verifie(i1[0] === 0 && i2[0] > 1000, 'nouvelle feuille, puis retour à l’ancienne'); await pause(1000); await p.reload(); await pause(200); await touche(p, '.age[data-age="4"]'); await touche(p, '#versLibre'); await pause(150); i1 = await encre(); verifie(Math.abs(i1[0] - i2[0]) < i2[0] * 0.03, 'après rechargement, la feuille est toujours là (' + i2[0] + ', ' + i1[0] + ')');
  await touche(p, '#maison'); await touche(p, '#versGalerie'); await pause(100); await touche(p, '.tableau'); await pause(900); await photo(p, 'epreuve-revoir'); await touche(p, '#ote'); await touche(p, '#ote'); await pause(100); verifie(await p.locator('.tableau').count() === 0, 'décrocher demande confirmation puis retire le dessin'); await fermer(p, 'feuille libre');
  }
  if (!EP || EP === 3) {   // sauvegardes abîmées, interdites, pleines ; sans voix, sans son, sans paquet
  var cas = { 'sauvegarde abîmée 1': function () { localStorage.setItem('atelier-du-peintre-1', '{"faits":{"4":[1],"7":"x"},"son":0}'); localStorage.setItem('atelier-du-peintre-dessins-4', '[null,{"i":"a","l":"chat","p":[[99,0,["zz"]]]},{"i":"b","l":"libre","s":[["gomme","rouge",7,"0"]]},{"i":"c","l":"rien","p":[]},{"i":"d","l":"chat","p":[[0,0,["\u00e9\u00e9\u00e9\u00e9"]]]},4]'); localStorage.setItem('atelier-du-peintre-feuille', '{"s":[["constructor","#ffffff",1,"00000"]]}'); }, 'sauvegarde abîmée 2': function () { ['atelier-du-peintre-1', 'atelier-du-peintre-dessins-4', 'atelier-du-peintre-feuille', 'cartes-album-4'].forEach(function (k) { localStorage.setItem(k, '{{{'); }); },
    'stockage interdit': function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); }, 'stockage plein': function () { Storage.prototype.setItem = function () { throw new DOMException('plein', 'QuotaExceededError'); }; }, 'ni voix ni son': function () { delete window.speechSynthesis; Object.defineProperty(window, 'speechSynthesis', { value: undefined }); window.AudioContext = window.webkitAudioContext = undefined; } };
  for (a in cas) { p = await ouvrir(nav, { avant: cas[a], sansPaquet: a === 'ni voix ni son' }); await touche(p, '.age[data-age="4"]'); await touche(p, '#lecons .lecon'); await jouerLecon(p, 4, 0, {}); s = await etat(p); if (a === 'stockage plein') await photo(p, 'epreuve-plein'); await touche(p, '#galer'); await pause(100); b = await p.locator('.tableau').count(); verifie(s.mode === 'fin' && b === 1, a + ' : la leçon va au bout, le dessin est visible'); await touche(p, '#maison'); await touche(p, '#versLibre'); await trace(p, [[200, 200], [300, 300], [400, 200]]); await touche(p, '#garde'); await touche(p, '#maison'); await fermer(p, a); }
  }
  if (!EP || EP === 4) {   // mouvement réduit : toutes les leçons vont au bout, l'aide se voit
  p = await ouvrir(nav, { calme: true }); for (a of [4, 7, 9]) { if (AGE && a !== AGE) continue; await porte(p, a); await touche(p, '#lecons .lecon'); var N = { 4: 15, 7: 13, 9: 10 }[a]; for (b = 0; b < N; b++) { await jouerLecon(p, a, b, { rate: b % 3 === 0 }); if (b < N - 1) await touche(p, '#suivante'); } if (a === 4) await photo(p, 'epreuve-calme'); verifie(await p.evaluate(function () { return __atelier.vie() === 0; }), 'mouvement réduit, ' + a + ' ans : leçons finies, rien ne bouge sans qu’on le demande'); await touche(p, '#maison'); await touche(p, '#maison'); } await fermer(p, 'mouvement réduit');
  }
  if (!EP || EP === 6) {   // une idée à transformer, le dessin libre qui prend vie, la galerie de toutes les séries
  p = await ouvrir(nav, { w: 390, h: 844 }); await touche(p, '.age[data-age="4"]'); await touche(p, '#versLibre'); await pause(150); await touche(p, '#idee'); a = await p.evaluate(function () { return __atelier.F.n; }); await touche(p, '#idee'); b = await p.evaluate(function () { return __atelier.F.traits.slice(0, __atelier.F.n).filter(function (x) { return !x.idee; }).length; }); verifie(a > 0 && b === 0, 'une idée remplace l’autre'); await pause(200); await photo(p, 'epreuve-idee'); await inspecter(p, 'idée');
  await trace(p, [[300, 650], [420, 700], [560, 700], [690, 650]]); await touche(p, '#idee'); b = await p.evaluate(function () { return __atelier.F.traits.some(function (x) { return x.o === 'vide'; }); }); verifie(b, 'une idée ne détruit pas un dessin commencé'); await trace(p, [[300, 650], [420, 700], [560, 700], [690, 650]]);
  await touche(p, '#vie'); await pause(9500); await photo(p, 'epreuve-vie1'); await pause(500); await photo(p, 'epreuve-vie2'); await inspecter(p, 'dessin vivant'); verifie(await p.evaluate(function () { return __atelier.V().libre && __atelier.V().bal > 0; }), 'le dessin libre danse'); await touche(p, '#continue'); verifie((await etat(p)).mode === 'libre', 'on continue son dessin');
  await touche(p, '#maison'); await touche(p, '#plusDifficile'); await touche(p, '#versGalerie'); await pause(200); verifie(await p.locator('.tableau').count() === 1, 'la galerie garde les dessins des autres séries'); await touche(p, '.tableau'); await touche(p, '#ote'); await touche(p, '#ote'); await pause(100); verifie(await p.locator('.tableau').count() === 0, 'et les décroche'); await fermer(p, 'idées');
  }
  if (!EP || EP === 5) {   // au repos, plus rien ne tourne
  p = await ouvrir(nav, { avant: function () { var r = window.requestAnimationFrame; window.__img = 0; window.requestAnimationFrame = function (f) { window.__img++; return r.call(window, f); }; } }); var repos = async function (nom, ms) { await pause(ms); var x = await p.evaluate(function () { window.__img = 0; return 0; }); await pause(1200); x = await p.evaluate(function () { return window.__img + document.getAnimations().filter(function (q) { return q.playState === 'running'; }).length; }); verifie(x === 0, 'au repos (' + nom + ') : aucune animation'); };
  await repos('accueil', 1800); await touche(p, '.age[data-age="4"]'); await repos('leçons', 200); await touche(p, '#lecons .lecon'); await repos('leçon', 5000); await jouerLecon(p, 4, 0, {}); await pause(500); a = await p.evaluate(function () { window.__img = 0; return new Promise(function (r) { setTimeout(function () { r(window.__img); }, 1000); }); }); verifie(a > 20, 'le dessin fini s’anime (' + a + ' images en une seconde)'); await repos('dessin fini, après vingt secondes', 21000); await fermer(p, 'repos');
  // le retard du trait : temps passé dans la page pour chaque déplacement, processeur ralenti six fois
  p = await ouvrir(nav, { dpr: 2 }); await touche(p, '.age[data-age="7"]'); await touche(p, '#versLibre'); await p.cdp.send('Emulation.setCPUThrottlingRate', { rate: 6 }); await p.evaluate(function () { var v = document.getElementById('vif'); window.__d = []; var t; window.addEventListener('pointermove', function () { t = performance.now(); }, true); window.addEventListener('pointermove', function () { window.__d.push(performance.now() - t); }); }); for (a = 0; a < 6; a++) await trace(p, arc(500, 400, 100 + a * 45, 100 + a * 40, 0, 6.2, 90)); a = await p.evaluate(function () { __d.sort(function (x, y) { return x - y; }); return [__d.length, __d[Math.floor(__d.length / 2)], __d[Math.floor(__d.length * 0.95)]]; }); verifie(a[2] < 8, 'tracer coûte ' + a[1].toFixed(1) + ' ms (médiane), ' + a[2].toFixed(1) + ' ms (95 %) par déplacement, processeur ralenti six fois'); await fermer(p, 'fluidité');
  }
}
(async function () {
  if (dossier) fs.mkdirSync(dossier, { recursive: true }); var nav = await chromium.launch(), i;
  try { if (args.indexOf('--trois') >= 0) { for (i = 0; i < TAILLES.length; i++) await troisFacons(nav, TAILLES[i][0], TAILLES[i][1]); args.push('--sans-parcours', '--sans-epreuves'); } if (args.indexOf('--sans-parcours') < 0) for (i = 0; i < TAILLES.length; i++) await parcours(nav, TAILLES[i][0], TAILLES[i][1]); if (args.indexOf('--sans-epreuves') < 0) await epreuves(nav); } catch (e) { souci('arrêt : ' + e.stack); }
  await nav.close(); console.log(soucis.length ? soucis.length + ' souci(s)' : 'Tout va bien.'); process.exit(soucis.length ? 1 : 0);
})();
