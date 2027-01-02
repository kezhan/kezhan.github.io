#!/usr/bin/env node
// node outils/jouer.js [--vite] [--captures dossier] [--graines n] [--seul activite] [--taille 390x844d,1366x768] [--scenes] [--marches 0,3]
// Joue vraiment au jeu dans Chromium (Playwright) : toutes les activités des six marches, du premier au dernier défi,
// à la souris et au doigt, aux quatre tailles d'écran (390x844, 844x390, 1024x768 au doigt, 1366x768 à la souris).
// Les gestes sont de vrais gestes : on glisse les olives, les parts, le couteau, la roulette ; un défi sur deux se joue
// en touchant plutôt qu'en glissant. À chaque défi, une erreur volontaire d'abord, puis la bonne réponse.
// Puis les scènes « comme un enfant » : progression sans ?tout, paquets de cartes, rechargement, clavier, pannes.
// À chaque défi : aucune erreur JavaScript, cibles tactiles >= 44 px, rien hors de l'écran, aucun texte coupé.
// Lance son propre serveur statique sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;
var F = require('../donnees.js');

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(path.join(__dirname, '..', '..'));
var CAPTURES = option('captures'), VITE = !!option('vite'), SEUL = option('seul'), GRAINES = +(option('graines') || 2);
var MARCHES = option('marches') ? String(option('marches')).split(',').map(Number) : [0, 1, 2, 3, 4, 5];
var TAILLES = VITE ? [[1024, 768, false]] : [[390, 844, true], [844, 390, true], [1024, 768, true], [1366, 768, false]];
if (option('taille')) TAILLES = String(option('taille')).split(',').map(function (x) { var m = /^(\d+)x(\d+)(d?)$/.exec(x); return [+m[1], +m[2], !!m[3]]; });
var MIN = 44;

var echecs = [], faits = 0;
function ok(vrai, quoi) { faits++; quoi = String(quoi).slice(0, 400); if (!vrai) { echecs.push(quoi); console.log('  ✗ ' + quoi); } return vrai; }
function dit(s) { console.log(s); }

/* ───────── le serveur ───────── */
var TYPES = { html: 'text/html; charset=utf-8', js: 'text/javascript; charset=utf-8', css: 'text/css; charset=utf-8', jpg: 'image/jpeg', png: 'image/png', svg: 'image/svg+xml', json: 'application/json' };
function servir() {
  return new Promise(function (res) {
    var s = http.createServer(function (q, r) {
      var p = decodeURIComponent(q.url.split('?')[0]); if (p.slice(-1) === '/') p += 'index.html';
      var f = path.join(RACINE, p);
      if (f.indexOf(RACINE) !== 0) { r.writeHead(403); r.end(); return; }
      fs.readFile(f, function (e, d) { if (e) { r.writeHead(404); r.end('absent'); return; } r.writeHead(200, { 'Content-Type': TYPES[f.split('.').pop()] || 'application/octet-stream' }); r.end(d); });
    });
    s.listen(0, '127.0.0.1', function () { res(s); });
  });
}

/* ───────── les gestes ───────── */
function Joueur(page, cdp, doigt) { this.page = page; this.cdp = cdp; this.doigt = doigt; }
Joueur.prototype.touche = async function (p) {
  if (this.doigt) await this.page.touchscreen.tap(p.x, p.y); else await this.page.mouse.click(p.x, p.y);
};
Joueur.prototype.glisse = async function (a, b) {
  var i, N = 6;
  if (this.doigt) {
    await this.cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y }] });
    // à la vitesse d'un vrai doigt, et on s'arrête avant de lever : un glisser instantané passe pour un « lancer »,
    // et Chromium avale alors le toucher qui suit
    for (i = 1; i <= N; i++) { await this.cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: a.x + (b.x - a.x) * i / N, y: a.y + (b.y - a.y) * i / N }] }); await this.page.waitForTimeout(25); }
    await this.page.waitForTimeout(110);
    await this.cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  } else {
    await this.page.mouse.move(a.x, a.y); await this.page.mouse.down();
    for (i = 1; i <= N; i++) await this.page.mouse.move(a.x + (b.x - a.x) * i / N, a.y + (b.y - a.y) * i / N);
    await this.page.mouse.up();
  }
  await this.page.waitForTimeout(40);
};
// le milieu d'une zone du dessin (ou d'un élément de la page)
Joueur.prototype.ou = async function (sel, coin) {
  var r = await this.page.evaluate(function (a) {
    var e = document.querySelector(a.sel); if (!e) return null;
    var z = e.matches('[data-id]') ? e.querySelector('.zone') || e : e, b = z.getBoundingClientRect();
    return a.coin ? { x: b.left + 10, y: b.top + 10 } : { x: b.left + b.width / 2, y: b.top + b.height / 2 };
  }, { sel: sel, coin: !!coin });
  if (!r) throw new Error('introuvable : ' + sel);
  return r;
};
Joueur.prototype.z = function (id, coin) { return this.ou('#sv [data-id="' + id + '"]', coin); };
Joueur.prototype.tz = async function (id, coin) { await this.touche(await this.z(id, coin)); await this.page.waitForTimeout(30); };
Joueur.prototype.b = async function (b) { await this.touche(await this.ou('#bas [data-b="' + b + '"]')); await this.page.waitForTimeout(30); };
Joueur.prototype.etat = function () { return this.page.evaluate(function () { var e = window.Fractions.encours; return { d: e.d, S: e.S, ecran: document.body.dataset.ecran, cls: document.querySelector('#texte').className, texte: document.querySelector('#texte').textContent }; }); };
Joueur.prototype.aide = async function (quoi) {            // après une erreur voulue : une aide s'affiche, le défi n'avance pas
  await this.page.waitForTimeout(60);
  await this.page.waitForFunction(function () { return !document.querySelector('#toile').getAnimations().length; }, null, { timeout: 3000 });
  var e = await this.etat();
  ok(e.cls === 'aide' && e.texte.length > 8, quoi + ' : une erreur doit donner une aide (« ' + e.texte + ' », ' + e.cls + ')');
};

/* ───────── les contrôles de chaque écran ───────── */
async function controle(page, ou) {
  var r = await page.evaluate(function (MIN) {
    var W = innerWidth, H = innerHeight, t = [], vis = function (e) { var b = e.getBoundingClientRect(), s = getComputedStyle(e); return b.width > 0 && b.height > 0 && s.visibility !== 'hidden' && s.display !== 'none'; };
    var doc = document.documentElement;
    if (doc.scrollWidth > W + 1 || doc.scrollHeight > H + 1) t.push('la page déborde (' + doc.scrollWidth + 'x' + doc.scrollHeight + ')');
    [].forEach.call(document.querySelectorAll('nav a, nav button, main button, main a, #texte, #toile, #bas, .enseigne, .carton, .fronton, #ou b, .pts'), function (e) {
      if (!vis(e) || e.closest('[hidden]')) return;
      var b = e.getBoundingClientRect(), nom = e.id || e.className || e.tagName;
      if (b.left < -1 || b.top < -1 || b.right > W + 1 || b.bottom > H + 1) t.push(nom + ' sort de l’écran (' + Math.round(b.left) + ',' + Math.round(b.top) + ',' + Math.round(b.right) + ',' + Math.round(b.bottom) + ')');
      if (/^(A|BUTTON)$/.test(e.tagName) && (e.offsetWidth < MIN || e.offsetHeight < MIN)) t.push(nom + ' trop petit : ' + e.offsetWidth + 'x' + e.offsetHeight);      // taille vraie, hors animation
      if (e.scrollWidth > e.clientWidth + 1 || (e.scrollHeight > e.clientHeight + 2 && e.id !== 'toile')) t.push(nom + ' : texte coupé (' + e.scrollWidth + '>' + e.clientWidth + ' ou ' + e.scrollHeight + '>' + e.clientHeight + ') « ' + e.textContent.slice(0, 40) + ' »');
    });
    [].forEach.call(document.querySelectorAll('.plat .nom, .porte .quoi, .porte b, .carton h2, .carton p, .btn span, h1, .enseigne p'), function (e) {
      if (!vis(e) || e.closest('[hidden]')) return;
      var b = e.getBoundingClientRect(), p = e.closest('button, .enseigne, .carton').getBoundingClientRect();
      if (b.left < p.left - 1 || b.right > p.right + 1 || b.top < p.top - 1 || b.bottom > p.bottom + 1) t.push('texte hors de sa boîte : « ' + e.textContent.slice(0, 40) + ' »');
    });
    // les boutons ne se chevauchent pas
    var bs = [].filter.call(document.querySelectorAll('nav a, nav button, main button, main a.btn'), function (e) { return vis(e) && !e.closest('[hidden]'); });
    bs.forEach(function (a, i) { bs.slice(i + 1).forEach(function (b) { var x = a.getBoundingClientRect(), y = b.getBoundingClientRect(); if (Math.min(x.right, y.right) - Math.max(x.left, y.left) > 2 && Math.min(x.bottom, y.bottom) - Math.max(x.top, y.top) > 2 && !a.contains(b) && !b.contains(a)) t.push('boutons qui se chevauchent : ' + (a.id || a.className) + ' / ' + (b.id || b.className)); }); });
    if (document.body.dataset.ecran === 'jeu') {
      var toile = document.querySelector('#toile').getBoundingClientRect(), cons = document.querySelector('#consigne').getBoundingClientRect(), barre = document.querySelector('#barre').getBoundingClientRect();
      if (toile.width < 250 || toile.height < 150) t.push('la table est trop petite : ' + Math.round(toile.width) + 'x' + Math.round(toile.height));
      if (cons.top < barre.bottom - 1) t.push('la consigne passe sous la barre');
      [].forEach.call(document.querySelectorAll('#sv [data-id] > .zone'), function (z) {
        var b = z.getBoundingClientRect(), id = z.parentNode.getAttribute('data-id');
        if (b.width < MIN - 0.5 || b.height < MIN - 0.5) t.push('zone ' + id + ' trop petite : ' + Math.round(b.width) + 'x' + Math.round(b.height));
        if (b.left < toile.left - 3 || b.top < toile.top - 3 || b.right > toile.right + 3 || b.bottom > toile.bottom + 3) t.push('zone ' + id + ' hors de la table (' + Math.round(b.left - toile.left) + ',' + Math.round(b.top - toile.top) + ',' + Math.round(b.right - toile.left) + ',' + Math.round(b.bottom - toile.top) + ' dans ' + Math.round(toile.width) + 'x' + Math.round(toile.height) + ')');
      });
      [].forEach.call(document.querySelectorAll('#sv text, #sv .frac, #sv g[transform], #sv path, #sv circle, #sv svg'), function (z) {
        if (z.closest('.tenu') || z.closest('clipPath')) return;
        var b = z.getBoundingClientRect(); if (!b.width && !b.height) return;
        if (b.left < toile.left - 3 || b.top < toile.top - 3 || b.right > toile.right + 3 || b.bottom > toile.bottom + 3) t.push('dessin coupé par le bord de la table : ' + z.tagName + ' ' + (z.textContent || '').slice(0, 10) + ' (' + Math.round(b.left - toile.left) + ',' + Math.round(b.top - toile.top) + ',' + Math.round(b.right - toile.left) + ',' + Math.round(b.bottom - toile.top) + ')');
      });
    }
    return t.filter(function (x, i) { return t.indexOf(x) === i; }).slice(0, 6);
  }, MIN);
  ok(!r.length, ou + ' : ' + r.join(' ; '));
}

/* ───────── jouer un défi : une erreur voulue, puis la solution, avec de vrais gestes ───────── */
function compte(t, v) { return t.filter(function (x) { return x === v; }).length; }
async function ecris(J, a, b) {
  for (var q of [['haut', a], ['bas', b]]) {
    await J.tz(q[0]);
    var S = (await J.etat()).S;
    for (var i = 0; i < S[q[0]].length; i++) await J.b('eff');
    for (var c of String(q[1])) await J.b('n' + c);
  }
  await J.b('ok');
}
var DOSSIER = null;
async function jouerDefi(J, nom, faute) {
  var e = await J.etat(), d = e.d, S, i, j, k, page = J.page, glisser = d.k % 2 === 0, sol = F.resoudre(d);
  switch (d.type) {
    case 'partage': {
      k = d.amis.length;
      for (i = 0; i < d.total; i++) {
        j = i % k; if (faute && i === d.total - 1) j = (j + 1) % k;        // la dernière va au mauvais ami
        if (glisser) await J.glisse(await J.z('o' + i), await J.z('a' + j));
        else { await J.tz('o' + i); await J.tz('a' + j, true); }
      }
      if (faute) { await J.aide(nom); i = d.total - 1; if (glisser) { await J.tz('o' + i); await J.tz('a' + (i % k), true); } else await J.glisse(await J.z('o' + i), await J.z('a' + (i % k))); }
      break;
    }
    case 'coupe': {
      if (faute) { await J.b('ok'); await J.aide(nom); await page.waitForTimeout(400); }
      var c = await J.z('couteau'), p = await J.z('piste');
      if (glisser) await J.glisse(c, d.sens === 'v' ? { x: p.x, y: c.y } : { x: c.x, y: p.y });
      else if (J.doigt) await J.tz('piste');
      else { await page.focus('#sv [data-id="couteau"]'); for (i = 0; i < 6; i++) { S = (await J.etat()).S; if (S.pos === 3) break; await page.keyboard.press(d.sens === 'v' ? (S.pos < 3 ? 'ArrowRight' : 'ArrowLeft') : (S.pos < 3 ? 'ArrowDown' : 'ArrowUp')); } }
      await J.b('ok');
      break;
    }
    case 'choisir':
      if (faute) { await J.tz('c' + ((d.bon + 1) % d.cartes.length)); await J.aide(nom); }
      await J.tz('c' + d.bon); break;
    case 'juste':
      if (faute) { await J.b(sol.rep ? 'non' : 'oui'); await J.aide(nom); }
      await J.b(sol.rep ? 'oui' : 'non'); break;
    case 'recompose': {
      if (faute && d.plats.length > 1) { await J.glisse(await J.z('m0'), await J.z('p' + (1 - d.pieces[0].plat))); await J.aide(nom); }
      for (i = 0; i < d.pieces.length; i++) { if (glisser || i % 2) await J.glisse(await J.z('m' + i), await J.z('p' + d.pieces[i].plat)); else await J.tz('m' + i); }
      break;
    }
    case 'garnir': {
      if (faute) { await J.b('ok'); await J.aide(nom); }
      for (k of Object.keys(d.modele)) for (i = 0; i < d.modele[k]; i++) { if (glisser) await J.glisse(await J.z('b' + k), await J.z('pizza')); else await J.tz('b' + k); }
      if (faute) {                                   // une de trop : refusé ; on l'enlève en la touchant ou en la sortant de la pizza
        k = d.bols[0]; await J.tz('b' + k); await J.b('ok'); await J.aide(nom);
        S = (await J.etat()).S; i = S.mis.length - 1;
        if (glisser) await J.glisse(await J.z('t' + i), await J.z('b' + k)); else await J.tz('t' + i);
      }
      await J.b('ok'); break;
    }
    case 'servir': {
      if (faute && !d.fixe) {
        var mauvais = d.coupes.filter(function (c) { return (c * d.num) % d.den; })[0];
        await J.b('ok'); await J.aide(nom);                                  // rien de coupé
        if (mauvais) { await J.b('c' + mauvais); await J.tz('p0'); await J.b('ok'); await J.aide(nom); }
      }
      if (!d.fixe) await J.b('c' + sol.n);
      for (i = 0; i < sol.k; i++) { if (glisser) await J.glisse(await J.z('p' + i), await J.z('assiette')); else await J.tz('p' + i); }
      if (faute && sol.k < sol.n) {
        await J.glisse(await J.z('p' + sol.k), await J.z('assiette')); await J.b('ok'); await J.aide(nom);      // une part de trop
        if (glisser) await J.glisse(await J.z('s0'), await J.z('planche')); else await J.tz('s0');
      }
      S = (await J.etat()).S; ok(S.k === sol.k && S.n === sol.n, nom + ' : ' + S.k + '/' + S.n + ' servis au lieu de ' + sol.k + '/' + sol.n);
      await J.b('ok'); break;
    }
    case 'qcm':
      if (faute) { await J.b('q' + ((d.bon + 1) % d.choix.length)); await J.aide(nom); }
      await J.b('q' + d.bon); break;
    case 'ecrire':
      if (faute) { await ecris(J, d.den, d.num + 1); await J.aide(nom); }
      if (faute && !J.doigt) { await J.tz('haut'); await page.keyboard.press('Backspace'); await page.keyboard.press(String(d.num)); await J.tz('bas'); await page.keyboard.press('Backspace'); await page.keyboard.press(String(d.den)); await page.keyboard.press('Enter'); }
      else await ecris(J, d.num, d.den);
      break;
    case 'comparer':
      if (faute) { await J.tz(sol.rep === 'g' ? 'd' : sol.rep === 'd' ? '=' : 'g'); await J.aide(nom); }
      await J.tz(sol.rep); break;
    case 'quantite': {
      if (faute) { await J.b('ok'); await J.aide(nom); }
      var but = d.total * d.num / d.den;
      for (i = 0; i < but; i++) { if (glisser) await J.glisse(await J.z('o' + i), await J.z('pizza')); else await J.tz('o' + i); }
      if (faute) {
        await J.tz('o' + (d.total - 1)); await J.b('ok'); await J.aide(nom);
        if (glisser) await J.glisse(await J.z('o' + (d.total - 1)), await J.z('bol', true)); else await J.tz('o' + (d.total - 1));
      }
      await J.b('ok'); break;
    }
    case 'addition': {
      for (i = 0; i < d.a; i++) { if (glisser) await J.glisse(await J.z('A'), await J.z('plat')); else await J.tz('A'); }
      for (i = 0; i < d.b; i++) { if (!glisser) await J.glisse(await J.z('B'), await J.z('plat')); else await J.tz('B'); }
      if (faute) { await ecris(J, d.a + d.b, 2 * d.den); await J.aide(nom); }
      await ecris(J, d.a + d.b, d.den); break;
    }
    case 'nombre': case 'calcul': {
      var seul = d.type === 'nombre', h = seul ? d.rep : d.num;
      if (faute) { if (seul) { for (k of String(h + 1)) await J.b('n' + k); await J.b('ok'); } else await ecris(J, h + 1, d.den); await J.aide(nom); await controle(page, nom + ' (aide)'); if (DOSSIER) await page.screenshot({ path: path.join(DOSSIER, nom.replace(/\W+/g, '-') + '-aide.png') }); }
      if (!seul) await ecris(J, h, d.den);
      else { for (i = (await J.etat()).S.haut.length; i > 0; i--) await J.b('eff'); if (faute && !J.doigt) { for (k of String(h)) await page.keyboard.press(k); await page.keyboard.press('Enter'); } else { for (k of String(h)) await J.b('n' + k); await J.b('ok'); } }
      break;
    }
    case 'reste': {
      if (faute) { await J.tz('haut'); await J.aide(nom); }
      for (i = 0; i < d.b; i++) { if (glisser) await J.glisse(await J.z('A'), await J.z('B')); else await J.tz('A'); }
      if (faute) { await ecris(J, d.a, d.den); await J.aide(nom); }
      await controle(page, nom + ' (pavé)'); if (DOSSIER) await page.screenshot({ path: path.join(DOSSIER, nom.replace(/\W+/g, '-') + '-pave.png') });
      await ecris(J, d.a - d.b, d.den); break;
    }
    case 'ranger': {
      if (faute) { await J.tz('c' + sol.ordre[1]); await J.aide(nom); if (DOSSIER) await page.screenshot({ path: path.join(DOSSIER, nom.replace(/\W+/g, '-') + '-aide.png') }); }
      for (i = 0; i < sol.ordre.length; i++) await J.tz('c' + sol.ordre[i]);
      break;
    }
    case 'bande': {
      if (faute) { await J.b('ok'); await J.aide(nom); }
      var b = await page.evaluate(function () { var z = document.querySelector('#sv [data-id="piste"] > .zone').getBoundingClientRect(); return { x0: z.left + 10, x1: z.right - 10, y: z.top + z.height / 2 }; });
      var x = b.x0 + sol.pos * (b.x1 - b.x0) / (d.max * d.grad), r = await J.z('roul');
      if (glisser) await J.glisse(r, { x: x, y: r.y + 12 });
      else if (J.doigt) await J.touche({ x: x, y: b.y });
      else { await page.focus('#sv [data-id="roul"]'); for (i = 0; i < sol.pos; i++) await page.keyboard.press('ArrowRight'); }
      await J.b('ok'); break;
    }
  }
}

async function jouerActivite(J, m, i, nom, dossier, suivant) {      // m : la marche
  var page = J.page, a = F.etape(m)[i], k, age = m; DOSSIER = dossier;
  await J.touche(await J.ou('#plats .plat[data-i="' + i + '"]'));
  try { await page.waitForFunction(function () { return document.body.dataset.ecran === 'jeu'; }, null, { timeout: 3000 }); }
  catch (err) {
    ok(false, nom + ' ' + a.id + ' : l’activité ne s’ouvre pas (écran ' + await page.evaluate(function () { return document.body.dataset.ecran + ', ' + [].map.call(document.querySelectorAll('.plat'), function (b) { var r = b.getBoundingClientRect(); return Math.round(r.left) + ',' + Math.round(r.top) + ',' + Math.round(r.width) + 'x' + Math.round(r.height) + (b.disabled ? ' fermé' : ''); }).join(' | '); }) + ')');
    if (dossier) await page.screenshot({ path: path.join(dossier, 'ECHEC-' + nom.replace(/\W+/g, '-') + '-' + age + '-' + a.id + '.png') });
    return false;
  }
  for (k = 0; k < 5; k++) {
    var ici = nom + ' ' + a.id + ' défi ' + (k + 1);
    try {
      await page.waitForFunction(function (k) { var e = window.Fractions.encours; return document.body.dataset.ecran === 'jeu' && e && e.d.k === k && document.querySelector('#texte').className === ''; }, k, { timeout: 8000 });
      await page.waitForTimeout(80);
      await controle(page, ici);
      if (dossier) await page.screenshot({ path: path.join(dossier, nom.replace(/\W+/g, '-') + '-' + age + '-' + (i + 1) + a.id + '-' + (k + 1) + '.png') });
      await jouerDefi(J, ici, k % 2 === 1 || k === 4);
      await page.waitForFunction(function () { return document.querySelector('#texte').className === 'oui' || document.body.dataset.ecran === 'fete'; }, null, { timeout: 3000 });
      if (await page.evaluate(function () { return document.body.dataset.ecran === 'jeu'; })) await controle(page, ici + ' (réussi)');
    } catch (err) {
      var e = await J.etat().catch(function () { return {}; });
      ok(false, ici + ' : ' + String(err.message).split('\n')[0] + ' — ' + JSON.stringify(e.d || {}).slice(0, 200) + ' — ' + JSON.stringify(e.S || {}) + ' « ' + e.texte + ' »');
      if (dossier) await page.screenshot({ path: path.join(dossier, 'ECHEC-' + nom.replace(/\W+/g, '-') + '-' + age + '-' + a.id + '-' + (k + 1) + '.png') });
      return false;
    }
  }
  await page.waitForFunction(function () { return document.body.dataset.ecran === 'fete'; }, null, { timeout: 8000 });
  await page.waitForTimeout(450);       // en vrai la fête arrive 1,5 s après le dernier geste ; juste après un glisser, Chromium avale un toucher
  await controle(page, nom + ' ' + a.id + ' fête');
  if (dossier && (i === 2 || i === F.etape(m).length - 1)) await page.screenshot({ path: path.join(dossier, nom.replace(/\W+/g, '-') + '-' + age + '-' + (i + 1) + a.id + '-fete.png') });
  if (!suivant) await J.touche(await J.ou('#versCarte'));
  return true;
}

async function ouvrir(nav, base, t, requete, avant) {
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, hasTouch: t[2], isMobile: false, deviceScaleFactor: 1, reducedMotion: 'no-preference' });
  var page = await ctx.newPage(), erreurs = [];
  page.on('pageerror', function (e) { erreurs.push('erreur : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error' && !/fonts\.g|net::ERR|Failed to load resource/.test(m.text())) erreurs.push('console : ' + m.text()); });
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.abort(); });
  if (avant) await page.addInitScript(avant);
  await page.goto(base + '/jeu-fractions/index.html' + requete);
  var cdp = await ctx.newCDPSession(page);
  return { ctx: ctx, page: page, erreurs: erreurs, J: new Joueur(page, cdp, t[2]) };
}

async function tout(nav, base) {
  for (var t of TAILLES) {
    for (var g = 0; g < (VITE ? 1 : GRAINES); g++) {
      var nom = t[0] + 'x' + t[1] + (t[2] ? ' doigt' : ' souris') + ' graine ' + (g + 3), dossier = CAPTURES && g === 0 ? CAPTURES : null;
      var o = await ouvrir(nav, base, t, '?tout&presse&graine=' + (g + 3));
      await controle(o.page, nom + ' accueil');
      if (dossier) await o.page.screenshot({ path: path.join(dossier, nom.replace(/\W+/g, '-') + '-accueil.png') });
      for (var m of MARCHES) {
        await o.J.touche(await o.J.ou('#age' + F.ageDe(m))); await o.page.waitForTimeout(60);
        await o.J.touche(await o.J.ou('#marches [data-m="' + m + '"]')); await o.page.waitForTimeout(100);
        ok(await o.page.evaluate(function () { return document.querySelector('.marche.ici').dataset.m + ' ' + document.querySelectorAll('.plat').length; }) === m + ' ' + F.MARCHES[m].length, nom + ' : la marche ' + m + ' s’ouvre');
        await controle(o.page, nom + ' carte ' + m);
        if (dossier) await o.page.screenshot({ path: path.join(dossier, nom.replace(/\W+/g, '-') + '-carte' + m + '.png') });
        for (var i = 0; i < F.MARCHES[m].length; i++) {
          if (SEUL && F.MARCHES[m][i] !== SEUL) continue;
          var bien = await jouerActivite(o.J, m, i, nom, dossier);
          if (!bien) { await o.page.keyboard.press('Escape'); await o.page.waitForTimeout(100); }
        }
        await o.J.touche(await o.J.ou('#maison')); await o.page.waitForTimeout(80);
      }
      ok(!o.erreurs.length, nom + ' : ' + o.erreurs.slice(0, 3).join(' | '));
      await o.ctx.close();
      dit('  ' + nom + ' : joué');
    }
  }
}

/* ───────── comme un enfant : la progression, les paquets, les bêtises, les pannes ───────── */
async function scenes(nav, base) {
  var t = [1366, 768, false], o, e, i, m, age, n;
  // 1. sans ?tout : les activités s'ouvrent une à une, un paquet toutes les trois activités, tout est gardé après rechargement
  o = await ouvrir(nav, base, t, '?presse&graine=11');
  for (m of [0, 1]) {
    age = F.ageDe(m); n = F.MARCHES[m].length;
    await o.J.touche(await o.J.ou('#age' + age));
    e = await o.page.evaluate(function () { return [].map.call(document.querySelectorAll('.plat'), function (b) { return b.disabled; }); });
    ok(!e.some(Boolean), 'progression ' + age + ' : tout est ouvert dès le début (' + e + ')');
    for (i = 0; i < n; i++) {
      if (i === 0) await jouerActivite(o.J, m, 0, 'progression', null, true);
      else {
        await o.J.touche(await o.J.ou('#suivant'));
        await o.page.waitForFunction(function () { return document.body.dataset.ecran === 'jeu'; });
        // on rejoue la suite « à la main » : jouerActivite attend la carte, on y repasse
        await o.page.keyboard.press('Escape'); await o.page.waitForTimeout(80);
        e = await o.page.evaluate(function (i) { var b = document.querySelectorAll('.plat'); return { ici: !b[i].disabled, apres: [].every.call(b, function (x) { return !x.disabled; }), etoiles: document.querySelectorAll('.plat .etoile').length }; }, i);
        ok(e.ici && e.apres && e.etoiles === i, 'progression ' + age + ' : après ' + i + ' activités, tout est ouvert et les étoiles sont justes (' + JSON.stringify(e) + ')');
        await jouerActivite(o.J, m, i, 'progression', null, true);
      }
      var cadeau = await o.page.evaluate(function () { var a = document.querySelector('.cadeau a'); return a ? a.getAttribute('href') : document.querySelector('.cadeau') ? 'sans lien' : ''; });
      if ((i + 1) % 3 === 0) ok(/cartes\/index\.html\?age=/.test(cadeau) && cadeau.slice(-1) === String(age), 'paquet ' + age + ' après ' + (i + 1) + ' activités : lien vers l’album (' + cadeau + ')');
      else ok(!cadeau, 'pas de paquet après ' + (i + 1) + ' activités (' + cadeau + ')');
    }
    var fin = await o.page.evaluate(function () { return document.querySelector('.carton h2').textContent; });
    ok(/Toute la carte/.test(fin) && await o.page.evaluate(function () { return !!document.querySelector('#plusHaut') && !document.querySelector('#suivant'); }), 'marche ' + m + ' finie : « ' + fin + ' », et la suivante est proposée');
    await o.J.touche(await o.J.ou('#versCarte')); await o.J.touche(await o.J.ou('#maison'));
  }
  e = await o.page.evaluate(function () { return { a4: JSON.parse(localStorage.getItem('cartes-album-4') || '{}'), a7: JSON.parse(localStorage.getItem('cartes-album-7') || '{}'), m: JSON.parse(localStorage.getItem('fractions-v1')), t4: document.querySelector('#age4 .ou').textContent, t7: document.querySelector('#age7 .ou').textContent }; });
  ok(e.a4.paquets === 2 && e.a7.paquets === 2, 'albums : 2 paquets à 4 ans, 2 à 7 ans (' + e.a4.paquets + ', ' + e.a7.paquets + ')');
  ok(e.m.fait[4].length === 6 && e.m.fait[7].length === 6 && e.t4 === '6 / 6' && e.t7 === '6 / 37', 'mémoire : tout est noté (' + e.t4 + ', ' + e.t7 + ')');
  await o.page.reload();
  e = await o.page.evaluate(function () { return document.querySelector('#age4 .ou').textContent + ' ' + document.querySelector('#age7 .ou').textContent; });
  ok(e === '6 / 6 6 / 37', 'après rechargement, la progression est gardée (' + e + ')');
  // la marche finie mène à la suivante ; on redescend quand on veut ; rejouer une activité déjà réussie ne redonne pas de paquet
  await o.J.touche(await o.J.ou('#age4'));
  e = await o.page.evaluate(function () { return document.querySelector('.marche.ici').dataset.m + document.querySelectorAll('.marche.faite').length; }); ok(e === '22', 'deux marches finies : on propose la marche 2 (' + e + ')');
  await o.J.touche(await o.J.ou('#marches [data-m="0"]')); await jouerActivite(o.J, 0, 2, 'rejouer', null, true);
  e = await o.page.evaluate(function () { return { c: !!document.querySelector('.cadeau'), p: JSON.parse(localStorage.getItem('cartes-album-4')).paquets }; });
  ok(!e.c && e.p === 2, 'rejouer ne redonne pas de paquet (' + JSON.stringify(e) + ')');
  ok(!o.erreurs.length, 'progression : ' + o.erreurs.slice(0, 3).join(' | '));
  await o.ctx.close(); dit('  progression, paquets, rechargement : joué');

  // 2. les bêtises : touches très rapides, retour en plein défi, son coupé, quatre erreurs au pavé, redimensionnement
  o = await ouvrir(nav, base, [1024, 768, true], '?tout&presse&graine=5');
  await o.J.touche(await o.J.ou('#age7')); await o.J.touche(await o.J.ou('#marches [data-m="2"]'));
  await o.J.touche(await o.J.ou('#plats .plat[data-i="1"]')); await o.page.waitForTimeout(150);
  for (i = 0; i < 12; i++) await o.J.b('q' + (i % 3)).catch(function () {});
  await o.page.waitForTimeout(700);
  await o.J.touche(await o.J.ou('#maison')); await o.page.waitForTimeout(100);
  ok(await o.page.evaluate(function () { return document.body.dataset.ecran === 'carte' && !document.querySelector('.plat .etoile'); }), 'retour en plein défi : on revient à la carte, rien n’est noté');
  await o.J.touche(await o.J.ou('#son'));
  ok(await o.page.evaluate(function () { return JSON.parse(localStorage.getItem('fractions-v1')).muet === true && document.querySelector('#son').getAttribute('aria-pressed') === 'true'; }), 'le son coupé est retenu');
  await o.J.touche(await o.J.ou('#plats .plat[data-i="1"]'));
  await o.page.waitForFunction(function () { return window.Fractions.encours && window.Fractions.encours.d.k === 0 && document.body.dataset.ecran === 'jeu'; });
  await jouerDefi(o.J, 'bêtises', false); await o.page.waitForFunction(function () { return window.Fractions.encours.d.k === 1 && document.querySelector('#texte').className === ''; });
  await jouerDefi(o.J, 'bêtises', false); await o.page.waitForFunction(function () { return window.Fractions.encours.d.k === 2 && document.querySelector('#texte').className === ''; });
  for (i = 0; i < 4; i++) { await ecris(o.J, 9, 9 - i); await o.page.waitForTimeout(60); }
  e = await o.J.etat();
  ok(/La réponse était/.test(e.texte), 'quatre erreurs au pavé : Pipo donne la réponse (« ' + e.texte + ' »)');
  await o.page.waitForFunction(function () { return window.Fractions.encours.d.k === 3 && document.querySelector('#texte').className === ''; }, null, { timeout: 6000 });
  await o.page.setViewportSize({ width: 768, height: 1024 }); await o.page.waitForTimeout(200);
  await controle(o.page, 'après rotation de la tablette (768x1024)');
  await jouerDefi(o.J, 'après rotation', true);
  await o.page.waitForFunction(function () { return window.Fractions.encours.d.k === 4; }, null, { timeout: 6000 });
  ok(!o.erreurs.length, 'bêtises : ' + o.erreurs.slice(0, 3).join(' | '));
  await o.ctx.close(); dit('  bêtises : joué');

  // 3. tout au clavier : Tab, Entrée, flèches (un partage à 4 ans, une bande à 7 ans)
  o = await ouvrir(nav, base, t, '?tout&presse&graine=2');
  await o.page.focus('#age4'); await o.page.keyboard.press('Enter');
  await o.page.focus('.plat[data-i="0"]'); await o.page.keyboard.press('Enter');
  await o.page.waitForFunction(function () { return window.Fractions.encours && document.body.dataset.ecran === 'jeu'; });
  e = await o.J.etat();
  for (i = 0; i < e.d.total; i++) { await o.page.focus('#sv [data-id="o' + i + '"]'); await o.page.keyboard.press('Enter'); await o.page.focus('#sv [data-id="a' + (i % 2) + '"]'); await o.page.keyboard.press(' '); }
  await o.page.waitForFunction(function () { return window.Fractions.encours.d.k === 1; }, null, { timeout: 4000 }).catch(function () { ok(false, 'clavier : le partage ne se joue pas au clavier'); });
  await o.page.keyboard.press('Escape'); await o.page.keyboard.press('Escape');
  ok(await o.page.evaluate(function () { return document.body.dataset.ecran === 'accueil'; }), 'clavier : Échap ramène à la carte puis à l’accueil');
  await o.page.focus('#age7'); await o.page.keyboard.press('Enter'); await o.page.focus('#marches [data-m="3"]'); await o.page.keyboard.press('Enter'); await o.page.focus('.plat[data-i="3"]'); await o.page.keyboard.press('Enter');
  await o.page.waitForFunction(function () { return window.Fractions.encours.d.type === 'bande' && document.body.dataset.ecran === 'jeu'; });
  e = await o.J.etat(); await o.page.focus('#sv [data-id="roul"]');
  for (i = 0; i < F.resoudre(e.d).pos; i++) await o.page.keyboard.press('ArrowRight');
  await o.page.focus('#bas [data-b="ok"]'); await o.page.keyboard.press('Enter');
  await o.page.waitForFunction(function () { return window.Fractions.encours.d.k === 1; }, null, { timeout: 4000 }).catch(function () { ok(false, 'clavier : la bande ne se joue pas au clavier'); });
  ok(!o.erreurs.length, 'clavier : ' + o.erreurs.slice(0, 3).join(' | '));
  await o.ctx.close(); dit('  clavier : joué');

  // 4. les pannes : mémoire interdite, pas de paquet.js, pas de voix, pas de son, sauvegarde abîmée, moins de mouvement
  var pannes = [
    ['mémoire interdite', function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); }],
    ['sans voix ni son', function () { delete window.speechSynthesis; Object.defineProperty(window, 'speechSynthesis', { value: undefined }); window.AudioContext = undefined; window.webkitAudioContext = undefined; }],
    ['sauvegarde abîmée', function () { try { localStorage.setItem('fractions-v1', '{"fait":{"4":["partage","partage","rien",7],"7":"oups"},"paquets":[1],"muet":"non"}'); } catch (e) { /* rien */ } }],
    ['sauvegarde illisible', function () { try { localStorage.setItem('fractions-v1', '{{{'); } catch (e) { /* rien */ } }]
  ];
  for (var p of pannes) {
    o = await ouvrir(nav, base, t, '?presse&graine=4', p[1]);
    if (p[0] === 'sans voix ni son') await o.page.route(/paquet\.js/, function (r) { r.abort(); });
    await o.J.touche(await o.J.ou('#age4'));
    for (i = 0; i < 3; i++) { if (i) await o.J.touche(await o.J.ou('#suivant')), await o.page.keyboard.press('Escape'), await o.page.waitForTimeout(60); await jouerActivite(o.J, 0, i, p[0], null, true); }
    ok(await o.page.evaluate(function () { return !!document.querySelector('.cadeau'); }), p[0] + ' : la fête des trois activités s’affiche quand même');
    ok(!o.erreurs.length, p[0] + ' : ' + o.erreurs.slice(0, 3).join(' | '));
    await o.ctx.close();
  }
  o = await ouvrir(nav, base, t, '?presse&graine=4', pannes[2][1]);
  ok(await o.page.evaluate(function () { return document.querySelector('#age4 .ou').textContent + '|' + document.querySelector('#age7 .ou').textContent; }) === '1 / 6|0 / 37', 'sauvegarde abîmée : on ne garde que le vrai');
  await o.ctx.close(); dit('  pannes : joué');
}

(async function () {
  if (CAPTURES) fs.mkdirSync(CAPTURES, { recursive: true });
  var serveur = await servir(), base = 'http://127.0.0.1:' + serveur.address().port, nav = await chromium.launch();
  try {
    if (!option('scenes')) await tout(nav, base);
    if (!VITE && !SEUL && !option('taille') || option('scenes')) await scenes(nav, base);
  } catch (e) { ok(false, 'arrêt inattendu : ' + (e.stack || e)); }
  await nav.close(); serveur.close();
  dit('\n' + faits + ' contrôles, ' + echecs.length + ' échec' + (echecs.length > 1 ? 's' : ''));
  if (echecs.length) { dit(echecs.slice(0, 40).map(function (x) { return ' - ' + x; }).join('\n')); process.exit(1); }
})();
