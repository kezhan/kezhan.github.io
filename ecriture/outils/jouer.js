// Le robot de la case d'écriture et du cahier de belle écriture : de vraies pages, de vrais événements de pointeur, une main fabriquée.
//   node ecriture/outils/jouer.js                 tout, en trois navigateurs à la fois (environ une minute)
//   options : --graine=1   --captures=DOSSIER   --seulement=mots,erreurs,chinois,mains,tailles,cahier,invite,encre
// Il sert lui-même le dépôt. Code de sortie 1 au moindre défaut. La main est fabriquée : aucune vraie main n'a été essayée ici.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path'), { chromium } = require('playwright'), RACINE = path.join(__dirname, '..', '..');
function option(n) { var a = process.argv.filter(function (x) { return x.indexOf('--' + n + '=') === 0; })[0]; return a && a.slice(n.length + 3); }
var GRAINE = +option('graine') || 1, CAPTURES = option('captures'), SEUL = option('seulement') && option('seulement').split(','), soucis = 0, vus = 0;
function ok(v, quoi) { vus++; if (!v) { soucis++; console.log('  ✗ ' + quoi); } return v; }
var TYPES = { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.svg': 'image/svg+xml', '.mp3': 'audio/mpeg', '.webp': 'image/webp', '.jpg': 'image/jpeg' };
var serveur = http.createServer(function (q, r) { var f = path.join(RACINE, decodeURIComponent(q.url.split('?')[0])); if (f.indexOf(RACINE) !== 0) { r.writeHead(403); return r.end(); } if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, function (e, d) { if (e) { r.writeHead(404); return r.end(); } r.writeHead(200, { 'Content-Type': TYPES[path.extname(f)] || 'application/octet-stream' }); r.end(d); }); });
var BASE = '';

// la fausse voix note ce qui est dit, et dans quelle langue
function voix(langues) {
  var V = window.__dit = [], cours = null, file = [];
  function va() { if (cours || !file.length) return; cours = file.shift(); var u = cours; V.push([u.lang, u.text, u.voice ? u.voice.lang : '']); setTimeout(function () { if (cours !== u) return; cours = null; if (u.onend) u.onend(); va(); }, 60 + u.text.length * 6); }
  window.SpeechSynthesisUtterance = function (t) { this.text = t; }; Object.defineProperty(window, 'speechSynthesis', { value: { getVoices: function () { return langues.map(function (l) { return { lang: l, name: l }; }); }, speak: function (u) { file.push(u); va(); }, cancel: function () { file = []; cours = null; window.__coupe = (window.__coupe || 0) + 1; }, addEventListener: function () {}, get speaking() { return !!cours; }, get pending() { return file.length > 0; } } });
}
async function page(nav, o) {
  o = o || {}; var c = await nav.newContext({ viewport: { width: (o.taille || [390, 844])[0], height: (o.taille || [390, 844])[1] }, hasTouch: true, reducedMotion: o.calme ? 'reduce' : 'no-preference', deviceScaleFactor: o.dsf || 1 });
  await c.route(/fonts\.(googleapis|gstatic)/, function (r) { r.abort(); }); await c.addInitScript(voix, o.voix || ['fr-FR', 'de-DE', 'en-GB', 'es-ES', 'zh-CN']);
  c.setDefaultTimeout(7000); var p = await c.newPage(); p.on('pageerror', function (e) { soucis++; console.log('  ✗ erreur de page : ' + e.message); });
  if (o.joueur) { await p.goto(BASE + '/joueurs/'); await p.evaluate(function (a) { var j = Joueurs.creer({ nom: 'Essai', perso: 'renard', age: String(a) }); if (j && j.id) Joueurs.choisir(j.id); }, o.joueur); }
  await p.goto(BASE + (o.url || '/jeu-ecriture/belle.html')); await p.waitForFunction(function () { return window.Ecriture; }); return p;
}
async function demande(p, o) { await p.evaluate(function (o) { window.__r = null; Ecriture.demande(o).then(function (r) { window.__r = r; }); }, o); await prete(p); }
async function prete(p) { await p.waitForFunction(function () { return Ecriture.ouverte() && Ecriture.ouverte().etat().G.w; }); await p.waitForTimeout(o_entree); }
var o_entree = 260;      // l'entrée en scène de la case
// les traits à l'écran d'un texte, avec un petit tremblement ; fait : un changement dans le repère des lettres
function traits(p, quoi) {
  return p.evaluate(function (q) {
    var s = Ecriture.ouverte().etat(), r = document.querySelector('.ecr-encre').getBoundingClientRect(), l; if (s.H) l = s.H.med.slice(s.ti).map(function (m) { return m.map(function (a) { return { x: a[0], y: a[1] }; }); });
    else l = LettresEcrites.pose(q.texte || s.ligne, q.style || s.style).traits.filter(function (t) { return !(q.sansMarques && t.m); }).map(function (t) { return t.pts; }); if (q.marques) l = LettresEcrites.pose(q.texte || s.ligne, s.style).traits.filter(function (t) { return t.m; }).map(function (t) { return t.pts; });
    var a = q.graine || 1; function h() { a = (a * 16807) % 2147483647; return a / 2147483647; } var f1 = h() * 6, f2 = h() * 6, k = q.k || 1;
    return l.map(function (t, j) { var i, o = []; if (q.envers) t = t.slice().reverse(); for (i = 0; i < t.length; i++) o.push([r.left + s.G.ox + (t[i].x * k + 1.8 * Math.sin(i / 4 + f1 + j)) * s.G.k, r.top + s.G.oy + (t[i].y * k + 1.8 * Math.cos(i / 5 + f2)) * s.G.k]); if (o.length < 3) o.push([o[0][0] + 1.5, o[0][1] + 1.5]); return o; });
  }, quoi || {});
}
// vrais : les gestes passent par le navigateur (lent, comme une main) ; sinon, les mêmes événements naissent dans la page. « mains », « chinois » et « encre » sont toujours vrais.
async function trace(p, l) {
  if (!p.vrais) return p.evaluate(function (l) {
    var c = document.querySelector('.ecr-encre'); function f(t, q) { c.dispatchEvent(new PointerEvent(t, { bubbles: true, cancelable: true, clientX: q[0], clientY: q[1], pointerId: 1, pointerType: 'mouse', isPrimary: true, button: t === 'pointermove' ? -1 : 0, buttons: t === 'pointerup' ? 0 : 1, pressure: 0.5 })); }
    l.forEach(function (t) { f('pointerdown', t[0]); for (var i = 1; i < t.length; i++) f('pointermove', t[i]); f('pointerup', t[t.length - 1]); });
  }, l);
  for (var i = 0; i < l.length; i++) { await p.mouse.move(l[i][0][0], l[i][0][1]); await p.mouse.down(); for (var j = 2; j < l[i].length; j += 3) await p.mouse.move(l[i][j][0], l[i][j][1]); var z = l[i][l[i].length - 1]; await p.mouse.move(z[0], z[1]); await p.mouse.up(); }
}
async function ecris(p, quoi) { await trace(p, await traits(p, quoi)); }
async function juge(p) { await p.click('.ecr-ok'); await p.waitForFunction(function () { var o = Ecriture.ouverte(); return !o || o.etat().verdict || !document.querySelector('.ecr-lit'); }); return p.evaluate(function () { var v = Ecriture.ouverte().etat().verdict; return v ? { avis: v.avis, code: v.conseil && v.conseil.code, texte: document.querySelector('.ecr-conseil p').textContent, rond: !!document.querySelector('.ecr-rond'), suite: !document.querySelector('.ecr-suite').hidden } : null; }); }
async function suite(p) { await p.click('.ecr-suite'); await p.waitForTimeout(30); return p.evaluate(function () { return window.__r; }); }
async function fini(p) { await p.waitForFunction(function () { return window.__r; }); return p.evaluate(function () { return window.__r; }); }
async function photo(p, nom) { if (CAPTURES) { fs.mkdirSync(CAPTURES, { recursive: true }); await p.screenshot({ path: path.join(CAPTURES, nom + '.png') }); } }
async function ferme(p) { await p.context().close(); }

var E = {
  // un mot juste dans chaque langue et chaque style : accepté, dit dans sa langue, gardé, payé une seule fois
  mots: async function (nav) {
    var p = await page(nav, { joueur: 9 }), l = [['garçon', 'fr', 'lie'], ['œuf', 'fr', 'script'], ['Straße', 'de', 'script'], ['Mädchen', 'de', 'lie'], ['schéin', 'lb', 'lie'], ['Vëlo', 'lb', 'script'], ['frog', 'en', 'script'], ['el niño', 'es', 'lie'], ['¿Qué?', 'es', 'script']], i, v, r;
    for (i = 0; i < l.length; i++) {
      await demande(p, { mot: l[i][0], langue: l[i][1], style: l[i][2], sens: 'essai' }); await ecris(p, { graine: GRAINE * 31 + i }); v = await juge(p); ok(v && (v.avis === 'bien' || v.avis === 'presque'), l[i].join(' ') + ' : bien écrit, jugé ' + JSON.stringify(v)); if (!v) { await p.click('.ecr-tard'); continue; }
      if (v.suite) { r = await suite(p); ok(r && r.bien && !r.passe && r.etoiles >= 1 && r.traits.length, l[i][0] + ' : résultat ' + JSON.stringify(r && [r.bien, r.etoiles])); } else await p.click('.ecr-tard');
    }
    var d = await p.evaluate(function () { return { dit: __dit, mots: Ecriture.mots(), pages: Ecriture.pages().length, compte: Joueurs.compte(Joueurs.actif().id).lignes.filter(function (x) { return /^Écrit à la main/.test(x.m); }).length }; });
    ok(Object.keys(d.mots).length === l.length && d.pages === l.length, 'mots gardés : ' + Object.keys(d.mots).length + ', pages : ' + d.pages); ok(d.compte === l.length, 'points : ' + d.compte + ' lignes pour ' + l.length + ' mots');
    ok(d.dit.some(function (x) { return x[0] === 'de-DE' && x[1] === 'Straße' && x[2] === 'de-DE'; }) && d.dit.some(function (x) { return x[0] === 'es-ES' && x[1] === 'el niño'; }), 'chaque mot est dit par la voix de sa langue'); ok(!d.dit.some(function (x) { return x[1] === 'schéin'; }), 'sans voix luxembourgeoise, on se tait au lieu de mal dire');
    await demande(p, { mot: 'garçon', langue: 'fr' }); await ecris(p, { graine: 5 }); v = await juge(p); r = await suite(p); ok(r && r.bien && !r.points, 'le même mot ne paie pas deux fois'); await ferme(p);
  },
  // les erreurs : un conseil précis, montré, l'accent s'ajoute sur la même encre, on ne reste jamais bloqué
  erreurs: async function (nav) {
    var p = await page(nav, {}), v, r, i;
    await demande(p, { mot: 'chat', langue: 'fr' }); ok(await p.evaluate(function () { return document.querySelector('.ecr-ok').disabled; }), '« C’est écrit » attend un premier trait'); await ecris(p, { texte: 'chut' }); v = await juge(p); ok(v.avis === 'refaire' || v.avis === 'doute', 'chut au lieu de chat : ' + JSON.stringify(v)); var f0 = v.avis === 'refaire'; ok(v.rond, 'l’erreur est entourée sur l’encre'); await photo(p, 'erreur');
    await ecris(p, {}); v = await juge(p); ok(v.avis === 'bien' || v.avis === 'presque', 'après l’erreur, une page neuve : ' + JSON.stringify(v)); r = await suite(p); ok(r.bien && r.essais === 2 && (r.etoiles < 3 || !f0), 'deux essais : ' + JSON.stringify([r.bien, r.essais, r.etoiles]));
    await demande(p, { mot: 'été', langue: 'fr' }); await ecris(p, { sansMarques: true }); v = await juge(p); ok(v.avis === 'refaire' && /manque/.test(v.texte), 'été sans accents : ' + JSON.stringify(v)); await ecris(p, { marques: true }); v = await juge(p); ok(v.avis === 'bien' || v.avis === 'presque', 'les accents ajoutés sur la même encre : ' + JSON.stringify(v)); await suite(p);
    await demande(p, { mot: 'lune', langue: 'fr' }); for (i = 0; i < 3; i++) { await ecris(p, { texte: 'mots', graine: 3 + i }); v = await juge(p); ok(v.avis !== 'bien' && v.avis !== 'presque', 'mots au lieu de lune : ' + JSON.stringify(v)); } ok(v.suite, 'après trois essais, on peut continuer'); r = await suite(p); ok(r && !r.bien && !r.passe && !r.etoiles, 'continuer sans avoir réussi : ' + JSON.stringify(r && [r.bien, r.passe]));
    await demande(p, { mot: 'lune', langue: 'fr' }); await ecris(p, { envers: true }); i = await p.evaluate(function () { return document.querySelector('.ecr-page').clientHeight; }); v = await juge(p); ok(v.avis !== 'bien', 'tout à l’envers : ' + JSON.stringify(v)); ok(await p.evaluate(function () { return !document.querySelector('.ecr-lettre').hidden; }), 'le conseil montre la lettre'); ok(await p.evaluate(function () { return document.querySelector('.ecr-page').clientHeight; }) === i, 'le conseil ne fait pas bouger la page d’écriture'); await p.click('.ecr-montre'); await p.waitForTimeout(200); ok(await p.evaluate(function () { return !!document.querySelector('.ecr-demo path'); }), 'Montre-moi montre le geste'); await photo(p, 'montre');
    await ecris(p, {}); ok(await p.evaluate(function () { return !document.querySelector('.ecr-demo') && Ecriture.ouverte().etat().traits.length > 0; }), 'écrire arrête la démonstration'); await ecris(p, {}); i = await p.evaluate(function () { return Ecriture.ouverte().etat().traits.length; }); await p.click('.ecr-annule'); ok(await p.evaluate(function () { return Ecriture.ouverte().etat().traits.length; }) === i - 1, 'un trait en moins'); await p.click('.ecr-efface'); ok(await p.evaluate(function () { return !Ecriture.ouverte().etat().traits.length; }), 'Effacer vide la page');
    var e = await p.evaluate(function () { return Ecriture.demande({ mot: 'deux' }).then(function (r) { return r; }); }); ok(e.passe && e.indisponible, 'une seule case à la fois'); await p.evaluate(function () { document.activeElement.blur(); }); await p.keyboard.press('Escape'); r = await fini(p); ok(r.passe && !r.bien, 'Échap, ou « Plus tard » : la promesse est tenue'); ok(await p.evaluate(function () { return !document.querySelector('.ecr') && ![].some.call(document.body.children, function (x) { return x.inert; }); }), 'la page d’avant revient');
    e = await p.evaluate(function () { return Ecriture.demande({ mot: '龘', langue: 'zh' }); }); ok(e.indisponible && e.passe, 'un caractère inconnu ne bloque pas'); e = await p.evaluate(function () { return Ecriture.demande({}); }); ok(e.passe, 'sans mot, rien ne casse');
    await demande(p, { mot: 'chat', langue: 'fr', cache: true }); ok(await p.evaluate(function () { return document.querySelector('.ecr-modele').hidden && document.querySelector('.ecr').textContent.indexOf('chat') < 0; }), 'dictée : le mot ne se voit pas'); await ecris(p, {}); v = await juge(p); ok(v.avis === 'bien' || v.avis === 'presque', 'dictée juste'); await suite(p); await ferme(p);
  },
  // le chinois, trait par trait
  chinois: async function (nav) {
    var p = await page(nav, {}), l, r; p.vrais = true;
    await demande(p, { mot: '你好', langue: 'zh', sens: 'bonjour', pinyin: 'nǐ hǎo' }); l = await traits(p); await trace(p, [l[1]]); ok(await p.evaluate(function () { return Ecriture.ouverte().etat().ti === 0 && /autre trait/.test(document.querySelector('.ecr-conseil p').textContent); }), 'un trait trop tôt est refusé, avec sa raison');
    await trace(p, [l[0].slice().reverse()]); ok(await p.evaluate(function () { return Ecriture.ouverte().etat().ti === 0; }), 'un trait à l’envers est refusé'); await p.waitForTimeout(350); ok(await p.evaluate(function () { return !!document.querySelector('.ecr-ombre'); }), 'après deux erreurs, le trait se montre'); await photo(p, 'chinois');
    await trace(p, l); await p.waitForFunction(function () { return Ecriture.ouverte().etat().li === 1; }); await ecris(p); ok(await p.evaluate(function () { return !document.querySelector('.ecr-suite').hidden; }), 'le dernier trait finit le mot'); r = await suite(p); ok(r && r.bien && r.etoiles === 2, 'chinois : ' + JSON.stringify(r && [r.bien, r.etoiles])); await ferme(p);
  },
  // le doigt, le stylet, la paume : de vrais événements de pointeur fabriqués
  mains: async function (nav) {
    var p = await page(nav, {}), r; p.vrais = true; await demande(p, { mot: 'lune', langue: 'fr', plume: 'plume' });
    var v = await p.evaluate(function () {
      var c = document.querySelector('.ecr-encre'), b = c.getBoundingClientRect(); function f(t, x, y, o) { c.dispatchEvent(new PointerEvent(t, Object.assign({ bubbles: true, cancelable: true, clientX: b.left + x, clientY: b.top + y, pointerId: 7, pointerType: 'pen', pressure: 0.3, width: 1, height: 1 }, o))); } function n() { return Ecriture.ouverte().etat().traits.length; } var s = {}, t;
      f('pointerdown', 60, 60); f('pointermove', 80, 90, { pressure: 0.2 }); f('pointermove', 90, 120, { pressure: 0.2 }); f('pointerdown', 200, 200, { pointerId: 9, pointerType: 'touch', width: 30, height: 30 }); f('pointermove', 100, 150, { pressure: 0.9 }); f('pointermove', 110, 180, { pressure: 0.9 }); f('pointermove', 115, 200, { pressure: 0.9 }); f('pointerup', 115, 200); s.un = n(); t = Ecriture.ouverte().etat().traits[0]; s.fin = t[5]; s.gros = t[t.length - 1];
      f('pointerdown', 40, 40, { pointerId: 10, pointerType: 'touch', width: 30, height: 30 }); f('pointerup', 40, 40, { pointerId: 10, pointerType: 'touch' }); s.apres = n(); return s;
    });
    ok(v.un === 1 && v.apres === 1, 'la paume posée pendant et juste après le stylet n’écrit pas : ' + JSON.stringify(v)); ok(v.gros > v.fin * 1.3, 'la pression du stylet épaissit le trait : ' + JSON.stringify(v)); await p.click('.ecr-tard'); await fini(p);
    await p.waitForTimeout(1600); await demande(p, { mot: 'lune', langue: 'fr' }); var cdp = await p.context().newCDPSession(p), l = await traits(p), i, j, t; for (i = 0; i < l.length; i++) { t = l[i]; await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: t[0][0], y: t[0][1] }] }); for (j = 1; j < t.length; j += 3) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: t[j][0], y: t[j][1] }] }); await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: t[t.length - 1][0], y: t[t.length - 1][1] }] }); await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); }
    v = await juge(p); ok(v.avis === 'bien' || v.avis === 'presque', 'au doigt : ' + JSON.stringify(v)); await suite(p);
    // le gaucher : les outils passent de l'autre côté
    await p.evaluate(function () { var m = JSON.parse(localStorage.getItem('cahier-ecriture') || '{}'); m.main = 'g'; localStorage.setItem('cahier-ecriture', JSON.stringify(m)); }); await p.setViewportSize({ width: 667, height: 375 }); await demande(p, { mot: 'lune', langue: 'fr' });
    ok(await p.evaluate(function () { return document.querySelector('.ecr-outils').getBoundingClientRect().left > document.querySelector('.ecr-page').getBoundingClientRect().right - 2; }), 'gaucher : les outils sont à droite'); ok(await p.evaluate(function () { var f = document.querySelector('.ecr-page').getBoundingClientRect(); return [].every.call(document.querySelectorAll('.ecr-outils .ecr-b'), function (b) { var r = b.getBoundingClientRect(); return !r.width || (r.left >= f.right - 2 && r.right <= innerWidth + 1 && r.top >= 0 && r.bottom <= innerHeight + 1); }); }), 'gaucher : chaque bouton est à côté de la feuille, et dans l’écran'); await photo(p, 'gaucher');
    // tourner l'appareil en plein mot : l'encre reste sur ses lignes
    await ecris(p, {}); await p.setViewportSize({ width: 390, height: 844 }); await p.waitForTimeout(300); v = await juge(p); ok(v.avis === 'bien' || v.avis === 'presque', 'l’appareil tourné en route : ' + JSON.stringify(v)); r = await suite(p); ok(r.bien, 'et le mot compte'); await ferme(p);
  },
  // toutes les tailles : rien ne sort, rien ne se cache, cibles de 44 px, page assez grande
  tailles: async function (nav) {
    var T = [[360, 640], [667, 375], [390, 844], [1024, 768]], i, j, p, O = [{ mot: 'champignon', langue: 'fr', image: '<svg viewBox="0 0 10 10"><rect width="10" height="10"/></svg>', sens: 'un champignon' }, { mot: '¿Dónde está el pan?', langue: 'es', sens: 'Où est le pain ?' }, { mot: 'nuage', langue: 'fr', libre: true, plume: 'pointue', sens: 'Gros en descendant, fin en montant.' }, { mot: '我爱你', langue: 'zh', sens: 'je t’aime', pinyin: 'wǒ ài nǐ' }, { mot: 'Hut', langue: 'de', petit: true, sens: 'le chapeau' }];
    for (i = 0; i < T.length; i++) {
      p = await page(nav, { taille: T[i], calme: true });
      for (j = 0; j < O.length; j++) {
        await demande(p, O[j]); if (j < 2) { await ecris(p, { texte: j ? '' : 'champi' }); await juge(p); } await photo(p, 'taille-' + T[i][0] + '-' + j);
        var m = await p.evaluate(function () {
          var W = innerWidth, H = innerHeight, s = [], bs = [].filter.call(document.querySelectorAll('.ecr button'), function (b) { return b.offsetParent; }), g = document.querySelector('.ecr-page').getBoundingClientRect(), x = Ecriture.ouverte().etat(); bs.forEach(function (b) { var r = b.getBoundingClientRect(), e = document.elementFromPoint(r.left + r.width / 2, r.top + r.height / 2); if (r.width < 43.5 || r.height < 43.5) s.push('petit ' + b.className + ' ' + r.width.toFixed(0) + 'x' + r.height.toFixed(0)); if (r.left < -0.5 || r.top < -0.5 || r.right > W + 0.5 || r.bottom > H + 0.5) s.push('dehors ' + b.className); if (!b.contains(e)) s.push('caché ' + b.className); if (b.scrollWidth > b.clientWidth + 2) s.push('coupé ' + b.className); });
          var q = document.querySelector('.ecr-quoi'); if (q.scrollHeight > q.clientHeight + 3) s.push('bandeau coupé ' + q.scrollHeight + '>' + q.clientHeight); var c = document.querySelector('.ecr-conseil'); if (c.offsetParent && c.scrollHeight > c.clientHeight + 3) s.push('conseil coupé'); return { s: s, page: [Math.round(g.width), Math.round(g.height)], corps: x.H ? 60 : Math.round(100 * x.G.k) };
        });
        ok(!m.s.length, T[i].join('x') + ' ' + O[j].mot + ' : ' + m.s.join(' ; ')); ok(m.page[0] >= 330 && m.page[1] >= 200, T[i].join('x') + ' ' + O[j].mot + ' : page de ' + m.page); ok(m.corps >= 24, T[i].join('x') + ' ' + O[j].mot + ' : petites lettres de ' + m.corps + ' px'); await p.click('.ecr-tard'); await fini(p);
      }
      await ferme(p);
    }
  },
  // le cahier : écrire, garder, comparer, revoir, enlever ; calligraphie et lettrine
  cahier: async function (nav) {
    var p = await page(nav, { joueur: 8, taille: [1024, 768] }), i, n, v, l = ['de', 'lb', 'en', 'es', 'zh', 'fr'];
    await p.waitForSelector('.carte'); for (i = 0; i < l.length; i++) { await p.click('#langues [data-l="' + l[i] + '"]'); n = await p.evaluate(function () { return [document.querySelectorAll('#feuilles .carte').length, document.querySelectorAll('#feuilles .feuille').length, [].filter.call(document.querySelectorAll('#feuilles .ecrit'), function (x) { return !x.firstChild; }).length]; }); ok(n[0] >= 15 && n[1] === 4 && !n[2], l[i] + ' : ' + n); await photo(p, 'cahier-' + l[i]); }
    await p.click('[data-k="0.0"]'); await prete(p); await ecris(p, {}); await juge(p); await p.click('.ecr-suite'); await p.waitForSelector('.carte.faite canvas'); await p.click('[data-k="0.0"]'); await prete(p); await ecris(p, { graine: 9 }); await juge(p); await p.click('.ecr-suite');
    await p.click('[data-k="3.2"]'); await prete(p); ok(await p.evaluate(function () { return Ecriture.ouverte().etat().style === 'lie'; }), 'une phrase, avec son point, reste en attaché'); n = await p.evaluate(function () { return Ecriture.ouverte().etat().n; }); for (i = 0; i < n; i++) { await ecris(p, { graine: 11 + i }); v = await juge(p); ok(v && v.suite, 'phrase, ligne ' + (i + 1) + ' : ' + JSON.stringify(v)); if (v && v.suite) await p.click('.ecr-suite'); await p.waitForTimeout(120); }
    await p.click('[data-o=plumes]'); await p.waitForSelector('#listePlumes .carte'); await p.click('#listePlumes [data-k="0.0"]'); await prete(p); await p.click('.ecr-couleur >> nth=2'); await ecris(p, {}); await p.click('.ecr-plume'); await p.click('.ecr-plume'); await p.click('.ecr-plume'); await p.click('.ecr-plume'); await photo(p, 'plume'); v = await juge(p); ok(v.avis === 'bien', 'calligraphie libre'); await p.click('.ecr-suite');
    await p.click('#alphabet [data-c="M"]'); await p.click('#cadres [data-k="lierre"]'); await prete(p); await ecris(p, {}); await juge(p); await photo(p, 'lettrine'); await p.click('.ecr-suite'); await p.waitForSelector('#cadres .faite canvas');
    await p.click('[data-o=histoires]'); n = await p.evaluate(function () { return document.querySelectorAll('.histoire').length; }); ok(n >= 4, n + ' histoires'); await p.click('[data-h="2"]'); await prete(p); await ecris(p, {}); v = await juge(p); ok(v.suite, 'esperluette : ' + JSON.stringify(v)); if (v.suite) await p.click('.ecr-suite'); else await p.click('.ecr-tard');
    await p.click('[data-o=pages]'); v = await p.evaluate(function () { return { pages: document.querySelectorAll('.page').length, titres: [].map.call(document.querySelectorAll('#mur h2'), function (x) { return x.textContent; }).join(), bilan: document.getElementById('bilan').textContent }; }); ok(v.pages === 5 && v.titres === 'Aujourd’hui', 'mes pages : ' + JSON.stringify(v));
    await p.evaluate(function () { var l = JSON.parse(localStorage.getItem('cahier-ecriture-pages')); l[0].d = '2026-01-01'; Joueurs.ecrire('cahier-ecriture-pages', l); }); await p.reload(); await p.waitForSelector('.carte'); await p.click('[data-o=pages]'); await p.click('.page:has(small:text("première fois"))'); await p.waitForTimeout(300); ok(await p.evaluate(function () { return document.querySelectorAll('#vueToiles canvas').length === 2 && /première fois/.test(document.getElementById('vueToiles').textContent); }), 'la première fois à côté de la dernière'); await photo(p, 'progres');
    await p.click('#oter'); ok(await p.evaluate(function () { return !document.getElementById('vue').hidden; }), 'enlever demande une confirmation'); await p.click('#oter'); ok(await p.evaluate(function () { return document.getElementById('vue').hidden && document.querySelectorAll('.page').length === 4; }), 'une page enlevée'); await ferme(p);
    // une sauvegarde abîmée n'empêche pas d'ouvrir ; tout petit : tout est dit
    p = await page(nav, { joueur: 4 }); await p.evaluate(function () { localStorage.setItem('cahier-ecriture-pages', '[{"m":"x"},null,{"m":"y","tr":[["a",1,2]]}]'); localStorage.setItem('cahier-ecriture-mots', '[1]'); localStorage.setItem('cahier-ecriture-belle', '{"langue":"xx","lettre":9}'); }); await p.reload(); await p.waitForSelector('.carte'); await p.click('[data-o=pages]'); await p.waitForTimeout(200); v = await p.evaluate(function () { return [document.querySelectorAll('.page').length, __dit.map(function (x) { return x[1]; }).join(' | ')]; }); ok(v[0] === 0 && v[1], 'sauvegarde abîmée : ' + v);
    await p.click('[data-o=ecris]'); await p.click('[data-k="0.0"]'); await prete(p); await p.waitForTimeout(400); v = await p.evaluate(function () { return [Ecriture.ouverte().etat().petit, Ecriture.ouverte().etat().guide, __dit.slice(-3).map(function (x) { return x[1]; }).join(' | ')]; }); ok(v[0] && v[1] && /écris/.test(v[2]), 'à 4 ans, le modèle est sur la page et tout est dit : ' + v); await photo(p, 'petit');
    await p.click('.ecr-son'); n = await p.evaluate(function () { return __dit.length; }); await p.waitForTimeout(100); await ecris(p, {}); await juge(p); v = await p.evaluate(function () { return [__dit.length, document.getElementById('son').getAttribute('aria-label')]; }); ok(v[0] === n && v[1] === 'Remettre le son', 'son coupé dans la case : le jeu se tait aussi : ' + v); await ferme(p);
  },
  // l'invitation d'un jeu : une fois sur deux, un mot à la taille de l'enfant, jamais bloquante
  invite: async function (nav) {
    var p = await page(nav, { joueur: 4 }), v; v = await p.evaluate(function () {
      var d = document.createElement('div'); d.id = 'faux'; d.style.cssText = 'position:fixed;left:0;top:200px;z-index:99'; document.body.appendChild(d); sessionStorage.clear(); var o = { langue: 'fr', mots: [{ mot: 'extraordinaire' }, { mot: 'le' }, { mot: 'chat' }] }, r = [], i; for (i = 0; i < 4; i++) { var b = Ecriture.invite(d, o); r.push(b ? b.querySelector('i').textContent : null); } r.push(d.querySelectorAll('.ecr-invite').length); Ecriture.invite(d, null); r.push(d.children.length); Ecriture.invite(d, Object.assign({ toujours: true }, o)); return r;
    }); ok(v[0] && v[2] && !v[1] && !v[3] && v.indexOf('extraordinaire') < 0 && !v[4] && !v[5], 'invitations : ' + JSON.stringify(v)); await p.waitForTimeout(3600); ok(await p.evaluate(function () { return __dit.some(function (x) { return /Touche le crayon/.test(x[1]); }); }), 'à 4 ans, l’invitation est dite');
    await p.click('#faux .ecr-invite'); await prete(p); await ecris(p, {}); v = await juge(p); await p.click('.ecr-suite'); await p.waitForTimeout(80); ok(await p.evaluate(function () { var b = document.querySelector('#faux .ecr-invite'); return b.disabled && /Bien écrit/.test(b.textContent); }), 'le bouton dit que c’est fait : ' + JSON.stringify(v)); await photo(p, 'invite'); await ferme(p);
  },
  // le retard de l'encre : tablette à 2 pixels par point, processeur ralenti quatre fois, 120 points par seconde
  encre: async function (nav) {
    var p = await page(nav, { taille: [1180, 820], dsf: 2 }), cdp = await p.context().newCDPSession(p), T = {}; await cdp.send('Emulation.setCPUThrottlingRate', { rate: 4 });
    for (var plume of ['plume', 'large', 'pinceau']) {
      await demande(p, { mot: 'nuage', langue: 'fr', plume: plume, libre: plume !== 'plume' }); await p.evaluate(function () { var S = window.__s = { d: [], i: [] }, c = document.querySelector('.ecr-encre'), t; window.addEventListener('pointermove', function () { t = performance.now(); }, true); c.addEventListener('pointermove', function (e) { S.d.push(performance.now() - t); S.i.push(performance.now() - e.timeStamp); }); });
      var l = await traits(p), i, j; for (i = 0; i < l.length; i++) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: l[i][0][0], y: l[i][0][1] }] }); var h0 = Date.now(), att; for (j = 1; j < Math.min(150, l[i].length); j++) { att = h0 + j * 1000 / 120 - Date.now(); if (att > 0) await new Promise(function (r) { setTimeout(r, att); }); await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: l[i][j][0], y: l[i][j][1] }] }); } await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); }
      T[plume] = await p.evaluate(function () { function q(l, f) { l = l.slice().sort(function (a, b) { return a - b; }); return +l[Math.floor(f * (l.length - 1))].toFixed(1); } return { n: __s.d.length, trait: [q(__s.d, 0.5), q(__s.d, 0.95)], image: [q(__s.i, 0.5), q(__s.i, 0.95)] }; }); var t0 = await p.evaluate(function () { var t = performance.now(); Juge.mot(Ecriture.ouverte().etat().traits.map(function (t) { var r = [], i; for (i = 0; i < t.length; i += 3) r.push({ x: t[i], y: t[i + 1] }); return r; }), 'nuage'); return Math.round(performance.now() - t); }); T[plume].regard = t0; await p.click('.ecr-tard'); await fini(p);
    }
    Object.keys(T).forEach(function (k) { var t = T[k]; console.log('  encre, ' + k + ' : ' + t.n + ' points, le module dessine en ' + t.trait[0] + ' ms (95 % : ' + t.trait[1] + '), le trait est posé ' + t.image[0] + ' ms après le geste (95 % : ' + t.image[1] + '), attente de l’image comprise ; regard sur le mot ' + t.regard + ' ms'); ok(t.n > 40, k + ' : trop peu de points'); ok(t.trait[1] <= 4, k + ' : encre posée trop tard (' + t.trait[1] + ' ms)'); ok(t.image[0] <= 35, k + ' : l’encre traîne derrière le doigt (' + t.image[0] + ' ms)'); ok(t.regard < 1500, k + ' : regard trop lent'); }); await ferme(p);
  }
};
(async function () {
  var t0 = Date.now(); await new Promise(function (r) { serveur.listen(0, '127.0.0.1', r); }); BASE = 'http://127.0.0.1:' + serveur.address().port; var file = ['cahier', 'erreurs', 'tailles', 'mots', 'mains', 'chinois', 'invite'].filter(function (x) { return !SEUL || SEUL.indexOf(x) >= 0; }), nav = await chromium.launch();
  async function va(x) { var a = soucis, t = Date.now(); try { await E[x](nav); } catch (e) { soucis++; console.log('  ✗ ' + x + ' interrompu : ' + String(e.message).split('\n').slice(0, 3).join(' ') + ' ' + ((e.stack || '').match(/jouer\.js:\d+:\d+/g) || []).join(' ')); } console.log((soucis === a ? '✓ ' : '✗ ') + x + ' (' + Math.round((Date.now() - t) / 1000) + ' s)'); }
  async function ouvrier() { while (file.length) await va(file.shift()); } await Promise.all([ouvrier(), ouvrier(), ouvrier()]); if (!SEUL || SEUL.indexOf('encre') >= 0) await va('encre');      // seul, pour que la mesure soit juste
  await nav.close(); serveur.close(); console.log((soucis ? '✗ ' + soucis + ' souci(s)' : 'Tout est en ordre') + ', ' + vus + ' contrôles, en ' + Math.round((Date.now() - t0) / 1000) + ' s.'); process.exit(soucis ? 1 : 0);
})();
