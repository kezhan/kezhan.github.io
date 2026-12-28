/* La mise en page du cahier, question après question, dans toutes les classes :
 *   - un mot à trait d'union (« a-t-on », « est-il ») ne se coupe jamais en fin de ligne, et la voix dit la même chose qu'avant
 *     (un nombre écrit en cinq mots ou plus ne tiendrait pas sur un téléphone : lui seul peut se couper, et un nombre montré seul, en grand, dès trois mots) ;
 *   - les écrans à clavier (des cases à remplir, une opération posée, un nombre) sont au milieu de leur place : rien de collé à un bord quand il y a du vide de l'autre côté.
 *   node jeu-programme/outils/mise-en-page.js   [--classe=fr-cm1-maths] [--ligne=pbduree] [--tirages=2]
 * Chaque classe a sa page ; trois pages à la fois. */
'use strict';
var fs = require('fs'), path = require('path'), TOUS = require('../../outils-jeux/tous.js'), DIR = path.join(__dirname, '..');
function opt(n, d) { var a = process.argv.filter(function (x) { return x.indexOf('--' + n + '=') === 0; })[0]; return a ? a.split('=')[1] : d; }
var TAILLES = [[1024, 768], [360, 640], [390, 844], [667, 375]], TIRAGES = +opt('tirages', 2), CLASSE = opt('classe', ''), LIGNE = opt('ligne', '');

// dans la page : toutes les lignes de la classe, et ce qui ne va pas
function regarde(o) {
  var maux = [], n = 0, traits = 0;
  function visible(e) { return e.getClientRects().length && getComputedStyle(e).visibility !== 'hidden'; }
  function coupes(racine, ou) {
    var w = document.createTreeWalker(racine, NodeFilter.SHOW_TEXT), t, m, re, r, d, R;
    while ((t = w.nextNode())) {
      if (!/[A-Za-zÀ-ÿ]-/.test(t.data) || !visible(t.parentNode)) continue; re = /[A-Za-zÀ-ÿœŒ]-\u2060?[A-Za-zÀ-ÿœŒ]/g;
      while ((m = re.exec(t.data))) { traits++; R = document.createRange(); R.setStart(t, m.index); R.setEnd(t, m.index + 1); r = R.getBoundingClientRect(); R.setStart(t, m.index + m[0].length - 1); R.setEnd(t, m.index + m[0].length); d = R.getBoundingClientRect(); var mot = /[A-Za-zÀ-ÿœŒ\u2060-]*$/.exec(t.data.slice(0, m.index + 1))[0] + /^[A-Za-zÀ-ÿœŒ\u2060-]*/.exec(t.data.slice(m.index + 1))[0]; if (r.height && d.top > r.top + r.height / 2 && mot.split('-').length < (/\S \S/.test(t.data) ? 5 : 3)) maux.push(ou + ' : « ' + t.data.slice(Math.max(0, m.index - 12), m.index + 14).replace(/\u2060/g, '') + ' » se coupe sur le trait d’union'); re.lastIndex = m.index + m[0].length - 1; }
    }
  }
  function centre(ou) {
    var z = document.querySelector('#scene .reponse'), Z = z.getBoundingClientRect(), g = 1e9, d = -1e9; if (!Z.width || !z.querySelector('.touches')) return;
    [].forEach.call(z.querySelectorAll('*'), function (e) { if (e.children.length && !/^(svg|TABLE|BUTTON)$/i.test(e.tagName) || e.closest('svg') && e.tagName.toLowerCase() !== 'svg' || !visible(e)) return; var r = e.getBoundingClientRect(); if (!r.width || !r.height) return; g = Math.min(g, r.left); d = Math.max(d, r.right); });
    if (g > d) return; var a = g - Z.left, b = Z.right - d; if (Math.abs(a - b) > Math.max(24, Z.width * 0.06)) maux.push(ou + ' : la réponse n’est pas au milieu (' + Math.round(a) + ' px à gauche, ' + Math.round(b) + ' px à droite)');
  }
  Cahier.lignes().forEach(function (l) {
    if (o.ligne && l.id !== o.ligne) return;
    for (var i = 0; i < o.tirages; i++) { Cahier.commencer(l.cle); if (i) Cahier.passer(i % 5); n++; var ou = l.cle + ' à ' + innerWidth + 'x' + innerHeight; coupes(document.getElementById('jeu'), ou); if (!document.querySelector('.main')) centre(ou); }
  });
  return { maux: maux.filter(function (m, i) { return maux.indexOf(m) === i; }), n: n, traits: traits };
}
// dans la page : les consignes qui ont un trait d'union, serrées à toutes les largeurs
function serre(o) {
  var maux = [], n = 0, vus = {}, dit = document.getElementById('dit');
  Cahier.lignes().forEach(function (l) { for (var i = 0; i < o.tirages; i++) { Cahier.commencer(l.cle); if (!/[A-Za-zÀ-ÿ]-/.test(dit.textContent) || vus[l.cle]) continue; vus[l.cle] = 1;
    for (var w = 120; w <= 380; w += 4) { dit.style.width = w + 'px'; var t = dit.firstChild, re = /[A-Za-zÀ-ÿœŒ]-\u2060?[A-Za-zÀ-ÿœŒ]/g, m, R = document.createRange(), a, b; while ((m = re.exec(t.data))) { n++; R.setStart(t, m.index); R.setEnd(t, m.index + 1); a = R.getBoundingClientRect(); R.setStart(t, m.index + m[0].length - 1); R.setEnd(t, m.index + m[0].length); b = R.getBoundingClientRect(); if (b.top > a.top + a.height / 2) maux.push(l.cle + ' : « ' + t.data.replace(/\u2060/g, '') + ' » se coupe sur un trait d’union à ' + w + ' px'); re.lastIndex = m.index + m[0].length - 1; } } dit.style.width = '';
  } }); return { maux: maux.filter(function (m) { var c = m.split(' : ')[0]; return maux.filter(function (x) { return x.split(' : ')[0] === c; })[0] === m; }), n: n };
}
// la voix : ce qu'elle dit de la consigne affichée (le bouton « Répéter ») ne garde aucun signe caché
function voix(o) {
  var dites = []; window.SpeechSynthesisUtterance = function (t) { this.text = t; }; Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: { speak: function (u) { dites.push(u.text); }, cancel: function () { }, getVoices: function () { return []; }, addEventListener: function () { } } });
  Cahier.memo.muet = false; var n = 0; Cahier.lignes().forEach(function (l) { Cahier.commencer(l.cle); if (!/-/.test(document.getElementById('dit').textContent)) return; n++; document.getElementById('redire').click(); }); return { dites: dites.filter(function (t) { return /\u2060/.test(t); }).slice(0, 3), n: n, total: dites.length };
}

(async function () {
  var s = await TOUS.serveur(), base = 'http://127.0.0.1:' + s.address().port, nav = await require('playwright').chromium.launch(), echecs = [], total = 0, traits = 0, t0 = Date.now();
  var classes = fs.readdirSync(path.join(DIR, 'programmes')).map(function (f) { return f.replace(/\.js$/, ''); }).filter(function (c) { return !CLASSE || c === CLASSE; }), file = classes.slice();
  async function ouvrier() {
    var c; while ((c = file.shift())) {
      var p = await nav.newPage({ viewport: { width: 1024, height: 768 } }); p.on('pageerror', function (e) { echecs.push(c + ' : ' + e.message); }); await p.goto(base + '/jeu-programme/?presse&classe=' + c); await p.waitForFunction(function () { return window.Cahier; }); await p.evaluate(function () { return document.fonts.ready; });
      for (var i = 0; i < TAILLES.length; i++) { await p.setViewportSize({ width: TAILLES[i][0], height: TAILLES[i][1] }); var r = await p.evaluate(regarde, { tirages: TIRAGES, ligne: LIGNE }); total += r.n; traits += r.traits; echecs = echecs.concat(r.maux); }
      if (!LIGNE) { await p.setViewportSize({ width: 390, height: 844 }); var x = await p.evaluate(serre, { tirages: 4 }); traits += x.n; echecs = echecs.concat(x.maux); var v = await p.evaluate(voix); if (v.dites.length) echecs.push(c + ' : la voix lit un signe caché : ' + JSON.stringify(v.dites)); if (v.n && !v.total) echecs.push(c + ' : la voix n’a rien dit'); }
      await p.close();
    }
  }
  await Promise.all([ouvrier(), ouvrier(), ouvrier()]); await nav.close(); s.close();
  if (!LIGNE && !CLASSE && traits < 100) echecs.push('trop peu de traits d’union regardés (' + traits + ')');
  console.log(total + ' questions, ' + traits + ' traits d’union regardés, ' + Math.round((Date.now() - t0) / 1000) + ' s'); if (echecs.length) { console.log(echecs.length + ' échec(s) :\n  ' + echecs.join('\n  ')); process.exit(1); } console.log('Tout est bon.');
})();
