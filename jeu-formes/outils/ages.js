// Les cinq âges d'essai pour outils-jeux/ages.js : des défis joués en entier, au doigt, avec des erreurs voulues.
// Pour les grands défis, le robot refait la réponse à partir du texte et de la figure (repondre.js) : il ne lit jamais la solution.
'use strict';
var R = require('./repondre.js'), X = require('../grands.js'), M = require('../mesures.js'), cdp = new WeakMap();
async function doigt(J, x0, y0, x1, y1) {
  var c = cdp.get(J.page); if (!c) { c = await J.page.context().newCDPSession(J.page); cdp.set(J.page, c); }
  function pt(x, y) { return [{ x: Math.round(x), y: Math.round(y), id: 1 }]; }
  await c.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: pt(x0, y0) });
  for (var i = 1; i <= 6; i++) await c.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: pt(x0 + (x1 - x0) * i / 6, y0 + (y1 - y0) * i / 6) });
  await c.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
}
async function tape(J, sel) { await J.page.locator(sel).first().tap({ force: true }); await J.pause(80); }
function libre(J) { return J.attendre(function () { return !window.Atelier.etat.bloque || window.Atelier.etat.fini; }, null, 'la pièce est posée'); }
// où prendre la pièce i, et où est la place voulue (« faux » : une place qui n'est pas la sienne)
function chemin(J, i, faux) {
  return J.eval(function (a) {
    var E = Atelier.etat, G = Geo, p = E.pieces[a[0]], rang = E.defi.guide ? 0 : E.pieces.filter(function (q, j) { return j < a[0] && !q.donnee && q.cle === p.cle; }).length, s = E.slots.filter(function (s) { return !s.occupe && (s.cle === p.cle) !== a[1]; })[a[1] ? 0 : rang]; if (!s || p.fige || p.ok) return null;
    var c = G.recentrer(s.pts, s.c), t = 0; if (!a[1] && !p.rond) while (t < 8 && !G.memesSommets(G.poser(p.pts, p.tours + t, p.envers), c, 0.02)) t += E.defi.pas;
    return { x0: E.O.x + p.x * E.u, y0: E.O.y + p.y * E.u, x1: E.O.x + s.c[0] * E.u, y1: E.O.y + s.c[1] * E.u, tours: t / E.defi.pas, envers: t >= 8 };
  }, [i, !!faux]);
}
async function pieces(J, nom, erreur) {
  await J.attendre(function () { return Atelier.etat.pret && Atelier.etat.pieces.length; }, null, 'les pièces'); await J.pause(500); await J.controle(nom);
  var n = await J.eval(function () { return Atelier.etat.pieces.length; }), i, c, k; if (J.age === 3) J.verifie(n === 2, 'deux pièces à trois ans, pas ' + n);
  if (erreur) { c = await chemin(J, 0, true); await doigt(J, c.x0, c.y0, c.x1, c.y1); await J.pause(500); var t = await J.eval(function () { return document.querySelector('#consigne').className + ' ' + document.querySelector('#texte').textContent; }); J.verifie(/^alerte .{12}/.test(t), 'pas d’aide après une erreur (' + nom + ') : ' + t); if (J.age <= 5) { var d = await J.dit(); J.verifie(t.indexOf(d[d.length - 1].slice(0, 12)) >= 0, 'l’aide se dit'); } await J.controle(nom + ' aide'); await J.pause(700); }
  for (i = 0; i < n; i++) for (k = 0; k < 3; k++) {
    await libre(J); await J.pause(500); c = await chemin(J, i); if (!c) break;
    if (c.envers) { await J.page.touchscreen.tap(c.x0, c.y0); await J.pause(300); await tape(J, '#retourner'); await J.pause(500); c = await chemin(J, i); }
    for (; c.tours > 0; c.tours--) { await J.page.touchscreen.tap(c.x0, c.y0); await J.pause(300); var z = await chemin(J, i); c.x0 = z.x0; c.y0 = z.y0; }
    await doigt(J, c.x0, c.y0, c.x1, c.y1); await J.pause(600);
  }
}
async function question(J, q) { await J.attendre(function (q) { return Atelier.etat.q === q && !Atelier.etat.bloque && document.querySelector('#figure').firstChild; }, q, 'la question ' + (q + 1), 20000); await J.pause(450); return J.eval(function () { return { e: Atelier.etat.etape, n: Atelier.etat.questions.length, type: Atelier.etat.defi.type, bon: 0 }; }); }
function mot(J) { return J.eval(function () { return document.querySelector('#message').textContent.replace(/\u00a0/g, ' '); }); }
async function quiz(J, nom) {
  for (var q = 0, n = 1; q < n; q++) {
    var x = await question(J, q), e = x.e, ici = nom + '.' + (q + 1), i, k, l; n = x.n; await J.controle(ici);
    if (x.type === 'montre') {
      var dem = await J.eval(function () { return document.querySelector('#question').textContent.replace(/\u00a0/g, ' '); }); await J.attendre(function (t) { return __voix.dit.some(function (d) { return d.texte.replace(/\u00a0/g, ' ').indexOf(t) >= 0; }); }, dem, 'la question se dit : ' + dem, 4000);
      k = (/petit/.test(dem) ? ' petit' : ''); k = (/rond/.test(dem) ? 'rond' : /carré/.test(dem) ? 'carre' : 'triangle') + k; J.verifie(e.l.length === 2, 'deux formes');
      if (!q) { await tape(J, '#figure [data-forme="' + e.l.filter(function (z) { return z !== k; })[0] + '"]'); J.verifie(/^Ça, c’est/.test(await mot(J)), 'une aide'); await J.controle(ici + ' aide'); }
      await tape(J, '#figure [data-forme="' + k + '"]');
    } else if (x.type === 'miroir') {
      var im = e.segs.map(function (s) { return X.image(e.axe, [s[0], s[1]]).concat(X.image(e.axe, [s[2], s[3]])); }), pt = function (p) { return '#figure [data-p="' + p.join() + '"]'; };
      await tape(J, pt([e.segs[1][0], e.segs[1][1]])); await tape(J, pt([e.segs[1][2], e.segs[1][3]])); J.verifie(/^Ce trait n’est pas sur l’image/.test(await mot(J)), 'une aide au miroir'); await J.controle(ici + ' aide'); await tape(J, pt([e.segs[1][2], e.segs[1][3]]));
      for (i = 0; i < im.length; i++) { if (!i) await tape(J, pt([im[0][0], im[0][1]])); await tape(J, pt([im[i][2], im[i][3]])); } await J.controle(ici + ' image');
    } else if (x.type === 'grand') {
      l = R.place(e); J.verifie(l >= 0, 'réponse introuvable : ' + e.q);
      if (q % 2 === 0) { k = l ? 0 : 1; await tape(J, '#reponses [data-i="' + k + '"]'); i = await mot(J); J.verifie(i === e.choix[k].pq.replace(/\u00a0/g, ' '), 'l’explication de l’erreur : ' + i); await J.controle(ici + ' aide'); }
      else { await tape(J, '#indice'); J.verifie((await mot(J)) === e.astuce, 'l’indice'); await J.controle(ici + ' indice'); }
      await tape(J, '#reponses [data-i="' + l + '"]'); J.verifie((await mot(J)) === e.fin, 'l’explication finale'); await J.pause(400); await J.controle(ici + ' fin'); await tape(J, '#suite');
    } else {      // les questions des premiers défis
      k = await J.eval(function () { var E = Atelier.etat, e = E.etape, t = E.defi.type; return t === 'compte' ? e.pts.length : t === 'triangles' ? Geo.triangles(e.segs).length : t === 'mesure' ? (e.quoi === 'aire' ? Mesures.aire(e.dessin) : Mesures.bord(e.dessin).length) : t === 'angles' ? Mesures.droits(e) : null; });
      if (Array.isArray(k)) for (i of k) await tape(J, '#figure [data-sommet="' + i + '"]');
      else if (k) await tape(J, '#reponses [data-v="' + k + '"]');
      else { l = Object.values(M.pas(e.segs)); for (i of l) { await tape(J, '#figure [data-p="' + i[0] + ',' + i[1] + '"]'); await tape(J, '#figure [data-p="' + i[2] + ',' + i[3] + '"]'); await tape(J, '#figure [data-p="' + i[2] + ',' + i[3] + '"]'); } }
    }
  }
}
async function defi(J, n, dernier) {
  var nom = 'd' + (n + 1); J.verifie(await J.eval(function (n) { return Atelier.etat.n === n; }, n), 'défi ' + (n + 1) + ' attendu');
  if (await J.eval(function () { return Atelier.etat.defi.quiz; })) await quiz(J, nom); else await pieces(J, nom, J.age === 3 && n % 2 === 0 || J.age === 5);
  await J.attendre(function () { return !document.querySelector('#bravo').hidden; }, null, 'le bravo du défi ' + (n + 1), 20000); await J.pause(700); await J.controle(nom + ' bravo'); J.note(nom);
  if (dernier) await J.clic('#plan').catch(function () {}); else await tape(J, '#suivant'); await J.pause(600);
}
module.exports = {
  pret: function () { return !!window.Atelier && !!document.querySelector('[data-vignette] svg'); },
  partie: async function (J, age) {
    var porte = '.age[data-age="' + (age <= 5 ? 4 : 7) + '"]', cle = age <= 5 ? 4 : age < 9 ? 7 : 9, i, l;
    await J.controle('accueil'); await J.clic(porte); await J.pause(700); await J.controle('carte');
    var c = await J.eval(function () { var b = document.querySelector('#etapes .ici'); return { n: b ? +b.getAttribute('data-n') : -1, nb: document.querySelectorAll('#etapes button').length, autre: !document.querySelector('#autrePage').hidden }; });
    J.verifie(c.n === { 3: 0, 5: 6, 7: 4, 9: 0, 12: 12 }[age] && c.nb === { 4: 12, 7: 27, 9: 15 }[cle] && c.autre === age >= 9, age + ' ans : ' + JSON.stringify(c));
    if (c.autre) { await J.clic('#autrePage'); await J.pause(600); await J.controle('premiers défis'); J.verifie(await J.eval(function () { return document.querySelectorAll('#etapes button').length === 27; }), 'les premiers défis restent là'); await J.clic('#autrePage'); await J.pause(600); }
    l = { 3: [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11], 5: [6, 7], 7: [4, 5], 9: [0, 1, 2, 3, 4, 5, 6, 7], 12: [12, 13, 14] }[age];
    await tape(J, '#etapes button[data-n="' + l[0] + '"]'); await J.pause(500);
    for (i = 0; i < l.length; i++) await defi(J, l[i], false);
    if (age === 12) {      // la fin, puis les défis ouverts d'avance
      await J.attendre(function () { return !document.querySelector('#fin').hidden; }, null, 'l’écran de fin'); await J.controle('fin'); await tape(J, '#finCarte'); await J.pause(600);
      for (i of [8, 9, 10, 11]) { await tape(J, '#etapes button[data-n="' + i + '"]'); await J.pause(500); await defi(J, i, false); await tape(J, '#plan'); await J.pause(600); }
    }
    var m = await J.eval(function () { return JSON.parse(localStorage.getItem('atelier-formes')); }); J.verifie(m[cle].etoiles.filter(Boolean).length === { 3: 12, 5: 2, 7: 2, 9: 8, 12: 7 }[age], 'étoiles gardées : ' + JSON.stringify(m[cle]));
    await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.clic(porte); await J.pause(700); J.verifie(await J.eval(function () { return document.querySelectorAll('#etapes .fait').length; }) === m[cle].etoiles.filter(Boolean).length, 'la carte retrouve les étoiles');
    J.verifie(await J.eval(function () { return !!JSON.parse(localStorage.getItem('joueurs-crans-essai1')); }), 'les réussites sont notées');
  }
};
