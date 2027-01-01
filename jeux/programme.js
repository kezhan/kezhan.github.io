/* À quoi servent les jeux : jeu par jeu, ou ligne par ligne. Tout vient de joueurs/liens.js et du cahier. */
(function () {
  'use strict';
  var $ = function (s) { return document.querySelector(s); }, L = window.LiensJeux, P = window.Programmes[0], ligne = {}, mode = 'jeu', J = window.Joueurs, actif = J && J.possible && J.actif(), age = actif ? J.age(actif) : 4; // avec qui : à l'âge du joueur choisi
  P.parties.forEach(function (p) { p.lignes.forEach(function (l) { ligne[l[0]] = l; }); });
  function el(b, t, c) { var e = document.createElement(b); if (t != null) e.textContent = t; if (c) e.className = c; return e; }
  function officiel(t) { var e = el('span'); e.lang = 'fr'; e.textContent = t; return e; }      // une ligne officielle se cite dans sa langue, mot pour mot : elle reste en français partout
  function lien(d, c) { var a = el('a', L.noms[d], c); a.href = '../' + d + '/'; return a; }
  function enPlus(l) { return window.Langues && Langues.active ? ' ' + l.map(function (t) { return Langues.t(t); }).join(' ') : ''; }      // dans une autre langue, on cherche aussi avec ses mots
  function plat(t) { return t.toLowerCase().normalize('NFD').replace(/[\u0300-\u036f]/g, ''); }
  function officielles(d) { var x = L.jeux[d]; return x[2].map(function (i) { return [ligne[i][2], 'France, mathématiques, CP']; }).concat(x[3].map(function (q) { return [q[1], L.textes[q[0]]]; })); }
  function fiche(d) { var x = L.jeux[d], f = el('article', null, 'fiche'), h = el('h3'), o = officielles(d), u, avec = window.AVEC && AVEC.etiquette(d, age); h.appendChild(lien(d)); f.appendChild(h); if (avec) f.appendChild(avec); f.appendChild(el('p', x[1])); if (!o.length) { if (d !== 'jeu-programme') f.appendChild(el('p', 'Pas encore relié à une ligne officielle.', 'sans')); return f; } u = el('ul', null, 'lignes'); o.forEach(function (q) { var li = el('li'); li.appendChild(officiel('« ' + q[0].replace(/\.$/, '') + ' »')); li.appendChild(el('small', q[1])); u.appendChild(li); }); f.appendChild(u); return f; }
  function vaLigne(l) { var f = el('article', null, 'fiche'), j = L.pour(l[0]), z = el('div', null, 'jeux'); if (l[4] && j.indexOf(l[4]) < 0) j.unshift(l[4]); var h = el('h3'), a = el('a', 'Dans le cahier : ' + l[1]); h.appendChild(officiel(l[2])); f.appendChild(h); a.href = '../jeu-programme/?ligne=' + l[0]; z.appendChild(a); j.forEach(function (d) { z.appendChild(lien(d)); }); f.appendChild(z); return f; }
  function peindre() {
    var q = plat($('#q').value.trim()), z = $('#page'), n = 0; z.textContent = ''; $('#parJeu').setAttribute('aria-pressed', String(mode === 'jeu')); $('#parLigne').setAttribute('aria-pressed', String(mode !== 'jeu'));
    function groupe(nom, liste, faire) { if (!liste.length) return; n += liste.length; z.appendChild(el('h2', nom)); liste.forEach(function (x) { z.appendChild(faire(x)); }); }
    if (mode === 'jeu') L.domaines.forEach(function (nom, i) { groupe(nom, Object.keys(L.jeux).filter(function (d) { return L.jeux[d][0] === i && plat(nom + ' ' + L.noms[d] + ' ' + L.jeux[d][1] + ' ' + d + ' ' + officielles(d).join(' ') + enPlus([nom, L.noms[d], L.jeux[d][1]])).indexOf(q) >= 0; }), fiche); });
    else P.parties.forEach(function (p) { groupe(p.nom, p.lignes.filter(function (l) { return plat(p.nom + ' ' + l[1] + ' ' + l[2] + enPlus([p.nom, l[1]])).indexOf(q) >= 0; }), vaLigne); });
    $('#compte').textContent = n ? n + (mode === 'jeu' ? ' jeu' + (n > 1 ? 'x' : '') : ' ligne' + (n > 1 ? 's' : '')) : 'Rien pour ce mot. Essayez-en un autre.';
  }
  $('#parJeu').addEventListener('click', function () { mode = 'jeu'; peindre(); }); $('#parLigne').addEventListener('click', function () { mode = 'ligne'; peindre(); }); $('#q').addEventListener('input', peindre);
  if (location.hash === '#lignes') mode = 'ligne'; peindre();
})();
