/* « Ce soir, on joue ensemble » et la liste « avec qui, jeu par jeu ». Tout vient des fiches (avec-liste.js, avec-textes.js) ; rien n'est écrit ici sur un jeu.
 * Une idée du soir : un jeu dont la fiche dit ce que le parent y fait. Trois à la fois, de trois îles différentes ; elles changent chaque jour, et avec « D'autres idées ». */
(function () {
  'use strict';
  var J = window.Joueurs, A = window.AVEC, T = window.AVEC_TEXTES, $ = function (i) { return document.getElementById(i); }, titre = {}, apercu = {}, ile = {}, NIVEAUX = ['ensemble', 'cote', 'seul'], DIT = { ensemble: 'On y joue à deux du début à la fin.', cote: 'L’enfant joue ; vous restez près de lui, pour lire, expliquer ou rassurer.', seul: 'L’enfant s’en sort sans aide. Lui demander ensuite de raconter fait toujours plaisir.' };
  window.ILE_DES_JEUX.jeux.forEach(function (j) { titre[j.dossier] = j.titre; apercu[j.dossier] = j.apercu || '../jeux/apercus/' + j.dossier + '.jpg'; }); window.MONDE.ilots.forEach(function (x) { x.jeux.forEach(function (d) { ile[d] = x.id; }); });
  function typo(t) { return t.replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function el(b, c, t) { var e = document.createElement(b); if (c) e.className = c; if (t) e.textContent = typo(t); return e; }
  function image(d) { var i = el('img'); i.alt = ''; i.loading = 'lazy'; i.width = 640; i.height = 360; i.src = apercu[d]; return i; }
  var enfants = J.possible ? J.liste() : [], actif = J.possible ? J.actif() : null, qui = enfants.length ? (actif || enfants[0]) : null, age = qui ? J.age(qui) : 5, vues = [], niveau = 'ensemble';
  // ouvrir un jeu d'ici, c'est l'ouvrir pour cet enfant
  function lien(a, d) { a.href = '../' + d + '/'; a.addEventListener('click', function () { if (qui && (!J.actif() || J.actif().id !== qui.id)) J.choisir(qui.id); }); return a; }

  function hasard(t) { var h = 2166136261; for (var i = 0; i < t.length; i++) { h ^= t.charCodeAt(i); h = Math.imul(h, 16777619); } h ^= h >>> 15; return Math.imul(h, 2246822507) >>> 0; }
  function possibles() { return Object.keys(T).filter(function (d) { return T[d][1] && T[d][3] && titre[d] && A.ages(d)[0] <= age; }); }
  function tirer() {
    var jour = new Date().toDateString() + (qui ? qui.id : age), l = possibles(), neufs = l.filter(function (d) { return vues.indexOf(d) < 0; }), pris = [], iles = {};
    if (neufs.length < 3) { vues = vues.slice(-3); neufs = l.filter(function (d) { return vues.indexOf(d) < 0; }); }
    // d'abord ceux qui n'ont de sens qu'à deux à cet âge : deux sur trois, tant qu'il y en a
    neufs.sort(function (a, b) { return hasard(jour + a) - hasard(jour + b); });
    function prendre(n, garde) { neufs.forEach(function (d) { var i = ile[d] || d; if (pris.length < n && pris.indexOf(d) < 0 && !iles[i] && garde(d)) { pris.push(d); iles[i] = 1; } }); }
    prendre(2, function (d) { return A.pour(d, age) === 'ensemble'; }); prendre(3, function (d) { return A.pour(d, age) !== 'ensemble'; }); prendre(3, function () { return true; }); iles = {}; prendre(3, function () { return true; });
    vues = vues.concat(pris); return pris;
  }
  function idees() {
    var z = $('idees'); z.textContent = '';
    tirer().forEach(function (d) {
      var li = el('li'), m = el('div', 'mots'), v = el('p', 'vous'); li.dataset.jeu = d; li.appendChild(image(d)); m.appendChild(el('h3', '', titre[d])); m.appendChild(el('p', '', T[d][0]));
      v.appendChild(el('b', '', 'Et vous ?')); v.appendChild(document.createTextNode(typo(T[d][1]))); m.appendChild(v); m.appendChild(lien(el('a', 'bouton fort', 'On y joue'), d)); li.appendChild(m); z.appendChild(li);
    });
  }
  function liste() {
    var z = $('liste'); z.textContent = ''; var par = { ensemble: [], cote: [], seul: [] }; Object.keys(T).forEach(function (d) { if (titre[d]) par[A.pour(d, age)].push(d); });
    [].forEach.call($('choix').children, function (b) { var n = b.dataset.n; b.setAttribute('aria-pressed', String(n === niveau)); b.querySelector('u').textContent = par[n].length; }); $('dit').textContent = typo(DIT[niveau]);
    par[niveau].sort(function (a, b) { return titre[a].localeCompare(titre[b], 'fr'); }).forEach(function (d) { var li = el('li'), a = lien(el('a'), d), x = T[d]; li.dataset.jeu = d; a.appendChild(image(d)); a.appendChild(el('b', '', titre[d])); a.appendChild(el('span', '', x[0])); if (x[2].length) a.appendChild(el('span', 'deux', 'À deux : ' + x[2].join(' ; '))); li.appendChild(a); z.appendChild(li); });
  }
  function tout() { vues = []; idees(); liste(); }
  function choisir(b, f) { b.type = 'button'; b.addEventListener('click', function () { f(); [].forEach.call($('qui').children, function (x) { x.setAttribute('aria-pressed', String(x === b)); }); tout(); }); $('qui').appendChild(b); }
  if (enfants.length) enfants.forEach(function (j) { var b = el('button'); b.innerHTML = J.dessin(j, true); b.appendChild(document.createTextNode(j.nom)); b.setAttribute('aria-pressed', String(j.id === qui.id)); choisir(b, function () { qui = j; age = J.age(j); }); });
  else [4, 5, 6, 7, 8, 9, 10].forEach(function (a) { var b = el('button', '', a + ' ans' + (a === 10 ? ' et plus' : '')); b.setAttribute('aria-pressed', String(a === age)); choisir(b, function () { age = a; }); });
  NIVEAUX.forEach(function (n) { var b = el('button'), s = el('span', 'avec'); b.type = 'button'; b.dataset.n = n; s.innerHTML = A.signe(n); s.appendChild(document.createTextNode(A.MOTS[n])); b.appendChild(s); b.appendChild(el('u')); b.addEventListener('click', function () { niveau = n; liste(); }); $('choix').appendChild(b); });
  $('autres').addEventListener('click', idees); tout();
})();
