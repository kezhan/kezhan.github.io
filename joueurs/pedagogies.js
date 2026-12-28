/* Les meilleures pédagogies : la page des parents. Les textes et les sources sont dans pedagogies-liste.js. L'adresse garde la matière : #calcul. */
(function () {
  'use strict';
  var P = window.Pedagogies, N = document.getElementById('matieres'), F = document.getElementById('fiches'), T = [{ id: 'tout', nom: 'Pour tout apprendre', fiches: P.GESTES }].concat(P.MATIERES);
  function typo(t) { return t.replace(/ ([!?:;»%])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function el(b, c, t) { var e = document.createElement(b); if (c) e.className = c; if (t) e.textContent = typo(t); return e; }
  function preuve(n) { var e = el('span', 'preuve p' + n), i; for (i = 1; i <= 3; i++) e.appendChild(el('i', i <= n ? 'plein' : '')); e.appendChild(el('b', '', P.PREUVES[n])); return e; }
  function liens(l, dehors, c) { var z = el('div', c); l.forEach(function (x) { var a = el('a', '', x[1]); a.href = x[0]; if (dehors) { a.target = '_blank'; a.rel = 'noopener'; } z.appendChild(a); }); return z; }
  function ligne(c, titre, texte) { var z = el('div', 'part ' + c); z.appendChild(el('h3', '', titre)); z.appendChild(el('p', '', texte)); return z; }
  function fiche(x) {
    var a = el('article', 'carte'), h = el('div', 'tete'), q = el('p', 'qui'), g = el('div', 'grille'), i; a.id = x.id; h.appendChild(el('h2', '', x.nom)); h.appendChild(preuve(x.preuve)); a.appendChild(h);
    a.appendChild(el('p', 'idee', x.idee)); q.textContent = typo(x.qui.map(function (p) { return p[0] + ' (' + p[1] + ')'; }).join(' · ')); a.appendChild(q);
    g.appendChild(ligne('dit', 'Ce que disent les études', x.dit)); i = ligne('ici', 'Dans les jeux', x.ici); i.appendChild(liens(x.jeux, false, 'jeux')); g.appendChild(i); g.appendChild(ligne('chez', 'À la maison', x.maison)); a.appendChild(g); a.appendChild(liens(x.src, true, 'src')); return a;
  }
  function montrer(id) { var t = T.filter(function (y) { return y.id === id; })[0] || T[0]; F.textContent = ''; t.fiches.forEach(function (x) { F.appendChild(fiche(x)); }); [].forEach.call(N.children, function (b) { b.setAttribute('aria-pressed', b.dataset.id === t.id); }); }
  T.forEach(function (t) { var b = el('button', '', t.nom); b.type = 'button'; b.dataset.id = t.id; b.onclick = function () { history.replaceState(null, '', '#' + t.id); montrer(t.id); }; N.appendChild(b); });
  [3, 2, 1].forEach(function (n) { document.getElementById('legende').appendChild(preuve(n)); });
  window.addEventListener('hashchange', function () { montrer(location.hash.slice(1)); }); montrer(location.hash.slice(1));
})();
