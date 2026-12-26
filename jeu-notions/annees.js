/* Une idée au fil des années : dessine le fil d'une notion depuis fil.js. */
(function () {
  'use strict';
  var $ = function (s) { return document.querySelector(s); }, X = window.Fil, O = window.OutilsDessin, V = O.V, montre = { F: true, A: true, L: true }, ici = X.notions[0];
  function el(b, t, c) { var e = document.createElement(b); if (t != null) e.textContent = t; if (c) e.className = c; return e; }
  var D = {
    barres: function (l) { var h = Math.min(90, 230 / l.length), s = ''; l.forEach(function (b, i) { for (var j = 0; j < b[0]; j++) s += O.rect(50 + j * 500 / b[0], 170 - l.length * (h + 14) / 2 + i * (h + 14), 500 / b[0] - 5, h, j < b[1] ? V.a : V.f, 'rx="8"'); }); return s; },
    points: function (n, k) { for (var s = '', i = 0; i < n; i++) s += '<circle cx="' + (100 + (i % 6) * 80) + '" cy="' + (115 + Math.floor(i / 6) * 110) + '" r="28" fill="' + (i < k ? V.a : V.b) + '"/>'; return s + O.ligne(40, 170, 560, 170, V.d, 4, 'stroke-dasharray="8 10"'); },
    droite: function (n, k) { var s = O.ligne(40, 200, 570, 200, V.t, 4), i, x; for (i = 0; i <= 2 * n; i++) { x = 60 + i * 480 / (2 * n); s += O.ligne(x, i % n ? 190 : 178, x, i % n ? 210 : 222, V.t, i % n ? 3 : 5) + (i % n ? '' : O.txt(x, 258, i / n, V.t, 30)); } x = 60 + k * 480 / (2 * n); return s + O.ligne(60, 160, x, 160, V.a, 12) + O.txt(x, 120, k + '/' + n, V.a, 38); },
    carte: function (nom, etat) { var d = window.DessinsNotions[nom](), k; for (k in etat) d.e[k] = etat[k]; return d.vue(d.e); }
  };
  function peindre() {
    var z = $('#fil'); $('#toujours').textContent = ici.toujours; $('#ecart').textContent = ici.ecart; $('#loin').textContent = ici.plusLoin[0]; $('#loin').href = ici.plusLoin[1]; z.textContent = '';
    document.querySelectorAll('#notions button').forEach(function (b) { b.setAttribute('aria-pressed', String(b.dataset.n === ici.id)); }); document.querySelectorAll('#pays button').forEach(function (b) { b.setAttribute('aria-pressed', String(montre[b.dataset.p])); });
    ici.etapes.forEach(function (e) {
      var c = X.classes[e.c], li = el('li'), t = el('div', null, 'tete'), h = el('h2', c[0]), v = document.createElementNS('http://www.w3.org/2000/svg', 'svg'), d = el('div', null, 'cote'), u = el('ul', null, 'texteOff'), autres = [montre.A && c[1] + ' en Angleterre', montre.L && c[2] + ' au Luxembourg'].filter(Boolean);
      if (autres.length) h.appendChild(el('small', autres.join(', '))); t.appendChild(h); t.appendChild(el('p', e.neuf, 'neuf')); li.appendChild(t); v.setAttribute('viewBox', '0 0 600 340'); v.setAttribute('aria-hidden', 'true'); v.innerHTML = D[e.dessin[0]].apply(null, e.dessin.slice(1)); li.appendChild(v);
      e.lignes.forEach(function (l) { if (!montre[l[0]]) return; var q = el('li'); q.appendChild(el('b', X.pays[l[0]])); q.appendChild(document.createTextNode('«\u00a0' + l[1].replace(/\.$/, '').replace(/« /g, '«\u00a0').replace(/ »/g, '\u00a0»') + '\u00a0»')); if (l[2]) q.appendChild(el('i', 'En français : ' + l[2] + '.')); u.appendChild(q); }); d.appendChild(u);
      if (e.cas) { var a = el('a', 'Le manipuler', 'btn'); a.href = './#' + e.cas; d.appendChild(a); } li.appendChild(d); z.appendChild(li);
    });
  }
  function choisir(id) { X.notions.forEach(function (n) { if (n.id === id) ici = n; }); peindre(); }
  X.notions.forEach(function (n) { var b = el('button', n.nom); b.type = 'button'; b.dataset.n = n.id; b.addEventListener('click', function () { history.replaceState(null, '', '#' + n.id); choisir(n.id); }); $('#notions').appendChild(b); });
  Object.keys(X.pays).forEach(function (p) { var b = el('button', X.pays[p]); b.type = 'button'; b.dataset.p = p; b.addEventListener('click', function () { montre[p] = !montre[p]; if (!montre.F && !montre.A && !montre.L) montre[p] = true; peindre(); }); $('#pays').appendChild(b); });
  choisir(location.hash.slice(1)); window.addEventListener('hashchange', function () { choisir(location.hash.slice(1)); });
})();
