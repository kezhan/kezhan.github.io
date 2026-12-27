/* Le grand schéma : les familles de règles, le chemin d'un savoir-faire, et l'ontologie comptée sur les vraies données de la carte. */
(function () {
  'use strict';
  var $ = function (s) { return document.querySelector(s); }, X = window.Structures, N = window.Notions, P = window.NotionsParents, C = {}, NIV = {}, vus = {};
  function el(b, t, c) { var e = document.createElement(b); if (t != null) e.textContent = t; if (c) e.className = c; return e; }
  function lien(b, h, t, c) { var a = el('a', t, c); a.href = h; b.appendChild(a); return a; }
  N.niveaux.forEach(function (n) { NIV[n[0]] = n[1]; }); N.notions.forEach(function (n) { n.cases.forEach(function (c) { C[c.id] = c; c.notion = n; c.apres = []; }); }); Object.keys(C).forEach(function (i) { C[i].avant.forEach(function (a) { C[a].apres.push(i); }); });
  try { vus = (JSON.parse(localStorage.getItem('notions-v1')) || {}).vus || {}; } catch (e) { /* mémoire refusée */ }

  // 1. les familles
  function bord(a, b) { var dx = b[4] - a[4], dy = b[5] - a[5], k = Math.min(dx ? 138 / Math.abs(dx) : 9, dy ? 46 / Math.abs(dy) : 9); return [a[4] + dx * k, a[5] + dy * k]; }
  var s = '<defs><marker id="pt" viewBox="0 0 10 10" refX="8" refY="5" markerWidth="5" markerHeight="5" orient="auto"><path d="M0 0L10 5L0 10z" fill="#2b6cb0"/></marker></defs>';
  X.fleches.forEach(function (f) { var a = X.familles[f[0]], b = X.familles[f[1]], p = bord(a, b), q = bord(b, a), plat = a[5] === b[5], x = (p[0] + q[0]) / 2, y = (p[1] + q[1]) / 2; s += '<path class="t" marker-end="url(#pt)" d="M' + p + 'L' + q + '"/><text class="l" x="' + (plat ? x : f[0] === 'groupe' ? (f[1] === 'anneau' ? x - 78 : x + 104) : x + 72) + '" y="' + (plat ? y + 70 : y + 7) + '">' + f[2] + '</text>'; });
  Object.keys(X.familles).forEach(function (k) { var f = X.familles[k]; s += '<g class="f" tabindex="0" role="button" data-f="' + k + '" aria-label="' + f[0] + '"><rect x="' + (f[4] - 130) + '" y="' + (f[5] - 40) + '" width="260" height="80" rx="16"/><text class="n" x="' + f[4] + '" y="' + (f[5] - 4) + '">' + f[0] + '</text><text class="o" x="' + f[4] + '" y="' + (f[5] + 26) + '">' + f[1] + '</text></g>'; });
  $('#familles').innerHTML = s;
  var TROIS = { groupe: 1, anneau: 1, corps: 1 };
  function montrer(k, ex) {
    var f = X.familles[k], z = $('#fiche'); document.querySelectorAll('.f').forEach(function (g) { g.classList.toggle('choisi', g.dataset.f === k); }); document.querySelectorAll('#exemples button').forEach(function (b) { b.setAttribute('aria-pressed', String(!!ex && b.dataset.e === ex[0])); });
    z.textContent = ''; z.appendChild(el('h3', ex ? ex[1] : f[0])); z.appendChild(el('p', ex ? f[0] + ' : ' + f[1] : f[2], 'idee')); z.appendChild(el('p', ex ? ex[3] : f[3])); 
    if (!ex && X.mots[k]) { var m = el('p', X.mots[k][0] + ' ', 'mot'); m.insertBefore(el('b', 'Pourquoi ce mot ? '), m.firstChild); var so = lien(m, X.mots[k][1], 'Source'); so.target = '_blank'; so.rel = 'noopener'; z.appendChild(m); }
    if (C[k]) lien(z, './#' + k, 'Le manipuler', 'btn'); if (TROIS[k]) lien(z, '../cartes/objets.html#' + k, 'L’essayer en 3D', 'btn');
  }
  document.querySelectorAll('.f').forEach(function (g) { g.addEventListener('click', function () { montrer(g.dataset.f); }); g.addEventListener('keydown', function (e) { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); montrer(g.dataset.f); } }); });
  X.exemples.forEach(function (x) { var b = el('button', x[1]); b.type = 'button'; b.dataset.e = x[0]; b.addEventListener('click', function () { montrer(x[2], x); }); $('#exemples').appendChild(b); }); montrer('groupe');

  // le K de « K-espace vectoriel » : tous les k × u, selon le corps
  function dessinK(k) {
    var s = '', i, j, x = function (a) { return 300 + a * 46; }, y = function (b) { return 200 - b * 46; }, pt = function (a, b, r, c) { return '<circle cx="' + a + '" cy="' + b + '" r="' + r + '" fill="' + c + '"/>'; }, f = function (a, b, c, d, co, nom) { return '<path d="M' + a + ' ' + b + 'L' + c + ' ' + d + '" stroke="' + co + '" stroke-width="7" marker-end="url(#pk' + co.slice(1) + ')"/><text x="' + (c > a ? c + 28 : c - 48) + '" y="' + (d + 4) + '" fill="' + co + '">' + nom + '</text>'; };
    s = ['#c8452e', '#2b3358'].map(function (c) { return '<marker id="pk' + c.slice(1) + '" viewBox="0 0 10 10" refX="7" refY="5" markerWidth="4" markerHeight="4" orient="auto"><path d="M0 0L10 5L0 10z" fill="' + c + '"/></marker>'; }).join('');
    if (k === 'F5') { for (i = 0; i < 5; i++) for (j = 0; j < 5; j++) s += pt(160 + i * 70, 340 - j * 70, j === 2 * i % 5 ? 17 : 7, j === 2 * i % 5 ? '#c8452e' : '#b9c3d8'); for (i = 0; i < 5; i++) s += '<text x="' + (160 + i * 70 + 34) + '" y="' + (340 - (2 * i % 5) * 70 - 12) + '" fill="#2b3358">' + (i === 1 ? 'u' : i ? i + 'u' : '0') + '</text>'; return s; }
    if (k === 'C') s += '<rect x="20" y="14" width="560" height="372" rx="14" fill="#f3b9ac"/>'; if (k === 'R') s += '<path d="M' + x(-6) + ' ' + y(-3) + 'L' + x(6) + ' ' + y(3) + '" stroke="#ef9d8c" stroke-width="16"/>';
    if (k === 'Q') { var vu = {}; for (j = 1; j < 7; j++) for (i = -3 * j; i <= 3 * j; i++) if (!vu[i / j]) { vu[i / j] = 1; s += pt(x(2 * i / j), y(i / j), 3 + 5 / j, '#d9654f'); } }
    s += f(x(0), y(0), x(2), y(1), '#2b3358', 'u'); if (k === 'C') s += f(x(0), y(0), x(-1), y(2), '#c8452e', 'i × u'); return s + pt(x(0), y(0), 8, '#2b3358');
  }
  function montrerK(x) { document.querySelectorAll('#corpsK button').forEach(function (b) { b.setAttribute('aria-pressed', String(b.dataset.c === x[0])); }); $('#dessinK').innerHTML = dessinK(x[0]); $('#dessinK').setAttribute('aria-label', x[1] + ' : ' + x[2]); var z = $('#ficheK'); z.textContent = ''; z.appendChild(el('h3', x[2])); z.appendChild(el('p', x[3])); }
  X.corpsK.forEach(function (x) { var b = el('button', x[1]); b.type = 'button'; b.dataset.c = x[0]; b.addEventListener('click', function () { montrerK(x); }); $('#corpsK').appendChild(b); }); montrerK(X.corpsK[0]);

  // 2. le chemin
  N.notions.forEach(function (n) { var g = document.createElement('optgroup'); g.label = n.nom; n.cases.forEach(function (c) { var o = el('option', c.nom + ' (' + NIV[c.niv] + ')'); o.value = c.id; g.appendChild(o); }); $('#but').appendChild(g); });
  function chemin(id) {
    var l = window.cheminVers(id, C), z = $('#chemin'), su = l.filter(function (i) { return vus[i]; }).length; $('#but').value = id; z.textContent = '';
    $('#compte').textContent = l.length === 1 ? 'C’est un point de départ : il ne faut rien savoir avant.' : (l.length - 1) + (l.length === 2 ? ' étape avant' : ' étapes avant') + ', depuis « ' + C[l[0]].nom + ' ».' + (su ? ' Déjà explorées : ' + su + '.' : '');
    l.forEach(function (i) { var c = C[i], li = el('li', null, c.notion.id + (vus[i] ? ' vu' : '')), a = lien(li, './#' + i); a.appendChild(el('small', c.notion.nom + ' · ' + NIV[c.niv])); a.appendChild(el('b', c.nom)); a.appendChild(el('span', P[i][0])); z.appendChild(li); });
    z = $('#suite'); z.textContent = ''; if (C[id].apres.length) { z.appendChild(el('span', 'Et ensuite :')); C[id].apres.forEach(function (i) { var b = el('button', C[i].nom); b.type = 'button'; b.addEventListener('click', function () { chemin(i); $('#t2').scrollIntoView(); }); z.appendChild(b); }); }
  }
  $('#but').addEventListener('change', function () { chemin(this.value); }); chemin('espace');

  // 3. l'ontologie
  var ids = Object.keys(C), somme = function (f) { return ids.reduce(function (t, i) { return t + f(C[i]); }, 0); }, entre = somme(function (c) { return c.avant.filter(function (a) { return C[a].notion !== c.notion; }).length; });
  [['Une idée', N.notions.length + ' pour l’instant : ' + N.notions.map(function (n) { return n.nom.toLowerCase(); }).join(', ') + '. Elle traverse toute la scolarité et se compose de savoir-faire.'],
    ['Un savoir-faire', ids.length + ', chacun écrit « Je sais… ». Il appartient à une idée et se travaille à un niveau.'],
    ['« demande d’abord »', somme(function (c) { return c.avant.length; }) + ' liens. Ils disent dans quel ordre apprendre ; ' + entre + ' passent d’une idée à l’autre : la physique se sert des vecteurs.'],
    ['Un niveau', N.niveaux.map(function (n) { return n[1]; }).join(', ') + '. Il change le dessin et les mots, pas l’idée.'],
    ['Une ligne officielle', somme(function (c) { return c.officiel ? 1 : 0; }) + ' savoir-faire citent mot pour mot un programme. Les textes du collège et du lycée restent à relire.'],
    ['Un jeu', 'Il fait travailler un ou plusieurs savoir-faire : ' + somme(function (c) { return c.jeux.length; }) + ' liens déjà posés, les autres jeux suivent.']
  ].forEach(function (x) { var d = el('div'); d.appendChild(el('dt', x[0])); d.appendChild(el('dd', x[1])); $('#ontologie').appendChild(d); });
  window.Schema = { chemin: chemin, montrer: montrer };
})();
