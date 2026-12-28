/* Les grands schémas : la page d'entrée (une question par carte), puis un chemin de cinq à neuf pas qui va de la question d'enfant à l'université. Un schéma s'ouvre aussi par l'adresse : schemas.html#tomber.
 * Gardé dans « schemas-v1 » : { schéma: le pas le plus loin }. La voix coupée est celle de la carte des idées (« notions-v1 »). */
(function () {
  'use strict';
  var $ = function (s) { return document.querySelector(s); }, G = window.GrandsSchemas, C = {}, NIV = {}, loin = {}, muet = false, ici = null, pas = 0, enPage = 0;
  window.Notions.niveaux.forEach(function (n) { NIV[n[0]] = n; }); window.Notions.notions.forEach(function (n) { n.cases.forEach(function (c) { C[c.id] = c; }); });
  function lire(k) { try { var o = JSON.parse(localStorage.getItem(k)); return o && typeof o === 'object' ? o : {}; } catch (e) { return {}; } }
  function ecrire(k, o) { try { localStorage.setItem(k, JSON.stringify(o)); } catch (e) { /* mémoire refusée */ } }
  function el(t, x, c) { var e = document.createElement(t); if (x) e.textContent = x; if (c) e.className = c; return e; }
  function propre(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/-(?=t-|elles?\b|ils?\b|on\b)/g, '-\u2060'); }
  function dire(t) { if (!muet) Planche.dire(t); }
  var garde = lire('schemas-v1'); G.schemas.forEach(function (s) { var v = garde[s.id]; loin[s.id] = v > 0 && v <= s.etapes.length ? Math.floor(v) : 0; }); muet = !!lire('notions-v1').muet;

  // le trait de chaque schéma, sous ses points
  var DECOR = {
    fleches: function (p) { return p.slice(1).map(function (b, i) { var a = p[i], l = Math.hypot(b[0] - a[0], b[1] - a[1]), u = [(b[0] - a[0]) / l, (b[1] - a[1]) / l], q = [b[0] - u[0] * 34, b[1] - u[1] * 34]; return 'M' + a + 'L' + q + 'M' + (q[0] - 13 * u[0] - 9 * u[1]) + ' ' + (q[1] - 13 * u[1] + 9 * u[0]) + 'L' + q + 'L' + (q[0] - 13 * u[0] + 9 * u[1]) + ' ' + (q[1] - 13 * u[1] - 9 * u[0]); }).join(''); },
    marches: function (p) { return p.map(function (a, i) { return (i ? 'V' + (a[1] + 24) : 'M0 ' + (a[1] + 24)) + 'H' + (i === p.length - 1 ? 600 : a[0] + (p[1][0] - p[0][0]) / 2); }).join(''); },
    orbite: function () { return 'M20 160A282 126 0 0 1 580 160M258 160a42 42 0 0 1 84 0'; },
    arbre: function (p) { return 'M300 160V134' + p.map(function (a) { return 'M300 134Q' + a[0] + ' 134 ' + a; }).join(''); },
    entonnoir: function () { return 'M40 16L560 96M40 152L560 122'; },
    fil: function (l) { return l.map(function (p, i) { var q = l[i - 1], m; if (!i) return 'M0 ' + p[1] + 'L' + p; m = (q[0] + p[0]) / 2; return 'C' + m + ' ' + q[1] + ' ' + m + ' ' + p[1] + ' ' + p; }).join('') + 'L600 ' + l[l.length - 1][1]; },      // un fil souple qui passe par tous les pas
    onde: function () { var s = 'M0 80', x; for (x = 6; x <= 600; x += 6) s += 'L' + x + ' ' + (80 - 40 * Math.sin((x - 60) * Math.PI / 240)).toFixed(1); return s; }
  };
  function trait(s) { return '<path d="' + DECOR[s.decor](s.forme) + '"/>'; }
  // sur la carte : un vrai dessin de la question, et un grain par pas (doré : déjà vu)
  function image(id) { return '<svg viewBox="0 0 600 260" aria-hidden="true">' + window.ImagesSchemas[id]() + '</svg>'; }
  function grains(s) { var e = el('span', '', 'grains'); e.setAttribute('aria-hidden', 'true'); e.innerHTML = s.etapes.map(function (x, i) { return '<i class="' + (i < loin[s.id] ? 'vu' : '') + '"></i>'; }).join(''); return e; }
  function tempsDe(s, i) { return (s.temps || G.temps)[i]; } function motDe(s) { return s.motA === undefined ? 2 : s.motA; }

  function accueil() {
    Planche.arreter(); ici = null; document.body.dataset.ton = '0'; $('#liste').hidden = false; $('#chemin').hidden = $('#redire').hidden = $('#tous').hidden = true; $('#retour').hidden = false; if (location.hash) history.replaceState(null, '', location.pathname + location.search);
    var z = $('#cartes'); z.textContent = ''; G.schemas.forEach(function (s) { var b = el('button', '', 'schema-carte ' + s.id); b.type = 'button'; b.dataset.id = s.id; b.innerHTML = image(s.id); b.appendChild(el('b', propre(s.question))); b.appendChild(el('small', s.nom + ' · ' + NIV[C[s.etapes[0][0]].niv][1] + ' → ' + NIV[C[s.etapes[s.etapes.length - 1][0]].niv][1].toLowerCase())); b.appendChild(grains(s)); b.onclick = function () { ouvrir(s, 0); }; z.appendChild(b); });
    G.ailleurs.forEach(function (x) { var a = el('a', '', 'schema-carte ' + x[6]); a.href = x[0]; a.innerHTML = image(x[6]); a.appendChild(el('b', propre(x[1]))); a.appendChild(el('small', x[2] + ' · ' + x[3])); z.appendChild(a); });
    window.scrollTo(0, enPage);
  }
  function ouvrir(s, i) {
    if (!ici) enPage = window.scrollY; ici = s; $('#liste').hidden = true; $('#chemin').hidden = $('#redire').hidden = $('#tous').hidden = false; $('#retour').hidden = true; $('#question').textContent = propre(s.question);
    var z = $('#points'); z.innerHTML = '<svg viewBox="0 0 600 160" aria-hidden="true">' + trait(s) + '</svg>'; s.forme.forEach(function (p, k) { var b = el('button', String(k + 1)); b.type = 'button'; b.setAttribute('aria-label', (k + 1) + ', ' + tempsDe(s, k)); b.style.left = p[0] / 6 + '%'; b.style.top = p[1] / 1.6 + '%'; b.onclick = function () { aller(k); }; z.appendChild(b); });
    window.scrollTo(0, 0); aller(i);
  }
  function aller(i) {
    pas = i; var e = ici.etapes[i], c = C[e[0]], v = NIV[c.niv]; if (loin[ici.id] < i + 1) { loin[ici.id] = i + 1; ecrire('schemas-v1', loin); } history.replaceState(null, '', '#' + ici.id + (i ? '-' + (i + 1) : ''));
    document.body.dataset.ton = v[2]; document.querySelectorAll('#points button').forEach(function (b, k) { b.className = k < loin[ici.id] ? 'vu' : ''; if (k === i) b.setAttribute('aria-current', 'step'); else b.removeAttribute('aria-current'); });
    var fin = ici.etapes.length - 1, dit = motDe(ici); $('#temps').textContent = tempsDe(ici, i); $('#niveau').textContent = v[1]; $('#mot').hidden = i !== dit; $('#mot').textContent = ici.mot; $('#texte').textContent = propre(e[1]); Planche.poser(c.dessin);
    var p = $('#parents'); p.open = false; p.querySelector('div').textContent = ''; [c.plus, window.NotionsParents[c.id][1], c.officiel ? 'Au programme : « ' + c.officiel[0].replace(/^- /, '').replace(/\.$/, '') + ' ». ' + c.officiel[1] + '.' + (c.officiel[2] ? ' En français : ' + c.officiel[2] + '.' : '') : ''].forEach(function (t) { if (t) p.querySelector('div').appendChild(el('p', propre(t))); });
    $('#boutons').className = i === fin ? 'bout' : ''; if (window.matchMedia('(max-width: 859px)').matches) window.scrollTo(0, 0); $('#avant').disabled = !i; $('#apres').hidden = i === fin; $('#fin').hidden = i !== fin; if (i === fin) { var f = $('#fin'); f.textContent = ''; f.appendChild(el('h2', 'Continuer en jouant')); ici.suite.concat([['./#' + c.id, 'Toute la carte des idées']]).forEach(function (x) { var a = el('a', x[1], 'btn'); a.href = x[0]; f.appendChild(a); }); }
    dire((i ? '' : ici.question + ' ') + (i === dit ? ici.mot + '. ' : '') + e[1]);
  }
  function selon() { var m = /^#([a-z]+)(?:-([1-9]))?$/.exec(location.hash), s = m && G.schemas.filter(function (x) { return x.id === m[1]; })[0]; if (s) ouvrir(s, m[2] ? Math.min(m[2], s.etapes.length) - 1 : 0); else accueil(); }
  $('#avant').onclick = function () { if (pas) aller(pas - 1); }; $('#apres').onclick = function () { if (pas < ici.etapes.length - 1) aller(pas + 1); }; $('#tous').onclick = accueil; $('#redire').onclick = function () { Planche.dire($('#texte').textContent); };
  function son() { $('#son').setAttribute('aria-pressed', muet); $('#son').setAttribute('aria-label', muet ? 'Remettre la voix' : 'Couper la voix'); } son();
  $('#son').onclick = function () { muet = !muet; if (muet) Planche.taire(); var o = lire('notions-v1'); o.muet = muet; ecrire('notions-v1', o); son(); };
  window.addEventListener('hashchange', selon); window.Schemas = { etat: function () { return { schema: ici && ici.id, pas: pas }; } }; selon();
})();
