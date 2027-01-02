/* Une idée au fil des années : une classe à la fois, son petit jeu, d'où l'idée vient et où elle mène. Les textes viennent de fil.js et fil-suite.js, les jeux de annees-jeux.js.
 * Adresse : #nombres ou #nombres-2 (rang de la classe). Rien n'est noté ni gardé, sauf la voix coupée, partagée avec la carte des idées (« notions-v1 », muet). */
(function () {
  'use strict';
  var $ = function (s) { return document.querySelector(s); }, X = window.Fil, O = window.OutilsDessin, V = O.V, montre = { F: true, A: true, L: true }, ici = null, rang = 1, etape = null, J = null, long = null, recit = false, muet = false;
  var N = X.ordre.map(function (id) { return X.notions.filter(function (n) { return n.id === id; })[0]; }), CASES = {};
  window.Notions.notions.forEach(function (n) { n.cases.forEach(function (c) { CASES[c.id] = c.nom; }); });
  function lire() { try { return JSON.parse(localStorage.getItem('notions-v1')) || {}; } catch (e) { return {}; } } muet = !!lire().muet;
  function garder() { try { var m = lire(); m.muet = muet; if (!m.vus) m.vus = {}; localStorage.setItem('notions-v1', JSON.stringify(m)); } catch (e) { /* mémoire refusée */ } }
  function el(b, t, c) { var e = document.createElement(b); if (t != null) e.textContent = t; if (c) e.className = c; return e; }
  function joli(t) { return String(t).replace(/(\d) (?=\d{3}(?!\d)|[°%€]|(m|km|cm|cm²)(?![a-zà-ÿ]))/g, '$1\u00a0').replace(/« /g, '«\u00a0').replace(/ ([?!:;»])/g, '\u00a0$1'); }
  function age() { try { var j = window.Joueurs && window.Joueurs.actif(); return j ? +j.age : 0; } catch (e) { return 0; } }

  /* ---------- la voix ---------- */
  function taire() { try { speechSynthesis.cancel(); } catch (e) { /* pas de voix */ } }
  function parle(t) { return t.replace(/\u00a0/g, ' ').replace(/(\d) (?=\d{3}(?!\d))/g, '$1').replace(/cm²/g, 'centimètres carrés').replace(/(\d+) cm(?![a-zà-ÿ])/g, '$1 centimètres').replace(/(\d+) m(?![a-zà-ÿ])/g, '$1 mètres').replace(/°/g, ' degrés').replace(/€/g, 'euros').replace(/−/g, ' moins ').replace(/\+/g, ' plus ').replace(/×/g, ' fois ').replace(/÷/g, ' divisé par ').replace(/=/g, ' égale ').replace(/(\d+)\/(\d+)/g, '$1 sur $2').replace(/\?(?= égale)/g, 'combien').replace(/[«»]/g, '').replace(/ +/g, ' '); }
  function dire(t) { if (muet || document.hidden || !window.speechSynthesis || !window.SpeechSynthesisUtterance) return; try { taire(); var u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(t, parle(t)) : parle(t)), v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); })[0]; u.lang = 'fr-FR'; u.rate = 0.95; if (v) u.voice = v; speechSynthesis.speak(u); } catch (e) { /* pas de voix */ } }
  function presenter() { dire(X.classes[etape.c][0] + '. ' + etape.neuf + ' ' + (J ? J.but || '' : '')); }

  /* ---------- le dessin et ses boutons ---------- */
  var D = {
    barres: function (l) { var h = Math.min(90, 230 / l.length), s = ''; l.forEach(function (b, i) { for (var j = 0; j < b[0]; j++) s += O.rect(50 + j * 500 / b[0], 170 - l.length * (h + 14) / 2 + i * (h + 14), 500 / b[0] - 5, h, j < b[1] ? V.a : V.f, 'rx="8"'); }); return s; },
    points: function (n, k) { for (var s = '', i = 0; i < n; i++) s += '<circle cx="' + (100 + (i % 6) * 80) + '" cy="' + (115 + Math.floor(i / 6) * 110) + '" r="28" fill="' + (i < k ? V.a : V.b) + '"/>'; return s + O.ligne(40, 170, 560, 170, V.d, 4, 'stroke-dasharray="8 10"'); },
    droite: function (n, k) { var s = O.ligne(40, 200, 570, 200, V.t, 4), i, x; for (i = 0; i <= 2 * n; i++) { x = 60 + i * 480 / (2 * n); s += O.ligne(x, i % n ? 190 : 178, x, i % n ? 210 : 222, V.t, i % n ? 3 : 5) + (i % n ? '' : O.txt(x, 258, i / n, V.t, 30)); } x = 60 + k * 480 / (2 * n); return s + O.ligne(60, 160, x, 160, V.a, 12) + O.txt(x, 120, k + '/' + n, V.a, 38); }
  };
  // les trois premières idées gardent leur dessin de la carte : on le manipule ici avec les mêmes boutons
  function ancien(d) {
    if (d[0] !== 'carte') return { e: {}, pas: [], but: '', vue: function () { return D[d[0]].apply(null, d.slice(1)); }, dit: function () { return ''; } };
    var c = window.DessinsNotions[d[1]](), k; for (k in d[2]) c.e[k] = d[2][k];
    return { e: c.e, pas: c.curseurs, but: 'Change les nombres, et regarde.', change: function (e) { if (e.t) e.t = 0; }, vue: function (e) { return c.vue(e); }, dit: function (e) { return c.dit(e); }, actions: c.boutons.map(function (b) { return [b[0], function (e) { b[1](e, function (q, v) { e[q] = v; }); }]; }) };
  }
  function jeuDe(e) { return e.jeu ? window.JeuxAnnees[e.jeu]() : ancien(e.dessin); }
  function peindre() {
    var S = $('#dessin'), f = document.activeElement && S.contains(document.activeElement) ? document.activeElement.dataset.g : null; S.innerHTML = J.vue(J.e); $('#dit').textContent = joli(J.dit(J.e)); if (f !== null) { var g = S.querySelector('[data-g="' + f + '"]'); if (g) g.focus({ preventScroll: true }); }
    J.pas.forEach(function (p) { var z = $('[data-pas="' + p[0] + '"]'); z.querySelector('output').textContent = joli(String(J.e[p[0]]).replace('.', ',') + (p[5] || '')); z.querySelector('.moins').disabled = J.e[p[0]] <= p[2]; z.querySelector('.plus').disabled = J.e[p[0]] >= p[3]; });
    (J.choix || []).forEach(function (c) { document.querySelectorAll('[data-choix="' + c[0] + '"]').forEach(function (b) { b.setAttribute('aria-pressed', String(J.e[c[0]] === b.value)); }); });
  }
  function bouge() { $('#avis').hidden = true; $('#scene').classList.remove('trouve'); peindre(); }
  function poser() {
    J = jeuDe(etape); var z = $('#gestes'); z.textContent = ''; $('#avis').hidden = true; $('#scene').classList.remove('trouve'); $('#but').textContent = joli(J.but); $('#but').hidden = !J.but; $('#verif').hidden = !J.juste;
    if (J.toucher) $('#dessin').removeAttribute('aria-hidden'); else $('#dessin').setAttribute('aria-hidden', 'true');
    J.pas.forEach(function (p) {
      var g = el('div', null, 'pasapas'), m = el('button', '−', 'moins'), o = el('output'), q = el('button', '+', 'plus'); g.dataset.pas = p[0]; g.setAttribute('role', 'group'); g.setAttribute('aria-label', p[1]); m.type = q.type = 'button'; m.setAttribute('aria-label', 'Moins, ' + p[1]); q.setAttribute('aria-label', 'Plus, ' + p[1]);
      function va(d) { return function () { J.e[p[0]] = Math.max(p[2], Math.min(p[3], Math.round((J.e[p[0]] + d * p[4]) / p[4]) * p[4])); if (J.change) J.change(J.e); bouge(); }; } m.onclick = va(-1); q.onclick = va(1); g.appendChild(el('span', joli(p[1]))); g.appendChild(m); g.appendChild(o); g.appendChild(q); z.appendChild(g);
    });
    var b = el('div', null, 'boutons'); (J.choix || []).forEach(function (c) { c[1].forEach(function (v) { var x = el('button', v[1], 'btn'); x.type = 'button'; x.value = v[0]; x.dataset.choix = c[0]; x.onclick = function () { J.e[c[0]] = v[0]; bouge(); }; b.appendChild(x); }); });
    (J.actions || []).forEach(function (a) { var x = el('button', a[0], 'btn action'); x.type = 'button'; x.onclick = function () { a[1](J.e); bouge(); if (J.dit(J.e)) dire(J.dit(J.e)); }; b.appendChild(x); }); if (b.firstChild) z.appendChild(b); peindre();
  }
  function touche(g) { if (!g || !J.toucher) return; J.toucher(J.e, g.dataset.g); bouge(); }
  $('#dessin').addEventListener('click', function (ev) { touche(ev.target.closest('[data-g]')); });
  $('#dessin').addEventListener('keydown', function (ev) { if (ev.key !== 'Enter' && ev.key !== ' ') return; var g = ev.target.closest('[data-g]'); if (g) { ev.preventDefault(); touche(g); } });
  $('#verif').onclick = function () { var bon = J.juste(J.e), t = bon ? J.bravo(J.e) : J.aide(J.e), a = $('#avis'); a.textContent = joli((bon ? '' : 'Pas encore. ') + t); a.className = bon ? 'bon' : 'encore'; a.hidden = false; $('#scene').classList.toggle('trouve', bon); dire(a.textContent); a.scrollIntoView({ block: 'nearest' }); };

  /* ---------- la page ---------- */
  function lien(z, href, mot, quoi) { var a = el('a', null, 'lien'); a.href = href; a.appendChild(el('small', quoi)); a.appendChild(el('span', joli(mot))); z.appendChild(a); }
  function voisine(b, e, mot) { b.textContent = ''; b.hidden = !e; if (!e) return; b.appendChild(el('small', mot + X.classes[e.c][0])); b.appendChild(el('span', joli(e.neuf))); b.onclick = function () { aller(ici, e.c, true); $('#fil').scrollIntoView({ block: 'nearest' }); }; }
  function textes() { var t = long === null ? age() ? age() >= 9 : etape.c >= 4 : long; $('#plus').textContent = joli(etape.plus || ''); $('#plus').hidden = !t || !etape.plus; $('#longueur').hidden = !etape.plus; $('#longueur').textContent = t ? 'Plus court' : 'M’expliquer plus'; $('#longueur').onclick = function () { long = !t; textes(); dire(long ? etape.plus : etape.neuf); }; }
  function histoire() { var h = ici.histoire; $('#histoire').hidden = !h; if (!h) return; $('#histoire h2').textContent = joli(h.titre); $('#recit').textContent = joli(recit ? h.long : h.court); $('#doute').textContent = joli(h.doute); $('#doute').hidden = !recit || !h.doute; $('#recitPlus').textContent = recit ? 'Plus court' : 'Toute l’histoire'; $('#recitLien').textContent = joli(h.lien[1]); $('#recitLien').href = h.lien[0]; }
  $('#recitPlus').onclick = function () { recit = !recit; histoire(); taire(); }; $('#recitDire').onclick = function () { var h = ici.histoire; dire(h.titre + ' ' + (recit ? h.long + ' ' + h.doute : h.court)); };
  function mot(t, lang, x, c) { var e = el(t, undefined, c); e.lang = lang; e.textContent = x; return e; }      // les lignes des programmes gardent leur langue sur une page traduite : la langue d'abord, le texte ensuite
  function officiel() {
    var u = $('#officiel'); u.textContent = ''; document.querySelectorAll('#pays button').forEach(function (b) { b.setAttribute('aria-pressed', String(montre[b.dataset.p])); });
    etape.lignes.forEach(function (l) { if (!montre[l[0]]) return; var q = el('li'), t = l[1].replace(/\.$/, ''); q.appendChild(el('b', X.pays[l[0]] + ', ' + X.classes[etape.c]['FAL'.indexOf(l[0])])); if (l[3] === 'idee') q.appendChild(mot('span', 'fr', joli(t) + '.', 'idee')); else q.appendChild(mot('span', l[0] === 'A' ? 'en' : 'fr', '«\u00a0' + joli(t) + '\u00a0»')); if (l[2]) q.appendChild(mot('i', 'fr', 'En français : ' + joli(l[2]) + '.', 'enfrancais')); if (l[3] === 'extrait') q.appendChild(el('em', 'Vue dans un extrait, à relire dans le texte officiel.')); u.appendChild(q); });
    if (!u.firstChild) u.appendChild(el('li', 'Je n’ai rien trouvé sur cette idée, à cette classe, dans les textes que j’ai lus.'));
  }
  function aller(n, c, parler) {
    var autre = n !== ici; ici = n; etape = n.etapes.filter(function (e) { return e.c === c; })[0] || n.etapes[0]; rang = etape.c; taire(); if (autre) recit = false; var k = n.etapes.indexOf(etape), cl = X.classes[rang], z = $('#ponts');
    try { history.replaceState(null, '', location.pathname + location.search + '#' + n.id + '-' + rang); } catch (e) { /* adresse gardée */ }
    document.querySelectorAll('#notions button').forEach(function (b) { b.setAttribute('aria-pressed', String(b.dataset.n === n.id)); }); if (autre) ruban(); document.querySelectorAll('#fil button').forEach(function (b) { b.setAttribute('aria-pressed', String(+b.dataset.c === rang)); });
    $('#classe').textContent = cl[0]; $('#ailleurs').textContent = cl[1] + ' en Angleterre, ' + cl[2] + ' au Luxembourg'; $('#neuf').textContent = joli(etape.neuf); poser(); textes(); voisine($('#vient'), n.etapes[k - 1], 'Ça vient de là. '); voisine($('#mene'), n.etapes[k + 1], 'Et après. ');
    z.textContent = ''; if (etape.cas) lien(z, './#' + etape.cas, CASES[etape.cas], 'Sur la carte des idées'); if (etape.film) lien(z, '../jeu-films/#' + etape.film[0], etape.film[1], 'Un petit film'); if (etape.vrai) { if (typeof etape.vrai === 'string') { var v = el('div', null, 'lien vrai'); v.appendChild(el('small', 'À faire en vrai')); v.appendChild(el('span', joli(etape.vrai))); z.appendChild(v); } else lien(z, etape.vrai[0], etape.vrai[1], 'À faire en vrai'); } if (etape.univers) lien(z, '../univers/#' + etape.univers[0], etape.univers[1], 'Dans le grand réseau');
    $('#toujours').textContent = joli(n.toujours); $('#loin').textContent = joli(n.plusLoin[0]); $('#loin').href = n.plusLoin[1]; $('#ecart').textContent = joli(n.ecart); $('#parent').textContent = joli(etape.parent || etape.neuf); histoire(); officiel();
    $('#cahier').hidden = !etape.cahier; if (etape.cahier) { $('#cahier').href = '../jeu-programme/?classe=' + etape.cahier[0] + '&ligne=' + etape.cahier[1]; $('#cahier').textContent = 'Cette ligne dans le cahier de l’école'; }
    [$('#notions [aria-pressed="true"]'), $('#fil [aria-pressed="true"]')].forEach(function (b) { if (b) { var p = b.parentNode; p.scrollLeft = b.offsetLeft - (p.clientWidth - b.offsetWidth) / 2; } }); if (parler) presenter();
  }
  // le ruban : la même idée, sept fois, qui grandit
  function ruban() { var z = $('#fil'); z.textContent = ''; ici.etapes.forEach(function (e) { var b = el('button'), v = document.createElementNS('http://www.w3.org/2000/svg', 'svg'), j = jeuDe(e); b.type = 'button'; b.dataset.c = e.c; v.setAttribute('viewBox', '0 0 600 340'); v.setAttribute('aria-hidden', 'true'); v.innerHTML = j.vue(j.e).replace(/ (data-g|role|tabindex|aria-[a-z]+)="[^"]*"/g, ''); b.appendChild(v); b.appendChild(el('span', X.classes[e.c][0])); b.onclick = function () { aller(ici, e.c, true); }; z.appendChild(b); }); }
  // une image devant chaque idée, pour qui ne lit pas : celle de la carte (univers/signes.js) ; les figures et le hasard ont la leur
  var IMAGES = { nombres: 'echange', addition: 'reunir', multiplication: 'paquets', division: 'partager', fractions: 'fractions', longueurs: 'aire' }, AUTRES = { figures: '<path d="M14 7L23 22H5z" fill="#4fb865"/><rect x="26" y="9" width="15" height="15" fill="#3f8fe8"/><circle cx="24" cy="34" r="8.500" fill="#ff9a3d"/>', donnees: '<rect x="10" y="10" width="28" height="28" rx="6" fill="#fff"/><g fill="#e8504a" stroke="none"><circle cx="17.500" cy="17.500" r="3"/><circle cx="30.500" cy="17.500" r="3"/><circle cx="24" cy="24" r="3"/><circle cx="17.500" cy="30.500" r="3"/><circle cx="30.500" cy="30.500" r="3"/></g>' };
  function image(id) { var i = el('i', null, 'astre'), S = window.SIGNES_IDEES; i.setAttribute('aria-hidden', 'true'); i.innerHTML = IMAGES[id] && S ? S.de('s:' + IMAGES[id]) : '<svg class="dessin" viewBox="0 0 48 48">' + (AUTRES[id] || '') + '</svg>'; return i; }
  N.forEach(function (n) { var b = el('button', null, 'puce'); b.type = 'button'; b.appendChild(image(n.id)); b.appendChild(el('span', n.nom)); b.dataset.n = n.id; b.onclick = function () { aller(n, rang, true); }; $('#notions').appendChild(b); });
  Object.keys(X.pays).forEach(function (p) { var b = el('button', X.pays[p], 'puce'); b.type = 'button'; b.dataset.p = p; b.onclick = function () { montre[p] = !montre[p]; if (!montre.F && !montre.A && !montre.L) montre[p] = true; officiel(); }; $('#pays').appendChild(b); });
  function son() { $('#son').setAttribute('aria-pressed', String(muet)); $('#son').setAttribute('aria-label', muet ? 'Remettre la voix' : 'Couper la voix'); } son();
  $('#son').onclick = function () { muet = !muet; if (muet) taire(); garder(); son(); }; $('#redire').onclick = function () { if (!$('#avis').hidden) dire($('#avis').textContent); else presenter(); };
  window.addEventListener('pagehide', taire); document.addEventListener('visibilitychange', function () { if (document.hidden) taire(); });
  function adresse() { var m = location.hash.slice(1).match(/^([a-z]+)(?:-(\d))?$/), n = m && N.filter(function (x) { return x.id === m[1]; })[0], a = age(); aller(n || ici || N[0], m && m[2] ? +m[2] : a ? Math.max(0, Math.min(6, a - 5)) : rang, false); }
  adresse(); window.addEventListener('hashchange', adresse);
  window.Annees = { etat: function () { return { notion: ici.id, c: rang, e: J.e, J: J, muet: muet }; } };
})();
