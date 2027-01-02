/* La carte : on choisit une région (un onglet), puis une famille (son premier dessin la montre, qui ne lit pas la reconnaît), et ses idées forment un chemin qui descend, du plus simple au plus avancé.
 * Les dessins des idées viennent de ../univers/signes.js, la place de chacune de plan.js, le décor de decors.js. Tout est ouvert : rien n'est gris, rien n'est fermé. Une idée comprise brille ; la prochaine a son fanion.
 * CarteIdees({ N, cases, niv, vu: id => vrai, ouvrir: id, choisir: famille, propre, etendue }) rend { peindre(famille), montrer(id), astre(id), etapes(case) } */
window.CarteIdees = function (A) {
  'use strict';
  var N = A.N, $ = function (s) { return document.querySelector(s); }, ici = null, P = null, COURT = { 'Les nombres': 'Nombres', 'Les formes': 'Formes', 'Les signes': 'Signes', 'Sciences de la vie': 'La vie' }, tuiles = {};
  var ETOILE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 2.500l2.900 6.200 6.700.8-5 4.600 1.400 6.700-6-3.400-6 3.400 1.400-6.700-5-4.600 6.700-.8z"/></svg>';
  function el(t, x, c) { var e = document.createElement(t); if (x !== undefined && x !== null) e.textContent = x; if (c) e.className = c; return e; }
  function astre(id) { var e = el('span', null, 'astre'); e.setAttribute('aria-hidden', 'true'); var d = window.SIGNES_IDEES ? window.SIGNES_IDEES.de('s:' + id) : '', x = d ? null : window.Decors.de(A.cases[id].notion.id); e.innerHTML = d || '<svg viewBox="-25 -25 150 150" style="background:' + x.fil + '">' + x.motif() + '</svg>'; return e; }   // une idée qui attend son dessin porte le motif de sa famille
  function compris(n) { return n.cases.filter(function (c) { return A.vu(c.id); }).length; }
  // l'idée conseillée va avec l'âge du joueur : à 9 ans, on ne commence pas par la maternelle ; les idées d'avant restent ouvertes, et reviennent quand la suite est comprise
  function classe() { var J = window.Joueurs, j = J && J.actif && J.actif(), a = j ? J.age(j) : 0; return a >= 15 ? 5 : a >= 11 ? 4 : a >= 9 ? 3 : a >= 6 ? 1 : 0; }
  function suivante(n) { var l = n.cases.filter(function (c) { return !A.vu(c.id); }), k = classe(), rang = N.niveaux.map(function (v) { return v[0]; }); return l.filter(function (c) { return rang.indexOf(c.niv) >= k; })[0] || l[0]; }

  /* ---------- les régions et leurs familles ---------- */
  // une région par onglet : on ne montre que les familles de celle où l'on est, la carte reste claire même quand elle grandit. Une famille de maths dit sa région (region) ; les autres suivent leur matière.
  function region(n) { return n.region || (n.matiere === 'Mathématiques' ? 'Les nombres' : n.matiere); }
  var REGIONS = N.notions.map(region).filter(function (m, i, l) { return l.indexOf(m) === i; }).sort(function (a, b) { return rang(a) - rang(b); }), groupes = {}, onglets = {};
  function rang(m) { var i = ['Les nombres', 'Les formes'].indexOf(m); return i < 0 ? 2 : i; }
  function familles() {
    var z = $('#matieres'), t = $('#onglets'), file = el('div', null, 'file'); z.appendChild(file);
    REGIONS.forEach(function (m) {
      var g = el('div', null, 'groupe'), o = el('button', COURT[m] || m), l = N.notions.filter(function (x) { return region(x) === m; }); g.setAttribute('role', 'group'); g.setAttribute('aria-label', m); g.dataset.sujet = m; file.appendChild(g); groupes[m] = g;
      l.forEach(function (x) { var b = el('button', null, 'matiere'); b.type = 'button'; b.dataset.notion = x.id; b.appendChild(astre(x.cases[0].id)); b.appendChild(el('span', x.nom, 'nom')); b.appendChild(el('span', '', 'cache')); b.onclick = function () { A.choisir(x); }; g.appendChild(b); tuiles[x.id] = b; });
      // une région mène à ses familles : on arrive sur la première qui a encore quelque chose à découvrir
      o.type = 'button'; o.dataset.sujet = m; o.setAttribute('aria-label', m + ', ' + l.length + ' familles'); o.onclick = function () { if (region(ici) !== m) A.choisir(l.filter(suivante)[0] || l[0]); }; t.appendChild(o); onglets[m] = o;
    });
  }
  function choisie() {
    N.notions.forEach(function (x) { var b = tuiles[x.id], k = compris(x); b.setAttribute('aria-pressed', String(x === ici)); b.style.setProperty('--part', Math.round(360 * k / x.cases.length) + 'deg'); b.classList.toggle('fini', k === x.cases.length); b.querySelector('.cache').textContent = k ? ', ' + k + ' idée' + (k > 1 ? 's' : '') + ' sur ' + x.cases.length : ''; });
    REGIONS.forEach(function (m) { var la = m === region(ici); groupes[m].hidden = !la; onglets[m].classList.toggle('la', la); onglets[m].setAttribute('aria-pressed', String(la)); });
    var b = tuiles[ici.id], f = b.closest('.file'), r = b.getBoundingClientRect(), R = f.getBoundingClientRect(); if (r.left < R.left + 8 || r.right > R.right - 8) f.scrollLeft += r.left - R.left - (R.width - r.width) / 2;
  }

  /* ---------- le chemin ---------- */
  function noeud(c, suite) {
    var b = el('button', null, 'noeud' + (A.vu(c.id) ? ' vu' : '') + (c === suite ? ' suite' : '')), p = el('span', null, 'plaque'), dedans = c.avant.filter(function (a) { return A.cases[a].notion === ici; }); b.type = 'button'; b.dataset.id = c.id; b.onclick = function () { A.ouvrir(c.id); };
    if (c === suite) { var f = el('span', 'Par ici !', 'fanion'); f.setAttribute('aria-hidden', 'true'); b.appendChild(f); }
    b.appendChild(astre(c.id)); if (A.vu(c.id)) { var e = el('span', null, 'etoile'); e.innerHTML = ETOILE; b.appendChild(e); }
    // une idée préparée par une autre famille seulement : la petite image dit d'où elle vient
    if (!dedans.length && c.avant.length) { var d = astre(c.avant[0]); d.className = 'astre venue'; b.appendChild(d); }
    p.appendChild(el('b', A.propre(c.nom))); p.appendChild(document.createTextNode(' ')); p.appendChild(el('span', A.propre(c.court), 'court')); b.appendChild(p);
    b.appendChild(el('span', '. ' + (A.vu(c.id) ? 'Comprise.' : c === suite ? 'La prochaine à découvrir.' : 'À découvrir.'), 'cache'));
    if (c.avant.length) { var apres = b.lastChild; apres.appendChild(el('span', ' Vient après : ')); c.avant.forEach(function (a, i) { if (i) apres.appendChild(document.createTextNode(', ')); apres.appendChild(el('span', A.cases[a].nom)); }); apres.appendChild(document.createTextNode('.')); }      // un nom par morceau : chacun se traduit
    ['pointerenter', 'focus'].forEach(function (x) { b.addEventListener(x, function () { proches(c.id); }); }); ['pointerleave', 'blur'].forEach(function (x) { b.addEventListener(x, function () { proches(null); }); }); return b;
  }
  function proches(id) { document.querySelectorAll('#liens .route').forEach(function (r) { r.classList.toggle('proche', id !== null && (r.dataset.de === id || r.dataset.a === id)); }); }
  function largeur() { return Math.min(960, $('#etages').clientWidth - 24); }
  function peindre(n) {
    ici = n; var d = window.Decors.de(n.id), z = $('#etages'), suite = suivante(n), k = compris(n), S = $('#carte'), niveaux = N.niveaux.filter(function (v) { return n.cases.some(function (c) { return c.niv === v[0]; }); });
    if (!Object.keys(tuiles).length) familles(); S.style.setProperty('--ciel', d.ciel); S.style.setProperty('--fil', d.fil); S.style.setProperty('--fin', d.bas); choisie();
    $('#famille').textContent = n.nom; $('#intro').textContent = A.propre(n.intro); $('#combien').textContent = k ? k + ' idée' + (k > 1 ? 's' : '') + ' découverte' + (k > 1 ? 's' : '') + ' sur ' + n.cases.length : n.cases.length + ' idées, ' + A.etendue(n);
    var q = $('#prochaine'), autre = suite ? null : N.notions.slice(N.notions.indexOf(n) + 1).concat(N.notions).filter(suivante)[0], but = suite || (autre && suivante(autre)) || n.cases[0]; q.textContent = ''; q.appendChild(astre(but.id)); var m = el('span', null, 'mots'); m.appendChild(el('small', suite ? k ? 'La prochaine' : 'Commence ici' : autre ? 'Tout est compris ! Et maintenant' : 'Tout est compris ! Revoir')); m.appendChild(el('b', autre ? autre.nom : A.propre(but.nom))); q.appendChild(m); q.onclick = function () { if (autre) A.choisir(autre); else A.ouvrir(but.id); };
    $('#decor').innerHTML = '<svg viewBox="150 0 700 150" preserveAspectRatio="xMidYMax meet"><path d="M-1500 152V112Q-1000 122 -500 112T0 112Q250 124 500 114T1000 112Q1250 104 1500 114T2500 112V152z" fill="' + d.haut + '"/>' + d.scene() + '</svg>';
    z.querySelectorAll('.etage').forEach(function (e) { e.remove(); }); P = window.PlanChemin(n.cases, N.niveaux, largeur()); var r = 0;
    niveaux.forEach(function (v, i) {
      var e = el('section', null, 'etage ' + v[0]), f = window.Decors.mele(d.haut, d.bas, niveaux.length < 2 ? 0 : i / (niveaux.length - 1) * (0.35 + 0.65 * Math.min(1, niveaux.length / 5))), titre = el('h2', v[1]); e.style.setProperty('--sol', f); if (i) e.insertAdjacentHTML('beforeend', '<svg class="vague" viewBox="0 0 1000 24" preserveAspectRatio="none" aria-hidden="true"><path d="M0 24V' + (i % 2 ? '16Q250 -8 500 12T1000 8' : '6Q250 26 500 10T1000 16') + 'V24z" fill="' + f + '"/></svg>'); e.appendChild(titre);
      var s = 0, m = 0; for (; r < P.rangs.length && P.rangs[r].niv === v[0]; r++) { var g = el('div', null, 'rangee'); P.rangs[r].objets.forEach(function (o) { if (!o.id) return; g.appendChild(noeud(A.cases[o.id], suite)); s += o.x; m++; }); e.appendChild(g); }
      e.insertAdjacentHTML('beforeend', '<svg class="motif ' + (s / m > largeur() / 2 ? 'gauche' : 'droite') + '" viewBox="0 0 100 100" aria-hidden="true">' + d.motif() + '</svg>'); z.appendChild(e);
    });
    S.style.setProperty('--fin', window.getComputedStyle(z.lastChild).getPropertyValue('--sol')); placer();
  }
  // poser les idées, puis tracer les routes d'après leur vraie place
  function placer() {
    var z = $('#etages'); if (!ici || !z.clientWidth) return; var W = largeur(), R = z.getBoundingClientRect(), rangees = z.querySelectorAll('.rangee'), s = $('#liens'), socle = '', routes = ''; P = window.PlanChemin(ici.cases, N.niveaux, W);
    P.rangs.forEach(function (g, i) { var x = 0; rangees[i].style.width = W + 'px'; g.objets.forEach(function (o) { if (!o.id) return; var b = rangees[i].querySelector('[data-id="' + o.id + '"]'); b.style.width = P.l + 'px'; b.style.marginLeft = (o.x - P.l / 2 - x) + 'px'; x = o.x + P.l / 2; }); });
    var place = [].map.call(rangees, function (e) { var r = e.getBoundingClientRect(); return { x: r.left - R.left, haut: r.top - R.top, bas: r.bottom - R.top }; }), n = function (v) { return v.toFixed(1); };
    P.routes.forEach(function (q) {
      var b = z.querySelector('[data-id="' + q.de + '"]').getBoundingClientRect(), x = place[q.r].x + q.x[0], d = 'M' + n(x) + ' ' + n(b.bottom - R.top - 6) + 'V' + n(place[q.r].bas);
      for (var i = 1; i < q.x.length; i++) { var p = place[q.r + i], X = p.x + q.x[i], y = place[q.r + i - 1].bas, m = (y + p.haut) / 2; d += 'C' + n(x) + ' ' + n(m) + ' ' + n(X) + ' ' + n(m) + ' ' + n(X) + ' ' + n(p.haut + (i === q.x.length - 1 ? 6 : 0)); if (i < q.x.length - 1) d += 'V' + n(p.bas); x = X; }
      socle += d; routes += '<path class="route' + (A.vu(q.de) && A.vu(q.a) ? ' vu' : '') + '" data-de="' + q.de + '" data-a="' + q.a + '" d="' + d + '"/>';
    });
    s.setAttribute('viewBox', '0 0 ' + R.width + ' ' + R.height); s.style.height = R.height + 'px'; s.innerHTML = '<path class="socle" d="' + (socle || 'M0 0') + '"/>' + routes;
  }
  window.addEventListener('resize', placer); if (document.fonts && document.fonts.ready) document.fonts.ready.then(placer);

  // on revient d'une idée : la voilà sous les yeux
  function montrer(id) { var b = $('#etages [data-id="' + id + '"]'); if (!b) return; var r = b.getBoundingClientRect(); if (r.top < 70 || r.bottom > window.innerHeight) window.scrollBy(0, r.top - (window.innerHeight - r.height) / 2); b.focus({ preventScroll: true }); }
  // dans une idée : où l'on en est sur le chemin de sa famille
  function etapes(c) { var l = c.notion.cases, z = $('#ou'); z.setAttribute('aria-label', 'Idée ' + (l.indexOf(c) + 1) + ' sur ' + l.length + ', ' + c.notion.nom); z.innerHTML = l.map(function (x) { return '<i class="' + (A.vu(x.id) ? 'vu' : '') + (x === c ? ' la' : '') + '"></i>'; }).join(''); }
  return { peindre: peindre, montrer: montrer, astre: astre, etapes: etapes };
};
