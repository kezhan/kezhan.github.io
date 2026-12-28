/* UNE CARTE SIMPLE, pour n'importe quel jeu : un sujet au milieu, trois à cinq branches, un mot et un dessin chacune. Elle se place toute seule, debout ou couchée.
 *   var g = GrandeCarte(zone, { forme: 'etoile' | 'ruban' | 'double',
 *     coeurs: [{ nom, html, coul }],                                  html : un <img> ou un <svg>, montré dans un rond ; coul : #rrggbb
 *     branches: [{ id, nom, html, coul, coeur, part, ici }],          coeur : 0, 1 ou 2 (les deux) ; part : de 0 à 1, ce que l'enfant en connaît ; ici : celle qu'on propose
 *     toucher: function (id, bouton) { }, coeur: function (rang) { } });
 *   g.noeud(id) : le bouton d'une branche ; g.placer() : tout remettre en place (fait seul quand la taille change) ; g.fin() : ne plus écouter la taille.
 * La zone doit avoir une hauteur. Feuille de style : grande-carte.css. Rien n'est gardé, rien n'est dit : c'est la page qui parle. */
window.GrandeCarte = (function () {
  'use strict';
  // les places, en pour cent de la zone : [debout, couché] ; d'abord les cœurs, puis les branches
  var PLACES = {
    etoile3: [[[50, 47], [26, 16], [74, 16], [50, 82]], [[47, 50], [14, 50], [80, 14], [80, 87]]],
    etoile4: [[[50, 50], [25, 16], [75, 16], [25, 84], [75, 84]], [[50, 50], [19, 25], [81, 25], [19, 75], [81, 75]]],
    etoile5: [[[50, 46], [24, 14], [76, 14], [22, 76], [78, 76], [50, 88]], [[47, 50], [14, 23], [71, 15], [91, 50], [71, 86], [14, 78]]],
    ruban5: [[[50, 50], [27, 11], [71, 29], [29, 49], [71, 69], [29, 88]], [[50, 50], [10, 32], [30, 68], [50, 32], [70, 68], [90, 32]]],
    double8: [[[50, 21], [60, 81], [20, 8], [80, 8], [16, 33], [84, 33], [46, 50], [16, 65], [86, 62], [17, 91]], [[25, 50], [74, 50], [7, 22], [39, 14], [7, 79], [39, 87], [50, 50], [61, 14], [93, 50], [61, 87]]]
  };
  function el(b, c, t) { var e = document.createElement(b); if (c) e.className = c; if (t != null) e.textContent = t; return e; }
  function svg(b, a) { var e = document.createElementNS('http://www.w3.org/2000/svg', b); Object.keys(a).forEach(function (k) { e.setAttribute(k, a[k]); }); return e; }
  return function (zone, o) {
    var n = o.branches.length, P = PLACES[o.forme + n] || PLACES['etoile' + n], z = el('div', 'gc gc-' + o.forme), traits = svg('svg', { 'aria-hidden': 'true' }), B = {}, C = [], suivi = null; if (!P) throw new Error('GrandeCarte : ' + o.forme + ' à ' + n + ' branches');
    zone.appendChild(z); z.appendChild(traits);
    function rond(x, c, f) {
      var b = el(f ? 'button' : 'div', c), v = el('span', 'gc-vue'), d = el('span', 'gc-dessin'); if (f) { b.type = 'button'; b.onclick = f; } b.style.setProperty('--c', x.coul); d.innerHTML = x.html || ''; v.appendChild(d); b.appendChild(v); b.appendChild(el('b', 'gc-nom', x.nom)); z.appendChild(b); return b;
    }
    if (o.forme !== 'ruban') o.coeurs.forEach(function (x, i) { C.push(rond(x, 'gc-coeur' + (/class="plat"/.test(x.html) ? ' gc-large' : ''), o.coeur ? function () { o.coeur(i); } : null)); });
    o.branches.forEach(function (x, i) {
      var b = B[x.id] = rond(x, 'gc-branche' + (x.part >= 1 ? ' gc-pleine' : '') + (x.ici ? ' gc-ici' : ''), function () { o.toucher(x.id, b); }); b.dataset.id = x.id; b.style.setProperty('--part', x.part || 0);
      b.setAttribute('aria-label', x.nom + (x.part >= 1 ? ', tout allumé' : x.part > 0 ? ', commencé' : '')); if (x.part >= 1) b.firstChild.insertAdjacentHTML('beforeend', '<svg class="gc-astre" viewBox="0 0 24 24" aria-hidden="true"><path d="M12 2.500l2.900 6 6.600.900-4.800 4.600 1.200 6.500L12 17.300l-5.900 3.200 1.200-6.500L2.500 9.400l6.600-.900z"/></svg>');
    });
    function placer() {
      var W = z.clientWidth, H = z.clientHeight; if (!W || !H) return; var couche = W > H * 1.05, p = P[couche ? 1 : 0], nc = o.forme === 'ruban' ? 1 : o.coeurs.length, rangs = couche ? { etoile3: 2.35, etoile4: 2.3, etoile5: 2.5, ruban5: 2.1, double8: 3.1 } : { etoile3: 3.3, etoile4: 3.2, etoile5: 4.1, ruban5: 4.4, double8: 5.3 }, cols = couche ? { etoile3: 5, etoile4: 5, etoile5: 6, ruban5: 5.6, double8: 7 } : { etoile3: 2.7, etoile4: 2.7, etoile5: 3, ruban5: 2.5, double8: 3.5 }, k = (o.forme === 'ruban' ? 'ruban' : o.forme === 'double' ? 'double' : 'etoile') + n;
      var nom = Math.max(15, Math.min(22, Math.min(W, H) / 28)), t = Math.max(54, Math.min(176, H / rangs[k] - nom * 1.5, W / cols[k])); z.style.setProperty('--t', Math.round(t) + 'px'); z.style.setProperty('--nom', nom.toFixed(1) + 'px'); z.dataset.sens = couche ? 'couche' : 'debout';
      function xy(q, e) { var w = e ? e.offsetWidth / 2 + 3 : 0, h = e ? e.offsetHeight / 2 + 3 : 0; return [Math.max(w, Math.min(W - w, q[0] * W / 100)), Math.max(h, Math.min(H - h, q[1] * H / 100))]; }
      function met(e, q) { var a = xy(q, e); e.style.left = a[0] + 'px'; e.style.top = a[1] + 'px'; return [a[0], a[1] - nom * 0.7]; }
      traits.textContent = ''; traits.setAttribute('viewBox', '0 0 ' + W + ' ' + H); var cs = C.map(function (e, i) { return met(e, p[i]); }), bs = o.branches.map(function (x, i) { return met(B[x.id], p[nc + i]); });
      function trait(a, b, c, g) { var mx = (a[0] + b[0]) / 2, my = (a[1] + b[1]) / 2, dx = b[0] - a[0], dy = b[1] - a[1], q = 0.12 * (dx * dy > 0 ? 1 : -1); traits.appendChild(svg('path', { d: 'M' + a + 'Q' + [mx - dy * q, my + dx * q] + ' ' + b, stroke: c, 'stroke-width': g, fill: 'none', 'stroke-linecap': 'round' })); }
      if (o.forme === 'ruban') {      // un ruban qui serpente, une couleur par époque, puis la suite
        var i, a, b, d, tour = [couche ? [-30, bs[0][1]] : [bs[0][0], -30]].concat(bs, [couche ? [W + 30, bs[4][1]] : [bs[4][0], H + 40]]);
        [['#fff', t * 0.42], [0, t * 0.3]].forEach(function (s) { for (i = 0; i < tour.length - 1; i++) { a = tour[i]; b = tour[i + 1]; d = couche ? [[(a[0] + b[0]) / 2, a[1]], [(a[0] + b[0]) / 2, b[1]]] : [[a[0], (a[1] + b[1]) / 2], [b[0], (a[1] + b[1]) / 2]]; traits.appendChild(svg('path', { d: 'M' + a + 'C' + d[0] + ' ' + d[1] + ' ' + b, stroke: s[0] || o.branches[Math.min(i, n - 1)].coul, 'stroke-width': s[1], fill: 'none', 'stroke-linecap': 'round' })); } });
      } else {
        o.branches.forEach(function (x, i) { (x.coeur === 2 ? cs : [cs[x.coeur || 0]]).forEach(function (c) { trait(c, bs[i], '#fff', t * 0.2); trait(c, bs[i], x.coul, t * 0.11); }); });
      }
    }
    placer(); if (window.ResizeObserver) { suivi = new ResizeObserver(function () { placer(); }); suivi.observe(z); } else addEventListener('resize', placer);
    return { zone: z, noeud: function (id) { return B[id]; }, placer: placer, fin: function () { if (suivi) suivi.disconnect(); else removeEventListener('resize', placer); } };
  };
})();
