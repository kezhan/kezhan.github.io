/* LA CARTE DU MONDE, pour toucher les choses à leur vraie place. Un continent n'est pas « accroché » au monde : on le montre là où il est.
 *   var g = CarteDuMonde(zone, { fond: '<svg…>' (GRANDES_IMAGES.fond), cadre: [ouest, nord, est, sud] ou { debout, couche }, lieux: { id: [lon, lat] }, bulles: true | false, branches: [comme GrandeCarte], toucher: function (id, bouton) { } });
 *   bulles faux : le nom est posé sur la terre (les continents) ; vrai : une image au bord, et un fil fin jusqu'à l'endroit exact (les pays), comme dans un atlas.
 * Mêmes réponses que GrandeCarte : noeud, placer, fin ; et marquer(id, oui) : la terre retrouvée est en couleur, les autres sont pâles. Se sert aussi de grande-carte.css. */
window.CarteDuMonde = (function () {
  'use strict';
  var H1 = 1.08;      // la même hauteur que dans GRANDES_IMAGES
  var PLACES = { debout: [[24, 13], [76, 13], [24, 86], [76, 86]], couche: [[11, 24], [11, 76], [89, 24], [89, 76]] }, ORDRES = [];
  [0, 1, 2, 3].forEach(function (a) { [0, 1, 2, 3].forEach(function (b) { [0, 1, 2, 3].forEach(function (c) { if (a !== b && b !== c && a !== c) ORDRES.push([a, b, c]); }); }); });
  function el(b, c, t) { var e = document.createElement(b); if (c) e.className = c; if (t != null) e.textContent = t; return e; }
  return function (zone, o) {
    var z = el('div', 'gc gm' + (o.bulles ? ' gm-pays' : ' gm-terres')), f = el('div', 'gm-fond'), fils = document.createElementNS('http://www.w3.org/2000/svg', 'svg'), B = {}, suivi = null; f.innerHTML = o.fond; fils.setAttribute('aria-hidden', 'true'); z.appendChild(f); z.appendChild(fils); zone.appendChild(z);
    var s = f.firstChild; s.removeAttribute('viewBox');
    o.branches.forEach(function (x) {
      var b = el('button', 'gc-branche' + (x.part >= 1 ? ' gc-pleine' : '') + (x.ici ? ' gc-ici' : '')), v = el('span', 'gc-vue'), d = el('span', 'gc-dessin'); b.type = 'button'; b.dataset.id = x.id; b.style.setProperty('--c', x.coul); b.style.setProperty('--part', x.part || 0); d.innerHTML = x.html; v.appendChild(d); b.appendChild(v); b.appendChild(el('b', 'gc-nom', x.nom));
      b.setAttribute('aria-label', x.nom + (x.part >= 1 ? ', tout allumé' : x.part > 0 ? ', commencé' : '')); b.onclick = function () { o.toucher(x.id, b); }; z.appendChild(b); B[x.id] = b;
      if (x.part >= 1) v.insertAdjacentHTML('beforeend', '<svg class="gc-astre" viewBox="0 0 24 24" aria-hidden="true"><path d="M12 2.500l2.900 6 6.600.900-4.800 4.600 1.200 6.500L12 17.300l-5.900 3.200 1.200-6.500L2.500 9.400l6.600-.900z"/></svg>');
    });
    function terre(id) { var x = o.branches.filter(function (b) { return b.id === id; })[0]; return x && f.querySelector('[data-terre="' + x.nom + '"]'); }
    if (!o.bulles) f.addEventListener('click', function (e) { var p = e.target.closest && e.target.closest('[data-terre]'), x = p && o.branches.filter(function (b) { return b.nom === p.dataset.terre; })[0]; if (x) o.toucher(x.id, B[x.id]); });
    function placer() {
      var W = z.clientWidth, H = z.clientHeight; if (!W || !H) return; var couche = W > H * 1.05, sens = couche ? 'couche' : 'debout', c = o.cadre[sens] || o.cadre, nom = Math.max(15, Math.min(22, Math.min(W, H) / 28));
      var t = o.bulles ? Math.max(54, Math.min(150, couche ? H / 3.1 - nom * 1.4 : H / 4.6 - nom, W / (couche ? 5.5 : 3.1))) : Math.max(46, Math.min(84, H / 8, W / 8)), w = c[2] - c[0], h = (c[1] - c[3]) * H1, k = Math.min(W / w, H / h), X = W / 2 - k * (c[0] + c[2]) / 2, Y = H / 2 + k * H1 * (c[1] + c[3]) / 2;
      z.style.setProperty('--t', Math.round(t) + 'px'); z.style.setProperty('--nom', nom.toFixed(1) + 'px'); z.dataset.sens = sens; s.setAttribute('width', W); s.setAttribute('height', H); s.firstChild.setAttribute('transform', 'translate(' + X.toFixed(1) + ' ' + Y.toFixed(1) + ') scale(' + k.toFixed(3) + ')'); fils.setAttribute('viewBox', '0 0 ' + W + ' ' + H); fils.textContent = '';
      function px(q) { return [X + k * q[0], Y - k * H1 * q[1]]; }
      function met(e, a) { var l = e.offsetWidth / 2 + 4, m = e.offsetHeight / 2 + 4, q = [Math.max(l, Math.min(W - l, a[0])), Math.max(m, Math.min(H - m, a[1]))]; e.style.left = q[0] + 'px'; e.style.top = q[1] + 'px'; return q; }
      if (!o.bulles) return o.branches.forEach(function (x) { met(B[x.id], px(o.lieux[x.id])); });
      // chaque image va au bord le plus proche de son pays : le plus court de tous les partages, pour que les fils ne se croisent pas
      var P = o.branches.map(function (x) { return px(o.lieux[x.id]); }), L = PLACES[sens].map(function (q) { return [q[0] * W / 100, q[1] * H / 100]; }), mieux = ORDRES.map(function (r) { return [r, r.reduce(function (n, j, i) { return n + Math.hypot(P[i][0] - L[j][0], P[i][1] - L[j][1]); }, 0)]; }).sort(function (a, b) { return a[1] - b[1]; })[0][0], traits = '';
      o.branches.forEach(function (x, i) { var a = met(B[x.id], L[mieux[i]]), p = P[i]; a = [a[0], a[1] - nom * 0.7]; traits += '<path d="M' + a + 'L' + p + '" stroke="#fff" stroke-width="7"/><path d="M' + a + 'L' + p + '" stroke="' + x.coul + '" stroke-width="3.500"/><circle cx="' + p[0] + '" cy="' + p[1] + '" r="8" fill="' + x.coul + '" stroke="#fff" stroke-width="3.500"/>'; });
      fils.innerHTML = '<g fill="none" stroke-linecap="round">' + traits + '</g>';
    }
    placer(); if (window.ResizeObserver) { suivi = new ResizeObserver(function () { placer(); }); suivi.observe(z); } else addEventListener('resize', placer);
    return { zone: z, noeud: function (id) { return B[id]; }, placer: placer, marquer: function (id, oui) { var p = terre(id); if (p) p.classList.toggle('pale', !oui); }, fin: function () { if (suivi) suivi.disconnect(); else removeEventListener('resize', placer); } };
  };
})();
