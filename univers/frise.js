/* LA FRISE : « ceci est venu avant ». Une flèche toute droite, de gauche à droite (de haut en bas sur un téléphone debout), des dates dessus, et quelqu'un au bout.
 *   var g = Frise(zone, { branches: [{ id, nom, html (la scène), coul, part, lampes, date }], entre: true (la date est à la limite, avant l'époque) | false (elle est sous l'image), bout: { html, nom } | null, toucher });
 * Mêmes réponses que GrandeCarte : noeud, placer, fin. Feuille de style : maison.css ; se sert de maison.js. */
window.Frise = function (zone, o) {
  'use strict';
  var U = window.Maison.outils, el = U.el, N = '#1d2342', z = el('div', 'gc ma fr' + (o.entre ? ' fr-epoques' : ' fr-images')), svg = document.createElementNS('http://www.w3.org/2000/svg', 'svg'), B = {}, D = {}, bout = null, n = o.branches.length, R = { zone: z, jardin: null }; svg.setAttribute('aria-hidden', 'true'); zone.appendChild(z); z.appendChild(svg);
  o.branches.forEach(function (x) { var b = B[x.id] = U.bouton(x, z, o.toucher), g; if (x.lampes && x.lampes.some(Boolean)) { g = el('span', 'ma-lampes'); x.lampes.forEach(function (y) { g.appendChild(el('i', y ? 'la' : '')); }); b.insertBefore(g, b.lastChild); } if (x.date) { D[x.id] = el('span', 'fr-date', x.date); D[x.id].style.setProperty('--c', x.coul); z.appendChild(D[x.id]); } });
  if (o.bout) { bout = el('span', 'fr-bout'); bout.innerHTML = o.bout.html; bout.appendChild(el('b', '', o.bout.nom)); z.appendChild(bout); }
  function placer() {
    var W = z.clientWidth, H = z.clientHeight; if (!W || !H) return; var couche = W > H * (o.entre ? 1.35 : 1.05), bas = H < 330, nom = Math.max(15, Math.min(23, Math.min(W, H * 1.2) / 27)), e = bas ? 30 : Math.max(30, Math.min(46, Math.min(W, H) / 13)), s = '', i, a, l, m, f = e * 1.25;
    z.style.setProperty('--nom', nom.toFixed(1) + 'px'); z.dataset.sens = couche ? 'couche' : 'debout'; z.classList.toggle('ma-basse', bas);
    function met(b, x, y, w, h) { b = b.style; b.left = x + 'px'; b.top = y + 'px'; b.width = w + 'px'; b.height = h + 'px'; }
    function bande(x, y, w, h, k) { s += '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" fill="' + k + '"/>'; }
    if (couche) {
      var tb = bout ? Math.min(bas ? 84 : 150, W * 0.12) : 0, y = H - e * 0.5 - (bas ? 14 : 34), x0 = 10; l = (W - x0 - f - tb - 6) / n; if (bout) { bout.style.display = ''; if (l < 100) { tb = 0; l = (W - x0 - f - 6) / n; bout.style.display = 'none'; } } if (o.entre) { nom = Math.max(15, Math.min(nom, l / 8.8)); z.style.setProperty('--nom', nom.toFixed(1) + 'px'); a = Math.min(y - e / 2 - 8, l * 1.9); y -= (y - e / 2 - 8 - a) / 2; } m = o.entre ? a : Math.min(y - e / 2 - 8, l * 1.05); a = o.entre ? y - e / 2 - 6 - m : Math.max(2, (y - e / 2 - 8 - m) / 2);
      o.branches.forEach(function (x, j) { var w = l - (o.entre ? 0 : 22), g = x0 + j * l + (o.entre ? 0 : 11); met(B[x.id], g, a, w, m); bande(x0 + j * l, y - e / 2, l + 1, e, x.coul); if (!o.entre) s += '<path d="M' + (g + w / 2) + ' ' + (a + m) + 'V' + (y - e / 2) + '" stroke="' + N + '" stroke-width="3"/>'; });
      i = x0 + n * l; s = '<path d="M' + x0 + ' ' + (y - e / 2) + 'H' + i + 'V' + (y - e) + 'L' + (i + f) + ' ' + y + 'L' + i + ' ' + (y + e) + 'V' + (y + e / 2) + 'H' + x0 + 'Z" fill="' + o.branches[n - 1].coul + '" stroke="' + N + '" stroke-width="6" stroke-linejoin="round"/>' + s + '<path d="M' + (i - 1) + ' ' + (y - e) + 'L' + (i + f) + ' ' + y + 'L' + (i - 1) + ' ' + (y + e) + 'Z" fill="' + o.branches[n - 1].coul + '"/>';
      for (a = x0 + 30; a < i; a += 46) s += '<path d="M' + a + ' ' + (y - e * 0.18) + 'l' + e * 0.18 + ' ' + e * 0.18 + 'l' + -e * 0.18 + ' ' + e * 0.18 + '" fill="none" stroke="#fff" stroke-width="3" stroke-linecap="round" stroke-linejoin="round" opacity=".75"/>';
      o.branches.forEach(function (x, j) { var d = D[x.id]; if (!d) return; d.style.top = y + 'px'; d.style.left = Math.max(d.offsetWidth / 2 + 2, x0 + (j + (o.entre ? 0 : 0.5)) * l) + 'px'; });
      if (bout) { a = Math.min(tb * 1.9, H * 0.7); met(bout, i + f + 2, y + e * 0.5 - a, tb, a); }
    } else {
      if (bout) bout.style.display = ''; var hb = bout ? Math.max(78, Math.min(150, H * 0.15)) : 0, X = o.entre ? 58 : Math.max(58, W * 0.17), y0 = 8, lx = X + e / 2 + (o.entre ? 34 : 26); l = (H - y0 - f - hb * 0.55 - 4) / n; if (W > 640) { X = 100; lx = X + e / 2 + 50; }
      o.branches.forEach(function (x, j) { if (o.entre) met(B[x.id], lx, y0 + j * l, W - lx - 12, l); else { m = Math.min(l - 14, W - lx - 20); met(B[x.id], lx + (W - lx - m) / 2, y0 + j * l + (l - m) / 2, m, m); } bande(X - e / 2, y0 + j * l, e, l + 1, x.coul); if (!o.entre) s += '<path d="M' + X + ' ' + (y0 + (j + 0.5) * l) + 'H' + (lx + (W - lx - m) / 2) + '" stroke="' + N + '" stroke-width="3"/>'; });
      i = y0 + n * l; s = '<path d="M' + (X - e / 2) + ' ' + y0 + 'V' + i + 'H' + (X - e) + 'L' + X + ' ' + (i + f) + 'L' + (X + e) + ' ' + i + 'H' + (X + e / 2) + 'V' + y0 + 'Z" fill="' + o.branches[n - 1].coul + '" stroke="' + N + '" stroke-width="6" stroke-linejoin="round"/>' + s + '<path d="M' + (X - e) + ' ' + (i - 1) + 'L' + X + ' ' + (i + f) + 'L' + (X + e) + ' ' + (i - 1) + 'Z" fill="' + o.branches[n - 1].coul + '"/>';
      for (a = y0 + 34; a < i; a += 46) s += '<path d="M' + (X - e * 0.18) + ' ' + a + 'l' + e * 0.18 + ' ' + e * 0.18 + 'l' + e * 0.18 + ' ' + -e * 0.18 + '" fill="none" stroke="#fff" stroke-width="3" stroke-linecap="round" stroke-linejoin="round" opacity=".75"/>';
      o.branches.forEach(function (x, j) { var d = D[x.id]; if (!d) return; d.style.left = Math.max(d.offsetWidth / 2 + 2, X) + 'px'; d.style.top = Math.max(d.offsetHeight / 2 + 2, y0 + (j + (o.entre ? 0 : 0.5)) * l) + 'px'; });
      if (bout) { a = hb + f - 6; met(bout, X + e + 4, i + 4, a * 0.8, H - i - 6); }
    }
    svg.setAttribute('viewBox', '0 0 ' + W + ' ' + H); svg.innerHTML = s; if (o.entre) U.ajuster(z, nom); if (R.quand) R.quand();
  }
  R.noeud = function (id) { return B[id]; }; R.placer = placer; R.fin = U.suivre(z, placer); return R;
};
/* L'ESCALIER : « ceci aide à faire cela ». Une marche porte la suivante, avec une flèche de l'une à l'autre. Seulement quand c'est vrai.
 *   var g = Escalier(zone, { branches: [{ id, nom, html, coul }], bas: { html }, toucher }); */
window.Escalier = function (zone, o) {
  'use strict';
  var U = window.Maison.outils, el = U.el, N = '#1d2342', z = el('div', 'gc ma es'), svg = document.createElementNS('http://www.w3.org/2000/svg', 'svg'), B = {}, n = o.branches.length, bas = el('span', 'es-qui'), R = { zone: z }; svg.setAttribute('aria-hidden', 'true'); zone.appendChild(z); z.appendChild(svg); bas.innerHTML = o.bas.html; z.appendChild(bas); o.branches.forEach(function (x) { B[x.id] = U.bouton(x, z, o.toucher); });
  function placer() {
    var W = z.clientWidth, H = z.clientHeight; if (!W || !H) return; var nom = Math.max(15, Math.min(24, Math.min(W, H * 1.2) / 26)), q = Math.min(W * 0.16, H * 0.26, 130), x0 = W > 600 ? q * 0.9 : 6, l = Math.min((W - x0 - 8) / n, H * 0.62), s = '', i, sol = H - 14, h1 = Math.max(l * (W > 600 ? 0.62 : 1), H * 0.27) + nom, pas = Math.min((sol - h1 - q * 1.25 - 6) / (n - 1), l * (W > 600 ? 0.9 : 1.35)), x, y, d = Math.max(0, (W - x0 - 8 - n * l) / 2); x0 += d;
    z.style.setProperty('--nom', nom.toFixed(1) + 'px'); s += '<path d="M-20 ' + (sol - 5) + 'H' + (W + 20) + 'V' + (H + 30) + 'H-20Z" fill="#8fce86"/>';
    for (i = 0; i < n; i++) { x = x0 + i * l; y = sol - h1 - i * pas; s += '<path d="M' + x + ' ' + y + 'H' + (x + l) + 'V' + sol + 'H' + x + 'Z" fill="' + U.clair(o.branches[i].coul, 0.62) + '" stroke="' + N + '" stroke-width="3" stroke-linejoin="round"/><rect x="' + (x - 5) + '" y="' + (y - 5) + '" width="' + (l + 5) + '" height="13" rx="4" fill="' + o.branches[i].coul + '" stroke="' + N + '" stroke-width="3"/>'; var b = B[o.branches[i].id].style; b.left = x + 3 + 'px'; b.top = y + 9 + 'px'; b.width = l - 6 + 'px'; b.height = Math.min(sol - y - 10, l + nom * 1.8) + 'px'; }
    for (i = 0; i < n - 1; i++) { x = x0 + (i + 0.62) * l; y = sol - h1 - i * pas - 12; var X = x + l * 0.62, Y = y - pas, t = Math.min(11, l * 0.1); s += '<path d="M' + x + ' ' + y + 'Q' + (x + l * 0.08) + ' ' + (Y - pas * 0.1 - 14) + ' ' + (X - 3) + ' ' + (Y - 3) + '" fill="none" stroke="' + N + '" stroke-width="4.500" stroke-linecap="round" stroke-dasharray="1 9"/><path d="M' + (X - t) + ' ' + (Y - t * 1.2) + 'L' + X + ' ' + Y + 'L' + (X - t * 1.3) + ' ' + (Y + t * 0.5) + '" fill="none" stroke="' + N + '" stroke-width="4.500" stroke-linecap="round" stroke-linejoin="round"/>'; }
    svg.setAttribute('viewBox', '0 0 ' + W + ' ' + H); svg.innerHTML = s; bas.style.width = q + 'px'; bas.style.height = q * 1.2 + 'px'; if (W > 600) { bas.style.left = x0 - q * 0.95 + 'px'; bas.style.top = sol - q * 1.2 + 'px'; } else { bas.style.left = x0 + 2 + 'px'; bas.style.top = sol - h1 - q * 1.2 - 4 + 'px'; }
  }
  R.noeud = function (id) { return B[id]; }; R.placer = placer; R.fin = U.suivre(z, placer); return R;
};
