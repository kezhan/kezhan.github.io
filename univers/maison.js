/* UNE MAISON ET SES PIÈCES : « ces choses vont ensemble ». On voit la maison coupée en deux ; les pièces se touchent, aucun trait entre elles, aucune n'est la première. Cinq pièces, quatre (la dernière au grenier), ou deux maisons qui partagent une pièce (4 + 1 + 3).
 *   var g = Maison(zone, { toits: [couleur] | [couleur, couleur], noms: ['Physique', 'Chimie'] (deux maisons), branches: [{ id, nom, html (la scène), coul, coeur (0, 1, 2 : aux deux), lampes: [true, false…], part (0 à 1), ici (la pièce conseillée) }], centre: true (pas de jardin gardé à droite), toucher: function (id, bouton) { } });
 * Chaque lampe du plafond est une idée ; elle s'allume quand l'enfant l'a découverte. Tant que rien n'est allumé, pas de lampes : éteintes, personne ne les comprend (essai à l'aveugle).
 *   Piece(zone, { fond (la scène), coul, branches: [{ id, nom, html, part }], toucher }) : on est entré ; les idées sont des tableaux au mur.
 * Mêmes réponses que GrandeCarte : noeud, placer, fin ; g.jardin : [x, y, largeur, hauteur], la place libre dehors. Feuille de style : maison.css. */
(function () {
  'use strict';
  var N = '#1d2342', MUR = '#fff3dc', ASTRE = '<svg class="gc-astre" viewBox="0 0 24 24" aria-hidden="true"><path d="M12 2.500l2.900 6 6.600.900-4.800 4.600 1.200 6.500L12 17.300l-5.900 3.200 1.200-6.500L2.500 9.400l6.600-.900z"/></svg>';
  function el(b, c, t) { var e = document.createElement(b); if (c) e.className = c; if (t != null) e.textContent = t; return e; }
  // les noms tiennent dans leur pièce : tous un peu plus petits (jamais sous 15 px), et sur deux lignes si cela ne suffit pas
  function ajuster(z, nom) {
    var l = [].slice.call(z.querySelectorAll('.gc-branche')).map(function (b) { var t = b.querySelector('.gc-nom'); t.classList.remove('serre'); return [t, b.clientWidth - 6]; }), k = 1; if (!l.length) return;
    l.forEach(function (x) { if (x[0].offsetWidth > x[1]) k = Math.min(k, x[1] / x[0].offsetWidth); }); if (k === 1) return; z.style.setProperty('--nom', Math.max(15, Math.floor(nom * k * 10) / 10) + 'px');
    l.forEach(function (x) { x[0].classList.toggle('serre', x[0].offsetWidth > x[1]); });
  }
  function suivre(z, placer) { placer(); if (document.fonts && document.fonts.status === 'loading') document.fonts.ready.then(function () { if (z.isConnected) placer(); }); if (window.ResizeObserver) { var s = new ResizeObserver(function () { placer(); }); s.observe(z); return function () { s.disconnect(); }; } addEventListener('resize', placer); return function () { removeEventListener('resize', placer); }; }
  function bouton(x, z, f) {
    var b = el('button', 'gc-branche' + (x.part >= 1 ? ' gc-pleine' : '')), v = el('span', 'gc-vue'), d = el('span', 'gc-dessin'), n = el('b', 'gc-nom', x.nom); b.type = 'button'; b.dataset.id = x.id; b.style.setProperty('--c', x.coul); d.innerHTML = x.html || ''; v.appendChild(d); b.appendChild(v); b.appendChild(n);
    b.setAttribute('aria-label', x.nom + (x.part >= 1 ? ', tout allumé' : x.part > 0 ? ', commencé' : '')); if (x.part >= 1) n.insertAdjacentHTML('beforeend', ASTRE); b.style.setProperty('--part', x.part || 0); if (x.ici) b.classList.add('gc-ici'); b.onclick = function () { f(x.id, b); }; z.appendChild(b); return b;
  }
  function pts(l) { return 'M' + l.map(function (q) { return q[0].toFixed(1) + ' ' + q[1].toFixed(1); }).join('L'); }
  function clair(k, f) { return 'rgb(' + [1, 3, 5].map(function (i) { var v = parseInt(k.substr(i, 2), 16); return Math.round(f > 0 ? v + (255 - v) * f : v * (1 + f)); }) + ')'; }
  function arbre(x, y, z, k) { return '<g transform="translate(' + x.toFixed(1) + ' ' + y.toFixed(1) + ') scale(' + z.toFixed(2) + ')"><path d="M-5 0V-40H5V0Z" fill="#a86f3c" stroke="' + N + '" stroke-width="2.500"/><path d="M0 -112Q24 -112 26 -90 44 -80 34 -58 26 -38 0 -40 -26 -38 -34 -58 -44 -80 -26 -90 -24 -112 0 -112Z" fill="' + k + '" stroke="' + N + '" stroke-width="2.500"/><path d="M-20 -78Q-16 -94 -4 -98" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round" opacity=".45"/></g>'; }
  function fleurs(x0, x1, y) { var s = '', k = ['#ff8fb0', '#ffc62e', '#fff', '#8f6be0'], i = 0, x; for (x = x0; x < x1; x += 43, i++) s += '<g transform="translate(' + (x + (i % 3) * 7) + ' ' + (y + (i % 2) * 5) + ')"><path d="M0 0V7" stroke="#3b8a4c" stroke-width="2"/><circle r="4" fill="' + k[i % 4] + '" stroke="' + N + '" stroke-width="1.200"/><circle r="1.400" fill="#e0951b"/></g>'; return s; }
  // un toit : une bande épaisse de tuiles, posée sur ses points
  function toit(l, k, e) { var d = pts(l); return '<path d="' + d + '" fill="none" stroke="' + N + '" stroke-width="' + (e + 5) + '" stroke-linejoin="round" stroke-linecap="round"/><path d="' + d + '" fill="none" stroke="' + k + '" stroke-width="' + e + '" stroke-linejoin="round" stroke-linecap="round"/><path d="' + d + '" fill="none" stroke="' + clair(k, -0.24) + '" stroke-width="' + e + '" stroke-dasharray="2 ' + Math.round(e * 0.8) + '"/><path d="' + d + '" fill="none" stroke="' + clair(k, 0.3) + '" stroke-width="' + (e * 0.22).toFixed(1) + '" stroke-dasharray="' + Math.round(e * 0.5) + ' ' + Math.round(e * 0.3 + 2) + '"/>'; }
  function cheminee(x, y, h) { return '<rect x="' + (x - 11) + '" y="' + (y - h) + '" width="22" height="' + (h + 24) + '" fill="#e2835a" stroke="' + N + '" stroke-width="2.500"/><path d="M' + (x - 11) + ' ' + (y - h + 13) + 'h22M' + (x - 2) + ' ' + (y - h + 13) + 'v10" stroke="' + N + '" stroke-width="1.300" opacity=".5"/><rect x="' + (x - 14) + '" y="' + (y - h - 6) + '" width="28" height="8" rx="2" fill="#fff" stroke="' + N + '" stroke-width="2.500"/>'; }
  // une maison : [x, y du haut du toit, largeur, y du bord du toit, y du sol, demi-faîte (0 : pointu)] ; ses pièces sont posées dessus
  function maison(m, k, e, ep) {
    var x = m[0], h = m[1], l = m[2], b = m[3], s = m[4], f = m[5], c = x + l / 2, haut = f ? [[c - f, h], [c + f, h]] : [[c, h]];
    return cheminee(x + l * (f ? 0.74 : 0.8), h + (b - h) * (f ? 0 : 0.58), f ? 22 : 34 + e * 0.6) + '<path d="' + pts([[x - ep, s], [x - ep, b]].concat(haut, [[x + l + ep, b], [x + l + ep, s]])) + 'Z" fill="' + MUR + '" stroke="' + N + '" stroke-width="3" stroke-linejoin="round"/>';
  }
  function bordToit(m, k, e, ep) { var x = m[0], h = m[1], l = m[2], b = m[3], f = m[5], c = x + l / 2, o = e * 0.35, q = f ? (b - h) / (c - f - x) : (b - h) / (l / 2), d = ep + e * 0.7; return toit([[x - d, b + d * q * 0.6 - o]].concat(f ? [[c - f, h - o], [c + f, h - o]] : [[c, h - o]], [[x + l + d, b + d * q * 0.6 - o]]), k, e); }

  window.Maison = function (zone, o) {
    var z = el('div', 'gc ma'), deux = o.toits.length > 1, fond = document.createElementNS('http://www.w3.org/2000/svg', 'svg'), devant = fond.cloneNode(), B = {}, noms = [], R = { zone: z, jardin: null }; fond.setAttribute('aria-hidden', 'true'); devant.setAttribute('aria-hidden', 'true'); devant.setAttribute('class', 'ma-devant'); zone.appendChild(z); z.appendChild(fond);
    o.branches.forEach(function (x) { var b = B[x.id] = bouton(x, z, o.toucher), g; if (x.lampes && x.lampes.some(Boolean)) { g = el('span', 'ma-lampes'); x.lampes.forEach(function (y) { g.appendChild(el('i', y ? 'la' : '')); }); b.insertBefore(g, b.lastChild); } });
    z.appendChild(devant); if (deux) o.noms.forEach(function (n) { var e = el('span', 'ma-enseigne', n); z.appendChild(e); noms.push(e); });
    function poser(x, l, t, w, h, coupe, lampe, ech) { var b = B[x.id], s = b.style; s.left = l + 'px'; s.top = t + 'px'; s.width = w + 'px'; s.height = h + 'px'; s.clipPath = coupe ? 'polygon(' + coupe + ')' : ''; s.setProperty('--ech', ech || 1); s.setProperty('--lh', (lampe ? lampe[1] : 0) + 'px'); s.setProperty('--lx', (lampe ? lampe[0] : 50) + '%'); }
    function placer() {
      var W = z.clientWidth, H = z.clientHeight; if (!W || !H) return; var couche = W > H * 1.35, bas = H < 330, ep = bas ? 5 : 7, e = Math.max(11, Math.min(22, Math.min(W, H) / 28)), nom = Math.max(15, Math.min(24, Math.min(W, H * 1.2) / 27)), T = e + (bas ? 6 : 12), svg = '', dev = '', L = o.branches, quatre = L.length === 4, x, l, s, h, b, f, M = [], i, x2, w, p, v;
      z.style.setProperty('--nom', nom.toFixed(1) + 'px'); z.style.setProperty('--t', Math.round(bas ? 62 : Math.min(120, Math.min(W, H) / 5)) + 'px'); z.dataset.sens = couche ? 'couche' : 'debout'; z.classList.toggle('ma-basse', bas);
      if (!deux && !couche) {            // debout : le grenier, puis deux et deux
        s = H - 62; l = Math.min(W - 2 * (e * 1.4 + ep) - 4, (s - T) * 0.86); x = (W - l) / 2; h = s - T; b = T + h * 0.2; f = h * 0.38; i = (s - T - f - 2 * ep) / 2; M = [[x, T, l, b, s, 0]];
        poser(L[quatre ? 3 : 2], x, T + e * 0.4, l, f - e * 0.4, '50% 0,100% ' + ((b - T) / f * 100 + 4) + '%,100% 100%,0 100%,0 ' + ((b - T) / f * 100 + 4) + '%', [79, f * 0.42], 0.86);
        (quatre ? [[0, 0, 0], [1, 1, 0], [2, 0, 1, 1]] : [[0, 0, 0], [1, 1, 0], [3, 0, 1], [4, 1, 1]]).forEach(function (q) { poser(L[q[0]], x + q[1] * (l + ep) / 2, T + f + ep + q[2] * (i + ep), q[3] ? l : (l - ep) / 2, i); }); R.jardin = [x, s + 4, l, H - s - 6];
      } else if (!deux) {      // couché : deux sous le toit, trois en bas, et le jardin à droite
        s = H - (bas ? 14 : 34); l = Math.min(W - (o.centre ? 2 * (e * 1.6 + ep) + 60 : bas ? 170 : 230), (s - T) * 2.6); x = Math.max(e + ep + 6, (W - l) / 2 - (o.centre ? 0 : bas ? 50 : 60)); h = s - T; f = h * 0.49; b = T + h * 0.27; i = l * 0.3; M = [[x, T, l, b, s, i]];
        w = (l - ep) / 2; p = (l / 2 - i) / w * 100; v = (b - T) / f * 100 + 3; poser(L[0], x, T + e * 0.3, w, f - e * 0.3, p + '% 0,100% 0,100% 100%,0 100%,0 ' + v + '%', [28, f * 0.2]); poser(L[quatre ? 3 : 2], x + w + ep, T + e * 0.3, w, f - e * 0.3, '0 0,' + (100 - p) + '% 0,100% ' + v + '%,100% 100%,0 100%', [74, f * 0.2]);
        if (!quatre) w = (l - 2 * ep) / 3; (quatre ? [1, 2] : [3, 1, 4]).forEach(function (k, j) { poser(L[k], x + j * (w + ep), T + f + ep, w, h - f - ep); }); R.jardin = [x + l + ep + e, s - 120, W - x - l - ep - e, 120];
      } else {
        var A = L.filter(function (y) { return y.coeur === 0; }), C = L.filter(function (y) { return y.coeur === 1; }), D = L.filter(function (y) { return y.coeur === 2; })[0];
        if (!couche) {      // debout : deux maisons côte à côte, et le bas est à toutes les deux
          s = H - 62; T += nom * 0.8; l = Math.min((W - 2 * (e * 1.4 + ep) - 4 - ep * 3) / 2, (s - T) * 0.62); x = (W - 2 * l - 3 * ep) / 2; i = (s - T - 4 * ep) / 5.35; f = i * 1.35; b = T + f * 0.62; x2 = x + l + 3 * ep; var T2 = T + i + ep;
          M = [[x, T, l, b, s, 0], [x2, T2, l, T2 + f * 0.62, s, 0]]; [[A, x, T], [C, x2, T2]].forEach(function (q) { q[0].forEach(function (y, j) { if (!j) poser(y, q[1], q[2] + e * 0.4, l, f - e * 0.4, '50% 0,100% 64%,100% 100%,0 100%,0 64%', [50, f * 0.17], 0.7); else poser(y, q[1], q[2] + f + ep + (j - 1) * (i + ep), l, i); }); });
          poser(D, x, s - i, 2 * l + 3 * ep, i); R.jardin = [x, s + 4, 2 * l + 3 * ep, H - s - 6];
        } else {            // couché : une maison de chaque côté, la pièce commune entre les deux
          s = H - (bas ? 14 : 40); T += bas ? 6 : nom * 0.7; h = s - T; w = Math.min((W - 2 * (e + ep) - 8 * ep) / 5, h * 0.62 + (bas ? 60 : 0)); l = 2 * w + ep; x = (W - 5 * w - 8 * ep) / 2; x2 = x + l + 6 * ep + w; f = h * 0.52; b = T + h * 0.3; i = l * 0.27;
          M = [[x, T, l, b, s, i], [x2, T, l, b, s, i]]; p = (l / 2 - i) / w * 100; v = (b - T) / f * 100 + 3;
          poser(A[0], x, T + e * 0.3, w, f - e * 0.3, p + '% 0,100% 0,100% 100%,0 100%,0 ' + v + '%', [34, f * 0.2]); poser(A[1], x + w + ep, T + e * 0.3, w, f - e * 0.3, '0 0,' + (100 - p) + '% 0,100% ' + v + '%,100% 100%,0 100%', [66, f * 0.2]); poser(A[2], x, T + f + ep, w, h - f - ep); poser(A[3], x + w + ep, T + f + ep, w, h - f - ep);
          poser(C[0], x2, T + e * 0.3, l, f - e * 0.3, p / 2.1 + '% 0,' + (100 - p / 2.1) + '% 0,100% ' + v + '%,100% 100%,0 100%,0 ' + v + '%', [50, e * 0.6]); poser(C[1], x2, T + f + ep, w, h - f - ep); poser(C[2], x2 + w + ep, T + f + ep, w, h - f - ep);
          var m0 = T + f + ep - e; dev = '<path d="' + pts([[x + l + ep * 1.5, m0], [x2 - ep * 1.5, m0]]) + '" stroke="' + N + '" stroke-width="' + (e * 0.7 + 5) + '"/><path d="' + pts([[x + l + ep, m0], [x2 - ep, m0]]) + '" stroke="#f0a24a" stroke-width="' + e * 0.7 + '"/>';
          svg = '<rect x="' + (x + l) + '" y="' + m0 + '" width="' + (x2 - x - l) + '" height="' + (s - m0) + '" fill="' + MUR + '" stroke="' + N + '" stroke-width="3"/>'; poser(D, x + l + 3 * ep, T + f + ep, w, h - f - ep); R.jardin = [x + l + ep * 2, bas ? 2 : T, x2 - x - l - 4 * ep, m0 - T - e];
        }
      }
      var sol = '<path d="M-20 ' + (s - 16) + 'Q' + W * 0.22 + ' ' + (s - 40) + ' ' + W * 0.5 + ' ' + (s - 14) + 'T' + (W + 20) + ' ' + (s - 20) + 'V' + (H + 40) + 'H-20Z" fill="#a8dba0"/><path d="M-20 ' + (s + 1) + 'Q' + W * 0.3 + ' ' + (s - 7) + ' ' + W * 0.6 + ' ' + s + 'T' + (W + 20) + ' ' + (s - 3) + 'V' + (H + 40) + 'H-20Z" fill="#7cc47a"/>', g0 = M[0][0], z0 = Math.min(1.5, H / 330), ar = '', k = [clair('#4fae6a', 0.1), '#63b85f', '#8cc152'];
      for (i = g0 - e - 38 * z0; i > -30; i -= 72 * z0) ar += arbre(i, s - 2, z0 * (0.72 + ((Math.round(i) % 3 + 3) % 3) * 0.14), k[(Math.round(i) % 3 + 3) % 3]); var g1 = M[M.length - 1][0] + M[M.length - 1][2] + e; if (W - g1 > 110 * z0 && !(R.jardin && R.quand)) ar += arbre(W - 34 * z0, s - 2, z0 * 0.8, k[1]);
      fond.setAttribute('viewBox', '0 0 ' + W + ' ' + H); devant.setAttribute('viewBox', '0 0 ' + W + ' ' + H);
      fond.innerHTML = sol + ar + M.map(function (m, j) { return maison(m, o.toits[j], e, ep); }).join('') + svg; devant.innerHTML = dev + M.map(function (m, j) { return bordToit(m, o.toits[j], e, ep); }).join('') + (H - s > 24 ? fleurs(14, W, s + 11) : '');
      noms.forEach(function (n, j) { n.style.setProperty('--c', o.toits[j]); n.style.left = M[j][0] + M[j][2] / 2 + 'px'; n.style.top = M[j][1] - e * 0.35 + 'px'; });
      ajuster(z, nom); if (R.quand) R.quand();
    }
    R.noeud = function (id) { return B[id]; }; R.placer = placer; R.fin = suivre(z, placer); return R;
  };

  window.Maison.outils = { el: el, suivre: suivre, ajuster: ajuster, bouton: bouton, clair: clair };

  window.Piece = function (zone, o) {
    var z = el('div', 'gc ma ma-dedans'), f = el('div', 'ma-fond'), B = {}, n = o.branches.length, R = { zone: z }; f.innerHTML = o.fond || ''; z.style.setProperty('--c', o.coul); zone.appendChild(z); z.appendChild(f); o.branches.forEach(function (x) { B[x.id] = bouton(x, z, o.toucher); });
    function placer() {
      var W = z.clientWidth, H = z.clientHeight; if (!W || !H) return; var couche = W > H * 1.05, bas = H < 330, nom = Math.max(16, Math.min(25, Math.min(W, H * 1.2) / 26)), l = bas ? W * 0.6 : W, cols = couche ? n : 2, rangs = Math.ceil(n / cols), part = bas ? 0.92 : couche ? 0.5 : 0.62, t = Math.min(230, l / cols - 26, H * part / rangs - nom * 1.9 - 12), i, r, c, m;
      z.style.setProperty('--t', Math.round(t) + 'px'); z.style.setProperty('--nom', nom.toFixed(1) + 'px'); z.dataset.sens = couche ? 'couche' : 'debout'; z.classList.toggle('ma-basse', bas);
      for (i = 0; i < n; i++) { r = Math.floor(i / cols); c = i % cols; m = Math.min(cols, n - r * cols); var pas = Math.min(l / m, t * 1.7), s = B[o.branches[i].id].style; s.width = t + 'px'; s.left = l / 2 + (c - (m - 1) / 2) * pas - t / 2 + 'px'; s.top = Math.max(16, (H * part - rangs * (t + nom * 1.9)) / (rangs + 1)) * (r + 1) + r * (t + nom * 1.9) + (couche && !bas && c % 2 ? H * 0.03 : 0) + 'px'; }
      f.style.left = bas ? '58%' : '0'; f.style.top = bas ? '0' : (H * (couche ? 0.58 : 0.63)) + 'px';
    }
    R.noeud = function (id) { return B[id]; }; R.placer = placer; R.fin = suivre(z, placer); return R;
  };
})();
