/* Les gestes de « Drapeaux jumeaux » : ce que l'enfant fait à chaque pas. Un geste ne connaît aucun pays : tout vient de paires.js.
 * G.x = { init(q, e, niv), dessin(q, e, S), lacher(q, e, p, z, Z), touche(q, e, g, Z), tire(q, e, nom, x, y, S, Z), boutons(q, e), presse(q, e, i, Z), coup(q, e, S) }
 *   S = { w, h, large, niv } : la scène, en vrais pixels ; Z = { dit, bruit, anime, fini } ; q.… : les données du pas ; e : l'état.
 *   Dans le dessin : data-p une chose qui se glisse, data-z un endroit où la poser, data-g une chose à toucher, data-t une poignée que l'on tire.
 *   coup : ce que ferait quelqu'un qui sait (pour le robot et pour l'aide). */
(function (R) {
  'use strict';
  var node = typeof require !== 'undefined', D = R.Dessins || node && require('./dessins.js'), T = R.Terres || node && require('./terres.js'), G = {}, r = D.r, c = D.c, t = D.t, a = D.a, p = D.p, dr = D.drapeau, E = '#1d2440';
  var FONCE = '#1b3a4b';
  function borne(x, m, M) { return Math.max(m, Math.min(M, x)); }
  function prise(nom, d, x, y, l, h, plus) { return '<g data-p="' + nom + '" data-x="' + D.n(x) + '" data-y="' + D.n(y) + '" transform="translate(' + D.n(x) + ' ' + D.n(y) + ')" role="button" tabindex="0" aria-label="' + (plus || nom) + '"><rect class="prise" x="' + D.n(-l / 2) + '" y="' + D.n(-h / 2) + '" width="' + D.n(l) + '" height="' + D.n(h) + '" rx="12" fill="transparent"/>' + d + '</g>'; }
  function zone(nom, x, y, l, h, mot, rond) { return '<g data-z="' + nom + '" role="button" tabindex="-1" aria-label="' + (mot || nom) + '"><rect class="cible" x="' + D.n(x) + '" y="' + D.n(y) + '" width="' + D.n(l) + '" height="' + D.n(h) + '" rx="' + (rond || 16) + '" fill="#fff" fill-opacity=".001"/></g>'; }
  function toucher(nom, d, mot, plus) { return '<g data-g="' + nom + '" role="button" tabindex="0" aria-label="' + mot + '"' + (plus || '') + '>' + d + '</g>'; }
  function poignee(nom, x, y, d, mot) { return '<g data-t="' + nom + '" role="slider" tabindex="0" aria-label="' + mot + '" aria-valuemin="0" aria-valuemax="100" aria-valuenow="0" transform="translate(' + D.n(x) + ' ' + D.n(y) + ')"><circle r="26" fill="transparent"/>' + d + '</g>'; }
  function fond(S, f) { return '<rect width="' + S.w + '" height="' + S.h + '" fill="' + (f || 'url(#gCiel)') + '"/>'; }
  function ombre(x, y, l) { return '<ellipse cx="' + D.n(x) + '" cy="' + D.n(y) + '" rx="' + D.n(l) + '" ry="' + D.n(l * 0.13) + '" fill="#0a2d3c" fill-opacity=".18"/>'; }
  function colline(S) { var h = S.h; return '<path d="M0 ' + h * 0.86 + 'Q' + S.w * 0.25 + ' ' + h * 0.74 + ' ' + S.w * 0.55 + ' ' + h * 0.85 + 'T' + S.w + ' ' + h * 0.8 + 'V' + h + 'H0z" fill="url(#gPre)"/>'; }
  function nuage(x, y, k) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + k + ')" fill="#fff" fill-opacity=".85"><ellipse rx="40" ry="14"/><circle cx="-14" cy="-9" r="15"/><circle cx="10" cy="-13" r="19"/></g>'; }
  // une étiquette de papier, centrée ; m : la taille des lettres
  function etiquette(x, y, mot, m, f) { mot = D.dans(mot); var l = mot.length * m * 0.56 + 18; return r(x - l / 2, y - m * 0.8, l, m * 1.6, m * 0.7, f || '#fffaf0', 2) + t(x, y + m * 0.36, m, mot, '', D.lg()); }
  G.etiquette = etiquette;
  function aider(e, x) { e.rates = (e.rates || 0) + 1; return x; }

  /* ---------- superposer : poser un drapeau sur l'autre, tirer le rideau, toucher ce qui change ---------- */
  function placeDrap(q, S) {
    var ra = D.ratio(q.a), rb = D.ratio(q.b), H, M = Math.max(ra, rb), g = {};
    if (S.large) { H = Math.min(S.h * 0.42, (S.w * 0.84) / (ra + rb)); g.a = [S.w * 0.27 - H * ra / 2, S.h * 0.44 - H / 2]; g.b = [S.w * 0.74 - H * rb / 2, S.h * 0.44 - H / 2]; }
    else { H = Math.min(S.h * 0.33, S.w * 0.74 / M); g.a = [S.w * 0.5 - H * ra / 2, S.h * 0.25 - H / 2]; g.b = [S.w * 0.5 - H * rb / 2, S.h * 0.72 - H / 2]; }
    g.H = H; g.G = Math.min(S.h * 0.66, (S.w - 76) / M); g.x = (S.w - g.G * M) / 2; g.y = (S.h - g.G) / 2 - 8; return g;
  }
  G.superposer = {
    init: function (q, e) { e.pose = false; e.k = 1; e.vus = []; },
    dessin: function (q, e, S) {
      var g = placeDrap(q, S), s = fond(S) + nuage(S.w * 0.16, S.h * 0.12, S.w / 520) + nuage(S.w * 0.83, S.h * 0.08, S.w / 640) + colline(S), i;
      if (!e.pose) {
        var f = function (k, q) { return a(q[0], q[1], D.mat(g.H, Math.min(S.h - q[1], g.H * 1.75) + 10) + dr(k, g.H)); }, basA = S.large ? 1e4 : g.b[1] - g.a[1] - 24, la = g.H * D.ratio(q.a), m = borne(g.H * 0.15, 16, 24);
        s += f(q.b, g.b) + zone('b', g.b[0] - 12, g.b[1] - 12, g.H * D.ratio(q.b) + 24, g.H + 24, 'le drapeau ' + q.nb);
        s += etiquette(g.b[0] + g.H * D.ratio(q.b) / 2, g.b[1] + g.H + m * 1.2, q.nb, m) + etiquette(g.a[0] + la / 2, g.a[1] + g.H + m * 1.2, q.na, m);
        return s + a(g.a[0], g.a[1], D.mat(g.H, Math.min(S.h - g.a[1], g.H * 1.75, basA) + 10)) + prise('a', '<g transform="translate(' + D.n(-la / 2) + ' ' + D.n(-g.H / 2) + ')">' + dr(q.a, g.H) + '</g>', g.a[0] + la / 2, g.a[1] + g.H / 2, la, g.H, 'le drapeau ' + q.na);
      }
      var H = g.G, x = g.x, y = g.y, wa = H * D.ratio(q.a), wb = H * D.ratio(q.b), cx = x + wa * e.k;
      s += a(x, y, dr(q.b, H, true)) + '<clipPath id="rideau"><rect x="' + x + '" y="' + (y - 4) + '" width="' + D.n(wa * e.k) + '" height="' + (H + 8) + '"/></clipPath><g clip-path="url(#rideau)">' + a(x, y, dr(q.a, H, true)) + '</g>';
      s += toucher('rien', r(x, y, Math.max(wa, wb), H, 0, 'transparent', 0), 'les deux drapeaux');
      q.diff.forEach(function (d, i) { var z = d.z, X = x + z[0] * wb, l = (z[2] - z[0]) * wb, Y = y + z[1] * H, h = (z[3] - z[1]) * H; if (l < 48) { l = 48; } if (h < 44) { Y -= (44 - h) / 2; h = 44; } if (e.vus.indexOf(i) < 0) s += toucher('d' + i, r(X, Y, l, h, 0, 'transparent', 0) + (d.aussi || []).map(function (u) { return r(x + u[0] * wb - 6, y + u[1] * H - 6, (u[2] - u[0]) * wb + 12, (u[3] - u[1]) * H + 12, 0, 'transparent', 0); }).join(''), 'ici'); });
      q.diff.forEach(function (d, i) { if (e.vus.indexOf(i) < 0) return; var z = d.z, X = x + z[0] * wb, l = (z[2] - z[0]) * wb; s += r(X - 3, y + z[1] * H - 3, l + 6, (z[3] - z[1]) * H + 6, 8, 'none', 5, ' style="stroke:#ffd34d"') ; });
      q.diff.forEach(function (d, i) { if (e.vus.indexOf(i) < 0) return; var z = d.z, m = borne(S.w / 24, 15, 22), l = D.dans(d.mot).length * m * 0.56 + 18, X = borne(x + (z[0] + z[2]) / 2 * wb, l / 2 + 6, S.w - l / 2 - 6); s += etiquette(X, borne(d.haut ? y - m * 1.1 : y + (z[1] + z[3]) / 2 * H, m, S.h - m), d.mot, m, '#ffe48c'); });
      s += '<path d="M' + D.n(cx) + ' ' + (y - 8) + 'V' + D.n(y + H + 14) + '" stroke="#1d2440" stroke-width="3" stroke-dasharray="5 6"/>' + poignee('rideau', borne(cx, 26, S.w - 26), y + H + 26, c(0, 0, 21, '#ffd34d') + p('M-5-6l-6 6l6 6M5-6l6 6l-6 6', '', 3.400), 'le rideau');
      return s;
    },
    lacher: function (q, e, P, z, Z) { e.pose = true; Z.bruit('pose'); Z.dit(q.trouve); },
    touche: function (q, e, g, Z) {
      if (g === 'rien') { Z.bruit('non'); return Z.dit(aider(e, q.indice)); } var i = +g.slice(1); if (e.vus.indexOf(i) >= 0) return; e.vus.push(i); Z.bruit('droit');
      if (e.vus.length === q.diff.length) { e.k = q.mi === undefined ? 0.5 : q.mi; Z.fini(q.oui); } else Z.dit(q.diff[i].dit + ' ' + (q.encore || 'Il y a encore autre chose.'));
    },
    tire: function (q, e, nom, x, y, S) { var g = placeDrap(q, S), wa = g.G * D.ratio(q.a); e.k = borne((x - g.x) / wa, 0, 1); return e.k; },
    pas: function (q, e, nom, d) { e.k = borne(e.k + d * 0.1, 0, 1); },
    coup: function (q, e) { if (!e.pose) return { p: 'a', z: 'b' }; for (var i = 0; i < q.diff.length; i++) if (e.vus.indexOf(i) < 0) return { g: 'd' + i }; }
  };

  /* ---------- un choix en images : un pari (aucune réponse fausse) ou une question (q.bon) ---------- */
  G.choix = {
    init: function (q, e) { e.non = []; },
    dessin: function (q, e, S) { return q.scene(e, S); },
    boutons: function (q, e) { return q.choix.map(function (x, i) { return { i: i, mot: x.mot, ico: x.ico, off: e.non.indexOf(i) >= 0, bon: e.mis === i, pari: q.bon === undefined }; }); },
    presse: function (q, e, i, Z) {
      if (q.bon === undefined) { e.mis = i; Z.bruit('pose'); Z.garder(q.cle, i); return Z.fini(q.oui); }
      Z.resultat(i === q.bon && !e.non.length, !e.non.length); if (i === q.bon) { e.mis = i; Z.bruit('juste'); return Z.fini(q.oui); } e.non.push(i); Z.bruit('non'); Z.dit(q.choix[i].non || q.non);
    },
    coup: function (q) { return { b: q.bon || 0 }; }
  };

  /* ---------- placer : chaque drapeau sur son pays, sur la vraie carte ---------- */
  var BOITES = {};
  function boite(d) { if (BOITES[d]) return BOITES[d]; var m = d.match(/-?[\d.]+/g).map(Number), b = [1e9, 1e9, -1e9, -1e9], i; for (i = 0; i < m.length; i += 2) { b[0] = Math.min(b[0], m[i]); b[1] = Math.min(b[1], m[i + 1]); b[2] = Math.max(b[2], m[i]); b[3] = Math.max(b[3], m[i + 1]); } return BOITES[d] = b; }
  function vueCarte(q, S) {
    var V = T.environs[q.carte], K = q.cadre, tr = S.large ? 0 : Math.min(120, S.h * 0.24), tl = S.large ? Math.min(150, S.w * 0.24) : 0, l = S.w - tl, h = S.h - tr, k = Math.min(l / (K[2] - K[0]), h / (K[3] - K[1]));
    return { V: V, k: k, x: l / 2 - (K[0] + K[2]) / 2 * k, y: h / 2 - (K[1] + K[3]) / 2 * k, l: l, h: h, tl: tl, tr: tr };
  }
  G.placer = {
    init: function (q, e) { e.la = []; },
    dessin: function (q, e, S) {
      var v = vueCarte(q, S), V = v.V, f = function (x, y) { return [v.x + x * v.k, v.y + y * v.k]; }, lw = 1.6 / v.k, s = '<rect width="' + S.w + '" height="' + S.h + '" fill="url(#gCarte)"/><clipPath id="cadreCarte"><rect width="' + D.n(v.l) + '" height="' + D.n(v.h) + '"/></clipPath><g clip-path="url(#cadreCarte)"><g transform="translate(' + D.n(v.x) + ' ' + D.n(v.y) + ') scale(' + v.k.toFixed(4) + ')">', k;
      for (k in V.pays) s += '<path d="' + V.pays[k] + '" fill="#f1e6cb" stroke="#b7a57c" stroke-width="' + lw.toFixed(2) + '" stroke-linejoin="round"' + (k === 'EH' ? ' stroke-dasharray="' + 6 / v.k + ' ' + 5 / v.k + '"' : '') + '/>';
      q.lieux.forEach(function (L) {
        var d = V.pays[L.k.toUpperCase()], mis = e.la.indexOf(L.k) >= 0, b = boite(d), H = b[3] - b[1], W = b[2] - b[0], h = Math.max(H, W / D.ratio(L.k));
        if (mis) s += '<clipPath id="p-' + L.k + '"><path d="' + d + '"/></clipPath><g clip-path="url(#p-' + L.k + ')"><g transform="translate(' + ((b[0] + b[2]) / 2 - h * D.ratio(L.k) / 2) + ' ' + ((b[1] + b[3]) / 2 - h / 2) + ')">' + dr(L.k, h, true) + '</g></g>';
        s += '<path d="' + d + '" fill="' + (mis ? 'none' : '#ffd98a') + '" stroke="#1d2440" stroke-width="' + (2.6 / v.k).toFixed(2) + '" stroke-linejoin="round"' + (mis ? '' : ' class="appel"') + '/>';
      });
      s += '</g>'; var m = borne(S.w / 30, 13, 19);
      (q.noms || []).forEach(function (o) { var z = f(o[1], o[2]); if (z[0] > 20 && z[0] < v.l - 20 && z[1] > 12 && z[1] < v.h - 8) s += t(z[0], z[1], m * 0.86, o[0], o[3] ? '#2b7796' : '#8c7a50', o[3] ? ' font-style="italic"' : ''); });
      q.lieux.forEach(function (L) { var z = f(L.c[0], L.c[1]), R = Math.max(26, (L.r || 0) * v.k); if (e.la.indexOf(L.k) < 0) s += zone(L.k, z[0] - R, z[1] - R, 2 * R, 2 * R, L.indice, R); });
      q.lieux.forEach(function (L) { var z = f(L.e ? L.e[0] : L.c[0], L.e ? L.e[1] : L.c[1]); if (e.la.indexOf(L.k) >= 0) s += etiquette(borne(z[0], 60, v.l - 60), z[1], L.nom, m, '#ffe48c'); });
      s += '</g>' + r(S.large ? v.l : 0, S.large ? 0 : v.h, S.large ? v.tl : S.w, S.large ? S.h : v.tr, 0, '#e7f0ea', 0) + p(S.large ? 'M' + v.l + ' 0V' + S.h : 'M0 ' + v.h + 'H' + S.w, '', 2.400);
      var pl = q.lieux.filter(function (L) { return e.la.indexOf(L.k) < 0; });
      q.lieux.forEach(function (L, i) { if (pl.indexOf(L) < 0) return; var H = S.large ? Math.min(v.tl * 0.8 / D.ratio(L.k), S.h * 0.22) : Math.min(v.tr * 0.62, S.w * 0.38 / D.ratio(L.k)), W = H * D.ratio(L.k), x = S.large ? v.l + v.tl / 2 : S.w * (0.27 + 0.46 * i), y = S.large ? S.h * (0.28 + 0.4 * i) : v.h + v.tr * 0.43; s += prise(L.k, '<g transform="translate(' + D.n(-W / 2) + ' ' + D.n(-H / 2) + ')">' + dr(L.k, H) + '</g>' + t(0, H / 2 + 17, 14.5, L.nom), x, y, Math.max(48, W + 10), Math.max(48, H + 10), 'le drapeau ' + L.nom); });
      return s;
    },
    lacher: function (q, e, P, z, Z) { var L = q.lieux.filter(function (x) { return x.k === P; })[0]; Z.resultat(P === z, !e.rates && !e.la.length); if (P !== z) { Z.bruit('non'); return Z.dit(aider(e, L.indice)); } e.la.push(P); Z.bruit('droit'); if (e.la.length === q.lieux.length) Z.fini(q.oui); else Z.dit(L.dit); },
    coup: function (q, e) { var L = q.lieux.filter(function (x) { return e.la.indexOf(x.k) < 0; })[0]; return L && { p: L.k, z: L.k }; },
    travers: function (q) { return { p: q.lieux[0].k, z: q.lieux[1].k }; }
  };

  /* ---------- remplir : combien de fois le petit pays tient-il dans le grand ? ---------- */
  function deuxPays(g, m, S, place) {      // la même échelle pour les deux ; place : la part laissée en bas
    var A = T.pays[g], B = T.pays[m], a1 = A.b[2] - A.b[0], a2 = A.b[3] - A.b[1], b1 = B.b[2] - B.b[0], b2 = B.b[3] - B.b[1], h = S.h - (place || 0), k = S.large ? Math.min((h - 34) / a2, (S.w - 70) / (a1 + Math.max(b1, 60 / ((h - 34) / a2)))) : Math.min((S.w - 24) / Math.max(a1, b1), (h - 60) / (a2 + b2 * (b2 > a2 * 0.8 ? 1.06 : 0.75))), v = { k: k };
    if (S.large) { v.A = [S.w * 0.42 - (b1 * k + 20) / 2 - (A.b[0] + A.b[2]) / 2 * k, h / 2 - (A.b[1] + A.b[3]) / 2 * k]; v.B = [S.w - 24 - Math.max(b1 * k / 2, 44) - (B.b[0] + B.b[2]) / 2 * k, h * 0.5 - (B.b[1] + B.b[3]) / 2 * k]; }
    else { v.A = [S.w / 2 - (A.b[0] + A.b[2]) / 2 * k, 14 - A.b[1] * k]; v.B = [S.w * 0.5 - (B.b[0] + B.b[2]) / 2 * k, h - 30 - B.b[3] * k]; }
    v.pA = 'translate(' + D.n(v.A[0]) + ' ' + D.n(v.A[1]) + ') scale(' + k.toFixed(4) + ')'; v.pB = 'translate(' + D.n(v.B[0]) + ' ' + D.n(v.B[1]) + ') scale(' + k.toFixed(4) + ')'; v.b1 = b1 * k; v.b2 = b2 * k; v.a1 = a1 * k; v.a2 = a2 * k; return v;
  }
  function terre(P, f, k, lw) { return '<path d="' + P.d + '" fill="' + f + '" stroke="' + E + '" stroke-width="' + ((lw || 2.4) / k).toFixed(3) + '" stroke-linejoin="round"/>' + (P.eau ? '<path d="' + P.eau + '" fill="#8fcfe4" stroke="#3c93b5" stroke-width="' + (1.2 / k).toFixed(3) + '"/>' : ''); }
  var TONS = ['#ffcf5c', '#ff9f6b', '#8fd48a', '#7fc4ee', '#f7a6c1', '#c5a6ee', '#ffe48c'];
  G.remplir = {
    init: function (q, e, niv) { e.dit = niv ? null : 0; e.niv = niv; e.n = 0; },
    boutons: function (q, e) { if (e.dit !== null) return e.n >= 3 && !e.fin ? [{ i: 9, mot: 'Et tout le reste !' }] : []; return q.choix.map(function (x, i) { return { i: i, mot: x + ' fois', pari: true }; }); },
    presse: function (q, e, i, Z) {
      if (e.dit === null) { e.dit = q.choix[i]; Z.bruit('pose'); return Z.dit(q.pose); } if (e.fin) return; var n0 = e.n, N = T.pays[q.g].tuiles.length; e.fin = true;
      Z.anime(140 * (N - n0) + 200, function (u) { var m = Math.min(N, n0 + Math.floor(u * (N - n0) + 0.001)); if (m > e.n) { e.n = m; Z.bruit('pose'); } }, function () { e.n = N; Z.fini(verdictFois(q, e)); });
    },
    dessin: function (q, e, S) {
      var v = deuxPays(q.g, q.m, S), A = T.pays[q.g], B = T.pays[q.m], i, s = '<rect width="' + S.w + '" height="' + S.h + '" fill="#cfe6df"/><g transform="' + v.pA + '">' + terre(A, '#f7efda', v.k), N = A.tuiles.length;
      for (i = 0; i < e.n; i++) s += '<path d="' + A.tuiles[i] + '" fill="' + (i === N - 1 ? 'url(#gHachure)' : TONS[i % TONS.length]) + '" stroke="' + E + '" stroke-width="' + (1.6 / v.k).toFixed(3) + '" stroke-linejoin="round"/>'; s += '</g>';
      var m = borne(S.w / 26, 15, 21), n = Math.min(e.n, N - 1), bx = S.w - 24 - Math.max(v.b1 / 2, 44); s += zone('grand', Math.max(0, v.A[0] + A.b[0] * v.k), Math.max(0, v.A[1] + A.b[1] * v.k), v.a1, v.a2, q.ng) + etiquette(borne(v.A[0] + (A.b[0] + A.b[2]) / 2 * v.k, 60, S.w - 60), Math.max(m, v.A[1] + A.b[1] * v.k + (S.large ? 4 : 8)), q.ng, m);
      if (e.n) s += c(S.large ? 40 : 36, S.large ? 40 : S.h - 40, 28, '#ffd34d') + t(S.large ? 40 : 36, (S.large ? 40 : S.h - 40) + 10, 29, n);
      var X = v.B[0] + (B.b[0] + B.b[2]) / 2 * v.k, Y = v.B[1] + (B.b[1] + B.b[3]) / 2 * v.k, pt = '<g transform="translate(' + D.n(v.B[0] - X) + ' ' + D.n(v.B[1] - Y) + ') scale(' + v.k.toFixed(4) + ')">' + terre(B, '#ffcf5c', v.k) + '</g>';
      if (e.fin || e.dit === null) s += a(X, Y, pt); else s += a(X, Y, pt, 1, ' opacity=".35"') + prise('petit', pt, X, Y, Math.max(56, v.b1 + 8), Math.max(56, v.b2 + 8), q.nm);
      return s + etiquette(S.large ? borne(X, 0, S.w - q.nm.length * m * 0.28 - 14) : X, Math.min(S.h - m, Y + Math.max(24, v.b2 / 2) + m * 0.95), q.nm, m);
    },
    lacher: function (q, e, P, z, Z) { if (e.dit === null || e.fin) return; e.n++; Z.bruit('pose'); var N = T.pays[q.g].tuiles.length; if (e.n >= N) { e.fin = true; return Z.fini(verdictFois(q, e)); } Z.dit(e.n === 1 ? 'Un ! Encore.' : e.n === 2 ? 'Deux !' : e.n === 3 ? 'Trois ! Il reste de la place.' : e.n >= N - 1 ? e.n + ' ! Il ne reste qu’un bout.' : e.n + ' !'); },
    coup: function (q, e) { return e.dit === null ? { b: 1 } : e.n < 3 ? { p: 'petit', z: 'grand' } : { b: 0 }; }
  };
  function verdictFois(q, e) { if (!e.niv) return q.oui; var d = e.dit === q.vrai ? 'Bien vu !' : e.dit < q.vrai ? 'Tu avais dit ' + e.dit + ' : c’est bien plus.' : 'Tu avais dit ' + e.dit + ' : c’est moins.'; return d + ' ' + q.oui; }

  /* ---------- les gens : un point, tant d'habitants ; on imagine d'abord, puis on voit ---------- */
  var POINTS = {};
  function semer(k, N, vide) {      // des points à l'intérieur du pays, toujours les mêmes ; vide : [ordonnée, part] : au nord de cette ligne (le désert), presque personne
    var id = k + N; if (POINTS[id]) return POINTS[id]; var P = T.pays[k], g = 7, l = [], cv = typeof document !== 'undefined' && document.createElement('canvas').getContext('2d'), d = cv && new Path2D(P.d), w = cv && P.eau && new Path2D(P.eau), W = P.b[2] - P.b[0], H = P.b[3] - P.b[1], q = 0; if (!cv) return [];
    function al() { g = g * 16807 % 2147483647; return g / 2147483647; }
    var ec = Math.sqrt(W * H / Math.max(N, 1)) * 0.42; while (l.length < N && q++ < N * 400) { var x = P.b[0] + al() * W, y = P.b[1] + al() * H; if (q % 900 === 0) ec *= 0.85; if (vide && (typeof vide === 'function' ? vide(x, y) && al() > 0.08 : y < vide[0] && al() > vide[1])) continue; if (!cv.isPointInPath(d, x, y) || w && cv.isPointInPath(w, x, y)) continue; if (l.some(function (z) { return Math.abs(z[0] - x) < ec && Math.abs(z[1] - y) < ec; })) continue; l.push([x, y]); }
    return POINTS[id] = l;
  }
  G.gens = {
    init: function (q, e, niv) { e.x = 0; e.ph = niv ? 0 : 2; e.niv = niv; },
    boutons: function (q, e) { return e.ph === 0 ? [{ i: 0, mot: 'C’est mon idée', off: e.x < 0.02 }] : []; },
    presse: function (q, e, i, Z) { if (e.ph !== 0 || e.x < 0.02) return; e.ph = 1; e.idee = Math.round(e.x * q.max); verser(q, e, Z); },
    dessin: function (q, e, S) {
      var bas = e.ph === 0 ? 74 : 40, v = deuxPays(q.g, q.m, S, bas), A = T.pays[q.g], B = T.pays[q.m], n = Math.round(e.x * q.max), rd = borne(S.w / 170, 2.3, 4.4), s = '<rect width="' + S.w + '" height="' + S.h + '" fill="#cfe6df"/>';
      function pays(P, tr, O, pts) { return '<g transform="' + tr + '">' + terre(P, '#f7efda', v.k) + '</g><g fill="#d9472f">' + pts.map(function (z) { return '<circle cx="' + D.n(O[0] + z[0] * v.k) + '" cy="' + D.n(O[1] + z[1] * v.k) + '" r="' + rd + '"/>'; }).join('') + '</g>'; }
      var nm = e.ph === 2 || e.ph === 3 && e.attend ? 0 : q.pm; s += pays(A, v.pA, v.A, semer(q.g, q.max, q.vide).slice(0, n)) + pays(B, v.pB, v.B, semer(q.m, q.pm).slice(0, nm));
      var m = borne(S.w / 26, 15, 21), xb = v.B[0] + (B.b[0] + B.b[2]) / 2 * v.k, yb = v.B[1] + B.b[3] * v.k + m * 1.1, xa = borne(v.A[0] + (A.b[0] + A.b[2]) / 2 * v.k, 60, S.w - 60), ya = Math.max(m, v.A[1] + A.b[1] * v.k + (S.large ? 4 : 8));
      s += etiquette(xa, ya, q.ng, m) + etiquette(S.large ? borne(xb, 0, S.w - q.nm.length * m * 0.28 - 14) : xb, yb, q.nm, m);
      if (e.ph === 2 || e.ph === 3) { s += toucher('g', r(Math.max(0, v.A[0] + A.b[0] * v.k), Math.max(0, v.A[1] + A.b[1] * v.k), v.a1, v.a2, 18, 'transparent', 0), q.ng) + toucher('m', r(xb - Math.max(30, v.b1 / 2 + 6), v.B[1] + B.b[1] * v.k - 6, Math.max(60, v.b1 + 12), Math.max(60, v.b2 + 34), 18, 'transparent', 0), q.nm); }
      s += c(20, S.h - bas + 22, rd * 1.3, '#d9472f', 0) + '<text x="' + (28 + rd) + '" y="' + (S.h - bas + 27) + '" font-size="14.500" fill="' + E + '">' + q.legende + '</text>';
      if (e.ph === 0) { var X0 = 34, X1 = S.w - 34, Y = S.h - 24, X = X0 + e.x * (X1 - X0); s += r(X0, Y - 6, X1 - X0, 12, 6, '#fff', 2) + r(X0, Y - 6, X - X0, 12, 6, '#d9472f', 2) + poignee('combien', X, Y, c(0, 0, 21, '#ffd34d') + c(0, -5, 5, E, 0) + p('M-8 9Q-8 1 0 1T8 9z', E, 0), 'combien d’habitants'); }
      return s;
    },
    tire: function (q, e, nom, x, y, S) { e.x = borne((x - 34) / (S.w - 68), 0, 1); return e.x; }, pas: function (q, e, nom, d) { e.x = borne(e.x + d * 0.08, 0, 1); },
    touche: function (q, e, g, Z) {
      if (e.ph === 2) { e.dit = g; e.ph = 1; return verser(q, e, Z); }
      if (e.ph === 3) { Z.resultat(g === q.serre, !e.rates); if (g !== q.serre) { Z.bruit('non'); return Z.dit(aider(e, q.indiceSerre)); } e.ph = 4; Z.bruit('juste'); Z.fini(q.ouiSerre); }
    },
    coup: function (q, e) { return e.ph === 0 ? e.x < 0.02 ? { t: 'combien', v: 0.5 } : { b: 0 } : e.ph === 2 ? { g: 'g' } : { g: q.serre }; }
  };
  function verser(q, e, Z) {
    var x0 = e.x, x1 = q.pg / q.max; Z.anime(1700, function (u) { e.x = x0 + (x1 - x0) * u; }, function () {
      e.x = x1; var v = q.pg, i = e.idee, d = i === undefined ? '' : Math.abs(i - v) < v * 0.15 ? 'Presque exactement ! ' : i < v ? 'Encore plus que ton idée ! ' : 'Un peu moins que ton idée. ';
      if (e.niv > 1 && q.serre) { e.ph = 3; Z.dit(d + q.oui + ' ' + q.qSerre); } else { e.ph = 4; Z.fini(d + q.oui); }
    });
  }

  /* ---------- le curseur : une chose que l'on tire ou que l'on tourne, et le pays répond ---------- */
  G.curseur = {
    init: function (q, e) { e.v = 0; e.dits = 0; },
    dessin: function (q, e, S) { var h = q.poignee(S, e.v); return q.scene(S, e.v, e) + poignee('main', h[0], h[1], h[2] || c(0, 0, 21, '#ffd34d') + p('M-5-6l-6 6l6 6M5-6l6 6l-6 6', '', 3.4), q.nomPoignee); },
    tire: function (q, e, nom, x, y, S, Z) { if (e.fait) return; var v = borne(q.vers(S, x, y, e), 0, 1); e.v = q.retient ? Math.max(e.v, v) : v; suivreCurseur(q, e, Z); return e.v; },
    pas: function (q, e, nom, d, Z) { if (e.fait) return; e.v = borne(e.v + d * 0.12, 0, 1); suivreCurseur(q, e, Z); },
    coup: function () { return { t: 'main', v: 1 }; }
  };
  function suivreCurseur(q, e, Z) { var l = q.dits || []; while (e.dits < l.length && e.v >= l[e.dits][0]) { Z.dit(l[e.dits][1]); e.dits++; } if (e.v >= (q.but || 0.97) && !e.fait) { e.fait = true; e.v = Math.max(e.v, q.but || 1); Z.bruit('juste'); Z.fini(q.oui); } }

  /* ---------- ranger : ce pays, l'autre, ou les deux ---------- */
  function casiers(q, S) { var n = q.casiers.length, m = 8, h = S.plein ? S.h - 16 : S.h * 0.6, l = (S.w - m * (n + 1)) / n; return q.casiers.map(function (_, i) { return [m + i * (l + m), m, l, h]; }); }
  G.ranger = {
    init: function (q, e, niv, Z) { e.l = q.cartes.filter(function (x) { return (x.niv || 0) <= niv; }).map(function (x) { return x.id; }); e.i = 0; e.ou = {}; e.montre = true; },
    dessin: function (q, e, S0) {
      var S = { w: S0.w, h: S0.h, large: S0.large, plein: e.i >= e.l.length }, B = casiers(q, S), s = fond(S, '#e3efe6'), u = {}, taille = borne(S.w / 27, 13.5, 20); q.casiers.forEach(function (x) { u[x.id] = 0; });
      q.casiers.forEach(function (x, i) {
        var b = B[i], hh = Math.min(b[3] * 0.24, b[2] * 0.4); s += r(b[0], b[1], b[2], b[3], 18, x.f || '#fffaf0');
        if (x.k.length === 1) { var H = Math.min(hh, (b[2] - 20) / D.ratio(x.k[0])); s += a(b[0] + b[2] / 2 - H * D.ratio(x.k[0]) / 2, b[1] + 9, dr(x.k[0], H)); } else { var h2 = Math.min(hh * 0.8, (b[2] - 26) / 2 / Math.max(D.ratio(x.k[0]), D.ratio(x.k[1]))), wA = h2 * D.ratio(x.k[0]); s += a(b[0] + b[2] / 2 - wA - 3, b[1] + 9, dr(x.k[0], h2)) + a(b[0] + b[2] / 2 + 3, b[1] + 9, dr(x.k[1], h2)); }
        s += D.bloc(b[0] + b[2] / 2, b[1] + hh + 9 + taille * 0.85, taille * 0.9, x.nom, 99);
      });
      e.l.slice(0, e.i).forEach(function (id) { var x = carte(q, id), i = q.casiers.map(function (y) { return y.id; }).indexOf(x.va), b = B[i], nb = e.l.filter(function (y) { return carte(q, y).va === x.va; }).length, col = b[2] > 150 && nb > 2 || nb > 3 ? 2 : 1, haut = b[3] - Math.min(b[3] * 0.24, b[2] * 0.4) - taille * 2, lig = Math.ceil(nb / col), k = Math.min(haut / lig / 72, b[2] / col / 74, 1.7), j = u[x.va]++; s += a(b[0] + b[2] * ((j % col) + 0.5) / col, b[1] + b[3] - haut + haut * (Math.floor(j / col) + 0.5) / lig, D.I[x.ico](), k); });
      q.casiers.forEach(function (x, i) { var b = B[i]; s += zone(x.id, b[0], b[1], b[2], b[3], x.nom, 18); });
      var reste = e.l.length - e.i, h = S.h - B[0][3] - 16, X = S.w / 2, Y = B[0][3] + 12 + h / 2, l = Math.min(S.w - 60, 420), i; for (i = Math.min(2, reste - 1); i > 0; i--) s += r(X - l / 2 + i * 6, Y - h / 2 + 4 + i * 5, l, h - 14, 16, '#efe4c8');
      if (reste) { var x = carte(q, e.l[e.i]), k = Math.min(1.5, (h - 26) / 66), large = l > 250, li = large ? Math.floor((l - 84 * k) / (taille * 0.53)) : 99; s += prise('carte', r(-l / 2, -h / 2 + 2, l, h - 12, 16, '#fff') + a(-l / 2 + 40 * k, -4, D.I[x.ico](), k) + D.bloc(40 * k, -4, taille * 1.2, x.mot, Math.floor(li / 1.2)), X, Y, l, h - 4, x.mot); }
      return s;
    },
    lacher: function (q, e, P, z, Z) { var x = carte(q, e.l[e.i]); if (!x) return; Z.resultat(x.va === z, !e.r1); if (x.va !== z) { e.r1 = 1; Z.bruit('non'); return Z.dit(aider(e, x.non)); } e.r1 = 0; e.i++; Z.bruit('droit'); if (e.i === e.l.length) return Z.fini(x.oui + ' ' + q.oui); Z.dit(x.oui, carte(q, e.l[e.i]).mot + ' ?'); },
    coup: function (q, e) { var x = carte(q, e.l[e.i]); return x && { p: 'carte', z: x.va }; }, travers: function (q, e) { var x = carte(q, e.l[e.i]); return { p: 'carte', z: q.casiers.filter(function (y) { return y.id !== x.va; })[0].id }; },
    dit: function (q, e) { return carte(q, e.l[e.i]).mot + ' ?'; }
  };
  function carte(q, id) { return q.cartes.filter(function (x) { return x.id === id; })[0]; }

  /* ---------- bâtir : poser une chose au bon endroit d'un paysage, et voir pourquoi ---------- */
  G.batir = {
    init: function (q, e) { e.ou = null; e.u = 0; },
    dessin: function (q, e, S) {
      var s = q.scene(S, e), L = q.lieux(S); if (e.ou === null) L.forEach(function (z, i) { s += '<g class="place">' + c(z[0], z[1], 25, '#fff', 2.4, ' fill-opacity=".5" stroke-dasharray="6 6"') + '</g>' + zone('l' + i, z[0] - 34, z[1] - 34, 68, 68, 'un endroit', 34); });
      if (e.ou === null) { var o = q.outil(S); s += r(o[0] - 48, o[1] - 42, 96, 84, 18, '#fffaf0') + prise('outil', a(0, 0, D.I[q.piece](), 1.05), o[0], o[1], 92, 80, q.nomPiece); } return s;
    },
    lacher: function (q, e, P, z, Z) { var i = +z.slice(1); Z.resultat(i === q.bon, !e.rates); if (i !== q.bon) { Z.bruit('non'); return Z.dit(aider(e, q.non[i])); } e.ou = i; Z.bruit('pose'); Z.anime(q.duree || 900, function (u) { e.u = u; }, function () { e.u = 1; Z.bruit('juste'); Z.fini(q.oui); }); },
    coup: function (q) { return { p: 'outil', z: 'l' + q.bon }; }, travers: function (q) { return { p: 'outil', z: 'l' + (q.bon ? 0 : 1) }; }
  };

  /* ---------- la photo : chercher dans une vraie image ---------- */
  function cadrePhoto(q, S) { var k = Math.min((S.w - 20) / q.l, (S.h - 44) / q.h), l = q.l * k, h = q.h * k; return [(S.w - l) / 2, (S.h - 24 - h) / 2, l, h]; }
  G.photo = {
    init: function (q, e, niv) { e.i = 0; e.n = Math.min(q.cherche.length, niv ? 9 : 3); },
    dessin: function (q, e, S) {
      var f = cadrePhoto(q, S), s = fond(S, '#dfe9e6') + '<image class="flou" href="photos/' + q.image + '" x="-20" y="-20" width="' + (S.w + 40) + '" height="' + (S.h + 40) + '" preserveAspectRatio="xMidYMid slice"/>' + r(f[0] - 7, f[1] - 7, f[2] + 14, f[3] + 14, 6, '#fff', 2) + '<image href="photos/' + q.image + '" x="' + D.n(f[0]) + '" y="' + D.n(f[1]) + '" width="' + D.n(f[2]) + '" height="' + D.n(f[3]) + '" preserveAspectRatio="none"/>' + '<text x="' + (S.w / 2) + '" y="' + D.n(Math.min(S.h - 6, f[1] + f[3] + 24)) + '" font-size="12.500" text-anchor="middle" fill="#1d2440" stroke="#fff" stroke-width="3.500" stroke-opacity=".8" paint-order="stroke">' + q.credit + '</text>';
      s += toucher('rien', r(f[0], f[1], f[2], f[3], 0, 'transparent', 0), 'la photo');
      function b(z) { var x = f[0] + z[0] * f[2], y = f[1] + z[1] * f[3], l = (z[2] - z[0]) * f[2], h = (z[3] - z[1]) * f[3]; if (l < 46) { x -= (46 - l) / 2; l = 46; } if (h < 46) { y -= (46 - h) / 2; h = 46; } return [x, y, l, h]; }
      function Zs(o) { return (typeof o.z[0] === 'number' ? [o.z] : o.z).map(b); }
      q.cherche.slice(0, e.i).forEach(function (o, i) { var z = Zs(o)[(e.ou || [])[i] || 0]; s += r(z[0], z[1], z[2], z[3], 14, 'none', 5, ' style="stroke:#ffd34d"'); });
      if (e.i < e.n) Zs(q.cherche[e.i]).forEach(function (z, i) { if (e.r1 > 1) s += '<g class="appel">' + r(z[0], z[1], z[2], z[3], 14, '#ffe680', 0, ' fill-opacity=".45"') + '</g>'; s += toucher('ici' + i, r(z[0], z[1], z[2], z[3], 14, 'transparent', 0), 'un endroit de la photo'); }); return s;
    },
    dit: function (q, e) { return q.cherche[e.i].q; },
    touche: function (q, e, g, Z) { if (e.i >= e.n) return; var o = q.cherche[e.i]; if (g === 'rien') { e.r1 = (e.r1 || 0) + 1; Z.bruit('non'); return Z.dit(o.non); } e.r1 = 0; (e.ou = e.ou || []).push(+g.slice(3)); e.i++; Z.bruit('droit'); if (e.i === e.n) return Z.fini(o.oui + ' ' + (q.oui || '')); Z.dit(o.oui, q.cherche[e.i].q); },
    coup: function () { return { g: 'ici0' }; }, travers: function () { return { g: 'rien' }; }
  };

  /* ---------- le temps : on tire l'aiguille vers le passé, une image après l'autre ---------- */
  function ruban(q, S, n) { var m = 40; return function (i) { return S.w - m - i * (S.w - 2 * m) / Math.max(1, n - 1); }; }
  G.temps = {
    init: function (q, e, niv) { e.l = q.images.map(function (x, i) { return i; }).filter(function (i) { return (q.images[i].niv || 0) <= niv; }); q.images.forEach(function (x) { if (x.quiz && (x.quiz.niv || 0) > niv) x.quiz = null; }); e.i = 0; e.vu = 0; },
    dessin: function (q, e, S) {
      var im = q.images[e.l[e.i]], n = e.l.length, X = ruban(q, S, n), hb = 64, s = '<svg x="0" y="0" width="' + S.w + '" height="' + (S.h - hb) + '">' + im.scene({ w: S.w, h: S.h - hb, large: S.w > (S.h - hb) * 1.1, niv: S.niv }) + '</svg>', Y = S.h - 26, m = borne(S.w / 20, 19, 30), i;
      s += r(-4, S.h - hb, S.w + 8, hb + 6, 0, '#6b4f34') + r(28, Y - 5, S.w - 56, 10, 5, '#e9d3a3', 2); for (i = 0; i < n; i++) s += c(X(i), Y, 9, i <= e.vu ? '#ffd34d' : '#fffaf0', 2.4);
      s += etiquette(S.w / 2, m, im.date, m, '#fffaf0') + poignee('aiguille', e.glisse === undefined ? X(e.i) : e.glisse, Y, c(0, 0, 21, '#e8604c') + p('M6-7l-10 7l10 7', '#fff', 2.4), 'le temps'); return s;
    },
    boutons: function (q, e) { var im = q.images[e.l[e.i]]; return e.fin ? [] : im.quiz && !(e.su || {})[e.i] ? im.quiz.choix.map(function (x, i) { return { i: i, mot: x, off: (e.non || []).indexOf(i) >= 0 }; }) : [{ i: 50, mot: 'Remonter le temps', fleche: true }]; },
    presse: function (q, e, i, Z) {
      var im = q.images[e.l[e.i]], z = im.quiz; if (i === 50) return avancer(q, e, Z, e.i + 1); if (!z || (e.su || {})[e.i]) return;
      Z.resultat(i === z.bon, !(e.non || []).length); if (i !== z.bon) { e.non = (e.non || []).concat(i); Z.bruit('non'); return Z.dit(z.non); } e.su = e.su || {}; e.su[e.i] = 1; e.non = []; Z.bruit('juste'); if (e.i === e.l.length - 1) { e.fin = true; return Z.fini(z.oui + ' ' + q.oui); } Z.dit(z.oui);
    },
    tire: function (q, e, nom, x, y, S, Z, fin) {
      var n = e.l.length, X = ruban(q, S, n), pas = (S.w - 80) / Math.max(1, n - 1), but = borne((S.w - 40 - x) / pas, 0, n - 1), im = q.images[e.l[e.i]]; if (im.quiz && !(e.su || {})[e.i]) but = Math.min(but, e.i + 0.3); if (e.glisse === undefined) e.depart = e.vu; but = Math.min(but, e.depart + 1);      // un geste ne découvre qu'une image à la fois
     
      e.glisse = S.w - 40 - but * pas; if (fin) e.glisse = undefined; var j = fin ? Math.round(but) : Math.abs(but - Math.round(but)) < 0.25 ? Math.round(but) : e.i; if (j !== e.i && !e.fin) avancer(q, e, Z, j); return but / (n - 1);
    },
    pas: function (q, e, nom, d, Z) { var im = q.images[e.l[e.i]]; if (d < 0) avancer(q, e, Z, e.i - 1); else if (!im.quiz || (e.su || {})[e.i]) avancer(q, e, Z, e.i + 1); },
    coup: function (q, e) { var im = q.images[e.l[e.i]]; return im.quiz && !(e.su || {})[e.i] ? { b: im.quiz.bon } : { b: 0 }; }
  };
  function avancer(q, e, Z, j) {
    if (e.fin || j < 0 || j >= e.l.length || j === e.i) return; e.i = j; e.vu = Math.max(e.vu, j); var im = q.images[e.l[j]]; Z.bruit('roule');
    if (j === e.l.length - 1 && !im.quiz) { e.fin = true; Z.fini(im.dit + ' ' + q.oui); } else Z.dit(im.dit, im.quiz && !(e.su || {})[j] ? im.quiz.q : '');
  }

  /* ---------- l'hymne : le lancer, l'écouter, puis dire ce qu'il raconte ---------- */
  G.hymne = {
    init: function (q, e) { e.u = 0; e.joue = false; e.entendu = false; e.non = []; },
    dessin: function (q, e, S) {
      var H = Math.min(S.h * 0.36, S.w * 0.5 / D.ratio(q.k)), x = S.w / 2, y = S.h * 0.3, i, s = fond(S, '#f4ead2'), N = 44, L = Math.min(S.w - 44, 620), Y = S.h * 0.76, hh = S.h * 0.16;
      s += '<circle cx="' + x + '" cy="' + y + '" r="' + S.h * 0.5 + '" fill="url(#gHalo)"/>' + a(x - H * D.ratio(q.k) / 2, y - H / 2, dr(q.k, H)) + etiquette(x, y + H / 2 + 24, q.titre, borne(S.w / 24, 16, 23));
      for (i = 0; i < N; i++) { var o = q.onde[Math.floor(i * q.onde.length / N)], h = Math.max(5, o * hh * 2), pl = i / N < e.u; s += r(x - L / 2 + i * L / N, Y - h / 2, L / N * 0.62, h, 3, pl ? '#d9472f' : '#cdbf9d', 0); }
      var B = Math.min(34, S.h * 0.09); return s + toucher('joue', c(x, Y, B, '#ffd34d', 3) + (e.joue ? p('M' + (x - B * 0.3) + ' ' + (Y - B * 0.4) + 'v' + B * 0.8 + 'M' + (x + B * 0.3) + ' ' + (Y - B * 0.4) + 'v' + B * 0.8, '', 6) : p('M' + (x - B * 0.28) + ' ' + (Y - B * 0.45) + 'l' + B * 0.75 + ' ' + B * 0.45 + 'l' + -B * 0.75 + ' ' + B * 0.45 + 'z', E, 2)), e.joue ? 'arrêter la musique' : 'lancer la musique');
    },
    boutons: function (q, e) { return e.entendu && q.choix ? q.choix.map(function (x, i) { return { i: i, mot: x.mot, ico: x.ico, off: e.non.indexOf(i) >= 0, bon: e.mis === i }; }) : []; },
    touche: function (q, e, g, Z) { if (e.joue) { Z.musique(null); e.joue = false; return; } e.joue = true; Z.musique(q.son, function (u) { e.u = u; if (u > 0.3 && !e.entendu) { e.entendu = true; return true; } }, function (rate) { e.joue = false; e.entendu = true; if (!e.dejaFin && !e.mis && e.mis !== 0) { e.dejaFin = 1; if (q.choix) Z.dit(q.question); else Z.fini(q.oui); } }); },
    presse: function (q, e, i, Z) { if (e.mis !== undefined) return; Z.resultat(i === q.bon, !e.non.length); if (i !== q.bon) { e.non.push(i); Z.bruit('non'); return Z.dit(q.choix[i].non); } e.mis = i; e.dejaFin = 1; Z.musique(null); e.joue = false; Z.bruit('juste'); Z.fini(q.oui); },
    coup: function (q, e) { return e.entendu ? { b: q.bon } : { g: 'joue' }; }
  };

  /* ---------- les premières lettres : un nom caché dans une chanson ---------- */
  G.lettres = {
    init: function (q, e) { e.n = 0; },
    dessin: function (q, e, S) {
      var N = q.mot.length, col = S.large ? 5 : 3, li = Math.ceil(N / col), hb = Math.min(74, S.h * 0.2), l = (S.w - 20) / col, h = (S.h - hb - 16) / li, s = fond(S, '#5b3a29'), i, x, y, lg = Math.min((S.w - 24) / (N + 1.6), 38), k = 0;
      for (i = 0; i < N; i++) {
        x = 10 + (i % col) * l; y = 8 + Math.floor(i / col) * h; var vu = i < e.n, f = r(x + 3, y + 3, l - 6, h - 6, 8, '#fff6dd', 2), j, b = Math.min(h - 14, 38); for (j = 0; j < 3; j++) f += '<path d="M' + D.n(x + b + 16) + ' ' + D.n(y + h * (0.28 + j * 0.22)) + 'h' + D.n((l - b - 32) * (j === 2 ? 0.6 : 1 - (i * 7 + j * 5) % 4 * 0.06)) + '" stroke="#cbb588" stroke-width="3" stroke-linecap="round"/>';
        f += r(x + 9, y + h / 2 - b / 2, b, b, 6, vu ? '#d9472f' : '#e9d3a3', 2) + t(x + 9 + b / 2, y + h / 2 + b * 0.27, b * 0.72, vu ? q.mot[i] : '?', vu ? '#fff' : '#8a6a3a');
        s += i === e.n ? toucher('l', f, 'la strophe ' + (i + 1), ' class="appel"') : '<g' + (vu ? '' : ' opacity=".8"') + '>' + f + '</g>';
      }
      s += r(6, S.h - hb, S.w - 12, hb - 6, 14, '#fffaf0'); var tot = N + q.blancs.length * 0.6, X = S.w / 2 - tot * lg / 2;
      for (i = 0; i < N; i++) { if (q.blancs.indexOf(i) >= 0) k += 0.6; s += t(X + (i + k + 0.5) * lg, S.h - hb / 2 + lg * 0.3, lg * 1.05, i < e.n ? q.mot[i] : '·', '#b3271e'); } return s;
    },
    touche: function (q, e, g, Z) { e.n++; Z.bruit('pose'); if (e.n === 6) Z.dit('Willem ! C’est Guillaume, en néerlandais. Continue…'); if (e.n === q.mot.length) Z.fini(q.oui); },
    coup: function () { return { g: 'l' }; }
  };

  /* ---------- la famille : le monde s'allume ; un intrus s'est glissé ---------- */
  G.famille = {
    init: function (q, e) { e.non = []; e.fin = false; },
    dessin: function (q, e, S) {
      var L = q.montre, M = R.Monde, large = S.w > S.h * 1.5, hc = large ? S.h : S.h * 0.5, wc = large ? S.w * 0.5 : S.w, s = fond(S, '#bfe3ec') + (M ? M.svg(0, 0, wc, hc, L.filter(function (k) { return e.fin ? k !== q.intrus : e.non.indexOf(k) >= 0; }), q.zoom) : ''), x0 = large ? wc : 0, y0 = large ? 0 : hc, w = S.w - x0, h = S.h - y0, n = L.length, col = 2, li, W, H, mieux = -1, j; for (j = 2; j <= 6 && (j < 3 || w / j >= 76); j++) { var lj = Math.ceil(n / j), g0 = Math.min((w / j - 18) / 1.6, h / lj - 32, 110) * (n % j ? 0.9 : 1); if (g0 > mieux) { mieux = g0; col = j; } } li = Math.ceil(n / col); W = w / col; H = h / li;
      s += r(x0 - 3, y0, w + 6, h + 4, 0, '#fffaf0', 2); L.forEach(function (k, i) { var fh = Math.min((W - 18) / D.ratio(k), H - 32, 110), fw = fh * D.ratio(k), x = x0 + W * (i % col + 0.5), y = y0 + H * (Math.floor(i / col) + 0.5) - 8, ok = e.non.indexOf(k) >= 0, it = e.fin && k === q.intrus; s += toucher(k, r(x - W / 2 + 3, y - H / 2 + 11, W - 6, H - 6, 12, it ? '#ffd9d0' : ok || e.fin ? '#d8f1cf' : '#fff', 2) + a(x - fw / 2, y - fh / 2, dr(k, fh, true)) + t(x, y + fh / 2 + 16, borne(W / 9.5, 12.500, 16), q.noms[k]), q.noms[k]); });
      return s;
    },
    touche: function (q, e, g, Z) { if (e.fin) return; Z.resultat(g === q.intrus, !e.non.length); if (g !== q.intrus) { if (e.non.indexOf(g) < 0) e.non.push(g); Z.bruit('non'); return Z.dit(q.dits && q.dits[g] || q.non); } e.fin = true; Z.bruit('juste'); Z.fini(q.oui); },
    coup: function (q) { return { g: q.intrus }; }, travers: function (q) { return { g: q.montre[0] }; }
  };
  /* ---------- le monde entier : une couleur par famille ; on en touche une, et l'on y va ---------- */
  function cases(n, x, y, w, h, col) { var li = Math.ceil(n / col), l = [], i; for (i = 0; i < n; i++) { var j = Math.floor(i / col), nb = j === li - 1 ? n - j * col : col; l.push([x + (i - j * col) * w / nb, y + j * h / li, w / nb, h / li]); } return l; }
  G.monde = {
    init: function () {},
    dessin: function (q, e, S) {
      var F = q.familles, cote = S.w > S.h * 1.45, wc = cote ? S.w * (S.h < 420 ? 0.5 : 0.58) : S.w, bas = !cote && S.w > 380 && S.h < 460, hc = cote ? S.h : Math.min(S.w / 1.66, bas ? S.h - 159 : S.h * 0.56), s = fond(S, '#bfe3ec') + (R.Monde ? R.Monde.familles(0, 0, wc, hc, { groupes: F, touche: 1 }) : ''), B = cote ? cases(F.length, wc, 0, S.w - wc, S.h, 2) : cases(F.length, 0, hc, S.w, S.h - hc, bas ? 3 : S.w > 520 ? 4 : 2);      // bas : un petit téléphone couché, trois boutons par ligne pour qu'ils gardent la taille d'un doigt
      s += r(cote ? wc : -3, cote ? -3 : hc, S.w + 6, S.h + 6, 0, '#fffaf0', 2);
      return s + F.map(function (f, i) { var b = B[i], m = borne(Math.min(b[2] / 9, b[3] / 4.4), 13, 21), debout = b[3] > 84, fh = debout ? Math.min(b[3] - m * 1.5 - 24, (b[2] - 30) / D.ratio(f.k), 92) : Math.min(b[3] - 20, 40, b[2] * (bas ? 0.2 : 0.34) / D.ratio(f.k)), fw = fh * D.ratio(f.k), X = b[0] + b[2] / 2, Y = b[1] + b[3] / 2, la = b[2] - fw - 26, mots = D.lignes(f.nom, Math.floor(la / (m * 0.54))), mm = Math.min(m, la / (Math.max.apply(null, mots.map(function (z) { return z.length; })) * 0.54), (b[3] - 12) / mots.length / 1.12);
        return toucher('f' + i, r(b[0] + 4, b[1] + 4, b[2] - 8, b[3] - 8, 14, f.f, 2.4) + (debout ? a(X - fw / 2, b[1] + 10, dr(f.k, fh, true)) + r(b[0] + 7, b[1] + fh + 14, b[2] - 14, b[3] - fh - 21, 10, '#fffaf0', 0) + t(X, b[1] + fh + 14 + (b[3] - fh - 21) / 2 + m * 0.35, Math.min(m, (b[2] - 22) / f.nom.length / 0.55), f.nom) : r(b[0] + fw + 15, b[1] + 7, b[2] - fw - 22, b[3] - 14, 10, '#fffaf0', 0) + a(b[0] + 10, Y - fh / 2, dr(f.k, fh, true)) + D.bloc(b[0] + fw + 15 + (b[2] - fw - 22) / 2, Y, mm, f.nom, Math.floor(la / (m * 0.54)))) + (q.fait && q.fait(i + 1) ? c(b[0] + b[2] - 14, b[1] + 14, 10, '#ffd34d', 2) + p('M' + (b[0] + b[2] - 19) + ' ' + (b[1] + 14) + 'l4 4l6-8', '', 2.6) : ''), f.nom); }).join('');
    },
    touche: function (q, e, g, Z) { Z.bruit('pose'); Z.va(+g.slice(1) + 1); }, coup: function () { return { g: 'f0' }; }
  };

  /* ---------- peindre : on touche un drapeau, il s'envole et habille son pays ---------- */
  G.peindre = {
    init: function (q, e) { e.la = []; e.vole = null; },
    dessin: function (q, e, S) {
      var L = q.liste, cote = S.w > S.h * 1.35, wc = cote ? S.w * 0.6 : S.w, hc = cote ? S.h : S.h * (L.length > 7 ? 0.5 : 0.58), x0 = cote ? wc : 0, y0 = cote ? 0 : hc, w = S.w - x0, h = S.h - y0, n = L.length, col = 1, mieux = -1, j, s = fond(S, '#bfe3ec') + (R.Monde ? R.Monde.familles(0, 0, wc, hc, { liste: L, poses: e.la, rond: q.rond, zoom: q.zoom }) : ''), C = R.Monde ? R.Monde.centres : {}, vol = '';
      for (j = 1; j <= 6; j++) { var g0 = Math.min((w / j - 16) / 1.6, h / Math.ceil(n / j) - 32, 110) * (n % j ? 0.92 : 1); if (g0 > mieux) { mieux = g0; col = j; } }
      s += r(x0 - 3, y0, w + 6, h + 4, 0, '#fffaf0', 2); cases(n, x0, y0, w, h, col).forEach(function (b, i) {
        var k = L[i], fh = Math.min((w / col - 16) / D.ratio(k), b[3] - 36, 110), fw = fh * D.ratio(k), X = b[0] + b[2] / 2, Y = b[1] + b[3] / 2 - 10, ok = e.la.indexOf(k) >= 0, f = r(b[0] + 3, b[1] + 3, b[2] - 6, b[3] - 6, 12, ok ? '#d8f1cf' : '#fff', 2) + a(X - fw / 2, Y - fh / 2, dr(k, fh, true)) + t(X, Y + fh / 2 + 17, Math.min(borne(b[2] / 9.5, 12.5, 16), (b[2] - 8) / q.noms[k].length / 0.56), q.noms[k]); s += ok ? f : toucher(k, f, q.noms[k]);
        if (e.vole === k && C[k]) { var u = e.u * (2 - e.u), H = fh * (1 - 0.7 * u); vol = a(X + (C[k][0] - X) * u - H * D.ratio(k) / 2, Y + (C[k][1] - Y) * u - H / 2 - Math.sin(u * Math.PI) * 30, dr(k, H, true)); }
      }); return s + vol;
    },
    boutons: function (q, e) { return e.la.length > 2 && e.la.length < q.liste.length ? [{ i: 0, mot: 'Et tous les autres !' }] : []; },
    touche: function (q, e, k, Z) { if (e.la.indexOf(k) >= 0) return; e.vole = k; Z.bruit('roule'); Z.anime(650, function (u) { e.u = u; }, function () { e.vole = null; e.la.push(k); Z.bruit('pose'); if (e.la.length === q.liste.length) Z.fini(q.oui); else Z.dit(q.dits && q.dits[k] || q.noms[k] + ' !'); }); },
    presse: function (q, e, i, Z) { var l = q.liste.filter(function (k) { return e.la.indexOf(k) < 0; }), n = 0; Z.anime(220 * l.length, function (u) { while (n < Math.floor(u * l.length + 0.001)) { e.la.push(l[n++]); Z.bruit('pose'); } }, function () { while (n < l.length) e.la.push(l[n++]); Z.fini(q.oui); }); },
    coup: function (q, e) { var k = q.liste.filter(function (k) { return e.la.indexOf(k) < 0; })[0]; return e.la.length > 2 ? { b: 0 } : { g: k }; }
  };
  G.outils = { borne: borne, fond: fond, colline: colline, nuage: nuage, etiquette: etiquette, ombre: ombre, terre: terre };
  R.Gestes = G; if (node && typeof module !== 'undefined') module.exports = G;
})(typeof window !== 'undefined' ? window : globalThis);
