/* Les images des grandes cartes : une clé (« g:Japon », « c:levier »…) donne un dessin rond, ou une photo. Rien n'est téléchargé ailleurs que sur le site.
 * Les terres viennent de jeu-tour-du-monde/monde.js (Natural Earth, domaine public). Le globe est une vraie projection : on voit la Terre comme de l'espace, tournée vers l'endroit montré.
 * La Russie est sur deux continents : elle est coupée au méridien 60 degrés est, à peu près l'Oural. Des frontières si petites ne sont qu'indicatives. */
window.IMAGES_CARTES = (function () {
  'use strict';
  var COUL = { Amérique: '#e2643b', Europe: '#3f6fd8', Asie: '#e0a21b', Océanie: '#8a5bd0', Afrique: '#2f9d63', Antarctique: '#f4f8fb' };
  var CODE = { AN: 'Amérique', AM: 'Amérique', EU: 'Europe', AS: 'Asie', OC: 'Océanie', AF: 'Afrique', AQ: 'Antarctique' };
  var VUES = { Amérique: [-85, 12, 1], Europe: [16, 50, 2.3], Asie: [92, 32, 1.15], Océanie: [150, -22, 1.35], Afrique: [18, 3, 1.25] }, terres = null, faits = {};
  function n(x) { return Math.round(x * 10) / 10; }
  // garder d'un anneau ce qui est à l'est (sens 1) ou à l'ouest (-1) d'un méridien
  function couper(l, lim, sens) {
    var r = [], i, a, b, A, B; for (i = 0; i < l.length; i++) { a = l[i]; b = l[(i + 1) % l.length]; A = (a[0] - lim) * sens >= 0; B = (b[0] - lim) * sens >= 0; if (A) r.push(a); if (A !== B) r.push([lim, a[1] + (b[1] - a[1]) * (lim - a[0]) / (b[0] - a[0])]); } return r;
  }
  function lire() {
    if (terres) return terres; terres = []; (window.MONDE || []).forEach(function (p) {
      var a = p[2].map(function (q) { var l = [], i; for (i = 0; i < q.length; i += 2) l.push([q[i] / 10, q[i + 1] / 10]); var x = l.map(function (p) { return p[0]; }); if (p[1] !== 'AQ' && Math.max.apply(0, x) - Math.min.apply(0, x) > 180) l.forEach(function (p) { if (p[0] < 0) p[0] += 360; }); return l; });      // une terre à cheval sur le méridien 180 reste d'un seul morceau
      if (p[1] === 'EU+AS') { terres.push({ nom: p[0], ou: 'Europe', a: a.map(function (l) { return l[0][0] < -100 ? [] : couper(l, 60, -1); }) }); terres.push({ nom: p[0], ou: 'Asie', a: a.map(function (l) { return l[0][0] < -100 ? l : couper(l, 60, 1); }) }); }
      else terres.push({ nom: p[0], ou: CODE[p[1]], a: a });
    }); return terres;
  }
  function melange(c, f) { var v = [1, 3, 5].map(function (i) { return Math.round(parseInt(c.substr(i, 2), 16) * (1 - f) + 255 * f); }); return 'rgb(' + v + ')'; }

  /* ---------- le globe : lon, lat au centre, z le grossissement ---------- */
  function globe(lon, lat, z, clair) {
    var R = 48 * z, L = lon * Math.PI / 180, F = lat * Math.PI / 180, sF = Math.sin(F), cF = Math.cos(F), s = '', k = 'gl' + (globe.n = (globe.n || 0) + 1);
    function xy(p) { var a = p[0] * Math.PI / 180 - L, b = p[1] * Math.PI / 180, c = sF * Math.sin(b) + cF * Math.cos(b) * Math.cos(a), x = Math.cos(b) * Math.sin(a), y = cF * Math.sin(b) - sF * Math.cos(b) * Math.cos(a), h; if (c < 0) { h = Math.hypot(x, y) || 1; x /= h; y /= h; } return [50 + R * x, 50 - R * y, c >= 0]; }
    lire().forEach(function (t) {
      var d = t.a.map(function (l) { var q = l.map(xy); return q.some(function (x) { return x[2]; }) && q.some(function (x) { return x[0] > -20 && x[0] < 120 && x[1] > -20 && x[1] < 120; }) ? 'M' + q.map(function (x) { return n(x[0]) + ' ' + n(x[1]); }).join('L') + 'Z' : ''; }).join('');
      if (!d) return; var v = clair(t); s += '<path d="' + d + '" fill="' + v[0] + '" stroke="' + v[1] + '" stroke-width="' + v[2] + '" stroke-linejoin="round"/>';
    });
    return '<svg viewBox="0 0 100 100" aria-hidden="true"><defs><radialGradient id="' + k + '" cx=".36" cy=".3" r=".8"><stop offset="0" stop-color="#fff" stop-opacity=".34"/><stop offset=".45" stop-color="#fff" stop-opacity="0"/><stop offset="1" stop-color="#0a2a55" stop-opacity=".42"/></radialGradient></defs><rect width="100" height="100" fill="#8fd0f2"/>' + s + '<rect width="100" height="100" fill="url(#' + k + ')"/></svg>';
  }
  function continent(c) { var v = VUES[c]; return globe(v[0], v[1], v[2], function (t) { return t.ou === c ? [COUL[c], melange(COUL[c], 0.45), 0.4] : ['#dfe9d2', '#dfe9d2', 0.3]; }); }
  function boite(nom) {      // le plus grand morceau du pays dit où regarder
    var g = null, m = -1; lire().forEach(function (t) { if (t.nom === nom) t.a.forEach(function (l) { var x = l.map(function (p) { return p[0]; }), y = l.map(function (p) { return p[1]; }), b = [Math.min.apply(0, x), Math.min.apply(0, y), Math.max.apply(0, x), Math.max.apply(0, y), t.ou], a = (b[2] - b[0]) * (b[3] - b[1]); if (a > m) { m = a; g = b; } }); }); return g;
  }
  function pays(nom) {
    var b = boite(nom); if (!b) return ''; var lo = (b[0] + b[2]) / 2, la = (b[1] + b[3]) / 2, d = Math.max((b[2] - b[0]) * Math.cos(la * Math.PI / 180), b[3] - b[1], 1), z = Math.max(1, Math.min(6, 38 / d)), c = COUL[b[4]];
    var s = globe(lo, la, z, function (t) { return t.nom === nom ? [c, '#fff', 1] : t.ou === b[4] ? [melange(c, 0.62), '#fff', 0.35] : ['#dfe9d2', '#fff', 0.3]; });
    return d * 48 * z / 57 < 16 ? s.replace('</svg>', '<circle cx="50" cy="50" r="13" fill="none" stroke="' + c + '" stroke-width="3"/><circle cx="50" cy="50" r="13" fill="none" stroke="#fff" stroke-width="1"/></svg>') : s;      // un tout petit pays, ou une île : un rond l'entoure
  }
  // le monde à plat : un continent touché s'ouvre (data-terre)
  function monde() {
    var s = ''; Object.keys(COUL).forEach(function (c) { s += '<path data-terre="' + c + '" fill="' + COUL[c] + '" stroke="' + COUL[c] + '" stroke-width=".6" stroke-linejoin="round" d="' + lire().filter(function (t) { return t.ou === c; }).map(function (t) { return t.a.map(function (l) { return l.length ? 'M' + l.map(function (p) { return n(p[0]) + ' ' + n(-p[1] * 1.08); }).join('L') + 'Z' : ''; }).join(''); }).join('') + '"/>'; });
    return '<svg class="plat" viewBox="-180 -92 360 184" aria-hidden="true"><rect x="-180" y="-92" width="360" height="184" fill="#a9dcf5"/>' + s + '</svg>';
  }

  /* ---------- quelques dessins à nous ---------- */
  function c(x, y, r, f, t) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + f + '"' + (t === 0 ? '' : ' stroke="#1d2342" stroke-width="2.4"') + '/>'; }
  function p(d, f, w) { return '<path d="' + d + '" fill="' + (f || 'none') + '" stroke="#1d2342" stroke-width="' + (w || 2.4) + '" stroke-linejoin="round" stroke-linecap="round"/>'; }
  function atome(x, y, r, f) { return c(x, y, r, f) + '<circle cx="' + (x - r * 0.35) + '" cy="' + (y - r * 0.38) + '" r="' + r * 0.22 + '" fill="#fff" opacity=".85"/>'; }
  function trio(x, y, z, a) { return '<g transform="translate(' + x + ' ' + y + ') rotate(' + (a || 0) + ') scale(' + z + ')">' + atome(-17, 14, 11, '#f6f8ff') + atome(17, 14, 11, '#f6f8ff') + atome(0, 0, 18, '#e8504a') + '</g>'; }
  function toile(f, x) { return '<svg viewBox="0 0 100 100" aria-hidden="true"><rect width="100" height="100" fill="' + f + '"/>' + x + '</svg>'; }
  var M = {
    monde: monde,
    ruban: function () { var d = ['M-8 24C10 24 14 30 24 40', 'M24 40C34 50 38 60 50 60', 'M50 60C62 60 62 40 74 40', 'M74 40C86 40 80 74 66 78', 'M66 78C52 82 40 74 24 84'], k = ['#a3602c', '#d08a1e', '#4d7f3a', '#2f7fb0', '#c0405a']; return toile('#fff1d4', d.map(function (x) { return '<path d="' + x + '" fill="none" stroke="#1d2342" stroke-width="21" stroke-linecap="round"/>'; }).join('') + d.map(function (x, i) { return '<path d="' + x + '" fill="none" stroke="' + k[i] + '" stroke-width="16" stroke-linecap="round"/>'; }).join('') + [[12, 28], [37, 53], [62, 50], [78, 62], [40, 80]].map(function (q) { return c(q[0], q[1], 3.6, '#fff'); }).join('')); },
    maths: function () { return toile('#efe6fb', p('M52 47L74 15L89 47Z', '#ffd23f', 3) + c(69, 72, 14, '#4fb8a0') + '<path d="M69 72V58A14 14 0 0 1 83 72Z" fill="#fff" stroke="#1d2342" stroke-width="2.4"/>' + '<path d="M22 32Q26 21 36 22 47 24 45 35 43 44 33 44 47 45 47 57 45 70 33 70 22 69 19 59" fill="none" stroke="#1d2342" stroke-width="14" stroke-linecap="round" stroke-linejoin="round"/><path d="M22 32Q26 21 36 22 47 24 45 35 43 44 33 44 47 45 47 57 45 70 33 70 22 69 19 59" fill="none" stroke="#8a5bd0" stroke-width="8.500" stroke-linecap="round" stroke-linejoin="round"/>'); },
    fiole: function () { return toile('#e2f5e6', p('M41 16V40L22 74Q18 84 29 84H71Q82 84 78 74L59 40V16Z', '#fff') + '<path d="M33 56H67L77 74Q80 82 71 82.500H29Q20 82 23 74Z" fill="#4fb865"/>' + p('M41 16V40L22 74Q18 84 29 84H71Q82 84 78 74L59 40V16') + p('M36 15H64', '', 5) + c(42, 70, 5, '#a9e5b4', 0) + c(57, 64, 3.6, '#a9e5b4', 0) + c(60, 75, 3, '#a9e5b4', 0) + c(48, 48, 3, '#4fb865', 0) + c(53, 33, 2.4, '#4fb865', 0)); },
    eau: function () { return toile('#d9f0f2', trio(50, 44, 1.5)); },
    briques: function () { return toile('#e4eefc', p('M33 33L50 50M67 33L50 50M50 50V72', '', 6) + atome(30, 30, 12, '#3f8fe8') + atome(70, 30, 12, '#ffd23f') + atome(50, 51, 14, '#4d5674') + atome(50, 78, 11, '#e8504a')); },
    tableau: function () { var s = '', i, j, T = ['#ffd23f', '#ff9a3d', '#4fb865', '#3f8fe8', '#8f6be0', '#e8504a'], h = [0, 2, 2, 1, 1, 0]; for (i = 0; i < 6; i++) for (j = h[i]; j < 4; j++) s += '<rect x="' + (17 + i * 11.2) + '" y="' + (28 + j * 11.8) + '" width="9.600" height="10.200" rx="2" fill="' + T[i] + '" stroke="#1d2342" stroke-width="1.600"/>'; return toile('#fff6d9', s); },
    chou: function () { function v(x, k) { return '<path d="M' + (x - 9.5) + ' 50H' + (x + 9.5) + 'L' + (x + 8) + ' 78H' + (x - 8) + 'Z" fill="' + k + '"/>' + p('M' + (x - 11) + ' 34L' + (x - 8) + ' 78H' + (x + 8) + 'L' + (x + 11) + ' 34'); } return toile('#f3ecfb', v(23, '#ff7fa8') + v(50, '#8f6be0') + v(77, '#4fb8a0') + p('M12 81H88', '', 3)); }
  };
  var FONDS = { c: '../cartes/images/', f: '../jeu-frise/images/', a: '../jeux/apercus/' };
  function de(k) {
    var s = k.slice(0, 1), v = k.slice(2), S = window.SIGNES_IDEES, x; if (faits[k]) return faits[k];
    if (s === 'm') x = M[v] ? M[v]() : ''; else if (s === 'g') x = VUES[v] ? continent(v) : pays(v);
    else if (s === 's' || s === 'n') x = S ? S.de(s === 's' ? v : k) : ''; else if (s === 't') { x = (window.DESSINS_TEMPS && window.DESSINS_TEMPS(v) || '').replace('<svg ', '<svg class="scene" preserveAspectRatio="xMidYMid slice" '); if (!x) x = '<img src="temps/' + v + '.webp" alt="" class="objet" draggable="false">'; }
    else x = '<img src="' + FONDS[s] + v + (s === 'a' ? '.jpg' : '.webp') + '" alt="" draggable="false"' + (/^objet-/.test(v) ? ' class="objet"' : '') + '>';
    return faits[k] = x;
  }
  return { de: de, pays: pays };
})();
