// Ce que le maître montre : le modèle posé sur l'encre, l'encre qui le suit et s'illumine, un petit repère sur l'endroit exact, une flèche vers où aller.
// Que du dessin (du SVG). Les mesures sont dans maitre.js, la case d'écriture dans ecriture.js ; la page des parents montre les mêmes dessins.
//
//   Correction.pose(R, G, { suit, modele, defauts, choisi, numeros, anime })  ->  le SVG d'un regard, à l'écran (G : l'échelle k et l'origine ox, oy)
//     plume : (calligraphie) le modèle montre ses vrais pleins et déliés, avec cette plume, et deux petites étiquettes disent où ; en chinois, le vrai contour du trait
//   Correction.vignette(x)                     ->  un petit SVG tout seul : x = { tr: encre, mo: modèle, ma: endroit, de, ve }, en repère des lettres
(function () {
  'use strict';
  if (window.Correction) return;
  function n1(v) { return v.toFixed(1); }
  function chemin(l, G) { return l.map(function (p, i) { return (i ? 'L' : 'M') + n1(G.ox + p.x * G.k) + ' ' + n1(G.oy + p.y * G.k); }).join('') + (l.length < 2 ? 'l.1 0' : ''); }
  function boite(l) { var b = { x0: 1e9, x1: -1e9, y0: 1e9, y1: -1e9 }; l.forEach(function (p) { b.x0 = Math.min(b.x0, p.x); b.x1 = Math.max(b.x1, p.x); b.y0 = Math.min(b.y0, p.y); b.y1 = Math.max(b.y1, p.y); }); return b; }
  // la flèche : assez longue pour se voir, elle s'arrête là où il faut aller
  function fleche(d, G) {
    if (!d.de || !d.vers) return ''; var a = { x: G.ox + d.de.x * G.k, y: G.oy + d.de.y * G.k }, b = { x: G.ox + d.vers.x * G.k, y: G.oy + d.vers.y * G.k }, dx = b.x - a.x, dy = b.y - a.y, l = Math.hypot(dx, dy); if (l < 0.5) return ''; dx /= l; dy /= l; if (/^(ligne|bas|pente|barre)$/.test(d.code)) { var c = G.w && Math.max(a.x, b.x) > G.w - 34 ? -1 : 1; if (Math.abs(dy) > Math.abs(dx)) { a.x += 17 * c; b.x += 17 * c; } else { a.y -= 15; b.y -= 15; } }      /* à côté de l'encre, pour ne pas la cacher */ if (l < 30) { a = { x: b.x - dx * 30, y: b.y - dy * 30 }; l = 30; }
    if (G.w) { a.x = Math.max(8, Math.min(G.w - 8, a.x)); a.y = Math.max(8, Math.min(G.h - 8, a.y)); b.x = Math.max(8, Math.min(G.w - 8, b.x)); b.y = Math.max(8, Math.min(G.h - 8, b.y)); }
    var s = 'M' + n1(a.x) + ' ' + n1(a.y) + 'L' + n1(b.x) + ' ' + n1(b.y) + 'M' + n1(b.x - 10 * dx + 8 * dy) + ' ' + n1(b.y - 10 * dy - 8 * dx) + 'L' + n1(b.x) + ' ' + n1(b.y) + 'L' + n1(b.x - 10 * dx - 8 * dy) + ' ' + n1(b.y - 10 * dy + 8 * dx);
    return '<path class="ecr-fleche ecr-bord" d="' + s + '"/><path class="ecr-fleche" d="' + s + '"/>';
  }
  // le repère : le morceau de trait souligné, et un petit tour de crayon autour de lui seulement
  function repere(d, G, faible) {
    var t = d.trace; if (!t || !t.length) return ''; var b = boite(t), m = 9, x0 = G.ox + b.x0 * G.k - m, x1 = G.ox + b.x1 * G.k + m, y0 = G.oy + b.y0 * G.k - m, y1 = G.oy + b.y1 * G.k + m, cx = (x0 + x1) / 2, cy = (y0 + y1) / 2, rx = Math.max(15, (x1 - x0) / 2), ry = Math.max(15, (y1 - y0) / 2), s = '', i, a;
    if (G.w) { x0 = Math.max(3, cx - rx); x1 = Math.min(G.w - 3, cx + rx); y0 = Math.max(3, cy - ry); y1 = Math.min(G.h - 3, cy + ry); cx = (x0 + x1) / 2; cy = (y0 + y1) / 2; rx = (x1 - x0) / 2; ry = (y1 - y0) / 2; }
    for (i = 0; i <= 40; i++) { a = -2 + i / 40 * 6.75; s += (i ? 'L' : 'M') + n1(cx + rx * (1 + 0.002 * i) * Math.cos(a)) + ' ' + n1(cy + ry * (1 + 0.002 * i) * Math.sin(a)); }
    return '<path class="ecr-rond ecr-ici' + (faible ? ' ecr-faible' : '') + '" pathLength="1" d="' + s + '"/>';
  }
  // le vrai contour d'un trait de caractère (y vers le haut dans les données), posé avec le reste
  function contour(d, E, G) { var k = G.k * E.k; return '<path class="ecr-contour" transform="translate(' + n1(G.ox + E.x * G.k) + ' ' + n1(G.oy + (E.y + 900 * E.k) * G.k) + ') scale(' + k.toFixed(4) + ' ' + (-k).toFixed(4) + ')" d="' + d + '"/>'; }
  // une lettre comme la plume l'écrirait : tout le ruban, puis les pleins, plus foncés
  function encre(x, G, plume, garde) {
    var tout = '', gros = ''; x.modele.forEach(function (t) { var r = window.Encre.ruban(window.Encre.profil(t, plume, G.k), plume, G.gros || 5, G); garde.push(r); r.forEach(function (s) { tout += s.d; if (s.g > 0.7) gros += s.d; }); }); return '<path class="ecr-ruban" d="' + tout + '"/>' + (gros ? '<path class="ecr-ruban ecr-gras" d="' + gros + '"/>' : '');
  }
  // « plein » et « délié » : deux étiquettes au plus, près d'une vraie descente et d'une vraie montée, là où elles ne cachent ni l'encre ni l'endroit montré
  function etiquettes(rubans, G, defauts) {
    var h = '', pris = defauts.filter(function (d) { return d && d.trace && d.trace.length; }).map(function (d) { var b = boite(d.trace.concat(d.de ? [d.de] : [], d.vers ? [d.vers] : [])); return [G.ox + b.x0 * G.k - 20, G.oy + b.y0 * G.k - 20, G.ox + b.x1 * G.k + 20, G.oy + b.y1 * G.k + 20]; }), L = 74, H = 26;
    [['plein', function (s) { return s.g > 0.78; }], ['délié', function (s) { return s.g < 0.34; }]].forEach(function (e) {
      var l = [], best = null; rubans.forEach(function (r) { var a = 0, i; for (i = 0; i <= r.length; i++) if (i === r.length || !(r[i].g !== undefined && e[1](r[i]))) { if (i - a > 3) l.push({ m: r[(a + i) >> 1], n: r[i - 1].s - r[a].s }); a = i + 1; } });
      l.filter(function (c) { return c.n > 10; }).forEach(function (c) { [[1, 0], [-1, 0], [0, -1], [0, 1], [0.8, 0.8], [-0.8, -0.8], [0.8, -0.8], [-0.8, 0.8]].forEach(function (v) {
        var x = c.m.x + v[0] * (L / 2 + c.m.w / 2 + 9), y = c.m.y + v[1] * (H / 2 + c.m.w / 2 + 9), b = [x - L / 2, y - H / 2, x + L / 2, y + H / 2], n = 0; if (b[0] < 4 || b[1] < 4 || b[2] > (G.w || 1e4) - 4 || b[3] > (G.h || 1e4) - 4) return; if (pris.some(function (p) { return b[0] < p[2] && b[2] > p[0] && b[1] < p[3] && b[3] > p[1]; })) return;
        rubans.forEach(function (r) { r.forEach(function (s, i) { if (i % 2 === 0 && s.x + s.w / 2 > b[0] && s.x - s.w / 2 < b[2] && s.y > b[1] - 3 && s.y < b[3] + 3) n++; }); }); var note = n * 9 - Math.min(60, c.n); if (n < 8 && (!best || note < best.note)) best = { note: note, x: x, y: y, c: c, b: b };
      }); });
      if (!best) return; pris.push(best.b); var m = best.c.m, a = Math.atan2(m.v, m.u) * 180 / Math.PI, cx = Math.max(best.b[0], Math.min(best.b[2], m.x)), cy = Math.max(best.b[1], Math.min(best.b[3], m.y));
      h += '<g class="ecr-mot ecr-mot-' + (e[0] === 'plein' ? 'plein' : 'delie') + '"><path class="ecr-fil" d="M' + n1(cx) + ' ' + n1(cy) + 'L' + n1(m.x) + ' ' + n1(m.y) + '"/><rect x="' + n1(best.b[0]) + '" y="' + n1(best.b[1]) + '" width="' + L + '" height="' + H + '" rx="13"/><path class="ecr-sensmot" transform="translate(' + n1(best.b[0] + 14) + ' ' + n1(best.y) + ') rotate(' + a.toFixed(0) + ')" d="M-7 0H6M1-5L6 0L1 5"/><text x="' + n1(best.x + 10) + '" y="' + n1(best.y + 5) + '">' + e[0] + '</text></g>';
    }); return h ? '<g class="ecr-mots">' + h + '</g>' : '';
  }
  function pose(R, G, o) {
    var h = '', rubans = [], z = 0, l = Math.max(5, (R.zh ? 34 : 13) * G.k * (R.zh ? 1 : Math.max(0.7, Math.min(1.4, R.taille ? 1 / Math.max(0.6, 1 / R.taille) : 1))));
    if (o.modele !== false) h += '<g class="ecr-modele-pose' + (o.anime ? ' ecr-anime' : '') + '">' + R.lettres.map(function (x) { return '<g style="animation-delay:' + (z++ * Math.min(110, 700 / R.lettres.length)).toFixed(0) + 'ms">' + (o.plume && !R.zh ? encre(x, G, o.plume, rubans) : x.contour && R.echelle ? contour(x.contour, R.echelle, G) : x.modele.map(function (t) { return '<path stroke-width="' + n1(l) + '" d="' + chemin(t, G) + '"/>'; }).join('')) + '</g>'; }).join('') + '</g>';
    var apres = o.anime ? Math.min(900, z * 110 + 250) : 0;
    if (o.suit !== false) h += '<g class="ecr-suit' + (o.anime ? ' ecr-anime' : '') + '" style="animation-delay:' + apres + 'ms">' + R.suit.map(function (t) { return '<path stroke-width="' + n1((G.gros || 5) * (o.plume ? 1.2 : 1.9)) + '" d="' + chemin(t, G) + '"/>'; }).join('') + '</g>';
    var D = o.defauts || [], c = o.choisi || 0; h += '<g class="ecr-reperes' + (o.anime ? ' ecr-anime' : '') + '" style="animation-delay:' + (apres + 150) + 'ms">' + D.map(function (d, i) { return i === c ? '' : repere(d, G, true); }).join('') + (D[c] ? repere(D[c], G) + fleche(D[c], G) : '');
    if (o.numeros) D.forEach(function (d, i) { if (!d.trace || !d.trace.length) return; var b = boite(d.trace), x = G.ox + b.x0 * G.k - 14, y = G.oy + b.y0 * G.k - 14; x = Math.max(13, Math.min((G.w || 1e4) - 13, x)); y = Math.max(13, Math.min((G.h || 1e4) - 13, y)); h += '<g class="ecr-num' + (i === c ? ' ici' : '') + '"><circle cx="' + n1(x) + '" cy="' + n1(y) + '" r="12"/><text x="' + n1(x) + '" y="' + n1(y + 5.5) + '">' + (i + 1) + '</text></g>'; });
    return h + '</g>' + (o.plume && o.legende !== false ? etiquettes(rubans, G, D) : '');
  }

  // ---------- la vignette : pour l'avant et l'après, et pour la page des parents ----------
  function plat(t) { var r = [], i; for (i = 0; i < t.length; i += 2) r.push({ x: t[i], y: t[i + 1] }); return r; }
  var CSS = 'fill:none;stroke-linecap:round;stroke-linejoin:round;';
  function vignette(x, titre) {
    var tr = x.tr.map(plat), mo = (x.mo || []).map(plat), b = boite([].concat.apply([], tr.concat(mo).concat(x.ma ? [plat(x.ma)] : []))), zh = x.l === 'zh', m = zh ? 60 : 34, e = zh ? 24 : 8, g = { k: 1, ox: 0, oy: 0 }; if (zh) b = { x0: 0, y0: 0, x1: 1024, y1: 1024 };
    var v = [b.x0 - m, b.y0 - m, b.x1 - b.x0 + 2 * m, b.y1 - b.y0 + 2 * m], h = '<svg viewBox="' + v.map(Math.round).join(' ') + '" style="aspect-ratio:' + Math.round(v[2]) + '/' + Math.round(v[3]) + '" role="img" aria-label="' + String(titre || '').replace(/[&<"]/g, ' ') + '">';
    if (!zh) h += '<path style="' + CSS + 'stroke:#cfd6f6;stroke-width:2" d="M' + v[0] + ' 0h' + v[2] + 'M' + v[0] + ' -100h' + v[2] + '"/>'; else h += '<path style="' + CSS + 'stroke:#eab3a2;stroke-width:5" d="M0 0H1024V1024H0ZM0 512H1024M512 0V1024"/>';
    h += mo.map(function (t) { return '<path style="' + CSS + 'stroke:#8fd1b0;stroke-width:' + e * 2 + '" d="' + chemin(t, g) + '"/>'; }).join('') + tr.map(function (t) { return '<path style="' + CSS + 'stroke:#1f2f9c;stroke-width:' + e + '" d="' + chemin(t, g) + '"/>'; }).join('');
    if (x.ma && x.ma.length) { var r = boite(plat(x.ma)), p = zh ? 50 : 16; h += '<ellipse style="' + CSS + 'stroke:#c4620a;stroke-width:' + e * 0.8 + '" cx="' + (r.x0 + r.x1) / 2 + '" cy="' + (r.y0 + r.y1) / 2 + '" rx="' + ((r.x1 - r.x0) / 2 + p) + '" ry="' + ((r.y1 - r.y0) / 2 + p) + '"/>'; }
    if (x.de && x.ve) { var dx = x.ve[0] - x.de[0], dy = x.ve[1] - x.de[1], l = Math.hypot(dx, dy) || 1, q = zh ? 50 : 16; dx /= l; dy /= l; h += '<path style="' + CSS + 'stroke:#c4620a;stroke-width:' + e * 0.8 + '" d="M' + x.de + 'L' + x.ve + 'M' + n1(x.ve[0] - q * dx + q * dy) + ' ' + n1(x.ve[1] - q * dy - q * dx) + 'L' + x.ve + 'L' + n1(x.ve[0] - q * dx - q * dy) + ' ' + n1(x.ve[1] - q * dy + q * dx) + '"/>'; }
    return h + '</svg>';
  }
  function court(t, pas) { var r = [], i, a = null; t.forEach(function (p, j) { if (a && j < t.length - 1 && Math.hypot(p.x - a.x, p.y - a.y) < pas) return; r.push(Math.round(p.x), Math.round(p.y)); a = p; }); void i; return r; }      // assez de points pour revoir, pas plus
  window.Correction = { pose: pose, contour: contour, fleche: fleche, repere: repere, vignette: vignette, court: court, chemin: chemin, boite: boite };
})();
