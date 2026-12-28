// Les encres : comment un tracé devient un beau trait. Sert à la zone d'écriture (ecriture.js) et au cahier de belle écriture.
// Un trait est une liste plate [x, y, e, x, y, e, …] : la place, et l'épaisseur (1 = ordinaire). Rien n'est lissé après coup : l'encre suit la main.
//   Encre.epaisseur(plume, …)   l'épaisseur d'un point, d'après la pression du stylet si elle existe, sinon d'après la vitesse et le sens
//   Encre.bout(ctx, plume, …)   ne dessine que le petit bout nouveau : c'est ce qui permet à l'encre de suivre le doigt
//   Encre.trait(ctx, t, o)      redessine un trait entier ; o = { plume, couleur, gros, k, ox, oy }
(function () {
  'use strict';
  // angle : la plume large garde toujours la même inclinaison, c'est elle qui fait les pleins et les déliés
  var PLUMES = {
    feutre: { gros: 1.0 }, plume: { gros: 0.85 }, pointue: { gros: 0.95 }, large: { gros: 2.5, angle: -40 }, pinceau: { gros: 2.7 }
  };
  function epaisseur(plume, av, dx, dy, d, dt, pression, long) {
    var e, v = d / Math.max(1, dt);
    if (plume === 'large') return 1;
    if (plume === 'pinceau') {
      e = pression > 0 ? 0.3 + 1.25 * pression : 1.12 - Math.min(0.72, v * 0.42);      // le pinceau s'écrase quand la main ralentit, s'affine quand elle file
      return av + (e * Math.min(1, 0.45 + long / 26) - av) * 0.3;
    }
    if (plume === 'pointue') { e = pression > 0 ? 0.25 + 1.7 * pression : 0.95 + 0.8 * dy / d; return av + (Math.max(0.24, e) - av) * 0.28; }      // le bec s'ouvre en descendant, se ferme en montant
    if (pression > 0) e = 0.5 + 1.0 * pression;
    else if (plume === 'plume') e = 0.95 + 0.42 * dy / d - Math.min(0.16, v * 0.08);     // un plein en descendant, un délié en montant
    else e = 1.12 - Math.min(0.34, v * 0.16);
    return av + (e - av) * 0.35;
  }
  function bec(ctx, ax, ay, bx, by, l, angle) {      // la plume large : le bec, posé en a, glisse jusqu'en b
    var a = angle * Math.PI / 180, nx = Math.cos(a) * l / 2, ny = Math.sin(a) * l / 2;
    ctx.lineWidth = Math.max(0.8, l * 0.09); ctx.lineJoin = 'round';
    ctx.beginPath(); ctx.moveTo(ax - nx, ay - ny); ctx.lineTo(ax + nx, ay + ny); ctx.lineTo(bx + nx, by + ny); ctx.lineTo(bx - nx, by - ny); ctx.closePath(); ctx.fill(); ctx.stroke();
  }
  // s : l'état du trait en cours { mx, my, e } ; a et b à l'écran, e : l'épaisseur en b, gros : celle de la plume, en pixels
  function bout(ctx, plume, s, ax, ay, bx, by, e, gros) {
    var nx = (ax + bx) / 2, ny = (ay + by) / 2, P = PLUMES[plume] || PLUMES.feutre, l = gros * P.gros, n, i, f;
    if (plume === 'large') { bec(ctx, ax, ay, bx, by, l, P.angle); s.e = e; s.l = (s.l || 0) + Math.hypot(bx - ax, by - ay); return; }
    if (plume === 'pinceau') {
      n = Math.max(1, Math.ceil(Math.hypot(nx - s.mx, ny - s.my) / Math.max(1, l * 0.12))); ctx.beginPath();
      for (i = 1; i <= n; i++) { f = i / n; var x = (1 - f) * (1 - f) * s.mx + 2 * f * (1 - f) * ax + f * f * nx, y = (1 - f) * (1 - f) * s.my + 2 * f * (1 - f) * ay + f * f * ny, r = l * (s.e + (e - s.e) * f) / 2; ctx.moveTo(x + r, y); ctx.arc(x, y, r, 0, 6.2832); }
      ctx.fill(); s.mx = nx; s.my = ny; s.e = e; return;
    }
    ctx.lineCap = ctx.lineJoin = 'round'; ctx.lineWidth = l * e; ctx.beginPath(); ctx.moveTo(s.mx, s.my); ctx.quadraticCurveTo(ax, ay, nx, ny); ctx.stroke(); s.mx = nx; s.my = ny; s.e = e;
  }
  function point(ctx, plume, x, y, gros) { var P = PLUMES[plume] || PLUMES.feutre, l = gros * P.gros; if (plume === 'large') return bec(ctx, x, y, x + 0.1, y, l, P.angle); ctx.beginPath(); ctx.arc(x, y, l * (plume === 'pinceau' ? 0.28 : 0.5), 0, 6.2832); ctx.fill(); }
  function fin(ctx, plume, s, x, y, gros) {      // le crayon se lève : on finit le trait jusqu'au dernier point ; le pinceau finit en pointe
    var P = PLUMES[plume] || PLUMES.feutre, l = gros * P.gros, i, n = 8;
    // un point (sur le i) : le bec descend un peu en biais, et fait un losange, pas un accent
    if (plume === 'large') { if ((s.l || 0) < l * 0.6) { var a = (P.angle + 90) * Math.PI / 180, c = l * 0.36; bec(ctx, s.mx - Math.cos(a) * c, s.my - Math.sin(a) * c, s.mx + Math.cos(a) * c, s.my + Math.sin(a) * c, l * 0.8, P.angle); } return; }
    if (plume === 'pinceau') { ctx.beginPath(); n = Math.max(6, Math.ceil(Math.hypot(x - s.mx, y - s.my) * 1.3 / Math.max(1, l * s.e * 0.09))); for (i = 1; i <= n; i++) { var f = i / n, r = l * s.e * (1 - 0.8 * f) / 2, px = s.mx + (x - s.mx) * f * 1.3, py = s.my + (y - s.my) * f * 1.3; ctx.moveTo(px + r, py); ctx.arc(px, py, r, 0, 6.2832); } ctx.fill(); return; }
    ctx.lineCap = 'round'; ctx.lineWidth = l * s.e; ctx.beginPath(); ctx.moveTo(s.mx, s.my); ctx.lineTo(x, y); ctx.stroke();
  }
  function trait(ctx, t, o) {
    var k = o.k || 1, ox = o.ox || 0, oy = o.oy || 0, g = o.gros || 5, i, s, x = ox + t[0] * k, y = oy + t[1] * k;
    ctx.strokeStyle = ctx.fillStyle = o.couleur || '#1f2f9c'; point(ctx, o.plume, x, y, g); if (t.length < 6) { if (o.plume === 'large') fin(ctx, 'large', { mx: x, my: y, l: 0 }, x, y, g); return; }
    s = { mx: x, my: y, e: t[2] };
    for (i = 3; i < t.length; i += 3) { var bx = ox + t[i] * k, by = oy + t[i + 1] * k; bout(ctx, o.plume, s, x, y, bx, by, t[i + 2], g); x = bx; y = by; }
    fin(ctx, o.plume, s, x, y, g);
  }
  // Le modèle, comme la plume choisie l'écrirait : l'épaisseur le long d'un tracé [{x, y}, …], à pas réguliers ; k : pixels par unité. Rend [x, y, e, …]
  function profil(t, plume, k) {
    var pas = 4 / (k || 1), o = [t[0].x, t[0].y, plume === 'pinceau' ? 0.6 : 1], e = null, i, a = t[0], lg = 0; for (i = 1; i < t.length; i++) {
      var dx = t[i].x - a.x, dy = t[i].y - a.y, d = Math.hypot(dx, dy); while (d >= pas) { a = { x: a.x + dx / d * pas, y: a.y + dy / d * pas }; lg += 4; if (e === null) { e = 1; for (var j = 0; j < 9; j++) e = epaisseur(plume, e, dx, dy, d, 1e4, 0, 99); if (plume === 'pinceau') e = 0.6; o[2] = e; } e = epaisseur(plume, e, dx / d * 4, dy / d * 4, 4, plume === 'pinceau' ? 8 : 1e4, 0, lg); o.push(a.x, a.y, e); dx = t[i].x - a.x; dy = t[i].y - a.y; d = Math.hypot(dx, dy); }
    } if (t.length > 1) { var z = t[t.length - 1]; o.push(z.x, z.y, e === null ? 1 : e); } return o;
  }
  // le même tracé en petits morceaux de ruban (du SVG), à l'écran : [{ d, x, y, w, g, s, u, v }] ; w : la largeur, s : le chemin parcouru, (u, v) : le sens,
  // g : de 0 (un délié) à 1 (un plein), absent pour les plumes qui n'en font pas. Tous les morceaux tournent du même côté : ils se mettent bout à bout en un seul tracé.
  function ruban(t, plume, gros, G) {
    var P = PLUMES[plume] || PLUMES.feutre, l = gros * P.gros, an = (P.angle || 0) * Math.PI / 180, nx = Math.cos(an) * l / 2, ny = Math.sin(an) * l / 2, o = [], i, s = 0, n = function (v) { return v.toFixed(1); };
    function rond(x, y, r) { return 'M' + n(x - r) + ' ' + n(y) + 'a' + n(r) + ' ' + n(r) + ' 0 1 1 ' + n(2 * r) + ' 0a' + n(r) + ' ' + n(r) + ' 0 1 1 ' + n(-2 * r) + ' 0Z'; }
    function pan(q) { var a = 0, j; for (j = 0; j < 4; j++) a += q[j][0] * q[(j + 1) % 4][1] - q[(j + 1) % 4][0] * q[j][1]; if (a < 0) q.reverse(); return 'M' + q.map(function (p) { return n(p[0]) + ' ' + n(p[1]); }).join('L') + 'Z'; }
    var x = G.ox + t[0] * G.k, y = G.oy + t[1] * G.k, w = l * t[2]; if (t.length < 9) { var x1 = G.ox + t[t.length - 3] * G.k, y1 = G.oy + t[t.length - 2] * G.k; if (Math.hypot(x1 - x, y1 - y) < l * 0.6) return [{ d: plume === 'large' ? pan([[x - l * 0.38, y], [x, y - l * 0.38], [x + l * 0.38, y], [x, y + l * 0.38]]) : rond(x, y, l * 0.5), x: x, y: y, w: l, s: 1, u: 0, v: 0 }]; }
    for (i = 3; i < t.length; i += 3) {
      var X = G.ox + t[i] * G.k, Y = G.oy + t[i + 1] * G.k, W = l * t[i + 2], dx = X - x, dy = Y - y, d = Math.hypot(dx, dy); if (d < 0.05) continue; s += d; dx /= d; dy /= d; var g, c;
      if (plume === 'large') { g = Math.abs(dx * Math.sin(an) - dy * Math.cos(an)); c = pan([[x - nx, y - ny], [x + nx, y + ny], [X + nx, Y + ny], [X - nx, Y - ny]]); if (g < 0.2) c += pan([[x - dy * l * 0.05, y + dx * l * 0.05], [x + dy * l * 0.05, y - dx * l * 0.05], [X + dy * l * 0.05, Y - dx * l * 0.05], [X - dy * l * 0.05, Y + dx * l * 0.05]]); }
      else { g = plume === 'pointue' ? (t[i + 2] - 0.25) / 1.4 : plume === 'plume' ? (t[i + 2] - 0.53) / 0.84 : undefined; if (g !== undefined) g = Math.max(0, Math.min(1, g)); c = (o.length ? '' : rond(x, y, w / 2)) + pan([[x - dy * w / 2, y + dx * w / 2], [x + dy * w / 2, y - dx * w / 2], [X + dy * W / 2, Y - dx * W / 2], [X - dy * W / 2, Y + dx * W / 2]]) + rond(X, Y, W / 2); }
      o.push({ d: c, x: X, y: Y, w: plume === 'large' ? Math.max(1, l * g) : W, g: g, s: s, u: dx, v: dy }); x = X; y = Y; w = W;
    } return o;
  }
  // pour garder une page : moins de points, des nombres entiers (un mot tient en un kilo-octet)
  function leger(t) {
    var r = [Math.round(t[0]), Math.round(t[1]), Math.round(t[2] * 100) / 100], i, n = t.length, x = t[0], y = t[1];
    for (i = 3; i < n; i += 3) if (Math.hypot(t[i] - x, t[i + 1] - y) >= 7 || i === n - 3) { x = t[i]; y = t[i + 1]; r.push(Math.round(x), Math.round(y), Math.round(t[i + 2] * 100) / 100); }
    return r;
  }
  window.Encre = { PLUMES: PLUMES, epaisseur: epaisseur, bout: bout, point: point, fin: fin, trait: trait, profil: profil, ruban: ruban, leger: leger };
})();
