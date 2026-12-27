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
    ctx.strokeStyle = ctx.fillStyle = o.couleur || '#1f2f9c'; point(ctx, o.plume, x, y, g); if (t.length < 6) return;
    s = { mx: x, my: y, e: t[2] };
    for (i = 3; i < t.length; i += 3) { var bx = ox + t[i] * k, by = oy + t[i + 1] * k; bout(ctx, o.plume, s, x, y, bx, by, t[i + 2], g); x = bx; y = by; }
    fin(ctx, o.plume, s, x, y, g);
  }
  // pour garder une page : moins de points, des nombres entiers (un mot tient en un kilo-octet)
  function leger(t) {
    var r = [Math.round(t[0]), Math.round(t[1]), Math.round(t[2] * 100) / 100], i, n = t.length, x = t[0], y = t[1];
    for (i = 3; i < n; i += 3) if (Math.hypot(t[i] - x, t[i + 1] - y) >= 7 || i === n - 3) { x = t[i]; y = t[i + 1]; r.push(Math.round(x), Math.round(y), Math.round(t[i + 2] * 100) / 100); }
    return r;
  }
  window.Encre = { PLUMES: PLUMES, epaisseur: epaisseur, bout: bout, point: point, fin: fin, trait: trait, leger: leger };
})();
