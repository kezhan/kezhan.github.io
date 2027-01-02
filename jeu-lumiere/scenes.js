// Le phare et les ombres : le dessin des scènes sur le canvas. Chaque scène lit son état, demande les résultats à
// lumiere.js (rayons, ombres, Soleil, prisme, Lune) et les peint ; elle ne décide jamais elle-même de la physique.
// Repère commun : 1000 × 600 unités, mis à l'échelle par jeu.js (vue = { x0, y0, x1, y1, ech, ox, oy, dpr }).
(function () {
  'use strict';
  var L = window.Lum, D = window.Defis, RAD = Math.PI / 180, TAU = Math.PI * 2;
  var S = window.Scenes = {};

  /* ------------------------------------------------------------------ outils de dessin */
  function borne(v, a, b) { return v < a ? a : v > b ? b : v; }
  function mel(a, b, t) {                    // mélange de deux couleurs '#rrggbb'
    var x = parseInt(a.slice(1), 16), y = parseInt(b.slice(1), 16), r = [16, 8, 0].map(function (d) { return Math.round(((x >> d) & 255) + (((y >> d) & 255) - ((x >> d) & 255)) * t); });
    return 'rgb(' + r.join(',') + ')';
  }
  function chemin(c, pts, ferme) {
    c.beginPath();
    for (var i = 0; i < pts.length; i++) { if (i) c.lineTo(pts[i][0], pts[i][1]); else c.moveTo(pts[i][0], pts[i][1]); }
    if (ferme) c.closePath();
  }
  function rrect(c, x, y, w, h, r) {
    r = Math.min(r, w / 2, h / 2);
    c.beginPath(); c.moveTo(x + r, y); c.arcTo(x + w, y, x + w, y + h, r); c.arcTo(x + w, y + h, x, y + h, r); c.arcTo(x, y + h, x, y, r); c.arcTo(x, y, x + w, y, r); c.closePath();
  }
  function disque(c, x, y, r) { c.beginPath(); c.arc(x, y, r, 0, TAU); }
  function ovale(c, x, y, rx, ry, rot) { c.beginPath(); c.ellipse(x, y, rx, ry, rot || 0, 0, TAU); }
  function halo(c, x, y, r, rgb, a) {
    var g = c.createRadialGradient(x, y, 0, x, y, r);
    g.addColorStop(0, 'rgba(' + rgb + ',' + a + ')'); g.addColorStop(0.45, 'rgba(' + rgb + ',' + a * 0.35 + ')'); g.addColorStop(1, 'rgba(' + rgb + ',0)');
    c.save(); c.globalCompositeOperation = 'lighter'; c.fillStyle = g; disque(c, x, y, r); c.fill(); c.restore();
  }
  function texte(c, vue, s, x, y, o) {
    o = o || {};
    var t = Math.max(o.t || 18, 11.5 / vue.ech);
    c.font = (o.gras || 700) + ' ' + t + 'px "Baloo 2", system-ui, sans-serif'; c.textAlign = o.al || 'center'; c.textBaseline = 'middle';
    if (o.fond) {
      var w = c.measureText(s).width + t * 1.1, h = t * 1.5, x0 = o.al === 'left' ? x - t * 0.55 : o.al === 'right' ? x - w + t * 0.55 : x - w / 2;
      x0 = borne(x0, vue.x0 + 4, vue.x1 - w - 4);
      c.fillStyle = o.fond; rrect(c, x0, y - h / 2, w, h, h / 2); c.fill();
      if (o.al !== 'left' && o.al !== 'right') x = x0 + w / 2; else if (o.al === 'left') x = x0 + t * 0.55; else x = x0 + w - t * 0.55;
    }
    c.fillStyle = o.c || '#fff4dc'; c.fillText(s, x, y + t * 0.07);
  }
  function fleche(c, x, y, a, t) {           // petite pointe de flèche dirigée vers l'angle a (radians)
    c.save(); c.translate(x, y); c.rotate(a); c.beginPath(); c.moveTo(t, 0); c.lineTo(-t * 0.7, -t * 0.7); c.lineTo(-t * 0.3, 0); c.lineTo(-t * 0.7, t * 0.7); c.closePath(); c.fill(); c.restore();
  }
  function etoile(c, x, y, r, creux) {
    c.beginPath();
    for (var k = 0; k < 10; k++) { var a = -Math.PI / 2 + k * Math.PI / 5, q = k % 2 ? r * (creux || 0.46) : r; c.lineTo(x + Math.cos(a) * q, y + Math.sin(a) * q); }
    c.closePath();
  }
  function hasard(graine) { var s = graine; return function () { s = (s * 16807) % 2147483647; return s / 2147483647; }; }

  // un fond qui ne change pas est peint une fois dans une image à la taille du canvas, puis recopié
  function fond(c, vue, memoire, cle, peindre, alpha) {
    var w = c.canvas.width, h = c.canvas.height;
    if (!memoire.img || memoire.cle !== cle || memoire.img.width !== w || memoire.img.height !== h) {
      memoire.img = memoire.img || document.createElement('canvas'); memoire.img.width = w; memoire.img.height = h; memoire.cle = cle;
      var o = memoire.img.getContext('2d');
      o.setTransform(vue.ech * vue.dpr, 0, 0, vue.ech * vue.dpr, vue.ox * vue.dpr, vue.oy * vue.dpr);
      peindre(o);
    }
    c.save(); c.setTransform(1, 0, 0, 1, 0, 0); if (alpha !== undefined) c.globalAlpha = alpha; c.drawImage(memoire.img, 0, 0); c.restore();
  }

  // le rayon lumineux : plusieurs traits superposés qui s'additionnent, du halo large au cœur blanc
  function rayon(c, pts, rgb, force, coeur) {
    c.save(); c.globalCompositeOperation = 'lighter'; c.lineCap = 'round'; c.lineJoin = 'round';
    [[30, 0.045], [16, 0.09], [8, 0.2]].forEach(function (w) { c.strokeStyle = 'rgba(' + rgb + ',' + w[1] * force + ')'; c.lineWidth = w[0]; chemin(c, pts); c.stroke(); });
    c.strokeStyle = 'rgba(' + (coeur || '255,250,228') + ',' + 0.95 * force + ')'; c.lineWidth = 2.8; chemin(c, pts); c.stroke();
    c.restore();
  }

  /* ------------------------------------------------------------------ ombres douces
     La lampe n'est pas un point : on la découpe en 13 petits points et on additionne les 13 ombres. Là où toutes se
     recouvrent, l'ombre est noire ; au bord, seules quelques-unes arrivent : c'est la pénombre, plus large quand
     l'objet est près de la lampe. */
  var ECHANTILLONS = [[0, 0]], toileOmbre = document.createElement('canvas');
  (function () { var k; for (k = 0; k < 6; k++) ECHANTILLONS.push([0.5 * Math.cos(k * 60 * RAD), 0.5 * Math.sin(k * 60 * RAD)]); for (k = 0; k < 6; k++) ECHANTILLONS.push([Math.cos((k * 60 + 30) * RAD), Math.sin((k * 60 + 30) * RAD)]); })();
  var ECHANTILLONS_VITE = [ECHANTILLONS[0]].concat(ECHANTILLONS.slice(7));
  function ombres(c, vue, src, pO, polys, versMur, versSol, decoupe, o) {
    var e = 0.5, w = Math.ceil(c.canvas.width * e), h = Math.ceil(c.canvas.height * e), oc = toileOmbre.getContext('2d'), n = ECHANTILLONS.length;
    if (toileOmbre.width !== w || toileOmbre.height !== h) { toileOmbre.width = w; toileOmbre.height = h; }
    oc.setTransform(1, 0, 0, 1, 0, 0); oc.globalCompositeOperation = 'source-over'; oc.clearRect(0, 0, w, h);
    oc.setTransform(vue.ech * vue.dpr * e, 0, 0, vue.ech * vue.dpr * e, vue.ox * vue.dpr * e, vue.oy * vue.dpr * e);
    oc.globalCompositeOperation = 'lighter'; oc.fillStyle = 'rgba(' + (o.rgb || '10,10,34') + ',' + (1 / n) + ')';
    var ech = vue.vite ? ECHANTILLONS_VITE : ECHANTILLONS;   // pendant le glisser, 7 ombres suffisent ; les 13 reviennent quand on lâche
    n = ech.length; oc.fillStyle = 'rgba(' + (o.rgb || '10,10,34') + ',' + (1 / n) + ')';
    ech.forEach(function (d) {
      var om = L.ombre({ p: src.p, z: src.z + d[0] * (o.source || 7), y: src.y + d[1] * (o.source || 7) }, pO, polys);
      oc.beginPath();
      om.mur.forEach(function (p) { p.forEach(function (q, i) { var m = versMur(q); if (i) oc.lineTo(m[0], m[1]); else oc.moveTo(m[0], m[1]); }); oc.closePath(); });
      if (versSol) om.sol.forEach(function (p) { p.forEach(function (q, i) { var m = versSol(q); if (i) oc.lineTo(m[0], m[1]); else oc.moveTo(m[0], m[1]); }); oc.closePath(); });
      oc.fill('nonzero');
    });
    c.save(); decoupe(c); c.clip(); c.setTransform(1, 0, 0, 1, 0, 0); c.globalAlpha = o.alpha || 0.8; c.imageSmoothingEnabled = true;
    c.drawImage(toileOmbre, 0, 0, w, h, 0, 0, c.canvas.width, c.canvas.height); c.restore();
  }

  /* ------------------------------------------------------------------ personnages et objets */
  function objetCouleur(c, nom, x, y, ech, contour) {
    var f = D.FORMES[nom], polys = f.corps.map(function (p) { return D.polygone(p, 0, 0, ech).map(function (q) { return [x + q[0], y - q[1]]; }); });
    if (contour) { c.strokeStyle = contour; c.lineWidth = 5; c.lineJoin = 'round'; polys.forEach(function (p) { chemin(c, p, true); c.stroke(); }); }
    f.corps.forEach(function (p, i) { c.fillStyle = p[p[0] === 'e' ? 6 : 2]; chemin(c, polys[i], true); c.fill(); });
    f.details.forEach(function (p) { c.fillStyle = p[p[0] === 'e' ? 6 : 2]; chemin(c, D.polygone(p, 0, 0, ech).map(function (q) { return [x + q[0], y - q[1]]; }), true); c.fill(); });
  }
  // Plume, la petite chouette gardienne du phare. o = { eveil: 0|1, sombre: 0..1 }
  function chouette(c, x, y, s, o) {
    var n = o.sombre || 0, nuit = '#1b1b40';
    function t(col) { return n ? mel(col, nuit, n * 0.78) : col; }
    c.save(); c.translate(x, y); c.scale(s, s);
    c.fillStyle = t('#f0a04b'); ovale(c, -9, 37, 7, 4); c.fill(); ovale(c, 9, 37, 7, 4); c.fill();
    c.fillStyle = t('#5f4a8c'); ovale(c, -27, 8, 8.5, 19, 0.22); c.fill(); ovale(c, 27, 8, 8.5, 19, -0.22); c.fill();
    c.fillStyle = t('#7d62ad'); chemin(c, [[-25, -16], [-18, -41], [-5, -27]], true); c.fill(); chemin(c, [[25, -16], [18, -41], [5, -27]], true); c.fill();
    ovale(c, 0, 4, 29, 34); c.fill();
    c.fillStyle = t('#dccdf2'); ovale(c, 0, 14, 18, 21); c.fill();
    c.strokeStyle = t('#a98fd2'); c.lineWidth = 2; c.lineCap = 'round'; c.lineJoin = 'round';
    [[-7, 10], [5, 10], [-1, 19], [-9, 26], [7, 26]].forEach(function (p) { c.beginPath(); c.moveTo(p[0] - 3, p[1]); c.lineTo(p[0], p[1] + 3); c.lineTo(p[0] + 3, p[1]); c.stroke(); });
    if (o.eveil) {
      c.fillStyle = t('#fffaf0'); disque(c, -11.5, -11, 11.5); c.fill(); disque(c, 11.5, -11, 11.5); c.fill();
      c.fillStyle = t('#231b3a'); disque(c, -10.5, -10.5, 5.6); c.fill(); disque(c, 12.5, -10.5, 5.6); c.fill();
      c.fillStyle = t('#ffffff'); disque(c, -8.6, -12.6, 1.9); c.fill(); disque(c, 14.4, -12.6, 1.9); c.fill();
    } else {
      c.fillStyle = t('#a98fd2'); disque(c, -11.5, -11, 11.5); c.fill(); disque(c, 11.5, -11, 11.5); c.fill();
      c.strokeStyle = t('#231b3a'); c.lineWidth = 2.6; c.beginPath(); c.arc(-11.5, -12, 6.5, 0.15 * Math.PI, 0.85 * Math.PI); c.stroke(); c.beginPath(); c.arc(11.5, -12, 6.5, 0.15 * Math.PI, 0.85 * Math.PI); c.stroke();
    }
    c.fillStyle = t('#f0a04b'); chemin(c, [[-4.5, -4], [4.5, -4], [0, 5.5]], true); c.fill();
    c.restore();
  }
  // la lanterne : son verre est la cible des rayons (centre x y, rayon r)
  function lanterne(c, x, y, r, feu) {
    var s = r / 34;
    if (feu > 0) { halo(c, x, y, r * 3.6, '255,196,84', 0.55 * feu); halo(c, x, y, r * 1.5, '255,240,190', 0.6 * feu); }
    c.save(); c.translate(x, y); c.scale(s, s); c.lineCap = 'round';
    c.strokeStyle = '#c9a548'; c.lineWidth = 3; disque(c, 0, -29, 6); c.stroke();
    c.fillStyle = '#c9a548'; chemin(c, [[-15, -17], [15, -17], [9, -24], [-9, -24]], true); c.fill();
    if (feu > 0) { var g = c.createLinearGradient(0, -17, 0, 16); g.addColorStop(0, '#fff8cf'); g.addColorStop(1, '#ffb93b'); c.fillStyle = g; } else c.fillStyle = '#2a3266';
    rrect(c, -13, -17, 26, 33, 4); c.fill();
    if (feu > 0) { c.fillStyle = '#ffffff'; c.beginPath(); c.moveTo(0, -11); c.quadraticCurveTo(8, 2, 0, 9); c.quadraticCurveTo(-8, 2, 0, -11); c.fill(); }
    else { c.strokeStyle = 'rgba(255,255,255,.22)'; c.lineWidth = 2; c.beginPath(); c.moveTo(-7, -9); c.lineTo(-7, 3); c.stroke(); }
    c.strokeStyle = '#c9a548'; c.lineWidth = 2.4; c.beginPath(); c.moveTo(-4.5, -17); c.lineTo(-4.5, 16); c.moveTo(4.5, -17); c.lineTo(4.5, 16); c.stroke();
    c.fillStyle = '#a8842f'; rrect(c, -16, 15, 32, 7, 3); c.fill();
    c.restore();
  }
  function plumeEtLanterne(c, cible, feu, cote, vue) {
    var s = cible.r / 34, ox = cible.x + cote * (cible.r + 34 * s), oy = cible.y + 12 * s;
    c.strokeStyle = '#8a6a3c'; c.lineWidth = 4 * s; c.lineCap = 'round';
    c.beginPath(); c.moveTo(ox - cote * 22 * s, oy + 6 * s); c.lineTo(cible.x, cible.y - 44 * s); c.stroke();
    c.strokeStyle = '#c9a548'; c.lineWidth = 2 * s; c.beginPath(); c.moveTo(cible.x, cible.y - 44 * s); c.lineTo(cible.x, cible.y - 35 * s); c.stroke();
    if (!feu) { c.save(); c.setLineDash([6, 7]); c.strokeStyle = 'rgba(255,215,106,.4)'; c.lineWidth = 2.5; disque(c, cible.x, cible.y, cible.r); c.stroke(); c.restore(); }
    chouette(c, ox, oy, s * 1.05, { eveil: feu ? 1 : 0, sombre: feu ? 0 : 0.45 });
    lanterne(c, cible.x, cible.y, cible.r, feu);
    if (!feu) texte(c, vue, 'z z', ox + cote * 26 * s, oy - 52 * s, { t: 17 * s, c: 'rgba(255,244,220,.55)' });
  }
  function torche(c, x, y, a) {              // la lampe de poche : la lumière sort en (x, y), vers l'angle a
    c.save(); c.translate(x, y); c.rotate(a * RAD);
    c.fillStyle = '#0a0e28'; rrect(c, -86, -14, 66, 28, 10); c.fill();
    c.fillStyle = '#3d4580'; rrect(c, -84, -12, 62, 24, 9); c.fill();
    c.fillStyle = '#566098'; rrect(c, -80, -10, 54, 7, 4); c.fill();
    c.fillStyle = '#ff7f6e'; rrect(c, -62, -15, 16, 7, 3); c.fill();
    c.fillStyle = '#0a0e28'; chemin(c, [[-26, -14], [-5, -23], [3, -23], [3, 23], [-5, 23], [-26, 14]], true); c.fill();
    c.fillStyle = '#d7b04c'; chemin(c, [[-24, -12], [-5, -20], [0, -20], [0, 20], [-5, 20], [-24, 12]], true); c.fill();
    c.fillStyle = '#f3d88a'; chemin(c, [[-22, -11], [-6, -18], [-6, -9], [-22, -5]], true); c.fill();
    c.fillStyle = '#fffbe3'; ovale(c, 0, 0, 4.5, 18); c.fill();
    c.restore();
    halo(c, x, y, 54, '255,236,170', 0.55);
  }
  function murs(c, liste) {
    liste.forEach(function (m) {
      c.fillStyle = 'rgba(0,0,0,.35)'; rrect(c, m.x + 4, m.y + 7, m.w, m.h, 7); c.fill();
      var g = c.createLinearGradient(m.x, m.y, m.x, m.y + m.h); g.addColorStop(0, '#3a437f'); g.addColorStop(1, '#2a3166');
      c.fillStyle = g; rrect(c, m.x, m.y, m.w, m.h, 7); c.fill();
      c.save(); rrect(c, m.x, m.y, m.w, m.h, 7); c.clip(); c.strokeStyle = 'rgba(10,14,40,.5)'; c.lineWidth = 2;
      var pas = 26, long = m.w >= m.h, n = Math.ceil((long ? m.w : m.h) / pas), k;
      for (k = 1; k < n; k++) { c.beginPath(); if (long) { c.moveTo(m.x + k * pas, m.y); c.lineTo(m.x + k * pas, m.y + m.h); } else { c.moveTo(m.x, m.y + k * pas); c.lineTo(m.x + m.w, m.y + k * pas); } c.stroke(); }
      c.restore();
      c.strokeStyle = 'rgba(255,255,255,.16)'; c.lineWidth = 1.5; rrect(c, m.x + 1, m.y + 1, m.w - 2, m.h - 2, 6); c.stroke();
    });
  }
  function table(c, vue) {                   // la table d'optique, dans la pièce sombre
    var g = c.createRadialGradient(500, 300, 80, 500, 300, 760);
    g.addColorStop(0, '#1a2252'); g.addColorStop(1, '#070a20');
    c.fillStyle = g; c.fillRect(vue.x0 - 2, vue.y0 - 2, vue.x1 - vue.x0 + 4, vue.y1 - vue.y0 + 4);
    c.fillStyle = 'rgba(255,255,255,.07)';   // les trous de la table d'optique
    for (var x = Math.ceil(vue.x0 / 50) * 50; x < vue.x1; x += 50) for (var y = Math.ceil(vue.y0 / 50) * 50; y < vue.y1; y += 50) { disque(c, x, y, 1.7); c.fill(); }
  }
  function tournable(c, x, y, r, vif) {      // l'anneau fléché qui dit « ça tourne »
    c.save(); c.strokeStyle = c.fillStyle = vif ? 'rgba(255,215,106,.85)' : 'rgba(255,244,220,.3)'; c.lineWidth = vif ? 3 : 2.2; c.lineCap = 'round';
    [0, Math.PI].forEach(function (d) {
      c.beginPath(); c.arc(x, y, r, d + 0.5, d + 1.25); c.stroke();
      fleche(c, x + Math.cos(d + 1.25) * r, y + Math.sin(d + 1.25) * r, d + 1.25 + Math.PI / 2 + 0.12, vif ? 8 : 6.5);
    });
    c.restore();
  }
  function ang(a) { return ((a % 180) + 180) % 180; }

  /* ================================================================== la table des miroirs */
  S.banc = function (defi, env) {
    var mir = defi.miroirs.map(function (m) { return { x: m.x, y: m.y, l: m.l, a: m.a }; }), res, sel = 0, decal = 0, fantome = -1, memoire = {};
    var cote = defi.cible.x > 760 ? -1 : 1;
    function calc() { res = L.tracer({ lampe: defi.lampe, miroirs: mir, murs: defi.murs, cible: defi.cible }); }
    calc();
    function dessineMiroir(c, m, vif, pale) {
      c.save(); c.translate(m.x, m.y); c.rotate(m.a * RAD); if (pale) c.globalAlpha = 0.55;
      if (pale) { c.setLineDash([9, 8]); c.strokeStyle = '#7ef0c4'; c.lineWidth = 5; c.lineCap = 'round'; c.beginPath(); c.moveTo(-m.l / 2, 0); c.lineTo(m.l / 2, 0); c.stroke(); c.restore(); return; }
      c.fillStyle = 'rgba(0,0,0,.4)'; rrect(c, -m.l / 2 - 5, -4, m.l + 10, 17, 7); c.fill();
      c.fillStyle = vif ? '#ffd76a' : '#2b3470'; rrect(c, -m.l / 2 - 5, -8.5, m.l + 10, 17, 7); c.fill();
      var g = c.createLinearGradient(-m.l / 2, 0, m.l / 2, 0); g.addColorStop(0, '#a9bfe6'); g.addColorStop(0.35, '#f4faff'); g.addColorStop(0.55, '#c5d7f2'); g.addColorStop(1, '#8fa7d4');
      c.fillStyle = g; rrect(c, -m.l / 2, -4.5, m.l, 9, 3); c.fill();
      c.fillStyle = 'rgba(255,255,255,.85)'; rrect(c, -m.l / 2 + 8, -3, m.l * 0.22, 2.2, 1); c.fill();
      c.fillStyle = '#0a0e28'; disque(c, 0, 0, 10); c.fill(); c.fillStyle = '#ffd76a'; disque(c, 0, 0, 6.5); c.fill();
      c.restore();
    }
    function angles(c, vue, f, chiffres) {
      var an = Math.atan2(f.ny, f.nx), ae = Math.atan2(f.ey, f.ex), as = Math.atan2(f.sy, f.sx), R = 40;
      function part(a1, col, nom) {
        var d = a1 - an; while (d > Math.PI) d -= TAU; while (d < -Math.PI) d += TAU;
        c.fillStyle = 'rgba(' + col + ',.3)'; c.beginPath(); c.moveTo(f.x, f.y); c.arc(f.x, f.y, R, an, an + d, d < 0); c.closePath(); c.fill();
        c.strokeStyle = 'rgba(' + col + ',.95)'; c.lineWidth = 2.5; c.beginPath(); c.arc(f.x, f.y, R, an, an + d, d < 0); c.stroke();
        if (chiffres) texte(c, vue, nom + ' = ' + Math.round(f.i) + '°', f.x + Math.cos(an + d * 0.5) * (R + 12) + Math.cos(an + d) * 34, f.y + Math.sin(an + d * 0.5) * (R + 12) + Math.sin(an + d) * 34, { t: 17, c: 'rgb(' + col + ')', fond: 'rgba(9,12,36,.82)' });
      }
      c.save(); c.setLineDash([7, 6]); c.strokeStyle = 'rgba(255,255,255,.75)'; c.lineWidth = 2; c.beginPath(); c.moveTo(f.x, f.y); c.lineTo(f.x + f.nx * 84, f.y + f.ny * 84); c.stroke(); c.restore();
      part(ae, '120,214,255', 'i'); part(as, '255,160,205', 'r');
    }
    return {
      reglable: env.age !== '4',
      dessine: function (c, vue) {
        fond(c, vue, memoire, 'banc', function (o) { table(o, vue); murs(o, defi.murs); });
        mir.forEach(function (m, k) { if (!env.fini && !env.quiz) tournable(c, m.x, m.y, m.l / 2 + 16, k === sel && env.actif); });
        rayon(c, res.points.map(function (p) { return [p.x, p.y]; }), '255,206,110', 1);
        var bout = res.points[res.points.length - 1];
        if (!res.cible) halo(c, bout.x, bout.y, 26, '255,214,130', 0.5);
        mir.forEach(function (m, k) { dessineMiroir(c, m, k === sel && env.actif); });
        if (fantome >= 0) dessineMiroir(c, { x: mir[fantome].x, y: mir[fantome].y, l: mir[fantome].l, a: defi.solution[fantome] }, false, true);
        res.reflets.forEach(function (f, k) { if (env.age !== '4' || k === 0) angles(c, vue, f, env.age !== '4'); });
        torche(c, defi.lampe.x, defi.lampe.y, defi.lampe.a);
        plumeEtLanterne(c, defi.cible, res.cible ? 1 : 0, cote, vue);
      },
      poignees: function () { return mir.map(function (m, k) { return { id: k, x: m.x, y: m.y, r: m.l / 2 + 18 }; }); },
      prise: function (id, x, y) { sel = id; fantome = -1; decal = Math.atan2(y - mir[id].y, x - mir[id].x) / RAD - mir[id].a; },
      glisse: function (id, x, y) { var m = mir[id]; if (Math.hypot(x - m.x, y - m.y) < 14) return; m.a = ang(Math.atan2(y - m.y, x - m.x) / RAD - decal); calc(); },
      lache: function (id) {                 // à 4 ans, un réglage presque juste est accepté : le miroir finit le geste
        if (env.age !== '4' || res.cible) return;
        var m = mir[id], a0 = m.a, d, s;
        for (d = 0.5; d <= 7; d += 0.5) for (s = -1; s <= 1; s += 2) { m.a = ang(a0 + s * d); calc(); if (res.cible) return; }
        m.a = a0; calc();
      },
      pousse: function (sens) { mir[sel].a = ang(mir[sel].a + sens * 0.5); fantome = -1; calc(); },
      suivant: function () { sel = (sel + 1) % mir.length; },
      etat: function () { return { gagne: res.cible, aide: res.fin === 'mur' && defi.aides.mur ? 'mur' : 'defaut' }; },
      montre: function () {
        var k, vus = res.miroirs.slice();
        fantome = -1;
        for (k = 0; k < mir.length; k++) if (L.ecartAngle(mir[k].a * 2, defi.solution[k] * 2) > 5) { fantome = k; break; }
        if (fantome >= 0) sel = fantome;
        return vus;
      },
      cache: function () { fantome = -1; },
      // pour les essais : les angles actuels et le centre de chaque miroir
      lire: function () { return { miroirs: mir.map(function (m) { return { x: m.x, y: m.y, a: m.a }; }), solution: defi.solution }; }
    };
  };

  /* ================================================================== le théâtre d'ombres */
  S.theatre = function (defi, env) {
    var SRC = { p: 300, z: 0, y: 70 }, PO = 140, ECH = 1.2, X0 = 500, Y0 = 496, memoire = {};
    var polys = D.silhouette(defi.objet, 0, 0, ECH), compare = null, leve = 0;
    function mur(q) { return [X0 + q[0], Y0 - q[1]]; }
    function drap(c) { rrect(c, 176, 66, 648, 436, 10); }
    return {
      dessine: function (c, vue) {
        fond(c, vue, memoire, 'theatre', function (o) {
          var g = o.createLinearGradient(0, 0, 0, 600); g.addColorStop(0, '#0a0d28'); g.addColorStop(1, '#141a45');
          o.fillStyle = g; o.fillRect(vue.x0 - 2, vue.y0 - 2, vue.x1 - vue.x0 + 4, vue.y1 - vue.y0 + 4);
          o.fillStyle = '#1b1838'; o.fillRect(vue.x0 - 2, 520, vue.x1 - vue.x0 + 4, vue.y1 - 518);
          o.fillStyle = 'rgba(255,214,140,.07)'; ovale(o, 500, 540, 420, 40); o.fill();
        });
        // le drap, éclairé par derrière
        c.save(); drap(c); c.clip();
        var g = c.createRadialGradient(X0, Y0 - SRC.y - 60, 20, X0, Y0 - SRC.y - 60, 520);
        g.addColorStop(0, '#fff9e2'); g.addColorStop(0.45, '#f6dfa6'); g.addColorStop(1, '#b08a5c');
        c.fillStyle = g; c.fillRect(170, 60, 660, 450);
        c.restore();
        ombres(c, vue, SRC, PO, polys, mur, null, drap, { alpha: 0.86 - leve * 0.6, rgb: '34,20,44', source: 6 });
        c.save(); drap(c); c.clip();
        if (compare) {
          c.setLineDash([10, 8]); c.lineWidth = 4; c.strokeStyle = '#e2483d'; c.lineJoin = 'round';
          L.ombre(SRC, PO, D.silhouette(compare, 0, 0, ECH)).mur.forEach(function (p) { chemin(c, p.map(mur), true); c.stroke(); });
          c.setLineDash([]);
        }
        if (leve > 0) {
          c.globalAlpha = leve; halo(c, X0, Y0 - SRC.y - 20, 150, '255,244,200', 0.7);
          objetCouleur(c, defi.objet, X0, Y0, ECH, '#3a2a3f'); c.globalAlpha = 1;
        }
        c.strokeStyle = 'rgba(120,90,60,.13)'; c.lineWidth = 3;
        [250, 345, 430, 560, 655, 760].forEach(function (x, i) { c.beginPath(); c.moveTo(x, 66); c.quadraticCurveTo(x + (i % 2 ? 9 : -9), 290, x, 502); c.stroke(); });
        c.restore();
        // le cadre en bois et les rideaux
        c.fillStyle = '#6b4226'; rrect(c, 158, 46, 684, 24, 8); c.fill(); rrect(c, 158, 60, 22, 466, 8); c.fill(); rrect(c, 820, 60, 22, 466, 8); c.fill();
        c.fillStyle = '#8a5a3c'; rrect(c, 158, 46, 684, 9, 5); c.fill();
        [[1, 60], [-1, 940]].forEach(function (r) {
          var s = r[0], x = r[1];
          c.fillStyle = '#7a2238'; c.beginPath(); c.moveTo(x - s * 80, 20); c.lineTo(x + s * 96, 20); c.quadraticCurveTo(x + s * 104, 300, x + s * 60, 560); c.lineTo(x - s * 80, 580); c.closePath(); c.fill();
          c.strokeStyle = 'rgba(0,0,0,.25)'; c.lineWidth = 5; [-30, 14, 56].forEach(function (d) { c.beginPath(); c.moveTo(x + s * d, 24); c.quadraticCurveTo(x + s * (d + 16), 300, x + s * (d - 14), 566); c.stroke(); });
          c.fillStyle = '#ffd76a'; rrect(c, x - s * 80 - (s < 0 ? 180 : 0), 12, 180, 14, 6); c.fill();
        });
        if (!leve && !compare) texte(c, vue, '?', X0, 108, { t: 46, c: 'rgba(90,60,40,.5)', gras: 800 });
      },
      poignees: function () { return []; },
      choix: function () { return { genre: 'formes', liste: defi.choix.map(function (v) { return { v: v, nom: D.FORMES[v].nom }; }) }; },
      repond: function (v) {
        if (v === defi.objet) { compare = null; leve = 1; return { ok: true }; }
        compare = v;
        return { ok: false, texte: 'En rouge, voici l’ombre que ferait ' + D.FORMES[v].nom + ' : ce n’est pas la même forme. ' + D.FORMES[defi.objet].indice };
      },
      etat: function () { return { gagne: false, aide: 'indice' }; },
      montre: function () { return null; }, cache: function () { compare = null; },
      indice: function () { return 'L’ombre dessine le contour de ce qui arrête la lumière. ' + D.FORMES[defi.objet].indice; },
      lire: function () { return { juste: defi.objet }; }
    };
  };

  /* ================================================================== la pièce : lampe, objet, ombre sur le mur et le sol */
  S.piece = function (defi, env) {
    var AX = -0.62, AY = 0.40, X0 = 660, Y0 = 400, memoire = {};
    var pos = { lampe: defi.lampe, pose: defi.pose }, etape = 0, r, decal = 0, guide = false;
    var polys = D.silhouette(defi.objet), boite = L.etendue(polys);
    function M(q) { return [X0 + q[0], Y0 - q[1]]; }
    function Sol(q) { return [X0 + q[0] + AX * q[1], Y0 + AY * q[1]]; }
    function P3(p, z, y) { return [X0 + z + AX * p, Y0 - y + AY * p]; }
    function calc() { r = D.regles.piece(defi, etape, pos); }
    calc();
    function plage() { return defi.mesure ? D.PIECE.mesure : D.PIECE[defi.bouge]; }
    function zone(c) { c.beginPath(); c.rect(340, 28, 640, 372); c.moveTo(340, 400); c.lineTo(980, 400); c.lineTo(980 + AX * 470, 400 + AY * 470); c.lineTo(340 + AX * 470, 400 + AY * 470); c.closePath(); }
    function sol(c) { chemin(c, [[340, 400], [980, 400], [980 + AX * 470, 400 + AY * 470], [340 + AX * 470, 400 + AY * 470]], true); }
    function cote(c, vue, a, b, s, ou) {       // une cote : trait à deux flèches et sa mesure
      c.strokeStyle = c.fillStyle = 'rgba(255,244,220,.9)'; c.lineWidth = 2; c.beginPath(); c.moveTo(a[0], a[1]); c.lineTo(b[0], b[1]); c.stroke();
      var d = Math.atan2(b[1] - a[1], b[0] - a[0]); fleche(c, b[0], b[1], d, 6); fleche(c, a[0], a[1], d + Math.PI, 6);
      ou = ou === undefined ? 0.5 : ou;
      texte(c, vue, s, a[0] + (b[0] - a[0]) * ou, a[1] + (b[1] - a[1]) * ou, { t: 17, fond: 'rgba(9,12,36,.85)' });
    }
    return {
      reglable: !!defi.mesure,
      dessine: function (c, vue) {
        fond(c, vue, memoire, 'piece', function (o) {
          o.fillStyle = '#070a20'; o.fillRect(vue.x0 - 2, vue.y0 - 2, vue.x1 - vue.x0 + 4, vue.y1 - vue.y0 + 4);
          var g = o.createLinearGradient(0, 28, 0, 400); g.addColorStop(0, '#1d2350'); g.addColorStop(1, '#262d62');
          o.fillStyle = g; o.fillRect(340, 28, 640, 372);
          var h = hasard(7), k;
          o.fillStyle = 'rgba(255,255,255,.05)';
          for (k = 0; k < 46; k++) { etoile(o, 352 + h() * 616, 40 + h() * 340, 3 + h() * 4); o.fill(); }
          g = o.createLinearGradient(0, 400, 0, 590); g.addColorStop(0, '#2a2150'); g.addColorStop(1, '#17132e');
          o.fillStyle = g; sol(o); o.fill();
          o.save(); sol(o); o.clip(); o.strokeStyle = 'rgba(0,0,0,.22)'; o.lineWidth = 2;
          for (k = 0; k <= 10; k++) { o.beginPath(); o.moveTo(340 + k * 64, 400); o.lineTo(340 + k * 64 + AX * 470, 400 + AY * 470); o.stroke(); }
          o.restore();
          o.fillStyle = '#12173a'; o.fillRect(340, 388, 640, 12);
          // la lumière de la lampe sur le mur : la lampe glisse sans changer de hauteur, cette tache ne bouge donc pas
          g = o.createRadialGradient(X0, Y0 - r.S.y, 10, X0, Y0 - r.S.y, 520);
          g.addColorStop(0, 'rgba(255,240,196,.92)'); g.addColorStop(0.4, 'rgba(255,220,150,.55)'); g.addColorStop(1, 'rgba(255,200,120,0)');
          o.fillStyle = g; o.fillRect(340, 28, 640, 372);
        });
        var src = P3(pos.lampe, 0, r.S.y), g;
        // la lumière de la lampe sur le sol
        c.save(); sol(c); c.clip();
        var cs = Sol([0, pos.lampe * 0.45]); g = c.createRadialGradient(cs[0], cs[1], 10, cs[0], cs[1], 430);
        g.addColorStop(0, 'rgba(255,226,160,.5)'); g.addColorStop(1, 'rgba(255,200,120,0)');
        c.fillStyle = g; c.fillRect(0, 400, 1000, 200); c.restore();
        ombres(c, vue, r.S, pos.pose, polys, M, Sol, zone, { alpha: 0.82, rgb: '12,12,38', source: 7 });
        c.fillStyle = '#12173a'; c.globalAlpha = 0.55; c.fillRect(340, 388, 640, 12); c.globalAlpha = 1;

        if (defi.mesure) {                   // l'ombre et sa mesure
          var y = Math.max(86, Y0 - 110 - 49 * r.k - 24), zg = borne(r.gauche, -318, 0), zd = borne(r.droite, 0, 318);
          c.strokeStyle = 'rgba(255,244,220,.5)'; c.lineWidth = 1.5; c.setLineDash([4, 5]);
          [zg, zd].forEach(function (z) { c.beginPath(); c.moveTo(X0 + z, y); c.lineTo(X0 + z, Y0 - 110); c.stroke(); }); c.setLineDash([]);
          cote(c, vue, [X0 + zg, y], [X0 + zd, y], 'ombre : ' + Math.round(r.cm) + ' cm');
          texte(c, vue, 'but : ' + r.but + ' cm', 430, 54, { t: 19, c: '#231b3a', fond: r.gagne ? '#7ef0c4' : '#ffd76a' });
        } else {                             // l'étoile à atteindre
          var ye = Y0 - defi.etoile, ok = r.gagne;
          c.save(); c.setLineDash([10, 9]); c.strokeStyle = ok ? 'rgba(126,240,196,.9)' : 'rgba(40,30,60,.55)'; c.lineWidth = 3; c.beginPath(); c.moveTo(X0 - 170, ye); c.lineTo(X0 + 150, ye); c.stroke(); c.restore();
          if (ok) halo(c, X0 + 186, ye, 70, '255,220,120', 0.8);
          c.fillStyle = ok ? '#ffd76a' : 'rgba(255,215,106,.25)'; c.strokeStyle = ok ? '#fff4dc' : '#ffd76a'; c.lineWidth = 3; c.lineJoin = 'round';
          etoile(c, X0 + 186, ye, 26); c.fill(); c.stroke();
        }
        // le rail de ce qui glisse
        var pl = plage(), a = Sol([0, pl[0]]), b = Sol([0, pl[1]]), actif = env.actif || guide;
        c.strokeStyle = 'rgba(0,0,0,.4)'; c.lineWidth = 12; c.lineCap = 'round'; c.beginPath(); c.moveTo(a[0], a[1]); c.lineTo(b[0], b[1]); c.stroke();
        c.strokeStyle = actif ? '#ffd76a' : 'rgba(255,215,106,.55)'; c.lineWidth = 4; c.setLineDash([2, 12]); c.beginPath(); c.moveTo(a[0], a[1]); c.lineTo(b[0], b[1]); c.stroke(); c.setLineDash([]);
        if (!env.fini && !env.quiz) {
          c.fillStyle = '#ffd76a'; var d = Math.atan2(b[1] - a[1], b[0] - a[0]);
          if (!guide || guide > 0) fleche(c, a[0] - Math.cos(d) * 14, a[1] - Math.sin(d) * 14, d + Math.PI, guide > 0 ? 15 : 9);
          if (!guide || guide < 0) fleche(c, b[0] + Math.cos(d) * 14, b[1] + Math.sin(d) * 14, d, guide < 0 ? 15 : 9);
        }
        if (defi.mesure) {
          c.strokeStyle = 'rgba(255,244,220,.28)'; c.lineWidth = 1.5; c.setLineDash([4, 5]);
          [[P3(pos.lampe, 0, 0), P3(pos.lampe, 200, 0)], [P3(pos.pose, 0, 0), P3(pos.pose, 96, 0)], [P3(0, 0, 0), P3(0, 200, 0)]].forEach(function (s) { c.beginPath(); c.moveTo(s[0][0], s[0][1]); c.lineTo(s[1][0], s[1][1]); c.stroke(); });
          c.setLineDash([]);
        }
        // les rayons qui frôlent l'objet : ils dessinent le bord de l'ombre
        var haut = boite.y1, bords = defi.mesure ? [[-49, 110], [49, 110]] : [[0, haut]];
        c.save(); c.globalCompositeOperation = 'lighter'; c.strokeStyle = 'rgba(255,226,150,.5)'; c.lineWidth = 2; c.setLineDash([3, 7]); c.lineCap = 'round';
        bords.forEach(function (q) {
          var fin = M([r.S.z + (q[0] - r.S.z) * r.k, r.S.y + (q[1] - r.S.y) * r.k]);
          c.beginPath(); c.moveTo(src[0], src[1]); c.lineTo(fin[0], Math.max(fin[1], 28)); c.stroke();
        });
        c.restore();
        // l'objet, puis la lampe (plus près de nous)
        var pied = P3(pos.pose, 0, 0);
        c.fillStyle = 'rgba(0,0,0,.3)'; ovale(c, pied[0], pied[1] + 2, (boite.z1 - boite.z0) * 0.42, 7); c.fill();
        objetCouleur(c, defi.objet, pied[0], pied[1], 1, '#0a0e28');
        if (defi.mesure) cote(c, vue, [pied[0] - 49, pied[1] - 172], [pied[0] + 49, pied[1] - 172], defi.largeur + ' cm');
        var sp = P3(pos.lampe, 0, 0);
        c.strokeStyle = '#0a0e28'; c.lineWidth = 7; c.lineCap = 'round';
        [[-20, 4], [18, 6], [-2, -6]].forEach(function (q) { c.beginPath(); c.moveTo(src[0], src[1] + 12); c.lineTo(sp[0] + q[0], sp[1] + q[1]); c.stroke(); });
        c.strokeStyle = '#6b7396'; c.lineWidth = 3.5;
        [[-20, 4], [18, 6], [-2, -6]].forEach(function (q) { c.beginPath(); c.moveTo(src[0], src[1] + 12); c.lineTo(sp[0] + q[0], sp[1] + q[1]); c.stroke(); });
        halo(c, src[0], src[1], 120, '255,226,150', 0.5);
        c.fillStyle = '#0a0e28'; disque(c, src[0], src[1], 24); c.fill();
        c.fillStyle = '#d7b04c'; disque(c, src[0], src[1], 21); c.fill();
        c.fillStyle = '#fffbe3'; disque(c, src[0] + 3, src[1] - 2, 14.5); c.fill();
        halo(c, src[0] + 3, src[1] - 2, 44, '255,250,220', 0.8);
        if (defi.mesure) {
          cote(c, vue, P3(pos.lampe, 96, 0), P3(pos.pose, 96, 0), 'lampe → disque : ' + Math.round(r.dObjet) + ' cm', 0.5);
          cote(c, vue, P3(pos.lampe, 200, 0), P3(0, 200, 0), 'lampe → mur : ' + Math.round(r.dMur) + ' cm', 0.82);
        }
      },
      poignees: function () {
        var q = defi.bouge === 'lampe' ? P3(pos.lampe, 0, r.S.y) : P3(pos.pose, 0, (boite.y1 + boite.y0) / 2);
        return [{ id: defi.bouge, x: q[0], y: q[1], r: defi.bouge === 'lampe' ? 58 : 72 }];
      },
      prise: function (id, x, y) { guide = false; decal = (x * AX + y * AY) / (AX * AX + AY * AY) - (id === 'lampe' ? pos.lampe : pos.pose); },
      glisse: function (id, x, y) { this.place((x * AX + y * AY) / (AX * AX + AY * AY) - decal); },
      place: function (p) {
        var pl = plage();
        p = borne(p, pl[0], pl[1]);
        if (defi.mesure) p = pos.lampe - Math.round((pos.lampe - p) / defi.cm) * defi.cm;      // le disque avance centimètre par centimètre
        if (defi.bouge === 'lampe') pos.lampe = p; else pos.pose = p;
        calc();
      },
      lache: function () {},
      pousse: function (sens) { guide = false; this.place((defi.bouge === 'lampe' ? pos.lampe : pos.pose) + sens * (defi.mesure ? defi.cm : 6)); },
      etape: function (n) { etape = n; calc(); },
      etat: function () { return { gagne: r.gagne, aide: r.ecart < 0 ? 'petit' : 'grand' }; },
      // l'aide montre dans quel sens glisser (vers le mur : p diminue)
      montre: function () { var grandir = r.ecart < 0, versMur = defi.bouge === 'lampe' ? grandir : !grandir; guide = versMur ? 1 : -1; return guide; },
      cache: function () { guide = false; },
      lire: function () { return { pos: pos, r: r, plage: plage(), vers: function (p) { return defi.bouge === 'lampe' ? P3(p, 0, r.S.y) : P3(p, 0, (boite.y1 + boite.y0) / 2); } }; }
    };
  };

  /* ================================================================== les matières */
  function panneauMatiere(c, m, x, y1, y2) {
    var q = [[x - 24, y1 + 16], [x + 24, y1 - 16], [x + 24, y2 - 16], [x - 24, y2 + 16]], k;
    c.save(); chemin(c, q, true);
    if (m === 'vitre') { c.fillStyle = 'rgba(150,215,255,.16)'; c.fill(); c.clip(); c.strokeStyle = 'rgba(255,255,255,.5)'; c.lineWidth = 5; c.beginPath(); c.moveTo(x - 14, y1 + 40); c.lineTo(x + 10, y1 + 8); c.moveTo(x - 12, y1 + 74); c.lineTo(x + 14, y1 + 38); c.stroke(); }
    else if (m === 'eau') {
      c.fillStyle = 'rgba(150,215,255,.12)'; c.fill(); c.clip();
      c.fillStyle = 'rgba(70,170,255,.4)'; c.fillRect(x - 30, y1 + 26, 60, y2 - y1);
      c.strokeStyle = 'rgba(220,245,255,.8)'; c.lineWidth = 2.5; c.beginPath(); c.moveTo(x - 24, y1 + 42); c.quadraticCurveTo(x - 10, y1 + 24, x, y1 + 26); c.quadraticCurveTo(x + 12, y1 + 28, x + 24, y1 + 10); c.stroke();
      c.fillStyle = 'rgba(255,255,255,.55)'; [[-8, 90, 3], [6, 120, 2.2], [-2, 60, 2], [10, 70, 2.6]].forEach(function (b) { disque(c, x + b[0], y1 + b[1], b[2]); c.fill(); });
    } else if (m === 'calque') { c.fillStyle = 'rgba(244,244,236,.62)'; c.fill(); }
    else if (m === 'depoli') { c.fillStyle = 'rgba(200,228,240,.5)'; c.fill(); c.clip(); var h = hasard(11); c.fillStyle = 'rgba(255,255,255,.5)'; for (k = 0; k < 90; k++) { disque(c, x - 24 + h() * 48, y1 - 16 + h() * (y2 - y1 + 32), 1.3); c.fill(); } }
    else if (m === 'carton') { c.fillStyle = '#b98a5a'; c.fill(); c.clip(); c.strokeStyle = 'rgba(90,60,30,.35)'; c.lineWidth = 2; for (k = 0; k < 12; k++) { c.beginPath(); c.moveTo(x - 24 + k * 4.4, y1 - 20); c.lineTo(x - 24 + k * 4.4, y2 + 20); c.stroke(); } }
    else { c.fillStyle = '#8a5a3c'; c.fill(); c.clip(); c.strokeStyle = 'rgba(50,28,12,.5)'; c.lineWidth = 2.5; for (k = 1; k < 4; k++) { c.beginPath(); c.moveTo(x - 30, y1 + k * (y2 - y1) / 4 + 12); c.lineTo(x + 30, y1 + k * (y2 - y1) / 4 - 20); c.stroke(); } c.fillStyle = 'rgba(50,28,12,.45)'; ovale(c, x + 4, y1 + 60, 5, 8); c.fill(); }
    c.restore();
    c.strokeStyle = (m === 'carton' || m === 'bois') ? 'rgba(0,0,0,.4)' : 'rgba(225,242,255,.85)'; c.lineWidth = 2.5; c.lineJoin = 'round'; chemin(c, q, true); c.stroke();
  }
  S.matiere = function (defi, env) {
    var G = D.MATIERE, lampe = G.lampe, pan = G.panneau, cible = G.cible, matiere = null, rang = 0, fautes = 0, etat = 'net', memoire = {};
    if (defi.mode === 'classer') matiere = defi.objets[0];
    function calc() { etat = D.regles.matiere(matiere); }
    calc();
    return {
      dessine: function (c, vue) {
        fond(c, vue, memoire, 'matiere', function (o) { table(o, vue); });
        var X = Math.max(1010, vue.x1 + 10), ouv = 0.47, haut = Math.tan(-ouv), bas = Math.tan(ouv);
        function yA(x, pente) { return lampe.y + (x - lampe.x) * pente; }
        var p1 = (pan.y1 - lampe.y) / (pan.x - lampe.x), p2 = (pan.y2 - lampe.y) / (pan.x - lampe.x);
        var g = c.createRadialGradient(lampe.x, lampe.y, 20, lampe.x, lampe.y, 900);
        g.addColorStop(0, 'rgba(255,214,120,.6)'); g.addColorStop(0.45, 'rgba(255,200,100,.3)'); g.addColorStop(1, 'rgba(255,190,90,.17)');
        c.save(); c.globalCompositeOperation = 'lighter'; c.fillStyle = g;
        // la lumière qui passe au-dessus et au-dessous du panneau, et celle qui va de la lampe au panneau
        chemin(c, [[lampe.x, lampe.y], [X, yA(X, haut)], [X, yA(X, p1)], [pan.x, pan.y1]], true); c.fill();
        chemin(c, [[lampe.x, lampe.y], [pan.x, pan.y2], [X, yA(X, p2)], [X, yA(X, bas)]], true); c.fill();
        chemin(c, [[lampe.x, lampe.y], [pan.x, pan.y1], [pan.x, pan.y2]], true); c.fill();
        // derrière le panneau : tout passe, un peu passe en s'éparpillant, ou rien ne passe
        if (etat === 'net') { c.globalAlpha = matiere ? 0.9 : 1; chemin(c, [[pan.x, pan.y1], [X, yA(X, p1)], [X, yA(X, p2)], [pan.x, pan.y2]], true); c.fill(); }
        else if (etat === 'diffus') {
          // la lumière ressort du panneau dans toutes les directions : des éventails de plus en plus larges
          var g2 = c.createRadialGradient(pan.x, 300, 10, pan.x, 300, 520); g2.addColorStop(0, 'rgba(255,236,190,.085)'); g2.addColorStop(1, 'rgba(255,226,170,0)');
          c.fillStyle = g2;
          [0.25, 0.5, 0.8, 1.2, 1.7, 2.4].forEach(function (k) { chemin(c, [[pan.x, pan.y1], [X, pan.y1 - k * (X - pan.x)], [X, pan.y2 + k * (X - pan.x)], [pan.x, pan.y2]], true); c.fill(); });
        }
        c.restore();
        if (etat === 'ombre') { c.fillStyle = 'rgba(4,6,20,.42)'; chemin(c, [[pan.x, pan.y1], [X, yA(X, p1)], [X, yA(X, p2)], [pan.x, pan.y2]], true); c.fill(); }
        // le porte-panneau
        c.fillStyle = '#0a0e28'; rrect(c, pan.x - 44, pan.y2 + 14, 88, 22, 9); c.fill();
        c.fillStyle = '#3d4580'; rrect(c, pan.x - 40, pan.y2 + 12, 80, 18, 8); c.fill();
        c.fillStyle = '#566098'; rrect(c, pan.x - 34, pan.y2 + 14, 68, 5, 3); c.fill();
        if (matiere) { panneauMatiere(c, matiere, pan.x, pan.y1, pan.y2); texte(c, vue, L.MATIERES[matiere].nom, pan.x, pan.y2 + 58, { t: 19, fond: 'rgba(9,12,36,.85)' }); }
        else { c.save(); c.setLineDash([8, 8]); c.strokeStyle = 'rgba(255,215,106,.6)'; c.lineWidth = 3; chemin(c, [[pan.x - 24, pan.y1 + 16], [pan.x + 24, pan.y1 - 16], [pan.x + 24, pan.y2 - 16], [pan.x - 24, pan.y2 + 16]], true); c.stroke(); c.restore(); }
        torche(c, lampe.x, lampe.y, 0);
        // Plume, de l'autre côté
        var lum = etat === 'net' ? 1 : etat === 'diffus' ? 0.5 : 0;
        if (lum) halo(c, cible.x, cible.y, 120, '255,226,150', 0.3 * lum);
        chouette(c, cible.x, cible.y, 1.75, { eveil: defi.but === 'ombre' ? (lum ? 1 : 0) : (lum === 1 ? 1 : 0), sombre: 1 - lum });
        if (defi.but === 'ombre' && !lum) texte(c, vue, 'z z z', cible.x + 60, cible.y - 86, { t: 26, c: 'rgba(255,244,220,.7)' });
        if (defi.mode === 'classer') texte(c, vue, (rang + 1) + ' / ' + defi.objets.length, 940, 40, { t: 18, fond: 'rgba(9,12,36,.6)' });
      },
      poignees: function () { return []; },
      choix: function () {
        if (defi.mode === 'choisir') return { genre: 'matieres', liste: defi.panneaux.map(function (v) { return { v: v, nom: L.MATIERES[v].nom, on: v === matiere }; }) };
        return { genre: 'familles', liste: ['transparent', 'translucide', 'opaque'].map(function (v) { return { v: v, nom: v }; }) };
      },
      repond: function (v) {
        if (defi.mode === 'choisir') { matiere = v; calc(); return etat === defi.but ? { ok: true } : { ok: false, texte: defi.aides[v] }; }
        var juste = L.MATIERES[matiere].genre, nom = L.MATIERES[matiere].nom, Nom = nom.charAt(0).toUpperCase() + nom.slice(1);
        // première erreur : ce que veut dire le mot choisi, pour comparer avec l'image ; la bonne règle ne vient qu'ensuite
        if (v !== juste) return { ok: false, texte: fautes++ ? 'Regarde la lumière derrière ' + nom + '. ' + defi.regles[juste] : defi.regles[v] + ' Regarde bien derrière ' + nom + ' : est-ce le cas ?' };
        var dit = Nom + ' est ' + juste + (juste === 'transparent' ? 'e' : '') + '.';      // la vitre, l'eau : transparente
        if (rang === defi.objets.length - 1) return { ok: true };
        rang++; fautes = 0; matiere = defi.objets[rang]; calc();
        return { ok: true, encore: true, texte: 'Oui ! ' + dit };
      },
      etat: function () { return { gagne: false, aide: 'indice' }; },
      montre: function () { return null; }, cache: function () {},
      indice: function () {
        if (defi.mode === 'choisir') return defi.but === 'net' ? 'Essaie les panneaux un par un, et regarde si Plume est éclairée.' : 'Essaie les panneaux un par un, et regarde si Plume est dans l’ombre.';
        return defi.regles.transparent + ' ' + defi.regles.translucide + ' ' + defi.regles.opaque;
      },
      lire: function () { return { matiere: matiere, etat: etat, juste: matiere ? L.MATIERES[matiere].genre : '' }; }
    };
  };

  /* ================================================================== la Terre, le jour et la nuit */
  function ciel(o, vue, graine, n) {
    var g = o.createLinearGradient(0, vue.y0, 0, vue.y1); g.addColorStop(0, '#05071a'); g.addColorStop(1, '#0d1235');
    o.fillStyle = g; o.fillRect(vue.x0 - 2, vue.y0 - 2, vue.x1 - vue.x0 + 4, vue.y1 - vue.y0 + 4);
    var h = hasard(graine), k;
    for (k = 0; k < n; k++) { o.fillStyle = 'rgba(255,255,255,' + (0.25 + h() * 0.6) + ')'; disque(o, vue.x0 + h() * (vue.x1 - vue.x0), vue.y0 + h() * (vue.y1 - vue.y0), 0.6 + h() * 1.5); o.fill(); }
  }
  function soleilAuBord(o, vue, y) {         // le Soleil, loin à gauche : ses rayons arrivent presque parallèles
    var x = Math.min(vue.x0 + 10, -20), g = o.createRadialGradient(x, y, 20, x, y, 520);
    g.addColorStop(0, 'rgba(255,236,170,1)'); g.addColorStop(0.18, 'rgba(255,206,110,.75)'); g.addColorStop(0.5, 'rgba(255,170,70,.16)'); g.addColorStop(1, 'rgba(255,170,70,0)');
    o.save(); o.globalCompositeOperation = 'lighter'; o.fillStyle = g; o.fillRect(vue.x0, vue.y0, 560 - vue.x0, vue.y1 - vue.y0);
    o.strokeStyle = 'rgba(255,220,140,.1)'; o.lineWidth = 3; o.lineCap = 'round';
    for (var k = -5; k <= 5; k++) { o.beginPath(); o.moveTo(x + 150, y + k * 46); o.lineTo(x + 430, y + k * 46); o.stroke(); o.fillStyle = 'rgba(255,220,140,.16)'; fleche(o, x + 436, y + k * 46, 0, 7); }
    o.restore();
    o.fillStyle = '#fff4c2'; disque(o, x, y, 96); o.fill();
  }
  S.terre = function (defi, env) {
    var CX = 610, CY = 305, R = 170, a = defi.depart || 180, decal = 0, etape = 0, memoire = {}, guide = false;
    var TERRES = [[40, 0.55, 46, 30], [150, 0.62, 34, 44], [215, 0.36, 26, 20], [290, 0.6, 52, 26], [95, 0.86, 20, 12], [330, 0.9, 22, 13]];
    function juge() { return D.regles.terre(defi.etapes[etape].but, a); }
    return {
      dessine: function (c, vue) {
        fond(c, vue, memoire, 'terre', function (o) { ciel(o, vue, 3, 130); soleilAuBord(o, vue, CY); });
        var e = L.eclairement(a, 180), nuit = borne((0.15 - e) / 0.4, 0, 1), k;
        halo(c, CX, CY, R + 46, '110,170,255', 0.28);
        c.save(); disque(c, CX, CY, R); c.clip();
        c.fillStyle = '#2b78d0'; c.fillRect(CX - R, CY - R, 2 * R, 2 * R);
        c.fillStyle = '#58b56b';
        TERRES.forEach(function (t) { var b = (t[0] + a) * RAD; ovale(c, CX + Math.cos(b) * R * t[1], CY + Math.sin(b) * R * t[1], t[2], t[3], b + 0.6); c.fill(); });
        c.fillStyle = '#f3f8ff'; ovale(c, CX, CY, 30, 26, a * RAD); c.fill();
        // la moitié qui tourne le dos au Soleil est dans la nuit
        var g = c.createLinearGradient(CX - 30, 0, CX + 30, 0); g.addColorStop(0, 'rgba(6,8,30,0)'); g.addColorStop(1, 'rgba(6,8,30,.8)');
        c.fillStyle = g; c.fillRect(CX - 30, CY - R, R + 30, 2 * R);
        g = c.createLinearGradient(CX - R, 0, CX, 0); g.addColorStop(0, 'rgba(255,240,190,.22)'); g.addColorStop(1, 'rgba(255,240,190,0)');
        c.fillStyle = g; c.fillRect(CX - R, CY - R, R, 2 * R);
        c.restore();
        c.strokeStyle = 'rgba(160,205,255,.5)'; c.lineWidth = 3; disque(c, CX, CY, R); c.stroke();
        if (!env.fini && !env.quiz) tournable(c, CX, CY, R + 62, env.actif || guide);
        // la maison de Plume, posée sur la Terre
        c.save(); c.translate(CX + Math.cos(a * RAD) * (R - 4), CY + Math.sin(a * RAD) * (R - 4)); c.rotate((a + 90) * RAD);
        var mur = mel('#f3dcb4', '#3a3b68', nuit * 0.85), toit = mel('#d9614f', '#4a2a4c', nuit * 0.8);
        c.fillStyle = '#0a0e28'; rrect(c, -31, -45, 62, 49, 5); c.fill(); chemin(c, [[-41, -41], [0, -82], [41, -41]], true); c.fill();
        c.fillStyle = mur; rrect(c, -28, -42, 56, 44, 4); c.fill();
        c.fillStyle = toit; chemin(c, [[-36, -40], [0, -76], [36, -40]], true); c.fill();
        c.fillStyle = mel('#8a5a3c', '#2a2140', nuit * 0.7); rrect(c, -8, -24, 16, 26, 3); c.fill();
        c.fillStyle = nuit > 0.5 ? '#ffd76a' : '#8fd0ff'; rrect(c, -23, -34, 12, 12, 2); c.fill(); rrect(c, 11, -34, 12, 12, 2); c.fill();
        if (nuit > 0.5) { c.restore(); c.save(); c.translate(CX + Math.cos(a * RAD) * (R - 4), CY + Math.sin(a * RAD) * (R - 4)); c.rotate((a + 90) * RAD); }
        chouette(c, 0, -104, 0.72, { eveil: nuit > 0.5 ? 1 : 0, sombre: nuit * 0.35 });
        c.restore();
        if (nuit > 0.5) { var q = [CX + Math.cos(a * RAD) * (R + 40), CY + Math.sin(a * RAD) * (R + 40)]; halo(c, q[0], q[1], 60, '255,215,106', 0.35); }
        for (k = 0; k < 2; k++) {              // deux pastilles : le jour à gauche, la nuit à droite
          var px = k ? CX + R + 96 : CX - R - 96, py = 62;
          c.fillStyle = 'rgba(9,12,36,.7)'; disque(c, px, py, 30); c.fill();
          if (!k) { c.fillStyle = '#ffd76a'; disque(c, px, py, 11); c.fill(); c.strokeStyle = '#ffd76a'; c.lineWidth = 3; c.lineCap = 'round'; for (var j = 0; j < 8; j++) { c.beginPath(); c.moveTo(px + Math.cos(j * 45 * RAD) * 16, py + Math.sin(j * 45 * RAD) * 16); c.lineTo(px + Math.cos(j * 45 * RAD) * 21, py + Math.sin(j * 45 * RAD) * 21); c.stroke(); } }
          else { c.fillStyle = '#dfe6ff'; disque(c, px, py, 14); c.fill(); c.fillStyle = 'rgb(9,12,36)'; disque(c, px + 7, py - 4, 12); c.fill(); }
        }
      },
      poignees: function () { return [{ id: 'terre', x: CX, y: CY, r: R + 80 }]; },
      prise: function (id, x, y) { guide = false; decal = Math.atan2(y - CY, x - CX) / RAD - a; },
      glisse: function (id, x, y) { if (Math.hypot(x - CX, y - CY) < 20) return; a = ((Math.atan2(y - CY, x - CX) / RAD - decal) % 360 + 360) % 360; },
      lache: function () {},
      pousse: function (sens) { a = ((a + sens * 6) % 360 + 360) % 360; },
      etape: function (n) { etape = n; },
      etat: function () { return { gagne: juge().gagne, aide: defi.etapes[etape].but }; },
      montre: function () { guide = true; return true; }, cache: function () { guide = false; },
      lire: function () { return { a: a, cx: CX, cy: CY, r: R }; }
    };
  };

  /* ================================================================== le Soleil, le bâton et le cadran */
  S.soleil = function (defi, env) {
    var CX = 512, CY = 400, G = 2, RS = 165, CO = Math.cos(18 * RAD), SI = Math.sin(18 * RAD), h = defi.depart, etape = 0, r, question = false, guide = false;
    // on regarde vers le sud, un peu de côté et d'en haut : l'est est à gauche, le nord vers nous
    function P(E, N, U) { return [CX + (-E * CO + N * SI) * G, CY + (E * SI + N * CO) * 0.5 * G - (U || 0) * G]; }
    function calc() { r = D.regles.soleil(defi, question ? 0 : etape, h); }
    calc();
    function astre(hh) { var s = L.soleil(hh, D.LAT, D.decl(defi, etape)); return P(s.E * RS, s.N * RS, s.U * RS); }
    var cielBas = {}, cielHaut = {};
    function ciel2(o, vue, a, b, d) { var g = o.createLinearGradient(0, vue.y0, 0, vue.y1); g.addColorStop(0, a); g.addColorStop(0.72, b); g.addColorStop(1, d); o.fillStyle = g; o.fillRect(vue.x0 - 2, vue.y0 - 2, vue.x1 - vue.x0 + 4, vue.y1 - vue.y0 + 4); }
    var TOUR = [72, 44];
    function tour(c, vue) {                    // une petite tour de pierre au toit pointu (pas à l'échelle : ses mesures sont dites dans la question)
      var b = P(TOUR[0], TOUR[1]), H = defi.tour * G, k;
      c.fillStyle = '#0a0e28'; rrect(c, b[0] - 20, b[1] - H * 0.8 - 2, 40, H * 0.8 + 5, 4); c.fill();
      var g = c.createLinearGradient(b[0] - 18, 0, b[0] + 18, 0); g.addColorStop(0, '#f1e4c6'); g.addColorStop(1, '#b59c74'); c.fillStyle = g; c.fillRect(b[0] - 17, b[1] - H * 0.8, 34, H * 0.8);
      c.strokeStyle = 'rgba(90,70,50,.45)'; c.lineWidth = 1.5; for (k = 1; k < 6; k++) { c.beginPath(); c.moveTo(b[0] - 17, b[1] - H * 0.13 * k); c.lineTo(b[0] + 17, b[1] - H * 0.13 * k); c.stroke(); }
      c.fillStyle = '#4a3a55'; rrect(c, b[0] - 5, b[1] - H * 0.62, 10, 18, 5); c.fill(); rrect(c, b[0] - 6, b[1] - 20, 12, 20, 6); c.fill();
      c.fillStyle = '#c8553d'; c.strokeStyle = '#0a0e28'; c.lineWidth = 2.5; c.lineJoin = 'round'; chemin(c, [[b[0] - 24, b[1] - H * 0.78], [b[0], b[1] - H - 12], [b[0] + 24, b[1] - H * 0.78]], true); c.fill(); c.stroke();
      texte(c, vue, 'tour', b[0], b[1] + 18, { t: 17, c: '#fff4dc', fond: 'rgba(9,12,36,.6)' });
    }
    function jardin(c) { c.beginPath(); for (var k = 0; k < 72; k++) { var q = P(Math.cos(k * 5 * RAD) * 152, Math.sin(k * 5 * RAD) * 152); if (k) c.lineTo(q[0], q[1]); else c.moveTo(q[0], q[1]); } c.closePath(); }
    return {
      dessine: function (c, vue) {
        var t = borne(r.s.hauteur / 34, 0, 1), k, q;
        // le ciel : deux dégradés peints une fois (Soleil bas, Soleil haut), fondus l'un dans l'autre selon la hauteur du Soleil
        fond(c, vue, cielBas, 'bas', function (o) { ciel2(o, vue, '#27306f', '#f0a073', '#f6c08a'); });
        if (t > 0) fond(c, vue, cielHaut, 'haut', function (o) { ciel2(o, vue, '#2f86dc', '#a9dcff', '#cfeeff'); }, t);
        // la course apparente du Soleil, de l'est (à gauche quand on regarde vers le sud) à l'ouest
        c.save(); c.setLineDash([3, 11]); c.lineCap = 'round'; c.strokeStyle = 'rgba(255,255,255,.75)'; c.lineWidth = 3.5; c.beginPath();
        var course = D.decl(defi, etape) < 0 ? D.heures(defi, etape) : [6, 18];
        for (k = 0; k <= 60; k++) { q = astre(course[0] + k * (course[1] - course[0]) / 60); if (k) c.lineTo(q[0], q[1]); else c.moveTo(q[0], q[1]); }
        c.stroke(); c.restore();
        var sp = astre(h);
        halo(c, sp[0], sp[1], 150, '255,244,190', 0.55);
        c.fillStyle = mel('#ffb35a', '#fff6c8', t); disque(c, sp[0], sp[1], 30); c.fill();
        c.strokeStyle = 'rgba(255,255,255,.9)'; c.lineWidth = 3; disque(c, sp[0], sp[1], 30); c.stroke();
        if (!env.fini && !env.quiz && !question) { c.fillStyle = 'rgba(255,255,255,.95)'; var a1 = astre(h - 0.5), a2 = astre(h + 0.5), d = Math.atan2(a2[1] - a1[1], a2[0] - a1[0]); fleche(c, sp[0] + Math.cos(d) * 48, sp[1] + Math.sin(d) * 48, d, guide ? 14 : 9); fleche(c, sp[0] - Math.cos(d) * 48, sp[1] - Math.sin(d) * 48, d + Math.PI, guide ? 14 : 9); }
        // le jardin rond
        c.fillStyle = 'rgba(30,60,50,.35)'; c.save(); c.translate(0, 14); jardin(c); c.fill(); c.restore();
        c.fillStyle = mel('#3f7d5c', '#6cc27e', t); jardin(c); c.fill();
        c.strokeStyle = mel('#2c5d47', '#4fa567', t); c.lineWidth = 5; jardin(c); c.stroke();
        [['nord', 0, 172], ['sud', 0, -168], ['est', 176, 0], ['ouest', -176, 0]].forEach(function (p) { q = P(p[1], p[2]); texte(c, vue, p[0], q[0], q[1], { t: 18, c: '#fff4dc', fond: 'rgba(9,12,36,.6)' }); });
        c.save(); jardin(c); c.clip();
        if (defi.mode === 'cadran') {
          c.fillStyle = mel('#b9b3a6', '#efe9da', t); c.beginPath(); for (k = 0; k < 72; k++) { q = P(Math.cos(k * 5 * RAD) * 134, Math.sin(k * 5 * RAD) * 134); if (k) c.lineTo(q[0], q[1]); else c.moveTo(q[0], q[1]); } c.closePath(); c.fill();
          c.strokeStyle = '#8c8577'; c.lineWidth = 3; c.stroke();
          for (k = 7; k <= 17; k++) {
            var th = L.ligneHoraire(k, D.LAT) * RAD, p1 = P(Math.sin(th) * 22, Math.cos(th) * 22), p2 = P(Math.sin(th) * 104, Math.cos(th) * 104), p3 = P(Math.sin(th) * 119, Math.cos(th) * 119);
            c.strokeStyle = '#5b5568'; c.lineWidth = k % 3 ? 2 : 3.5; c.beginPath(); c.moveTo(p1[0], p1[1]); c.lineTo(p2[0], p2[1]); c.stroke();
            texte(c, vue, String(k), p3[0], p3[1], { t: 19, c: '#3a3350', gras: 800 });
          }
          var bp = P(0, D.SOLEIL.style * Math.cos(D.LAT * RAD)), o0 = P(0, 0), tp = P(r.ombre.E, r.ombre.N);
          c.fillStyle = 'rgba(20,20,50,.55)'; chemin(c, [o0, bp, tp], true); c.fill();
        } else {
          var bout = P(r.ombre.E, r.ombre.N), pied = P(0, 0), n = Math.hypot(bout[0] - pied[0], bout[1] - pied[1]) || 1, nx = -(bout[1] - pied[1]) / n * 5, ny = (bout[0] - pied[0]) / n * 5;
          c.fillStyle = 'rgba(16,30,40,.5)'; chemin(c, [[pied[0] + nx, pied[1] + ny], [bout[0] + nx * 0.8, bout[1] + ny * 0.8], [bout[0] - nx * 0.8, bout[1] - ny * 0.8], [pied[0] - nx, pied[1] - ny]], true); c.fill();
          disque(c, bout[0], bout[1], 4); c.fill();
          if (defi.tour) {                     // l'ombre de la tour : même direction, même rapport
            var tk = defi.tour / (defi.baton || D.SOLEIL.baton), t0 = [P(TOUR[0] - 9, TOUR[1]), P(TOUR[0] + 9, TOUR[1])], t1 = [P(TOUR[0] + 5 + r.ombre.E * tk, TOUR[1] + r.ombre.N * tk), P(TOUR[0] - 5 + r.ombre.E * tk, TOUR[1] + r.ombre.N * tk)];
            c.fillStyle = 'rgba(16,30,40,.5)'; chemin(c, [t0[0], t0[1], t1[0], t1[1]], true); c.fill();
          }
        }
        c.restore();
        if (defi.mode === 'cadran') {          // le style : une plaque triangulaire, penchée vers le pôle céleste
          var O = P(0, 0), B = P(0, D.SOLEIL.style * Math.cos(D.LAT * RAD)), T = P(0, D.SOLEIL.style * Math.cos(D.LAT * RAD), D.SOLEIL.style * Math.sin(D.LAT * RAD));
          c.fillStyle = '#0a0e28'; c.strokeStyle = '#0a0e28'; c.lineWidth = 5; c.lineJoin = 'round'; chemin(c, [O, B, T], true); c.stroke();
          c.fillStyle = '#c9a548'; chemin(c, [O, B, T], true); c.fill();
          c.strokeStyle = '#f3d88a'; c.lineWidth = 2.5; c.beginPath(); c.moveTo(O[0], O[1]); c.lineTo(T[0], T[1]); c.stroke();
        } else {
          var b0 = P(0, 0), b1 = P(0, 0, defi.baton || D.SOLEIL.baton);
          c.lineCap = 'round'; c.strokeStyle = '#0a0e28'; c.lineWidth = 15; c.beginPath(); c.moveTo(b0[0], b0[1]); c.lineTo(b1[0], b1[1]); c.stroke();
          c.strokeStyle = '#b9794a'; c.lineWidth = 10; c.beginPath(); c.moveTo(b0[0], b0[1]); c.lineTo(b1[0], b1[1]); c.stroke();
          c.strokeStyle = '#e2b48a'; c.lineWidth = 3; c.beginPath(); c.moveTo(b0[0] - 2, b0[1] - 4); c.lineTo(b1[0] - 2, b1[1] + 3); c.stroke();
          if (defi.tour) tour(c, vue);
          texte(c, vue, defi.tour ? 'ombre du bâton : ' + r.rapport.toFixed(1).replace('.', ',') + ' m' : 'ombre = ' + r.rapport.toFixed(1).replace('.', ',') + ' × le bâton', vue.x1 - 20, 34, { t: 19, al: 'right', c: '#231b3a', fond: r.gagne && defi.etapes[etape].but === 'fois' ? '#7ef0c4' : '#fff4dc' });
        }
        var ici = defi.etapes[etape].date; if (ici) texte(c, vue, ici, vue.x0 + 20, 34, { t: 19, al: 'left', c: '#231b3a', fond: '#ffe7a6' });
        else if (env.fini || question) { var hh = Math.floor(h + 1e-6), mm = Math.round((h - hh) * 60); texte(c, vue, env.fini ? 'heure solaire : ' + hh + ' h' + (mm ? ' ' + (mm < 10 ? '0' : '') + mm : '') : 'Quelle heure est-il ?', vue.x0 + 20, 34, { t: 19, al: 'left', c: '#231b3a', fond: '#fff4dc' }); }
      },
      poignees: function () { if (question) return []; var q = astre(h); return [{ id: 'soleil', x: q[0], y: q[1], r: 56 }]; },
      prise: function () { guide = false; },
      glisse: function (id, x, y) {
        var best = h, dm = Infinity, hh, q, d;
        var bornes = D.heures(defi, etape);
        for (hh = bornes[0]; hh <= bornes[1] + 1e-9; hh += 0.02) { q = astre(hh); d = (q[0] - x) * (q[0] - x) + (q[1] - y) * (q[1] - y); if (d < dm) { dm = d; best = hh; } }
        h = best; calc();
      },
      lache: function () {},
      pousse: function (sens) { h = borne(h + sens * 0.05, D.heures(defi, etape)[0], D.heures(defi, etape)[1]); guide = false; calc(); },
      etape: function (n) { etape = n; var e = defi.etapes[n]; question = e.question !== undefined; if (question) h = e.question; else if (e.depart) h = e.depart; calc(); },
      choix: function () { return question ? { genre: 'nombres', liste: defi.etapes[etape].choix.map(function (v) { return { v: v, nom: v + ' h' }; }) } : null; },
      repond: function (v) { return v === defi.etapes[etape].question ? { ok: true } : { ok: false, texte: defi.aides.lecture }; },
      etat: function () { return { gagne: !question && r.gagne, aide: defi.mode === 'cadran' ? (question ? 'lecture' : 'cadran') : defi.etapes[etape].but }; },
      montre: function () { guide = true; return true; }, cache: function () { guide = false; },
      reglable: true,
      lire: function () { return { h: h, vers: astre, r: r }; }
    };
  };

  /* ================================================================== le prisme */
  function couleurNm(w) {                    // couleur approchée d'une longueur d'onde (nanomètres)
    var r = 0, g = 0, b = 0;
    if (w < 440) { r = (440 - w) / 60; b = 1; } else if (w < 490) { g = (w - 440) / 50; b = 1; } else if (w < 510) { g = 1; b = (510 - w) / 20; }
    else if (w < 580) { r = (w - 510) / 70; g = 1; } else if (w < 645) { r = 1; g = (645 - w) / 65; } else r = 1;
    var f = w < 420 ? 0.45 + 0.55 * (w - 380) / 40 : 1;
    return [r, g, b].map(function (v) { return Math.round(255 * Math.pow(borne(v * f, 0, 1), 0.8)); }).join(',');
  }
  S.prisme = function (defi, env) {
    var a = defi.prisme.a, decal = 0, etape = 0, memoire = {}, sp, fins = [], guide = false, k;
    var renvoi = defi.mode === 'renvoi';
    function dansCible(pts) {                  // le trait s'arrête à la lanterne quand il l'atteint
      if (!renvoi || pts.length < 2) return pts;
      var p = pts[pts.length - 2], q = pts[pts.length - 1], l = Math.hypot(q[0] - p[0], q[1] - p[1]) || 1, dx = (q[0] - p[0]) / l, dy = (q[1] - p[1]) / l, cx = defi.cible.x - p[0], cy = defi.cible.y - p[1], t = cx * dx + cy * dy;
      return t > 0 && Math.abs(cx * dy - cy * dx) <= defi.cible.r ? pts.slice(0, -1).concat([[p[0] + dx * t, p[1] + dy * t]]) : pts;
    }
    var NM = []; for (k = 0; k <= 26; k++) NM.push(680 - k * (270 / 26));
    function sc() { return { lampe: defi.lampe, prisme: { x: defi.prisme.x, y: defi.prisme.y, c: defi.prisme.c, a: a }, ecran: defi.ecran }; }
    function calc() { sp = D.regles.prisme(defi, a); fins = NM.map(function (nm) { return L.tracerPrisme(sc(), nm); }); }
    calc();
    return {
      reglable: true,
      dessine: function (c, vue) {
        var E = defi.ecran;
        fond(c, vue, memoire, 'prisme', function (o) {
          table(o, vue); if (renvoi) return;
          o.fillStyle = 'rgba(0,0,0,.35)'; chemin(o, [[E.x + 5, E.y1 + 8], [E.x + 51, E.y1 - 10], [E.x + 51, E.y2 - 10], [E.x + 5, E.y2 + 8]], true); o.fill();
          o.fillStyle = '#eef1fb'; chemin(o, [[E.x, E.y1], [E.x + 46, E.y1 - 18], [E.x + 46, E.y2 - 18], [E.x, E.y2]], true); o.fill();
          o.fillStyle = '#c9cfe6'; o.fillRect(E.x - 5, E.y1, 6, E.y2 - E.y1);
          o.fillStyle = '#3d4580'; rrect(o, E.x - 10, E.y2 - 2, 70, 14, 6); o.fill();
        });
        if (!renvoi) texte(c, vue, 'écran', E.x + 24, E.y1 - 34, { t: 18, fond: 'rgba(9,12,36,.7)' });
        // le chemin que suivrait la lumière sans le prisme
        var d = [Math.cos(defi.lampe.a * RAD), Math.sin(defi.lampe.a * RAD)];
        c.save(); c.setLineDash([4, 10]); c.strokeStyle = 'rgba(255,255,255,.3)'; c.lineWidth = 2; c.lineCap = 'round'; c.beginPath(); c.moveTo(defi.lampe.x, defi.lampe.y); c.lineTo(defi.lampe.x + d[0] * 1100, defi.lampe.y + d[1] * 1100); c.stroke(); c.restore();
        var p0 = fins[13].points;
        rayon(c, [[p0[0].x, p0[0].y], [p0[1].x, p0[1].y]], '255,244,214', 1, '255,255,255');
        c.save(); c.globalCompositeOperation = 'lighter'; c.lineCap = 'round'; c.lineJoin = 'round';
        fins.forEach(function (f, i) {
          if (f.points.length < 3) return;
          var col = couleurNm(NM[i]), pts = dansCible(f.points.slice(1).map(function (p) { return [p.x, p.y]; }));
          if (i % 2 === 0 && !vue.vite) { c.strokeStyle = 'rgba(' + col + ',.07)'; c.lineWidth = 11; chemin(c, pts); c.stroke(); }   // la lueur, une couleur sur deux, et pas pendant qu'on tourne
          c.strokeStyle = 'rgba(' + col + ',.3)'; c.lineWidth = 2.4; chemin(c, pts); c.stroke();
          if (f.ecran >= 0) { c.strokeStyle = 'rgba(' + col + ',.9)'; c.lineWidth = 4; c.lineCap = 'butt'; c.beginPath(); c.moveTo(E.x + 2, f.y); c.lineTo(E.x + 44, f.y - 17); c.stroke(); c.lineCap = 'round'; }
        });
        c.restore();
        // le prisme de verre
        var v = L.sommets(sc().prisme), g = c.createLinearGradient(v[0][0], v[0][1], (v[1][0] + v[2][0]) / 2, (v[1][1] + v[2][1]) / 2);
        g.addColorStop(0, 'rgba(210,236,255,.34)'); g.addColorStop(1, 'rgba(140,190,255,.12)');
        c.fillStyle = g; chemin(c, v, true); c.fill();
        c.strokeStyle = 'rgba(225,242,255,.9)'; c.lineWidth = 3; c.lineJoin = 'round'; chemin(c, v, true); c.stroke();
        c.strokeStyle = 'rgba(255,255,255,.5)'; c.lineWidth = 4; c.lineCap = 'round'; c.beginPath();
        c.moveTo(v[0][0] + (v[1][0] - v[0][0]) * 0.18 + (defi.prisme.x - v[0][0]) * 0.12, v[0][1] + (v[1][1] - v[0][1]) * 0.18 + (defi.prisme.y - v[0][1]) * 0.12);
        c.lineTo(v[0][0] + (v[1][0] - v[0][0]) * 0.55 + (defi.prisme.x - v[0][0]) * 0.12, v[0][1] + (v[1][1] - v[0][1]) * 0.55 + (defi.prisme.y - v[0][1]) * 0.12); c.stroke();
        if (!env.fini && !env.quiz && etape === 0) tournable(c, defi.prisme.x, defi.prisme.y, defi.prisme.c * 0.72, env.actif || guide);
        // les trois noms ne doivent pas se chevaucher, même quand l'arc-en-ciel est étroit
        var pasNom = Math.max(17, 11.5 / vue.ech) * 1.55, yNom = sp.ok && !renvoi ? [sp.rayons[0].y - 12, sp.rayons[3].y - 12, sp.rayons[6].y - 12] : [];
        if (sp.ok && !renvoi) { var haut = yNom[0] < yNom[2] ? 0 : 2; yNom[haut] = Math.min(yNom[haut], yNom[1] - pasNom); yNom[2 - haut] = Math.max(yNom[2 - haut], yNom[1] + pasNom); }
        if (renvoi) plumeEtLanterne(c, defi.cible, sp.ok ? 1 : 0, 1, vue);
        if (sp.ok && !renvoi) [0, 3, 6].forEach(function (i, k) { texte(c, vue, L.COULEURS[i].nom, E.x + 60, yNom[k], { t: 17, al: 'left', c: ['#ff7b72', '#7be495', '#c3a6ff'][k], fond: 'rgba(9,12,36,.85)' }); });   // teintes éclaircies : lisibles sur le fond sombre
        torche(c, defi.lampe.x, defi.lampe.y, defi.lampe.a);
        texte(c, vue, 'lumière blanche', defi.lampe.x + 20, defi.lampe.y + 62, { t: 17, al: 'left', fond: 'rgba(9,12,36,.7)' });
      },
      poignees: function () { return etape ? [] : [{ id: 'prisme', x: defi.prisme.x, y: defi.prisme.y, r: defi.prisme.c * 0.72 + 20 }]; },
      prise: function (id, x, y) { guide = false; decal = Math.atan2(y - defi.prisme.y, x - defi.prisme.x) / RAD - a; },
      glisse: function (id, x, y) { if (Math.hypot(x - defi.prisme.x, y - defi.prisme.y) < 16) return; a = ((Math.atan2(y - defi.prisme.y, x - defi.prisme.x) / RAD - decal) % 360 + 360) % 360; calc(); },
      lache: function () {},
      pousse: function (sens) { a = ((a + sens * 0.5) % 360 + 360) % 360; guide = false; calc(); },
      etape: function (n) { etape = n; },
      choix: function () { return etape && !renvoi ? { genre: 'couleurs', liste: defi.etapes[1].choix.map(function (v) { return { v: v, nom: v }; }) } : null; },
      repond: function (v) { return v === defi.etapes[1].question ? { ok: true } : { ok: false, texte: defi.aides[v] }; },
      etat: function () { return { gagne: etape === 0 && sp.gagne, aide: fins[13].totales ? 'totale' : renvoi ? 'lanterne' : 'ecran' }; },
      montre: function () { guide = true; return true; }, cache: function () { guide = false; },
      lire: function () { return { a: a, x: defi.prisme.x, y: defi.prisme.y, solution: defi.solution }; }
    };
  };

  /* ================================================================== la Lune */
  // la Lune vue depuis la Terre (hémisphère nord) : e = angle Soleil-Terre-Lune
  function disqueLune(c, x, y, r, e) {
    var k = Math.cos(e * RAD), droite = e < 180;
    c.fillStyle = '#20264f'; disque(c, x, y, r); c.fill();
    c.fillStyle = '#f6efd4'; c.beginPath();
    c.arc(x, y, r, -Math.PI / 2, Math.PI / 2, !droite);
    c.ellipse(x, y, Math.max(0.01, r * Math.abs(k)), r, 0, Math.PI / 2, -Math.PI / 2, droite ? k > 0 : k < 0);
    c.closePath(); c.fill();
    c.save(); disque(c, x, y, r); c.clip(); c.fillStyle = 'rgba(60,60,110,.13)';
    [[-0.3, -0.35, 0.22], [0.25, -0.1, 0.16], [-0.1, 0.4, 0.2], [0.45, 0.42, 0.12], [-0.55, 0.1, 0.1]].forEach(function (m) { disque(c, x + m[0] * r, y + m[1] * r, m[2] * r); c.fill(); });
    c.restore();
    c.strokeStyle = 'rgba(255,255,255,.35)'; c.lineWidth = 2; disque(c, x, y, r); c.stroke();
  }
  S.lune = function (defi, env) {
    var TX = 430, TY = 318, ORB = 190, e = defi.depart, etape = 0, memoire = {}, guide = false;
    function place(ee) { var t = (180 - ee) * RAD; return [TX + Math.cos(t) * ORB, TY + Math.sin(t) * ORB]; }
    function moitie(c, x, y, r, clair, sombre) {   // une boule éclairée par la gauche, vue de dessus
      c.fillStyle = sombre; disque(c, x, y, r); c.fill();
      c.fillStyle = clair; c.beginPath(); c.arc(x, y, r, Math.PI / 2, -Math.PI / 2); c.closePath(); c.fill();
    }
    return {
      reglable: true,
      dessine: function (c, vue) {
        fond(c, vue, memoire, 'lune', function (o) {
          ciel(o, vue, 9, 150); soleilAuBord(o, vue, TY);
          o.save(); o.setLineDash([3, 9]); o.strokeStyle = 'rgba(255,255,255,.4)'; o.lineWidth = 2.5; o.lineCap = 'round'; disque(o, TX, TY, ORB); o.stroke(); o.restore();
          // le sens de l'orbite
          o.strokeStyle = o.fillStyle = 'rgba(255,255,255,.55)'; o.lineWidth = 3; o.lineCap = 'round';
          o.beginPath(); o.arc(TX, TY, ORB + 26, 110 * RAD, 70 * RAD, true); o.stroke(); fleche(o, TX + Math.cos(70 * RAD) * (ORB + 26), TY + Math.sin(70 * RAD) * (ORB + 26), -20 * RAD, 9);
        });
        var ph = L.lune(e), q = place(e), but = defi.etapes[etape].but, bq = place(but);
        texte(c, vue, 'Soleil', Math.max(vue.x0 + 14, 14), TY - 128, { t: 18, al: 'left', c: '#231b3a', fond: '#ffe7a6' });
        // l'endroit à trouver n'est pas montré ; seule la ligne de visée Terre-Lune est tracée
        c.save(); c.setLineDash([6, 8]); c.strokeStyle = 'rgba(126,240,196,.7)'; c.lineWidth = 2.5; c.beginPath(); c.moveTo(TX, TY); c.lineTo(q[0], q[1]); c.stroke(); c.restore();
        if (guide) { c.save(); c.setLineDash([7, 7]); c.strokeStyle = '#ffd76a'; c.lineWidth = 3.5; disque(c, bq[0], bq[1], 34); c.stroke(); c.restore(); }
        if (defi.eclipse) {                    // les ombres de la Terre et de la Lune, du côté opposé au Soleil
          c.fillStyle = 'rgba(0,0,0,.62)'; chemin(c, [[TX, TY - 43], [vue.x1 > 700 ? 700 : vue.x1, TY - 30], [700, TY + 30], [TX, TY + 43]], true); c.fill();
          c.fillStyle = 'rgba(0,0,0,.5)'; chemin(c, [[q[0], q[1] - 24], [q[0] + 165, q[1] - 4], [q[0] + 165, q[1] + 4], [q[0], q[1] + 24]], true); c.fill();
          c.save(); c.setLineDash([5, 7]); c.strokeStyle = 'rgba(255,170,120,.6)'; c.lineWidth = 2; c.beginPath(); c.moveTo(TX, TY - 43); c.lineTo(700, TY - 30); c.moveTo(TX, TY + 43); c.lineTo(700, TY + 30); c.stroke(); c.restore();
        }
        var rougie = defi.eclipse && L.ecartAngle(e, 180) <= 12, cachee = defi.eclipse && L.ecartAngle(e, 0) <= 12;
        halo(c, TX, TY, 80, '110,170,255', 0.3);
        moitie(c, TX, TY, 44, '#3d8fe0', '#12305e');
        c.save(); disque(c, TX, TY, 44); c.clip(); c.fillStyle = 'rgba(96,190,120,.9)'; ovale(c, TX - 16, TY - 12, 15, 10, 0.5); c.fill(); ovale(c, TX - 8, TY + 20, 12, 8, -0.4); c.fill(); c.fillStyle = 'rgba(40,80,70,.9)'; ovale(c, TX + 20, TY + 2, 12, 16, 0.2); c.fill(); c.restore();
        texte(c, vue, 'Terre', TX, TY + 66, { t: 17, fond: 'rgba(9,12,36,.7)' });
        if (!env.fini && !env.quiz) { c.fillStyle = env.actif || guide ? '#ffd76a' : 'rgba(255,244,220,.55)'; var t = (180 - e) * RAD; fleche(c, q[0] + Math.cos(t + Math.PI / 2) * 40, q[1] + Math.sin(t + Math.PI / 2) * 40, t + Math.PI / 2, 8); fleche(c, q[0] - Math.cos(t + Math.PI / 2) * 40, q[1] - Math.sin(t + Math.PI / 2) * 40, t - Math.PI / 2, 8); }
        moitie(c, q[0], q[1], 25, rougie ? '#b5452f' : '#f6efd4', rougie ? '#6b2418' : '#2a2f5c');
        c.strokeStyle = 'rgba(255,255,255,.4)'; c.lineWidth = 2; disque(c, q[0], q[1], 25); c.stroke();
        // la moitié de la Lune tournée vers la Terre
        var vers = Math.atan2(TY - q[1], TX - q[0]);
        c.strokeStyle = '#7ef0c4'; c.lineWidth = 4; c.lineCap = 'round'; c.beginPath(); c.arc(q[0], q[1], 31, vers - Math.PI / 2 + 0.12, vers + Math.PI / 2 - 0.12); c.stroke();
        texte(c, vue, 'Lune', q[0], q[1] + (q[1] > TY + 60 ? 48 : -46), { t: 17, fond: 'rgba(9,12,36,.7)' });
        // la vue depuis la Terre
        var X = 838;
        c.fillStyle = 'rgba(9,12,36,.82)'; rrect(c, X - 138, 96, 276, 420, 26); c.fill();
        c.strokeStyle = 'rgba(126,240,196,.6)'; c.lineWidth = 3; rrect(c, X - 138, 96, 276, 420, 26); c.stroke();
        texte(c, vue, 'Vue depuis la Terre', X, 130, { t: 20, c: '#7ef0c4' });
        var nom = rougie ? 'éclipse de Lune' : cachee ? 'éclipse de Soleil' : ph.nom;
        if (cachee) {                          // la couronne du Soleil autour du disque noir de la Lune
          halo(c, X, 268, 150, '255,240,200', 0.9); c.fillStyle = '#fff6d8'; disque(c, X, 268, 84); c.fill(); c.fillStyle = '#070a1c'; disque(c, X, 268, 80); c.fill();
        } else disqueLune(c, X, 268, 96, ph.e);
        if (rougie) { c.fillStyle = 'rgba(150,40,20,.72)'; disque(c, X, 268, 96); c.fill(); }
        texte(c, vue, nom, X, 396, { t: nom.length > 18 ? 17 : 21, c: '#fff4dc', gras: 800 });
        if (vue.ech > 0.5 && !rougie && !cachee) texte(c, vue, Math.round(ph.fraction * 100) + ' % du disque éclairé', X, 428, { t: 16, c: 'rgba(255,244,220,.75)', gras: 500 });
        texte(c, vue, 'À trouver : ' + (defi.etapes[etape].nom || L.lune(but).nom), X, 478, { t: 17, c: '#231b3a', fond: D.regles.lune(but, e).gagne ? '#7ef0c4' : '#ffd76a' });
        texte(c, vue, 'Tailles et distances ne sont pas à l’échelle.', TX + 30, 578, { t: 14, c: 'rgba(255,244,220,.5)', gras: 500 });
      },
      poignees: function () { var q = place(e); return [{ id: 'lune', x: q[0], y: q[1], r: 56 }]; },
      prise: function () { guide = false; },
      glisse: function (id, x, y) { if (Math.hypot(x - TX, y - TY) < 30) return; e = ((180 - Math.atan2(y - TY, x - TX) / RAD) % 360 + 360) % 360; },
      lache: function () {},
      pousse: function (sens) { e = ((e + sens * 3) % 360 + 360) % 360; guide = false; },
      etape: function (n) { etape = n; },
      etat: function () { return { gagne: D.regles.lune(defi.etapes[etape].but, e).gagne, aide: String(defi.etapes[etape].but) }; },
      montre: function () { guide = true; return true; }, cache: function () { guide = false; },
      lire: function () { return { e: e, vers: place }; }
    };
  };

  /* ================================================================== mélanger des lumières, enlever des couleurs */
  S.couleurs = function (defi, env) {
    var etape = 0, memoire = {}, mis = null, T = D.COULEURS.teintes, TR = { rouge: 1, vert: 2, bleu: 4 };
    function et() { return defi.etapes[etape]; }
    function nomme(v) { return v.split('+').join(' + '); }
    function liste() { return mis ? mis.split('+') : []; }
    function but(c, vue) {
      if (!et().but || et().quiz) return;
      texte(c, vue, 'À obtenir : ' + et().but, 500, 40, { t: 21, c: '#231b3a', fond: '#ffe7a6' });
      c.fillStyle = T[et().but]; c.strokeStyle = '#0a0e28'; c.lineWidth = 3; disque(c, 660, 40, 17); c.fill(); c.stroke();
    }
    function lampes(c, vue) {
      var L3 = [['rouge', 405, 215, 160, 480], ['vert', 595, 215, 840, 480], ['bleu', 500, 372, 500, 548]], on = liste();
      c.save(); c.globalCompositeOperation = 'lighter';
      L3.forEach(function (l) {
        if (on.indexOf(l[0]) < 0) return;
        c.fillStyle = l[0] === 'rouge' ? '#ff0000' : l[0] === 'vert' ? '#00ff00' : '#0000ff'; disque(c, l[1], l[2], 132); c.fill();
      });
      c.restore();
      L3.forEach(function (l) {
        var allume = on.indexOf(l[0]) >= 0, a = Math.atan2(l[2] - l[4], l[1] - l[3]);
        if (!allume) { c.save(); c.setLineDash([8, 9]); c.strokeStyle = T[l[0]]; c.globalAlpha = 0.5; c.lineWidth = 3; disque(c, l[1], l[2], 132); c.stroke(); c.restore(); }
        else { c.save(); c.globalCompositeOperation = 'lighter'; c.globalAlpha = 0.16; c.fillStyle = T[l[0]]; chemin(c, [[l[3], l[4]], [l[1] - Math.sin(a) * 132, l[2] + Math.cos(a) * 132], [l[1] + Math.sin(a) * 132, l[2] - Math.cos(a) * 132]], true); c.fill(); c.restore(); }
        torche(c, l[3], l[4], a / RAD);
        c.fillStyle = allume ? T[l[0]] : '#39406f'; ovale(c, l[3], l[4], 5, 18, a); c.fill();
        texte(c, vue, l[0], l[3] + (l[0] === 'bleu' ? 80 : l[3] < 500 ? -30 : 30), l[4] + (l[0] === 'bleu' ? 8 : -62), { t: 19, c: T[l[0]], fond: 'rgba(9,12,36,.85)' });
      });
      if (on.length > 1) {
        var m = D.regles.couleurs('lampes', on).nom, o = on.length === 3 ? [500, 268] : on.indexOf('bleu') < 0 ? [500, 190] : on[0] === 'rouge' ? [430, 312] : [570, 312];
        texte(c, vue, m, o[0], o[1], { t: 23, c: '#231b3a', gras: 800, fond: 'rgba(255,255,255,.88)' });
      }
    }
    function filtres(c, vue) {
      var on = liste(), r = D.regles.couleurs('filtres', on), X = [170, 400, 620, 850], k;
      c.save(); c.globalCompositeOperation = 'lighter'; c.lineCap = 'butt';
      ['rouge', 'vert', 'bleu'].forEach(function (n, i) {
        var y = 250 + i * 50;
        for (k = 0; k < 3; k++) if (r.etapes[Math.min(k, on.length)] & TR[n]) {
          [[34, 0.12], [16, 0.4], [7, 1]].forEach(function (w) { c.globalAlpha = w[1]; c.strokeStyle = T[n]; c.lineWidth = w[0]; c.beginPath(); c.moveTo(X[k], y); c.lineTo(X[k + 1], y); c.stroke(); });
        }
      });
      c.restore();
      for (k = 0; k < 2; k++) {
        var x = X[k + 1], f = on[k];
        c.fillStyle = 'rgba(0,0,0,.35)'; rrect(c, x - 18, 178, 44, 262, 10); c.fill();
        c.fillStyle = f ? T[f] : 'rgba(255,255,255,.06)'; c.globalAlpha = f ? 0.62 : 1; rrect(c, x - 18, 170, 36, 262, 10); c.fill(); c.globalAlpha = 1;
        c.strokeStyle = f ? '#fff4dc' : 'rgba(255,244,220,.4)'; c.lineWidth = 3; if (!f) c.setLineDash([8, 8]); rrect(c, x - 18, 170, 36, 262, 10); c.stroke(); c.setLineDash([]);
        texte(c, vue, f ? 'filtre ' + f : 'filtre ' + (k + 1), x, 458, { t: 19, c: f ? T[f] : '#fff4dc', fond: 'rgba(9,12,36,.85)' });
      }
      ['rouge', 'vert', 'bleu'].forEach(function (n, i) { if (!on.length) return; for (k = 1; k < 3; k++) if ((r.etapes[k - 1] & TR[n]) && !(r.etapes[k] & TR[n])) { var y = 250 + i * 50; c.strokeStyle = '#0a0e28'; c.lineWidth = 9; c.lineCap = 'round'; croix(c, X[k], y); c.strokeStyle = '#fff'; c.lineWidth = 4; croix(c, X[k], y); } });
      torche(c, 170, 300, 0); c.fillStyle = '#fffbe3'; rrect(c, 160, 226, 14, 148, 7); c.fill();
      texte(c, vue, 'lumière blanche', 130, 408, { t: 18, fond: 'rgba(9,12,36,.85)' });
      c.fillStyle = 'rgba(0,0,0,.35)'; rrect(c, 856, 178, 60, 256, 8); c.fill();
      c.fillStyle = on.length ? T[r.nom] : '#8d93b5'; c.strokeStyle = '#fff4dc'; c.lineWidth = 5; rrect(c, 850, 170, 60, 256, 8); c.fill(); c.stroke();
      if (on.length && r.rang) halo(c, 880, 300, 170, [r.rang & 1 ? 255 : 40, r.rang & 2 ? 255 : 40, r.rang & 4 ? 255 : 40].join(','), 0.35);
      texte(c, vue, on.length ? r.nom : '?', 880, 458, { t: 21, gras: 800, c: '#231b3a', fond: '#fff4dc' });
    }
    function croix(c, x, y) { c.beginPath(); c.moveTo(x - 10, y - 10); c.lineTo(x + 10, y + 10); c.moveTo(x + 10, y - 10); c.lineTo(x - 10, y + 10); c.stroke(); }
    return {
      dessine: function (c, vue) {
        fond(c, vue, memoire, 'couleurs', function (o) { table(o, vue); });
        (defi.mode === 'lampes' ? lampes : filtres)(c, vue); but(c, vue);
      },
      poignees: function () { return []; }, prise: function () {}, glisse: function () {}, lache: function () {},
      etape: function (n) { etape = n; mis = null; },
      choix: function () { return et().quiz ? null : { genre: 'melanges', liste: et().paires.map(function (v) { return { v: v, nom: nomme(v) }; }) }; },
      repond: function (v) {
        mis = v; var r = D.regles.couleurs(defi.mode, v.split('+'));
        if (r.nom === et().but) return { ok: true };
        return { ok: false, texte: defi.mode === 'lampes' ? 'Regarde : ' + nomme(v) + ', cela fait du ' + r.nom + '. On cherche du ' + et().but + '.' : 'Regarde les trois traits : avec ' + nomme(v) + ', il reste le ' + r.nom + '. On cherche le ' + et().but + '.' };
      },
      reussi: function () { if (et().montre) mis = et().montre; },
      etat: function () { return { gagne: false, aide: 'defaut' }; },
      lire: function () { return { mis: mis, juste: et().paires ? et().paires.filter(function (v) { return D.regles.couleurs(defi.mode, v.split('+')).nom === et().but; })[0] : '' }; }
    };
  };

  S.outils = { objetCouleur: objetCouleur, chouette: chouette, lanterne: lanterne, panneauMatiere: panneauMatiere, couleurNm: couleurNm, disqueLune: disqueLune,
    table: table, rrect: rrect, disque: disque, ovale: ovale, halo: halo, texte: texte, chemin: chemin, rayon: rayon, torche: torche, plumeEtLanterne: plumeEtLanterne, fond: fond, fleche: fleche, etoile: etoile };      // gestes.js s'en sert aussi
})();
