/* Le robot explorateur : tout le dessin. Un canvas plein écran : le ciel de la planète, l'île en vue isométrique
 * (dalles, rochers, trous, cristaux, fusée) et Boulon le robot. Les animations sont de petites interpolations
 * qui rendent une promesse ; jeu.js les enchaîne pas à pas. */
(function () {
  'use strict';
  var DIRS = [[0, -1], [1, 0], [0, 1], [-1, 0]];
  var ENCRE = '#2b2540';
  function hasard(x, y) { var n = Math.sin(x * 127.1 + y * 311.7) * 43758.5453; return n - Math.floor(n); }
  function rr(c, x, y, w, h, r) {
    c.beginPath(); c.moveTo(x + r, y); c.lineTo(x + w - r, y); c.quadraticCurveTo(x + w, y, x + w, y + r);
    c.lineTo(x + w, y + h - r); c.quadraticCurveTo(x + w, y + h, x + w - r, y + h); c.lineTo(x + r, y + h);
    c.quadraticCurveTo(x, y + h, x, y + h - r); c.lineTo(x, y + r); c.quadraticCurveTo(x, y, x + r, y); c.closePath();
  }
  function rond(c, x, y, r) { c.beginPath(); c.arc(x, y, r, 0, 6.2832); }
  function ovale(c, x, y, rx, ry) { c.beginPath(); c.ellipse(x, y, Math.max(0.1, rx), Math.max(0.1, ry), 0, 0, 6.2832); }

  // Boulon, pieds en (0,0), haut d'environ 1,05 u. d : 0 nord (de dos, vers la droite), 1 est (de face, vers la droite),
  // 2 sud (de face, vers la gauche), 3 ouest (de dos, vers la gauche).
  function robot(c, u, d, o) {
    o = o || {};
    var face = d === 1 || d === 2, miroir = d === 2 || d === 3, bras = o.bras || 0, t = o.t || 0, s = 0.035 * u;
    c.save();
    if (miroir) c.scale(-1, 1);
    c.lineWidth = Math.max(1.5, u * 0.024); c.strokeStyle = ENCRE; c.lineJoin = c.lineCap = 'round';
    // la chenille
    c.fillStyle = '#4a4470'; rr(c, -0.21 * u, -0.15 * u, 0.42 * u, 0.15 * u, 0.075 * u); c.fill(); c.stroke();
    c.fillStyle = '#a49dcc';
    for (var k = -1; k <= 1; k++) { rond(c, k * 0.115 * u + (o.roule || 0) * 0.02 * u, -0.075 * u, 0.03 * u); c.fill(); }
    // les bras (derrière le corps quand il est de dos)
    function unBras(cote) {
      var x0 = cote * 0.165 * u, y0 = -0.38 * u, x1 = cote * (0.27 + 0.03 * bras) * u, y1 = (-0.27 - 0.33 * bras) * u;
      c.strokeStyle = ENCRE; c.lineWidth = u * 0.075; c.beginPath(); c.moveTo(x0, y0); c.lineTo(x1, y1); c.stroke();
      c.strokeStyle = '#d9d2c0'; c.lineWidth = u * 0.035; c.beginPath(); c.moveTo(x0, y0); c.lineTo(x1, y1); c.stroke();
      c.lineWidth = Math.max(1.5, u * 0.024); c.strokeStyle = ENCRE; c.fillStyle = '#ff7d5c'; rond(c, x1, y1, 0.048 * u); c.fill(); c.stroke();
    }
    unBras(-1); unBras(1);
    // le corps
    c.fillStyle = '#fbf6ea'; rr(c, -0.17 * u, -0.48 * u, 0.34 * u, 0.36 * u, 0.09 * u); c.fill(); c.stroke();
    c.fillStyle = 'rgba(43,37,64,.10)'; rr(c, -0.17 * u, -0.48 * u, 0.1 * u, 0.36 * u, 0.09 * u); c.fill();
    if (face) {
      c.fillStyle = '#35c9b4'; rr(c, -0.085 * u + s, -0.39 * u, 0.17 * u, 0.14 * u, 0.04 * u); c.fill(); c.stroke();
      c.fillStyle = (Math.sin(t * 5) > 0 || o.calme) ? '#ffd84a' : '#fff3b8'; rond(c, s - 0.035 * u, -0.32 * u, 0.025 * u); c.fill();
      c.fillStyle = '#fbf6ea'; rond(c, s + 0.035 * u, -0.32 * u, 0.025 * u); c.fill();
    } else {
      c.fillStyle = '#35c9b4'; rr(c, -0.11 * u, -0.43 * u, 0.22 * u, 0.22 * u, 0.05 * u); c.fill(); c.stroke();
      c.beginPath(); for (var v = 0; v < 3; v++) { c.moveTo(-0.06 * u, (-0.37 + v * 0.05) * u); c.lineTo(0.06 * u, (-0.37 + v * 0.05) * u); } c.stroke();
    }
    // la tête
    var ty = -0.87 * u + (o.tete || 0) * u;
    c.fillStyle = '#ff7d5c'; rond(c, -0.25 * u, ty + 0.19 * u, 0.05 * u); c.fill(); c.stroke(); rond(c, 0.25 * u, ty + 0.19 * u, 0.05 * u); c.fill(); c.stroke();
    c.beginPath(); c.moveTo(0, ty); c.lineTo(0, ty - 0.13 * u); c.stroke();
    var lueur = o.calme ? 0.6 : 0.5 + 0.5 * Math.sin(t * 4);
    c.fillStyle = 'rgba(255,216,74,' + (0.18 + 0.2 * lueur) + ')'; rond(c, 0, ty - 0.15 * u, 0.09 * u); c.fill();
    c.fillStyle = '#ffd84a'; rond(c, 0, ty - 0.15 * u, 0.042 * u); c.fill(); c.stroke();
    c.fillStyle = '#fbf6ea'; rr(c, -0.25 * u, ty, 0.5 * u, 0.39 * u, 0.14 * u); c.fill(); c.stroke();
    c.fillStyle = 'rgba(43,37,64,.10)'; rr(c, -0.25 * u, ty, 0.13 * u, 0.39 * u, 0.12 * u); c.fill();
    if (face) {
      c.fillStyle = ENCRE; rr(c, -0.19 * u + s, ty + 0.07 * u, 0.38 * u, 0.25 * u, 0.1 * u); c.fill();
      c.fillStyle = 'rgba(255,255,255,.14)'; rr(c, -0.15 * u + s, ty + 0.09 * u, 0.16 * u, 0.05 * u, 0.025 * u); c.fill();
      var cligne = o.calme ? 1 : (t % 3.4 > 3.25 ? 0.12 : 1), ey = ty + 0.195 * u;
      c.strokeStyle = '#7df6ff'; c.fillStyle = '#7df6ff'; c.lineWidth = u * 0.03;
      [-1, 1].forEach(function (cote) {
        var ex = s + cote * 0.085 * u;
        if (o.humeur === 'joie') { c.beginPath(); c.arc(ex, ey + 0.02 * u, 0.042 * u, Math.PI, 2 * Math.PI); c.stroke(); }
        else if (o.humeur === 'oups') {
          rond(c, ex, ey + 0.015 * u, 0.034 * u); c.fill();
          c.beginPath(); c.moveTo(ex - cote * 0.05 * u, ey - 0.065 * u); c.lineTo(ex + cote * 0.03 * u, ey - 0.04 * u); c.stroke();
        } else { ovale(c, ex, ey, 0.038 * u, 0.056 * u * cligne); c.fill(); }
      });
      if (o.humeur === 'joie') { c.beginPath(); c.arc(s, ey + 0.045 * u, 0.04 * u, 0.15 * Math.PI, 0.85 * Math.PI); c.stroke(); }
    } else {
      c.fillStyle = ENCRE; rr(c, 0.17 * u, ty + 0.09 * u, 0.08 * u, 0.2 * u, 0.04 * u); c.fill();   // le bord de la visière : il regarde par là
      c.strokeStyle = 'rgba(43,37,64,.35)'; c.beginPath(); c.moveTo(-0.12 * u, ty + 0.13 * u); c.lineTo(0.06 * u, ty + 0.13 * u); c.stroke();
      c.fillStyle = '#b9b2a0'; rond(c, -0.1 * u, ty + 0.26 * u, 0.022 * u); c.fill(); rond(c, 0.03 * u, ty + 0.26 * u, 0.022 * u); c.fill();
    }
    c.restore();
  }

  function creer(canvas, calme) {
    var c = canvas.getContext('2d'), L = 1, H = 1, dpr = 1;
    var zone = { x: 0, y: 0, w: 1, h: 1 }, cielZ = zone, m = null, tw = 80, th = 40, ox = 0, oy = 0, PROF = 20;
    var etoiles = [], tweens = [], grains = [], anneaux = [], eclairs = [], piste = null, pris = [], fete = 0, tamise = 0;
    var r = { x: 0, y: 0, d: 1, de: 1, tp: 1, saut: 0, bras: 0, humeur: '', bulle: '', px: 0, py: 0, roule: 0 };
    var t0 = performance.now(), maintenant = 0;
    // Le décor qui ne bouge pas (ciel, planète, étoiles, île, trous) est peint une fois dans « fond » ; à chaque image on ne
    // recopie que le rectangle où quelque chose bouge. La boucle s'arrête quand rien ne bouge (panneaux, animations réduites, onglet caché).
    var fond = document.createElement('canvas'), cf = fond.getContext('2d'), ecran = c;
    var fondSale = true, toutSale = true, avant = null, scint = [], boucle = 0, tic = 0;

    function taille() {
      dpr = Math.min(window.devicePixelRatio || 1, 2);
      L = canvas.clientWidth || window.innerWidth; H = canvas.clientHeight || window.innerHeight;
      canvas.width = fond.width = Math.round(L * dpr); canvas.height = fond.height = Math.round(H * dpr);
      etoiles = []; scint = [];
      var n = Math.round(L * H / 5200);
      for (var i = 0; i < n; i++) {
        var e = { x: hasard(i, 1) * L, y: hasard(i, 2) * H * 0.9, r: 0.6 + hasard(i, 3) * 1.6, p: hasard(i, 4) * 6.28 };
        if (!calme && i % 9 === 0 && scint.length < 26) { e.r = Math.max(e.r, 1.3); scint.push(e); } else etoiles.push(e);   // quelques étoiles scintillent, les autres sont peintes une fois
      }
      cadrer(); reveiller();
    }
    function cadrer() {
      if (!m) return;
      var n = m.l + m.h;
      tw = Math.min(zone.w * 0.94 / (n / 2), zone.h * 0.95 / (n / 4 + 1.6), 190);
      tw = Math.max(tw, 24); th = tw / 2; PROF = tw * 0.26;
      var haut = tw * (n / 4 + 1.6);
      ox = zone.x + zone.w / 2 - ((m.l - 1) - (m.h - 1)) * tw / 4;
      oy = zone.y + (zone.h - haut) / 2 + tw * 1.12;
      fondSale = true;
    }
    function iso(x, y) { return [ox + (x - y) * tw / 2, oy + (x + y) * th / 2]; }

    function tween(duree, f, courbe) {
      reveiller();
      return new Promise(function (fin) { tweens.push({ t: performance.now(), d: Math.max(1, duree), f: f, fin: fin, c: courbe || function (p) { return p < 0.5 ? 2 * p * p : 1 - 2 * (1 - p) * (1 - p); } }); });
    }
    function reveiller() { toutSale = true; if (!boucle && !document.hidden) boucle = requestAnimationFrame(image); }
    function grain(x, y, n, couleurs, force) {
      if (calme) return;
      for (var i = 0; i < n; i++) {
        var a = Math.random() * 6.28, v = (0.4 + Math.random()) * (force || 1);
        grains.push({ x: x, y: y, vx: Math.cos(a) * v * 60, vy: Math.sin(a) * v * 40 - 60 * (force || 1), vie: 0, max: 0.5 + Math.random() * 0.5, c: couleurs[i % couleurs.length], r: 2 + Math.random() * 3 });
      }
    }

    // ---------- le ciel ----------
    function ciel() {
      var g = c.createLinearGradient(0, 0, 0, H);
      g.addColorStop(0, '#15123a'); g.addColorStop(0.55, '#33205f'); g.addColorStop(1, '#7a3668');
      c.fillStyle = g; c.fillRect(0, 0, L, H);
      etoiles.forEach(function (e) {
        c.globalAlpha = calme ? 0.8 : 0.55 + 0.45 * Math.sin(e.p);
        c.fillStyle = '#fff'; rond(c, e.x, e.y, e.r); c.fill();
      });
      c.globalAlpha = 1;
      // une planète à anneau et une petite lune, au loin ; la lune reste au-dessus de l'île, jamais à moitié cachée par l'atelier
      var R = Math.min(L, H) * 0.11, px = L * 0.1 + R, py = Math.max(H * 0.2 + R * 0.4, cielZ.y + R * 1.3), lx = cielZ.x + cielZ.w * 0.86, ly = Math.max(H * 0.13, cielZ.y + R * 0.55);
      c.save(); c.translate(px, py); c.rotate(-0.35);
      c.strokeStyle = 'rgba(255,214,150,.55)'; c.lineWidth = R * 0.13; c.beginPath(); c.ellipse(0, 0, R * 1.7, R * 0.42, 0, Math.PI, 2 * Math.PI); c.stroke();
      var gp = c.createRadialGradient(-R * 0.3, -R * 0.3, R * 0.1, 0, 0, R); gp.addColorStop(0, '#ffb38a'); gp.addColorStop(1, '#c2527a');
      c.fillStyle = gp; rond(c, 0, 0, R); c.fill();
      c.fillStyle = 'rgba(255,255,255,.14)'; c.beginPath(); c.ellipse(-R * 0.1, -R * 0.35, R * 0.75, R * 0.14, 0, 0, 6.2832); c.fill();
      c.beginPath(); c.ellipse(R * 0.1, R * 0.25, R * 0.8, R * 0.1, 0, 0, 6.2832); c.fill();
      c.beginPath(); c.ellipse(0, 0, R * 1.7, R * 0.42, 0, 0, Math.PI); c.stroke();
      c.restore();
      c.fillStyle = '#e9e2ff'; rond(c, lx, ly, R * 0.24); c.fill();
      c.fillStyle = 'rgba(120,100,180,.5)'; rond(c, lx - R * 0.07, ly - R * 0.04, R * 0.06); c.fill(); rond(c, lx + R * 0.08, ly + R * 0.08, R * 0.04); c.fill();
    }

    // ---------- l'île ----------
    function dalle(x, y) {
      var p = iso(x, y), cx = p[0], cy = p[1];
      c.beginPath(); c.moveTo(cx, cy - th / 2); c.lineTo(cx + tw / 2, cy); c.lineTo(cx, cy + th / 2); c.lineTo(cx - tw / 2, cy); c.closePath();
      c.fillStyle = (x + y) % 2 ? '#f6b17c' : '#ee9e68'; c.fill();
      c.strokeStyle = 'rgba(255,225,190,.55)'; c.lineWidth = Math.max(1, tw * 0.014); c.stroke();
      c.fillStyle = 'rgba(160,80,50,.22)';
      for (var k = 0; k < 3; k++) {
        var a = hasard(x * 3 + k, y * 7 + k) - 0.5, b = hasard(x * 5 + k, y * 2 + k) - 0.5;
        ovale(c, cx + (a - b) * tw * 0.32, cy + (a + b) * th * 0.32, tw * 0.035, th * 0.03); c.fill();
      }
    }
    function ile() {
      var A = iso(0, m.h - 1), B = iso(m.l - 1, m.h - 1), C = iso(m.l - 1, 0);
      var ax = A[0] - tw / 2, ay = A[1], bx = B[0], by = B[1] + th / 2, cx = C[0] + tw / 2, cy = C[1];
      // la lueur et le dessous de l'île
      var gl = c.createRadialGradient(bx, by + tw * 0.2, tw * 0.2, bx, by + tw * 0.2, Math.max(zone.w, zone.h) * 0.6);
      gl.addColorStop(0, 'rgba(255,170,120,.28)'); gl.addColorStop(1, 'rgba(255,170,120,0)');
      c.fillStyle = gl; c.fillRect(zone.x - 40, zone.y - 40, zone.w + 80, zone.h + 80);
      var gd = c.createLinearGradient(0, by, 0, by + tw * 1.0); gd.addColorStop(0, '#6a3152'); gd.addColorStop(1, '#3a1d44');
      c.fillStyle = gd; c.beginPath(); c.moveTo(ax, ay + PROF * 0.6); c.lineTo(bx, by + PROF * 0.6); c.lineTo(cx, cy + PROF * 0.6);
      c.lineTo(bx + (cx - bx) * 0.62, by + tw * 0.2); c.lineTo(bx + (cx - bx) * 0.3, by + tw * 0.62); c.lineTo(bx + (cx - bx) * 0.08, by + tw * 0.45);
      c.lineTo(bx - (bx - ax) * 0.12, by + tw * 0.92); c.lineTo(bx - (bx - ax) * 0.42, by + tw * 0.42); c.lineTo(bx - (bx - ax) * 0.7, by + tw * 0.3); c.closePath(); c.fill();
      for (var y = 0; y < m.h; y++) for (var x = 0; x < m.l; x++) dalle(x, y);
      // la tranche, devant
      for (x = 0; x < m.l; x++) {
        var p = iso(x, m.h - 1);
        c.fillStyle = '#c66b48'; c.beginPath(); c.moveTo(p[0] - tw / 2, p[1]); c.lineTo(p[0], p[1] + th / 2); c.lineTo(p[0], p[1] + th / 2 + PROF); c.lineTo(p[0] - tw / 2, p[1] + PROF); c.closePath(); c.fill();
        c.fillStyle = '#a9553f'; c.beginPath(); c.moveTo(p[0] - tw / 2, p[1] + PROF * 0.55); c.lineTo(p[0], p[1] + th / 2 + PROF * 0.55); c.lineTo(p[0], p[1] + th / 2 + PROF); c.lineTo(p[0] - tw / 2, p[1] + PROF); c.closePath(); c.fill();
      }
      for (y = 0; y < m.h; y++) {
        p = iso(m.l - 1, y);
        c.fillStyle = '#a4523c'; c.beginPath(); c.moveTo(p[0], p[1] + th / 2); c.lineTo(p[0] + tw / 2, p[1]); c.lineTo(p[0] + tw / 2, p[1] + PROF); c.lineTo(p[0], p[1] + th / 2 + PROF); c.closePath(); c.fill();
        c.fillStyle = '#874233'; c.beginPath(); c.moveTo(p[0], p[1] + th / 2 + PROF * 0.55); c.lineTo(p[0] + tw / 2, p[1] + PROF * 0.55); c.lineTo(p[0] + tw / 2, p[1] + PROF); c.lineTo(p[0], p[1] + th / 2 + PROF); c.closePath(); c.fill();
      }
      for (y = 0; y < m.h; y++) for (x = 0; x < m.l; x++) if (m.cases[y][x] === 'o') trou(x, y);
    }
    function trou(x, y) {
      var p = iso(x, y);
      c.fillStyle = '#b06a4c'; ovale(c, p[0], p[1], tw * 0.37, th * 0.37); c.fill();
      c.fillStyle = '#4a2238'; ovale(c, p[0], p[1] + th * 0.03, tw * 0.31, th * 0.3); c.fill();
      c.fillStyle = '#24112a'; ovale(c, p[0], p[1] + th * 0.1, tw * 0.25, th * 0.21); c.fill();
    }
    function rocher(x, y) {
      var p = iso(x, y), cx = p[0], cy = p[1], u = tw, v = hasard(x, y);
      c.fillStyle = 'rgba(60,20,50,.28)'; ovale(c, cx, cy + th * 0.08, u * 0.36, th * 0.3); c.fill();
      c.lineWidth = Math.max(1.5, u * 0.02); c.strokeStyle = ENCRE; c.lineJoin = 'round';
      function bloc(dx, dy, w, h, clair) {
        c.beginPath(); c.moveTo(cx + dx - w * 0.5, cy + dy); c.lineTo(cx + dx - w * 0.38, cy + dy - h * 0.7); c.lineTo(cx + dx - w * 0.05, cy + dy - h);
        c.lineTo(cx + dx + w * 0.36, cy + dy - h * 0.78); c.lineTo(cx + dx + w * 0.5, cy + dy - h * 0.1); c.lineTo(cx + dx + w * 0.2, cy + dy + h * 0.12); c.lineTo(cx + dx - w * 0.3, cy + dy + h * 0.1); c.closePath();
        c.fillStyle = clair ? '#8d7cc0' : '#7566ab'; c.fill(); c.stroke();
        c.beginPath(); c.moveTo(cx + dx - w * 0.38, cy + dy - h * 0.7); c.lineTo(cx + dx - w * 0.05, cy + dy - h); c.lineTo(cx + dx + w * 0.36, cy + dy - h * 0.78); c.lineTo(cx + dx + w * 0.05, cy + dy - h * 0.5); c.closePath();
        c.fillStyle = '#b3a5dd'; c.fill();
        c.beginPath(); c.moveTo(cx + dx + w * 0.05, cy + dy - h * 0.5); c.lineTo(cx + dx + w * 0.36, cy + dy - h * 0.78); c.lineTo(cx + dx + w * 0.5, cy + dy - h * 0.1); c.lineTo(cx + dx + w * 0.2, cy + dy + h * 0.12); c.closePath();
        c.fillStyle = 'rgba(43,37,64,.28)'; c.fill();
      }
      bloc(-u * 0.1, th * 0.02, u * 0.44, u * (0.37 + v * 0.08), false);
      bloc(u * 0.15, th * 0.16, u * 0.3, u * 0.22, true);
    }
    function cristal(k, t) {
      var q = m.cristaux[k], p = iso(q.x, q.y), u = tw, a = 1, dy = calme ? 0 : Math.sin(t * 2.2 + k * 1.7) * u * 0.03, cx = p[0], cy = p[1];
      if (pris[k]) {
        var age = (maintenant - pris[k]) / 420; if (age >= 1) return;
        var rp = iso(r.x, r.y); cx += (rp[0] - cx) * age; cy += (rp[1] - cy) * age; dy -= age * u * 0.6; a = 1 - age * age;
      }
      if (!pris[k] && window.Robot && window.Robot.recouvre('cristal', q.x, q.y, 'robot', r.x + r.px, r.y + r.py)) a = 0.4;   // Boulon passe derrière : on le voit à travers
      c.globalAlpha = a * 0.3; c.fillStyle = 'rgba(60,20,50,1)'; ovale(c, p[0], p[1] + th * 0.05, u * 0.16, th * 0.14); c.fill();
      c.globalAlpha = a;
      var y = cy - u * 0.36 + dy, w = u * 0.17, h = u * 0.27;
      var gl = c.createRadialGradient(cx, y, 1, cx, y, u * 0.42); gl.addColorStop(0, 'rgba(125,246,255,.5)'); gl.addColorStop(1, 'rgba(125,246,255,0)');
      c.fillStyle = gl; rond(c, cx, y, u * 0.42); c.fill();
      c.lineWidth = Math.max(1.5, u * 0.02); c.strokeStyle = '#0e5f7a'; c.lineJoin = 'round';
      c.beginPath(); c.moveTo(cx, y - h); c.lineTo(cx + w, y - h * 0.35); c.lineTo(cx + w * 0.7, y + h * 0.5); c.lineTo(cx, y + h); c.lineTo(cx - w * 0.7, y + h * 0.5); c.lineTo(cx - w, y - h * 0.35); c.closePath();
      c.fillStyle = '#2fc6e6'; c.fill(); c.stroke();
      c.fillStyle = '#8df4ff'; c.beginPath(); c.moveTo(cx, y - h); c.lineTo(cx, y + h); c.lineTo(cx - w * 0.7, y + h * 0.5); c.lineTo(cx - w, y - h * 0.35); c.closePath(); c.fill();
      c.fillStyle = '#e6fdff'; c.beginPath(); c.moveTo(cx, y - h); c.lineTo(cx - w * 0.35, y - h * 0.3); c.lineTo(cx - w, y - h * 0.35); c.closePath(); c.fill();
      c.beginPath(); c.moveTo(cx, y - h); c.lineTo(cx + w, y - h * 0.35); c.lineTo(cx + w * 0.7, y + h * 0.5); c.lineTo(cx, y + h); c.lineTo(cx - w * 0.7, y + h * 0.5); c.lineTo(cx - w, y - h * 0.35); c.closePath(); c.stroke();
      if (!calme && !pris[k]) {
        var e = (t * 0.9 + k * 0.37) % 1, ex = cx + u * 0.2, ey = y - h * 0.9, er = u * 0.06 * Math.sin(e * Math.PI);
        c.fillStyle = '#fff'; c.beginPath(); c.moveTo(ex, ey - er); c.lineTo(ex + er * 0.3, ey - er * 0.3); c.lineTo(ex + er, ey); c.lineTo(ex + er * 0.3, ey + er * 0.3); c.lineTo(ex, ey + er); c.lineTo(ex - er * 0.3, ey + er * 0.3); c.lineTo(ex - er, ey); c.lineTo(ex - er * 0.3, ey - er * 0.3); c.closePath(); c.fill();
      }
      c.globalAlpha = 1;
    }
    function fusee(t) {
      var p = iso(m.base.x, m.base.y), cx = p[0], cy = p[1], u = tw;
      // l'aire d'arrivée
      c.fillStyle = '#4a3f7d'; ovale(c, cx, cy, u * 0.4, th * 0.4); c.fill();
      c.strokeStyle = '#ffd84a'; c.lineWidth = Math.max(2, u * 0.03); c.setLineDash([u * 0.08, u * 0.06]); c.lineDashOffset = calme ? 0 : -t * u * 0.12;
      ovale(c, cx, cy, u * 0.33, th * 0.33); c.stroke(); c.setLineDash([]);
      var by = cy - th * 0.12, saut = fete && !calme ? Math.abs(Math.sin((maintenant - fete) / 260)) * u * 0.05 : 0;
      c.save(); c.translate(cx, by - saut); c.scale(0.88, 0.88);
      c.lineWidth = Math.max(1.5, u * 0.022); c.strokeStyle = ENCRE; c.lineJoin = 'round';
      // les ailerons
      c.fillStyle = '#ff6b5a';
      [-1, 1].forEach(function (s) { c.beginPath(); c.moveTo(s * u * 0.1, -u * 0.36); c.quadraticCurveTo(s * u * 0.3, -u * 0.26, s * u * 0.27, 0); c.lineTo(s * u * 0.12, -u * 0.1); c.closePath(); c.fill(); c.stroke(); });
      // le corps
      c.fillStyle = '#fbf6ea'; c.beginPath(); c.moveTo(0, -u * 1.08); c.bezierCurveTo(u * 0.24, -u * 0.86, u * 0.2, -u * 0.3, u * 0.12, -u * 0.06);
      c.lineTo(-u * 0.12, -u * 0.06); c.bezierCurveTo(-u * 0.2, -u * 0.3, -u * 0.24, -u * 0.86, 0, -u * 1.08); c.closePath(); c.fill(); c.stroke();
      c.save(); c.clip();
      c.fillStyle = 'rgba(43,37,64,.10)'; c.fillRect(-u * 0.3, -u * 1.1, u * 0.22, u * 1.1);
      c.fillStyle = '#ff6b5a'; c.fillRect(-u * 0.3, -u * 1.1, u * 0.6, u * 0.26);
      c.fillStyle = '#35c9b4'; c.fillRect(-u * 0.3, -u * 0.26, u * 0.6, u * 0.07);
      c.restore();
      c.beginPath(); c.moveTo(0, -u * 1.08); c.bezierCurveTo(u * 0.24, -u * 0.86, u * 0.2, -u * 0.3, u * 0.12, -u * 0.06); c.lineTo(-u * 0.12, -u * 0.06); c.bezierCurveTo(-u * 0.2, -u * 0.3, -u * 0.24, -u * 0.86, 0, -u * 1.08); c.stroke();
      c.fillStyle = '#7df6ff'; rond(c, 0, -u * 0.58, u * 0.085); c.fill(); c.stroke();
      c.fillStyle = 'rgba(255,255,255,.7)'; rond(c, -u * 0.025, -u * 0.605, u * 0.028); c.fill();
      c.fillStyle = '#4a4470'; rr(c, -u * 0.09, -u * 0.07, u * 0.18, u * 0.07, u * 0.02); c.fill(); c.stroke();
      c.restore();
    }
    function fleche(t) {      // devant le robot : par où il regarde
      var dx = DIRS[r.d][0], dy = DIRS[r.d][1], ex = -dy, ey = dx, a = calme ? 0.55 : 0.4 + 0.25 * Math.sin(t * 4);
      var p1 = iso(r.x + dx * 1.0, r.y + dy * 1.0), p2 = iso(r.x + dx * 0.58 + ex * 0.24, r.y + dy * 0.58 + ey * 0.24), p3 = iso(r.x + dx * 0.7, r.y + dy * 0.7), p4 = iso(r.x + dx * 0.58 - ex * 0.24, r.y + dy * 0.58 - ey * 0.24);
      c.fillStyle = 'rgba(255,255,255,' + (a + 0.3) + ')'; c.strokeStyle = 'rgba(120,50,40,.55)'; c.lineWidth = Math.max(1.5, tw * 0.02); c.lineJoin = 'round';
      c.beginPath(); c.moveTo(p1[0], p1[1]); c.lineTo(p2[0], p2[1]); c.lineTo(p3[0], p3[1]); c.lineTo(p4[0], p4[1]); c.closePath(); c.fill(); c.stroke();
    }
    function boulon(t) {
      var p = iso(r.x + r.px, r.y + r.py), u = tw * 0.92, sx = 1, d = r.d;
      if (r.tp < 1) { sx = Math.abs(Math.cos(r.tp * Math.PI)); d = r.tp < 0.5 ? r.de : r.d; }
      var surBase = m.base && Math.abs(r.x - m.base.x) + Math.abs(r.y - m.base.y) < 0.5 ? th * 0.2 : 0;
      c.fillStyle = 'rgba(60,20,50,.3)'; ovale(c, p[0], p[1] + surBase + th * 0.04, u * 0.27 * (1 - r.saut * 0.8), th * 0.2 * (1 - r.saut * 0.8)); c.fill();
      var flotte = calme ? 0 : Math.sin(t * 3) * u * 0.008;
      c.save(); c.translate(p[0], p[1] + surBase + th * 0.06 - r.saut * u + flotte); c.scale(Math.max(0.08, sx), 1);
      robot(c, u, d, { bras: r.bras, humeur: r.humeur, t: t, calme: calme, roule: r.roule, tete: calme ? 0 : Math.sin(t * 3 + 1) * 0.008 });
      c.restore();
      if (r.bulle) {
        var bx = p[0] + u * 0.42, by = p[1] + surBase - u * 1.12 - r.saut * u;
        c.fillStyle = '#fff'; c.strokeStyle = ENCRE; c.lineWidth = Math.max(2, u * 0.025);
        c.beginPath(); c.moveTo(bx - u * 0.12, by + u * 0.1); c.lineTo(bx - u * 0.24, by + u * 0.26); c.lineTo(bx + u * 0.02, by + u * 0.16); c.closePath(); c.fill(); c.stroke();
        rond(c, bx, by, u * 0.2); c.fill(); c.stroke();
        c.fillStyle = r.bulle === '!' ? '#ff6b5a' : ENCRE; c.font = '800 ' + Math.round(u * 0.28) + 'px "Baloo 2", system-ui, sans-serif'; c.textAlign = 'center'; c.textBaseline = 'middle';
        c.fillText(r.bulle, bx, by + u * 0.02);
      }
    }
    function anneau(a, t) {
      var p = iso(a.x, a.y), pouls = calme ? 1 : 0.9 + 0.12 * Math.sin(t * 6);
      c.strokeStyle = a.c; c.lineWidth = Math.max(3, tw * 0.05); c.globalAlpha = a.a === undefined ? 0.95 : a.a;
      ovale(c, p[0], p[1], tw * 0.4 * pouls, th * 0.4 * pouls); c.stroke(); c.globalAlpha = 1;
    }

    // Un rocher ou la fusée qui passerait devant Boulon ou devant un cristal devient translucide : on voit toujours à travers.
    function voile(type, x, y, f) {
      var G = window.Robot, gene = !!G && !fete && (G.recouvre(type, x, y, 'robot', r.x + r.px, r.y + r.py) ||
        m.cristaux.some(function (q, k) { return !pris[k] && G.recouvre(type, x, y, 'cristal', q.x, q.y); }));
      if (gene) { c.save(); c.globalAlpha = 0.34; f(); c.restore(); } else f();
    }
    // Le rectangle (en pixels du canvas) où quelque chose peut bouger : l'île, ce qui dépasse au-dessus (fusée, bulle) et les confettis.
    function rectangle() {
      if (!m) return null;
      var a = iso(0, m.h - 1), b = iso(m.l - 1, 0), h = iso(0, 0), bas = iso(m.l - 1, m.h - 1);
      var x0 = a[0] - tw * 1.1, x1 = b[0] + tw * 1.1, y0 = h[1] - tw * 2.0, y1 = bas[1] + th / 2 + PROF + 6;
      grains.forEach(function (g) { x0 = Math.min(x0, g.x - g.r - 2); x1 = Math.max(x1, g.x + g.r + 2); y0 = Math.min(y0, g.y - g.r - 2); y1 = Math.max(y1, g.y + g.r + 2); });
      x0 = Math.max(0, Math.floor(x0 * dpr)); y0 = Math.max(0, Math.floor(y0 * dpr));
      x1 = Math.min(canvas.width, Math.ceil(x1 * dpr)); y1 = Math.min(canvas.height, Math.ceil(y1 * dpr));
      return x1 > x0 && y1 > y0 ? [x0, y0, x1, y1] : null;
    }
    function peindreFond() {
      c = cf; c.setTransform(dpr, 0, 0, dpr, 0, 0);
      ciel(); if (m) ile();
      c = ecran; fondSale = false; toutSale = true;
    }
    function image() {
      var now = performance.now(), dt = Math.min(0.05, (now - maintenant) / 1000), t = (now - t0) / 1000, i;
      boucle = 0; maintenant = now;
      for (i = tweens.length - 1; i >= 0; i--) {
        var w = tweens[i], q = Math.min(1, (now - w.t) / w.d);
        w.f(w.c(q), q);
        if (q >= 1) { tweens.splice(i, 1); w.fin(); }
      }
      for (i = grains.length - 1; i >= 0; i--) {
        var g = grains[i]; g.vie += dt;
        if (g.vie > g.max) { grains.splice(i, 1); continue; }
        g.vy += 260 * dt; g.x += g.vx * dt; g.y += g.vy * dt;
      }
      var actif = tweens.length > 0 || grains.length > 0 || eclairs.length > 0;
      var vivant = !calme && !tamise && !!m;                       // les petites animations au repos : seulement pendant le jeu
      if ((actif || vivant) && !document.hidden) boucle = requestAnimationFrame(image);
      // au repos, une image sur deux suffit (cristaux qui flottent, flèche qui bat) ; dès que Boulon bouge, toutes les images
      if (!actif && !toutSale && !fondSale && (++tic & 1)) return;
      if (fondSale) peindreFond();
      var ici = rectangle(), z = ici;
      if (toutSale || !ici) z = [0, 0, canvas.width, canvas.height];
      else if (avant) z = [Math.min(ici[0], avant[0]), Math.min(ici[1], avant[1]), Math.max(ici[2], avant[2]), Math.max(ici[3], avant[3])];
      avant = ici; var plein = toutSale; toutSale = false;
      c.save();
      c.setTransform(1, 0, 0, 1, 0, 0);
      c.beginPath(); c.rect(z[0], z[1], z[2] - z[0], z[3] - z[1]); c.clip();
      c.drawImage(fond, z[0], z[1], z[2] - z[0], z[3] - z[1], z[0], z[1], z[2] - z[0], z[3] - z[1]);
      c.setTransform(dpr, 0, 0, dpr, 0, 0);
      scint.forEach(function (e) { etoile(e, t); });
      if (m) {
        if (piste) {
          piste.forEach(function (q, k) {
            var p = iso(q[0], q[1]), vif = calme ? 0 : ((t * 5 - k) % piste.length + piste.length) % piste.length < 1.5 ? 1 : 0;
            c.fillStyle = 'rgba(255,255,255,' + (0.6 + 0.4 * vif) + ')'; ovale(c, p[0], p[1], tw * (0.1 + 0.03 * vif), th * (0.1 + 0.03 * vif)); c.fill();
            if (k) { var o = iso((q[0] + piste[k - 1][0]) / 2, (q[1] + piste[k - 1][1]) / 2); c.fillStyle = 'rgba(255,255,255,.5)'; ovale(c, o[0], o[1], tw * 0.055, th * 0.055); c.fill(); }
          });
        }
        if (r.tp >= 1 && !fete) fleche(t);
        anneaux.forEach(function (a) { anneau(a, t); });
        for (i = eclairs.length - 1; i >= 0; i--) {
          var e = eclairs[i], age = (now - e.t) / e.d;
          if (age >= 1) { eclairs.splice(i, 1); continue; }
          anneau({ x: e.x, y: e.y, c: e.c, a: 1 - age * age }, t);
        }
        // les objets, du fond vers l'avant
        var objets = [];
        for (var y = 0; y < m.h; y++) for (var x = 0; x < m.l; x++) if (m.cases[y][x] === '#') objets.push({ z: x + y, f: voile.bind(null, 'rocher', x, y, rocher.bind(null, x, y)) });
        m.cristaux.forEach(function (q, k) { objets.push({ z: q.x + q.y + (pris[k] ? 0.6 : 0), f: cristal.bind(null, k, t) }); });
        if (m.base) objets.push({ z: m.base.x + m.base.y - 0.05, f: voile.bind(null, 'fusee', m.base.x, m.base.y, fusee.bind(null, t)) });
        objets.push({ z: r.x + r.px + r.y + r.py + 0.05, f: boulon.bind(null, t) });
        objets.sort(function (a, b) { return a.z - b.z; }).forEach(function (o) { o.f(); });
        if (tamise) { c.fillStyle = 'rgba(21,18,58,' + tamise + ')'; c.fillRect(0, 0, L, H); }
      }
      grains.forEach(function (g) { c.globalAlpha = 1 - g.vie / g.max; c.fillStyle = g.c; rond(c, g.x, g.y, g.r); c.fill(); });
      c.globalAlpha = 1;
      c.restore();
      // les étoiles qui scintillent hors du rectangle : un tout petit carré recopié et repeint pour chacune
      if (!plein && vivant) scint.forEach(function (e) {
        var x0 = Math.floor((e.x - e.r - 1) * dpr), y0 = Math.floor((e.y - e.r - 1) * dpr), n = Math.ceil((2 * e.r + 2) * dpr) + 1;
        if (x0 + n > z[0] && x0 < z[2] && y0 + n > z[1] && y0 < z[3]) return;
        c.setTransform(1, 0, 0, 1, 0, 0); c.drawImage(fond, x0, y0, n, n, x0, y0, n, n); c.setTransform(dpr, 0, 0, dpr, 0, 0);
        etoile(e, t);
      });
    }
    function etoile(e, t) { c.globalAlpha = 0.55 + 0.45 * Math.sin(t * 1.3 + e.p); c.fillStyle = '#fff'; rond(c, e.x, e.y, e.r); c.fill(); c.globalAlpha = 1; }

    function remettre() {
      tweens.splice(0).forEach(function (w) { w.fin(); });
      r.x = m.depart.x; r.y = m.depart.y; r.d = r.de = m.depart.d; r.tp = 1; r.saut = 0; r.bras = 0; r.humeur = ''; r.bulle = ''; r.px = r.py = 0;
      pris = m.cristaux.map(function () { return 0; }); anneaux = []; eclairs = []; fete = 0;
    }
    var api = {
      taille: taille,
      zone: function (z) {
        if (z.x === zone.x && z.y === zone.y && z.w === zone.w && z.h === zone.h) return;
        zone = cielZ = z; cadrer(); reveiller();
      },
      charger: function (monde) { m = monde; piste = null; if (m) { remettre(); cadrer(); } fondSale = true; reveiller(); },
      tamiser: function (v) { tamise = v; reveiller(); },
      remettre: function () { if (m) remettre(); reveiller(); },
      aller: function (x, y, duree) {
        var x0 = r.x, y0 = r.y, p = iso(x0, y0);
        grain(p[0], p[1], 4, ['#ffd9b8', '#f6b17c'], 0.5);
        return tween(duree, function (q, brut) { r.x = x0 + (x - x0) * q; r.y = y0 + (y - y0) * q; r.saut = calme ? 0 : Math.sin(brut * Math.PI) * 0.1; r.roule = brut * 6; }).then(function () { r.x = x; r.y = y; r.saut = 0; });
      },
      tourner: function (d, duree) {
        r.de = r.d; r.d = d; r.tp = 0;
        return tween(duree, function (q) { r.tp = Math.min(q, 0.999); }).then(function () { r.tp = 1; });
      },
      prendre: function (k, duree) {
        var p = iso(r.x, r.y);
        return tween(duree * 0.45, function (q) { r.bras = q; }).then(function () {
          pris[k] = performance.now(); r.humeur = 'joie'; grain(p[0], p[1] - tw * 0.5, 14, ['#8df4ff', '#fff', '#2fc6e6', '#ffd84a'], 1.3);
          return tween(duree * 0.55, function (q) { r.bras = 1 - q; });
        }).then(function () { r.bras = 0; r.humeur = ''; });
      },
      hausser: function (duree) {
        r.bulle = '?';
        return tween(duree, function (q, brut) { r.bras = Math.sin(brut * Math.PI) * 0.45; }).then(function () { r.bras = 0; r.bulle = ''; });
      },
      cogner: function (cx, cy, duree, dur) {
        var dx = cx - r.x, dy = cy - r.y, fait = false;
        return tween(duree, function (q, brut) {
          var a = Math.sin(brut * Math.PI) * (dur ? 0.3 : 0.2); r.px = dx * a; r.py = dy * a;
          if (brut > 0.5 && !fait) { fait = true; r.humeur = 'oups'; var p = iso(r.x + dx * 0.5, r.y + dy * 0.5); if (dur) grain(p[0], p[1] - tw * 0.3, 10, ['#fff', '#ffd84a', '#b3a5dd'], 1); }
        }).then(function () { r.px = r.py = 0; r.humeur = 'oups'; });
      },
      eclair: function (x, y, couleur, duree) { eclairs.push({ x: x, y: y, c: couleur, t: performance.now(), d: duree || 600 }); reveiller(); },
      anneau: function (x, y, couleur) { anneaux.push({ x: x, y: y, c: couleur }); reveiller(); },
      sansAnneaux: function () { anneaux = []; reveiller(); },
      piste: function (points) { piste = points; reveiller(); },
      humeur: function (h) { r.humeur = h; reveiller(); },
      bulle: function (b) { r.bulle = b; reveiller(); },
      feter: function () {
        fete = performance.now(); r.humeur = 'joie'; r.bulle = '';
        var p = iso(r.x, r.y);
        grain(p[0], p[1] - tw * 0.6, 40, ['#ffd84a', '#ff6b5a', '#8df4ff', '#fff', '#35c9b4', '#b3a5dd'], 2.4);
        return tween(1100, function (q, brut) { r.saut = calme ? 0 : Math.abs(Math.sin(brut * Math.PI * 3)) * 0.22; r.bras = 1; }, function (p) { return p; }).then(function () { r.saut = 0; });
      },
      pause: function (duree) { return tween(duree, function () {}); }
    };
    window.addEventListener('resize', taille);
    document.addEventListener('visibilitychange', function () {      // onglet caché : plus aucune image ; au retour, on repart
      if (document.hidden) { if (boucle) cancelAnimationFrame(boucle); boucle = 0; } else { maintenant = performance.now(); reveiller(); }
    });
    if (document.fonts && document.fonts.ready) document.fonts.ready.then(reveiller);      // la bulle « ! » attend sa police
    taille(); maintenant = performance.now(); reveiller();
    return api;
  }

  // Un portrait de Boulon sur sa dalle, pour les boutons de l'accueil.
  function portrait(canvas, d, humeur, bras) {
    var c = canvas.getContext('2d'), L = canvas.width, H = canvas.height, u = H * 0.74;
    c.clearRect(0, 0, L, H);
    var cx = L / 2, cy = H * 0.84, tw = u * 0.9, th = tw / 2;
    c.fillStyle = '#ee9e68'; c.beginPath(); c.moveTo(cx, cy - th / 2); c.lineTo(cx + tw / 2, cy); c.lineTo(cx, cy + th / 2); c.lineTo(cx - tw / 2, cy); c.closePath(); c.fill();
    c.fillStyle = 'rgba(60,20,50,.28)'; ovale(c, cx, cy, u * 0.26, th * 0.22); c.fill();
    c.save(); c.translate(cx, cy + th * 0.05); robot(c, u, d, { humeur: humeur, bras: bras || 0, calme: true }); c.restore();
  }

  window.Dessin = { creer: creer, portrait: portrait, robot: robot };
})();
