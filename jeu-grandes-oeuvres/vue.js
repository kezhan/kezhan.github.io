/* La vue : une œuvre dans un cadre d'écran, que l'on approche et que l'on déplace. Partout l'unité est le millième de la largeur de l'œuvre.
 * v.montre(source, H) ; v.vise([x0, y0, x1, y1]) ou v.vise(null) pour tout voir ; v.ecran([x, y]) et v.oeuvre([X, Y]) passent d'un repère à l'autre.
 * v.dessous(c), v.dessus(c) : ce que l'acte dessine. v.bas, v.bouge, v.haut, v.annule, v.fleche, v.ok : ce que l'acte fait du doigt et du clavier (points dans l'unité de l'œuvre).
 * Un doigt sert à l'acte ; deux doigts, la molette ou les boutons approchent l'image. On ne redessine que si quelque chose a changé. */
(function () {
  'use strict';
  window.Vue = function (toile, boite, calme) {
    var c = toile.getContext('2d'), v = { W: 1, h: 1, z: 1, cx: 500, cy: 500, H: 1000, source: null, miroir: 1, zmax: 7 }, sale = true, but = null, doigts = {}, pince = null, seul = null, pointe = null;
    v.c = c; v.sale = function () { sale = true; };
    v.taille = function () { var r = boite.getBoundingClientRect(), d = Math.min(2, window.devicePixelRatio || 1); v.W = Math.max(1, r.width); v.h = Math.max(1, r.height); v.d = d; var l = Math.round(v.W * d), h = Math.round(v.h * d); if (toile.width !== l || toile.height !== h) { toile.width = l; toile.height = h; sale = true; } };
    v.base = function () { return Math.min((v.W - 8) / 1000, (v.h - 8) / v.H); };
    v.s = function () { return v.base() * v.z; };
    v.ecran = function (p) { var s = v.s(); return [v.W / 2 + (p[0] - v.cx) * s, v.h / 2 + (p[1] - v.cy) * s]; };
    v.oeuvre = function (p) { var s = v.s(); return [v.cx + (p[0] - v.W / 2) / s, v.cy + (p[1] - v.h / 2) / s]; };
    function borne() { v.z = Math.max(1, Math.min(v.zmax, v.z)); var s = v.s(), a = v.W / 2 / s, b = v.h / 2 / s; v.cx = 1000 * s <= v.W ? 500 : Math.max(a - 4 / s, Math.min(1000 - a + 4 / s, v.cx)); v.cy = v.H * s <= v.h ? v.H / 2 : Math.max(b - 4 / s, Math.min(v.H - b + 4 / s, v.cy)); }
    v.montre = function (source, H) { v.source = source; v.H = H; v.miroir = 1; borne(); sale = true; };
    v.vise = function (r, vite) {
      v.taille(); var z = 1, x = 500, y = v.H / 2; if (r) { x = (r[0] + r[2]) / 2; y = (r[1] + r[3]) / 2; z = Math.min(v.W / (r[2] - r[0]), v.h / (r[3] - r[1])) / v.base(); }
      var g = [v.z, v.cx, v.cy]; v.z = z; v.cx = x; v.cy = y; borne(); var f = [v.z, v.cx, v.cy]; sale = true; if (vite || calme()) { but = null; return; } v.z = g[0]; v.cx = g[1]; v.cy = g[2]; but = { a: g, b: f, t: performance.now() };
    };
    v.zoom = function (k, p) { v.taille(); but = null; p = p || [v.W / 2, v.h / 2]; var o = v.oeuvre(p); v.z = Math.max(1, Math.min(v.zmax, v.z * k)); var s = v.s(); v.cx = o[0] - (p[0] - v.W / 2) / s; v.cy = o[1] - (p[1] - v.h / 2) / s; borne(); sale = true; };
    v.glisse = function (dx, dy) { but = null; v.cx += dx / v.s(); v.cy += dy / v.s(); borne(); sale = true; };
    v.image = function (k, src) { src = src || v.source; if (!src || !(src.naturalWidth || src.width)) { k.fillStyle = '#2a2724'; k.fillRect(0, 0, 1000, v.H); return; } k.drawImage(src, 0, 0, 1000, v.H); };
    v.repere = function (k) { var s = v.s(); k.translate(v.W / 2 - v.cx * s, v.h / 2 - v.cy * s); k.scale(s, s); };
    v.peindre = function () {
      c.setTransform(v.d, 0, 0, v.d, 0, 0); c.clearRect(0, 0, v.W, v.h); if (v.dessous && v.dessous(c) === false) { if (v.dessus) v.dessus(c); return; } c.save(); v.repere(c); if (v.miroir !== 1) { c.translate(500, 0); c.scale(v.miroir || 0.001, 1); c.translate(-500, 0); } c.imageSmoothingQuality = 'high'; v.image(c); c.restore(); if (v.dessus) v.dessus(c);
    };
    function tourne(t) {
      requestAnimationFrame(tourne); if (document.hidden || !boite.offsetWidth) return; v.taille();
      if (but) { var q = Math.min(1, (t - but.t) / 520), e = q < 0 ? 0 : q * q * (3 - 2 * q); v.z = but.a[0] * Math.pow(but.b[0] / but.a[0], e); var w = but.a[0] === but.b[0] ? e : (1 / but.a[0] - 1 / v.z) / (1 / but.a[0] - 1 / but.b[0]); v.cx = but.a[1] + (but.b[1] - but.a[1]) * w; v.cy = but.a[2] + (but.b[2] - but.a[2]) * w; if (q >= 1) but = null; sale = true; }
      if (seul && pointe && v.bord && v.z > 1.02) { var m = 34, dx = pointe[0] < m ? pointe[0] - m : pointe[0] > v.W - m ? pointe[0] - v.W + m : 0, dy = pointe[1] < m ? pointe[1] - m : pointe[1] > v.h - m ? pointe[1] - v.h + m : 0; if (dx || dy) { v.glisse(dx / 4, dy / 4); v.bouge && v.bouge(v.oeuvre(pointe), true); } }
      if (v.vit && v.vit(t)) sale = true; if (sale) { sale = false; borne(); v.peindre(); }
    }
    function ou(ev) { var r = boite.getBoundingClientRect(); return [ev.clientX - r.left, ev.clientY - r.top]; }
    function deux() { var l = Object.keys(doigts).map(function (k) { return doigts[k]; }); return { d: Math.hypot(l[0][0] - l[1][0], l[0][1] - l[1][1]) || 1, m: [(l[0][0] + l[1][0]) / 2, (l[0][1] + l[1][1]) / 2] }; }
    boite.addEventListener('pointerdown', function (ev) {
      if (ev.button > 0) return; v.taille(); doigts[ev.pointerId] = ou(ev); try { boite.setPointerCapture(ev.pointerId); } catch (e) { /* vieux navigateur */ } var n = Object.keys(doigts).length; v.touche = ev.pointerType === 'touch';
      if (n === 2) { if (seul !== null && v.annule) v.annule(); seul = null; pince = deux(); } else if (n === 1) { seul = ev.pointerId; pointe = ou(ev); if (v.bas) v.bas(v.oeuvre(pointe), pointe); sale = true; }
    });
    boite.addEventListener('pointermove', function (ev) {
      var p = ou(ev); if (!doigts[ev.pointerId]) { if (ev.pointerType === 'mouse' && v.survol) { v.touche = false; v.survol(v.oeuvre(p)); sale = true; } return; } doigts[ev.pointerId] = p;
      if (pince && Object.keys(doigts).length === 2) { var q = deux(); v.glisse(pince.m[0] - q.m[0], pince.m[1] - q.m[1]); v.zoom(q.d / pince.d, q.m); pince = q; } else if (ev.pointerId === seul) { pointe = p; if (v.bouge) v.bouge(v.oeuvre(p)); sale = true; }
    });
    function fin(ev) { if (!doigts[ev.pointerId]) return; delete doigts[ev.pointerId]; if (ev.pointerId === seul) { seul = null; if (ev.type === 'pointercancel') { if (v.annule) v.annule(); } else if (v.haut) v.haut(v.oeuvre(ou(ev))); } if (!Object.keys(doigts).length) pince = null; pointe = null; sale = true; }
    boite.addEventListener('pointerup', fin); boite.addEventListener('pointercancel', fin); boite.addEventListener('pointerleave', function () { if (v.sort) v.sort(); sale = true; });
    boite.addEventListener('wheel', function (ev) { if (!v.source) return; ev.preventDefault(); v.zoom(Math.exp(-Math.max(-60, Math.min(60, ev.deltaY)) / 240), ou(ev)); }, { passive: false });
    boite.addEventListener('keydown', function (ev) {
      var f = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] }[ev.key]; if (ev.ctrlKey || ev.metaKey || ev.altKey) return;
      if (f) { ev.preventDefault(); if (v.fleche) v.fleche(f[0], f[1]); else v.glisse(f[0] * 40, f[1] * 40); } else if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); if (!ev.repeat && v.ok) v.ok(); } else if (ev.key === '+' || ev.key === '=') v.zoom(1.4); else if (ev.key === '-') v.zoom(1 / 1.4); else return; sale = true;
    });
    // remettre à zéro entre deux actes
    v.neuve = function () { ['dessous', 'dessus', 'bas', 'bouge', 'haut', 'annule', 'survol', 'sort', 'fleche', 'ok', 'vit', 'bord'].forEach(function (k) { v[k] = null; }); doigts = {}; pince = null; seul = null; pointe = null; but = null; v.miroir = 1; v.zmax = 7; v.z = 1; sale = true; };
    v.repos = function () { return !but && !seul; };
    try { new ResizeObserver(function () { sale = true; }).observe(boite); } catch (e) { window.addEventListener('resize', function () { sale = true; }); }
    v.taille(); requestAnimationFrame(tourne); return v;
  };
  /* Un trait passé par quelques points, arrondi (Catmull et Rom), en petits pas réguliers. */
  window.Vue.lisse = function (p) {
    var l = [], i, k; for (i = 0; i < p.length - 1; i++) { var a = p[i - 1] || p[i], b = p[i], d = p[i + 1], e = p[i + 2] || d, n = Math.max(2, Math.round(Math.hypot(d[0] - b[0], d[1] - b[1]) / 8)); for (k = 0; k < n; k++) { var t = k / n, u = t * t, w = u * t; l.push([0, 1].map(function (j) { return 0.5 * (2 * b[j] + (d[j] - a[j]) * t + (2 * a[j] - 5 * b[j] + 4 * d[j] - e[j]) * u + (3 * b[j] - a[j] - 3 * d[j] + e[j]) * w); })); } }
    l.push(p[p.length - 1]); return l;
  };
})();
