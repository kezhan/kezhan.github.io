/* Le dessin en volume, sans bibliothèque : chaque particule est une boule peinte une fois, posée à sa place par une perspective, de la plus lointaine à la plus proche.
 * Quelques centaines de boules : fluide sur une vieille tablette, et rien à télécharger. Deux façons de voir un cristal : ses particules (« loupe »), ou ses faces, comme en vrai. */
window.Vue = (function () {
  'use strict';
  var V = {}, boules = {}, TEINTES = {
    na: ['#e6dcff', '#9b7bff', '#4a2fa8'], cl: ['#d9fff0', '#2fd0a2', '#0b6f5c'], sucre: ['#fff3d6', '#ffb648', '#a8560c'], eau: ['#e3f6ff', '#4db4f5', '#125a9c'], carbone: ['#dfe6f2', '#7886a0', '#28304a'], neuf: ['#fffbe0', '#ffe066', '#c98a00'], fantome: ['rgba(255,255,255,.55)', 'rgba(255,240,170,.22)', 'rgba(255,240,170,.5)']
  };
  function boule(t, sombre) {      // la boule peinte : lumière en haut à gauche ; « sombre » : de 0 (devant) à 4 (loin)
    var q = t + sombre; if (boules[q]) return boules[q]; var c = document.createElement('canvas'), g, x, k = TEINTES[t]; c.width = c.height = 96; g = c.getContext('2d');
    x = g.createRadialGradient(34, 30, 3, 48, 48, 46); x.addColorStop(0, k[0]); x.addColorStop(0.42, k[1]); x.addColorStop(1, k[2]); g.fillStyle = x; g.beginPath(); g.arc(48, 48, 46, 0, 7); g.fill();
    if (t !== 'fantome') { x = g.createRadialGradient(58, 78, 2, 58, 78, 40); x.addColorStop(0, 'rgba(255,255,255,.28)'); x.addColorStop(1, 'rgba(255,255,255,0)'); g.fillStyle = x; g.beginPath(); g.arc(48, 48, 45, 0, 7); g.fill(); g.fillStyle = 'rgba(255,255,255,.85)'; g.beginPath(); g.ellipse(33, 27, 9, 6, -0.7, 0, 7); g.fill(); }
    if (sombre) { g.globalCompositeOperation = 'source-atop'; g.fillStyle = 'rgba(16,22,64,' + sombre * 0.1 + ')'; g.fillRect(0, 0, 96, 96); } return boules[q] = c;
  }
  // la caméra : tour et hauteur du regard, distance, point regardé ; x0, y0 : le milieu de l'image ; e : la taille
  V.camera = function (o) {
    var cy = Math.cos(o.tour), sy = Math.sin(o.tour), cx = Math.cos(o.haut), sx = Math.sin(o.haut), d = o.loin || 40;
    return function (x, y, z) { x -= o.cx || 0; y -= o.cy || 0; z -= o.cz || 0; var a = x * cy + z * sy, b = -x * sy + z * cy, u = y * cx - b * sx, w = y * sx + b * cx, k = o.e * d / (d - w); return [o.x0 + a * k, o.y0 - u * k, w, k]; };
  };
  V.boules = function (g, cam, l, prof) {      // l : [x, y, z, teinte, rayon]
    var i, p, r, n = l.length, t = new Array(n); for (i = 0; i < n; i++) { p = cam(l[i][0], l[i][1], l[i][2]); p.push(l[i]); t[i] = p; } t.sort(function (a, b) { return a[2] - b[2]; });
    for (i = 0; i < n; i++) { p = t[i]; r = p[4][4] * p[3]; g.drawImage(boule(p[4][3], Math.max(0, Math.min(4, Math.round((1 - (p[2] + prof) / (2 * prof)) * 4)))), p[0] - r, p[1] - r, 2 * r, 2 * r); }
  };
  V.cristalLoin = function (g, cam, sim) {      // les faces du cristal, comme on le verrait de loin
    var F = [], sucre = sim.matiere === 'sucre', B = window.Simulation.RESEAUX[sim.matiere], D = [[1, 0, 0], [-1, 0, 0], [0, 1, 0], [0, -1, 0], [0, 0, 1], [0, 0, -1]], T = [[1, 2], [2, 1], [2, 0], [0, 2], [0, 1], [1, 0]];
    sim.cristaux.forEach(function (c) {
      var u = Math.cos(c.tour), v = Math.sin(c.tour);
      c.cases.forEach(function (x) {
        if (x.v > 5 || x.t < 0.6) return; D.forEach(function (d, n) {
          var i = x.i + d[0], j = x.j + d[1], k = x.k + d[2]; if (c.cases.has((i + 40) * 10000 + (j + 40) * 100 + k + 40)) return;
          var a = B[T[n][0]], b = B[T[n][1]], m = B[n >> 1], s = n % 2 ? -0.5 : 0.5, q = [], z = 0, w; [[-0.5, -0.5], [0.5, -0.5], [0.5, 0.5], [-0.5, 0.5]].forEach(function (e) {
            var X = m[0] * s + a[0] * e[0] + b[0] * e[1], Y = m[1] * s + a[1] * e[0] + b[1] * e[1], Z = m[2] * s + a[2] * e[0] + b[2] * e[1]; w = cam(x.p[0] + X * u + Z * v, x.p[1] + Y, x.p[2] - X * v + Z * u); q.push(w); z += w[2]; });
          if ((q[1][0] - q[0][0]) * (q[2][1] - q[0][1]) - (q[1][1] - q[0][1]) * (q[2][0] - q[0][0]) >= 0) return;
          var nx = d[0] * u + d[2] * v, nz = -d[0] * v + d[2] * u, l = 0.5 + 0.34 * d[1] + 0.2 * nz - 0.2 * nx; F.push([z / 4, q, l]);
        });
      });
    });
    F.sort(function (a, b) { return a[0] - b[0]; }); g.lineJoin = 'round'; g.lineWidth = 0.8;
    F.forEach(function (f) { var l = f[2], a = sucre ? [255, 214 + 30 * l, 140 + 100 * l] : [175 + 78 * l, 205 + 48 * l, 238 + 17 * l], s = 0.62 + 0.42 * l; g.fillStyle = g.strokeStyle = 'rgb(' + a.map(function (x) { return Math.min(255, Math.round(x * s)); }) + ')'; g.beginPath(); f[1].forEach(function (p, i) { if (i) g.lineTo(p[0], p[1]); else g.moveTo(p[0], p[1]); }); g.closePath(); g.fill(); g.stroke(); });
  };

  function anneau(g, cam, y, R) { var a = cam(-R, y, 0), n = 48, i, p; g.beginPath(); for (i = 0; i <= n; i++) { p = cam(Math.cos(i / n * 6.2832) * R, y, Math.sin(i / n * 6.2832) * R); if (i) g.lineTo(p[0], p[1]); else g.moveTo(p[0], p[1]); } g.closePath(); return a; }
  function corps(g, bas, haut, x, l) { g.beginPath(); g.moveTo(x - l, haut[1]); g.lineTo(x - l, bas[1]); g.ellipse(x, bas[1], l, l * V.APLATI, 0, Math.PI, 0, true); g.lineTo(x + l, haut[1]); g.ellipse(x, haut[1], l, l * V.APLATI, 0, 0, Math.PI, false); g.closePath(); }
  /* un verre entier dans le cadre r = [x, y, l, h] */
  V.verre = function (g, r, sim, o) {
    var S = window.Simulation, R = S.RAYON, H = S.HAUT + 2.6, haut = 0.3, e = Math.min(r[2] / (2 * R + 4.4), r[3] / (H + 5.6)), x0 = r[0] + r[2] / 2, y0 = r[1] + r[3] * 0.52 + 0.2 * e, cam = V.camera({ tour: o.tour, haut: haut, loin: 46, cy: H / 2 - 0.4, x0: x0, y0: y0, e: e }), niv = Math.max(0.3, sim.niveau()), sucre = sim.matiere === 'sucre', b = cam(0, -0.55, 0), n = cam(0, niv, 0), t = cam(0, H, 0), l = (R + 0.95) * b[3], i, d, x; V.APLATI = Math.sin(haut) * 1.12;
    // l'ombre et la lueur : bleue au frais, orange au chaud
    var lueur = { frais: '90,190,255', couverture: '255,190,110', tiede: '255,205,110', table: '255,205,110', chaud: '255,120,50', frigo: '90,190,255' }[sim.chaleur]; x = g.createRadialGradient(x0, b[1], l * 0.2, x0, b[1], l * 1.55); x.addColorStop(0, 'rgba(' + lueur + ',.62)'); x.addColorStop(1, 'rgba(' + lueur + ',0)'); g.save(); g.translate(0, b[1] * 0.62); g.scale(1, 0.38); g.fillStyle = x; g.beginPath(); g.arc(x0, b[1], l * 1.55, 0, 7); g.fill(); g.restore();
    corps(g, b, t, x0, l); g.fillStyle = 'rgba(180,220,255,.07)'; g.fill();
    // l'eau, puis sa surface
    corps(g, b, n, x0, l * 0.97); x = g.createLinearGradient(x0 - l, 0, x0 + l, 0); d = sucre ? ['rgba(214,140,50,.5)', 'rgba(255,205,120,.2)', 'rgba(190,110,40,.52)'] : ['rgba(40,120,205,.6)', 'rgba(110,200,255,.24)', 'rgba(30,96,190,.62)']; x.addColorStop(0, d[0]); x.addColorStop(0.45, d[1]); x.addColorStop(1, d[2]); g.fillStyle = x; g.fill();
    g.fillStyle = sucre ? 'rgba(255,226,170,.28)' : 'rgba(170,228,255,.26)'; g.beginPath(); g.ellipse(x0, n[1], l * 0.97, l * V.APLATI, 0, 0, 7); g.fill(); g.strokeStyle = 'rgba(235,250,255,.7)'; g.lineWidth = 1.5; g.stroke();
    // le fil du germe
    var pr = sim.cristaux.filter(function (c) { return !c.sol; })[0]; if (pr) { d = cam(0, H + 1.2, 0); i = cam(pr.x, pr.y, pr.z); g.strokeStyle = 'rgba(255,240,210,.85)'; g.lineWidth = Math.max(1.2, 0.1 * e); g.beginPath(); g.moveTo(d[0], d[1]); g.lineTo(i[0], i[1]); g.stroke(); g.strokeStyle = '#c98a4a'; g.lineCap = 'round'; g.lineWidth = Math.max(4, 0.42 * e); g.beginPath(); g.moveTo(x0 - l * 1.12, d[1]); g.lineTo(x0 + l * 1.12, d[1]); g.stroke(); g.lineCap = 'butt'; }
    if (o.loin) V.cristalLoin(g, cam, sim);
    else {
      var L = [], tx = sucre ? ['sucre', 'sucre'] : ['na', 'cl'], ra = sucre ? [0.52, 0.52] : [0.46, 0.55];
      sim.libres.forEach(function (f) { L.push([f.x, f.y, f.z, tx[f.s], ra[f.s] * 0.72]); });
      sim.cristaux.forEach(function (c) { c.cases.forEach(function (q) { if (q.v > 5 && q.t >= 1) return; if (q.t < 1 && q.de) { var k = q.t * q.t * (3 - 2 * q.t); L.push([q.de[0] + (q.p[0] - q.de[0]) * k, q.de[1] + (q.p[1] - q.de[1]) * k, q.de[2] + (q.p[2] - q.de[2]) * k, 'neuf', ra[q.s] * (0.72 + 0.28 * k)]); } else L.push([q.p[0], q.p[1], q.p[2], tx[q.s], ra[q.s]]); }); });
      V.boules(g, cam, L, R);
    }
    // la vapeur : plus il fait chaud, plus il en part
    if (o.vapeur) { d = { frais: 2, tiede: 5, chaud: 11 }[sim.chaleur] || 0; for (i = 0; i < d; i++) { var a = (o.t * 0.22 + i / d) % 1, X = x0 + Math.sin(i * 2.4) * l * 0.62 + Math.sin(o.t * 1.3 + i) * 5, Y = n[1] - a * (n[1] - r[1]) * 0.9; g.fillStyle = 'rgba(225,244,255,' + 0.26 * Math.sin(a * 3.14) + ')'; g.beginPath(); g.arc(X, Y, (0.35 + a * 0.75) * e, 0, 7); g.fill(); } }
    // le verre, devant
    g.strokeStyle = 'rgba(225,240,255,.6)'; g.lineWidth = Math.max(1.5, 0.16 * e); g.beginPath(); g.moveTo(x0 - l, t[1]); g.lineTo(x0 - l, b[1]); g.ellipse(x0, b[1], l, l * V.APLATI, 0, Math.PI, 0, true); g.lineTo(x0 + l, t[1]); g.stroke(); g.beginPath(); g.ellipse(x0, t[1], l, l * V.APLATI, 0, 0, 7); g.stroke();
    g.fillStyle = 'rgba(255,255,255,.2)'; g.beginPath(); g.roundRect ? g.roundRect(x0 - l * 0.86, t[1] + l * 0.3, l * 0.1, (b[1] - t[1]) * 0.76, 9) : g.rect(x0 - l * 0.86, t[1] + l * 0.3, l * 0.1, (b[1] - t[1]) * 0.76); g.fill(); g.fillStyle = 'rgba(255,255,255,.1)'; g.fillRect(x0 + l * 0.72, t[1] + l * 0.34, l * 0.05, (b[1] - t[1]) * 0.7);
  };
  /* un assemblage : des boules et des traits entre elles (les rangements vus de tout près) */
  V.assemblage = function (g, r, A, o) {
    var e = Math.min(r[2], r[3]) / (A.large || 8), cam = V.camera({ tour: o.tour, haut: o.haut === undefined ? 0.42 : o.haut, loin: 26, cx: A.c ? A.c[0] : 0, cy: A.c ? A.c[1] : 0, cz: A.c ? A.c[2] : 0, x0: r[0] + r[2] / 2, y0: r[1] + r[3] / 2, e: e });
    g.lineCap = 'round'; (A.liens || []).forEach(function (l) { var a = cam.apply(null, l[0]), b = cam.apply(null, l[1]); g.strokeStyle = l[2] || 'rgba(190,205,235,.75)'; g.lineWidth = Math.max(1.5, 0.13 * a[3]); g.beginPath(); g.moveTo(a[0], a[1]); g.lineTo(b[0], b[1]); g.stroke(); }); g.lineCap = 'butt';
    V.boules(g, cam, A.boules, A.prof || 4); return cam;
  };

  /* ---------- les rangements du bout du chemin ---------- */
  V.diamant = function () {      // chaque atome de carbone en tient quatre autres
    var b = [], l = [], i, j, k, n = 2, h = 1.6; for (i = 0; i <= 2 * n; i++) for (j = 0; j <= 2 * n; j++) for (k = 0; k <= 2 * n; k++) if ((i + j + k) % 2 === 0) { b.push([i * h, j * h, k * h]); if (i < 2 * n && j < 2 * n && k < 2 * n && (i % 2 + j % 2 + k % 2 === 0 || i % 2 + j % 2 + k % 2 === 2)) b.push([(i + 0.5) * h, (j + 0.5) * h, (k + 0.5) * h]); }
    b.forEach(function (p, x) { for (var y = x + 1; y < b.length; y++) { var d = Math.hypot(p[0] - b[y][0], p[1] - b[y][1], p[2] - b[y][2]); if (d < h * 0.9) l.push([p, b[y]]); } });
    b = b.filter(function (p) { return l.some(function (q) { return q[0] === p || q[1] === p; }); }); return { boules: b.map(function (p) { return p.concat('carbone', 0.42); }), liens: l, c: [n * h, n * h, n * h], large: 11, prof: 5 };
  };
  V.graphite = function (glisse) {      // des feuilles ; dans une feuille, chacun en tient trois autres
    var b = [], l = [], f, i, j, q = Math.sqrt(3); for (f = 0; f < 3; f++) { var ici = [], dx = (f - 1) * glisse * 1.2 + (f % 2 ? 1.1 : 0); for (i = -2; i <= 2; i++) for (j = -1; j <= 1; j++) [[0, 0], [1, 0]].forEach(function (a) { ici.push([(i * 1.5 + a[0] * 1 - 0.5) * 1.1 + dx, (f - 1) * 2.7, (j * q + (i & 1) * q / 2) * 1.1]); }); ici.forEach(function (p, x) { b.push(p.concat('carbone', 0.42)); for (var y = x + 1; y < ici.length; y++) if (Math.hypot(p[0] - ici[y][0], p[2] - ici[y][2]) < 1.2) l.push([p, ici[y]]); }); }
    return { boules: b, liens: l, c: [0, 0, 0], large: 13, prof: 5 };
  };
  V.batonnets = function (g, r, leve) {      // un point d'un écran : de bas en haut, les bâtonnets tournent d'un quart de tour ; avec le courant, ils se redressent
    var e = Math.min(r[2] / 11.5, r[3] / 11.5), cam = V.camera({ tour: 0.6, haut: 0.35, loin: 26, x0: r[0] + r[2] / 2, y0: r[1] + r[3] / 2, e: e }), l = [], y, x; for (y = 0; y < 6; y++) for (x = -1; x <= 1; x++) { var a = y / 5 * 1.5708, u = leve * (y > 0 && y < 5 ? 1.45 : 0.25), c = [x * 2.3, (y - 2.5) * 1.15, 0], d = [Math.cos(a) * Math.cos(u) * 0.95, Math.sin(u) * 0.62, Math.sin(a) * Math.cos(u) * 0.95]; l.push([c[2] + d[2], c, d]); }
    var pl = function (Y, c) { g.beginPath(); [[-4, -1.9], [4, -1.9], [4, 1.9], [-4, 1.9]].forEach(function (p, i) { var q = cam(p[0], Y, p[1]); if (i) g.lineTo(q[0], q[1]); else g.moveTo(q[0], q[1]); }); g.closePath(); g.fillStyle = c; g.fill(); }; pl(-4, 'rgba(255,240,160,.85)'); g.lineCap = 'round';
    l.sort(function (a, b) { return a[1][1] - b[1][1]; }); l.forEach(function (q) { var a = cam(q[1][0] - q[2][0], q[1][1] - q[2][1], q[1][2] - q[2][2]), b = cam(q[1][0] + q[2][0], q[1][1] + q[2][1], q[1][2] + q[2][2]); [['#12507c', 0.52], ['#58c4f5', 0.4], ['#d8f4ff', 0.12]].forEach(function (s) { g.strokeStyle = s[0]; g.lineWidth = s[1] * a[3]; g.beginPath(); g.moveTo(a[0], a[1]); g.lineTo(b[0], b[1]); g.stroke(); }); }); g.lineCap = 'butt';
    pl(4, 'rgba(' + [255, 240, 160].map(function (v) { return Math.round(v * (1 - leve) + 14 * leve); }) + ',.9)');
  };

  /* ---------- le flocon : un vrai petit modèle (Reiter, 2005). Une grille d'hexagones ; la glace s'étend là où il y a assez de vapeur. ---------- */
  V.Flocon = function (fond, ajout) {
    var n = this.n = 91, i; this.v = new Float32Array(n * n).fill(fond); this.fond = fond; this.ajout = ajout; this.m = n >> 1; this.v[this.m * n + this.m] = 1; this.pas = 0; this.bout = 0; i = document.createElement('canvas'); i.width = i.height = 460; this.toile = i;
  };
  V.Flocon.prototype.avance = function () {
    var n = this.n, v = this.v, R = new Uint8Array(n * n), d = new Float32Array(n * n), s = new Float32Array(n * n), x, y, q, k, D = [1, -1, n, -n, n - 1, -n + 1];
    for (y = 1; y < n - 1; y++) for (x = 1; x < n - 1; x++) { q = y * n + x; if (v[q] >= 1) { R[q] = 1; for (k = 0; k < 6; k++) R[q + D[k]] = 1; } }
    for (q = 0; q < n * n; q++) if (R[q]) s[q] = v[q] + this.ajout; else d[q] = v[q];
    for (y = 1; y < n - 1; y++) for (x = 1; x < n - 1; x++) { q = y * n + x; var m = 0; for (k = 0; k < 6; k++) m += d[q + D[k]]; v[q] = s[q] + d[q] + 0.5 * (m / 6 - d[q]); if (v[q] >= 1) this.bout = Math.max(this.bout, Math.max(Math.abs(x - this.m), Math.abs(y - this.m), Math.abs(x + y - 2 * this.m))); }
    for (x = 0; x < n; x++) v[x] = v[(n - 1) * n + x] = v[x * n] = v[x * n + n - 1] = this.fond; this.pas++; return this.bout < this.m - 7;
  };
  V.Flocon.prototype.peindre = function () {
    var g = this.toile.getContext('2d'), n = this.n, T = 460, e = T / n / 0.98, x, y, q, a, X, Y, k; g.clearRect(0, 0, T, T);
    for (y = 1; y < n - 1; y++) for (x = 1; x < n - 1; x++) { q = this.v[y * n + x]; if (q < 1) continue; X = T / 2 + (x - this.m + (y - this.m) / 2) * e; Y = T / 2 + (y - this.m) * e * 0.866; a = Math.min(1, (q - 1) * 0.8); g.fillStyle = 'rgb(' + [150 + 105 * a, 208 + 47 * a, 250 + 5 * a].map(Math.round) + ')'; g.beginPath(); for (k = 0; k < 6; k++) g.lineTo(X + Math.sin(k * 1.0472) * e * 0.62, Y + Math.cos(k * 1.0472) * e * 0.62); g.fill(); }
    return this.toile;
  };
  return V;
})();
