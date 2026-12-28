/* Le corps des acteurs et des danseurs : un squelette en trois dimensions, dessiné à plat. Il tourne vraiment, il plie vraiment les genoux, et la caméra peut le regarder d'en haut ou d'en bas.
 * Corps.camera({ x, y, z, vx, vy, vz, f, L, H, cy }) : l'œil, le point regardé, la focale (en hauteurs d'image), la taille de l'image. cam.p([x, y, z]) rend { x, y, s (pixels par mètre), z (distance) }.
 * Corps.pose(changements) : une pose. Tout est en mètres, dans le repère du personnage : x vers la droite de l'image quand il est de face, y vers le haut, z vers nous.
 *   px py pz : le bassin ; lx lz : le buste penché de côté, en avant ; st pt : épaules et bassin tournés ; hy hp hr : la tête tourne, se baisse, se penche ;
 *   mg md : les mains, depuis la base du cou ; cg cd : vers où pointe le coude ; kg kd : vers où pointe le genou ; dg dd : la main ouverte (1) ou fermée (0) ; fg fd : les pieds au sol ; sg sd : la pointe baissée ; og od : le pied tourné dehors ;
 *   jr jx jz jt : la jupe s'ouvre, traîne, tourne en retard. g : côté gauche de l'image ; d : côté droit.
 * Corps.dessine(ctx, cam, { x, z, tour, e (échelle), pose, habit, mine }) ; Corps.groupe(ctx, cam, liste) : plusieurs personnes, chacune devant ou derrière l'autre. */
(function (R) {
  'use strict';
  var PI = Math.PI, C = {}, sin = Math.sin, cos = Math.cos, max = Math.max, min = Math.min, hyp = Math.hypot;
  function add(a, b, k) { k = k === undefined ? 1 : k; return [a[0] + b[0] * k, a[1] + b[1] * k, a[2] + b[2] * k]; }
  function sub(a, b) { return [a[0] - b[0], a[1] - b[1], a[2] - b[2]]; } function dot(a, b) { return a[0] * b[0] + a[1] * b[1] + a[2] * b[2]; }
  function vec(a, b) { return [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]]; } function un(a) { var n = hyp(a[0], a[1], a[2]) || 1; return [a[0] / n, a[1] / n, a[2] / n]; }
  function mix(a, b, t) { return a + (b - a) * t; } function mix3(a, b, t) { return [mix(a[0], b[0], t), mix(a[1], b[1], t), mix(a[2], b[2], t)]; }
  C.add = add; C.mix3 = mix3;

  /* ---------- la caméra ---------- */
  C.camera = function (o) {
    var pos = [o.x || 0, o.y, o.z], d = un(sub([o.vx || 0, o.vy, o.vz || 0], pos)), r = un(vec(d, [0, 1, 0])), u = vec(r, d), k = o.f * o.H, cx = o.L * (o.cx === undefined ? 0.5 : o.cx), cy = o.H * (o.cy === undefined ? 0.5 : o.cy), c = { pos: pos, d: d, r: r, u: u, L: o.L, H: o.H };
    c.p = function (q) { var v = sub(q, pos), z = max(0.05, dot(d, v)), s = k / z; return { x: cx + dot(r, v) * s, y: cy - dot(u, v) * s, s: s, z: z }; };
    c.loin = function (q) { return dot(d, sub(q, pos)); }; c.vers = function (q) { return un(sub(pos, q)); }; return c;
  };

  /* ---------- le squelette ---------- */
  var T = C.T = { cuisse: 0.38, tibia: 0.37, bras: 0.245, avant: 0.225, buste: 0.43, epaule: 0.14, hanche: 0.08, tete: 0.15, cou: 0.055, bassin: 0.775 };
  var REPOS = { px: 0, py: 0, pz: 0, lx: 0, lz: 0, st: 0, pt: 0, hy: 0, hp: 0, hr: 0, mg: [-0.23, -0.43, 0.06], md: [0.23, -0.43, 0.06], cg: null, cd: null, kg: null, kd: null, dg: 0.45, dd: 0.45, fg: [-0.095, 0, 0], fd: [0.095, 0, 0], sg: 0, sd: 0, og: 0.25, od: 0.25, jr: 1, jx: 0, jz: 0, jt: 0 };
  C.pose = function (o, base) { var p = {}, k, b = base || REPOS; for (k in REPOS) p[k] = o && o[k] !== undefined ? o[k] : b[k]; return p; };
  C.melange = function (a, b, t) { var p = {}, k; for (k in REPOS) p[k] = a[k] === null || b[k] === null ? (t < 0.5 ? a[k] : b[k]) : Array.isArray(a[k]) ? mix3(a[k], b[k], t) : mix(a[k], b[k], t); return p; };
  C.doux = function (t) { t = max(0, min(1, t)); return t * t * (3 - 2 * t); };
  function plie(A, B, l1, l2, pole) { var v = sub(B, A), n = hyp(v[0], v[1], v[2]) || 1e-6, d = max(Math.abs(l1 - l2) + 0.01, min(l1 + l2 - 0.002, n)), e = [v[0] / n, v[1] / n, v[2] / n], a = (l1 * l1 - l2 * l2 + d * d) / (2 * d), h = Math.sqrt(max(0, l1 * l1 - a * a)), q = un(add(pole, e, -dot(pole, e))); return { m: add(add(A, e, a), q, h), b: add(A, e, d) }; }
  C.squelette = function (f) {
    var p = f.pose || REPOS, e = f.e || 1, ct = cos(f.tour || 0), si = sin(f.tour || 0), S = {}, t = f.taille || T;
    var bas = [p.px, t.bassin + p.py, p.pz], axe = un([sin(p.lx), cos(p.lx) * cos(p.lz), sin(p.lz)]), cou = add(bas, axe, t.buste), ep = [cos(p.st), -p.lx * 0.6, -sin(p.st)], ha = [cos(p.pt), 0, -sin(p.pt)];
    S.bas = bas; S.cou = cou; S.axe = axe; S.ep = ep; S.ha = ha; S.taille = add(bas, axe, t.buste * 0.36); S.poitrine = add(bas, axe, t.buste * 0.8);
    ['g', 'd'].forEach(function (c) {
      var s = c === 'g' ? -1 : 1, E = add(add(cou, ep, s * t.epaule), axe, -0.058), M = add(cou, p['m' + c]), b = plie(E, M, t.bras, t.avant, p['c' + c] || [s * 0.55, -0.75, -0.45]), H = add(bas, ha, s * t.hanche), P = p['f' + c], J = plie(H, [P[0], P[1] + 0.055, P[2]], t.cuisse, t.tibia, p['k' + c] || [s * 0.22, 0, 1]);
      S['E' + c] = E; S['C' + c] = b.m; S['M' + c] = b.b; S['H' + c] = H; S['G' + c] = J.m; S['P' + c] = J.b; var o = s * p['o' + c], q = p['s' + c]; S['O' + c] = add(J.b, [sin(o) * cos(q) * 0.13, -sin(q) * 0.13 - 0.03, cos(o) * cos(q) * 0.13]);
    });
    var hy = p.hy + p.st * 0.4, F = [sin(hy) * cos(p.hp), -sin(p.hp), cos(hy) * cos(p.hp)], D = un(vec([0, 1, 0], F)), U = vec(F, D); D = un(add(add([0, 0, 0], D, cos(p.hr)), U, sin(p.hr))); U = vec(F, D); S.tete = add(add(cou, axe, t.cou), U, t.tete * 0.95); S.F = F; S.D = D; S.U = U;
    function monde(q) { return [(q[0] * ct + q[2] * si) * e + (f.x || 0), q[1] * e + (f.y || 0), (-q[0] * si + q[2] * ct) * e + (f.z || 0)]; } function tourne(q) { return [q[0] * ct + q[2] * si, q[1], -q[0] * si + q[2] * ct]; }
    ['bas', 'cou', 'taille', 'poitrine', 'Eg', 'Ed', 'Cg', 'Cd', 'Mg', 'Md', 'Hg', 'Hd', 'Gg', 'Gd', 'Pg', 'Pd', 'Og', 'Od', 'tete'].forEach(function (k) { S[k] = monde(S[k]); }); ['axe', 'ep', 'ha', 'F', 'D', 'U'].forEach(function (k) { S[k] = tourne(S[k]); }); S.av = [si, 0, ct]; S.e = e; S.t = t; S.p = p; return S;
  };

  /* ---------- les couleurs ---------- */
  var gc = {}; function rgb(h) { return gc[h] || (gc[h] = [parseInt(h.slice(1, 3), 16), parseInt(h.slice(3, 5), 16), parseInt(h.slice(5, 7), 16)]); }
  var gt = {}; function ton(h, k) { var q = h + (k * 50 | 0); if (gt[q]) return gt[q]; var c = rgb(h), v = k < 0 ? [28, 12, 40] : [255, 246, 226], a = Math.abs(k); return gt[q] = 'rgb(' + c.map(function (x, i) { return Math.round(x + (v[i] - x) * a); }).join(',') + ')'; } C.ton = ton;

  /* ---------- les formes ---------- */
  function membre(g, a, b, ra, rb, col, trait) {      // un bras, une jambe : un tube qui s'affine, plus sombre d'un côté
    var dx = b.x - a.x, dy = b.y - a.y, d = hyp(dx, dy) || 0.01, an = Math.atan2(dy, dx), nx = -dy / d, ny = dx / d; if (ny > 0 || (ny === 0 && nx > 0)) { nx = -nx; ny = -ny; } if (nx > 0.5) { nx = -nx; ny = -ny; } var r = max(ra, rb), mx = (a.x + b.x) / 2, my = (a.y + b.y) / 2;
    g.beginPath(); g.arc(a.x, a.y, ra, an + PI / 2, an + PI * 1.5); g.arc(b.x, b.y, rb, an - PI / 2, an + PI / 2); g.closePath(); var q = g.createLinearGradient(mx + nx * r, my + ny * r, mx - nx * r, my - ny * r); q.addColorStop(0, ton(col, 0.14)); q.addColorStop(0.45, col); q.addColorStop(1, ton(col, -0.26)); g.fillStyle = q; g.fill(); if (trait !== 0) { g.strokeStyle = ton(col, -0.42); g.lineWidth = max(0.6, r * 0.1); g.stroke(); }
  }
  // plusieurs tubes qui se suivent, sans trait à l'articulation : [[point, rayon], …]
  function chaine(g, l, col) { var i, n = l.length - 1; function tube(a, b, ra, rb) { var an = Math.atan2(b.y - a.y, b.x - a.x); g.beginPath(); g.arc(a.x, a.y, ra, an + PI / 2, an + PI * 1.5); g.arc(b.x, b.y, rb, an - PI / 2, an + PI / 2); g.closePath(); } g.strokeStyle = ton(col, -0.42); g.lineWidth = max(1, l[0][1] * 0.2); for (i = 0; i < n; i++) { tube(l[i][0], l[i + 1][0], l[i][1], l[i + 1][1]); g.stroke(); } for (i = n - 1; i >= 0; i--) membre(g, l[i][0], l[i + 1][0], l[i][1], l[i + 1][1], col, 0); }
  function enveloppe(l) { l = l.slice().sort(function (a, b) { return a.x - b.x || a.y - b.y; }); var h = [], i, t; function c(o, a, b) { return (a.x - o.x) * (b.y - o.y) - (a.y - o.y) * (b.x - o.x); } for (i = 0; i < l.length; i++) { while (h.length > 1 && c(h[h.length - 2], h[h.length - 1], l[i]) <= 0) h.pop(); h.push(l[i]); } t = h.length + 1; for (i = l.length - 2; i >= 0; i--) { while (h.length >= t && c(h[h.length - 2], h[h.length - 1], l[i]) <= 0) h.pop(); h.push(l[i]); } h.pop(); return h; }
  function chemin(g, l) { g.beginPath(); l.forEach(function (p, i) { g[i ? 'lineTo' : 'moveTo'](p.x, p.y); }); g.closePath(); }
  function lisse(g, l) { var n = l.length; g.beginPath(); for (var i = 0; i < n; i++) { var a = l[i], b = l[(i + 1) % n], m = [(a.x + b.x) / 2, (a.y + b.y) / 2]; if (!i) { var z = l[n - 1]; g.moveTo((z.x + a.x) / 2, (z.y + a.y) / 2); } g.quadraticCurveTo(a.x, a.y, m[0], m[1]); } g.closePath(); }
  C.membre = membre; C.enveloppe = enveloppe; C.chemin = chemin; C.lisse = lisse;
  function anneau(cam, o, X, Y, rx, ry, n) { var l = [], i; for (i = 0; i < (n || 14); i++) { var a = i / (n || 14) * 2 * PI; l.push(cam.p(add(add(o, X, cos(a) * rx), Y, sin(a) * ry))); } return l; } C.anneau = anneau;
  function volume(g, l, col, bord) { var h = enveloppe(l), x0 = 1e9, x1 = -1e9; h.forEach(function (p) { x0 = min(x0, p.x); x1 = max(x1, p.x); }); var q = g.createLinearGradient(x0, 0, x1, 0); q.addColorStop(0, ton(col, 0.12)); q.addColorStop(0.4, col); q.addColorStop(1, ton(col, -0.26)); lisse(g, h); g.fillStyle = q; g.fill(); if (bord !== 0) { g.strokeStyle = ton(col, -0.4); g.lineWidth = bord || max(0.6, (x1 - x0) * 0.012); g.stroke(); } return h; } C.volume = volume;

  /* ---------- la jupe : des panneaux autour du corps ---------- */
  function jupe(g, cam, S, j, moitie) {
    var N = 36, e = S.e, p = S.p, L = j.L, K = j.etages || 4, O = add(S.bas, S.axe, (j.haut || 0.095) * e), X = S.ha, Z = un(vec(X, [0, 1, 0])), rang = [], i, k; if (dot(Z, S.av) < 0) Z = [-Z[0], 0, -Z[2]];
    for (k = 0; k <= K; k++) { var t = k / K, ligne = [], r = mix(j.r0 || 0.108, j.r * p.jr, Math.pow(t, j.forme || 0.85)) * e, y = -L * t * e * (1 - max(0, p.jr - 1.25) * 0.26 * t); for (i = 0; i < N; i++) { var a = i / N * 2 * PI + p.jt * t * t, on = 1 + (j.pli === undefined ? 0.07 : j.pli) * t * (i % 2 ? 1 : -1) + (j.onde || 0) * t * t * sin(a * 3 + p.jt * 3), q = add(add(O, X, cos(a) * r * on), Z, sin(a) * r * on * (j.plat || 0.9)); q = [q[0] + (p.jx * S.ha[0] + p.jz * S.av[0]) * t * t * e, max(0.012, q[1] + y + (j.leve ? j.leve(a, t, p) * e : 0)), q[2] + (p.jx * S.ha[2] + p.jz * S.av[2]) * t * t * e]; ligne.push(q); } rang.push(ligne); }
    // les jambes poussent l'étoffe
    if (j.genoux !== 0) ['g', 'd'].forEach(function (c) { var G = S['G' + c], P = S['P' + c]; for (k = 1; k <= K; k++) for (i = 0; i < N; i++) { var q = rang[k][i], m = q[1] > G[1] ? G : mix3(P, G, max(0, min(1, (q[1] - P[1]) / max(0.05, G[1] - P[1])))), dx = m[0] - O[0], dz = m[2] - O[2], n = hyp(dx, dz) || 1, ux = dx / n, uz = dz / n, d = (q[0] - O[0]) * ux + (q[2] - O[2]) * uz, lat = Math.abs((q[0] - O[0]) * uz - (q[2] - O[2]) * ux - 0), veut = n + 0.055 * e; if (d > 0 && lat < 0.13 * e && d < veut) { var f = Math.pow(1 - lat / (0.13 * e), 0.7) * (veut - d) * min(1, k / K * 1.7); q[0] += ux * f; q[2] += uz * f; } } });
    var P2 = rang.map(function (l) { return l.map(function (q) { return cam.p(q); }); }), quads = []; for (k = 0; k < K; k++) for (i = 0; i < N; i++) { var i2 = (i + 1) % N, A = P2[k][i], B = P2[k][i2], D = P2[k + 1][i2], E = P2[k + 1][i], air = (B.x - A.x) * (D.y - A.y) - (B.y - A.y) * (D.x - A.x) + (D.x - A.x) * (E.y - A.y) - (D.y - A.y) * (E.x - A.x); quads.push({ l: [A, B, D, E], z: (A.z + B.z + D.z + E.z) / 4, k: k, i: i, dehors: air < 0 }); }
    quads.filter(function (q) { return moitie === 'dos' ? !q.dehors : q.dehors; }).sort(function (a, b) { return b.z - a.z; }).forEach(function (q) { var c = j.coul(q.k / K, q.i, K), v = q.l, nx = (v[1].x - v[0].x), s = hyp(nx, v[1].y - v[0].y) || 1, ce = cam.p(O), cote = (v[2].x - ce.x) / (j.r * p.jr * e * ce.s + 1), o = moitie === 'dos' ? -0.42 : (q.i % 2 ? 0.05 : -0.09) - max(0, cote) * 0.2 + max(0, -cote) * 0.05; chemin(g, v); g.fillStyle = ton(c, o); g.fill(); g.strokeStyle = g.fillStyle; g.lineWidth = 0.8; g.stroke(); });
    if (moitie !== 'dos' && j.ourlet) { P2[K].forEach(function (a, n) { var b = P2[K][(n + 1) % N], q = quads[(K - 1) * N + n]; if (!q.dehors) return; g.strokeStyle = j.ourlet; g.lineWidth = max(0.8, 0.012 * e * a.s); g.beginPath(); g.moveTo(a.x, a.y); g.lineTo(b.x, b.y); g.stroke(); }); }
    return P2;
  }

  /* ---------- la tête ---------- */
  var MINES = C.MINES = {
    neutre: { so: 0, hs: 0, oe: 1, b: 0.12, o: 0 }, joie: { so: -0.12, hs: 0.05, oe: 0.86, b: 0.95, o: 0.55, j: 1, l: 1.15 }, sourire: { so: -0.06, hs: 0.03, oe: 0.95, b: 0.75, o: 0, j: 1 }, colere: { so: 0.55, hs: -0.09, oe: 0.74, b: -0.65, o: 0.35, dents: 1, l: 1.05 }, peur: { so: -0.5, hs: 0.13, oe: 1.28, b: -0.5, o: 0.42, l: 0.8, pup: 0.72 },
    douceur: { so: -0.2, hs: 0.05, oe: 0.72, b: 0.62, o: 0, j: 1 }, triste: { so: -0.5, hs: 0.02, oe: 0.68, b: -0.7, o: 0, l: 0.85, ry: 0.25 }, surprise: { so: -0.15, hs: 0.2, oe: 1.3, b: 0, o: 0.85, l: 0.55, pup: 0.85 }, secret: { so: 0.12, hs: 0.04, oe: 0.62, b: 0.3, o: 0.12, l: 0.5 }, fier: { so: 0.12, hs: 0.06, oe: 0.7, b: 0.5, o: 0 }, dort: { so: -0.1, hs: 0, oe: 0.02, b: 0.3, o: 0 }
  };
  C.mine = function (m) { return typeof m === 'string' ? MINES[m] || MINES.neutre : m || MINES.neutre; };
  C.melMine = function (a, b, t) { a = C.mine(a); b = C.mine(b); var r = {}; ['so', 'hs', 'oe', 'b', 'o', 'j', 'l', 'rx', 'ry', 'pup'].forEach(function (k) { var d = k === 'l' || k === 'pup' ? 1 : 0; r[k] = mix(a[k] === undefined ? d : a[k], b[k] === undefined ? d : b[k], t); }); r.dents = t > 0.5 ? b.dents : a.dents; return r; };
  function tete(g, cam, S, h, mine, dos) {      // dos : true, seulement les cheveux longs qui passent derrière le cou ; false, tout le reste
    var m = C.mine(mine), Rr = S.t.tete * S.e * (h.tete || 1), O = S.tete, F = S.F, D = S.D, U = S.U, oeil = cam.vers(O), c = cam.p(O), px = c.s * Rr, peau = h.peau;
    function pt(a, e, k) { var ce = cos(e), se = sin(e), lat = ce * sin(a), s = se < 0 ? -se : 0; lat *= 1 - 0.2 * s * s; return add(add(add(O, F, ce * cos(a) * Rr * k * (1 - 0.06 * s)), D, lat * Rr * k), U, se * Rr * 1.07 * k); } C.pt = pt;
    function dir(a, e) { return un(add(add(add([0, 0, 0], F, cos(e) * cos(a)), D, cos(e) * sin(a)), U, sin(e))); }
    function face(a, e, f, k) { var n = dir(a, e), v = dot(n, oeil); if (v < 0.1) return; var P = cam.p(pt(a, e, k || 1)), A = cam.p(pt(a + 0.08, e, k || 1)), B = cam.p(pt(a, e - 0.08, k || 1)); g.save(); g.transform((A.x - P.x) / 0.08, (A.y - P.y) / 0.08, (B.x - P.x) / 0.08, (B.y - P.y) / 0.08, P.x, P.y); f(v); g.restore(); }
    var boule = [], i, j; for (i = 0; i < 18; i++) for (j = -4; j <= 5; j++) { var a = i / 18 * 2 * PI, e = j / 5 * PI / 2; boule.push(cam.p(pt(a, e, 1))); }
    if (h.derriere && dos !== true) h.derriere(g, cam, S, Rr);
    // les cheveux : une calotte autour du visage, du front à la nuque. Ce qui nous tourne le dos passe derrière la tête, ce qui nous regarde passe devant : elle est juste vue d'en haut, d'en bas et de dos
    var calotte = h.cheveux ? coque() : null; if (calotte && dos !== false) { chemins(g, calotte.dos); g.fillStyle = ton(h.cheveux, -0.42); g.fill(); } if (dos === true) return;
    function coque() { var NP = 54, NU = 14, rangs = [], q = { dos: [], face: [] }, fr = h.ligne || 0.92, nu = PI - 0.25 - (h.nuque === undefined ? 0.8 : h.nuque), m = h.masse || 1.07, a, b; for (a = 0; a <= NU; a++) { var l = []; for (b = 0; b < NP; b++) { var ph = b / NP * 2 * PI, c1 = cos(ph), ro = c1 > 0 ? mix(1.32, fr, Math.pow(c1, 1.4)) : mix(1.32, nu, Math.pow(-c1, 0.8)), w = mix(ro, PI - 0.001, a / NU), x = cos(w), y = sin(w) * sin(ph), z = sin(w) * c1; var A0 = Math.atan2(y, x), E0 = Math.asin(max(-1, min(1, z))), kk = mix(1.015, m, min(1, a / 3)), P0 = pt(A0, E0, kk); if (h.carre && z < 0) { var de = min(1, -E0 / 1.06); P0 = add(pt(A0, 0, mix(kk, m, de) * (1 - 0.06 * de)), [0, -1, 0], h.carre * S.e * Math.pow(de, 0.6)); } l.push(cam.p(P0)); } rangs.push(l); }
      for (a = 0; a < NU; a++) for (b = 0; b < NP; b++) { var b2 = (b + 1) % NP, A = rangs[a][b], B = rangs[a][b2], E = rangs[a + 1][b2], G = rangs[a + 1][b]; q[(E.x - A.x) * (G.y - B.y) - (E.y - A.y) * (G.x - B.x) > 0 ? 'dos' : 'face'].push([A, B, E, G]); } return q; }
    // les oreilles
    if (!h.sansOreille) [-1, 1].forEach(function (s) { var n = dir(s * PI / 2, -0.05); if (dot(n, oeil) < -0.35) return; var p = cam.p(pt(s * PI / 2, -0.08, 1.02)); g.fillStyle = ton(peau, -0.1); g.beginPath(); g.ellipse(p.x, p.y, px * 0.16, px * 0.22, 0, 0, 7); g.fill(); g.strokeStyle = ton(peau, -0.35); g.lineWidth = max(0.5, px * 0.025); g.stroke(); if (h.boucle && dot(n, oeil) > -0.2) { g.fillStyle = h.boucle; g.beginPath(); g.arc(p.x, p.y + px * 0.3, px * 0.075, 0, 7); g.fill(); } });
    var env = enveloppe(boule); lisse(g, env); var q = g.createRadialGradient(c.x - px * 0.35, c.y - px * 0.35, px * 0.2, c.x, c.y, px * 1.25); q.addColorStop(0, ton(peau, 0.13)); q.addColorStop(0.6, peau); q.addColorStop(1, ton(peau, -0.24)); g.fillStyle = q; g.fill(); g.strokeStyle = ton(peau, -0.4); g.lineWidth = max(0.6, px * 0.03); g.stroke();
    // le visage
    if (!h.masque || h.demi) {
      face(0, -0.62, function () { bouche(g, m, h); }, 1.0);
      [-1, 1].forEach(function (s) { if (m.j || h.fard) face(s * 0.62, -0.38, function () { g.fillStyle = h.fard || 'rgba(238,92,84,.24)'; g.beginPath(); g.ellipse(0, 0, 0.19, 0.13, 0, 0, 7); g.fill(); }); });
    }
    if (!h.masque) {
      face(0, -0.22, function () { g.strokeStyle = ton(peau, -0.38); g.lineWidth = 0.05; g.lineCap = 'round'; g.beginPath(); g.moveTo(-0.075, 0.05); g.quadraticCurveTo(0, 0.12, 0.075, 0.05); g.stroke(); }, 1.06);
      [-1, 1].forEach(function (s) { face(s * 0.42, 0.02, function () { yeux(g, m, s, h); }); face(s * 0.42, 0.34 + (m.hs || 0) * 1.1, function () { g.rotate(s * (m.so || 0) * -1); g.strokeStyle = ton(h.sourcil || h.cheveux || '#3a2416', -0.2); g.lineWidth = 0.075; g.lineCap = 'round'; g.beginPath(); g.moveTo(-0.17, 0.02); g.quadraticCurveTo(0, -0.06, 0.17, 0.02); g.stroke(); }); });
      if (m.larme) face(0.42, -0.24, function () { g.fillStyle = '#8fd0f5'; g.beginPath(); g.moveTo(0, -0.12); g.quadraticCurveTo(0.09, 0.06, 0, 0.09); g.quadraticCurveTo(-0.09, 0.06, 0, -0.12); g.fill(); });
    }
    if (h.masque) h.masque(g, face, m, px, peau);
    if (h.front) h.front(g, face);
    // les cheveux, tout autour du visage
    if (h.cheveux) {
      chemins(g, calotte.face); q = g.createRadialGradient(c.x - px * 0.4, c.y - px * 0.6, px * 0.1, c.x, c.y - px * 0.2, px * 1.5); q.addColorStop(0, ton(h.cheveux, 0.24)); q.addColorStop(0.5, h.cheveux); q.addColorStop(1, ton(h.cheveux, -0.35)); g.fillStyle = q; g.fill();
    }
    if (h.dessus) h.dessus(g, cam, S, pt, px, face, Rr);
  }
  function chemins(g, l) { g.beginPath(); l.forEach(function (p) { p.forEach(function (q, i) { g[i ? 'lineTo' : 'moveTo'](q.x, q.y); }); g.closePath(); }); }
  function yeux(g, m, s, h) {
    var o = m.oe === undefined ? 1 : m.oe, w = 0.165, H = 0.225 * max(0.04, o); if (o < 0.12) { g.strokeStyle = '#2a1a22'; g.lineWidth = 0.05; g.lineCap = 'round'; g.beginPath(); g.moveTo(-w, 0); g.quadraticCurveTo(0, 0.1, w, 0); g.stroke(); return; }
    g.save(); g.beginPath(); g.ellipse(0, 0, w, H, 0, 0, 7); g.fillStyle = '#fffdf8'; g.fill(); g.clip(); var x = (m.rx || 0) * 0.08, y = (m.ry || 0) * 0.08, k = m.pup || 1; g.fillStyle = h.iris || '#4a2a18'; g.beginPath(); g.ellipse(x, y, 0.112 * k, 0.14 * k, 0, 0, 7); g.fill(); g.fillStyle = '#130a10'; g.beginPath(); g.ellipse(x, y, 0.062 * k, 0.082 * k, 0, 0, 7); g.fill(); g.fillStyle = '#fff'; g.beginPath(); g.arc(x - 0.045, y - 0.06, 0.036, 0, 7); g.fill(); g.restore();
    g.strokeStyle = h.khol || '#2a1a22'; g.lineWidth = h.khol ? 0.065 : 0.045; g.lineCap = 'round'; g.beginPath(); g.ellipse(0, 0, w, H, 0, PI * 1.06, PI * 1.94); g.stroke(); if (h.khol) { g.beginPath(); g.moveTo(s * w * 0.9, -0.03); g.lineTo(s * (w + 0.09), -0.09); g.stroke(); }
  }
  function bouche(g, m, h) {
    var w = 0.21 * (m.l || 1), b = (m.b || 0) * 0.15, o = (m.o || 0) * 0.24; g.lineCap = 'round'; g.lineJoin = 'round'; g.strokeStyle = h.levres ? ton(h.levres, -0.2) : '#7c2f2c'; g.lineWidth = 0.05;
    g.beginPath(); g.moveTo(-w, -b * 0.6); if (o > 0.02) { g.quadraticCurveTo(0, -b * 0.6 + b * 0.7 - o * 0.5, w, -b * 0.6); g.quadraticCurveTo(w * 0.75, b + o * 1.25, 0, b + o * 1.25); g.quadraticCurveTo(-w * 0.75, b + o * 1.25, -w, -b * 0.6); g.save(); g.fillStyle = '#6b1f27'; g.fill(); g.clip(); if (m.dents || m.b > 0.5) { g.fillStyle = '#fffaf0'; g.fillRect(-w, -b * 0.6 - 0.12, w * 2, 0.12 + (m.dents ? 0.09 : 0.075)); } g.fillStyle = '#e0676a'; g.beginPath(); g.ellipse(0, b + o * 1.3, w * 0.6, o * 0.5, 0, 0, 7); g.fill(); g.restore(); g.stroke(); }
    else { if (h.levres) { g.quadraticCurveTo(0, b * 1.6 + 0.05, w, -b * 0.6); g.quadraticCurveTo(0, b * 1.3 - 0.06, -w, -b * 0.6); g.fillStyle = h.levres; g.fill(); g.lineWidth = 0.03; } g.beginPath(); g.moveTo(-w, -b * 0.6); g.quadraticCurveTo(0, b * 1.7, w, -b * 0.6); g.stroke(); }
  }

  /* ---------- une main : une paume, cinq doigts ---------- */
  function main(g, cam, S, c, col, ouvert) {
    var M = S['M' + c], A = S['C' + c], e = S.e, p = cam.p(M), a = cam.p(A), n = hyp(p.x - a.x, p.y - a.y) || 1, ux = (p.x - a.x) / n, uy = (p.y - a.y) / n, r = 0.036 * e * p.s, s = c === 'g' ? -1 : 1, i; if (n < r * 2) { ux = 0; uy = -1; }
    if (ouvert > 0.3) { g.lineCap = 'round'; for (var tour = 0; tour < 2; tour++) for (i = 0; i < 5; i++) { var k = (i - 2) / 2, an = k * 0.62 * ouvert + (i === 0 ? -0.35 * ouvert : 0), dx = ux * cos(an * s) - uy * sin(an * s), dy = ux * sin(an * s) + uy * cos(an * s), l = r * (i === 0 ? 1.45 : 2.25 - Math.abs(k) * 0.4); g.strokeStyle = tour ? col : ton(col, -0.4); g.lineWidth = r * (tour ? 0.5 : 0.72); g.beginPath(); g.moveTo(p.x + ux * r * 0.3, p.y + uy * r * 0.3); g.lineTo(p.x + dx * l, p.y + dy * l); g.stroke(); } }
    g.fillStyle = col; g.strokeStyle = ton(col, -0.4); g.lineWidth = max(0.5, r * 0.13); g.beginPath(); g.ellipse(p.x + ux * r * 0.35, p.y + uy * r * 0.35, r * 1.12, r * 0.9, Math.atan2(uy, ux), 0, 7); g.fill(); if (ouvert <= 0.3) g.stroke();
  }

  /* ---------- le personnage entier ---------- */
  // rend des morceaux [distance, fonction] : on les range du plus loin au plus près
  C.morceaux = function (g, cam, f) {
    var S = C.squelette(f), h = f.habit, e = S.e, l = [], P = function (k) { return cam.p(S[k]); }, milieu = function (a, b) { return (cam.loin(S[a]) + cam.loin(S[b])) / 2; }, corps = cam.loin(S.taille), devant = dot(S.av, cam.vers(S.taille)); function met(z, fn) { l.push([z, fn]); }
    var ampli = h.ample || 1, robe = !!h.jupe, jb = h.jambes || h.peau;
    ['g', 'd'].forEach(function (c) {
      met(robe ? corps + 0.02 + (milieu('G' + c, 'P' + c) - corps) * 0.05 : milieu('H' + c, 'P' + c), function () {
        var H = P('H' + c), G = P('G' + c), A = P('P' + c), O = P('O' + c), k = h.pantalon ? h.large || 1 : 1; var chaussure = h.pieds || h.peau, tal = cam.p(add(S['P' + c], S.av, -0.035 * e)); tal.y += 0.018 * e * A.s;
        membre(g, tal, O, 0.036 * e * A.s, 0.03 * e * O.s, chaussure); if (h.talon) { g.fillStyle = ton(chaussure, -0.3); var th = 0.03 * e * A.s; g.fillRect(tal.x - th * 0.5, tal.y + th * 0.4, th, th * 1.3); } if (h.grelots) { for (var z = 0; z < 4; z++) { var t = z / 3 * 0.3 + 0.04, q = { x: mix(A.x, G.x, t), y: mix(A.y, G.y, t) }, rr = 0.046 * e * A.s; g.fillStyle = '#7a4a1c'; g.fillRect(q.x - rr, q.y - rr * 0.22, rr * 2, rr * 0.44); for (var w = -2; w <= 2; w++) { g.fillStyle = '#f3c545'; g.beginPath(); g.arc(q.x + w * rr * 0.42, q.y, rr * 0.25, 0, 7); g.fill(); g.strokeStyle = '#8a5a12'; g.lineWidth = 0.6; g.stroke(); } } }
        chaine(g, [[H, 0.076 * e * H.s], [G, 0.053 * k * e * G.s], [A, 0.034 * (h.pantalon ? h.bas || 1.25 : 1) * e * A.s]], h.pantalon || jb); if (h.jambe) h.jambe(g, cam, S, c);
      });
      var zb = milieu('C' + c, 'M' + c), bras = function () {
        var E = P('E' + c), K = P('C' + c), M = P('M' + c), r = e * E.s, m = h.manches === undefined ? 0.5 : h.manches, tissu = h.manche || h.haut;
        chaine(g, [[E, 0.043 * r], [K, 0.035 * r], [M, 0.025 * r]], h.peau); main(g, cam, S, c, h.gants || h.peau, S.p['d' + c]); if (h.bracelets) { g.strokeStyle = h.bracelets; g.lineWidth = 0.014 * r; for (var i = 0; i < 3; i++) { var t = 0.78 + i * 0.07, x = mix(K.x, M.x, t), y = mix(K.y, M.y, t), n = hyp(M.x - K.x, M.y - K.y) || 1; g.beginPath(); g.moveTo(x - (M.y - K.y) / n * 0.03 * r, y + (M.x - K.x) / n * 0.03 * r); g.lineTo(x + (M.y - K.y) / n * 0.03 * r, y - (M.x - K.x) / n * 0.03 * r); g.stroke(); } }
        if (m > 0) { var evase = h.evase || 1; if (m > 0.5) { var t2 = (m - 0.5) * 2, B = { x: mix(K.x, M.x, t2), y: mix(K.y, M.y, t2) }; chaine(g, [[E, 0.05 * r], [K, 0.041 * ampli * r], [B, 0.034 * ampli * evase * r]], tissu); if (h.poignet) { g.strokeStyle = h.poignet; g.lineWidth = 0.02 * r; var nn = hyp(B.x - K.x, B.y - K.y) || 1, w = 0.036 * ampli * evase * r; g.beginPath(); g.moveTo(B.x - (B.y - K.y) / nn * w, B.y + (B.x - K.x) / nn * w); g.lineTo(B.x + (B.y - K.y) / nn * w, B.y - (B.x - K.x) / nn * w); g.stroke(); } } var u = min(1, m * 2), A2 = { x: mix(E.x, K.x, u), y: mix(E.y, K.y, u) }; if (m <= 0.5) chaine(g, [[E, 0.05 * r], [A2, 0.047 * evase * ampli * r]], tissu); }
        if (h.bras) h.bras(g, cam, S, c, E, K, M, r);
      }; S['z' + c] = zb; met(zb < corps - 0.03 ? min(zb, corps - 0.13) : zb + 0.03, bras);
    });
    if (robe) { met(corps + 0.2, function () { jupe(g, cam, S, h.jupe, 'dos'); }); met(corps - 0.005, function () { jupe(g, cam, S, h.jupe, 'face'); if (h.jupe.sur) h.jupe.sur(g, cam, S); }); }
    met(corps, function () {
      var X = S.ep, Z = un(vec(X, S.axe)), Xh = S.ha, Zh = un(vec(Xh, S.axe)), t = S.t, col = h.haut, b = add(S.bas, S.axe, -0.03 * e), cr = h.carrure || 1;
      var pt = anneau(cam, S.poitrine, X, Z, 0.142 * cr * e, 0.095 * e), ta = anneau(cam, S.taille, un(add(X, Xh)), Z, 0.104 * (h.taille || 1) * e, 0.08 * (h.taille || 1) * e), hp = anneau(cam, b, Xh, Zh, 0.128 * e, 0.095 * e), ho = anneau(cam, add(S.cou, S.axe, -0.035 * e), X, Z, 0.12 * cr * e, 0.055 * e);
      var K = P('cou'), Te = P('tete'); var pan2 = anneau(cam, add(S.bas, S.axe, (robe ? 0.03 : h.long === undefined ? 0.02 : h.long) * e), Xh, Zh, 0.13 * e, 0.098 * e); if (!robe) volume(g, anneau(cam, add(S.bas, S.axe, 0.07 * e), Xh, Zh, 0.118 * e, 0.09 * e).concat(hp), h.culotte || h.pantalon || col); volume(g, ta.concat(robe ? anneau(cam, add(S.bas, S.axe, 0.045 * e), Xh, Zh, 0.116 * e, 0.09 * e) : pan2), col); membre(g, K, { x: mix(K.x, Te.x, 0.55), y: mix(K.y, Te.y, 0.55) }, 0.045 * e * K.s, 0.042 * e * K.s, h.peau); volume(g, pt.concat(ta), col); volume(g, pt.concat(ho), col, 0); volume(g, anneau(cam, S.taille, un(add(X, Xh)), Z, 0.1 * (h.taille || 1) * e, 0.076 * (h.taille || 1) * e).concat(anneau(cam, add(S.taille, S.axe, 0.05 * e), X, Z, 0.106 * (h.taille || 1) * e, 0.08 * (h.taille || 1) * e)), col, 0); if (h.ceinture) { var ce = enveloppe(anneau(cam, S.taille, un(add(X, Xh)), Z, 0.108 * (h.taille || 1) * e, 0.083 * (h.taille || 1) * e).concat(anneau(cam, add(S.taille, S.axe, 0.035 * e), X, Z, 0.108 * (h.taille || 1) * e, 0.083 * (h.taille || 1) * e))); lisse(g, ce); g.fillStyle = h.ceinture; g.fill(); } if (h.pan) h.pan(g, cam, S, devant);
      ['g', 'd'].forEach(function (c) { var E = P('E' + c); g.fillStyle = h.manches === 0 && !h.col ? h.peau : ton(col, c === 'd' ? -0.1 : 0.06); g.beginPath(); g.arc(E.x, E.y, 0.05 * e * E.s, 0, 7); g.fill(); });
      if (h.buste) h.buste(g, cam, S, devant, volume);
    });
    met(min(cam.loin(S.tete), corps - 0.02) - 0.1, function () { tete(g, cam, S, h, f.mine, h.carre ? false : undefined); }); if (h.carre) met(corps + 0.12, function () { tete(g, cam, S, h, f.mine, true); });
    if (h.plus) h.plus(g, cam, S, met, f); f.S = S; return l;
  };
  C.ombre = function (g, cam, f) { var S = f.S || C.squelette(f), l = anneau(cam, [S.bas[0], 0.002, S.bas[2]], [1, 0, 0], [0, 0, 1], (f.habit.jupe ? f.habit.jupe.r * 0.95 : 0.24) * (f.e || 1), 0.17 * (f.e || 1), 20); chemin(g, l); g.fillStyle = 'rgba(20,8,30,' + (f.ombre === undefined ? 0.28 : f.ombre) + ')'; g.fill(); };
  C.groupe = function (g, cam, l, plus) { var q = plus ? plus.slice() : []; g.save(); g.lineJoin = 'round'; l.forEach(function (f) { f.S = null; if (f.ombre !== 0) C.ombre(g, cam, f); }); l.forEach(function (f) { q = q.concat(C.morceaux(g, cam, f)); }); q.sort(function (a, b) { return b[0] - a[0]; }).forEach(function (m) { m[1](); }); g.restore(); };
  C.dessine = function (g, cam, f) { C.groupe(g, cam, [f]); };
  C.un = un; C.dot = dot; C.vec = vec; C.mix = mix; C.sub = sub;
  if (typeof module === 'object' && module.exports) module.exports = C; R.Corps = C;
})(typeof window !== 'undefined' ? window : this);
