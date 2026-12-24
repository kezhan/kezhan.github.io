// Les simulations des aimants : ce qu'un aimant attire, les deux pôles, la limaille de fer et la boussole.
(function () {
'use strict';
var D = window.D, O = D.O, L = window.Labo, S = window.S, T = D.TABLE, borne = S.borne, dist = S.dist;

/* ───────── l'aimant attire-t-il cet objet ? ───────── */
S.aimant = function () {
  var s = S.base('labo'), m, ob, pris, dx, dy, pres, eau, V = { x: 540, y: 250, w: 200, h: 270 }, t = 0;
  s.essai = function (o) {
    eau = !!o.eau; var d = O[o.objet]; m = { x: 190, y: 190 }; pres = 0; pris = false;
    ob = { o: d, x: 640, y: eau ? T - 30 : T - d.h / 2, hx: 640, hy: eau ? T - 30 : T - d.h / 2, et: 'libre', rot: 0, v: 0 }; s.fini = false; s.resultat = null;
  };
  function pole() { return { x: m.x, y: m.y + 78 }; }
  s.maj = function (dt) {
    var p = pole(), d = dist(p.x, p.y, ob.x, ob.y - (eau ? 0 : ob.o.h / 2 - 10)), actif = false; t += dt;
    if (ob.o.fer) {
      if (eau) { // le trombone grimpe contre la paroi du verre, du côté de l'aimant
        var dd = dist(p.x, p.y, ob.x, ob.y);
        if (ob.et === 'libre' && dd < 215) { ob.et = 'vol'; L.son('clac'); }
        if (ob.et !== 'libre') {
          var cx = p.x < V.x + V.w / 2 ? V.x + 22 : V.x + V.w - 22, cy = borne(p.y, V.y + 60, T - 30);
          if (dist(p.x, p.y, cx, cy) > 240) { cx = 640; cy = T - 30; ob.et = 'retombe'; } else if (ob.et === 'retombe') ob.et = 'vol';
          if (Math.abs(ob.x - cx) > 0.6 || Math.abs(ob.y - cy) > 0.6) { actif = true; ob.x += (cx - ob.x) * Math.min(1, 9 * dt); ob.y += (cy - ob.y) * Math.min(1, 9 * dt); ob.rot += (1.57 - ob.rot) * Math.min(1, 8 * dt); }
          else if (ob.et === 'vol') { ob.et = 'colle'; s.fin('oui'); } else if (ob.et === 'retombe') { ob.et = 'libre'; ob.rot = 0; }
        }
      } else if (ob.et === 'libre' && d < 175) { ob.et = 'vol'; ob.v = 200; }
      else if (ob.et === 'vol') {
        actif = true; ob.v += 2600 * dt; var cyy = p.y + ob.o.w / 2 - 4, e = dist(ob.x, ob.y, p.x, cyy), pas = ob.v * dt; var fin = ob.o.tour || 1.57; ob.rot += (fin - ob.rot) * Math.min(1, 12 * dt); // tour : les ciseaux se collent par les lames, pas par les poignées
        if (e <= pas) { ob.et = 'colle'; ob.rot = fin; L.son('clac'); s.fin('oui'); } else { ob.x += (p.x - ob.x) / e * pas; ob.y += (cyy - ob.y) / e * pas; }
      }
      if (ob.et === 'colle' && !eau) { ob.x = p.x; ob.y = p.y + ob.o.w / 2 - 4; }
    } else {
      if (d < 105) { pres += dt; actif = true; if (pres > 0.8) s.fin('non'); }
    }
    return actif;
  };
  s.dessine = function (g) {
    var p = pole(), i;
    if (eau) {
      g.fillStyle = 'rgba(255,255,255,.35)'; g.fillRect(V.x, V.y, V.w, V.h);
      g.save(); D.interieur(g, V.x, V.y, V.w, V.h); g.clip(); g.fillStyle = '#a9e1f7'; g.fillRect(V.x, V.y + 50, V.w, V.h);
      g.save(); g.translate(ob.x, ob.y); g.rotate(ob.rot); g.scale(0.9, 0.9); ob.o.d(g); g.restore();
      g.fillStyle = 'rgba(70,170,232,.25)'; g.fillRect(V.x, V.y + 50, V.w, V.h); g.fillStyle = 'rgba(255,255,255,.9)'; g.fillRect(V.x, V.y + 50, V.w, 5); g.restore();
      D.verre(g, V.x, V.y, V.w, V.h);
    } else { g.save(); g.translate(ob.x, ob.y); g.rotate(ob.rot); ob.o.d(g); g.restore(); }
    // les petites ondes sous les pôles, quand l'aimant est en main ou tout près
    if (pris || ob.et === 'colle') { g.save(); D.trait(g, 4, 'rgba(239,77,77,.45)'); for (i = 1; i <= 3; i++) { g.beginPath(); g.arc(p.x, p.y - 8, 26 + i * 20 + (L.calme ? 0 : (t * 30) % 20), 0.25 * Math.PI, 0.75 * Math.PI); g.stroke(); } g.restore(); }
    g.save(); g.translate(m.x, m.y); D.aimantU(g, 1); g.restore();
    if (!ob.o.fer && pres > 0.15 && !s.fini) { D.texte(g, '?', ob.x + ob.o.w / 2 + 24, ob.y - ob.o.h / 2 - 6, 54, '#ff6b5e'); }
  };
  s.bas = function (x, y) { if (dist(x, y, m.x, m.y) < 110) { pris = true; dx = x - m.x; dy = y - m.y; return true; } return false; };
  s.bouge = function (x, y) {
    if (!pris) return; m.x = borne(x - dx, 70, D.W - 70); m.y = borne(y - dy, 80, T - 82);
    if (eau && m.y + 78 > V.y - 6 && m.x + 66 > V.x && m.x - 66 < V.x + V.w) m.x = m.x < V.x + V.w / 2 ? V.x - 66 : V.x + V.w + 66;
    if (!eau && ob.et !== 'colle') m.y = Math.min(m.y, T - 82 - (Math.abs(m.x - ob.x) < ob.o.w / 2 + 50 ? ob.o.h - 8 : 0));
  };
  s.haut = function () { pris = false; };
  s.geste = function () { if (s.fini) return []; return eau ? [{ de: [m.x, m.y], a: [V.x - 70, 390] }] : [{ de: [m.x, m.y], a: [ob.x, ob.y - ob.o.h / 2 - 84] }]; };
  return s;
};

/* ───────── deux aimants : ils s'attirent ou se repoussent (vus du dessus, sur un rail) ───────── */
S.poles = function () {
  var s = S.base('dessus'), Y = 320, LG = 220, a, b, pris, dx, defi, t = 0;
  function face() { return (a.g === 'N' ? 'S' : 'N') !== b.g; } // le pôle droit de A et le pôle gauche de B sont-ils différents ?
  s.essai = function (o) {
    a = { x: 190, g: o.a }; b = { x: 660, v: 0, g: o.b, x0: 660, colle: false }; defi = !!o.defi; pris = false; s.fini = false; s.resultat = null;
    s.boutons = defi ? [{ mot: 'Retourner mon aimant', fn: function () { a.g = a.g === 'N' ? 'S' : 'N'; L.son('clic'); if (b.colle && !face()) { b.colle = false; b.v = 500; } } }] : [];
  };
  s.maj = function (dt) {
    var e = b.x - a.x - LG, actif = false; t += dt;
    if (b.colle) { b.x = a.x + LG; if (!face()) b.colle = false; return pris; }
    if (face()) { if (e < 200) { b.v -= 1.5e7 / Math.pow(Math.max(40, e + 60), 2) * dt; } }
    else if (e < 230) b.v += 2.4e7 / Math.pow(Math.max(30, e + 40), 2) * dt;
    b.v *= Math.exp(-5 * dt); if (Math.abs(b.v) > 3) { b.x += b.v * dt; actif = true; } else b.v = 0;
    if (b.x > 880 - LG / 2) { b.x = 880 - LG / 2; if (b.v > 80) L.son('toc'); b.v = 0; }
    if (b.x - a.x - LG <= 0) { b.x = a.x + LG; b.v = 0; b.colle = true; L.son('clac'); if (!defi) s.fin('attire'); }
    if (!defi && !face() && b.x - b.x0 > 100) s.fin('repousse');
    if (defi && b.x >= 765) s.fin('gare');
    return actif || pris;
  };
  s.dessine = function (g) {
    var i, e = b.x - a.x - LG, f = face();
    D.rr(g, 60, Y - 62, 880, 124, 20); D.pf(g, '#fffaf0'); g.save(); D.trait(g, 3, 'rgba(43,33,64,.2)'); g.beginPath(); for (i = 0; i < 21; i++) { g.moveTo(90 + i * 41, Y + 44); g.lineTo(90 + i * 41, Y + 60); } g.stroke(); g.restore();
    if (defi) { D.rr(g, 740, Y - 92, 150, 184, 16); D.pf(g, '#c9efc4'); D.texte(g, 'garage', 815, Y - 110, 22); g.save(); g.setLineDash([9, 9]); D.trait(g, 4); g.beginPath(); g.moveTo(755, Y - 92); g.lineTo(755, Y + 92); g.stroke(); g.restore(); }
    D.rr(g, 880, Y - 70, 22, 140, 6); D.pf(g, '#8d6748');
    // la force entre les deux pôles qui se font face
    if (e < 240 && !b.colle) { g.save(); var mx = a.x + LG / 2 + e / 2, al = borne(1.3 - e / 220, 0.15, 1), d = L.calme ? 0 : (t * 26) % 14; D.trait(g, 6, f ? 'rgba(61,187,125,' + al + ')' : 'rgba(255,107,94,' + al + ')');
      [-1, 1].forEach(function (c) { var x0 = mx + c * (f ? 34 - d : 12 + d), sens = f ? -c : c; g.beginPath(); g.moveTo(x0 - sens * 10, Y - 16); g.lineTo(x0 + sens * 8, Y); g.lineTo(x0 - sens * 10, Y + 16); g.stroke(); }); g.restore(); }
    // le chariot de l'aimant libre
    D.rr(g, b.x - LG / 2 - 8, Y - 52, LG + 16, 104, 14); D.pf(g, '#e9edf2'); [[-1, -1], [1, -1], [-1, 1], [1, 1]].forEach(function (c) { D.rr(g, b.x + c[0] * 70 - 20, Y + c[1] * 58 - 9, 40, 18, 8); D.pf(g, '#4a4460', 4); });
    g.save(); g.translate(b.x, Y); D.barre(g, LG - 14, 70, b.g); g.restore();
    g.save(); g.translate(a.x, Y); D.barre(g, LG, 78, a.g); g.restore();
    D.texte(g, 'ton aimant', a.x, Y - 86, 21); D.texte(g, 'le chariot', b.x, Y + 96, 21);
  };
  s.bas = function (x, y) { if (Math.abs(x - a.x) < LG / 2 + 30 && Math.abs(y - Y) < 90) { pris = true; dx = x - a.x; return true; } return false; };
  s.bouge = function (x) { if (!pris) return; var nx = borne(x - dx, 80 + LG / 2, 560); if (!b.colle) nx = Math.min(nx, b.x - LG - (face() ? 0 : 58)); a.x = Math.max(80 + LG / 2, nx); };
  s.haut = function () { pris = false; };
  s.geste = function () { if (s.fini) return []; if (defi && face()) return [{ bouton: 0 }]; return [{ de: [a.x, Y], a: [560, Y], lent: 1 }]; };
  return s;
};

/* ───────── la limaille de fer dessine le champ de l'aimant ───────── */
S.limaille = function () {
  var s = S.base('dessus'), PL = { x: 160, y: 80, w: 690, h: 440 }, CY = 300, poles, aimants, grains, cases, sal, pris, dx, dy, lignes, reste, anim;
  var NX = 7, NY = 4, PLEIN = 44;
  function champ(x, y) { var bx = 0, by = 0; for (var i = 0; i < poles.length; i++) { var p = poles[i], ux = x - p[0], uy = y - p[1], r = Math.pow(ux * ux + uy * uy + 500, 1.5); bx += p[2] * ux / r; by += p[2] * uy / r; } return [bx, by]; }
  s.essai = function (o) {
    var f = o.forme; grains = []; cases = []; lignes = null; pris = false; reste = 0; anim = 0; sal = { x: 80, y: 300 };
    for (var i = 0; i < NX * NY; i++) cases.push(0);
    if (f === 'barre') { poles = [[385, CY, 1], [625, CY, -1]]; aimants = [{ x: 505, y: CY, w: 290, g: 'N' }]; }
    else if (f === 'u') { poles = [[425, 360, 1], [585, 360, -1]]; aimants = [{ u: 1, x: 505, y: 280 }]; }
    else if (f === 'ns') { poles = [[215, CY, -1], [405, CY, 1], [605, CY, -1], [795, CY, 1]]; aimants = [{ x: 310, y: CY, w: 230, g: 'S' }, { x: 700, y: CY, w: 230, g: 'S' }]; }
    else { poles = [[215, CY, -1], [405, CY, 1], [605, CY, 1], [795, CY, -1]]; aimants = [{ x: 310, y: CY, w: 230, g: 'S' }, { x: 700, y: CY, w: 230, g: 'N' }]; }
    s.forme = f; s.fini = false; s.resultat = null;
  };
  function seme(x, y) {
    if (x < PL.x + 6 || x > PL.x + PL.w - 6 || y < PL.y + 6 || y > PL.y + PL.h - 6) return;
    var c = Math.floor((x - PL.x) / PL.w * NX) + NX * Math.floor((y - PL.y) / PL.h * NY); if (cases[c] >= PLEIN) return; cases[c]++;
    var b = champ(x, y), f = Math.hypot(b[0], b[1]), k = borne(f * 9000, 0, 1), ang = Math.atan2(b[1], b[0]);
    // la limaille se serre vers le pôle le plus proche, d'autant plus que le champ est fort
    var pp = poles[0], dm = 1e9; poles.forEach(function (p) { var d = dist(x, y, p[0], p[1]); if (d < dm) { dm = d; pp = p; } });
    var tire = Math.min(dm * 0.55, 26 * k); if (dm > 1) { x += (pp[0] - x) / dm * tire; y += (pp[1] - y) / dm * tire; b = champ(x, y); ang = Math.atan2(b[1], b[0]); }
    grains.push({ x: x, y: y, a: k > 0.05 ? ang + (Math.random() - 0.5) * (1 - k) * 1.2 : Math.random() * 3.14, l: 5 + 6 * k + Math.random() * 3, k: k, v: 0 });
  }
  function tracer() { // quelques lignes de champ, montrées quand l'essai est fini
    lignes = [];
    poles.forEach(function (p) {
      if (p[2] < 0) return;
      for (var i = 0; i < 14; i++) { var an = i / 14 * 6.2832 + 0.22, x = p[0] + Math.cos(an) * 16, y = p[1] + Math.sin(an) * 16, l = [x, y], ok = true;
        for (var n = 0; n < 260 && ok; n++) { var b = champ(x, y), f = Math.hypot(b[0], b[1]) || 1; x += b[0] / f * 7; y += b[1] / f * 7; l.push(x, y);
          if (x < PL.x || x > PL.x + PL.w || y < PL.y || y > PL.y + PL.h) ok = false; poles.forEach(function (q) { if (q[2] < 0 && dist(x, y, q[0], q[1]) < 14) ok = false; }); }
        lignes.push(l); }
    });
  }
  s.maj = function (dt) {
    var actif = false, i;
    if (pris && sal.x > PL.x - 20) { reste += dt * 240; while (reste >= 1) { reste--; var an = Math.random() * 6.2832, r = Math.sqrt(Math.random()) * 58; seme(sal.x + Math.cos(an) * r, sal.y + 30 + Math.sin(an) * r * 0.85); } actif = true; if (Math.random() < dt * 12) L.son('sable'); }
    for (i = grains.length - 1; i >= 0 && grains[i].v < 1; i--) { grains[i].v = Math.min(1, grains[i].v + dt * 5); actif = true; }
    var pleines = 0; for (i = 0; i < cases.length; i++) if (cases[i] >= 9) pleines++;
    s.progres = pleines / cases.length;
    if (!s.fini && pleines >= cases.length - 1) { tracer(); s.fin(s.forme === 'ns' ? 'relient' : s.forme === 'nn' ? 'ecartent' : 'bouts'); }
    if (lignes && anim < 1) { anim = Math.min(1, anim + dt / 1.2); actif = true; }
    return actif || pris;
  };
  s.dessine = function (g) {
    var i;
    aimants.forEach(function (m) { g.save(); g.translate(m.x, m.y); if (m.u) D.aimantU(g, 1.25); else D.barre(g, m.w, 74, m.g); g.restore(); });
    D.rr(g, PL.x, PL.y, PL.w, PL.h, 14); g.fillStyle = 'rgba(244,251,255,.62)'; g.fill(); D.trait(g, 6); g.stroke();
    g.save(); D.trait(g, 6, 'rgba(255,255,255,.8)'); g.beginPath(); g.moveTo(PL.x + 30, PL.y + 60); g.lineTo(PL.x + 90, PL.y + 20); g.stroke(); g.restore();
    if (lignes) { g.save(); g.globalAlpha = 0.5 * anim; D.trait(g, 3, '#ff6b5e'); lignes.forEach(function (l) { g.beginPath(); g.moveTo(l[0], l[1]); for (var j = 2; j < l.length; j += 2) g.lineTo(l[j], l[j + 1]); g.stroke(); }); g.restore(); }
    g.save(); g.lineCap = 'round'; g.strokeStyle = '#2b2140';
    for (var pass = 0; pass < 2; pass++) { g.lineWidth = pass ? 3.4 : 2.4; g.globalAlpha = pass ? 1 : 0.55; g.beginPath(); for (i = 0; i < grains.length; i++) { var q = grains[i]; if ((q.k > 0.3) !== !!pass) continue; var c = Math.cos(q.a) * q.l * q.v, si = Math.sin(q.a) * q.l * q.v; g.moveTo(q.x - c, q.y - si); g.lineTo(q.x + c, q.y + si); } g.stroke(); }
    g.restore();
    // la salière
    g.save(); g.translate(sal.x, sal.y); if (pris) g.rotate(2.6 + (L.calme ? 0 : Math.sin(Date.now() / 60) * 0.12));
    D.rr(g, -30, -44, 60, 84, 14); D.pf(g, '#9aa0ad'); D.rr(g, -34, -64, 68, 26, 10); D.pf(g, '#e9edf2'); g.fillStyle = D.ENC; [[-14, -55], [0, -51], [14, -55]].forEach(function (p) { D.rond(g, p[0], p[1], 3); g.fill(); }); D.rr(g, -22, -8, 44, 26, 5); D.pf(g, '#fffaf0', 3); D.texte(g, 'fer', 0, 6, 17);
    g.restore();
    if (!s.fini) { D.rr(g, 870, 250, 110, 26, 13); D.pf(g, '#fffaf0', 4); g.save(); D.rr(g, 874, 254, 102 * (s.progres || 0), 18, 9); g.fillStyle = '#3dbb7d'; g.fill(); g.restore(); D.texte(g, 'partout ?', 925, 232, 18); }
  };
  s.bas = function (x, y) { if (dist(x, y, sal.x, sal.y) < 100) { pris = true; dx = x - sal.x; dy = y - sal.y; return true; } if (x > PL.x && x < PL.x + PL.w && y > PL.y && y < PL.y + PL.h) { pris = true; dx = 0; dy = 40; sal.x = x; sal.y = y - 40; return true; } return false; };
  s.bouge = function (x, y) { if (pris) { sal.x = borne(x - dx, 50, D.W - 50); sal.y = borne(y - dy, 40, D.H - 50); } };
  s.haut = function () { pris = false; };
  s.geste = function () {
    if (s.fini) return []; var c = [[sal.x, sal.y]], n = 0;
    for (var j = 0; j < NY; j++) for (var i = 0; i < NX; i++) { var ii = j % 2 ? NX - 1 - i : i; if (cases[ii + NX * j] < 9) { c.push([PL.x + (ii + 0.5) * PL.w / NX, PL.y + (j + 0.5) * PL.h / NY - 30]); n++; } }
    return n ? [{ chemin: c, lent: 1 }] : [];
  };
  return s;
};

/* ───────── la boussole ───────── */
S.boussole = function () {
  var s = S.base('dessus'), mode, cadran, aig, va, pris, dernier, tourne, c, boites, cache, d0, traine, dx, dy, leve;
  function nord(x, y) { // où pointe le bout rouge : vers le nord, sauf si l'aimant caché est proche
    var ex = 0, ey = -1; if (mode === 'cache') { var b = boites[cache], ux = b.x - x, uy = b.y - y, r = Math.hypot(ux, uy) || 1, k = Math.pow(250 / Math.max(60, r), 2.2); ex += ux / r * k; ey += uy / r * k; }
    return Math.atan2(ex, -ey);
  }
  s.essai = function (o) {
    mode = o.mode; cadran = 0; aig = 0; va = 0; pris = null; tourne = 0; traine = false; leve = [0, 0, 0]; cache = o.cache || 0;
    boites = [{ x: 250, y: 210 }, { x: 500, y: 210 }, { x: 750, y: 210 }]; c = mode === 'tourne' ? { x: 500, y: 320, r: 180 } : { x: 500, y: 465, r: 78 };
    s.fini = false; s.resultat = null;
  };
  s.maj = function (dt) {
    var cible = nord(c.x, c.y), e = Math.atan2(Math.sin(cible - aig), Math.cos(cible - aig)), actif = false, i;
    va += (60 * e - 6 * va) * dt; aig += va * dt; if (Math.abs(e) > 0.004 || Math.abs(va) > 0.01) actif = true;
    for (i = 0; i < 3; i++) { var but = leve[i] > 0 ? (i === cache && s.fini ? 1 : leve[i] >= 2 ? 0 : 1) : 0; if (leve[i] > 0) { actif = true; if (i === cache && s.fini) leve[i] = Math.min(1, leve[i] + dt * 4); else { leve[i] += dt * 3; if (leve[i] > 3) leve[i] = 0; } } }
    if (mode === 'tourne' && tourne > 4.7 && !pris && !actif) s.fin('nord');
    return actif || !!pris;
  };
  function hauteur(i) { var l = leve[i]; return i === cache && s.fini ? l : l <= 0 ? 0 : l < 1 ? l : l < 2 ? 1 : 3 - l; }
  s.dessine = function (g) {
    var i;
    D.rr(g, 430, 14, 140, 44, 14); D.pf(g, '#fffaf0', 4); D.texte(g, 'NORD', 516, 37, 24); g.save(); D.trait(g, 5, '#ef4d4d'); g.beginPath(); g.moveTo(456, 48); g.lineTo(456, 24); g.moveTo(448, 32); g.lineTo(456, 23); g.lineTo(464, 32); g.stroke(); g.restore();
    if (mode === 'cache') boites.forEach(function (b, i) {
      var h = hauteur(i);
      if (i === cache && h > 0.05) { g.save(); g.translate(b.x, b.y + 10); g.rotate(-1.5708); g.scale(0.62, 0.62); D.barre(g, 180, 64, 'S'); g.restore(); }
      else if (h > 0.05) { D.texte(g, 'rien', b.x, b.y + 12, 24, 'rgba(43,33,64,.5)'); }
      g.save(); g.translate(b.x, b.y - h * 120); g.globalAlpha = 1 - h * 0.25; D.rr(g, -78, -78, 156, 156, 18); D.pf(g, ['#ff8fa8', '#8fd6ee', '#b8e986'][i]); D.rr(g, -52, -52, 104, 104, 12); D.pf(g, 'rgba(255,255,255,.4)', 3.5); D.texte(g, String(i + 1), 0, 4, 60); g.restore();
    });
    g.save(); g.translate(c.x, c.y); D.boussole(g, c.r, cadran, aig); g.restore();
    if (mode === 'tourne' && !s.fini) { g.save(); D.trait(g, 6, '#ff6b5e'); g.beginPath(); g.arc(c.x, c.y, c.r + 34, -0.5, 0.7); g.stroke(); var x = c.x + (c.r + 34) * Math.cos(0.7), y = c.y + (c.r + 34) * Math.sin(0.7); g.beginPath(); g.moveTo(x + 18, y - 10); g.lineTo(x, y + 2); g.lineTo(x + 4, y - 20); g.stroke(); g.restore(); }
  };
  s.bas = function (x, y) {
    if (mode === 'tourne') { if (dist(x, y, c.x, c.y) < c.r + 60) { pris = 'c'; dernier = Math.atan2(y - c.y, x - c.x); return true; } return false; }
    if (dist(x, y, c.x, c.y) < c.r + 24) { pris = 'c'; dx = x - c.x; dy = y - c.y; return true; }
    for (var i = 0; i < 3; i++) if (Math.abs(x - boites[i].x) < 95 && Math.abs(y - boites[i].y) < 95) { pris = 'b' + i; d0 = [x, y]; traine = false; return true; }
    return false;
  };
  s.bouge = function (x, y) {
    if (!pris) return;
    if (mode === 'tourne') { var an = Math.atan2(y - c.y, x - c.x), d = Math.atan2(Math.sin(an - dernier), Math.cos(an - dernier)); dernier = an; cadran += d; tourne += Math.abs(d); va += d * 2.2; if (Math.random() < Math.abs(d) * 2) L.son('clic'); }
    else if (pris === 'c') { c.x = borne(x - dx, 90, D.W - 90); c.y = borne(y - dy, 90, D.H - 90); }
    else if (dist(x, y, d0[0], d0[1]) > 20) traine = true;
  };
  s.haut = function (x, y, annule) {
    var p = pris; pris = null; if (!p || p === 'c' || traine || s.fini || annule) return;
    var i = +p.charAt(1); if (i === cache) { leve[i] = 0.01; L.son('clac'); s.fin('trouve'); } else if (!leve[i]) { leve[i] = 0.01; L.son('oups'); L.dit('Rien sous cette boîte. Approche encore la boussole et regarde bien la pointe rouge.'); }
  };
  s.geste = function () {
    if (s.fini) return [];
    if (mode === 'tourne') { if (tourne > 4.7) return []; var ch = []; for (var i = 0; i <= 20; i++) ch.push([c.x + Math.cos(i / 20 * 5.6) * 150, c.y + Math.sin(i / 20 * 5.6) * 150]); return [{ chemin: ch, lent: 1 }]; }
    var b = boites[cache]; if (dist(c.x, c.y, b.x, b.y + 160) > 40) return [{ de: [c.x, c.y], a: [b.x, b.y + 160] }]; return [{ tap: [b.x, b.y] }];
  };
  return s;
};
})();
