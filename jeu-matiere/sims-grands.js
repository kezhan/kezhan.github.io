// Les simulations de la troisième série : peser et mesurer un volume, mélanger du chaud et du froid, saturer de l'eau en sel,
// la pression d'un gaz, trier un mélange, l'électroaimant, l'enquête (une seule chose change) et la tour de liquides.
(function () {
'use strict';
var D = window.D, O = D.O, L = window.Labo, S = window.S, T = D.TABLE, borne = S.borne, dist = S.dist;
function nb(x) { return String(Math.round(x * 10) / 10).replace('.', ','); }
function vers(a, b, v, dt) { return Math.abs(b - a) < 0.4 ? b : a + (b - a) * Math.min(1, v * dt); }
function ecranLCD(g, s, x, y, t) { t = t || 30; g.font = '800 ' + t + 'px "Baloo 2", system-ui, sans-serif'; var w = g.measureText(s).width + 34; D.rr(g, x - w / 2, y - t * 0.8, w, t * 1.6, 9); D.pf(g, '#2b2140', 4); D.texte(g, s, x, y + 2, t, '#8ff0b0'); }
function etiquette(g, s, x, y, t, c) { t = Math.round((t || 24) * 1.18); g.font = '800 ' + t + 'px "Baloo 2", system-ui, sans-serif'; var w = g.measureText(s).width + 26; D.rr(g, x - w / 2, y - t * 0.8, w, t * 1.55, 10); D.pf(g, c || '#fffaf0', 4); D.texte(g, s, x, y + 1, t); }
function recipient(g, x, y, w, h, niveau, c) { // un verre posé (coin haut gauche), rempli jusqu'à la hauteur niveau
  g.fillStyle = 'rgba(255,255,255,.35)'; g.fillRect(x, y, w, h); g.save(); D.interieur(g, x, y, w, h); g.clip(); g.fillStyle = c || '#a9e1f7'; g.fillRect(x, y + h - niveau, w, niveau);
  if (niveau > 2) { D.trait(g, 5, 'rgba(255,255,255,.9)'); g.beginPath(); g.moveTo(x, y + h - niveau); g.lineTo(x + w, y + h - niveau); g.stroke(); } g.restore(); D.verre(g, x, y, w, h);
}
function bloc(g, x, y, c, mot, t) { D.rr(g, x - t / 2, y - t / 2, t, t, 9); D.pf(g, c); g.fillStyle = 'rgba(255,255,255,.35)'; D.rr(g, x - t / 2 + 7, y - t / 2 + 7, t - 14, 9, 4); g.fill(); if (mot) D.texte(g, mot, x, y + 5, Math.min(24, t * 0.3)); }

/* ───────── peser et mesurer un volume : la balance, puis l'éprouvette graduée ───────── */
S.peser = function () {
  var s = S.base('labo'), o, q, pris, dx, dy, niv, pese, plonge, BX = 420, BY = T - 50, E = { x: 690, y: 130, w: 150, h: 390 }, ML = 3.4, COTE;
  s.essai = function (op) { o = op; COTE = 66 + o.v * 0.7; q = { x: 170, y: T - COTE / 2, vy: 0 }; niv = 50; pese = 0; plonge = 0; pris = false; s.fini = false; s.resultat = null; };
  s.maj = function (dt) {
    var actif = false, cx = q.x, cy = T - COTE / 2;
    if (plonge) { cx = E.x + E.w / 2; cy = T - 10 - COTE / 2; } else if (pese) { cx = BX; cy = BY - 8 - COTE / 2; } else if (!pris) cx = 170;
    if (!pris) { var x = vers(q.x, cx, 10, dt), y = vers(q.y, cy, plonge ? 5 : 9, dt); if (x !== q.x || y !== q.y) actif = true; q.x = x; q.y = y; }
    var but = 50 + (plonge && q.y > T - 60 - COTE ? o.v : 0); if (niv !== but) { actif = true; niv = Math.abs(but - niv) < 0.15 ? but : niv + (but - niv) * Math.min(1, 5 * dt); }
    if (!actif && !pris && plonge && (pese || o.but !== 'dens')) s.fin(o.but === 'niveau' ? String(50 + o.v) : o.but === 'autant' ? 'autant' : nb(o.m / o.v));
    return actif;
  };
  s.dessine = function (g) {
    D.rr(g, BX - 100, BY, 200, 50, 12); D.pf(g, '#e9edf2'); D.rr(g, BX - 84, BY - 9, 168, 12, 5); D.pf(g, '#c9d2e0', 4); ecranLCD(g, (pese === 1 ? o.m : 0) + ' g', BX, BY + 27, 25);
    recipient(g, E.x, E.y, E.w, E.h, niv * ML);
    for (var k = 1; k <= 10; k++) { var y = T - k * 10 * ML; D.trait(g, k % 5 ? 3 : 5, '#5b5478'); g.beginPath(); g.moveTo(E.x + E.w, y); g.lineTo(E.x + E.w - (k % 5 ? 22 : 38), y); g.stroke(); D.texte(g, String(k * 10), E.x + E.w + 32, y, 21); }
    D.texte(g, 'mL', E.x + E.w + 34, T - 11.4 * 10 * ML, 21); ecranLCD(g, nb(niv) + ' mL', E.x + E.w / 2, E.y - 34, 26);
    bloc(g, q.x, q.y, o.c, o.nom, COTE); if (plonge) { g.fillStyle = 'rgba(70,170,232,.28)'; g.fillRect(E.x + 4, T - niv * ML, E.w - 8, niv * ML - 6); D.verre(g, E.x, E.y, E.w, E.h); }
    if (pese === 2) etiquette(g, o.m + ' g', BX, BY - 40);
  };
  s.bas = function (x, y) { if (plonge || dist(x, y, q.x, q.y) > COTE / 2 + 34) return false; pris = true; dx = x - q.x; dy = y - q.y; if (pese === 1) pese = 2; return true; };
  s.bouge = function (x, y) { if (pris) { q.x = borne(x - dx, 50, D.W - 50); q.y = borne(y - dy, 50, T - COTE / 2); } };
  s.haut = function () {
    if (!pris) return; pris = false;
    if (Math.abs(q.x - (E.x + E.w / 2)) < 120) { if (o.but === 'dens' && !pese) { L.dit('Pèse-le d’abord : un objet mouillé pèse un peu plus.'); return; } plonge = 1; L.son('plouf'); }
    else if (Math.abs(q.x - BX) < 120) { pese = 1; L.son('toc'); } else if (pese === 2) pese = 1;
  };
  s.geste = function () { if (plonge || pris) return []; return [{ de: [q.x, q.y], a: o.but === 'dens' && !pese ? [BX, BY - 60] : [E.x + E.w / 2, 170] }]; };
  return s;
};

/* ───────── mélanger de l'eau chaude et de l'eau froide ───────── */
S.tiede = function () {
  var s = S.base('labo'), o, v, pris, dx, dy, m, Tm, versT, C = { x: 600, y: 230, w: 260, h: T - 230 };
  function teinte(t) { var k = borne((t - 10) / 80, 0, 1); var m = k < 0.5 ? [[125, 205, 247], [214, 190, 240], k * 2] : [[214, 190, 240], [255, 140, 120], k * 2 - 1]; return 'rgb(' + [0, 1, 2].map(function (i) { return Math.round(m[0][i] + (m[1][i] - m[0][i]) * m[2]); }).join(',') + ')'; }
  s.essai = function (op) { o = op; v = [{ m: o.a[0], t: o.a[1], hx: 130 }, { m: o.b[0], t: o.b[1], hx: 370 }]; v.forEach(function (q) { q.x = q.hx; q.y = T; q.et = 0; q.u = 0; }); m = 0; Tm = null; pris = null; versT = 0; s.fini = false; s.resultat = null; };
  s.maj = function (dt) {
    var actif = false;
    v.forEach(function (q) {
      if (q.et === 1) { actif = true; q.x = vers(q.x, C.x - 20, 9, dt); q.y = vers(q.y, C.y - 20, 9, dt); if (Math.abs(q.x - C.x + 20) < 6) { q.u += dt / 1.2; if (q.u >= 1) { q.u = 1; q.et = 2; } } }
      else if (q !== pris) { var x = vers(q.x, q.hx, 8, dt), y = vers(q.y, T, 8, dt); if (x !== q.x || y !== q.y) actif = true; q.x = x; q.y = y; }
    });
    var mm = v[0].m * v[0].u + v[1].m * v[1].u; if (mm) { var but = (v[0].m * v[0].u * v[0].t + v[1].m * v[1].u * v[1].t) / mm; m = mm; if (Tm === null) Tm = but; if (Math.abs(Tm - but) > 0.05) { actif = true; Tm += (but - Tm) * Math.min(1, 3 * dt); } else Tm = but; }
    if (!actif && v[0].et === 2 && v[1].et === 2) s.fin(String(Math.round(Tm)));
    return actif;
  };
  s.dessine = function (g) {
    recipient(g, C.x, C.y, C.w, C.h, m * 0.8, m ? teinte(Tm) : null);
    g.save(); g.translate(C.x + C.w + 60, 300); D.thermo(g, 330, Tm === null ? 0.1 : borne((Tm + 10) / 110, 0, 1), '#ef4d4d'); g.restore(); ecranLCD(g, Tm === null ? '— °C' : Math.round(Tm) + ' °C', C.x + C.w / 2, C.y - 50, 32);
    v.forEach(function (q) {
      var h = 90 + q.m * 0.4; g.save(); g.translate(q.x, q.y); if (q.et === 1) { g.rotate(0.9 * Math.min(1, q.u * 4)); }
      recipient(g, -62, -h - 40, 124, h + 40, q.m * 0.8 * (1 - q.u) + (q.u < 1 ? 8 : 0), teinte(q.t)); g.restore();
      if (q.et === 1 && q.u > 0.05) { g.fillStyle = teinte(q.t); g.fillRect(C.x + 60, C.y - 40, 14, C.h - m * 0.8 + 40); }
      if (q.et !== 1 && q.u < 1) { etiquette(g, q.m + ' g', q.x, q.y - 34, 24); etiquette(g, q.t + ' °C', q.x, q.y - h - 74, 28, q.t >= 50 ? '#ffd0c4' : '#d3efff'); }
    });
  };
  s.bas = function (x, y) { for (var i = 0; i < 2; i++) { var q = v[i]; if (!q.et && Math.abs(x - q.x) < 90 && y > q.y - 250 && y < q.y + 30) { pris = q; dx = x - q.x; dy = y - q.y; return true; } } return false; };
  s.bouge = function (x, y) { if (!pris) return; pris.x = borne(x - dx, 60, D.W - 60); pris.y = borne(y - dy, 200, T); if (pris.x > C.x - 60) { pris.et = 1; pris = null; L.son('glou'); } };
  s.haut = function () { pris = null; };
  s.geste = function () { var q = !v[0].et ? v[0] : !v[1].et ? v[1] : null; if (!q || pris || v[0].et === 1 || v[1].et === 1) return []; return [{ de: [q.x, q.y - 90], a: [C.x + 60, C.y + 60] }]; };
  return s;
};

/* ───────── de l'eau de plus en plus salée ───────── */
S.satur = function () {
  var s = S.base('cuisine'), CX = 540, PAR = 12, o, n, tn, tombe, depot, V, max;
  s.essai = function (op) { o = op; n = 0; tn = 0; tombe = []; depot = 0; max = Math.floor(o.eau * 0.36 / PAR); V = { x: CX - (o.eau > 100 ? 165 : 115), y: 210, w: o.eau > 100 ? 330 : 230, h: T - 46 - 210 }; s.fini = false; s.resultat = null; };
  s.maj = function (dt) {
    var actif = false; tn = Math.max(0, tn - dt); if (tn) actif = true;
    tombe = tombe.filter(function (p) { actif = true; p.t += dt; p.y += (p.y > V.y + 60 ? 120 : 420) * dt; p.x += p.vx * dt; return p.y < T - 58 && !(p.d && p.t > 0.9); });
    var but = Math.max(0, n - max); if (Math.abs(depot - but) > 0.01) { actif = true; depot += (but - depot) * Math.min(1, 2.5 * dt); if (Math.abs(depot - but) <= 0.02) depot = but; }
    if (!actif && (o.but === 'masse' ? n === o.n : n > max)) s.fin(o.but === 'masse' ? String(o.eau + n * PAR) : o.but === 'limite' ? 'non' : String(max));
    return actif;
  };
  s.dessine = function (g) {
    D.rr(g, V.x - 30, T - 46, V.w + 60, 46, 10); D.pf(g, '#e9edf2'); if (o.but === 'masse') ecranLCD(g, (o.eau + n * PAR) + ' g', CX, T - 22, 25);
    recipient(g, V.x, V.y, V.w, V.h, 190 + n * 2);
    if (depot > 0.02) { g.fillStyle = '#fff'; g.beginPath(); g.moveTo(CX - 60 - depot * 24, T - 50); g.quadraticCurveTo(CX, T - 54 - depot * 44, CX + 60 + depot * 24, T - 50); g.closePath(); D.pf(g, '#ffffff', 3); }
    tombe.forEach(function (p) { g.globalAlpha = p.d ? borne(1.1 - p.t, 0, 1) : 1; g.fillStyle = '#fff'; g.fillRect(p.x - 4, p.y - 4, 8, 8); g.strokeStyle = 'rgba(43,33,64,.5)'; g.lineWidth = 1.5; g.strokeRect(p.x - 4, p.y - 4, 8, 8); }); g.globalAlpha = 1;
    etiquette(g, o.eau + ' g d’eau', CX, V.y - 34, 25); etiquette(g, n + (n > 1 ? ' cuillères' : ' cuillère') + ' de sel', 835, 190, 25); if (n) etiquette(g, n + ' × 12 g = ' + n * PAR + ' g', 835, 252, 24, '#fff0c2');
    g.save(); g.translate(tn ? CX - 90 : 170, tn ? V.y - 60 : 400); g.rotate(tn ? -0.7 : 0); g.scale(-1.5, 1.5); D.cuillere(g, tn && tn < 0.35 ? null : '#ffffff'); g.restore(); if (!tn) etiquette(g, 'sel : 12 g', 170, 460, 23);
  };
  s.bas = function (x, y) {
    if (tn || s.fini || tombe.length || dist(x, y, 170, 410) > 130) return false;
    n++; tn = 0.7; L.son('sable'); for (var i = 0; i < 26; i++) tombe.push({ x: CX - 20 + Math.random() * 40, y: V.y - 60 - Math.random() * 60, vx: (Math.random() - 0.5) * 90, t: 0, d: n <= max }); return true;
  };
  s.geste = function () { return tn || s.fini || tombe.length ? [] : [{ tap: [170, 410] }]; };
  return s;
};

/* ───────── serrer ou détendre un gaz : volume et pression ───────── */
S.piston = function () {
  var s = S.base('labo'), X0 = 115, PX = 5, CY = 370, o, V, pris, off, grains = [], i, t;
  for (i = 0; i < 24; i++) grains.push({ a: Math.random(), b: Math.random(), p: Math.random() * 6.28 });
  s.essai = function (op) { o = op; V = 60; pris = false; t = 0; s.fini = false; s.resultat = null; };
  s.maj = function (dt) { if (!L.calme || pris) t += dt * 2; if (!pris && !s.fini && Math.abs(V - o.v) <= 1.5) { V = o.v; s.fin(nb(60 / o.v)); } return pris || !s.fini && !L.calme; };
  s.dessine = function (g) {
    var x = X0 + V * PX, p = 60 / V;
    D.rr(g, X0 - 30, CY - 26, 34, 52, 8); D.pf(g, '#6b6480'); g.fillStyle = 'rgba(255,255,255,.5)'; g.fillRect(X0, CY - 70, 650, 140); g.fillStyle = 'rgba(255,190,90,' + borne(0.14 * p, 0.05, 0.5) + ')'; g.fillRect(X0, CY - 70, x - X0, 140);
    grains.forEach(function (q) { D.rond(g, X0 + 12 + (x - X0 - 30) * (0.5 + 0.5 * Math.sin(q.p + t * (0.6 + q.a))), CY - 56 + 112 * (0.5 + 0.5 * Math.sin(q.p * 3 + t * (0.5 + q.b))), 6); D.pf(g, '#ff9d3c', 2.5); });
    D.rr(g, x, CY - 68, 26, 136, 6); D.pf(g, '#3d7bea'); D.rr(g, x + 26, CY - 14, 190, 28, 6); D.pf(g, '#c9d2e0'); D.rr(g, x + 208, CY - 56, 26, 112, 10); D.pf(g, '#ff6b5e');
    D.trait(g, 6); g.beginPath(); g.moveTo(X0 + 650, CY - 70); g.lineTo(X0, CY - 70); g.lineTo(X0, CY + 70); g.lineTo(X0 + 650, CY + 70); g.stroke();
    for (var k = 1; k <= 12; k++) { D.trait(g, 3, '#5b5478'); g.beginPath(); g.moveTo(X0 + k * 10 * PX, CY + 70); g.lineTo(X0 + k * 10 * PX, CY + (k % 3 ? 82 : 92)); g.stroke(); if (k % 2 === 0) D.texte(g, String(k * 10), X0 + k * 10 * PX, CY + 108, 20); } D.texte(g, 'mL', X0 + 645, CY + 108, 20);
    D.trait(g, 5, '#ef4d4d'); g.save(); g.setLineDash([10, 9]); g.beginPath(); g.moveTo(X0 + o.v * PX, CY - 96); g.lineTo(X0 + o.v * PX, CY + 70); g.stroke(); g.restore(); etiquette(g, 'jusqu’ici : ' + o.v + ' mL', X0 + o.v * PX - 20, CY - 118, 22, '#ffd0c4');
    D.rond(g, 850, 150, 78); D.pf(g, '#fffaf0'); g.save(); g.translate(850, 150); g.rotate(-1.75 + borne(p, 0, 4) * 0.875); D.poly(g, [0, -62, 6, 4, -6, 4]); D.pf(g, '#ef4d4d', 2); g.restore(); ecranLCD(g, nb(p) + (Math.round(p * 10) >= 20 ? ' bars' : ' bar'), 850, 200, 24); D.texte(g, 'pression', 850, 52, 24);
    etiquette(g, 'air enfermé : ' + Math.round(V) + ' mL', 330, 180, 25);
  };
  s.bas = function (x, y) { var px = X0 + V * PX; if (s.fini || Math.abs(y - CY) > 110 || x < px - 60 || x > px + 270) return false; pris = true; off = x - px; return true; };
  s.bouge = function (x) { if (!pris) return; var v = borne((x - off - X0) / PX, 15, 126); if (Math.floor(v / 8) !== Math.floor(V / 8)) L.son('pfff'); V = v; };
  s.haut = function () { pris = false; if (Math.abs(V - o.v) < 6) V = o.v; };
  s.geste = function () { if (pris || s.fini) return []; var x = X0 + V * PX + 120; return [{ de: [x, CY], a: [x + (o.v - V) * PX, CY] }]; };
  return s;
};

/* ───────── trier un mélange : l'aimant, l'eau et le filtre, l'évaporation ───────── */
S.tri = function () {
  var s = S.base('labo'), o, tas, eauSel, anim, mot, grains;
  var C = { fer: '#4d5163', sable: '#e0ad62', sel: '#ffffff' }, NOM = { fer: 'fer', sable: 'sable', sel: 'sel' }, LIEU = { bol: [500, 440], fer: [170, 250], filtre: [500, 210], eau: [830, 440], sel: [830, 250] };
  function va(q, lieu) { grains.forEach(function (p) { if (p.q === q) { p.lieu = lieu; var c = LIEU[lieu]; p.bx = c[0] + p.dx; p.by = c[1] + p.dy; } }); }
  function reussi() { return ['fer', 'sable', 'sel'].every(function (k) { var l = tas[k]; return !l || !['fer', 'sable', 'sel'].some(function (j) { return j !== k && tas[j] === l; }) && !(l === 'eau'); }); }
  function agit(nom) {
    if (s.fini || anim) return; mot = '';
    if (nom === 'aimant') { if (tas.fer && tas.fer !== 'fer') { tas.fer = 'fer'; va('fer', 'fer'); L.son('clac'); } else mot = 'L’aimant n’attire ici que le fer. Il ne prend ni le sable, ni le sel.'; }
    else if (nom === 'filtre') {
      if (eauSel || tas.sable === 'filtre') mot = 'C’est déjà filtré. Regarde ce qu’il reste dans l’eau.';
      else { if (tas.sel) { tas.sel = 'eau'; eauSel = true; va('sel', 'eau'); } ['sable', 'fer'].forEach(function (k) { if (tas[k] === 'bol') { tas[k] = 'filtre'; va(k, 'filtre'); } }); L.son('glou'); }
    } else if (!eauSel) mot = tas.sel ? 'Il n’y a pas encore d’eau à faire évaporer. Commence par dissoudre le sel dans l’eau.' : 'Il n’y a pas d’eau à faire évaporer ici.';
    else { eauSel = false; tas.sel = 'sel'; va('sel', 'sel'); L.son('bulle'); }
    if (mot) { L.son('oups'); L.dit(mot); } else anim = 1.1;
  }
  s.boutons = [{ mot: 'Aimant', fn: function () { agit('aimant'); } }, { mot: 'Eau + filtre', fn: function () { agit('filtre'); } }, { mot: 'Évaporer', fn: function () { agit('evapore'); } }];
  s.essai = function (op) {
    o = op; tas = {}; eauSel = false; anim = 0; grains = []; o.dans.forEach(function (k, j) { tas[k] = 'bol'; for (var i = 0; i < 34; i++) { var u = Math.random() * 6.28, r = Math.sqrt(Math.random()); grains.push({ q: k, dx: Math.cos(u) * r * 84, dy: Math.sin(u) * r * 26, x: 0, y: 0 }); } });
    o.dans.forEach(function (k) { va(k, 'bol'); }); grains.forEach(function (p) { p.x = p.bx; p.y = p.by; }); for (var i = grains.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), x = grains[i]; grains[i] = grains[j]; grains[j] = x; }
    s.fini = false; s.resultat = null;
  };
  s.maj = function (dt) {
    var actif = false; if (anim) { anim = Math.max(0, anim - dt); actif = true; }
    grains.forEach(function (p) { var x = vers(p.x, p.bx, 5, dt), y = vers(p.y, p.by, 5, dt); if (x !== p.x || y !== p.y) actif = true; p.x = x; p.y = y; });
    if (!actif && !anim && reussi()) s.fin(o.r); return actif;
  };
  function assiette(g, l, titre) { var c = LIEU[l]; D.ell(g, c[0], c[1] + 14, 128, 46); D.pf(g, '#fffaf0'); D.ell(g, c[0], c[1] + 10, 104, 34); D.pf(g, '#e9edf2', 3); if (titre) etiquette(g, titre, c[0], c[1] + 76, 22); }
  s.dessine = function (g) {
    var c = LIEU.bol; var reste = o.dans.filter(function (k) { return tas[k] === 'bol'; }); assiette(g, 'bol', '');
    if (o.dans.indexOf('fer') >= 0) { assiette(g, 'fer', tas.fer === 'fer' ? 'fer' : ''); if (tas.fer === 'fer') { g.save(); g.translate(170, 150); D.aimantU(g, 0.8); g.restore(); } }
    c = LIEU.filtre; D.poly(g, [c[0] - 128, c[1] - 40, c[0] + 128, c[1] - 40, c[0] + 34, c[1] + 82, c[0] - 34, c[1] + 82]); D.pf(g, '#f4ead2'); etiquette(g, tas.sable === 'filtre' ? tas.fer === 'filtre' ? 'filtre : sable et fer' : 'filtre : sable' : 'filtre', c[0], c[1] - 66, 22);
    if (o.dans.indexOf('sel') >= 0) { recipient(g, LIEU.eau[0] - 110, 370, 220, T - 370, eauSel ? 110 : 12); etiquette(g, eauSel ? 'eau salée' : 'verre', LIEU.eau[0], T + 30, 22); assiette(g, 'sel', tas.sel === 'sel' ? 'sel' : ''); if (anim && tas.sel === 'sel') D.vapeur(g, 830, 360, 4); }
    grains.forEach(function (p) { g.globalAlpha = p.lieu === 'eau' ? 0.25 : 1; g.fillStyle = C[p.q]; g.fillRect(p.x - 5, p.y - 5, 10, 10); g.strokeStyle = 'rgba(43,33,64,.6)'; g.lineWidth = 1.5; g.strokeRect(p.x - 5, p.y - 5, 10, 10); }); g.globalAlpha = 1;
    if (reste.length) etiquette(g, reste.map(function (k) { return NOM[k]; }).join(' + '), 500, 360, 24, '#fff0c2');
  };
  s.geste = function () { if (s.fini || anim) return []; return [{ bouton: tas.fer && tas.fer !== 'fer' ? 0 : tas.sable === 'bol' ? 1 : 2 }]; };
  return s;
};

/* ───────── l'électroaimant : un clou, un fil enroulé, une pile ───────── */
S.bobine = function () {
  var s = S.base('labo'), o, ferme, u, change, N = 14, trom = [], i, attend;
  for (i = 0; i < N; i++) trom.push({ x: 250 + D.alea(i) * 330, y: T - 26, k: i });
  s.essai = function (op) { o = op; ferme = !!o.ferme; u = ferme ? 1 : 0; change = false; attend = 0; s.fini = false; s.resultat = null; };
  s.maj = function (dt) { var but = ferme ? 1 : 0, actif = Math.abs(u - but) > 0.005; u = actif ? u + (but - u) * Math.min(1, 5 * dt) : but; if (!actif && change) { attend += dt; actif = attend < 0.5; if (!actif) s.fin(o.r); } return actif; };
  s.dessine = function (g) {
    var x, y, k, n = Math.max(6, Math.round(o.tours / 12)), XC = 420, YC = 200, inv = o.inverse && ferme;
    D.trait(g, 9, '#d98a3a'); g.beginPath(); g.moveTo(302, YC + 26); g.lineTo(302, 300); g.lineTo(120, 300); g.lineTo(120, T - 12); g.lineTo(740, T - 12); g.moveTo(536, YC - 26); g.lineTo(536, 100); g.lineTo(900, 100); g.lineTo(900, 334); g.lineTo(836, 334); g.moveTo(746, 334); g.lineTo(700, 334); g.lineTo(700, 376); g.lineTo(755, 376); g.lineTo(755, 392); g.stroke();
    D.rr(g, 210, YC - 17, 420, 34, 8); D.pf(g, '#a9b1c2'); D.rr(g, 180, YC - 38, 36, 76, 8); D.pf(g, '#a9b1c2');
    for (k = 0; k < n; k++) { x = 300 + (k + 0.5) * 240 / n; D.trait(g, Math.max(5, 150 / n)); g.beginPath(); g.moveTo(x - 4, YC - 30); g.quadraticCurveTo(x + 10, YC, x - 4, YC + 30); g.stroke(); D.trait(g, Math.max(3, 150 / n - 5), '#e8944a'); g.stroke(); }
    etiquette(g, o.tours + ' tours de fil', XC - 22, YC - 70, 24); if (ferme) { D.texte(g, inv ? 'S' : 'N', 612, YC + 2, 28, '#ef4d4d'); }
    for (k = 0; k < o.piles; k++) { D.rr(g, 720 + k * 76, 400, 70, 116, 10); D.pf(g, '#ffc93c'); D.rr(g, 742 + k * 76, 388, 26, 14, 4); D.pf(g, '#c9d2e0', 4); D.texte(g, o.inverse ? '−' : '+', 755 + k * 76, 428, 34); D.texte(g, o.inverse ? '+' : '−', 755 + k * 76, 490, 34); }
    g.save(); g.translate(790, 330); D.rr(g, -70, 0, 140, 36, 10); D.pf(g, '#fffaf0'); D.trait(g, 14); g.beginPath(); g.moveTo(-44, 4); if (ferme) g.lineTo(44, 4); else g.lineTo(28, -48); g.stroke(); D.rond(g, -44, 4, 11); D.pf(g, '#ff6b5e'); D.rond(g, 44, 4, 11); D.pf(g, ferme ? '#42c6a5' : '#ff6b5e'); g.restore(); etiquette(g, ferme ? 'courant : oui' : 'courant : non', 790, 258, 22, ferme ? '#c9f3e6' : '#ffd0c4');
    trom.forEach(function (t, i) { var pris = i < o.n ? u : 0; x = t.x + (560 + (i % 4) * 22 - t.x) * pris; y = t.y + (YC + 34 + Math.floor(i / 4) * 34 - t.y) * pris; g.save(); g.translate(x, y); g.rotate(pris * 1.2 + D.alea(i + 40) * 3 * (1 - pris)); g.scale(0.42, 0.42); O.trombone.d(g); g.restore(); });
    if (o.avant) etiquette(g, o.avant, 290, 70, 22, '#fff0c2');
  };
  s.bas = function (x, y) { if (change || dist(x, y, 790, 320) > 120) return false; ferme = !ferme; change = true; L.son('clac'); return true; };
  s.geste = function () { return change ? [] : [{ tap: [790, 330] }]; };
  return s;
};

/* ───────── l'enquête : comparer deux essais où une seule chose change ───────── */
S.enquete = function () {
  var s = S.base('labo'), o, sel, duel, t, X = [140, 380, 620, 860];
  function duree(c) { return 120 / (c.t > 40 ? 2 : 1) / (c.r ? 4 : 1); }
  function differe(a, b) { return ['t', 'r', 'g'].filter(function (k) { return a[k] !== b[k]; }); }
  var DIT = { t: 'la température', r: 'la cuillère qui remue', g: 'la quantité de sucre' };
  s.essai = function (op) { o = op; sel = []; duel = false; t = 0; s.fini = false; s.resultat = null; };
  s.maj = function (dt) { if (!duel || s.fini) return false; t += dt * 45; var m = Math.max(duree(o.v[sel[0]]), duree(o.v[sel[1]])); if (t >= m) { t = m; s.fin('ok'); } return true; };
  s.dessine = function (g) {
    o.v.forEach(function (c, i) {
      var x = X[i], on = sel.indexOf(i) >= 0, u = duel && on ? Math.min(1, t / duree(c)) : 0, k; g.save(); if (duel && !on) g.globalAlpha = 0.35;
      D.rr(g, x - 106, 96, 212, 418, 20); D.pf(g, on ? '#fff0c2' : '#fffaf0', on ? 8 : 4);
      recipient(g, x - 62, 290, 124, 150, 104, c.t > 40 ? '#ffc7b5' : '#a9e1f7'); if (c.t > 40) D.vapeur(g, x, 286, 3);
      for (k = 0; k < c.g * 5; k++) { if (k / (c.g * 5) < u) continue; g.fillStyle = '#fff'; g.fillRect(x - 40 + (k % 6) * 14, 422 - Math.floor(k / 6) * 13, 11, 11); g.strokeStyle = 'rgba(43,33,64,.6)'; g.lineWidth = 1.5; g.strokeRect(x - 40 + (k % 6) * 14, 422 - Math.floor(k / 6) * 13, 11, 11); }
      if (c.r) { D.trait(g, 13); g.beginPath(); g.moveTo(x + 12, 410); g.lineTo(x + 40, 262); g.stroke(); D.trait(g, 6, '#c9d2e0'); g.stroke(); }
      D.texte(g, 'ABCD'.charAt(i), x, 128, 38); D.texte(g, 'eau à ' + c.t + ' °C', x, 172, 31); D.texte(g, c.g + (c.g > 1 ? ' sucres' : ' sucre'), x, 208, 31); D.texte(g, c.r ? 'on remue' : 'sans remuer', x, 244, 31);
      if (duel && on) ecranLCD(g, Math.round(Math.min(t, duree(c))) + ' s', x, 478, 32); g.restore();
    });
  };
  s.bas = function (x, y) {
    if (duel || y < 90 || y > 530) return false; var i = -1; X.forEach(function (c, k) { if (Math.abs(x - c) < 112) i = k; }); if (i < 0) return false;
    var j = sel.indexOf(i); if (j >= 0) { sel.splice(j, 1); return true; } sel.push(i); L.son('clic');
    if (sel.length === 2) {
      var d = differe(o.v[sel[0]], o.v[sel[1]]);
      if (d.length === 1 && d[0] === o.but) { duel = true; L.son('ding'); }
      else { L.son('oups'); L.dit(d.length > 1 ? 'Entre ces deux verres, plusieurs choses changent : ' + d.map(function (k) { return DIT[k]; }).join(' et ') + '. On ne saura pas laquelle a compté.' : 'Une seule chose change, mais c’est ' + DIT[d[0]] + '. Ce n’est pas notre question.'); sel = []; }
    }
    return true;
  };
  s.geste = function () { if (duel) return []; for (var i = 0; i < 4; i++) for (var j = i + 1; j < 4; j++) { var d = differe(o.v[i], o.v[j]); if (d.length === 1 && d[0] === o.but) return [{ tap: [X[sel.indexOf(i) >= 0 ? j : i], 300] }]; } return []; };
  return s;
};

/* ───────── la tour de liquides : le plus lourd (à volume égal) en bas ───────── */
S.tour = function () {
  var s = S.base('labo'), E = { x: 560, y: 110, w: 220, h: T - 110 }, H = 118, o, l, q, pris, dx, dy, verse;
  var LIQ = [{ k: 'huile', nom: 'huile', m: 92, c: '#ffd95a' }, { k: 'eau', nom: 'eau', m: 100, c: '#8fd4f5' }, { k: 'miel', nom: 'miel', m: 140, c: '#d98a2b' }];
  s.essai = function (op) { o = op; pris = null; verse = 0; l = LIQ.map(function (x, i) { return { x: x, u: o.cube ? 1 : 0, i: i }; }); q = o.cube ? { x: 200, y: T - 48, et: 'table', vy: 0 } : null; s.fini = false; s.resultat = null; };
  function dessus(i) { var y = T; for (var k = 2; k > i; k--) y -= H * l[k].u; return y; } // le bas de la couche i
  function arret() { for (var i = 0; i < 3; i++) if (o.cube.m < l[i].x.m) return dessus(i) - H; return T - 48; } // flotte sur la première couche plus lourde que lui
  s.maj = function (dt) {
    var actif = false; l.forEach(function (c) { if (c.v && c.u < 1) { actif = true; c.u = Math.min(1, c.u + dt / 0.9); } });
    if (q) { if (q.et === 'eau') { var y = o.cube.m < 92 ? T - 3 * H - 10 : arret(), v = vers(q.y, y, 2.2, dt); if (v !== q.y) actif = true; q.y = v; q.x = vers(q.x, E.x + E.w / 2, 6, dt); if (!actif) s.fin(o.r); } else if (q.et === 'table' && !pris) { var x = vers(q.x, 200, 8, dt), z = vers(q.y, T - 48, 8, dt); if (x !== q.x || z !== q.y) actif = true; q.x = x; q.y = z; } }
    else if (!actif && l.every(function (c) { return c.u === 1; })) s.fin('miel');
    return actif;
  };
  s.dessine = function (g) {
    g.fillStyle = 'rgba(255,255,255,.35)'; g.fillRect(E.x, E.y, E.w, E.h); g.save(); D.interieur(g, E.x, E.y, E.w, E.h); g.clip();
    for (var i = 2; i >= 0; i--) { var b = dessus(i), h = H * l[i].u; if (h > 1) { g.fillStyle = l[i].x.c; g.fillRect(E.x, b - h, E.w, h + 1); D.trait(g, 4, 'rgba(255,255,255,.8)'); g.beginPath(); g.moveTo(E.x, b - h); g.lineTo(E.x + E.w, b - h); g.stroke(); } }
    g.restore(); if (q) bloc(g, q.x, q.y, o.cube.c, null, 84); if (q) { D.texte(g, o.cube.m + ' g', q.x, q.y - 8, 28); D.texte(g, '100 mL', q.x, q.y + 20, 20); }
    D.verre(g, E.x, E.y, E.w, E.h); l.forEach(function (c, i) { if (c.u > 0.9) etiquette(g, c.x.nom + ' : ' + c.x.m + ' g', E.x + E.w + 112, dessus(i) - H / 2, 22); });
    if (!q) l.forEach(function (c, i) { if (c.v) return; var x = 110 + i * 150; g.save(); g.translate(x, T - 110); D.bouteille(g, c.x.c, c.x.nom); g.restore(); etiquette(g, c.x.m + ' g', x, T + 30, 24); });
    if (!q) etiquette(g, '100 mL de chaque liquide', 250, 200, 24, '#fff0c2'); else etiquette(g, '100 mL de chaque liquide', 250, 160, 24, '#fff0c2');
  };
  s.bas = function (x, y) {
    if (q) { if (q.et === 'table' && dist(x, y, q.x, q.y) < 90) { pris = q; dx = x - q.x; dy = y - q.y; return true; } return false; }
    for (var i = 0; i < 3; i++) if (!l[i].v && Math.abs(x - 110 - i * 150) < 74 && y > T - 260) { l[i].v = 1; L.son('glou'); return true; } return false;
  };
  s.bouge = function (x, y) { if (pris) { q.x = borne(x - dx, 50, D.W - 50); q.y = borne(y - dy, 50, T - 48); } };
  s.haut = function () { if (!pris) return; pris = null; if (Math.abs(q.x - E.x - E.w / 2) < 150) { q.et = 'eau'; L.son('plouf'); } };
  s.geste = function () { if (s.fini) return []; if (q) return q.et === 'table' && !pris ? [{ de: [q.x, q.y], a: [E.x + E.w / 2, 120] }] : []; for (var i = 0; i < 3; i++) if (!l[i].v) return [{ tap: [110 + i * 150, T - 110] }]; return []; };
  return s;
};
})();
