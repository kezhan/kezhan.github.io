// The seven simulations added for the first school years (K52): who drinks the water, the sand castle, the wool, the same water
// in another glass, the bath at the right temperature, the "empty" glass under water, the washing. Same contract as sims-eau.js.
(function () {
'use strict';
var D = window.D, O = D.O, S = window.S, L = window.Labo, T = D.TABLE, borne = S.borne, dist = S.dist;
function ici(g, x, y, f) { g.save(); g.translate(x, y); f(g); g.restore(); }
function goutte(g, x, y, r) { g.beginPath(); g.moveTo(x, y - r * 1.5); g.bezierCurveTo(x + r * 1.3, y, x + r, y + r, x, y + r); g.bezierCurveTo(x - r, y + r, x - r * 1.3, y, x, y - r * 1.5); D.pf(g, '#7fd0f2', Math.max(2, r / 4)); }
function vers(q, x, y, v, dt) { q.x += (x - q.x) * Math.min(1, v * dt); q.y += (y - q.y) * Math.min(1, v * dt); return Math.abs(q.x - x) + Math.abs(q.y - y) > 1.5; }
// one thing that the finger carries: q.x, q.y its centre
function porter(s, quoi, lacher) {
  var pris = null, dx = 0, dy = 0;
  s.bas = function (x, y) { var q = quoi(x, y); if (!q) return false; if (q === true) return true; pris = q; dx = x - q.x; dy = y - q.y; return true; };
  s.bouge = function (x, y) { if (pris) { pris.x = borne(x - dx, 60, D.W - 60); pris.y = borne(y - dy, 60, T - 20); if (pris.suit) pris.suit(); } };
  s.haut = function (x, y, annule) { var q = pris; pris = null; if (q && lacher) lacher(q, annule); };
  s.tient = function () { return pris; };
  s.lachetout = function () { pris = null; };
}

/* ───────── pictures for the answers and the list (a square of 100, centred) ───────── */
function picto(k, d) { O[k] = { k: k, nom: k, w: 100, h: 100, rho: 1, m: 1, d: d }; }
function eponge(g, w, h, eau) {
  D.rr(g, -w / 2, -h / 2, w, h, 16); D.pf(g, '#ffd25e');
  if (eau > 0) { g.save(); D.rr(g, -w / 2 + 3, -h / 2 + 3, w - 6, h - 6, 14); g.clip(); g.fillStyle = 'rgba(70,160,225,.55)'; g.fillRect(-w / 2, -h / 2, w, h * Math.min(1, eau)); g.restore(); }
  g.fillStyle = 'rgba(160,105,20,.45)'; for (var i = 0; i < 22; i++) { D.ell(g, -w / 2 + 16 + D.alea(i) * (w - 32), -h / 2 + 12 + D.alea(i + 30) * (h - 24), 4 + D.alea(i + 60) * 6, 3 + D.alea(i + 60) * 4); g.fill(); }
}
picto('eponge', function (g) { eponge(g, 90, 56, 0); });
picto('boit', function (g) { g.translate(0, 16); eponge(g, 84, 46, 0.7); goutte(g, 0, -46, 9); });
picto('glisse', function (g) { D.rr(g, -42, 10, 84, 22, 8); D.pf(g, '#ff8a5c', 4); goutte(g, -22, -6, 9); goutte(g, 20, -8, 9); goutte(g, 46, 24, 8); });
function chateau(g, e) { // e: 1 stands, 0 flat heap
  if (e < 1) { var h = 40 + 90 * e, w = 150 - 60 * e; g.beginPath(); g.moveTo(-w, 0); g.quadraticCurveTo(-w * 0.3, -h * 1.3, 0, -h); g.quadraticCurveTo(w * 0.3, -h * 1.3, w, 0); g.closePath(); D.pf(g, '#e9c27d'); return; }
  D.poly(g, [-82, 0, -66, -130, -40, -130, -40, -112, -14, -112, -14, -130, 14, -130, 14, -112, 40, -112, 40, -130, 66, -130, 82, 0]); D.pf(g, '#d3a055');
  g.fillStyle = 'rgba(110,70,20,.3)'; for (var i = 0; i < 26; i++) { D.rond(g, -60 + D.alea(i) * 120, -12 - D.alea(i + 40) * 92, 2.4); g.fill(); }
}
picto('tient', function (g) { g.translate(0, 38); g.scale(0.5, 0.56); chateau(g, 1); });
picto('tombe', function (g) { g.translate(0, 24); g.scale(0.3, 0.5); chateau(g, 0); });
function gant(g, al) { // a big woollen mitten, opening at the bottom
  g.save(); g.globalAlpha = al === undefined ? 1 : al; g.beginPath(); g.moveTo(-62, 70); g.lineTo(-66, -30); g.bezierCurveTo(-64, -112, 44, -112, 46, -34); g.bezierCurveTo(66, -74, 104, -48, 84, -14); g.lineTo(54, 34); g.lineTo(54, 70); g.closePath(); D.pf(g, '#e0524a');
  D.trait(g, 4, 'rgba(255,255,255,.65)'); for (var i = 0; i < 4; i++) { g.beginPath(); for (var k = 0; k <= 8; k++) g[k ? 'lineTo' : 'moveTo'](-58 + k * 12.5, -58 + i * 26 + (k % 2 ? -7 : 7)); g.stroke(); }
  D.rr(g, -72, 52, 136, 30, 10); D.pf(g, '#fffaf0'); g.restore();
}
picto('gant', function (g) { g.scale(0.5, 0.5); gant(g); });
function verreEau(g, w, h, niv, vide) { // standing on (0, 0)
  g.fillStyle = 'rgba(255,255,255,.4)'; g.fillRect(-w / 2, -h, w, h); if (niv > 0.5) { g.save(); D.interieur(g, -w / 2, -h, w, h); g.clip(); g.fillStyle = vide || '#7fd0f2'; g.fillRect(-w / 2, -niv, w, niv); g.fillStyle = 'rgba(255,255,255,.9)'; g.fillRect(-w / 2, -niv - 2, w, 5); g.restore(); } D.verre(g, -w / 2, -h, w, h);
}
picto('plusdeau', function (g) { goutte(g, 0, 8, 30); });
picto('moinsdeau', function (g) { goutte(g, 0, 8, 11); });
picto('pareildeau', function (g) { goutte(g, -24, 6, 17); goutte(g, 24, 6, 17); });
picto('verres', function (g) { ici(g, -26, 40, function () { g.scale(0.5, 0.5); verreEau(g, 56, 160, 124); }); ici(g, 20, 40, function () { g.scale(0.5, 0.5); verreEau(g, 110, 80, 62); }); });
picto('bain', function (g) { g.beginPath(); g.moveTo(-44, -4); g.lineTo(44, -4); g.quadraticCurveTo(42, 34, 20, 34); g.lineTo(-20, 34); g.quadraticCurveTo(-42, 34, -44, -4); D.pf(g, '#fffaf0', 4); D.trait(g, 4, '#8fb9c9'); [-22, 0, 22].forEach(function (x) { g.beginPath(); g.moveTo(x, -12); g.bezierCurveTo(x - 9, -20, x + 9, -30, x, -40); g.stroke(); }); });
picto('chaude', function (g) { goutte(g, 0, 8, 30); ici(g, 0, 12, function () { D.flamme(g, 0, 2, 13); }); });
picto('froide', function (g) { goutte(g, 0, 8, 30); D.flocon(g, 0, 10, 17, '#fff'); });
function papier(g, mouille) { D.poly(g, [-34, 6, -28, -22, -4, -30, 24, -26, 36, 0, 26, 24, -2, 30, -26, 24]); D.pf(g, mouille ? '#9db7c9' : '#fffdf4', 4); D.trait(g, 2.5, 'rgba(43,33,64,.45)'); g.beginPath(); g.moveTo(-20, -12); g.lineTo(4, 4); g.lineTo(22, -12); g.moveTo(-14, 16); g.lineTo(4, 4); g.lineTo(16, 18); g.stroke(); if (mouille) { goutte(g, -18, 38, 6); goutte(g, 14, 42, 6); } }
picto('sec', function (g) { papier(g, 0); });
picto('mouille', function (g) { g.translate(0, -8); papier(g, 1); });
picto('cloche', function (g) { g.save(); g.rotate(Math.PI); D.verre(g, -28, -34, 56, 70); g.restore(); ici(g, 0, -6, function () { g.scale(0.6, 0.6); papier(g, 0); }); g.fillStyle = 'rgba(70,160,225,.5)'; g.fillRect(-46, 30, 92, 14); });
picto('descend', function (g) { D.ell(g, 0, 30, 24, 10); D.pf(g, '#d69a5a', 4); D.trait(g, 6, '#2b8f5a'); g.beginPath(); g.moveTo(0, -38); g.lineTo(0, 8); g.moveTo(-12, -4); g.lineTo(0, 9); g.lineTo(12, -4); g.stroke(); });
picto('enhaut', function (g) { D.ell(g, 0, -20, 24, 10); D.pf(g, '#d69a5a', 4); D.trait(g, 5, '#3aa7e8'); g.beginPath(); g.moveTo(-44, -8); g.lineTo(44, -8); g.stroke(); });
function torchon(g, w, h, eau, c) { D.rr(g, -w / 2, 0, w, h, 8); D.pf(g, c || '#fff6df'); g.save(); D.rr(g, -w / 2 + 3, 3, w - 6, h - 6, 7); g.clip(); g.fillStyle = '#ef8d7e'; g.fillRect(-w / 2, h - 34, w, 9); g.fillRect(-w / 2, h - 19, w, 5); g.fillStyle = 'rgba(60,130,190,' + 0.5 * eau + ')'; g.fillRect(-w / 2, 0, w, h); g.restore(); }
function soleil(g, r) { D.trait(g, 6, '#ffb52e'); for (var i = 0; i < 10; i++) { var a = i * 0.6283; g.beginPath(); g.moveTo(Math.cos(a) * r * 1.25, Math.sin(a) * r * 1.25); g.lineTo(Math.cos(a) * r * 1.6, Math.sin(a) * r * 1.6); g.stroke(); } D.rond(g, 0, 0, r); D.pf(g, '#ffd75e'); }
function roule(g, eau) { D.ell(g, 0, 40, 62, 42); D.pf(g, '#fff6df'); g.fillStyle = 'rgba(60,130,190,' + 0.5 * eau + ')'; D.ell(g, 0, 40, 59, 39); g.fill(); D.trait(g, 4, '#ef8d7e'); g.beginPath(); g.arc(0, 40, 26, 0.4, 5); g.stroke(); }
function souffle(g, t) { D.trait(g, 5, 'rgba(58,140,200,.75)'); for (var i = 0; i < 3; i++) { var u = Math.sin(t * 4 + i) * 8; g.beginPath(); g.moveTo(-34 + u, -18 + i * 18); g.bezierCurveTo(-12 + u, -28 + i * 18, 10 + u, -8 + i * 18, 34 + u, -18 + i * 18); g.stroke(); } }
picto('soleil', function (g) { soleil(g, 24); });
picto('ombre', function (g) { D.ell(g, 0, -12, 34, 24); D.pf(g, '#74b56a', 4); D.rr(g, -6, 10, 12, 30, 3); D.pf(g, '#a8713d', 4); });
picto('vent', function (g) { souffle(g, 0); });
picto('calme', function (g) { g.translate(0, -34); g.scale(0.5, 0.5); torchon(g, 110, 130, 0); });
picto('etale', function (g) { g.translate(0, -34); g.scale(0.62, 0.55); torchon(g, 130, 120, 0); });
picto('boule', function (g) { g.translate(0, -24); g.scale(0.62, 0.62); roule(g, 0); });

/* ───────── ★ who drinks the water? the dropper above a thing ───────── */
var DESSUS = {
  eponge: { boit: 1, h: 110, d: function (g, e) { eponge(g, 300, 110, e); } },
  mouchoir: { boit: 1, h: 60, d: function (g, e) { D.rr(g, -150, -30, 300, 60, 8); D.pf(g, '#fffdf7'); g.save(); D.rr(g, -147, -27, 294, 54, 6); g.clip(); g.fillStyle = 'rgba(70,160,225,.45)'; D.ell(g, 0, -22, 190 * Math.min(1, e), 90 * Math.min(1, e)); g.fill(); g.restore(); D.trait(g, 2.5, 'rgba(43,33,64,.3)'); for (var i = -1; i < 2; i++) { g.beginPath(); g.moveTo(-140, i * 14); g.lineTo(140, i * 14); g.stroke(); } } },
  cire: { boit: 0, h: 60, d: function (g) { D.rr(g, -150, -30, 300, 60, 22); D.pf(g, '#ffc52e'); D.trait(g, 3, 'rgba(130,80,0,.5)'); g.beginPath(); g.moveTo(-132, 6); g.lineTo(132, 6); g.stroke(); [-80, 0, 80].forEach(function (x) { D.rond(g, x, 17, 7); D.pf(g, '#fffaf0', 3); }); D.reflet(g, -70, -17, 52, 5); } },
  assiette: { boit: 0, h: 44, d: function (g) { D.ell(g, 0, 0, 160, 22); D.pf(g, '#fffaf0'); D.ell(g, 0, -4, 104, 11); D.trait(g, 3.5, '#3aa7e8'); g.stroke(); } }
};
S.boit = function () {
  var s = S.base('labo'), OX = 640, m, P, gt, eau, n, t, flaque, dessus;
  porter(s, function (x, y) { return dist(x, y, P.x, P.y) < 110 || Math.abs(x - P.x) < 70 && Math.abs(y - P.y) < 150 ? P : null; });
  s.essai = function (o) { m = DESSUS[o.objet]; P = { x: 210, y: 300 }; gt = []; eau = 0; n = 0; t = 0; flaque = 0; dessus = T - m.h; s.lachetout(); s.fini = false; s.resultat = null; };
  function placee() { return Math.abs(P.x - OX) < 130 && P.y + 120 < dessus; }
  s.maj = function (dt) {
    var a = false; t += dt;
    if (placee() && n < 12) { a = true; if (t > 0.24) { t = 0; n++; gt.push({ x: P.x, y: P.y + 118, v: 60, c: 0 }); L.son('goutte'); } }
    gt = gt.filter(function (q) { a = true;
      if (q.c) { q.x += q.c * 230 * dt; if (Math.abs(q.x - OX) > 158) { q.y += 420 * dt; } if (q.y > T - 6) { flaque = Math.min(1, flaque + 0.12); return false; } return true; }
      q.v += 1500 * dt; q.y += q.v * dt; if (q.y < dessus - 4) return true; if (m.boit) { eau += 0.085; return false; } q.y = dessus - 8; q.c = (n % 2 ? 1 : -1); return true; });
    if (n >= 12 && !gt.length) s.fin(m.boit ? 'boit' : 'glisse'); return a;
  };
  s.dessine = function (g) {
    if (flaque) [-1, 1].forEach(function (c) { D.ell(g, OX + c * 200, T + 6, 74 * flaque, 12 * flaque); D.pf(g, '#9fdcf7', 3); });
    ici(g, OX, T - m.h / 2, function () { m.d(g, eau); }); gt.forEach(function (q) { goutte(g, q.x, q.y, 11); });
    ici(g, P.x, P.y, function () { D.rr(g, -22, -118, 44, 74, 22); D.pf(g, '#ef4d4d'); D.rr(g, -28, -50, 56, 18, 6); D.pf(g, '#fffaf0'); D.poly(g, [-17, -32, 17, -32, 17, 60, 6, 108, -6, 108, -17, 60]); D.pf(g, 'rgba(220,242,250,.9)'); g.fillStyle = '#7fd0f2'; var h = 78 * (1 - n / 13); D.poly(g, [-13, 62 - h, 13, 62 - h, 13, 60, 4, 102, -4, 102, -13, 60]); g.fill(); });
  };
  s.geste = function () { return placee() || s.fini || n >= 12 ? [] : [{ de: [P.x, P.y], a: [OX, dessus - 190] }]; };
  return s;
};

/* ───────── ★ the sand castle: dry sand or damp sand ───────── */
S.chateau = function () {
  var s = S.base('dehors'), PX = 660, SOL = T - 10, seau, pose, leve, e, mou, t;
  porter(s, function (x, y) { return !s.fini && !mou && dist(x, y, seau.x, seau.y) < 120 ? seau : null; }, function (q) {
    if (!pose) { if (Math.abs(q.x - PX) < 190) { pose = 1; t = 0; L.son('sable'); } else { q.x = 220; q.y = SOL - 76; } } else if (q.y < SOL - 190) { leve = 1; L.son('pouic'); } else if (!leve) { q.x = PX; q.y = SOL - 76; }
  });
  s.essai = function (o) { seau = { x: 220, y: SOL - 76 }; pose = leve = 0; e = 1; mou = 0; t = 0; s.sable = o.sable; s.lachetout(); s.fini = false; s.resultat = null; seau.suit = function () { if (pose) { seau.x = PX; seau.y = Math.min(seau.y, SOL - 76); if (seau.y < SOL - 235 && !leve) { leve = 1; L.son('pouic'); } } }; };
  s.maj = function (dt) {
    var a = false; t += dt;
    if (pose && !leve && !s.tient()) a = vers(seau, PX, SOL - 76, 9, dt); if (pose && t < 0.6) a = true;
    if (leve) { mou += dt; a = true; if (!s.tient()) vers(seau, 300, 210, 5, dt); if (s.sable === 'sec') { e = Math.max(0, 1 - mou * 1.5); if (mou < 0.6) L.son('sable'); } if (mou > 1.3) { s.fin(s.sable === 'sec' ? 'tombe' : 'tient'); if (!s.tient()) a = Math.abs(seau.x - 300) > 2; } }
    return a;
  };
  s.dessine = function (g) {
    D.ell(g, 500, SOL + 18, 470, 46); D.pf(g, '#f3d9a4', 4); if (!pose) { g.save(); g.setLineDash([12, 12]); D.trait(g, 4, 'rgba(43,33,64,.45)'); D.ell(g, PX, SOL + 4, 110, 18); g.stroke(); g.restore(); }
    if (leve) ici(g, PX, SOL + 4, function () { chateau(g, e); });
    ici(g, seau.x, seau.y, function () {
      var r = pose ? Math.PI * Math.min(1, t / 0.5) : 0; g.rotate(r); D.poly(g, [-94, -74, 94, -74, 72, 74, -72, 74]); D.pf(g, '#3d9be0'); D.trait(g, 5, 'rgba(255,255,255,.7)'); g.beginPath(); g.moveTo(-66, -46); g.lineTo(-54, 40); g.stroke();
      if (!pose) { g.beginPath(); g.moveTo(-90, -74); g.quadraticCurveTo(0, s.sable === 'sec' ? -130 : -104, 90, -74); g.closePath(); D.pf(g, s.sable === 'sec' ? '#f0cf92' : '#c48f47'); } else D.rr(g, -98, -84, 196, 16, 8), D.pf(g, '#2c7fc0');
    });
    if (s.sable !== 'sec' && !pose) { goutte(g, seau.x - 30, seau.y - 150, 11); goutte(g, seau.x + 26, seau.y - 162, 11); }
  };
  s.geste = function () { if (s.fini || leve) return []; return pose ? (t < 0.6 ? [] : [{ de: [PX, SOL - 76], a: [PX, SOL - 300] }]) : [{ de: [seau.x, seau.y], a: [PX, SOL - 90] }]; };
  return s;
};

/* ───────── 1: the wool: two ice cubes, or two hot drinks; one of them gets the mitten ───────── */
S.laine = function () {
  var s = S.base('cuisine'), X = [400, 760], choc, G, sur, run, t, f;
  porter(s, function (x, y) { if (sur >= 0 && !run && dist(x, y, 580, 130) < 80) { run = 1; L.son('tinte'); return true; } return sur < 0 && dist(x, y, G.x, G.y) < 120 ? G : null; }, function (q) {
    var k = Math.abs(q.x - X[0]) < Math.abs(q.x - X[1]) ? 0 : 1; if (Math.abs(q.x - X[k]) < 130) { sur = k; L.son('toc'); } else { q.x = 150; q.y = T - 90; }
  });
  s.essai = function (o) { choc = o.mode === 'chocolat'; G = { x: 150, y: T - 90 }; sur = -1; run = 0; t = 0; f = [0, 0]; s.lachetout(); s.fini = false; s.resultat = null; };
  s.maj = function (dt) {
    var a = false; if (sur >= 0) a = vers(G, X[sur], run && t > 4 ? T - 300 : T - 84, 7, dt);
    if (run) { t += dt; a = a || t < 5.2; if (t < 4) [0, 1].forEach(function (k) { f[k] = Math.min(1, t / 4) * (k === sur ? 0.3 : 0.92); }); if (t > 5) s.fin(choc ? 'laine' : 'nu'); if (t < 4 && Math.random() < dt * 4) L.son('goutte'); }
    return a;
  };
  s.dessine = function (g) {
    X.forEach(function (x, k) {
      D.ell(g, x, T - 6, 120, 15); D.pf(g, '#fffaf0');
      if (choc) { ici(g, x, T - 66, function () { O.chocolat.d(g); }); var n = 0.9 - 0.75 * f[k]; ici(g, x + 128, T - 150, function () { g.scale(0.8, 0.8); D.thermo(g, 260, n, n > 0.5 ? '#ef4d4d' : '#3aa7e8'); }); }
      else { if (f[k] > 0.05) { D.ell(g, x, T - 9, 105 * Math.sqrt(f[k]), 11); g.fillStyle = '#9fdcf7'; g.fill(); } var e = 1 - f[k] * 0.9; ici(g, x, T - 10 - 46 * 1.2 * e, function () { g.scale(1.2 * e, 1.2 * e); O.glacon.d(g); }); }
    });
    ici(g, G.x, G.y, function () { g.scale(1.25, 1.1); gant(g); });
    if (sur >= 0) ici(g, 580, 130, function () { D.rond(g, 0, 0, 62); D.pf(g, '#fffaf0'); D.trait(g, 7); var u = Math.min(1, t / 4) * 6.283 * 2; g.beginPath(); g.moveTo(0, 0); g.lineTo(Math.sin(u) * 42, -Math.cos(u) * 42); g.stroke(); D.trait(g, 9); g.beginPath(); g.moveTo(0, 0); g.lineTo(Math.sin(u / 12) * 26, -Math.cos(u / 12) * 26); g.stroke(); if (!run) { D.trait(g, 6, '#ffb52e'); D.rond(g, 0, 0, 74); g.stroke(); } });
  };
  s.geste = function () { return s.fini || run ? [] : sur < 0 ? [{ de: [G.x, G.y], a: [X[1], T - 90] }] : [{ tap: [580, 130] }]; };
  return s;
};

/* ───────── 1: the same water in another glass, and back again ───────── */
S.transvase = function () {
  var s = S.base('labo'), FORME = { tube: { w: 70, h: 330 }, plat: { w: 300, h: 110 } }, V = 130 * 120, A, B, C, et, t;
  porter(s, function (x, y) { var q = et === 0 ? A : et === 2 ? C : null; return q && Math.abs(x - q.x) < q.w / 2 + 50 && y > q.y - q.h - 40 && y < q.y + 50 ? q : null; }, function (q) { var autre = q === A ? C : A; if (Math.abs(q.x - autre.x) < autre.w / 2 + q.w / 2 + 70 && !s.fini) { et++; t = 0; L.son('glou'); } });
  s.essai = function (o) { B = { x: 140, y: T, w: 120, h: 210, v: V }; A = { x: 350, y: T, hx: 350, w: 120, h: 210, v: V, r: 0 }; var f = FORME[o.forme]; C = { x: 740, y: T, hx: 740, w: f.w, h: f.h, v: 0, r: 0 }; et = 0; t = 0; s.lachetout(); s.fini = false; s.resultat = null; };
  s.maj = function (dt) {
    var a = false;
    if (et === 1 || et === 3) { var q = et === 1 ? A : C, z = q === A ? C : A, haut = T - z.h - 40, c = q === A ? 1 : -1; a = true; t += dt; vers(q, z.x - c * (q.h * 0.55 + 20), haut, 8, dt); q.r = c * 1.25 * Math.min(1, t / 0.7); if (t > 0.6) { var d = Math.min(q.v, V * dt / 1.3); q.v -= d; z.v += d; } if (q.v <= 0 && t > 2) { et++; L.son('ding'); } }
    else [A, C].forEach(function (q) { if (q !== s.tient()) { q.r *= Math.max(0, 1 - 8 * dt); if (Math.abs(q.r) < 0.01) q.r = 0; if (vers(q, q.hx, T, 8, dt) || q.r) a = true; } });
    if (et === 4 && !a) s.fin('pareil'); return a;
  };
  function dv(g, q) { ici(g, q.x, q.y, function () { g.rotate(q.r || 0); verreEau(g, q.w, q.h, q.v / q.w * (q.r ? Math.max(0.2, 1 - Math.abs(q.r) * 0.3) : 1)); }); }
  s.dessine = function (g) {
    if (et === 0 || et === 4) { g.save(); g.setLineDash([12, 10]); D.trait(g, 4, '#e0524a'); g.beginPath(); g.moveTo(60, T - 130); g.lineTo(440, T - 130); g.stroke(); g.restore(); }
    dv(g, B); if ((et === 1 || et === 3) && t > 0.6) { var q = et === 1 ? A : C, z = et === 1 ? C : A; if (q.v > 0) { D.trait(g, 12, '#7fd0f2'); g.beginPath(); g.moveTo(z.x - (et === 1 ? 6 : -6), T - z.h - 46); g.lineTo(z.x, T - Math.max(8, z.v / z.w)); g.stroke(); } }
    if (et < 2) { dv(g, C); dv(g, A); } else { dv(g, A); dv(g, C); }
  };
  s.geste = function () { if (s.fini || s.tient()) return []; return et === 0 ? [{ de: [A.x, T - 100], a: [C.x - 90, T - C.h - 120 < 90 ? 130 : T - C.h - 60] }] : et === 2 && Math.abs(C.x - C.hx) < 4 && !C.r ? [{ de: [C.x, T - 50], a: [A.x + 60, T - 260] }] : []; };
  return s;
};

/* ───────── 2: the bath at the right temperature: two taps, and a thermometer to read ───────── */
S.bain = function () {
  var s = S.base('cuisine'), R = [{ x: 330, c: '#ef4d4d', d: 1 }, { x: 640, c: '#3aa7e8', d: -1 }], TH = { x: 850, y0: 120, y1: 440 }, te, but, sens, ouvert, reste, calme, t;
  s.essai = function (o) { te = o.de; but = o.a; sens = o.a > o.de ? 'chaude' : 'froide'; ouvert = null; reste = 0; calme = 0; t = 0; s.fini = false; s.resultat = null; };
  s.maj = function (dt) {
    t += dt; if (ouvert && !s.fini) { reste -= dt; if (ouvert.tenu || reste > 0) { te = borne(te + ouvert.d * 6 * dt, 2, 50); calme = 0; } else ouvert = null; if (Math.random() < dt * 9) L.son('glou'); return true; }
    if (Math.abs(te - but) <= 1 && !s.fini) { calme += dt; if (calme > 0.9) { te = but; s.fin(sens); } return true; } return false;
  };
  s.dessine = function (g) {
    D.rr(g, 180, 300, 560, 214, 70); D.pf(g, '#fffaf0', 6); g.save(); D.rr(g, 196, 326, 528, 172, 58); g.clip(); var ch = borne(te / 50, 0, 1); g.fillStyle = 'rgb(' + Math.round(110 + 60 * ch) + ',' + Math.round(200 + 15 * ch) + ',' + Math.round(240 - 30 * ch) + ')'; g.fillRect(190, 366, 540, 140); D.trait(g, 5, 'rgba(255,255,255,.9)'); g.beginPath(); for (var i = 0; i <= 18; i++) g[i ? 'lineTo' : 'moveTo'](190 + i * 30, 366 + Math.sin(i + t * 3) * 4); g.stroke(); g.restore();
    if (te > 34) D.vapeur(g, 460, 318, 4);
    R.forEach(function (r) { if (ouvert === r) { D.trait(g, 16, r.d > 0 ? '#f7b3a0' : '#8fd4f2'); g.beginPath(); g.moveTo(r.x, 214); g.lineTo(r.x, 372); g.stroke(); } ici(g, r.x, 150, function () { D.rr(g, -14, 10, 28, 56, 8); D.pf(g, '#c9d2e0'); D.rr(g, -46, -34, 92, 56, 20); D.pf(g, '#c9d2e0'); D.rond(g, 0, -6, 34); D.pf(g, r.c); if (r.d > 0) D.flamme(g, 0, 0, 14); else D.flocon(g, 0, -6, 20, '#fff'); }); });
    D.rr(g, TH.x - 72, 62, 176, 440, 18); D.pf(g, '#fffdf4'); var H = TH.y1 - TH.y0; D.rr(g, TH.x - 50, TH.y0 - 22, 26, H + 40, 13); D.pf(g, '#fff'); D.rond(g, TH.x - 37, TH.y1 + 26, 25); D.pf(g, '#ef4d4d'); var y = TH.y1 - H * te / 50; g.fillStyle = '#ef4d4d'; g.fillRect(TH.x - 44, y, 12, TH.y1 + 14 - y);
    for (i = 0; i <= 50; i++) { var yy = TH.y1 - H * i / 50, gr = i % 10 === 0; D.trait(g, gr ? 4 : i % 5 ? 1.5 : 3); g.beginPath(); g.moveTo(TH.x - 18, yy); g.lineTo(TH.x - 18 + (gr ? 28 : i % 5 ? 12 : 20), yy); g.stroke(); if (gr) D.texte(g, String(i), TH.x + 46, yy + 2, 30); } D.texte(g, '°C', TH.x + 62, 88, 26);
    D.rr(g, 392, 428, 150, 62, 14); D.pf(g, '#fff3b8', 5); D.texte(g, but + ' °C', 467, 461, 38);
  };
  s.bas = function (x, y) { for (var i = 0; i < 2; i++) if (Math.abs(x - R[i].x) < 84 && y > 60 && y < 250 && !s.fini) { ouvert = R[i]; R[i].tenu = 1; reste = 0.34; return true; } return false; };
  s.haut = function () { R[0].tenu = R[1].tenu = 0; };
  s.geste = function () { return s.fini || ouvert || Math.abs(te - but) <= 1 ? [] : [{ tap: [te < but ? R[0].x : R[1].x, 150] }]; };
  return s;
};

/* ───────── 2: the "empty" glass pushed under water ───────── */
S.cloche = function () {
  var s = S.base('labo'), B = { x: 260, y: 170, w: 560, h: 346 }, SURF = 290, W = 150, H = 170, V, trou, flotte, eau, fond = T - 40, ps;
  porter(s, function (x, y) { return !s.fini && Math.abs(x - V.x) < W / 2 + 40 && Math.abs(y - V.y) < H / 2 + 50 ? V : null; });
  s.essai = function (o) { V = { x: 540, y: 110 }; V.suit = function () { V.x = borne(V.x, B.x + W / 2 + 18, B.x + B.w - W / 2 - 18); V.y = borne(V.y, 100, fond - H / 2); }; trou = o.trou; flotte = o.flotte; eau = 0; ps = new S.Parts(); s.lachetout(); s.fini = false; s.resultat = null; };
  s.maj = function (dt) {
    var bord = V.y + H / 2, prof = Math.max(0, bord - SURF), but = trou ? Math.min(H - 8, prof) : prof * 0.05, a = ps.maj(dt); if (Math.abs(but - eau) > 0.5) { a = true; eau += (but - eau) * Math.min(1, (trou ? 2.6 : 9) * dt); if (trou && V.y - H / 2 > SURF - 20 && Math.random() < dt * 16) { ps.bulle(V.x, V.y - H / 2 - 6, SURF); L.son('bulle'); } }
    if (bord >= fond - 6 && Math.abs(but - eau) <= 3) s.fin(flotte ? 'descend' : trou ? 'mouille' : 'sec'); return a;
  };
  s.dessine = function (g) {
    var x = V.x, h = V.y - H / 2, b = V.y + H / 2; g.fillStyle = 'rgba(255,255,255,.35)'; g.fillRect(B.x, B.y, B.w, B.h); g.save(); D.interieur(g, B.x, B.y, B.w, B.h); g.clip(); g.fillStyle = '#8fd4f2'; g.fillRect(B.x, SURF, B.w, B.h);
    if (b > SURF) { var hautAir = trou ? Math.max(h, Math.min(SURF, b)) : h; if (b - eau > hautAir || !trou) { g.fillStyle = '#eefaf8'; g.fillRect(x - W / 2, Math.max(h, 0), W, Math.max(0, b - eau - h)); } }
    D.trait(g, 5, 'rgba(255,255,255,.95)'); g.beginPath(); g.moveTo(B.x, SURF); if (b > SURF && h < SURF) { g.lineTo(x - W / 2, SURF); g.moveTo(x + W / 2, SURF); } g.lineTo(B.x + B.w, SURF); g.stroke(); ps.dessine(g, true); g.restore();
    if (!flotte) ici(g, x, h + 40, function () { papier(g, trou && eau > H - 75); }); else { var yc = b > SURF ? b - eau - 6 : SURF - 6; D.ell(g, x, yc, 30, 11); D.pf(g, '#d69a5a', 4); D.poly(g, [x - 2, yc - 8, x - 2, yc - 52, x + 30, yc - 20]); D.pf(g, '#fffaf0', 4); }
    g.save(); g.translate(x, V.y); g.rotate(Math.PI); D.verre(g, -W / 2, -H / 2, W, H); g.restore(); if (trou) { g.fillStyle = b > SURF && h > SURF ? '#8fd4f2' : '#e2f4ee'; g.fillRect(x - 20, h - 5, 40, 11); D.trait(g, 5); g.beginPath(); g.moveTo(x - 20, h - 8); g.lineTo(x - 20, h + 8); g.moveTo(x + 20, h - 8); g.lineTo(x + 20, h + 8); g.stroke(); }
    D.verre(g, B.x, B.y, B.w, B.h);
  };
  s.geste = function () { return s.fini || V.y + H / 2 >= fond - 6 ? [] : [{ de: [V.x, V.y], a: [V.x, fond] }]; };
  return s;
};

/* ───────── 2: the washing: two cloths, and only one thing that differs ───────── */
S.linge = function () {
  var s = S.base('dehors'), X = [340, 720], Y = 190, l, but, t, run;
  porter(s, function (x, y) { for (var i = 0; i < 2; i++) if (!l[i].mis && dist(x, y, l[i].x, l[i].y + 60) < 95) return l[i]; return null; }, function (q) { if (q.y < 360) { q.mis = 1; L.son('toc'); } });
  s.essai = function (o) { but = o.but; l = [0, 1].map(function (i) { return { i: i, x: 120 + i * 760, y: 420, hx: 120 + i * 760, e: 1, mis: 0 }; }); t = 0; run = 0; s.lachetout(); s.fini = false; s.resultat = null; };
  s.maj = function (dt) {
    var a = false; l.forEach(function (q) { if (q !== s.tient()) a = vers(q, q.mis ? X[q.i] : q.hx, q.mis ? Y : 420, 8, dt) || a; });
    if (l[0].mis && l[1].mis) { run += dt; t += dt; a = true; l[0].e = Math.max(0, 1 - run / 3); l[1].e = Math.max(0, 1 - run / 9); if (run < 3 && Math.random() < dt * 3) L.son('goutte'); if (run > 3.3) { s.fin(but === 'soleil' ? 'soleil' : but === 'vent' ? 'vent' : 'etale'); a = false; } }
    return a;
  };
  s.dessine = function (g) {
    [170, 530, 900].forEach(function (x) { D.rr(g, x - 8, Y - 30, 16, 370, 6); D.pf(g, '#b67b45'); }); D.trait(g, 5); g.beginPath(); g.moveTo(170, Y - 8); g.quadraticCurveTo(350, Y + 12, 530, Y - 8); g.quadraticCurveTo(715, Y + 12, 900, Y - 8); g.stroke();
    if (but === 'soleil') { ici(g, 340, 84, function () { soleil(g, 40); }); D.rr(g, 700, 90, 40, 440, 10); D.pf(g, '#a8713d'); g.fillStyle = 'rgba(30,70,50,.28)'; D.ell(g, 720, 546, 190, 30); g.fill(); ici(g, 720, 84, function () { g.fillStyle = '#74b56a'; [[-120, 20, 62], [-55, -18, 74], [40, -22, 78], [118, 18, 62], [0, 30, 70]].forEach(function (c) { D.rond(g, c[0], c[1], c[2]); D.trait(g, 10); g.stroke(); }); [[-120, 20, 62], [-55, -18, 74], [40, -22, 78], [118, 18, 62], [0, 30, 70]].forEach(function (c) { D.rond(g, c[0], c[1], c[2]); g.fill(); }); }); }
    if (but === 'vent') ici(g, 232, 260, function () { souffle(g, t); g.translate(0, 70); souffle(g, t + 1); });
    l.forEach(function (q) { ici(g, q.x, q.y, function () { var b = q.mis && but === 'vent' && !q.i ? Math.sin(t * 7) * 0.12 : 0; g.transform(1, 0, b, 1, 0, 0); if (but === 'etale' && q.i) roule(g, q.e); else torchon(g, 150, 150, q.e); if (q.mis) [-50, 50].forEach(function (x) { if (but === 'etale' && q.i && x > 0) return; D.rr(g, (but === 'etale' && q.i ? 0 : x) - 7, -18, 14, 34, 4); D.pf(g, '#ffc93c', 4); }); }); if (q.mis && q.e > 0.05) for (var i = 0; i < 3; i++) goutte(g, q.x - 46 + i * 46, q.y + 168 + ((t * 120 + i * 41) % 90), 6 * q.e + 2); });
  };
  s.geste = function () { var q = l.filter(function (z) { return !z.mis; })[0]; return !q || Math.abs(q.x - q.hx) > 3 && !s.tient() ? [] : [{ de: [q.x, q.y + 60], a: [X[q.i], Y + 70] }]; };
  return s;
};
})();
