// Le labo des petits savants : tout ce qui se dessine (objets, pictogrammes, décors). Rien que du canvas, contours à l'encre.
(function () {
'use strict';
var ENC = '#2b2140';
var D = window.D = { ENC: ENC, W: 1000, H: 660, TABLE: 520 };
window.Labo = window.Labo || { son: function () {}, dit: function () {}, calme: false };

function trait(g, l, c) { g.strokeStyle = c || ENC; g.lineWidth = l || 5; g.lineJoin = 'round'; g.lineCap = 'round'; }
function pf(g, c, l) { g.fillStyle = c; g.fill(); trait(g, l); g.stroke(); }
function rr(g, x, y, w, h, r) { r = Math.min(r, w / 2, h / 2); g.beginPath(); g.moveTo(x + r, y); g.arcTo(x + w, y, x + w, y + h, r); g.arcTo(x + w, y + h, x, y + h, r); g.arcTo(x, y + h, x, y, r); g.arcTo(x, y, x + w, y, r); g.closePath(); }
function rond(g, x, y, r) { g.beginPath(); g.arc(x, y, Math.max(0, r), 0, 6.2832); }
function ell(g, x, y, a, b, rot) { g.beginPath(); g.ellipse(x, y, Math.max(0, a), Math.max(0, b), rot || 0, 0, 6.2832); }
function poly(g, p) { g.beginPath(); g.moveTo(p[0], p[1]); for (var i = 2; i < p.length; i += 2) g.lineTo(p[i], p[i + 1]); g.closePath(); }
function reflet(g, x, y, a, b, rot, al) { g.save(); g.fillStyle = 'rgba(255,255,255,' + (al || 0.55) + ')'; ell(g, x, y, a, b, rot); g.fill(); g.restore(); }
function texte(g, s, x, y, t, c, al) { g.font = '800 ' + t + 'px "Baloo 2", system-ui, sans-serif'; g.fillStyle = c || ENC; g.textAlign = al || 'center'; g.textBaseline = 'middle'; g.fillText(s, x, y); }
function alea(n) { var x = Math.sin(n * 127.1 + 311.7) * 43758.5453; return x - Math.floor(x); }
D.trait = trait; D.pf = pf; D.rr = rr; D.rond = rond; D.ell = ell; D.poly = poly; D.reflet = reflet; D.texte = texte; D.alea = alea;

function vapeur(g, x, y, n) { // petites volutes au-dessus d'un plat chaud
  g.save(); trait(g, 5, 'rgba(255,255,255,.9)');
  for (var i = 0; i < n; i++) { var u = x + (i - (n - 1) / 2) * 26; g.beginPath(); g.moveTo(u, y); g.bezierCurveTo(u - 14, y - 12, u + 14, y - 24, u, y - 38); g.stroke(); }
  g.restore();
}
function flocon(g, x, y, r, c) {
  g.save(); g.translate(x, y); trait(g, Math.max(2.5, r / 6), c || '#3aa7e8');
  for (var i = 0; i < 6; i++) { g.rotate(Math.PI / 3); g.beginPath(); g.moveTo(0, 0); g.lineTo(0, -r); g.moveTo(0, -r * 0.55); g.lineTo(r * 0.28, -r * 0.82); g.moveTo(0, -r * 0.55); g.lineTo(-r * 0.28, -r * 0.82); g.stroke(); }
  g.restore();
}
function flamme(g, x, y, r) {
  g.beginPath(); g.moveTo(x, y - r * 1.5); g.bezierCurveTo(x + r * 1.2, y - r * 0.4, x + r, y + r, x, y + r); g.bezierCurveTo(x - r, y + r, x - r * 1.2, y - r * 0.2, x - r * 0.3, y - r * 0.6); g.bezierCurveTo(x - r * 0.1, y - r * 0.2, x + r * 0.1, y - r, x, y - r * 1.5); pf(g, '#ff8a3c', Math.max(3, r / 6));
  g.beginPath(); g.moveTo(x, y - r * 0.3); g.bezierCurveTo(x + r * 0.5, y + r * 0.2, x + r * 0.4, y + r * 0.8, x, y + r * 0.8); g.bezierCurveTo(x - r * 0.45, y + r * 0.8, x - r * 0.4, y + r * 0.1, x, y - r * 0.3); g.fillStyle = '#ffd95a'; g.fill();
}
D.vapeur = vapeur; D.flocon = flocon; D.flamme = flamme;

// un cube vu de face, avec son dessus
function cube(g, s, c, c2) {
  var h = s / 2, p = s * 0.16;
  poly(g, [-h, -h + p, -h + p, -h, h, -h, h - p, -h + p]); pf(g, c2);
  rr(g, -h, -h + p, s - p, s - p, 6); pf(g, c);
  poly(g, [h - p, -h + p, h, -h, h, h - p, h - p, h]); pf(g, c2);
}

/* ───────── l'aimant en U, la barre aimantée ───────── */
D.aimantU = function (g, s) { // pôles en bas, centré ; s = échelle
  g.save(); g.scale(s || 1, s || 1);
  g.beginPath(); g.moveTo(-62, 75); g.lineTo(-62, -10); g.arc(0, -10, 62, Math.PI, 0); g.lineTo(62, 75); g.lineTo(26, 75); g.lineTo(26, -10); g.arc(0, -10, 26, 0, Math.PI, true); g.lineTo(-26, 75); g.closePath(); pf(g, '#ef4d4d');
  g.save(); g.beginPath(); g.rect(0, -80, 80, 160); g.clip();
  g.beginPath(); g.moveTo(-62, 75); g.lineTo(-62, -10); g.arc(0, -10, 62, Math.PI, 0); g.lineTo(62, 75); g.lineTo(26, 75); g.lineTo(26, -10); g.arc(0, -10, 26, 0, Math.PI, true); g.lineTo(-26, 75); g.closePath(); g.fillStyle = '#3d7bea'; g.fill(); g.restore();
  rr(g, -62, 42, 36, 33, 3); pf(g, '#e9edf2'); rr(g, 26, 42, 36, 33, 3); pf(g, '#e9edf2');
  g.beginPath(); g.moveTo(-62, 75); g.lineTo(-62, -10); g.arc(0, -10, 62, Math.PI, 0); g.lineTo(62, 75); g.lineTo(26, 75); g.lineTo(26, -10); g.arc(0, -10, 26, 0, Math.PI, true); g.lineTo(-26, 75); g.closePath(); trait(g); g.stroke();
  texte(g, 'N', -44, 59, 22); texte(g, 'S', 44, 59, 22);
  g.save(); trait(g, 6, 'rgba(255,255,255,.6)'); g.beginPath(); g.arc(0, -10, 48, Math.PI * 1.1, Math.PI * 1.45); g.stroke(); g.restore();
  g.restore();
};
D.barre = function (g, w, h, gauche) { // gauche = 'N' ou 'S' : le pôle de gauche
  var rouge = '#ef4d4d', bleu = '#3d7bea';
  rr(g, -w / 2, -h / 2, w, h, 10); pf(g, gauche === 'N' ? rouge : bleu);
  g.save(); rr(g, -w / 2, -h / 2, w, h, 10); g.clip(); g.fillStyle = gauche === 'N' ? bleu : rouge; g.fillRect(0, -h / 2, w / 2, h); g.restore();
  rr(g, -w / 2, -h / 2, w, h, 10); trait(g); g.stroke();
  g.beginPath(); g.moveTo(0, -h / 2); g.lineTo(0, h / 2); trait(g, 4); g.stroke();
  var t = Math.min(40, h * 0.62);
  texte(g, gauche, -w / 2 + t * 0.75, 2, t, '#fff'); texte(g, gauche === 'N' ? 'S' : 'N', w / 2 - t * 0.75, 2, t, '#fff');
  g.save(); trait(g, 5, 'rgba(255,255,255,.5)'); g.beginPath(); g.moveTo(-w / 2 + 14, -h / 2 + 11); g.lineTo(w / 2 - 14, -h / 2 + 11); g.stroke(); g.restore();
};

/* ───────── verrerie ───────── */
D.verre = function (g, x, y, w, h) { // contour d'un bocal droit, posé : (x, y) = coin haut gauche
  g.save(); trait(g, 6);
  g.beginPath(); g.moveTo(x, y); g.lineTo(x, y + h - 16); g.quadraticCurveTo(x, y + h, x + 16, y + h); g.lineTo(x + w - 16, y + h); g.quadraticCurveTo(x + w, y + h, x + w, y + h - 16); g.lineTo(x + w, y); g.stroke();
  trait(g, 7, 'rgba(255,255,255,.7)'); g.beginPath(); g.moveTo(x + 16, y + 26); g.lineTo(x + 16, y + h * 0.55); g.stroke();
  g.restore();
};
D.interieur = function (g, x, y, w, h) { g.beginPath(); g.moveTo(x, y - 400); g.lineTo(x, y + h - 16); g.quadraticCurveTo(x, y + h, x + 16, y + h); g.lineTo(x + w - 16, y + h); g.quadraticCurveTo(x + w, y + h, x + w, y + h - 16); g.lineTo(x + w, y - 400); g.closePath(); };

/* ───────── les objets ───────── */
var O = D.O = {};
function obj(k, nom, w, h, p, d) { p.k = k; p.nom = nom; p.w = w; p.h = h; p.d = d; O[k] = p; }

obj('pomme', 'la pomme', 104, 104, { rho: 0.8, m: 150 }, function (g) {
  g.beginPath(); g.moveTo(0, -32); g.bezierCurveTo(30, -58, 62, -30, 52, 10); g.bezierCurveTo(44, 46, 18, 58, 0, 48); g.bezierCurveTo(-18, 58, -44, 46, -52, 10); g.bezierCurveTo(-62, -30, -30, -58, 0, -32); pf(g, '#ff5a4e');
  g.beginPath(); g.moveTo(0, -34); g.quadraticCurveTo(2, -48, 10, -56); trait(g, 6); g.stroke();
  g.beginPath(); g.moveTo(8, -46); g.quadraticCurveTo(30, -66, 44, -46); g.quadraticCurveTo(24, -34, 8, -46); pf(g, '#5ec26a', 4);
  reflet(g, -28, -8, 9, 20, 0.4);
});
obj('caillou', 'le caillou', 110, 84, { rho: 2.6, m: 300 }, function (g) {
  g.beginPath(); g.moveTo(-52, 14); g.bezierCurveTo(-58, -20, -30, -44, 2, -40); g.bezierCurveTo(34, -44, 58, -16, 54, 14); g.bezierCurveTo(52, 40, 20, 42, -8, 40); g.bezierCurveTo(-34, 42, -50, 36, -52, 14); pf(g, '#9aa0ad');
  g.save(); trait(g, 4, '#7c8291'); g.beginPath(); g.moveTo(-20, -8); g.lineTo(-6, 6); g.moveTo(18, -14); g.lineTo(30, -2); g.moveTo(4, 20); g.lineTo(16, 24); g.stroke(); g.restore();
  reflet(g, -22, -22, 14, 6, -0.4, 0.4);
});
obj('bouchon', 'le bouchon', 70, 92, { rho: 0.2, m: 5 }, function (g) {
  rr(g, -33, -44, 66, 88, 12); pf(g, '#d9a66b');
  g.fillStyle = '#b7814a'; for (var i = 0; i < 12; i++) { rond(g, -24 + alea(i) * 48, -34 + alea(i + 20) * 68, 2.5 + alea(i + 7) * 2.5); g.fill(); }
  reflet(g, -20, -10, 5, 24, 0, 0.35);
});
obj('cle', 'la clé', 130, 60, { rho: 7.8, m: 30 }, function (g) {
  g.beginPath(); g.rect(-10, -8, 72, 16); g.rect(30, 8, 12, 16); g.rect(48, 8, 12, 22); pf(g, '#c9ced8');
  rond(g, -34, 0, 28); pf(g, '#c9ced8'); rond(g, -40, 0, 9); pf(g, '#eef6f5', 4);
  reflet(g, -40, -16, 10, 4, 0, 0.6);
});
obj('balle', 'la balle', 84, 84, { rho: 0.08, m: 3 }, function (g) { rond(g, 0, 0, 40); pf(g, '#ffb03a'); reflet(g, -14, -14, 10, 7, -0.6); });
obj('buche', 'la bûche', 200, 86, { rho: 0.6, m: 2000 }, function (g) {
  rr(g, -98, -41, 186, 82, 30); pf(g, '#a8683d');
  g.save(); trait(g, 4, '#7a4a2b'); g.beginPath(); g.moveTo(-70, -16); g.lineTo(-10, -16); g.moveTo(-50, 8); g.lineTo(30, 8); g.moveTo(-76, 24); g.lineTo(-40, 24); g.stroke(); g.restore();
  ell(g, 72, 0, 26, 41); pf(g, '#f1cf9b'); g.save(); trait(g, 3.5, '#b7814a'); ell(g, 72, 0, 16, 27); g.stroke(); ell(g, 72, 0, 6, 11); g.stroke(); g.restore();
});
obj('bille', 'la bille', 56, 56, { rho: 2.5, m: 6 }, function (g) {
  rond(g, 0, 0, 26); pf(g, '#8fd6ee'); g.save(); rond(g, 0, 0, 24); g.clip(); g.beginPath(); g.moveTo(-26, 10); g.bezierCurveTo(-8, -16, 8, 22, 26, -8); trait(g, 9, '#ff6b9a'); g.stroke(); g.restore(); reflet(g, -9, -10, 7, 4, -0.6, 0.8);
});
obj('glacon', 'le glaçon', 92, 92, { rho: 0.92, m: 20 }, function (g) {
  g.save(); g.globalAlpha = 0.92; cube(g, 90, '#cdeefb', '#e9f9ff'); g.restore();
  g.save(); trait(g, 5, 'rgba(255,255,255,.9)'); g.beginPath(); g.moveTo(-32, -14); g.lineTo(-32, 18); g.moveTo(-20, -22); g.lineTo(-4, -22); g.stroke(); g.restore();
});
obj('clou', 'le clou', 150, 50, { fer: 1 }, function (g) {
  poly(g, [-50, -8, 48, -8, 72, 0, 48, 8, -50, 8]); pf(g, '#b9c0cc'); rr(g, -68, -22, 18, 44, 6); pf(g, '#b9c0cc');
  g.save(); trait(g, 3, 'rgba(255,255,255,.8)'); g.beginPath(); g.moveTo(-44, -3); g.lineTo(40, -3); g.stroke(); g.restore();
});
obj('crayon', 'le crayon', 180, 36, {}, function (g) {
  rr(g, -88, -15, 30, 30, 6); pf(g, '#ff8fa8'); g.beginPath(); g.rect(-60, -15, 110, 30); pf(g, '#ffc93c');
  poly(g, [50, -15, 88, 0, 50, 15]); pf(g, '#f1cf9b'); poly(g, [76, -5, 88, 0, 76, 5]); g.fillStyle = ENC; g.fill();
  g.beginPath(); g.rect(-66, -15, 10, 30); pf(g, '#c9ced8', 4); g.save(); trait(g, 3, '#e0a81c'); g.beginPath(); g.moveTo(-50, 0); g.lineTo(46, 0); g.stroke(); g.restore();
});
obj('trombone', 'le trombone', 120, 54, { fer: 1 }, function (g) {
  function chemin() { g.beginPath(); g.moveTo(-30, -10); g.lineTo(34, -10); g.arc(34, 2, 12, -Math.PI / 2, Math.PI / 2); g.lineTo(-38, 14); g.arc(-38, -4, 18, Math.PI / 2, -Math.PI / 2); g.lineTo(40, -22); g.arc(40, 0, 22, -Math.PI / 2, Math.PI / 2); g.lineTo(-20, 22); }
  chemin(); trait(g, 11); g.stroke(); chemin(); trait(g, 5, '#c9d2e0'); g.stroke();
});
obj('gomme', 'la gomme', 120, 64, {}, function (g) {
  g.save(); g.rotate(-0.12); rr(g, -56, -28, 112, 56, 12); pf(g, '#ff9db5'); g.save(); rr(g, -56, -28, 112, 56, 12); g.clip(); g.fillStyle = '#6fb6ef'; g.fillRect(-20, -30, 80, 60); g.restore(); rr(g, -56, -28, 112, 56, 12); trait(g); g.stroke(); g.beginPath(); g.moveTo(-20, -28); g.lineTo(-20, 28); trait(g, 4); g.stroke(); reflet(g, 16, -14, 22, 5, 0, 0.4); g.restore();
});
obj('alu', 'la boule de papier d’aluminium', 100, 92, {}, function (g) {
  poly(g, [-46, 8, -34, -28, -6, -44, 26, -38, 46, -10, 42, 24, 14, 44, -24, 38]); pf(g, '#dfe5ec');
  g.save(); trait(g, 3.5, '#9aa3b2'); g.beginPath(); g.moveTo(-34, -28); g.lineTo(-8, -8); g.lineTo(26, -38); g.moveTo(-8, -8); g.lineTo(-46, 8); g.moveTo(-8, -8); g.lineTo(14, 44); g.moveTo(8, 14); g.lineTo(46, -10); g.moveTo(-24, 38); g.lineTo(-18, 12); g.stroke(); g.restore();
  g.fillStyle = 'rgba(255,255,255,.8)'; poly(g, [-8, -8, 26, -38, -6, -44]); g.fill(); poly(g, [8, 14, 46, -10, 42, 24]); g.fill();
  poly(g, [-46, 8, -34, -28, -6, -44, 26, -38, 46, -10, 42, 24, 14, 44, -24, 38]); trait(g); g.stroke();
});
obj('ciseaux', 'les ciseaux', 170, 90, { fer: 1, tour: -1.57 }, function (g) {
  g.save(); g.rotate(0.2); poly(g, [-10, -7, 84, -3, 84, 3, -10, 9]); pf(g, '#c9d2e0'); g.restore();
  g.save(); g.rotate(-0.2); poly(g, [-10, -9, 84, -3, 84, 3, -10, 7]); pf(g, '#dfe5ec'); g.restore();
  g.save(); trait(g, 12, ENC); ell(g, -52, -24, 24, 16, 0.2); g.stroke(); ell(g, -52, 24, 24, 16, -0.2); g.stroke(); trait(g, 6, '#ff5a4e'); ell(g, -52, -24, 24, 16, 0.2); g.stroke(); ell(g, -52, 24, 24, 16, -0.2); g.stroke(); g.restore();
  g.save(); g.rotate(0.2); poly(g, [-34, -9, 0, -8, 0, 9, -34, 4]); pf(g, '#ff5a4e', 4); g.restore(); g.save(); g.rotate(-0.2); poly(g, [-34, -4, 0, -9, 0, 8, -34, 9]); pf(g, '#ff5a4e', 4); g.restore();
  rond(g, 2, 0, 6); pf(g, '#fff', 3.5);
});
obj('canette', 'la canette', 80, 130, {}, function (g) {
  rr(g, -36, -60, 72, 122, 12); pf(g, '#dfe5ec'); g.save(); rr(g, -36, -60, 72, 122, 12); g.clip(); g.fillStyle = '#42c6a5'; g.fillRect(-40, -30, 80, 62); g.fillStyle = '#fff'; g.beginPath(); g.moveTo(-40, 6); g.quadraticCurveTo(0, -24, 40, 6); g.lineTo(40, 16); g.quadraticCurveTo(0, -14, -40, 16); g.fill(); g.restore();
  rr(g, -36, -60, 72, 122, 12); trait(g); g.stroke(); ell(g, 0, -58, 30, 7); pf(g, '#c9d2e0', 4); reflet(g, -22, 0, 4, 40, 0, 0.5);
});
obj('cuivre', 'le fil de cuivre', 130, 90, {}, function (g) {
  rr(g, -22, -40, 44, 80, 8); pf(g, '#8d6748');
  for (var i = 0; i < 6; i++) { ell(g, 0, -30 + i * 12, 46, 9); pf(g, i % 2 ? '#e8833a' : '#f2994d', 3.5); }
  g.beginPath(); g.moveTo(44, 30); g.bezierCurveTo(70, 34, 50, 6, 64, -6); trait(g, 9); g.stroke(); trait(g, 4, '#f2994d'); g.stroke();
});
obj('plume', 'la plume', 150, 70, { m: 1 }, function (g) {
  g.save(); g.rotate(-0.25);
  g.beginPath(); g.moveTo(-70, 6); g.bezierCurveTo(-40, -34, 30, -36, 70, -10); g.bezierCurveTo(40, 26, -30, 30, -70, 6); pf(g, '#8fd6ee');
  g.beginPath(); g.moveTo(-84, 10); g.quadraticCurveTo(0, -2, 70, -10); trait(g, 4); g.stroke();
  g.save(); trait(g, 3, '#5fb4d2'); g.beginPath(); for (var i = 0; i < 5; i++) { g.moveTo(-40 + i * 22, 3 - i * 2); g.lineTo(-30 + i * 22, -16 - i); g.moveTo(-40 + i * 22, 3 - i * 2); g.lineTo(-28 + i * 22, 16 - i * 3); } g.stroke(); g.restore();
  g.restore();
});
obj('pasteque', 'la pastèque', 160, 130, { m: 4000 }, function (g) {
  ell(g, 0, 0, 78, 63); pf(g, '#4fb35f'); g.save(); ell(g, 0, 0, 76, 61); g.clip(); trait(g, 9, '#2f8a48'); for (var i = -3; i <= 3; i++) { g.beginPath(); g.moveTo(i * 26, -70); g.quadraticCurveTo(i * 34, 0, i * 26, 70); g.stroke(); } g.restore();
  ell(g, 0, 0, 78, 63); trait(g); g.stroke(); reflet(g, -34, -30, 18, 8, -0.5, 0.45);
});
obj('fraise', 'la fraise', 62, 70, { m: 15 }, function (g) {
  g.beginPath(); g.moveTo(0, 32); g.bezierCurveTo(-34, 10, -34, -22, -8, -22); g.bezierCurveTo(0, -26, 0, -26, 8, -22); g.bezierCurveTo(34, -22, 34, 10, 0, 32); pf(g, '#ff4f6a');
  g.fillStyle = '#ffe08a'; [[-12, -6], [8, -8], [0, 8], [-14, 8], [14, 6]].forEach(function (p) { ell(g, p[0], p[1], 2.4, 3.4); g.fill(); });
  poly(g, [-18, -22, -6, -32, 0, -24, 8, -33, 18, -22, 0, -15]); pf(g, '#4fb35f', 3.5);
});
obj('ballon', 'le ballon', 150, 170, { m: 3 }, function (g) {
  g.beginPath(); g.moveTo(0, 62); g.quadraticCurveTo(-10, 74, 4, 84); trait(g, 3.5); g.stroke();
  g.beginPath(); g.moveTo(0, 56); g.bezierCurveTo(-86, 20, -84, -84, 0, -84); g.bezierCurveTo(84, -84, 86, 20, 0, 56); pf(g, '#ffc93c'); poly(g, [-9, 64, 0, 54, 9, 64]); pf(g, '#ffc93c', 4);
  reflet(g, -30, -44, 12, 22, 0.5);
});
obj('petanque', 'la boule en métal', 76, 76, { m: 700 }, function (g) {
  rond(g, 0, 0, 36); pf(g, '#aeb6c4'); g.save(); rond(g, 0, 0, 34); g.clip(); trait(g, 3.5, '#7c8291'); for (var i = -1; i <= 1; i++) { g.beginPath(); g.moveTo(-40, i * 14 + 4); g.quadraticCurveTo(0, i * 14 - 8, 40, i * 14 + 4); g.stroke(); } g.restore(); reflet(g, -13, -15, 9, 5, -0.6, 0.8);
});
obj('soupe', 'la soupe', 170, 120, { chaud: 1 }, function (g) {
  vapeur(g, 0, -20, 3);
  g.beginPath(); g.moveTo(-80, 0); g.bezierCurveTo(-76, 60, -40, 58, 0, 58); g.bezierCurveTo(40, 58, 76, 60, 80, 0); g.closePath(); pf(g, '#fffaf0');
  ell(g, 0, 0, 80, 16); pf(g, '#ff9a3c'); g.fillStyle = '#5ec26a'; rond(g, -24, 0, 5); g.fill(); rond(g, 18, 3, 4); g.fill(); rond(g, 40, -3, 3); g.fill();
  g.save(); trait(g, 6, '#3aa7e8'); g.beginPath(); g.moveTo(-60, 30); g.quadraticCurveTo(0, 50, 60, 30); g.stroke(); g.restore();
});
obj('chocolat', 'le chocolat chaud', 150, 120, { chaud: 1 }, function (g) {
  vapeur(g, -10, -30, 2);
  g.beginPath(); g.arc(48, 10, 24, -1.3, 1.3); trait(g, 13); g.stroke(); trait(g, 5, '#ff8fa8'); g.stroke();
  rr(g, -60, -22, 104, 82, 16); pf(g, '#ff8fa8'); ell(g, -8, -22, 52, 11); pf(g, '#7a4a2b'); reflet(g, -40, 16, 5, 22, 0, 0.5);
});
obj('neige', 'le bonhomme de neige', 130, 190, {}, function (g) {
  rond(g, 0, 44, 52); pf(g, '#fbfdff'); rond(g, 0, -36, 36); pf(g, '#fbfdff');
  g.fillStyle = ENC; rond(g, -12, -44, 4.5); g.fill(); rond(g, 12, -44, 4.5); g.fill(); rond(g, 0, 24, 4.5); g.fill(); rond(g, 0, 48, 4.5); g.fill();
  poly(g, [0, -36, 28, -30, 0, -26]); pf(g, '#ff9a3c', 3.5);
  rr(g, -26, -92, 52, 26, 5); pf(g, ENC); rr(g, -38, -70, 76, 9, 4); pf(g, ENC);
  g.beginPath(); g.moveTo(-30, -8); g.quadraticCurveTo(0, 6, 30, -8); trait(g, 13); g.stroke(); trait(g, 6, '#ef4d4d'); g.stroke();
});
obj('glace', 'la glace à l’eau', 80, 170, {}, function (g) {
  rr(g, -8, 30, 16, 54, 7); pf(g, '#f1cf9b'); rr(g, -34, -82, 68, 122, 30); pf(g, '#8fd6ee');
  g.save(); rr(g, -34, -82, 68, 122, 30); g.clip(); g.fillStyle = '#ff8fa8'; g.fillRect(-40, -90, 80, 50); g.restore(); rr(g, -34, -82, 68, 122, 30); trait(g); g.stroke();
  reflet(g, -16, -30, 5, 30, 0, 0.6); flocon(g, 40, -70, 12, '#3aa7e8');
});
function cubeObj(k, nom, rho, c, c2, deco) { obj(k, nom, 104, 104, { rho: rho }, function (g) { cube(g, 100, c, c2); if (deco) deco(g); }); }
cubeObj('cliege', 'le cube en liège', 0.2, '#d9a66b', '#ecc391', function (g) { g.fillStyle = '#b7814a'; for (var i = 0; i < 12; i++) { rond(g, -40 + alea(i + 3) * 66, -26 + alea(i + 31) * 66, 2.5 + alea(i) * 2.5); g.fill(); } });
cubeObj('cbois', 'le cube en bois', 0.6, '#c98b52', '#e0ad78', function (g) { g.save(); trait(g, 3.5, '#9a6234'); for (var i = 0; i < 4; i++) { g.beginPath(); g.moveTo(-44, -20 + i * 18); g.quadraticCurveTo(-8, -28 + i * 18, 28, -18 + i * 18); g.stroke(); } g.restore(); });
cubeObj('cfer', 'le cube en fer', 7.9, '#aeb6c4', '#d5dbe5', function (g) { g.save(); trait(g, 6, 'rgba(255,255,255,.7)'); g.beginPath(); g.moveTo(-36, 34); g.lineTo(-10, -22); g.moveTo(-18, 36); g.lineTo(0, -4); g.stroke(); g.restore(); });
cubeObj('cglace', 'le cube de glace', 0.92, '#cdeefb', '#e9f9ff', function (g) { g.save(); trait(g, 5, 'rgba(255,255,255,.95)'); g.beginPath(); g.moveTo(-36, -10); g.lineTo(-36, 24); g.moveTo(-24, -20); g.lineTo(-6, -20); g.stroke(); g.restore(); });
cubeObj('cpate', 'le cube en pâte à modeler', 1.6, '#e85fb0', '#f593cf', function (g) { g.save(); trait(g, 4, '#c23f90'); g.beginPath(); g.arc(-14, 12, 16, 0.4, 2.4); g.stroke(); g.restore(); });
obj('boulepate', 'la boule de pâte à modeler', 100, 100, { rho: 1.6 }, function (g) { rond(g, 0, 0, 48); pf(g, '#e85fb0'); g.save(); trait(g, 4, '#c23f90'); g.beginPath(); g.arc(4, 6, 26, 0.5, 2.2); g.stroke(); g.restore(); reflet(g, -18, -20, 11, 7, -0.6, 0.5); });
// pour les pictogrammes seulement
obj('cuillere', 'la cuillère', 150, 60, {}, function (g) { D.cuillere(g, '#fff'); });
D.cuillere = function (g, c) { // manche à droite, le creux à gauche avec un petit tas
  rr(g, 0, -6, 78, 12, 6); pf(g, '#c9d2e0'); ell(g, -30, 4, 40, 16); pf(g, '#c9d2e0');
  if (c) { g.beginPath(); g.moveTo(-64, 2); g.quadraticCurveTo(-30, -44, 4, 2); g.closePath(); pf(g, c); }
};
D.bouteille = function (g, c, etiquette) {
  rr(g, -13, -86, 26, 30, 5); pf(g, '#fffaf0'); rr(g, -17, -96, 34, 16, 5); pf(g, '#ef4d4d');
  g.beginPath(); g.moveTo(-13, -58); g.quadraticCurveTo(-40, -44, -40, -18); g.lineTo(-40, 62); g.quadraticCurveTo(-40, 76, -26, 76); g.lineTo(26, 76); g.quadraticCurveTo(40, 76, 40, 62); g.lineTo(40, -18); g.quadraticCurveTo(40, -44, 13, -58); g.closePath(); pf(g, c);
  rr(g, -40, -6, 80, 46, 3); pf(g, '#fffaf0', 4); texte(g, etiquette, 0, 18, 19); reflet(g, -26, -28, 4, 12, 0, 0.6);
};
D.cruche = function (g, c, feuilles) { // la cruche d'eau boueuse, bec à droite
  g.beginPath(); g.arc(-62, 0, 30, 1.2, -1.2); trait(g, 14); g.stroke(); trait(g, 6, '#bfe3f7'); g.stroke();
  g.beginPath(); g.moveTo(-56, -74); g.lineTo(52, -74); g.lineTo(72, -90); g.lineTo(60, -56); g.lineTo(56, 60); g.quadraticCurveTo(56, 76, 40, 76); g.lineTo(-40, 76); g.quadraticCurveTo(-56, 76, -56, 60); g.closePath(); pf(g, 'rgba(220,242,250,.75)');
  if (c) { g.save(); g.beginPath(); g.moveTo(-53, -40); g.lineTo(57, -40); g.lineTo(53, 73); g.lineTo(-53, 73); g.closePath(); g.clip(); g.fillStyle = c; g.fillRect(-60, -40, 130, 120);
    if (feuilles) { for (var i = 0; i < 7; i++) { g.fillStyle = i % 2 ? '#5d8a3a' : '#7fae4c'; ell(g, -38 + alea(i) * 80, -22 + alea(i + 9) * 80, 9, 4.5, alea(i + 4) * 3); g.fill(); } g.fillStyle = '#4a3320'; for (i = 0; i < 16; i++) { rond(g, -46 + alea(i + 50) * 94, -30 + alea(i + 70) * 98, 2.6); g.fill(); } }
    g.restore(); }
  g.beginPath(); g.moveTo(-56, -74); g.lineTo(52, -74); g.lineTo(72, -90); g.lineTo(60, -56); g.lineTo(56, 60); g.quadraticCurveTo(56, 76, 40, 76); g.lineTo(-40, 76); g.quadraticCurveTo(-56, 76, -56, 60); g.closePath(); trait(g); g.stroke();
  reflet(g, -40, 10, 4, 30, 0, 0.6);
};
D.thermo = function (g, h, niv, c) { // thermomètre vertical centré, boule en bas ; niv de 0 à 1
  var w = 30, y0 = -h / 2, y1 = h / 2 - 34;
  rr(g, -w / 2, y0, w, h - 30, 15); pf(g, '#fffaf0'); rond(g, 0, h / 2 - 28, 28); pf(g, '#fffaf0');
  g.fillStyle = '#fffaf0'; g.fillRect(-w / 2 + 3, y1 - 12, w - 6, 20);
  rond(g, 0, h / 2 - 28, 19); g.fillStyle = c; g.fill();
  var hc = (y1 - y0 - 16) * niv; rr(g, -7, y1 - hc, 14, hc + 22, 7); g.fillStyle = c; g.fill();
  g.save(); trait(g, 3); g.beginPath(); for (var i = 0; i <= 8; i++) { var y = y1 - (y1 - y0 - 16) * i / 8; g.moveTo(w / 2 - 12, y); g.lineTo(w / 2 - 3, y); } g.stroke(); g.restore();
  reflet(g, -6, h / 2 - 36, 5, 4, 0, 0.7);
};
D.boussole = function (g, r, cadran, aiguille) {
  rond(g, 0, 0, r); pf(g, '#e7b54a', 6); rond(g, 0, 0, r * 0.84); pf(g, '#fffaf0');
  g.save(); g.rotate(cadran); trait(g, 3.5);
  for (var i = 0; i < 24; i++) { g.save(); g.rotate(i * Math.PI / 12); g.beginPath(); g.moveTo(0, -r * 0.8); g.lineTo(0, -r * (i % 6 ? 0.72 : 0.64)); g.stroke(); g.restore(); }
  poly(g, [0, -r * 1.14, r * 0.12, -r * 0.98, -r * 0.12, -r * 0.98]); pf(g, '#e7b54a', 4);
  g.restore();
  g.save(); g.rotate(aiguille);
  poly(g, [0, -r * 0.62, r * 0.13, 0, -r * 0.13, 0]); pf(g, '#ef4d4d', 4); poly(g, [0, r * 0.62, r * 0.13, 0, -r * 0.13, 0]); pf(g, '#fff', 4);
  g.restore(); rond(g, 0, 0, r * 0.07); pf(g, '#e7b54a', 3.5);
  g.save(); trait(g, 5, 'rgba(255,255,255,.6)'); g.beginPath(); g.arc(0, 0, r * 0.7, 3.6, 4.5); g.stroke(); g.restore();
};

/* ───────── pictogrammes des réponses (dans un carré de 100, centré) ───────── */
function eauPicto(g, y) { g.beginPath(); g.moveTo(-44, y); g.quadraticCurveTo(-33, y - 8, -22, y); g.quadraticCurveTo(-11, y + 8, 0, y); g.quadraticCurveTo(11, y - 8, 22, y); g.quadraticCurveTo(33, y + 8, 44, y); g.lineTo(44, 44); g.lineTo(-44, 44); g.closePath(); g.fillStyle = '#7fd0f2'; g.fill(); trait(g, 4); g.stroke(); }
function petitVerre(g, c, niveau) { g.save(); D.interieur(g, -28, -30, 56, 70); g.clip(); g.fillStyle = c; g.fillRect(-30, niveau, 60, 80); g.restore(); D.verre(g, -28, -30, 56, 70); }
var P = {
  flotte: function (g) { eauPicto(g, 6); rond(g, 0, -4, 17); pf(g, '#ffb03a', 4); },
  coule: function (g) { eauPicto(g, -22); rond(g, 0, 24, 15); pf(g, '#9aa0ad', 4); g.save(); trait(g, 4); g.beginPath(); g.moveTo(26, -8); g.lineTo(26, 14); g.moveTo(19, 7); g.lineTo(26, 15); g.lineTo(33, 7); g.stroke(); g.restore(); },
  oui: function (g) { g.save(); g.translate(0, -18); D.aimantU(g, 0.36); g.restore(); g.save(); g.translate(0, 18); g.rotate(1.57); g.scale(0.5, 0.5); O.clou.d(g); g.restore(); g.save(); trait(g, 3.5, '#ffb03a'); g.beginPath(); g.moveTo(-30, 12); g.lineTo(-40, 16); g.moveTo(30, 12); g.lineTo(40, 16); g.moveTo(-28, 24); g.lineTo(-36, 32); g.moveTo(28, 24); g.lineTo(36, 32); g.stroke(); g.restore(); },
  non: function (g) { g.save(); g.translate(0, -24); D.aimantU(g, 0.32); g.restore(); g.save(); g.translate(0, 36); g.scale(0.5, 0.5); O.clou.d(g); g.restore(); },
  fond: function (g) { ell(g, 0, 30, 40, 10); pf(g, '#7fd0f2', 4); g.save(); g.translate(0, 4); g.scale(0.42, 0.34); O.glacon.d(g); g.restore(); g.fillStyle = '#7fd0f2'; rond(g, -24, 10, 4); g.fill(); rond(g, 26, 14, 4); g.fill(); },
  pareil: function (g) { g.save(); g.translate(0, 4); g.scale(0.7, 0.7); O.glacon.d(g); g.restore(); },
  gele: function (g) { petitVerre(g, '#e9f9ff', -14); flocon(g, 0, 10, 15); },
  eau: function (g) { petitVerre(g, '#7fd0f2', -10); },
  melange: function (g) { petitVerre(g, '#ffb3c7', -14); g.save(); trait(g, 3.5, '#fff'); g.beginPath(); g.arc(0, 12, 12, 0.5, 4.5); g.stroke(); g.restore(); },
  pas: function (g) { petitVerre(g, '#bfe6f7', -14); g.beginPath(); g.moveTo(-24, 38); g.quadraticCurveTo(0, 12, 24, 38); g.closePath(); g.fillStyle = '#d9a66b'; g.fill(); trait(g, 3.5); g.stroke(); },
  chaud: function (g) { flamme(g, 0, 8, 26); },
  froid: function (g) { flocon(g, 0, 0, 36); },
  bouts: function (g) { g.save(); g.scale(0.34, 0.34); D.barre(g, 180, 60, 'N'); g.restore(); g.fillStyle = ENC; for (var i = 0; i < 26; i++) { var a = alea(i) * 6.28, r = 6 + alea(i + 40) * 14, s = i % 2 ? 1 : -1; g.fillRect(s * 36 + Math.cos(a) * r - 2, Math.sin(a) * r * 1.4 - 1, 5, 2.4); } },
  partout: function (g) { g.save(); g.scale(0.34, 0.34); D.barre(g, 180, 60, 'N'); g.restore(); g.fillStyle = ENC; for (var i = 0; i < 26; i++) g.fillRect(-44 + alea(i) * 86, (i % 2 ? -1 : 1) * (16 + alea(i + 9) * 20), 5, 2.4); },
  part: function (g) { ell(g, 0, 34, 26, 7); pf(g, '#7fd0f2', 4); g.save(); trait(g, 4, '#3aa7e8'); for (var i = -1; i <= 1; i++) { g.beginPath(); g.moveTo(i * 20, 18); g.bezierCurveTo(i * 20 - 8, 6, i * 20 + 8, -6, i * 20, -18); g.moveTo(i * 20 - 6, -12); g.lineTo(i * 20, -20); g.lineTo(i * 20 + 6, -12); g.stroke(); } g.restore(); },
  reste: function (g) { ell(g, 0, 20, 42, 14); pf(g, '#7fd0f2', 4); reflet(g, -12, 16, 12, 3, 0, 0.7); },
  solide: function (g) { g.save(); g.scale(0.62, 0.62); cube(g, 100, '#c98b52', '#e0ad78'); g.restore(); },
  liquide: function (g) { g.beginPath(); g.moveTo(0, -36); g.bezierCurveTo(34, 4, 30, 36, 0, 36); g.bezierCurveTo(-30, 36, -34, 4, 0, -36); pf(g, '#7fd0f2', 4); reflet(g, -10, 10, 5, 9, 0.3, 0.7); },
  gaz: function (g) { g.fillStyle = '#b9a6e8'; [[-22, -18], [16, -26], [26, 10], [-10, 12], [-28, 28], [8, 32], [0, -4]].forEach(function (p) { rond(g, p[0], p[1], 6); g.fill(); trait(g, 3); g.stroke(); }); },
  attire: function (g) { g.save(); g.translate(-22, 0); g.scale(0.22, 0.4); D.barre(g, 180, 60, 'S'); g.restore(); g.save(); g.translate(22, 0); g.scale(0.22, 0.4); D.barre(g, 180, 60, 'S'); g.restore(); g.save(); trait(g, 4, '#3dbb7d'); g.beginPath(); g.moveTo(-30, -26); g.lineTo(-8, -26); g.moveTo(-16, -33); g.lineTo(-8, -26); g.lineTo(-16, -19); g.moveTo(30, -26); g.lineTo(8, -26); g.moveTo(16, -33); g.lineTo(8, -26); g.lineTo(16, -19); g.stroke(); g.restore(); },
  repousse: function (g) { g.save(); g.translate(-26, 0); g.scale(0.2, 0.4); D.barre(g, 180, 60, 'S'); g.restore(); g.save(); g.translate(26, 0); g.scale(0.2, 0.4); D.barre(g, 180, 60, 'N'); g.restore(); g.save(); trait(g, 4, '#ff6b5e'); g.beginPath(); g.moveTo(-8, -26); g.lineTo(-32, -26); g.moveTo(-24, -33); g.lineTo(-32, -26); g.lineTo(-24, -19); g.moveTo(8, -26); g.lineTo(32, -26); g.moveTo(24, -33); g.lineTo(32, -26); g.lineTo(24, -19); g.stroke(); g.restore(); }
};
D.icone = function (g, k, s) { // dessine le pictogramme k dans un carré de côté s centré en (0, 0)
  g.save(); g.scale(s / 100, s / 100);
  if (k === 'x') { rr(g, -34, -42, 68, 84, 8); pf(g, '#fffaf0', 4); D.texte(g, '?', 0, 4, 54, '#b9b3c9'); }
  else if (P[k]) P[k](g);
  else if (O[k]) { var o = O[k], e = Math.min(86 / o.w, 86 / o.h); g.scale(e, e); o.d(g); }
  else if (k === 'aimant') D.aimantU(g, 0.55);
  else if (k === 'thermo') { D.thermo(g, 92, 0.7, '#ef4d4d'); }
  else if (k === 'boussole') D.boussole(g, 40, 0, 0.5);
  else if (k === 'balance') { g.save(); trait(g, 5); g.beginPath(); g.moveTo(0, -30); g.lineTo(0, 34); g.moveTo(-24, 36); g.lineTo(24, 36); g.moveTo(-38, -22); g.lineTo(38, -34); g.stroke(); g.restore(); ell(g, -38, 2, 18, 6); pf(g, '#ffc93c', 4); ell(g, 38, -10, 18, 6); pf(g, '#ffc93c', 4); }
  else if (k === 'seringue') { rr(g, -30, -14, 60, 28, 5); pf(g, '#e9f9ff', 4); rr(g, -44, -5, 20, 10, 2); pf(g, '#c9d2e0', 4); rr(g, -48, -16, 6, 32, 2); pf(g, '#c9d2e0', 4); rr(g, 30, -4, 14, 8, 2); pf(g, '#ef4d4d', 4); }
  else if (k === 'bateau') { eauPicto(g, 8); g.beginPath(); g.moveTo(-34, -6); g.quadraticCurveTo(0, 8, 34, -6); g.bezierCurveTo(30, 28, -30, 28, -34, -6); pf(g, '#e85fb0', 4); }
  else if (k === 'filtre') { poly(g, [-36, -30, 36, -30, 8, 8, 8, 30, -8, 30, -8, 8]); pf(g, '#fffaf0', 4); g.fillStyle = '#a9773f'; poly(g, [-26, -24, 26, -24, 12, -6, -12, -6]); g.fill(); g.fillStyle = '#7fd0f2'; rond(g, 0, 40, 5); g.fill(); }
  else if (k === 'bulles') { petitVerre(g, '#7fd0f2', -6); g.fillStyle = '#fff'; rond(g, -8, 20, 5); g.fill(); rond(g, 8, 6, 6); g.fill(); rond(g, -4, -22, 7); g.fill(); flamme(g, 0, 52, 8); }
  else if (k === 'buee') { petitVerre(g, '#e9f9ff', 60); g.fillStyle = '#7fd0f2'; [[-12, -8], [10, 2], [-6, 16], [14, 22], [0, -20]].forEach(function (p) { rond(g, p[0], p[1], 4); g.fill(); }); }
  else if (k === 'sel') { ell(g, 0, 20, 40, 12); pf(g, '#fffaf0', 4); g.fillStyle = '#fff'; g.strokeStyle = ENC; g.lineWidth = 2.5; [[-14, 14], [4, 10], [16, 18], [-2, 22]].forEach(function (p) { g.fillRect(p[0] - 5, p[1] - 5, 10, 10); g.strokeRect(p[0] - 5, p[1] - 5, 10, 10); }); }
  else if (k === 'limaille') P.bouts(g);
  g.restore();
};

/* ───────── décors ───────── */
D.decor = function (g, genre) {
  var W = D.W, H = D.H, T = D.TABLE, i, gr;
  if (genre === 'dehors') {
    gr = g.createLinearGradient(0, 0, 0, 440); gr.addColorStop(0, '#9fdcf7'); gr.addColorStop(1, '#e4f6ee'); g.fillStyle = gr; g.fillRect(0, 0, W, H);
    g.fillStyle = '#b5e3b0'; g.beginPath(); g.moveTo(0, 400); g.quadraticCurveTo(220, 320, 480, 400); g.quadraticCurveTo(760, 330, W, 390); g.lineTo(W, H); g.lineTo(0, H); g.fill();
    g.fillStyle = '#8ed087'; g.fillRect(0, 430, W, H - 430); g.fillStyle = '#7cc276'; for (i = 0; i < 26; i++) { var x = alea(i) * W, y = 446 + alea(i + 30) * 140; poly(g, [x - 7, y, x, y - 13, x + 7, y]); g.fill(); }
    return;
  }
  if (genre === 'dessus') { // la table vue du dessus
    g.fillStyle = '#e3b983'; g.fillRect(0, 0, W, H); g.save(); trait(g, 3, '#c99b62');
    for (i = 1; i < 5; i++) { g.beginPath(); g.moveTo(0, i * 120); g.lineTo(W, i * 120); g.stroke(); }
    for (i = 0; i < 14; i++) { var u = alea(i + 3) * W, v = alea(i + 60) * H; g.beginPath(); g.moveTo(u, v); g.quadraticCurveTo(u + 40, v - 8, u + 90, v); g.stroke(); }
    g.restore(); return;
  }
  gr = g.createLinearGradient(0, 0, 0, T); gr.addColorStop(0, '#d5efe9'); gr.addColorStop(1, '#eaf7f0'); g.fillStyle = gr; g.fillRect(0, 0, W, T);
  g.save(); g.strokeStyle = 'rgba(43,33,64,.07)'; g.lineWidth = 3; g.beginPath(); for (i = 1; i < 10; i++) { g.moveTo(i * 100, 0); g.lineTo(i * 100, T); } for (i = 1; i < 5; i++) { g.moveTo(0, i * 104); g.lineTo(W, i * 104); } g.stroke(); g.restore();
  if (genre === 'cuisine') { rr(g, 60, 40, 200, 130, 12); pf(g, '#bfe6f7', 6); g.save(); trait(g, 5); g.beginPath(); g.moveTo(160, 40); g.lineTo(160, 170); g.moveTo(60, 105); g.lineTo(260, 105); g.stroke(); g.restore(); }
  g.fillStyle = '#c98b52'; g.fillRect(0, T, W, H - T); g.fillStyle = '#b3743f'; g.fillRect(0, T + 26, W, H - T - 26);
  g.save(); trait(g, 3, '#9a6234'); for (i = 0; i < 4; i++) { rr(g, 14 + i * 248, T + 42, 228, H - T - 56, 10); g.stroke(); rond(g, 128 + i * 248, T + 62, 7); g.fillStyle = '#e7b54a'; g.fill(); g.stroke(); } g.restore();
  g.save(); trait(g, 5); g.beginPath(); g.moveTo(0, T); g.lineTo(W, T); g.stroke(); trait(g, 3, '#9a6234'); g.beginPath(); g.moveTo(0, T + 26); g.lineTo(W, T + 26); g.stroke(); g.restore();
};
})();
