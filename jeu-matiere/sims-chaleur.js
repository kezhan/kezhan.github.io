// Les simulations du chaud et du froid : le thermomètre et les changements d'état, la buée, le soleil et le congélateur,
// le bocal qu'on penche (solide ou liquide) et la seringue (le gaz se comprime).
(function () {
'use strict';
var D = window.D, O = D.O, L = window.Labo, S = window.S, T = D.TABLE, borne = S.borne, dist = S.dist;
function degres(t) { var n = Math.round(t); return (n < 0 ? '−' + (-n) : String(n)) + ' °C'; }

// les petits nuages blancs de gouttelettes, au-dessus de l'eau qui bout (la vapeur, elle, ne se voit pas)
function Nuages() { this.l = []; }
Nuages.prototype.ajoute = function (x, y) { this.l.push({ x: x, y: y, r: 10 + Math.random() * 8, v: 0, vx: (Math.random() - 0.5) * 20 }); };
Nuages.prototype.maj = function (dt, plafond) { for (var i = this.l.length - 1; i >= 0; i--) { var p = this.l[i]; p.v += dt / 1.8; p.y -= 46 * dt; p.x += p.vx * dt; p.r += 9 * dt; if (p.v >= 1 || (plafond && plafond(p))) this.l.splice(i, 1); } return this.l.length > 0; };
Nuages.prototype.dessine = function (g) { for (var i = 0; i < this.l.length; i++) { var p = this.l[i]; g.fillStyle = 'rgba(255,255,255,' + (0.8 * Math.sin(Math.min(1, p.v) * Math.PI)) + ')'; D.rond(g, p.x, p.y, p.r); g.fill(); } };

/* ───────── chauffer ou refroidir de l'eau, thermomètre et graphique ───────── */
S.thermo = function () {
  var s = S.base('labo'), GX = 95, GY0 = 450, GY1 = 170, BX = 270, BW = 240, BAS = T - 36, HAUT = 226, HW = 170;
  var o, p, Tp, glace, niveau, temps, tBout, tFort, pris, pts, dernierPt, bulles = new S.Parts(), nuages = new Nuages(), cubes;
  function yT(t) { return 440 - (t + 20) / 140 * 310; }
  s.essai = function (op) {
    o = op; p = o.p0 || 0; Tp = o.T0; glace = o.glace || 0; niveau = 1; temps = 0; tBout = 0; tFort = 0; pris = false; pts = [[0, Tp]]; dernierPt = 0; bulles.l = []; nuages.l = [];
    cubes = []; for (var i = 0; i < 6; i++) cubes.push({ x: BX + 50 + (i % 3) * 70 + (i > 2 ? 34 : 0), rang: i > 4 ? 2 : i > 2 ? 1 : 0, r: D.alea(i) * 0.3 - 0.15 });
    s.fini = false; s.resultat = null;
  };
  s.maj = function (dt) {
    var actif = false, P = p * (o.froid ? -1 : 1), avant = Tp + glace * 7 + niveau * 3;
    if (P > 0) {
      if (glace > 0) { if (Tp < 0) Tp = Math.min(0, Tp + P * 6 * dt); else { Tp = 0; glace = Math.max(0, glace - P * 0.2 * dt); if (glace === 0) L.son('ding'); } }
      else if (Tp < 100) Tp = Math.min(100, Tp + P * (o.assiette ? 24 : 16) * dt);
      else { niveau = Math.max(o.assiette ? 0 : 0.3, niveau - P * (o.assiette ? 0.13 : 0.02) * dt); tBout += dt; if (p >= 0.9) tFort += dt; }
    } else if (P < 0) {
      if (glace < 1) { if (Tp > 0) Tp = Math.max(0, Tp + P * 9 * dt); else { Tp = 0; glace = Math.min(1, glace - P * 0.2 * dt); if (glace === 1) L.son('ding'); } }
      else Tp = Math.max(-18, Tp + P * 5 * dt);
    }
    if (avant !== Tp + glace * 7 + niveau * 3) { actif = true; temps += dt; if (temps - dernierPt > 0.12 && pts.length < 700) { pts.push([temps, Tp]); dernierPt = temps; } }
    var bout = Tp >= 100 && P > 0 && niveau > 0.02, surf = BAS - (o.assiette ? 44 : HW) * niveau;
    if (bout) {
      actif = true;
      if (Math.random() < dt * (o.assiette ? 14 : 26) * p) bulles.bulle(BX + 24 + Math.random() * (BW - 48), BAS - 6, surf);
      if (Math.random() < dt * 7 * p && !L.calme) nuages.ajoute(BX + 40 + Math.random() * (BW - 80), surf - 56);
      if (Math.random() < dt * 5 * p) L.son('bulle');
    }
    if (bulles.maj(dt)) actif = true; if (nuages.maj(dt)) actif = true;
    var b = o.but;
    if ((b === 'fondre' || b === 'fondreFort') && glace === 0) { p = 0; pris = false; s.fin(b === 'fondre' ? '0' : 'reste'); }
    else if (b === 'bouillir' && tBout > 2) s.fin('100');
    else if (b === 'bouillirFort' && tFort > 2.5) s.fin('reste');
    else if (b === 'geler' && glace === 1) s.fin('0');
    else if (b === 'gelerPlace' && glace === 1) s.fin('plus');
    else if (b === 'evap' && niveau <= 0.001) { p = 0; pris = false; s.fin('sel'); }
    return actif;
  };
  function contenu(g) {
    var i, hw, surf;
    if (o.assiette) { // une coupelle large et peu profonde
      g.beginPath(); g.moveTo(BX - 20, BAS - 56); g.quadraticCurveTo(BX + BW / 2, BAS + 40, BX + BW + 20, BAS - 56); g.closePath(); g.fillStyle = 'rgba(255,255,255,.5)'; g.fill();
      g.save(); g.clip(); hw = 44 * niveau; if (hw > 0.5) { g.fillStyle = '#a9e1f7'; g.fillRect(BX - 20, BAS - 4 - hw, BW + 40, 80); g.fillStyle = 'rgba(255,255,255,.9)'; g.fillRect(BX - 20, BAS - 4 - hw, BW + 40, 4); }
      g.fillStyle = '#fff'; g.strokeStyle = 'rgba(43,33,64,.6)'; g.lineWidth = 2;
      for (i = 0; i < 22; i++) { if (niveau > 0.85 - D.alea(i) * 0.8) continue; var cx = BX + 60 + D.alea(i + 9) * (BW - 120), cy = BAS - 8 - D.alea(i + 30) * 8, t = 6 + D.alea(i + 3) * 6; g.fillRect(cx - t / 2, cy - t / 2, t, t); g.strokeRect(cx - t / 2, cy - t / 2, t, t); }
      bulles.dessine(g, true); g.restore();
      g.beginPath(); g.moveTo(BX - 20, BAS - 56); g.quadraticCurveTo(BX + BW / 2, BAS + 40, BX + BW + 20, BAS - 56); D.trait(g, 6); g.stroke();
      return;
    }
    g.fillStyle = 'rgba(255,255,255,.35)'; g.fillRect(BX, HAUT, BW, BAS - HAUT);
    g.save(); D.interieur(g, BX, HAUT, BW, BAS - HAUT); g.clip();
    if (o.froid) {
      hw = HW * (1 + 0.09 * glace); surf = BAS - hw;
      g.fillStyle = '#a9e1f7'; g.fillRect(BX, surf, BW, hw);
      if (glace > 0) { // la glace gagne depuis le haut et les bords
        var e = glace * hw; g.fillStyle = '#e4f6ff'; g.fillRect(BX, surf, BW, Math.min(hw, e * 1.1)); g.fillRect(BX, surf, 40 * glace + (glace >= 1 ? BW : 0), hw); g.fillRect(BX + BW - 40 * glace, surf, 40 * glace, hw);
        g.save(); D.trait(g, 3, 'rgba(255,255,255,.95)'); g.beginPath(); for (i = 0; i < 7; i++) { if (glace < 0.2 + i * 0.1) continue; var ux = BX + 30 + D.alea(i) * (BW - 60), uy = surf + 16 + D.alea(i + 11) * (hw - 40); g.moveTo(ux - 16, uy - 8); g.lineTo(ux, uy); g.lineTo(ux + 14, uy - 10); g.moveTo(ux, uy); g.lineTo(ux + 3, uy + 16); } g.stroke(); g.restore();
      }
      g.fillStyle = 'rgba(255,255,255,.9)'; g.fillRect(BX, surf, BW, 5);
    } else {
      hw = HW * (1 - glace) * niveau; surf = BAS - hw;
      if (hw > 0.5) { g.fillStyle = '#a9e1f7'; g.fillRect(BX, surf, BW, hw); }
      var c = 66 * Math.pow(glace, 0.42);
      if (c > 2) cubes.forEach(function (q) { var yr = BAS - c / 2 - q.rang * c * 0.94, yf = surf + c * 0.36 - q.rang * 5; g.save(); g.translate(q.x, Math.min(yr, yf)); g.rotate(q.r); g.scale(c / 92, c / 92); O.glacon.d(g); g.restore(); });
      if (hw > 0.5) { g.fillStyle = 'rgba(70,170,232,.22)'; g.fillRect(BX, surf, BW, hw); g.fillStyle = 'rgba(255,255,255,.9)'; g.fillRect(BX, surf, BW, 5); }
      bulles.dessine(g, true);
    }
    g.restore();
    D.verre(g, BX, HAUT, BW, BAS - HAUT);
    if (o.repere) { g.save(); D.trait(g, 5, '#ef4d4d'); g.beginPath(); g.moveTo(BX - 16, BAS - HW); g.lineTo(BX + 34, BAS - HW); g.stroke(); g.restore(); D.texte(g, 'départ', BX - 22, BAS - HW, 19, '#ef4d4d', 'right'); }
  }
  s.dessine = function (g) {
    var i;
    // la plaque
    D.rr(g, BX - 34, BAS, BW + 68, T - BAS, 8); D.pf(g, o.froid ? '#bfe6f7' : '#4a4460');
    if (o.froid) { for (i = 0; i < 4; i++) D.flocon(g, BX + 10 + i * 74, BAS + 18, 9 + 5 * p, '#3aa7e8'); }
    else { D.rr(g, BX - 6, BAS + 7, BW + 12, 13, 6); g.fillStyle = 'rgb(' + Math.round(110 + 145 * p) + ',' + Math.round(80 - 20 * p) + ',' + Math.round(90 - 50 * p) + ')'; g.fill(); }
    nuages.dessine(g); contenu(g);
    // la manette
    D.rr(g, GX - 16, GY1 - 20, 32, GY0 - GY1 + 40, 16); D.pf(g, '#fffaf0');
    var ky = GY0 + (GY1 - GY0) * p; D.rr(g, GX - 8, ky, 16, GY0 - ky + 12, 8); g.fillStyle = o.froid ? '#3aa7e8' : '#ff8a3c'; g.fill();
    D.rond(g, GX, ky, 38); D.pf(g, o.froid ? '#bfe6f7' : '#ffc93c', 6);
    if (o.froid) D.flocon(g, GX, ky, 20, '#2b2140'); else D.flamme(g, GX, ky + 3, 15);
    D.texte(g, o.froid ? 'froid' : 'feu', GX, GY1 - 62, 26); D.texte(g, 'max', GX + 50, GY1, 17, '#6b6480', 'left'); D.texte(g, '0', GX + 50, GY0, 17, '#6b6480', 'left');
    // le thermomètre et sa sonde
    g.save(); D.trait(g, 5); g.beginPath(); g.moveTo(600, 100); g.bezierCurveTo(600, 40, BX + BW / 2 + 30, 60, BX + BW / 2 + 30, BAS - 40); g.stroke(); D.trait(g, 9, '#9aa0ad'); g.beginPath(); g.moveTo(BX + BW / 2 + 30, BAS - 96); g.lineTo(BX + BW / 2 + 30, BAS - 36); g.stroke(); g.restore();
    D.rr(g, 582, 100, 36, 372, 18); D.pf(g, '#fffaf0'); D.rond(g, 600, 476, 26); D.pf(g, '#fffaf0'); g.fillStyle = '#fffaf0'; g.fillRect(586, 440, 28, 22);
    var coul = Tp <= 0 ? '#3aa7e8' : Tp >= 100 ? '#ef4d4d' : '#ff8a3c';
    D.rond(g, 600, 476, 17); g.fillStyle = coul; g.fill(); D.rr(g, 593, yT(Tp), 14, 476 - yT(Tp), 7); g.fill();
    g.save(); D.trait(g, 3); g.beginPath(); for (i = -20; i <= 120; i += 10) { g.moveTo(618, yT(i)); g.lineTo(i % 50 ? 628 : 636, yT(i)); } g.stroke(); g.restore();
    [0, 100].forEach(function (v) { D.rr(g, 640, yT(v) - 17, 92, 34, 10); D.pf(g, Math.abs(Tp - v) < 0.5 ? '#ffc93c' : '#fffaf0', 4); D.texte(g, degres(v), 686, yT(v) + 1, 21); });
    D.rr(g, 520, 30, 160, 58, 14); D.pf(g, '#2b2140'); D.texte(g, degres(Tp), 600, 61, 34, '#8ff0b0');
    // le graphique : la température au fil du temps
    function yG(t) { return 440 - (t + 20) / 140 * 228; }
    var X0 = 770, X1 = 965, tmax = Math.max(6, temps * 1.08);
    D.rr(g, 745, 150, 235, 320, 14); D.pf(g, '#fffaf0', 5); D.texte(g, 'température', 862, 174, 19, '#6b6480');
    g.save(); g.setLineDash([7, 7]); D.trait(g, 2.5, '#3aa7e8'); g.beginPath(); g.moveTo(X0, yG(0)); g.lineTo(X1, yG(0)); g.stroke(); D.trait(g, 2.5, '#ef4d4d'); g.beginPath(); g.moveTo(X0, yG(100)); g.lineTo(X1, yG(100)); g.stroke(); g.restore();
    g.save(); D.trait(g, 3); g.beginPath(); g.moveTo(X0, 204); g.lineTo(X0, 448); g.lineTo(X1, 448); g.stroke();
    D.trait(g, 5, '#ff6b5e'); g.beginPath(); for (i = 0; i < pts.length; i++) { var px = X0 + (X1 - X0) * pts[i][0] / tmax, py = yG(pts[i][1]); if (i) g.lineTo(px, py); else g.moveTo(px, py); } g.lineTo(X0 + (X1 - X0) * temps / tmax, yG(Tp)); g.stroke(); g.restore();
    D.rond(g, X0 + (X1 - X0) * temps / tmax, yG(Tp), 6); D.pf(g, '#ffc93c', 3); D.texte(g, 'temps →', 930, 460, 15, '#6b6480');
  };
  s.bas = function (x, y) { if (Math.abs(x - GX) < 62 && y > GY1 - 60 && y < GY0 + 60) { pris = true; s.bouge(x, y); return true; } return false; };
  s.bouge = function (x, y) { if (pris) { var n = borne((GY0 - y) / (GY0 - GY1), 0, 1); if ((n >= 0.99) !== (p >= 0.99) || (n > 0) !== (p > 0)) L.son('clic'); p = n; } };
  s.haut = function () { pris = false; };
  s.geste = function () { return p < 0.95 ? [{ de: [GX, GY0 + (GY1 - GY0) * p], a: [GX, GY1 - 6] }] : []; };
  return s;
};

/* ───────── la buée : l'assiette froide dans la vapeur, le verre froid sorti du réfrigérateur ───────── */
S.buee = function () {
  var s = S.base('cuisine'), mode, pl, v, expo, bu, pris, dx, dy, bulles = new S.Parts(), nuages = new Nuages(), gouttes, chute;
  var BX = 280, BW = 240, BAS = T - 36, SURF = BAS - 150;
  s.essai = function (o) {
    mode = o.mode; expo = 0; bu = 0; pris = false; pl = { x: 800, y: T - 22 }; v = { x: 170, y: 322, ou: 'frigo' }; bulles.l = []; nuages.l = []; chute = [];
    gouttes = []; for (var i = 0; i < 9; i++) gouttes.push({ dx: -76 + i * 19, r: 0, seuil: D.alea(i) * 0.5 }); s.fini = false; s.resultat = null;
  };
  function dessous() { return mode === 'assiette' && Math.abs(pl.x - (BX + BW / 2)) < 125 && pl.y > 50 && pl.y < SURF - 30; }
  s.maj = function (dt) {
    var actif = false, i;
    if (mode === 'assiette') {
      actif = true;
      if (Math.random() < dt * 16) bulles.bulle(BX + 24 + Math.random() * (BW - 48), BAS - 6, SURF);
      if (Math.random() < dt * 5 && !L.calme) nuages.ajoute(BX + 40 + Math.random() * (BW - 80), SURF - 56);
      bulles.maj(dt); var sous = dessous(); nuages.maj(dt, function (p) { return sous && p.y < pl.y + 24 && Math.abs(p.x - pl.x) < 100; });
      if (sous) { expo += dt; gouttes.forEach(function (go) { if (expo > go.seuil) go.r += dt * (5 + go.seuil * 6); if (go.r > 10) { chute.push({ x: pl.x + go.dx, y: pl.y + 20, vy: 0 }); go.r = 2; L.son('goutte'); } }); if (expo > 3.6) s.fin('gouttes'); }
      for (i = chute.length - 1; i >= 0; i--) { chute[i].vy += 900 * dt; chute[i].y += chute[i].vy * dt; if (chute[i].y > SURF) chute.splice(i, 1); }
    } else {
      if (v.ou === 'table') { var ty = T - 70; if (Math.abs(v.y - ty) > 1) { v.y += (ty - v.y) * Math.min(1, 10 * dt); actif = true; } if (bu < 1) { bu = Math.min(1, bu + dt / 3.4); actif = true; if (bu >= 1) s.fin('buee'); } }
      else if (v.ou === 'frigo' && !pris && (Math.abs(v.x - 170) > 1 || Math.abs(v.y - 322) > 1)) { v.x += (170 - v.x) * Math.min(1, 9 * dt); v.y += (322 - v.y) * Math.min(1, 9 * dt); actif = true; }
    }
    return actif;
  };
  s.dessine = function (g) {
    var i;
    if (mode === 'assiette') {
      D.rr(g, BX - 34, BAS, BW + 68, T - BAS, 8); D.pf(g, '#4a4460'); D.rr(g, BX - 6, BAS + 7, BW + 12, 13, 6); g.fillStyle = '#ff5a3c'; g.fill();
      nuages.dessine(g);
      g.fillStyle = 'rgba(255,255,255,.35)'; g.fillRect(BX, SURF - 60, BW, BAS - SURF + 60);
      g.save(); D.interieur(g, BX, SURF - 60, BW, BAS - SURF + 60); g.clip(); g.fillStyle = '#a9e1f7'; g.fillRect(BX, SURF, BW, 200); g.fillStyle = 'rgba(255,255,255,.9)'; g.fillRect(BX, SURF, BW, 5); bulles.dessine(g, true); g.restore();
      D.verre(g, BX, SURF - 60, BW, BAS - SURF + 60);
      g.fillStyle = '#7fd0f2'; chute.forEach(function (c) { D.rond(g, c.x, c.y, 6); g.fill(); D.trait(g, 2.5); g.stroke(); });
      g.save(); g.translate(pl.x, pl.y);
      g.fillStyle = '#7fd0f2'; gouttes.forEach(function (go) { if (go.r > 0.5) { g.beginPath(); g.ellipse(go.dx, 14 + go.r * 0.7, go.r * 0.8, go.r, 0, 0, 6.2832); g.fill(); D.trait(g, 2.5); g.stroke(); } });
      g.beginPath(); g.moveTo(-105, -8); g.lineTo(105, -8); g.quadraticCurveTo(70, 18, 30, 18); g.lineTo(-30, 18); g.quadraticCurveTo(-70, 18, -105, -8); D.pf(g, '#dff1fb');
      D.flocon(g, 0, 4, 9, '#3aa7e8'); D.flocon(g, -50, 2, 6, '#3aa7e8'); D.flocon(g, 50, 2, 6, '#3aa7e8');
      g.restore();
      if (!pris && !expo) { D.rr(g, pl.x - 84, pl.y - 70, 168, 36, 12); D.pf(g, '#fffaf0', 4); D.texte(g, 'assiette froide', pl.x, pl.y - 51, 21); }
      return;
    }
    // le réfrigérateur ouvert
    D.rr(g, 40, 80, 270, T - 80, 16); D.pf(g, '#e9edf2'); D.rr(g, 60, 100, 230, T - 124, 10); D.pf(g, '#cfeefc', 4);
    g.save(); D.trait(g, 5); g.beginPath(); g.moveTo(60, 392); g.lineTo(290, 392); g.moveTo(60, 240); g.lineTo(290, 240); g.stroke(); g.restore();
    D.flocon(g, 100, 150, 16, '#3aa7e8'); D.flocon(g, 240, 180, 12, '#3aa7e8'); D.flocon(g, 220, 460, 14, '#3aa7e8');
    D.poly(g, [310, 80, 352, 60, 352, T - 20, 310, T]); D.pf(g, '#d5dbe5');
    D.texte(g, '4 °C', 175, 126, 22, '#3aa7e8');
    // le verre de jus bien froid
    g.save(); g.translate(v.x, v.y);
    g.fillStyle = 'rgba(255,255,255,.4)'; g.fillRect(-50, -70, 100, 140);
    g.save(); D.interieur(g, -50, -70, 100, 140); g.clip(); g.fillStyle = '#ffb03a'; g.fillRect(-50, -36, 100, 110); g.fillStyle = 'rgba(255,255,255,.8)'; g.fillRect(-50, -36, 100, 4);
    if (bu > 0) { g.fillStyle = 'rgba(255,255,255,' + (0.62 * bu) + ')'; g.fillRect(-50, -70, 100, 140); g.fillStyle = 'rgba(160,215,245,.95)'; for (i = 0; i < 16; i++) { var a = D.alea(i); if (bu < 0.3 + a * 0.6) continue; D.ell(g, -38 + D.alea(i + 20) * 76, -54 + D.alea(i + 40) * 96 + (bu - 0.3 - a * 0.6) * 30, 4, 5.5); g.fill(); } }
    g.restore(); D.verre(g, -50, -70, 100, 140); g.restore();
  };
  s.bas = function (x, y) {
    if (mode === 'assiette') { if (dist(x, y, pl.x, pl.y) < 110) { pris = true; dx = x - pl.x; dy = y - pl.y; return true; } return false; }
    if (dist(x, y, v.x, v.y) < 100) { pris = true; dx = x - v.x; dy = y - v.y; v.ou = 'main'; return true; } return false;
  };
  s.bouge = function (x, y) { if (!pris) return; if (mode === 'assiette') { pl.x = borne(x - dx, 110, D.W - 110); pl.y = borne(y - dy, 40, T - 22); } else { v.x = borne(x - dx, 60, D.W - 60); v.y = borne(y - dy, 80, T - 70); } };
  s.haut = function () { if (!pris) return; pris = false; if (mode === 'verre') { v.ou = v.x > 400 ? 'table' : 'frigo'; if (v.ou === 'table') L.son('toc'); } };
  s.geste = function () { if (mode === 'assiette') return dessous() ? [] : [{ de: [pl.x, pl.y], a: [BX + BW / 2, 170] }]; return v.ou === 'frigo' ? [{ de: [v.x, v.y], a: [660, 400] }] : []; };
  return s;
};

/* ───────── 4 ans : le soleil fait fondre le glaçon, sèche la flaque ; le congélateur gèle l'eau ───────── */
S.meteo = function () {
  var s = S.base('dehors'), mode, cl, prog, pris, dx, dy, v, gel, volutes;
  var SX = 790, SY = 120;
  function soleil() { return borne((dist(cl.x, cl.y, SX, SY) - 70) / 150, 0, 1); }
  s.essai = function (o) { mode = o.mode; s.decor = mode === 'gel' ? 'cuisine' : 'dehors'; cl = { x: SX, y: SY + 10 }; prog = 0; gel = 0; pris = false; v = { x: 220, y: T - 70, ou: 'table' }; volutes = []; s.fini = false; s.resultat = null; };
  s.maj = function (dt) {
    var actif = false, i;
    if (mode === 'gel') {
      if (v.ou === 'congel') { if (Math.abs(v.x - 750) > 1 || Math.abs(v.y - 290) > 1) { v.x += (750 - v.x) * Math.min(1, 10 * dt); v.y += (290 - v.y) * Math.min(1, 10 * dt); actif = true; } if (gel < 1) { gel = Math.min(1, gel + dt / 3.6); actif = true; if (gel >= 1) { L.son('ding'); s.fin('gele'); } } }
      else if (v.ou === 'table' && (Math.abs(v.x - 220) > 1 || Math.abs(v.y - (T - 70)) > 1)) { v.x += (220 - v.x) * Math.min(1, 9 * dt); v.y += (T - 70 - v.y) * Math.min(1, 9 * dt); actif = true; }
      return actif;
    }
    var e = soleil();
    if (e > 0 && prog < 1) { actif = true; prog = Math.min(1, prog + e * dt / 4.6); if (mode === 'flaque' && Math.random() < dt * 7 * e) volutes.push({ x: 300 + Math.random() * 260, y: 480, v: 0 }); if (mode === 'glacon' && Math.random() < dt * 3 * e) L.son('goutte'); if (prog >= 1) { L.son('ding'); s.fin(mode === 'glacon' ? 'fond' : 'part'); } }
    for (i = volutes.length - 1; i >= 0; i--) { actif = true; volutes[i].v += dt / 1.6; volutes[i].y -= 70 * dt; if (volutes[i].v >= 1) volutes.splice(i, 1); }
    return actif;
  };
  function nuage(g, x, y) { g.beginPath(); g.arc(x - 70, y + 10, 38, 0.5 * Math.PI, 1.5 * Math.PI); g.arc(x - 30, y - 24, 46, Math.PI, 1.9 * Math.PI); g.arc(x + 40, y - 14, 52, 1.2 * Math.PI, 0.1 * Math.PI); g.arc(x + 76, y + 18, 30, 1.6 * Math.PI, 0.5 * Math.PI); g.closePath(); D.pf(g, '#fbfdff'); }
  s.dessine = function (g) {
    var i;
    if (mode === 'gel') {
      D.rr(g, 590, 70, 330, T - 70, 16); D.pf(g, '#e9edf2'); D.rr(g, 612, 92, 286, 290, 10); D.pf(g, '#bfe3f7', 4); D.rr(g, 612, 400, 286, 98, 10); D.pf(g, '#d5dbe5', 4);
      g.save(); D.trait(g, 5); g.beginPath(); g.moveTo(612, 362); g.lineTo(898, 362); g.stroke(); g.restore();
      D.flocon(g, 650, 130, 16, '#3aa7e8'); D.flocon(g, 860, 150, 12, '#3aa7e8'); D.flocon(g, 845, 320, 14, '#3aa7e8'); D.texte(g, '−18 °C', 755, 450, 30, '#3aa7e8');
      D.poly(g, [920, 70, 968, 50, 968, T - 30, 920, T]); D.pf(g, '#d5dbe5');
      g.save(); g.translate(v.x, v.y); g.fillStyle = 'rgba(255,255,255,.4)'; g.fillRect(-50, -70, 100, 140);
      g.save(); D.interieur(g, -50, -70, 100, 140); g.clip(); var hh = 96 * (1 + 0.09 * gel);
      g.fillStyle = 'rgb(' + Math.round(127 + 105 * gel) + ',' + Math.round(208 + 40 * gel) + ',' + Math.round(242 + 13 * gel) + ')'; g.fillRect(-50, 70 - hh, 100, hh); g.fillStyle = 'rgba(255,255,255,.9)'; g.fillRect(-50, 70 - hh, 100, 4);
      if (gel > 0.3) { g.save(); D.trait(g, 3, 'rgba(255,255,255,' + Math.min(1, gel * 1.4 - 0.4) + ')'); g.beginPath(); g.moveTo(-30, 0); g.lineTo(-10, 20); g.lineTo(-22, 44); g.moveTo(-10, 20); g.lineTo(18, 10); g.lineTo(30, 34); g.moveTo(18, 10); g.lineTo(24, -12); g.stroke(); g.restore(); }
      g.restore(); D.verre(g, -50, -70, 100, 140);
      if (gel > 0.5) { D.flocon(g, -66, -50, 9, '#3aa7e8'); D.flocon(g, 68, -20, 8, '#3aa7e8'); }
      g.restore();
      return;
    }
    var e = soleil();
    g.save(); g.translate(SX, SY); g.globalAlpha = 0.25 + 0.75 * e; D.trait(g, 9, '#ffc93c'); for (i = 0; i < 12; i++) { g.rotate(Math.PI / 6); g.beginPath(); g.moveTo(0, -78); g.lineTo(0, -78 - 26 - (i % 2) * 16); g.stroke(); } g.globalAlpha = 1; g.restore();
    D.rond(g, SX, SY, 62); D.pf(g, '#ffc93c');
    g.save(); D.trait(g, 4); g.beginPath(); g.arc(SX, SY + 6, 26, 0.2 * Math.PI, 0.8 * Math.PI); g.stroke(); g.fillStyle = D.ENC; D.rond(g, SX - 20, SY - 12, 5); g.fill(); D.rond(g, SX + 20, SY - 12, 5); g.fill(); g.restore();
    if (e > 0.05) { g.save(); g.globalAlpha = 0.16 * e; g.fillStyle = '#ffe98a'; D.poly(g, [SX - 30, SY + 40, SX + 10, SY + 60, 640, D.H, 180, D.H]); g.fill(); g.restore(); }
    if (mode === 'glacon') {
      D.rr(g, 240, 452, 380, 24, 10); D.pf(g, '#c98b52'); D.rr(g, 290, 476, 22, 100, 6); D.pf(g, '#b3743f'); D.rr(g, 548, 476, 22, 100, 6); D.pf(g, '#b3743f');
      D.ell(g, 430, 448, 150, 18); D.pf(g, '#fffaf0'); if (prog > 0.02) { D.ell(g, 430, 446, 24 + 100 * prog, 3 + 8 * prog); g.fillStyle = '#7fd0f2'; g.fill(); D.trait(g, 3); g.stroke(); }
      var c = 1 - prog; if (c > 0.02) { g.save(); g.translate(430, 446 - 60 * Math.sqrt(c)); g.scale(1.3 * Math.sqrt(c) * (1 + 0.15 * prog), 1.3 * Math.sqrt(c)); O.glacon.d(g); g.restore(); if (e > 0 && prog > 0) { g.fillStyle = '#7fd0f2'; D.rond(g, 372 + 14 * c, 424, 5); g.fill(); D.rond(g, 496 - 14 * c, 418, 5); g.fill(); } }
    } else {
      var k = Math.pow(1 - prog, 0.7); if (k > 0.01) { D.ell(g, 430, 500, 220 * k, 40 * k); D.pf(g, '#7fd0f2'); D.reflet(g, 430 - 70 * k, 492, 50 * k, 7 * k, 0, 0.6); }
      g.save(); volutes.forEach(function (w) { D.trait(g, 5, 'rgba(255,255,255,' + (0.8 * Math.sin(w.v * Math.PI)) + ')'); g.beginPath(); g.moveTo(w.x, w.y); g.bezierCurveTo(w.x - 16, w.y - 14, w.x + 16, w.y - 28, w.x, w.y - 44); g.stroke(); }); g.restore();
    }
    nuage(g, cl.x, cl.y);
  };
  s.bas = function (x, y) {
    if (mode === 'gel') { if (v.ou !== 'congel' && dist(x, y, v.x, v.y) < 100) { pris = true; dx = x - v.x; dy = y - v.y; v.ou = 'main'; return true; } return false; }
    if (Math.abs(x - cl.x) < 140 && Math.abs(y - cl.y) < 90) { pris = true; dx = x - cl.x; dy = y - cl.y; return true; } return false;
  };
  s.bouge = function (x, y) { if (!pris) return; if (mode === 'gel') { v.x = borne(x - dx, 60, D.W - 60); v.y = borne(y - dy, 80, T - 70); } else { cl.x = borne(x - dx, 110, D.W - 110); cl.y = borne(y - dy, 70, 330); } };
  s.haut = function () { if (!pris) return; pris = false; if (mode === 'gel') { v.ou = v.x > 580 && v.x < 930 && v.y < 420 ? 'congel' : 'table'; if (v.ou === 'congel') L.son('toc'); } };
  s.geste = function () { if (mode === 'gel') return v.ou === 'table' ? [{ de: [v.x, v.y], a: [750, 290] }] : []; return soleil() < 1 && prog < 1 ? [{ de: [cl.x, cl.y], a: [330, 110] }] : []; };
  return s;
};

/* ───────── 4 ans : chaud ou froid, on pose le thermomètre ───────── */
S.toucher = function () {
  var s = S.base('cuisine'), ob, th, niv, pris, dx, dy;
  s.essai = function (o) { ob = { o: O[o.objet], x: 640, y: T - O[o.objet].h / 2 }; th = { x: 200, y: 300 }; niv = 0.5; pris = false; s.fini = false; s.resultat = null; };
  function touche() { return dist(th.x, th.y + 130, ob.x - ob.o.w / 2 + 14, ob.y + ob.o.h / 4) < 62 || dist(th.x, th.y + 130, ob.x, ob.y) < 55; }
  s.maj = function (dt) {
    var c = touche() ? (ob.o.chaud ? 0.94 : 0.08) : 0.5, actif = false;
    if (Math.abs(c - niv) > 0.004) { niv += (c - niv) * Math.min(1, 1.6 * dt); actif = true; if (Math.random() < dt * 8) L.son(c > niv ? 'monte' : 'descend'); }
    if (touche() && Math.abs(c - niv) < 0.04) s.fin(ob.o.chaud ? 'chaud' : 'froid');
    return actif;
  };
  s.dessine = function (g) {
    g.save(); g.translate(ob.x, ob.y); ob.o.d(g); g.restore();
    var r = Math.round(58 + 181 * niv), v = Math.round(167 - 90 * Math.abs(niv - 0.5) * 2 * (niv > 0.5 ? 1 : 0.2)), b = Math.round(232 - 155 * niv);
    g.save(); g.translate(th.x, th.y); D.rr(g, -94, -150, 66, 250, 14); D.pf(g, '#fffaf0', 4); D.flamme(g, -61, -112, 15); D.flocon(g, -61, 66, 17, '#3aa7e8');
    g.save(); g.scale(1.6, 1); D.thermo(g, 316, niv, 'rgb(' + r + ',' + v + ',' + b + ')'); g.restore(); g.restore();
  };
  s.bas = function (x, y) { if (Math.abs(x - th.x) < 90 && Math.abs(y - th.y) < 190) { pris = true; dx = x - th.x; dy = y - th.y; return true; } return false; };
  s.bouge = function (x, y) { if (pris) { th.x = borne(x - dx, 50, D.W - 50); th.y = borne(y - dy, 160, T - 158); } };
  s.haut = function () { pris = false; };
  s.geste = function () { return touche() ? [] : [{ de: [th.x, th.y], a: [ob.x - ob.o.w / 2 + 6, ob.y + ob.o.h / 4 - 130] }]; };
  return s;
};

/* ───────── 7 ans : solide ou liquide ? on penche le bocal ───────── */
S.bocal = function () {
  var s = S.base('labo'), PX = 500, PY = T - 8, type, a, ac, bx, bv, sa, pris, vuG, vuD;
  s.essai = function (o) { type = o.type; a = 0; ac = 0; bx = 0; bv = 0; sa = 0; pris = false; vuG = vuD = false; s.fini = false; s.resultat = null; };
  s.maj = function (dt) {
    var avant = a, actif = false; a += (ac - a) * Math.min(1, 10 * dt); if (Math.abs(ac - a) < 0.001) a = ac;
    if (a !== avant) actif = true;
    if (a > 0.36) vuD = true; if (a < -0.36) vuG = true;
    if (type === 'glacon') { bv += (1500 * Math.sin(a) - 3.5 * bv) * dt; if (Math.abs(a) < 0.07 && Math.abs(bv) < 30) bv = 0; bx += bv * dt; if (Math.abs(bx) > 62) { if (Math.abs(bv) > 90) L.son('toc'); bx = 62 * (bx > 0 ? 1 : -1); bv = 0; } if (Math.abs(bv) > 1) actif = true; }
    if (type === 'sable') { sa += a - avant; if (Math.abs(sa) > 0.52) { sa = 0.52 * (sa > 0 ? 1 : -1); if (Math.random() < dt * 20) L.son('sable'); } }
    if (vuG && vuD && !pris && !actif && Math.abs(a) < 0.01) s.fin(type === 'eau' ? 'liquide' : 'solide');
    return actif || pris;
  };
  function demiPlan(g, ang, y0) { var c = Math.cos(ang), si = Math.sin(ang); g.beginPath(); g.moveTo(-600 * c, y0 - 600 * si); g.lineTo(600 * c, y0 + 600 * si); g.lineTo(600 * c - 900 * si, y0 + 600 * si + 900 * c); g.lineTo(-600 * c - 900 * si, y0 - 600 * si + 900 * c); g.closePath(); }
  s.dessine = function (g) {
    g.save(); g.setLineDash([10, 10]); D.trait(g, 3, 'rgba(43,33,64,.25)'); g.beginPath(); g.moveTo(250, PY - 150); g.lineTo(750, PY - 150); g.stroke(); g.restore();
    D.texte(g, 'horizontale', 790, PY - 150, 18, 'rgba(43,33,64,.5)', 'left');
    g.save(); g.translate(PX, PY); g.rotate(a);
    g.fillStyle = 'rgba(255,255,255,.4)'; g.fillRect(-125, -310, 250, 310);
    g.save(); D.interieur(g, -125, -310, 250, 310); g.clip();
    if (type === 'eau') { demiPlan(g, -a, -150); g.fillStyle = '#8fd4f2'; g.fill(); D.trait(g, 5, 'rgba(255,255,255,.95)'); g.stroke(); }
    else if (type === 'sable') { demiPlan(g, sa - a, -150); g.fillStyle = '#e3bd7f'; g.fill(); D.trait(g, 4, '#b98d4f'); g.stroke(); g.save(); g.clip(); g.fillStyle = '#b98d4f'; for (var i = 0; i < 90; i++) { g.fillRect(-120 + D.alea(i) * 240, -300 + D.alea(i + 100) * 300, 4, 4); } g.restore(); }
    else { g.save(); g.translate(bx, -58); g.scale(1.2, 1.2); O.cglace.d(g); g.restore(); }
    g.restore(); D.verre(g, -125, -310, 250, 310);
    g.restore();
    if (!pris && !vuG && !vuD) { g.save(); D.trait(g, 6, '#ff6b5e'); g.beginPath(); g.arc(PX, PY, 380, -Math.PI / 2 - 0.42, -Math.PI / 2 + 0.42); g.stroke(); [[-1], [1]].forEach(function (c) { var an = -Math.PI / 2 + c[0] * 0.42, x = PX + 380 * Math.cos(an), y = PY + 380 * Math.sin(an); g.beginPath(); g.moveTo(x - c[0] * 6, y - 16); g.lineTo(x + c[0] * 8, y + 6); g.lineTo(x - c[0] * 20, y + 8); g.stroke(); }); g.restore(); }
  };
  s.bas = function (x, y) { if (dist(x, y, PX, PY - 160) < 240) { pris = true; s.bouge(x, y); return true; } return false; };
  s.bouge = function (x, y) { if (pris) ac = borne(Math.atan2(x - PX, Math.max(60, PY - y)), -0.62, 0.62); };
  s.haut = function () { pris = false; ac = 0; };
  s.geste = function () { if (s.fini || (vuG && vuD)) return []; return [{ chemin: [[500, 250], [570, 255], [650, 290], [650, 292], [652, 292], [500, 250], [430, 255], [350, 290], [350, 292], [348, 292], [500, 250]], lent: 1 }]; };
  return s;
};

/* ───────── 7 ans : l'air se comprime, pas l'eau ───────── */
S.seringue = function () {
  var s = S.base('labo'), CY = 310, P0 = 340, type, px, pv, pris, off, maxi, effort, secoue, pousse;
  s.essai = function (o) { type = o.type; px = P0; pv = 0; pris = false; pousse = false; maxi = P0; effort = 0; secoue = 0; s.fini = false; s.resultat = null; };
  s.maj = function (dt) {
    var actif = false;
    if (!pris && type === 'air' && (Math.abs(px - P0) > 0.5 || Math.abs(pv) > 2)) { pv += (-160 * (px - P0) - 9 * pv) * dt; px += pv * dt; actif = true; }
    if (pris && pousse) { effort += dt * 1.6; secoue = 0.25; if (Math.random() < dt * 6) L.son('toc'); } // on pousse fort, même sans bouger le doigt : rien ne s'enfonce
    if (secoue > 0) { secoue = Math.max(0, secoue - dt); actif = true; }
    if (!pris && !actif) { if (type === 'air' && maxi > 500) s.fin('oui'); if (type === 'eau' && effort > 0.5) s.fin('non'); }
    return actif || pris;
  };
  s.dessine = function (g) {
    var i, sx = secoue > 0 ? Math.sin(secoue * 60) * 4 : 0;
    // le pied qui tient la seringue
    g.save(); D.trait(g, 9); g.beginPath(); g.moveTo(560, T); g.lineTo(560, CY + 60); g.stroke(); g.restore(); D.rr(g, 500, T - 16, 120, 16, 6); D.pf(g, '#6fb6ef'); D.rr(g, 520, CY + 44, 80, 22, 8); D.pf(g, '#6fb6ef');
    g.save(); g.translate(sx, 0);
    // la tige et le poussoir
    D.rr(g, px - 210, CY - 9, 214, 18, 5); D.pf(g, '#fffaf0'); D.rr(g, px - 228, CY - 52, 22, 104, 9); D.pf(g, '#ffc93c');
    // le corps
    g.fillStyle = 'rgba(255,255,255,.5)'; g.fillRect(310, CY - 44, 452, 88);
    g.fillStyle = type === 'eau' ? '#8fd4f2' : 'rgba(185,166,232,.22)'; g.fillRect(px + 22, CY - 41, 762 - px - 22, 82);
    if (type === 'air') { g.fillStyle = '#b9a6e8'; for (i = 0; i < 30; i++) { D.rond(g, px + 34 + D.alea(i) * (748 - px - 34), CY - 30 + D.alea(i + 50) * 60, 5.5); g.fill(); D.trait(g, 2); g.stroke(); } }
    D.rr(g, px, CY - 41, 22, 82, 5); D.pf(g, '#4a4460');
    D.rr(g, 310, CY - 44, 452, 88, 10); D.trait(g, 6); g.stroke(); D.rr(g, 298, CY - 58, 16, 116, 6); D.pf(g, '#e9edf2');
    g.save(); D.trait(g, 3, 'rgba(43,33,64,.5)'); g.beginPath(); for (i = 0; i < 8; i++) { g.moveTo(370 + i * 50, CY - 44); g.lineTo(370 + i * 50, CY - 26); } g.stroke(); g.restore();
    D.rr(g, 762, CY - 10, 32, 20, 3); D.pf(g, '#e9edf2'); D.rr(g, 790, CY - 20, 26, 40, 8); D.pf(g, '#ef4d4d');
    g.restore();
    D.rr(g, 720, CY + 80, 150, 36, 12); D.pf(g, '#fffaf0', 4); D.texte(g, 'bouchon', 795, CY + 99, 20); g.save(); D.trait(g, 3); g.beginPath(); g.moveTo(800, CY + 78); g.lineTo(803, CY + 28); g.stroke(); g.restore();
    D.rr(g, 420, 130, 240, 44, 14); D.pf(g, '#fffaf0', 4); D.texte(g, type === 'air' ? 'seringue pleine d’air' : 'seringue pleine d’eau', 540, 153, 21);
    if (type === 'air') { var k = (762 - P0 - 22) / (762 - px - 22); D.rond(g, 880, 190, 56); D.pf(g, '#fffaf0'); D.texte(g, 'pression', 880, 216, 16, '#6b6480'); g.save(); g.translate(880, 196); g.rotate(-1.9 + (k - 1) * 2.4); D.poly(g, [0, -44, 6, 0, -6, 0]); D.pf(g, '#ef4d4d', 3); g.restore(); D.rond(g, 880, 196, 6); D.pf(g, D.ENC, 2); }
  };
  s.bas = function (x, y) { if (x > px - 260 && x < px + 40 && Math.abs(y - CY) < 80) { pris = true; off = x - px; pv = 0; return true; } return false; };
  s.bouge = function (x) {
    if (!pris) return; var c = x - off;
    if (type === 'air') { px = c <= P0 ? Math.max(P0 - 6, c) : P0 + 262 * (1 - Math.exp(-(c - P0) / 200)); if (px > maxi) { if (Math.floor(px / 40) !== Math.floor(maxi / 40)) L.son('pfff'); maxi = px; } }
    else pousse = c > P0 + 24;
  };
  s.haut = function () { if (pris) { pris = false; pousse = false; if (type === 'air' && px > P0 + 30) L.son('pouic'); } };
  s.geste = function () { if (pris || s.fini || (type === 'air' ? maxi > 500 : effort > 0.5)) return []; return [{ chemin: [[px - 200, CY], [px - 60, CY], [px + 60, CY], [px + 100, CY], [px + 102, CY], [px + 100, CY], [px + 102, CY]], lent: 1 }]; };
  return s;
};
})();
