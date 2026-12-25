// Les simulations autour de l'eau : flotter ou couler, le bateau en pâte à modeler, mélanger, filtrer, et la balance.
// Chaque simulation rend : essai(o), maj(dt) → vrai tant que ça bouge, dessine(g), bas/bouge/haut (le doigt), geste() → le geste attendu.
(function () {
'use strict';
var D = window.D, O = D.O, L = window.Labo, T = D.TABLE;
var S = window.S = {};
function borne(v, a, b) { return Math.max(a, Math.min(b, v)); }
function dist(ax, ay, bx, by) { return Math.hypot(ax - bx, ay - by); }
S.borne = borne; S.dist = dist;
S.base = function (decor) {
  return { decor: decor || 'labo', fini: false, resultat: null, boutons: [], essai: function () {}, maj: function () { return false; }, dessine: function () {},
    bas: function () { return false; }, bouge: function () {}, haut: function () {}, geste: function () { return []; },
    fin: function (r) { if (!this.fini) { this.fini = true; this.resultat = r; } } };
};

/* ───────── la surface de l'eau : une rangée de ressorts qui se passent la vague ───────── */
function Eau(x0, x1, y) { this.x0 = x0; this.x1 = x1; this.y = y; this.n = 40; this.h = new Float32Array(41); this.v = new Float32Array(41); this.actif = false; }
Eau.prototype.plouf = function (x, f) {
  var i = Math.round((x - this.x0) / (this.x1 - this.x0) * this.n);
  for (var k = -2; k <= 2; k++) { var j = i + k; if (j >= 0 && j <= this.n) this.v[j] += f * (1 - Math.abs(k) / 3); }
  this.actif = true;
};
Eau.prototype.maj = function (dt) {
  if (!this.actif) return;
  var n = this.n, h = this.h, v = this.v, e = 0, i, d = dt / 2;
  for (var s = 0; s < 2; s++) {
    for (i = 0; i <= n; i++) { var ga = h[i > 0 ? i - 1 : i], dr = h[i < n ? i + 1 : i]; v[i] += (-26 * h[i] + 420 * (ga + dr - 2 * h[i])) * d; v[i] *= 1 - 2.4 * d; }
    for (i = 0; i <= n; i++) h[i] += v[i] * d;
  }
  for (i = 0; i <= n; i++) e += Math.abs(h[i]) + Math.abs(v[i]) * 0.05;
  if (e < 4) { this.actif = false; for (i = 0; i <= n; i++) { h[i] = 0; v[i] = 0; } }
};
Eau.prototype.niv = function (x) { var u = borne((x - this.x0) / (this.x1 - this.x0) * this.n, 0, this.n), i = Math.floor(u), f = u - i; return this.h[i] * (1 - f) + this.h[Math.min(this.n, i + 1)] * f; };
Eau.prototype.chemin = function (g, bas) {
  g.beginPath(); g.moveTo(this.x0, bas); for (var i = 0; i <= this.n; i++) g.lineTo(this.x0 + (this.x1 - this.x0) * i / this.n, this.y + this.h[i]); g.lineTo(this.x1, bas); g.closePath();
};
Eau.prototype.ligne = function (g) { g.beginPath(); for (var i = 0; i <= this.n; i++) { var x = this.x0 + (this.x1 - this.x0) * i / this.n, y = this.y + this.h[i]; if (i) g.lineTo(x, y); else g.moveTo(x, y); } };
S.Eau = Eau;

// gouttes d'éclaboussure et bulles
function Parts() { this.l = []; }
Parts.prototype.eclabousse = function (x, y, n, f) { if (L.calme) n = Math.ceil(n / 3); for (var i = 0; i < n; i++) this.l.push({ x: x + (Math.random() - 0.5) * 50, y: y, vx: (Math.random() - 0.5) * 260, vy: -f * (0.5 + Math.random() * 0.6), r: 3 + Math.random() * 4, g: 1, sol: y + 4 }); };
Parts.prototype.bulle = function (x, y, haut) { this.l.push({ x: x, y: y, vx: (Math.random() - 0.5) * 14, vy: -70 - Math.random() * 50, r: 2.5 + Math.random() * 4, g: 0, sol: haut }); };
Parts.prototype.maj = function (dt) {
  for (var i = this.l.length - 1; i >= 0; i--) { var p = this.l[i]; if (p.g) { p.vy += 1500 * dt; } p.x += p.vx * dt; p.y += p.vy * dt; if (p.g ? (p.vy > 0 && p.y > p.sol) : p.y < p.sol) this.l.splice(i, 1); }
  return this.l.length > 0;
};
Parts.prototype.dessine = function (g, bulles) {
  for (var i = 0; i < this.l.length; i++) { var p = this.l[i]; if (!p.g !== !!bulles) continue; D.rond(g, p.x, p.y, p.r); if (p.g) { g.fillStyle = '#9fdcf7'; g.fill(); D.trait(g, 2.5); g.stroke(); } else { D.trait(g, 2.5, 'rgba(255,255,255,.9)'); g.stroke(); } }
};
S.Parts = Parts;

// un grand bac d'eau : dessine le fond, appelle dedans() pour ce qui est dans l'eau, puis l'eau par-dessus et la vitre
function bac(g, B, eau, dedans) {
  g.fillStyle = 'rgba(255,255,255,.35)'; g.fillRect(B.x, B.y, B.w, B.h);
  g.save(); D.interieur(g, B.x, B.y, B.w, B.h); g.clip();
  eau.chemin(g, B.y + B.h); g.fillStyle = '#a9e1f7'; g.fill();
  dedans();
  eau.chemin(g, B.y + B.h); g.fillStyle = 'rgba(70,170,232,.34)'; g.fill();
  eau.ligne(g); D.trait(g, 5, 'rgba(255,255,255,.95)'); g.stroke();
  g.restore();
  D.verre(g, B.x, B.y, B.w, B.h);
}
// un bloc de la troisième série : sa masse (g), son volume (mL), et le liquide du bac (en g pour 1 mL ; l'eau : 1)
function bloc(o) {
  var c = o.cube, t = Math.round(18 * Math.cbrt(c.v)), w = o.oeuf ? 72 : t, h = o.oeuf ? 88 : t;
  return { w: w, h: h, rho: c.m / c.v / (o.liq || 1), d: function (g) {
    if (o.oeuf) { D.ell(g, 0, 0, w / 2, h / 2); D.pf(g, c.c); D.reflet(g, -12, -18, 8, 13, 0.4); } else { D.rr(g, -w / 2, -h / 2, w, h, Math.min(12, w / 5)); D.pf(g, c.c); D.reflet(g, -w * 0.24, -h * 0.28, w * 0.14, h * 0.07, 0); }
    var s = c.m + ' g, ' + c.v + ' mL', y = -h / 2 - 30; D.rr(g, -100, y - 21, 200, 42, 10); D.pf(g, '#fffaf0', 3); D.texte(g, s, 0, y + 2, 29); if (w > 60 && c.nom) D.texte(g, c.nom, 0, 4, w > 100 ? 40 : 22);
  } };
}
S.bloc = bloc;
function pose(g, q) { g.save(); g.translate(q.x, q.y); if (q.rot) g.rotate(q.rot); q.o.d(g); g.restore(); }

/* ───────── flotte ou coule ───────── */
S.bassin = function () {
  var s = S.base('labo'), B = { x: 350, y: 150, w: 590, h: 370 }, SURF = 265, FOND = B.y + B.h - 8, HX = 175;
  var eau = new Eau(B.x + 5, B.x + B.w - 5, SURF), ps = new Parts(), objs = [], cur = null, pris = null, dx = 0, dy = 0, liquide = null;
  function libre(q, x) { // dans l'eau, on ne s'empile pas
    var fl = q.o.rho < 1, n = 0, x0, ok;
    x = x0 = borne(x, B.x + q.o.w / 2 + 14, B.x + B.w - q.o.w / 2 - 14);
    do {
      ok = true;
      for (var i = 0; i < objs.length; i++) { var p = objs[i]; if (p !== q && (p.et === 'eau' || p.et === 'pose') && (p.o.rho < 1) === fl && Math.abs(p.xc - x) < (p.o.w + q.o.w) / 2 + 6) ok = false; }
      if (!ok) { n++; x = x0 + (n % 2 ? 1 : -1) * Math.ceil(n / 2) * 36; if (x < B.x + q.o.w / 2 + 14 || x > B.x + B.w - q.o.w / 2 - 14) ok = false; }
    } while (!ok && n < 30);
    return borne(x, B.x + q.o.w / 2 + 14, B.x + B.w - q.o.w / 2 - 14);
  }
  function entre(q, v) { q.et = 'eau'; q.t = 0; q.xc = q.x; q.xc = libre(q, q.x); eau.plouf(q.x, 120 + Math.min(700, v) * 0.7 + q.o.w); ps.eclabousse(q.x, SURF, 10, 200 + v * 0.35); L.son('plouf'); q.vy = v * 0.25; }
  s.essai = function (o) {
    objs = objs.filter(function (q) { return q.et === 'eau' || q.et === 'pose'; });
    if (o.vide) objs = []; liquide = o.eau ? o : null; var ob = o.cube ? bloc(o) : O[o.objet];
    cur = { o: ob, x: HX, y: T - ob.h / 2, vy: 0, et: 'table', rot: 0, t: 0, xc: HX }; objs.push(cur); pris = null; s.fini = false; s.resultat = null;
  };
  s.maj = function (dt) {
    var actif = eau.actif; eau.maj(dt);
    objs.forEach(function (q) {
      var o = q.o;
      if (q.et === 'chute') {
        actif = true; q.vy += 1900 * dt; q.y += q.vy * dt;
        var dedans = q.x > B.x + 12 && q.x < B.x + B.w - 12;
        if (dedans && q.y + o.h / 2 > SURF) entre(q, q.vy);
        else if (!dedans && q.y >= T - o.h / 2) { q.y = T - o.h / 2; q.et = 'table'; q.vy = 0; L.son('toc'); }
      } else if (q.et === 'eau') {
        actif = true; q.x += (q.xc - q.x) * Math.min(1, 3 * dt); q.t += dt;
        if (o.rho < 1) {
          var eq = SURF + o.h * (o.rho - 0.5); q.vy += (-70 * (q.y - eq) - 6 * q.vy) * dt; q.y += q.vy * dt;
          if (q.t > 0.9 && Math.abs(q.y - eq) < 1.5 && Math.abs(q.vy) < 8 && Math.abs(q.xc - q.x) < 2) { q.et = 'pose'; q.y = eq; if (q === cur) s.fin('flotte'); }
        } else {
          q.vy += (150 - q.vy) * Math.min(1, 3 * dt); q.y += q.vy * dt; q.rot = Math.sin(q.y / 36) * 0.12;
          if (Math.random() < dt * 10) ps.bulle(q.x + (Math.random() - 0.5) * o.w * 0.6, q.y - o.h / 3, SURF);
          if (q.y + o.h / 2 >= FOND) { q.y = FOND - o.h / 2; q.et = 'pose'; q.rot = 0; L.son('toc'); if (q === cur) s.fin('coule'); }
        }
      } else if (q.et === 'table' && Math.abs(q.x - HX) > 1) { actif = true; q.x += (HX - q.x) * Math.min(1, 7 * dt); }
      else if (q.et === 'pose' && o.rho < 1) q.y = SURF + o.h * (o.rho - 0.5) + eau.niv(q.x) * 0.7;
    });
    if (ps.maj(dt)) actif = true;
    return actif;
  };
  s.dessine = function (g) {
    bac(g, B, eau, function () { if (liquide) { eau.chemin(g, B.y + B.h); g.fillStyle = liquide.teinte; g.fill(); } objs.forEach(function (q) { if (q.et === 'eau' || q.et === 'pose') pose(g, q); }); ps.dessine(g, true); });
    if (cur && cur.o.w && liquide) { D.rr(g, B.x + B.w - 244, B.y - 62, 240, 46, 10); D.pf(g, '#fffaf0', 4); D.texte(g, liquide.eau, B.x + B.w - 124, B.y - 38, 29); }
    objs.forEach(function (q) { if (q.et !== 'eau' && q.et !== 'pose') pose(g, q); });
    ps.dessine(g, false);
  };
  s.bas = function (x, y) {
    for (var i = objs.length - 1; i >= 0; i--) { var q = objs[i]; if (dist(x, y, q.x, q.y) < Math.max(56, Math.max(q.o.w, q.o.h) / 2 + 18)) { pris = q; dx = x - q.x; dy = y - q.y; q.et = 'tenu'; q.rot = 0; return true; } }
    return false;
  };
  s.bouge = function (x, y) { if (pris) { pris.x = borne(x - dx, 40, D.W - 40); pris.y = borne(y - dy, 40, T - pris.o.h / 2); } };
  s.haut = function () {
    if (!pris) return; var q = pris; pris = null; q.vy = 0;
    if (q.x > B.x - 30 && q.x < B.x + B.w + 30 && q.y > B.y - 40) q.x = borne(q.x, B.x + q.o.w / 2 + 14, B.x + B.w - q.o.w / 2 - 14);
    if (q.x > B.x + 12 && q.x < B.x + B.w - 12 && q.y + q.o.h / 2 > SURF) entre(q, 60); else q.et = 'chute';
  };
  s.geste = function () { return cur && (cur.et === 'table' || cur.et === 'tenu') ? [{ de: [cur.x, cur.y], a: [B.x + B.w / 2, 190] }] : []; };
  return s;
};

/* ───────── le bateau en pâte à modeler ───────── */
S.bateau = function () {
  var s = S.base('labo'), B = { x: 350, y: 150, w: 590, h: 370 }, SURF = 265, FOND = B.y + B.h - 8, HX = 175;
  var eau = new Eau(B.x + 5, B.x + B.w - 5, SURF), ps = new Parts(), mode = 'modele', c = 0, cv = 0, bt, n = 0, pris = null, dx = 0, dy = 0, d0 = null, traine = false, vols = [], attente = 0;
  function A() { return 50 + 55 * cv; } function Bb() { return 50 - 12 * cv; }
  function creux(x) { var a = A(), b = Bb(), yr = -b * 0.2 * cv, yt = -b * 2.3 + (b * 0.7 + b * 2.3) * cv, u = borne((x + a) / (2 * a), 0, 1); return (1 - u) * (1 - u) * yr + 2 * u * (1 - u) * yt + u * u * yr; }
  function coque(g) {
    var a = A(), b = Bb(), yr = -b * 0.2 * cv, yt = -b * 2.3 + (b * 0.7 + b * 2.3) * cv;
    g.beginPath(); g.moveTo(-a, yr); g.bezierCurveTo(-a, b * 1.3, a, b * 1.3, a, yr); g.quadraticCurveTo(0, yt, -a, yr); g.closePath(); D.pf(g, '#e85fb0');
    g.save(); D.trait(g, 4, '#c23f90'); g.beginPath(); g.moveTo(-a * 0.5, b * 0.55); g.quadraticCurveTo(0, b * 0.85, a * 0.5, b * 0.55); g.stroke(); g.restore();
  }
  s.essai = function (o) {
    mode = o.mode; s.fini = false; s.resultat = null; n = 0; vols = []; attente = 0; pris = null;
    if (mode === 'modele') { c = cv = 0; bt = { x: HX, y: T - 49, vy: 0, et: 'table', rot: 0 }; }
    else { c = cv = 1; bt = { x: 650, y: SURF, vy: 0, et: 'eau', rot: 0 }; }
  };
  function ajoute() {
    n++; L.son('toc'); eau.plouf(bt.x, 90); bt.vy += 60;
    if (n > 5) { bt.et = 'coule'; L.son('plouf'); ps.eclabousse(bt.x, SURF, 12, 320); }
  }
  s.maj = function (dt) {
    var actif = eau.actif; eau.maj(dt);
    if (Math.abs(c - cv) > 0.002) { cv += (c - cv) * Math.min(1, 9 * dt); actif = true; } else cv = c;
    var b = Bb();
    if (bt.et === 'table') { var yt = T - b * 0.98; if (Math.abs(bt.y - yt) > 0.5 || Math.abs(bt.x - HX) > 1) { bt.y += (yt - bt.y) * Math.min(1, 10 * dt); bt.x += (HX - bt.x) * Math.min(1, 7 * dt); actif = true; } }
    else if (bt.et === 'chute') {
      actif = true; bt.vy += 1900 * dt; bt.y += bt.vy * dt; var ded = bt.x > B.x + 12 && bt.x < B.x + B.w - 12;
      if (ded && bt.y + b > SURF) { eau.plouf(bt.x, 200 + Math.min(600, bt.vy) * 0.6); ps.eclabousse(bt.x, SURF, 10, 300); L.son('plouf'); bt.vy *= 0.25; bt.et = c >= 0.99 ? 'eau' : 'coule'; bt.t = 0; }
      else if (!ded && bt.y >= T - b) { bt.et = 'table'; bt.vy = 0; }
    } else if (bt.et === 'eau') {
      var eq = SURF + 16 + n * 5 - 37; bt.vy += (-70 * (bt.y - eq) - 6 * bt.vy) * dt; bt.y += bt.vy * dt; bt.t = (bt.t || 0) + dt;
      if (Math.abs(bt.y - eq) > 0.6 || Math.abs(bt.vy) > 4) actif = true;
      else if (mode === 'modele' && bt.t > 0.9) s.fin('flotte');
    } else if (bt.et === 'coule') {
      actif = true; bt.vy += (140 - bt.vy) * Math.min(1, 3 * dt); bt.y += bt.vy * dt; bt.rot = Math.sin(bt.y / 34) * 0.14;
      if (Math.random() < dt * 14) ps.bulle(bt.x + (Math.random() - 0.5) * 120, bt.y - 20, SURF);
      if (bt.y + b * 0.98 >= FOND) { bt.y = FOND - b * 0.98; bt.rot = 0; bt.et = 'fond'; attente = 0; L.son('toc'); if (mode === 'charge') { s.note = 5; s.fin('5'); } }
    } else if (bt.et === 'fond' && mode === 'modele') {
      actif = true; attente += dt;
      if (attente > 1.1) { bt.et = 'table'; L.dit('Elle coule encore : elle n’est pas assez creuse. Appuie encore dessus !'); }
    }
    for (var i = vols.length - 1; i >= 0; i--) { var v = vols[i]; actif = true; v.t += dt / 0.55; if (v.t >= 1) { vols.splice(i, 1); if (bt.et === 'eau') ajoute(); } }
    if (ps.maj(dt)) actif = true;
    return actif;
  };
  function billesDedans(g) { var xs = [-50, -25, 0, 25, 50, 0]; for (var i = 0; i < n; i++) { g.save(); g.translate(xs[i], i === 5 ? creux(0) - 36 : creux(xs[i]) - 13); g.scale(0.5, 0.5); O.bille.d(g); g.restore(); } }
  function bateau(g) { g.save(); g.translate(bt.x, bt.y); g.rotate(bt.rot); billesDedans(g); coque(g); g.restore(); }
  s.dessine = function (g) {
    var dans = bt.et === 'eau' || bt.et === 'coule' || bt.et === 'fond';
    bac(g, B, eau, function () { if (dans) bateau(g); ps.dessine(g, true); });
    if (!dans) bateau(g);
    if (mode === 'charge') {
      D.rr(g, 95, T - 30, 160, 30, 8); D.pf(g, '#ffc93c');
      for (var i = 0; i < 7; i++) { g.save(); g.translate(118 + (i % 4) * 38 + (i > 3 ? 19 : 0), T - 42 - (i > 3 ? 24 : 0)); g.scale(0.6, 0.6); O.bille.d(g); g.restore(); }
      D.rr(g, 100, 60, 150, 70, 14); D.pf(g, '#fffaf0'); D.texte(g, n > 5 ? '5' : String(n), 136, 97, 44, '#ff6b5e'); D.texte(g, n > 1 ? 'billes' : 'bille', 198, 99, 22);
      vols.forEach(function (v) { var x = v.x0 + (bt.x - v.x0) * v.t, y = v.y0 + (bt.y - 30 - v.y0) * v.t - Math.sin(v.t * Math.PI) * 190; g.save(); g.translate(x, y); g.scale(0.6, 0.6); O.bille.d(g); g.restore(); });
      if (pris === 'bille') { g.save(); g.translate(dx, dy); g.scale(0.6, 0.6); O.bille.d(g); g.restore(); }
    }
    ps.dessine(g, false);
  };
  s.bas = function (x, y) {
    if (mode === 'charge') { if (bt.et === 'eau' && dist(x, y, 175, T - 50) < 95) { pris = 'bille'; dx = x; dy = y; d0 = [x, y]; traine = false; return true; } return false; }
    if ((bt.et === 'table' || bt.et === 'eau') && dist(x, y, bt.x, bt.y) < 110) { pris = 'pate'; dx = x - bt.x; dy = y - bt.y; d0 = [x, y]; traine = false; return true; }
    return false;
  };
  s.bouge = function (x, y) {
    if (!pris) return;
    if (!traine && dist(x, y, d0[0], d0[1]) > 14) { traine = true; if (pris === 'pate') bt.et = 'tenu'; }
    if (pris === 'bille') { dx = x; dy = y; } else if (traine) { bt.x = borne(x - dx, 60, D.W - 60); bt.y = borne(y - dy, 50, T - 40); }
  };
  s.haut = function (x, y, annule) {
    if (!pris) return; var p = pris; pris = null;
    if (annule && !traine) return; // un geste repris par le système n'est pas un toucher
    if (p === 'bille') {
      if (!traine) vols.push({ x0: 175, y0: T - 60, t: 0 });
      else if (Math.abs(x - bt.x) < 130 && y < bt.y + 50 && y > bt.y - 260) vols.push({ x0: x, y0: y, t: 0.75 });
      return;
    }
    if (!traine) { if (bt.et === 'table' && c < 1) { c = Math.min(1, c + 0.2); L.son('pouic'); bt.y += 6; } return; }
    bt.vy = 0;
    if (bt.x > B.x - 60 && bt.x < B.x + B.w + 60 && bt.y > B.y - 60) bt.x = borne(bt.x, B.x + 124, B.x + B.w - 124);
    bt.et = 'chute';
  };
  s.geste = function () {
    if (mode === 'charge') return bt.et === 'eau' && !vols.length ? [{ de: [175, T - 50], a: [bt.x, bt.y - 70] }] : [];
    if (bt.et !== 'table') return [];
    return c < 1 ? [{ tap: [bt.x, bt.y] }] : [{ de: [bt.x, bt.y], a: [B.x + B.w / 2, 190] }];
  };
  return s;
};

/* ───────── ça se mélange à l'eau ? ───────── */
S.melange = function () {
  var s = S.base('cuisine'), CX = 510, V, SURF, SEUIL = 1500, N = 64;
  var TYPES = { sucre: { g: '#ffffff', r: 4, dissout: 1, nom: 'sucre' }, sel: { g: '#ffffff', r: 3.5, dissout: 1, nom: 'sel' }, sable: { g: '#e0ad62', r: 4.5, trouble: 1, bord: '#a87a3f' }, gravier: { g: '#8d93a1', r: 7.5 },
    huile: { liq: '#ffd23c', nom: 'huile' }, sirop: { liq: '#e8395a', nom: 'sirop' } };
  var k, ty, et, tv, grains, brass, om, teinte, couche, trouble, pause, h, pris, sp, dernier, bal, gouttes, eau;
  s.essai = function (o) {
    k = o.produit; ty = TYPES[k]; bal = !!o.balance; var bas = bal ? T - 46 : T;
    V = { x: 380, y: bas - 270, w: 260, h: 270 }; SURF = bas - 196; eau = new Eau(V.x + 4, V.x + V.w - 4, SURF);
    et = 'attente'; tv = 0; brass = 0; om = 0; teinte = 0; couche = 0; trouble = 0; pause = 0; pris = null; h = { x: 170, y: 330, rot: 0 }; sp = { x: CX + 40, y: bas - 60 };
    grains = []; gouttes = [];
    if (!ty.liq) for (var i = 0; i < N; i++) { var u = (Math.random() + Math.random() + Math.random() - 1.5) / 1.5, x = CX + u * 105; grains.push({ x: x, y: bas - 10 - Math.random() * 30 * (1 - u * u), px: CX - 8 + Math.random() * 16, py: V.y - 20, vy: 0, ph: Math.random() * 6.28, a: Math.random(), seuil: (i + 0.5) / N, vis: 1, q: i / N, et: 'reserve' }); }
    else for (i = 0; i < 16; i++) gouttes.push({ ph: Math.random() * 6.28, a: 0.25 + Math.random() * 0.75, r: 7 + Math.random() * 9, d: 0.15 + Math.random() * 0.85 });
    s.fini = false; s.resultat = null;
  };
  s.maj = function (dt) {
    var actif = eau.actif, bas = V.y + V.h, i, gr; eau.maj(dt);
    if (et === 'verse') {
      actif = true; tv = Math.min(1, tv + dt / 1.4); h.x += (CX - 110 - h.x) * Math.min(1, 9 * dt); h.y += (V.y - 70 - h.y) * Math.min(1, 9 * dt); h.rot += (1 - h.rot) * Math.min(1, 6 * dt);
      if (ty.liq) couche = tv; if (Math.random() < dt * 12) eau.plouf(CX + (Math.random() - 0.5) * 30, 50);
      if (tv >= 1) { et = 'remue'; L.son('ding'); }
    } else if (h.rot > 0.01 || Math.abs(h.x - 170) > 1) { actif = true; h.rot += (0 - h.rot) * Math.min(1, 6 * dt); h.x += (170 - h.x) * Math.min(1, 6 * dt); h.y += (330 - h.y) * Math.min(1, 6 * dt); }
    om *= Math.exp(-1.5 * dt); if (om > 0.02) actif = true;
    var frac = Math.min(1, brass / SEUIL), reste = 0;
    for (i = 0; i < grains.length; i++) {
      gr = grains[i];
      if (gr.et === 'reserve') { if (et !== 'attente' && tv >= gr.q) { gr.et = 'tombe'; gr.vy = 120; } continue; }
      if (gr.et === 'tombe') { actif = true; gr.vy += (gr.py > SURF ? 200 - gr.vy : 900) * dt * (gr.py > SURF ? 4 : 1); gr.py += gr.vy * dt; gr.px += (gr.x - gr.px) * Math.min(1, 2.5 * dt); if (gr.py >= gr.y) { gr.py = gr.y; gr.px = gr.x; gr.et = 'pose'; } continue; }
      if (ty.dissout && gr.seuil < frac) { if (gr.vis > 0) { gr.vis -= 2.5 * dt; actif = true; } }
      if (gr.vis > 0) reste++;
      gr.ph += om * (3 + gr.a * 4) * dt;
      var leve = om * (k === 'gravier' ? 8 + 26 * gr.a : 30 + 150 * gr.a), tx = gr.x + (om > 0.05 ? Math.cos(gr.ph) * 70 * om * (0.4 + gr.a) : 0), tyy = gr.y - leve;
      tx = borne(tx, V.x + 14, V.x + V.w - 14);
      if (Math.abs(gr.px - tx) > 0.5 || Math.abs(gr.py - tyy) > 0.5) { actif = true; gr.px += (tx - gr.px) * Math.min(1, 6 * dt); gr.py += (tyy - gr.py) * Math.min(1, (om > 0.05 ? 6 : 2.4) * dt); }
    }
    if (ty.trouble) { var ct = Math.min(1, om * 1.4); trouble += (ct - trouble) * Math.min(1, (ct > trouble ? 3 : 0.9) * dt); if (trouble > 0.02) actif = true; }
    if (k === 'sirop') teinte = frac;
    if (et === 'remue' && brass >= SEUIL) {
      if (ty.dissout) { if (!reste) s.fin('melange'); }
      else if (k === 'sirop') s.fin('melange');
      else if (om < 0.06) { pause += dt; actif = true; if (pause > 1.3) s.fin('pas'); } else pause = 0;
    }
    return actif;
  };
  function recipient(g) { // la cuillère pleine ou la bouteille, qu'on apporte au-dessus du verre
    g.save(); g.translate(h.x, h.y);
    if (ty.liq) { g.rotate(h.rot * 1.9); D.bouteille(g, ty.liq, ty.nom); }
    else { g.rotate(-h.rot * 1.1); g.scale(-1.5, 1.5); D.cuillere(g, et === 'attente' || tv < 0.9 ? ty.g : null); g.restore(); g.save(); g.translate(h.x, h.y); if (et === 'attente') { D.rr(g, -52, 34, 104, 34, 12); D.pf(g, '#fffaf0', 4); D.texte(g, k, 0, 52, 22); } }
    g.restore();
  }
  s.dessine = function (g) {
    var bas = V.y + V.h, i, gr;
    if (bal) { D.rr(g, V.x - 40, bas, V.w + 80, T - bas, 10); D.pf(g, '#e9edf2'); D.rr(g, CX - 70, bas + 8, 140, 32, 6); D.pf(g, '#2b2140', 3); D.texte(g, (200 + Math.round(20 * tv)) + ' g', CX, bas + 25, 26, '#8ff0b0'); }
    g.fillStyle = 'rgba(255,255,255,.35)'; g.fillRect(V.x, V.y, V.w, V.h);
    g.save(); D.interieur(g, V.x, V.y, V.w, V.h); g.clip();
    eau.chemin(g, bas); g.fillStyle = k === 'sirop' ? 'rgb(' + Math.round(169 + 86 * teinte) + ',' + Math.round(225 - 60 * teinte) + ',' + Math.round(247 - 62 * teinte) + ')' : '#a9e1f7'; g.fill();
    if (trouble > 0.01) { eau.chemin(g, bas); g.fillStyle = 'rgba(190,140,80,' + (0.45 * trouble) + ')'; g.fill(); }
    if (k === 'sirop' && couche > 0) { var ep = 40 * couche * (1 - teinte); if (ep > 0.5) { g.fillStyle = ty.liq; g.beginPath(); g.moveTo(V.x, bas); g.lineTo(V.x, bas - ep); g.quadraticCurveTo(CX, bas - ep * 1.5, V.x + V.w, bas - ep); g.lineTo(V.x + V.w, bas); g.fill(); }
      if (om > 0.08 && teinte < 1) { g.save(); D.trait(g, 7, 'rgba(232,57,90,' + (0.5 * (1 - teinte)) + ')'); for (i = 0; i < 3; i++) { g.beginPath(); g.ellipse(CX, bas - 60 - i * 36, 90 - i * 10, 16, 0, brass / 60 + i * 2, brass / 60 + i * 2 + 2.6); g.stroke(); } g.restore(); } }
    if (et === 'verse') { g.fillStyle = ty.liq || ty.g; if (ty.liq) g.fillRect(CX - 6, V.y - 60, 12, (k === 'huile' ? SURF : bas) - V.y + 60); }
    for (i = 0; i < grains.length; i++) { gr = grains[i]; if (gr.et === 'reserve' || gr.vis <= 0) continue; g.globalAlpha = Math.max(0, gr.vis); g.fillStyle = ty.g; if (k === 'gravier') { D.rond(g, gr.px, gr.py, ty.r); g.fill(); D.trait(g, 2); g.stroke(); } else { g.fillRect(gr.px - ty.r, gr.py - ty.r, ty.r * 2, ty.r * 2); g.strokeStyle = ty.bord || 'rgba(43,33,64,.55)'; g.lineWidth = 1.5; g.strokeRect(gr.px - ty.r, gr.py - ty.r, ty.r * 2, ty.r * 2); } }
    g.globalAlpha = 1;
    if (k === 'huile' && couche > 0) {
      var di = Math.min(1, om * 1.6); g.fillStyle = ty.liq;
      for (i = 0; i < gouttes.length; i++) { var go = gouttes[i]; if (di < 0.03) break; D.rond(g, CX + Math.cos(go.ph + brass / 90 * go.a) * 100 * go.a, SURF + 12 + go.d * 150 * di, go.r * Math.min(1, di * 3)); g.fill(); D.trait(g, 2.5, '#d9a400'); g.stroke(); }
      var eh = 30 * couche * (1 - 0.75 * di); g.beginPath(); for (i = 0; i <= eau.n; i++) { var xx = eau.x0 + (eau.x1 - eau.x0) * i / eau.n; if (i) g.lineTo(xx, SURF + eau.h[i] - eh); else g.moveTo(xx, SURF + eau.h[i] - eh); } g.lineTo(eau.x1, SURF + eh * 0.3); g.lineTo(eau.x0, SURF + eh * 0.3); g.closePath(); g.fillStyle = ty.liq; g.fill(); D.trait(g, 3, '#d9a400'); g.stroke();
    }
    eau.chemin(g, bas); g.fillStyle = 'rgba(70,170,232,.18)'; g.fill();
    if (k !== 'huile' || !couche) { eau.ligne(g); D.trait(g, 5, 'rgba(255,255,255,.95)'); g.stroke(); }
    g.restore();
    if (et === 'remue' || s.fini) { g.save(); D.trait(g, 16); g.beginPath(); g.moveTo(sp.x, sp.y); g.lineTo(sp.x + 34, V.y - 84); g.stroke(); D.trait(g, 8, '#c9d2e0'); g.stroke(); D.ell(g, sp.x, sp.y + 8, 20, 30, 0.1); D.pf(g, '#c9d2e0'); g.restore(); }
    D.verre(g, V.x, V.y, V.w, V.h);
    if (et === 'verse' && !ty.liq) { g.fillStyle = ty.g; g.strokeStyle = 'rgba(43,33,64,.5)'; g.lineWidth = 1.5; for (i = 0; i < 9; i++) { var yy = V.y - 60 + ((tv * 900 + i * 40) % 130); g.fillRect(CX - 12 + D.alea(i) * 20, yy, 7, 7); g.strokeRect(CX - 12 + D.alea(i) * 20, yy, 7, 7); } }
    recipient(g);
  };
  s.bas = function (x, y) {
    if (et === 'attente' && dist(x, y, h.x, h.y) < 110) { pris = 'h'; return true; }
    if (et === 'remue' && x > V.x - 40 && x < V.x + V.w + 40 && y > V.y - 110) { pris = 'c'; dernier = [x, y]; s.bouge(x, y); return true; }
    return false;
  };
  s.bouge = function (x, y) {
    if (pris === 'h') { h.x = borne(x, 60, D.W - 60); h.y = borne(y, 60, T - 60); if (Math.abs(h.x - CX) < 115 && h.y < V.y + 30) { et = 'verse'; pris = null; L.son('glou'); } }
    else if (pris === 'c') {
      var nx = borne(x, V.x + 30, V.x + V.w - 30), ny = borne(y, SURF + 40, V.y + V.h - 34), d = dist(nx, ny, sp.x, sp.y); sp.x = nx; sp.y = ny;
      if (!s.fini || brass < SEUIL * 3) brass += d; om = Math.min(1, om + d / 260); if (d > 3 && Math.random() < 0.3) eau.plouf(sp.x, 40); if (d > 2 && Math.random() < 0.06) L.son('tinte');
    }
  };
  s.haut = function () { pris = null; };
  s.geste = function () {
    if (et === 'attente') return [{ de: [h.x, h.y], a: [CX, V.y - 60] }];
    if (et !== 'remue' || s.fini || brass >= SEUIL) return [];
    var c = [], cy = V.y + V.h - 90; for (var i = 0; i <= 60; i++) c.push([CX + Math.cos(i / 12 * 6.2832) * 80, cy + Math.sin(i / 12 * 6.2832) * 40]);
    return [{ chemin: c }];
  };
  return s;
};

/* ───────── filtrer une eau boueuse ───────── */
S.filtre = function () {
  var s = S.base('labo'), FX = 520, JY = 330, type, sale, et, q, tg, parts, j, pris, boue;
  s.essai = function (o) { type = o.filtre; sale = !!o.sale; et = 'attente'; q = 0; tg = 0; boue = 0; parts = []; j = { x: 170, y: 330, rot: 0 }; pris = false; s.fini = false; s.resultat = null;
    if (!sale) { for (var i = 0; i < 8; i++) parts.push({ f: 1, q: (i + 0.5) / 8, et: 'r', x: 0, y: 0, tx: FX - 50 + Math.random() * 100, a: Math.random() * 3 }); for (i = 0; i < 26; i++) parts.push({ f: 0, q: (i + 0.5) / 26, et: 'r', x: 0, y: 0, tx: FX - 44 + Math.random() * 88, a: Math.random() }); } };
  s.maj = function (dt) {
    var actif = false;
    if (et === 'verse') {
      actif = true; j.x += (400 - j.x) * Math.min(1, 9 * dt); j.y += (150 - j.y) * Math.min(1, 9 * dt); j.rot += (1 - j.rot) * Math.min(1, 5 * dt);
      if (j.rot > 0.8) q = Math.min(1, q + dt / 3.6);
      if (Math.random() < dt * 5) L.son('goutte');
      if (q >= 1) { et = sale ? 'goutte' : 'fin'; if (!sale) s.fin(type === 'passoire' ? 'marron' : 'claire'); }
    } else if (et !== 'attente' && (j.rot > 0.01 || Math.abs(j.x - 170) > 1)) { actif = true; j.rot += -j.rot * Math.min(1, 5 * dt); j.x += (170 - j.x) * Math.min(1, 5 * dt); j.y += (330 - j.y) * Math.min(1, 5 * dt); }
    if (et === 'goutte') { actif = true; tg += dt / 3.2; if (tg >= 1) { tg = 1; et = 'fin'; s.fin('passe'); } }
    if (type === 'papier' && !sale) boue = q;
    parts.forEach(function (p) {
      if (p.et === 'r') { if (et === 'verse' && q >= p.q) { p.et = 'c'; p.x = 514; p.y = 165; p.vy = 100; } return; }
      if (p.et === 'c') { actif = true; p.vy += 900 * dt; p.y += p.vy * dt; p.x += (p.tx - p.x) * Math.min(1, 5 * dt); if (p.y >= 228 + p.a * 5) { p.y = 228 + p.a * 5; if (p.f || type === 'papier') p.et = 'f'; else { p.et = 'n'; p.vy = 60; } } return; }
      if (p.et === 'n') { actif = true; p.vy += 500 * dt; p.y += p.vy * dt; p.x += (FX - p.x) * Math.min(1, 7 * dt); if (p.y > JY + 10) { p.et = 'b'; p.tx = FX - 70 + Math.random() * 140; p.vy = 80; } return; }
      if (p.et === 'b') { actif = true; p.y += p.vy * dt; p.x += (p.tx - p.x) * Math.min(1, 2 * dt); if (p.y >= T - 12 - p.a * 8) { p.y = T - 12 - p.a * 8; p.et = 'p'; } }
    });
    return actif;
  };
  s.dessine = function (g) {
    var i, coul = sale ? 'rgba(150,214,244,.75)' : type === 'passoire' ? 'rgba(160,110,56,.9)' : 'rgba(226,214,150,.6)';
    // le bocal qui recueille
    g.fillStyle = 'rgba(255,255,255,.35)'; g.fillRect(430, JY, 180, T - JY);
    g.save(); D.interieur(g, 430, JY, 180, T - JY); g.clip(); g.fillStyle = coul; g.fillRect(430, T - 165 * q, 180, 170);
    if (q > 0.02) { g.fillStyle = 'rgba(255,255,255,.8)'; g.fillRect(430, T - 165 * q, 180, 4); } g.restore();
    parts.forEach(function (p) { if (p.et === 'b' || p.et === 'p' || p.et === 'n') { g.fillStyle = '#4a3320'; D.rond(g, p.x, p.y, 3.4); g.fill(); } });
    if (et === 'verse' && q > 0 && q < 1) { g.fillStyle = coul; g.fillRect(FX - 5, 296, 10, T - 165 * q - 296); }
    D.verre(g, 430, JY, 180, T - JY);
    // le support, l'entonnoir et son filtre
    g.save(); D.trait(g, 8); g.beginPath(); g.moveTo(690, T); g.lineTo(690, 190); g.moveTo(690, 262); g.lineTo(600, 262); g.stroke(); g.restore();
    D.poly(g, [425, 200, 615, 200, 536, 292, 536, 322, 504, 322, 504, 292]); D.pf(g, 'rgba(225,244,250,.8)');
    if (type === 'passoire') { g.save(); g.beginPath(); g.moveTo(440, 204); g.quadraticCurveTo(FX, 300, 600, 204); g.closePath(); g.fillStyle = '#c9d2e0'; g.fill(); D.trait(g, 4); g.stroke(); g.clip(); g.fillStyle = '#2b2140'; for (i = 0; i < 40; i++) { D.rond(g, 452 + (i % 10) * 15 + (Math.floor(i / 10) % 2) * 7, 214 + Math.floor(i / 10) * 12, 3.6); g.fill(); } g.restore(); }
    else { D.poly(g, [436, 196, 604, 196, FX, 286]); D.pf(g, '#fffdf6', 4); g.save(); D.trait(g, 2.5, '#d8cfb8'); g.beginPath(); g.moveTo(480, 196); g.lineTo(FX, 286); g.lineTo(560, 196); g.stroke(); g.restore();
      if (boue > 0.02) { g.save(); D.poly(g, [436, 196, 604, 196, FX, 286]); g.clip(); g.fillStyle = 'rgba(120,80,40,' + (0.85 * boue) + ')'; g.fillRect(430, 286 - 62 * boue, 180, 70); g.restore(); } }
    parts.forEach(function (p) {
      if (p.et !== 'c' && p.et !== 'f') return;
      if (p.f) { g.fillStyle = p.a > 1.5 ? '#5d8a3a' : '#7fae4c'; D.ell(g, p.x, p.y, 11, 5.5, p.a); g.fill(); D.trait(g, 2); g.stroke(); } else { g.fillStyle = '#4a3320'; D.rond(g, p.x, p.y, 3.4); g.fill(); }
    });
    if (et === 'verse' && j.rot > 0.8 && q < 1) { g.fillStyle = sale ? 'rgba(150,214,244,.9)' : 'rgba(160,110,56,.95)'; g.fillRect(509, 160, 11, 62); }
    g.save(); g.translate(j.x, j.y); g.rotate(j.rot); D.cruche(g, q >= 1 ? null : sale ? 'rgba(150,214,244,.8)' : 'rgba(160,110,56,.92)', !sale); g.restore();
    if (et === 'attente') { D.rr(g, j.x - 74, j.y + 86, 148, 36, 12); D.pf(g, '#fffaf0', 4); D.texte(g, sale ? 'eau salée' : 'eau boueuse', j.x, j.y + 105, 21); }
    D.rr(g, 640, 100, 190, 40, 12); D.pf(g, '#fffaf0', 4); D.texte(g, type === 'passoire' ? 'passoire' : 'filtre en papier', 735, 121, 21);
    if (et === 'goutte' || (sale && et === 'fin')) { // une goutte de l'eau filtrée, qui sèche
      D.rond(g, 835, 330, 104); D.pf(g, '#3b3357', 6);
      var r = 46 * (1 - tg); if (r > 1) { D.ell(g, 835, 340, r * 1.25, r); g.fillStyle = 'rgba(150,214,244,.9)'; g.fill(); }
      g.fillStyle = '#fff'; for (i = 0; i < 16; i++) { if (tg < 0.3 + D.alea(i) * 0.6) continue; var a = D.alea(i + 5) * 6.28, d = 8 + D.alea(i + 17) * 42; g.fillRect(835 + Math.cos(a) * d * 1.2 - 4, 340 + Math.sin(a) * d - 4, 8, 8); }
      D.rr(g, 742, 448, 186, 38, 12); D.pf(g, '#fffaf0', 4); D.texte(g, tg < 1 ? 'une goutte sèche…' : 'il reste du sel !', 835, 468, 20);
    }
  };
  s.bas = function (x, y) { if (et === 'attente' && dist(x, y, j.x, j.y) < 120) { pris = true; return true; } return false; };
  s.bouge = function (x, y) { if (!pris) return; j.x = borne(x, 80, D.W - 80); j.y = borne(y, 90, T - 80); if (j.x > 310 && j.x < 520 && j.y < 220) { pris = false; et = 'verse'; L.son('glou'); } };
  s.haut = function () { pris = false; };
  s.geste = function () { return et === 'attente' ? [{ de: [j.x, j.y], a: [400, 150] }] : []; };
  return s;
};

/* ───────── la balance à plateaux ───────── */
S.balance = function () {
  var s = S.base('labo'), PX = 500, PY = 150, LG = 220, PEND = 190, th = 0, om = 0, a, b, pris = null, dx = 0, dy = 0;
  function plateau(c) { return { x: PX + c * LG * Math.cos(th), y: PY + c * LG * Math.sin(th) + PEND }; }
  function cible() { var ml = 0, mr = 0; [a, b].forEach(function (q) { if (q.cote < 0) ml += q.o.m; if (q.cote > 0) mr += q.o.m; }); return ml + mr ? 0.3 * Math.tanh(3 * (mr - ml) / (mr + ml)) : 0; }
  s.essai = function (o) {
    a = { o: O[o.a], hx: 150, cote: 0 }; b = { o: O[o.b], hx: 850, cote: 0 };
    [a, b].forEach(function (q) { q.x = q.hx; q.y = T - q.o.h / 2; }); th = 0; om = 0; pris = null; s.fini = false; s.resultat = null;
  };
  s.maj = function (dt) {
    var c = cible(), actif = false; om += (34 * (c - th) - 5 * om) * dt; th += om * dt;
    if (Math.abs(c - th) > 0.004 || Math.abs(om) > 0.01) actif = true;
    [a, b].forEach(function (q) {
      if (q === pris) return;
      if (q.cote) { var p = plateau(q.cote); q.x = p.x; q.y = p.y - 8 - q.o.h / 2; }
      else { var ty = T - q.o.h / 2; if (Math.abs(q.x - q.hx) > 1 || Math.abs(q.y - ty) > 1) { actif = true; q.x += (q.hx - q.x) * Math.min(1, 8 * dt); q.y += (ty - q.y) * Math.min(1, 8 * dt); } }
    });
    if (!actif && a.cote && b.cote && !pris) s.fin(a.o.m > b.o.m ? a.o.k : b.o.k);
    return actif;
  };
  s.dessine = function (g) {
    D.poly(g, [PX - 16, PY, PX + 16, PY, PX + 26, T - 16, PX - 26, T - 16]); D.pf(g, '#6fb6ef'); D.rr(g, PX - 110, T - 22, 220, 22, 8); D.pf(g, '#3d7bea');
    g.save(); g.translate(PX, PY); g.rotate(th); D.rr(g, -LG - 14, -11, LG * 2 + 28, 22, 11); D.pf(g, '#ffc93c'); g.restore();
    D.rond(g, PX, PY, 17); D.pf(g, '#fffaf0');
    g.save(); g.translate(PX, PY + 34); g.rotate(th * 2.4); D.poly(g, [0, 44, -8, 0, 8, 0]); D.pf(g, '#ef4d4d', 4); g.restore();
    [-1, 1].forEach(function (c) {
      var p = plateau(c), hx = PX + c * LG * Math.cos(th), hy = PY + c * LG * Math.sin(th);
      g.save(); D.trait(g, 4); g.beginPath(); g.moveTo(hx, hy); g.lineTo(p.x - 92, p.y); g.moveTo(hx, hy); g.lineTo(p.x + 92, p.y); g.stroke(); g.restore();
      g.beginPath(); g.moveTo(p.x - 100, p.y - 6); g.lineTo(p.x + 100, p.y - 6); g.quadraticCurveTo(p.x + 70, p.y + 30, p.x, p.y + 30); g.quadraticCurveTo(p.x - 70, p.y + 30, p.x - 100, p.y - 6); D.pf(g, '#fffaf0');
    });
    [a, b].forEach(function (q) { if (q !== pris) pose(g, q); }); if (pris) pose(g, pris);
  };
  s.bas = function (x, y) { var t = [b, a]; for (var i = 0; i < 2; i++) { var q = t[i]; if (dist(x, y, q.x, q.y) < Math.max(60, Math.max(q.o.w, q.o.h) / 2 + 16)) { pris = q; q.cote = 0; dx = x - q.x; dy = y - q.y; return true; } } return false; };
  s.bouge = function (x, y) { if (pris) { pris.x = borne(x - dx, 50, D.W - 50); pris.y = borne(y - dy, 50, T - pris.o.h / 2); } };
  s.haut = function () {
    if (!pris) return; var q = pris, autre = q === a ? b : a; pris = null;
    [-1, 1].forEach(function (c) { var p = plateau(c); if (!q.cote && autre.cote !== c && Math.abs(q.x - p.x) < 150 && q.y < p.y + 60 && q.y > p.y - 260) { q.cote = c; L.son('toc'); om += c * 0.5; } });
  };
  s.geste = function () { var q = !a.cote ? a : !b.cote ? b : null; if (!q || pris) return []; var c = q === a ? (b.cote === -1 ? 1 : -1) : (a.cote === 1 ? -1 : 1), p = plateau(c); return [{ de: [q.x, q.y], a: [p.x, p.y - 12 - q.o.h / 2] }]; };
  return s;
};
})();
