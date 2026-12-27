/* La simulation : un verre, de l'eau, des particules. Rien n'est joué d'avance : les cristaux poussent, ou se dissolvent, d'après quatre règles simples.
 *   1. l'eau ne peut tenir qu'un certain nombre de particules : « combien() ». trop = particules libres / ce nombre : 1, l'eau est pleine ; plus de 1, trop pleine ;
 *   2. trop pleine, elle en dépose sur les cristaux déjà là, d'autant plus vite qu'elle est trop pleine et que le cristal est grand ; pas assez pleine, elle en reprend ;
 *   3. une particule préfère les places où elle touche le plus de voisines : c'est ce qui fait des faces plates ;
 *   4. vraiment trop pleine, de nouveaux cristaux naissent tout seuls, et de plus en plus souvent.
 * Le sel attend que l'eau parte (l'eau chaude n'en tient presque pas plus) ; le sucre attend que l'eau refroidisse. Lentement, « trop » reste petit : les cristaux déjà là prennent tout.
 * Les nombres de jours et de particules sont ceux du dessin, pas ceux d'un vrai verre. Sert dans la page et dans verifier.js (node). */
(function (racine, faire) { if (typeof module === 'object' && module.exports) module.exports = faire(); else racine.Simulation = faire(); })(this, function () {
  'use strict';
  var RAYON = 7.4, HAUT = 13, MINI = 0.28, K = 26, POIDS = [0, 1, 60, 2500, 9000, 20000, 40000];
  var VOISINS = [[1, 0, 0], [-1, 0, 0], [0, 1, 0], [0, -1, 0], [0, 0, 1], [0, 0, -1]];
  /* la forme du rangement : trois directions. Le sel : un cube. Le sucre : penché (cristal « monoclinique »), et plus long que large. */
  var RESEAUX = { sel: [[1, 0, 0], [0, 1, 0], [0, 0, 1]], sucre: [[1.12, 0, 0], [0, 1, 0], [-0.26, 0, 0.97]] };
  var PART = { frais: 0.045, tiede: 0.14, chaud: 0.42 };           // la part de l'eau qui s'en va chaque jour
  var FROID = { couverture: 0.16, table: 0.6, frigo: 2.6 };         // la vitesse à laquelle le sirop refroidit
  function hasard(g) { var s = (g || 1) % 2147483647; if (s <= 0) s += 2147483646; return function () { s = s * 16807 % 2147483647; return (s - 1) / 2147483646; }; }
  function cle(i, j, k) { return (i + 40) * 10000 + (j + 40) * 100 + k + 40; }

  function Sim(o) {
    o = o || {}; this.matiere = o.matiere || 'sel'; this.alea = hasard(o.graine || 7); this.chaleur = o.chaleur || 'frais'; this.jour = 0; this.eau = 1; this.temp = 1;
    this.base = this.matiere === 'sucre' ? 330 : 520; this.ferme = !!o.ferme; this.libres = []; this.cristaux = []; this.nes = 0; this.evenements = [];
    var n = o.plein === undefined ? Math.round(this.combien()) : o.plein, i; for (i = 0; i < n; i++) this.lacher(i % 2);
    if (o.germe === 'un') this.germer(3, [0, 3.3, 0], false); if (o.germe === 'poignee') for (i = 0; i < 14; i++) this.naitre(2);
    this.nes = 0;
  }
  var P = Sim.prototype;
  P.combien = function () { return this.base * this.eau * (this.matiere === 'sucre' ? 1 + 0.78 * this.temp : 1); };      // 204 g pour 100 g d'eau à 20 °C, 362 g à 80 °C : 1,78 fois plus
  P.trop = function () { return this.libres.length / this.combien(); };
  P.niveau = function () { var c = 0; this.cristaux.forEach(function (x) { c += x.n; }); return HAUT * this.eau + c / (Math.PI * RAYON * RAYON); };
  P.lacher = function (sorte, p) {
    var a = this.alea() * 6.283, r = Math.sqrt(this.alea()) * (RAYON - 0.6), h = this.niveau();
    this.libres.push({ s: sorte, x: p ? p[0] : Math.cos(a) * r, y: p ? p[1] : 0.5 + this.alea() * Math.max(0.5, h - 1), z: p ? p[2] : Math.sin(a) * r, vx: 0, vy: 0, vz: 0 });
  };
  P.lieu = function (c, i, j, k) {
    var b = RESEAUX[this.matiere], x = i * b[0][0] + j * b[1][0] + k * b[2][0], y = i * b[0][1] + j * b[1][1] + k * b[2][1], z = i * b[0][2] + j * b[1][2] + k * b[2][2], u = Math.cos(c.tour), v = Math.sin(c.tour);
    return [c.x + x * u + z * v, c.y + y, c.z - x * v + z * u];
  };
  P.poser = function (c, i, j, k, venu) {
    var q = cle(i, j, k), moi = this, x = { i: i, j: j, k: k, s: (i + j + k) & 1, v: 0, p: this.lieu(c, i, j, k), de: venu || null, t: venu ? 0 : 1 };
    c.cases.set(q, x); c.bord.delete(q); c.n++; c.r = Math.max(c.r, Math.hypot(x.p[0] - c.x, x.p[1] - c.y, x.p[2] - c.z));
    VOISINS.forEach(function (d) { var a = i + d[0], b = j + d[1], e = k + d[2], w = cle(a, b, e), y = c.cases.get(w); if (y) { y.v++; x.v++; } else if (!c.sol || b >= 0) moi.bordure(c, a, b, e, w); });
    return x;
  };
  P.bordure = function (c, i, j, k, q) { var n = 0; VOISINS.forEach(function (d) { if (c.cases.has(cle(i + d[0], j + d[1], k + d[2]))) n++; }); if (n) c.bord.set(q, { i: i, j: j, k: k, v: n, s: (i + j + k) & 1 }); else c.bord.delete(q); };
  P.oter = function (c, x) {
    var q = cle(x.i, x.j, x.k), moi = this; c.cases.delete(q); c.n--; VOISINS.forEach(function (d) { var y = c.cases.get(cle(x.i + d[0], x.j + d[1], x.k + d[2])); if (y) y.v--; });
    this.bordure(c, x.i, x.j, x.k, q); VOISINS.forEach(function (d) { var a = x.i + d[0], b = x.j + d[1], e = x.k + d[2], w = cle(a, b, e); if (!c.cases.has(w) && (!c.sol || b >= 0)) moi.bordure(c, a, b, e, w); });
  };
  P.germer = function (n, p, sol) {      // un petit bloc déjà rangé
    var c = { x: p[0], y: p[1], z: p[2], tour: this.alea() * 1.57, sol: sol, cases: new Map(), bord: new Map(), n: 0, r: 1, du: 0 }, i, j, k, m = sol ? 0 : (n - 1) / 2 | 0;
    for (i = 0; i < n; i++) for (j = 0; j < n; j++) for (k = 0; k < n; k++) this.poser(c, i - (n / 2 | 0), j - m, k - (n / 2 | 0)); this.cristaux.push(c); return c;
  };
  P.naitre = function (n) {      // un cristal de plus, au fond, là où il y a de la place
    for (var t = 0; t < 60; t++) {
      var a = this.alea() * 6.283, r = Math.sqrt(this.alea()) * (RAYON - 1.3), x = Math.cos(a) * r, z = Math.sin(a) * r;
      if (this.cristaux.every(function (c) { return Math.hypot(c.x - x, c.z - z, c.sol ? 0 : c.y) > c.r + 1.35; })) { this.nes++; return this.germer(n, [x, 0.5, z], true); }
    } return null;
  };
  P.libreIci = function (c, p) {      // une place dans l'eau, dans le verre, et pas dans un autre cristal
    if (Math.hypot(p[0], p[2]) > RAYON - 0.5 || p[1] > this.niveau() + 0.2 || p[1] < 0.35) return false;
    return this.cristaux.every(function (a) { if (a === c || Math.hypot(a.x - p[0], a.y - p[1], a.z - p[2]) > a.r + 1.1) return true; var ok = true; a.cases.forEach(function (q) { if (ok && Math.hypot(q.p[0] - p[0], q.p[1] - p[1], q.p[2] - p[2]) < 0.95) ok = false; }); return ok; });
  };
  P.accrocher = function (c) {
    var l = [], total = 0, moi = this, sel = this.matiere === 'sel'; c.bord.forEach(function (b) { var w = POIDS[b.v]; l.push([b, w]); total += w; });
    for (var t = 0; t < 12 && total > 0; t++) {
      var r = this.alea() * total, i = 0; while (i < l.length - 1 && (r -= l[i][1]) > 0) i++; var b = l[i][0], p = this.lieu(c, b.i, b.j, b.k);
      if (!l[i][1] || !this.libreIci(c, p)) { total -= l[i][1]; l[i][1] = 0; continue; }
      var m = -1, d = 1e9; this.libres.forEach(function (f, n) { if (sel && f.s !== b.s) return; var e = (f.x - p[0]) * (f.x - p[0]) + (f.y - p[1]) * (f.y - p[1]) + (f.z - p[2]) * (f.z - p[2]); if (e < d) { d = e; m = n; } });
      if (m < 0) return false; var f = this.libres[m]; this.libres[m] = this.libres[this.libres.length - 1]; this.libres.pop(); moi.poser(c, b.i, b.j, b.k, [f.x, f.y, f.z]); return true;
    } return false;
  };
  P.detacher = function (c) { var m = null; c.cases.forEach(function (x) { if (!m || x.v < m.v || x.v === m.v && x.j > m.j) m = x; }); if (!m) return; this.oter(c, m); this.lacher(m.s, m.p); };
  P.avance = function (dj) {      // dj : une fraction de jour
    var moi = this, s, J; this.jour += dj;
    if (!this.ferme) { if (this.matiere === 'sucre') this.temp *= Math.exp(-FROID[this.chaleur] * dj); else this.eau = Math.max(MINI, this.eau - PART[this.chaleur] * dj); }
    s = this.trop() - 1;
    this.cristaux.forEach(function (c) { c.du += K * s * 6 * Math.pow(c.n, 0.667) * 0.12 * dj * (s < 0 ? 8 : 1); while (c.du >= 1) { c.du--; if (moi.trop() <= 1 || !moi.accrocher(c)) { c.du = 0; break; } } while (c.du <= -1 && c.n) { c.du++; if (moi.trop() >= 1) { c.du = 0; break; } moi.detacher(c); } });
    this.cristaux = this.cristaux.filter(function (c) { return c.n > 0; });
    if (s > 0.12 && !this.ferme) { J = 2200 * Math.exp(-1.05 / s); if (this.alea() < 1 - Math.exp(-J * dj)) this.naitre(2) && this.libres.splice(0, 8); }
  };
  P.bouge = function (dt) {      // le remue-ménage : il ne change rien aux comptes
    var h = this.niveau(), R = RAYON - 0.45, a = this.alea; this.libres.forEach(function (f) {
      f.vx += (a() - 0.5) * 26 * dt; f.vy += (a() - 0.5) * 26 * dt; f.vz += (a() - 0.5) * 26 * dt; var q = Math.exp(-1.6 * dt); f.vx *= q; f.vy *= q; f.vz *= q; f.x += f.vx * dt; f.y += f.vy * dt; f.z += f.vz * dt;
      var r = Math.hypot(f.x, f.z); if (r > R) { f.x *= R / r; f.z *= R / r; f.vx *= -0.4; f.vz *= -0.4; } if (f.y > h - 0.5) { f.y = Math.max(0.5, h - 0.5); f.vy = -Math.abs(f.vy) * 0.5; } if (f.y < 0.5) { f.y = 0.5; f.vy = Math.abs(f.vy) * 0.5; }
    });
    this.cristaux.forEach(function (c) { c.cases.forEach(function (x) { if (x.t < 1) x.t = Math.min(1, x.t + dt * 2.2); }); });
  };
  P.cote = function () { var m = 0; this.cristaux.forEach(function (c) { m = Math.max(m, c.n); }); return Math.cbrt(m); };      // le plus gros cristal : combien de particules de côté, à peu près
  P.compte = function () { return this.cristaux.length; };
  P.total = function () { var n = this.libres.length; this.cristaux.forEach(function (c) { n += c.n; }); return n; };
  P.courir = function (jours, pas) { pas = pas || 0.02; for (var n = Math.round(jours / pas); n > 0; n--) this.avance(pas); return this; };
  return { Sim: Sim, RAYON: RAYON, HAUT: HAUT, RESEAUX: RESEAUX, hasard: hasard, JOURS: [2, 7, 21] };
});
