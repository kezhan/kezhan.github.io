/* L'atelier du robot : la vraie physique d'un robot à deux roues motrices, et l'exécution d'un programme. Sert à la page (window.Sim) et à node verifier.js.
 * Longueurs en cm, angles en degrés (0 : vers la droite du tapis, positif : le robot tourne à droite), temps en secondes.
 * Une roue de diamètre d avance de π × d à chaque tour. Le robot avance de la moyenne des deux roues, et tourne de leur différence divisée par l'écartement.
 * Moteurs : 100 = 2 tours par seconde. « avance » et « tourne » utilisent 50, donc un tour par seconde.
 * Robot : { d: diamètre, e: écartement, couleur, distance, contact: capteurs montés ou non }.
 * Tapis : { l, h, depart: [x, y, angle], but: [x, y, rayon], murs: [[x1, y1, x2, y2]], plots: [[x, y, rayon]], zones: [[x, y, l, h, couleur]], ligne: [[x, y]…], etoiles: [[x, y]] }.
 * Blocs : A avance n tours, R recule n tours, V tourne de a degrés (c : 'G' ou 'D'), P pivote de n tours de roue, M moteurs g et d, W attends s secondes, S stop,
 *         J avance jusqu'à (k), B répète n fois, T toujours, Q tant que (k), I si (k) … sinon (s). Conditions k : { q: 'couleur', v, non }, { q: 'distance', op, v }, { q: 'contact', non }. */
(function (racine) {
  'use strict';
  var PI = Math.PI, DT = 0.01, TOURS = 0.02, DUREE = 90, LARGE = 4;                    // LARGE : la largeur de la ligne noire
  function rad(a) { return a * PI / 180; }
  function rayon(r) { return r.e / 2 + 1.4; }                                          // la carrosserie, vue de haut, tient dans ce rond
  function nez(r) { return rayon(r) - 1; }                                             // les capteurs sont devant, à cette distance du centre
  function tour(r) { return PI * r.d; }
  function toursPour(r, a) { return a / 360 * r.e / r.d; }                             // tours de chaque roue pour pivoter de a degrés
  function auSegment(x, y, s) { var vx = s[2] - s[0], vy = s[3] - s[1], q = vx * vx + vy * vy, t = q ? Math.max(0, Math.min(1, ((x - s[0]) * vx + (y - s[1]) * vy) / q)) : 0; return Math.hypot(x - s[0] - t * vx, y - s[1] - t * vy); }

  function Etat(robot, tapis) { this.r = robot; this.m = tapis; this.x = tapis.depart[0]; this.y = tapis.depart[1]; this.a = tapis.depart[2]; this.t = 0; this.g = 0; this.d = 0; this.vg = 0; this.vd = 0; this.touche = false; this.bloque = 0; this.fin = ''; this.pris = (tapis.etoiles || []).map(function () { return false; }); }
  var E = Etat.prototype;
  E.heurte = function (x, y) {
    var R = rayon(this.r), m = this.m, i; for (i = 0; i < (m.murs || []).length; i++) if (auSegment(x, y, m.murs[i]) < R) return true;
    for (i = 0; i < (m.plots || []).length; i++) if (Math.hypot(x - m.plots[i][0], y - m.plots[i][1]) < R + m.plots[i][2]) return true; return false;
  };
  E.rouler = function (dt) {                                                           // un petit pas de temps : les deux roues tournent
    var tg = this.vg * TOURS * dt, td = this.vd * TOURS * dt, c = tour(this.r), dg = tg * c, dd = td * c, av = (dg + dd) / 2, da = (dg - dd) / this.r.e * 180 / PI, mi = rad(this.a + da / 2), x = this.x + av * Math.cos(mi), y = this.y + av * Math.sin(mi);
    this.g += tg; this.d += td; this.t += dt; this.touche = false;
    if (av && this.heurte(x, y)) {
      if (!this.r.contact || av < 0) { this.fin = 'choc'; return; }
      this.touche = true; this.bloque += dt; if (this.bloque > 3) this.fin = 'bloque'; x = this.x; y = this.y;
    } else this.bloque = 0;
    this.x = x; this.y = y; this.a += da; var m = this.m, moi = this; (m.etoiles || []).forEach(function (s, i) { if (Math.hypot(x - s[0], y - s[1]) < 5) moi.pris[i] = true; });
    if (x < 0 || y < 0 || x > m.l || y > m.h) this.fin = 'sorti'; else if (this.t > DUREE) this.fin = 'temps';
  };
  E.couleur = function () {
    var n = nez(this.r), x = this.x + n * Math.cos(rad(this.a)), y = this.y + n * Math.sin(rad(this.a)), m = this.m, i, z;
    for (i = 0; i < (m.zones || []).length; i++) { z = m.zones[i]; if (x >= z[0] && x <= z[0] + z[2] && y >= z[1] && y <= z[1] + z[3]) return z[4]; }
    for (i = 1; m.ligne && i < m.ligne.length; i++) if (auSegment(x, y, [m.ligne[i - 1][0], m.ligne[i - 1][1], m.ligne[i][0], m.ligne[i][1]]) <= LARGE / 2) return 'noir'; return 'blanc';
  };
  E.distance = function () {                                                           // l'écho : le premier obstacle droit devant, 100 cm au plus
    var n = nez(this.r), c = Math.cos(rad(this.a)), s = Math.sin(rad(this.a)), x = this.x + n * c, y = this.y + n * s, d = 100;
    (this.m.murs || []).forEach(function (w) { var ux = w[2] - w[0], uy = w[3] - w[1], q = c * uy - s * ux; if (Math.abs(q) < 1e-9) return; var t = ((w[0] - x) * uy - (w[1] - y) * ux) / q, u = ((w[0] - x) * s - (w[1] - y) * c) / q; if (t >= 0 && u >= -0.001 && u <= 1.001 && t < d) d = t; });
    (this.m.plots || []).forEach(function (p) { var px = p[0] - x, py = p[1] - y, l = px * c + py * s, h = Math.abs(px * s - py * c); if (l > 0 && h < p[2]) d = Math.min(d, Math.max(0, l - Math.sqrt(p[2] * p[2] - h * h))); });
    return d;
  };
  E.arrive = function () { var b = this.m.but; return !!b && Math.hypot(this.x - b[0], this.y - b[1]) <= b[2] && this.pris.every(Boolean); };
  E.vrai = function (k) {
    var v = k.q === 'couleur' ? this.couleur() === k.v : k.q === 'distance' ? (k.op === '<' ? this.distance() < k.v : this.distance() > k.v) : this.touche; return k.non ? !v : v;
  };

  /* Les gestes du robot : chacun avance le temps, petit pas par petit pas (yield), jusqu'à sa fin exacte. Le vérificateur les partage avec son propre lecteur de Python. */
  E.pas = function* () { this.rouler(DT); yield; };
  E.tourner = function* (sg, sd, n) {                                                  // n tours, chaque roue dans son sens
    var reste = n; this.vg = 50 * sg; this.vd = 50 * sd; while (reste > 1e-9 && !this.fin) { var dt = Math.min(DT, reste); this.rouler(dt); reste -= dt; yield; } this.vg = this.vd = 0;
  };
  E.attendre = function* (s) { while (s > 1e-9 && !this.fin) { var dt = Math.min(DT, s); this.rouler(dt); s -= dt; yield; } };
  function inverse(k) { if (k.q === 'distance') return { q: 'distance', op: k.op === '<' ? '>' : '<', v: k.v }; return { q: k.q, v: k.v, non: !k.non }; }

  function* suite(e, l, sans) { for (var i = 0; i < l.length && !e.fin; i++) yield* bloc(e, l[i], sans); }
  function* bloc(e, b, sur) {
    function ici(sous) { sur(b, sous || 0); } var j, t0;
    switch (b.t) {
      case 'A': ici(); yield* e.tourner(1, 1, b.n); break;
      case 'R': ici(); yield* e.tourner(-1, -1, b.n); break;
      case 'V': ici(); yield* (b.c === 'D' ? e.tourner(1, -1, toursPour(e.r, b.a)) : e.tourner(-1, 1, toursPour(e.r, b.a))); break;
      case 'P': ici(); yield* (b.c === 'D' ? e.tourner(1, -1, b.n) : e.tourner(-1, 1, b.n)); break;
      case 'M': ici(); e.vg = b.g; e.vd = b.d; break;
      case 'W': ici(); yield* e.attendre(b.s); break;
      case 'S': ici(); e.vg = e.vd = 0; break;
      case 'J': ici(0); while (!e.fin && !e.vrai(b.k)) { ici(1); e.vg = e.vd = 50; yield* e.pas(); } if (!e.fin) { ici(2); e.vg = e.vd = 0; } break;
      case 'B': for (j = 0; j < b.n && !e.fin; j++) { sur(b, 0, j + 1); t0 = e.t; yield* suite(e, b.c, sur); } break;
      case 'T': case 'Q': while (!e.fin && (b.t === 'T' || e.vrai(b.k))) { ici(); t0 = e.t; yield* suite(e, b.c, sur); if (e.fin) break; if (b.t === 'T' && e.arrive()) { e.fin = 'but'; break; } if (e.t === t0) { yield* e.pas(); if (b.t === 'T' && e.arrive()) e.fin = 'but'; } } break;
      case 'I': ici(); yield* suite(e, e.vrai(b.k) ? b.c : b.s || [], sur); break;
    }
  }
  function* derouler(e, prog, sur) { yield* suite(e, prog, sur || function () {}); if (!e.fin) e.fin = 'fini'; e.vg = e.vd = 0; }

  /* tout le trajet d'un coup : points tous les 0,1 s, et le bloc en cours à la fin */
  function executer(robot, tapis, prog) {
    var e = new Etat(robot, tapis), chemin = [[e.x, e.y]], dernier = null, n = 0, g = derouler(e, prog, function (b) { dernier = b; });
    while (!g.next().done) if (++n % 10 === 0) chemin.push([e.x, e.y]); chemin.push([e.x, e.y]); return bilan(e, chemin, dernier);
  }
  function bilan(e, chemin, dernier) { var ok = (e.fin === 'fini' || e.fin === 'but') && e.arrive(); return { gagne: ok, fin: e.fin, x: e.x, y: e.y, a: e.a, t: e.t, g: e.g, d: e.d, pris: e.pris.slice(), chemin: chemin, bloc: dernier }; }

  /* pourquoi c'est raté : trop court, trop loin, à côté… par rapport au but, dans la direction où regarde le robot */
  function cause(r, tapis) {
    if (r.gagne) return 'gagne'; if (/choc|sorti|temps|bloque/.test(r.fin)) return r.fin; var b = tapis.but; if (Math.hypot(b[0] - r.x, b[1] - r.y) <= b[2]) return 'etoile';
    var dx = b[0] - r.x, dy = b[1] - r.y, c = Math.cos(rad(r.a)), s = Math.sin(rad(r.a)), av = dx * c + dy * s, co = dx * s - dy * c; if (Math.abs(co) <= Math.max(b[2], Math.abs(av) * 0.35)) return av > 0 ? 'court' : 'loin'; return 'cote';
  }

  /* deux chemins comparés : le doigt et le robot */
  function longueur(l) { var s = 0; for (var i = 1; i < l.length; i++) s += Math.hypot(l[i][0] - l[i - 1][0], l[i][1] - l[i - 1][1]); return s; }
  function regulier(l, n) {
    var L = longueur(l), out = [l[0].slice(0, 2)], pas = L / (n - 1), s = 0; if (L < 0.01) { while (out.length < n) out.push(l[0].slice(0, 2)); return out; }
    for (var i = 1; i < l.length && out.length < n; i++) { var a = l[i - 1], b = l[i], q = Math.hypot(b[0] - a[0], b[1] - a[1]); while (q > 0 && s + q >= pas * out.length - 1e-9 && out.length < n) { var k = (pas * out.length - s) / q; out.push([a[0] + k * (b[0] - a[0]), a[1] + k * (b[1] - a[1])]); } s += q; }
    while (out.length < n) out.push(l[l.length - 1].slice(0, 2)); return out;
  }
  function comparer(doigt, robot, taille) {
    var a = regulier(doigt, 60), b = regulier(robot, 60), s = 0, ou = -1, seuil = taille * 0.11; a.forEach(function (p, i) { var q = Math.hypot(p[0] - b[i][0], p[1] - b[i][1]); s += q; if (ou < 0 && q > seuil) ou = i; });
    var bout = Math.hypot(a[59][0] - b[59][0], a[59][1] - b[59][1]), moyen = s / 60; return { moyen: moyen, bout: bout, ok: moyen <= taille * 0.085 && bout <= taille * 0.13, ou: ou < 0 ? null : b[ou] };
  }

  var S = { Etat: Etat, derouler: derouler, executer: executer, bilan: bilan, cause: cause, comparer: comparer, longueur: longueur, regulier: regulier, rayon: rayon, nez: nez, tour: tour, toursPour: toursPour, inverse: inverse, DT: DT, LARGE: LARGE };
  if (typeof module === 'object' && module.exports) module.exports = S; else racine.Sim = S;
})(typeof self !== 'undefined' ? self : this);
