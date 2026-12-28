/* Le moteur : la musique qui attend. Ni page, ni son : il reçoit l'heure et les touchers, il rend ce qu'il faut jouer et quand. verifier.js s'en sert avec une horloge inventée.
 * L'heure est celle d'AudioContext. À chaque tic, le moteur écrit la suite jusqu'à AVANCE secondes plus loin : chaque note reçoit son heure exacte, et une minuterie en retard ne s'entend pas.
 * La place dans le morceau (en noires) avance à la vitesse du tempo, sauf dans deux cas : la prochaine note d'un joueur n'est pas venue (la musique ralentit, puis reste sur sa note tenue), ou un joueur est en retard ou en avance (elle le rejoint).
 *   var m = new Moteur({ parties: [[notes]…], sieges: [{ partie, notes, aide, chef }], tempo, debut, fin, min, max })
 *   m.partir(t) ; m.tic(t) rend [{ quoi: 'joue' ou 'fin', p: partie, n: note, t: heure }] ; m.toucher(siège, touche ou null, t) rend { ok, n, tot, faux } ; m.place(t) ; m.vitesse. */
(function (R) {
  'use strict';
  var AVANCE = 0.1, PAS = 0.004, E = 1e-6;
  function Moteur(o) {
    var M = this, i; M.o = o; M.base = o.tempo / 60; M.v = M.base; M.p = o.debut || 0; M.h = null; M.trace = []; M.ecart = 0; M.fini = false; M.min = o.min || 0.45; M.max = o.max || 1.25; M.attente = 0;
    M.pistes = o.parties.map(function (l) { return { l: l, i: 0 }; }); M.tenues = [];
    M.sieges = (o.sieges || []).map(function (s) { return { partie: s.partie, l: s.notes, aide: s.aide || [], ia: 0, i: 0, chef: !!s.chef, seul: false, juste: 0, tot: 0, faux: 0, suite: 0, dernier: null, retard: 0 }; });
    for (i = 0; i < M.sieges.length; i++) if (!M.sieges[i].chef && M.sieges[i].partie >= 0) M.pistes[M.sieges[i].partie].tenue = i;
  }
  var P = Moteur.prototype;
  P.partir = function (t) { this.h = t; this.trace = [[t, this.p]]; };
  // la prochaine note attendue d'un joueur, ou null
  P.attend = function (s) { var q = this.sieges[s]; return !q || q.seul || q.i >= q.l.length ? null : q.l[q.i]; };
  P.place = function (t) {      // où l'on en est à l'heure t : la trace, entre deux points
    var l = this.trace, i, a, b; if (!l.length) return this.p; if (t <= l[0][0]) return l[0][1]; for (i = l.length - 1; i > 0; i--) if (l[i - 1][0] <= t) { a = l[i - 1]; b = l[i]; if (t >= b[0]) return b[1]; return a[1] + (b[1] - a[1]) * (t - a[0]) / (b[0] - a[0] || 1); } return l[0][1];
  };
  P.allure = function () {      // de 0 (on attend) à 1 (à la vitesse), et un peu plus pour rattraper
    var M = this, f = 1, s, n, a = 0.17 * M.v, c = 0.18 * M.v, trop;
    for (s = 0; s < M.sieges.length; s++) { n = M.attend(s); if (!n) continue; trop = M.p - n.b - a; if (trop > 0) f = Math.min(f, Math.max(0, 1 - trop / c)); }
    if (f < 0.03) return 0;
    if (M.ecart > 0) f *= Math.max(0.12, 1 - M.ecart / 0.3); else if (M.ecart < 0) f *= 1 + Math.min(0.5, -M.ecart * 2);
    return f;
  };
  P.tic = function (t) {
    var M = this, bout = t + AVANCE, out = [], f, p0, dt, pas; if (M.h === null || M.fini) return out;
    if (M.h < t - 0.4) { M.trace.push([M.h, M.p]); M.h = t; }                    // la page dormait : on reprend ici, sans rejouer le passé en rafale
    while (M.h < bout - E && !M.fini) {
      dt = Math.min(PAS, bout - M.h); f = M.allure(); p0 = M.p; pas = f * M.v * dt; M.p += pas;
      if (M.ecart) { var r = (1 - f) * M.v * dt; if (Math.abs(M.ecart) <= Math.abs(r) || (r > 0) !== (M.ecart > 0)) { if (f > 0) M.ecart = Math.abs(M.ecart) < 0.02 ? 0 : M.ecart * 0.98; } else M.ecart -= r; }
      M.attente = f === 0 ? M.attente + dt : 0;
      if (pas > 0) M.passer(p0, M.p, M.h, dt, out); M.h += dt;
      if (M.p >= M.o.fin - E && !M.sieges.some(function (q, s) { return M.attend(s); })) { M.fini = true; M.tenues.forEach(function (x) { out.push({ quoi: 'fin', p: x.p, n: x.n, t: M.h }); }); M.tenues = []; }
    }
    M.trace.push([M.h, M.p]); while (M.trace.length > 400) M.trace.shift(); return out;
  };
  P.passer = function (a, b, h, dt, out) {      // tout ce qui commence ou finit entre les places a et b
    var M = this; function heure(x) { return h + Math.max(0, x - a) / (b - a) * dt; }
    M.tenues = M.tenues.filter(function (x) { if (x.fin >= b) return true; out.push({ quoi: 'fin', p: x.p, n: x.n, t: heure(x.fin) }); return false; });
    function joue(p, n) { out.push({ quoi: 'joue', p: p, n: n, t: heure(n.b) }); M.tenues.push({ p: p, n: n, fin: n.b + n.d }); }
    M.pistes.forEach(function (q, p) { var s = q.tenue; while (q.i < q.l.length && q.l[q.i].b < b) { if (s === undefined || M.sieges[s].seul) { if (q.l[q.i].b >= a - 0.02) joue(p, q.l[q.i]); } q.i++; } });
    M.sieges.forEach(function (q) { while (q.ia < q.aide.length && q.aide[q.ia].b < b) { if (!q.seul && q.aide[q.ia].b >= a - 0.02) joue(q.partie, q.aide[q.ia]); q.ia++; } });
  };
  // est-ce trop tôt pour la note attendue ? (le micro le demande avant de compter : une note tenue n'est pas une pluie de touchers)
  P.fenetre = function (s) { var q = this.sieges[s], n = this.attend(s); if (!n) return 0; return q.chef && !q.i ? 1e9 : Math.min((q.chef ? 0.55 : 0.32) * this.v, 0.65 * (n.b - (q.i ? q.l[q.i - 1].b : -1e9))); };
  P.tropTot = function (s, t) { var n = this.attend(s); return !n || n.b - this.place(t) > this.fenetre(s); };
  P.toucher = function (s, k, t) {
    var M = this, q = M.sieges[s], n = M.attend(s), p, av, obs, tol; if (!q || M.h === null || M.fini) return { ok: false }; if (!n) return { ok: false, repos: true };
    p = M.place(t);
    if (q.chef && q.dernier) {      // le chef : seul un rebond du doigt est refusé ; s'il presse, on le suit, même un temps et demi devant l'orchestre
      if (t - q.dernier.t < 0.2) return { ok: false, tot: true, n: n };
      if (n.b - p > 1.6) { q.dernier = { b: q.dernier.b, t: t }; q.avant = null; q.tot++; return { ok: false, tot: true, n: n }; }
    } else if (n.b - p > M.fenetre(s)) { q.tot++; return { ok: false, tot: true, n: n }; }
    if (k !== null && k !== undefined && n.k !== undefined && n.k !== k && q.suite < 3) { q.faux++; q.suite++; return { ok: false, faux: true, n: n }; }       // trois fois à côté : n'importe quelle touche va
    q.i++; q.juste++; q.suite = 0; av = p - n.b; tol = 0.1 * M.v; M.ecart = Math.abs(av) > tol ? av - (av > 0 ? tol : -tol) * 0.7 : 0; q.retard = Math.max(q.retard, av / M.v);
    if (q.dernier && n.b > q.dernier.b) { var de = q.chef && q.avant || q.dernier; obs = (n.b - de.b) / Math.max(0.05, t - de.t);      // le chef : ses deux derniers battements ensemble, un seul geste de travers ne bouscule personne
      if (obs > M.v * (q.chef ? 0.45 : 0.55) && obs < M.v * (q.chef ? 2.2 : 1.7)) { var w = (q.chef ? 0.55 : 0.3) / (q.chef ? 1 : M.sieges.length); M.v += (obs - M.v) * w; M.v = Math.max(M.base * M.min, Math.min(M.base * M.max, M.v)); } }
    q.avant = q.dernier; q.dernier = { b: n.b, t: t }; if (!q.chef) M.tenues.push({ p: q.partie, n: n, fin: n.b + n.d }); return { ok: true, n: n, av: av / M.v };
  };
  // l'ordinateur prend la place, ou la rend
  P.seul = function (s, oui) { var q = this.sieges[s], p = this.p, i; if (!q) return; q.seul = !!oui; if (!oui) { for (i = 0; i < q.l.length && q.l[i].b < p + 0.4 * this.v; i++) { /* on repart plus loin */ } q.i = i; q.dernier = q.avant = null; q.suite = 0; } };
  // un morceau est vraiment joué quand presque toutes les notes viennent des doigts, sans tapoter partout. main : ce que les doigts devaient jouer
  P.vraiment = function () { var n = 0, j = 0, x = 0; this.sieges.forEach(function (q) { n += q.l.length; j += q.juste; x += q.tot + q.faux; }); return n > 0 && j >= 0.8 * n && x <= 0.8 * n; };
  Object.defineProperty(P, 'vitesse', { get: function () { return this.v * 60; } });
  Moteur.AVANCE = AVANCE; R.Moteur = Moteur; if (typeof module === 'object' && module.exports) module.exports = Moteur;
})(typeof window !== 'undefined' ? window : global);
