// Regarder un mot écrit librement et le comparer au mot attendu. Ce n'est PAS un lecteur : il ne sait pas lire un mot quelconque, il sait
// seulement dire si le tracé ressemble à ce qui était demandé, lettre par lettre, et ce qui s'en écarte. Quand il hésite, il le dit ('doute').
//
//   Juge.mot(traits, 'garçon', { langue: 'fr' })  ->  { avis, conseil, lettres, etoiles, ... }
//     traits : [[{x, y}, …], …] dans l'ordre où ils ont été tracés ; la ligne est y = 0, y descend, le corps des petites lettres vaut 100
//     avis : 'bien' | 'presque' (juste, avec un conseil) | 'refaire' | 'doute' (on redemande, sans compter faux) | 'rien' (presque pas d'encre)
//     o.vite : seulement « cout », l'écart entre l'encre et le mot (moins de 0,2 : c'est bien lui), sans avis ni conseil
//     conseil : { code, texte, ch, rang, boite } ou null ; boite : où le montrer sur le tracé, dans le même repère
//
// La méthode : l'encre est posée le long de toutes les façons correctes d'écrire chaque lettre (lettres.js), et l'on garde le chemin qui coûte le
// moins (un alignement de Viterbi). Le crayon peut se lever où il veut ; attaché, script et mélange sont acceptés. Les seuils sont réglés par
// ecriture/verifier.js sur des milliers de tracés fabriqués, jamais à l'œil.
(function () {
  'use strict';
  var L = window.LettresEcrites, C = window.Cursive, PAS = 12, INF = 1e9;
  var S = { saut: 9, lever: 0.9, lien: 0.34, descend: 1, recule: 0.55, lienLong: 1.7, sansLever: 1.6, juste: 1.1, doute: 1.5, autre: 0.16, autreDoute: 0.075, sens: 0.16 };

  function boite(tr) { return C.boite(tr); }
  function lg(p) { var l = 0, i; for (i = 1; i < p.length; i++) l += Math.hypot(p[i].x - p[i - 1].x, p[i].y - p[i - 1].y); return l; }
  function lisse(p) { if (p.length < 5) return p; return p.map(function (q, i) { if (!i || i === p.length - 1) return q; var a = p[i - 1], b = p[i + 1]; return { x: (a.x + 2 * q.x + b.x) / 4, y: (a.y + 2 * q.y + b.y) / 4 }; }); }
  // un trait devient une suite de points [y, direction, premier du trait ?, x]
  function points(p, lissage) {
    var r = C.regulier(p, PAS), n, i, o = []; if (lissage) r = lisse(r); n = r.length;
    for (i = 0; i < n; i++) { var a = r[Math.max(0, i - 1)], b = r[Math.min(n - 1, i + 1)], d = Math.hypot(b.x - a.x, b.y - a.y); o.push({ x: r[i].x, y: r[i].y, u: d > 2 ? (b.x - a.x) / d : 0, v: d > 2 ? (b.y - a.y) / d : 0, d0: !i }); }
    return o;
  }
  function variantes(ch) {               // les façons de faire d'une lettre, en points ; mémorisées
    if (variantes[ch]) return variantes[ch];
    return (variantes[ch] = L.forme(ch).map(function (v) { var pts = []; v.t.forEach(function (t) { pts = pts.concat(points(t)); }); var n = pts.length, fin = 0; if (v.s === 'lie' && !v.mal) fin = Math.min(4, n >> 2); return { v: v, p: pts, n: n, e: v.e && !v.mal ? Math.round(v.e * C.PAS / PAS) : 0, queue: fin, y: Float64Array.from(pts, function (q) { return q.y; }), u: Float64Array.from(pts, function (q) { return q.u; }), w: Float64Array.from(pts, function (q) { return q.v; }), d: Uint8Array.from(pts, function (q) { return q.d0 ? 1 : 0; }), z: Uint8Array.from(pts, function (q) { return q.u || q.v ? 0 : 1; }) }; }));
  }
  function ecart(q, m) {
    var dy = (q.y - m.y) / 26, c = 0.5 * dy * dy, w = (q.u || q.v) && (m.u || m.v) ? 1.5 * (1 - q.u * m.u - q.v * m.v) : 0.35;
    c = c > 3 ? 3 + 0.15 * (c - 3) : c; return Math.min(6, c + w);
  }

  // Pose l'encre Q sur la suite de lettres. ouvert : les traits tracés à l'envers sont permis aussi, pour les nommer. Un autre ordre reste lisible : il
  // est toujours permis, et vaut un conseil.
  // Sans Worker, le même calcul se fait par petits bouts (Juge.doucement) : quand le temps donné est passé, on s'arrête au milieu en gardant où l'on en est ;
  // au bout suivant, tout recommence, mais les alignements déjà faits sont rendus tels quels. Le résultat est le même, au nombre près.
  var ARRET = { arret: true }, lent = null;
  function aligne(Q, lettres, ouvert) {
    if (!lent) return aligneTout(Q, lettres, ouvert, null); var e = lent.faits[lent.n] = lent.faits[lent.n] || { fini: false, r: null }; lent.n++;
    if (!e.fini) { e.r = aligneTout(Q, lettres, ouvert, e); e.fini = true; e.ou = null; } var A = e.r; if (!A) return null;
    return { cout: A.cout, lien: A.lien, liens: A.liens.slice(), R: A.R.map(function (r) { return { ch: r.ch, i: r.i, a: r.a, b: r.b, v: r.v, paires: r.paires.map(function (p) { return p.slice(); }) }; }) };      // une copie : ceux qui s'en servent écrivent dedans
  }
  // rend une fonction : bout(ms) travaille ce temps-là, puis rend null, ou { r: le résultat } quand c'est fini
  function doucement(f) {
    var etat = { faits: [], n: 0, mots: [], m: 0, fin: 0 }; return function (ms) { var avant = lent; etat.n = etat.m = 0; etat.fin = maintenant() + ms; lent = etat; try { return { r: f() }; } catch (e) { if (e !== ARRET) throw e; return null; } finally { lent = avant; } };
  }
  function maintenant() { return typeof performance === 'undefined' ? Date.now() : performance.now(); }
  function aligneTout(Q, lettres, ouvert, ou) {
    var T = Q.length, n = lettres.length, NL = 7, etats = [], i, k, t, vs, base = 0, lesV = [];
    for (i = 0; i < n; i++) { vs = variantes(lettres[i]).filter(function (x) { return ouvert || x.v.mal !== 'sens'; }); lesV.push(vs.map(function (x) { var o = { x: x, o: base, i: i }; base += x.n; return o; })); }
    var nP = base, lien0 = nP, fin0 = lien0 + (n + 1) * NL, N = fin0 + n + 1; void etats;      // liens 0..n, puis « fin de la lettre i » (fin0 + i + 1 ; fin0 = avant tout)
    if (!nP) return null;
    var av = new Float64Array(N).fill(INF), ma = new Float64Array(N).fill(INF), bp = [], cout = new Float32Array(1); void cout;
    av[fin0] = 0; for (i = 1; i <= n; i++) av[fin0 + i] = av[fin0 + i - 1] + S.saut; t = 0;
    if (ou && ou.ou) { t = ou.ou.t; av = ou.ou.av; ma = ou.ou.ma; bp = ou.ou.bp; }
    for (; t < T; t++) {
      if (ou && t % 4 === 0 && maintenant() > lent.fin && !(ou.ou && ou.ou.t === t)) { ou.ou = { t: t, av: av, ma: ma, bp: bp }; throw ARRET; }
      var q = Q[t], b = new Int32Array(N).fill(-1), leve = q.d0 && t > 0, qy = q.y, qu = q.u, qv = q.v, qz = !q.u && !q.v, plafond = INF;
      for (i = 0; i < N; i++) if (av[i] < plafond) plafond = av[i]; plafond += S.saut * 1.6 + 6;
      // les liens : l'encre entre deux lettres. Une liaison va vers la droite ; ce qui descend ou recule est plutôt un morceau de lettre
      var cl = S.lien + S.descend * Math.max(0, qv - 0.35) + S.recule * Math.max(0, -qu);
      for (i = 0; i <= n; i++) {
        var o = lien0 + i * NL, f = av[fin0 + i], de = fin0 + i;
        ma[o] = f + cl; b[o] = de;
        for (k = 1; k < NL; k++) { ma[o + k] = av[o + k - 1] + cl; b[o + k] = o + k - 1; }
        if (av[o + NL - 1] + S.lienLong < ma[o + NL - 1]) { ma[o + NL - 1] = av[o + NL - 1] + S.lienLong; b[o + NL - 1] = o + NL - 1; }
      }
      for (i = 0; i < n; i++) {
        var e = av[fin0 + i] + (leve || !t ? 0 : 0.25), eb = fin0 + i; for (k = 0; k < NL; k++) if (av[lien0 + i * NL + k] < e) { e = av[lien0 + i * NL + k]; eb = lien0 + i * NL + k; }
        var sortie = INF, sb = -1, vv = lesV[i];
        for (var w = 0; w < vv.length; w++) {
          var X = vv[w].x, PY = X.y, PU = X.u, PV = X.w, D = X.d, PZ = X.z, m = X.n, O = vv[w].o, j;
          for (j = 0; j < m; j++) {
            var c = INF, d = -1, s = O + j, y, a0 = av[s], a1 = j ? av[s - 1] : INF, a2 = j > 1 ? av[s - 2] : INF, a3 = j > 2 ? av[s - 3] : INF;
            if (j < 5 + X.e && (y = e + (j > X.e ? 0.45 * (j - X.e) : 0.02 * j)) < c) { c = y; d = eb; }
            if (c > plafond && a0 > plafond && a1 > plafond && a2 > plafond && a3 > plafond && !(leve && j > 3 && av[s - 4] <= plafond)) { ma[s] = INF; continue; }      // un chemin déjà bien trop cher ne sert plus
            if (leve) {                  // le crayon s'est levé : au début d'un trait c'est attendu, ailleurs c'est permis
              if (D[j] && j > 0) for (k = 1; k <= 4 && k <= j; k++) if ((y = av[s - k] + 0.3 * (k - 1)) < c) { c = y; d = s - k; }
              if (j > 1 && D[j - 1]) for (k = 2; k <= 4 && k <= j; k++) if ((y = av[s - k] + 0.3 * (k - 1)) < c) { c = y; d = s - k; }
              if (!D[j]) { if ((y = a0 + S.lever + 0.1) < c) { c = y; d = s; } if ((y = a1 + S.lever) < c) { c = y; d = s - 1; } if (j > 1 && !D[j - 1] && (y = a2 + S.lever + 0.2) < c) { c = y; d = s - 2; } }
            } else {
              if ((y = a0 + 0.3) < c) { c = y; d = s; }
              if (j) {
                var saute = D[j] ? S.sansLever : 0;
                if ((y = a1 + saute) < c) { c = y; d = s - 1; }
                if (j > 1 && (y = a2 + 0.35 + (saute || (D[j - 1] ? S.sansLever : 0))) < c) { c = y; d = s - 2; }
                if (j > 2 && !saute && !D[j - 1] && !D[j - 2] && (y = a3 + 0.9) < c) { c = y; d = s - 3; }
              }
            }
            var ey = (qy - PY[j]) / 26, em = 0.5 * ey * ey; if (em > 3) em = 3 + 0.15 * (em - 3);
            em += qz || PZ[j] ? 0.35 : 1.5 * (1 - qu * PU[j] - qv * PV[j]); if (em > 6) em = 6;
            c += em; ma[s] = c; b[s] = d;
            if (j >= m - 5) { var r = m - 1 - j, z = c + (r <= X.queue ? 0.06 * r : 0.06 * X.queue + 0.55 * (r - X.queue)); if (z < sortie) { sortie = z; sb = s; } }
          }
        }
        ma[fin0 + i + 1] = sortie; b[fin0 + i + 1] = sb;
      }
      ma[fin0] = INF;                    // une lettre sautée : elle n'a pas d'encre
      for (i = 0; i < n; i++) {
        var g = ma[fin0 + i], gb = fin0 + i; for (k = 0; k < NL; k++) if (ma[lien0 + i * NL + k] < g) { g = ma[lien0 + i * NL + k]; gb = lien0 + i * NL + k; }
        if (g + S.saut < ma[fin0 + i + 1]) { ma[fin0 + i + 1] = g + S.saut; b[fin0 + i + 1] = gb; }
      }
      bp.push(b); var x = av; av = ma; ma = x;
    }
    // la fin : après la dernière lettre, ou dans son dernier lien
    var best = av[fin0 + n], s0 = fin0 + n; for (k = 0; k < NL; k++) if (av[lien0 + n * NL + k] < best) { best = av[lien0 + n * NL + k]; s0 = lien0 + n * NL + k; }
    if (best >= INF / 2) return null;
    var R = lettres.map(function (ch, i) { return { ch: ch, i: i, a: -1, b: -1, paires: [], v: null }; }), lien = 0, liens = new Float64Array(n + 1), cur = s0; t = T - 1;
    while (t >= 0 && cur >= 0) {
      if (cur >= fin0) { cur = bp[t][cur]; if (cur < 0) break; continue; }      // un nœud de fin ne prend pas d'encre
      if (cur >= lien0) { lien++; liens[Math.floor((cur - lien0) / NL)] += S.lien + S.descend * Math.max(0, Q[t].v - 0.35) + S.recule * Math.max(0, -Q[t].u); } else {
        for (i = 0; i < n; i++) { var ok = null; for (k = 0; k < lesV[i].length; k++) if (cur >= lesV[i][k].o && cur < lesV[i][k].o + lesV[i][k].x.n) ok = lesV[i][k]; if (ok) { R[i].v = ok.x; R[i].paires.push([t, cur - ok.o]); if (R[i].b < 0) R[i].b = t; R[i].a = t; break; } }
      }
      cur = bp[t][cur]; t--;
      if (t < 0) break;
    }
    R.forEach(function (r) { r.paires.reverse(); });
    return { cout: best, R: R, lien: lien, liens: liens };
  }

  // ce que vaut une lettre une fois posée : l'écart moyen le long du chemin, et la ressemblance de la forme entière (à sa taille près)
  function mesure(r, Q) {
    if (r.a < 0 || !r.v) { r.note = 9; return r; }
    var s = 0, X = [], Y = [], n = r.paires.length, i, P = r.v.p, vus = {}, touche = 0; r.a0 = r.a; for (i = 0; i < n; i++) if (r.paires[i][1] >= r.v.e) { r.a0 = r.paires[i][0]; break; }
    r.paires.forEach(function (p) { s += ecart(Q[p[0]], P[p[1]]); X.push([P[p[1]].x, Q[p[0]].x]); Y.push([P[p[1]].y, Q[p[0]].y]); if (p[1] >= r.v.e && !vus[p[1]]) { vus[p[1]] = 1; touche++; } });
    function droite(Z) { var a = 0, b = 0, c = 0, d = 0; Z.forEach(function (z) { a += z[0]; b += z[1]; }); a /= n; b /= n; Z.forEach(function (z) { c += (z[0] - a) * (z[0] - a); d += (z[0] - a) * (z[1] - b); }); var k = c > 40 * n ? d / c : 1; return { k: k, m: a, n: b }; }
    var fx = droite(X), fy = droite(Y); r.kx = fx.k; r.ky = fy.k; r.dy = fy.n - fy.m;
    var kx = Math.max(0.6, Math.min(1.7, fx.k)), ky = Math.max(0.7, Math.min(1.4, fy.k)), e = 0; for (i = 0; i < n; i++) e += Math.pow(X[i][1] - fx.n - kx * (X[i][0] - fx.m), 2) + Math.pow(Y[i][1] - fy.n - ky * (Y[i][0] - fy.m), 2);
    r.rms = Math.sqrt(e / n); r.vu = touche / (P.length - r.v.e); r.moyen = s / n;
    r.note = r.moyen * 0.55 + Math.max(0, r.rms - 5) / 22 + Math.max(0, 0.75 - r.vu) * 2 + Math.max(0, 0.6 - fx.k) + Math.max(0, fx.k - 1.7) * 0.6;
    return r;
  }

  // ---------- les marques : points, accents, barres, cédille ----------
  function typeDe(P) {                   // un petit trait, vu tout seul
    var a = P[0], b = P[P.length - 1], bo = boite([P]), l = bo.x1 - bo.x0, h = bo.y1 - bo.y0, haut = Math.min(a.y, b.y) - bo.y0, bas = bo.y1 - Math.max(a.y, b.y), dx = b.x - a.x, dy = b.y - a.y;
    if (Math.max(l, h) < 15 || (Math.max(l, h) < 26 && Math.hypot(dx, dy) < 0.45 * Math.max(l, h))) return 'point';
    if (haut > 0.42 * h && haut > 7 && l > 14 && bas < 0.25 * h && Math.abs(dy) < 0.6 * h) return 'circ';
    if (bas > 0.55 * h && bas > 9 && haut < 0.2 * h) return 'creux';
    if (h < 0.42 * l || (l > 30 && h < 0.64 * l) || (l > 24 && h < 0.8 * l && (haut + bas) > 0.16 * h)) return 'plat';
    return dx * dy < 0 ? 'aigu' : 'grave';
  }
  function va(attendu, vu, taille) {     // la marque vue convient-elle ? rend 1 (oui), 0.5 (on hésite), 0 (non)
    if (attendu === 'point') return taille < 48 ? 1 : 0.5;
    if (attendu === 'aigu' || attendu === 'grave') return vu === attendu ? 1 : vu === 'point' || vu === 'plat' ? 0.5 : 0;
    if (attendu === 'circ') return vu === 'circ' ? 1 : vu === 'plat' ? 0.5 : 0;
    if (attendu === 'tilde') return vu === 'plat' ? 1 : vu === 'circ' || vu === 'creux' ? 0.5 : 0;
    return 1;
  }
  var NOM = { point: 'le point', trema: 'les deux points', aigu: 'l’accent aigu', grave: 'l’accent grave', circ: 'l’accent circonflexe', tilde: 'la petite vague (le tilde)', barre: 'la barre', cedille: 'la cédille' };

  // Met de côté les petites marques avant de lire le corps des lettres. fx : la place de chaque lettre dans le mot, de 0 à 1.
  function trie(tr, txt) {               // un chiffre n'en a pas : la barre du 5 et celle du 7 font partie du chiffre
    var bo = boite(tr), W = Math.max(60, bo.x1 - bo.x0), mod = L.pose(txt, 'script'), chiffres = /^[0-9 ]+$/.test(txt), att = [], corps = [], marques = [], h = [];
    mod.lettres.forEach(function (l) { var b = L.base(l.ch); L.marques(l.ch).forEach(function (m) { var f = ((l.x0 + l.x1) / 2) / Math.max(1, mod.l), n = m === 'trema' ? 2 : 1; for (var k = 0; k < n; k++) att.push({ i: l.i, m: m, f: f, b: b }); }); });
    tr.forEach(function (t, k) {
      var b = boite([t]), w = b.x1 - b.x0, hh = b.y1 - b.y0, x = (b.x0 + b.x1) / 2, y = (b.y0 + b.y1) / 2, o = { k: k, t: t, b: b, x: x, y: y, f: (x - bo.x0) / W, g: '', type: typeDe(t), taille: Math.max(w, hh) };
      if (chiffres) ; else if (b.y1 < -96 && w < 85 && hh < 72 && y < -108) o.g = 'haut'; else if (w > 16 && hh < 0.6 * w && w < 190 && y < -50 && y > -185) o.g = 'barre'; else if (b.y0 > -22 && b.y1 > 12 && w < 62 && hh < 85) o.g = 'bas'; h.push(o);
    });
    var pris = {}, pour = [];
    ['bas', 'barre', 'haut'].forEach(function (g) {
      var A = att.filter(function (a) { return g === (a.m === 'cedille' ? 'bas' : a.m === 'barre' ? 'barre' : 'haut'); }), B = h.filter(function (o) { return !pris[o.k] && (o.g === g || (g === 'barre' && o.g === 'haut' && o.type === 'plat')); }), l = [];
      A.forEach(function (a) { B.forEach(function (o) { l.push({ a: a, o: o, d: Math.abs(a.f - o.f) }); }); }); l.sort(function (x, y) { return x.d - y.d; });
      l.forEach(function (z) { if (z.a.o || pris[z.o.k] || z.d > 0.34 + 0.2 / Math.max(1, txt.length)) return; z.a.o = z.o; pris[z.o.k] = 1; });
    });
    var signes = /[!?¿¡.,’\-&]/.test(txt), capital = /[A-Z0-9]/.test(L.base(txt[0]));
    h.forEach(function (o) { if (pris[o.k]) { marques.push(o); return; } if (o.g === 'haut' && !(signes || (capital && o.f < 0.25))) { pour.push(o); return; } corps.push(o.t); });
    return { corps: corps, attendues: att, enTrop: pour, marques: marques };
  }

  // ---------- la taille, la place et la pente de l'écriture ----------
  function repere(corps, txt) {          // des premières idées de la taille : ce que l'encre occupe, comparé à ce que le mot occupe dans chaque style
    var ys = [], b0 = boite(corps), gros = corps.filter(function (t) { var c = boite([t]); return Math.max(c.y1 - c.y0, 0.6 * (c.x1 - c.x0)) > 0.3 * (b0.y1 - b0.y0); }), b = boite(gros.length ? gros : corps), l = [{ k: 1, d: 0 }]; void ys;
    ['script', 'lie', 'court'].forEach(function (st) {
      var y0 = 1e9, y1 = -1e9; txt.replace(/ /g, '').split('').forEach(function (ch) { var vs = L.forme(ch).filter(function (v) { return !v.mal; }), f = vs.filter(function (v) { return st === 'court' ? v.court : v.s === st && !v.court; })[0] || vs.filter(function (v) { return v.s === 'lie'; })[0] || vs[0]; if (f) { y0 = Math.min(y0, f.b.y0); y1 = Math.max(y1, f.b.y1); } });
      var k = Math.max(20, b.y1 - b.y0) / Math.max(20, y1 - y0); l.push({ k: k, d: b.y1 - k * y1 });
    });
    return l.filter(function (r, i) { return r.k > 0.12 && r.k < 4 && !l.slice(0, i).some(function (q) { return Math.abs(q.k - r.k) < 0.07 * r.k && Math.abs(q.d - r.d) < 8; }); });
  }
  function encre(corps, r) { var Q = []; corps.forEach(function (t) { Q = Q.concat(points(t.map(function (p) { var y = (p.y - r.d) / r.k; return { x: p.x / r.k + (r.p || 0) * y, y: y }; }), true)); }); return Q; }
  function affine(A, Q, r) {             // la taille et la pente retrouvées d'après l'alignement
    var a = [], i; A.R.forEach(function (l) { l.paires.forEach(function (p) { a.push([l.v.p[p[1]].y, Q[p[0]].y]); }); }); if (a.length < 8) return r;
    var n = a.length, mx = 0, my = 0, c = 0, d = 0; for (i = 0; i < n; i++) { mx += a[i][0]; my += a[i][1]; } mx /= n; my /= n; for (i = 0; i < n; i++) { c += (a[i][0] - mx) * (a[i][0] - mx); d += (a[i][0] - mx) * (a[i][1] - my); }
    var k = c > 200 * n ? d / c : 1; k = Math.max(0.7, Math.min(1.4, k)); var pc = 0, pd = 0;
    A.R.forEach(function (l) { if (l.paires.length < 5) return; var m = l.paires.length, x = 0, y = 0; l.paires.forEach(function (p) { var P = l.v.p[p[1]]; x += Q[p[0]].x - P.x; y += P.y; }); x /= m; y /= m; l.paires.forEach(function (p) { var P = l.v.p[p[1]]; pc += (P.y - y) * (P.y - y); pd += (P.y - y) * (Q[p[0]].x - P.x - x); }); });
    var pente = pc > 0 ? pd / pc : 0;
    return { k: r.k * k, d: r.d + r.k * (my - k * mx), p: Math.max(-1.2, Math.min(1.2, (r.p || 0) - pente)) };
  }
  function pose(corps, txt) {
    var lettres = txt.replace(/ /g, '').split(''), mieux = null;
    repere(corps, txt).forEach(function (r) { var Q = encre(corps, r); if (Q.length > 900 || !Q.length) return; var A = aligne(Q, lettres); if (A && (!mieux || A.cout / Q.length < mieux.A.cout / mieux.Q.length)) mieux = { A: A, Q: Q, r: r }; });
    for (var i = 0; mieux && i < 2; i++) { var r2 = affine(mieux.A, mieux.Q, mieux.r), Q2 = encre(corps, r2); if (Q2.length > 900 || !i && Math.abs(r2.k / mieux.r.k - 1) < 0.03 && Math.abs(r2.d - mieux.r.d) < 3 && Math.abs(r2.p) < 0.04) break; var B = aligne(Q2, lettres); if (!B || B.cout / Q2.length > mieux.A.cout / mieux.Q.length + 0.02) break; mieux = { A: B, Q: Q2, r: r2 }; }
    return mieux;
  }

  // les voisines : ce qu'une lettre devient quand il lui manque un bout ou qu'elle se retourne
  var ALPHA = 'abcdefghijklmnopqrstuvwxyz'.split('');
  function voisines(ch) { var b = L.base(ch), l = /[a-z]/.test(ch) || b !== ch && /[a-z]/.test(b) ? ALPHA : /[A-Z]/.test(b) ? 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'.split('') : /[0-9]/.test(b) ? '0123456789'.split('') : []; if (ch === 'ß') l = l.concat(); return l.filter(function (x) { return x !== b && x !== ch; }); }
  // même tracé, ou presque, une fois la taille oubliée : on ne départage pas ces lettres sur la forme seule
  var PAREILLES = { l: 'i', i: 'l', c: '', v: 'u', u: 'v', C: 'G', V: 'U', U: 'V', O: 'Q', Q: 'O', '0': '', '1': '7', '7': '1', f: 't', t: 'fl', n: '', P: 'D', D: 'P', I: 'L', K: 'R', R: 'K' };

  // Une autre lettre irait-elle mieux ici ? On la remplace dans son contexte (la lettre d'avant, celle d'après) et l'on refait le chemin :
  // une lettre coupée de ses voisines se confond trop facilement avec un morceau de liaison.
  function autreLettre(R, i, Q) {
    var r = R[i], g = i > 0 && R[i - 1].a >= 0 ? i - 1 : i, d = i < R.length - 1 && R[i + 1].a >= 0 ? i + 1 : i, a = R[g].a, z = R[d].b, seg = Q.slice(a, z + 1), base = L.base(r.ch), mieux = null, ctx = [], k, n = Math.max(6, r.b - r.a + 1); if (seg.length < 4) return null;
    if (d === R.length - 1) seg = Q.slice(a); if (g === 0) seg = Q.slice(0, a).concat(seg);
    seg[0] = Object.assign({}, seg[0], { d0: true }); for (k = g; k <= d; k++) ctx.push(R[k].ch); var A0 = aligne(seg, ctx); if (!A0) return null; var lie = i > 0 && r.a > 0 && !Q.slice(Math.max(0, R[g].b), r.a + 2).some(function (q) { return q.d0; });
    voisines(r.ch).forEach(function (ch) {
      if ((PAREILLES[base] || '').indexOf(ch) >= 0 || (lie && (base + ch === 'ce' || base + ch === 'ec'))) return; ctx[i - g] = ch; var A = aligne(seg, ctx); if (!A || A.R[i - g].a < 0) return; var e = (A0.cout - A.cout) / n;
      if (!mieux || e > mieux.ecart) mieux = { ch: ch, ecart: e, note: mesure(A.R[i - g], seg).note };
    });
    return mieux;
  }

  function ecran(b, r) { return b; }
  function boiteLettre(l, Q, r) { var x0 = 1e9, x1 = -1e9, y0 = 1e9, y1 = -1e9, i, p; for (i = l.a0; i <= l.b; i++) { p = Q[i]; var y = p.y, x = (p.x - (r.p || 0) * y) * r.k; y = y * r.k + r.d; x0 = Math.min(x0, x); x1 = Math.max(x1, x); y0 = Math.min(y0, y); y1 = Math.max(y1, y); } return { x0: x0, x1: x1, y0: y0, y1: y1 }; }
  function deux(ch) { return ch; }
  // « ton a », « ta majuscule M » : la lettre dite simplement
  function ton(ch) { return /[A-ZÄÖÜÉÈÊËÀÂÁÍÓÚÑÇÎÏÔ]/.test(ch) ? 'ta majuscule ' + ch : /[0-9]/.test(ch) ? 'ton ' + ch : /[^a-zà-ÿœß]/.test(ch) ? 'ton signe ' + ch : 'ton ' + ch; }
  function Ton(ch) { var t = ton(ch); return t[0].toUpperCase() + t.slice(1); }
  function feminin(ch) { return /^ta /.test(ton(ch)); }

  // Le mot entier.
  function mot(traits, txt, o) {      // par petits bouts, un mot déjà comparé n'est pas recommencé (lire.js en compare des dizaines)
    if (!lent || o && o.detail) return motTout(traits, txt, o); var k = lent.m++, e = lent.mots[k]; if (!e) { e = { r: motTout(traits, txt, o) }; e.n = lent.n; lent.mots[k] = e; } lent.n = e.n; return e.r;
  }
  function motTout(traits, txt, o) {
    o = o || {}; void ecran; void deux;
    var brut = traits.filter(function (t) { return t && t.length; }).map(function (t) { return t.map(function (p) { return { x: p.x, y: p.y }; }); }), tout = 0, T0 = boite(brut.length ? brut : [[{ x: 0, y: 0 }]]);
    brut.forEach(function (t) { tout += lg(t); });
    var petits = txt.length === 1 && /[.,’\-]/.test(txt), plein = { x0: T0.x0, x1: T0.x1, y0: T0.y0, y1: T0.y1 };
    function rend(avis, code, texte, ou, plus) { var r = { avis: avis, conseil: code ? { code: code, texte: texte, ch: ou && ou.ch || '', rang: ou && ou.i !== undefined ? ou.i : -1, boite: ou && ou.boite || plein } : null, lettres: [], etoiles: avis === 'bien' ? 3 : avis === 'presque' ? 2 : 0 }, k; for (k in (plus || {})) r[k] = plus[k]; return r; }
    if (!brut.length || (tout < 30 && !petits)) return rend('rien', 'rien', 'Écris le mot sur la ligne, puis touche « C’est écrit ».');
    if ((T0.y1 - T0.y0) < 26 && /[a-zA-Z]/.test(L.base(txt[0])) && txt !== '-') return rend('refaire', 'petit', 'C’est tout petit ! Écris plus grand, jusqu’à la petite ligne.');
    // premier tri des marques à la taille des lignes ; puis, si l'écriture est plus petite ou plus grande, à sa taille
    var essais = [1], k0 = repere(brut, txt); k0.forEach(function (r) { if (Math.abs(r.k - 1) > 0.18) essais.push(r); }); var mieux = null;
    essais.forEach(function (e) {
      var r = e === 1 ? { k: 1, d: 0 } : e, tr = brut.map(function (t) { return t.map(function (p) { return { x: p.x / r.k, y: (p.y - r.d) / r.k }; }); }), M = trie(tr, txt); if (!M.corps.length) return;
      var A = pose(M.corps, txt); if (!A) return; var manque = M.attendues.filter(function (a) { return !a.o; }).length, n = A.A.cout / A.Q.length + 0.08 * manque + 0.08 * M.enTrop.length;
      if (!mieux || n < mieux.n - 0.01) mieux = { n: n, M: M, A: A, r: r };
    });
    if (!mieux) return rend('doute', 'doute', 'Je n’arrive pas bien à lire. Tu me le réécris, plus lentement ?');
    var M = mieux.M, A = mieux.A, Q = A.Q, r0 = mieux.r, rr = { k: A.r.k * r0.k, d: A.r.d * r0.k + r0.d, p: A.r.p || 0 }, noms = [], idx = [];
    txt.split('').forEach(function (ch, i) { if (ch !== ' ') { noms.push(ch); idx.push(i); } });
    var R = A.A.R.map(function (l, k) { mesure(l, Q); l.i = idx[k]; l.boite = l.a >= 0 ? boiteLettre(l, Q, rr) : null; return l; });
    var n = R.length, faibles = R.filter(function (l) { return l.note > S.juste; }), perdues = R.filter(function (l) { return l.a < 0; }), moyenne = 0; R.forEach(function (l) { moyenne += Math.min(4, l.note); }); moyenne /= n;
    var plus = { mal: null, lettres: R.map(function (l) { return { ch: l.ch, rang: l.i, note: +l.note.toFixed(2), boite: l.boite, style: l.v ? l.v.v.s : '' }; }), note: +moyenne.toFixed(3), cout: +mieux.n.toFixed(4), taille: rr.k, pente: rr.p, lien: A.A.lien / Q.length };
    // o.detail : la pose elle-même (l'encre, les lettres, les marques), pour maitre.js qui la compare au modèle
    function R1(avis, code, texte, l) { var r = rend(avis, code, texte, l, plus); if (o.detail) r.detail = { R: R, Q: Q, rr: rr, r0: r0, M: M, txt: txt }; return r; }
    if (o.vite) return R1('doute');      // lire.js compare beaucoup de lectures : le coût lui suffit
    function boiteDe(l) { if (l.boite) return l; var k = R.indexOf(l), g = k > 0 && R[k - 1].boite, d = k < n - 1 && R[k + 1].boite, x = g ? g.x1 : d ? d.x0 - 40 : plein.x0; l.boite = { x0: x - 10, x1: x + 40, y0: -100 * rr.k + rr.d, y1: rr.d }; return l; }

    // 1. rien à voir avec le mot ?
    var illisible = moyenne > S.doute || faibles.length > 0.6 * n && n > 2 || perdues.length > 0.34 * n && n > 2 || plus.lien > 0.42 && n > 1;
    // 2. la bonne forme, tracée à l'envers
    var pire = null;
    R.forEach(function (l) {
      if (l.a < 0) return; if (l.v.v.mal === 'ordre' && !pire) pire = { mal: 'ordre', gain: 0, ch: l.ch, i: l.i, boite: l.boite }; if (l.b - l.a < 3 || l.note < S.sens) return; var a = Math.max(0, l.a - 1), seg = Q.slice(a, l.b + 1); seg[0] = Object.assign({}, seg[0], { d0: true });
      var B = aligne(seg, [l.ch], true); if (!B || !B.R[0].v || !B.R[0].v.v.mal) return; var m = mesure(B.R[0], seg), g = l.note - m.note; if (B.R[0].v.v.mal !== 'sens') return; l.mal = 'sens'; l.gain = g; l.note2 = m.note;
      if (g > S.sens && m.note < S.juste * 1.1 && (!pire || g > pire.gain)) pire = l;
    });
    plus.mal = pire ? { ch: pire.ch, quoi: pire.mal, gain: pire.gain } : null;
    if (illisible && !(pire && pire.mal === 'sens' && moyenne < 2.4)) {
      var env = pose(M.corps.map(function (t) { return t.slice().reverse(); }).reverse(), txt); if (env && env.A.cout / env.Q.length < 0.72 * A.A.cout / Q.length && env.A.cout / env.Q.length < 0.75) return R1('refaire', 'sens', 'Le mot est là, mais tracé à l’envers. On part de la gauche, et de haut en bas.');
      if (perdues.length === 1 && faibles.length === 1) return R1('refaire', 'manque', 'Il manque une lettre : ' + perdues[0].ch + '.', boiteDe(perdues[0]));
      if (moyenne > S.doute * 1.25 || plus.lien > 0.5) return R1('refaire', 'forme', 'Je ne reconnais pas encore le mot. Regarde le modèle, et écris-le lettre après lettre.');
      return R1('doute', 'doute', 'Je n’arrive pas bien à lire. Tu me le réécris, plus lentement ?');
    }
    if (pire && pire.mal === 'sens') return R1('refaire', 'sens', 'On te lit, mais ' + ton(pire.ch) + ' est tracé' + (feminin(pire.ch) ? 'e' : '') + ' dans l’autre sens. Regarde le geste.', pire);
    if (perdues.length) return R1('refaire', 'manque', 'Il manque une lettre : ' + perdues[0].ch + '.', boiteDe(perdues[0]));
    // 3. une autre lettre à la place ?
    // une lettre fausse peut prendre le bout qui l'arrange et laisser le reste à sa voisine : si la voisine se tord, on regarde quand même
    function tordue(k) { return !!(R[k - 1] && R[k - 1].note > 0.45 || R[k + 1] && R[k + 1].note > 0.45); }
    var autre = null; R.forEach(function (l, k) { if (l.note < 0.05 && !tordue(k) && A.A.liens[k] < 3.4 && A.A.liens[k + 1] < 3.4) return; var x = autreLettre(R, k, Q); l.autre = x; if (x && x.note < S.juste && (!autre || x.ecart > autre.autre.ecart)) autre = l; });
    plus.lettres.forEach(function (p, k) { p.autre = R[k].autre ? R[k].autre.ch + ' ' + R[k].autre.ecart.toFixed(2) : ''; });
    if (autre && autre.autre.ecart > S.autre) return R1('refaire', 'autre', Ton(autre.ch) + ' ressemble à un ' + autre.autre.ch + '. ' + (POURQUOI[L.base(autre.ch) + autre.autre.ch] || 'Regarde le modèle, puis refais-l' + (feminin(autre.ch) ? 'a.' : 'e.')), autre);
    var flou = R.slice().sort(function (a, b) { return b.note - a.note; })[0];
    if (flou.note > S.doute) return R1('refaire', 'lettre', 'Presque ! Refais ' + ton(flou.ch) + ', en suivant le modèle.', flou);
    // 4. les marques
    var mq = marquesDe(M, R, rr, r0); if (mq && mq.sur) return R1('refaire', mq.code, mq.texte, mq.l);
    if (flou.note > S.juste) return R1('doute', 'doute', 'J’hésite sur ' + ton(flou.ch) + '. Tu me le réécris ?', flou);
    if (autre && autre.autre.ecart > S.autreDoute && (autre.note > 0.2 || tordue(R.indexOf(autre)))) return R1('doute', 'doute', 'J’hésite : est-ce un ' + autre.ch + ' ou un ' + autre.autre.ch + ' ? Refais-l' + (feminin(autre.ch) ? 'a' : 'e') + ' bien lisible.', autre);
    if (mq) return R1('doute', mq.code, mq.texte, mq.l);
    if (rr.k < 0.42) return R1('refaire', 'petit', 'C’est bien écrit, mais tout petit. Écris plus grand, jusqu’à la petite ligne.');
    // 5. c'est juste : un seul conseil pour écrire encore mieux
    var c = beaute(R, Q, rr, txt, pire); if (c && c.poids >= 9) return R1('refaire', c.code, c.texte, c.l); return c ? R1('presque', c.code, c.texte, c.l) : R1('bien');
  }
  var POURQUOI = { ao: 'Il lui faut sa petite jambe, à droite.', au: 'Ferme bien le rond en haut.', oa: 'Le o n’a pas de jambe.', nu: 'Le n est un pont : il monte, puis redescend.', un: 'Le u est un creux : ouvert en haut.', bd: 'Le b commence par le grand trait, et son ventre est à droite.', db: 'Le d commence par le rond, et son trait est à droite.',
    pq: 'Le ventre du p est à droite.', qp: 'Le rond du q est à gauche.', ce: 'Le c reste ouvert, sans boucle.', ec: 'Le e a une boucle fermée.', el: 'Le e est tout petit.', le: 'Le l monte bien plus haut.', hn: 'Le h commence tout en haut.', nh: 'Le n reste petit.', da: 'Le trait du d monte plus haut.', ad: 'La jambe du a reste petite.',
    co: 'Le c reste ouvert.', oc: 'Ferme bien le rond.', mn: 'Le m a trois jambes, donc deux ponts.', nm: 'Le n a deux jambes seulement.', rn: 'Le r s’arrête en haut, il ne redescend pas.', nr: 'Le n redescend jusqu’à la ligne.', vu: 'Le v est pointu en bas.', ga: 'La jambe du g descend sous la ligne.', gq: 'La jambe du g tourne en bas.' };

  function marquesDe(M, R, rr, r0) {
    function l0(i) { return R.filter(function (l) { return l.i === i; })[0]; } var par = {}, i, k; M.attendues.forEach(function (a) { (par[a.i] = par[a.i] || []).push(a); });
    function bo(o) { return { x0: o.b.x0 * r0.k, x1: o.b.x1 * r0.k, y0: o.b.y0 * r0.k + r0.d, y1: o.b.y1 * r0.k + r0.d }; }
    function vide(l, m) { var b = l.boite, x = (b.x0 + b.x1) / 2, y = m === 'cedille' ? b.y1 + 20 : m === 'barre' ? -100 * rr.k + rr.d : b.y0 - 34; return { x0: x - 26, x1: x + 26, y0: y - 18, y1: y + 18 }; }
    // les marques du haut vont à la lettre qui est vraiment dessous
    var A1 = M.attendues.filter(function (a) { return a.m !== 'barre' && a.m !== 'cedille' && l0(a.i) && l0(a.i).boite; }), O = A1.filter(function (a) { return a.o; }).map(function (a) { return a.o; }).concat(M.enTrop), paires = [];
    A1.forEach(function (a) { a.o = null; var b = l0(a.i).boite; O.forEach(function (o) { var ty = typeDe(o.t); paires.push({ a: a, o: o, d: Math.abs(o.x * r0.k + rr.p * (o.y * r0.k + r0.d - (b.y0 + b.y1) / 2) - (b.x0 + b.x1) / 2) / rr.k + (a.m === 'point' || a.m === 'trema' ? ty === 'point' ? 0 : 14 : va(a.m, ty, o.taille) > 0.5 ? 0 : 20) }); }); });
    paires.sort(function (x, y) { return x.d - y.d; }); var pris = []; paires.forEach(function (z) { if (z.a.o || pris.indexOf(z.o) >= 0 || z.d > 95) return; z.a.o = z.o; pris.push(z.o); }); M.enTrop = O.filter(function (o) { return pris.indexOf(o) < 0; });
    var doute = null;
    for (i in par) {
      var l = l0(+i), A = par[i], m = A[0].m, ks = {}; if (!l || !l.boite) continue; A.forEach(function (a) { (ks[a.m] = ks[a.m] || []).push(a); });
      for (m in ks) {
        var vus = ks[m].filter(function (a) { return a.o; }), nom = NOM[m], ici = { ch: l.ch, i: l.i, boite: vide(l, m) };
        if (!vus.length && m === 'barre' && L.base(l.ch) === 'f' && l.v && l.v.v.s === 'lie') continue;      // le f attaché n'a pas de barre
        if (!vus.length) return { sur: true, code: 'marque', texte: 'Il manque ' + nom + (m === 'cedille' ? ' sous ' : ' sur ') + ton(l.ch) + '.', l: ici };
        ici.boite = bo(vus[0].o);
        if (m === 'trema') { if (vus.length < 2 && vus[0].o.taille < 24) return { sur: true, code: 'marque', texte: 'Il faut deux points sur ' + ton(l.ch) + '.', l: ici }; continue; }
        k = va(m, typeDe(vus[0].o.t.map(function (p) { return { x: p.x * r0.k / rr.k, y: p.y * r0.k / rr.k }; })), vus[0].o.taille * r0.k / rr.k); if (!k) return { sur: true, code: 'marque', texte: 'Regarde ' + nom + ' : ' + COMMENT[m], l: ici };
        if (k < 1 && !doute) doute = { code: 'marque', texte: 'Fais bien voir ' + nom + ' : ' + (COMMENT[m] || 'un petit point suffit.'), l: ici };
      }
    }
    if (M.enTrop.length) { var o = M.enTrop[0]; if (o.taille > 12) return { sur: true, code: 'trop', texte: 'Il y a un petit trait en trop, en haut.', l: { ch: '', i: -1, boite: bo(o) } }; }
    return doute;
  }
  var COMMENT = { aigu: 'il monte vers la droite.', grave: 'il descend vers la droite.', circ: 'un petit chapeau pointu.', tilde: 'une petite vague couchée.', cedille: 'un petit crochet sous le c.' };

  function mediane(a) { a = a.slice().sort(function (x, y) { return x - y; }); return a.length ? a[a.length >> 1] : 0; }
  function beaute(R, Q, rr, txt, pire) {
    var l = [], k = rr.k;
    function dis(poids, code, texte, r) { l.push({ poids: poids, code: code, texte: texte, l: r }); }
    // un rond resté ouvert : le trait ne revient pas près de son départ
    R.forEach(function (r) {
      if ('adgqo'.indexOf(L.base(r.ch)) < 0 || r.b - r.a0 < 14 || !r.v || r.v.v.t[0].length < 20) return;
      var P = Q.slice(r.a0, r.b + 1), d = 1e9, i, x; for (i = 11; i < P.length; i++) for (x = 0; x < 3; x++) d = Math.min(d, Math.hypot(P[i].x - P[x].x, P[i].y - P[x].y));
      if (d > 26) dis(d > 46 ? 9 : 2 + d / 40, 'ouvert', Ton(r.ch) + ' n’est pas fermé : le rond revient à son départ.', r);
    });
    // la hauteur : ce qui devait monter ou descendre, et ce qui devait rester petit
    R.forEach(function (r) {
      if (!r.v || r.v.v.b.y1 - r.v.v.b.y0 < 60) return; var h = 1e9, b = -1e9, i; for (i = r.a0; i <= r.b; i++) { h = Math.min(h, Q[i].y); b = Math.max(b, Q[i].y); } var eh = r.v.v.b.y0, eb = r.v.v.b.y1;
      if (eh < -150 && h > eh * 0.8) dis(1.6 + (h - eh) / 80, 'haut', Ton(r.ch) + ' monte plus haut.', r);
      else if (eh > -130 && eh < -80 && h < eh - 34) dis(1.4 + (eh - h) / 80, 'bas', Ton(r.ch) + ' est trop haut' + (feminin(r.ch) ? 'e' : '') + ' : ' + (feminin(r.ch) ? 'elle' : 'il') + ' s’arrête à la petite ligne.', r);
      else if (eb < 20 && b > eb + 26) dis(1.5 + (b - eb) / 90, 'ligne', 'Pose ' + ton(r.ch) + ' sur la ligne, sans passer dessous.', r);
      else if (eb < 20 && eb > -20 && b < eb - 26) dis(1.5 + (eb - b) / 90, 'ligne', Ton(r.ch) + ' flotte : pose-l' + (feminin(r.ch) ? 'a' : 'e') + ' sur la ligne.', r);
      else if (eb > 60 && b < eb * 0.55) dis(1.5, 'jambe', Ton(r.ch) + ' descend plus bas, sous la ligne.', r);
    });
    if (k < 0.62) dis(3.2, 'petit', 'C’est bien écrit ! Essaie un peu plus grand, jusqu’à la petite ligne.');
    else if (k > 1.6) dis(1.8, 'grand', 'C’est bien écrit ! Un peu plus petit, entre les deux lignes.');
    if (Math.abs(rr.d) > 45 * Math.max(0.7, k)) dis(2.2, 'ligne', 'Pose tes lettres sur la grosse ligne.');
    // les espaces
    var sc = R.filter(function (r) { return r.boite; }), g = [], i; for (i = 1; i < sc.length; i++) { var mots = txt.slice(sc[i - 1].i, sc[i].i).indexOf(' ') >= 0; g.push({ d: (sc[i].boite.x0 - sc[i - 1].boite.x1) / k, m: mots, r: sc[i], lie: !Q.slice(sc[i - 1].b, sc[i].a + 1).some(function (q) { return q.d0; }) }); }
    var ent = g.filter(function (x) { return !x.m && !x.lie; });
    g.forEach(function (x) { if (x.m && x.d < 32) dis(2.6, 'espace', 'Laisse un petit blanc entre les mots, la place d’un o.', x.r); });
    ent.forEach(function (x) { if (x.d > 95 && !/[!?¿¡.,’\-]/.test(txt.slice(x.r.i - 1, x.r.i + 1))) dis(1.7 + x.d / 200, 'loin', Ton(x.r.ch) + ' est trop loin : rapproche-l' + (feminin(x.r.ch) ? 'a' : 'e') + ' des autres.', x.r); });
    // la régularité
    var t = R.filter(function (r) { return r.v && r.paires.length > 7 && r.ky; }).map(function (r) { return r.ky; }); if (t.length > 2) { var m = mediane(t), loin = R.filter(function (r) { return r.v && r.paires.length > 7 && r.ky && Math.abs(r.ky / m - 1) > 0.36; }); if (loin.length) dis(1.2, 'taille', Ton(loin[0].ch) + (loin[0].ky > m ? ' est plus grand' : ' est plus petit') + (feminin(loin[0].ch) ? 'e' : '') + ' que les autres.', loin[0]); }
    if (Math.abs(rr.p) > 0.62) dis(1.3, 'pente', 'Ton écriture penche beaucoup. Redresse un peu tes lettres.');
    if (pire && pire.mal === 'ordre') dis(1, 'ordre', 'C’est juste ! Regarde l’ordre des traits de ' + ton(pire.ch) + ' : c’est plus facile dans cet ordre.', pire);
    l.sort(function (a, b) { return b.poids - a.poids; }); return l[0] || null;
  }

  window.Juge = { mot: mot, doucement: doucement, S: S, typeDe: typeDe, essais: { aligne: aligne, encre: encre, repere: repere, trie: trie, pose: pose, mesure: mesure } };
})();
