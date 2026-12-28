// Le maître d'écriture : il pose le modèle sur l'encre de l'enfant, dit ce qui est réussi, puis UNE chose à corriger, à l'endroit exact.
// Rien ne s'affiche ici : tout se calcule, et se mesure sans navigateur (node ecriture/verifier.js). Les dessins sont dans correction.js.
//
//   Maitre.regarde(traits, 'chat', { verdict })  ->  { sait, lettres, suit, defauts, bien, phrase, court }
//     lettres : [{ ch, rang, style, modele: [[{x, y}, …], …] }]   le modèle, à la taille et à la place de l'enfant, dans SA façon d'écrire
//     suit    : [[{x, y}, …], …]                                  les morceaux d'encre qui suivent le modèle
//     defauts : [{ code, ch, rang, trace, de, vers, texte, court }]   le plus utile d'abord ; trace : le morceau de trait, de -> vers : la flèche
//     bien    : [{ code, ch, rang, texte }]                       ce qui est réussi, et vrai ; phrase : le premier bien, puis le premier défaut
//   Maitre.calligraphie(traits, texte, { plume, large })          la même chose pour la belle écriture : une aide, jamais une faute
//   Maitre.chinois(traits, geometrie)                             un caractère, trait contre trait, dans le carré de 1024
//   Maitre.compare(avant, apres, code, ch)                        « plus rond qu'avant » : ce que la mesure permet de dire, ou ''
//
// Même repère que juge.js (la ligne est y = 0, y descend, le corps vaut 100), qui a déjà posé l'encre sur les lettres ; on repart de sa pose.
// LA RÈGLE : dire à tort « ici, c'est mal fait » décourage. Chaque seuil (S) laisse une zone où le maître se tait ; ils sont réglés par
// verifier.js sur des milliers de tracés abîmés à un endroit connu, et sur des tracés naturels qui ne doivent presque jamais être repris.
(function () {
  'use strict';
  var monde = typeof window === 'undefined' ? globalThis : window, L = monde.LettresEcrites, C = monde.Cursive;
  // au-delà, c'est un défaut (en centièmes du corps des petites lettres, sauf rapports et pentes)
  var S = { ouvert: 31, maigre: 0.24, ligne: 31, haut: 0.7, bas: 38, jambe: 0.5, pente: 0.42, loin: 105, loinLie: 95, serre: -14, serreLie: -44, taille: 0.36, liaison: 30, accent: 52, barre: 14, suit: 17 };
  var POIDS = { sens: 10, ouvert: 8, haut: 7.2, ligne: 7, jambe: 6.8, maigre: 6, liaison: 5.6, accent: 5.4, bas: 5.2, taille: 5, serre: 4.6, loin: 4.4, pente: 4.2, ordre: 2, petit: 3, grand: 2.5 };

  function mediane(a) { a = a.slice().sort(function (x, y) { return x - y; }); var n = a.length; return !n ? 0 : n % 2 ? a[n >> 1] : (a[n / 2 - 1] + a[n / 2]) / 2; }
  function borne(v, a, b) { return Math.max(a, Math.min(b, v)); }
  function dist(a, b) { return Math.hypot(a.x - b.x, a.y - b.y); }
  function auSegment(p, a, b) { var dx = b.x - a.x, dy = b.y - a.y, l = dx * dx + dy * dy, u = l ? borne(((p.x - a.x) * dx + (p.y - a.y) * dy) / l, 0, 1) : 0, q = { x: a.x + dx * u, y: a.y + dy * u }; q.d = dist(p, q); return q; }
  function auTrait(p, t) { var m = null, i, q; if (t.length === 1) return { x: t[0].x, y: t[0].y, d: dist(p, t[0]) }; for (i = 1; i < t.length; i++) { q = auSegment(p, t[i - 1], t[i]); if (!m || q.d < m.d) m = q; } return m || { d: 1e9 }; }
  function aire(p) { var s = 0, i, n = p.length; for (i = 0; i < n; i++) { var a = p[i], b = p[(i + 1) % n]; s += a.x * b.y - b.x * a.y; } return s / 2; }
  function etendue(p) { var b = { x0: 1e9, x1: -1e9, y0: 1e9, y1: -1e9 }; p.forEach(function (q) { b.x0 = Math.min(b.x0, q.x); b.x1 = Math.max(b.x1, q.x); b.y0 = Math.min(b.y0, q.y); b.y1 = Math.max(b.y1, q.y); }); return b; }
  function dansMot(ch) { return /[a-zà-ÿœß]/.test(ch); }
  function capitale(ch) { return /[A-Z]/.test(L.base(ch)); }

  // ---------- comment on le dit ----------
  function nom(ch) { return capitale(ch) ? 'la majuscule ' + ch : 'le ' + ch; }
  function du(ch) { return capitale(ch) ? 'de la majuscule ' + ch : 'du ' + ch; }
  function fem(ch) { return capitale(ch); }
  function Maj(t) { return t[0].toUpperCase() + t.slice(1); }
  function pose1(ch) { return fem(ch) ? 'la' : 'le'; }
  function il(ch) { return fem(ch) ? 'elle' : 'il'; }
  var DIT = {      // [la phrase, la phrase des petits]
    ouvert: function (d) { return ['le rond ' + du(d.ch) + ' n’est pas fermé : ramène le trait jusqu’au départ.', 'le rond n’est pas fermé.']; },
    maigre: function (d) { return ['la boucle ' + du(d.ch) + ' est trop fine : ouvre-la un peu.', 'ouvre la boucle.']; },
    ligne: function (d) { return d.signe > 0 ? [nom(d.ch) + ' passe sous la ligne : arrête-toi juste dessus.', 'remonte sur la ligne.'] : [nom(d.ch) + ' flotte : pose-' + pose1(d.ch) + ' sur la ligne.', 'pose-' + pose1(d.ch) + ' sur la ligne.']; },
    haut: function (d) { return [(L.base(d.ch) === 't' ? 'le trait du t' : 'le grand trait ' + du(d.ch)) + ' est trop court : monte plus haut.', 'monte plus haut.']; },
    bas: function (d) { return [nom(d.ch) + ' monte trop haut : arrête-toi à la petite ligne.', 'moins haut, ici.']; },
    jambe: function (d) { return ['la queue ' + du(d.ch) + ' est trop courte : descends plus bas.', 'descends plus bas.']; },
    pente: function (d) { return [nom(d.ch) + ' ne penche pas comme les autres.', 'penche-' + pose1(d.ch) + ' comme les autres.']; },
    loin: function (d) { return [nom(d.ch) + ' est trop loin : rapproche-' + pose1(d.ch) + ' un peu.', 'plus près, ici.']; },
    serre: function (d) { return [nom(d.ch) + ' est trop serré' + (fem(d.ch) ? 'e' : '') + ' : laisse un petit espace.', 'laisse un petit espace.']; },
    taille: function (d) { return [nom(d.ch) + ' est plus ' + (d.signe > 0 ? 'grand' : 'petit') + (fem(d.ch) ? 'e' : '') + ' que les autres.', d.signe > 0 ? 'plus petit, ici.' : 'plus grand, ici.']; },
    liaison: function (d) { return ['le fil est coupé avant ' + nom(d.ch) + ' : relie les deux lettres.', 'relie les deux lettres.']; },
    accent: function (d) { return [d.marque + ' est trop ' + (d.signe > 0 ? 'à droite' : 'à gauche') + ' : pose-' + (/^la/.test(d.marque) ? 'la' : /^les/.test(d.marque) ? 'les' : 'le') + ' au-dessus ' + du(d.ch) + '.', 'juste au-dessus de la lettre.']; },
    barre: function () { return ['la barre ne touche pas le t : trace-la en travers.', 'la barre, en travers.']; },
    sens: function (d) { return [nom(d.ch) + ' est tracé' + (fem(d.ch) ? 'e' : '') + ' dans l’autre sens : suis la flèche.', 'dans l’autre sens.']; },
    ordre: function (d) { return [nom(d.ch) + ' commence par un autre trait. Regarde.', 'regarde par où commencer.']; },
    petit: function () { return ['', 'plus grand !']; }, grand: function () { return ['', 'un peu plus petit !']; }
  };
  var MARQUES = { point: 'le point', trema: 'les deux points', aigu: 'l’accent', grave: 'l’accent', circ: 'le chapeau', tilde: 'la petite vague', barre: 'la barre' };
  function dis(d) { var t = DIT[d.code](d); if (d.code === 'petit') t[0] = 'Essaie un peu plus grand, jusqu’à la petite ligne.'; else if (d.code === 'grand') t[0] = 'Essaie un peu plus petit, entre les deux lignes.'; else t[0] = 'Ici, ' + t[0]; d.texte = t[0]; d.court = Maj(t[1]); return d; }

  // ---------- ce que le modèle d'une lettre a de remarquable : son rond, sa boucle ; calculé une fois ----------
  function traits(x) {
    if (x.traits) return x.traits; var P = x.p, e = x.e, n = P.length, b = L.base(x.ch || ''), t = { rond: null, boucles: [] }, i, j, m = 1e9, k; x.traits = t;
    if ('adgqo0'.indexOf(b) >= 0 && b) {      // le rond : là où le trait revient à son départ
      for (j = e + 11; j < n; j++) { k = dist(P[e], P[j]); if (k < m - 0.5) { m = k; t.rond = j; } if (m < 15 && k > m + 25) break; } if (m > 24) t.rond = null;
    }
    if (x.v.s === 'lie' && !capitale(x.ch) && 'elbhkfgjyz'.indexOf(b) >= 0) for (i = Math.max(0, e - 3); i < n - 7; i++) for (j = i + 7; j < n - 1; j++) {
      if (P[i + 1].d0 || P[j + 1].d0) continue; if (!coupe(P[i], P[i + 1], P[j], P[j + 1])) continue; var g = P.slice(i + 1, j + 1), a = aire(g); if (Math.abs(a) < 500) continue; var bo = etendue(g); t.boucles.push({ i: i, j: j, a: a, l: Math.abs(a) / (bo.y1 - bo.y0), haut: bo.y0 < -60 && bo.y1 < 30 }); j = n;
    }
    return t;
  }
  function coupe(a, b, c, d) { function s(p, q, r) { return (q.x - p.x) * (r.y - p.y) - (q.y - p.y) * (r.x - p.x); } return s(a, b, c) * s(a, b, d) < 0 && s(c, d, a) * s(c, d, b) < 0; }
  function marques(ch, x) {      // les points, accents et barres du modèle, dans le repère de la lettre
    var b = L.base(ch), d = C.CUR[ch] || C.CUR[b], st = x.v.s, l;
    if (st === 'lie' && !capitale(ch) && d && d.ap) return d.ap.map(function (s) { return C.traits(s)[0].map(function (p) { return { x: p.x, y: x.v.court && p.y < -190 ? p.y + 100 : p.y }; }); });
    l = L.pose(ch, st).traits; if (!l.length || !l.some(function (t) { return t.m; })) return []; var p0 = (st === 'lie' ? x.v.t : L.forme(ch)[0].t)[0][0], q0 = l[0].pts[0], k = st === 'lie' && x.v.court ? 2 / 3 : 1;
    return l.filter(function (t) { return t.m; }).map(function (t) { return t.pts.map(function (p) { return { x: (p.x - q0.x) * k + p0.x, y: k < 1 ? p.y * k : p.y }; }); });
  }

  // ---------- poser le modèle ----------
  function droite(l) {      // l : [[x, y], …] ; une droite qui oublie le cinquième de points le plus loin
    var k = 1, c = 0, i, t; for (t = 0; t < 3; t++) { var n = l.length, a = 0, b = 0, u = 0, v = 0; for (i = 0; i < n; i++) { a += l[i][0]; b += l[i][1]; } a /= n; b /= n; for (i = 0; i < n; i++) { u += (l[i][0] - a) * (l[i][0] - a); v += (l[i][0] - a) * (l[i][1] - b); } k = u > 60 * n ? v / u : 1; k = borne(k, 0.6, 1.7); c = b - k * a; if (t < 2) { l = l.map(function (p) { return [p[0], p[1], Math.abs(p[1] - c - k * p[0])]; }).sort(function (p, q) { return p[2] - q[2]; }).slice(0, Math.max(5, Math.ceil(l.length * 0.82))); } }
    return { k: k, c: c };
  }
  function pose(D) {
    var Q = D.Q, rr = D.rr, bas = [], corps = [], R = D.R;
    function brut(p) { return { x: (p.x - (rr.p || 0) * p.y) * rr.k, y: p.y * rr.k + rr.d }; }
    var l = R.map(function (r) {
      var o = { ch: r.ch, rang: r.i, r: r, x: r.v, ok: r.a >= 0 && !!r.v && r.paires.length > 3 && r.note < 1.6 }; if (r.v) r.v.ch = r.ch; if (!o.ok) return o;
      o.P = r.v.p; o.e = r.v.e; o.p = r.paires.filter(function (p) { return p[1] >= o.e; }); if (o.p.length < 4) o.p = r.paires; o.encre = o.p.map(function (p) { return Q[p[0]]; }); var b = [], h = [];
      o.p.forEach(function (p) { var y = o.P[p[1]].y; if (Math.abs(y) < 13) b.push(Q[p[0]].y); else if (Math.abs(y + 100) < 13) h.push(Q[p[0]].y); }); o.bo = etendue(o.encre); o.bm = r.v.v.b;
      if (b.length && dansMot(r.ch) && o.bm.y1 < 20) o.bas = Math.max(mediane(b), o.bm.y1 > -8 ? o.bo.y1 - 6 : -1e9); if (h.length && o.bas !== undefined && o.bm.y0 > -130 && o.bm.y0 < -80) o.h = o.bas - Math.min(mediane(h), o.bo.y0 + 6); return o;
    });
    l.forEach(function (o) { if (o.bas !== undefined) bas.push(o.bas); if (o.h > 20) corps.push(o.h); }); bas.push(0); corps.push(100); if (bas.length < 4) bas.push(-rr.d / rr.k); if (Math.abs(rr.k - 1) < 0.25 && corps.length < 4) corps.push(100 / rr.k);
    var B = mediane(bas), H = borne(mediane(corps), 55, 160) / 100;
    l.forEach(function (o) {
      if (!o.ok) return; var f = droite(o.p.map(function (p) { return [o.P[p[1]].x, Q[p[0]].x]; })), res = o.p.map(function (p) { return Q[p[0]].y - B - H * o.P[p[1]].y; });
      o.kx = f.k; o.cx = f.c; o.dy = borne(mediane(res), -11, 11) * H; o.placer = function (p) { return { x: o.cx + o.kx * p.x, y: B + H * p.y + o.dy }; };
    });
    return { l: l, B: B, H: H, brut: brut, Q: Q, rr: rr };
  }
  function encreDe(o, Q, i, j) { var g = []; o.r.paires.forEach(function (p) { if (p[1] >= i && p[1] <= j) { var q = Q[p[0]]; if (g[g.length - 1] !== q) g.push(q); } }); return g; }

  // ---------- regarder ----------
  function regarde(tr, txt, o) {
    o = o || {}; var v = o.verdict && o.verdict.detail ? o.verdict : monde.Juge.mot(tr, txt, { langue: o.langue, detail: true }), D = v.detail, rien = { sait: false, lettres: [], suit: [], defauts: [], bien: [], phrase: '', court: '', verdict: v, mesures: {} };
    if (!D) return rien; var P = pose(D), l = P.l, Q = P.Q, B = P.B, H = P.H, def = [], bien = [], M = {}, brut = P.brut, vus = l.filter(function (x) { return x.ok; }); if (!vus.length || vus.length < 0.6 * l.length) return rien;
    function mes(x, c, v) { (M[x.rang] = M[x.rang] || { ch: x.ch })[c] = v; }
    function mal(code, x, force, plus) { var d = Object.assign({ code: code, ch: x ? x.ch : '', rang: x ? x.rang : -1, poids: POIDS[code] + 1.4 * borne(force - 1, 0, 1) }, plus); d.trace = (d.trace || []).map(brut); if (d.de) { d.de = brut(d.de); d.vers = brut(d.vers); } def.push(dis(d)); }
    function bon(code, x, poids, t, c) { bien.push({ code: code, ch: x ? x.ch : '', rang: x ? x.rang : -1, poids: poids, texte: t, court: c }); }
    var sure = v.avis === 'bien' || v.avis === 'presque';

    // 1. dans chaque lettre : le rond, la boucle, la hauteur, la ligne
    vus.forEach(function (x) {
      var t = traits(x.x), e = x.e, n = x.P.length, bo = x.bo, bm = x.bm, hy = function (y) { return (y - B) / H; }, haut = hy(bo.y0), bas = hy(bo.y1), petite = bm.y0 > -130 && bm.y0 < -80, i;
      if (t.rond !== null && x.r.vu > 0.7) {
        var deb = encreDe(x, Q, e, e + 2), fin = encreDe(x, Q, Math.max(e + 11, t.rond - 7), t.rond + 6), m = null; if (deb.length && fin.length > 1) {
          deb.forEach(function (p) { var q = auTrait(p, fin); if (!m || q.d < m.d) m = { d: q.d, p: p, q: q }; }); // le début du trait peut aussi être coupé par la fin
          var rond = encreDe(x, Q, e, t.rond), per = 0; for (i = 1; i < rond.length; i++) per += dist(rond[i - 1], rond[i]); var A = Math.abs(aire(rond)), g = m.d / H; mes(x, 'ouvert', g); mes(x, 'rond', per ? 4 * Math.PI * A / Math.pow(per + m.d, 2) : 0);
          if (g > S.ouvert) { var f = fin.reduce(function (a, p) { return dist(p, m.p) < dist(a, m.p) ? p : a; }); mal('ouvert', x, g / S.ouvert, { trace: [m.q, m.p], de: f, vers: m.p, valeur: g }); }
          else if (g < 13 && M[x.rang].rond > 0.72) bon('rond', x, 3 + 2 * (M[x.rang].rond - 0.72), 'Ton rond ' + du(x.ch) + ' est bien fermé.', 'Bravo pour le rond !');
        }
      }
      t.boucles.forEach(function (b) {
        var g = encreDe(x, Q, b.i + 1, b.j); if (g.length < 5) return; var u = etendue(g), a = aire(g) * (b.a < 0 ? -1 : 1), w = a / Math.max(20, u.y1 - u.y0) / H, r = w / b.l; mes(x, 'boucle', r); mes(x, 'large', w);
        if (r < S.maigre) { var mi = g[g.length >> 1], y = (u.y0 + u.y1) / 2, gau = g.slice(0, g.length >> 1).reduce(function (a, p) { return Math.abs(p.y - y) < Math.abs(a.y - y) ? p : a; }), k = b.haut ? 1 : 1; void mi; void k; var sens = b.haut ? 1 : -1; mal('maigre', x, 1.6 - r / S.maigre * 0.6, { trace: g, de: gau, vers: { x: gau.x + sens * b.l * 0.9 * H, y: gau.y }, valeur: r }); }
        else if (r > 0.72 && r < 1.5 && x.r.rms < 11) bon('boucle', x, 4, 'Ta boucle ' + du(x.ch) + ' est belle.', 'Bravo pour la boucle !');
      });
      if (!dansMot(x.ch) && !capitale(x.ch)) return;
      var topE = bm.y0, basE = bm.y1, iTop = x.encre.reduce(function (a, p) { return p.y < a.y ? p : a; }), iBas = x.encre.reduce(function (a, p) { return p.y > a.y ? p : a; });
      function bout(ref, r) { return x.encre.filter(function (p) { return Math.abs(p.y - ref.y) < 26 * H && dist(p, ref) < 60 * H; }).length > 1 ? x.encre.filter(function (p) { return Math.abs(p.y - ref.y) < 26 * H && dist(p, ref) < 60 * H; }) : [ref]; }
      // la hampe : elle doit dépasser nettement les petites lettres
      if (topE < -150 && !capitale(x.ch)) { var att = Math.max(topE, -200) + 100, r = (haut + 100) / att; mes(x, 'haut', -haut); if (r < 1 - S.haut + 0.12 && haut > -100 + att * 0.42) mal('haut', x, (1 - r) / S.haut, { trace: bout(iTop), de: iTop, vers: { x: iTop.x, y: B + H * Math.max(topE, -200) }, valeur: haut }); else if (haut < Math.max(topE, -200) * 0.93 && haut > topE * 1.16) bon('haut', x, 2.6, Maj(nom(x.ch)) + ' monte bien haut.', 'Bravo, bien haut !'); }
      if (petite && haut < topE - S.bas) mal('bas', x, (topE - haut) / S.bas, { trace: bout(iTop), de: iTop, vers: { x: iTop.x, y: B + H * topE }, valeur: haut });
      if (basE > 60) { r = bas / Math.min(basE, 100); mes(x, 'jambe', bas); if (r < S.jambe) mal('jambe', x, 1.5 - r, { trace: bout(iBas), de: iBas, vers: { x: iBas.x, y: B + H * 100 }, valeur: bas }); else if (r > 0.9 && r < 2.2) bon('jambe', x, 2.5, 'La queue ' + du(x.ch) + ' descend bien.', 'Bravo, bien descendu !'); }
      // la ligne : par rapport aux autres lettres ET à la ligne de la page
      if (basE < 20 && basE > -12) {
        var page = brut({ x: 0, y: bo.y1 }).y / P.rr.k / H, de = bas - basE; mes(x, 'ligne', de);
        if (Math.abs(de) > S.ligne && (Math.abs(page) > S.ligne * 0.6 && page * de > 0) && l.length > 1) mal('ligne', x, Math.abs(de) / S.ligne, { signe: de, trace: bout(iBas), de: iBas, vers: { x: iBas.x, y: B }, valeur: de });
      }
    });

    // 2. les lettres entre elles
    var petites = vus.filter(function (x) { return x.h !== undefined; }), hs = petites.map(function (x) { return x.h / H; });
    petites.forEach(function (x) { mes(x, 'taille', x.h / H); });
    if (petites.length > 2) { var mh = mediane(hs); petites.forEach(function (x) { var r = x.h / H / mh - 1; if (Math.abs(r) > S.taille) mal('taille', x, Math.abs(r) / S.taille, { signe: r, trace: x.encre, de: { x: (x.bo.x0 + x.bo.x1) / 2, y: x.bo.y0 }, vers: { x: (x.bo.x0 + x.bo.x1) / 2, y: x.bas - mh * H }, valeur: r }); }); }
    var pentes = vus.filter(function (x) { return dansMot(x.ch) && x.p.length > 7 && x.bm.y1 - x.bm.y0 > 85; }); pentes.forEach(function (x) { x.s = pente(x, Q); mes(x, 'pente', x.s); });
    if (pentes.length > 2) { var ms = mediane(pentes.map(function (x) { return x.s; })); pentes.forEach(function (x) { var e = x.s - ms; if (Math.abs(e) > S.pente) { var h = { x: (x.bo.x0 + x.bo.x1) / 2, y: x.bo.y0 }; mal('pente', x, Math.abs(e) / S.pente, { signe: -e, trace: x.encre, de: h, vers: { x: h.x + borne(e * (x.bo.y1 - x.bo.y0), -70 * H, 70 * H), y: h.y }, valeur: e }); } }); if (sure && pentes.every(function (x) { return Math.abs(x.s - ms) < 0.13; }) && pentes.length > 3) bon('pente', null, 2.2, 'Tes lettres penchent toutes pareil.', 'Bravo, bien régulier !'); }
    var ec = [], i, a, b; for (i = 1; i < l.length; i++) {
      a = l[i - 1]; b = l[i]; if (!a.ok || !b.ok || b.rang !== a.rang + 1 || !dansMot(b.ch) || !dansMot(a.ch) && !capitale(a.ch)) continue; var lie = !Q.slice(a.r.b + 1, b.r.a0 + 1).some(function (q) { return q.d0; }), sort = a.encre[a.encre.length - 1], ent = Q[b.r.a], c = { a: a, b: b, lie: lie, att: a.x.v.s === 'lie' && b.x.v.s === 'lie' && dansMot(a.ch), fil: (C.CUR[a.ch] || C.CUR[L.base(a.ch)] || {}).s !== 'n' };      // fil : le modèle relie vraiment ces deux lettres (pas après un q)
      c.g = (b.bo.x0 - a.bo.x1) / H; if (c.att) { var pa = a.placer(a.P[a.P.length - 1]), pb = b.placer(b.P[b.e]); c.d = (pb.x - pa.x) / H - b.P[b.e].x; } c.vide = lie ? 0 : (function () { var m = 1e9, z = Math.max(a.r.a, a.r.b - 3), f = Q.slice(z, b.r.b + 1), k = f.findIndex(function (q, j) { return j && q.d0 && z + j > a.r.b; }); if (k < 1) return 0; var fin = Q.slice(Math.max(a.r.a, z + k - 5), z + k), deb = Q.slice(z + k, Math.min(b.r.b + 1, z + k + 200)); fin.forEach(function (p) { m = Math.min(m, auTrait(p, deb).d); }); a.encre.forEach(function (p) { m = Math.min(m, dist(p, deb[0])); }); c.de = fin[fin.length - 1]; c.vers = deb[0]; return m / H; })(); void sort; void ent; ec.push(c);
    }
    function entre(c) { return [{ x: c.a.bo.x1, y: B - 30 * H }, { x: c.b.bo.x0, y: B - 30 * H }]; }
    var libres = ec.filter(function (c) { return !c.att; }), att = ec.filter(function (c) { return c.att; }), mg = mediane(libres.map(function (c) { return c.g; })), md = mediane(att.map(function (c) { return c.d; })), tenus = att.filter(function (c) { return c.vide < 12; }).length;
    libres.forEach(function (c) { var t = entre(c); if (c.g > S.loin && (libres.length < 3 || c.g > mg + 55)) mal('loin', c.b, c.g / S.loin, { trace: t, de: t[1], vers: { x: t[0].x + 30 * H, y: t[0].y }, valeur: c.g }); else if (c.g < S.serre && c.g < mg - 16 && !/[tfjr]/.test(L.base(c.a.ch)) && !/[jftwvy]/.test(L.base(c.b.ch))) mal('serre', c.b, c.g / S.serre, { trace: [{ x: t[1].x, y: B - 80 * H }, { x: t[1].x, y: B - 10 * H }], de: { x: c.b.bo.x0, y: B - 50 * H }, vers: { x: c.a.bo.x1 + 26 * H, y: B - 50 * H }, valeur: c.g }); });
    att.forEach(function (c) {
      var t = entre(c); if (c.d > S.loinLie && c.d > md + 60) mal('loin', c.b, c.d / S.loinLie, { trace: t, de: t[1], vers: { x: t[0].x + 30 * H, y: t[0].y }, valeur: c.d }); else if (c.d < S.serreLie && c.d < md - 30) mal('serre', c.b, c.d / S.serreLie, { trace: t, de: { x: c.b.bo.x0, y: B - 50 * H }, vers: { x: c.b.bo.x0 - c.d * H, y: B - 50 * H }, valeur: c.d });
      if (c.fil && c.vide > S.liaison && c.d < S.loinLie && tenus >= 2 && tenus >= 0.6 * (att.length - 1) && c.de) mal('liaison', c.b, c.vide / S.liaison, { trace: [c.de, c.vers], de: c.de, vers: c.vers, valeur: c.vide });
    });
    if (sure && libres.length > 2 && libres.every(function (c) { return c.g > 6 && c.g < 60; })) bon('espace', null, 2.1, 'Tes lettres sont bien espacées.', 'Bravo, bien espacé !'); if (sure && att.length > 2 && att.every(function (c) { return c.lie; })) bon('fil', null, 2.7, 'Toutes tes lettres se tiennent la main.', 'Bravo, tout est relié !');
    if (sure && vus.length > 2 && vus.every(function (x) { var m = M[x.rang]; return !m || m.ligne === undefined || Math.abs(m.ligne) < 12; }) && vus.filter(function (x) { return M[x.rang] && M[x.rang].ligne !== undefined; }).length > 2) bon('ligne', null, 2.3, 'Tes lettres sont bien posées sur la ligne.', 'Bravo, bien sur la ligne !');

    // 3. les marques : à leur place, au-dessus de leur lettre
    var k0 = D.r0.k, d0 = D.r0.d, par = {}; D.M.attendues.forEach(function (a) { if (a.o && a.m !== 'cedille') (par[a.i + a.m] = par[a.i + a.m] || []).push(a); });
    Object.keys(par).forEach(function (k) {
      var A = par[k], x = l.filter(function (y) { return y.rang === A[0].i; })[0], m = A[0].m; if (!x || !x.ok) return; var mod = marques(x.ch, x.x); if (!mod.length) return; var bs = etendue(A.reduce(function (s, a) { return s.concat(a.o.t); }, [])), w = { x: (bs.x0 + bs.x1) / 2 * k0, y: (bs.y0 + bs.y1) / 2 * k0 + d0 };
      if (m === 'barre') { if (L.base(x.ch) !== 't') return; var y = (w.y - P.rr.d) / P.rr.k, tige = x.encre.reduce(function (a, p) { return Math.abs(p.y - y) < Math.abs(a.y - y) ? p : a; }), t0 = brut(tige).x, tr0 = A[0].o.t.map(function (p) { return { x: p.x * k0, y: p.y * k0 + d0 }; }), u = Math.max(bs.x0 * k0 - t0, t0 - bs.x1 * k0) / P.rr.k / H; if (u > S.barre) { def.push(dis({ code: 'barre', ch: x.ch, rang: x.rang, poids: POIDS.accent, trace: tr0, de: w, vers: { x: t0, y: w.y }, valeur: u })); } return; }
      // l'accent du haut n'est pas dans tous les modèles à la même place : on le compare à la lettre elle-même
      var mm = etendue(mod.filter(function (t) { return etendue([].concat(t)).y1 < -96; }).reduce(function (s, t) { return s.concat(t); }, [])); if (mm.x0 > 1e8) return; var cible = brut(x.placer({ x: (mm.x0 + mm.x1) / 2, y: (mm.y0 + mm.y1) / 2 })), ecart = (w.x - cible.x + (P.rr.p || 0) * (w.y - cible.y)) / P.rr.k / H; mes(x, 'accent', Math.abs(ecart));
      if (Math.abs(ecart) > S.accent) def.push(dis({ code: 'accent', ch: x.ch, rang: x.rang, marque: MARQUES[m], signe: ecart, poids: POIDS.accent + borne(Math.abs(ecart) / S.accent - 1, 0, 1), trace: A.reduce(function (s, a) { return s.concat(a.o.t); }, []).map(function (p) { return { x: p.x * k0, y: p.y * k0 + d0 }; }), de: w, vers: { x: cible.x, y: w.y }, valeur: ecart }));
      else if (Math.abs(ecart) < 16 && m !== 'point') bon('accent', x, 2.8, Maj(MARQUES[m]) + ' ' + du(x.ch) + (m === 'trema' ? ' sont' : ' est') + ' juste à sa place.'.replace('sa', m === 'trema' ? 'leur' : 'sa'), 'Bravo pour l’accent !');
    });

    // 4. ce que le juge a déjà vu : le sens, l'ordre, la taille de tout le mot
    var c = v.conseil, y = c && l.filter(function (z) { return z.ok && z.rang === c.rang; })[0];
    if (c && c.code === 'sens' && y) { var q = y.encre, h = q.length >> 1; mal('sens', y, 2, { trace: q, de: q[h], vers: q[Math.max(0, h - 4)], valeur: 1 }); }
    if (c && c.code === 'ordre' && y && !def.length) mal('ordre', y, 1, { trace: y.encre.slice(0, 5), de: y.encre[1], vers: y.placer(y.P[0]), valeur: 1 });
    if (sure && !def.length && P.rr.k * H < 0.5) mal('petit', null, 1, { valeur: P.rr.k * H }); else if (sure && !def.length && P.rr.k * H > 1.9) mal('grand', null, 1, { valeur: P.rr.k * H });

    // une lettre trop grande est aussi trop haute, trop serrée… : on ne dit que la cause
    def = def.filter(function (d) { function a(c) { return def.some(function (e) { return e !== d && e.code === c && e.rang === d.rang; }); } if (d.code === 'taille') return !a('bas') && !a('ligne') && !a('sens'); if (d.code === 'bas') return !a('ligne'); if (d.code === 'serre') return !a('pente') && !a('taille'); if (d.code === 'pente') return !a('sens') && !a('ouvert') && !a('ligne'); if (d.code === 'ouvert' || d.code === 'maigre') return !a('sens'); return true; });
    def.sort(function (a, b) { return b.poids - a.poids; }); var mauvais = {}; def.forEach(function (d) { mauvais[d.rang] = 1; if (d.rang < 0 || d.code === 'ligne') mauvais.ligne = 1; });
    bien = bien.filter(function (b) { return b.rang >= 0 ? !mauvais[b.rang] : !def.some(function (d) { return { ligne: /ligne|haut|jambe/, pente: /pente/, espace: /loin|serre/, fil: /liaison/ }[b.code].test(d.code); }); }).sort(function (a, b) { return b.poids - a.poids; });
    var R = { sait: true, verdict: v, defauts: def, bien: bien, mesures: M, lettres: vus.map(function (x) { return { ch: x.ch, rang: x.rang, style: x.x.v.s, modele: modeleDe(x, P, l), encre: morceaux(x, P).map(function (g) { return g.map(brut); }) }; }), suit: suit(vus, P, def), taille: P.rr.k * H, ligne: brut({ x: 0, y: B }).y };
    return phrase(R, v);
  }
  function pente(x, Q) {      // de combien la lettre penche, une fois sa largeur ajustée
    var n = x.p.length, mx = 0, my = 0, mq = 0, xx = 0, yy = 0, xy = 0, xq = 0, yq = 0; x.p.forEach(function (p) { var P = x.P[p[1]]; mx += P.x; my += P.y; mq += Q[p[0]].x; }); mx /= n; my /= n; mq /= n;
    x.p.forEach(function (p) { var P = x.P[p[1]], a = P.x - mx, b = P.y - my, c = Q[p[0]].x - mq; xx += a * a; yy += b * b; xy += a * b; xq += a * c; yq += b * c; }); xx += 200 * n; var d = xx * yy - xy * xy; return d > 1 ? (yq * xx - xq * xy + 0 * n) / d : 0;
  }
  function phrase(R, v) {
    var d = R.defauts[0], b = R.bien[0], ok = v.avis === 'bien' || v.avis === 'presque'; R.debut = b ? b.texte : ok ? 'On te lit bien.' : ''; R.phrase = (R.debut + ' ' + (d ? d.texte : '')).trim(); R.court = d ? d.court : b ? b.court : ok ? 'C’est très bien !' : ''; return R;
  }
  function morceaux(x, P) { var g = [], c = null, i; for (i = x.r.a0; i <= x.r.b; i++) { if (!c || P.Q[i].d0) { c = []; g.push(c); } c.push(P.Q[i]); } return g; }
  function modeleDe(x, P, l) {      // les traits du modèle, posés ; dans un mot attaché, le fil continue jusqu'à la lettre suivante
    var v = x.x.v, e = v.e || 0, deb = x.r.a < x.r.a0 && !l.some(function (y) { return y.ok && y.rang === x.rang - 1 && y.x.v.s === 'lie'; }) ? 0 : e, t = v.t.map(function (p, i) { return (i ? p : p.slice(deb)).map(x.placer); }), s = l.filter(function (y) { return y.ok && y.rang === x.rang + 1; })[0];
    if (v.s === 'lie' && s && s.x.v.s === 'lie' && dansMot(x.ch)) { var f = v.t[v.t.length - 1], n = f.length, a = x.placer(f[n - 1]), a1 = x.placer(f[n - 3] || f[0]), u = s.x.v.t[0], ue = s.x.v.e || 0, b = s.placer(u[ue]), b1 = s.placer(u[ue + 2] || u[ue]), da = Math.hypot(a.x - a1.x, a.y - a1.y) || 1, db = Math.hypot(b1.x - b.x, b1.y - b.y) || 1; if (b.x > a.x - 10) t[t.length - 1] = t[t.length - 1].concat(C.lien(a, { x: (a.x - a1.x) / da, y: (a.y - a1.y) / da }, b, { x: (b1.x - b.x) / db, y: (b1.y - b.y) / db }).slice(1)); }
    return t.concat(marques(x.ch, x.x).map(function (m) { return m.map(x.placer); })).map(function (p) { return p.map(P.brut); });
  }
  // l'encre qui suit le modèle : elle s'illumine ; ailleurs elle reste comme elle est, sans reproche
  function suit(vus, P, def) {
    var o = []; vus.forEach(function (x) {
      var t = x.x.v.t.map(function (p) { return p.filter(function (_, i) { return i % 3 === 0 || i === p.length - 1; }).map(x.placer); }), tol = S.suit * P.H, g = null, i; for (i = x.r.a0; i <= x.r.b; i++) { var q = P.Q[i], b = P.brut(q); if (q.d0) g = null; var ok = t.some(function (p) { return auTrait(q, p).d < tol; }) && !def.some(function (d) { return d.rang === x.rang && /ouvert|haut|jambe|ligne|bas/.test(d.code) && d.trace.some(function (p) { return Math.hypot(p.x - b.x, p.y - b.y) < 9 * P.rr.k; }); }); if (!ok) { g = null; continue; } if (!g) { g = []; o.push(g); } g.push(b); }
    }); return o.filter(function (g) { return g.length > 1; });
  }

  monde.Maitre = { regarde: regarde, S: S, DIT: DIT, essais: { pose: pose, traits: traits, marques: marques, mediane: mediane, etendue: etendue, aire: aire, auTrait: auTrait, dist: dist, nom: nom, du: du, Maj: Maj } };
})();
