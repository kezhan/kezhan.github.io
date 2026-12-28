// Le maître d'écriture : il pose le modèle sur l'encre de l'enfant, dit ce qui est réussi, puis UNE chose à corriger, à l'endroit exact.
// Rien ne s'affiche ici : tout se calcule, et se mesure sans navigateur (node ecriture/verifier.js). Les dessins sont dans correction.js.
//
//   Maitre.regarde(traits, 'chat', { verdict })  ->  { sait, lettres, suit, defauts, bien, phrase, court }
//     lettres : [{ ch, rang, style, modele: [[{x, y}, …], …] }]   le modèle, à la taille et à la place de l'enfant, dans SA façon d'écrire
//     suit    : [[{x, y}, …], …]                                  les morceaux d'encre qui suivent le modèle
//     defauts : [{ code, ch, rang, trace, de, vers, texte, court }]   le plus utile d'abord ; trace : le morceau de trait, de -> vers : la flèche
//     bien    : [{ code, ch, rang, texte }]                       ce qui est réussi, et vrai ; phrase : le premier bien, puis le premier défaut
//   Maitre.calligraphie(traits, texte, { plume })                 la même chose pour la belle écriture : une aide, jamais une faute
//   Maitre.chinois(traits, geometrie)                             un caractère, trait contre trait, dans le carré de 1024
//   Maitre.pinceau(traits, geometrie, { gros })                   le même caractère, écrit librement au pinceau : dans pinceau.js
//   Maitre.compare(defaut, avant, apres)                          { mieux, texte } : « plus rond qu'avant », seulement si la mesure le montre
//
// Même repère que juge.js (la ligne est y = 0, y descend, le corps vaut 100), qui a déjà posé l'encre sur les lettres ; on repart de sa pose.
// LA RÈGLE : dire à tort « ici, c'est mal fait » décourage. Chaque seuil (S) laisse une zone où le maître se tait ; ils sont réglés par
// verifier.js sur des milliers de tracés abîmés à un endroit connu, et sur des tracés naturels qui ne doivent presque jamais être repris.
(function () {
  'use strict';
  var monde = typeof window === 'undefined' ? globalThis : window, L = monde.LettresEcrites, C = monde.Cursive;
  // au-delà, c'est un défaut (en centièmes du corps des petites lettres, sauf rapports et pentes)
  var S = { ouvert: 31, maigre: 0.42, ligne: 31, haut: 0.7, bas: 44, jambe: 0.5, pente: 0.37, loin: 120, loinLie: 95, serre: -20, serreLie: -44, taille: 0.36, liaison: 30, accent: 52, barre: 14, suit: 17 };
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
  function dis(d) { var t = DIT[d.code](d); if (d.code === 'petit') t[0] = 'Essaie un peu plus grand, jusqu’à la petite ligne.'; else if (d.code === 'grand') t[0] = 'Essaie un peu plus petit, entre les deux lignes.'; else t[0] = 'Ici, ' + t[0]; d.texte = t[0]; d.court = /^(petit|grand)$/.test(d.code) ? Maj(t[1]) : 'Ici, ' + t[1]; return d; }

  // ---------- ce que le modèle d'une lettre a de remarquable : son rond, sa boucle ; calculé une fois ----------
  function traits(x) {
    if (x.traits) return x.traits; var P = x.p, e = entree(x), n = P.length, b = L.base(x.ch || ''), t = { rond: null, boucles: [] }, i, j, m = 1e9, k; x.traits = t;
    if ('adgqo0'.indexOf(b) >= 0 && b) {      // le rond : là où le trait revient à son départ
      for (j = e + 11; j < n; j++) { k = dist(P[e], P[j]); if (k < m - 0.5) { m = k; t.rond = j; } if (m < 15 && k > m + 25) break; } if (m > 24) t.rond = null;
    }
    if (x.v.s === 'lie' && !capitale(x.ch) && 'elbhkfgjyz'.indexOf(b) >= 0) for (i = 0; i < n - 7; i++) for (j = i + 7; j < n - 1; j++) {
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
    var l = R.map(function (r, n) {
      var o = { ch: r.ch, rang: r.i, r: r, x: r.v, ok: false }, i, j; if (r.v) r.v.ch = r.ch; if (r.a < 0 || !r.v || r.paires.length < 4) return o;
      o.P = r.v.p; o.e = entree(r.v); o.p = r.paires.filter(function (p) { return p[1] >= o.e; }); if (o.p.length < 4) o.p = r.paires; o.bm = r.v.v.b;
      // le juge compte parfois les premiers ou les derniers points d'une lettre dans la liaison : une longue liaison ne rend pas la lettre mauvaise
      var f = droite(o.p.map(function (p) { return [o.P[p[1]].x, Q[p[0]].x]; })), g = droite(o.p.map(function (p) { return [o.P[p[1]].y, Q[p[0]].y]; })), e = 0; o.p.forEach(function (p) { e += Math.hypot(Q[p[0]].x - f.c - f.k * o.P[p[1]].x, Q[p[0]].y - g.c - g.k * o.P[p[1]].y); }); o.reste = e / o.p.length; o.ok = r.note < 1.6 || o.reste < 12 && r.vu > 0.75; if (!o.ok) return o;
      i = o.p[0][0]; j = o.p[o.p.length - 1][0]; if (r.v.v.s === 'script') { while (i > 0 && !Q[i].d0 && !(R[n - 1] && R[n - 1].b >= i - 1) && o.p[0][0] - i < 7) i--; if (!Q[i].d0 && i > 0) i = o.p[0][0]; while (j < Q.length - 1 && !Q[j + 1].d0 && !(R[n + 1] && R[n + 1].a >= 0 && R[n + 1].a <= j + 1) && j - o.p[o.p.length - 1][0] < 7) j++; if (j < Q.length - 1 && !Q[j + 1].d0) j = o.p[o.p.length - 1][0]; }
      o.i0 = i; o.i1 = j; o.encre = Q.slice(i, j + 1); o.bo = etendue(o.encre);
      if (dansMot(r.ch) && r.vu > 0.6 && o.bm.y1 < 20 && o.bm.y1 > -12) { o.bas = o.bo.y1 - 4; if (o.bm.y0 > -130 && o.bm.y0 < -80) o.h = o.bas - o.bo.y0 - 4; } return o;
    });
    // la ligne et le corps : ce que font la plupart des lettres ; la ligne de la page vote aussi, surtout quand il y a peu de lettres
    l.forEach(function (o) { if (o.bas !== undefined) bas.push(o.bas); if (o.h > 20) corps.push(o.h); }); var page = -rr.d / rr.k, mb = mediane(bas), votes = bas.length < 5 ? 2 : 1;
    if (!bas.length) bas.push(0); while (votes--) if (Math.abs(page - mb) < 70) bas.push(page); if (corps.length < 3) corps.push(100); if (corps.length < 4 && Math.abs(rr.k - 1) < 0.25) corps.push(100 / rr.k);
    var B = mediane(bas), H = borne(mediane(corps), 55, 160) / 100;
    // la pente de la main : celle de la plupart des lettres (une seule qui penche ne doit pas faire pencher tout le modèle)
    var pentes = []; l.forEach(function (o) { if (o.ok && dansMot(o.ch) && o.p.length > 7 && o.bm.y1 - o.bm.y0 > 85) { o.s = pente(o, Q); pentes.push(o.s); } }); var ms = pentes.length > 2 ? mediane(pentes) : 0;
    l.forEach(function (o) {
      if (!o.ok) return; var f = droite(o.p.map(function (p) { return [o.P[p[1]].x, Q[p[0]].x - ms * o.P[p[1]].y]; })), res = o.p.map(function (p) { return Q[p[0]].y - B - H * o.P[p[1]].y; });
      o.kx = f.k; o.cx = f.c; o.dy = borne(mediane(res), -11, 11) * H; o.placer = function (p) { return { x: o.cx + o.kx * p.x + ms * p.y, y: B + H * p.y + o.dy }; };
    });
    return { l: l, B: B, H: H, ms: ms, brut: brut, Q: Q, rr: rr };
  }
  // une lettre tracée à l'envers ne se pose pas point par point : on met la bonne forme dans la place qu'elle occupe
  function poseBoite(o, P, large) {
    var x = monde.LettresEcrites.forme(o.ch).filter(function (v) { return !v.mal && v.s === (o.x ? o.x.v.s : 'script'); })[0]; if (!x) return; var i = o.r.a0, j = o.r.b, b = x.b, u = etendue(P.Q.slice(i, j + 1)), kx = large ? P.H : borne((u.x1 - u.x0) / Math.max(20, b.x1 - b.x0), 0.6, 1.7);
    o.x = { v: x }; o.ok = true; o.i0 = i; o.i1 = j; o.encre = P.Q.slice(i, j + 1); o.bo = u; o.bm = b; o.placer = function (p) { return { x: (u.x0 + u.x1) / 2 + (p.x - (b.x0 + b.x1) / 2) * kx, y: P.B + P.H * p.y }; };
  }
  // où la lettre commence vraiment, après le trait d'attaque (en attaché court, l'indice du juge tombe plus loin : l'attaque y est raccourcie)
  function entree(x) { if (x.entree !== undefined) return x.entree; if (!x.v.e) return (x.entree = 0); var q = x.v.t[0][x.v.e], m = 1e9, k = 0; x.p.forEach(function (p, i) { var d = dist(p, q); if (d < m && i <= x.e + 2) { m = d; k = i; } }); return (x.entree = k); }
  // la boucle que le trait fait vraiment en se croisant, du côté attendu (en haut ou sous la ligne) ; 0 s'il ne se croise pas
  function boucleDe(q, b) {
    var i, j, m = 0; for (i = 0; i < q.length - 5; i++) for (j = i + 4; j < q.length - 1; j++) { if (q[i + 1].d0 || q[j + 1].d0 || !coupe(q[i], q[i + 1], q[j], q[j + 1])) continue; var g = q.slice(i + 1, j + 1), a = aire(g) * (b.a < 0 ? -1 : 1), u = etendue(g); if ((u.y0 < -45) === b.haut) m = Math.max(m, a / Math.max(20, u.y1 - u.y0)); } return m;
  }
  function encreDe(o, Q, i, j) { var g = []; o.r.paires.forEach(function (p) { if (p[1] >= i && p[1] <= j) { var q = Q[p[0]]; if (g[g.length - 1] !== q) g.push(q); } }); return g; }

  // ---------- regarder ----------
  function regarde(tr, txt, o) {
    o = o || {}; var v = o.verdict && o.verdict.detail ? o.verdict : monde.Juge.mot(tr, txt, { langue: o.langue, detail: true }), D = v.detail, rien = { sait: false, lettres: [], suit: [], defauts: [], bien: [], phrase: '', court: '', verdict: v, mesures: {} };
    if (!D) return rien; var P = pose(D), l = P.l, Q = P.Q, B = P.B, H = P.H, def = [], bien = [], M = {}, brut = P.brut, vus = l.filter(function (x) { return x.ok; }); if (!vus.length || vus.length < 0.6 * l.length) return rien;
    function vise(cle, but) { return { cle: cle, but: but }; }      // ce qu'il faudra regarder quand l'enfant aura refait l'endroit
    function mes(x, c, v) { (M[x.rang] = M[x.rang] || { ch: x.ch })[c] = v; }
    function mal(code, x, force, plus) { var d = Object.assign({ code: code, ch: x ? x.ch : '', rang: x ? x.rang : -1, poids: POIDS[code] + 1.4 * borne(force - 1, 0, 1) }, plus); d.trace = (d.trace || []).map(brut); if (d.de) { d.de = brut(d.de); d.vers = brut(d.vers); } def.push(dis(d)); }
    function bon(code, x, poids, t, c) { bien.push({ code: code, ch: x ? x.ch : '', rang: x ? x.rang : -1, poids: poids, texte: t, court: c }); }
    var sure = v.avis === 'bien' || v.avis === 'presque';

    // 1. dans chaque lettre : le rond, la boucle, la hauteur, la ligne
    vus.forEach(function (x) {
      var t = traits(x.x), e = x.e, n = x.P.length, bo = x.bo, bm = x.bm, hy = function (y) { return (y - B) / H; }, haut = hy(bo.y0), bas = hy(bo.y1), petite = bm.y0 > -130 && bm.y0 < -80, i;
      if (t.rond !== null && x.r.vu > 0.7 && x.r.note < 0.7) {
        var deb = x.encre.slice(0, x.x.v.s === 'lie' ? Math.min(7, Math.ceil(x.encre.length * 0.2)) : 3), fin = encreDe(x, Q, Math.max(e + 11, t.rond - 9), t.rond + 8).filter(function (p) { return x.encre.indexOf(p) > 9; }), m = null; if (deb.length && fin.length > 1) {
          deb.forEach(function (p) { var q = auTrait(p, fin); if (!m || q.d < m.d) m = { d: q.d, p: p, q: q }; }); // le début du trait peut aussi être coupé par la fin
          var rond = encreDe(x, Q, e, t.rond), per = 0; for (i = 1; i < rond.length; i++) per += dist(rond[i - 1], rond[i]); var A = Math.abs(aire(rond)), g = m.d / H; mes(x, 'ouvert', g); mes(x, 'rond', per ? 4 * Math.PI * A / Math.pow(per + m.d, 2) : 0);
          if (g > S.ouvert) { var f = fin.reduce(function (a, p) { return dist(p, m.p) < dist(a, m.p) ? p : a; }); mal('ouvert', x, g / S.ouvert, { trace: [m.q, m.p], de: f, vers: m.p, valeur: g, vise: vise('ouvert', 0) }); }
          else if (g < 13 && M[x.rang].rond > 0.72) bon('rond', x, 3 + 2 * (M[x.rang].rond - 0.72), 'Ton rond ' + du(x.ch) + ' est bien fermé.', 'Bravo pour ' + nom(x.ch) + ' !');
        }
      }
      t.boucles.forEach(function (b) {
        var g = encreDe(x, Q, b.i + 1, b.j); if (g.length < 5) return; var u = etendue(g), a = aire(g) * (b.a < 0 ? -1 : 1), w = Math.max(a / Math.max(20, u.y1 - u.y0), boucleDe(Q.slice(Math.max(0, x.r.a - 2), x.r.b + 1), b)) / H, r = w / b.l; mes(x, 'boucle', r); mes(x, 'large', w);
        if (r < S.maigre) { var y = (u.y0 + u.y1) / 2, gau = g.slice(0, g.length >> 1).reduce(function (a, p) { return Math.abs(p.y - y) < Math.abs(a.y - y) ? p : a; }), sens = b.haut ? 1 : -1; mal('maigre', x, 1.6 - r / S.maigre * 0.6, { trace: g, de: gau, vers: { x: gau.x + sens * b.l * 0.9 * H, y: gau.y }, valeur: r, vise: vise('boucle', 1) }); }
        else if (r > 0.72 && r < 1.5 && x.r.rms < 11) bon('boucle', x, 4, 'Ta boucle ' + du(x.ch) + ' est belle.', 'Bravo pour ' + nom(x.ch) + ' !');
      });
      if (!dansMot(x.ch) && !capitale(x.ch)) return;
      var topE = bm.y0, basE = bm.y1, iTop = x.encre.reduce(function (a, p) { return p.y < a.y ? p : a; }), iBas = x.encre.reduce(function (a, p) { return p.y > a.y ? p : a; });
      function bout(ref, r) { return x.encre.filter(function (p) { return Math.abs(p.y - ref.y) < 26 * H && dist(p, ref) < 36 * H; }).length > 1 ? x.encre.filter(function (p) { return Math.abs(p.y - ref.y) < 26 * H && dist(p, ref) < 36 * H; }) : [ref]; }
      // la hampe : elle doit dépasser nettement les petites lettres
      if (topE < -140 && !capitale(x.ch)) { var att = Math.max(topE, -200) + 100, r = (haut + 100) / att; mes(x, 'haut', -haut); if (r < 1 - S.haut + 0.12 && haut > -100 + att * 0.42) mal('haut', x, (1 - r) / S.haut, { trace: bout(iTop), de: iTop, vers: { x: iTop.x, y: B + H * Math.max(topE, -200) }, valeur: haut, vise: vise('haut', -Math.max(topE, -200)) }); else if (haut < Math.max(topE, -200) * 0.93 && haut > topE * 1.16) bon('haut', x, 2.6, Maj(nom(x.ch)) + ' monte bien haut.', 'Bravo pour ' + nom(x.ch) + ' !'); }
      if (petite) mes(x, 'sommet', -haut); if (petite && haut < topE - S.bas) mal('bas', x, (topE - haut) / S.bas, { trace: bout(iTop), de: iTop, vers: { x: iTop.x, y: B + H * topE }, valeur: haut, vise: vise('sommet', -topE) });
      if (basE > 60) { r = bas / Math.min(basE, 100); mes(x, 'jambe', bas); if (r < S.jambe) mal('jambe', x, 1.5 - r, { trace: bout(iBas), de: iBas, vers: { x: iBas.x, y: B + H * 100 }, valeur: bas, vise: vise('jambe', Math.min(basE, 100)) }); else if (r > 0.9 && r < 2.2) bon('jambe', x, 2.5, 'La queue ' + du(x.ch) + ' descend bien.', 'Bravo pour ' + nom(x.ch) + ' !'); }
      // la ligne : par rapport aux autres lettres ET à la ligne de la page
      if (basE < 20 && basE > -12) {
        var page = brut({ x: 0, y: bo.y1 }).y / P.rr.k / H, de = bas - basE; mes(x, 'ligne', de);
        if (Math.abs(de) > S.ligne && (Math.abs(page) > S.ligne * 0.6 && page * de > 0) && l.length > 1) mal('ligne', x, Math.abs(de) / S.ligne, { signe: de, trace: bout(iBas), de: iBas, vers: { x: iBas.x, y: B }, valeur: de, vise: vise('ligne', 0) });
      }
    });

    // 2. les lettres entre elles
    var petites = vus.filter(function (x) { return x.h !== undefined; }), hs = petites.map(function (x) { return x.h / H; });
    petites.forEach(function (x) { mes(x, 'taille', x.h / H); mes(x, 'corps', x.h * P.rr.k); });
    if (petites.length > 2) { var mh = mediane(hs); petites.forEach(function (x) { var r = x.h / H / mh - 1; if (Math.abs(r) > S.taille) mal('taille', x, Math.abs(r) / S.taille, { signe: r, trace: x.encre, de: { x: (x.bo.x0 + x.bo.x1) / 2, y: x.bo.y0 }, vers: { x: (x.bo.x0 + x.bo.x1) / 2, y: x.bas - mh * H }, valeur: r, vise: vise('corps', mh * H * P.rr.k) }); }); }
    // une lettre bien plus petite que ses voisines ne ressemble plus assez à son modèle pour être posée : sa boîte suffit à le dire
    l.forEach(function (x) {
      if (x.h !== undefined || x.r.a < 0 || !petites.length || !dansMot(x.ch)) return; var f = L.forme(x.ch).filter(function (v) { return !v.mal && v.s === 'script'; })[0]; if (!f || f.b.y0 < -130 || f.b.y1 > 20) return; var a = x.r.a0, b = x.r.b; while (a > 0 && !Q[a].d0) a--; while (b < Q.length - 1 && !Q[b + 1].d0) b++;
      if (l.some(function (y) { return y !== x && y.r.a >= 0 && y.r.a <= b && y.r.b >= a; })) return; var u = etendue(Q.slice(a, b + 1)), h = (u.y1 - u.y0 - 8 * H) / H, m = petites.length > 1 ? mediane(hs) : Math.min(hs[0], 100); if (h > 0.66 * m || h < 22 || Math.abs(u.y1 - B) > 24 * H) return; x.r.a0 = a; x.r.b = b; poseBoite(x, P, 1);
      mes(x, 'taille', h); mes(x, 'corps', h * H * P.rr.k); mal('taille', x, 1.3, { vise: vise('corps', m * H * P.rr.k), signe: -1, trace: x.encre, de: { x: (u.x0 + u.x1) / 2, y: u.y0 }, vers: { x: (u.x0 + u.x1) / 2, y: B - m * H }, valeur: h / m - 1 });
    });
    var pentes = vus.filter(function (x) { return x.s !== undefined; }), ms = P.ms; pentes.forEach(function (x) { mes(x, 'pente', x.s); mes(x, 'incline', x.s - (P.rr.p || 0)); }); var droites = pentes.filter(function (x) { return /[abdfhijklmnpqtu]/.test(L.base(x.ch)); });
    if (pentes.length > 2) { droites.forEach(function (x) { var e = x.s - ms; if (Math.abs(e) > S.pente) { var h = { x: (x.bo.x0 + x.bo.x1) / 2, y: x.bo.y0 }; mal('pente', x, Math.abs(e) / S.pente, { signe: -e, trace: x.encre, de: h, vers: { x: h.x + borne(e * (x.bo.y1 - x.bo.y0), -70 * H, 70 * H), y: h.y }, valeur: e, vise: vise('incline', ms - (P.rr.p || 0)) }); } }); if (sure && pentes.every(function (x) { return Math.abs(x.s - ms) < 0.13; }) && pentes.length > 3) bon('pente', null, 2.2, 'Tes lettres penchent toutes pareil.', 'Bravo, bien régulier !'); }
    var ec = [], i, a, b, lies = vus.filter(function (x) { return x.x.v.s === 'lie'; }).length > 0.55 * vus.length; for (i = 1; i < l.length; i++) {
      a = l[i - 1]; b = l[i]; if (!a.ok || !b.ok || b.rang !== a.rang + 1 || !dansMot(b.ch) || !dansMot(a.ch) && !capitale(a.ch)) continue; var lie = !Q.slice(a.r.b + 1, b.r.a0 + 1).some(function (q) { return q.d0; }), sort = a.encre[a.encre.length - 1], ent = Q[b.r.a], c = { a: a, b: b, lie: lie, att: lies && (a.x.v.s === 'lie' || b.x.v.s === 'lie') && dansMot(a.ch), fil: (C.CUR[a.ch] || C.CUR[L.base(a.ch)] || {}).s !== 'n' };      // fil : le modèle relie vraiment ces deux lettres (pas après un q)
      c.g = (b.bo.x0 - a.bo.x1) / H; if (c.att) { var pa = a.placer(a.P[a.P.length - 1]), pb = b.placer(b.P[b.e]); c.d = (pb.x - pa.x) / H - b.P[b.e].x; } c.vide = lie ? 0 : (function () { var m = 1e9, z = Math.max(a.r.a, a.r.b - 3), f = Q.slice(z, b.r.b + 1), k = f.findIndex(function (q, j) { return j && q.d0 && z + j > a.r.b; }); if (k < 1) return 0; var fin = Q.slice(Math.max(a.r.a, z + k - 5), z + k), deb = Q.slice(z + k, Math.min(b.r.b + 1, z + k + 200)); fin.forEach(function (p) { m = Math.min(m, auTrait(p, deb).d); }); a.encre.forEach(function (p) { m = Math.min(m, dist(p, deb[0])); }); c.de = fin[fin.length - 1]; c.vers = deb[0]; return m / H; })(); void sort; void ent; ec.push(c);
    }
    function entre(c) { return [{ x: c.a.bo.x1, y: B - 30 * H }, { x: c.b.bo.x0, y: B - 30 * H }]; }
    var libres = ec.filter(function (c) { return !c.att; }), att = ec.filter(function (c) { return c.att; }), mg = mediane(libres.map(function (c) { return c.g; })), md = mediane(att.map(function (c) { return c.d; })), tenus = att.filter(function (c) { return c.vide < 12; }).length;
    ec.forEach(function (c) { mes(c.b, 'ecart', c.att ? c.d : c.g); mes(c.b, 'vide', c.vide); });
    libres.forEach(function (c) { var t = entre(c); if (c.g > S.loin && (libres.length < 3 || c.g > mg + 55)) mal('loin', c.b, c.g / S.loin, { trace: t, de: t[1], vers: { x: t[0].x + 30 * H, y: t[0].y }, valeur: c.g, vise: vise('ecart', borne(mg, 15, 45)) }); else if (c.g < S.serre && c.g < mg - 16 && !/[tfjr]/.test(L.base(c.a.ch)) && !/[jftwvy]/.test(L.base(c.b.ch))) mal('serre', c.b, c.g / S.serre, { trace: [{ x: t[1].x, y: B - 80 * H }, { x: t[1].x, y: B - 10 * H }], de: { x: c.b.bo.x0, y: B - 50 * H }, vers: { x: c.a.bo.x1 + 26 * H, y: B - 50 * H }, valeur: c.g, vise: vise('ecart', borne(mg, 15, 45)) }); });
    att.forEach(function (c) {
      var t = entre(c); if (c.d > S.loinLie && c.d > md + 60) mal('loin', c.b, c.d / S.loinLie, { trace: t, de: t[1], vers: { x: t[0].x + 30 * H, y: t[0].y }, valeur: c.d, vise: vise('ecart', borne(md, 0, 30)) }); else if (c.d < S.serreLie && c.d < md - 30) mal('serre', c.b, c.d / S.serreLie, { trace: t, de: { x: c.b.bo.x0, y: B - 50 * H }, vers: { x: c.b.bo.x0 - c.d * H, y: B - 50 * H }, valeur: c.d, vise: vise('ecart', borne(md, 0, 30)) });
      if (c.fil && c.vide > S.liaison && c.d < S.loinLie && tenus >= 2 && tenus >= 0.6 * (att.length - 1) && c.de) mal('liaison', c.b, c.vide / S.liaison, { trace: [c.de, c.vers], de: c.de, vers: c.vers, valeur: c.vide, vise: vise('vide', 0) });
    });
    if (sure && libres.length > 2 && libres.every(function (c) { return c.g > 6 && c.g < 60; })) bon('espace', null, 2.1, 'Tes lettres sont bien espacées.', 'Bravo, bien espacé !'); if (sure && att.length > 2 && att.every(function (c) { return c.lie; })) bon('fil', null, 2.7, 'Toutes tes lettres se tiennent la main.', 'Bravo, tout est relié !');
    if (sure && vus.length > 2 && vus.every(function (x) { var m = M[x.rang]; return !m || m.ligne === undefined || Math.abs(m.ligne) < 12; }) && vus.filter(function (x) { return M[x.rang] && M[x.rang].ligne !== undefined; }).length > 2) bon('ligne', null, 2.3, 'Tes lettres sont bien posées sur la ligne.', 'Bravo, bien sur la ligne !');

    // 3. les marques : à leur place, au-dessus de leur lettre
    var k0 = D.r0.k, d0 = D.r0.d, par = {}; D.M.attendues.forEach(function (a) { if (a.o && a.m !== 'cedille') (par[a.i + a.m] = par[a.i + a.m] || []).push(a); });
    Object.keys(par).forEach(function (k) {
      var A = par[k], x = l.filter(function (y) { return y.rang === A[0].i; })[0], m = A[0].m; if (!x || !x.ok) return; var mod = marques(x.ch, x.x); if (!mod.length) return; var bs = etendue(A.reduce(function (s, a) { return s.concat(a.o.t); }, [])), w = { x: (bs.x0 + bs.x1) / 2 * k0, y: (bs.y0 + bs.y1) / 2 * k0 + d0 };
      if (m === 'barre') { if (L.base(x.ch) !== 't') return; var y = (w.y - P.rr.d) / P.rr.k, tige = x.encre.reduce(function (a, p) { return Math.abs(p.y - y) < Math.abs(a.y - y) ? p : a; }), t0 = brut(tige).x, tr0 = A[0].o.t.map(function (p) { return { x: p.x * k0, y: p.y * k0 + d0 }; }), u = Math.max(bs.x0 * k0 - t0, t0 - bs.x1 * k0) / P.rr.k / H; mes(x, 'barre', Math.max(0, u)); if (u > S.barre) { def.push(dis({ code: 'barre', ch: x.ch, rang: x.rang, poids: POIDS.accent, trace: tr0, de: w, vers: { x: t0, y: w.y }, valeur: u, vise: vise('barre', 0) })); } return; }
      // l'accent du haut n'est pas dans tous les modèles à la même place : on le compare à la lettre elle-même
      var mm = etendue(mod.filter(function (t) { return etendue([].concat(t)).y1 < -96; }).reduce(function (s, t) { return s.concat(t); }, [])); if (mm.x0 > 1e8) return; var cible = brut(x.placer({ x: (mm.x0 + mm.x1) / 2, y: (mm.y0 + mm.y1) / 2 })), ecart = (w.x - cible.x + (P.rr.p || 0) * (w.y - cible.y)) / P.rr.k / H; mes(x, 'accent', Math.abs(ecart));
      if (Math.abs(ecart) > S.accent) def.push(dis({ code: 'accent', ch: x.ch, rang: x.rang, marque: MARQUES[m], signe: ecart, poids: POIDS.accent + borne(Math.abs(ecart) / S.accent - 1, 0, 1), trace: A.reduce(function (s, a) { return s.concat(a.o.t); }, []).map(function (p) { return { x: p.x * k0, y: p.y * k0 + d0 }; }), de: w, vers: { x: cible.x, y: w.y }, valeur: ecart, vise: vise('accent', 0) }));
      else if (Math.abs(ecart) < 16 && m !== 'point') bon('accent', x, 2.8, Maj(MARQUES[m]) + ' ' + du(x.ch) + (m === 'trema' ? ' sont' : ' est') + ' juste à sa place.'.replace('sa', m === 'trema' ? 'leur' : 'sa'), 'Bravo pour l’accent !');
    });

    // 4. ce que le juge a déjà vu : le sens, l'ordre, la taille de tout le mot
    var c = v.conseil, y = c && l.filter(function (z) { return z.rang === c.rang; })[0];
    // une lettre à l'envers dérange toute la lecture : le juge se trompe parfois de lettre. On repose donc l'encre de chacune sur les gestes à l'envers, et l'on n'en parle que si c'est net
    function envers(x, i, j) {
      if (j - i < 9) return false; var seg = Q.slice(i, j + 1); seg[0] = Object.assign({}, seg[0], { d0: true }); var A = monde.Juge.essais.aligne(seg, [x.ch], true), z = A && A.R[0]; if (!z || z.a < 0 || z.v.v.mal !== 'sens') return false; var N = monde.Juge.essais.mesure(z, seg); if (N.note > 0.35 || N.vu < 0.7) return false;
      var A2 = monde.Juge.essais.aligne(seg, [x.ch]), z2 = A2 && A2.R[0]; if (z2 && z2.a >= 0 && z2.v.v.mal !== 'sens' && monde.Juge.essais.mesure(z2, seg).note < N.note + 0.8) return false;      // le bon geste y ressemble presque autant : on se tait
      x.r.a0 = i; x.r.b = j; poseBoite(x, P); if (!x.ok) return false; var q = x.encre, h = q.length >> 1; mal('sens', x, 2, { trace: q, de: q[h], vers: q[Math.max(0, h - 4)], vise: vise('sens', 0), valeur: N.note }); return true;
    }
    if (!sure || c && c.code === 'sens') l.forEach(function (x, k) {
      if (!dansMot(x.ch) || def.some(function (d) { return d.code === 'sens'; })) return; var av = l[k - 1], ap = l[k + 1], i = x.r.a, j = x.r.b;
      if (i >= 0) { if (!(x.r.note > 0.7) && !(c && c.code === 'sens' && c.rang === x.rang)) return; while (i > 0 && !Q[i].d0 && !(av && av.r.b >= i - 1)) i--; while (j < Q.length - 1 && !Q[j + 1].d0 && !(ap && ap.r.a >= 0 && ap.r.a <= j + 1)) j++; envers(x, i, j); return; }
      // une lettre que le juge n'a pas trouvée : son encre a été prêtée à la suivante
      if (av && av.r.a < 0 || !ap || ap.r.a < 0) return; i = av ? av.r.b + 1 : 0; while (i < Q.length && !Q[i].d0) i++; for (j = i + 1; j <= ap.r.b; j++) if ((j === Q.length - 1 || Q[j + 1].d0) && envers(x, i, j)) return;
    });
    if (c && c.code === 'ordre' && y && y.ok && !def.length) mal('ordre', y, 1, { trace: y.encre.slice(0, 5), de: y.encre[1], vers: y.placer(y.P[0]), valeur: 1 });
    if (sure && !def.length && P.rr.k * H < 0.44) mal('petit', null, 1, { valeur: P.rr.k * H }); else if (sure && !def.length && P.rr.k * H > 1.9) mal('grand', null, 1, { valeur: P.rr.k * H });

    // une lettre trop grande est aussi trop haute, trop serrée… : on ne dit que la cause
    if (def.some(function (d) { return d.code === 'sens'; })) def = def.filter(function (d) { return d.code === 'sens' || !def.some(function (e) { return e.code === 'sens' && Math.abs(e.rang - d.rang) < 2; }); });      // une lettre à l'envers dérange aussi la mesure de ses voisines
    def = def.filter(function (d) { function a(c) { return def.some(function (e) { return e !== d && e.code === c && e.rang === d.rang; }); } if (d.code === 'taille') return !a('bas') && !a('ligne') && !a('sens'); if (d.code === 'bas') return !a('ligne'); if (d.code === 'serre') return !a('pente') && !a('taille') && !def.some(function (e) { return e.code === 'pente' && e.rang === d.rang - 1; }); if (d.code === 'accent') return !a('pente'); if (d.code === 'pente') return !a('sens') && !a('ouvert') && !a('ligne'); if (d.code === 'ouvert' || d.code === 'maigre') return !a('sens') && !a('loin'); if (d.code === 'haut') return !def.some(function (e) { return e.code === 'bas'; }); return true; });
    def.sort(function (a, b) { return b.poids - a.poids; }); var mauvais = {}; def.forEach(function (d) { mauvais[d.rang] = 1; if (d.rang < 0 || d.code === 'ligne') mauvais.ligne = 1; });
    bien = bien.filter(function (b) { return b.rang >= 0 ? !mauvais[b.rang] : !def.some(function (d) { return { ligne: /ligne|haut|jambe/, pente: /pente/, espace: /loin|serre/, fil: /liaison/ }[b.code].test(d.code); }); }).sort(function (a, b) { return b.poids - a.poids; });
    var R = { sait: true, verdict: v, defauts: def, bien: bien, mesures: M, lettres: l.filter(function (x) { return x.ok; }).map(function (x) { return { ch: x.ch, rang: x.rang, style: x.x.v.s, modele: modeleDe(x, P, l), geste: modeleDe(x, P, [x]), encre: morceaux(x, P).map(function (g) { return g.map(brut); }), marques: D.M.attendues.filter(function (a) { return a.i === x.rang && a.o; }).map(function (a) { return a.o.t.map(function (p) { return { x: p.x * k0, y: p.y * k0 + d0 }; }); }) }; }), suit: suit(vus, P, def), taille: P.rr.k * H, ligne: brut({ x: 0, y: B }).y };
    return phrase(R, v);
  }
  function pente(x, Q) {      // de combien la lettre penche, une fois sa largeur ajustée
    var n = x.p.length, mx = 0, my = 0, mq = 0, xx = 0, yy = 0, xy = 0, xq = 0, yq = 0; x.p.forEach(function (p) { var P = x.P[p[1]]; mx += P.x; my += P.y; mq += Q[p[0]].x; }); mx /= n; my /= n; mq /= n;
    x.p.forEach(function (p) { var P = x.P[p[1]], a = P.x - mx, b = P.y - my, c = Q[p[0]].x - mq; xx += a * a; yy += b * b; xy += a * b; xq += a * c; yq += b * c; }); xx += 200 * n; var d = xx * yy - xy * xy; return d > 1 ? (yq * xx - xq * xy + 0 * n) / d : 0;
  }
  function phrase(R, v) {
    var d = R.defauts[0], b = d && d.ch && R.bien.filter(function (x) { return x.ch !== d.ch; })[0] || R.bien[0], ok = v.avis === 'bien' || v.avis === 'presque'; if (b !== R.bien[0]) R.bien = [b].concat(R.bien.filter(function (x) { return x !== b; }));      /* on félicite une autre lettre que celle qu'on reprend */ R.debut = b ? b.texte : ok ? 'On te lit bien.' : ''; R.phrase = (R.debut + ' ' + (d ? d.texte : '')).trim(); R.court = d ? d.court : b ? b.court : ok ? 'C’est très bien !' : ''; return R;
  }
  function morceaux(x, P) { var g = [], c = null, i; for (i = x.i0; i <= x.i1; i++) { if (!c || P.Q[i].d0) { c = []; g.push(c); } c.push(P.Q[i]); } return g; }
  function modeleDe(x, P, l) {      // les traits du modèle, posés ; dans un mot attaché, le fil continue jusqu'à la lettre suivante
    var v = x.x.v, e = v.e || 0, deb = x.r.a < x.r.a0 && !l.some(function (y) { return y.ok && y.rang === x.rang - 1 && y.x.v.s === 'lie'; }) ? 0 : e, t = v.t.map(function (p, i) { return (i ? p : p.slice(deb)).map(x.placer); }), s = l.filter(function (y) { return y.ok && y.rang === x.rang + 1; })[0];
    if (v.s === 'lie' && s && s.x.v.s === 'lie' && dansMot(x.ch)) { var f = v.t[v.t.length - 1], n = f.length, a = x.placer(f[n - 1]), a1 = x.placer(f[n - 3] || f[0]), u = s.x.v.t[0], ue = s.x.v.e || 0, b = s.placer(u[ue]), b1 = s.placer(u[ue + 2] || u[ue]), da = Math.hypot(a.x - a1.x, a.y - a1.y) || 1, db = Math.hypot(b1.x - b.x, b1.y - b.y) || 1; if (b.x > a.x - 10) t[t.length - 1] = t[t.length - 1].concat(C.lien(a, { x: (a.x - a1.x) / da, y: (a.y - a1.y) / da }, b, { x: (b1.x - b.x) / db, y: (b1.y - b.y) / db }).slice(1)); }
    return t.concat(marques(x.ch, x.x).map(function (m) { return m.map(x.placer); })).map(function (p) { return p.map(P.brut); });
  }
  // l'encre qui suit le modèle : elle s'illumine ; ailleurs elle reste comme elle est, sans reproche
  function suit(vus, P, def) {
    var o = []; vus.forEach(function (x) {
      var t = x.x.v.t.map(function (p) { return p.filter(function (_, i) { return i % 3 === 0 || i === p.length - 1; }).map(x.placer); }), tol = S.suit * P.H, g = null, i; for (i = x.i0; i <= x.i1; i++) { var q = P.Q[i], b = P.brut(q); if (q.d0) g = null; var ok = t.some(function (p) { return auTrait(q, p).d < tol; }) && !def.some(function (d) { return d.rang === x.rang && /ouvert|haut|jambe|ligne|bas/.test(d.code) && d.trace.some(function (p) { return Math.hypot(p.x - b.x, p.y - b.y) < 9 * P.rr.k; }); }); if (!ok) { g = null; continue; } if (!g) { g = []; o.push(g); } g.push(b); }
    }); return o.filter(function (g) { return g.length > 1; });
  }

  // ---------- la calligraphie : une aide, seulement si l'enfant la demande ----------
  // tr : les traits avec leur épaisseur, [[x, y, e, …], …]. Les pleins et les déliés du modèle viennent de la plume choisie (encre.js).
  var BEC = -40 * Math.PI / 180;
  function gras(plume, u, v) { return plume === 'large' ? Math.abs(u * Math.sin(BEC) - v * Math.cos(BEC)) : borne((0.8 + 0.8 * v) / 1.6, 0, 1); }      // 0 : un délié ; 1 : un plein
  DIT.plein = function (d) { return d.large ? ['le modèle est plus gros : fais glisser le bec dans son sens.', 'plus gros, ici.'] : ['c’est un plein : appuie en descendant.', 'appuie, ici.']; };
  DIT.delie = function (d) { return d.large ? ['le modèle est plus fin : fais glisser le bec dans son sens.', 'plus fin, ici.'] : ['c’est un délié : allège ta main en remontant.', 'tout léger, ici.']; };
  POIDS.plein = 6; POIDS.delie = 5.9; S.gras = 0.44;
  // d'où viennent les pleins et les déliés du modèle posé sur l'encre
  var REGLE = { pointue: ['Regarde : gros quand la plume descend, fin quand elle remonte.', 'Tu descends : gros. Tu remontes : fin.'], large: ['Regarde : le bec glisse en travers, c’est gros ; sur sa tranche, c’est fin.', 'En travers : gros. Sur la tranche : fin.'] }; REGLE.plume = REGLE.pointue;
  function calligraphie(tr, txt, o) {
    o = o || {}; var pts = tr.map(function (t) { var r = [], i; for (i = 0; i < t.length; i += 3) r.push({ x: t[i], y: t[i + 1], e: t[i + 2] }); return r; }), v = o.verdict && o.verdict.detail ? o.verdict : monde.Juge.mot(pts, txt, { langue: o.langue, detail: true }), R = regarde(pts, txt, { verdict: v });
    // une lettre inventée, ou qu'on ne reconnait pas : elle a le droit d'exister, on ne la compare à rien
    if (!R.sait || v.avis !== 'bien' && v.avis !== 'presque') { R.sait = false; R.defauts = []; R.lettres = []; R.suit = []; R.phrase = 'Cette lettre est à toi : je ne la compare pas au modèle.'; R.court = 'C’est ta lettre à toi !'; return R; }
    var plume = o.plume || 'plume', D = v.detail, n = 0, juste = 0; R.defauts = R.defauts.filter(function (d) { return /^(pente|taille|loin|serre|ligne|haut|bas|jambe|ouvert|maigre)$/.test(d.code); }); R.bien = R.bien.filter(function (b) { return b.code !== 'fil'; });
    if (plume !== 'feutre' && plume !== 'pinceau') D.R.forEach(function (l) {
      if (!l.v || l.a < 0 || !dansMot(l.ch)) return; var g = [], pire = null; l.paires.forEach(function (p) { var q = D.Q[p[0]], m = l.v.p[p[1]]; if (!(q.u || q.v) || !(m.u || m.v)) { g.push(null); return; } var b = { x: (q.x - (D.rr.p || 0) * q.y) * D.rr.k, y: q.y * D.rr.k + D.rr.d }, e; if (plume === 'large') e = gras(plume, q.u, q.v); else { var z = proche(b, pts, q.u, q.v); if (!z) { g.push(null); return; } e = plume === 'plume' ? borne((z.e - 0.5) / 0.85, 0, 1) : borne((z.e - 0.25) / 1.4, 0, 1); } g.push({ b: b, d: gras(plume, m.u, m.v) - e, m: gras(plume, m.u, m.v), sur: plume === 'large' || (m.v > 0.7 && q.v > 0.6 ? 1 : m.v < -0.45 && q.v < -0.4 ? -1 : 0) }); });
      for (var i = 0; i + 6 <= g.length; i++) { var w = g.slice(i, i + 6); if (w.some(function (x) { return !x || !x.sur || x.sur !== w[0].sur; })) continue; var d = w.slice(2).reduce(function (a, x) { return a + x.d; }, 0) / 4;      /* on ne juge que là où le modèle ET la main descendent (ou montent) franchement ; les deux premiers points : la plume a le temps de s'ouvrir */ n++; if (Math.abs(d) < 0.25) juste++; if (Math.abs(d) > S.gras && (!pire || Math.abs(d) > Math.abs(pire.d))) pire = { d: d, w: w }; }
      if (pire) R.defauts.push(dis({ code: pire.d > 0 ? 'plein' : 'delie', ch: l.ch, rang: l.i, large: plume === 'large', poids: POIDS[pire.d > 0 ? 'plein' : 'delie'] + borne(Math.abs(pire.d) / S.gras - 1, 0, 1), trace: pire.w.map(function (x) { return x.b; }), de: null, vers: null, valeur: pire.d, vise: null }));
    });
    if (n > 8 && juste > 0.86 * n && !R.defauts.some(function (d) { return /plein|delie/.test(d.code); })) R.bien.unshift({ code: 'gras', ch: '', rang: -1, poids: 6, texte: 'Tes pleins et tes déliés sont à leur place.', court: 'Bravo : gros, fin, gros, fin !' });
    R.defauts.sort(function (a, b) { return b.poids - a.poids; }); R.aide = true; phrase(R, v); if (R.debut === 'On te lit bien.') R.debut = 'Elle est belle, ta page.'; var d0 = R.defauts[0]; var regle = REGLE[plume]; R.phrase = (R.debut + ' ' + (d0 ? 'Si tu veux aller plus loin : i' + d0.texte.slice(1) : regle ? regle[0] : '')).trim(); if (!d0 && regle && !(R.bien[0] && R.bien[0].code === 'gras')) R.court = regle[1]; return R;
  }
  function proche(b, pts, u, v) {      // le point d'encre le plus près, sur un bout de trait qui va dans le même sens (une descente repassée sur une montée ne compte pas pour elle)
    var m = null, d = 900; pts.forEach(function (t) { t.forEach(function (p, i) { var e = (p.x - b.x) * (p.x - b.x) + (p.y - b.y) * (p.y - b.y); if (e >= d) return; var a = t[Math.max(0, i - 2)], c = t[Math.min(t.length - 1, i + 2)], l = Math.hypot(c.x - a.x, c.y - a.y) || 1; if (((c.x - a.x) * u + (c.y - a.y) * v) / l < 0.6) return; d = e; m = p; }); }); return m;
  }

  // ---------- le chinois : le caractère entier, une fois tous ses traits acceptés (sens et ordre sont vérifiés par chinois.js) ----------
  // g : { med: [[[x, y], …], …] } dans le carré de 1024 ; tr : les traits de l'enfant, dans le même carré.
  var Z = { petit: 0.7, centre: 118, court: 0.62, long: 1.55, serre: 0.42, crochet: 38, place: 125 };
  DIT.zpetit = function () { return ['ton caractère est petit : remplis le carré.', 'plus grand, remplis le carré !']; };
  DIT.zcentre = function (d) { return ['ton caractère est trop ' + d.cote + ' : garde-le au milieu du carré.', 'au milieu du carré.']; };
  DIT.zcourt = function () { return ['ce trait est trop court à côté des autres.', 'ce trait, plus long.']; };
  DIT.zlong = function () { return ['ce trait est trop long à côté des autres.', 'ce trait, plus court.']; };
  DIT.zserre = function () { return ['ces deux traits sont trop serrés : laisse de l’air.', 'laisse de l’air entre les deux.']; };
  DIT.zcrochet = function () { return ['il manque le petit crochet, au bout du trait.', 'fais le petit crochet, au bout.']; };
  DIT.zplace = function (d) { return ['ce trait est trop ' + d.cote + '.', 'regarde où va ce trait.']; };
  function chinois(tr, g) {
    var N = 24, def = [], bien = [], T = monde.TraitsChinois, U = tr.map(function (t) { return T.reech(t.map(function (p) { return Array.isArray(p) ? p : [p.x, p.y]; }), N); }), M = g.med.map(function (m) { return T.reech(m, N); }); if (U.length !== M.length) return { sait: false, lettres: [], suit: [], defauts: [], bien: [], phrase: '', court: '' };
    function pt(p) { return { x: p[0], y: p[1] }; } function lg(p) { return T.longueur(p); } function moy(l) { var x = 0, y = 0; l.forEach(function (p) { x += p[0]; y += p[1]; }); return [x / l.length, y / l.length]; }
    var tu = [].concat.apply([], U), tm = [].concat.apply([], M), cu = moy(tu), cm = moy(tm), a = 0, b = 0; tm.forEach(function (p, i) { a += (p[0] - cm[0]) * (tu[i][0] - cu[0]) + (p[1] - cm[1]) * (tu[i][1] - cu[1]); b += (p[0] - cm[0]) * (p[0] - cm[0]) + (p[1] - cm[1]) * (p[1] - cm[1]); }); var k = borne(a / b, 0.5, 1.5);
    function pose(p) { return [cu[0] + (p[0] - cm[0]) * k, cu[1] + (p[1] - cm[1]) * k]; } var P = M.map(function (m) { return m.map(pose); });
    function mal(code, i, poids, trace, de, vers, plus) { var d = Object.assign({ code: code, ch: '', rang: i, poids: poids, trace: trace.map(pt), de: de && pt(de), vers: vers && pt(vers) }, plus); def.push(dis(d)); }
    function cote(dx, dy) { return Math.abs(dx) > Math.abs(dy) ? dx > 0 ? 'à droite' : 'à gauche' : dy > 0 ? 'bas' : 'haut'; }
    var bu = etendue(tu.map(pt)), bm = etendue(tm.map(pt)), dx = (bu.x0 + bu.x1 - bm.x0 - bm.x1) / 2, dy = (bu.y0 + bu.y1 - bm.y0 - bm.y1) / 2, taille = Math.max(bu.x1 - bu.x0, bu.y1 - bu.y0) / Math.max(1, Math.max(bm.x1 - bm.x0, bm.y1 - bm.y0)), c = [(bu.x0 + bu.x1) / 2, (bu.y0 + bu.y1) / 2];
    if (taille < Z.petit) mal('zpetit', -1, 5, [[bu.x0, bu.y0], [bu.x1, bu.y0], [bu.x1, bu.y1], [bu.x0, bu.y1], [bu.x0, bu.y0]], [bu.x1, bu.y1], [bu.x1 + 130, bu.y1 + 130], { valeur: taille });
    else if (Math.hypot(dx, dy) > Z.centre) mal('zcentre', -1, 4.5, [[bu.x0, bu.y0], [bu.x1, bu.y0], [bu.x1, bu.y1], [bu.x0, bu.y1], [bu.x0, bu.y0]], c, [c[0] - dx, c[1] - dy], { valeur: Math.hypot(dx, dy), cote: cote(dx, dy) });
    else if (Math.hypot(dx, dy) < 42 && taille > 0.86 && taille < 1.15) bien.push({ code: 'zcentre', rang: -1, ch: '', poids: 3, texte: 'Ton caractère est bien au milieu du carré.', court: 'Bravo, bien au milieu !' });
    var ru = U.map(function (u, i) { return tendue(u) / Math.max(1, tendue(M[i])) / k; }), rm = mediane(ru), droit = U.length > 1;
    U.forEach(function (u, i) {
      var lm = lg(M[i]), h = crochet(M[i]); if (h && lm > 200) { var vu = virage(u); if (vu < Z.crochet) { mal('zcrochet', i, 6, u.slice(N - 5), u[N - 1], [u[N - 1][0] + (M[i][N - 1][0] - h.p[0]) * k * 1.3, u[N - 1][1] + (M[i][N - 1][1] - h.p[1]) * k * 1.3], { valeur: vu }); return; } if (vu > 60) bien.push({ code: 'zcrochet', rang: i, ch: '', poids: 4, texte: 'Ton petit crochet est là, au bout du trait.', court: 'Bravo pour le crochet !' }); }
      if (droit && tendue(M[i]) > 230) { var r = ru[i] / rm; if (r < Z.court || r > Z.long) { var e = u[N - 1], f = P[i][N - 1], dir = [u[N - 1][0] - u[N - 5][0], u[N - 1][1] - u[N - 5][1]], q = Math.hypot(dir[0], dir[1]) || 1, s = (r < 1 ? 1 : -1) * 130; void f; mal(r < 1 ? 'zcourt' : 'zlong', i, 5 + (r < 1 ? borne(Z.court / r - 1, 0, 1) : borne(r / Z.long - 1, 0, 1)), u, e, [e[0] + dir[0] / q * s, e[1] + dir[1] / q * s], { valeur: r }); return; } }
      var cu1 = moy(u), cp = moy(P[i]), ex = cu1[0] - cp[0], ey = cu1[1] - cp[1]; if (Math.hypot(ex, ey) > Z.place) mal('zplace', i, 3.5, u, cu1, cp, { valeur: Math.hypot(ex, ey), cote: cote(ex, ey) });
    });
    for (var i = 0; i < U.length; i++) for (var j = i + 1; j < U.length; j++) { var e = ecartement(M[i], M[j]); if (!e || e < 100 || e > 430) continue; var f = ecartement(U[i], U[j], 1); if (f !== null && f / k / e < Z.serre) { var A = moy(U[i]), B = moy(U[j]), w = [B[0] - A[0], B[1] - A[1]], l = Math.hypot(w[0], w[1]) || 1, w0 = moy(M[j]), w1 = moy(M[i]), l0 = [w0[0] - w1[0], w0[1] - w1[1]], n0 = Math.hypot(l0[0], l0[1]) || 1; void w; void l; mal('zserre', j, 5.5, U[j], B, [B[0] + l0[0] / n0 * 120, B[1] + l0[1] / n0 * 120], { avec: i, valeur: f / k / e }); } }
    if (droit && ru.every(function (r) { return r / rm > 0.8 && r / rm < 1.25; })) bien.push({ code: 'zlongueurs', rang: -1, ch: '', poids: 2.8, texte: 'Tes traits ont les bonnes longueurs.', court: 'Bravo, les bonnes longueurs !' }); bien.push({ code: 'zordre', rang: -1, ch: '', poids: 1, texte: 'Tous les traits, dans l’ordre.', court: 'Bravo, dans le bon ordre !' });
    // deux traits serrés : on ne redit pas que l'un d'eux est mal placé
    def = def.filter(function (d) { return d.code !== 'zplace' || !def.some(function (e) { return e !== d && e.code !== 'zplace'; }); }).sort(function (a, b) { return b.poids - a.poids; }); bien = bien.filter(function (b) { return !(b.code === 'zlongueurs' && def.some(function (d) { return /court|long/.test(d.code); }) || b.code === 'zcentre' && def.some(function (d) { return /centre|petit/.test(d.code); })); }).sort(function (a, b) { return b.poids - a.poids; });
    var R = { sait: true, zh: true, defauts: def, bien: bien, mesures: {}, lettres: P.map(function (p, i) { return { ch: '', rang: i, style: 'zh', contour: g.traits && g.traits[i], modele: [p.map(pt)], encre: [U[i].map(pt)] }; }), suit: [], echelle: { k: k, x: cu[0] - cm[0] * k, y: cu[1] - cm[1] * k } };
    U.forEach(function (u, i) { var g = null, m = P[i].map(pt), marque = def.some(function (d) { return d.rang === i && d.code !== 'zcrochet'; }); u.forEach(function (p, j) { var q = pt(p), ok = !marque && auTrait(q, m).d < 52 && !(j > N - 6 && def.some(function (d) { return d.rang === i; })); if (!ok) { g = null; return; } if (!g) { g = []; R.suit.push(g); } g.push(q); }); }); R.suit = R.suit.filter(function (g) { return g.length > 1; });
    return phrase(R, { avis: 'bien' });
  }
  function tendue(p) { var b = etendue(p.map(function (q) { return { x: q[0], y: q[1] }; })); return Math.hypot(b.x1 - b.x0, b.y1 - b.y0); }
  // un crochet : au bout du trait, un tout petit retour bien marqué, qui remonte (le coin d'une boîte 口, qui redescend, n'en est pas un)
  function crochet(m) { var n = m.length, l = monde.TraitsChinois.longueur(m), i, best = null; for (i = Math.floor(n * 0.62); i < n - 1; i++) { var a = m[Math.max(0, i - 5)], b = m[i], c = m[n - 1], v = angle(a, b, c), q = Math.hypot(c[0] - b[0], c[1] - b[1]); if (v > 75 && q > 45 && c[1] - b[1] < -24 && !(c[0] > b[0] && b[1] - c[1] < 0.9 * (c[0] - b[0])) && q < 0.34 * l && (!best || v > best.v)) best = { v: v, p: b }; } return best; }
  function angle(a, b, c) { var u = Math.atan2(b[1] - a[1], b[0] - a[0]), v = Math.atan2(c[1] - b[1], c[0] - b[0]), d = Math.abs(u - v) * 180 / Math.PI; return d > 180 ? 360 - d : d; }
  function virage(u) { var n = u.length, m = 0, i; for (i = Math.floor(n * 0.5); i < n - 1; i++) m = Math.max(m, angle(u[Math.max(0, i - 4)], u[i], u[n - 1])); return m; }
  // l'écart entre deux traits à peu près parallèles et face à face ; null s'ils ne le sont pas
  function ecartement(a, b, force) {
    var n = a.length, u = [a[n - 1][0] - a[0][0], a[n - 1][1] - a[0][1]], v = [b[n - 1][0] - b[0][0], b[n - 1][1] - b[0][1]], lu = Math.hypot(u[0], u[1]), lv = Math.hypot(v[0], v[1]), L = monde.TraitsChinois.longueur; if (lu < 150 || lv < 150) return null; var cos = (u[0] * v[0] + u[1] * v[1]) / lu / lv;
    if (!force && (cos < 0.93 || L(a) > 1.12 * lu || L(b) > 1.12 * lv)) return null; if (force && cos < 0.75) return null; var ca = [(a[0][0] + a[n - 1][0]) / 2, (a[0][1] + a[n - 1][1]) / 2], cb = [(b[0][0] + b[n - 1][0]) / 2, (b[0][1] + b[n - 1][1]) / 2], w = [cb[0] - ca[0], cb[1] - ca[1]], along = Math.abs((w[0] * u[0] + w[1] * u[1]) / lu), across = Math.abs((w[0] * u[1] - w[1] * u[0]) / lu); if (!force && along > 0.45 * Math.max(lu, lv)) return null; return across;
  }

  // ---------- l'avant et l'après : seulement ce que la mesure permet de dire ----------
  var MIEUX = { ouvert: 'Mieux fermé qu’avant !', boucle: 'Une boucle plus ouverte qu’avant !', haut: 'Plus haut qu’avant !', ligne: 'Mieux posé qu’avant !', sommet: 'À la bonne hauteur, maintenant !', jambe: 'Plus bas qu’avant : c’est ça !', corps: 'La bonne taille, maintenant !', incline: 'Mieux penché qu’avant !', ecart: 'Un meilleur espace qu’avant !', vide: 'Les deux lettres se tiennent !', accent: 'L’accent est mieux placé !', barre: 'La barre est mieux placée !', sens: 'Dans le bon sens, maintenant !' };
  var PETIT = { ouvert: 9, boucle: 0.12, haut: 12, ligne: 9, sommet: 10, jambe: 12, corps: 9, incline: 0.09, ecart: 12, vide: 8, accent: 10, barre: 4, sens: 0.5 };      // en dessous, la différence n'est pas une vraie différence
  // avant : le défaut (avec sa mesure visée) et les mesures du mot ; apres : le regard sur la lettre refaite seule. rend { mieux, texte }
  function compare(d, avant, apres) {
    var w = d && d.vise, r = d && /^(loin|serre|liaison)$/.test(d.code) ? 1 : 0; if (!w || !apres || !apres.sait) return { mieux: false, texte: '' }; var a = (avant.mesures[d.rang] || {}), b = apres.mesures[r] || {}, x = a[w.cle], y = b[w.cle];
    if (w.cle === 'sens') { x = 1; y = apres.verdict.conseil && apres.verdict.conseil.code === 'sens' ? 1 : 0; if (apres.verdict.avis !== 'bien' && apres.verdict.avis !== 'presque') y = 1; } if (x === undefined || y === undefined) return { mieux: false, texte: '' };
    var plus = /^(haut|jambe)$/.test(w.cle), ea = Math.abs(plus ? Math.max(0, w.but - x) : x - w.but), eb = Math.abs(plus ? Math.max(0, w.but - y) : y - w.but), t = MIEUX[w.cle];
    if (!(eb < ea * 0.7 && ea - eb > PETIT[w.cle])) return { mieux: false, texte: '' }; if (w.cle === 'ouvert' && b.rond > a.rond + 0.06) t = 'Plus rond qu’avant, et mieux fermé !'; if (fem(d.ch)) t = t.replace('posé', 'posée').replace('penché', 'penchée'); return { mieux: true, texte: t };
  }

  monde.Maitre = { regarde: regarde, calligraphie: calligraphie, chinois: chinois, compare: compare, S: S, Z: Z, DIT: DIT, outils: { dis: dis, phrase: phrase, mediane: mediane, tendue: tendue }, essais: { pose: pose, traits: traits, marques: marques, etendue: etendue, auTrait: auTrait, crochet: crochet } };
})();
