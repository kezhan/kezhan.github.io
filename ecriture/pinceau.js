// Le pinceau libre : l'enfant écrit tout le caractère d'un seul élan, sans qu'on l'arrête, puis il demande « Regarde avec moi ».
// On retrouve d'abord quel trait est lequel (l'ordre et le sens sont libres), puis on regarde l'ordre, le sens, la place, l'équilibre et l'épaisseur.
//
//   Maitre.pinceau(traits, geometrie, { gros })  ->  la même chose que Maitre.chinois, et en plus rangs : pour chaque trait du modèle, le numéro du trait
//     de l'enfant (-1 s'il manque) ; juste : tous les traits, dans l'ordre et dans le bon sens (c'est ce qui compte pour les points)
//   traits : [[x, y, e, …], …] dans le carré de 1024, e : l'épaisseur gardée par encre.js ; gros : la grosseur de la plume, dans le même carré
//   geometrie : { med, traits } les médianes (y vers le bas) et les contours (le tracé d'origine) : le contour dit l'épaisseur du modèle
//
// LA RÈGLE est celle de maitre.js : au moindre doute, il se tait. L'épaisseur d'un trait ne se compare qu'à lui-même (son début et sa fin contre son
// milieu) : une petite main, un gros doigt ou un stylet dur n'ont jamais tort. Mesuré par « node ecriture/verifier.js » (au pinceau).
(function () {
  'use strict';
  var monde = typeof window === 'undefined' ? globalThis : window, M = monde.Maitre, T = monde.TraitsChinois, O = M.outils, DIT = M.DIT, N = 24;
  // connu : la distance moyenne au modèle, une fois calé, au-delà de laquelle ce n'est pas ce caractère ; les épaisseurs sont des rapports au milieu du trait
  var S = { connu: 98, trait: 200, net: 90, penche: 10, etroit: 0.7, maigre: 0.55, attaque: 0.42, pointe: 1.42, fin: 0.42 };
  var RANG = ['en premier', 'en deuxième', 'en troisième', 'en quatrième', 'en cinquième', 'en sixième', 'en septième', 'en huitième', 'en neuvième', 'en dixième'];
  DIT.zmanque = function () { return ['il manque un trait. Regarde où il va.', 'il manque un trait.']; };
  DIT.zsens = function () { return ['ce trait se trace dans l’autre sens : suis la flèche.', 'dans l’autre sens.']; };
  DIT.zrang = function (d) { return ['ce trait vient ' + d.quand + '. À l’école, en Chine, c’est l’ordre qu’on apprend.', 'ce trait vient ' + d.quand + '.']; };
  DIT.zpenche = function (d) { return ['ton caractère penche ' + (d.signe > 0 ? 'à droite' : 'à gauche') + ' : redresse-le.', 'tout droit, ton caractère.']; };
  DIT.zetroit = function (d) { return d.signe < 0 ? ['ton caractère est tout serré : élargis-le.', 'plus large, ici.'] : ['ton caractère est tout aplati : fais-le plus haut.', 'plus haut, ici.']; };
  DIT.zfin = function () { return ['tes traits sont très fins : va plus lentement, le pinceau s’écrasera.', 'plus gros : va lentement.']; };
  DIT.zattaque = function () { return ['le début du trait est tout fin : pose le pinceau, attends un peu, puis pars.', 'pose bien le pinceau, ici.']; };
  DIT.zcorps = function () { return ['le milieu du trait maigrit : garde la même vitesse.', 'le milieu, plus gros.']; };
  DIT.zpointe = function () { return ['la fin du trait est trop grosse : lève le pinceau peu à peu, en filant.', 'finis en pointe, ici.']; };

  function long(p) { return T.longueur(p); }
  function moyenne(a, b) { var s = 0, i; for (i = 0; i < N; i++) s += Math.hypot(a[i][0] - b[i][0], a[i][1] - b[i][1]); return s / N; }
  function envers(p) { return p.slice().reverse(); }
  // le trait de l'enfant : N points réguliers, et l'épaisseur à chacun
  function lit(t) {
    var p = [], i; for (i = 0; i < t.length; i += 3) p.push([t[i], t[i + 1]]); var u = T.reech(p, N), tot = long(p), l = [0], e = []; for (i = 1; i < p.length; i++) l.push(l[i - 1] + T.dist(p[i - 1], p[i]));
    for (i = 0; i < N; i++) { var s = tot * i / (N - 1), j = 1; while (j < l.length - 1 && l[j] < s) j++; var f = l[j] > l[j - 1] ? (s - l[j - 1]) / (l[j] - l[j - 1]) : 0, a = t[3 * (j - 1) + 2], b = t[3 * j + 2]; e.push(a + ((b === undefined ? a : b) - a) * Math.max(0, Math.min(1, f))); }
    u.e = e; return u;
  }
  // qui est qui : l'affectation la moins chère (méthode hongroise) ; C[i][j], i : les traits de l'enfant, j : ceux du modèle, au moins aussi nombreux
  function associe(C) {
    var n = C.length, m = C[0].length, u = [], v = [], p = [], way = [], i, j; for (i = 0; i <= n; i++) u.push(0); for (j = 0; j <= m; j++) { v.push(0); p.push(0); way.push(0); }
    for (i = 1; i <= n; i++) {
      p[0] = i; var j0 = 0, min = [], vu = []; for (j = 0; j <= m; j++) { min.push(1e9); vu.push(false); }
      do { vu[j0] = true; var i0 = p[j0], d = 1e9, j1 = 0; for (j = 1; j <= m; j++) if (!vu[j]) { var c = C[i0 - 1][j - 1] - u[i0] - v[j]; if (c < min[j]) { min[j] = c; way[j] = j0; } if (min[j] < d) { d = min[j]; j1 = j; } } for (j = 0; j <= m; j++) if (vu[j]) { u[p[j]] += d; v[j] -= d; } else min[j] -= d; j0 = j1; } while (p[j0] !== 0);
      do { var j2 = way[j0]; p[j0] = p[j2]; j0 = j2; } while (j0);
    }
    var a = []; for (j = 1; j <= m; j++) if (p[j]) a[p[j] - 1] = j - 1; return a;
  }
  function boite(l) { return M.essais.etendue([].concat.apply([], l).map(function (p) { return { x: p[0], y: p[1] }; })); }
  function cale(l, c) { return l.map(function (t) { return t.map(function (p) { return [(p[0] - c.x) / c.k, (p[1] - c.y) / c.k]; }); }); }
  function couts(V, mo) { return V.map(function (t) { return mo.map(function (m) { return Math.min(moyenne(t, m), moyenne(envers(t), m)); }); }); }
  // de l'encre au modèle : d'après les boîtes, puis d'après les traits reconnus
  function reconnait(U, mo, sans) {
    var bu = boite(U), bm = boite(mo), tm = Math.max(bm.x1 - bm.x0, bm.y1 - bm.y0) || 1, k = Math.max(0.3, Math.min(1.5, Math.max(bu.x1 - bu.x0, bu.y1 - bu.y0) / tm)), best = null;
    [{ k: 1, x: 0, y: 0 }, { k: k, x: (bu.x0 + bu.x1) / 2 - k * (bm.x0 + bm.x1) / 2, y: (bu.y0 + bu.y1) / 2 - k * (bm.y0 + bm.y1) / 2 }].forEach(function (c) {
      var a, C, tour; for (tour = 0; tour < 3; tour++) {
        C = couts(cale(U, c), mo); if (sans !== undefined) C.forEach(function (l) { l[sans] = 1e5; }); a = associe(C); if (tour === 2) break;
        var x = 0, y = 0, X = 0, Y = 0, n = 0, h = 0, b = 0; a.forEach(function (j, i) { U[i].forEach(function (p) { x += p[0]; y += p[1]; }); mo[j].forEach(function (p) { X += p[0]; Y += p[1]; }); n += N; }); x /= n; y /= n; X /= n; Y /= n;
        var V = cale(U, c); a.forEach(function (j, i) { var t = moyenne(V[i], mo[j]) <= moyenne(envers(V[i]), mo[j]) ? U[i] : envers(U[i]); t.forEach(function (p, q) { h += (p[0] - x) * (mo[j][q][0] - X) + (p[1] - y) * (mo[j][q][1] - Y); b += (mo[j][q][0] - X) * (mo[j][q][0] - X) + (mo[j][q][1] - Y) * (mo[j][q][1] - Y); }); });
        var z = Math.max(0.3, Math.min(1.6, h / Math.max(1, b))); c = { k: z, x: x - z * X, y: y - z * Y };
      }
      var s = 0, pire = 0; a.forEach(function (j, i) { s += C[i][j]; pire = Math.max(pire, C[i][j]); }); if (!best || s < best.somme) best = { a: a, C: C, somme: s, cout: s / a.length, pire: pire, c: c, V: cale(U, c) };
    }); return best;
  }
  function silence(t, c) { return { sait: false, zh: true, juste: false, rangs: [], lettres: [], suit: [], defauts: [], bien: [], phrase: t, court: c }; }
  var INCONNU = ['Ce caractère est à toi : je ne le compare pas au modèle.', 'C’est ton caractère à toi !'];

  function pinceau(tr, g, o) {
    o = o || {}; var gros = o.gros || 22.5, garde = [], U = []; tr.forEach(function (t, i) { var u = lit(t); if (t.length < 6 || long(u) < 24) return; garde.push(i); U.push(u); });      // un doigt seulement posé n'est pas un trait
    var mo = g.med.map(function (m) { return T.reech(m, N); }), n = mo.length; if (!U.length || U.length > n || U.length < n - 1 || n < 2 && U.length < n) return silence(INCONNU[0], INCONNU[1]);
    var q = reconnait(U, mo); if (q.cout > S.connu || q.pire > S.trait) return silence(INCONNU[0], INCONNU[1]);
    var rangs = mo.map(function () { return -1; }); q.a.forEach(function (j, i) { rangs[j] = i; }); var R, def = [], bien = [], c = q.c;
    function pt(p) { return { x: p[0], y: p[1] }; } function monte(p) { return [p[0] * c.k + c.x, p[1] * c.k + c.y]; }
    function mal(code, i, poids, trace, de, vers, plus) { def.push(O.dis(Object.assign({ code: code, ch: '', rang: i, poids: poids, trace: trace.map(pt), de: de && pt(de), vers: vers && pt(vers) }, plus))); }

    // 1. il manque un trait : on ne le dit que si aucune encre n'est à sa place, et si l'on est sûr de savoir lequel
    if (U.length === n - 1) {
      var j0 = rangs.indexOf(-1), pres = mo[j0].filter(function (p) { return q.V.some(function (t) { return M.essais.auTrait(pt(p), t.map(pt)).d < 62; }); }).length / N, autre = 1e9, j; for (j = 0; j < n; j++) if (j !== j0) autre = Math.min(autre, reconnait(U, mo, j).somme);
      if (pres > 0.4 || q.cout > 62 || autre - q.somme < 70) return silence(INCONNU[0], INCONNU[1]); var l0 = mo[j0].map(monte), h = N >> 1;
      mal('zmanque', j0, 9, l0, l0[h - 4], l0[h + 4], { valeur: 1 }); R = { sait: true, zh: true, juste: false, defauts: def, bien: [{ code: 'zordre', rang: -1, ch: '', poids: 1, texte: 'Je reconnais ton caractère.', court: 'Je le reconnais !' }], mesures: {}, suit: [], echelle: c, rangs: rangs.map(function (i) { return i < 0 ? -1 : garde[i]; }), lettres: mo.map(function (m, i) { return { ch: '', rang: i, style: 'zh', contour: g.traits && g.traits[i], modele: [m.map(monte).map(pt)], encre: rangs[i] < 0 ? [] : [U[rangs[i]].map(pt)] }; }) };
      return O.phrase(R, { avis: 'bien' });
    }

    // 2. le sens de chaque trait ; un trait court n'a pas vraiment de sens
    var tourne = {}; mo.forEach(function (m, j) { var i = rangs[j], a = moyenne(q.V[i], m), b = moyenne(envers(q.V[i]), m); if (!(b < a)) return; tourne[j] = true; if (long(m) < 190 || b > 0.45 * a || a - b < 90) return; var t = U[i], e = N >> 1; mal('zsens', j, 10, t, t[e + 3], t[e - 3], { valeur: a / Math.max(1, b) }); });
    var L = mo.map(function (_, j) { var t = U[rangs[j]]; if (!tourne[j]) return t; var r = envers(t); r.e = envers(t.e); return r; });

    // 3. l'ordre : on cherche le trait qu'il suffit de remettre à sa place, et l'on se tait s'il pourrait être confondu avec un autre
    var ordre = q.a.slice(), range = ordre.every(function (j, i) { return j === i; }); if (!range) {
      var seul = -1, net = true, a, b; ordre.forEach(function (j) { var l = ordre.filter(function (x) { return x !== j; }); if (l.every(function (x, i) { return !i || l[i - 1] < x; }) && (seul < 0 || j < seul)) seul = j; }); if (seul < 0) seul = ordre.filter(function (j, i) { return j !== i; }).sort(function (x, y) { return x - y; })[0];
      for (a = 0; a < n; a++) for (b = a + 1; b < n; b++) if (ordre[a] > ordre[b] && q.C[a][ordre[b]] + q.C[b][ordre[a]] - q.C[a][ordre[a]] - q.C[b][ordre[b]] < S.net) net = false;
      if (net) mal('zrang', seul, 7, L[seul], L[seul][2], L[seul][8], { quand: seul === n - 1 ? 'en dernier' : RANG[seul], tout: true, valeur: ordre.indexOf(seul) - seul });
    }

    // 4. la place, la taille, les longueurs, le crochet : le même regard que pour le caractère guidé
    R = M.chinois(L, g); if (!R.sait) return silence(INCONNU[0], INCONNU[1]); R.defauts.forEach(function (d) { d.tout = d.rang < 0; }); def = def.concat(R.defauts); bien = R.bien.filter(function (x) { return x.code !== 'zordre' || range && !Object.keys(tourne).length; }); c = R.echelle;

    // 5. l'équilibre : penché, serré, aplati
    var tu = [].concat.apply([], L), tm = [].concat.apply([], mo), mu = centre(tu), mm = centre(tm), sc = 0, ss = 0; tm.forEach(function (p, i) { var x = p[0] - mm[0], y = p[1] - mm[1], X = tu[i][0] - mu[0], Y = tu[i][1] - mu[1]; sc += x * X + y * Y; ss += x * Y - y * X; });
    function rapport(sauf) { var a = 0, b = 0, c = 0, d = 0, l = [], m = []; mo.forEach(function (t, j) { if (j !== sauf) { m = m.concat(t); l = l.concat(L[j]); } }); if (!m.length) return 1; var u = centre(l), v = centre(m); m.forEach(function (p, i) { var x = p[0] - v[0], y = p[1] - v[1]; a += x * x; b += y * y; c += x * (l[i][0] - u[0]); d += y * (l[i][1] - u[1]); }); return (c / Math.max(1, a)) / Math.max(0.05, d / Math.max(1, b)); }
    var bu = boite(L), bm = boite(mo), cadre = [[bu.x0, bu.y0], [bu.x1, bu.y0], [bu.x1, bu.y1], [bu.x0, bu.y1], [bu.x0, bu.y0]], tour = Math.atan2(ss, sc) * 180 / Math.PI, larges = Math.min(bm.x1 - bm.x0, bm.y1 - bm.y0) > 420;
    var pentes = mo.map(function (m, j) { if (O.tendue(m) < 230) return null; var a = L[j], d = Math.atan2(a[N - 1][1] - a[0][1], a[N - 1][0] - a[0][0]) - Math.atan2(m[N - 1][1] - m[0][1], m[N - 1][0] - m[0][0]); return Math.atan2(Math.sin(d), Math.cos(d)) * 180 / Math.PI; }).filter(function (v) { return v !== null; }), mp = O.mediane(pentes), ensemble = pentes.length > 1 && pentes.filter(function (v) { return v * tour > 0 && Math.abs(v) > 0.5 * Math.abs(tour); }).length >= 0.75 * pentes.length;
    if (Math.abs(tour) > S.penche && Math.abs(mp) > 0.7 * S.penche && ensemble) { var hx = (bu.x0 + bu.x1) / 2; mal('zpenche', -1, 5.2, cadre, [hx, bu.y0 + 20], [hx - (tour > 0 ? 1 : -1) * 150, bu.y0 + 20], { signe: tour, valeur: tour, tout: true }); }
    if (larges) {
      var rap = rapport(-1); if (rap < S.etroit || rap > 1 / S.etroit) def.forEach(function (d) { if (/^z(court|long)$/.test(d.code)) { var v = rapport(d.rang); if (v > S.etroit + 0.05 && v < 1 / (S.etroit + 0.05)) rap = 1; } });      // un seul trait trop court, et les autres à leur place : c'est lui qu'il faut montrer
      if (rap < S.etroit || rap > 1 / S.etroit) mal('zetroit', -1, 5.3, cadre, rap < 1 ? [bu.x1, mu[1]] : [mu[0], bu.y0], rap < 1 ? [bu.x1 + 140, mu[1]] : [mu[0], bu.y0 - 140], { signe: rap < 1 ? -1 : 1, valeur: rap, tout: true }); else if (rap > 0.87 && rap < 1.15 && Math.abs(tour) < 4 && n > 2) bien.push({ code: 'zequilibre', rang: -1, ch: '', poids: 2.9, texte: 'Ton caractère est bien d’aplomb.', court: 'Bravo, bien d’aplomb !' }); }

    // 6. l'épaisseur : l'attaque, le corps, la fin ; chaque trait contre son propre milieu, là où le modèle le montre nettement
    var W = [], pointus = 0, pleins = 0; if (g.traits) mo.forEach(function (m, j) {
      var w = T.largeurs(T.contour(g.traits[j]), m, N), e = L[j].e, l = long(m); W.push(O.mediane(e.slice(7, 17)) * 2.7 * gros / Math.max(20, O.mediane(w.slice(7, 17)))); if (l < 210 || long(L[j]) < 150 * c.k) return; var crochu = !!M.essais.crochet(m);
      function zone(x, a, b) { var s = 0, i; for (i = a; i < b; i++) s += x[i]; return s / (b - a); } var mw = O.mediane(w.slice(6, 18)), me = O.mediane(e.slice(6, 18)), at = zone(e, 2, 5) / me, am = zone(w, 2, 5) / mw, co = Math.min(zone(e, 8, 12), zone(e, 10, 14), zone(e, 12, 16)), bords = (zone(e, 3, 6) + zone(e, 18, 21)) / 2, cm = Math.min(zone(w, 8, 12), zone(w, 10, 14), zone(w, 12, 16)) / ((zone(w, 3, 6) + zone(w, 18, 21)) / 2), fi = zone(e, 20, 23) / me, fm = zone(w, 20, 23) / mw, t = L[j];
      if (tourne[j]) return;
      if (at < S.attaque && am > 0.7) mal('zattaque', j, 4.1, t.slice(0, 6), null, null, { valeur: at }); else if (co / bords < S.maigre && cm > 0.8) mal('zcorps', j, 4, t.slice(8, 16), null, null, { valeur: co / bords });
      else if (fi > S.pointe && fm < (crochu ? 0.75 : 0.68)) mal('zpointe', j, 4.2, t.slice(18), null, null, { valeur: fi }); else if (fi < 0.8 && fm < 0.68) pointus++; if (at > 0.7 && co / bords > 0.75) pleins++;
    });
    var fin = O.mediane(W); if (W.length && fin < S.fin) mal('zfin', -1, 3.8, cadre, null, null, { valeur: fin, tout: true });
    if (pointus) bien.push({ code: 'zpointe', rang: -1, ch: '', poids: 3.4, texte: 'Ton pinceau file et finit en pointe.', court: 'Bravo, une belle pointe !' }); else if (pleins > 1 && pleins === W.length && fin > 0.6) bien.push({ code: 'zcorps', rang: -1, ch: '', poids: 2.5, texte: 'Tes traits sont bien pleins.', court: 'Bravo, de beaux traits !' });

    // un caractère trop petit, serré ou penché dérange les autres mesures : on ne dit que la cause ; et l'on ne félicite pas ce que l'on reprend
    function a1(r) { return def.some(function (d) { return r.test(d.code); }); }
    if (a1(/zsens|zrang/)) def = def.filter(function (d) { return !/zplace|zserre/.test(d.code); }); if (a1(/zpenche|zetroit/)) def = def.filter(function (d) { return !/zplace|zserre|zcourt|zlong|zcentre/.test(d.code); }); if (a1(/^zpetit$/)) def = def.filter(function (d) { return !/zfin|zserre/.test(d.code); }); if (a1(/zpenche/)) def = def.filter(function (d) { return d.code !== 'zetroit'; });
    bien = bien.filter(function (b) { return !(b.code === 'zequilibre' && a1(/petit|centre|penche|etroit|court|long|serre|place/) || b.code === 'zcentre' && a1(/penche|etroit/) || b.code === 'zpointe' && a1(/zpointe/) || b.code === 'zcorps' && a1(/zcorps|zattaque|zpointe|zfin/)); }); if (!bien.length) bien.push({ code: 'zordre', rang: -1, ch: '', poids: 1, texte: 'Je reconnais bien ton caractère.', court: 'Je le reconnais !' });
    def.sort(function (a, b) { return b.poids - a.poids; }); bien.sort(function (a, b) { return b.poids - a.poids; }); R.defauts = def; R.bien = bien; R.rangs = rangs.map(function (i) { return garde[i]; });
    R.juste = range && L.every(function (t, j) { return !tourne[j] && T.verdict(t.map(function (p) { return [(p[0] - c.x) / c.k, (p[1] - c.y) / c.k]; }), { n: n, med: g.med }, j, '7', 24) === 'ok'; }); if (def.some(function (d) { return d.rang >= 0; })) R.suit = R.suit.filter(function (s) { return !def.some(function (d) { return d.rang >= 0 && /zsens|zrang|zattaque|zcorps|zpointe/.test(d.code) && d.trace.some(function (p) { return Math.hypot(p.x - s[0].x, p.y - s[0].y) < 6; }); }); });
    R.debut = ''; return O.phrase(R, { avis: 'bien' });
  }
  function centre(l) { var x = 0, y = 0; l.forEach(function (p) { x += p[0]; y += p[1]; }); return [x / l.length, y / l.length]; }
  M.pinceau = pinceau; M.essais.pinceau = { S: S, associe: associe, lit: lit };
})();
