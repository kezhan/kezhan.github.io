// Ce qu'un coup rapporte vraiment, et de quelle figure il s'agit (fourchette, clouage, enfilade, découverte, bonne prise, mat en deux).
// Sert à fabriquer les problèmes (outils/fabriquer.js), à les vérifier (verifier.js) et, dans le jeu, à montrer la réponse des noirs.
(function (racine) {
  'use strict';
  var E = typeof require !== 'undefined' && typeof module !== 'undefined' ? require('./moteur.js') : racine.Echecs;
  var V = { P: 1, N: 3, B: 3, R: 5, Q: 9, K: 100 }, MAT = 1000;
  function bilan(s) { var t = 0; s.sq.forEach(function (p) { if (p && p.t !== 'K') t += p.c === s.tour ? V[p.t] : -V[p.t]; }); return t; }
  function valeur(s, m) { return (m.prise ? 20 + 10 * (s.sq[m.a] ? V[s.sq[m.a].t] : 1) : 0) + (m.promo ? 80 : 0) - V[m.t] / 10; }
  function trier(s, l) { return l.sort(function (a, b) { return valeur(s, b) - valeur(s, a); }); }
  // on finit les prises en cours avant de compter
  function calme(s, a, b, prof) {
    var echec = E.enEchec(s, s.tour), m = E.coups(s), i, v; if (!m.length) return echec ? -MAT : 0;
    if (!echec || prof < -5) { v = bilan(s); if (v >= b) return v; if (v > a) a = v; if (prof < -5) return a; m = m.filter(function (c) { return c.prise || c.promo === 'Q'; }); }
    trier(s, m); for (i = 0; i < m.length; i++) { v = -calme(E.jouer(s, m[i]), -b, -a, prof - 1); if (v > a) { a = v; if (a >= b) break; } }
    return a;
  }
  function cherche(s, prof, a, b) {
    if (prof <= 0) return calme(s, a, b, 0);
    var m = trier(s, E.coups(s)), i, v; if (!m.length) return E.enEchec(s, s.tour) ? -MAT - prof : 0;
    for (i = 0; i < m.length; i++) { v = -cherche(E.jouer(s, m[i]), prof - 1, -b, -a); if (v > a) { a = v; if (a >= b) break; } }
    return a;
  }
  // le gain (en points) du coup m, si les deux camps jouent bien ; prof : combien de demi-coups on regarde ensuite
  function gain(s, m, prof) { return -cherche(E.jouer(s, m), prof == null ? 2 : prof, -1e6, 1e6) - bilan(s); }
  // la meilleure réponse au coup déjà joué, et ce que devient le compte pour celui qui vient de jouer
  function reponse(s2, prof) {
    var m = trier(s2, E.coups(s2)), a = -1e6, r = null; m.forEach(function (c) { var v = -cherche(E.jouer(s2, c), prof || 0, -1e6, -a); if (v > a) { a = v; r = c; } });
    return { coup: r, reste: r ? -a : 0 };
  }
  function peutMater(s) { return E.coups(s).filter(function (m) { var t = E.jouer(s, m); return E.enEchec(t, t.tour) && !E.coups(t).length; }); }
  // m mène-t-il à un mat au coup suivant, quoi que jouent les noirs ?
  function mateEnDeux(s, m) { var t = E.jouer(s, m), r = E.coups(t); return r.length > 0 && r.every(function (c) { return peutMater(E.jouer(t, c)).length; }); }
  // les pièces noires que la pièce de la case i attaque
  function visees(s, i) { var c = s.sq[i].c, r = []; s.sq.forEach(function (p, k) { if (p && p.c === E.autre(c) && E.attaquants(s, k, c).indexOf(i) >= 0) r.push(k); }); return r; }
  var DIRS = { R: [[1, 0], [-1, 0], [0, 1], [0, -1]], B: [[1, 1], [1, -1], [-1, 1], [-1, -1]] }; DIRS.Q = DIRS.R.concat(DIRS.B);
  // sur chaque ligne d'une pièce qui glisse : les deux premières pièces rencontrées
  function lignes(s, i) {
    var p = s.sq[i], r = []; if (!DIRS[p.t]) return r;
    DIRS[p.t].forEach(function (d) { var x = i % s.w + d[0], y = Math.floor(i / s.w) + d[1], vu = []; while (x >= 0 && y >= 0 && x < s.w && y < s.h && vu.length < 2) { if (s.sq[y * s.w + x]) vu.push(y * s.w + x); x += d[0]; y += d[1]; } if (vu.length === 2) r.push(vu); });
    return r;
  }
  // la figure formée par le coup m : { nom, cibles } ou null
  function figure(s, m) {
    var t = E.jouer(s, m), p = t.sq[m.a], v = V[p.t], c = p.c, r = null;
    var bonnes = visees(t, m.a).filter(function (k) { var q = t.sq[k]; return q.t === 'K' || V[q.t] > v || q.t !== 'P' && !E.attaquants(t, k, E.autre(c)).length; });
    s.sq.forEach(function (q, k) {      // une pièce qui glisse, découverte par le départ de m
      if (r || !q || q.c !== c || k === m.de || !DIRS[q.t] || !t.sq[k] || m.roque) return;
      var avant = visees(s, k); visees(t, k).forEach(function (g) { if (!r && avant.indexOf(g) < 0 && (t.sq[g].t === 'K' || V[t.sq[g].t] > V[q.t])) r = { nom: 'decouverte', cibles: [g], par: k }; });
    });
    if (r) return r;
    if (bonnes.length >= 2) return { nom: 'fourchette', cibles: bonnes, par: m.a };
    lignes(t, m.a).forEach(function (l) {
      var a = t.sq[l[0]], b = t.sq[l[1]]; if (r || a.c === c || b.c === c || a.t === 'P' || b.t === 'P' || a.c === 'x' || b.c === 'x') return;
      if (V[a.t] > V[b.t]) r = { nom: 'enfilade', cibles: l, par: m.a }; else if (V[b.t] > V[a.t]) r = { nom: 'clouage', cibles: l, par: m.a };
    });
    return r;
  }

  // ---- les finales contre un roi seul : chasser le roi noir vers le bord sans jamais le mettre pat ----
  function dist(a, b) { return Math.max(Math.abs(a % 8 - b % 8), Math.abs((a >> 3) - (b >> 3))); }
  function domaine(s, k) {      // combien de cases le roi noir peut atteindre en marchant
    var vu = {}, file = [k], n = 0, roiNoir = s.sq[k], x, y, i, a, b, j; vu[k] = 1; s.sq[k] = null;
    while (file.length) { i = file.pop(); x = i % 8; y = i >> 3; n++; for (a = Math.max(0, x - 1); a <= Math.min(7, x + 1); a++) for (b = Math.max(0, y - 1); b <= Math.min(7, y + 1); b++) { j = b * 8 + a; if (vu[j]) continue; vu[j] = 1; if (!E.attaquee(s, j, 'w')) file.push(j); } }
    s.sq[k] = roiNoir; return n;
  }
  function etau(s) {      // trait aux noirs : plus c'est petit, plus le roi noir est serré
    var c = E.coups(s), k, w; if (!c.length) return E.enEchec(s, 'b') ? -1e6 : 1e5; if (c.some(function (m) { return m.prise; })) return 1e5;
    k = E.roi(s, 'b'); w = E.roi(s, 'w');
    return domaine(s, k) * 10 + dist(k, w) * 6 + 2 * (Math.abs(k % 8 - w % 8) + Math.abs((k >> 3) - (w >> 3)) + Math.min(k % 8, 7 - k % 8) + Math.min(k >> 3, 7 - (k >> 3)));
  }
  function mieux(s) { var b = 1e9; E.coups(s).forEach(function (m) { b = Math.min(b, etau(E.jouer(s, m))); }); return b; }
  // le coup des blancs ; vues[clé] = combien de fois la position est déjà venue (pour ne pas tourner en rond)
  function chasser(s, vues) {
    var b = 1e9, r = null;
    E.coups(s).forEach(function (m) {
      if (m.promo && m.promo !== 'Q') return; var t = E.jouer(s, m), v = etau(t), p; if (v > -1e6 && v < 1e5) { p = -1e9; E.coups(t).forEach(function (c) { p = Math.max(p, mieux(E.jouer(t, c))); }); v = p + 1; if (vues) E.coups(t).forEach(function (c) { if (vues[E.cle(E.jouer(t, c))] >= 2) v += 5000; }); }
      p = vues && vues[E.cle(t)] || 0; v += p >= 2 ? 1e5 : 60 * p; if (v < b) { b = v; r = m; }
    });
    return r;
  }
  function fuir(s) { var b = -1e9, r = null; E.coups(s).forEach(function (m) { var v = m.prise ? 1e7 : mieux(E.jouer(s, m)); if (v > b) { b = v; r = m; } }); return r; }
  // une position de départ : rois et pièces au hasard, pas d'échec, rien à prendre, pas de mat tout de suite
  function finale(pieces, h) {
    for (;;) {
      var sq = [], l = [], i, s, c; for (i = 0; i < 64; i++) sq.push('.');
      ('Kk' + pieces).split('').forEach(function (q) { var k; do k = Math.floor(h() * 64); while (sq[k] !== '.'); sq[k] = q; });
      for (i = 0; i < 8; i++) l.push(sq.slice(i * 8, i * 8 + 8).join('')); s = E.creer(l, { tour: 'w' }); c = E.roi(s, 'b');
      if (dist(E.roi(s, 'w'), c) < 3 || E.enEchec(s, 'b') || c % 8 < 2 || c % 8 > 5 || c < 16 || c > 47 || s.sq.some(function (p, k) { return p && p.c === 'w' && dist(k, c) < 2; }) || peutMater(s).length) continue;
      return l.map(function (r) { return r.replace(/\.+/g, function (v) { return v.length; }); }).join('/') + ' w - - 0 1';
    }
  }
  // l'adversaire le plus fort : il finit toujours de compter les prises avant de juger (même forme que E.penser)
  function penser(s, h) {
    h = h || Math.random; var m = trier(s, E.coups(s)), r = { coup: null, fini: !m.length }, k = 0, score = -1e9;
    r.avancer = function (ms) {
      var fin = ms ? Date.now() + ms : 0;
      while (!r.fini) { var t = E.jouer(s, m[k]), v = -cherche(t, 1, -1e6, 1e6) * 100 - E.evaluer(t) * 0.5 + h() * 6; if (v > score) { score = v; r.coup = m[k]; } if (++k >= m.length) r.fini = true; else if (fin && Date.now() >= fin) break; }
      return r.fini;
    };
    return r;
  }
  // le coup m est-il le seul bon, et de la bonne figure ? marge : de combien de points il dépasse tous les autres
  function seulBon(theme, s, m) {
    var g = gain(s, m, 2), f = m.promo ? null : figure(s, m);
    if (g < 2 || peutMater(s).length || (theme === 'prise' ? !m.prise || f : m.prise || !f || f.nom !== theme || f.cibles.length < (theme === 'decouverte' ? 1 : 2))) return false;
    return E.coups(s).every(function (c) { return c.de === m.de && c.a === m.a || gain(s, c, 2) <= g - 1; });
  }
  var api = { seulBon: seulBon, chasser: chasser, fuir: fuir, finale: finale, penser: penser, etau: etau, V: V, MAT: MAT, bilan: bilan, gain: gain, reponse: reponse, peutMater: peutMater, mateEnDeux: mateEnDeux, visees: visees, lignes: lignes, figure: figure, cherche: cherche };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else racine.Tactique = api;
})(this);
