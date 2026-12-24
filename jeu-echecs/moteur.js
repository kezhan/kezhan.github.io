// Le moteur d'échecs du royaume : règles complètes (échec, mat, pat, roque, prise en passant, promotion) sur un plateau
// de 8x8, et les mêmes déplacements sur les petits plateaux des défis (4x4 à 6x6, avec rochers et sans rois parfois).
// Une case = y * w + x, y = 0 en haut (côté noir). Une pièce = { t: 'K Q R B N P' ou 'X' (rocher), c: 'w' 'b' 'x', id }.
// Chargé par la page (window.Echecs) et par node (verifier.js).
(function (racine) {
  'use strict';
  var DROIT = [[1, 0], [-1, 0], [0, 1], [0, -1]], DIAG = [[1, 1], [1, -1], [-1, 1], [-1, -1]], TOUT = DROIT.concat(DIAG);
  var SAUTS = [[1, 2], [2, 1], [-1, 2], [-2, 1], [1, -2], [2, -1], [-1, -2], [-2, -1]];
  var GLISSE = { R: DROIT, B: DIAG, Q: TOUT };
  var VALEUR = { P: 100, N: 300, B: 320, R: 500, Q: 900, K: 0 };
  var numero = 0;

  function piece(lettre) {
    if (lettre === '#') return { t: 'X', c: 'x', id: ++numero };
    var t = lettre.toUpperCase();
    return { t: t, c: lettre === t ? 'w' : 'b', id: ++numero };
  }
  // lignes : ['..k.', 'R..*'] ; majuscules = blancs, minuscules = noirs, # = rocher, * = étoile (case vide).
  function creer(lignes, options) {
    options = options || {};
    var h = lignes.length, w = lignes[0].length, s = { w: w, h: h, sq: [], tour: options.tour || 'w', roque: '', ep: -1, demi: 0, etoiles: [], solo: !!options.solo };
    for (var y = 0; y < h; y++) for (var x = 0; x < w; x++) {
      var l = lignes[y].charAt(x);
      if (l === '*') s.etoiles.push(y * w + x);
      s.sq.push(l === '.' || l === '*' ? null : piece(l));
    }
    return s;
  }
  function depuisFEN(fen) {
    var p = fen.split(/\s+/), lignes = p[0].split('/').map(function (r) { return r.replace(/\d/g, function (n) { return new Array(+n + 1).join('.'); }); });
    var s = creer(lignes, { tour: p[1] || 'w' });
    s.roque = p[2] && p[2] !== '-' ? p[2] : '';
    if (p[3] && p[3] !== '-') s.ep = (8 - +p[3].charAt(1)) * 8 + (p[3].charCodeAt(0) - 97);
    s.demi = +p[4] || 0;
    return s;
  }
  var DEPART = 'rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1';

  function autre(c) { return c === 'w' ? 'b' : 'w'; }
  function roi(s, c) { for (var i = 0; i < s.sq.length; i++) { var p = s.sq[i]; if (p && p.t === 'K' && p.c === c) return i; } return -1; }

  // la case i est-elle attaquée par une pièce de la couleur c ?
  function attaquee(s, i, c) {
    var w = s.w, h = s.h, x = i % w, y = (i - x) / w, k, d, nx, ny, p;
    for (k = 0; k < 8; k++) {
      nx = x + SAUTS[k][0]; ny = y + SAUTS[k][1];
      if (nx >= 0 && ny >= 0 && nx < w && ny < h) { p = s.sq[ny * w + nx]; if (p && p.c === c && p.t === 'N') return true; }
    }
    for (k = 0; k < 8; k++) {
      d = TOUT[k]; nx = x + d[0]; ny = y + d[1]; var pas = 1;
      while (nx >= 0 && ny >= 0 && nx < w && ny < h) {
        p = s.sq[ny * w + nx];
        if (p) {
          if (p.c === c) {
            if (p.t === 'Q' || (p.t === 'R' && k < 4) || (p.t === 'B' && k >= 4) || (p.t === 'K' && pas === 1)) return true;
            // un pion blanc monte (y diminue) : il attaque la case au-dessus de lui, en diagonale
            if (p.t === 'P' && pas === 1 && k >= 4 && d[1] === (c === 'w' ? 1 : -1)) return true;
          }
          break;
        }
        nx += d[0]; ny += d[1]; pas++;
      }
    }
    return false;
  }
  function attaquants(s, i, c) {
    var r = [];
    for (var j = 0; j < s.sq.length; j++) {
      var p = s.sq[j]; if (!p || p.c !== c) continue;
      var m = pseudo(s, j, true); for (var k = 0; k < m.length; k++) if (m[k].a === i) { r.push(j); break; }
    }
    return r;
  }
  function enEchec(s, c) { var k = roi(s, c); return k >= 0 && attaquee(s, k, autre(c)); }

  // les coups d'une pièce sans regarder si le roi reste en échec. attaques = true : seulement les cases qu'elle menace.
  function pseudo(s, i, attaques) {
    var p = s.sq[i], r = [], w = s.w, h = s.h, x = i % w, y = (i - x) / w, k, nx, ny, q, a;
    if (!p || p.c === 'x') return r;
    function ajoute(a, plus) { var m = { de: i, a: a, t: p.t, prise: !!s.sq[a] }; if (plus) for (var c in plus) m[c] = plus[c]; r.push(m); }
    if (p.t === 'P') {
      var sens = p.c === 'w' ? -1 : 1, bout = p.c === 'w' ? 0 : h - 1, depart = p.c === 'w' ? h - 2 : 1;
      ny = y + sens;
      if (ny < 0 || ny >= h) return r;
      var promo = function (a, plus) {
        if (ny === bout && !attaques) ['Q', 'R', 'B', 'N'].forEach(function (t) { var o = { promo: t }; if (plus) for (var c in plus) o[c] = plus[c]; ajoute(a, o); });
        else ajoute(a, plus);
      };
      if (!attaques && !s.sq[ny * w + x]) {
        promo(ny * w + x);
        if (h === 8 && y === depart && !s.sq[(y + 2 * sens) * w + x]) ajoute((y + 2 * sens) * w + x, { double: true });
      }
      for (k = -1; k <= 1; k += 2) {
        nx = x + k; if (nx < 0 || nx >= w) continue;
        a = ny * w + nx; q = s.sq[a];
        if (attaques) { if (!q || q.c !== 'x') ajoute(a); }
        else if (q && q.c !== p.c && q.c !== 'x') promo(a);
        else if (!q && a === s.ep) ajoute(a, { ep: true, prise: true });
      }
      return r;
    }
    if (p.t === 'N' || p.t === 'K') {
      var pas = p.t === 'N' ? SAUTS : TOUT;
      for (k = 0; k < 8; k++) {
        nx = x + pas[k][0]; ny = y + pas[k][1];
        if (nx < 0 || ny < 0 || nx >= w || ny >= h) continue;
        a = ny * w + nx; q = s.sq[a];
        if (!q || (q.c !== 'x' && (attaques || q.c !== p.c))) ajoute(a);
      }
      if (p.t === 'K' && !attaques && w === 8 && h === 8 && s.roque) {
        var rang = p.c === 'w' ? 7 : 0, e = rang * 8 + 4, adv = autre(p.c);
        if (i === e) {
          var petit = p.c === 'w' ? 'K' : 'k', grand = p.c === 'w' ? 'Q' : 'q', t;
          if (s.roque.indexOf(petit) >= 0 && !s.sq[e + 1] && !s.sq[e + 2] && (t = s.sq[e + 3]) && t.t === 'R' && t.c === p.c &&
            !attaquee(s, e, adv) && !attaquee(s, e + 1, adv) && !attaquee(s, e + 2, adv)) ajoute(e + 2, { roque: 'K' });
          if (s.roque.indexOf(grand) >= 0 && !s.sq[e - 1] && !s.sq[e - 2] && !s.sq[e - 3] && (t = s.sq[e - 4]) && t.t === 'R' && t.c === p.c &&
            !attaquee(s, e, adv) && !attaquee(s, e - 1, adv) && !attaquee(s, e - 2, adv)) ajoute(e - 2, { roque: 'Q' });
        }
      }
      return r;
    }
    var dirs = GLISSE[p.t];
    for (k = 0; k < dirs.length; k++) {
      nx = x + dirs[k][0]; ny = y + dirs[k][1];
      while (nx >= 0 && ny >= 0 && nx < w && ny < h) {
        a = ny * w + nx; q = s.sq[a];
        if (!q) ajoute(a);
        else { if (q.c !== 'x' && (attaques || q.c !== p.c)) ajoute(a); break; }
        nx += dirs[k][0]; ny += dirs[k][1];
      }
    }
    return r;
  }

  // joue le coup et rend une nouvelle position (l'ancienne n'est pas touchée).
  function jouer(s, m) {
    var n = { w: s.w, h: s.h, sq: s.sq.slice(), tour: s.solo ? s.tour : autre(s.tour), roque: s.roque, ep: -1, demi: s.demi + 1, etoiles: s.etoiles, solo: s.solo };
    var p = n.sq[m.de], w = s.w;
    if (m.prise || p.t === 'P') n.demi = 0;
    if (m.ep) n.sq[(m.de - m.de % w) + m.a % w] = null;
    n.sq[m.a] = m.promo ? { t: m.promo, c: p.c, id: p.id } : p;
    n.sq[m.de] = null;
    if (m.roque === 'K') { n.sq[m.a - 1] = n.sq[m.a + 1]; n.sq[m.a + 1] = null; }
    if (m.roque === 'Q') { n.sq[m.a + 1] = n.sq[m.a - 2]; n.sq[m.a - 2] = null; }
    // la case « en passant » ne compte que si un pion adverse est à côté : sinon la même position semblerait différente
    if (m.double) [-1, 1].forEach(function (k) { var x = m.a % w + k, v = x >= 0 && x < w && n.sq[m.a + k]; if (v && v.t === 'P' && v.c !== p.c) n.ep = (m.de + m.a) / 2; });
    if (n.roque) {
      var perd = '';
      if (m.de === 60) perd += 'KQ'; if (m.de === 4) perd += 'kq';
      if (m.de === 63 || m.a === 63) perd += 'K'; if (m.de === 56 || m.a === 56) perd += 'Q';
      if (m.de === 7 || m.a === 7) perd += 'k'; if (m.de === 0 || m.a === 0) perd += 'q';
      if (perd) n.roque = n.roque.replace(new RegExp('[' + perd + ']', 'g'), '');
    }
    return n;
  }
  function legal(s, m) { var c = s.sq[m.de].c; return !enEchec(jouer(s, m), c); }
  // tous les coups permis du joueur au trait (ou d'une seule case).
  function coups(s, de) {
    var r = [], i, k, m, adv = autre(s.tour), libre = roi(s, s.tour) < 0;
    // sans roi à protéger, ou sans aucune pièce adverse (petits plateaux des défis), tout coup est permis
    if (!libre) { libre = true; for (i = 0; i < s.sq.length; i++) if (s.sq[i] && s.sq[i].c === adv) { libre = false; break; } }
    for (i = (de == null ? 0 : de); i < (de == null ? s.sq.length : de + 1); i++) {
      var p = s.sq[i]; if (!p || p.c !== s.tour) continue;
      m = pseudo(s, i, false);
      for (k = 0; k < m.length; k++) if (libre || legal(s, m[k])) r.push(m[k]);
    }
    return r;
  }
  function materielInsuffisant(s) {
    var mineures = 0, fous = [0, 0], cavaliers = 0;
    for (var i = 0; i < s.sq.length; i++) { var p = s.sq[i]; if (!p || p.t === 'K') continue; if (p.t === 'N' || p.t === 'B') mineures++; else return false; if (p.t === 'N') cavaliers++; else fous[(i % s.w + Math.floor(i / s.w)) % 2]++; }
    // des fous tous sur la même couleur de case, dans les deux camps, ne peuvent jamais faire mat non plus
    return mineures <= 1 || (!cavaliers && (!fous[0] || !fous[1]));
  }
  // 'mat', 'pat', 'nulle' (plus assez de pièces pour faire mat), 'cinquante' (50 coups de chaque joueur sans prise ni
  // coup de pion) ou '' : la partie continue.
  function statut(s) {
    if (!coups(s).length) return enEchec(s, s.tour) ? 'mat' : 'pat';
    if (materielInsuffisant(s)) return 'nulle';
    return s.demi >= 100 ? 'cinquante' : '';
  }
  function cle(s) { return s.sq.map(function (p) { return p ? (p.c === 'w' ? p.t : p.t.toLowerCase()) : '.'; }).join('') + s.tour + s.roque + s.ep; }
  function perft(s, n) { var m = coups(s); if (n === 1) return m.length; var t = 0; for (var i = 0; i < m.length; i++) t += perft(jouer(s, m[i]), n - 1); return t; }

  // ---- l'adversaire : compte les pièces, regarde quelques coups plus loin selon son niveau ----
  function evaluer(s) {   // du point de vue du joueur au trait
    var t = 0, w = s.w, h = s.h;
    for (var i = 0; i < s.sq.length; i++) {
      var p = s.sq[i]; if (!p || p.c === 'x') continue;
      var x = i % w, y = (i - x) / w, v = VALEUR[p.t];
      var centre = 3.5 - Math.max(Math.abs(x - (w - 1) / 2), Math.abs(y - (h - 1) / 2));
      if (p.t === 'P') v += (p.c === 'w' ? h - 2 - y : y - 1) * 8 + centre * 3;
      else if (p.t !== 'K' && p.t !== 'R') v += centre * 6;
      t += p.c === s.tour ? v : -v;
    }
    return t;
  }
  function ordre(a, b) { return (b.prise ? 1 : 0) + (b.promo ? 1 : 0) - (a.prise ? 1 : 0) - (a.promo ? 1 : 0); }
  function chercher(s, prof, alpha, beta) {
    // à l'horizon, on ne cherche les coups que si le roi est en échec (pour voir un mat) : sinon on compte les pièces
    if (prof === 0) return enEchec(s, s.tour) && !coups(s).length ? -100000 : evaluer(s);
    var m = coups(s);
    if (!m.length) return enEchec(s, s.tour) ? -100000 - prof : 0;
    m.sort(ordre);
    for (var i = 0; i < m.length; i++) {
      var v = -chercher(jouer(s, m[i]), prof - 1, -beta, -alpha);
      if (v > alpha) { alpha = v; if (alpha >= beta) break; }
    }
    return alpha;
  }
  // niveau 1 : au hasard, mais prend souvent ce qu'on lui offre ; 2 : regarde la réponse ; 3 : un coup plus loin.
  // penser() rend une réflexion qu'on fait avancer par petites tranches (pour ne jamais geler l'écran) : r.avancer(ms) rend
  // vrai quand r.coup est choisi. choisir() fait tout d'un trait.
  function penser(s, niveau, hasard) {
    hasard = hasard || Math.random;
    var m = coups(s), r = { coup: null, fini: false }, k = 0, score = -Infinity;
    var prof = niveau <= 1 ? 0 : niveau === 2 ? 1 : 2, bruit = niveau <= 1 ? 60 : niveau === 2 ? 30 : 8;
    if (!m.length) r.fini = true;
    else if (niveau <= 1 && hasard() < 0.55) { r.coup = m[Math.floor(hasard() * m.length)]; r.fini = true; }
    r.avancer = function (ms) {
      var fin = ms ? Date.now() + ms : 0;
      while (!r.fini) {
        // un coup qui ne peut plus rattraper le meilleur, même avec toute sa part de hasard, n'est pas calculé jusqu'au bout
        var v = -chercher(jouer(s, m[k]), prof, -1e9, bruit - score) + hasard() * bruit;
        if (v > score) { score = v; r.coup = m[k]; }
        if (++k >= m.length) r.fini = true;
        else if (fin && Date.now() >= fin) break;
      }
      return r.fini;
    };
    return r;
  }
  function choisir(s, niveau, hasard) { var r = penser(s, niveau, hasard); r.avancer(0); return r.coup; }

  var api = { creer: creer, depuisFEN: depuisFEN, DEPART: DEPART, autre: autre, roi: roi, attaquee: attaquee, attaquants: attaquants, enEchec: enEchec,
    pseudo: pseudo, jouer: jouer, coups: coups, statut: statut, cle: cle, perft: perft, choisir: choisir, penser: penser, evaluer: evaluer, VALEUR: VALEUR };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else racine.Echecs = api;
})(this);
