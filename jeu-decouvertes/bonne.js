/* « La bonne expérience » : une question, trois expériences, laquelle permet de savoir ? Les questions sont dans textes.js, les petits dessins dans signes.js. On en joue quatre à la suite ; la fois d'après, les suivantes. */
(function (R) {
  'use strict';
  var K = R.Plateau, S = K.S, V = K.V, O = R.Volumes, B = R.TextesDecouvertes.BONNE, deb = 0, PAR = 4;
  // trois colonnes, ou trois rangées si la scène est haute ; à une seule boîte, l'expérience n'a rien à comparer
  function tableau(g, W, H, q, E) {
    var c = g.createLinearGradient(0, 0, 0, H), haut = H > W * 0.95, i; c.addColorStop(0, '#5a4632'); c.addColorStop(1, '#3a2c20'); g.fillStyle = c; g.fillRect(0, 0, W, H); g.strokeStyle = 'rgba(0,0,0,.18)'; g.lineWidth = 1; for (i = 1; i < 9; i++) { g.beginPath(); g.moveTo(0, H * i / 9); g.bezierCurveTo(W * 0.3, H * i / 9 + 5, W * 0.6, H * i / 9 - 5, W, H * i / 9 + 2); g.stroke(); }
    E.zones = []; q.exp.forEach(function (x, k) {
      var m = 8, l = haut ? W - 2 * m : (W - 4 * m) / 3, h = haut ? (H - 4 * m) / 3 : H - 2 * m, X = haut ? m : m + k * (l + m), Y = haut ? m + k * (h + m) : m, non = E.non && E.non[k], oui = E.oui === k, b = x.slice(1), t = 24, n = b.length; E.zones.push([X, Y, l, h]); K.feuille(g, X, Y, l, h, oui ? '#e4f4cc' : '#fbf3e0'); g.save(); if (non) g.globalAlpha = 0.35;
      if (haut) { var lw = (l - t - 14 - (n - 1) * 8) / n; b.forEach(function (s, j) { R.Signes.case(g, X + t + 8 + j * (lw + 8), Y + 8, lw, h - 16, s); }); } else { var hh = (h - t - 12 - (n - 1) * 8) / n; b.forEach(function (s, j) { R.Signes.case(g, X + 7, Y + t + 6 + j * (hh + 8), l - 14, hh, s); }); }
      g.restore(); O.texte(g, String(k + 1), haut ? X + t / 2 + 4 : X + l / 2, haut ? Y + h / 2 : Y + t / 2 + 3, 21, oui ? '#2f7424' : non ? '#a89a86' : '#7a3a1c'); if (oui) { g.strokeStyle = '#5fae3c'; g.lineWidth = 4; g.strokeRect(X + 2, Y + 2, l - 4, h - 4); }
    });
  }
  K.A.bonne = { seul: true, actes: [['faire', 'À toi !']], faire: function () {
    var E = K.E = { non: {}, oui: null, n: 0, q: null, etape: 'debut' }, l = []; for (var i = 0; i < PAR; i++) l.push(B.q[(deb + i) % B.q.length]); K.etape = 'debut'; E.q = l[0]; E.liste = l.map(function (q) { return q.id; }); V.anime = false; V.peint = function (g) { tableau(g, V.W, V.h, E.q, E); };
    K.dit(B.avant); K.outils([K.bouton('Commencer', 'un large', pose, 'commencer')]); K.viser('commencer');
    function pose() { E.q = l[E.n]; E.non = {}; E.oui = null; K.etape = E.etape = 'question'; V.sale = true; K.dit(E.q.q); boutons(); V.bas = function (p) { E.zones.forEach(function (z, k) { if (p[0] > z[0] && p[0] < z[0] + z[2] && p[1] > z[1] && p[1] < z[1] + z[3] && !E.non[k]) choisit(k); }); }; }
    function boutons() { K.outils(E.q.exp.map(function (x, k) { var b = K.bouton((k + 1) + '. ' + x[0], 'large choix', function () { choisit(k); }); b.dataset.choix = k; b.disabled = !!E.non[k]; return b; }).concat([K.compteur(E.n, PAR, 'Questions')]), 'paris'); K.viserPremier(); }
    function choisit(k) { if (E.etape !== 'question') return; V.sale = true; if (k !== E.q.bon) { E.non[k] = 1; S.bruit('non', 0.3); boutons(); K.viserPremier(true); K.dit(E.q.non[k]); return; } E.oui = k; K.etape = E.etape = 'oui'; V.bas = null; S.bruit('oui', 0.45); E.n++; K.dit(E.q.oui); K.outils([K.compteur(E.n, PAR, 'Questions'), K.bouton(E.n < PAR ? 'Question suivante' : 'Continuer', 'un large', E.n < PAR ? pose : fin, 'suite')]); K.viser('suite'); }
    function fin() { deb = (deb + PAR) % B.q.length; K.fini(B.fin, [K.bouton('D’autres questions', 'large', function () { K.aller('faire'); }, 'encore')]); }
  }, vignette: function (g, W, H) { tableau(g, W, H, B.q[0], {}); } };
})(window);
