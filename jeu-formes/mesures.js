// Les calculs des questions des 7 ans : choix proposés, angles droits, aire et tour d'une figure du quadrillage, traits à reproduire.
(function (racine) {
  'use strict';
  var M = {};
  // quatre réponses possibles autour de la bonne, jamais en dessous de « mini »
  M.choix = function (rep, mini) {
    // la bonne réponse n'est pas toujours au même rang
    var debut = Math.max(mini === undefined ? 1 : mini, rep - Math.floor(Math.random() * 4)), out = [];
    for (var i = 0; i < 4; i++) out.push(debut + i);
    return out;
  };
  // les sommets où le polygone fait un angle droit
  M.droits = function (pts) {
    var out = [];
    pts.forEach(function (p, i) {
      var a = pts[(i + pts.length - 1) % pts.length], b = pts[(i + 1) % pts.length];
      var u = [a[0] - p[0], a[1] - p[1]], v = [b[0] - p[0], b[1] - p[1]];
      if (Math.abs(u[0] * v[0] + u[1] * v[1]) < 1e-9) out.push(i);
    });
    return out;
  };
  M.angle = function (pts, i) {         // l'angle au sommet i, en degrés
    var p = pts[i], a = pts[(i + pts.length - 1) % pts.length], b = pts[(i + 1) % pts.length];
    var u = [a[0] - p[0], a[1] - p[1]], v = [b[0] - p[0], b[1] - p[1]];
    return Math.acos((u[0] * v[0] + u[1] * v[1]) / Math.sqrt((u[0] * u[0] + u[1] * u[1]) * (v[0] * v[0] + v[1] * v[1]))) * 180 / Math.PI;
  };
  var VAUT = { '#': 1, a: 0.5, b: 0.5, c: 0.5, d: 0.5 };
  M.aire = function (dessin) { return dessin.join('').split('').reduce(function (s, ch) { return s + (VAUT[ch] || 0); }, 0); };
  M.cases = function (dessin) {         // [x, y, lettre] pour chaque carreau ou demi-carreau
    var out = [];
    dessin.forEach(function (l, y) { l.split('').forEach(function (ch, x) { if (VAUT[ch]) out.push([x, y, ch]); }); });
    return out;
  };
  // le bord d'une figure faite de carreaux entiers : ses côtés de carreaux, rangés en faisant le tour
  M.bord = function (dessin) {
    var plein = function (x, y) { return (dessin[y] || '').charAt(x) === '#'; }, cotes = {}, n = 0;
    dessin.forEach(function (l, y) { l.split('').forEach(function (ch, x) {
      if (ch !== '#') return;
      if (!plein(x, y - 1)) { cotes[x + ',' + y] = [x, y, x + 1, y]; n++; }
      if (!plein(x + 1, y)) { cotes[(x + 1) + ',' + y] = (cotes[(x + 1) + ',' + y] ? null : [x + 1, y, x + 1, y + 1]); n++; }
      if (!plein(x, y + 1)) { cotes[(x + 1) + ',' + (y + 1)] = [x + 1, y + 1, x, y + 1]; n++; }
      if (!plein(x - 1, y)) { cotes[x + ',' + (y + 1)] = [x, y + 1, x, y]; n++; }
    }); });
    var cles = Object.keys(cotes), out = [], c = cotes[cles[0]];
    while (c && out.length < n) { out.push(c); c = cotes[c[2] + ',' + c[3]]; if (c === out[0]) break; }
    return out.length === n ? out : [];
  };
  // les petits traits (d'un point du quadrillage au suivant) qui composent une liste de segments
  M.pas = function (segs) {
    var out = {};
    segs.forEach(function (s) {
      var dx = s[2] - s[0], dy = s[3] - s[1], g = function (a, b) { return b ? g(b, a % b) : Math.abs(a); }, k = g(dx, dy) || 1;
      for (var i = 0; i < k; i++) {
        var a = [s[0] + dx / k * i, s[1] + dy / k * i], b = [s[0] + dx / k * (i + 1), s[1] + dy / k * (i + 1)];
        if (a[0] > b[0] || (a[0] === b[0] && a[1] > b[1])) { var t = a; a = b; b = t; }
        out[a.join(',') + ' ' + b.join(',')] = [a[0], a[1], b[0], b[1]];
      }
    });
    return out;
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = M; else racine.Mesures = M;
})(this);
