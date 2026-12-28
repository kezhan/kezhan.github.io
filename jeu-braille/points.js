/* Le braille français, écrit comme sa règle : dix dessins, quatre rangées. Rien d'autre à retenir.
 * Les points :  1 4      La rangée 1 (a à j) n'emploie que 1, 2, 4 et 5. La rangée 2 ajoute le point 3, la rangée 3 les points 3 et 6, la rangée 4 le point 6.
 *               2 5      Le w ferme la dernière rangée. Contrôlé, signe par signe, contre une autre table : verifier.js et outils/table-liblouis.txt.
 *               3 6 */
(function (monde) {
  'use strict';
  var DIX = [[1], [1, 2], [1, 4], [1, 4, 5], [1, 5], [1, 2, 4], [1, 2, 4, 5], [1, 2, 5], [2, 4], [2, 4, 5]];
  var RANGS = ['abcdefghij', 'klmnopqrst', 'uvxyzçéàèù', 'âêîôûëïüœw'], PLUS = [[], [3], [3, 6], [6]], SIGNES = { ' ': [], '-': [3, 6], '’': [3] };
  var NOMS = { 'é': 'e accent aigu', 'è': 'e accent grave', 'à': 'a accent grave', 'ù': 'u accent grave', 'â': 'a accent circonflexe', 'ê': 'e accent circonflexe', 'î': 'i accent circonflexe', 'ô': 'o accent circonflexe', 'û': 'u accent circonflexe', 'ë': 'e tréma', 'ï': 'i tréma', 'ü': 'u tréma', 'ç': 'c cédille', 'œ': 'e dans l’o', ' ': 'un espace', '-': 'le tiret', '’': 'l’apostrophe' };
  var DE = {}, VERS = {};
  function range(l) { return l.slice().sort(function (a, b) { return a - b; }); }
  function cle(l) { return range(l).join(''); }
  RANGS.forEach(function (r, i) { r.split('').forEach(function (c, k) { DE[c] = range(DIX[k].concat(PLUS[i])); VERS[cle(DE[c])] = c; }); });
  Object.keys(SIGNES).forEach(function (c) { DE[c] = SIGNES[c]; if (!VERS[cle(DE[c])]) VERS[cle(DE[c])] = c; });
  function points(c) { return DE[c] || null; }
  function lettre(l) { return VERS[cle(l)] || null; }
  // un texte tel que ce jeu sait l'écrire : minuscules, lettres du français, tiret, apostrophe, espace. Un accent d'ailleurs rend sa lettre nue
  function propre(t, max) {
    var s = String(t == null ? '' : t).toLowerCase().replace(/['‘`]/g, '’').replace(/[–—]/g, '-').normalize('NFC'), r = '';
    s.split('').forEach(function (c) { if (!DE[c]) c = c.normalize('NFD').charAt(0); if (DE[c]) r += c; });
    return r.replace(/ +/g, ' ').replace(/^ | $/g, '').slice(0, max || 40).replace(/ $/, '');
  }
  function unicode(t) { return t.split('').map(function (c) { return String.fromCharCode(0x2800 + DE[c].reduce(function (n, p) { return n + (1 << (p - 1)); }, 0)); }).join(''); }
  function lire(u) { var r = ''; String(u).split('').forEach(function (c) { var n = c.charCodeAt(0) - 0x2800, l = [], p, x; if (n < 0 || n > 63) return; for (p = 1; p < 7; p++) if (n >> (p - 1) & 1) l.push(p); x = lettre(l); if (x) r += x; }); return propre(r); }
  function miroir(l) { return range(l.map(function (p) { return p > 3 ? p - 3 : p + 3; })); }
  function rang(c) { var i, k; for (i = 0; i < 4; i++) { k = RANGS[i].indexOf(c); if (k >= 0) return { rang: i, col: k, base: RANGS[0].charAt(k), plus: PLUS[i] }; } return null; }
  function nom(c) { return NOMS[c] || c; }
  function enMots(l) { l = range(l); return !l.length ? 'aucun point' : l.length === 1 ? 'le point ' + l[0] : 'les points ' + l.slice(0, -1).join(', ') + ' et ' + l[l.length - 1]; }
  // la règle, dite pour une lettre : « n, c’est d avec le point 3 en plus »
  function ruse(c) { var r = rang(c); if (!r) return nom(c) + ' : ' + enMots(DE[c]) + '.'; return r.rang ? nom(c) + ', c’est ' + r.base + ' avec ' + enMots(r.plus) + ' en plus.' : nom(c) + ' : ' + enMots(DE[c]) + '. Tout tient dans les quatre points du haut.'; }
  var P = { DIX: DIX, RANGS: RANGS, PLUS: PLUS, points: points, lettre: lettre, propre: propre, unicode: unicode, lire: lire, miroir: miroir, rang: rang, nom: nom, enMots: enMots, ruse: ruse, cle: cle, tous: Object.keys(DE) };
  if (typeof module === 'object') module.exports = P; else monde.Points = P;
})(this);
