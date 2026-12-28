/* Les images des petites histoires : une scène par histoire. D'abord la question en image ; quand l'enfant a répondu, la classe « su » montre la réponse, en mouvement.
 * Dessins.histoire(id) rend un SVG (480 × 230). Les mouvements sont dans style.css (« les images des histoires ») ; mouvement réduit : l'image finale, sans bouger.
 * Le fond déborde du cadre : dans une boîte plus large ou plus haute, rien n'est coupé et rien ne reste vide.
 * Ce qui n'apparaît qu'après la réponse porte la classe « a » (après) ; ce qui s'efface, la classe « q » (question). Rien ici ne donne la réponse avant. */
(function (R) {
  'use strict';
  var D = R.Dessins, E = '#2b1a24', B = ' stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"', PI = Math.PI;
  function f(n) { return Math.round(n * 10) / 10; }
  function rond(x, y, r, c, plus) { return '<circle cx="' + f(x) + '" cy="' + f(y) + '" r="' + r + '" fill="' + c + '"' + (plus === undefined ? B : plus) + '/>'; }
  function trace(d, c, plus) { return '<path d="' + d + '" fill="' + (c || 'none') + '"' + (plus === undefined ? B : plus) + '/>'; }
  function fond(a, b, y) { return '<rect x="-900" y="-600" width="2280" height="1400" fill="' + a + '"/>' + (b ? '<rect x="-900" y="' + (y || 178) + '" width="2280" height="' + (800 - (y || 178)) + '" fill="' + b + '"/>' : ''); }
  function note(x, y, c, cl, st) { return '<g class="' + (cl || '') + '"' + (st ? ' style="' + st + '"' : '') + '><g transform="translate(' + f(x) + ' ' + f(y) + ')"><path d="M6 0V-26" fill="none" stroke="' + E + '" stroke-width="3" stroke-linecap="round"/><ellipse rx="8" ry="6" transform="rotate(-18)" fill="' + c + '" stroke="' + E + '" stroke-width="2.500"/></g></g>'; }
  function quoi(x, y, r) { return '<g class="q">' + rond(x, y, r || 24, '#fffaf0') + '<text x="' + x + '" y="' + (y + (r || 24) * 0.42) + '" text-anchor="middle" font-size="' + (r || 24) * 1.25 + '" font-weight="800" fill="' + E + '">?</text></g>'; }
  // un petit personnage debout, les pieds en (0, 0) ; bras : [main gauche, main droite]
  function gens(x, y, k, peau, chev, habit, bras, plus) {
    bras = bras || [[-24, -44], [24, -44]]; return '<g transform="translate(' + x + ' ' + y + ') scale(' + k + ')">' + (plus && plus.avant || '') + trace('M-9 0V-32M9 0V-32', 'none', ' stroke="#3a3350" stroke-width="10" stroke-linecap="round"') + trace('M-17 -30Q-19 -74 0 -76Q19 -74 17 -30Q0 -24 -17 -30z', habit) +
      bras.map(function (m, i) { var s = i ? 1 : -1; return trace('M' + s * 13 + ' -66Q' + (s * 13 + m[0]) / 2 + ' ' + ((-66 + m[1]) / 2 + 6) + ' ' + m[0] + ' ' + m[1], 'none', ' stroke="' + E + '" stroke-width="13" stroke-linecap="round"') + trace('M' + s * 13 + ' -66Q' + (s * 13 + m[0]) / 2 + ' ' + ((-66 + m[1]) / 2 + 6) + ' ' + m[0] + ' ' + m[1], 'none', ' stroke="' + habit + '" stroke-width="8" stroke-linecap="round"') + rond(m[0], m[1], 5.5, peau); }).join('') +
      rond(0, -92, 18, peau) + trace(chev || 'M-18 -92Q-20 -114 0 -114Q20 -114 18 -92Q10 -104 0 -103Q-10 -104 -18 -92z', '#2a1a16') + '<circle cx="-6" cy="-90" r="2.300" fill="' + E + '"/><circle cx="6" cy="-90" r="2.300" fill="' + E + '"/>' + trace('M-5 -83Q0 -79 5 -83', 'none', ' stroke="' + E + '" stroke-width="2.200" stroke-linecap="round"') + (plus && plus.devant || '') + '</g>';
  }
  var P = ['#f1cda4', '#c98d5e', '#7a4a2e', '#e8b98c'];

  var H = {
    // le théâtre grec vu d'en haut : des gradins, une place ronde vide ; puis le chœur y danse en rond
    orchestre: function () {
      var s = fond('#bfe0ea') + '<rect x="-900" y="60" width="2280" height="740" fill="#9cc27a"/>', i, a, c = ''; [200, 172, 144, 116].forEach(function (r, i) { s += trace('M' + (240 - r) + ' 190A' + r + ' ' + f(r * 0.82) + ' 0 0 1 ' + (240 + r) + ' 190z', i % 2 ? '#f0e4c6' : '#e2d1a8'); });
      for (i = 1; i < 6; i++) { a = PI + i * PI / 6; s += trace('M' + f(240 + 88 * Math.cos(a)) + ' ' + f(190 + 72 * Math.sin(a)) + 'L' + f(240 + 200 * Math.cos(a)) + ' ' + f(190 + 164 * Math.sin(a)), 'none', ' stroke="#b99f6c" stroke-width="4"'); }
      s += '<ellipse cx="240" cy="172" rx="88" ry="46" fill="#f7e7bd"' + B + '/><rect x="150" y="206" width="180" height="24" fill="#d8c08c"' + B + '/>';
      for (i = 0; i < 8; i++) { a = i * PI / 4; c += '<g class="a danse" style="animation-delay:' + f(i * -1.5) + 's;--x:' + f(58 * Math.cos(a)) + 'px;--y:' + f(26 * Math.sin(a)) + 'px"><g transform="translate(240 176) scale(.36)">' + gens(0, 0, 1, P[i % 4], '', ['#c4343a', '#2f7dc0', '#e8a92c', '#fffaf0'][i % 4], [[-26, -70], [26, -70]]).replace(/^<g[^>]*>/, '<g>') + '</g></g>'; }
      return s + c + quoi(240, 172, 26);
    },
    // trois musiciens cherchent, chacun sa petite onde ; puis le hautbois donne la sienne, et toutes se ressemblent
    lela: function () {
      var onde = function (x, y, n, h, l) { var d = 'M' + x + ' ' + y, k = l / n / 2, i; for (i = 0; i < n * 2; i++) d += 'q' + f(k / 2) + ' ' + (i % 2 ? h : -h) + ' ' + f(k) + ' 0'; return d; }, W = ' stroke-width="5" stroke-linecap="round" stroke-linejoin="round" stroke="', i, s = fond('#6d2438', '#b9773f', 190);
      s += '<g class="a"><g transform="translate(30 46) rotate(8)">' + trace('M0 -3L-26 -1V1L0 3z', '#e8c88e') + trace('M0 -5L120 -9L150 -18V18L120 9L0 5z', '#2a2024') + [18, 34, 50, 66, 82, 98].map(function (x) { return rond(x, 0, 4.5, '#dfe4ea', ' stroke="#8a929c" stroke-width="1.500"'); }).join('') + '</g></g>' + trace(onde(212, 66, 9, 16, 236), 'none', ' class="a"' + W + '#ffd45a"');
      [['#ff9c8a', 5, 60], ['#8fd0f5', 13, 100], ['#a9e08f', 7, 140]].forEach(function (c, i) { var x = 78 + i * 162; s += gens(x, 222, 0.82, P[i], '', ['#2f7dc0', '#e8a92c', '#3f9a66'][i], [[-8, -58], [22, -60]], { devant: '<g transform="translate(-4 -66) rotate(24)">' + '<ellipse cx="0" cy="0" rx="17" ry="8.500" fill="#c86e2e"' + B + '/>' + trace('M16 0H40', 'none', ' stroke="#3a1a0e" stroke-width="5" stroke-linecap="round"') + '</g>' }) + '<g class="q">' + trace(onde(x - 58, 116, c[1], 14, 116), 'none', W + c[0] + '"') + '</g>' + trace(onde(x - 58, 116, 5, 14, 116), 'none', ' class="a"' + W + '#ffd45a"'); });
      return s + quoi(240, 56, 26);
    },
    // le chef d'autrefois lève un bras : que tient-il ? puis le grand bâton frappe le sol, tout près du pied
    chef: function () {
      var s = fond('#e9d3a6', '#a9713d', 186) + [40, 390].map(function (x) { return '<rect x="' + x + '" y="0" width="50" height="186" fill="#7f1f35"/>' + trace('M' + (x + 16) + ' 0V186M' + (x + 34) + ' 0V186', 'none', ' stroke="#5c1424" stroke-width="4"'); }).join('') + trace('M100 24H380', 'none', ' stroke="#cfa656" stroke-width="7"');
      s += [130, 350].map(function (x, i) { return gens(x, 212, 0.86, P[i ? 1 : 0], '', i ? '#3f9a66' : '#2f7dc0', [[-14, -56], [16, -60]], { devant: '<g transform="translate(-4 -64) rotate(' + (i ? 200 : -20) + ')"><ellipse rx="17" ry="8.500" fill="#c86e2e"' + B + '/>' + trace('M-16 0H-40', 'none', ' stroke="#3a1a0e" stroke-width="5" stroke-linecap="round"') + '</g>' }); }).join('');
      var perruque = 'M-18 -84Q-34 -78 -28 -62Q-36 -92 -24 -104Q-14 -122 0 -118Q14 -122 24 -104Q36 -92 28 -62Q34 -78 18 -84Q16 -102 0 -104Q-16 -102 -18 -84z';
      return s + '<g>' + gens(238, 218, 1.35, '#f1cda4', perruque, '#8a2f5e', [[-22, -44], [38, -92]], { devant: trace('M-6 -72Q0 -62 6 -72L4 -52H-4z', '#fffaf0') }) + '</g><g class="a baton">' + trace('M290 26V222', 'none', ' stroke="' + E + '" stroke-width="13" stroke-linecap="round"') + trace('M290 26V222', 'none', ' stroke="#c98a46" stroke-width="8" stroke-linecap="round"') + rond(290, 24, 10, '#e8b93c') + '</g><g class="a choc">' + trace('M262 224L246 216M318 224L336 216M272 210L262 196M308 210L320 196', 'none', ' stroke="#c4343a" stroke-width="5" stroke-linecap="round"') + '</g>' + quoi(306, 70, 24);
    },
    // un mot qui fait penser à la guerre ; puis la règle : la deuxième bande copie la première, un peu plus tard
    canon: function () {
      var i, c = ['#e2543b', '#ffc93c', '#4b8fd6', '#3fa66a'], s = fond('#efe3f7'), bande = function (x, y, cl) { var t = ''; for (i = 0; i < 4; i++) t += '<g class="' + cl + '" style="animation-delay:' + f((x > 60 ? 0.7 : 0) + i * 0.7) + 's"><rect x="' + (x + i * 78) + '" y="' + y + '" width="72" height="44" rx="12" fill="' + c[i] + '"' + B + '/>' + note(x + i * 78 + 32, y + 32, '#fffaf0') + '</g>'; return t; };
      s += '<g class="q"><g transform="translate(200 130)">' + trace('M-70 -34L62 -58Q78 -30 66 -4L-60 14Q-88 -6 -70 -34z', '#5d6472') + '<ellipse cx="66" cy="-31" rx="9" ry="27" fill="#23202a"' + B + '/>' + rond(-22, 28, 34, '#c98a46') + rond(-22, 28, 9, '#7a4a28') + trace('M-22 -4V60M-54 28H10', 'none', ' stroke="#7a4a28" stroke-width="6"') + '</g>' + note(312, 84, '#e2543b') + note(350, 62, '#4b8fd6') + note(388, 92, '#3fa66a') + '</g>';
      return s + '<g>' + bande(46, 52, 'a pas') + bande(124, 128, 'a pas') + '</g>' + '<g class="a">' + trace('M82 104V148H110M98 136L112 148L98 160', 'none', ' stroke="' + E + '" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"') + '</g>' + quoi(420, 180, 24);
    },
    // quatre musiciens, pas de chef : l'estrade est vide ; puis leurs notes, un peu en avance ou en retard, se rejoignent
    quatuor: function () {
      var x = [74, 178, 302, 406], dy = [-20, 14, -10, 22], s = fond('#6d2438', '#b9773f', 176) + '<ellipse cx="240" cy="212" rx="44" ry="11" fill="#8a5228"' + B + '/>', col = ['#e2543b', '#4b8fd6', '#ffc93c', '#3fa66a'];
      s += x.map(function (a, i) { return gens(a, 216, 0.92, P[i], i % 2 ? 'M-18 -92Q-22 -114 0 -114Q22 -114 18 -92L22 -66H14L16 -94Q0 -108 -16 -94L-14 -66H-22z' : '', ['#f3e6d2', '#2f7dc0', '#e8a92c', '#8a4fa0'][i], [[-12, -56], [18, -60]], { devant: i < 3 ? '<g transform="translate(-4 -66) rotate(' + (i < 2 ? 22 : 158) + ')"><ellipse rx="17" ry="8.500" fill="#c86e2e"' + B + '/>' + trace('M16 0H40', 'none', ' stroke="#3a1a0e" stroke-width="5" stroke-linecap="round"') + '</g>' : '<g transform="translate(0 -36) rotate(-84)"><ellipse rx="28" ry="15" fill="#b05c26"' + B + '/>' + trace('M27 0H60', 'none', ' stroke="#3a1a0e" stroke-width="6" stroke-linecap="round"') + '</g>' }); }).join('');
      s += '<path class="a" d="M40 54H440" stroke="#ffd45a" stroke-width="4" stroke-dasharray="3 11" stroke-linecap="round"/>' + x.map(function (a, i) { return '<g class="rejoint" style="--d:' + dy[i] + 'px">' + rond(a, 54, 13, col[i]) + '</g>'; }).join('');
      return s + quoi(240, 186, 22);
    },
    // le tour de seize temps, et trois instruments ; puis le grand gong attend le seizième
    gong: function () {
      var i, a, s = fond('#d5ead0', '#b98a55', 196), p = ''; for (i = 0; i < 16; i++) { a = -PI / 2 + (i + 1) * PI / 8; p += '<g' + (i === 15 ? '' : ' class="temps" style="animation-delay:' + f(i * 0.25) + 's"') + '>' + rond(120 + 82 * Math.cos(a), 114 + 82 * Math.sin(a), 9, i === 15 ? '#fffaf0' : (i + 1) % 4 === 0 ? '#8fd0f5' : '#fffaf0') + '</g>'; }
      s += p + '<g class="a coup">' + rond(120, 32, 16, '#e8a92c') + '</g>' + '<g transform="translate(120 122)" font-weight="800" fill="' + E + '" text-anchor="middle"><text class="a" font-size="44" y="10">16</text></g>' + quoi(120, 114, 28);
      s += trace('M262 208V40H426V208M250 208H276M414 208H438', 'none', ' stroke="#7f1f35" stroke-width="11" stroke-linecap="round" stroke-linejoin="round"') + trace('M318 44L322 66M370 44L366 66', 'none', ' stroke="#f0e4c6" stroke-width="4"') + '<g class="gong">' + rond(344, 116, 54, '#d49a35') + rond(344, 116, 40, '#e8b754', ' stroke="#9a6418" stroke-width="2.500"') + rond(344, 116, 14, '#f7d98d') + '</g><g class="a ronds">' + [68, 82].map(function (r) { return '<circle cx="344" cy="116" r="' + r + '" fill="none" stroke="#e8a92c" stroke-width="5" stroke-dasharray="26 18" stroke-linecap="round"/>'; }).join('') + '</g>';
      return s + '<g transform="translate(212 200)">' + trace('M-17 0Q-20 -26 0 -26Q20 -26 17 0z', '#c98a46') + rond(0, -28, 6, '#e8b754') + '</g><g transform="translate(456 198)">' + trace('M-15 -34H15L10 0H-10z', '#a4552a') + '<ellipse cy="-34" rx="15" ry="5" fill="#f0e4c6"' + B + '/></g>';
    },
    // la kora et ses deux mains ; puis un motif qui tourne, et des notes qui s'envolent
    griots: function () {
      var s = fond('#f6d9a0', '#cf9152', 194), i, a; s += trace('M236 24V204', 'none', ' stroke="' + E + '" stroke-width="15" stroke-linecap="round"') + trace('M236 24V204', 'none', ' stroke="#8a4a22" stroke-width="9" stroke-linecap="round"') + rond(236, 150, 50, '#d59a4e') + rond(236, 150, 41, '#f4e3bd', ' stroke="#9a6a30" stroke-width="2.500"') + trace('M222 138H250V160H222z', '#7a4a28');
      for (i = 0; i < 7; i++) s += trace('M236 ' + (38 + i * 7) + 'L' + (i % 2 ? 228 : 244) + ' ' + (142 + i), 'none', ' stroke="#fffaf0" stroke-width="1.800"');
      s += trace('M204 200V96M268 200V96', 'none', ' stroke="#8a4a22" stroke-width="7" stroke-linecap="round"') + '<g class="main1">' + trace('M150 214Q176 176 206 150', 'none', ' stroke="' + E + '" stroke-width="21" stroke-linecap="round"') + trace('M150 214Q176 176 206 150', 'none', ' stroke="#7a4a2e" stroke-width="15" stroke-linecap="round"') + '</g><g class="main2">' + trace('M322 214Q296 176 266 150', 'none', ' stroke="' + E + '" stroke-width="21" stroke-linecap="round"') + trace('M322 214Q296 176 266 150', 'none', ' stroke="#7a4a2e" stroke-width="15" stroke-linecap="round"') + '</g>';
      s += '<g class="a tourne">' + '<circle cx="92" cy="104" r="50" fill="none" stroke="#c4343a" stroke-width="4" stroke-dasharray="4 10" stroke-linecap="round"/>'; for (i = 0; i < 6; i++) { a = i * PI / 3; s += rond(92 + 50 * Math.cos(a), 104 + 50 * Math.sin(a), i ? 9 : 13, i % 2 ? '#ffc93c' : '#e2543b'); } s += '</g>';
      [[318, 128], [348, 104], [372, 122], [398, 84], [424, 62], [450, 40]].forEach(function (q, i) { s += note(q[0], q[1], ['#4b8fd6', '#3fa66a'][i % 2], 'a vole', 'animation-delay:' + f(i * 0.18) + 's'); });
      return s + quoi(92, 104, 24) + quoi(388, 90, 24);
    },
    // un verre, une cuillère, une carafe ; puis trois verres : plus il y a d'eau, plus l'onde est lente et la note basse
    cuisine: function () {
      var verre = function (x, h) { return trace('M' + (x - 30) + ' 104L' + (x - 24) + ' 200H' + (x + 24) + 'L' + (x + 30) + ' 104', '#ffffff', ' fill-opacity=".45"' + B) + trace('M' + f(x - 24 - h * 0.0625) + ' ' + (197 - h) + 'L' + (x - 22) + ' 197H' + (x + 22) + 'L' + f(x + 24 + h * 0.0625) + ' ' + (197 - h) + 'z', '#5fb4e6', ''); }, onde = function (x, n) { var d = 'M' + (x - 36) + ' 78', k = 72 / n / 2, i; for (i = 0; i < n * 2; i++) d += 'q' + f(k / 2) + ' ' + (i % 2 ? 13 : -13) + ' ' + f(k) + ' 0'; return trace(d, 'none', ' stroke="#c4343a" stroke-width="4.500" stroke-linecap="round" stroke-linejoin="round"'); };
      var s = fond('#fdeccb', '#c98a55', 196) + verre(130, 16) + '<g class="a">' + verre(240, 44) + verre(350, 74) + '</g>' + '<g class="q">' + trace('M236 196V120Q236 108 226 98L222 74H286L282 98Q300 112 300 128V196z', '#ffffff', ' fill-opacity=".45"' + B) + trace('M239 193V138H297V193z', '#5fb4e6', '') + trace('M298 116Q330 112 326 150Q322 172 300 170', 'none', ' stroke="' + E + '" stroke-width="7"') + '</g>';
      s += '<g class="cuillere">' + '<ellipse cx="86" cy="112" rx="14" ry="10" transform="rotate(28 86 112)" fill="#d9a05a"' + B + '/>' + trace('M76 104L22 62', 'none', ' stroke="' + E + '" stroke-width="11" stroke-linecap="round"') + trace('M76 104L22 62', 'none', ' stroke="#d9a05a" stroke-width="6" stroke-linecap="round"') + '</g>';
      return s + '<g class="a">' + onde(130, 6) + onde(240, 4) + onde(350, 2) + trace('M404 60V176M390 158L404 178L418 158', 'none', ' stroke="' + E + '" stroke-width="7" stroke-linecap="round" stroke-linejoin="round"') + '</g>' + quoi(130, 62, 24);
    }
  };
  D.histoire = function (id) { return H[id] ? '<svg class="scenette s-' + id + '" viewBox="0 0 480 230" preserveAspectRatio="xMidYMid meet" aria-hidden="true">' + H[id]() + '</svg>' : ''; };
  D.HISTOIRES = Object.keys(H);
})(window);
