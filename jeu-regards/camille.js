/* Camille, le caméléon : deux yeux qui regardent chacun de leur côté, et une peau qui prend la couleur du moment. svg(humeur, ton) : content, cherche, oh, bravo. */
(function (racine) {
  'use strict';
  function mele(h, v, k) { return '#' + [1, 3, 5].map(function (i) { var a = parseInt(h.slice(i, i + 2), 16), b = parseInt(v.slice(i, i + 2), 16); return ('0' + Math.round(a + (b - a) * k).toString(16)).slice(-2); }).join(''); }
  function svg(h, ton) {
    var T = ton ? mele(ton, '#8fd06a', 0.42) : '#7cc45a', F = mele(T, '#10281c', 0.62), C = mele(T, '#fffbe0', 0.45), O = mele(T, '#1c3a24', 0.25), R = { content: [2, 1, -2, -1], cherche: [4, 4, -3, 2], oh: [0, -1, 0, -1], bravo: [1, -3, -2, -3] }[h] || [2, 1, -2, -1];
    function oeil(x, y, r, dx, dy) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + C + '" stroke="' + F + '" stroke-width="3"/><circle cx="' + (x + dx) + '" cy="' + (y + dy) + '" r="' + r * (h === 'oh' ? 0.68 : 0.56) + '" fill="#fff"/><circle cx="' + (x + dx * 1.5) + '" cy="' + (y + dy * 1.5) + '" r="' + r * 0.32 + '" fill="#1c1a24"/>'; }
    return '<svg viewBox="0 0 130 116" aria-hidden="true"><path d="M4 101C40 94 84 106 126 97" fill="none" stroke="#8a5a34" stroke-width="9" stroke-linecap="round"/><path d="M10 99C44 93 84 104 120 95" fill="none" stroke="#b98250" stroke-width="3" stroke-linecap="round"/>'
      + '<path d="M30 72C8 70 4 94 18 98C31 101 34 84 23 83C16 83 16 91 21 91" fill="none" stroke="' + F + '" stroke-width="12" stroke-linecap="round"/><path d="M30 72C8 70 4 94 18 98C31 101 34 84 23 83C16 83 16 91 21 91" fill="none" stroke="' + T + '" stroke-width="6.500" stroke-linecap="round"/>'
      + '<path d="M44 78L38 97M50 80L56 98M74 78L70 98M80 76L90 97" stroke="' + F + '" stroke-width="11" stroke-linecap="round"/><path d="M44 78L38 97M50 80L56 98M74 78L70 98M80 76L90 97" stroke="' + O + '" stroke-width="6" stroke-linecap="round"/>'
      + '<path d="M22 72C24 44 46 34 66 40C66 20 78 6 96 12C112 18 122 32 124 46C125 56 112 60 98 60C92 76 78 84 58 84C40 84 24 82 22 72Z" fill="' + T + '" stroke="' + F + '" stroke-width="3.500" stroke-linejoin="round"/><path d="M34 76C48 82 74 80 88 62" fill="none" stroke="' + C + '" stroke-width="6" stroke-linecap="round" opacity=".8"/>'
      + [[36, 58, 5], [50, 50, 6], [64, 56, 5], [52, 66, 4], [76, 66, 4]].map(function (q) { return '<circle cx="' + q[0] + '" cy="' + q[1] + '" r="' + q[2] + '" fill="' + O + '" opacity=".55"/>'; }).join('')
      + oeil(108, 19, 9, R[2], R[3]) + oeil(90, 32, 13.5, R[0], R[1])
      + (h === 'oh' ? '<ellipse cx="116" cy="50" rx="5" ry="6" fill="#7a2434" stroke="' + F + '" stroke-width="2.500"/>' : h === 'bravo' ? '<path d="M96 47C104 58 116 56 121 45C112 50 104 50 96 47Z" fill="#7a2434" stroke="' + F + '" stroke-width="2.500" stroke-linejoin="round"/>' : '<path d="M97 49C105 56 115 54 121 47" fill="none" stroke="' + F + '" stroke-width="3.500" stroke-linecap="round"/>')
      + '<circle cx="88" cy="50" r="5" fill="#f2888a" opacity=".55"/></svg>';
  }
  var out = { svg: svg, mele: mele }; if (typeof module === 'object' && module.exports) module.exports = out; else racine.Camille = out;
})(typeof window === 'undefined' ? this : window);
