// La ville des métiers, troisième série : cinq vignettes de plus, et des figures calculées (plan coté, engrenages, circuits, carte des chemins, note de comptes).
// 'f:plan:5:3:m' · 'f:roues:24:8' · 'f:circuit:serie' · 'f:chemins:4:6:5:7:9:8' · 'f:note:Titre|Farine=60 €|Total=?'
(function (racine) {
  'use strict';
  var A = typeof module !== 'undefined' && module.exports ? require('./dessin.js') : racine.Dessin, E = '#2b2140', V = A.V;
  function mot(x, y, t, taille, c, ancre) { return '<text x="' + x + '" y="' + y + '" text-anchor="' + (ancre || 'middle') + '" font-family="Baloo 2,sans-serif" font-weight="800" font-size="' + taille + '" fill="' + (c || E) + '" stroke="none">' + t + '</text>'; }
  var ciel = '<rect x="2" y="2" width="156" height="116" rx="12" fill="#cfeeff"/>', atelier = '<rect x="2" y="2" width="156" height="116" rx="12" fill="#ffe9c7"/><path d="M2 92 H158 V106 Q158 118 146 118 H14 Q2 118 2 106Z" fill="#e3c08f"/>';

  V.bateau = ciel + '<path d="M2 78 H158 V106 Q158 118 146 118 H14 Q2 118 2 106Z" fill="#3aa7e8"/><path d="M24 70 H126 L112 96 H40Z" fill="#e2574c"/><rect x="52" y="46" width="30" height="24" rx="3" fill="#fffaf0"/><rect x="58" y="52" width="10" height="9" fill="#bfe6ff"/>' +
    '<path d="M94 70 V22 L134 44" fill="none"/><path d="M134 44 V84" stroke-width="2"/><path d="M122 82 H146 L140 104 H128Z" fill="none" stroke-width="2"/><path d="M126 88H143M128 95H141M131 82V103M137 82V103" stroke-width="1.6"/><path d="M10 100 q6 -5 12 0 t12 0 M60 108 q6 -5 12 0 t12 0" stroke="#fffaf0" stroke-width="2.4" fill="none"/>';
  V.troncs = ciel + '<path d="M2 86 H158 V106 Q158 118 146 118 H14 Q2 118 2 106Z" fill="#9bd67a"/><path d="M30 88 V66" stroke-width="8" stroke="#a8743a"/><path d="M30 14 L50 44 H42 L56 68 H4 L18 44 H10Z" fill="#3d9a5f"/>' +
    '<g fill="#c98b52"><rect x="74" y="86" width="66" height="18" rx="9"/><rect x="84" y="68" width="60" height="18" rx="9"/></g><g fill="#f3d9a8"><circle cx="83" cy="95" r="9"/><circle cx="93" cy="77" r="9"/></g><circle cx="83" cy="95" r="4" fill="none" stroke-width="1.8"/><circle cx="93" cy="77" r="4" fill="none" stroke-width="1.8"/>' +
    '<path d="M112 58 L128 24" stroke-width="6"/><path d="M112 58 L128 24" stroke="#e8a54b" stroke-width="3"/><path d="M121 22 Q138 14 146 28 L130 36Z" fill="#cfd6dd"/>';
  V.planches = atelier + '<g fill="#e8b878"><rect x="20" y="78" width="104" height="10"/><rect x="28" y="66" width="104" height="10"/><rect x="18" y="54" width="104" height="10"/></g><path d="M34 59H60M80 59H106M42 71H76M90 71H120M34 83H70" stroke="#b98a4e" stroke-width="1.8"/>' +
    '<circle cx="120" cy="34" r="21" fill="#cfd6dd"/><g stroke-width="2"><path d="M120 13 l5 -5 M141 34 l6 5 M99 34 l-6 -5 M135 19 l7 -2 M105 19 l-2 -7"/></g><circle cx="120" cy="34" r="6" fill="#e2574c"/>';
  V.chaise = atelier + '<g fill="#d9a766"><path d="M56 12 H66 V104 H56Z"/><path d="M96 58 H106 V104 H96Z"/><path d="M52 56 H110 V67 H52Z"/><path d="M66 18 H72 V52 H66Z" fill="#c98b52"/></g><path d="M60 82 H100" stroke-width="5"/><path d="M128 100 L144 70" stroke-width="7"/><path d="M128 100 L144 70" stroke="#c98b52" stroke-width="3.4"/><path d="M134 62 l18 10 -5 8 -18 -10Z" fill="#8a93a0"/>';
  V.usine = ciel + '<path d="M2 90 H158 V106 Q158 118 146 118 H14 Q2 118 2 106Z" fill="#c9ccd6"/><path d="M14 92 V50 L42 34 V50 L70 34 V50 L98 34 V92Z" fill="#e08a5b"/><rect x="108" y="16" width="16" height="76" fill="#b6583f"/><path d="M116 12 q-6 -8 4 -9 M98 60H146V92H98Z" fill="#fff3d6"/><g fill="#bfe6ff"><rect x="24" y="58" width="16" height="12"/><rect x="50" y="58" width="16" height="12"/><rect x="76" y="58" width="16" height="12"/><rect x="106" y="68" width="32" height="24"/></g><path d="M18 104 H142" stroke-width="5"/><g fill="#3aa7e8"><path d="M30 101 q2 -11 12 -11 h10 q8 0 10 11Z"/><path d="M92 101 q2 -11 12 -11 h10 q8 0 10 11Z"/></g>';

  function plan(l) {   // une pièce vue de dessus, avec ses deux cotes
    var a = +l[0], b = +l[1], u = l[2] ? ' ' + l[2] : '', k = Math.min(98 / a, 74 / b), w = a * k, h = b * k, x = 98 - w / 2, y = 66 - h / 2, s = '';
    for (var i = 1; i < a; i++) s += 'M' + (x + i * k) + ' ' + y + 'v' + h; for (i = 1; i < b; i++) s += 'M' + x + ' ' + (y + i * k) + 'h' + w;
    return '<rect x="2" y="2" width="156" height="116" rx="12" fill="#3a78c9"/><rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" fill="#fffaf0" stroke-width="4"/><path d="' + s + '" stroke="#a9c5ec" stroke-width="1.6"/>' + mot(x + w / 2, y - 7, a + u, 17, '#ffe27a') + mot(x - 7, y + h / 2 + 6, b + u, 17, '#ffe27a', 'end');
  }
  function roue(x, y, n, r, c, decale, fleche) {   // une roue dentée de n dents
    var d = '', pas = Math.PI * 2 / n, a, i;
    for (i = 0; i < n; i++) { a = i * pas + decale; [[-.27, r - 2.6], [-.17, r + 2.6], [.17, r + 2.6], [.27, r - 2.6]].forEach(function (p, j) { d += (i || j ? 'L' : 'M') + (x + Math.cos(a + p[0] * pas) * p[1]).toFixed(2) + ' ' + (y + Math.sin(a + p[0] * pas) * p[1]).toFixed(2); }); }
    var s = '<path d="' + d + 'Z" fill="' + c + '" stroke-width="2"/>';
    if (fleche) { var q = r * .62, g = fleche > 0 ? 1 : -1; s += '<path d="M' + (x - g * q) + ' ' + y + ' A' + q + ' ' + q + ' 0 0 ' + (g > 0 ? 1 : 0) + ' ' + (x + g * q) + ' ' + y + '" fill="none" stroke-width="2.8"/><path d="M' + (x + g * (q - 6)) + ' ' + (y - 3) + ' l' + g * 6 + ' 6 l' + g * 5 + ' -7" fill="none" stroke-width="2.8"/>'; }
    return s;
  }
  function roues(l) {
    var a = +l[0], b = +l[1], k = 1.62, ra = a * k, rb = b * k, t = Math.min(1.25, 138 / (2 * ra + 2 * rb), 92 / (2 * ra)); ra *= t; rb *= t;
    var x = 80 - rb, X = x + ra + rb, y = 54;
    return '<rect x="2" y="2" width="156" height="116" rx="12" fill="#e9e4f5"/>' + roue(x, y, a, ra, '#f2b632', 0) + roue(X, y, b, rb, '#3dbb7d', Math.PI + Math.PI / b) + '<circle cx="' + x + '" cy="' + y + '" r="4" fill="#4a4460"/><circle cx="' + X + '" cy="' + y + '" r="3" fill="#4a4460"/>' + mot(Math.min(x, 62), 113, a + ' dents', 13) + mot(Math.min(X + 6, 124), 113, b + ' dents', 13);
  }
  function trois() {
    var y = 58, c = ['#f2b632', '#3dbb7d', '#ff9c93'];
    return '<rect x="2" y="2" width="156" height="116" rx="12" fill="#e9e4f5"/>' + [34, 80, 126].map(function (x, i) { return roue(x, y, 14, 23, c[i], i === 1 ? Math.PI / 14 : 0, i ? 0 : 1) + mot(x, i ? y + 7 : y + 15, 'ABC'[i], i ? 20 : 14); }).join('');
  }
  function lampe(x, y, etat) { return (etat === 'oui' ? '<circle cx="' + x + '" cy="' + y + '" r="18" fill="#ffe27a" stroke="none" opacity=".7"/>' : '') + '<circle cx="' + x + '" cy="' + y + '" r="11" fill="' + (etat === 'oui' ? '#ffc93c' : etat === 'grille' ? '#8a93a0' : '#fffaf0') + '"/><path d="M' + (x - 5) + ' ' + (y + 5) + ' l3 -8 2 5 2 -5 3 8" fill="none" stroke-width="1.8"/>' + (etat === 'grille' ? '<path d="M' + (x - 13) + ' ' + (y - 13) + ' l26 26 M' + (x + 13) + ' ' + (y - 13) + ' l-26 26" stroke="#e2574c" stroke-width="4"/>' : ''); }
  function circuit(l) {
    var pile = '<rect x="58" y="86" width="40" height="20" rx="4" fill="#e2574c"/><rect x="98" y="91" width="6" height="10" fill="#cfd6dd"/>' + mot(78, 101, '− &#160; +', 14, '#fffaf0'), s = '<rect x="2" y="2" width="156" height="116" rx="12" fill="#f3e9d6"/>', q = l[0];
    if (q === 'ouvert') return s + '<path d="M58 96 H22 V34 H64 M94 34 H138 V96 H104" fill="none" stroke-width="4"/><path d="M64 34 L90 16" stroke-width="4"/><circle cx="64" cy="34" r="4" fill="#fffaf0"/><circle cx="94" cy="34" r="4" fill="#fffaf0"/>' + lampe(22, 62, '') + lampe(138, 62, '') + pile;
    if (q === 'serie') return s + '<path d="M58 96 H22 V34 H138 V96 H104" fill="none" stroke-width="4"/>' + lampe(48, 34, '') + lampe(80, 34, 'grille') + lampe(112, 34, '') + pile;
    return s + '<path d="M58 96 H22 V22 H138 V96 H104 M22 58 H138" fill="none" stroke-width="4"/>' + lampe(80, 22, 'grille') + lampe(80, 58, '') + pile;
  }
  // quatre lieux, six chemins : PE, EF, FM, PM, PF, EM (P poste, E école, F ferme, M moulin)
  var LIEU = { P: [26, 24], E: [134, 24], F: [134, 96], M: [26, 96] }, TRAIT = ['PE', 'EF', 'FM', 'PM', 'PF', 'EM'];
  function chemins(l) {
    var s = '<rect x="2" y="2" width="156" height="116" rx="12" fill="#b7e39a"/>', t = '';
    TRAIT.forEach(function (c, i) {
      var a = LIEU[c[0]], b = LIEU[c[1]], d = i > 3 ? .3 : .5, x = a[0] + (b[0] - a[0]) * d, y = a[1] + (b[1] - a[1]) * d;
      s += '<path d="M' + a + ' L' + b + '" stroke="#fffaf0" stroke-width="6"/><path d="M' + a + ' L' + b + '" stroke="#8a7a5a" stroke-width="1.6" stroke-dasharray="4 4"/>';
      t += '<circle cx="' + x + '" cy="' + y + '" r="10" fill="#fffaf0" stroke-width="2"/>' + mot(x, y + 5, l[i], 14, '#c23b2e');
    });
    [['P', '#ffd23f', 'Poste'], ['E', '#ff9c93', 'École'], ['F', '#e2574c', 'Ferme'], ['M', '#bfe6ff', 'Moulin']].forEach(function (q) { var p = LIEU[q[0]]; t += '<rect x="' + (p[0] - 23) + '" y="' + (p[1] - 10) + '" width="46" height="20" rx="7" fill="' + q[1] + '"/>' + mot(p[0], p[1] + 5, q[2], 13); });
    return s + t;
  }
  function note(l) {   // une feuille de comptes
    var li = l.join(':').split('|'), t = li.shift(), n = li.length, pas = Math.min(21, 78 / n), s = '<rect x="2" y="2" width="156" height="116" rx="12" fill="#ffe3e0"/><path d="M12 8 H148 V112 l-8.5 -5 -8.5 5 -8.5 -5 -8.5 5 -8.5 -5 -8.5 5 -8.5 -5 -8.5 5 -8.5 -5 -8.5 5 -8.5 -5 -8.5 5 -8.5 -5 -8.5 5 -8.5 -5 -8.5 5Z" fill="#fffaf0"/>' + mot(80, 24, t, 14, '#c23b2e');
    return s + li.map(function (x, i) { var c = x.split('='), y = 24 + pas * (i + 1); return mot(20, y, c[0], 12.5, E, 'start') + mot(140, y, c[1], 13.5, c[1] === '?' ? '#c23b2e' : E, 'end'); }).join('');
  }
  var F = { plan: plan, roues: roues, trois: trois, circuit: circuit, chemins: chemins, note: note };
  A.figure = function (l) { return F[l[0]] ? { vb: '0 0 160 120', s: F[l[0]](l.slice(1)) } : null; };
  A.TRAIT = TRAIT;
  if (typeof module !== 'undefined' && module.exports) module.exports = A;
})(this);
