// Le troisième établi (série 9) : angles, aires, volumes, patrons, symétrie, cercle, Pythagore. Complète defis.js.
// Une question est une donnée tirée au sort : { question, choix, bonne, astuce, fin, dessin, etapes }. verifier.js recalcule tout à partir du dessin.
//   dessin : liste de [genre, …] ; genres : poly, trait, point, rond, arc, texte. etapes : [{ t: texte, d: dessin en plus }], montrées une à une pour expliquer.
(function (racine) {
  'use strict';
  var node = typeof module !== 'undefined' && module.exports, D = node ? require('./defis.js') : racine.Defis;
  function ent(h, a, b) { return a + Math.floor(h() * (b - a + 1)); }
  function un(h, l) { return l[Math.floor(h() * l.length)]; }
  function melanger(h, l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(h() * (i + 1)), x = l[i]; l[i] = l[j]; l[j] = x; } return l; }
  function fr(n) { return String(Math.round(n * 100) / 100).replace('.', ','); }
  // quatre nombres rangés : la bonne réponse, les erreurs probables, puis des voisins
  function choix(h, bon, pieges, pas) {
    var r = [bon], k = 1; melanger(h, pieges).forEach(function (x) { if (r.length < 4 && x > 0 && r.indexOf(x) < 0) r.push(x); });
    while (r.length < 4) { [bon + k * pas, bon - k * pas].forEach(function (x) { if (r.length < 4 && x > 0 && r.indexOf(x) < 0) r.push(x); }); k++; }
    return r.sort(function (a, b) { return a - b; });
  }
  function avec(l, unite) { return l.map(function (x) { return fr(x) + unite; }); }
  function pol(cx, cy, r, deg) { var a = deg * Math.PI / 180; return [cx + r * Math.cos(a), cy - r * Math.sin(a)]; }
  function rect(x, y, l, H) { return [[x, y], [x + l, y], [x + l, y + H], [x, y + H]]; }
  function milieu(a, b, c, d) { var mx = (a[0] + b[0]) / 2, my = (a[1] + b[1]) / 2, dx = mx - c[0], dy = my - c[1], nx = b[1] - a[1], ny = a[0] - b[0], n = Math.sqrt(nx * nx + ny * ny); if (nx * dx + ny * dy < 0) { nx = -nx; ny = -ny; } return [mx + nx / n * d, my + ny / n * d]; }
  function centre(p) { return [p.reduce(function (s, q) { return s + q[0]; }, 0) / p.length, p.reduce(function (s, q) { return s + q[1]; }, 0) / p.length]; }
  function cotes(p, noms, d) { var c = centre(p); return p.map(function (a, i) { return noms[i] ? ['texte'].concat(milieu(a, p[(i + 1) % p.length], c, d || 0.42), noms[i]) : null; }).filter(Boolean); }
  // les étiquettes des angles, vers l'intérieur
  function angles(p, noms, d) { return p.map(function (q, i) { var a = p[(i + p.length - 1) % p.length], b = p[(i + 1) % p.length], u = [a[0] - q[0], a[1] - q[1]], v = [b[0] - q[0], b[1] - q[1]], lu = Math.hypot(u[0], u[1]), lv = Math.hypot(v[0], v[1]), w = [u[0] / lu + v[0] / lv, u[1] / lu + v[1] / lv], l = Math.hypot(w[0], w[1]) || 1, k = d / Math.max(0.55, Math.sqrt(1 - l * l / 4)); return ['texte', q[0] + w[0] / l * k, q[1] + w[1] / l * k, noms[i], 'petit']; }); }
  function triangle(A, B, base) {      // le triangle d'angles A et B (à la base), agrandi pour tenir dans le cadre
    var a = A * Math.PI / 180, b = B * Math.PI / 180, x = base * Math.sin(b) * Math.cos(a) / Math.sin(a + b), y = base * Math.sin(b) * Math.sin(a) / Math.sin(a + b), x0 = Math.min(0, x), L = Math.max(base, x) - x0, k = Math.min(5.6 / L, 4.5 / y);
    var dx = 3 - L * k / 2, dy = 2.5 + y * k / 2; return [[dx - x0 * k, dy], [dx + (base - x0) * k, dy], [dx + (x - x0) * k, dy - y * k]];
  }

  var Q = {};
  Q.rapporteur = function (h) {
    var a = 10 * ent(h, 2, 16); if (a === 90) a = 60; var c = [3, 4.4], r = 3.1, d = [['poly', arcPts(c, r, 0, 180).concat([[c[0] - r, c[1]]]), 'plateau']], i, sens = h() < 0.5, dir = sens ? a : 180 - a;
    for (i = 0; i <= 180; i += 10) { var p = pol(c[0], c[1], r, i), q = pol(c[0], c[1], r - (i % 30 ? 0.16 : 0.3), i), t = pol(c[0], c[1], r - 0.62, i); d.push(['trait', p[0], p[1], q[0], q[1], 'fin']); if (i % 30 === 0) d.push(['texte', t[0], t[1] - (i % 180 ? 0 : 0.24), String(sens ? i : 180 - i), 'petit']); }
    var b = pol(c[0], c[1], r + 0.35, dir), o = pol(c[0], c[1], r + 0.35, sens ? 0 : 180); d.push(['trait', c[0], c[1], b[0], b[1], 'gros'], ['trait', c[0], c[1], o[0], o[1], 'gros'], ['point', c[0], c[1]]);
    return { id: 'rapporteur', donnee: a, dessin: d, question: 'Quelle est la mesure de cet angle, en degrés ?', choix: avec(choix(h, a, [180 - a, a + 10, a - 10, a + 20], 10), '°'), bonne: a + '°',
      astuce: 'Pars du côté qui est sur 0, puis avance de 10 en 10 jusqu’à l’autre côté. Entre deux nombres écrits, il y a trois petits pas de 10 degrés.',
      etapes: [{ t: 'On part de zéro…', d: [['trait', c[0], c[1], o[0], o[1], 'vif']] }, { t: '…et on avance de 10 en 10.', d: [['arc', c[0], c[1], 1.1, sens ? 0 : 180, dir]] }],
      fin: 'L’angle mesure ' + a + '° : ' + (a < 90 ? 'moins de 90°, il est aigu.' : 'plus de 90°, il est obtus.') };
  };
  function arcPts(c, r, a, b) { var p = []; for (var i = 0; i <= 24; i++) p.push(pol(c[0], c[1], r, a + (b - a) * i / 24)); return p; }
  Q.triangle = function (h) {
    var A, B, C; do { A = 5 * ent(h, 6, 22); B = 5 * ent(h, 6, 22); C = 180 - A - B; } while (C < 25 || C > 125); var p = triangle(A, B, 4);
    return { id: 'triangle', donnee: [A, B], dessin: [['poly', p, 'bois']].concat(angles(p, [A + '°', B + '°', '?'], 0.62)), question: 'Combien mesure l’angle qui manque ?', choix: avec(choix(h, C, [A + B, Math.abs(90 - A), 360 - A - B, C + 10, C - 10], 5), '°'), bonne: C + '°',
      astuce: 'Dans un triangle, les trois angles font toujours 180° à eux trois.', etapes: [{ t: A + ' + ' + B + ' = ' + (A + B) }, { t: '180 − ' + (A + B) + ' = ' + C }], fin: 'Les trois angles d’un triangle font 180° : 180 − ' + A + ' − ' + B + ' = ' + C + '°.' };
  };
  Q.quadrilatere = function (h) {
    if (h() < 0.35) { var n = ent(h, 5, 8), nom = { 5: 'pentagone', 6: 'hexagone', 7: 'heptagone', 8: 'octogone' }[n], s = (n - 2) * 180, p = [], i, t = []; for (i = 0; i < n; i++) p.push(pol(3, 2.5, 2.4, 90 + 360 * i / n)); for (i = 2; i < n - 1; i++) t.push(['trait', p[0][0], p[0][1], p[i][0], p[i][1], 'vif']);
      return { id: 'polygone', donnee: n, dessin: [['poly', p, 'bois']], question: 'Combien font tous les angles de ' + (/^p/.test(nom) ? 'ce ' : 'cet ') + nom + ', additionnés ?', choix: avec(choix(h, s, [n * 180, s - 180, s + 180, 360, 180], 180), '°'), bonne: s + '°', astuce: 'Découpe la figure en triangles à partir d’un seul sommet. Chaque triangle apporte 180°.', etapes: [{ t: 'On découpe en ' + (n - 2) + ' triangles…', d: t }, { t: (n - 2) + ' fois 180 = ' + s }], fin: n + ' côtés, donc ' + (n - 2) + ' triangles : ' + (n - 2) + ' × 180 = ' + s + '°.' }; }
    var a, b, c, d, q; do { q = [[ent(h, 2, 14) / 10, ent(h, 2, 14) / 10], [6 - ent(h, 2, 18) / 10, ent(h, 2, 14) / 10], [6 - ent(h, 2, 14) / 10, 5 - ent(h, 2, 14) / 10], [ent(h, 2, 18) / 10, 5 - ent(h, 2, 12) / 10]]; var m = q.map(function (x, i) { var u = q[(i + 3) % 4], v = q[(i + 1) % 4]; return Math.round((Math.atan2(u[1] - x[1], u[0] - x[0]) - Math.atan2(v[1] - x[1], v[0] - x[0])) * 180 / Math.PI + 360) % 360; }); a = m[0]; b = m[1]; c = m[2]; d = 360 - a - b - c; } while (Math.abs(d - m[3]) > 1 || [a, b, c, d].some(function (x) { return x < 60 || x > 130; }) || d === 90);
    return { id: 'quadrilatere', donnee: [a, b, c], dessin: [['poly', q, 'bois']].concat(angles(q, [a + '°', b + '°', c + '°', '?'], 0.72)), question: 'Combien mesure l’angle qui manque ?', choix: avec(choix(h, d, [d + 10, d - 10, d + 20, d - 20, 180 - d], 10), '°'), bonne: d + '°', astuce: 'Un quadrilatère se coupe en deux triangles : ses quatre angles font 2 fois 180, donc 360°.',
      etapes: [{ t: a + ' + ' + b + ' + ' + c + ' = ' + (a + b + c), d: [['trait', q[0][0], q[0][1], q[2][0], q[2][1], 'vif']].concat(angles(q, [a + '°', b + '°', c + '°', '?'], 0.72)) }, { t: '360 − ' + (a + b + c) + ' = ' + d }], fin: 'Les quatre angles font 360° : 360 − ' + (a + b + c) + ' = ' + d + '°.' };
  };
  // une équerre géante : un rectangle auquel il manque un coin. Six longueurs, dont deux ne sont pas écrites.
  function coude(h) { var L = ent(h, 6, 12), H = ent(h, 5, 9), l = ent(h, 2, L - 3), k = ent(h, 2, H - 2), u = Math.min(4.7 / L, 4.1 / H), x = 3 - L * u / 2, y = 2.5 - H * u / 2; return { L: L, H: H, l: l, k: k, pts: [[0, 0], [l, 0], [l, k], [L, k], [L, H], [0, H]].map(function (p) { return [x + p[0] * u, y + p[1] * u]; }) }; }
  function cotesCoude(c, tout) { var p = c.pts, T = function (a, b, dx, dy, t, cl) { return ['texte', (p[a][0] + p[b][0]) / 2 + dx, (p[a][1] + p[b][1]) / 2 + dy, t, cl || 'petit']; }; var r = [T(0, 1, 0, -0.32, c.l + ' m'), T(3, 4, 0.52, 0, (c.H - c.k) + ' m'), T(4, 5, 0, 0.34, c.L + ' m'), T(5, 0, -0.52, 0, c.H + ' m')]; return tout ? [T(1, 2, 0.5, 0, c.k + ' m', 'petit vif'), T(2, 3, 0.2, -0.3, (c.L - c.l) + ' m', 'petit vif')] : r; }
  Q.tour = function (h) {
    if (h() < 0.4) { var a = ent(h, 5, 14), b = ent(h, 3, a - 1), u = Math.min(5 / a, 4 / b), r = rect(3 - a * u / 2, 2.5 - b * u / 2, a * u, b * u); return { id: 'tour', donnee: [a, b], dessin: [['poly', r, 'bois']].concat(cotes(r, [a + ' m', b + ' m'], 0.45)), question: 'Quel est le périmètre de ce rectangle ?', choix: avec(choix(h, 2 * (a + b), [a + b, a * b, 2 * a + b, a + 2 * b], 2), ' m'), bonne: 2 * (a + b) + ' m', astuce: 'Un rectangle a deux longueurs et deux largeurs : fais le tour avec ton doigt.', etapes: [{ t: a + ' + ' + b + ' = ' + (a + b), d: [['trait', r[0][0], r[0][1], r[1][0], r[1][1], 'vif'], ['trait', r[1][0], r[1][1], r[2][0], r[2][1], 'vif']] }, { t: '2 fois ' + (a + b) + ' = ' + 2 * (a + b) }], fin: 'Le tour : 2 × (' + a + ' + ' + b + ') = ' + 2 * (a + b) + ' m.' }; }
    var c = coude(h), s = 2 * (c.L + c.H), visible = c.l + c.L + c.H + (c.H - c.k);
    return { id: 'tourcoude', donnee: [c.L, c.H, c.l, c.k], dessin: [['poly', c.pts, 'bois']].concat(cotesCoude(c)), question: 'Quel est le périmètre ? Attention, deux longueurs ne sont pas écrites.', choix: avec(choix(h, s, [visible, c.L * c.H, s - c.k, s + c.k], 2), ' m'), bonne: s + ' m', astuce: 'Trouve d’abord les deux côtés sans nombre : en les poussant vers l’extérieur, on retrouve un rectangle.', etapes: [{ t: 'Les côtés cachés : ' + c.k + ' m et ' + (c.L - c.l) + ' m', d: cotesCoude(c, true) }, { t: 'Le tour est le même que celui du grand rectangle.' }], fin: 'Le tour : 2 × (' + c.L + ' + ' + c.H + ') = ' + s + ' m.' };
  };
  Q.aire = function (h) {
    var a = ent(h, 4, 12), b = h() < 0.25 ? a : ent(h, 3, 9), u = Math.min(5 / a, 4 / b), x = 3 - a * u / 2, y = 2.5 - b * u / 2, r = rect(x, y, a * u, b * u), g = [], i; for (i = 1; i < a; i++) g.push(['trait', x + i * u, y, x + i * u, y + b * u, 'fin']); for (i = 1; i < b; i++) g.push(['trait', x, y + i * u, x + a * u, y + i * u, 'fin']);
    return { id: 'aire', donnee: [a, b], dessin: [['poly', r, 'bois']].concat(cotes(r, [a + ' m', b + ' m'], 0.45)), question: 'Quelle est l’aire de ce ' + (a === b ? 'carré' : 'rectangle') + ', en mètres carrés ?', choix: avec(choix(h, a * b, [2 * (a + b), a + b, a * b + a, a * b - b], 2), ' m²'), bonne: a * b + ' m²', astuce: 'Imagine des carrés de 1 mètre : combien dans une rangée ? Combien de rangées ?', etapes: [{ t: b + ' rangées de ' + a + ' carrés', d: g }], fin: 'L’aire : ' + a + ' × ' + b + ' = ' + a * b + ' m².' };
  };
  Q.airetriangle = function (h) {
    var b, k; do { b = ent(h, 4, 12); k = ent(h, 3, 9); } while (b * k % 2); var u = Math.min(5 / b, 4 / k), x = 3 - b * u / 2, y = 2.5 + k * u / 2, s = ent(h, 1, b - 1) * u, p = [[x, y], [x + b * u, y], [x + s, y - k * u]];
    return { id: 'airetriangle', donnee: [b, k], dessin: [['poly', p, 'bois'], ['trait', p[2][0], p[2][1], p[2][0], y, 'pointille'], ['texte', 3, y + 0.35, b + ' m', 'petit'], ['texte', p[2][0] + 0.42, 2.5 + k * u * 0.2, k + ' m', 'petit']], question: 'Quelle est l’aire de ce triangle ?', choix: avec(choix(h, b * k / 2, [b * k, b + k, 2 * (b + k), b * k / 2 + b], 2), ' m²'), bonne: b * k / 2 + ' m²', astuce: 'Dessine dans ta tête le rectangle qui entoure le triangle : le triangle en prend exactement la moitié.',
      etapes: [{ t: 'Le rectangle autour : ' + b + ' × ' + k + ' = ' + b * k, d: [['poly', rect(x, y - k * u, b * u, k * u), 'contour']] }, { t: 'Le triangle en est la moitié : ' + b * k / 2 }], fin: 'L’aire : ' + b + ' × ' + k + ' ÷ 2 = ' + b * k / 2 + ' m².' };
  };
  Q.airecoude = function (h) {
    var c = coude(h), A = c.l * c.H, B = (c.L - c.l) * (c.H - c.k), s = A + B, p = c.pts;
    return { id: 'airecoude', donnee: [c.L, c.H, c.l, c.k], dessin: [['poly', p, 'bois']].concat(cotesCoude(c)), question: 'Quelle est l’aire de cette figure ?', choix: avec(choix(h, s, [c.L * c.H, c.L * c.H - s, 2 * (c.L + c.H), A, s + c.k], 2), ' m²'), bonne: s + ' m²', astuce: 'Coupe la figure en deux rectangles, calcule chaque aire, puis additionne.', etapes: [{ t: 'On coupe en deux rectangles.', d: [['trait', p[2][0], p[2][1], p[2][0], p[4][1], 'vif']] }, { t: c.l + ' × ' + c.H + ' = ' + A + ', et ' + (c.L - c.l) + ' × ' + (c.H - c.k) + ' = ' + B }], fin: 'Deux rectangles : ' + A + ' + ' + B + ' = ' + s + ' m².' };
  };
  // les onze patrons du cube, plus quelques faux
  var PATRONS = [['.#..', '####', '.#..'], ['#...', '####', '#...'], ['#...', '####', '.#..'], ['#...', '####', '..#.'], ['#...', '####', '...#'], ['.#..', '####', '..#.'], ['##..', '.###', '.#..'], ['##..', '.###', '..#.'], ['##..', '.###', '...#'], ['##..', '.##.', '..##'], ['###..', '..###']];
  var FAUX = [['###', '###'], ['####', '##..'], ['##.', '###', '#..'], ['#####', '#....'], ['####', '.##.'], ['####.', '...##']];
  // plie le patron : pour chaque carré, le sens (x, y, z) vers lequel sa face regarde
  function plier(d) {
    var c = []; d.forEach(function (l, y) { l.split('').forEach(function (q, x) { if (q === '#') c.push([x, y]); }); });
    var r = {}, file = [[c[0], [0, 0, 1], [1, 0, 0], [0, 1, 0]]], neg = function (v) { return [-v[0], -v[1], -v[2]]; }; r[c[0]] = file[0][1];
    while (file.length) { var f = file.pop(), p = f[0], n = f[1], dr = f[2], b = f[3]; [[1, 0, dr, neg(n), b], [-1, 0, neg(dr), n, b], [0, 1, b, dr, neg(n)], [0, -1, neg(b), dr, n]].forEach(function (m) { var k = [p[0] + m[0], p[1] + m[1]]; if (r[k] || !c.some(function (z) { return z[0] === k[0] && z[1] === k[1]; })) return; r[k] = m[2]; file.push([k, m[2], m[3], m[4]]); }); }
    return c.map(function (z) { return r[z]; });
  }
  function tournerPatron(h, d) { var n = ent(h, 0, 3); d = d.map(function (l) { return l.split(''); }); while (n--) d = d[0].map(function (_, x) { return d.map(function (l) { return l[x]; }).reverse(); }); if (h() < 0.5) d = d.map(function (l) { return l.slice().reverse(); }); return d.map(function (l) { return l.join(''); }); }
  function carres(d) { var c = [], W = d[0].length, u = Math.min(5.4 / W, 4.6 / d.length); d.forEach(function (l, y) { l.split('').forEach(function (q, x) { if (q === '#') c.push(rect(3 + (x - W / 2) * u, 2.5 + (y - d.length / 2) * u, u, u)); }); }); return c; }
  Q.patron = function (h) {
    if (h() < 0.4) { var vrai = h() < 0.5, e = tournerPatron(h, un(h, vrai ? PATRONS : FAUX)); return { id: 'patronvrai', donnee: e, dessin: carres(e).map(function (p) { return ['poly', p, 'bois']; }), question: 'En pliant ce patron, obtient-on un cube ?', choix: ['oui', 'non'], bonne: vrai ? 'oui' : 'non', astuce: 'Choisis un carré pour le fond, puis relève les autres dans ta tête : deux faces tombent-elles au même endroit ?', etapes: [{ t: vrai ? 'Chaque carré trouve sa face.' : 'Deux carrés se retrouvent sur la même face…' }], fin: vrai ? 'Oui : les six carrés ferment les six faces du cube.' : 'Non : deux carrés se recouvrent, et une face reste ouverte.' }; }
    var d = tournerPatron(h, un(h, PATRONS)), c = carres(d), n = plier(d), i = ent(h, 0, 5), o = n.findIndex(function (v) { return v[0] === -n[i][0] && v[1] === -n[i][1] && v[2] === -n[i][2]; }), num = melanger(h, [1, 2, 3, 4, 5, 6]);
    return { id: 'patron', donnee: [d, num, num[i]], dessin: c.map(function (p, k) { return ['poly', p, k === i ? 'bois rouge' : 'bois']; }).concat(c.map(function (p, k) { var m = centre(p); return ['texte', m[0], m[1], String(num[k])]; })), question: 'On plie ce patron pour faire un cube. Quelle face sera à l’opposé de la face ' + num[i] + ' ?', choix: melanger(h, num.filter(function (x) { return x !== num[i] && x !== num[o]; })).slice(0, 3).concat(num[o]).sort().map(String), bonne: String(num[o]), astuce: 'Dans une rangée droite, on saute une face pour trouver celle d’en face. Deux carrés qui se touchent ne sont jamais opposés.',
      etapes: [{ t: 'La face ' + num[i] + ' et la face ' + num[o] + ' ne se touchent jamais.', d: [['poly', c[o], 'plein']].concat([['texte'].concat(centre(c[o]), String(num[o]))]) }], fin: 'Une fois le cube fermé, la face ' + num[o] + ' est à l’opposé de la face ' + num[i] + '.' };
  };
  // les solides : sommets en perspective, arêtes ; les faces se comptent avec la relation d'Euler, revérifiée par le verifier
  function prisme(n, pointe) { var p = [], a = [], i, bas = function (y) { for (i = 0; i < n; i++) { var t = 360 * (i + (n === 4 ? 0.36 : 0.12)) / n * Math.PI / 180; p.push([3 + 1.9 * Math.cos(t), y + 0.62 * Math.sin(t)]); } }; bas(pointe ? 3.9 : 3.95); if (pointe) p.push([3, 0.5]); else bas(1.05); for (i = 0; i < n; i++) { a.push([i, (i + 1) % n]); if (pointe) a.push([i, n]); else a.push([n + i, n + (i + 1) % n], [i, n + i]); } return { p: p, a: a, f: pointe ? n + 1 : n + 2 }; }
  var SOLIDES = [['le cube ou le pavé', 4, 0, 'ce pavé'], ['le prisme', 3, 0, 'ce prisme à base triangulaire'], ['le prisme', 6, 0, 'ce prisme à base hexagonale'], ['le prisme', 5, 0, 'ce prisme à base pentagonale'], ['la pyramide', 4, 1, 'cette pyramide à base carrée'], ['la pyramide', 3, 1, 'cette pyramide à base triangulaire'], ['la pyramide', 6, 1, 'cette pyramide à base hexagonale'], ['la pyramide', 5, 1, 'cette pyramide à base pentagonale']];
  Q.solide = function (h) {
    var s = un(h, SOLIDES), x = prisme(s[1], s[2]), quoi = un(h, ['faces', 'sommets', 'arêtes']), n = { faces: x.f, sommets: x.p.length, 'arêtes': x.a.length }, r = n[quoi];
    var d = [['poly', x.p.slice(0, s[1]), 'voile']].concat(s[2] ? [] : [['poly', x.p.slice(s[1]), 'voile']], x.a.map(function (e) { return ['trait'].concat(x.p[e[0]], x.p[e[1]], 'gros'); }), x.p.map(function (p) { return ['point'].concat(p); }));
    return { id: 'solide', donnee: [s[1], s[2], quoi], dessin: d, question: 'Combien ' + (quoi === 'arêtes' ? 'd’arêtes' : 'de ' + quoi) + ' a ' + s[3] + ' ?', choix: choix(h, r, [n.faces, n.sommets, n['arêtes'], r + 1, r - 1], 1).map(String), bonne: String(r), astuce: quoi === 'faces' ? 'Compte les faces du tour, puis celle du dessous' + (s[2] ? '.' : ' et celle du dessus.') : quoi === 'sommets' ? 'Un sommet est un coin. Compte ceux du bas, puis ceux du haut.' : 'Une arête est un bord. Compte celles du bas, celles du haut, puis celles qui montent.',
      etapes: quoi === 'sommets' ? [{ t: 'Les coins du bas : ' + s[1], d: x.p.slice(0, s[1]).map(function (p) { return ['rond'].concat(p, 0.2, 'vif'); }) }, { t: 'et en haut : ' + (r - s[1]), d: x.p.slice(s[1]).map(function (p) { return ['rond'].concat(p, 0.2, 'vif'); }) }] : quoi === 'faces' ? [{ t: 'Sur les côtés : ' + s[1] + ' faces' }, { t: s[2] ? 'et une dessous' : 'et deux de plus, dessus et dessous' }] : [{ t: 'Autour de la base : ' + s[1] }, { t: s[2] ? 'et ' + s[1] + ' qui montent à la pointe' : 'autant en haut, et autant qui montent' }],
      fin: maj(s[3]) + ' a ' + n.faces + ' faces, ' + n.sommets + ' sommets et ' + n['arêtes'] + ' arêtes.' };
  };
  function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
  // des cubes empilés, vus en perspective : hauteurs[rang du fond vers l'avant][de gauche à droite], jamais cachés tout à fait
  function pile(H) {
    var d = [], n = H.length, m = H[0].length, u = Math.min(5.4 / ((n + m) * 0.866), 4.6 / ((n + m) / 2 + Math.max.apply(0, H.map(function (l) { return Math.max.apply(0, l); }))));
    var P = function (x, y, z) { return [(x - y) * 0.866 * u, (x + y) * 0.5 * u - z * u]; }, tous = [];
    H.forEach(function (l, y) { l.forEach(function (k, x) { for (var z = 0; z < k; z++) d.push(['poly', [P(x, y, z + 1), P(x + 1, y, z + 1), P(x + 1, y + 1, z + 1), P(x, y + 1, z + 1)], 'cube haut'], ['poly', [P(x, y + 1, z + 1), P(x + 1, y + 1, z + 1), P(x + 1, y + 1, z), P(x, y + 1, z)], 'cube gauche'], ['poly', [P(x + 1, y, z + 1), P(x + 1, y + 1, z + 1), P(x + 1, y + 1, z), P(x + 1, y, z)], 'cube droite']); }); });
    d.forEach(function (e) { tous = tous.concat(e[1]); }); var xs = tous.map(function (p) { return p[0]; }), ys = tous.map(function (p) { return p[1]; }), dx = 3 - (Math.min.apply(0, xs) + Math.max.apply(0, xs)) / 2, dy = 2.5 - (Math.min.apply(0, ys) + Math.max.apply(0, ys)) / 2;
    return d.map(function (e) { return [e[0], e[1].map(function (p) { return [p[0] + dx, p[1] + dy]; }), e[2]]; });
  }
  Q.cubes = function (h) {
    var n = ent(h, 2, 3), m = ent(h, 2, 3), H = [], x, y; for (y = 0; y < n; y++) { H.push([]); for (x = 0; x < m; x++) { var max = Math.min(y ? H[y - 1][x] : 4, x ? H[y][x - 1] : 4); H[y].push(x + y ? ent(h, Math.max(1, max - 2), max) : ent(h, 3, 4)); } }
    var t = 0, visibles = 0; H.forEach(function (l, y) { l.forEach(function (k, x) { t += k; for (var z = 0; z < k; z++) if (z === k - 1 || z >= (H[y + 1] ? H[y + 1][x] : 0) || z >= (l[x + 1] || 0)) visibles++; }); });
    var parEtage = [], z; for (z = 0; z < 4; z++) { var c = 0; H.forEach(function (l) { l.forEach(function (k) { if (k > z) c++; }); }); if (c) parEtage.push(c); }
    return { id: 'cubes', donnee: H, dessin: pile(H), question: 'Combien de petits cubes en tout ? Il y en a de cachés sous les autres.', choix: choix(h, t, [visibles, t + 1, t - 1, t + 2], 1).map(String), bonne: String(t), astuce: 'Compte colonne par colonne : une colonne haute de trois cubes en contient trois, même si on ne les voit pas tous.', etapes: parEtage.map(function (c, i) { return { t: (i ? 'à l’étage ' + i : 'tout en bas') + ' : ' + c }; }), fin: 'Étage par étage : ' + parEtage.join(' + ') + ' = ' + t + ' cubes.' };
  };
  Q.volume = function (h) {
    var a = ent(h, 3, 10), b = ent(h, 2, 6), c = ent(h, 2, 6), v = a * b * c, u = Math.min(4 / (a + b * 0.5), 3.6 / (c + b * 0.4)), L = a * u, P = b * u * 0.5, Py = b * u * 0.4, H = c * u, x = 3 - (L + P) / 2, y = 2.5 + (H + Py) / 2;
    return { id: 'volume', donnee: [a, b, c], dessin: [['poly', rect(x, y - H, L, H), 'cube gauche'], ['poly', [[x, y - H], [x + P, y - H - Py], [x + L + P, y - H - Py], [x + L, y - H]], 'cube haut'], ['poly', [[x + L, y - H], [x + L + P, y - H - Py], [x + L + P, y - Py], [x + L, y]], 'cube droite'], ['texte', x + L / 2, y + 0.32, a + ' m', 'petit'], ['texte', x + L + P / 2 + 0.42, y - Py / 2 + 0.2, b + ' m', 'petit'], ['texte', x - 0.45, y - H / 2, c + ' m', 'petit']], question: 'Quel est le volume de cette caisse, en mètres cubes ?', choix: avec(choix(h, v, [a * b, a + b + c, a * b + c, 2 * v, v + a * b], 2), ' m³'), bonne: v + ' m³', astuce: 'Remplis le fond de cubes de 1 mètre, puis compte combien d’étages il faut.', etapes: [{ t: 'Le fond : ' + a + ' × ' + b + ' = ' + a * b + ' cubes' }, { t: c + ' étages : ' + a * b + ' × ' + c + ' = ' + v }], fin: 'Le volume : ' + a + ' × ' + b + ' × ' + c + ' = ' + v + ' m³.' };
  };
  Q.cercle = function (h) {
    var forme = un(h, ['diametre', 'tour', 'disque']), r = forme === 'diametre' ? ent(h, 3, 24) : un(h, forme === 'tour' ? [5, 10, 50, 100] : [1, 2, 3, 10]), d = 2 * r, c = [3, 2.5], R = 2.2, montreR = forme !== 'tour', inverse = forme === 'diametre' && h() < 0.5;
    var des = [['rond', 3, 2.5, R, 'bois'], ['point', 3, 2.5]]; if (forme === 'diametre' ? inverse : !montreR) des.push(['trait', 3 - R, 2.5, 3 + R, 2.5, 'gros'], ['texte', 3, 2.1, d + ' cm']); else des.push(['trait', 3, 2.5, 3 + R, 2.5, 'gros'], ['texte', 3 + R / 2, 2.1, r + ' cm']);
    if (forme === 'diametre') return { id: 'cercle', donnee: [forme, inverse ? d : r, inverse], dessin: des, question: inverse ? 'Le diamètre est écrit. Combien mesure le rayon ?' : 'Le rayon est écrit. Combien mesure le diamètre ?', choix: avec(choix(h, inverse ? r : d, [r, d, 4 * r, r + 2, d + 2], 1), ' cm'), bonne: (inverse ? r : d) + ' cm', astuce: 'Le rayon va du centre au bord. Le diamètre traverse tout le disque en passant par le centre.', etapes: [{ t: 'Un diamètre, c’est deux rayons.', d: [['trait', 3 - R, 2.5, 3, 2.5, 'vif'], ['trait', 3, 2.5, 3 + R, 2.5, 'vif']] }], fin: inverse ? 'Le rayon est la moitié du diamètre : ' + d + ' ÷ 2 = ' + r + ' cm.' : 'Le diamètre est le double du rayon : 2 × ' + r + ' = ' + d + ' cm.' };
    var v = Math.round((forme === 'tour' ? 3.14 * d : 3.14 * r * r) * 100) / 100, arr = function (x) { return Math.round(x * 100) / 100; };
    if (forme === 'tour') return { id: 'cercle', donnee: [forme, d], dessin: des, question: 'Quelle est la longueur du tour de ce cercle ? Prends π = 3,14.', choix: avec(choix(h, v, [arr(3.14 * r), 4 * d, 3 * d, arr(6.28 * d)], 10), ' cm'), bonne: fr(v) + ' cm', astuce: 'Le tour d’un cercle vaut un peu plus de trois fois son diamètre : on multiplie le diamètre par π.', etapes: [{ t: 'Trois diamètres et un petit bout…', d: [['arc', 3, 2.5, R, 0, 359.9]] }], fin: 'Le tour : 3,14 × ' + d + ' = ' + fr(v) + ' cm.' };
    return { id: 'cercle', donnee: [forme, r], dessin: des, question: 'Quelle est l’aire de ce disque ? Prends π = 3,14.', choix: avec(choix(h, v, [arr(6.28 * r), 4 * r * r, arr(3.14 * d * d), arr(3.14 * r)], 10), ' cm²'), bonne: fr(v) + ' cm²', astuce: 'Dessine un carré dont le côté est le rayon. Le disque vaut un peu plus de trois de ces carrés.', etapes: [{ t: 'Un carré de côté ' + r + ' : ' + r + ' × ' + r + ' = ' + r * r, d: [['poly', rect(3, 2.5 - R, R, R), 'plein']] }], fin: 'L’aire : 3,14 × ' + r + ' × ' + r + ' = ' + fr(v) + ' cm².' };
  };
  Q.agrandir = function (h) {
    var k = ent(h, 2, 5), a = ent(h, 2, 5), b = ent(h, 1, 4), aire = h() < 0.5, v = aire ? a * b * k * k : a * k, u = Math.min(3.1 / (a * k), 3.6 / (b * k)), p = rect(0.3, 3.9 - b * u * 1.0, a * u, b * u), q = rect(2.5, 3.9 - b * k * u, a * k * u, b * k * u);
    return { id: 'agrandir', donnee: [k, a, b, aire], dessin: [['poly', p, 'bois'], ['poly', q, 'bois'], ['texte', p[0][0] + a * u / 2, 4.25, a + ' cm', 'petit'], ['texte', 1.1, p[0][1] - 0.4, aire ? a * b + ' cm²' : 'modèle', 'petit'], ['texte', q[0][0] + a * k * u / 2, 4.25, aire ? '× ' + k : '?', 'petit']],
      question: aire ? 'Toutes les longueurs sont multipliées par ' + k + '. L’aire était de ' + a * b + ' cm² : combien devient-elle ?' : 'Le grand rectangle est le petit, agrandi ' + k + ' fois. Combien mesure son grand côté ?', choix: avec(choix(h, v, aire ? [a * b * k, a * b + k, a * b * 2 * k] : [a + k, a * k + 1, a * k * k, a * k - 1], 1), aire ? ' cm²' : ' cm'), bonne: v + (aire ? ' cm²' : ' cm'), astuce: aire ? 'Combien de petits rectangles tiennent dans la largeur du grand ? Et dans sa hauteur ?' : 'Agrandir, c’est multiplier chaque longueur par le même nombre, et non ajouter.',
      etapes: aire ? [{ t: k + ' rangées de ' + k + ' petits rectangles : ' + k * k, d: grille(q, k, k) }] : [{ t: 'Le petit côté tient ' + k + ' fois dans le grand.', d: grille(q, k, 1) }], fin: aire ? 'L’aire est multipliée par ' + k + ' × ' + k + ' = ' + k * k + ' : ' + a * b + ' × ' + k * k + ' = ' + v + ' cm².' : 'On multiplie : ' + a + ' × ' + k + ' = ' + v + ' cm.' };
  };
  function grille(q, n, m) { var d = [], i, L = q[1][0] - q[0][0], H = q[2][1] - q[1][1]; for (i = 1; i < n; i++) d.push(['trait', q[0][0] + L * i / n, q[0][1], q[0][0] + L * i / n, q[3][1], 'vif']); for (i = 1; i < m; i++) d.push(['trait', q[0][0], q[0][1] + H * i / m, q[1][0], q[0][1] + H * i / m, 'vif']); return d; }
  Q.pythagore = function (h) {
    var t = un(h, [[3, 4, 5], [6, 8, 10], [5, 12, 13], [9, 12, 15], [8, 15, 17], [12, 16, 20], [7, 24, 25], [15, 20, 25]]), a = t[0], b = t[1], c = t[2], cote = h() < 0.35, u = Math.min(4.6 / b, 3.6 / Math.max(a, b * 0.35)), H = Math.max(a, b * 0.35) * u, x = 3 - b * u / 2, y = 2.5 + H / 2, p = [[x, y], [x + b * u, y], [x, y - H]], v = cote ? b : c;
    return { id: 'pythagore', donnee: [a, b, c, cote], dessin: [['poly', p, 'bois'], ['poly', rect(x, y - 0.35, 0.35, 0.35), 'contour'], ['texte', x - 0.45, y - H / 2, a + ' m', 'petit'], ['texte', x + b * u / 2, y + 0.33, cote ? '?' : b + ' m', 'petit'], ['texte', x + b * u / 2 + 0.35, y - H / 2 - 0.4, cote ? c + ' m' : '?', 'petit']], question: 'Ce triangle a un angle droit. Combien mesure le côté marqué « ? » ?', choix: avec(choix(h, v, cote ? [c - a, c + a, v + 1, v - 1] : [a + b, b + 1, c + 1, c + 2], 1), ' m'), bonne: v + ' m', astuce: cote ? 'Le carré du grand côté est la somme des deux autres carrés : enlève celui que tu connais.' : 'Multiplie chaque petit côté par lui-même, additionne, puis cherche le nombre qui, multiplié par lui-même, donne ce total.',
      etapes: cote ? [{ t: c + ' × ' + c + ' = ' + c * c + ' et ' + a + ' × ' + a + ' = ' + a * a }, { t: c * c + ' − ' + a * a + ' = ' + b * b }] : [{ t: a + ' × ' + a + ' = ' + a * a + ' et ' + b + ' × ' + b + ' = ' + b * b }, { t: a * a + ' + ' + b * b + ' = ' + c * c }], fin: cote ? b * b + ' = ' + b + ' × ' + b + ' : le côté mesure ' + b + ' m.' : c * c + ' = ' + c + ' × ' + c + ' : le grand côté mesure ' + c + ' m.' };
  };

  function ligne(p) { return p.map(function (a, i) { var b = p[(i + 1) % p.length]; return [a[0], a[1], b[0], b[1]]; }); }
  function d(id, titre, texte, retiens) { return { type: 'question', id: id, titre: titre, texte: texte, retiens: retiens, etapes: [{ id: id }, { id: id }, { id: id }, { id: id }] }; }
  D.ETAPES[9] = ['Le géomètre', 'L’architecte', 'Le savant']; D.PAR_ETAPE[9] = 5;
  D[9] = [
    d('tour', 'Le périmètre', 'Les longueurs sont écrites. Calcule le tour, même quand une longueur se cache.', 'Le périmètre du rectangle : 2 fois la longueur plus la largeur.'),
    d('aire', 'L’aire du rectangle', 'Plus besoin de compter les carreaux un par un : on multiplie.', 'L’aire du rectangle : longueur × largeur.'),
    { type: 'reproduire', miroir: true, titre: 'Le miroir', texte: 'Trace le reflet de la figure de l’autre côté du miroir.', retiens: 'Une figure et son reflet sont à la même distance du miroir, et ils ont la même forme et la même taille.', etapes: [
      { taille: [5, 5], segs: ligne([[1, 0], [4, 1], [4, 3], [2, 4]]) }, { taille: [5, 5], segs: ligne([[0, 1], [2, 0], [2, 2], [4, 3], [1, 4]]) }] },
    d('rapporteur', 'Le rapporteur', 'Le rapporteur mesure les angles en degrés. Lis bien à partir du zéro !', 'Un angle droit mesure 90°. En dessous, l’angle est aigu ; au-dessus, il est obtus.'),
    d('triangle', 'Les angles du triangle', 'Deux angles sont écrits. Trouve le troisième.', 'Les trois angles d’un triangle font toujours 180° à eux trois.'),
    d('solide', 'Faces, sommets, arêtes', 'Un solide a des faces plates, des arêtes et des sommets. Compte aussi ce qui est derrière !', 'Pour ces solides, faces + sommets = arêtes + 2. Essaie avec le cube : 6 + 8 = 12 + 2.'),
    d('cubes', 'Les cubes cachés', 'Des cubes empilés contre un mur. Compte aussi ceux que l’on ne voit pas.', 'Pour compter des cubes empilés, on compte étage par étage ou colonne par colonne.'),
    d('airetriangle', 'L’aire du triangle', 'La base et la hauteur sont écrites. Quelle place prend le triangle ?', 'L’aire du triangle : base × hauteur, divisé par 2.'),
    d('airecoude', 'Couper pour mesurer', 'Une figure compliquée se coupe en rectangles tout simples.', 'Pour l’aire d’une figure compliquée, on la coupe en morceaux que l’on sait calculer.'),
    d('patron', 'Le patron du cube', 'Un patron est un solide déplié à plat. Replie-le dans ta tête !', 'Il existe exactement 11 patrons différents pour fabriquer un cube.'),
    d('volume', 'Le volume', 'Combien de cubes de 1 mètre de côté pour remplir la caisse ?', 'Le volume d’un pavé : longueur × largeur × hauteur.'),
    d('quadrilatere', 'Les angles des polygones', 'Quatre côtés, cinq, six… On peut toujours découper en triangles.', 'Les angles d’un quadrilatère font 360°. Chaque côté de plus ajoute 180°.'),
    d('agrandir', 'Agrandir une figure', 'Quand on agrandit, toutes les longueurs sont multipliées par le même nombre. Et l’aire ?', 'Si les longueurs sont multipliées par 3, l’aire est multipliée par 3 × 3, donc par 9.'),
    d('cercle', 'Le cercle et le nombre π', 'Rayon, diamètre, tour et aire du disque : le nombre π les relie tous.', 'Le tour du cercle : π × diamètre. L’aire du disque : π × rayon × rayon.'),
    d('pythagore', 'Le secret de Pythagore', 'Dans un triangle rectangle, les trois côtés sont liés par une règle vieille de plus de 2 500 ans.', 'Dans un triangle rectangle, le carré du grand côté est la somme des carrés des deux autres.')
  ];
  D[9].forEach(function (x, i) { x.memo = i; });
  D.QUESTIONS = Q; D.plier = plier; D.PATRONS = PATRONS; D.FAUX = FAUX;
  if (node) module.exports = D;
})(this);
