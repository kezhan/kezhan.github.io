/* Les petits mondes calculés du labo de la matière : les billes qui s'attirent (solide, liquide, gaz), l'encre, le mélange à trier, les molécules et leurs attaches, les réactions, le nuage de l'électron, le noyau, le tableau. Aucun dessin ici.
 * Rien n'est écrit d'avance : verifier.js rejoue les simulations et contrôle que ce que dit la page arrive vraiment. Les nombres viennent de outils-jeux/sources.md, « Le labo de la matière ». */
(function (R) {
  'use strict';
  var M = {};
  M.alea = function (g) { g = g >>> 0 || 1; return function () { g = (g + 0x6D2B79F5) >>> 0; var t = Math.imul(g ^ g >>> 15, 1 | g); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }; };
  function normal(h) { return Math.sqrt(-2 * Math.log(1 - h())) * Math.cos(6.283185 * h()); }
  M.melanger = function (l, h) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(h() * (i + 1)), w = l[i]; l[i] = l[j]; l[j] = w; } return l; };
  function borne(v, a, b) { return Math.max(a, Math.min(b, v)); } M.borne = borne;

  /* ---------- les billes : dynamique moléculaire de Lennard-Jones, en deux dimensions. L'unité est la taille d'une bille ; elle ne change jamais.
   * De loin elles s'attirent un peu, de tout près elles se repoussent. Un léger poids les garde en bas. La chaleur est une agitation tirée au hasard (thermostat de Langevin). ---------- */
  var L = 18, H = 13, POIDS = 0.12, PAS = 0.008; M.BOITE = [L, H];
  M.temp = function (t) { var P = [[0, 0.08], [35, 0.27], [45, 0.39], [65, 0.48], [80, 1.1], [100, 1.6]], i; for (i = 1; i < P.length; i++) if (t <= P[i][0]) return P[i - 1][1] + (P[i][1] - P[i - 1][1]) * (t - P[i - 1][0]) / (P[i][0] - P[i - 1][0]); return 1.6; };
  M.billes = function (n) { var l = [], k = 0, r, i, m; for (r = 0; k < n; r++) { m = r % 2 ? 13 : 14; for (i = 0; i < m && k < n; i++) { l.push({ x: 1.2 + i * 1.12 + (r % 2 ? 0.56 : 0), y: 0.6 + r * 0.97, u: 0, v: 0, a: 0, b: 0 }); k++; } } forces(l); return l; };
  function mur(d) { return d < 0.6 ? 60 * (0.6 - d) : 0; }
  function forces(l) {
    var i, j, p, q, dx, dy, d, s, f; for (i = 0; i < l.length; i++) { p = l[i]; p.a = mur(p.x) - mur(L - p.x); p.b = -POIDS + mur(p.y) - mur(H - p.y); }
    for (i = 0; i < l.length; i++) for (j = 0; j < i; j++) { p = l[i]; q = l[j]; dx = p.x - q.x; dy = p.y - q.y; d = dx * dx + dy * dy; if (d > 6.25) continue; d = Math.max(d, 0.64); s = 1 / (d * d * d); f = 24 * s * (2 * s - 1) / d; p.a += f * dx; p.b += f * dy; q.a -= f * dx; q.b -= f * dy; }
  }
  M.agiter = function (l, T, n, h) {
    var c = Math.exp(-0.4 * PAS), s = Math.sqrt(T * (1 - c * c)), i, p; for (; n > 0; n--) { for (i = 0; i < l.length; i++) { p = l[i]; p.u += p.a * PAS / 2; p.v += p.b * PAS / 2; p.x += p.u * PAS; p.y += p.v * PAS; } forces(l); for (i = 0; i < l.length; i++) { p = l[i]; p.u = (p.u + p.a * PAS / 2) * c + s * normal(h); p.v = (p.v + p.b * PAS / 2) * c + s * normal(h); } } return l; };
  M.voisines = function (l) { var S = {}, n = 0, i, j; for (i = 0; i < l.length; i++) for (j = 0; j < i; j++) if (Math.hypot(l[i].x - l[j].x, l[i].y - l[j].y) < 1.5) { S[j + '-' + i] = 1; n++; } return { paires: S, moyenne: 2 * n / l.length }; };
  M.gardees = function (a, b) { var k = Object.keys(a.paires); return k.filter(function (q) { return b.paires[q]; }).length / (k.length || 1); };      // la part des voisines qui sont restées les mêmes

  /* ---------- l'encre : chaque grain avance au hasard. Le pas suit la diffusion de l'eau (Holz, 2000) : 1,30 à 5 °C, 4,75 à 60 °C ---------- */
  M.diffusion = function (c) { return 16.35 * Math.pow((c + 273.15) / 215.05 - 1, 2.063); };
  M.goutte = function (n, h) { var l = [], i; for (i = 0; i < n; i++) l.push({ x: 60 + normal(h) * 5, y: 22 + normal(h) * 5 }); return l; };
  M.remuer = function (l, c, h) { var s = 1.15 * Math.sqrt(M.diffusion(c)); l.forEach(function (p) { p.x += s * normal(h); p.y += s * normal(h); if (p.x < 4) p.x = 8 - p.x; if (p.x > 116) p.x = 232 - p.x; if (p.y < 4) p.y = 8 - p.y; if (p.y > 136) p.y = 272 - p.y; }); return l; };
  M.etale = function (l) { var a = 0, b = 0, s = 0; l.forEach(function (p) { a += p.x / l.length; b += p.y / l.length; }); l.forEach(function (p) { s += (p.x - a) * (p.x - a) / 112 / 112 + (p.y - b) * (p.y - b) / 132 / 132; }); return l.length ? borne(s / l.length / (1 / 6), 0, 1.2) : 0; };      // 0 : une goutte ; 1 : partout pareil
  // un gros grain dans une foule de petites billes : des chocs élastiques, rien d'autre (le mouvement brownien)
  M.foule = function (h) { var l = [], i, w; for (i = 0; i < 70; i++) { do { w = { x: 12 + h() * 316, y: 12 + h() * 216 }; } while (Math.hypot(w.x - 170, w.y - 120) < 44); w.u = normal(h) * 2.4; w.v = normal(h) * 2.4; l.push(w); } return { l: l, g: { x: 170, y: 120, u: 0, v: 0 }, trace: [[170, 120]] }; };
  M.bousculer = function (f) {
    var g = f.g, r = 34, m = 14; function murs(p, q) { if (p.x < q) { p.x = q; p.u = Math.abs(p.u); } if (p.x > 340 - q) { p.x = 340 - q; p.u = -Math.abs(p.u); } if (p.y < q) { p.y = q; p.v = Math.abs(p.v); } if (p.y > 240 - q) { p.y = 240 - q; p.v = -Math.abs(p.v); } }
    g.x += g.u; g.y += g.v; murs(g, 26); f.l.forEach(function (p) { p.x += p.u; p.y += p.v; murs(p, 7); var dx = p.x - g.x, dy = p.y - g.y, d = Math.hypot(dx, dy) || 1; if (d < r) { dx /= d; dy /= d; var v = (p.u - g.u) * dx + (p.v - g.v) * dy; if (v < 0) { var k = 2 * v / (1 + 1 / m); p.u -= k * dx; p.v -= k * dy; g.u += k * dx / m; g.v += k * dy / m; } p.x = g.x + dx * r; p.y = g.y + dy * r; } });
    var t = f.trace[f.trace.length - 1]; if (Math.hypot(t[0] - g.x, t[1] - g.y) > 3) { f.trace.push([g.x, g.y]); if (f.trace.length > 160) f.trace.shift(); } return f; };
  M.energie = function (f) { return f.l.reduce(function (s, p) { return s + p.u * p.u + p.v * p.v; }, 14 * (f.g.u * f.g.u + f.g.v * f.g.v)); };

  /* ---------- le mélange : fer, sable et sel. Chaque outil fait ce que la vraie matière permet, et rien de plus ---------- */
  M.bol = function () { return { fer: 'bol', sable: 'bol', sel: 'bol', eau: '' }; };
  M.outil = function (b, o) {
    if (o === 'aimant') { if (b.fer === 'aimant') return 'Il n’y a plus de fer à attraper. Le sable et le sel ne sont pas attirés par l’aimant.'; b.fer = 'aimant'; return ''; }
    if (o === 'eau') { if (b.eau === 'bol') return 'Il y a déjà de l’eau.'; if (b.sel !== 'bol') return 'Le sel est déjà à part.'; b.eau = 'bol'; b.sel = 'eau'; return ''; }
    if (o === 'filtre') { if (b.sable === 'filtre') return 'Le sable est déjà dans le filtre.'; if (b.eau !== 'bol') return 'À sec, le filtre arrête tous les grains : le sable comme le sel. Et si le sel n’était plus en grains ?'; b.sable = 'filtre'; if (b.fer === 'bol') b.fer = 'filtre'; b.eau = 'bocal'; return ''; }
    if (!b.eau) return 'Le soleil fait partir l’eau. Ici, il n’y a pas d’eau à faire partir.'; if (b.eau === 'air') return 'L’eau est déjà partie dans l’air.';
    if (b.eau === 'bol') { b.eau = ''; b.sel = 'bol'; return 'L’eau est partie, et le sel est revenu… au milieu du sable ! Il faut enlever le sable avant.'; } b.eau = 'air'; b.sel = 'sec'; return ''; };

  /* ---------- les atomes et leurs attaches. Une molécule : a = les atomes [lettre, x, y], l = les attaches [i, j, combien] ---------- */
  M.ATTACHES = { H: 1, O: 2, N: 3, C: 4 }; M.MASSE = { H: 1, C: 12, N: 14, O: 16 };
  M.MOL = {
    H2: { nom: 'dihydrogène', a: [['H', -13, 0], ['H', 13, 0]], l: [[0, 1, 1]] }, O2: { nom: 'dioxygène', a: [['O', -17, 0], ['O', 17, 0]], l: [[0, 1, 2]] }, N2: { nom: 'diazote', a: [['N', -16, 0], ['N', 16, 0]], l: [[0, 1, 3]] },
    H2O: { nom: 'eau', a: [['O', 0, -6], ['H', -23, 12], ['H', 23, 12]], l: [[0, 1, 1], [0, 2, 1]] }, CO2: { nom: 'dioxyde de carbone', a: [['C', 0, 0], ['O', -34, 0], ['O', 34, 0]], l: [[0, 1, 2], [0, 2, 2]] },
    CH4: { nom: 'méthane', a: [['C', 0, 0], ['H', -28, 0], ['H', 28, 0], ['H', 0, -28], ['H', 0, 28]], l: [[0, 1, 1], [0, 2, 1], [0, 3, 1], [0, 4, 1]] }, NH3: { nom: 'ammoniac', a: [['N', 0, 0], ['H', 0, -27], ['H', -23, 14], ['H', 23, 14]], l: [[0, 1, 1], [0, 2, 1], [0, 3, 1]] },
    C3H8: { nom: 'propane', a: [['C', 0, 0], ['C', -34, 0], ['C', 34, 0], ['H', 0, -27], ['H', 0, 27], ['H', -34, -27], ['H', -34, 27], ['H', -61, 0], ['H', 34, -27], ['H', 34, 27], ['H', 61, 0]], l: [[0, 1, 1], [0, 2, 1], [0, 3, 1], [0, 4, 1], [1, 5, 1], [1, 6, 1], [1, 7, 1], [2, 8, 1], [2, 9, 1], [2, 10, 1]] }
  };
  M.mol = function (l) { return { a: l.map(function (q) { return { e: q[0], x: q[1], y: q[2] }; }), l: [] }; };
  M.libres = function (m, i) { return m.l.reduce(function (s, q) { return s - (q[0] === i || q[1] === i ? q[2] : 0); }, M.ATTACHES[m.a[i].e]); };
  M.lier = function (m, i, j) { if (i === j || !M.libres(m, i) || !M.libres(m, j)) return false; var q = m.l.filter(function (k) { return k[0] === i && k[1] === j || k[0] === j && k[1] === i; })[0]; if (q) q[2]++; else m.l.push([i, j, 1]); return true; };
  M.delier = function (m, k) { m.l[k][2]--; if (!m.l[k][2]) m.l.splice(k, 1); };
  M.morceaux = function (m) { var g = m.a.map(function (_, i) { return i; }), k; for (k = 0; k < m.a.length; k++) m.l.forEach(function (q) { g[q[0]] = g[q[1]] = Math.min(g[q[0]], g[q[1]]); }); return g; };
  M.entiere = function (m) { return m.a.length > 1 && m.a.every(function (_, i) { return !M.libres(m, i); }) && M.morceaux(m).every(function (g) { return !g; }); };
  // la même molécule, dans n'importe quel ordre, a la même signature : on relit chaque atome avec ses voisins, plusieurs fois
  M.signature = function (m) { var s = m.a.map(function (q) { return q.e || q[0]; }), k; for (k = 0; k < 4; k++) s = s.map(function (v, i) { return v[0] + '(' + m.l.filter(function (q) { return q[0] === i || q[1] === i; }).map(function (q) { return q[2] + s[q[0] === i ? q[1] : q[0]]; }).sort().join() + ')'; }); return s.sort().join('|'); };
  M.formule = function (m) { var n = {}; m.a.forEach(function (q) { var e = q.e || q[0]; n[e] = (n[e] || 0) + 1; }); return ['C', 'H', 'N', 'O'].filter(function (e) { return n[e]; }).map(function (e) { return e + (n[e] > 1 ? n[e] : ''); }).join('').replace('H3N', 'NH3').replace('H4N2', 'N2H4'); };
  function brut(nom, a, l) { return { nom: nom, a: a.split('').map(function (e) { return [e, 0, 0]; }), l: l }; }
  var CONNUES = Object.keys(M.MOL).map(function (k) { return M.MOL[k]; }).concat([brut('eau oxygénée', 'OOHH', [[0, 1, 1], [0, 2, 1], [1, 3, 1]]), brut('éthane', 'CCHHHHHH', [[0, 1, 1], [0, 2, 1], [0, 3, 1], [0, 4, 1], [1, 5, 1], [1, 6, 1], [1, 7, 1]]), brut('éthylène', 'CCHHHH', [[0, 1, 2], [0, 2, 1], [0, 3, 1], [1, 4, 1], [1, 5, 1]]), brut('acétylène', 'CCHH', [[0, 1, 3], [0, 2, 1], [1, 3, 1]])]); M.CONNUES = CONNUES;
  M.nommer = function (m) { var s = M.signature(m), q = CONNUES.filter(function (k) { return M.signature(k) === s; })[0]; return q ? q.nom : ''; };
  // la forme : les attaches ont une longueur, les atomes se repoussent un peu, et l'eau reste coudée (104,5°)
  M.detendre = function (m, tient) {
    var g = M.morceaux(m); m.a.forEach(function (p, i) { p.a = (180 - p.x) * 0.0012; p.b = (118 - p.y) * 0.0012; }); function tirer(i, j, d, k) { var p = m.a[i], q = m.a[j], dx = q.x - p.x || 0.1, dy = q.y - p.y || 0.1, w = Math.hypot(dx, dy), f = k * (w - d) / w; p.a += f * dx; p.b += f * dy; q.a -= f * dx; q.b -= f * dy; }
    var vois = m.a.map(function (_, i) { return m.l.filter(function (q) { return q[0] === i || q[1] === i; }).map(function (q) { return q[0] === i ? q[1] : q[0]; }); }), coude = {};
    m.a.forEach(function (p, i) { var v = vois[i]; v.forEach(function (j) { coude[i + '-' + j] = coude[j + '-' + i] = 1; }); if (v.length !== 2 || p.e === 'H') return; coude[v[0] + '-' + v[1]] = coude[v[1] + '-' + v[0]] = 1; tirer(v[0], v[1], 96 * (p.e === 'C' ? 1 : Math.sin(52.25 / 57.2958)), 0.25); });
    m.a.forEach(function (_, i) { for (var j = 0; j < i; j++) { if (coude[i + '-' + j]) continue; var w = Math.hypot(m.a[i].x - m.a[j].x, m.a[i].y - m.a[j].y), meme = g[i] === g[j], d = meme ? 105 : 74; if (w < d) tirer(i, j, d, meme ? 0.035 : 0.05); } });
    m.l.forEach(function (q) { tirer(q[0], q[1], 48, 0.3); });
    var bouge = 0; m.a.forEach(function (p, i) { if (i === tient) return; p.x = borne(p.x + borne(p.a, -6, 6), 24, 336); p.y = borne(p.y + borne(p.b, -6, 6), 24, 214); bouge += Math.abs(p.a) + Math.abs(p.b); }); return bouge; };

  /* ---------- les réactions : les mêmes atomes, avant et après ---------- */
  M.REACTIONS = [{ avant: ['H2', 'H2', 'O2'], apres: ['H2O', 'H2O'] }, { avant: ['CH4', 'O2', 'O2'], apres: ['CO2', 'H2O', 'H2O'] }];
  M.compter = function (l) { var n = {}; l.forEach(function (k) { M.MOL[k].a.forEach(function (q) { n[q[0]] = (n[q[0]] || 0) + 1; }); }); return n; };
  M.peser = function (l) { var n = M.compter(l); return Object.keys(n).reduce(function (s, k) { return s + n[k] * M.MASSE[k]; }, 0); };
  M.EQUATIONS = [{ g: ['H2', 'O2'], d: ['H2O'], n: [2, 1, 2] }, { g: ['N2', 'H2'], d: ['NH3'], n: [1, 3, 2] }, { g: ['C3H8', 'O2'], d: ['CO2', 'H2O'], n: [1, 5, 3, 4] }];
  M.cotes = function (q, n) { function cote(l, d) { var s = []; l.forEach(function (k, i) { for (var j = 0; j < n[d + i]; j++) s.push(k); }); return s; } var a = cote(q.g, 0), b = cote(q.d, q.g.length); return { g: a, d: b, ng: M.compter(a), nd: M.compter(b) }; };
  M.egal = function (q, n) { var c = M.cotes(q, n), l = Object.keys(M.compter(q.g.concat(q.d))); return n.every(function (v) { return v > 0; }) && l.every(function (k) { return c.ng[k] === c.nd[k]; }); };

  /* ---------- le tableau. Les sous-couches se remplissent dans l'ordre de n + l, puis de n (règle de Klechkowski ou de Madelung) ---------- */
  M.SYMBOLES = 'H He Li Be B C N O F Ne Na Mg Al Si P S Cl Ar K Ca Sc Ti V Cr Mn Fe Co Ni Cu Zn Ga Ge As Se Br Kr Rb Sr Y Zr Nb Mo Tc Ru Rh Pd Ag Cd In Sn Sb Te I Xe Cs Ba La Ce Pr Nd Pm Sm Eu Gd Tb Dy Ho Er Tm Yb Lu Hf Ta W Re Os Ir Pt Au Hg Tl Pb Bi Po At Rn Fr Ra Ac Th Pa U Np Pu Am Cm Bk Cf Es Fm Md No Lr Rf Db Sg Bh Hs Mt Ds Rg Cn Nh Fl Mc Lv Ts Og'.split(' ');
  M.NOMS = 'hydrogène hélium lithium béryllium bore carbone azote oxygène fluor néon sodium magnésium aluminium silicium phosphore soufre chlore argon potassium calcium'.split(' ');
  M.FAMILLE = [1, 0, 1, 2, 3, 4, 3, 2, 1, 0, 1, 2, 3, 4, 3, 2, 1, 0, 1, 2];      // le nombre d'attaches habituel, de l'hydrogène au calcium
  M.COUCHES = (function () { var l = [], n, k; for (n = 1; n < 8; n++) for (k = 0; k < 4 && k < n; k++) l.push({ n: n, l: k, cases: 2 * k + 1, ligne: n + (k > 1 ? k - 1 : 0) }); return l.filter(function (q) { return q.ligne < 8; }).sort(function (a, b) { return a.n + a.l - b.n - b.l || a.n - b.n; }); })();
  M.remplir = function (z) { return M.COUCHES.map(function (q) { var k = Math.min(z, 2 * q.cases); z -= k; return k; }); };
  M.place = function (z) { var i = 0, k = z; while (k > 2 * M.COUCHES[i].cases) { k -= 2 * M.COUCHES[i].cases; i++; } var q = M.COUCHES[i], col = q.l === 0 ? k : q.l === 1 ? 12 + k : q.l === 2 ? 2 + k : 2 + k; if (z === 2) col = 18; return { ligne: q.ligne, col: col, bloc: q.l, couche: i }; };
  M.longueurs = [1, 2, 3, 4, 5, 6, 7].map(function (n) { return M.COUCHES.reduce(function (s, q) { return s + (q.ligne === n ? 2 * q.cases : 0); }, 0); });
  M.fin = function (z) { var s = 0, i; for (i = 0; i < 7; i++) { s += M.longueurs[i]; if (s > z) return s; } return 118; };

  /* ---------- l'électron de l'hydrogène : là où on le trouve, tiré selon la vraie loi (densité e^(−2r), r en rayons de Bohr) ---------- */
  M.trouver = function (h) { var r = -0.5 * Math.log((1 - h()) * (1 - h()) * (1 - h())), c = 2 * h() - 1, w = 6.283185 * h(), s = Math.sqrt(1 - c * c); return { x: r * s * Math.cos(w), y: r * s * Math.sin(w), r: r }; };

  /* ---------- le noyau : les assemblages stables, jusqu'au calcium (nombre de neutrons pour chaque nombre de protons) ---------- */
  M.STABLES = [[], [0, 1], [1, 2], [3, 4], [5], [5, 6], [6, 7], [7, 8], [8, 9, 10], [10], [10, 11, 12], [12], [12, 13, 14], [14], [14, 15, 16], [16], [16, 17, 18, 20], [18, 20], [18, 20, 22], [20, 22], [20, 22, 23, 24, 26, 28]];
  M.tient = function (p, n) { return !!M.STABLES[p] && M.STABLES[p].indexOf(n) >= 0; };
  M.attendre = function (l, h) { return l.map(function (v) { return v && h() < 0.5; }); };      // une demi-vie : pour chaque noyau encore là, une chance sur deux
  if (typeof module !== 'undefined') module.exports = M; else R.Monde = M;
})(typeof window === 'undefined' ? this : window);
