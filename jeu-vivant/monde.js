/* Les petits mondes calculés du labo : la sélection, la dérive, la matière de l'étang, l'oxygène dans la peau, la plaie, l'arbre des parentés, les vrais morceaux d'ADN. Aucun dessin ici.
 * Ce sont de vraies simulations, très simplifiées ; rien n'est écrit d'avance. node jeu-vivant/verifier.js les rejoue des centaines de fois et contrôle que ce que dit la page arrive vraiment.
 * Simplifications dites à l'enfant : la petite bête est inventée, elle a un seul parent, et ses petits lui ressemblent à une petite différence près, tirée au hasard, sans direction. */
(function (R) {
  'use strict';
  var M = {};
  M.alea = function (g) { g = g >>> 0 || 1; return function () { g = (g + 0x6D2B79F5) >>> 0; var t = Math.imul(g ^ g >>> 15, 1 | g); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }; };
  function normal(h) { return Math.sqrt(-2 * Math.log(1 - h())) * Math.cos(6.283185 * h()); }
  function borne(v) { return Math.max(0, Math.min(1, v)); }
  function melanger(l, h) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(h() * (i + 1)), w = l[i]; l[i] = l[j]; l[j] = w; } return l; } M.melanger = melanger;
  M.moyenne = function (l) { return l.reduce(function (s, v) { return s + v; }, 0) / (l.length || 1); };

  /* ---------- la sélection. Une population est une liste de couleurs, de 0 (clair) à 1 (foncé) ; le sol a une couleur aussi ---------- */
  M.ECART = 0.07;      // la petite différence entre un petit et son parent
  M.peuple = function (n, h) { var l = [], i; for (i = 0; i < n; i++) l.push((i + h()) / n); return melanger(l, h); };      // au départ, il y a de tout
  M.naitre = function (survivants, n, ecart, h) { var l = [], i; for (i = 0; i < n; i++) l.push(borne(survivants[i % survivants.length] + ecart * normal(h))); return melanger(l, h); };
  // l'oiseau calculé : il attrape la moitié des bêtes. Plus une bête se voit sur le sol, plus elle risque d'être prise ; mais ce n'est jamais sûr
  M.chasser = function (l, sol, h) { l = l.slice(); for (var k = Math.floor(l.length / 2); k > 0; k--) { var p = l.map(function (v) { var d = Math.abs(v - sol); return 0.02 + d * d; }), s = p.reduce(function (a, b) { return a + b; }, 0) * h(), i = 0; while (i < l.length - 1 && (s -= p[i]) > 0) i++; l.splice(i, 1); } return l; };
  M.generation = function (l, sol, ecart, h) { return M.naitre(M.chasser(l, sol, h), l.length, ecart, h); };

  /* ---------- la dérive : ni oiseau ni avantage. Chaque petit prend la couleur d'un parent tiré au sort ---------- */
  M.derive = function (l, h) { return l.map(function () { return l[Math.floor(h() * l.length)]; }); };
  M.pareils = function (l) { return l.every(function (v) { return v === l[0]; }); };

  /* ---------- la matière de l'étang : 100 parts, qui passent d'une boîte à l'autre. m : sels minéraux, a : algues, d : daphnies, p : épinoches, h : hérons, r : restes ---------- */
  M.etang = function () { return { m: 25, a: 32, d: 14, p: 8, h: 3, r: 18 }; };
  M.saison = function (e, decomposeurs, jours) {
    for (var i = 0; i < jours; i++) { var t = 0.05, pousse = 0.0495 * e.a * e.m / (e.m + 8), broute = 0.0016071 * e.a * e.d, peche = 0.0032143 * e.d * e.p, prise = 0.005 * e.p * e.h, ma = 0.015 * e.a, md = 0.025714 * e.d, mp = 0.03 * e.p, mh = 0.04 * e.h, pourri = decomposeurs ? 0.066667 * e.r : 0;
      e.m += t * (pourri - pousse); e.a += t * (pousse - broute - ma); e.d += t * (broute - peche - md); e.p += t * (peche - prise - mp); e.h += t * (prise - mh); e.r += t * (ma + md + mp + mh - pourri); } return e; };
  M.total = function (e) { return e.m + e.a + e.d + e.p + e.h + e.r; };

  /* ---------- l'oxygène traverse la peau : des grains qui bougent au hasard ; mouillée, la peau les laisse passer ---------- */
  M.PEAU = 150; M.air = function (n, h) { var l = []; for (var i = 0; i < n; i++) l.push({ x: h() * 360, y: 20 + h() * (M.PEAU - 30), dedans: false }); return l; };
  // e = { l, mouille: 0 à 1, passe } ; un pas = un trentième de seconde. Un grain passé est emporté par le sang, puis un autre arrive de l'eau
  M.respirer = function (e, h) { e.l.forEach(function (g) { if (g.dedans) { g.x += 3; g.y += (195 - g.y) * 0.1; if (g.x > 400) { g.dedans = false; g.x = h() * 360; g.y = 10; } return; } g.x = Math.max(4, Math.min(356, g.x + (h() - 0.5) * 14)); var y = g.y + (h() - 0.5) * 26; if (y > M.PEAU) { if (h() < e.mouille * e.mouille * 0.5) { g.dedans = true; e.passe++; } else y = 2 * M.PEAU - y; } g.y = Math.max(8, y); }); return e; };

  /* ---------- la plaie : un pavage de cellules et un trou. Une cellule du bord glisse dans le trou ; derrière elle, une autre se divise et prend la place ---------- */
  M.pave = function () { var l = [], i, j; for (j = 0; j < 6; j++) for (i = 0; i < 7; i++) { var x = 30 + i * 50 + (j % 2 ? 25 : 0), y = 27 + j * 49; l.push({ x: x, y: y, plein: Math.hypot(x - 180, y - 150) > 82, neuf: 0 }); } return l; };
  M.voisins = function (l, i) { var a = l[i]; return l.map(function (b, j) { return j; }).filter(function (j) { return j !== i && Math.hypot(l[j].x - a.x, l[j].y - a.y) < 62; }); };
  M.glisser = function (l, i) { if (!l[i].plein) return -1; var v = M.voisins(l, i).filter(function (j) { return !l[j].plein; }).sort(function (a, b) { return Math.hypot(l[a].x - l[i].x, l[a].y - l[i].y) - Math.hypot(l[b].x - l[i].x, l[b].y - l[i].y); }); if (!v.length) return -1; l[v[0]].plein = true; return v[0]; };
  M.trous = function (l) { return l.filter(function (q) { return !q.plein; }).length; };

  /* ---------- l'arbre des parentés. Un nœud est un ancêtre commun ; `depuis` : ce que dit la source, en millions d'années ---------- */
  M.ARBRE = { id: 'os', nom: 'un poisson à os', depuis: 'il y a plus de 420 millions d’années', a: 'truite', b: { id: 'pattes', nom: 'un animal à quatre pattes', depuis: 'il y a plus de 337 millions d’années', a: 'grenouille', b: { id: 'oeuf', nom: 'un animal dont l’œuf tient hors de l’eau', depuis: 'il y a plus de 318 millions d’années', a: 'poule', b: { id: 'lait', nom: 'un petit animal à poils, qui donnait du lait', depuis: 'il y a des dizaines de millions d’années : la date est encore discutée', a: 'souris', b: { id: 'singe', nom: 'un grand singe disparu, ni chimpanzé ni humain', depuis: 'il y a environ 6 à 8 millions d’années', a: 'chimpanze', b: 'humain' } } } } };
  M.feuilles = function (n, tourne) { if (typeof n === 'string') return [n]; var a = M.feuilles(n.a, tourne), b = M.feuilles(n.b, tourne); return tourne && tourne[n.id] ? b.concat(a) : a.concat(b); };
  M.commun = function (n, u, v) { if (typeof n === 'string') return null; var f = M.feuilles(n); if (f.indexOf(u) < 0 || f.indexOf(v) < 0) return null; return M.commun(n.a, u, v) || M.commun(n.b, u, v) || n; };
  // le dessin : la place des feuilles et de chaque ancêtre. Le temps monte ; toutes les feuilles sont en haut, parce que toutes vivent aujourd'hui
  M.planter = function (tourne) { var f = M.feuilles(M.ARBRE, tourne), l = [], pas = 360 / f.length; function poser(n) { if (typeof n === 'string') return { x: pas * (f.indexOf(n) + 0.5), y: 84, feuille: n, n: 0 }; var a = poser(n.a), b = poser(n.b), rang = Math.max(a.n, b.n) + 1, o = { x: (a.x + b.x) / 2, y: 84 + rang * 38, id: n.id, noeud: n, a: a, b: b, n: rang }; l.push(o); return o; } var racine = poser(M.ARBRE); return { racine: racine, noeuds: l, feuilles: f, pas: pas }; };

  /* ---------- un vrai morceau d'ADN : 300 lettres du gène BRCA1, chez onze mammifères. Source et méthode : outils-jeux/sources.md. TOUT : les mêmes comptes sur 2 558 lettres ---------- */
  M.ADN = {
    humain: 'ATAGCAGCATTCAGAAAGTTAATGAGTGGTTTTCCAGAAGTGATGAACTGGATGACTCACATGATGGGGAGTTGAATCAAATGCCAAAGTAGCTGATGTAGACGTTCTAAATGAGGTAGATTCTGGTTCTTCAGAGAAAATAGACTTACTGGCCAGTGATCCTCATGAGGCTTTAATATGTGAAAGAGTTCACTCCAAATCAGTAGAGAGTAATATTGAAGACAAAATATTTGGGAAAACCTATCGGAAGAAGGCAAGCCTCCCCAACTTAAGCCATGTAACTGAAATTATAGGAGCATT',
    chimpanze: 'ATAGCAGCATTCAGAAAGTTAATGAGTGGTTTTCCAGAAGTGATGAACTGGATGACTCACATGATGGGGGGTTGAATCAAATGCCAAAGTAGCTGATGTAGACGTTCTAAATGAGGTAGATTCTGGTTCTTCAGAGAAAATAGACTTACTGGCCAGCGATCCTCATGAGGCTTTAATATGTGAAAGAGTTCACTCCAAATCAGTAGAGAGTAATACTGAAGACAAAATATTTGGGAAAACCTATCGGAGGAAGGCAAGCCTCCCCAACTTAAGCCATGTAACTGAAATTATAGGAGCATT',
    macaque: 'ATAGCAGCATTCAGAAAGTTAATGAGTGGTTTTCCAGAAGTGATGAACTGGATGACTCACATGATGGGGGGTTGAATCAAATGCCAAAGTAGCTGATGTAGACGTTCTAAATGAGGTAGATTCTGGTTCTTCAGAGAAAATAGACTTACTGGCCAGTGATCCTCATGAGCCTTTAATATGTGAAAGAGTTCACTCCAGTTCAGTAGAGAGTAATATTAAAGACAAAATATTTGGGAAAACCTATCGGAGGAAGGCAAACCTTCCCAATTTAAGCCATGTAACTGAAATTATAGGAGCACT',
    souris: 'ATAGCAGCGTTCAGAAAGTTAATGAGTGGTTTTCCAGAACTGGTGAAATGGACAGCGCATCTGCCAGGAGGCCGAGTCAAATGCTGAAGCAGCTGTTGTGGAAGTTTCAAACGAAGTGGATTTTAGTTCTTCAAGGAAAACAGACTTAGTAACCCCCGACCCCCATCATACTTTAATGTGTGGAAGAGACTTCTCCAAACCAGTAGAGGATAATATCAGTGATAAAATATTTGGGAAATCCTATCAGAGAAAGGGAAGCCGCCCTCACCTGAACCATGTGACTGAAATTATAGGCACATT',
    chien: 'ATAGTAGCATACGGAAAGTTAATGAGTGGTTTTCCAGAAGTGACGAAATAGATGATTCACATGACAGAGGATTGAATTGAATACTGAAGTAGGTGGTGCAGAAGTTCCAAATGAAGTGGGTTCTGGTTCTTCTGAGAAAATAGACTTAATGGCCAGTGATCCTCAGGATGCTTTCATATGTGAAAGAGTCCACACCAAGCCAGTAGGAGGTAATATCGAAGATAAAATATTTGGAAAAACCTATCGGAGGAAGGCAAGCCTCCCTAAGGTGAGCCACACAACTGAAACTATAGGAGCGTG',
    chat: 'ATAGTAGCATACAGAAAGTTAATGAGTGGTTTTCCAGAAGTGATGAAATGGATGACTCACATGATGAGGGATTGAATCGAATCCTGGAGTAGCTGGTGCAGAAGTTCCAAATGTAGTGGATTCTGGTTCTTCTGAGAAAATAGACTTAATGGCCAGTGATCCTCATGATGCTTTGATATGTGAAAGAGTTCACACCAAACCAGTAGAGAGTAATATTGAAGATAAAATATTTGGGAAAACCTATCGGAGGAAGGCAAGCCTTCCTAACTTGAGCCACACAAGTGAAATTATAGGAGCATG',
    baleine: 'ATAGTCGCATACAGAAAGTTAATGAATGGTTTTCCAGAAGTGATGAAATGAACGACTCACGTGATGGGGGATTGAATCAAACACTGAAGTAGCTTGTGCAGAAGTTCCAAAGGAAGTTGATTTGGGTTCTTCAGAGAAAATAGACTTAATGGCCAGTGATCCTCATGGTGCTTTAATACGTGAAAGAGTCCACTCCAAACCAGTAGAGAGTAATATTGAAGATAAAATATTTGGGAAAACCTATCGGAGGAAGGCAAGCCTCCCTAACTTGAGCCACATAGCTGAAATTATAGGAGCATC',
    hippo: 'ATAGTAGCATACAGAAAGTTAATGAATGGTTTTCCAGGAGTGGCGAGATGGACGACTTATGTGTTAAGGGGTTGAATCAAATACTGAAGTAGCTGGTGCAGAAGTTCCAAATGAAATTGATTTGGGTTCTTCAGAGAAAATAGATTTAATGGCCCGTGACCCTCGTGGTGCCTTAATACGTGAAAGAGTCCACGCCAAACCAGTAGAGAGTAATATTGAAGATAAAATATTTGGGAAAACCTATCGGAGGAAGGCAAGCCTCCCTAACTTGAGCCACATAGCTGAAATTAAAGGAGCATC',
    vache: 'ATAATAGCATACAGAAAGTTAATGACTGGTTTTCCAGAAGTGATGAAATAGATGACTCGTGCGATGGGGGGTTGAATCAAATAATGAAGTAGCTGGTGCAGAAATTCCAAATAAAGTAGATTCAGGTTCTTCAGAGAAAATCAACTTAATGGCCAGTGATCCTCATGGTACTTTAATACACGAAAGAGTCCACTCCAAACCCGTAGAGAGTAATATTGAAGATAAAATATTTGGGAAAACCTATCGGAGGAAGTCAAGTCTCCCTAACTTCAGCCACATAGCTGAAATTCTAGGCGCATT',
    dugong: 'ATAGTAGCATTCAGAAAGTTAATGAGTGGTTTTTCAGAAGTGATGGCCTGGATGACTTGCATGATAAGGGGTTGAGTCAAATGCAGAAGTAGCTGGTGCTGAAGTTCCAGAAGAAGTACATTCTAGTTCTTCAGAGAAAATAGACTTAATGGCTAGTGATCCTCATAGTGCTTTAATATGTGAAAGAGTCCTCTTCAAACCAGCAGAAAGTAACATTGAAGATAAAATATTTGGGAAAACCTATCGGAGGAAGGCAATTCTCCCTCATTTGAGCCATGTAACTGAAATTATAGGAGCTGT',
    elephant: 'ATAGTAGCATTCAGAAAGTTAATGAGTGGTTTTTCAGAAGTGACGGCCTGGATGTCTTAAATGATGAGGGGCTGAATCCAGTGCAGAAGTAGCTGGTGCAGAAGTTCCAAATGAAGTACATTCTAATTCTTCAGAGAAAATAGACCTAATGGCCAGTGATCTGCATGGTGCTTTAATATGTGAAAGAGTCCCCTCCAAACCAGCAGAAAGTAACATCGAAGATAAAATATTTGGGAAAACCTATCGGAGGAAGGCAGGTATGTCTCATTTGAGCCACATAACTGAAATTATGGGAGCTAT'
  };
  M.TOUT = { lettres: 2558, 'baleine hippo': 194, 'baleine vache': 277, 'baleine dugong': 371, 'dugong elephant': 196, 'dugong hippo': 404, 'humain chimpanze': 21, 'humain macaque': 107, 'humain chien': 455, 'humain souris': 649, 'humain chat': 412 };
  M.differences = function (a, b) { var u = M.ADN[a], v = M.ADN[b], l = []; for (var i = 0; i < u.length; i++) if (u[i] !== v[i]) l.push(i); return l; };
  if (typeof module !== 'undefined') module.exports = M; else R.Monde = M;
})(typeof window === 'undefined' ? this : window);
