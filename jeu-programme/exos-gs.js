/* Les exercices de la grande section de maternelle : même forme que exos.js, mais rien à lire. La voix dit la consigne ; les réponses sont des dessins, ou des chiffres avec leurs jetons.
 * Un seul geste de plus (gestes.js) : panier, où l'on pose des objets un par un. Chaque question est refaite, d'après ce que voit l'enfant, par outils/refaire-gs.js.
 * Dans les dessins, chaque objet à compter est un groupe de classe « o » : c'est ce que compte le contrôle. */
(function (monde) {
  'use strict';
  var O = monde.Exos, U = O.outils, X = O.X, D = O.dessins, r = U.r, un = U.un, mel = U.mel, serie = U.serie, jusqua = U.jusqua, varies = U.varies, choix = U.choix, rect = U.rect, trait = U.trait, mot = U.mot, a = U.a, cible = U.cible, E = U.E, C = O.COULEURS, rond = D.rond, forme = D.forme, svg = O.svg;

  /* ---------- les petits objets, chacun dans un carré de 40 ---------- */
  var FEUILLE = 'M20 10q3-8 11-7-1 8-11 7z';
  function pomme(c) { return forme('M20 12c-6-5-16-2-16 9 0 9 7 16 12 16 2 0 3-1 4-1s2 1 4 1c5 0 12-7 12-16 0-11-10-14-16-9z', c || '#e2543b') + trait(20, 12, 21, 5, '#6b4a2a', 3) + forme(FEUILLE, '#5fb35a', E, 1.5) + '<path d="M9 19q1-5 5-6" fill="none" stroke="#fff" stroke-width="2.500" opacity=".6"/>'; }
  var PETITS = {
    pomme: ['pomme', 'pommes', 'f', pomme], 
    fleur: ['fleur', 'fleurs', 'f', function (c) { return trait(20, 24, 20, 38, '#4c9a4f', 3.5) + serie(5, function (i) { var g = i * Math.PI * 0.4; return rond((20 + 9 * Math.sin(g)).toFixed(1), (15 - 9 * Math.cos(g)).toFixed(1), 6, c || '#ef8fb1', E, 1.8); }).join('') + rond(20, 15, 5, '#ffd44d', E, 1.8); }],
    poisson: ['poisson', 'poissons', 'm', function (c) { return forme('M27 20l10-9v18z', c || '#f5a13a') + '<ellipse cx="17" cy="20" rx="14" ry="10" fill="' + (c || '#f5a13a') + '" stroke="' + E + '" stroke-width="2.500"/>' + rond(10, 17, 2.4, E) + '<path d="M18 13q5 7 0 14" fill="none" stroke="#fff" stroke-width="2.500" opacity=".7"/>'; }],
    papillon: ['papillon', 'papillons', 'm', function (c) { return forme('M20 20C12 4 2 6 4 15c1 5 8 6 16 5zM20 20C28 4 38 6 36 15c-1 5-8 6-16 5z', c || '#8f7ae0') + forme('M20 20c-9 0-13 5-10 11 3 5 9 0 10-11zM20 20c9 0 13 5 10 11-3 5-9 0-10-11z', '#c5b8f5') + trait(20, 12, 20, 33, E, 3.5); }],
    ballon: ['ballon', 'ballons', 'm', function (c) { return trait(20, 30, 20, 39, E, 1.8) + '<ellipse cx="20" cy="16" rx="12" ry="14" fill="' + (c || '#2f8fd0') + '" stroke="' + E + '" stroke-width="2.500"/>' + '<ellipse cx="15" cy="11" rx="3" ry="4.500" fill="#fff" opacity=".6"/>'; }],
    cube: ['cube', 'cubes', 'm', function (c) { return rect(6, 12, 22, 22, c || '#f2a52b', E, 2.5) + forme('M6 12l7-7h22l-7 7z', '#ffe0a0') + forme('M28 12l7-7v22l-7 7z', '#c97f12'); }]
  }, SORTES = ['pomme', 'fleur', 'poisson', 'papillon', 'ballon'];
  function petit(s, x, y, e, c) { return '<g class="o ' + s + '" transform="translate(' + x + ' ' + y + ')' + (e && e !== 1 ? ' scale(' + e + ')' : '') + '">' + PETITS[s][3](c) + '</g>'; }
  function nom(s, n) { return PETITS[s][n > 1 ? 1 : 0]; }
  function une(s) { return PETITS[s][2] === 'f' ? 'une' : 'un'; }
  function de(s) { return 'de ' + PETITS[s][1]; }
  // n objets posés sans ordre, jamais l'un sur l'autre : des cases tirées au hasard, un peu décalées
  function tas(s, n, l, h, e, c) {
    e = e || 1; var P = 46 * e, nx = Math.floor(l / P), ny = Math.floor(h / P), dx = l / nx, dy = h / ny; if (n > nx * ny) throw new Error('trop d’objets : ' + n); return mel(serie(nx * ny, function (i) { return i; })).slice(0, n).map(function (i) { return petit(s, Math.round(i % nx * dx + (dx - 40 * e) * Math.random()), Math.round(Math.floor(i / nx) * dy + (dy - 40 * e) * Math.random()), e, c); }).join('');
  }
  function champ(l, h, d) { return svg(l, h, rect(2, 2, l - 4, h - 4, '#fff', '#cfdcec', 3, 18) + a(8, 8, d)); }
  // une carte de nombre : le chiffre, et ses jetons rangés par cinq
  function jetons(n, y) { return serie(n, function (i) { return '<circle class="j" cx="' + (17 + i % 5 * 16.5) + '" cy="' + (y + Math.floor(i / 5) * 16) + '" r="6.500" fill="' + (i < 5 ? '#e2543b' : i < 10 ? '#2f8fd0' : '#3fa66a') + '"/>'; }).join(''); }
  function carte(n) { return { v: svg(100, 104, mot(50, 48, n, 50) + a(n < 5 ? (5 - n) * 8.25 : 0, 0, jetons(n, 66))), n: String(n) }; }
  function chiffre(n) { return { v: svg(100, 84, mot(50, 65, n, 68)), n: String(n) }; }
  // les bonnes et les fausses cartes : les voisins d'abord
  function nombres(n, min, max, f, plus) { var v = [n - 1, n + 1, n - 2, n + 2, n + 3].filter(function (x) { return x >= min && x <= max; }).slice(0, 3); return choix((f || carte)(n), mel(v).slice(0, 2).map(f || carte), plus); }
  function compte(n) { return serie(n, function (i) { return i + 1; }).join(', '); }

  /* ===== découvrir les nombres ===== */
  X.compterG = function (k) { var n = [r(3, 5), r(5, 7), r(6, 9), r(8, 10), r(10, 12)][k], s = un(SORTES); return nombres(n, 1, 12, carte, { dit: 'Combien y a-t-il ' + de(s) + ' ?', vue: champ(316, 156, tas(s, n, 300, 140)), aide: 'On touche chaque ' + nom(s, 1) + ' une seule fois, en comptant : ' + compte(n) + '.' }); };
  X.construireG = function (k) {
    var n = [r(2, 4), r(4, 6), r(6, 8), r(8, 10), r(5, 9)][k], s = un(SORTES), t = un(SORTES.filter(function (x) { return x !== s; }));
    return { type: 'panier', sorte: s, bon: n, reserve: Math.min(12, n + r(2, 3)), dit: k === 4 ? 'Mets dans le panier autant ' + de(s) + ' que ' + de(t) + '.' : 'Mets ' + n + ' ' + nom(s, n) + ' dans le panier.', vue: k === 4 ? champ(316, 104, tas(t, n, 300, 88, 0.9)) : '', aide: 'Il faut ' + n + ' ' + nom(s, n) + ' : ' + compte(n) + '.' };
  };
  function boites(t) { var L = t.length > 2 ? 150 : 158; return svg(320, t.length > 2 ? 320 : 170, t.map(function (x, i) { var X0 = i % 2 * 162 + (t.length > 2 && i === 2 ? 81 : 0), Y0 = i > 1 ? 162 : 0; return a(X0, Y0, cible(i, 'boite ' + (i + 1), 0, 0, L, 154, rect(2, 2, L - 4, 150, '#fff', '#cfdcec', 3, 18) + '<g class="boite">' + a(6, 6, x) + '</g>')); }).join('')); }
  X.comparerG = function (k) {
    var s = un(SORTES), t = [s, s], n, moins = k === 1 || k > 2 && r(0, 1), e = [0.9, 0.9], i; if (k === 0) { n = [r(2, 4), 0]; n[1] = n[0] + r(3, 4); } else if (k === 1) { n = [r(3, 6), 0]; n[1] = n[0] + 2; } else if (k === 2) { n = [r(5, 8), 0]; n[1] = n[0] - r(1, 2); e = [0.55, 1]; if (n[1] > 6) n[1] = 6; } else n = varies(3, k > 3 ? 5 : 3, 9);
    if (k < 2 && r(0, 1)) n.reverse(); if (k === 2 && r(0, 1)) { n.reverse(); e.reverse(); } if (n.length > 2) { t.push(s); e = [0.8, 0.8, 0.8]; }
    i = n.indexOf(Math[moins ? 'min' : 'max'].apply(null, n)); return { type: 'touche', bon: i, dit: 'Où y en a-t-il le ' + (moins ? 'moins' : 'plus') + ' ? Touche la boite.', vue: boites(n.map(function (x, j) { return tas(s, x, 138, 138, e[j]); })), aide: 'On compte dans chaque boite : ' + n.join(', ') + '. Le ' + (moins ? 'moins' : 'plus') + ', c’est ' + n[i] + '.' + (k === 2 ? ' La taille ne compte pas.' : '') };
  };
  // un gobelet cache une partie des jetons
  function gobelet(x, y) { return a(x, y, forme('M12 4h56l12 74H0z', '#8f7ae0') + forme('M12 4h56l2 12H10z', '#b5a5f0') + mot(40, 60, '?', 40, '#fff')); }
  X.composerG = function (k) {
    var n = [r(3, 4), r(4, 6), r(6, 8), r(8, 10), 10][k], v = r(1, n - 1); return nombres(n - v, 1, 9, carte, { dit: 'J’ai ' + n + ' jetons en tout. Certains sont cachés sous le gobelet. Combien sont cachés ?', vue: svg(320, 104, serie(v, function (i) { return '<g class="o jeton">' + rond(24 + i % 5 * 38, 28 + Math.floor(i / 5) * 42, 15, C[0], E, 2.5) + '</g>'; }).join('') + gobelet(226, 14)), aide: 'On en voit ' + v + '. ' + v + ' et ' + (n - v) + ', cela fait ' + n + '.' });
  };
  function seau(n, s) { return a(0, 0, forme('M10 40h150l-16 100H26z', '#bfe0f5') + '<path d="M10 40Q85-24 160 40" fill="none" stroke="' + E + '" stroke-width="4"/>') + a(20, 46, serie(n, function (i) { return petit(s, 4 + i % 4 * 32, Math.floor(i / 4) * 30, 0.7); }).join('')); }
  X.unplusG = function (k) {
    var moins = k === 2 || k === 4, n = [r(2, 4), r(5, 8), r(3, 6), r(6, 9), r(6, 9)][k], b = moins ? n - 1 : n + 1, s = un(['poisson', 'pomme', 'fleur']);
    return nombres(b, 1, 10, carte, { dit: 'Il y a ' + n + ' ' + nom(s, n) + ' dans le seau. ' + (moins ? 'On en enlève un' : 'On en ajoute un') + (PETITS[s][2] === 'f' ? 'e' : '') + '. Combien y en a-t-il maintenant ?', vue: svg(260, 146, '<g class="avant">' + seau(n, s) + '</g>' + (moins ? forme('M172 92h34v-12l24 20-24 20v-12h-34z', '#ffc93c') : forme('M232 92h-34v-12l-24 20 24 20v-12h34z', '#ffc93c')) + '<g class="bouge">' + petit(s, 196, 24, 1.2) + '</g>'), aide: moins ? 'Un de moins que ' + n + ', c’est le nombre juste avant : ' + b + '.' : 'Un de plus que ' + n + ', c’est le nombre juste après : ' + b + '.' });
  };
  X.chiffresG = function (k) {
    var n = [r(1, 5), r(5, 10), r(3, 9), r(3, 8), 0][k], s = un(SORTES), f = jusqua(function () { return varies(3, 1, k ? 10 : 6); }, function (t) { return t.indexOf(n) < 0; }).slice(0, k ? 3 : 2);
    if (k < 2) return choix(chiffre(n), f.map(chiffre), { dit: 'Touche le nombre ' + O.lettres(n) + '.', aide: 'Voici comment s’écrit ' + O.lettres(n) + '.' });
    if (k === 2) return choix(chiffre(n), [n - 1, n + 1].map(chiffre), { dit: 'Quel nombre dit combien il y a ' + de(s) + ' ?', vue: champ(316, 110, tas(s, n, 300, 94)), aide: 'On compte : ' + compte(n) + '. Cela s’écrit ' + n + '.' });
    if (k === 3) { var t = mel([n, n + 1, n - 1]), i = t.indexOf(n); return { type: 'touche', bon: i, dit: 'Regarde le nombre dans l’étoile. Quelle boite va avec ?', etoile: n, vue: '<div class="avecnombre">' + svg(90, 90, forme('M45 4l12 27 29 3-22 20 7 30-26-16-26 16 7-30L4 34l29-3z', '#ffd44d') + mot(45, 61, n, 34)) + boites(t.map(function (x) { return tas(s, x, 138, 138, 0.8); })) + '</div>', aide: 'C’est le nombre ' + O.lettres(n) + '. Il faut la boite où il y en a ' + n + '.' }; }
    var v = varies(4, 1, 10), o = v.map(function (x, i) { return i; }).sort(function (i, j) { return v[i] - v[j]; }); return { type: 'ordre', items: v.map(function (x) { return { t: String(x) }; }), bon: o, dit: 'Range les nombres, du plus petit au plus grand.', aide: 'Dans l’ordre : ' + o.map(function (i) { return v[i]; }).join(', ') + '.' };
  };
  /* un rang, une place */
  function file(n, versDroite, d) { var l = 56 * n + 44, P = '<g class="drapeau">' + trait(0, 8, 0, 60, E, 4) + forme('M2 9h26l-7 9 7 9H2z', '#3fa66a') + '</g>'; return svg(l, 72, (versDroite ? a(l - 32, 0, P) : a(8, 0, P)) + serie(n, function (i) { var x = versDroite ? l - 44 - (i + 1) * 56 : 44 + i * 56; return d(i, x); }).join('')); }
  function auto(c, retourne) { return '<g transform="' + (retourne ? 'translate(52 14) scale(-1 1)' : 'translate(4 14)') + '">' + forme('M2 28v-9l8-2 7-10h17l9 10 7 2v9z', c, E, 2.5) + forme('M19 16l4-6h5v6zM31 16v-6h4l6 6z', '#dff2fb', E, 1.5) + rond(14, 29, 6, '#3a3f55', E, 2) + rond(38, 29, 6, '#3a3f55', E, 2) + '</g>'; }
  X.rangG = function (k) {
    var n = [4, 5, 5, 6, 6][k], i = [0, r(1, 2), n - 1, r(2, 4), r(1, 4)][k], droite = k === 4 || k > 0 && r(0, 1), c = mel(C.concat(['#ffd44d'])).slice(0, n), R = k === 2 ? 'dernière' : O.rang(i + 1, 1);
    return { type: 'touche', bon: i, sens: droite ? 'd' : 'g', dit: 'Les voitures roulent vers le drapeau. Touche la ' + R + ' voiture.', vue: file(n, droite, function (j, x) { return a(x, 6, cible(j, 'voiture', 1, 2, 54, 58, auto(c[j % c.length], !droite))); }), aide: 'La première est la plus près du drapeau. On compte à partir de là' + (k === 2 ? ' : la dernière est tout au bout.' : ' : ' + serie(i + 1, function (j) { return O.rang(j + 1, 1); }).join(', ') + '.') };
  };
  X.deplacerG = function (k) {
    var recule = k === 3 || k === 4 && r(0, 1), d = [r(1, 2), r(2, 3), r(4, 5), r(1, 2), r(3, 4)][k], p = recule ? r(d + 1, 10) : r(1, 10 - d), b = recule ? p - d : p + d, pion = function (x, y) { return '<g class="pion">' + a(x, y, forme('M31 8a9 9 0 0 1 6 16l9 24H16l9-24a9 9 0 0 1 6-16z', C[0], E, 2.5)) + '</g>'; };
    return { type: 'touche', bon: b, dit: 'Le pion ' + (recule ? 'recule' : 'avance') + ' de ' + d + ' case' + (d > 1 ? 's' : '') + '. Touche la case où il arrive.', vue: svg(318, 128, serie(10, function (i) { var x = 2 + i % 5 * 63, y = 2 + Math.floor(i / 5) * 63; return cible(i + 1, 'case ' + (i + 1), x, y, 60, 60, rect(x + 2, y + 2, 56, 56, i % 2 ? '#e3f1da' : '#fdf0cf', '#b9a978', 2, 12) + (i + 1 === p ? pion(x - 1, y + 3) : mot(x + 30, y + 41, i + 1, 30))); }).join('')), aide: 'On part de la case ' + p + ' et on ' + (recule ? 'recule' : 'avance') + ' : ' + serie(d, function (i) { return recule ? p - i - 1 : p + i + 1; }).join(', ') + '.' };
  };

  /* ===== les petits problèmes ===== */
  function groupe(s, n, x, y, c, cl, par) { return '<g class="' + cl + '">' + serie(n, function (i) { return petit(s, x + i % (par || 3) * 40, y + Math.floor(i / (par || 3)) * 42, 0.95, c); }).join('') + '</g>'; }
  function boite(x, y, n) { return a(x, y, forme('M2 26h96v66H2z', '#d9a566') + forme('M2 26l12-18h72l12 18z', '#edc48f') + a(24, 32, rect(0, 0, 52, 52, '#fff', E, 2, 10) + '<g class="etiquette">' + mot(26, 39, n, 36) + '</g>')); }
  X.partiesG = function (k) {
    var s = un(['fleur', 'papillon', 'ballon']), p = [r(1, 3), r(2, 4), r(2, 5), r(1, 4), r(2, 3)][k], q = [r(1, 2), r(2, 4), r(2, 4), r(2, 5), r(1, 3)][k], R = '#e2543b', B = '#4a9fe0', f = PETITS[s][2] === 'f', t = p + q, z = r(1, 2);
    if (k === 4) { t += z; return nombres(t, 1, 10, carte, { dit: 'Il y a des ' + nom(s, 2) + ' rouges, bleu' + (f ? 'e' : '') + 's et jaunes. Combien en tout ?', vue: svg(320, 92, rect(1, 1, 318, 90, '#fff', '#cfdcec', 3, 16) + groupe(s, p, 10, 5, R, 'p1', 2) + groupe(s, q, 116, 5, B, 'p2', 2) + groupe(s, z, 222, 5, '#ffd44d', 'p3', 2)), aide: p + ' et ' + q + ' et ' + z + ', cela fait ' + t + '.' }); }
    if (k < 2) return nombres(t, 1, 10, carte, { dit: 'Il y a ' + p + ' ' + nom(s, p) + ' rouge' + (p > 1 ? 's' : '') + ' et ' + q + ' ' + nom(s, q) + ' bleu' + (f ? 'e' : '') + (q > 1 ? 's' : '') + '. Combien en tout ?', vue: svg(320, 98, rect(1, 1, 318, 96, '#fff', '#cfdcec', 3, 16) + groupe(s, p, 14, 7, R, 'p1') + groupe(s, q, 182, 7, B, 'p2')), aide: p + ' et ' + q + ', cela fait ' + t + '.' });
    if (k === 2) return nombres(t, 1, 10, carte, { dit: 'Il y a ' + p + ' ballons dans la boite. Il y en a ' + q + ' à côté. Combien de ballons en tout ?', vue: svg(290, 100, boite(4, 2, p) + groupe('ballon', q, 140, 6, B, 'p2')), aide: 'On part de ' + p + ', et on compte les autres : ' + serie(q, function (i) { return p + i + 1; }).join(', ') + '.' });
    return nombres(q, 1, 9, carte, { dit: 'Il y a ' + t + ' ballons en tout : ' + p + ' à côté, et les autres dans la boite. Combien dans la boite ?', vue: svg(290, 100, boite(4, 2, '?') + groupe('ballon', p, 140, 6, B, 'p1')), aide: p + ' et ' + q + ', cela fait ' + t + '. Il y en a donc ' + q + ' dans la boite.' });
  };
  X.transformerG = function (k) {
    var plus = k < 2 || k === 4 && r(0, 1), d = [1, r(2, 3), r(1, 2), r(2, 3), r(3, 4)][k], x = plus ? r(2, k < 1 ? 5 : 9 - d) : r(d + 1, 9), y = plus ? x + d : x - d; if (k === 4 && plus) { x = r(3, 10 - d); y = x + d; }
    var pan = function (n, X0, cl) { return a(X0, 0, rect(2, 2, 126, 116, '#fff', '#cfdcec', 3, 16) + '<g class="' + cl + '">' + serie(n, function (i) { return petit('pomme', 8 + i % 4 * 28.5, 8 + Math.floor(i / 4) * 36, 0.75); }).join('') + '</g>'); };
    return nombres(d, 1, 6, carte, { dit: 'Avant, il y avait ' + x + ' pommes. Maintenant, il y en a ' + y + '. Combien en a-t-on ' + (plus ? 'ajouté' : 'enlevé') + ' ?', vue: svg(320, 120, pan(x, 0, 'avant') + forme('M136 52h26V40l22 20-22 20V68h-26z', '#ffc93c') + pan(y, 190, 'apres')), aide: (plus ? 'De ' + x + ' à ' + y + ', on avance de ' : 'De ' + x + ' à ' + y + ', on recule de ') + d + '.' });
  };
  function lapin(x, y) { return a(x, y, '<g class="lapin">' + '<ellipse cx="14" cy="14" rx="5" ry="14" fill="#e9dccb" stroke="' + E + '" stroke-width="2.500"/><ellipse cx="30" cy="14" rx="5" ry="14" fill="#e9dccb" stroke="' + E + '" stroke-width="2.500"/>' + rond(22, 36, 17, '#f5ebdd', E, 2.5) + rond(16, 33, 2.4, E) + rond(28, 33, 2.4, E) + forme('M20 40h4l-2 3z', '#ef8fb1', E, 1.5) + '</g>'); }
  X.partagerG = function (k) {
    if (k === 3) { var c = r(3, 5); return nombres(c, 1, 9, carte, { dit: 'On met les chaussettes par deux. Combien de paires peut-on faire ?', vue: svg(312, 110, serie(2 * c, function (i) { return a(6 + i % 5 * 61, 4 + Math.floor(i / 5) * 54, '<g class="o chaussette">' + forme('M10 2h18v22l14 9c7 5 3 14-6 13l-20-7c-4-2-6-5-6-10z', '#6cc3b0') + rect(9, 2, 20, 8, '#fff', E, 2, 3) + '</g>'); }).join('')), aide: 'Deux par deux, on fait ' + c + ' paires.' }); }
    var n = [2, 2, 3, 0, r(3, 4)][k], b = [r(1, 3), r(3, 5), r(2, 3), 0, r(2, 3)][k], t = n * b; return nombres(b, 1, 6, carte, { dit: 'Les ' + n + ' lapins se partagent les pommes. Chacun en a autant. Combien de pommes pour chaque lapin ?', vue: svg(320, 154, serie(n, function (i) { return lapin(160 - n * 34 + i * 68 + 12, 0); }).join('') + serie(t, function (i) { return petit('pomme', 160 - Math.min(t, 6) * 24 + i % 6 * 48 + 6, 62 + Math.floor(i / 6) * 46, 0.95); }).join('')), aide: 'On donne une pomme à chacun, puis encore une, jusqu’à la dernière. Chaque lapin en a ' + b + '.' });
  };

  /* ===== les solides et les formes ===== */
  var SOL = { boule: 'la boule', cube: 'le cube', cylindre: 'le cylindre', 'cône': 'le cône', 'pavé': 'le pavé' }, COUL = ['#e2543b', '#4a9fe0', '#5fbf7a', '#f2b33b', '#9c86e8'];
  function vs(s) { return { v: '<span class="sol-' + s + '">' + svg(100, 100, D.solide(s, un(COUL))) + '</span>', n: SOL[s] }; }
  function vo(o) { return { v: svg(100, 100, D.OBJETS[o][2]().replace(/<text[^>]*>[A-Z]+<\/text>/g, serie(3, function (i) { return rond(32 + i * 18, 52, 7, '#7ec86b', '#fff', 2); }).join(''))), n: D.OBJETS[o][1] }; }
  function objets(s, oui) { return Object.keys(D.OBJETS).filter(function (o) { return (D.OBJETS[o][0] === s) === oui; }); }
  X.solidesG = function (k) {
    var t = [['boule', 'cube', 'cône'], ['cube', 'cylindre', 'boule'], ['cylindre', 'cône', 'pavé', 'boule']][Math.min(k, 2)], s = un(t), aide = { boule: 'La boule est ronde de partout.', cube: 'Le cube a des faces carrées, toutes pareilles.', cylindre: 'Le cylindre a deux ronds, comme une boite de conserve.', 'cône': 'Le cône a une pointe et un rond.', 'pavé': 'Le pavé ressemble à une boite à chaussures.' };
    if (k < 3) return choix(vs(s), t.filter(function (x) { return x !== s; }).map(vs), { dit: 'Touche ' + SOL[s] + '.', aide: aide[s] });
    // un objet : la même forme que le solide montré ; un cube est aussi un pavé, on ne les met jamais face à face
    s = un(k === 3 ? ['boule', 'cylindre', 'cône'] : ['cube', 'boule', 'cylindre', 'cône']); var faux = mel(objets(s, false)).filter(function (o) { return s !== 'cube' || D.OBJETS[o][0] !== 'pavé'; }), bons = objets(s, true);
    return choix(vo(un(bons)), faux.slice(0, 2).map(vo), { dit: 'Quel objet a la même forme que ce solide ?', vue: '<div class="modele grandmodele sol-' + s + '">' + svg(100, 100, D.solide(s, un(COUL))) + '</div>', aide: aide[s] });
  };
  // des formes tournées, étirées, de toutes les couleurs : seule la forme compte
  var LE = { triangle: 'un triangle', disque: 'un disque', 'carré': 'un carré', rectangle: 'un rectangle' };
  function plan(f, libre) {
    var c = un(COUL), t = libre ? un([0, 15, 30, 45, 60, 75]) : 0, e = libre ? un([0.7, 0.85, 1]) : 1, d, p, h = r(26, 40), L; if (f === 'disque') d = rond(50, 50, 38, c, E, 3); else { if (f === 'carré') p = [[-28, -28], [28, -28], [28, 28], [-28, 28]]; else if (f === 'rectangle') { L = un([11, 15, 19]); p = [[-38, -L], [38, -L], [38, L], [-38, L]]; } else p = libre ? [[r(-30, 30), -h], [38, 28], [-38, 28]] : [[0, -36], [38, 30], [-38, 30]]; d = forme('M' + p.map(function (x) { return x.join(' '); }).join('L') + 'z', c, E, 3 / e); d = '<g transform="translate(50 50) rotate(' + t + ') scale(' + e + ')">' + d + '</g>'; }
    return svg(100, 100, d);
  }
  X.formesG = function (k) {
    if (k < 3) { var t = k ? ['triangle', 'disque', 'rectangle', 'carré'] : ['triangle', 'disque', 'carré'], f = un(t), g = mel(t.filter(function (x) { return x !== f && !(f === 'rectangle' && x === 'carré'); })).slice(0, k ? 3 : 2); return choix({ v: plan(f, k > 1), n: LE[f] }, g.map(function (x) { return { v: plan(x, k > 1), n: LE[x] }; }), { dit: 'Touche ' + LE[f].replace(/^un /, 'le ') + '.', aide: { triangle: 'Le triangle a trois côtés.', disque: 'Le disque est tout rond.', 'carré': 'Le carré a quatre côtés pareils.', rectangle: 'Le rectangle a deux grands côtés et deux petits.' }[f] }); }
    var m = un(k === 3 ? ['triangle', 'disque'] : ['triangle', 'rectangle']), i = un(['triangle', 'disque', 'carré', 'rectangle'].filter(function (x) { return x !== m && !(m === 'rectangle' && x === 'carré'); })), b = r(0, 3);
    return { type: 'choix', bon: b, options: serie(4, function (j) { return { v: plan(j === b ? i : m, true), n: LE[j === b ? i : m] + ', numéro ' + (j + 1) }; }), dit: 'Une forme n’est pas comme les autres. Touche-la. La couleur et la taille ne comptent pas.', aide: 'Les autres sont toutes des ' + m + 's. Celle-ci est ' + LE[i] + '.' };
  };
  // un assemblage de formes sur une grille ; un faux n'a qu'une pièce de changée
  var PIECES = ['carre', 'tri', 'rond', 'demi'], FC = ['#e2543b', '#4a9fe0', '#f2b33b'];
  function piece(f, x, y, c) { var T = 30; return '<g class="piece" data-p="' + [f, x / T, y / T, c].join() + '">' + (f === 'rond' ? rond(x + 15, y + 15, 14, FC[c], E, 2) : forme(f === 'carre' ? 'M' + (x + 1) + ' ' + (y + 1) + 'h28v28h-28z' : f === 'tri' ? 'M' + (x + 15) + ' ' + (y + 1) + 'l14 28h-28z' : 'M' + (x + 1) + ' ' + (y + 29) + 'v-14a14 14 0 0 1 28 0v14z', FC[c], E, 2)) + '</g>'; }
  function assemblage(t) { return svg(94, 94, '<g transform="translate(2 2)">' + t.map(function (p) { return piece(p[0], p[1] * 30, p[2] * 30, p[3]); }).join('') + '</g>'); }
  X.assemblerG = function (k) {
    var n = [3, 4, 5, 6, 7][k], cases = jusqua(function () { return mel(serie(9, function (i) { return i; })).slice(0, n).sort(); }, function (t) { return t.every(function (i) { return t.some(function (j) { return Math.abs(i % 3 - j % 3) + Math.abs(Math.floor(i / 3) - Math.floor(j / 3)) === 1; }); }); }), m = cases.map(function (i) { return [un(PIECES), i % 3, Math.floor(i / 3), r(0, 2)]; }), cle = function (t) { return t.map(String).sort().join('|'); };
    var faux = function (sorte) { return jusqua(function () { var t = m.map(function (p) { return p.slice(); }), p = un(t); if (sorte === 0) p[0] = un(PIECES); else if (sorte === 1) p[3] = r(0, 2); else { p[1] = r(0, 2); p[2] = r(0, 2); } return t; }, function (t) { return cle(t) !== cle(m) && t.every(function (p, i) { return t.every(function (q, j) { return i === j || p[1] !== q[1] || p[2] !== q[2]; }); }); }); };
    var T = [m, faux(0)], x; while (T.length < 3) { x = faux(k < 2 ? 1 : 2); if (T.every(function (y) { return cle(y) !== cle(x); })) T.push(x); } T = T.map(function (t, i) { return { v: assemblage(t), n: i ? 'assemblage ' + 'ab'[i - 1] : 'assemblage' }; });
    return choix(T[0], T.slice(1), { dit: 'Regarde le modèle. Quel dessin est tout à fait pareil ?', vue: '<div class="modele grandmodele">' + assemblage(m) + '</div>', aide: 'On regarde chaque pièce : sa forme, sa couleur et sa place.' });
  };

  /* ===== les grandeurs ===== */
  function rangCrayon(l, c, x) { return svg(320, 26, '<g class="crayon" data-l="' + l + '" transform="translate(' + x + ' 4)">' + D.crayon(l, c) + '</g>'); }
  X.longueurG = function (k) {
    if (!k) { var L = jusqua(function () { return varies(3, 90, 270); }, function (t) { var s = t.slice().sort(function (a, b) { return a - b; }); return s[1] - s[0] > 34 && s[2] - s[1] > 34; }), g = r(0, 1), b = L.indexOf(Math[g ? 'max' : 'min'].apply(null, L)), fond = mel(COUL); return { type: 'touche', bon: b, dit: 'Touche le crayon le plus ' + (g ? 'long' : 'court') + '.', vue: svg(320, 168, L.map(function (l, i) { return cible(i, 'crayon', 1, i * 56 + 1, 318, 54, '<g class="crayon" data-l="' + l + '" transform="translate(' + r(8, 312 - l) + ' ' + (i * 56 + 20) + ')">' + D.crayon(l, fond[i]) + '</g>'); }).join('')), aide: 'On imagine les crayons côte à côte, bien alignés au départ.' }; }
    if (k === 4) { var u = mel([44, 60, 76, 92, 108]), cu = mel(COUL); return { type: 'ordre', debout: true, items: u.map(function (l, i) { return { v: svg(40, 116, '<g class="crayon" data-l="' + l + '" transform="translate(12 114) rotate(-90)">' + D.crayon(l, cu[i % cu.length]) + '</g>'), n: 'crayon ' + (i + 1) }; }), bon: u.map(function (x, i) { return i; }).sort(function (i, j) { return u[i] - u[j]; }), dit: 'Range les cinq crayons, du plus court au plus long.', aide: 'On les pose debout sur la même ligne : celui qui monte le moins haut est le plus court.' }; }
    var n = [0, 3, 3, 4][k], dec = k === 2, ecart = n > 3 ? 34 : 40, t = jusqua(function () { return varies(n, 80, 300); }, function (z) { var s = z.slice().sort(function (a, b) { return a - b; }); return s.every(function (x, i) { return !i || x - s[i - 1] > ecart; }); }), o = t.map(function (x, i) { return i; }).sort(function (i, j) { return dec ? t[j] - t[i] : t[i] - t[j]; }), c = mel(COUL);
    return { type: 'ordre', haut: true, items: t.map(function (l, i) { return { v: rangCrayon(l, c[i], 8), n: 'crayon ' + (i + 1) }; }), bon: o, dit: dec ? 'Range les crayons, du plus long au plus court.' : 'Range les crayons, du plus court au plus long.', aide: 'On compare toujours deux crayons, bien alignés au départ.' };
  };
  X.memelongueurG = function (k) { var n = [3, r(4, 5), r(5, 6), r(6, 8), r(7, 9)][k], q = un([['le crayon', function (l) { return a(0, 8, D.crayon(l, C[1])); }], ['la chenille', function (l) { var m = Math.round(l / 18), w = l / m; return serie(m, function (i) { return rond(w * (i + 0.5), 18, w / 2 - 1.5, i === m - 1 ? '#ffd44d' : '#7ec86b', E, 2); }).join('') + rond(l - w / 2, 15, 2.2, E); }]]); return { type: 'panier', train: true, sorte: 'cube', bon: n, reserve: 10, objet: '<g class="objet" data-l="' + n * 30 + '">' + q[1](n * 30) + '</g>', dit: 'Pose des cubes sous ' + q[0] + ', pour faire un train de la même longueur.', vue: '', aide: 'Il faut ' + n + ' cubes, posés bout à bout, sans trou.' }; };
  // la balance : le plateau le plus lourd descend. Des objets gros et légers, petits et lourds : la taille ne dit pas la masse
  var LOURD = {
    plume: ['la plume', 1, forme('M8 36Q6 14 32 4q4 22-20 26z', '#cfe8f7') + trait(6, 38, 28, 10, E, 2)], baudruche: ['le ballon de baudruche', 2, '<ellipse cx="20" cy="17" rx="15" ry="15" fill="#f58ab0" stroke="' + E + '" stroke-width="2.500"/>' + trait(20, 32, 20, 38, E, 2)], pomme: ['la pomme', 3, pomme()],
    livre: ['le livre', 4, rect(7, 3, 28, 35, '#4a9fe0', E, 2.5, 3) + rect(7, 3, 7, 35, '#2f6fb0', E, 2.5, 3) + rect(18, 10, 12, 8, '#fff', E, 1.5, 1) + trait(17, 33, 33, 33, '#fff', 2)], pierre: ['la pierre', 5, forme('M4 36q-2-14 10-20 14-6 21 8 4 8 1 12z', '#9aa3ad')], enclume: ['l’haltère', 6, rect(12, 24, 16, 5, '#6a7080', E, 2) + rect(3, 16, 9, 21, '#4a5063', E, 2, 3) + rect(28, 16, 9, 21, '#4a5063', E, 2, 3)]
  }, LOURDS = Object.keys(LOURD);
  function balance(g, d, sens, k) {      // sens : -1 la gauche descend, 1 la droite, 0 à l'équilibre
    var y = 56, b = 13 * sens, pl = function (x, dy, o) { var c = '<g class="plateau" data-o="' + o + '">' + a(x - 22, y + dy - 40, LOURD[o] ? LOURD[o][2].replace(/^/, '') : cubesP(+o)) + '</g>'; return trait(x, y + dy, x, y + dy + 6, E, 3) + forme('M' + (x - 30) + ' ' + (y + dy) + 'h60q-6 14-30 14t-30-14z', '#ffd98a') + (k ? cible(k[o] === undefined ? o : k[o], LOURD[o] ? LOURD[o][0] : 'cubes', x - 32, y + dy - 47, 64, 64, c) : c); };
    return '<g class="balance" data-s="' + sens + '">' + forme('M80 80l14 40H66z', '#7a86a8') + '<path d="M36 ' + (y - b + 14) + 'L80 80L124 ' + (y + b + 14) + '" fill="none" stroke="' + E + '" stroke-width="5"/>' + pl(34, -b, g) + pl(126, b, d) + '</g>';
  }
  function cubesP(n) { return serie(n, function (i) { return rect(4 + i % 3 * 13, 28 - Math.floor(i / 3) * 13, 12, 12, '#f2a52b', E, 1.8); }).join(''); }
  function sens(g, d) { var x = LOURD[g] ? LOURD[g][1] : +g, y = LOURD[d] ? LOURD[d][1] : +d; return x > y ? -1 : x < y ? 1 : 0; }
  function vb(x) { return { v: svg(160, 122, balance(x[0], x[1], x[2])), n: x[3] }; }
  X.masseG = function (k) {
    var p, g, b; if (k < 2) { p = k ? [un(['baudruche', 'livre']), 'pierre'] : mel(LOURDS).slice(0, 2); if (r(0, 1)) p.reverse(); g = k ? 0 : 1; b = (LOURD[p[0]][1] > LOURD[p[1]][1]) === !!g ? 0 : 1; return { type: 'touche', bon: p[b], dit: 'Regarde la balance. Touche le plus ' + (g ? 'lourd' : 'léger') + '.', vue: svg(160, 122, balance(p[0], p[1], sens(p[0], p[1]), {})), aide: 'Le plateau du plus lourd descend. ' + (g ? 'Le plus lourd' : 'Le plus léger') + ', c’est ' + LOURD[p[b]][0] + '.' }; }
    p = mel(LOURDS).slice(0, 3).sort(function (x, y) { return LOURD[y][1] - LOURD[x][1]; }); var t = mel([[p[0], p[1]], [p[1], p[2]]]).map(function (z) { return r(0, 1) ? z.slice().reverse() : z; }), v = '<div class="deuxbalances">' + t.map(function (z) { return svg(160, 122, balance(z[0], z[1], sens(z[0], z[1]))); }).join('') + '</div>', im = function (o) { return { v: svg(40, 40, LOURD[o][2]), n: LOURD[o][0] }; };
    if (k < 4) { g = k === 2; return choix(im(p[g ? 0 : 2]), [im(p[1]), im(p[g ? 2 : 0])], { dit: 'Regarde les deux balances. Quel objet est le plus ' + (g ? 'lourd' : 'léger') + ' des trois ?', vue: v, aide: 'Du plus lourd au plus léger : ' + p.map(function (o) { return LOURD[o][0]; }).join(', ') + '.' }); }
    var m = mel(p), o = m.map(function (x, i) { return i; }).sort(function (i, j) { return LOURD[m[i]][1] - LOURD[m[j]][1]; }); return { type: 'ordre', items: m.map(im), bon: o, dit: 'Regarde les deux balances. Range les objets, du plus léger au plus lourd.', vue: v, aide: 'Du plus léger au plus lourd : ' + p.slice().reverse().map(function (x) { return LOURD[x][0]; }).join(', ') + '.' };
  };
  X.egalG = function (k) {
    var o = mel(LOURDS.slice(1)), n = varies(3, 2, 6), s = un([-1, 1]); if (k < 2) return choix(vb([o[0], n[0], 0, 'balance droite']), [vb([k ? o[0] : o[1], n[1], -1, 'penchée à gauche']), vb([k ? o[0] : o[2], n[2], 1, 'penchée à droite'])].slice(k ? 0 : 0, k ? 2 : 1), { dit: 'Dans quelle balance les deux côtés sont-ils aussi lourds l’un que l’autre ?', classe: 'balances', aide: 'Quand les deux plateaux sont à la même hauteur, c’est aussi lourd des deux côtés.' });
    if (k < 4) { var b = n[0], im = function (x) { return { v: svg(48, 48, a(3, 4, cubesP(x))), n: x + ' cubes' }; }; return choix(im(b), [n[1], n[2]].slice(0, k === 2 ? 1 : 2).map(im), { dit: 'La balance est droite. Combien de cubes sont aussi lourds que ' + LOURD[o[0]][0] + ' ?', vue: svg(160, 122, balance(o[0], b, 0)), aide: 'La balance est droite : c’est aussi lourd que ' + b + ' cubes.' }); }
    var g = r(0, 1), i = (n[0] > n[1]) === !!g ? 0 : 1; return choix({ v: svg(40, 40, LOURD[o[i]][2]), n: LOURD[o[i]][0] }, [{ v: svg(40, 40, LOURD[o[1 - i]][2]), n: LOURD[o[1 - i]][0] }], { dit: 'Les deux balances sont droites. Compte les cubes : quel objet est le plus ' + (g ? 'lourd' : 'léger') + ' ?', vue: '<div class="deuxbalances">' + [0, 1].map(function (j) { return svg(160, 122, balance(o[j], n[j], 0)); }).join('') + '</div>', aide: 'Plus il faut de cubes, plus c’est lourd.' });
  };

  /* ===== les motifs ===== */
  var STR = [['AB'], ['ABB', 'AAB'], ['ABC'], ['AABB', 'ABCC'], ['ABAC', 'ABBC']], PERLES = ['disque', 'carré', 'triangle', 'losange'];
  function perles(m) { var f = mel(PERLES), c = mel(COUL), v = {}; m.split('').forEach(function (x, i) { var j = 'ABC'.indexOf(x); v[x] = { f: f[j], c: c[j] }; void i; }); return v; }
  function perle(p, T, x, y) { return '<g class="perle" data-p="' + p.f + '" transform="translate(' + (x || 0) + ' ' + (y || 0) + ')">' + D.figure(p.f, T, p.c) + '</g>'; }
  X.motifG = function (k) {
    var m = un(STR[k]), v = perles(m), n = Math.min(8, m.length * 2 + r(0, m.length - 1)), T = 38; if (n < m.length * 2) n = m.length * 2; var b = m[n % m.length], u = ['A', 'B', 'C'].filter(function (x) { return v[x]; }), im = function (x) { return { v: svg(60, 60, perle(v[x], 60)), n: v[x].f }; };
    return choix(im(b), u.filter(function (x) { return x !== b; }).map(im), { dit: 'La suite se répète. Quelle forme vient après ?', vue: svg((n + 1) * 40, 44, trait(0, 21, (n + 1) * 40, 21, '#b9c6da', 3) + serie(n, function (i) { return perle(v[m[i % m.length]], T, i * 40 + 1, 2); }).join('') + a(n * 40 + 1, 2, rect(2, 2, 34, 34, '#fff7d6', '#f2a52b', 3, 9) + mot(19, 28, '?', 24))), aide: 'On dit la suite à voix haute : ' + m.split('').map(function (x) { return v[x].f; }).join(', ') + ', et on recommence.' });
  };
  // toutes les façons de réparer une suite en changeant une seule perle : il doit n'y avoir qu'une place possible
  function reparer(t) { var ou = [], n = t.length; for (var i = 0; i < n; i++) for (var p = 2; p <= 3; p++) { var ok = true, x = null; for (var j = 0; j < n && ok; j++) for (var l = j + p; l < n; l += p) { if (j === i || l === i) { var y = t[j === i ? l : j]; if (x === null) x = y; else if (x !== y) ok = false; } else if (t[j] !== t[l]) { ok = false; break; } } if (ok && x !== null && x !== t[i] && ou.indexOf(i) < 0) ou.push(i); } return ou; }
  O.reparerSuite = reparer;
  X.intrusG = function (k) {
    var n = 7, t, i, m, v; jusqua(function () { m = un([['AB'], ['AB'], ['ABB', 'AAB'], ['ABB', 'AAB', 'ABC'], ['ABC', 'ABB']][k]); v = perles(m); t = serie(n, function (j) { return m[j % m.length]; }); i = r(1, n - 1); t[i] = un(Object.keys(v).filter(function (x) { return x !== m[i % m.length]; })); return t; }, function (z) { return reparer(z).join() === String(i); });
    return { type: 'touche', bon: i, dit: 'Il y a une erreur dans la suite. Touche la forme qui n’est pas à sa place.', vue: svg(n * 47, 58, trait(0, 28, n * 47, 28, '#b9c6da', 3) + t.map(function (x, j) { return cible(j, v[x].f, j * 47, 3, 46.5, 50, perle(v[x], 40, j * 47 + 3, 8)); }).join('')), aide: 'La suite répète : ' + m.split('').map(function (x) { return v[x].f; }).join(', ') + '.' };
  };
  // la même suite avec d'autres dessins : on garde l'ordre, on change les objets
  X.transcrireG = function (k) {
    var S = [['AB', 'ABB'], ['ABB', 'AAB'], ['AABB', 'AB', 'ABB'], ['ABC', 'ABB', 'AAB'], ['ABBC', 'AABC', 'ABCC']][k], m = un(S), s = mel(SORTES), v = perles('ABC'), n = Math.min(8, m.length * 2 + (m.length < 3 ? 2 : m.length < 4 ? 0 : 0)), J = 'ABC';
    var im = function (x) { return { v: svg(n * 40, 42, serie(n, function (i) { return perle(v[x[i % x.length]], 38, i * 40 + 1, 2); }).join('')), n: 'suite ' + x.split('').map(function (y) { return v[y].f; }).join(' ') }; };
    return choix(im(m), S.filter(function (x) { return x !== m; }).map(im), { classe: 'bandes', dit: 'Voici une suite. Quelle suite de formes est faite pareil ?', vue: svg(n * 40, 44, serie(n, function (i) { return petit(s[J.indexOf(m[i % m.length])], i * 40, 2, 0.95); }).join('')), aide: 'On dit les deux suites ensemble : quand le dessin change, la forme change aussi.' });
  };
  function tour(t, l) { return t.map(function (n, i) { return '<g class="tour">' + serie(n, function (j) { return rect(l + i * 44, 126 - j * 13.5, 34, 13.5, COUL[(i + 1) % 5], E, 2, 3); }).join('') + '</g>'; }).join(''); }
  X.evolutifG = function (k) {
    var p = [1, 1, 2, -1, un([2, -2])][k], d = k === 0 ? 1 : p > 0 ? r(1, p > 1 ? 2 : 4) : p === -1 ? r(6, 9) : r(8, 9), t = serie(4, function (i) { return d + i * p; }), b = d + 4 * p; if (b < 1) { t = [9, 7, 5, 3]; b = 1; }
    if (b > 9) { t = t.map(function (x) { return x - (b - 9); }); b = 9; } var im = function (n) { return { v: svg(48, 146, '<g class="tour">' + serie(n, function (j) { return rect(7, 126 - j * 13.5, 34, 13.5, '#7a5bd0', E, 2, 3); }).join('') + '</g>'), n: n + ' cube' + (n > 1 ? 's' : '') }; };
    return choix(im(b), [b - p, b + (b + p > 0 && b + p < 10 ? p : p > 0 ? -2 * p : -p * 2)].map(im), { classe: 'tours', dit: 'Regarde comment les tours changent. Quelle tour vient après ?', vue: svg(230, 146, tour(t, 5) + a(180, 0, rect(2, 90, 40, 50, '#fff7d6', '#f2a52b', 3, 9) + mot(22, 125, '?', 28))), aide: 'À chaque fois, il y a ' + Math.abs(p) + ' cube' + (Math.abs(p) > 1 ? 's' : '') + ' de ' + (p > 0 ? 'plus' : 'moins') + ' : ' + t.join(', ') + ', puis ' + b + '.' });
  };
  O.gs = { petit: petit, PETITS: PETITS };
})(typeof window === 'undefined' ? global : window);
