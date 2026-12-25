// La fête foraine du hasard, troisième allée (série 9) : probabilités en fractions et en pour cent, nombre attendu, moyenne et médiane,
// dénombrement, deux dés, plusieurs tirages. Complète donnees.js (l'objet Hasard). Une option v vaut « 3/8 » : verifier.js recompte tout ce qu'on voit.
(function (racine) {
  'use strict';
  var H = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : racine.Hasard, O = H.outils, pris = O.pris, entre = O.entre, melange = O.melange, zeros = O.zeros, qcm = O.qcm, urne = O.urne, COUL = H.COUL, cap = H.cap, somme = H.somme;
  var COULEURS = ['rouge', 'bleu', 'jaune', 'vert'];
  function pgcd(a, b) { return b ? pgcd(b, a % b) : a; }
  function s(k) { return k > 1 ? 's' : ''; }
  function simple(a, b) { var g = pgcd(a, b) || 1; return (a / g) + '/' + (b / g); }
  function egale(a, b) { var x = simple(a, b); return x === a + '/' + b ? '' : ' = ' + x; }
  function vaut(v) { var p = String(v).split('/'); return p.length > 1 ? p[0] / p[1] : +v; }
  // quatre réponses de valeurs différentes, rangées de la plus petite à la plus grande ; écrire(v) donne le texte
  function reponses(bon, pieges, ecrire) {
    var t = [bon]; pieges.forEach(function (v) { if (t.length < 4 && vaut(v) >= 0 && t.every(function (x) { return Math.abs(vaut(x) - vaut(v)) > 1e-9; })) t.push(v); });
    t.sort(function (a, b) { return vaut(a) - vaut(b); }); return { options: t.map(function (v) { return { t: ecrire ? ecrire(v) : String(v), v: v }; }), bon: t.indexOf(bon) };
  }
  function pour100(v) { return Math.round(vaut(v) * 100) + ' %'; }
  function virgule(v) { return String(Math.round(vaut(v) * 1000) / 1000).replace('.', ','); }
  function contenu(r, n, a, c, autres) { var b = zeros(a, c), i; for (i = a; i < n; i++) b.push(autres[(i - a) % autres.length]); return melange(r, b); }
  function cats(b) { return H.distincts(b).map(function (c) { return { cle: c, nom: COUL[c].m, coul: c }; }); }
  var FACES = [1, 2, 3, 4, 5, 6].map(function (v) { return { cle: v, nom: String(v) }; }), SOMMES = [2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12].map(function (v) { return { cle: v, nom: String(v) }; });
  // l'expérience qui suit : combien on en attendait, combien il y en a eu
  function essayer(d, exp, cles, nom, num, den, invite) { d.exp = exp; d.prevu = { cles: cles, nom: nom, num: num, den: den }; d.invite = invite; return d; }
  function unSac(b) { return urne(b, cats(b), [20, 200]); }

  /* ───────── 1. la chance en fraction ───────── */
  function gFraction(r, k) {
    var cs = melange(r, COULEURS), c = cs[0], C = COUL[c], n, a, b, x, bon, o, d, e;
    if (k === 0 || k === 2) {
      n = k ? pris(r, [7, 9]) : pris(r, [5, 7]); a = k ? pris(r, [2, 3, 5]) : entre(r, 2, n - 2); if (2 * a === n) a--; b = contenu(r, n, a, c, k ? [cs[1], cs[2]] : [cs[1]]); x = k ? n - a : a; bon = x + '/' + n;
      o = reponses(bon, [(n - x) + '/' + n, x + '/' + (n + x), '1/' + n, '1/2', (x + 1) + '/' + n]);
      d = qcm({ scene: { sorte: 'sac', boules: b }, options: o.options, bon: o.bon, raison: { kind: 'chance', c: [c], sauf: !!k },
        dit: 'On tire une boule sans regarder. Quelle est la probabilité ' + (k ? 'de ne *pas* tirer une boule ' + C.f : 'de tirer une boule *' + C.f + '*') + ' ?',
        mot: x + ' boules ' + (k ? 'ne sont pas ' + C.f + 's' : C.f + 's') + ' sur ' + n + ' : la probabilité est ' + bon + '.' + (k ? ' Avec les ' + a + '/' + n + ' de ' + C.f + 's, cela fait 1.' : ''),
        aide: 'En haut, le nombre de boules ' + (k ? 'qui ne sont pas ' + C.f + 's' : C.f + 's') + '. En bas, le nombre de boules en tout.' });
      return essayer(d, unSac(b), k ? H.distincts(b).filter(function (z) { return z !== c; }) : [c], k ? 'Pas de ' + C.f : cap(C.f), x, n, 'Vérifions : tire des boules.');
    }
    if (k === 1) {
      e = pris(r, [[2, 8], [4, 8], [6, 8], [2, 6], [4, 6], [2, 10], [4, 10], [6, 10]]); a = e[0]; n = e[1]; b = contenu(r, n, a, c, [cs[1]]); bon = simple(a, n);
      o = reponses(bon, [simple(n - a, n), '1/' + a, '1/3', '1/4', '2/3', '3/4', '1/2']);
      d = qcm({ scene: { sorte: 'roue', parts: b }, options: o.options, bon: o.bon, raison: { kind: 'chance', c: [c] },
        dit: 'On lance la roue. Quelle est la probabilité de tomber sur *' + C.le + '* ? La fraction est simplifiée.', mot: a + ' parts ' + C.f + 's sur ' + n + ' : ' + a + '/' + n + egale(a, n) + '.', aide: 'Écris d’abord : parts ' + C.f + 's sur parts en tout. Puis divise le haut et le bas par le même nombre.' });
      return essayer(d, unSac(b), [c], cap(C.m), a, n, 'Vérifions : lance la roue.');
    }
    if (k === 3) {
      e = pris(r, [['un nombre pair', [2, 4, 6]], ['un nombre impair', [1, 3, 5]], ['plus de 4', [5, 6]], ['au moins 3', [3, 4, 5, 6]], ['au plus 5', [1, 2, 3, 4, 5]], ['un multiple de 3', [3, 6]], ['moins de 3', [1, 2]]]); a = e[1].length; bon = simple(a, 6);
      o = reponses(bon, melange(r, ['1/6', '1/3', '1/2', '2/3', '5/6']));
      d = qcm({ scene: { sorte: 'de' }, options: o.options, bon: o.bon, raison: { kind: 'chance-de', dit: e[0] }, dit: 'On lance un dé. Quelle est la probabilité de faire *' + e[0] + '* ?', mot: a + ' faces sur 6 : ' + e[1].join(', ') + '. Cela fait ' + a + '/6' + egale(a, 6) + '.', aide: 'Écris les faces qui conviennent, compte-les, puis mets ce nombre sur 6. Simplifie si tu peux.' });
      return essayer(d, urne([1, 2, 3, 4, 5, 6], FACES, [60, 600]), e[1], cap(e[0]), a, 6, 'Vérifions : lance le dé un grand nombre de fois.');
    }
    n = pris(r, [8, 9, 10]); a = entre(r, 1, 3); e = entre(r, 2, 4); if (a === e) a = 1; b = melange(r, zeros(a, c).concat(zeros(e, cs[1]), zeros(n - a - e, cs[2]))); x = a + e; bon = x + '/' + n;
    o = reponses(bon, [a + '/' + n, e + '/' + n, (n - x) + '/' + n, (x + 1) + '/' + n, (x - 1) + '/' + n]);
    d = qcm({ scene: { sorte: 'roue', parts: b }, options: o.options, bon: o.bon, raison: { kind: 'chance', c: [c, cs[1]] }, dit: 'Quelle est la probabilité de tomber sur *' + C.le + ' ou ' + COUL[cs[1]].le + '* ?', mot: a + '/' + n + ' + ' + e + '/' + n + ' = ' + bon + '.', aide: 'Compte les parts des deux couleurs ensemble, puis toutes les parts de la roue.' });
    return essayer(d, unSac(b), [c, cs[1]], cap(C.m) + ' ou ' + COUL[cs[1]].m, x, n, 'Vérifions : lance la roue.');
  }

  /* ───────── 2. en pour cent ───────── */
  function gPourcent(r, k) {
    var cs = melange(r, COULEURS), c = cs[0], C = COUL[c], n = k === 0 ? pris(r, [4, 5]) : 10, a = k === 0 ? pris(r, n === 4 ? [1, 3] : [1, 2, 3, 4]) : pris(r, [2, 3, 4, 6, 7, 8]), b, bon, o, d, x = k === 3 ? n - a : a, p = Math.round(100 * x / n), roue = k !== 0, quoi = roue ? 'part' : 'boule';
    if (k === 4) return { type: 'fabrique', taille: 10, couleurs: cs.slice(0, 2), c: c, but: 'exact', k: a, dit: 'Prépare un sac de 10 boules où l’on a *' + a * 10 + ' %* de chances de tirer une boule ' + C.f + '.' };
    b = contenu(r, n, a, c, k === 0 ? [cs[1]] : [cs[1], cs[2]]); bon = x + '/' + n;
    o = reponses(bon, k === 2 ? ['1/' + a, a + '/100', a * 10 + '/10', (10 - a) + '/10'] : [(n - x) + '/' + n, x + '/100', (x * 100 / n + 5) + '/100', '1/2', '9/10'], k === 2 ? function (v) { return v === '1/' + a ? '1,' + a : v === a * 10 + '/10' ? String(a) : virgule(v); } : pour100);
    if (k === 2) { o.options.forEach(function (y) { if (y.t === '1,' + a) y.v = (10 + a) + '/10'; }); o.options.sort(function (y, z) { return vaut(y.v) - vaut(z.v); }); o.bon = o.options.findIndex(function (y) { return y.v === bon; }); }
    d = qcm({ scene: roue ? { sorte: 'roue', parts: b } : { sorte: 'sac', boules: b }, options: o.options, bon: o.bon, raison: { kind: 'chance', c: [c], sauf: k === 3 },
      dit: k === 2 ? 'Quelle est la probabilité de tomber sur *' + C.le + '*, écrite avec un *nombre à virgule* ?' : 'Combien de chances sur 100 a-t-on ' + (k === 3 ? 'de ne *pas* tomber sur ' + C.le : roue ? 'de tomber sur *' + C.le + '*' : 'de tirer une boule *' + C.f + '*') + ' ?',
      mot: bon + ' = ' + p + '/100, donc ' + (k === 2 ? virgule(bon) : p + ' %') + '.' + (k === 3 ? ' On peut aussi faire 100 − ' + a * 10 + '.' : ''),
      aide: 'Écris d’abord la fraction : ' + quoi + 's ' + (k === 3 ? 'qui conviennent' : C.f + 's') + ' sur ' + quoi + 's en tout. Puis ' + (k === 2 ? 'souviens-toi : 1/10 = 0,1.' : 'cherche la même fraction sur 100.') });
    return essayer(d, unSac(b), k === 3 ? H.distincts(b).filter(function (z) { return z !== c; }) : [c], k === 3 ? 'Pas de ' + C.m : cap(roue ? C.m : C.f), x, n, roue ? 'Vérifions : lance la roue.' : 'Vérifions : tire des boules.');
  }

  /* ───────── 3. comparer deux fractions ───────── */
  var PAIRES = [[[[2, 5], [5, 9]], [[3, 5], [4, 9]], [[2, 3], [5, 9]]], [[[3, 4], [5, 8]], [[1, 3], [2, 10]], [[1, 4], [3, 8]]], [[[2, 5], [4, 10]], [[2, 3], [6, 9]], [[3, 4], [6, 8]], [[3, 5], [6, 10]]], [[[2, 3], [4, 8]], [[3, 7], [6, 10]], [[4, 5], [6, 9]]], [[[5, 6], [7, 10]], [[3, 7], [2, 8]], [[1, 2], [5, 10]], [[4, 7], [4, 10]]]];
  function gFace(r, k) {
    var cs = melange(r, COULEURS), c = cs[0], C = COUL[c], sorte = k % 2 ? 'roue' : 'sac', p = pris(r, PAIRES[k]), A, B, v, m, un = sorte === 'roue' ? 'la roue' : 'le sac'; if (r() < 0.5) p = [p[1], p[0]];
    A = contenu(r, p[0][1], p[0][0], c, [cs[1]]); B = contenu(r, p[1][1], p[1][0], c, [cs[1]]); v = H.compare(p[0][0], p[0][1], p[1][0], p[1][1]); m = p[0][1] * p[1][1] / pgcd(p[0][1], p[1][1]);
    return qcm({ scene: { sorte: 'duel', quoi: sorte, A: A, B: B, c: c }, options: [{ t: cap(un) + ' A', v: 'A', z: 1 }, { t: cap(un) + ' B', v: 'B', z: 1 }, { t: 'Autant de chances', v: 'pareil', ic: 'egal' }], bon: ['A', 'B', 'pareil'].indexOf(v), raison: { kind: 'duel', A: A, B: B, c: c },
      dit: 'Tu gagnes avec ' + (sorte === 'roue' ? C.le : 'une boule ' + C.f) + '. ' + (sorte === 'roue' ? 'Quelle roue' : 'Quel sac') + ' te donne *le plus de chances* ?',
      mot: 'A : ' + p[0].join('/') + ', soit ' + p[0][0] * m / p[0][1] + '/' + m + '. B : ' + p[1].join('/') + ', soit ' + p[1][0] * m / p[1][1] + '/' + m + '. ' + (v === 'pareil' ? 'Les chances sont les mêmes.' : cap(un) + ' ' + v + ' est ' + (sorte === 'roue' ? 'meilleure.' : 'meilleur.')),
      aide: 'Écris les deux probabilités en fractions, puis mets-les sur le même nombre en bas : ' + m + '.',
      exp: { mode: 'duel', A: A.map(function (z) { return z === c; }), B: B.map(function (z) { return z === c; }), cats: [{ cle: 'A', nom: 'A', coul: c }, { cle: 'B', nom: 'B', coul: c }], lots: [20, 200] }, invite: 'Vérifions : ' + (sorte === 'roue' ? 'lance les deux roues' : 'tire dans les deux sacs') + ' un grand nombre de fois.' });
  }

  /* ───────── 4. combien de fois, à peu près ? ───────── */
  function gAttendu(r, k) {
    var cs = melange(r, COULEURS), c = cs[0], C = COUL[c], n, a, N, bon, o, b, d, e;
    if (k === 2) {
      e = pris(r, [['un 6', [6]], ['un 1', [1]], ['un nombre pair', [2, 4, 6]], ['5 ou 6', [5, 6]]]); a = e[1].length; N = pris(r, [60, 120, 300]); bon = N * a / 6; o = reponses(bon, [N * a / 12, N - bon, bon * 2, bon + 5, 6]);
      d = qcm({ scene: { sorte: 'de' }, options: o.options, bon: o.bon, raison: { kind: 'attendu-de', dit: e[0], N: N }, dit: 'On lance un dé *' + N + ' fois*. À peu près combien de fois fera-t-on ' + e[0] + ' ?', mot: 'La probabilité est ' + a + '/6' + egale(a, 6) + ', et ' + N + ' × ' + simple(a, 6) + ' = ' + bon + '.', aide: 'Cherche la probabilité, puis prends cette fraction de ' + N + '.' });
      return essayer(d, urne([1, 2, 3, 4, 5, 6], FACES, [N, N * 10]), e[1], cap(e[0]), a, 6, 'Vérifions : lance le dé.');
    }
    if (k === 4) {
      e = pris(r, [7, 4, 10, 5, 9]); a = H.facons(e); N = pris(r, [36, 72, 360]); bon = N * a / 36; o = reponses(bon, [bon * 2, N / 12 * 1, N / 6, N / 9, N / 4, N / 2]);
      d = qcm({ scene: { sorte: 'des' }, options: o.options, bon: o.bon, raison: { kind: 'attendu-des', somme: e, N: N }, dit: 'On lance deux dés *' + N + ' fois*. À peu près combien de fois la somme fera-t-elle ' + e + ' ?', mot: a + ' façons sur 36 de faire ' + e + '. Pour ' + N + ' lancers : ' + bon + ' fois.', aide: 'Il y a 36 lancers possibles. Compte ceux qui font ' + e + ', puis pense à ' + N + ' lancers.' });
      return essayer(d, { mode: 'des', cats: SOMMES, lots: [N, N * 10] }, [e], 'Somme ' + e, a, 36, 'Vérifions : lance les deux dés.');
    }
    e = pris(r, [[[1, 4], [3, 4], [2, 5]], [[3, 10], [7, 10], [3, 5]], null, [[3, 8], [5, 8], [2, 6]]][k]); a = e[0]; n = e[1]; N = n * pris(r, k === 0 ? [10] : k === 1 ? [10, 20] : [5, 25]); bon = N * a / n; b = contenu(r, n, a, c, [cs[1], cs[2]]);
    o = reponses(bon, [N - bon, N / n, N / 2, a, bon + n]);
    d = qcm({ scene: k === 1 ? { sorte: 'sac', boules: b } : { sorte: 'roue', parts: b }, options: o.options, bon: o.bon, raison: { kind: 'attendu', c: c, N: N },
      dit: (k === 1 ? 'On tire une boule, on la remet, et on recommence *' + N + ' fois*. À peu près combien de boules ' + C.f + 's ?' : 'On lance la roue *' + N + ' fois*. À peu près combien de fois ' + C.le + ' ?'), mot: 'La probabilité est ' + a + '/' + n + ' : ' + N + ' ÷ ' + n + ' × ' + a + ' = ' + bon + '.', aide: 'Cherche la probabilité : ' + (k === 1 ? 'boules ' : 'parts ') + C.f + 's sur ' + n + '. Puis prends cette fraction de ' + N + '.' });
    return essayer(d, urne(b, cats(b), [N, N * 10]), [c], cap(k === 1 ? C.f : C.m), a, n, k === 1 ? 'Vérifions : tire des boules.' : 'Vérifions : lance la roue.');
  }

  /* ───────── 5. moyenne, médiane, étendue ───────── */
  function gNotes(r, k) {
    var t, m, o, i, tri, bon, dit, mot, aide, kind = ['moyenne', 'mediane', 'etendue', 'mediane', 'manque'][k], n = k === 3 ? 6 : 5, tour = 0;
    do { t = []; for (i = 0; i < n; i++) t.push(entre(r, 2, 19)); tri = t.slice().sort(function (a, b) { return a - b; }); m = somme(t) / n; tour++; }
    while (tour < 5000 && (H.distincts(t).length < n || (k === 0 || k === 4) && m !== Math.floor(m) || k === 1 && (t[2] === tri[2] || Math.abs(m - tri[2]) < 1) || k === 3 && ((tri[2] + tri[3]) % 2 || tri[3] - tri[2] < 2 || tri[3] - tri[2] > 6)));
    if (kind === 'moyenne') { bon = m; o = [tri[2], tri[4] - tri[0], m + 1, m - 1]; dit = 'Voici les points de Pompon à cinq parties. Quelle est la *moyenne* ?'; mot = t.join(' + ') + ' = ' + somme(t) + ', et ' + somme(t) + ' ÷ 5 = ' + m + '.'; aide = 'Additionne les cinq nombres, puis divise par 5.'; }
    else if (k === 1) { bon = tri[2]; o = [t[2], Math.round(m), tri[1], tri[3]]; dit = 'Quelle est la *médiane* de ces points ? Il y en a autant en dessous qu’au-dessus.'; mot = 'Dans l’ordre : ' + tri.join(', ') + '. Le nombre du milieu est ' + bon + '.'; aide = 'Range d’abord les nombres du plus petit au plus grand. La médiane est celui du milieu.'; }
    else if (k === 2) { bon = tri[4] - tri[0]; o = [tri[4], tri[4] - tri[1], tri[3] - tri[0], bon + 1]; dit = 'Quelle est l’*étendue* de ces points ? C’est l’écart entre le plus grand et le plus petit.'; mot = tri[4] + ' − ' + tri[0] + ' = ' + bon + '.'; aide = 'Cherche le plus grand nombre, puis le plus petit, et fais la soustraction.'; }
    else if (k === 3) { bon = (tri[2] + tri[3]) / 2; o = [tri[2], tri[3], (t[2] + t[3]) / 2, bon + 1].filter(function (x) { return x === Math.floor(x); }); dit = 'Six parties, cette fois. Quelle est la *médiane* ? Prends le milieu des deux nombres du centre.'; mot = 'Dans l’ordre : ' + tri.join(', ') + '. Au milieu de ' + tri[2] + ' et ' + tri[3] + ', il y a ' + bon + '.'; aide = 'Range les six nombres. La médiane est à mi-chemin entre le troisième et le quatrième.'; }
    else { bon = t[4]; t = t.slice(0, 4).concat([null]); o = [m, bon + 2, bon - 2, Math.abs(5 * m - somme(t.slice(0, 4)) - m)]; dit = 'La moyenne des cinq parties est *' + m + '*. Combien de points à la dernière ?'; mot = '5 × ' + m + ' = ' + 5 * m + ' points en tout, moins ' + somme(t.slice(0, 4)) + ' : il reste ' + bon + '.'; aide = 'Cherche le total : 5 fois la moyenne. Puis enlève les points des quatre premières parties.'; }
    o = reponses(bon, o.concat([bon + 3, bon + 4, bon - 1])); return qcm({ scene: { sorte: 'notes', notes: t }, options: o.options, bon: o.bon, raison: { kind: 'notes', q: kind, m: m }, dit: dit, mot: mot, aide: aide });
  }

  /* ───────── 6. compter sans tout écrire ───────── */
  var TOUTES = ['rouge', 'bleu', 'jaune', 'vert', 'violet'], FORMES = ['balle', 'cube', 'etoile'];
  function gDenombre(r, k) {
    var cs = melange(r, TOUTES), n, m, q, bon, o, rangs, dit, mot, aide;
    if (k === 0) { n = entre(r, 2, 3); m = entre(r, 2, 4); q = entre(r, 2, 4); bon = n * m * q; rangs = [n, m, q].map(function (x, i) { return { f: FORMES[i], cs: melange(r, TOUTES).slice(0, x) }; }); o = [n + m + q, n * m, n * m + q, bon + n, bon - q]; dit = 'Un lot, c’est une balle, un cube et une étoile. Combien de *lots différents* peut-on faire ?'; mot = n + ' × ' + m + ' × ' + q + ' = ' + bon + ' lots.'; aide = 'Pour chaque balle, on peut prendre chaque cube, et pour chacun de ces choix, chaque étoile. On multiplie.'; }
    else if (k === 1) { n = pris(r, [3, 4, 5]); bon = [6, 24, 120][n - 3]; rangs = [{ f: 'cube', cs: cs.slice(0, n) }]; o = [n * n, n * (n - 1), n, bon * 2, bon / 2]; dit = 'De combien de façons peut-on *aligner* ces ' + n + ' cubes, du premier au dernier ?'; mot = [5, 4, 3, 2, 1].slice(5 - n).join(' × ') + ' = ' + bon + ' façons.'; aide = 'Choisis le premier cube : ' + n + ' choix. Pour le deuxième, il ne reste que ' + (n - 1) + ' choix, et ainsi de suite.'; }
    else if (k === 2) { n = pris(r, [4, 5]); bon = n * (n - 1) / 2; rangs = [{ f: 'balle', cs: cs.slice(0, n) }]; o = [n * (n - 1), n * 2, n, bon + 2, bon + 1]; dit = 'On prend *2 balles* parmi ces ' + n + ', sans s’occuper de l’ordre. Combien de choix possibles ?'; mot = n + ' × ' + (n - 1) + ' = ' + n * (n - 1) + ', mais chaque paire est comptée deux fois : ' + bon + '.'; aide = 'Associe la première balle à toutes les autres, puis la deuxième à celles qui suivent, et additionne.'; }
    else if (k === 3) { n = pris(r, [4, 5]); bon = n * (n - 1); rangs = [{ f: 'etoile', cs: cs.slice(0, n) }]; o = [bon / 2, n * n, n * 2, bon + n * 2, bon - 1]; dit = 'Une étoile pour le *premier* prix, une autre pour le *deuxième*. Combien de résultats possibles ?'; mot = n + ' choix pour le premier prix, puis ' + (n - 1) + ' pour le deuxième : ' + n + ' × ' + (n - 1) + ' = ' + bon + '.'; aide = 'Pour le premier prix, il y a ' + n + ' étoiles. Combien en reste-t-il pour le deuxième ?'; }
    else { n = pris(r, [3, 4, 5]); bon = n * n * n; q = cs.slice(0, n); rangs = [0, 1, 2].map(function () { return { f: 'balle', cs: q }; }); o = [n * 3, n * n, n * (n - 1) * (n - 2), bon * 2]; dit = 'Un cadenas a *3 boutons*. Chacun peut prendre ces ' + n + ' couleurs, même deux fois la même. Combien de codes ?'; mot = n + ' × ' + n + ' × ' + n + ' = ' + bon + ' codes.'; aide = 'Il y a ' + n + ' choix pour le premier bouton, encore ' + n + ' pour le deuxième, et ' + n + ' pour le troisième.'; }
    o = reponses(bon, o.concat([bon + 1, bon + 4])); return qcm({ scene: { sorte: 'choix', rangs: rangs }, options: o.options, bon: o.bon, raison: { kind: 'denombre', q: ['produit', 'ordre', 'paires', 'podium', 'code'][k] }, dit: dit, mot: mot, aide: aide });
  }

  /* ───────── 7. les 36 lancers de deux dés ───────── */
  function gDeuxDes(r, k) {
    var e = [['somme', entre(r, 3, 11)], ['double', 0], pris(r, [['min', 11], ['min', 10], ['min', 9], ['min', 8], ['max', 3], ['max', 4], ['max', 5], ['max', 6]]), ['un', entre(r, 1, 6)], pris(r, [['impairs', 0], ['pareille', 0]])][k], ev = e[0], v = e[1], bon = 0, x, y, o, d, noms, cles = [], pourquoi;
    for (x = 1; x <= 6; x++) for (y = 1; y <= 6; y++) if (H.deuxDes(ev, v, x, y)) { bon++; if (cles.indexOf(x + y) < 0) cles.push(x + y); }
    noms = { somme: 'que la somme fasse *' + v + '*', double: 'de faire un *double*, deux fois le même nombre', min: 'que la somme fasse *au moins ' + v + '*', max: 'que la somme fasse *au plus ' + v + '*', un: 'd’avoir *au moins un ' + v + '*', impairs: 'que les deux dés soient *impairs*', pareille: 'que la somme soit *paire*' };
    pourquoi = { somme: 'on compte les cases où la somme fait ' + v, double: 'un double pour chaque nombre, de 1 à 6', min: 'on compte les sommes de ' + v + ' à 12', max: 'on compte les sommes de 2 à ' + v, un: '6 avec le dé rouge, 6 avec le bleu, mais le double ' + v + ' est compté deux fois', impairs: '3 nombres impairs sur chaque dé, et 3 × 3 = 9', pareille: 'deux nombres pairs, ou deux impairs' };
    o = reponses(bon + '/36', melange(r, { somme: ['1/36', (bon + 1) + '/36', (bon - 1) + '/36', '1/11', '12/36'], double: ['1/36', '2/36', '12/36', '18/36'], min: [(bon + 2) + '/36', (bon + 4) + '/36', '18/36', '1/36'], max: [(bon + 2) + '/36', (bon + 4) + '/36', '18/36', '1/36'], un: ['12/36', '6/36', '1/36', '18/36'], impairs: ['18/36', '12/36', '6/36', '3/36'], pareille: ['9/36', '12/36', '21/36', '6/36'] }[ev]));
    d = qcm({ scene: { sorte: 'des' }, options: o.options, bon: o.bon, raison: { kind: 'des36', ev: ev, v: v }, dit: 'On lance deux dés. Quelle est la probabilité ' + noms[ev] + ' ?', mot: bon + ' lancers sur 36' + (egale(bon, 36) ? ', soit ' + simple(bon, 36) : '') + ' : ' + pourquoi[ev] + '.', aide: 'Deux dés, cela fait 6 × 6 = 36 lancers. Compte ceux qui conviennent : le dé rouge et le dé bleu peuvent échanger leurs points.' });
    return ['somme', 'min', 'max', 'pareille'].indexOf(ev) < 0 ? d : essayer(d, { mode: 'des', cats: SOMMES, lots: [100, 1000] }, cles, { somme: 'Somme ' + v, min: 'Au moins ' + v, max: 'Au plus ' + v, pareille: 'Somme paire' }[ev], bon, 36, 'Vérifions : lance les deux dés un grand nombre de fois.');
  }

  /* ───────── 8. un tirage après l'autre ───────── */
  function gSuites(r, k) {
    var cs = melange(r, COULEURS), c = cs[0], C = COUL[c], B = COUL[cs[1]], a, n, b, x, y, bon, o, dit, mot, aide, q = ['garde', 'gardeAutre', 'deuxRemise', 'deuxSans', 'memoire'][k];
    if (k < 2) {
      n = pris(r, [6, 7, 8]); a = pris(r, [2, 3, 4]); if (2 * a === n) n++; b = contenu(r, n, a, c, [cs[1]]); x = k ? n - a : a - 1; y = n - 1; bon = x + '/' + y; o = [(k ? n - a : a) + '/' + n, x + '/' + n, a + '/' + y, (x + 1) + '/' + y, (y - x) + '/' + y];
      dit = 'On a tiré une boule ' + C.f + ' de ce sac, et on la *garde*. Quelle est la probabilité que la suivante soit *' + (k ? B : C).f + '* ?'; mot = 'Il ne reste que ' + y + ' boules, dont ' + x + ' ' + (k ? B : C).f + s(x) + ' : ' + bon + '.'; aide = 'Imagine le sac sans cette boule ' + C.f + '. Combien de boules reste-t-il en tout, et combien de ' + (k ? B : C).f + 's ?';
    } else if (k < 4) {
      n = pris(r, [3, 4, 5]); a = n === 3 ? 2 : pris(r, n === 4 ? [2, 3] : [2, 3, 4]); b = contenu(r, n, a, c, [cs[1]]); x = k === 2 ? a * a : a * (a - 1); y = k === 2 ? n * n : n * (n - 1); bon = x + '/' + y;
      o = [a + '/' + n, k === 2 ? a * (a - 1) + '/' + n * (n - 1) : a * a + '/' + n * n, 2 * a + '/' + 2 * n, (a - 1) + '/' + n, '1/' + y, (x + 1) + '/' + y];
      dit = 'On tire une boule, on la ' + (k === 2 ? '*remet*' : '*garde*') + ', puis on en tire une autre. Quelle est la probabilité d’avoir *deux boules ' + C.f + 's* ?'; mot = a + '/' + n + ' × ' + (k === 2 ? a + '/' + n : (a - 1) + '/' + (n - 1)) + ' = ' + bon + '.' + (k === 2 ? ' Le sac est le même aux deux tirages.' : ' Au deuxième tirage, il manque une boule ' + C.f + '.');
      aide = 'Cherche la probabilité au premier tirage, puis au deuxième, ' + (k === 2 ? 'avec le même sac' : 'avec une boule en moins') + '. Ensuite, multiplie les deux fractions.';
    } else {
      n = pris(r, [4, 6, 8]); a = n / 2; x = entre(r, 4, 6); b = contenu(r, n, a, c, [cs[1]]); bon = '1/2'; o = ['1/' + x, '1/' + Math.pow(2, x + 1), '9/10', '0/1'];
      dit = 'La roue vient de tomber *' + x + ' fois de suite* sur ' + C.le + '. Quelle est la probabilité que ce soit encore ' + C.le + ' au prochain tour ?'; mot = 'La roue n’a pas de mémoire : ' + a + ' parts sur ' + n + ', comme à chaque tour. C’est 1/2.'; aide = 'La roue se souvient-elle des tours d’avant ? Regarde seulement ses parts.';
      o = reponses(bon, o, function (v) { return v === '0/1' ? '0' : v; }); return essayer(qcm({ scene: { sorte: 'roue', parts: b }, options: o.options, bon: o.bon, raison: { kind: 'suite', q: q, c: c }, dit: dit, mot: mot, aide: aide }), unSac(b), [c], cap(C.m), a, n, 'Vérifions : lance la roue.');
    }
    o = reponses(bon, o); return qcm({ scene: { sorte: 'sac', boules: b }, options: o.options, bon: o.bon, raison: { kind: 'suite', q: q, c: c, autre: cs[1] }, dit: dit, mot: mot, aide: aide });
  }

  H.deuxDes = function (ev, v, x, y) { return ev === 'somme' ? x + y === v : ev === 'double' ? x === y : ev === 'min' ? x + y >= v : ev === 'max' ? x + y <= v : ev === 'un' ? x === v || y === v : ev === 'impairs' ? x % 2 === 1 && y % 2 === 1 : (x + y) % 2 === 0; };
  H.ACT[9] = [{ id: 'fraction', nom: 'La chance en fraction', gen: gFraction }, { id: 'pourcent', nom: 'Les pour cent', gen: gPourcent }, { id: 'face', nom: 'Face à face', gen: gFace }, { id: 'attendu', nom: 'Combien de fois ?', gen: gAttendu },
    { id: 'notes', nom: 'Moyenne et médiane', gen: gNotes }, { id: 'denombre', nom: 'Compter sans tout écrire', gen: gDenombre }, { id: 'deuxdes', nom: 'Les 36 lancers', gen: gDeuxDes }, { id: 'suites', nom: 'Un tirage après l’autre', gen: gSuites }];
  if (typeof module !== 'undefined' && module.exports) module.exports = H;
})(typeof window !== 'undefined' ? window : this);
