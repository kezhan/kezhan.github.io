/* Les instruments : la théorie. Ni dessin, ni son, ni page : verifier.js relit ce fichier et refait les comptes.
 * Hauteurs en demi-tons, 60 = do écrit sous la portée. Le xylophone d'enfant et la flûte soprano sonnent une octave plus haut (son.js s'en charge). */
(function (racine) {
  'use strict';
  var M = {};
  // les huit lames, du grave à l'aigu ; le ré aigu ne sert qu'à la flûte. Mêmes couleurs que l'orchestre des lutins.
  M.NOTES = [{ m: 60, nom: 'do', c: '#d93a32' }, { m: 62, nom: 'ré', c: '#e8761c' }, { m: 64, nom: 'mi', c: '#e0a400' }, { m: 65, nom: 'fa', c: '#2f9e58' }, { m: 67, nom: 'sol', c: '#1596a8' }, { m: 69, nom: 'la', c: '#3d6bd6' }, { m: 71, nom: 'si', c: '#8a4cc8' }, { m: 72, nom: 'do', c: '#d94a8c', haut: 1 }, { m: 74, nom: 'ré', c: '#b5551a', haut: 1 }];
  M.note = function (m) { return M.NOTES.filter(function (n) { return n.m === m; })[0] || null; };
  M.dire = function (m) { var n = M.note(m); return n ? n.nom + (n.haut ? ' aigu' : '') : m > 60 && m < 80 ? M.nommer(m) + (m > 74 ? ' aigu' : '') : ''; };
  // une note qui n'est pas dans la gamme de do : le fa dièse et le do dièse du violon. La couleur est celle de la lame d'à côté
  M.fiche = function (m) { return M.note(m) || { m: m, nom: M.nommer(m).replace(' dièse', '♯').replace(' bémol', '♭'), c: M.couleur(M.note(m % 12 + 60) ? m : m - 1), haut: m > 74 ? 1 : 0 }; };
  // la place sur la portée, en demi-interlignes au-dessus du do sous la portée (une ligne supplémentaire) ; le mi, 2, est sur la première ligne
  M.degre = function (m) { return Math.floor(m / 12) * 7 + [0, 0, 1, 2, 2, 3, 3, 4, 5, 5, 6, 6][m % 12] - 35; };

  // le signe à écrire devant chaque note d'une partie : '♯', '♭', '♮' (la même ligne portait un signe juste avant), ou rien. Pas d'armure : chaque dièse se voit devant sa note
  M.signes = function (P) { var vu = {}; return P.map(function (n) { var d = M.degre(n.m), nom = M.nommer(n.m), s = / dièse/.test(nom) ? '♯' : / bémol/.test(nom) ? '♭' : vu[d] ? '♮' : ''; vu[d] = s === '♯' || s === '♭'; return s; }); };

  /* La flûte à bec soprano. Trou 0 : le pouce, derrière ; 1 à 3 : main gauche ; 4 à 7 : main droite. 1 = bouché.
   * Doigté baroque : tableau « Recorder in C » du paquet recorder-fingering (A. Munn), recoupé note par note (outils-jeux/sources.md). L'allemand ne change ici que le fa.
   * Le fa dièse n'y est pas : les sources ne disent pas toutes la même chose du trou 6. */
  M.DOIGTS = ['pouce gauche', 'index gauche', 'majeur gauche', 'annulaire gauche', 'index droit', 'majeur droit', 'annulaire droit', 'petit doigt droit'];
  M.FLUTE = { 60: '11111111', 62: '11111110', 64: '11111100', 65: '11111011', 67: '11110000', 69: '11100000', 70: '11011000', 71: '11000000', 72: '10100000', 74: '00100000' };
  M.FA_ALLEMAND = '11111000';
  M.trous = function (m, allemande) { return (allemande && m === 65 ? M.FA_ALLEMAND : M.FLUTE[m]) || ''; };
  M.entendre = function (trous, allemande) {      // la note que donnent ces trous ; 0 si ce n'en est pas une du tableau
    return +Object.keys(M.FLUTE).filter(function (m) { return M.trous(+m, allemande) === trous; })[0] || 0;
  };
  M.direTrous = function (t) {
    if (t === '11111111') return 'tous les trous';
    var g = ['pouce', 'index', 'majeur', 'annulaire'].filter(function (x, i) { return t[i] === '1'; }), d = ['index', 'majeur', 'annulaire', 'petit doigt'].filter(function (x, i) { return t[i + 4] === '1'; });
    return 'main gauche, ' + g.join(', ') + (d.length ? ' ; main droite, ' + d.join(', ') : '');
  };

  /* La batterie, pour une mesure : [moment en noires, pièces]. g grosse caisse, c caisse claire, h charleston.
   * 4 temps : le rythme de base du rock. 3 temps : la valse. 6/8 : deux temps, la grosse caisse puis la caisse claire, le charleston entre les deux. */
  M.PIECES = { h: { nom: 'charleston', c: '#e0a400', membre: 'main droite' }, c: { nom: 'caisse claire', c: '#3d6bd6', membre: 'main gauche' }, g: { nom: 'grosse caisse', c: '#d93a32', membre: 'pied droit' }, t: { nom: 'tom', c: '#2f9e58' }, y: { nom: 'cymbale', c: '#8a4cc8' } };
  M.mesure = function (c) { var x = c.mesure.split('/'); return 4 * x[0] / x[1]; };
  M.rythme = function (mesure, complet) {
    if (mesure === '6/8') return complet ? [[0, 'g'], [0.5, 'h'], [1, 'h'], [1.5, 'c'], [2, 'h'], [2.5, 'h']] : [[0, 'g'], [1.5, 'c']];
    if (mesure === '3/4') return complet ? [[0, 'hg'], [1, 'hc'], [2, 'hc']] : [[0, 'g'], [1, 'c'], [2, 'c']];
    var l = [], n = mesure === '2/4' ? 2 : 4, i; for (i = 0; i < n; i++) { l.push([i, (complet ? 'h' : '') + (i % 2 ? 'c' : 'g')]); if (complet) l.push([i + 0.5, 'h']); } return l;
  };

  /* Les cordes, de la plus proche du menton à la plus proche du sol : comme sur un dessin d'accord. vide : la note de la corde à vide ; cases : ce que montre le manche.
   * La guitare s'écrit une octave plus haut qu'elle ne sonne (son.js s'en charge). Le sol du ukulélé est plus aigu que son do : c'est l'accord habituel.
   * Accords : les cases (x : cette corde ne sonne pas), puis les doigts (1 index, 2 majeur, 3 annulaire, 4 petit doigt). Deux tables lues et comparées (outils-jeux/sources.md).
   * Pas d'accord barré, où un doigt écrase plusieurs cordes : trop dur pour une petite main. Une chanson change donc de ton pour les éviter. */
  M.CORDES = {
    ukulele: { cases: 4, vide: [67, 60, 64, 69], noms: ['sol', 'do', 'mi', 'la'], accords: { C: ['0003', '0003'], C7: ['0001', '0001'], D: ['2220', '1230'], Dm: ['2210', '2310'], E7: ['1202', '1203'], Em: ['0432', '0321'], F: ['2010', '2010'], G: ['0232', '0132'], G7: ['0212', '0213'], Gm: ['0231', '0231'], A: ['2100', '2100'], A7: ['0100', '0100'], Am: ['2000', '2000'] } },
    guitare: { cases: 3, vide: [52, 57, 62, 67, 71, 76], noms: ['mi', 'la', 'ré', 'sol', 'si', 'mi'], accords: { C: ['x32010', '032010'], D: ['xx0232', '000132'], D7: ['xx0212', '000213'], Dm: ['xx0231', '000231'], E: ['022100', '023100'], E7: ['020100', '020100'], Em: ['022000', '023000'], G: ['320003', '210003'], G7: ['320001', '320001'], A: ['x02220', '001230'], A7: ['x02020', '002030'], Am: ['x02210', '002310'], B7: ['x21202', '021304'] } },
    /* Violon, erhu, guzheng : pas d'accords ici, et toute la chanson est jouée un ton plus haut (saut), en ré, là où le débutant pose ses premiers doigts. f n'est plus une case, c'est un doigt.
     * ecarts : ce que chaque doigt ajoute à la corde à vide, en demi-tons. Première position en ré : index +2, majeur +4 (tout contre l'annulaire), annulaire +5, petit doigt +7. Le même écart sert sur les deux cordes du milieu, et sur les deux cordes de l'erhu. */
    violon: { cases: 4, saut: 2, ecarts: [0, 2, 4, 5, 7], archet: 1, voix: 'violon', vide: [55, 62, 69, 76], noms: ['sol', 'ré', 'la', 'mi'], accords: {} },
    erhu: { cases: 4, saut: 2, ecarts: [0, 2, 4, 5, 7], archet: 1, voix: 'erhu', vide: [62, 69], noms: ['ré', 'la'], accords: {} },
    // le guzheng : sept de ses vingt et une cordes. Il n'a ni sol ni do dièse : la main gauche appuie, à gauche du chevalet, sur la corde d'en dessous (appui : corde → demi-tons gagnés)
    guzheng: { cases: 1, saut: 2, appui: { 2: 1, 4: 2 }, voix: 'guzheng', vide: [62, 64, 66, 69, 71, 74, 76], noms: ['ré', 'mi', 'fa♯', 'la', 'si', 'ré', 'mi'], accords: {} } };
  M.monte = function (id, c, f) { var I = M.CORDES[id]; return I.appui ? (f ? I.appui[c] || 0 : 0) : I.ecarts ? I.ecarts[f] : f; };      // ce que ce doigt ajoute à cette corde, en demi-tons
  M.QUATRE = ['', 'l’index', 'le majeur', 'l’annulaire', 'le petit doigt'];
  var TOUTES = ['do', 'do dièse', 'ré', 'mi bémol', 'mi', 'fa', 'fa dièse', 'sol', 'la bémol', 'la', 'si bémol', 'si'], LETTRES = { C: 0, D: 2, E: 4, F: 5, G: 7, A: 9, B: 11 };
  M.nommer = function (m) { return TOUTES[m % 12]; };
  M.couleur = function (pc) { var n = M.NOTES.filter(function (x) { return x.m % 12 === pc % 12; })[0]; return n ? n.c : '#7b6f8f'; };
  // l'accord écrit « G7 » : ses notes, son nom dit et son nom court
  M.lireAccord = function (cle) { var r = LETTRES[cle[0]], t = cle.slice(1), e = t === '7' ? [0, 4, 7, 10] : t === 'm' ? [0, 3, 7] : [0, 4, 7]; return { cle: cle, base: r, notes: e.map(function (x) { return (x + r) % 12; }).sort(function (a, b) { return a - b; }), nom: TOUTES[r] + (t === '7' ? ' 7' : t === 'm' ? ' mineur' : ''), court: TOUTES[r] + (t === 'm' ? ' m' : t) }; };
  M.accordsDe = function (id) {
    var I = M.CORDES[id]; return I.liste || (I.liste = Object.keys(I.accords).map(function (k) { var a = M.lireAccord(k), x = I.accords[k]; a.cases = x[0].split('').map(function (f) { return f === 'x' ? -1 : +f; }); a.doigts = x[1].split('').map(Number); a.combien = a.doigts.filter(Boolean).length; return a; }));
  };
  M.trouverAccord = function (id, notes, s) { var k = notes.map(function (x) { return (x + s + 24) % 12; }).sort(function (a, b) { return a - b; }).join(); return M.accordsDe(id).filter(function (a) { return a.notes.join() === k; })[0] || null; };
  // le ton où cette chanson demande le moins de doigts à déplacer ; null si elle demande toujours un accord barré
  M.tonAccords = function (id, c) {
    var cle = id + '-' + c.id, mieux = null, s; if (cle in tons) return tons[cle];
    for (s = -6; s <= 5; s++) { var l = c.accords.map(function (a) { return M.trouverAccord(id, a[3], s); }), prix = 0; if (l.some(function (a) { return !a; })) continue; l.forEach(function (a, i) { if (i && l[i - 1] === a) return; prix += a.combien + 1; }); if (!mieux || prix < mieux.prix || prix === mieux.prix && Math.abs(s) < Math.abs(mieux.s)) mieux = { s: s, prix: prix }; }
    return (tons[cle] = mieux ? mieux.s : null);
  };
  var tons = {};
  // où jouer cette note, tout en haut du manche ; au ukulélé, l'air se joue sur les trois autres cordes, car celle de sol est aiguë
  M.place = function (id, m) { var I = M.CORDES[id], mieux = null; I.vide.forEach(function (v, c) { for (var f = 0; f <= (I.voix ? I.cases : 3); f++) if (v + M.monte(id, c, f) === m && !(id === 'ukulele' && c === 0) && (!mieux || f < mieux.f)) mieux = { c: c, f: f }; }); return mieux; };
  // une corde pincée, calculée (Karplus et Strong, 1983) : un bruit bref tourne en rond, un peu plus doux à chaque tour. h : hauteur en hertz ; e : échantillons par seconde
  M.pincer = function (h, e, duree, doux) {
    var tour = e / h - 0.5, n = Math.floor(tour - 0.1), reste = tour - n, a = (1 - reste) / (1 + reste), perte = Math.pow(10, -3 / (h * 2.6)), l = Math.floor(e * duree), s = new Float32Array(l), t = new Float32Array(n), i, bas = 0, moy = 0, k = 0, av = 0, px = 0, py = 0, g = 12345, max = 0;
    for (i = 0; i < n; i++) { g = (g * 1103515245 + 12345) % 2147483648; bas += (1 - doux) * (g / 1073741824 - 1 - bas); t[i] = bas; moy += bas / n; } for (i = 0; i < n; i++) t[i] -= moy;
    for (i = 0; i < l; i++) { var x = t[k], y = (x + av) * 0.5 * perte; av = x; var z = a * y + px - a * py; px = y; py = z; t[k] = z; k = (k + 1) % n; s[i] = x; max = Math.max(max, Math.abs(x)); }
    for (i = 0; i < l; i++) s[i] *= (i < 40 ? i / 40 : 1) * Math.min(1, (l - i) / (e * 0.1)) / max; return s;
  };

  /* Les niveaux. n : une phrase ; long : 'debut' ou 'tout' ; lumiere : l'instrument montre où jouer ; lire : 'nom' ou 'portee' ; tempo : on joue en rythme, à cette part de la vraie vitesse. */
  M.INSTRUMENTS = [
    { id: 'xylo', nom: 'Le xylophone', court: 'xylophone', niveaux: [
      { nom: 'Le début', dit: 'Touche la lame qui brille.', long: 'debut', lumiere: 1, lire: 'nom' },
      { nom: 'Toute la chanson', dit: 'Toute la chanson ! Une main, puis l’autre : regarde la baguette.', long: 'tout', lumiere: 1, lire: 'nom', mains: 1 },
      { nom: 'Sans lumière', dit: 'Plus de lumière. Lis le nom de la note, puis joue-la.', long: 'tout', lire: 'nom', mains: 1 },
      { nom: 'Sur la portée', dit: 'Lis la note sur la portée, puis joue-la.', long: 'tout', lire: 'portee' },
      { nom: 'En rythme', dit: 'La musique avance toute seule. Joue quand la note passe sous le trait.', long: 'tout', lumiere: 1, lire: 'nom', tempo: 0.7 }] },
    { id: 'batterie', nom: 'La batterie', court: 'batterie', niveaux: [
      { nom: 'Boum, tchac', dit: 'Tu fais avancer la chanson ! Touche le tambour qui brille.', long: 16, lumiere: 1 },
      { nom: 'Avec le charleston', dit: 'Avec le charleston, la cymbale double. Quand deux brillent, touche les deux.', long: 16, lumiere: 1, complet: 1 },
      { nom: 'Boum, tchac en rythme', dit: 'La musique avance toute seule. Frappe quand le rond passe sous le trait.', long: 32, lumiere: 1, tempo: 0.8 },
      { nom: 'Le batteur du groupe', dit: 'Les trois ensemble, en rythme. Tu tiens tout le groupe !', long: 32, lumiere: 1, complet: 1, tempo: 0.7 }] },
    { id: 'flute', nom: 'La flûte à bec', court: 'flûte', niveaux: [
      { nom: 'Le début', dit: 'Bouche les trous qui brillent, puis souffle.', long: 'debut', lumiere: 1, lire: 'nom' },
      { nom: 'Toute la chanson', dit: 'Toute la chanson ! Bouche les trous qui brillent, puis souffle.', long: 'tout', lumiere: 1, lire: 'nom' },
      { nom: 'Sans lumière', dit: 'Plus de lumière. Lis le nom de la note, trouve les trous, puis souffle.', long: 'tout', lire: 'nom' },
      { nom: 'Sur la portée', dit: 'Lis la note sur la portée, trouve les trous, puis souffle.', long: 'tout', lire: 'portee' }] },
    { id: 'ukulele', nom: 'Le ukulélé', court: 'ukulélé', niveaux: cordes() },
    { id: 'guitare', nom: 'La guitare', court: 'guitare', niveaux: cordes() },
    { id: 'violon', nom: 'Le violon', court: 'violon', niveaux: doigts3('Touche ce qui brille. Le numéro, c’est ton doigt : 1, c’est l’index.', 'Toute la chanson ! Quand le haut brille, la corde joue à vide, sans doigt.') },
    { id: 'erhu', nom: 'L’erhu', court: 'erhu', niveaux: doigts3('Deux cordes seulement ! Touche ce qui brille. Le numéro, c’est ton doigt.', 'Toute la chanson ! Quand le haut brille, la corde joue à vide, sans doigt.') },
    { id: 'guzheng', nom: 'Le guzheng', court: 'guzheng', niveaux: doigts3('Pince la corde qui brille. Si c’est en haut, appuie : la note monte.', 'Toute la chanson ! Quand le haut brille, la main gauche appuie : la note monte.') }];
  function doigts3(un, deux) { return [{ nom: 'Le début', dit: un, long: 'debut', lumiere: 1, lire: 'nom' }, { nom: 'Toute la chanson', dit: deux, long: 'tout', lumiere: 1, lire: 'nom' }, { nom: 'Sans lumière', dit: 'Plus de lumière. Lis le nom de la note, puis trouve-la.', long: 'tout', lire: 'nom' },
    { nom: 'Sur la portée', dit: 'Lis la note sur la portée, puis joue-la. Le dièse la monte un petit peu.', long: 'tout', lire: 'portee' }, { nom: 'En rythme', dit: 'La musique avance toute seule. Joue quand la note passe sous le trait.', long: 'tout', lumiere: 1, lire: 'nom', tempo: 0.6 }]; }
  // jeu : 'accords', on pose les doigts puis on gratte ; 'gratte', les doigts se posent tout seuls
  function cordes() {
    return [
      { nom: 'Le début', dit: 'Touche la case qui brille. Le numéro, c’est ton doigt : 1, c’est l’index.', long: 'debut', lumiere: 1, lire: 'nom' },
      { nom: 'Toute la chanson', dit: 'Toute la chanson ! Quand le haut brille, la corde joue à vide, sans doigt.', long: 'tout', lumiere: 1, lire: 'nom' },
      { nom: 'Sur la tablature', dit: 'Plus de lumière. Chaque ligne est une corde, et le numéro dit la case.', long: 'tout', lire: 'tablature' },
      { nom: 'Les accords', dit: 'Pose les doigts qui brillent, puis gratte. La chanson avance avec toi !', long: 32, lumiere: 1, jeu: 'accords' },
      { nom: 'Gratte en rythme', dit: 'Les doigts se posent tout seuls. Gratte à chaque temps, avec la musique.', long: 32, lumiere: 1, jeu: 'gratte', tempo: 0.75 }];
  }
  M.instrument = function (id) { return M.INSTRUMENTS.filter(function (i) { return i.id === id; })[0] || M.INSTRUMENTS[0]; };

  M.chansons = function (id, C) {      // celles que cet instrument peut jouer, des plus simples aux plus longues
    if (id === 'xylo') return C.filter(function (c) { return c.notes.every(function (n) { return n[2] <= 72; }); });
    if (id === 'batterie') return C.filter(function (c) { return !c.levee && /^(2|3|4)\/4$|^6\/8$/.test(c.mesure); });
    if (M.CORDES[id] && M.CORDES[id].voix) return C.filter(function (c) { return c.notes.every(function (n) { return M.place(id, n[2] + M.ton(id, c, false)); }); });
    if (M.CORDES[id]) return C.filter(function (c) { return M.tonAccords(id, c) !== null && c.notes.every(function (n) { return M.place(id, n[2]); }); });
    // la flûte commence par les phrases qui demandent le moins de doigts ; avant toutes, « Au clair de la lune », avec sol, la et si seulement
    return C.map(function (c) { return [c.id === 'au_clair_de_la_lune' ? 0 : doigts(c, M.decalage(c)), c]; }).sort(function (a, b) { return a[0] - b[0]; }).map(function (x) { return x[1]; });
  };
  // violon, erhu, guzheng : de combien l'air monte. Pour le début, là où il demande le moins de doigts (« Au clair de la lune » en la, si, do dièse : à vide, un, deux). Pour toute la chanson, un ton (saut) ; au guzheng, là où la main gauche appuie le moins souvent
  M.ton = function (id, c, debut) {
    var I = M.CORDES[id], k = id + '+' + c.id + debut, l = debut ? c.notes.slice(0, c.debut) : c.notes, mieux = null, s; if (k in tons) return tons[k]; if (!debut && !I.appui) return (tons[k] = I.saut);
    for (s = -12; s <= 16; s++) { var p = l.map(function (n) { return M.place(id, n[2] + s); }); if (p.some(function (x) { return !x; })) continue; var prix = p.reduce(function (t, x) { return t + x.f; }, 0) + Math.abs(s - I.saut) / 100; if (!mieux || prix < mieux.prix) mieux = { s: s, prix: prix }; }
    return (tons[k] = mieux ? mieux.s : I.saut);
  };
  // la première phrase, à la flûte, monte ou descend tout entière là où elle demande le moins de doigts : « Au clair de la lune » en sol, la, si
  function doigts(c, s) { var l = c.notes.slice(0, c.debut); return l.reduce(function (n, x) { return n + M.FLUTE[x[2] + s].replace(/0/g, '').length; }, 0) / l.length; }
  M.decalage = function (c) {
    var l = c.notes.slice(0, c.debut), mieux = 0, s; for (s = -14; s <= 14; s++) if (l.every(function (x) { return M.note(x[2] + s); }) && doigts(c, s) < doigts(c, mieux)) mieux = s; return mieux;
  };
  /* Ce qu'il y a à jouer : { t, d, m } pour une note, { t, d, p: 'hg' } pour la batterie. main : 'd' ou 'g', une main après l'autre. */
  M.partie = function (id, c, k) {
    var N = M.instrument(id).niveaux[k], l = [], s = id === 'flute' && N.long === 'debut' ? M.decalage(c) : M.CORDES[id] && M.CORDES[id].voix ? M.ton(id, c, N.long === 'debut') : 0;
    if (N.jeu) return grille(id, c, N);
    if (id !== 'batterie') {
      l = c.notes.slice(0, N.long === 'debut' ? c.debut : c.notes.length).map(function (n, i) { return { t: n[0], d: n[1], m: n[2] + s, i: i, main: i % 2 ? 'g' : 'd' }; });
      if (M.CORDES[id]) l.forEach(function (x) { var q = M.place(id, x.m); x.c = q.c; x.f = q.f; });
      return l;
    }
    var mes = M.mesure(c), fin = Math.min(c.duree, Math.ceil(N.long / mes) * mes), t;
    for (t = 0; t < fin - 0.01; t += mes) M.rythme(c.mesure, N.complet).forEach(function (r) { l.push({ t: t + r[0], p: r[1] }); });
    l.forEach(function (x, i) { x.d = (l[i + 1] ? l[i + 1].t : fin) - x.t; }); return l;
  };
  M.temps = function (c) { return /\/8$/.test(c.mesure) ? 1.5 : /\/2$/.test(c.mesure) ? 2 : 1; };
  /* Les accords : { t, d, a: l'accord }. On gratte quand l'accord change et au début de chaque mesure ; en rythme, à chaque temps.
   * Quand la chanson commence avant le premier temps, on gratte une fois avant elle (niveau « Les accords »). */
  function grille(id, c, N) {
    var s = M.tonAccords(id, c), mes = M.mesure(c), fin = Math.min(c.duree, c.levee + Math.ceil(N.long / mes) * mes), l = [], pas = N.jeu === 'gratte' ? M.temps(c) : mes, t, q = {};
    function sous(t) { var a = c.accords.filter(function (x) { return x[0] <= t + 0.01; }).pop() || c.accords[0]; return M.trouverAccord(id, a[3], s); }
    for (t = c.levee; t < fin - 0.01; t += pas) q[t] = 1; if (N.jeu === 'accords') { q[0] = 1; c.accords.forEach(function (a, i) { if (a[0] < fin - 0.01 && (!i || sous(a[0]) !== sous(a[0] - 0.02))) q[a[0]] = 1; }); }
    Object.keys(q).map(Number).sort(function (a, b) { return a - b; }).forEach(function (t) { l.push({ t: t, a: sous(t) }); });
    l.forEach(function (x, i) { x.d = (l[i + 1] ? l[i + 1].t : fin) - x.t; x.change = !i || l[i - 1].a !== x.a; }); return l;
  }
  // les paroles chantées pendant ce coup
  M.mots = function (c, l, n) { var s = c.paroles[l].split(' '), t = ''; c.notes.forEach(function (x, i) { if (x[0] >= n.t - 0.01 && x[0] < n.t + n.d - 0.01) t += M.syllabe(s[i]) + (l === 'zh' || /-$/.test(s[i]) ? '' : ' '); }); return t.trim(); };
  M.syllabe = function (s) { return s === '_' ? '' : s.replace(/~/g, '\u00a0'); };
  // les étoiles : une erreur par-ci par-là ne compte pas ; finir donne toujours une étoile
  M.etoiles = function (bons, total) { var r = total ? bons / total : 0; return r >= 0.85 ? 3 : r >= 0.6 ? 2 : 1; };
  M.JUSTE = 0.22;      // en rythme : l'écart permis, en secondes
  if (typeof module !== 'undefined' && module.exports) module.exports = M; else racine.Musique = M;
})(this);
