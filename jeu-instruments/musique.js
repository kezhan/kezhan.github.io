/* Les instruments : la théorie. Ni dessin, ni son, ni page : verifier.js relit ce fichier et refait les comptes.
 * Hauteurs en demi-tons, 60 = do écrit sous la portée. Le xylophone d'enfant et la flûte soprano sonnent une octave plus haut (son.js s'en charge). */
(function (racine) {
  'use strict';
  var M = {};
  // les huit lames, du grave à l'aigu ; le ré aigu ne sert qu'à la flûte. Mêmes couleurs que l'orchestre des lutins.
  M.NOTES = [{ m: 60, nom: 'do', c: '#d93a32' }, { m: 62, nom: 'ré', c: '#e8761c' }, { m: 64, nom: 'mi', c: '#e0a400' }, { m: 65, nom: 'fa', c: '#2f9e58' }, { m: 67, nom: 'sol', c: '#1596a8' }, { m: 69, nom: 'la', c: '#3d6bd6' }, { m: 71, nom: 'si', c: '#8a4cc8' }, { m: 72, nom: 'do', c: '#d94a8c', haut: 1 }, { m: 74, nom: 'ré', c: '#b5551a', haut: 1 }];
  M.note = function (m) { return M.NOTES.filter(function (n) { return n.m === m; })[0] || null; };
  M.dire = function (m) { var n = M.note(m); return n ? n.nom + (n.haut ? ' aigu' : '') : ''; };
  // la place sur la portée, en demi-interlignes au-dessus du do sous la portée (une ligne supplémentaire) ; le mi, 2, est sur la première ligne
  M.degre = function (m) { return Math.floor(m / 12) * 7 + [0, 0, 1, 1, 2, 3, 3, 4, 4, 5, 5, 6][m % 12] - 35; };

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
      { nom: 'Sur la portée', dit: 'Lis la note sur la portée, trouve les trous, puis souffle.', long: 'tout', lire: 'portee' }] }];
  M.instrument = function (id) { return M.INSTRUMENTS.filter(function (i) { return i.id === id; })[0] || M.INSTRUMENTS[0]; };

  M.chansons = function (id, C) {      // celles que cet instrument peut jouer, des plus simples aux plus longues
    if (id === 'xylo') return C.filter(function (c) { return c.notes.every(function (n) { return n[2] <= 72; }); });
    if (id === 'batterie') return C.filter(function (c) { return !c.levee && /^(2|3|4)\/4$|^6\/8$/.test(c.mesure); });
    // la flûte commence par les phrases qui demandent le moins de doigts ; avant toutes, « Au clair de la lune », avec sol, la et si seulement
    return C.map(function (c) { return [c.id === 'au_clair_de_la_lune' ? 0 : doigts(c, M.decalage(c)), c]; }).sort(function (a, b) { return a[0] - b[0]; }).map(function (x) { return x[1]; });
  };
  // la première phrase, à la flûte, monte ou descend tout entière là où elle demande le moins de doigts : « Au clair de la lune » en sol, la, si
  function doigts(c, s) { var l = c.notes.slice(0, c.debut); return l.reduce(function (n, x) { return n + M.FLUTE[x[2] + s].replace(/0/g, '').length; }, 0) / l.length; }
  M.decalage = function (c) {
    var l = c.notes.slice(0, c.debut), mieux = 0, s; for (s = -14; s <= 14; s++) if (l.every(function (x) { return M.note(x[2] + s); }) && doigts(c, s) < doigts(c, mieux)) mieux = s; return mieux;
  };
  /* Ce qu'il y a à jouer : { t, d, m } pour une note, { t, d, p: 'hg' } pour la batterie. main : 'd' ou 'g', une main après l'autre. */
  M.partie = function (id, c, k) {
    var N = M.instrument(id).niveaux[k], l = [], s = id === 'flute' && N.long === 'debut' ? M.decalage(c) : 0;
    if (id !== 'batterie') {
      l = c.notes.slice(0, N.long === 'debut' ? c.debut : c.notes.length).map(function (n, i) { return { t: n[0], d: n[1], m: n[2] + s, i: i, main: i % 2 ? 'g' : 'd' }; });
      return l;
    }
    var mes = M.mesure(c), fin = Math.min(c.duree, Math.ceil(N.long / mes) * mes), t;
    for (t = 0; t < fin - 0.01; t += mes) M.rythme(c.mesure, N.complet).forEach(function (r) { l.push({ t: t + r[0], p: r[1] }); });
    l.forEach(function (x, i) { x.d = (l[i + 1] ? l[i + 1].t : fin) - x.t; }); return l;
  };
  M.syllabe = function (s) { return s === '_' ? '' : s.replace(/~/g, '\u00a0'); };
  // les étoiles : une erreur par-ci par-là ne compte pas ; finir donne toujours une étoile
  M.etoiles = function (bons, total) { var r = total ? bons / total : 0; return r >= 0.85 ? 3 : r >= 0.6 ? 2 : 1; };
  M.JUSTE = 0.22;      // en rythme : l'écart permis, en secondes
  if (typeof module !== 'undefined' && module.exports) module.exports = M; else racine.Musique = M;
})(this);
