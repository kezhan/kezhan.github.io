// node verifier.js : relit chaque étape comme un enfant la lirait et contrôle que l'on retombe sur l'image.
// Codes case par case, codes ligne par ligne, dictées, symétries, agrandissements, glissements, frises, comptages :
// tout est rejoué ici sans se servir des fonctions du jeu qui ont fabriqué les consignes. Sort avec le code 1 au moindre souci.
// Chaque étape étant tirée au sort (couleurs, sens, cases à compter, questions, moitié donnée, glissement), on contrôle l'étape de base
// puis 300 tirages de chacune, avec un hasard fixé : tous doivent être faisables et justes, et il doit y en avoir plusieurs différents.
'use strict';
var M = require('./grands.js');
var soucis = 0;
var muet = false, dernierEchec = '';
function dit(ok, texte) { if (muet) { if (!ok) dernierEchec = texte; return; } if (!ok) soucis++; console.log((ok ? '  ok    ' : '  ECHEC ') + texte); }

var parNom = {};          // « rouges » → R, « verte » → V…
Object.keys(M.COULEURS).forEach(function (k) {
  var c = M.COULEURS[k];
  [c.nom, c.plur].forEach(function (n) { if (parNom[n] && parNom[n] !== k) { soucis++; console.log('  ECHEC deux couleurs s’appellent ' + n); } parNom[n] = k; });
});
function vide(cols, rows) { var g = []; for (var r = 0; r < rows; r++) { g.push([]); for (var c = 0; c < cols; c++) g[r].push('.'); } return g; }
function lignes(g) { return g.map(function (l) { return l.join(''); }); }
function pareil(a, b) { return a.length === b.length && a.every(function (l, i) { return l === b[i]; }); }
function lireCase(nom) {   // « D3 » → colonne 3, ligne 2
  var m = /^([A-P])(\d+)$/.exec(nom);
  return m ? { c: m[1].charCodeAt(0) - 65, r: +m[2] - 1 } : null;
}

function imageSaine(nom, img, cols, rows) {
  var ok = Array.isArray(img) && img.length > 0 && img.every(function (l) { return typeof l === 'string' && l.length === img[0].length && /^[A-Z.]+$/.test(l); });
  if (ok) ok = img.join('').split('').every(function (k) { return k === '.' || M.COULEURS[k]; });
  if (ok && cols) ok = img[0].length === cols && img.length === rows;
  if (!ok) dit(false, nom + ' : image mal formée');
  return ok;
}

// --- les relectures indépendantes ---
function rejouerCodeCases(e) {
  var img = e.image, g = vide(img[0].length, img.length), bon = true, total = 0;
  M.codeCases(img).forEach(function (groupe) {
    var t = M.texteCases(groupe), m = /^(\S+) : (.+)$/.exec(t);
    var k = m && parNom[m[1].toLowerCase()];
    if (!k) { bon = false; return; }
    m[2].split(', ').forEach(function (n) {
      var p = lireCase(n);
      if (!p || !g[p.r] || g[p.r][p.c] !== '.') { bon = false; return; }   // case hors grille ou citée deux fois
      g[p.r][p.c] = k; total++;
    });
  });
  return { ok: bon && pareil(lignes(g), img), detail: total + ' cases citées' };
}
function rejouerCodeLignes(e) {
  var img = e.image, cols = img[0].length, out = [], bon = true, maxi = 0;
  M.codeLignes(img).forEach(function (suites) {
    var l = '', prec = null;
    maxi = Math.max(maxi, suites.length);
    M.texteLigne(suites).split(', ').forEach(function (bout) {
      var m = /^(\d+) (.+)$/.exec(bout), k = m && (/^vides?$/.test(m[2]) ? '.' : parNom[m[2]]);
      if (!k || +m[1] < 1 || k === prec) { bon = false; return; }           // deux suites voisines de même couleur : code ambigu
      if ((+m[1] === 1) !== (m[2] === 'vide' || (k !== '.' && m[2] === M.COULEURS[k].nom && (M.COULEURS[k].nom !== M.COULEURS[k].plur || +m[1] === 1)))) {
        if (k === '.' || M.COULEURS[k].nom !== M.COULEURS[k].plur) bon = false;   // accord singulier / pluriel
      }
      prec = k;
      for (var i = 0; i < +m[1]; i++) l += k;
    });
    if (l.length !== cols) bon = false;
    out.push(l);
  });
  return { ok: bon && pareil(out, img), detail: 'jusqu’à ' + maxi + ' suites par ligne' };
}
function rejouerDictee(e) {
  var img = e.image, cols = img[0].length, g = vide(cols, img.length), bon = true, items = M.dictee(img, !!e.morceaux);
  items.forEach(function (it) {
    var m = /^Ligne (\d+) : de ([A-P]) à ([A-P]) en (.+)$/.exec(it.texte), cases = [], k;
    if (m) {
      k = parNom[m[4]];
      for (var c = m[2].charCodeAt(0) - 65; c <= m[3].charCodeAt(0) - 65; c++) cases.push({ c: c, r: +m[1] - 1 });
      if (m[2] >= m[3]) bon = false;
    } else {
      m = /^([A-P]\d+) en (.+)$/.exec(it.texte);
      if (!m) { bon = false; return; }
      k = parNom[m[2]]; cases.push(lireCase(m[1]));
    }
    if (!k || k !== it.c || cases.length !== it.cases.length) bon = false;
    cases.forEach(function (p, i) {
      if (!p || !g[p.r] || g[p.r][p.c] !== '.' || it.cases[i] !== p.r * cols + p.c) { bon = false; return; }
      g[p.r][p.c] = k;
    });
  });
  return { ok: bon && pareil(lignes(g), img), detail: items.length + ' consignes' };
}
function symetrique(img, axe, cote) {
  cote = cote || { v: 0, h: 0 };
  var rows = img.length, cols = img[0].length, ok = true;
  if (axe.indexOf('V') >= 0 && cols % 2) ok = false;
  if (axe.indexOf('H') >= 0 && rows % 2) ok = false;
  for (var r = 0; r < rows; r++) for (var c = 0; c < cols; c++) {
    if (axe.indexOf('V') >= 0 && img[r].charAt(c) !== img[r].charAt(cols - 1 - c)) ok = false;
    if (axe.indexOf('H') >= 0 && img[r].charAt(c) !== img[rows - 1 - r].charAt(c)) ok = false;
    var m = M.miroir(c, r, cols, rows, axe, cote);           // la fonction du jeu doit désigner une case donnée (du côté donné), de même couleur
    if (img[m.r].charAt(m.c) !== img[r].charAt(c)) ok = false;
    if ((axe.indexOf('V') >= 0 && (m.c >= cols / 2) !== !!cote.v) || (axe.indexOf('H') >= 0 && (m.r >= rows / 2) !== !!cote.h)) ok = false;
    if (axe.indexOf('V') < 0 && m.c !== c) ok = false;
    if (axe.indexOf('H') < 0 && m.r !== r) ok = false;
    var dv = Math.abs((m.c + 0.5) - cols / 2), dh = Math.abs((m.r + 0.5) - rows / 2);   // le reflet est à la même distance de l'axe
    if (dv !== Math.abs((c + 0.5) - cols / 2) || dh !== Math.abs((r + 0.5) - rows / 2)) ok = false;
  }
  return ok;
}
// une image trop sage (déjà symétrique dans l'autre sens) rendrait l'exercice trivial ou ambigu
function symetrieAutre(img, axe) { return axe === 'V' ? symetrique(img, 'H') : axe === 'H' ? symetrique(img, 'V') : false; }

// --- la série difficile : chaque consigne relue à la main, sans les fonctions du jeu ---
function verifier9(e) {
  var img = e.image, cols = img[0].length, rows = img.length, ok = imageSaine(e.titre, img) && cols <= 12 && rows <= 12, detail = cols + '×' + rows, r, c;
  function lire(n) { var m = /^\((−?\d+)\u00a0;\u00a0(−?\d+)\)$/.exec(n); return m ? { x: +m[1].replace('−', '-'), y: +m[2].replace('−', '-') } : null; }
  function deroule(t) { while (/\(/.test(t)) t = t.replace(/(\d+) fois \(([^()]*)\)/, function (z, n, d) { return new Array(+n + 1).join(d + ', ').slice(0, -2); }); return t.split(', ').map(function (b) { var m = /^(\d+) (.+)$/.exec(b); return new Array(+m[1] + 1).join(parNom[m[2]]); }).join(''); }
  if (e.type === 'repere' || e.type === 'codeNeg') {
    if (!(cols % 2) || !(rows % 2)) return { ok: false, detail: 'pas de case au milieu' };
    var vus = {};
    for (r = 0; r < rows; r++) for (c = 0; c < cols; c++) { var p = lire(M.nomRepere(c, r, cols, rows)); if (!p || p.x !== c - (cols >> 1) || p.y !== (rows >> 1) - r) ok = false; vus[M.nomRepere(c, r, cols, rows)] = 1; }
    if (Object.keys(vus).length !== cols * rows) ok = false;
    (e.questions || []).forEach(function (q) {
      var p = lire(q.c), ch = M.choixRepere(q.col, q.lig, cols, rows);
      if (!p || p.x !== q.col - (cols >> 1) || p.y !== (rows >> 1) - q.lig || (p.x >= 0 && p.y >= 0) || p.x === p.y) ok = false;
      if (ch.length !== 4 || ch.filter(function (v, k) { return ch.indexOf(v) === k; }).length !== 4 || ch.indexOf(q.c) < 0 || !ch.some(function (v) { var z = lire(v); return z.x === p.y && z.y === p.x; })) ok = false;
    });
    if (e.questions && new Set(e.questions.map(function (q) { return q.c; })).size !== 6) ok = false;
  }
  if (e.type === 'nombres') img.forEach(function (l) {
    var n = M.nombreDe(l), q = n, relu = '', s = M.somme(n).split(' + ').map(Number);
    M.poids(cols).forEach(function (p) { if (q >= p) { relu += 'x'; q -= p; } else relu += '.'; });
    if (q !== 0 || relu !== l.replace(/[A-Z]/g, 'x') || s.reduce(function (a, b) { return a + b; }, 0) !== n || parseInt(l.replace(/[A-Z]/g, '1').replace(/\./g, '0'), 2) !== n) ok = false;
  });
  if ((e.type === 'nombres' || e.type === 'binaire') && M.couleursDe(img).length !== 1) ok = false;
  if (e.type === 'deuxBits') { if (e.legende) { var l = Object.keys(e.legende).map(function (k) { return e.legende[k]; }).sort().join(); if (l !== '00,01,10,11' || !M.couleursDe(img).every(function (k) { return e.legende[k]; })) ok = false; } if (/\./.test(img.join(''))) ok = false; }
  if (e.type === 'boucles') { e.code.forEach(function (l, i) { if (deroule(M.texteBoucle(l)) !== img[i] || img[i].length !== 12) ok = false; }); }
  if (e.type === 'diagonale') { for (r = 0; r < rows; r++) for (c = 0; c < cols; c++) if (img[r].charAt(c) !== img[c].charAt(r)) ok = false; if (cols !== rows) ok = false; }
  if (e.type === 'echelle') { var gros = e.facteur > 1 ? img : e.source, pt = e.facteur > 1 ? e.source : img, f = e.facteur > 1 ? 3 : 2; if (gros.length !== pt.length * f) ok = false; gros.forEach(function (l, y) { l.split('').forEach(function (k, x) { if (k !== pt[Math.floor(y / f)].charAt(Math.floor(x / f))) ok = false; }); }); }
  if (e.type === 'rotation' || e.type === 'compose') {
    // on tourne à la main, avec un angle, autour du centre ; vers la droite = sens des aiguilles d'une montre
    var n = e.source.length, m = (n - 1) / 2, ang = { D: Math.PI / 2, G: -Math.PI / 2, 2: Math.PI }[e.tour];
    if (cols !== n || rows !== n || e.source[0].length !== n) ok = false;
    for (r = 0; r < n; r++) for (c = 0; c < n; c++) {
      var x = Math.round(m + (c - m) * Math.cos(ang) - (r - m) * Math.sin(ang)), y = Math.round(m + (c - m) * Math.sin(ang) + (r - m) * Math.cos(ang)), k = e.source[r].charAt(c), o = M.origine(x, y, n, e.tour);
      if (e.echange) k = k === e.echange[0] ? e.echange[1] : k === e.echange[1] ? e.echange[0] : k;
      if (img[y].charAt(x) !== k || o.c !== c || o.r !== r) ok = false;
    }
    if (pareil(img, e.source)) ok = false;
    detail += ', ' + M.TOURS[e.tour];
  }
  return { ok: ok, detail: detail };
}

function verifier(age, e, i) {
  var nom = age + ' ans, ' + (i + 1) + '. ' + e.titre + ' (' + e.type + ')', img, r;
  if (e.type === 'agrandir') {
    if (!imageSaine(nom, e.petit)) return;
    var grand = M.agrandir(e.petit), bon = grand.length === e.petit.length * 2 && grand[0].length === e.petit[0].length * 2;
    for (var y = 0; bon && y < grand.length; y++) for (var x = 0; x < grand[0].length; x++)
      if (grand[y].charAt(x) !== e.petit[y >> 1].charAt(x >> 1)) bon = false;
    dit(bon && imageSaine(nom, M.imageFinale(e)), nom + ' : ' + e.petit[0].length + '×' + e.petit.length + ' → ' + grand[0].length + '×' + grand.length);
    return;
  }
  if (e.type === 'translation') {
    if (!imageSaine(nom, e.figure)) return;
    var avant = M.poser(e.figure, e.cols, e.rows, e.de[0], e.de[1]), apres = M.imageFinale(e), ok = imageSaine(nom, apres, e.cols, e.rows), n1 = 0, n2 = 0, chevauche = 0;
    for (var yy = 0; yy < e.rows; yy++) for (var xx = 0; xx < e.cols; xx++) {
      var a = avant[yy].charAt(xx), b = apres[yy].charAt(xx);
      if (a !== '.') { n1++; if (yy + e.dy >= e.rows || xx + e.dx >= e.cols || yy + e.dy < 0 || xx + e.dx < 0 || apres[yy + e.dy].charAt(xx + e.dx) !== a) ok = false; }
      if (b !== '.') n2++;
      if (a !== '.' && b !== '.') chevauche++;
    }
    var pleine = e.figure.join('').replace(/\./g, '').length;
    // la phrase dite à l'enfant, relue mot à mot, doit donner le même glissement
    var lu = { dx: 0, dy: 0 }, phrase = M.texteGlisse(e.dx, e.dy);
    phrase.split(' et de ').forEach(function (b) {
      var mm = /^(\d+) (case|cases) vers (la droite|la gauche|le bas|le haut)$/.exec(b);
      if (!mm || (+mm[1] > 1) !== (mm[2] === 'cases')) { ok = false; return; }
      if (mm[3] === 'la droite') lu.dx = +mm[1]; if (mm[3] === 'la gauche') lu.dx = -mm[1]; if (mm[3] === 'le bas') lu.dy = +mm[1]; if (mm[3] === 'le haut') lu.dy = -mm[1];
    });
    if (lu.dx !== e.dx || lu.dy !== e.dy) ok = false;
    dit(ok && n1 === pleine && n2 === pleine && !chevauche && (e.dx || e.dy), nom + ' : ' + pleine + ' cases, « ' + phrase + ' », sans sortir ni chevaucher');
    return;
  }
  if (age === '9') { r = verifier9(e); dit(r.ok, nom + ' : ' + r.detail); return; }
  img = e.image;
  if (!imageSaine(nom, img)) return;
  var cols = img[0].length, rows = img.length, coul = M.couleursDe(img);
  var taille = age === '4' ? (cols >= 4 && cols <= 6 && rows >= 2 && rows <= 6 && coul.length >= 2 && coul.length <= 4) : (cols <= 12 && rows <= 12);
  var suffixe = ' [' + cols + '×' + rows + ', ' + coul.length + ' couleurs]';
  if (e.type === 'copie') dit(taille, nom + suffixe);
  else if (e.type === 'suite') {
    var pMax = 0, okS = true;
    img.forEach(function (l) { var p = M.periode(l); pMax = Math.max(pMax, p); if (p + 1 > e.donne || p < 2 || e.donne >= cols) okS = false; });
    dit(taille && okS, nom + suffixe + ' : période ' + pMax + ' au plus, ' + e.donne + ' colonnes données');
  } else if (e.type === 'sym') {
    dit(taille && symetrique(img, e.axe, e.cote) && !symetrieAutre(img, e.axe), nom + suffixe + ' : symétrie ' + e.axe + ' exacte');
  } else if (e.type === 'compter') {
    var n = img.join('').split(e.couleur).length - 1;
    var libres = img.join('').split(e.seme.sur).length - 1 + n;                 // le pavé va de 1 à 9 ; il faut de la place pour semer
    dit(taille && n >= 2 && n <= 9 && e.seme.min >= 2 && e.seme.max <= 9 && e.seme.min < e.seme.max && libres >= e.seme.max && (e.nombre == null || (e.nombre === n && n >= e.seme.min && n <= e.seme.max)),
      nom + suffixe + ' : ' + n + ' cases ' + M.COULEURS[e.couleur].plur + ' (de ' + e.seme.min + ' à ' + e.seme.max + ' selon le tirage)');
  } else if (e.type === 'codeCases') { r = rejouerCodeCases(e); dit(taille && r.ok, nom + suffixe + ' : ' + r.detail); }
  else if (e.type === 'codeLignes') { r = rejouerCodeLignes(e); dit(taille && r.ok, nom + suffixe + ' : ' + r.detail); }
  else if (e.type === 'dictee') { r = rejouerDictee(e); dit(taille && r.ok, nom + suffixe + ' : ' + r.detail); }
  else if (e.type === 'chasse') {
    var okC = e.questions.length >= 5;
    e.questions.forEach(function (q) {
      var p = lireCase(q.c);
      if (!p || p.c >= cols || p.r >= rows || (q.t !== 'touche' && q.t !== 'nom')) { okC = false; return; }
      if (p.c === p.r) okC = false;                          // B2 se lit pareil dans les deux sens : n'apprend rien
      if (q.t === 'nom') {
        var ch = M.choixNom(p.c, p.r, cols, rows);
        if (ch.length !== 4 || ch.indexOf(q.c) < 0 || ch.filter(function (v, k) { return ch.indexOf(v) === k; }).length !== 4) okC = false;
        if (ch.indexOf(M.nomCase(p.r, p.c)) < 0) okC = false; // le piège « ligne puis colonne » doit être proposé
        if (!ch.every(function (v) { var z = lireCase(v); return z && z.c < cols && z.r < rows; })) okC = false;
      }
    });
    dit(okC, nom + suffixe + ' : ' + e.questions.length + ' questions');
  } else dit(false, nom + ' : type inconnu');
}

['4', '7', '9'].forEach(function (age) {
  console.log(age + ' ans');
  var vus = {};
  M.ETAPES[age].forEach(function (e, i) {
    if (vus[e.id]) dit(false, 'identifiant en double : ' + e.id);
    vus[e.id] = 1;
    if (!e.titre || !e.fin) dit(false, e.id + ' : titre ou phrase de fin manquant');
    verifier(age, e, i);
    // les tirages : tous justes, tous lisibles, et pas toujours le même
    var graine = 1000 + i * 7 + (age === '7' ? 500 : 0), hasard = function () { graine = (graine * 1103515245 + 12345) & 0x7fffffff; return graine / 0x7fffffff; };
    var versions = {}, rate = '', base = M.couleursDe(M.imageFinale(e)).length;
    muet = true;
    for (var n = 0; n < 300 && !rate; n++) {
      var t = M.tirer(e, hasard);
      dernierEchec = '';
      verifier(age, t, i);
      if (dernierEchec) rate = dernierEchec;
      if (M.couleursDe(M.imageFinale(t)).length !== base && e.type !== 'compter') rate = 'une teinte se confond avec une autre couleur';
      if (/[{}]|undefined|NaN/.test(t.fin) || !/^[A-ZÉÀÇ«]/.test(t.fin)) rate = 'phrase de fin mal formée : ' + t.fin;
      if (t.id !== e.id || t.type !== e.type || t.titre !== e.titre) rate = 'le tirage change l’identité de l’étape';
      versions[JSON.stringify([M.imageFinale(t), t.cote, t.de, t.questions, t.legende, t.tour])] = 1;
    }
    muet = false;
    dit(!rate && Object.keys(versions).length >= 2, '        ' + (rate ? 'tirage fautif → ' + rate : '300 tirages justes, ' + Object.keys(versions).length + ' versions différentes'));
  });
  dit(M.ETAPES[age].length >= 10, M.ETAPES[age].length + ' étapes');
});
console.log(soucis ? soucis + ' souci(s)' : 'Tout est bon.');
process.exit(soucis ? 1 : 0);
