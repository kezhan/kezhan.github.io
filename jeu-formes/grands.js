// Les grands défis de l'atelier (9 à 12 ans) : chaque question est fabriquée au hasard, avec une seule bonne réponse.
// Une question : { q, fig, choix: [{ t, ok, pq }], fin, astuce }. « pq » explique l'erreur que l'on fait en choisissant cette réponse.
// « miroir » est à part : on trace, sur le quadrillage, l'image d'une figure de l'autre côté de l'axe.
// Les figures sont dessinées par grands-dessins.js ; « node verifier.js » refait chaque réponse à partir de la figure et du texte.
(function (racine) {
  'use strict';
  function ent(r, a, b) { return a + Math.floor(r() * (b - a + 1)); }
  function un(r, l) { return l[Math.floor(r() * l.length)]; }
  function mele(r, l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(r() * (i + 1)), x = l[i]; l[i] = l[j]; l[j] = x; } return l; }
  function nb(v) { return String(Math.round(v * 100) / 100).replace('.', ','); }
  // la bonne réponse et trois pièges différents ; les pièges passent dans l'ordre, les doublons sautent
  function choix(r, bon, pieges, unite, garde) {
    var vus = {}, out = [{ t: nb(bon) + (unite || ''), ok: true }]; vus[nb(bon)] = 1;
    pieges.forEach(function (p) { if (out.length < 4 && p[0] > 0 - (garde || 0) && !vus[nb(p[0])]) { vus[nb(p[0])] = 1; out.push({ t: nb(p[0]) + (unite || ''), pq: p[1] }); } });
    return out.sort(function (a, b) { return parseFloat(a.t.replace(',', '.')) - parseFloat(b.t.replace(',', '.')); });
  }
  function regulier(n, R, t) { var o = [], i; for (i = 0; i < n; i++) o.push([R * Math.sin(2 * Math.PI * i / n + (t || 0)), -R * Math.cos(2 * Math.PI * i / n + (t || 0))]); return o; }

  /* ───────── les axes de symétrie ───────── */
  // tous les axes d'un polygone convexe : ils passent par son centre et par un sommet ou le milieu d'un côté
  function axes(pts) {
    var n = pts.length, c = [0, 0], out = [], k, i;
    pts.forEach(function (p) { c[0] += p[0] / n; c[1] += p[1] / n; });
    for (k = 0; k < n; k++) {                       // le pliage qui envoie le sommet i sur le sommet k - i
      var ok = true, d = null;
      for (i = 0; i < n; i++) {
        var a = pts[i], b = pts[((k - i) % n + n) % n], m = [(a[0] + b[0]) / 2 - c[0], (a[1] + b[1]) / 2 - c[1]];
        if (m[0] * m[0] + m[1] * m[1] > 1e-6) { if (d && Math.abs(d[0] * m[1] - d[1] * m[0]) > 1e-6) ok = false; d = d || m; }
      }
      if (!ok || !d) continue;
      for (i = 0; i < n; i++) { var p = pts[i], q = pts[((k - i) % n + n) % n]; if (Math.abs((p[0] - q[0]) * d[0] + (p[1] - q[1]) * d[1]) > 1e-6) ok = false; }
      if (ok) { var L = Math.sqrt(d[0] * d[0] + d[1] * d[1]); out.push([c[0], c[1], d[0] / L, d[1] / L]); }
    }
    return out;
  }
  var POLY = {
    carre: { nom: 'Le carré', pts: [[0, 0], [4, 0], [4, 4], [0, 4]], dit: 'Le carré se plie de 4 façons : par les milieux des côtés et par les diagonales.' },
    rectangle: { nom: 'Le rectangle', pts: [[0, 0], [6, 0], [6, 3.4], [0, 3.4]], dit: 'Le rectangle se plie de 2 façons, par les milieux des côtés. Ses diagonales ne sont pas des axes.' },
    losange: { nom: 'Le losange', pts: [[3, 0], [6, 2], [3, 4], [0, 2]], dit: 'Le losange se plie de 2 façons : ses axes sont ses diagonales.' },
    parallelogramme: { nom: 'Le parallélogramme', pts: [[1.8, 0], [6.4, 0], [4.6, 3], [0, 3]], dit: 'Le parallélogramme n’a aucun axe : aucun pliage ne met ses bords l’un sur l’autre.' },
    isocele: { nom: 'Le triangle isocèle', pts: [[2, 0], [4, 4.6], [0, 4.6]], dit: 'Le triangle isocèle a 1 axe : il passe par la pointe et le milieu du côté d’en face.' },
    equilateral: { nom: 'Le triangle équilatéral', pts: regulier(3, 2.7), dit: 'Le triangle équilatéral a 3 axes : un par sommet.' },
    trapeze: { nom: 'Le trapèze isocèle', pts: [[1.4, 0], [4.6, 0], [6, 3.2], [0, 3.2]], dit: 'Ce trapèze a 1 axe : ses deux côtés penchés se recouvrent.' },
    pentagone: { nom: 'Le pentagone régulier', pts: regulier(5, 2.5), dit: 'Le pentagone régulier a 5 côtés égaux et 5 axes.' },
    hexagone: { nom: 'L’hexagone régulier', pts: regulier(6, 2.4), dit: 'L’hexagone régulier a 6 axes : 3 par les sommets, 3 par les milieux des côtés.' }
  };
  function gAxes(r) {
    var l = [un(r, ['isocele', 'trapeze']), un(r, ['rectangle', 'losange']), un(r, ['carre', 'equilateral']), un(r, ['parallelogramme', 'pentagone', 'hexagone'])];
    return l.map(function (k) {
      var f = POLY[k], n = axes(f.pts).length, diag = 'Attention aux diagonales : si on plie ' + (k === 'rectangle' ? 'un rectangle' : 'cette figure') + ' le long d’une diagonale, les bords ne se recouvrent pas.', moins = 'Il y en a davantage. Cherche aussi les pliages verticaux, couchés et penchés.', trop = 'C’est trop. À chaque pliage, les deux moitiés doivent se recouvrir exactement.';
      var P = [[4, k === 'rectangle' || k === 'parallelogramme' ? diag : 4 < n ? moins : trop], [2, k === 'parallelogramme' ? diag : 2 < n ? moins : trop], [1, 1 < n ? moins : trop], [n + 1, trop], [n - 1, moins], [n + 2, trop], [3, 3 < n ? moins : trop]];
      return { q: 'Combien d’axes de symétrie a cette figure ?', fig: { t: 'poly', pts: f.pts }, choix: choix(r, n, P, '', 1), fin: f.dit, astuce: 'Un axe de symétrie est un pli : les deux moitiés se recouvrent exactement. Essaie de plier debout, couché, puis penché.' };
    });
  }

  /* ───────── le miroir sur le quadrillage ───────── */
  // axe : ['v', x], ['h', y] ou ['d'] (la diagonale qui descend de gauche à droite)
  function image(axe, p) { return axe[0] === 'v' ? [2 * axe[1] - p[0], p[1]] : axe[0] === 'h' ? [p[0], 2 * axe[1] - p[1]] : [p[1], p[0]]; }
  var LIGNES = {
    v: [[[3, 0], [1, 0], [0, 2], [1, 4], [3, 4]], [[3, 1], [2, 0], [0, 2], [1, 3], [3, 3]], [[3, 0], [2, 2], [0, 1], [0, 4], [3, 4]], [[3, 0], [1, 1], [2, 2], [0, 3], [3, 4]]],
    h: [[[0, 2], [1, 0], [2, 1], [4, 0], [4, 2]], [[0, 2], [0, 1], [2, 0], [3, 1], [5, 1], [5, 2]], [[1, 2], [0, 0], [3, 0], [3, 1], [5, 2]]],
    d: [[[0, 0], [2, 0], [4, 1], [3, 3]], [[1, 1], [2, 0], [4, 0], [4, 4]], [[0, 0], [3, 0], [3, 1], [4, 2], [4, 4]]]
  };
  function gMiroir(r) {
    return ['v', 'h', 'd'].map(function (s) {
      var L = un(r, LIGNES[s]), T = s === 'v' ? [7, 5] : s === 'h' ? [6, 5] : [5, 5], axe = s === 'v' ? ['v', 3] : s === 'h' ? ['h', 2] : ['d'], tourne = r() < .5;
      if (tourne) L = L.map(function (p) { return s === 'v' ? [6 - p[0], p[1]] : s === 'h' ? [p[0], 4 - p[1]] : [p[1], p[0]]; });
      var segs = L.slice(1).map(function (p, i) { return [L[i][0], L[i][1], p[0], p[1]]; });
      return { miroir: true, q: 'La ligne rouge est un miroir. Trace l’image de la figure de l’autre côté.', taille: T, axe: axe, segs: segs };
    });
  }

  /* ───────── les angles ───────── */
  function gAngles(r) {
    var out = [], a = ent(r, 2, 8) * 10, b = ent(r, 10, 16) * 10, c = ent(r, 3, 14) * 5, d = ent(r, 4, 32) * 5;
    [a, b].forEach(function (v, i) {
      var aigu = v < 90;
      out.push({ q: 'Quelle est la mesure de cet angle ?', fig: { t: 'rapporteur', a: v, gauche: r() < .5 }, choix: choix(r, v, [
        [180 - v, 'Tu as lu l’autre graduation. ' + (aigu ? 'Cet angle est aigu : il mesure moins de 90°.' : 'Cet angle est obtus : il mesure plus de 90°.')],
        [aigu ? v + 90 : v - 90, 'Compare avec l’angle droit : 90° est tout en haut du rapporteur.'],
        [v + 10, 'Presque : suis bien le trait rouge jusqu’au nombre qu’il touche.'], [v - 10, 'Presque : suis bien le trait rouge jusqu’au nombre qu’il touche.']], '°'),
        fin: aigu ? 'Cet angle est aigu, plus petit que l’angle droit : ' + v + '°.' : 'Cet angle est obtus, plus grand que l’angle droit : ' + v + '°.', astuce: 'Pars du côté posé sur 0°, puis monte jusqu’à l’autre côté. Aigu : moins de 90°. Obtus : plus de 90°.' });
    });
    if (c === 45) c = 40;
    if (d === 90) d = 85;
    out.push({ q: 'Un angle droit est coupé en deux. Combien mesure l’autre partie ?', fig: { t: 'partage', total: 90, x: c }, choix: choix(r, 90 - c, [[180 - c, 'Les deux parties forment un angle droit, 90°, et pas 180°.'], [c, 'Le trait n’est pas au milieu : les deux parties sont différentes.'], [100 - c, 'Vérifie : les deux parties doivent faire 90° en tout, pas 100°.'], [80 - c, 'Vérifie : les deux parties doivent faire 90° en tout.'], [95 - c, 'Vérifie ta soustraction : 90 − ' + c + '.']], '°'),
      fin: 'Un angle droit mesure 90°, et 90 − ' + c + ' = ' + (90 - c) + '.', astuce: 'Un angle droit mesure 90°. Enlève la partie que tu connais.' });
    out.push({ q: 'Un angle plat est coupé en deux. Combien mesure l’autre partie ?', fig: { t: 'partage', total: 180, x: d }, choix: choix(r, 180 - d, [[90 - d, 'Un angle plat est une ligne droite : il mesure 180°, pas 90°.'], [d, 'Le trait n’est pas au milieu : les deux parties sont différentes.'], [200 - d, 'Vérifie : les deux parties doivent faire 180° en tout, pas 200°.'], [100 - d, 'Un angle plat mesure 180°, pas 100°.'], [190 - d, 'Vérifie ta soustraction : 180 − ' + d + '.']], '°'),
      fin: 'Un angle plat mesure 180°, et 180 − ' + d + ' = ' + (180 - d) + '.', astuce: 'Un angle plat est fait de deux angles droits : 180°. Enlève la partie que tu connais.' });
    return out;
  }

  /* ───────── la famille des quadrilatères ───────── */
  var QUAD = {
    carre: ['Un carré', [[0, 0], [3.4, 0], [3.4, 3.4], [0, 3.4]]], rectangle: ['Un rectangle', [[0, 0], [5.6, 0], [5.6, 3], [0, 3]]], losange: ['Un losange', [[3, 0], [6, 1.8], [3, 3.6], [0, 1.8]]],
    parallelogramme: ['Un parallélogramme', [[1.6, 0], [6.4, 0], [4.8, 3], [0, 3]]], trapeze: ['Un trapèze', [[1, 0], [4, 0], [6, 3], [0, 3]]]
  };
  var DEVINE = [
    { q: 'Mes 4 côtés ont la même longueur, mais je n’ai pas d’angle droit. Qui suis-je ?', bon: 'losange', pq: { carre: 'Un carré a bien 4 côtés égaux, mais il a aussi 4 angles droits.', rectangle: 'Un rectangle a 4 angles droits.', parallelogramme: 'Les 4 côtés égaux donnent un nom plus précis.', trapeze: 'Un trapèze n’a pas ses 4 côtés de même longueur.' } },
    { q: 'J’ai 4 angles droits, mais mes 4 côtés ne sont pas égaux. Qui suis-je ?', bon: 'rectangle', pq: { carre: 'Le carré a 4 angles droits, mais ses 4 côtés sont égaux.', losange: 'Le losange a 4 côtés égaux.', parallelogramme: 'Avec 4 angles droits, il porte un nom plus précis.', trapeze: 'Un trapèze n’a pas 4 angles droits.' } },
    { q: 'J’ai seulement 2 côtés parallèles. Qui suis-je ?', bon: 'trapeze', pq: { carre: 'Dans un carré, les côtés sont parallèles deux à deux : cela fait 2 paires.', rectangle: 'Dans un rectangle, il y a 2 paires de côtés parallèles.', losange: 'Dans un losange, il y a 2 paires de côtés parallèles.', parallelogramme: 'Son nom le dit : il a 2 paires de côtés parallèles.' } },
    { q: 'Mes côtés sont parallèles deux à deux. Je n’ai ni angle droit, ni 4 côtés égaux. Qui suis-je ?', bon: 'parallelogramme', pq: { carre: 'Le carré a 4 angles droits.', rectangle: 'Le rectangle a 4 angles droits.', losange: 'Le losange a 4 côtés égaux.', trapeze: 'Le trapèze n’a qu’une paire de côtés parallèles.' } }
  ];
  var DIAGO = [
    { q: 'Mes diagonales se coupent en leur milieu et à angle droit, mais elles n’ont pas la même longueur. Qui suis-je ?', bon: 'losange', pq: { carre: 'Presque : mais les diagonales du carré ont la même longueur.', rectangle: 'Les diagonales du rectangle ont la même longueur.', parallelogramme: 'Ses diagonales se coupent en leur milieu, mais pas à angle droit.', trapeze: 'Les diagonales du trapèze ne se coupent pas en leur milieu.' } },
    { q: 'Mes diagonales ont la même longueur et se coupent en leur milieu, mais pas à angle droit. Qui suis-je ?', bon: 'rectangle', pq: { carre: 'Presque : mais les diagonales du carré se coupent à angle droit.', losange: 'Les diagonales du losange se coupent à angle droit.', parallelogramme: 'Ses diagonales n’ont pas la même longueur.', trapeze: 'Les diagonales du trapèze ne se coupent pas en leur milieu.' } },
    { q: 'Mes diagonales ont la même longueur, se coupent en leur milieu et à angle droit. Qui suis-je ?', bon: 'carre', pq: { rectangle: 'Ses diagonales sont égales, mais elles ne se coupent pas à angle droit.', losange: 'Les siennes se coupent à angle droit, mais n’ont pas la même longueur.', parallelogramme: 'Ses diagonales n’ont pas la même longueur.', trapeze: 'Les diagonales du trapèze ne se coupent pas en leur milieu.' } }
  ];
  var FAMILLE = [
    { q: 'Un carré est-il aussi un rectangle ?', de: 'carre', en: 'rectangle', oui: 'Oui : il a 4 angles droits', non: 'Non : ses 4 côtés sont égaux', pq: 'Avoir 4 côtés égaux n’empêche rien. Pour être un rectangle, il suffit d’avoir 4 angles droits.', fin: 'Un rectangle est un quadrilatère à 4 angles droits. Le carré en a 4 : c’est un rectangle particulier.' },
    { q: 'Un carré est-il aussi un losange ?', de: 'carre', en: 'losange', oui: 'Oui : il a 4 côtés égaux', non: 'Non : il a des angles droits', pq: 'Avoir des angles droits n’empêche rien. Pour être un losange, il suffit d’avoir 4 côtés égaux.', fin: 'Un losange est un quadrilatère à 4 côtés égaux. Le carré en a 4 : c’est un losange particulier.' },
    { q: 'Un rectangle est-il toujours un carré ?', de: 'rectangle', en: 'carre', oui: 'Oui : il a 4 angles droits', non: 'Non : ses côtés peuvent être inégaux', pq: 'Les 4 angles droits ne suffisent pas : un carré a aussi 4 côtés égaux.', fin: 'Tous les carrés sont des rectangles, mais tous les rectangles ne sont pas des carrés.' },
    { q: 'Un losange est-il toujours un carré ?', de: 'losange', en: 'carre', oui: 'Oui : il a 4 côtés égaux', non: 'Non : il peut être sans angle droit', pq: 'Les 4 côtés égaux ne suffisent pas : un carré a aussi 4 angles droits.', fin: 'Tous les carrés sont des losanges, mais tous les losanges ne sont pas des carrés.' }
  ];
  function gFamille(r) {
    function devine(e, diag) {
      var autres = mele(r, Object.keys(e.pq)); if (autres.length > 3) autres = autres.slice(0, 3);
      return { q: e.q, fig: { t: 'quads', l: mele(r, autres.concat([e.bon])), bon: e.bon, diag: !!diag }, choix: mele(r, autres.map(function (k) { return { t: QUAD[k][0], pq: e.pq[k] }; }).concat([{ t: QUAD[e.bon][0], ok: true }])),
        fin: 'C’est ' + QUAD[e.bon][0].toLowerCase() + '.', astuce: diag ? 'Une diagonale joint deux sommets opposés. Imagine-les dans chaque figure.' : 'Vérifie chaque indice sur chaque figure : les côtés, puis les angles.' };
    }
    function famille(e) {
      var vrai = e.de === 'carre';
      return { q: e.q, fig: { t: 'quads', l: [e.de, e.en], bon: '' }, choix: mele(r, [{ t: e.oui, ok: vrai, pq: vrai ? undefined : e.pq }, { t: e.non, ok: !vrai, pq: vrai ? e.pq : undefined }]), fin: e.fin, astuce: 'Rectangle : 4 angles droits. Losange : 4 côtés égaux. Carré : les deux à la fois.' };
    }
    var d = mele(r, DEVINE), f = mele(r, FAMILLE.slice(0, 2)).slice(0, 1).concat([un(r, FAMILLE.slice(2))]);
    return [devine(d[0]), devine(d[1]), famille(f[0]), famille(f[1]), devine(un(r, DIAGO), true)];
  }

  /* ───────── le cercle ───────── */
  function gCercle(r) {
    var a = ent(r, 3, 9), b = ent(r, 4, 12) * 2, c = ent(r, 4, 10) * 2, d = ent(r, 2, 5), e = d + ent(r, 1, 4), p = un(r, [2, 3, 5, 10, 20]);
    return [
      { q: 'Le rayon mesure ' + a + ' cm. Combien mesure le diamètre ?', fig: { t: 'cercle', s: 'rayon', v: a }, choix: choix(r, 2 * a, [[a, 'Le rayon va du centre au bord. Le diamètre traverse tout le cercle.'], [a / 2, 'Le diamètre est plus long que le rayon, pas plus court.'], [a + 2, 'Le diamètre est fait de deux rayons : multiplie par 2, n’ajoute pas 2.'], [3 * a, 'Deux rayons seulement font un diamètre.']], ' cm'),
        fin: 'Le diamètre est le double du rayon : 2 × ' + a + ' = ' + 2 * a + ' cm.', astuce: 'Le diamètre passe par le centre et touche le bord des deux côtés : deux rayons bout à bout.' },
      { q: 'Le diamètre mesure ' + b + ' cm. Combien mesure le rayon ?', fig: { t: 'cercle', s: 'diametre', v: b }, choix: choix(r, b / 2, [[2 * b, 'Le rayon est plus court que le diamètre.'], [b, 'Le rayon s’arrête au centre : il ne traverse pas tout le cercle.'], [b - 2, 'Partage le diamètre en 2 parties égales, n’enlève pas 2.'], [b / 4, 'Coupe une seule fois en deux.'], [b / 2 + 1, 'Vérifie la moitié de ' + b + '.']], ' cm'),
        fin: 'Le rayon est la moitié du diamètre : ' + b + ' ÷ 2 = ' + b / 2 + ' cm.', astuce: 'Le rayon va du centre au bord : c’est la moitié du diamètre.' },
      { q: 'Ce cercle touche les 4 côtés d’un carré de ' + c + ' cm de côté. Combien mesure son rayon ?', fig: { t: 'cercle', s: 'carre', v: c }, choix: choix(r, c / 2, [[c, 'Le côté du carré est égal au diamètre du cercle, pas au rayon.'], [2 * c, 'Le rayon est plus petit que le côté du carré.'], [4 * c, 'Cela, c’est le périmètre du carré.'], [c / 4, 'Le rayon est la moitié du côté, pas le quart.']], ' cm'),
        fin: 'Le diamètre est égal au côté, ' + c + ' cm. Le rayon en est la moitié : ' + c / 2 + ' cm.', astuce: 'Regarde quelle longueur du cercle est égale au côté du carré.' },
      { q: 'Deux cercles se touchent. Leurs rayons mesurent ' + d + ' cm et ' + e + ' cm. Quelle distance sépare les deux centres ?', fig: { t: 'cercle', s: 'deux', v: d, w: e }, choix: choix(r, d + e, [[2 * (d + e), 'Cela, c’est la longueur d’un bord à l’autre. On cherche seulement de centre à centre.'], [e - d, 'Pour aller d’un centre à l’autre, on suit les deux rayons : on les ajoute.'], [d * e, 'On met les deux rayons bout à bout : c’est une addition.'], [2 * e, 'Les deux rayons sont différents : ajoute-les.'], [d + e + 1, 'Vérifie : ' + d + ' + ' + e + '.']], ' cm'),
        fin: 'Un rayon, puis l’autre : ' + d + ' + ' + e + ' = ' + (d + e) + ' cm.', astuce: 'Va d’un centre à l’autre avec ton doigt : quels rayons suis-tu ?' },
      { q: 'Le tour d’un cercle mesure environ 3,14 fois son diamètre. Ici, le diamètre mesure ' + p + ' cm. Combien mesure environ le tour ?', fig: { t: 'cercle', s: 'tour', v: p }, choix: choix(r, 3.14 * p, [[6.28 * p, 'Tu as compté deux fois le diamètre.'], [1.57 * p, 'Cela, c’est la moitié du tour.'], [3.14 + p, 'On multiplie par 3,14, on n’ajoute pas.'], [4 * p, 'C’est le tour du carré qui entoure le cercle : le cercle est plus court.']], ' cm'),
        fin: '3,14 × ' + p + ' = ' + nb(3.14 * p) + ' cm. Ce nombre, un peu plus grand que 3, s’appelle pi.', astuce: 'Le tour fait un peu plus de 3 diamètres : ' + p + ' × 3, et encore un peu.' }
    ];
  }

  /* ───────── les aires ───────── */
  function rect(L, l) { return [[0, 0], [L, 0], [L, l], [0, l]]; }
  function gRectangle(r) {
    var L = ent(r, 6, 12), l = ent(r, 3, 5), c = ent(r, 5, 9), M = ent(r, 6, 11), m = ent(r, 3, 5), P = ent(r, 6, 10), p = ent(r, 2, 5);
    var add = 'Tu as ajouté les côtés. Pour l’aire, on compte des rangées de carreaux : on multiplie.', per = 'Cela, c’est le périmètre : le tour. L’aire, c’est l’intérieur.';
    return [
      { q: 'Quelle est l’aire de ce rectangle ?', fig: { t: 'cotes', pts: rect(L, l), lab: [[L / 2, -1, L + ' cm'], [L, l / 2, l + ' cm', 1]], grille: [L, l] }, choix: choix(r, L * l, [[2 * (L + l), per], [L + l, add], [L * (l + 1), 'Compte bien : ' + l + ' rangées de ' + L + ' carreaux.'], [L * (l - 1), 'Compte bien : ' + l + ' rangées de ' + L + ' carreaux.']], ' cm²'),
        fin: l + ' rangées de ' + L + ' carreaux : ' + L + ' × ' + l + ' = ' + L * l + ' cm².', astuce: 'Imagine des carreaux de 1 cm de côté. Combien dans une rangée ? Combien de rangées ?' },
      { q: 'Quelle est l’aire de ce carré ?', fig: { t: 'cotes', pts: rect(c, c), lab: [[c / 2, -1, c + ' cm']], grille: [c, c], carre: 1 }, choix: choix(r, c * c, [[4 * c, per], [2 * c, 'Tu as fait ' + c + ' + ' + c + '. Il faut multiplier : ' + c + ' rangées de ' + c + ' carreaux.'], [c * (c + 1), 'Les 4 côtés sont égaux : ' + c + ' rangées de ' + c + ' carreaux.'], [c * (c - 1), 'Les 4 côtés sont égaux : ' + c + ' rangées de ' + c + ' carreaux.']], ' cm²'),
        fin: 'L’aire du carré : côté × côté, ' + c + ' × ' + c + ' = ' + c * c + ' cm².', astuce: 'Dans un carré, il y a autant de rangées que de carreaux par rangée.' },
      { q: 'L’aire de ce rectangle est de ' + M * m + ' cm². Combien mesure le côté marqué « ? » ?', fig: { t: 'cotes', pts: rect(M, m), lab: [[M / 2, -1, '?'], [M, m / 2, m + ' cm', 1]], milieu: M * m + ' cm²' }, choix: choix(r, M, [[M * m - m, 'Ce n’est pas une soustraction. Cherche : ' + m + ' × ? = ' + M * m + '.'], [M * m / 2 - m, 'Cela marcherait pour un périmètre. Ici, on connaît l’aire.'], [M + 1, 'Vérifie : ' + m + ' × ' + (M + 1) + ' = ' + m * (M + 1) + '.'], [M - 1, 'Vérifie : ' + m + ' × ' + (M - 1) + ' = ' + m * (M - 1) + '.'], [M + 2, 'Vérifie : ' + m + ' × ' + (M + 2) + ' = ' + m * (M + 2) + '.']], ' cm'),
        fin: m + ' × ' + M + ' = ' + M * m + ' : le côté mesure ' + M + ' cm.', astuce: 'Longueur × largeur = aire. Quel nombre, multiplié par ' + m + ', donne ' + M * m + ' ?' },
      { q: 'Le périmètre de ce rectangle est de ' + 2 * (P + p) + ' cm. Quelle est son aire ?', fig: { t: 'cotes', pts: rect(P, p), lab: [[P / 2, -1, P + ' cm'], [P, p / 2, '?', 1]] }, choix: choix(r, P * p, [[P * (P + 2 * p), 'Tu as enlevé une seule longueur du tour : il y en a deux.'], [P * 2 * p, 'Il reste ' + 2 * p + ' cm pour les deux largeurs ensemble : une seule mesure la moitié.'], [2 * (P + p) * P, 'Tu as multiplié par le périmètre. Trouve d’abord la largeur.'], [P + p, 'Cela, c’est la moitié du tour.']], ' cm²'),
        fin: 'Longueur + largeur = ' + (P + p) + ' cm, donc la largeur est ' + p + ' cm. Aire : ' + P + ' × ' + p + ' = ' + P * p + ' cm².', astuce: 'Trouve d’abord la largeur : la moitié du tour, c’est une longueur et une largeur.' }
    ];
  }
  // deux figures sur le quadrillage : A et B
  var PAIRES = [
    [['####', '####'], ['########'], 'aire'], [['###', '###', '###'], ['#########'], 'aire'], [['####', '####', '####'], ['######', '######'], 'aire'],
    [['###', '###'], ['####', '#...', '#...'], 'aire'], [['##', '##'], ['##.', '.##'], 'aire'],
    [['####', '####', '####'], ['#####', '#####'], 'tour'], [['###', '###', '###'], ['#####'], 'tour'], [['#####', '#####', '#####'], ['######', '######'], 'tour'], [['####', '####', '####', '####'], ['######', '######'], 'tour'],
    [['####', '####', '####'], ['###.', '####', '####'], 'coin'], [['#####', '#####', '#####'], ['##...', '##...', '#####'], 'coin'], [['####', '####', '####'], ['##..', '##..', '####'], 'coin'],
    [['#####', '#####', '#####'], ['##.##', '#####', '#####'], 'creux'], [['####', '####', '####'], ['#.##', '#.##', '####'], 'creux']
  ];
  function mesures(d) {
    var a = 0, p = 0, plein = function (x, y) { return (d[y] || '').charAt(x) === '#'; };
    d.forEach(function (l, y) { l.split('').forEach(function (c, x) { if (c !== '#') return; a++; [[1, 0], [-1, 0], [0, 1], [0, -1]].forEach(function (v) { if (!plein(x + v[0], y + v[1])) p++; }); }); });
    return { aire: a, tour: p };
  }
  function gComparer(r) {
    return ['aire', 'tour', 'coin', 'creux'].map(function (s) {
      var P = un(r, PAIRES.filter(function (p) { return p[2] === s; })), inv = r() < .5, A = inv ? P[1] : P[0], B = inv ? P[0] : P[1], a = mesures(A), b = mesures(B), quoi = s === 'tour' ? 'aire' : 'tour';
      var nomQ = quoi === 'aire' ? 'aire' : 'périmètre', u = quoi === 'aire' ? ' carreaux' : ' côtés de carreau', x = a[quoi], y = b[quoi], bon = x > y ? 'A' : y > x ? 'B' : '=';
      var q = s === 'aire' ? 'A et B ont la même aire. Laquelle a le plus grand périmètre ?' : s === 'tour' ? 'A et B ont le même périmètre. Laquelle a la plus grande aire ?' : 'On a enlevé des carreaux à ' + (inv ? 'B' : 'A') + ' pour faire ' + (inv ? 'A' : 'B') + '. Laquelle a le plus grand périmètre ?';
      if (a.aire - b.aire === 1 || b.aire - a.aire === 1) q = q.replace('des carreaux', 'un carreau');
      var comp = nomQ.charAt(0).toUpperCase() + nomQ.slice(1) + ' de A : ' + x + '. ' + nomQ.charAt(0).toUpperCase() + nomQ.slice(1) + ' de B : ' + y + '.';
      var aide = quoi === 'aire' ? 'Compte les carreaux de chaque figure.' : 'Compte les côtés de carreau en faisant le tour de chaque figure.';
      var egal = s === 'aire' ? 'La même aire ne donne pas toujours le même périmètre. ' + aide : s === 'tour' ? 'Le même périmètre ne donne pas toujours la même aire. ' + aide : 'Le creux ajoute des bords à l’intérieur. ' + aide;
      var pris = s === 'coin' ? 'Enlever un coin remplace deux bords par deux autres bords. ' + aide : aide;
      return { q: q, fig: { t: 'deux', A: A, B: B, quoi: quoi }, choix: [{ t: 'A', ok: bon === 'A', pq: s === 'creux' ? 'Moins de carreaux ne veut pas dire moins de bord. ' + aide : pris }, { t: 'B', ok: bon === 'B', pq: s === 'creux' ? 'Moins de carreaux ne veut pas dire moins de bord. ' + aide : pris }, { t: 'Pareil', ok: bon === '=', pq: egal }],
        fin: comp + (s === 'aire' ? ' Même aire, mais pas le même tour !' : s === 'tour' ? ' Même tour, mais pas la même aire !' : s === 'coin' ? ' L’aire diminue, le tour ne change pas !' : ' L’aire diminue, et le tour augmente !'), astuce: aide };
    });
  }
  function gDecoupe(r) {
    var out = [], W = ent(r, 7, 10), H = ent(r, 5, 7), a = ent(r, 2, 4), b = ent(r, 2, 3), c, M = ent(r, 7, 10), N = ent(r, 5, 6), m = ent(r, 3, 4), n = ent(r, 2, 3);
    // la pièce en L : [0..W] en bas sur b de haut, [0..a] sur toute la hauteur
    out.push({ q: 'Quelle est l’aire de cette pièce en L ?', fig: { t: 'cotes', pts: [[0, 0], [a, 0], [a, H - b], [W, H - b], [W, H], [0, H]], lab: [[a / 2, -1, a + ' cm'], [0, H / 2, H + ' cm', -1], [W / 2, H + 1, W + ' cm'], [W, H - b / 2, b + ' cm', 1]], coupe: [0, H - b, a, H - b] },
      choix: choix(r, a * H + (W - a) * b, [[W * H, 'Cela, c’est le grand rectangle entier. Il manque un morceau en haut.'], [a * H + W * b, 'Tu as compté deux fois le coin où les deux bandes se croisent.'], [a * (H - b) + (W - a) * b, 'Tu as oublié le coin où les deux bandes se croisent.'], [2 * (W + H), 'Cela, c’est le périmètre. On cherche l’aire.']], ' cm²'),
      fin: 'On découpe : ' + a + ' × ' + (H - b) + ' = ' + a * (H - b) + ', puis ' + W + ' × ' + b + ' = ' + W * b + '. En tout : ' + (a * (H - b) + W * b) + ' cm².', astuce: 'Découpe la pièce en deux rectangles, puis ajoute leurs aires.' });
    out.push({ q: 'On perce un trou rectangulaire dans la planche. Quelle aire de bois reste-t-il ?', fig: { t: 'cotes', pts: rect(M, N), trou: [(M - m) / 2, (N - n) / 2, m, n], lab: [[M / 2, -1, M + ' cm'], [M, N / 2, N + ' cm', 1]] },
      choix: choix(r, M * N - m * n, [[M * N, 'Tu as compté la planche entière : enlève le trou.'], [M * N + m * n, 'Le trou n’a plus de bois : il faut l’enlever, pas l’ajouter.'], [(M - m) * (N - n), 'Calcule les deux aires, puis fais une seule soustraction.'], [m * n, 'Cela, c’est l’aire du trou.']], ' cm²'),
      fin: 'Planche : ' + M + ' × ' + N + ' = ' + M * N + '. Trou : ' + m + ' × ' + n + ' = ' + m * n + '. Il reste ' + M * N + ' − ' + m * n + ' = ' + (M * N - m * n) + ' cm².', astuce: 'Calcule l’aire de la planche entière, puis enlève l’aire du trou.' });
    c = ent(r, 2, 4) * 2; var t = ent(r, 1, 3) * 2;
    // la maison : un carré de côté c et un toit triangulaire de hauteur t
    out.push({ q: 'Quelle est l’aire de cette façade : un carré et son toit ?', fig: { t: 'cotes', pts: [[0, t], [c / 2, 0], [c, t], [c, t + c], [0, t + c]], lab: [[c / 2, t + c + 1, c + ' cm'], [c, t + c / 2, c + ' cm', 1], [c * .78, t / 2, t + ' cm', 1]], coupe: [0, t, c, t], haut: [c / 2, 0, c / 2, t] },
      choix: choix(r, c * c + c * t / 2, [[c * c + c * t, 'Le toit est un triangle : il ne prend que la moitié du rectangle ' + c + ' × ' + t + '.'], [c * c, 'Tu as oublié le toit.'], [c * t / 2, 'Tu as compté seulement le toit.'], [c * c + t, 'Pour le toit, il faut une aire : ' + c + ' × ' + t + ' ÷ 2.'], [c * c + c, 'Vérifie l’aire du toit : ' + c + ' × ' + t + ' ÷ 2.']], ' cm²'),
      fin: 'Le carré : ' + c * c + '. Le toit, un demi-rectangle : ' + c + ' × ' + t + ' ÷ 2 = ' + c * t / 2 + '. En tout : ' + (c * c + c * t / 2) + ' cm².', astuce: 'Le toit est un triangle : la moitié d’un rectangle de ' + c + ' cm sur ' + t + ' cm.' });
    return out;
  }
  function gTriangle(r) {
    function tri(base, h, x, q) {
      var A = base * h / 2, droit = x === 0;
      return { q: q, fig: { t: 'cotes', pts: [[0, h], [base, h], [x, 0]], lab: [[base / 2, h + 1, base + ' cm']].concat(droit ? [[0, h / 2, h + ' cm', -1]] : [[x, h / 2, h + ' cm', 2]]), haut: droit ? null : [x, 0, x, h], boite: [base, h] },
        choix: choix(r, A, [[base * h, 'Cela, c’est le rectangle entier. Le triangle n’en prend que la moitié.'], [base + h, 'On multiplie la base par la hauteur, on ne les ajoute pas.'], [A + base, 'Vérifie : ' + base + ' × ' + h + ', puis la moitié.'], [A / 2, 'Tu as pris la moitié deux fois.'], [A + h, 'Vérifie : ' + base + ' × ' + h + ', puis la moitié.']], ' cm²'),
        fin: 'La moitié du rectangle : ' + base + ' × ' + h + ' ÷ 2 = ' + A + ' cm².', astuce: droit ? 'Deux triangles comme celui-ci font un rectangle.' : 'Enferme le triangle dans un rectangle : de chaque côté de la hauteur, il en prend la moitié.' };
    }
    var a = ent(r, 3, 6) * 2, b = ent(r, 3, 7), c = ent(r, 4, 6) * 2, d = ent(r, 3, 6), x = ent(r, 2, c / 2), e = ent(r, 3, 5) * 2, f = ent(r, 4, 7);
    var t1 = tri(a, b, 0, 'Quelle est l’aire de ce triangle rectangle ?'), t2 = tri(c, d, x, 'Quelle est l’aire de ce triangle ? La hauteur est en pointillé.');
    var t3 = { q: 'L’aire du rectangle est de ' + e * f + ' cm². Quelle est l’aire du triangle colorié ?', fig: { t: 'cotes', pts: [[0, f], [e, f], [un(r, [0, 2, e / 2, e]), 0]], boite: [e, f], plein: 1, lab: [] },
      choix: choix(r, e * f / 2, [[e * f, 'Le triangle ne remplit pas tout le rectangle.'], [e * f / 4, 'C’est plus que le quart : regarde les morceaux blancs.'], [e * f / 2 + 2, 'Compare le triangle et les morceaux blancs : ils ont exactement la même aire.'], [e * f / 2 - 2, 'Compare le triangle et les morceaux blancs : ils ont exactement la même aire.'], [e * f / 2 + 4, 'Compare le triangle et les morceaux blancs : ils ont exactement la même aire.']], ' cm²'),
      fin: 'Où que soit la pointe du haut, le triangle prend la moitié du rectangle : ' + e * f / 2 + ' cm².', astuce: 'Trace la hauteur du triangle : elle coupe le rectangle en deux. Dans chaque partie, compare le colorié et le blanc.' };
    return [t1, t3, t2];
  }
  function gAgrandir(r) {
    var a = ent(r, 3, 6), b = ent(r, 2, a - 1), k = 2, c = ent(r, 2, 4), e = un(r, [2, 5, 10]), f = ent(r, 4, 9), A = a * b, P = 2 * (a + b);
    return [
      { q: 'On double la longueur et la largeur de ce rectangle. Que devient son périmètre ?', fig: { t: 'zoom', a: a, b: b, k: 2 }, choix: choix(r, 2 * P, [[P + 2, 'Doubler, ce n’est pas ajouter 2.'], [4 * P, 'Chaque côté est doublé, donc le tour est doublé, pas quadruplé.'], [P, 'Le rectangle est plus grand : son tour aussi.'], [P + 4, 'Chaque côté est multiplié par 2 : on n’ajoute pas.']], ' cm'),
        fin: 'Le périmètre passe de ' + P + ' à ' + 2 * P + ' cm : il double, comme les côtés.', astuce: 'Calcule les nouveaux côtés, puis fais le tour.' },
      { q: 'On double la longueur et la largeur de ce rectangle. Que devient son aire ?', fig: { t: 'zoom', a: a, b: b, k: 2 }, choix: choix(r, 4 * A, [[2 * A, 'C’est le piège ! On a doublé dans les deux sens : regarde combien de petits rectangles entrent dans le grand.'], [A, 'Le rectangle est plus grand : son aire aussi.'], [3 * A, 'Compte les petits rectangles dans le grand : 2 en largeur et 2 en hauteur.'], [A + 4, 'Calcule les nouveaux côtés, puis multiplie-les.']], ' cm²'),
        fin: '4 petits rectangles entrent dans le grand : l’aire passe de ' + A + ' à ' + 4 * A + ' cm². Elle est multipliée par 4 !', astuce: 'Combien de petits rectangles entrent dans le grand ?' },
      { q: 'On multiplie par 3 le côté de ce carré. Par combien son aire est-elle multipliée ?', fig: { t: 'zoom', a: c, b: c, k: 3 }, choix: choix(r, 9, [[3, 'Par 3 dans un sens, et encore par 3 dans l’autre.'], [6, 'On multiplie dans les deux sens : 3 × 3, et pas 3 + 3.'], [12, 'Compte les petits carrés dans le grand : 3 rangées de 3.']], ''),
        fin: '3 rangées de 3 petits carrés : l’aire est multipliée par 9.', astuce: 'Combien de petits carrés entrent dans le grand ?' },
      { q: 'Sur ce plan, 1 cm représente ' + e + ' m. Combien mesure en vrai un mur de ' + f + ' cm sur le plan ?', fig: { t: 'plan', e: e, f: f }, choix: choix(r, e * f, [[e + f, 'Chaque centimètre vaut ' + e + ' m : on multiplie, on n’ajoute pas.'], [f, 'Sur le plan, 1 cm ne vaut pas 1 m.'], [e * (f + 1), 'Compte bien : ' + f + ' fois ' + e + ' m.'], [e * (f - 1), 'Compte bien : ' + f + ' fois ' + e + ' m.']], ' m'),
        fin: f + ' fois ' + e + ' m : le mur mesure ' + e * f + ' m.', astuce: 'Pour chaque centimètre du plan, compte ' + e + ' m.' }
    ];
  }

  /* ───────── les solides : des sommets et des faces (les arêtes s'en déduisent) ───────── */
  function pave(L, h, l) { return { S: [[0, 0, 0], [L, 0, 0], [L, h, 0], [0, h, 0], [0, 0, l], [L, 0, l], [L, h, l], [0, h, l]], F: [[0, 1, 2, 3], [5, 4, 7, 6], [1, 5, 6, 2], [4, 0, 3, 7], [3, 2, 6, 7], [4, 5, 1, 0]] }; }
  var SOLIDES = {
    cube: { nom: 'Un cube', le: 'Le cube', s: pave(3, 3, 3) }, pave: { nom: 'Un pavé droit', le: 'Le pavé droit', s: pave(5, 2.6, 3) },
    pyramide: { nom: 'Une pyramide', le: 'La pyramide à base carrée', s: { S: [[0, 0, 0], [4, 0, 0], [4, 0, 4], [0, 0, 4], [2, 3.8, 2]], F: [[3, 2, 1, 0], [0, 1, 4], [1, 2, 4], [2, 3, 4], [3, 0, 4]] } },
    prisme: { nom: 'Un prisme', le: 'Ce prisme', s: { S: [[0, 0, 0], [3, 0, 0], [1.5, 2.7, 0], [0, 0, 5], [3, 0, 5], [1.5, 2.7, 5]], F: [[0, 1, 2], [4, 3, 5], [3, 4, 1, 0], [1, 4, 5, 2], [3, 0, 2, 5]] } },
    tetraedre: { nom: 'Un tétraèdre', le: 'Le tétraèdre', s: { S: [[0, 0, 0], [4, 0, .6], [1.6, 0, 3.6], [1.8, 3.4, 1.4]], F: [[2, 1, 0], [0, 1, 3], [1, 2, 3], [2, 0, 3]] } }
  };
  function compte(s) { var v = {}; s.F.forEach(function (f) { f.forEach(function (a, i) { var b = f[(i + 1) % f.length]; v[Math.min(a, b) + '-' + Math.max(a, b)] = 1; }); }); return { faces: s.F.length, aretes: Object.keys(v).length, sommets: s.S.length }; }
  function gSolides(r) {
    var quoi = mele(r, ['faces', 'aretes', 'sommets']), noms = mele(r, ['pave', 'pyramide', 'prisme', 'tetraedre']).slice(0, 3), MOT = { faces: 'faces', aretes: 'arêtes', sommets: 'sommets' }, DEF = { faces: 'Une face est une surface plate du solide.', aretes: 'Une arête est un bord, là où deux faces se touchent.', sommets: 'Un sommet est une pointe, là où les arêtes se rejoignent.' };
    var out = noms.map(function (k, i) {
      var o = SOLIDES[k], c = compte(o.s), q = quoi[i], n = c[q], P = Object.keys(c).filter(function (x) { return x !== q; }).map(function (x) { return [c[x], c[x] === n ? '' : 'Cela, c’est le nombre de ' + (x === 'aretes' ? 'bords, les arêtes' : x === 'faces' ? 'surfaces plates, les faces' : 'pointes, les sommets') + '. ' + DEF[q]]; });
      P.push([n - 1, 'Il y en a davantage : ' + (q === 'aretes' ? 'compte aussi les bords cachés, en pointillé.' : q === 'faces' ? 'pense aux faces cachées, derrière et dessous.' : 'pense aussi aux pointes cachées, derrière.')], [n - 2, 'Il y en a davantage : pense aussi à ce qui est caché derrière.'], [n + 1, 'C’est trop. Compte dans l’ordre : en bas, puis en haut, puis entre les deux.'], [n + 2, 'C’est trop. Compte dans l’ordre : en bas, puis en haut, puis entre les deux.']);
      return { q: 'Combien ' + (q === 'aretes' ? 'd’' : 'de ') + MOT[q] + ' a ce solide ?', fig: { t: 'solide', S: o.s.S, F: o.s.F, quoi: q }, choix: choix(r, n, P, ''), fin: o.le + ' a ' + c.faces + ' faces, ' + c.aretes + ' arêtes et ' + c.sommets + ' sommets.', astuce: DEF[q] + ' Compte ceux du bas, puis ceux du haut, puis ceux d’entre les deux.'.replace(/ceux/g, q === 'sommets' ? 'ceux' : 'celles') };
    });
    var D = un(r, [
      ['J’ai 6 faces, toutes carrées. Qui suis-je ?', 'cube', { pave: 'Le pavé droit a 6 faces, mais elles peuvent être des rectangles.', pyramide: 'Une pyramide a des faces en triangle.', prisme: 'Ce prisme a deux faces en triangle.' }],
      ['J’ai 5 faces : 1 carré et 4 triangles. Qui suis-je ?', 'pyramide', { cube: 'Le cube a 6 faces, toutes carrées.', prisme: 'Ce prisme a 5 faces, mais seulement 2 triangles.', tetraedre: 'Le tétraèdre a 4 faces, toutes en triangle.' }],
      ['J’ai 5 faces : 2 triangles et 3 rectangles. Qui suis-je ?', 'prisme', { pyramide: 'Cette pyramide a 5 faces, mais 4 sont des triangles.', pave: 'Le pavé droit a 6 faces et aucun triangle.', tetraedre: 'Le tétraèdre a 4 faces, toutes en triangle.' }],
      ['J’ai 4 faces, toutes en triangle. Qui suis-je ?', 'tetraedre', { pyramide: 'Cette pyramide a aussi une face carrée.', prisme: 'Ce prisme a aussi 3 rectangles.', cube: 'Le cube n’a que des carrés.' }]]);
    out.push({ q: D[0], fig: { t: 'solides', l: mele(r, Object.keys(D[2]).concat([D[1]])), bon: D[1] }, choix: mele(r, Object.keys(D[2]).map(function (k) { return { t: SOLIDES[k].nom, pq: D[2][k] }; }).concat([{ t: SOLIDES[D[1]].nom, ok: true }])), fin: 'C’est ' + SOLIDES[D[1]].nom.toLowerCase() + '.', astuce: 'Compte les faces de chaque solide, puis regarde leur forme.' });
    return out;
  }

  /* ───────── les patrons du cube ───────── */
  // on fait rouler un cube sur le patron : chaque case reçoit la face posée dessus ; le patron est bon si les six sont différentes
  function plier(cases) {
    var cle = function (p) { return p[0] + ',' + p[1]; }, ici = {}, face = {}, file, x;
    cases.forEach(function (p) { ici[cle(p)] = 1; });
    file = [[cases[0], [0, 5, 1, 3, 2, 4]]];      // dessous, dessus, nord, sud, est, ouest
    face[cle(cases[0])] = 0;
    while (file.length) {
      x = file.shift(); var p = x[0], o = x[1];
      [[[1, 0], [o[4], o[5], o[2], o[3], o[1], o[0]]], [[-1, 0], [o[5], o[4], o[2], o[3], o[0], o[1]]], [[0, 1], [o[3], o[2], o[0], o[1], o[4], o[5]]], [[0, -1], [o[2], o[3], o[1], o[0], o[4], o[5]]]].forEach(function (m) {
        var q = [p[0] + m[0][0], p[1] + m[0][1]], k = cle(q);
        if (ici[k] && face[k] === undefined) { face[k] = m[1][0]; file.push([q, m[1]]); }
      });
    }
    return cases.map(function (p) { return face[cle(p)]; });
  }
  var OPP = { 0: 5, 5: 0, 1: 3, 3: 1, 2: 4, 4: 2 };
  function norme(c) {      // la même figure, qu'on l'ait tournée ou retournée ; couchée
    var l = [], i;
    for (i = 0; i < 8; i++) {
      var t = c.map(function (p) { var x = p[0], y = p[1]; if (i & 1) x = -x; if (i & 2) y = -y; return i & 4 ? [y, x] : [x, y]; }), mx = Math.min.apply(0, t.map(function (p) { return p[0]; })), my = Math.min.apply(0, t.map(function (p) { return p[1]; }));
      t = t.map(function (p) { return [p[0] - mx, p[1] - my]; }).sort(function (a, b) { return a[1] - b[1] || a[0] - b[0]; });
      if (Math.max.apply(0, t.map(function (p) { return p[0]; })) >= Math.max.apply(0, t.map(function (p) { return p[1]; }))) l.push(JSON.stringify(t));
    }
    return l.sort()[0];
  }
  var SIX = (function () {      // les 35 figures de six carrés accolés : 11 se plient en cube
    var l = ['[[0,0]]'], n;
    for (n = 1; n < 6; n++) { var v = {}; l.forEach(function (s) { var c = JSON.parse(s); c.forEach(function (p) { [[1, 0], [-1, 0], [0, 1], [0, -1]].forEach(function (d) { var q = [p[0] + d[0], p[1] + d[1]]; if (!c.some(function (z) { return z[0] === q[0] && z[1] === q[1]; })) v[norme(c.concat([q]))] = 1; }); }); }); l = Object.keys(v); }
    l = l.map(function (s) { return JSON.parse(s); });
    var bons = [], faux = [];
    l.forEach(function (c) { var f = plier(c), ok = f.every(function (x, i) { return f.indexOf(x) === i; }); (ok ? bons : faux).push(c); });
    return { bons: bons, faux: faux.filter(function (c) { return c.every(function (p) { return p[0] < 5; }); }), tous: l.length };
  })();
  function gPatron(r) {
    var B = mele(r, SIX.bons), X = mele(r, SIX.faux);
    return [0, 1, 2].map(function (i) {
      var l = mele(r, [[B[i], 1], [X[2 * i], 0], [X[2 * i + 1], 0]]);
      return { q: 'Quel patron se plie pour faire un cube ?', fig: { t: 'patrons', l: l.map(function (x) { return x[0]; }) }, choix: l.map(function (x, k) {
        var f = plier(x[0]), v = f.map(function (y, j) { return f.indexOf(y) !== j; }).filter(Boolean).length;
        return { t: 'ABC'.charAt(k), ok: !!x[1], pq: x[1] ? undefined : 'Dans le patron ' + 'ABC'.charAt(k) + ', des faces se recouvrent quand on plie : il manque ' + (v > 1 ? v + ' côtés' : '1 côté') + ' au cube. Regarde les cases orange.' };
      }), fin: 'Les 6 cases se replient sur 6 faces différentes : le cube est fermé.', astuce: 'Choisis une case pour le fond. Plie les autres dans ta tête : aucune ne doit tomber sur une place déjà prise.' };
    });
  }
  function gOppose(r) {
    var B = mele(r, SIX.bons), out = [], i, k, n;
    for (i = 0; i < 2; i++) (function (c) {
      var f = plier(c), L = 'ABCDEF', v = ent(r, 0, 5), o = f.indexOf(OPP[f[v]]), autres = mele(r, [0, 1, 2, 3, 4, 5].filter(function (x) { return x !== v && x !== o; })).slice(0, 3);
      out.push({ q: 'On plie ce patron. Quelle face sera en face de la face ' + L.charAt(v) + ' ?', fig: { t: 'patron', c: c, m: L.split(''), v: v, o: o }, choix: autres.concat([o]).sort().map(function (x) {
        var colle = Math.abs(c[x][0] - c[v][0]) + Math.abs(c[x][1] - c[v][1]) === 1;
        return { t: L.charAt(x), ok: x === o, pq: x === o ? undefined : colle ? 'La face ' + L.charAt(x) + ' touche la face ' + L.charAt(v) + ' : elles sont voisines, pas opposées.' : 'Une fois plié, la face ' + L.charAt(x) + ' est à côté de la face ' + L.charAt(v) + '. Plie case après case.' };
      }), fin: 'Les faces ' + L.charAt(v) + ' et ' + L.charAt(o) + ' sont opposées : l’une devant, l’autre derrière.', astuce: 'Dans une rangée de 3 cases, la première et la troisième se retrouvent face à face.' });
    })(B[i]);
    for (i = 2; i < 4; i++) (function (c) {
      var f = plier(c), p = mele(r, [[1, 6], [2, 5], [3, 4]]), num = {}, w; [[0, 5], [1, 3], [2, 4]].forEach(function (q, j) { var a = r() < .5; num[q[0]] = p[j][a ? 0 : 1]; num[q[1]] = p[j][a ? 1 : 0]; });
      var m = f.map(function (x) { return num[x]; }), v = ent(r, 0, 5), o = f.indexOf(OPP[f[v]]); n = m[v];
      // on montre la face opposée et deux autres : le reste du dé est à trouver
      var vois = mele(r, [0, 1, 2, 3, 4, 5].filter(function (x) { return x !== v && x !== o; })), montre = [o, vois[0]];
      var voisine = [1, 2, 3].map(function (z) { return vois[z]; }).filter(function (z) { return m[z] + m[vois[0]] !== 7; });
      montre.push(voisine[0]);
      out.push({ q: 'Sur un dé, deux faces opposées font toujours 7. Quel nombre va sur la case « ? » ?', fig: { t: 'patron', c: c, m: m.map(function (x, j) { return j === v ? '?' : montre.indexOf(j) >= 0 ? String(x) : ''; }), v: v, o: o }, choix: [1, 2, 3, 4, 5, 6].filter(function (x) { return x === n || x === 7 - m[vois[0]] || x === 7 - m[voisine[0]] || x === m[o]; }).map(function (x) {
        return { t: String(x), ok: x === n, pq: x === n ? undefined : x === m[o] ? 'La face ' + x + ' est justement en face de la case « ? ». Et ensemble, elles font 7.' : 'Il irait en face du ' + (7 - x) + '. Cherche la case opposée à « ? ».' };
      }), fin: 'En face, il y a ' + m[o] + ' : ' + m[o] + ' + ' + n + ' = 7.', astuce: 'Trouve d’abord la case opposée : dans une rangée de 3, la première et la troisième sont face à face.' });
    })(B[i]);
    return out;
  }

  /* ───────── les volumes ───────── */
  function gVolume(r) {
    var L = ent(r, 3, 5), l = ent(r, 2, 3), h = ent(r, 2, 3), M = ent(r, 3, 5), m = ent(r, 2, 3), k = ent(r, 2, 3), ot = ent(r, 1, M - 1), a = ent(r, 5, 9), b = ent(r, 3, 4), c = ent(r, 2, 5), A = ent(r, 4, 8), B = ent(r, 2, 4), C = ent(r, 2, 5);
    return [
      { q: 'Combien de petits cubes y a-t-il dans ce pavé ?', fig: { t: 'cubes', L: L, l: l, h: h, moins: 0 }, choix: choix(r, L * l * h, [[L * h + l * h + L * l, 'Tu as compté les petits carrés visibles. Pense aussi aux cubes cachés derrière.'], [L * l, 'Cela, c’est un seul étage. Il y en a ' + h + '.'], [L * h, 'Cela, c’est la tranche de devant. Il y en a ' + l + '.'], [L + l + h, 'On multiplie les trois nombres, on ne les ajoute pas.'], [L * l * (h + 1), 'Compte bien les étages : ' + h + '.']], ''),
        fin: 'Un étage : ' + L + ' × ' + l + ' = ' + L * l + ' cubes. Et ' + h + ' étages : ' + L * l * h + ' cubes.', astuce: 'Compte les cubes d’un étage, puis multiplie par le nombre d’étages.' },
      { q: (ot > 1 ? 'On a retiré ' + ot + ' cubes' : 'On a retiré un cube') + ' en haut, devant. Combien en reste-t-il ?', fig: { t: 'cubes', L: M, l: m, h: k, moins: ot }, choix: choix(r, M * m * k - ot, [[M * m * k, 'Cela, c’est le pavé complet. Enlève les cubes qui manquent.'], [M * m * k + ot, 'Les cubes ont été retirés : on soustrait.'], [M * m * (k - 1), 'L’étage du haut n’est pas vide : il y reste des cubes.'], [M * m * k - ot - 1, 'Vérifie : ' + M + ' × ' + m + ' × ' + k + ', puis enlève ' + ot + '.'], [M * m * k - ot + 1, 'Vérifie : ' + M + ' × ' + m + ' × ' + k + ', puis enlève ' + ot + '.']], ''),
        fin: 'Le pavé complet : ' + M + ' × ' + m + ' × ' + k + ' = ' + M * m * k + '. On enlève ' + ot + ' : il reste ' + (M * m * k - ot) + ' cubes.', astuce: 'Calcule le pavé complet, puis enlève les places vides.' },
      { q: 'Quel est le volume de cette boîte ?', fig: { t: 'boite', L: a, l: b, h: c, u: ' cm' }, choix: choix(r, a * b * c, [[a * b, 'Cela, c’est l’aire du fond. Multiplie encore par la hauteur.'], [a + b + c, 'On multiplie les trois longueurs, on ne les ajoute pas.'], [2 * (a * b + b * c + a * c), 'Cela, c’est l’aire des 6 faces. Le volume, c’est l’intérieur.'], [a * b * (c + 1), 'Vérifie : ' + a + ' × ' + b + ' × ' + c + '.']], ' cm³'),
        fin: a + ' × ' + b + ' × ' + c + ' = ' + a * b * c + ' cm³ : autant de petits cubes de 1 cm de côté.', astuce: 'Volume = longueur × largeur × hauteur.' },
      { q: 'Un cube de 1 dm de côté contient 1 litre. Combien de litres contient cet aquarium ?', fig: { t: 'boite', L: A, l: B, h: C, u: ' dm', eau: 1 }, choix: choix(r, A * B * C, [[A + B + C, 'On multiplie les trois longueurs, on ne les ajoute pas.'], [A * B, 'Cela, c’est le fond seulement. Multiplie encore par la hauteur.'], [10 * A * B * C, 'Chaque cube de 1 dm contient 1 litre, pas 10.'], [A * B * (C - 1), 'Vérifie : ' + A + ' × ' + B + ' × ' + C + '.']], ' L'),
        fin: A + ' × ' + B + ' × ' + C + ' = ' + A * B * C + ' dm³, donc ' + A * B * C + ' litres.', astuce: 'Combien de cubes de 1 dm entrent dans l’aquarium ? Chacun vaut 1 litre.' }
    ];
  }

  var GEN = { axes: gAxes, miroir: gMiroir, angles: gAngles, famille: gFamille, cercle: gCercle, rectangle: gRectangle, comparer: gComparer, decoupe: gDecoupe, triangle: gTriangle, agrandir: gAgrandir, solides: gSolides, patron: gPatron, oppose: gOppose, volume: gVolume };
  GEN.maitre = function (r) { return [un(r, gAxes(r)), un(r, gDecoupe(r)), un(r, gAgrandir(r).slice(1, 3)), un(r, gOppose(r)), un(r, gVolume(r).slice(1))]; };
  // un tirage au sort que l'on peut rejouer (pour les essais)
  function graine(s) { return function () { s = (s + 0x6D2B79F5) | 0; var t = Math.imul(s ^ (s >>> 15), 1 | s); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; }

  var X = { questions: function (id, s) { return GEN[id](s === undefined ? Math.random : graine(s)); }, IDS: Object.keys(GEN), axes: axes, image: image, mesures: mesures, plier: plier, SIX: SIX, QUAD: QUAD, SOLIDES: SOLIDES };
  if (typeof module !== 'undefined' && module.exports) module.exports = X; else racine.Grands = X;
})(this);
