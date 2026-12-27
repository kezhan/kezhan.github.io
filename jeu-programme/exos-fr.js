/* Les exercices de français du CP. Même forme que exos.js : X.nom(k) rend une question, k de 0 (simple) à 4 (difficile).
 * En plus : voix (ce qui est dit, si ce n'est pas « dit » ; une suite de [texte, bouton à montrer]), secours (la consigne écrite quand le son est coupé), aideVoix.
 * Jamais un son tout seul : la voix de synthèse dirait le nom de la lettre. On passe toujours par un mot, « comme au début de moto ».
 * Quand le but est de lire, la voix ne lit pas à la place de l'enfant : elle dit seulement la consigne, puis lit une fois la réponse donnée. */
(function (monde) {
  'use strict';
  var O = monde.Exos, U = O.outils, X = O.X, F = monde.MotsFr, IM = monde.ImagesFr, M = F.MOTS, r = U.r, un = U.un, mel = U.mel, serie = U.serie, jusqua = U.jusqua, choix = U.choix;
  function image(m) { return '<svg viewBox="' + IM[m][0] + '" aria-hidden="true" class="dessin">' + IM[m][1] + '</svg>'; } O.image = image;
  function carte(m) { return { v: image(m), n: m }; }
  function lu(m) { return { v: '<span class="mot">' + F.ecrit(m) + '</span>', n: m }; }
  function Cap(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
  function insec(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }      // les espaces qui ne se coupent pas
  function le(m) { return F.article(m) + m; }
  function du(m) { var a = F.article(m); return (a === 'le ' ? 'du ' : 'de ' + a) + m; }
  function de(m) { return F.article(m) === 'l’' ? 'd’' : 'de '; }      // « d’avion », « de hibou »
  function vue(m, plus) { return '<div class="gros">' + image(m) + (plus || '') + '</div>'; }
  // la voix nomme chaque dessin en le montrant
  function nommer(debut, q, sel) { q.voix = [[debut, '']].concat(q.options.map(function (o, i) { return [Cap(o.n) + '.', sel || String(i)]; })); return q; }

  /* ---------- ce qu'on entend ---------- */
  // tous les sons qu'on peut croire entendre : pour n'en proposer aucun par erreur
  function audibles(m) { var t = []; M[m].sons.forEach(function (s) { t.push(s); if (s === 'oi') t.push('a', 'ou'); if (s === 'ill') t.push('i'); if (s === 'e') t.push('eu'); if (s === 'eu') t.push('e'); if (s === 'é') t.push('è'); if (s === 'è') t.push('é'); }); return t; }
  var VOY = ['a', 'i', 'o', 'u', 'é', 'e', 'ou', 'on', 'an', 'è', 'oi', 'in', 'eu'];
  // le son s'entend une fois, bien net : pas le « i » de lion ni le « u » de nuage
  function net(m, s) { var t = M[m].sons, i = t.indexOf(s); return i >= 0 && t.lastIndexOf(s) === i && !((s === 'i' || s === 'u' || s === 'ou') && VOY.indexOf(t[i + 1]) >= 0) && !(s === 'i' && t.indexOf('ill') >= 0); }
  function absent(m, s) { return audibles(m).indexOf(s) < 0; }
  function loin(m, t) { return t.every(function (x) { return x !== m && !F.PROCHES.some(function (p) { return p.indexOf(x) >= 0 && p.indexOf(m) >= 0; }); }); }
  function plusieurs(n, liste, ok) { return jusqua(function () { return mel(liste).slice(0, n); }, function (t) { return t.length === n && t.every(function (m, i) { return loin(m, t.slice(0, i)); }) && (!ok || ok(t)); }); }
  function sonsEgaux(a, b) { return a === b || (a === 'e' && b === 'eu') || (a === 'eu' && b === 'e') || (a === 'é' && b === 'è') || (a === 'è' && b === 'é'); }
  function rime(m) { var t = M[m].sons, i = t.length - 1; while (i > 0 && VOY.indexOf(t[i]) < 0) i--; return t.slice(i).join('.'); }
  function voyelle(m) { return rime(m).split('.')[0]; }
  function syllabeDite(m) { return M[m].syll[0].filter(function (l) { return !l.muet; }).map(function (l) { return F.LETTRES[l.cle][0]; }).join('.'); }
  // on frappe les syllabes qu'on entend : aucun mot où l'on hésite (e muet, « li-on »)
  var FRAPPES = F.DESSINES.filter(function (m) { var x = M[m]; return !(x.plat[x.plat.length - 1].muet && x.plat[x.plat.length - 1].e === 'e') && ['lion', 'avion', 'panier', 'escalier', 'chevalier'].indexOf(m) < 0; });
  O.syllabes = function (m) { return M[m].syll.map(function (s) { return s.map(function (l) { return l.e; }).join(''); }); };

  X.syllabesF = function (k) {
    var n = [1, 2, r(1, 2), 3, r(2, 3)][k], m = un(FRAPPES.filter(function (x) { return M[x].syll.length === n; })), s = O.syllabes(m);
    return { type: 'tambour', bon: n, mot: m, dit: 'Frappe un coup de tambour pour chaque syllabe du mot.', voix: Cap(m) + '. Frappe un coup de tambour pour chaque syllabe. ' + Cap(m) + '.', vue: vue(m), aide: n > 1 ? Cap(m) + ' : ' + s.join(' - ') + '. ' + n + ' syllabes.' : '« ' + Cap(m) + ' » n’a qu’une seule syllabe.', aideVoix: Cap(m) + ' : ' + (n > 1 ? n + ' syllabes.' : 'une seule syllabe.') };
  };
  X.debutF = function (k) {
    var n = k > 2 ? 4 : 3, m = un(F.DESSINES), s = M[m].sons[0], pareils = F.DESSINES.filter(function (x) { return M[x].sons[0] === s && loin(x, [m]) && (k > 1 || s !== 'o'); }); if (!pareils.length || s === 'o') return X.debutF(k);
    var b = un(pareils), f = plusieurs(n - 1, F.DESSINES, function (t) { return t.every(function (x) { return !sonsEgaux(M[x].sons[0], s) && M[x].sons[0] !== (s === 'oi' ? 'ou' : '') && loin(x, [m, b]); }); });
    return nommer(Cap(m) + '. Quel mot commence comme ' + m + ' ?', choix(carte(b), f.map(carte), { modele: m, dit: 'Quel mot commence comme « ' + m + ' » ?', vue: vue(m), aide: '« ' + Cap(b) + ' » et « ' + m + ' » commencent par le même son.' }));
  };
  X.rimesF = function (k) {
    var n = k > 2 ? 4 : 3, q = jusqua(function () { var m = un(F.DESSINES), p = F.DESSINES.filter(function (x) { return rime(x) === rime(m) && loin(x, [m]); }); return [m, p.length ? un(p) : null]; }, function (x) { return x[1]; }), m = q[0], b = q[1];
    var f = plusieurs(n - 1, F.DESSINES, function (t) { return t.every(function (x) { return !sonsEgaux(voyelle(x), voyelle(m)) && !(voyelle(x) === 'oi' && voyelle(m) === 'a') && !(voyelle(x) === 'a' && voyelle(m) === 'oi') && loin(x, [m, b]); }); });
    return nommer(Cap(m) + '. Quel mot finit comme ' + m + ' ?', choix(carte(b), f.map(carte), { modele: m, dit: 'Quel mot finit comme « ' + m + ' » ?', vue: vue(m), aide: '« ' + Cap(b) + ' » et « ' + m + ' » finissent pareil : ça rime.' }));
  };
  // le son à chercher : celui qu'on entend au début d'un mot repère
  var REPERES = { ou: 'ours', i: 'île', a: 'avion', u: 'usine', ch: 'chat', s: 'sac', m: 'moto', l: 'lune', f: 'fusée', r: 'robot', v: 'vélo', p: 'pomme' }; F.REPERES = REPERES;
  function wagons(m, k) { return FRAPPES.indexOf(m) >= 0 && M[m].syll.length > 1 && M[m].syll.length <= (k > 3 ? 3 : 2); }
  X.presentF = function (k) {
    var ici, s = jusqua(function () { return un(k < 2 ? ['ou', 'i', 'a', 'ch'] : Object.keys(REPERES)); }, function (s) { ici = F.DESSINES.filter(function (m) { return net(m, s) && m !== REPERES[s] && (k < 1 || M[m].sons[0] !== s || k > 2) && (k < 3 || wagons(m, k)); }); return ici.length; }), p = REPERES[s];
    if (k < 3) { var b = un(ici), f = plusieurs(2, F.DESSINES, function (t) { return t.every(function (x) { return absent(x, s) && loin(x, [b, p]); }); }); return nommer('Écoute le début ' + de(p) + p + '. Dans quel autre mot entends-tu ce son ?', choix(carte(b), f.map(carte), { modele: p, son: s, dit: 'Où entends-tu aussi le son du début ' + de(p) + '« ' + p + ' » ?', vue: vue(p), aide: 'On entend le début ' + de(p) + '« ' + p + ' » dans « ' + b + ' ».' })); }
    var m = un(ici), i = M[m].syll.map(function (y) { return y.some(function (l) { return !l.muet && F.LETTRES[l.cle][0] === s; }); }).indexOf(true);
    return { type: 'touche', bon: i, modele: p, mot: m, son: s, dit: 'Dans quelle syllabe ' + de(m) + '« ' + m + ' » entends-tu le début ' + de(p) + '« ' + p + ' » ?', voix: 'Écoute le début ' + de(p) + p + '. Maintenant, écoute : ' + m + '. Tu entends ce son dans quelle syllabe ' + de(m) + m + ' ? La première, la deuxième' + (M[m].syll.length > 2 ? ', la troisième' : '') + ' ? Touche le wagon.', vue: '<div class="petittrain"><div class="deux">' + image(p) + image(m) + '</div><div class="rails"><i class="loco" aria-hidden="true"></i>' + M[m].syll.map(function (y, j) { return '<button type="button" class="cible wagon" data-k="' + j + '" aria-label="syllabe ' + (j + 1) + '">' + (j + 1) + '</button>'; }).join('') + '</div></div>', aide: '« ' + Cap(m) + ' » : ' + O.syllabes(m).join(' - ') + '. C’est la syllabe ' + (i + 1) + '.', aideVoix: 'Dans ' + m + ', c’est la syllabe ' + (i + 1) + '.' };
  };

  /* ---------- une étape de lecture : cinq exercices, avec les seules lettres déjà vues ---------- */
  function lisibles(n) { return F.DESSINES.filter(function (m) { return M[m].etape <= n; }); }
  function neufs(n) { return F.DESSINES.filter(function (m) { return M[m].etape === n; }); }
  // les lettres de l'étape qu'on entend bien dans ce mot
  function lettresDe(m, n) { return M[m].plat.filter(function (l) { return !l.muet && F.LETTRES[l.cle][1] === n && net(m, F.LETTRES[l.cle][0]); }); }
  function lettresVues(n) { var t = []; Object.keys(F.LETTRES).forEach(function (c) { var e = c.split('=')[0]; if (F.LETTRES[c][1] <= n && F.LETTRES[c][0] && c.indexOf('=') < 0 && !/^(.)\1$/.test(e) && !/[àâêîôû]|.m$/.test(e)) t.push(c); }); return t; }
  function intrus(n, combien, sons) { return jusqua(function () { return mel(lettresVues(n)).slice(0, combien); }, function (t) { return t.every(function (c, i) { var s = F.LETTRES[c][0]; return !sons.some(function (x) { return sonsEgaux(x, s); }) && !/^[aeiouéè]$/.test(c) === !/^[aeiouéè]$/.test(c) && t.slice(0, i).every(function (d) { return F.LETTRES[d][0] !== s; }); }); }); }

  function sons(n) {
    return function (k) {
      if (k < 3) {
        var t = jusqua(function () { return plusieurs(3, lisibles(n).filter(function (m) { return lettresDe(m, n).length; })).map(function (m) { var l = lettresDe(m, n), d = l.filter(function (x) { return x === M[m].plat[0]; })[0]; return [m, d && r(0, 2) ? d : un(l)]; }); }, function (t) {
          return t.every(function (a, i) { return t.every(function (b, j) { return i === j || absent(b[0], F.LETTRES[a[1].cle][0]) && a[1].e !== b[1].e; }); }); }), d = mel([0, 1, 2]);
        return { type: 'relier', gauche: t.map(function (x) { var c = carte(x[0]); c.dit = Cap(x[0]) + '.'; return c; }), droite: d.map(function (i) { return { t: t[i][1].e, cle: t[i][1].cle }; }), bon: [0, 1, 2].map(function (i) { return d.indexOf(i); }), dit: 'Relie chaque dessin aux lettres qu’on entend dans son nom.', voix: [['Relie chaque dessin aux lettres qu’on entend dans son nom.', '']].concat(t.map(function (x, i) { return [Cap(x[0]) + '.', 'g' + i]; })), aide: t.map(function (x) { return '« ' + x[1].e + ' » comme dans « ' + x[0] + ' »'; }).join(', ') + '.', aideVoix: 'On les entend dans ' + t.map(function (x) { return x[0]; }).join(', ') + '.' };
      }
      var m = un(lisibles(n).filter(function (x) { return lettresDe(x, n).length && M[x].plat.length > 2; })), l = un(lettresDe(m, n)), s = F.LETTRES[l.cle][0], f = intrus(n, k > 3 ? 3 : 2, audibles(m)), vu = false;
      return choix(l.e, f, { mot: m, dit: 'Quelles lettres manquent dans ce mot ?', voix: Cap(m) + '. Quelles lettres manquent, pour écrire ' + m + ' ?', vue: vue(m, '<p class="mot atrou">' + M[m].plat.map(function (x) { if (x === l && !vu) { vu = true; return '<i class="trou">?</i>'; } return x.muet ? '<i class="muet">' + x.e + '</i>' : x.e; }).join('') + '</p>'), son: s, aide: 'On écrit « ' + l.e + ' », comme dans « ' + m + ' ».', aideVoix: 'C’est comme ça qu’on écrit ' + m + '.' });
    };
  }
  function syllabes(n) {
    var ok = function (m) { var s = M[m].syll; return s.length > 1 && s[0].length > 1 && s[0].length < 4 && s[0].every(function (l) { return !l.muet && l.cle !== 'e=è'; }); }, bons = lisibles(n).filter(function (m) { return ok(m) && M[m].syll[0].some(function (l) { return F.LETTRES[l.cle][1] === n; }); });
    return function (k) {
      var m = un(bons), t = M[m].syll[0].map(function (l) { return l.e; }), s = syllabeDite(m), son = M[m].syll[0].map(function (l) { return F.LETTRES[l.cle][0]; });
      if (k < 3) {
        var f = plusieurs(2, F.DESSINES, function (x) { return x.every(function (y) { return syllabeDite(y) !== s && y.indexOf(t.join('')) !== 0 && syllabeDite(y).split('.').slice(0, 2).join('.') !== son.slice(0, 2).join('.') && !(sonsEgaux(M[y].sons[0], son[0]) && sonsEgaux(M[y].sons[1], son[1])) && loin(y, [m]); }) && (!k || x.some(function (y) { return M[y].sons[0] === son[0] || M[y].sons[1] === son[1]; })); });
        return nommer('Pousse les lettres pour les coller, et lis. Quel mot commence comme ça ?', choix(carte(m), f.map(carte), { type: 'fondre', tuiles: t, mot: m, dit: 'Colle les lettres, et lis. Quel mot commence comme ça ?', aide: '« ' + t.join('') + ' », c’est le début ' + de(m) + '« ' + m + ' ».', aideVoix: 'C’est le début ' + de(m) + m + '.' }));
      }
      return { type: 'poser', bon: t, tuiles: mel(t.concat(intrus(n, k > 3 ? 3 : 2, son))), mot: m, dit: 'Écris la première syllabe du mot.', voix: Cap(m) + '. Écris la première syllabe ' + de(m) + m + '.', vue: vue(m), aide: '« ' + t.join('') + ' », c’est le début ' + de(m) + '« ' + m + ' ».', aideVoix: 'C’est le début ' + de(m) + m + '.' };
    };
  }
  function proches(m, n, combien) { var l = lisibles(n), p = l.filter(function (x) { return M[x].plat[0].e === M[m].plat[0].e || Math.abs(x.length - m.length) < 2 && M[x].sons.filter(function (s) { return M[m].sons.indexOf(s) >= 0; }).length > 1; }); if (p.length < combien + 2) p = l; return plusieurs(combien, r(0, 1) ? p : l, function (t) { return t.every(function (x) { return loin(x, [m]); }); }); }
  function mots(n) {
    return function (k) {
      var t = neufs(n), m = un(k < 2 ? t.filter(function (x) { return x.length < (n > 3 ? 8 : 6); }) : k > 3 ? t.filter(function (x) { return x.length > (n < 2 ? 3 : 5); }) : t), f = jusqua(function () { try { return proches(m, n, k < 2 ? 2 : 3); } catch (e) { return null; } }, Boolean);
      if (k % 2) return choix(lu(m), f.map(lu), { mot: m, dit: 'Lis les mots. Lequel va avec le dessin ?', voix: 'Lis les mots. Lequel va avec le dessin ?', vue: vue(m), aide: 'C’est le mot « ' + m + ' ».' });
      return choix(carte(m), f.map(carte), { mot: m, dit: 'Lis le mot, et trouve son dessin.', vue: '<p class="mot">' + F.ecrit(m) + '</p>', aide: 'Il est écrit « ' + m + ' ».' });
    };
  }
  function ecrire(n) {
    return function (k) {
      var ok = function (m) { return M[m].plat.filter(function (l) { return !l.muet; }).length; }, t = neufs(n).filter(function (m) { return ok(m) > 1 && ok(m) < 7; }).sort(function (a, b) { return ok(a) - ok(b); }), g = Math.ceil(t.length * 0.4), m = un(k < 2 ? t.slice(0, g) : k < 4 ? t : t.slice(-g)), b = M[m].plat.filter(function (l) { return !l.muet; }).map(function (l) { return l.e; }), muet = M[m].plat.some(function (l) { return l.muet; });
      return { type: 'poser', bon: b, tuiles: mel(b.concat(intrus(n, [1, 1, 2, 2, 3][k], audibles(m)))), cases: M[m].plat.map(function (l) { return l.muet ? l.e : '?'; }), mot: m, dit: 'Écris le mot avec les lettres.', voix: 'Écris le mot : ' + m + '.', vue: vue(m), aide: 'On écrit « ' + m + ' ».' + (muet ? ' La lettre grise ne s’entend pas.' : ''), aideVoix: Cap(m) + '.' + (muet ? ' Les lettres grises ne s’entendent pas.' : '') };
    };
  }
  /* des phrases à lire, avec leur dessin : qui est là, sur quoi, sous quoi. Pour chaque décor : [de quoi il est fait, où l'on se pose dessus, où l'on se glisse dessous] */
  var ACTEURS = ['mamie', 'lama', 'rat', 'chat', 'loup', 'poule', 'souris', 'robot', 'pirate', 'papi', 'renard', 'lion', 'mouton', 'dragon', 'tigre', 'canard', 'crabe', 'lapin', 'perroquet', 'papillon', 'chevalier', 'sorcière', 'hibou', 'girafe', 'pigeon', 'escargot', 'ours', 'âne'];
  var DECORS = { table: [44, 63, 100], lit: [44, 76, 0], parapluie: [14, 0, 98], tapis: [58, 88, 0], moto: [44, 69, 0], vache: [44, 58, 0], pont: [42, 70, 108], voiture: [44, 60, 0], chaise: [44, 80, 0], champignon: [40, 50, 112], maison: [44, 47, 0], éléphant: [44, 57, 0], nuage: [30, 34, 110] };
  function pose(m, x, y, c) { var v = IM[m][0]; return '<svg x="' + x + '" y="' + y + '" width="' + c + '" height="' + c + '" viewBox="' + v + '">' + IM[m][1] + '</svg>'; }
  function scene(a, ou, b) { var d = DECORS[b], bas = '<path d="M4 140h132" stroke="#b9c6da" stroke-width="3"/>'; return '<svg viewBox="0 0 140 146" aria-hidden="true" class="dessin">' + bas + (ou === 'sur' ? pose(b, 22, d[0], 96) + pose(a, 44, d[1] - 36, 52) : pose(b, 12, b === 'table' || b === 'pont' ? 20 : 0, 116) + pose(a, 47, d[2] - 22, 46)) + '</svg>'; }
  function duo(a, b) { return '<svg viewBox="0 0 140 80" aria-hidden="true" class="dessin">' + pose(a, 0, 8, 66) + pose(b, 72, 8, 66) + '</svg>'; }
  O.scene = scene;
  O.fr = { image: image, carte: carte, Cap: Cap, insec: insec, le: le, vue: vue, pose: pose, scene: scene, ACTEURS: ACTEURS, DECORS: DECORS };      // pour exos-fr-ce1.js
  function phrases(n) {
    var A = ACTEURS.filter(function (m) { return M[m].etape <= n && (n > 4 || F.article(m) !== 'l’'); }), D = Object.keys(DECORS).filter(function (m) { return M[m].etape <= n && (n > 4 || F.article(m) !== 'l’'); });
    function dire(x) { return x[1] === 'et' ? Cap(F.un(x[0])) + ' et ' + F.un(x[2]) + '.' : Cap(le(x[0])) + ' est ' + x[1] + ' ' + le(x[2]) + '.'; }
    function voir(x) { return { v: x[1] === 'et' ? duo(x[0], x[2]) : scene(x[0], x[1], x[2]), n: dire(x) }; }
    return function (k) {
      var t; if (k < 1) { var q = plusieurs(4, A); t = [[q[0], 'et', q[1]], [q[0], 'et', q[2]], [q[3], 'et', q[1]]]; }
      else { var ou = r(0, 1) ? 'sur' : 'sous', b = jusqua(function () { return un(D); }, function (x) { return DECORS[x][ou === 'sur' ? 1 : 2] && (M[x].etape === n || r(0, 2) || n === 5); }), a = plusieurs(2, A, function (y) { return y.every(function (z) { return loin(z, [b]); }); }), deux = DECORS[b][1] && DECORS[b][2], c = un(D.filter(function (x) { return loin(x, [b].concat(a)) && DECORS[x][ou === 'sur' ? 1 : 2]; })); t = [[a[0], ou, b], [a[1], ou, b], deux ? [a[0], ou === 'sur' ? 'sous' : 'sur', b] : [a[0], ou, c]]; }
      var p = dire(t[0]);
      if (k === 2 || k === 4) return choix({ v: '<span class="phraselue">' + F.phraseEcrite(p) + '</span>', n: p }, t.slice(1).map(function (x) { return { v: '<span class="phraselue">' + F.phraseEcrite(dire(x)) + '</span>', n: dire(x) }; }), { classe: 'enphrases', dit: 'Lis les phrases. Laquelle dit ce qu’on voit ?', vue: '<div class="gros">' + voir(t[0]).v + '</div>', aide: '« ' + p + ' »' });
      return choix(voir(t[0]), t.slice(1).map(voir), { phrase: p, dit: 'Lis la phrase, et trouve son dessin.', vue: '<p class="phraselue grande">' + F.phraseEcrite(p) + '</p>', aide: 'Il est écrit : « ' + p + ' »' });
    };
  }
  [1, 2, 3, 4, 5].forEach(function (n) { X['sons' + n + 'F'] = sons(n); X['fondre' + n + 'F'] = syllabes(n); X['mots' + n + 'F'] = mots(n); X['ecrire' + n + 'F'] = ecrire(n); if (n > 1) X['phrases' + n + 'F'] = phrases(n); });

  // les petits mots qu'on reconnait d'un coup d'œil, toujours dits dans un bout de phrase
  var PETITS = { un: 'un chat', est: 'le chat est noir', et: 'le rat et le chat', les: 'les poules', des: 'des poules', dans: 'dans la soupe', elle: 'elle rit', avec: 'avec mamie' }; F.PETITS = PETITS;
  X.outilsF = function (k) {
    var t = Object.keys(PETITS), m = un(k === 4 ? ['dans', 'elle', 'avec'] : t), l = m.split('');
    if (k < 3) { var f = k < 2 ? mel(t.filter(function (x) { return x !== m; })).slice(0, 2) : { un: ['une', 'en', 'on'], est: ['et', 'les', 'es'], et: ['est', 'elle', 'te'], les: ['des', 'le', 'est'], des: ['les', 'de', 'dés'], dans: ['des', 'danse', 'dents'], elle: ['le', 'les', 'et'], avec: ['vache', 'avez', 'avion'] }[m]; return choix(m, f, { mot: m, dit: 'Écoute, et touche le bon mot.', voix: 'Touche le mot : ' + m + '. Comme dans : ' + PETITS[m] + '.', secours: 'Touche le mot « ' + m + ' ».', aide: '« ' + Cap(m) + ' », comme dans « ' + PETITS[m] + ' ».' }); }
    var plus = jusqua(function () { return mel('aeiouslrmndtv'.split('')).slice(0, k - 1); }, function (p) { return p.every(function (x) { return l.indexOf(x) < 0; }); });
    return { type: 'poser', bon: l, tuiles: mel(l.concat(plus)), mot: m, dit: 'Écoute, et écris le mot.', voix: 'Écris le mot : ' + m + '. Comme dans : ' + PETITS[m] + '.', secours: 'Écris le mot « ' + m + ' ».', vue: '<p class="phraselue grande">' + PETITS[m].split(' ').map(function (x) { return x === m ? '<i class="trou">?</i>' : F.ecrit(x); }).join(' ') + '</p>', aide: 'On écrit « ' + m + ' », comme dans « ' + PETITS[m] + ' ».' };
  };

  /* ---------- la phrase ---------- */
  function couper(p) { return p.replace(/ ([?!])/g, '\u00a0$1').split(' '); }
  X.ordrephraseF = function (k) { var p = un(F.PHRASES[k]), b = couper(p); return { type: 'poser', phrase: true, bon: b, tuiles: jusqua(function () { return mel(b); }, function (t) { return t.join() !== b.join(); }), dit: 'Remets les mots dans l’ordre pour faire une phrase.', aide: '« ' + p + ' »' }; };
  function boutons(t, plus) { return '<div class="motsatoucher' + (plus || '') + '">' + t.map(function (x, i) { return '<button type="button" class="cible" data-k="' + i + '">' + x + '</button>'; }).join('') + '</div>'; }
  X.pointF = function (k) {
    if (k > 2) { var m = un(F.MAJUSCULES.filter(function (x) { return k < 4 ? !x[1] : x[1]; })), t = m[0].replace('.', '').split(' '); t[t.length - 1] += '.'; return { type: 'touche', bon: m[1], dit: 'Quel mot a besoin d’une majuscule ?', vue: boutons(t), aide: m[1] ? '« ' + Cap(t[m[1]].replace('.', '')) + ' » est le nom de quelqu’un : il prend une majuscule.' : 'Une phrase commence par une majuscule : « ' + Cap(t[0]) + ' ».' }; }
    var p = un(F.COLLEES.filter(function (x) { return (x.join(' ').split(' ').length < 8) === (k < 2); })), a = p[0].split(' '), b = p[1].split(' '); b[0] = /^(Lili|Malo|Nino)$/.test(b[0]) ? b[0] : b[0].charAt(0).toLowerCase() + b[0].slice(1); var tout = a.concat(b);
    return { type: 'touche', bon: a.length - 1, phrases: p, dit: 'Il y a deux phrases. Touche l’endroit où il manque un point.', vue: '<div class="collees">' + tout.map(function (x, i) { return '<span>' + x + '</span>' + (i < tout.length - 1 ? '<button type="button" class="cible" data-k="' + i + '" aria-label="après ' + x + '"><i></i></button>' : '.'); }).join('') + '</div>', aide: '« ' + p[0] + '. ' + p[1] + '. » Un point, puis une majuscule.', aideVoix: p[0] + '. ' + p[1] + '. Un point, puis une majuscule.' };
  };
  var BULLE = { '.': ['Elle raconte.', '#5a9be0'], '?': ['Elle demande.', '#3fa66a'], '!': ['Elle donne un ordre.', '#e2543b'] };
  function signe(s) { return { v: '<span class="signe" style="--s:' + BULLE[s][1] + '">' + s + '</span><b>' + BULLE[s][0] + '</b>', n: s + ' ' + BULLE[s][0], s: s }; }
  X.typesF = function (k) {
    var L = { '.': F.RACONTE, '?': F.DEMANDE, '!': F.ORDONNE }, s = un(k < 2 ? ['.', '?'] : ['.', '?', '!']), p = un(L[s]), q = choix(signe(s), Object.keys(L).filter(function (x) { return x !== s && (k > 1 || x !== '!'); }).map(signe), { classe: 'signes', signe: s, phrase: p, dit: 'Quel signe va au bout de la phrase ?', vue: '<p class="phraselue grande">' + p + '\u00a0<i class="trou"></i></p>', aide: '« ' + p + (s === '.' ? '' : ' ') + s + ' » ' + { '.': 'La phrase raconte.', '?': 'La phrase demande quelque chose.', '!': 'La phrase dit ce qu’il faut faire.' }[s] });
    q.voix = p + (s === '?' ? ' ?' : '.') + ' Est-ce que cette phrase raconte, ou est-ce qu’elle demande quelque chose' + (k > 1 ? ', ou est-ce qu’elle donne un ordre' : '') + ' ?'; return q;
  };
  X.verbeF = function (k) { var g = un(k < 2 ? F.GROUPES.slice(0, 5) : F.GROUPES), t = g[0].join(' ').split(' '), i = t.map(function (x) { return x.replace(/[.,]/g, ''); }).indexOf(g[2]), p = g[0].join(' '); return { type: 'touche', bon: i, phrase: p, dit: 'Touche le verbe : le mot qui dit ce qu’on fait.', voix: p + ' Touche le verbe : le mot qui dit ce qu’on fait.', vue: boutons(t), aide: 'Le verbe, c’est « ' + g[2] + ' ».' }; };
  X.sujetF = function (k) { var g = un(k < 2 ? F.GROUPES.slice(0, 5) : k < 3 ? F.GROUPES : F.GROUPES.slice(5)), v = g[0].slice(g[0].map(function (x) { return x.replace(/[.,]/g, ''); }).indexOf(g[2])).join(' ').replace('.', ''), p = g[0].join(' '), s = g[0][g[1]]; return { type: 'touche', bon: g[1], phrase: p, dit: 'Qui est-ce qui ' + v + ' ? Touche le sujet.', voix: p + ' Qui est-ce qui ' + v + ' ? Touche le sujet.', vue: boutons(g[0], ' groupes'), aide: 'C’est ' + (s === 'Malo' ? s : s.charAt(0).toLowerCase() + s.slice(1)) + ' qui ' + v + ' : c’est le sujet.' }; };
  X.pronomF = function (k) { var x = un(F.PRONOMS.filter(function (y) { return k < 2 ? !/s$/.test(y[2]) : k < 4 ? /s$/.test(y[2]) || r(0, 2) === 0 : / et /.test(y[0]) || /s$/.test(y[2]); })), f = k < 2 ? ['il', 'elle'] : ['il', 'elle', 'ils', 'elles']; return choix(x[2], f.filter(function (y) { return y !== x[2]; }), { phrase: x, dit: 'Par quel petit mot peut-on remplacer « ' + x[0] + ' » ?', voix: x[0] + ' ' + x[1] + ' Par quel petit mot peut-on remplacer : ' + x[0] + ' ?', vue: '<p class="phraselue grande"><mark>' + x[0] + '</mark> ' + x[1] + '<br><i class="trou">?</i> ' + x[1] + '</p>', aide: '« ' + Cap(x[2]) + ' ' + x[1] + ' »' + (/s$/.test(x[2]) ? ' Ils sont plusieurs : on met un s.' : '') }); };

  /* ---------- les accords ---------- */
  function lot(m, n) { return '<div class="lot">' + serie(n, function () { return image(m); }).join('') + '</div>'; }
  function depart(bon, mots) { return jusqua(function () { return mots.map(function (f) { return r(0, f.length - 1); }); }, function (d) { return d.join() !== bon.join(); }); }
  function accorder(mots, bon, plus) { plus.type = 'accorder'; plus.mots = mots; plus.bon = bon; plus.depart = depart(bon, mots); return plus; }
  X.nombreF = function (k) {
    var P = Object.keys(F.PLURIELS), m = un(P.filter(function (x) { return k > 3 ? /eau$/.test(x) : !/eau$/.test(x) && (k > 1 || F.article(x) !== 'l’'); })), n = r(0, 1), f = M[m].g === 'f', d = un(k < 2 ? [[f ? 'la' : 'le', 'les']] : [[f ? 'une' : 'un', 'des'], [f ? 'ma' : 'mon', 'mes'], [f ? 'sa' : 'son', 'ses']]); if (m === 'étoile' && d[0].length < 4 && /a$/.test(d[0])) d = ['une', 'des'];
    return accorder([d, [m, F.PLURIELS[m]]], [n, n], { mot: m, combien: n ? 3 : 1, dit: (n ? 'Il y en a plusieurs.' : f ? 'Il y en a une seule.' : 'Il y en a un seul.') + ' Touche les mots pour les changer.', vue: lot(m, n ? 3 : 1), piste: 'Le petit mot et le nom doivent dire la même chose : un seul, ou plusieurs.', aide: '« ' + Cap(d[n]) + ' ' + (n ? F.PLURIELS[m] : m) + ' ». ' + (n ? 'Plusieurs : on ajoute un ' + (/x$/.test(F.PLURIELS[m]) ? 'x' : 's') + '. Il ne s’entend pas.' : (f ? 'Une seule' : 'Un seul') + ' : pas de ' + (k > 3 ? 'x' : 's') + '.') });
  };
  X.genreF = function (k) { var t = jusqua(function () { return plusieurs(k < 2 ? 4 : 5, F.DESSINES.filter(function (x) { return k < 2 ? F.article(x) !== 'l’' && x.length < 7 : k > 2 || F.article(x) !== 'l’'; })); }, function (t) { var n = t.filter(function (x) { return M[x].g === 'f'; }).length; return n > 1 && n < t.length - 1; }), b = k < 2 ? ['le', 'la'] : ['un', 'une']; return { type: 'ranger', boites: b, items: t.map(function (x) { return { v: image(x), t: x, dit: Cap(x) + '.', b: M[x].g === 'f' ? 1 : 0 }; }), dit: b[0] === 'le' ? 'On dit « le » ou « la » ? Range chaque mot.' : 'On dit « un » ou « une » ? Range chaque mot.', voix: (b[0] === 'le' ? 'On dit le, ou la ? ' : 'On dit un, ou une ? ') + 'Range chaque mot. ' + Cap(t[0]) + '.', aide: Cap(t.map(function (x) { return b[M[x].g === 'f' ? 1 : 0] + ' ' + x; }).join(', ')) + '.' }; };
  X.accordF = function (k) {
    var P = Object.keys(F.PLURIELS).filter(function (x) { return F.article(x) !== 'l’' && !/eau$/.test(x); }), m = un(P), a = un(k < 3 ? ['vert', 'noir', 'rond'] : Object.keys(F.ADJECTIFS)), A = F.ADJECTIFS[a], n = r(0, 1), g = M[m].g === 'f' ? 1 : 0, avant = a === 'petit' || a === 'grand', d = [g ? 'la' : 'le', 'les'], N = [m, F.PLURIELS[m]], mots, bon;
    if (k < 2) { mots = [[d[n]], [N[n]], [A[g], A[g + 2]]]; bon = [0, 0, n]; } else { mots = [[d[n]], [N[n]], A.slice()]; bon = [0, 0, g + 2 * n]; } if (k > 3) { mots[1] = N; bon[1] = n; } if (avant) { mots = [mots[0], mots[2], mots[1]]; bon = [bon[0], bon[2], bon[1]]; }
    var p = mots.map(function (f, i) { return f[bon[i]]; }).join(' '); return accorder(mots, bon, { mot: m, dit: 'Change les mots pour que tout aille ensemble.', voix: 'Change les mots pour que tout aille ensemble : ' + p + '.', piste: 'Regarde le petit mot « ' + d[n] + ' » : ' + (n ? 'il y en a plusieurs.' : 'il y en a un seul.') + (k > 1 ? ' Et dit-on « un ' + m + ' » ou « une ' + m + ' » ?' : ''), aide: '« ' + Cap(p) + ' » : tout le groupe s’accorde.' });
  };
  X.verbeplurielF = function (k) {
    var m = un(['chat', 'lapin', 'poule', 'lion', 'lama', 'canard', 'dragon', 'mouton', 'robot', 'tortue']), v = un(k < 2 ? F.VERBES.slice(0, 4) : F.VERBES), n = r(0, 1), f = M[m].g === 'f', d = [f ? 'La' : 'Le', 'Les'], N = [m, F.PLURIELS[m]], mots = k < 2 ? [[d[n]], [N[n]], v] : k < 4 ? [d, N, v] : [f ? ['Elle', 'Elles'] : ['Il', 'Ils'], v], bon = k < 2 ? [0, 0, n] : k < 4 ? [n, n, n] : [n, n], p = mots.map(function (x, i) { return x[bon[i]]; }).join(' ');
    return accorder(mots, bon, { mot: m, combien: n ? 3 : 1, verbe: v, dit: 'Change les mots pour qu’ils aillent avec le dessin.', voix: 'Regarde bien combien il y en a. Change les mots pour qu’ils aillent avec le dessin.', vue: lot(m, n ? 3 : 1), piste: n ? 'Il y en a plusieurs : le verbe finit par « ent », et cela ne s’entend pas toujours.' : 'Il y en a ' + (f ? 'une seule' : 'un seul') + ' : pas de « ent » à la fin du verbe.', aide: '« ' + p + '. » ' + (n ? 'Plusieurs : le verbe finit par « ent ».' : (f ? 'Une seule' : 'Un seul') + ' : pas de « ent ».'), aideVoix: p + '.' + (n ? ' Il y en a plusieurs : la fin du verbe change.' : ' Il y en a ' + (f ? 'une seule.' : 'un seul.')) });
  };
  X.etreF = function (k) { var x = un(F.ETRE.filter(function (y, i) { return (k < 1 ? i < 4 : k < 2 ? i > 6 && i < 10 : true); })), f = x[3].split(' '); if (k > 2) f = mel(['suis', 'es', 'est', 'sommes', 'êtes', 'sont', 'ai', 'as', 'a', 'avons', 'avez', 'ont'].filter(function (y) { return y !== x[1] && f.indexOf(y) < 0 && !(x[0] === 'J’'); })).slice(0, 1).concat(f); var p = x[0] + (x[0] === 'J’' ? '' : ' ') + x[1] + ' ' + x[2]; return choix(x[1], f, { phrase: x, dit: 'Quel mot va dans la phrase ?', voix: 'Quel mot va dans la phrase ?', vue: '<p class="phraselue grande">' + x[0] + (x[0] === 'J’' ? '' : ' ') + '<i class="trou">?</i> ' + x[2] + '</p>', aide: '« ' + p + ' » C’est le verbe ' + (F.ETRE.indexOf(x) < 7 ? 'être' : 'avoir') + '.' }); };

  /* ---------- les mots et leur sens ---------- */
  X.categoriesF = function (k) { var C = F.CATEGORIES, b = mel(Object.keys(C)).slice(0, k < 2 ? 2 : 3), n = k < 2 ? 4 : k < 4 ? 5 : 6, t = jusqua(function () { return mel([].concat.apply([], b.map(function (c, j) { return mel(C[c]).slice(0, 3).map(function (m) { return [m, j]; }); }))).slice(0, n); }, function (t) { return b.every(function (c, j) { return t.some(function (x) { return x[1] === j; }); }); }); return { type: 'ranger', boites: b, items: t.map(function (x) { return { v: image(x[0]), t: x[0], dit: Cap(x[0]) + '.', b: x[1] }; }), dit: 'Range chaque mot avec sa famille d’idées.', voix: 'Range chaque mot : ' + b.join(', ') + '. ' + Cap(t[0][0]) + '.', aide: b.map(function (c, j) { return c + ' : ' + t.filter(function (x) { return x[1] === j; }).map(function (x) { return x[0]; }).join(', ') + '.'; }).join(' ') }; };
  X.contrairesF = function (k) { var t = mel(k < 2 ? F.CONTRAIRES.slice(0, 8) : F.CONTRAIRES).slice(0, k < 2 ? 3 : 4).map(function (x) { return r(0, 1) ? x : [x[1], x[0]]; }), d = mel(serie(t.length, function (i) { return i; })); return { type: 'relier', classe: 'enmots', gauche: t.map(function (x) { return { t: x[0], dit: x[0] }; }), droite: d.map(function (i) { return { t: t[i][1], dit: t[i][1] }; }), bon: t.map(function (x, i) { return d.indexOf(i); }), dit: 'Relie chaque mot à son contraire.', aide: Cap(t.map(function (x) { return x[0] + ' et ' + x[1]; }).join(', ')) + '.' }; };
  X.voisinsF = function (k) { var x = un(F.VOISINS); return choix(x[1], x.slice(2), { mot: x[0], vue: '<p class="mot">' + x[0] + '</p>', dit: 'Quel mot veut dire presque la même chose que « ' + x[0] + ' » ?', aide: '« ' + Cap(x[0]) + ' » et « ' + x[1] + ' » veulent dire presque la même chose.' }); };
  X.famillesF = function (k) {
    if (k > 2) { var t = jusqua(function () { return mel(F.FAMILLES).slice(0, 3); }, function (t) { return t.every(function (x, i) { return t.slice(0, i).every(function (y) { return y[0].slice(0, 3) !== x[0].slice(0, 3); }); }); }), d = mel([0, 1, 2]); return { type: 'relier', classe: 'enmots', gauche: t.map(function (x) { return { t: x[0], dit: x[0] }; }), droite: d.map(function (i) { return { t: t[i][1], dit: t[i][1] }; }), bon: [0, 1, 2].map(function (i) { return d.indexOf(i); }), dit: 'Relie les mots de la même famille.', aide: Cap(t.map(function (x) { return x[0] + ' et ' + x[1]; }).join(', ')) + '.' }; }
    var x = un(F.FAMILLES); return choix(x[1], x.slice(2), { mot: x[0], vue: '<p class="mot">' + x[0] + '</p>', dit: 'Quel mot est de la même famille que « ' + x[0] + ' » ?', aide: '« ' + Cap(x[1]) + ' » vient de « ' + x[0] + ' ». Les autres se ressemblent seulement.' });
  };
  X.muettesF = function (k) {
    var x = un(F.MUETTES.slice(0, k < 2 ? 8 : F.MUETTES.length)), l = x[0].slice(-1), f = mel('tdspg'.split('').filter(function (y) { return y !== l; })).slice(0, k < 3 ? 2 : 3); return choix(l, f, { paire: x, dit: 'Quelle lettre se cache à la fin ? L’autre mot la fait entendre.', voix: Cap(x[0]) + ', ' + x[1] + '. Quelle lettre se cache à la fin de ' + x[0] + ' ?', vue: '<div class="gros">' + (IM[x[0]] ? image(x[0]) : '') + '<p class="mot atrou">' + x[0].slice(0, -1) + '<i class="trou">?</i></p><p class="mot famille">' + x[1] + '</p></div>', aide: 'On entend la lettre cachée dans « ' + x[1] + ' » : on écrit « ' + x[0] + ' ».' });
  };

  /* ---------- comprendre ---------- */
  X.consigneF = function (k) {
    var t = plusieurs(6, F.DESSINES.filter(function (m) { return m.length < 9; })), i, b, p; if (k === 0) { i = r(0, 5); p = 'Touche ' + le(t[i]) + '.'; b = i; }
    else if (k === 1) { i = r(0, 2); b = i + 3; p = 'Touche le dessin sous ' + le(t[i]) + '.'; } else if (k === 3) { i = r(0, 1) * 3; b = i + 1; p = 'Touche le dessin entre ' + le(t[i]) + ' et ' + le(t[i + 2]) + '.'; }
    else { var g = r(0, 1); i = r(0, 1) * 3 + r(0, 1) + g; b = i + (g ? -1 : 1); p = (k > 3 ? 'Ne touche pas ' + le(t[i]) + ' : touche' : 'Touche') + ' le dessin à ' + (g ? 'gauche' : 'droite') + ' ' + du(t[i]) + '.'; }
    return { type: 'touche', bon: b, consigne: p, mots: t, dit: 'Lis la consigne, et fais ce qu’elle dit.', vue: '<div class="lire"><p class="phraselue grande">' + insec(p) + '</p><div class="etagere">' + t.map(function (m, j) { return '<button type="button" class="cible" data-k="' + j + '" aria-label="' + m + '">' + image(m) + '</button>'; }).join('') + '</div></div>', aide: '« ' + p + ' » C’est ' + le(t[b]) + '.' };
  };
  function texte(x, marque) { return '<div class="texte">' + x.t.map(function (p, i) { p = insec(p); return '<p>' + (marque && i === marque[1] ? p.replace(new RegExp('(^|\\s)(' + marque[0] + ')(?=\\s)', 'i'), '$1<mark>$2</mark>') : p) + '</p>'; }).join('') + '</div>'; }
  function lireTexte(quoi) { return function (k) { var x = un(F.TEXTES), q = x[quoi]; return choix(q[1], q.slice(2), { classe: 'avectexte', histoire: x, dit: q[0], voix: 'Lis l’histoire. Puis réponds : ' + q[0], vue: texte(x), aide: (quoi === 'q' ? 'C’est écrit dans l’histoire : ' : 'Ce n’est pas écrit, mais on le devine : ') + '« ' + q[1].replace(/\.$/, '') + ' ».' }); }; }
  X.texteF = lireTexte('q'); X.devinerF = lireTexte('d');
  X.quiF = function (k) { var x = un(F.TEXTES), p = x.p; return choix(p[2], p.slice(3), { classe: 'avectexte', histoire: x, dit: 'Dans l’histoire, qui est « ' + p[0] + ' » ?', voix: 'Lis l’histoire. Dans la phrase en jaune, qui est « ' + p[0] + ' » ?', vue: texte(x, p), aide: '« ' + Cap(p[0]) + ' », c’est ' + p[2] + '.' }); };
  X.chronoF = function (k) { var h = un(F.HISTOIRES).slice(0, k < 2 ? 3 : 4), o = jusqua(function () { return mel(serie(h.length, function (i) { return i; })); }, function (t) { return t.some(function (x, i) { return x !== i; }); }); return { type: 'ordre', haut: true, classe: 'histoire', items: o.map(function (i) { return { t: h[i] }; }), bon: h.map(function (p, i) { return o.indexOf(i); }), dit: 'Remets l’histoire dans l’ordre.', aide: h.join(' ') }; };
  X.devinetteF = function (k) { var x = un(F.DEVINETTES.slice(k < 2 ? 0 : 3, k < 2 ? 6 : 12)); return choix(carte(x[1]), x.slice(2).map(carte), { mot: x[1], dit: 'Lis la devinette. Qui suis-je ?', vue: '<div class="texte">' + x[0].split(/(?<=[.!]) /).map(function (p) { return '<p>' + p + '</p>'; }).join('') + '</div>', aide: 'C’est ' + le(x[1]) + '.' }); };

  /* ---------- la vignette de chaque ligne, dans le cahier ---------- */
  function lettres(t) { return '<span class="tuiles">' + t.split(' ').map(function (x) { return '<b>' + x + '</b>'; }).join('') + '</span>'; }
  function phrase(t) { return '<span class="phrasette">' + t + '</span>'; }
  var S = ['', 'a l ch', 'p ou t', 'on oi c', 'in eau gn', 'ph ç h'], Y = ['', 'l u', 'm o', 'p an', 'b eau', 'ph a'], W = ['', 'lune', 'loup', 'lion', 'fleur', 'nuage'], V = ['', 'mur', 'vélo', 'jupe', 'nez', 'phare'], Z = ['', '', ['rat', 'sous', 'table'], ['dragon', 'sur', 'pont'], ['lapin', 'sur', 'voiture'], ['hibou', 'sous', 'parapluie']];
  var vi = O.vignettes = { syllabesF: image('tambour'), debutF: image('moto') + image('mouton'), rimesF: image('chat') + image('rat'), presentF: image('ours') + image('loup'), outilsF: lettres('un les est'), ordrephraseF: phrase('dort. | Le | chat'), pointF: phrase('Le chat dort<mark>.</mark>'), typesF: lettres('. ? !'), verbeF: phrase('Le chat <mark>dort</mark>.'), sujetF: phrase('<mark>Le chat</mark> dort.'), pronomF: lettres('il elle'), nombreF: image('chat') + image('chat'), genreF: lettres('le la'), accordF: phrase('des chats <mark>noirs</mark>'), verbeplurielF: phrase('ils dans<mark>ent</mark>'), etreF: phrase('je <mark>suis</mark>'), categoriesF: image('lion') + image('robe'), contrairesF: image('éléphant') + image('fourmi'), voisinsF: phrase('content, heureux'), famillesF: phrase('<mark>dent</mark>iste'), muettesF: phrase('cha<mark>t</mark>'), consigneF: image('main'), texteF: image('livre'), devinerF: image('pirate'), quiF: phrase('<mark>il</mark> ?'), chronoF: lettres('1 2 3'), devinetteF: image('coffre') };
  [1, 2, 3, 4, 5].forEach(function (n) { vi['sons' + n + 'F'] = lettres(S[n]); vi['fondre' + n + 'F'] = '<span class="tuiles colle">' + Y[n].split(' ').map(function (x) { return '<b>' + x + '</b>'; }).join('') + '</span>'; vi['mots' + n + 'F'] = image(W[n]) + phrase(F.ecrit(W[n])); vi['ecrire' + n + 'F'] = image('chat'); vi['ecrire' + n + 'F'] = image(V[n]) + lettres(M[V[n]].plat.filter(function (l) { return !l.muet; }).map(function (l) { return l.e; }).join(' ')); if (Z[n]) vi['phrases' + n + 'F'] = scene(Z[n][0], Z[n][1], Z[n][2]); });
})(typeof window === 'undefined' ? global : window);
