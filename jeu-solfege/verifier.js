// node verifier.js : relit la théorie du jeu sans l'ouvrir. Place de chaque note sur la portée, fréquences,
// durées, mesures à quatre temps, exercices tirés au sort. Sort avec le code 1 si un point ne passe pas.
'use strict';
var S = require('./grands.js');
var soucis = 0;
function dit(ok, texte) { if (!ok) soucis++; console.log((ok ? '  ok    ' : '  ECHEC ') + texte); }
function hasard(graine) { var s = graine; return function () { s = (s * 1664525 + 1013904223) % 4294967296; return s / 4294967296; }; }

console.log('Les notes sur la portée (clé de sol)');
// La référence est écrite à la main, indépendamment du calcul de donnees.js : place (0 = 1re ligne) et fréquence au centième.
var REF = { 'do': [-2, 261.63], 'ré': [-1, 293.66], 'mi': [0, 329.63], 'fa': [1, 349.23], 'sol': [2, 392.00], 'la': [3, 440.00], 'si': [4, 493.88],
  'do2': [5, 523.25], 'ré2': [6, 587.33], 'mi2': [7, 659.26], 'fa2': [8, 698.46] };
dit(S.NOTES.length === Object.keys(REF).length, S.NOTES.length + ' notes, du do grave au fa de la cinquième ligne');
S.NOTES.forEach(function (n) {
  var r = REF[n.id], f = S.freq(n.midi);
  dit(!!r && n.pos === r[0] && Math.abs(f - r[1]) < 0.006, n.long + ' : ' + S.lieu(n.pos).texte + ' (place ' + n.pos + '), ' + f.toFixed(2) + ' Hz');
});
dit(S.freq(S.PAR_ID.la.midi) === 440, 'le la du deuxième interligne fait exactement 440 Hz');
dit(Math.abs(S.freq(S.PAR_ID.do2.midi) / S.freq(S.PAR_ID.do.midi) - 2) < 1e-12, 'le do aigu vibre deux fois plus vite que le do grave (une octave)');
var lignes = S.NOTES.filter(function (n) { return n.pos >= 0 && n.pos % 2 === 0; }).map(function (n) { return n.nom; }).join(' ');
var inter = S.NOTES.filter(function (n) { return n.pos > 0 && n.pos % 2 === 1; }).map(function (n) { return n.nom; }).join(' ');
dit(lignes === 'mi sol si ré fa', 'sur les lignes, de bas en haut : ' + lignes);
dit(inter === 'fa la do mi', 'dans les interlignes, de bas en haut : ' + inter);
dit(S.lieu(S.PAR_ID.sol.pos).genre === 'ligne' && S.lieu(S.PAR_ID.sol.pos).n === 2, 'le sol est sur la deuxième ligne, celle de la clé de sol');
var croissant = S.NOTES.every(function (n, i) { return !i || (n.pos === S.NOTES[i - 1].pos + 1 && n.midi > S.NOTES[i - 1].midi); });
dit(croissant, 'chaque note est un cran plus haut que la précédente, sur la portée comme à l’oreille');
var demis = S.NOTES.slice(1, 8).map(function (n, i) { return n.midi - S.NOTES[i].midi; }).join(' ');
dit(demis === '2 2 1 2 2 2 1', 'gamme de do majeur : tons et demi-tons ' + demis + ' (demi-tons entre mi-fa et si-do)');
S.NOTES.forEach(function (n) {
  var l = S.lieu(n.pos), a = S.ASTUCES[n.id] || '', mot = l.genre === 'ligne' ? S.ordinal(l.n, true) + ' ligne' : l.genre === 'interligne' ? S.ordinal(l.n) + ' interligne' : l.genre === 'sous' ? 'sous la première ligne' : 'sous la portée';
  dit(a.indexOf('<b>' + n.nom + '</b>') >= 0 && a.indexOf(mot) >= 0, 'astuce du ' + n.long + ' : nomme la note et dit « ' + mot + ' »');
});
dit(Object.keys(S.COULEURS).join(' ') === 'do ré mi', 'les trois oiseaux de couleur des 4 ans sont do, ré et mi');

console.log('Les durées (la noire vaut un temps)');
var DUREES = { ronde: 4, blanche: 2, noire: 1, croche: 0.5, croches: 1, soupir: 1, demipause: 2, pause: 4 };
Object.keys(DUREES).forEach(function (k) {
  var f = S.FIGURES[k], t = DUREES[k], mot = t === 0.5 ? 'un demi-temps' : t + ' temps';
  dit(!!f && f.temps === t && f.regle.indexOf('<b>' + mot + '</b>') >= 0, f.une + ' : ' + mot + (f.silence ? ' de silence' : '') + ', et la règle affichée le dit');
});
dit(Object.keys(S.FIGURES).length === Object.keys(DUREES).length, 'aucune autre figure que celles vérifiées');
dit(S.FIGURES.ronde.temps === 2 * S.FIGURES.blanche.temps && S.FIGURES.blanche.temps === 2 * S.FIGURES.noire.temps && S.FIGURES.noire.temps === 2 * S.FIGURES.croche.temps, 'chaque figure dure deux fois la suivante : ronde, blanche, noire, croche');
dit(['soupir', 'demipause', 'pause'].every(function (k) { return S.FIGURES[k].silence; }) && S.FIGURES.soupir.temps === S.FIGURES.noire.temps && S.FIGURES.demipause.temps === S.FIGURES.blanche.temps && S.FIGURES.pause.temps === S.FIGURES.ronde.temps,
  'soupir = noire, demi-pause = blanche, pause = ronde');
dit(/posée sur la troisième ligne/.test(S.FIGURES.demipause.regle) && /accrochée sous la quatrième ligne/.test(S.FIGURES.pause.regle), 'la demi-pause est posée sur la 3e ligne, la pause accrochée sous la 4e');

console.log('Les mélodies du clavier');
var clavier = S.NOTES.slice(0, 8).map(function (n) { return n.id; });
S.MELODIES.concat(S.MELODIES9).forEach(function (m) {
  var sommes = m.mesures.map(function (x) { return S.temps(x); }), notes = [].concat.apply([], m.mesures);
  var jouable = notes.every(function (x) { return clavier.indexOf(x.n) >= 0 && S.FIGURES[x.f] && !S.FIGURES[x.f].silence; });
  var paires = m.mesures.every(function (x) { var t = 0, ok = true; x.forEach(function (y, i) { if (y.f === 'croche' && t % 1 === 0) ok = ok && x[i + 1] && x[i + 1].f === 'croche'; t += S.FIGURES[y.f].temps; }); return ok; });
  dit(m.mesures.length === 4 && sommes.every(function (s) { return s === 4; }) && jouable && paires,
    m.titre + ' (' + m.origine + ') : ' + m.mesures.length + ' mesures de ' + sommes.join(', ') + ' temps, ' + notes.length + ' notes de do à do, croches par deux');
});
var ACL = 'do do do ré mi ré do mi ré ré do', FJ = 'do ré mi do do ré mi do mi fa sol mi fa sol';
function suite(m) { return [].concat.apply([], m.mesures).map(function (x) { return x.n; }).join(' '); }
dit(suite(S.MELODIES[0]) === ACL, 'Au clair de la lune : ' + ACL);
dit(suite(S.MELODIES[1]) === FJ, 'Frère Jacques : ' + FJ);
dit(suite(S.MELODIES9[0]) === 'do do sol sol la la sol fa fa mi mi ré ré do' && suite(S.MELODIES9[2]) === 'mi mi fa sol sol fa mi ré do do ré mi mi ré ré' && suite(S.MELODIES9[1]) === 'do ré mi do ré ré mi fa fa mi mi', 'les trois airs connus de la troisième volière : notes relues à la main');
dit(new Set(S.MELODIES.concat(S.MELODIES9).map(suite)).size === S.MELODIES.length + S.MELODIES9.length, 'toutes les mélodies sont différentes');

console.log('Les rythmes du pic-vert');
Object.keys(S.RYTHMES).forEach(function (k) {
  var t = S.RYTHMES[k], contraste = k === 'longscourts';
  dit(t.every(function (r) { return r.length >= 1 && r.length <= 3 && r.every(function (x) { return x === 1 || x === 0.5; }) && (new Set(r).size > 1) === contraste; }),
    k + ' : ' + t.map(function (r) { return (r.length + 1) + ' coups'; }).join(', ') + (contraste ? ', toujours un long et un court au moins' : ', écarts tous égaux'));
  t.forEach(function (r) {
    var bon = S.juger(r, r.map(function (x) { return x * 640; })), tropPeu = S.juger(r, r.slice(1)), tropLent = S.juger(r, r.map(function (x) { return x * 1300; }));
    var plat = S.juger(r, r.map(function () { return 500; })), inverse = S.juger(r, r.map(function (x) { return x === 1 ? 300 : 600; }));
    dit(bon.ok && !tropPeu.ok && tropPeu.nombre && tropLent.ok && (contraste ? !plat.ok && !inverse.ok : plat.ok),
      '  ' + r.join(' ') + ' : accepté rejoué juste ou plus lentement, refusé avec un coup en moins' + (contraste ? ', à plat ou à l’envers' : ''));
  });
});

console.log('Les exercices tirés au sort (2000 tirages chacun)');
var h = hasard(7), i, ok, g, c, d, vus = {};
for (ok = true, i = 0; i < 2000; i++) for (var total = 2; total <= 5; total++) {
  g = S.groupe(total, h, i % 2 === 0);
  ok = ok && S.temps(g) === total && g.length >= 2 && g.length <= 5 && !g.every(function (x) { return S.FIGURES[x].silence; });
}
dit(ok, 'groupes à compter : le total annoncé est toujours le total écrit, 2 à 5 figures, jamais que des silences');
for (ok = true, i = 0; i < 2000; i++) {
  c = S.completer(h);
  var bonnes = c.options.filter(function (f) { return S.FIGURES[f].temps === c.manque; });
  ok = ok && c.deja + c.manque === 4 && S.temps(c.avant) + S.temps(c.apres) === c.deja && c.options.length === 3 && bonnes.length === 1 && bonnes[0] === c.bonne &&
    new Set(c.options.map(function (f) { return S.FIGURES[f].temps; })).size === 3 && (c.manque === 1 || c.manque === 2);
  vus[c.manque + ' temps, ' + c.bonne] = 1;
}
dit(ok, 'mesures à compléter : déjà écrit + figure manquante = 4 temps, une seule des trois figures convient (' + Object.keys(vus).sort().join(' ; ') + ')');
dit(S.FAMILLES.every(function (f) { return f.map(function (x) { return S.FIGURES[x].temps; }).join() === '1,2,4'; }), 'les trois figures proposées valent toujours 1, 2 et 4 temps');
for (ok = true, i = 0; i < 2000; i++) {
  d = S.dictee(h, i % 2);
  var idx = d.map(function (x) { return S.DICTEE.indexOf(x); });
  ok = ok && d.length === 3 && idx.every(function (x) { return x >= 0; }) && idx[1] !== idx[0] && idx[2] !== idx[1] && Math.abs(idx[1] - idx[0]) <= 2 && Math.abs(idx[2] - idx[1]) <= 2 &&
    (i % 2 === 1 || (d[0] === 'do' && Math.abs(idx[1] - idx[0]) === 1 && Math.abs(idx[2] - idx[1]) === 1));
}
dit(ok, 'dictées : trois notes entre do et sol, jamais deux fois la même à la suite ; au début on part de do par notes voisines');
[2, 3, 4].forEach(function (n) {
  dit(S.OREILLE[n].every(function (t) { return t.length === n && t.every(function (x, k) { return S.PAR_ID[x] && (!k || S.PAR_ID[x].midi > S.PAR_ID[t[k - 1]].midi); }); }),
    'oreille, ' + n + ' oiseaux : ' + S.OREILLE[n].length + ' groupes de notes toutes différentes, rangées du grave à l’aigu');
});

console.log('La troisième volière (4000 questions de chaque sorte, recomptées sans se servir du calcul du jeu)');
var questions = [];
(function () {
  // écrits à la main : la clé de fa, les intervalles en demi-tons, les armures (altérations de la gamme majeure construite sur sa tonique)
  var CLE_FA = [['fa', 41], ['sol', 43], ['la', 45], ['si', 47], ['do', 48], ['ré', 50], ['mi', 52], ['fa', 53], ['sol', 55], ['la', 57], ['si', 59]];
  var VAL = { ronde: 4, blanche: 2, noire: 1, croche: 0.5, double: 0.25 }, TOUCHE = { do: 0, 'ré': 2, mi: 4, fa: 5, sol: 7, la: 9, si: 11 }, NOM = ['do', 'ré', 'mi', 'fa', 'sol', 'la', 'si'];
  var DEMI = { 'une seconde': 2, 'une tierce': 4, 'une quinte': 7, 'une octave': 12 }, INT = { seconde: 1, tierce: 2, quarte: 3, quinte: 4, sixte: 5, 'septième': 6, octave: 7 };
  function touche(nom) { var p = nom.split(' '); return (TOUCHE[p[0]] + (p[1] === 'dièse' ? 1 : p[1] === 'bémol' ? -1 : 0) + 12) % 12; }
  function armure(gamme) {      // la gamme majeure note par note : 2 2 1 2 2 2 1, une lettre à chaque marche
    var p = gamme.replace(' majeur', ''), l = NOM.indexOf(p.split(' ')[0]), t = touche(p), alt = []; [0, 2, 4, 5, 7, 9, 11].forEach(function (d, i) { var n = NOM[(l + i) % 7], e = ((t + d - TOUCHE[n]) % 12 + 18) % 12 - 6; if (e) alt.push([n, e]); }); return alt;
  }
  function parmi(d, f) { var b = d.options.filter(function (o) { return f(o.v); }); return b.length === 1 && b[0].v === d.bon; }
  var J = {
    'cle-de-fa': function (d) { var r = CLE_FA[d.dessin.pos + 1]; return d.sons[0].m === r[1] && parmi(d, function (v) { return v === r[0]; }); },
    pointees: function (d) { var t = d.dessin.g.reduce(function (s, f) { return s + VAL[f.replace('.', '')] * (/\.$/.test(f) ? 1.5 : 1); }, 0); return parmi(d, function (v) { return v / 4 === t; }) && d.options.every(function (o) { var m = /^(\d*)([¼½¾]?)$/.exec(o.t); return +(m[1] || 0) + { '': 0, '¼': 0.25, '½': 0.5, '¾': 0.75 }[m[2]] === o.v / 4; }); },
    chiffrage: function (d) { var t = S.temps(d.dessin.g); return parmi(d, function (v) { return +v === t; }) && d.options.every(function (o) { return o.t === o.v + '/4'; }); },
    alterations: function (d) {
      var on = d.dessin.on; if (d.dessin.on.length === 2) return parmi(d, function (v) { return v === (on[1] - on[0] === 1 ? 'demi' : 'ton'); }) && d.consigne.replace(/<[^>]+>/g, '').indexOf('Entre ' + NOM.filter(function (n) { return TOUCHE[n] === on[0]; })[0] + ' et ' + NOM.filter(function (n) { return TOUCHE[n] === on[1] % 12; })[0]) === 0;
      return parmi(d, function (v) { return touche(v) === on[0]; }) && (!d.dessin.mot || touche(d.dessin.mot) === on[0] && d.dessin.mot !== d.bon);
    },
    intervalles: function (d) { var a = S.PAR_ID[d.dessin.a], b = S.PAR_ID[d.dessin.b]; return parmi(d, function (v) { return INT[v] === b.pos - a.pos; }) && d.sons[0].m === a.midi && d.sons[1].m === b.midi; },
    ouie: function (d) { return parmi(d, function (v) { return DEMI[v] === d.sons[1].m - d.sons[0].m; }) && d.muet.indexOf(DEMI[d.bon] + ' ') === 0; },
    accords: function (d) { var t = d.sons[1].m - d.sons[0].m, q = d.sons[2].m - d.sons[0].m; return q === 7 && d.sons.slice(3).every(function (x, i) { return x.m === d.sons[i].m && x.t === d.sons[3].t; }) && parmi(d, function (v) { return v === (t === 4 ? 'majeur' : t === 3 ? 'mineur' : ''); }); },
    armures: function (d) {
      var D = d.dessin, pos = S.G9.PLACES[D.t] ? S.G9.PLACES[D.t].slice(0, D.n) : [], notes = pos.map(function (p) { return NOM[(p + 2) % 7]; }).sort().join(), s = D.t === 'd' ? 1 : -1;      // place 0 = mi
      function pareil(g) { var a = armure(g); return a.length === D.n && a.every(function (x) { return x[1] === s; }) && a.map(function (x) { return x[0]; }).sort().join() === notes; }
      if (d.cle.charAt(0) === 'q') return parmi(d, function (v) { return v.split(', ').sort().join() === notes; });
      return parmi(d, pareil) && d.sons[0].m % 12 === touche(d.bon.replace(' majeur', ''));
    },
    signes: function (d) { return d.options.length === 3; }
  };
  Object.keys(S.QUESTIONS).forEach(function (id) {
    var ok = true, cles = {}, d, i, mal = '';
    for (i = 0; i < 4000; i++) {
      d = S.QUESTIONS[id](h); cles[d.cle] = 1;
      if (!J[id](d) || new Set(d.options.map(function (o) { return o.t; })).size !== d.options.length || d.options.length < 2 || !d.aide) { ok = false; mal = JSON.stringify(d); }
      if (i < 300) questions.push(d.consigne, d.aide);
    }
    dit(ok && Object.keys(cles).length >= 11, id + ' : ' + Object.keys(cles).length + ' questions différentes, une seule bonne réponse à chaque fois' + (mal ? ' ' + mal : ''));
  });
  var bon = true; for (var i = 0; i < 2000; i++) { var t = S.dictee9(h).map(function (x) { return S.PAR_ID[x].pos; }); bon = bon && t.length === 4 && t.every(function (p, k) { return p >= -2 && p <= 5 && (!k || p !== t[k - 1] && Math.abs(p - t[k - 1]) <= 3); }); }
  dit(bon, 'dictées de quatre notes : entre do et do, des sauts jusqu’à la quarte, jamais deux fois la même à la suite');
})();

console.log('Les étapes');
[4, 7, 9].forEach(function (age) {
  var e = S.ETAPES[age], ids = e.map(function (x) { return x.id; });
  dit(e.length >= 10 && new Set(ids).size === e.length && e.every(function (x) { return x.titre && x.type && x.lecon && x.but >= 3; }), age + ' ans : ' + e.length + ' étapes, chacune avec un titre, une leçon et au moins 3 réussites à obtenir');
  e.forEach(function (x) { if (x.p && x.p.notes) dit(x.p.notes.every(function (n) { return S.PAR_ID[n]; }) && x.p.notes.length >= x.p.choix || !x.p.choix, '  ' + x.titre + ' : notes ' + x.p.notes.join(' ')); });
});
var le7 = S.ETAPES[7];
dit(/5 lignes/.test(le7[0].lecon) && /4 interlignes/.test(le7[0].lecon) && /de bas en haut/.test(le7[0].lecon), 'leçon de la portée : 5 lignes, 4 interlignes, comptés de bas en haut');
dit(/deuxième ligne/.test(le7[1].lecon), 'leçon de la clé de sol : elle s’enroule autour de la deuxième ligne');
dit(/fa la do mi/.test(le7[3].lecon) && /mi sol si ré fa/.test(le7[4].lecon), 'astuces des leçons : interlignes « fa la do mi », lignes « mi sol si ré fa »');

console.log('La langue');
var textes = [];
[4, 7, 9].forEach(function (age) { S.ETAPES[age].forEach(function (x) { textes.push(x.titre, x.lecon); }); });
Object.keys(S.FIGURES).forEach(function (k) { textes.push(S.FIGURES[k].regle, S.FIGURES[k].une, S.FIGURES[k].nom); });
Object.keys(S.ASTUCES).forEach(function (k) { textes.push(S.ASTUCES[k]); });
S.MELODIES.forEach(function (m) { textes.push(m.titre, m.origine); });
S.MELODIES9.forEach(function (m) { textes.push(m.titre, m.origine); }); textes = textes.concat(questions);
var nus = textes.map(function (t) { return t.replace(/<[^>]+>/g, ''); });
dit(nus.every(function (t) { return t.indexOf("'") < 0 && t.indexOf('"') < 0; }), textes.length + ' textes : apostrophes courbes (’) et guillemets français, jamais de \' ni de "');
dit(nus.every(function (t) { return !/\.\.\.|  |\s[.,]|,[^\s]|[a-zéèà][?!:;]/.test(t); }), 'ni trois points tapés, ni double espace, ni ponctuation collée de travers (l’espace insécable avant ? ! : ; est posée par le jeu à l’affichage)');
dit([4, 7, 9].every(function (age) { return S.ETAPES[age].every(function (x) { return /[.!?…]$/.test(x.lecon.replace(/<[^>]+>/g, '')) && /^[A-ZÀÉÇ]/.test(x.titre); }); }), 'chaque leçon se termine par un point, chaque titre commence par une majuscule');
dit(textes.every(function (t) { return (t.match(/<b>/g) || []).length === (t.match(/<\/b>/g) || []).length; }), 'les mots en gras sont bien refermés');

console.log(soucis ? '\n' + soucis + ' point(s) à corriger.' : '\nTout est juste.');
process.exit(soucis ? 1 : 0);
