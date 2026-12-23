// node verifier.js : relit la théorie du jeu sans l'ouvrir. Place de chaque note sur la portée, fréquences,
// durées, mesures à quatre temps, exercices tirés au sort. Sort avec le code 1 si un point ne passe pas.
'use strict';
var S = require('./donnees.js');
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
S.MELODIES.forEach(function (m) {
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
dit(new Set(S.MELODIES.map(suite)).size === S.MELODIES.length, 'toutes les mélodies sont différentes');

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
[2, 3].forEach(function (n) {
  dit(S.OREILLE[n].every(function (t) { return t.length === n && t.every(function (x, k) { return S.PAR_ID[x] && (!k || S.PAR_ID[x].midi > S.PAR_ID[t[k - 1]].midi); }); }),
    'oreille, ' + n + ' oiseaux : ' + S.OREILLE[n].length + ' groupes de notes toutes différentes, rangées du grave à l’aigu');
});

console.log('Les étapes');
[4, 7].forEach(function (age) {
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
[4, 7].forEach(function (age) { S.ETAPES[age].forEach(function (x) { textes.push(x.titre, x.lecon); }); });
Object.keys(S.FIGURES).forEach(function (k) { textes.push(S.FIGURES[k].regle, S.FIGURES[k].une, S.FIGURES[k].nom); });
Object.keys(S.ASTUCES).forEach(function (k) { textes.push(S.ASTUCES[k]); });
S.MELODIES.forEach(function (m) { textes.push(m.titre, m.origine); });
var nus = textes.map(function (t) { return t.replace(/<[^>]+>/g, ''); });
dit(nus.every(function (t) { return t.indexOf("'") < 0 && t.indexOf('"') < 0; }), textes.length + ' textes : apostrophes courbes (’) et guillemets français, jamais de \' ni de "');
dit(nus.every(function (t) { return !/\.\.\.|  |\s[.,]|,[^\s]|[a-zéèà][?!:;]/.test(t); }), 'ni trois points tapés, ni double espace, ni ponctuation collée de travers (l’espace insécable avant ? ! : ; est posée par le jeu à l’affichage)');
dit([4, 7].every(function (age) { return S.ETAPES[age].every(function (x) { return /[.!?…]$/.test(x.lecon.replace(/<[^>]+>/g, '')) && /^[A-ZÀÉÇ]/.test(x.titre); }); }), 'chaque leçon se termine par un point, chaque titre commence par une majuscule');
dit(textes.every(function (t) { return (t.match(/<b>/g) || []).length === (t.match(/<\/b>/g) || []).length; }), 'les mots en gras sont bien refermés');

console.log(soucis ? '\n' + soucis + ' point(s) à corriger.' : '\nTout est juste.');
process.exit(soucis ? 1 : 0);
