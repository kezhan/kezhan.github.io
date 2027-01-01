// node jeu-calcul/verifier.js : prouve que chaque défi des deux âges a une solution, et une seule.
// La réponse attendue est recalculée ici à partir des nombres de départ, sans se servir du « bon » écrit dans defis.js ;
// les étapes à déplacer sont explorées en entier (tous les états possibles). Sort avec le code 1 au moindre souci.
'use strict';
var D = require('./defis.js'), Dessins = require('./dessins.js'), soucis = 0, vus = 0, etapes = 0, etats = 0;
function souci(q, t) { soucis++; if (soucis < 40) console.log('  ECHEC ' + q.cle + ' : ' + t); }
function veut(ok, q, t) { if (!ok) souci(q, t); }
var MOINS = '−';

// calcule « 8 + 5 », « 13 − 4 − 1 », sans eval
function calcule(e) {
  return Math.round(1e6 * (e.replace(/ /g, '').replace(/,/g, '.').match(/[+−]?[\d.]+(?:[×÷][\d.]+)*/g) || []).reduce(function (s, x) {      // les × et ÷ d'abord, de gauche à droite
    var v = (x.replace(/^[+−]/, '').match(/[×÷]?[\d.]+/g)).reduce(function (p, f) { return f[0] === '×' ? p * +f.slice(1) : f[0] === '÷' ? p / +f.slice(1) : +f; }, 0);
    return s + (x[0] === MOINS ? -v : v);
  }, 0)) / 1e6;
}
// tous les nombres de 0 à 999 (trois chiffres au clavier) qui rendent l'égalité vraie quand on les met à la place du « ? »
var DEJA = {};
function solutions(calc) {
  if (DEJA[calc]) return DEJA[calc];
  var l = DEJA[calc] = [], m = calc.match(/^(double|moitié) de (\d+) = \?$/), pc = calc.match(/^(\d+) % de (\d+) = \?$/);
  var qt = calc.match(/^(trois quarts|quart) de (\d+) = \?$/), pr = calc.match(/^(\d+)(?: ([+−]) (\d+))? ≈ \?$/), un = calc.match(/^([\d,]+) = \? (dixièmes|centièmes|millièmes)$/), co = calc.match(/^([\d,]+) \+ \? (dixième|centième)s = (\d+)$/), R = { dixième: 10, dixièmes: 10, centième: 100, centièmes: 100, millièmes: 1000 }, dec = function (t) { return +t.replace(',', '.'); }, rond = function (n) { return Math.floor((+n + 50) / 100) * 100; };
  if (qt) return DEJA[calc] = [qt[2] / 4 * (qt[1] === 'quart' ? 1 : 3)]; if (pr) return DEJA[calc] = [pr[2] ? rond(pr[1]) + (pr[2] === '+' ? 1 : -1) * rond(pr[3]) : rond(pr[1])];
  if (un) return DEJA[calc] = [Math.round(dec(un[1]) * R[un[2]])]; if (co) return DEJA[calc] = [Math.round((co[3] - dec(co[1])) * R[co[2]])];
  for (var x = 0; x <= 999; x++) {
    if (pc ? x * 100 === pc[1] * pc[2] : m ? (m[1] === 'double' ? x === 2 * m[2] : 2 * x === +m[2]) : (function () { var c = calc.replace('?', x).split('='); return c.length === 2 && calcule(c[0]) === calcule(c[1]); })()) l.push(x);
  }
  return l;
}
// ce que vaut la réponse finale, d'après les seuls nombres de l'énoncé
function attendu(id, q) {
  switch (id) {
    case 'compter': case 'coup': case 'mains': return q.n;
    case 'plus': return q.n + 1; case 'moins': return q.n - 1; case 'reunir': return q.a + q.b; case 'partager': return q.k; case 'piste': return q.d + q.n;
    case 'dix': return 10 - q.a; case 'double': return q.genre === 'moitie' ? q.n : 2 * q.n; case 'presque': case 'passer': return q.a + q.b;
    case 'trois': return q.v[0] + q.v[1] + q.v[2]; case 'reculer': case 'avancer': return q.a - q.b; case 'neuf': return q.a + 9;
    case 'cent': return 100 - q.a; case 'proche': case 'colonne': return q.a + q.b; case 'ecart': return q.a - q.b; case 'multi': case 'presque10': return q.a * q.b; case 'cinq': return q.a * 5; case 'divise': return q.a / q.b; case 'pourcent': return q.p * q.n / 100;
    case 'pas2': return q.a + q.n; case 'jusque': return 10 - q.a % 10; case 'quatre': return q.a * q.b; case 'quart': return q.k * q.n / 4; case 'demi': return q.dix ? q.a / 10 : q.a / 2;
    case 'arrondi': return 100 * (Math.round(q.a / 100) + (q.op === '+' ? 1 : -1) * Math.round(q.b / 100)); case 'mille': return q.n * Math.pow(10, q.z - q.d); case 'virgule': return Math.round((q.e + 1 - +q.x.replace(',', '.')) * Math.pow(10, q.d));
    case 'dizaines': case 'probleme': case 'histoires': return q.op === '+' ? q.a + q.b : q.a - q.b;
  }
}
var OPERATION = { pond: '+', vole: '+', avant: '+', deplus: '+', eclot: '-', donne: '-', ecart: '-', manque: '-' };   // écrit une seconde fois, à la main

function depart(zones) { var z = {}; zones.forEach(function (x) { z[x.id] = { d: x.d || 0, u: (x.u || 0) + (x.plus || 0), capd: x.capd || 0, cap: /boite10|aile/.test(x.forme) ? 10 : x.cap || 0 }; }); return z; }
function val(z) { return 10 * z.d + z.u; }
function atteint(p, z) { return Object.keys(p.but).every(function (k) { return val(z[k]) === p.but[k]; }); }
// explore tous les déplacements permis : un seul état réussit, et aucun chemin ne mène dans une impasse
function deplacements(q, p, z0) {
  var noms = Object.keys(z0), vu = {}, file = [z0], bons = {}, suivants = {}, fin = null;
  function cle(z) { return noms.map(function (n) { return z[n].d + '.' + z[n].u; }).join('|'); }
  vu[cle(z0)] = 1;
  while (file.length) {
    var z = file.pop(), c = cle(z); etats++; suivants[c] = [];
    if (atteint(p, z)) { bons[c] = 1; fin = z; if (!p.bouton) continue; }
    p.de.concat(p.bouton ? p.vers : []).forEach(function (a) {
      (p.bouton ? p.de.concat(p.vers) : p.vers).forEach(function (b) {
        if (a === b || z[a][p.quoi] < 1) return;
        if (z[b][p.quoi] >= (p.quoi === 'd' ? z[b].capd : z[b].cap)) return;
        var n = JSON.parse(JSON.stringify(z)); n[a][p.quoi]--; n[b][p.quoi]++;
        var k = cle(n); suivants[c].push(k); if (!vu[k]) { vu[k] = 1; file.push(n); }
      });
    });
  }
  veut(Object.keys(bons).length === 1, q, Object.keys(bons).length + ' états réussis pour « ' + p.dire + ' »');
  veut(!atteint(p, z0), q, 'déjà fini avant de commencer : ' + p.dire);
  // depuis chaque état, on peut encore réussir
  var ok = Object.keys(bons).reduce(function (o, k) { o[k] = 1; return o; }, {}), change = true;
  while (change) { change = false; Object.keys(suivants).forEach(function (k) { if (!ok[k] && suivants[k].some(function (x) { return ok[x]; })) { ok[k] = 1; change = true; } }); }
  veut(Object.keys(vu).every(function (k) { return ok[k]; }), q, 'impasse possible dans « ' + p.dire + ' »');
  return fin || z0;
}
function phrase(q, t, ou) { veut(typeof t === 'string' && t.length > 3 && !/undefined|NaN|null/.test(t) && /[.!?]$/.test(t) && !/\b1 (œufs|perles|sauts|points|doigts|dizaines|unités|dixièmes|centièmes)\b/.test(t) && !/ [,.]|  /.test(t), q, ou + ' : « ' + t + ' »'); }
function aides(q, p) {
  if (p.t === 'choix') p.o.forEach(function (v) { if (v !== p.bon) phrase(q, p.aide(v), 'aide'); });
  else if (p.t === 'clavier') for (var x = 0; x < 100; x++) { if (x !== p.bon) phrase(q, p.aide(x), 'aide'); }
  else if (p.t === 'touche' || p.t === 'pierre') phrase(q, p.aide(0), 'aide');
}
// « 8 + 5 = 8 + 2 + 3 = 10 + 3 = 13 » : chaque égalité écrite dans une phrase doit être vraie
function egalites(q, t) { (t.match(/\d+(?:,\d+)?(?: [+−×÷] \d+(?: 000)?(?:,\d+)?)*(?: = \d+(?:,\d+)?(?: [+−×÷] \d+(?:,\d+)?)*)+/g) || []).forEach(function (e) { var v = e.split(' = ').map(calcule); veut(v.every(function (x) { return x === v[0]; }), q, 'égalité fausse : ' + e); }); }

function derouler(id, q, source, pas, exp) {
  var z = depart(source.zones || []), dernier = null;
  (source.zones || []).forEach(function (x) { veut(z[x.id].u <= z[x.id].cap && z[x.id].d <= z[x.id].capd, q, 'zone ' + x.id + ' trop pleine'); });
  pas.forEach(function (p) {
    etapes++; phrase(q, p.dire, 'consigne'); aides(q, p);
    if (p.t === 'mets') { z = deplacements(q, p, z); return; }
    if (p.t === 'clavier') { var s = solutions(p.calc); veut(s.length === 1 && s[0] === p.bon, q, 'le calcul « ' + p.calc + ' » admet ' + s.join(', ') + ' et le jeu attend ' + p.bon); dernier = p.bon; }
    else if (p.t === 'choix') {
      veut(p.o.length === 3 && p.o.every(function (x, i) { return p.o.indexOf(x) === i; }), q, 'cartes en double : ' + p.o);
      if (p.forme === 'calcul') {
        var op = OPERATION[q.histoire], vrai = q.a + (op === '+' ? ' + ' : ' − ') + q.b;
        veut(p.o.filter(function (x) { return x === vrai; }).length === 1 && p.bon === vrai, q, 'mauvais calcul attendu : ' + p.bon);
        veut(p.o.filter(function (x) { return calcule(x) === calcule(vrai); }).length === 1, q, 'deux calculs donnent le même résultat');
      } else { veut(p.o.filter(function (x) { return x === exp; }).length === 1 && p.bon === exp, q, 'attendu ' + exp + ', bon ' + p.bon + ', cartes ' + p.o); if (p.montre && z[p.montre]) veut(val(z[p.montre]) === exp, q, 'la zone montre ' + val(z[p.montre]) + ', pas ' + exp); }
      if (p.forme === 'de') veut(p.o.every(function (x) { return x >= 1 && x <= 6; }), q, 'dé impossible'); if (p.forme === 'mains') veut(p.o.every(function (x) { return x >= 1 && x <= 10; }), q, 'mains impossibles');
      dernier = p.forme === 'calcul' ? null : p.bon;
    } else if (p.t === 'touche') {
      var v = p.parmi.map(function (k) { return val(z[k]); }), but = q.q === 'plus' ? Math.max.apply(0, v) : Math.min.apply(0, v), l = p.parmi.filter(function (k, i) { return v[i] === but; });
      veut(l.length === 1 && l[0] === p.bon, q, 'nid ambigu');
    } else if (p.t === 'verse') {
      var paires = []; p.parmi.forEach(function (a, i) { p.parmi.slice(i + 1).forEach(function (b) { if (val(z[a]) + val(z[b]) === 10) paires.push([a, b].join()); else phrase(q, p.aide(val(z[a]), val(z[b])), 'aide'); }); });
      veut(paires.length === 1 && paires[0] === p.bonne.join(), q, paires.length + ' paires font 10');
    } else if (p.t === 'saut') {
      var pi = source.piste, ok = []; for (var n = pi.min; n <= pi.max; n++) { if (n === p.vers) ok.push(n); else phrase(q, p.aide(n), 'aide'); }
      veut(ok.length === 1 && p.de !== p.vers && p.de >= pi.min && p.de <= pi.max, q, 'arrivée hors de la droite');
    } else if (p.t === 'pierre') { var x = p.de; for (var k = 0; k < p.sauts; k++) x++; veut(x === p.bon && x === exp && x <= 10, q, 'mauvaise pierre'); dernier = x; }
    else souci(q, 'étape inconnue ' + p.t);
  });
  if (dernier !== null) veut(dernier === exp, q, 'la réponse finale est ' + dernier + ', attendu ' + exp);
}

[4, 7].forEach(function (age) {
  var ids = {};
  D[age].forEach(function (m) {
    veut(!ids[m.id], { cle: m.id }, 'mission en double'); ids[m.id] = 1; phrase({ cle: m.id }, m.savoir, 'savoir'); egalites({ cle: m.id }, m.savoir);
    veut(Dessins.icones.indexOf(m.icone) >= 0, { cle: m.id }, 'icône absente');
    if (m.melange) { m.melange.forEach(function (x) { veut(!!D.trouver(age, x), { cle: m.id }, 'mission inconnue ' + x); }); return; }
    for (var tour = 0; tour < 4; tour++) {   // les fausses réponses sont tirées au sort : on relit plusieurs tirages
      var cles = {}, r = m.reserve(Math.random);
      if (!tour) [1, 2, 3].forEach(function (n) { var nb = r.filter(function (q) { return q.niv === n; }).length, faut = m.plan.filter(function (x) { return x === n; }).length; veut(nb >= faut && r.length > m.plan.length, { cle: m.id }, 'réserve trop petite au niveau ' + n); });
      r.forEach(function (q) {
        if (!tour) vus++; veut(!cles[q.cle], q, 'défi en double'); cles[q.cle] = 1;
        var exp = attendu(m.id, q); phrase(q, q.fait, 'fait'); egalites(q, q.fait);
        derouler(m.id, q, q, q.pas, exp); if (q.secours) derouler(m.id, q, q.secours, q.secours.pas, exp);
      });
    }
  });
  // deux parties de suite ne se ressemblent pas, et une partie ne pose jamais deux fois le même défi
  D[age].forEach(function (m) {
    // un problème ne démarre jamais par les œufs : l'énoncé et le choix du calcul seraient sautés
    if (m.id === 'probleme' || m.id === 'histoires') { D.partie(age, m.id).forEach(function (q) { veut(!q.guide && q.pas[0].dire === q.texte, q, 'énoncé jamais montré'); }); m.reserve(Math.random).forEach(function (q) { veut(q.pas[1].aide(99).indexOf(q.perles ? 'perles' : 'œufs') > 0, q, 'aide qui ne parle pas des bons objets'); }); }
    var parties = {}, i; for (i = 0; i < 60; i++) { var l = D.partie(age, m.id).map(function (q) { return q.cle; }); if (new Set(l).size !== l.length) souci({ cle: m.id }, 'défi répété dans une partie'); parties[l.join()] = 1; }
    veut(Object.keys(parties).length > 20, { cle: m.id }, 'parties trop semblables (' + Object.keys(parties).length + ' sur 60)');
  });
});
// la plus grande réponse de chaque mission, aux niveaux 1, 2 et 3 : une borne franchie, ou un niveau 3 plus petit que le 1, est un souci
var BORNES = {
  4: { compter: [4, 7, 10], coup: [3, 5, 6], plus: [4, 7, 10], moins: [3, 6, 9], comparer: [8, 8, 8], reunir: [5, 7, 10], partager: [2, 4, 5], piste: [10, 10, 10], mains: [7, 9, 10] },
  7: { pas2: [11, 21, 51], jusque: [5, 9, 9], histoires: [10, 16, 16], quatre: [100, 236, 280], quart: [25, 125, 375], arrondi: [900, 900, 500], mille: [97, 999, 970], virgule: [9, 75, 99], demi: [49, 49, 353], cent: [85, 49, 89], proche: [97, 117, 933], colonne: [728, 990, 999], ecart: [34, 34, 115], multi: [114, 294, 801], cinq: [500, 290, 480], divise: [26, 39, 39], presque10: [495, 351, 891], pourcent: [240, 120, 360], dix: [5, 9, 9], double: [10, 20, 18], presque: [9, 13, 19], passer: [17, 15, 17], trois: [19, 19, 19], reculer: [12, 11, 10], dizaines: [90, 70, 96], avancer: [3, 4, 5], neuf: [18, 38, 77], probleme: [20, 20, 20] }
};
[4, 7].forEach(function (age) {
  D[age].forEach(function (m) {
    if (m.melange) return;
    var max = [0, 0, 0];
    m.reserve(Math.random).forEach(function (q) { var v = m.id === 'comparer' ? Math.max(q.a, q.b) : attendu(m.id, q); max[q.niv - 1] = Math.max(max[q.niv - 1], v); });
    max.forEach(function (v, i) { veut(v > 0 && v <= BORNES[age][m.id][i], { cle: age + ' ans, ' + m.id }, 'niveau ' + (i + 1) + ' : réponse jusqu’à ' + v + ', permis ' + BORNES[age][m.id][i]); });
    veut(m.plan.every(function (n, i) { return !i || n >= m.plan[i - 1]; }), { cle: m.id }, 'la mission redescend');
  });
});
// le cran du joueur : à 3 ans, rien que des petits nombres et deux cartes ; un grand trouve plus dur tout de suite ; sans cran, le plan de toujours
[3, 5, 7, 9, 12].forEach(function (cran) { [4, 7].forEach(function (age) { D[age].forEach(function (m) { for (var g = 0; g < 25; g++) {
  var vu = {}, l = D.partie(age, m.id, vu, null, cran), petit = age === 4 && cran < 4; if (petit) { l.push(D.piocher(age, l[0].mission, 1, vu, null, cran)); }
  l.forEach(function (q, i) { var exp = attendu(q.mission, q); q.pas.forEach(function (p) { if (p.t === 'choix') veut(p.o.length === (petit ? 2 : 3) && p.o.filter(function (x) { return x === p.bon; }).length === 1, q, 'cran ' + cran + ' : cartes ' + p.o); });
    if (petit) veut(q.niv === 1, q, 'trop dur à 3 ans'); if (exp !== undefined) { var f = q.pas[q.pas.length - 1]; if (f.t === 'choix' && f.forme !== 'calcul') veut(f.bon === exp, q, 'réponse changée par le cran'); } if (i && !petit) veut(q.niv >= l[i - 1].niv - 1, q, 'la mission redescend'); });
  if (petit) veut(l.length === 4, { cle: m.id }, 'trois défis à 3 ans');
} }); }); });
[4, 7].forEach(function (age) { D[age].forEach(function (m, i, l) { veut(m.des >= 3 && m.des <= 12 && (!i || m.des >= l[i - 1].des), { cle: m.id }, 'les âges doivent monter le long de la carte'); veut(D.plan(m) === m.plan, { cle: m.id }, 'sans joueur, le plan ne change pas'); }); });
// les six marches : chaque mission en a une, elles se suivent, et le niveau mène à la bonne
(function () {
  var nb = [0, 0, 0, 0, 0, 0], F = function (l) { return function (k) { return l.indexOf(k) >= 0; }; }; D[4].concat(D[7]).forEach(function (m, i, l) { veut(m.marche >= 0 && m.marche <= 5 && (!i || m.marche >= l[i - 1].marche), { cle: m.id }, 'marche ' + m.marche); nb[m.marche]++; });
  veut(nb.every(function (n) { return n >= 5 && n <= 11; }) && D[7].length === 30, { cle: 'marches' }, nb.join());
  [[4, undefined, [], 0], [4, undefined, [0], 1], [4, 3, [0], 0], [4, 5.2, [], 0], [4, 5.2, [0], 1], [7, undefined, [], 1], [7, undefined, [1], 2], [7, 6, [], 1], [7, 7.4, [], 2], [7, 7.4, [2], 3], [7, 8, [], 3], [7, 9, [], 4], [7, 10.4, [], 4], [7, 10.5, [], 5], [7, 12, [1, 2, 3, 4, 5], 5]].forEach(function (x) { veut(D.marche0(x[0], x[1], F(x[2])) === x[3], { cle: 'marche0' }, JSON.stringify(x) + ' donne ' + D.marche0(x[0], x[1], F(x[2]))); });
  // ce que l'école de l'année demande : au CP, rien au-delà de 100 ni de comparaison dans les problèmes ; jamais de × ni de ÷ avant la marche 3, jamais de virgule avant la 5
  D[7].forEach(function (m) { if (m.reserve) m.reserve(Math.random).forEach(function (q) { var t = q.calc; veut(m.marche > 2 || !/[×÷%,≈]/.test(t), q, 'trop tôt : ' + t); veut(m.marche > 4 || !/,|%/.test(t), q, 'virgule trop tôt : ' + t); veut(m.marche > 1 || (t.match(/\d+/g) || []).every(function (n) { return +n <= 100; }) && !/ecart|deplus|manque/.test(q.histoire || ''), q, 'trop dur au CP'); }); });
})();
// le moment « comprendre l'autre » (autre.html)
require('../joueurs/outils/autre-verifier.js')(__dirname).forEach(function (t) { souci({ cle: 'autre' }, t); });
(function () {   // Mousse ôte toujours le petit chiffre du grand : chaque opération montrée est juste, ou fausse exactement comme cela
  var src = require('fs').readFileSync(require('path').join(__dirname, 'autre.js'), 'utf8'), n = 0, m, re = /'(\d\d)', '(\d\d)', (?:e === 'trouve' \? )?'(\d\d)'/g;
  function mousse(a, b) { return '' + Math.abs(a[0] - b[0]) + Math.abs(a[1] - b[1]); }
  while ((m = re.exec(src))) { n++; veut(m[3] === mousse(m[1], m[2]) || +m[3] === m[1] - m[2], { cle: 'autre' }, m[1] + ' − ' + m[2] + ' = ' + m[3] + ' : ni juste, ni l’erreur de Mousse'); }
  veut(n >= 9, { cle: 'autre' }, 'opérations de Mousse non relues : ' + n);
  veut(mousse('63', '27') === '44' && 63 - 27 === 36 && 63 + 27 === 90 && mousse('58', '23') === '35', { cle: 'autre' }, 'les réponses proposées pour 63 − 27');
})();

console.log(vus + ' défis relus, ' + etapes + ' étapes, ' + etats + ' états explorés.');
console.log(soucis ? soucis + ' souci(s).' : 'Chaque défi a une solution, et une seule.');
process.exit(soucis ? 1 : 0);
