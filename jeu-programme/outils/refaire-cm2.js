/* Chaque question du CM2 refaite d'après ce que voit et entend l'enfant, comme refaire-cm1.js.
 * Une fonction par exercice : (k, question) → [réponse recalculée, réponse donnée]. verifier.js compare les deux sur des milliers de tirages.
 * Rien n'est repris de exos-cm2.js : les nombres sont relus dans la consigne et dans le dessin. Les nombres à virgule se comptent ici en millièmes. */
'use strict';
var R = module.exports = {}, A = require('./refaire-ce1.js').outils, Q1 = require('./refaire-cm1.js'), B = Q1.outils1, O = global.Exos, FR = {}, n, d;
var seule = A.seule, nom = A.nom, cases = A.cases, mots = A.mots, net = B.net, nb = B.nb, vrai = B.vrai, pres = B.pres, val = B.val, ordre = B.ordre, fracs = B.fracs, ruban = B.ruban, comparer = B.comparer;
for (n = 1; n < 200; n++) for (d = 2; d < 101; d++) FR[O.fraction(n, d)] = [n, d];
// un nombre écrit, et tous ceux d'un texte, en millièmes
function m1(x) { var m = /^(\d+)(?:,(\d+))?$/.exec(x); return Math.round(+(m[1] + '.' + (m[2] || 0)) * 1000); }
function vm(t) { return (net(t).match(/\d+(?:,\d+)?/g) || []).map(m1); }
// un calcul écrit, avec ses parenthèses et ses priorités ; 3/4 est une division
function ev(t) { var s = net(t).replace(/\s/g, '').replace(/,/g, '.').replace(/×/g, '*').replace(/[÷/]/g, '/').replace(/−/g, '-'); if (!/^[\d.+*/()-]+$/.test(s)) return NaN; return new Function('return ' + s)(); }
function apres(t) { return net(t).split(' : ').pop().replace(/\.$/, ''); }
function somme(l) { return l.reduce(function (a, b) { return a + b; }, 0); }
function lettres(t) { var m = net(t).split(/-millions?-?/); return m.length > 1 ? B.enLettres(m[0]) * 1e6 + (m[1] ? B.enLettres(m[1]) : 0) : B.enLettres(m[0]); }
var RANG = { 'centaine de millions': 1e8, 'dizaine de millions': 1e7, million: 1e6, 'unité de million': 1e6, 'centaine de milliers': 1e5, 'dizaine de milliers': 1e4, millier: 1000, centaine: 100, dizaine: 10, 'unité': 1, 'dixième': 0.1, 'centième': 0.01, 'millième': 0.001 };
var RE = '(centaines? de millions|dizaines? de millions|unités? de million|millions?|centaines? de milliers|dizaines? de milliers|milliers?|centaines?|dizaines?|unités?|dixièmes?|centièmes?|millièmes?)';
function rang(m) { return RANG[m.replace(/^(\S+?)s( |$)/, '$1$2')]; }
function vrac(t) { var s = 0; net(t).replace(new RegExp('(\\d+) ' + RE, 'g'), function (x, a, m) { s += a * rang(m) * 1000; }); return Math.round(s); }
function plusPres(q, x) { var e = q.options.map(function (o) { return Math.abs(vm(o.t)[0] - x); }), m = Math.min.apply(null, e); return [[e.indexOf(m), 1], [q.bon, e.filter(function (y) { return y === m; }).length]]; }
function dit(q, f) { var v = nb(q.dit); return [f(v, vm(q.dit)), q.bon]; }
// une étiquette en fraction : ce qu'on voit et ce que dit la voix doivent être le même nombre (les noms s'arrêtent aux centièmes)
function vf(o) { var x = ev(B.calcVue(o.v, '?')); return !FR[o.n] || pres(val(FR[o.n]), x) ? x : NaN; }
function egalF(q, x) { return vrai(q, function (o) { return pres(vf(o), x); }); }

/* ---------- les grands nombres ---------- */
R.relationV = function (k, q) { return dit(q, function (v) { return [v[0] / 1e6, v[0] * 1000, v[0] * 1e6 + v[1] * 1e5, 1e6 / v[0], v[0] / 1000][k]; }); };
R.ecrituresV = function (k, q) { if (q.type === 'nombre') return [lettres(q.vue), q.bon]; var x = k === 3 ? nb(q.dit)[0] : lettres(q.vue); return vrai(q, function (o) { return (k === 3 ? lettres(o.t) : nb(o.t)[0]) === x; }); };
R.valeurV = function (k, q) {
  var v = nb(q.dit), s = String(v[0]), g = new RegExp(RE + '(?= (?:\\?|en tout|à))').exec(net(q.dit)); g = g && rang(g[1]);
  if (k === 0) return [Math.floor(v[0] / g) % 10, q.bon]; if (k === 1) return [[v[1] * Math.pow(10, s.length - 1 - s.indexOf(v[1])), s.indexOf(v[1])], [q.bon, s.lastIndexOf(v[1])]]; if (k === 2) return [Math.floor(v[0] / g), q.bon]; if (k === 3) return [v[0] + g, q.bon]; return [vrac(q.dit) / 1000, q.bon];
};
R.comparerV = function (k, q) { var v = nb(q.dit); if (k < 2) return comparer(q, v[0], v[1]); if (k === 3) return [/après/.test(q.dit) ? v[0] + 1000 : v[0] - 1, q.bon]; return vrai(q, function (o) { var z = nb(o.t); return k === 2 ? z[0] < v[0] && v[0] < z[1] : z[0] > v[0] && z[0] < v[1]; }); };
R.rangerV = function (k, q) { return ordre(q, function (o) { return / et demi/.test(o.t) ? nb(o.t)[0] * 1e6 + 5e5 : nb(o.t)[0]; }); };
R.droiteV = function (k, q) { return B.graduee(q, function (x) { return nb(x)[0]; }, nb(q.dit)[0]); };
R.arrondiV = function (k, q) { var v = nb(q.dit), x = k < 3 ? v[0] : k === 3 ? v[0] + v[1] : v[0] * v[1], z = plusPres(q, x * 1000); z[0].push(true); z[1].push(k < 3 || Math.abs(nb(nom(q))[0] - x) < 0.1 * x); return z; };

/* ---------- les fractions ---------- */
R.fracEntV = function (k, q) { var f = fracs(q.dit).pop(); if (k === 1) { var v = nb(q.dit); return [v[0] * v[3] + v[1] * v[3] / v[2], q.bon]; } if (k === 0 || k === 2) return [[Math.floor(val(f)), f[0] % f[1]], cases(q)]; return vrai(q, function (o) { var z = nb(o.t); return k === 3 ? z[0] < val(f) && val(f) < z[1] : pres(ev(o.t), val(f)); }); };
R.egalFracV = function (k, q) {
  if (k === 4) return [true, q.options.filter(function (o, i) { return q.options.some(function (p, j) { return i !== j && pres(vf(o), vf(p)); }); }).length === 2 && q.options.length === 3 && q.options.every(function (p, j) { return j === q.bon || !pres(vf(p), vf(q.options[q.bon])); })];
  var f = fracs(q.dit)[0]; if (k === 0) { var z = ruban(q, val(f)); z[0].push(true); z[1].push(pres(val(B.bande(q.vue)), val(f)) && q.bon[1] > f[1]); return z; } if (k === 3) return egalF(q, val(f));
  var e = B.calcVue(q.vue, '#').split('='), t = [], n; for (n = 1; n < 300; n++) if (pres(ev(e[0]), ev(e[1].replace('#', n)))) t.push(n); return [t, [q.bon]];
};
R.compFracV = function (k, q) { if (k === 3) return ordre(q, function (o) { return vf(o); }); var f = fracs(q.dit).map(val); if (pres(f[0], f[1])) f[1] = f[0]; return comparer(q, f[0], f[1]); };
R.addFracV = function (k, q) { var f = fracs(q.dit), x = / − |verse/.test(net(q.dit)) ? val(f[0]) - val(f[1]) : val(f[0]) + val(f[1]); if (k < 2) return ruban(q, x); if (k === 3) return [[Math.round(val(f[0]) * f[1][1]), Math.round(x * f[1][1])], cases(q)]; return egalF(q, x); };
R.fracDeV = function (k, q) { var v = nb(q.dit), x; if (k < 3) return [[v[2] * v[0] / v[1] * 1000, v[0], v[1]], [q.bon, q.n, q.d]]; if (k === 3) return [60 * v[0] / v[1], q.bon]; x = v[0] - v[0] * v[1] / v[2]; return [x, q.bon]; };
R.foisFracV = function (k, q) { var v = nb(q.dit), f = fracs(q.dit)[0], x = val(f) * (k === 4 ? v[2] : v[0]); return k < 2 ? ruban(q, x) : k === 3 ? [[Math.round(x * f[1])], cases(q)] : egalF(q, x); };
R.fracDroiteV = function (k, q) { return B.graduee(q, B.un, B.un(/sur (\S+)\.$/.exec(q.dit)[1])); };

/* ---------- les nombres à virgule ---------- */
R.milliemesV = function (k, q) { if (k < 3) return [Math.round(ev(B.calcVue(q.vue, '?')) * 1000), q.bon]; if (k === 3) return egalF(q, vm(q.dit)[0] / 1000); return [nb(q.dit)[0], q.bon]; };
// la valeur de chiffres posés dans le tableau à partir de la colonne s
function table(q, s) { return Math.round(+q.chiffres * Math.pow(10, q.entiers - s - q.chiffres.length) * 1000); }
R.deciValV = function (k, q) {
  var v = vm(q.dit), g = new RegExp(RE + '(?= (?:\\?|en tout))').exec(net(q.dit)); g = g && Math.round(rang(g[1]) * 1000); if (k === 0) return [Math.floor(v[0] / g) % 10, q.bon];
  if (k === 1) return [Math.floor(table(q, q.bon) / 1000) % 10, nb(q.dit)[0]]; if (k === 2) { var s = String(v[0]), c = String(v[1] / 1000); return [c * Math.pow(10, 3 - s.indexOf(c)), s.lastIndexOf(c) === s.indexOf(c) ? q.bon : -1]; } if (k === 3) return [Math.floor(v[0] / g), q.bon]; return [vrac(q.dit), q.bon];
};
R.deciCompV = function (k, q) { var v = vm(q.dit); return comparer(q, v[0], v[1]); };
R.deciRangV = function (k, q) { if (k < 3) return ordre(q, function (o) { return vm(o.t)[0]; }); var v = vm(q.dit); return vrai(q, function (o) { var z = vm(o.t); return k === 3 ? z[0] > v[0] && z[0] < v[1] : z[0] < v[0] && v[0] < z[1]; }); };
R.deciDroiteV = function (k, q) { return [[vm(q.dit)[0], true], [q.bon, q.bon < q.base + 10 * q.pas]]; };
R.deciArrondiV = function (k, q) { var v = vm(q.dit)[0]; if (k < 3) return plusPres(q, v); var p = /unité/.test(q.dit) ? 1000 : 100; return [[Math.round(v / p) * p, true], [q.bon, v % p !== p / 2]]; };
R.deciFoisV = function (k, q) { var m = /(\d+(?:,\d+)?) ([×÷]) (\d+)/.exec(net(q.dit)), x = m1(m[1]), y = m[2] === '×' ? x * m[3] : x / m[3]; return q.type === 'coulisse' ? [[x, Math.round(y)], [table(q, q.depart), table(q, q.bon)]] : [Math.round(y), q.bon]; };

/* ---------- le calcul de tête ---------- */
R.multiplesV = function (k, q) {
  var v = nb(q.dit), i; if (k < 2) return [q.items.map(function (o) { return nb(o.t)[0] % v[0] ? 1 : 0; }), q.items.map(function (o) { return o.b; })]; if (k === 2) return vrai(q, function (o) { return nb(o.t)[0] % v[0] === 0; });
  if (k === 3) { for (i = 1; i % v[0] || i % v[1]; i++); return [i, q.bon]; } for (i = v[0]; v[0] % i || v[1] % i; i--); return [i, q.bon];
};
R.addTeteV = function (k, q) { if (k === 1) { var v = vm(q.dit); return [v[1] - v[0], q.bon]; } return [Math.round(ev(apres(q.dit)) * 1000), q.bon]; };
R.foisTeteV = function (k, q) { return [Math.round(ev(apres(q.dit)) * (q.mil ? 1000 : 1)), q.bon]; };
R.prioriteV = function (k, q) { if (k < 3) return [ev(apres(q.dit)), q.bon]; var v = nb(q.dit), x = k === 3 ? v[0] + v[1] * v[2] : (v[0] + v[1]) * v[2]; return vrai(q, function (o) { return ev(o.t) === x; }); };
R.inconnueV = function (k, q) {
  var v = nb(q.dit), i, j, t = []; if (k === 0) { v = vm(q.dit); return [v[1] - v[0], q.bon]; } if (k === 1) { for (i = 0; i < 500; i++) if (v[0] * i + v[1] === v[2]) t.push(i); return [t, [q.bon]]; }
  if (k === 2) return [q.lignes.map(function (l) { return nb(l[0])[0] * v[0] + v[1]; }), cases(q)]; if (k === 3) { for (i = 0; i < 500; i++) if ((i + v[0]) * v[1] === v[2]) t.push(i); return [t, [q.bon]]; }
  for (i = 0; i < 60; i++) for (j = 0; j < 60; j++) if (2 * i + j === v[0] && i + j === v[1]) t.push(i, j); return [t, cases(q)];
};

/* ---------- les opérations posées ---------- */
R.poseeV = function (k, q) { return [[Math.round(ev(apres(q.dit)) * 1000), apres(q.dit)], [q.bon, net(q.nombres.join(' ' + q.op + ' '))]]; };
function produit(k, q) { var v = vm(q.dit); return [[v[0] * v[1] / 1000, v.slice(0, 2).sort().join()], [q.bon, [q.a, q.b].map(m1).sort().join()]]; }
R.foisPoseeV = R.deciEntierV = produit; R.deciDeciV = function (k, q) { if (k < 3) return produit(k, q); var v = vm(q.dit); return [Math.round(v[0] * v[1] / 1000), q.bon]; };
R.divisionV = function (k, q) { var v = nb(q.dit), a = [Math.floor(v[0] / v[1]), v[0] % v[1]]; return k < 3 ? [a, q.bon] : k === 3 ? [Math.ceil(v[0] / v[1]), q.bon] : [a, cases(q)]; };
R.diviDeciV = function (k, q) { var v = vm(q.dit); return [[v[0] * 1000 / v[1], v[0], v[1]], [q.bon, m1(q.n), q.d * 1000]]; };

/* ---------- les problèmes ---------- */
R.pb1V = function (k, q) { var v = vm(q.dit), x = nb(q.dit); if (k === 0) return [v[0] - v[1] - v[2], q.bon]; if (k === 1) return [x[0] * v[1] + v[2], q.bon]; if (k === 2) return [(v[2] - v[1]) / x[0], q.bon]; if (k === 3) return [x[0] + (x[0] + x[1]) + 2 * x[0], q.bon]; return [x[0] * x[3] - x[0] * x[1] - x[2] * x[4], q.bon]; };
R.pb2V = function (k, q) {
  if (k < 2) return ordre(q, function (o) { return [[/le prix des \d+ livres/, /ajoute le prix du jeu/, /enlève le total/], [/combien de places/, /compare/, /pas de place/]][k].findIndex(function (r) { return r.test(o.t); }); }); if (k === 2) return vrai(q, function (o) { return /pèse/.test(o.t) && /caisses/.test(o.t); }); if (k === 3) return vrai(q, function (o) { return /âge/.test(o.t); });
  var v = vm(q.dit); return [[v[2] > 5 * v[0] / 1000 * v[1], true], [true, /beaucoup trop/.test(nom(q))]];
};
R.pb3V = function (k, q) { var v = nb(q.dit); if (k < 2) return [[(v[0] - v[1]) / 2, String(v[1]), String(v[0])], [q.bon].concat(q.bons)]; if (k === 2) return [[v[1] / (v[0] + 1), String(v[1])], [q.bon].concat(q.bons)]; if (k === 3) return [v[0] * v[1] * v[2], q.bon]; return [v[2] - v[2] * v[0] / v[1], q.bon]; };
R.motifV = function (k, q) { var g = q.vue.split('class="etape6"').slice(1).map(function (s) { var r = s.match(/<rect [^>]*x="[^"]*" y="[^"]*"/g); return r.length === r.filter(function (x, i) { return r.indexOf(x) === i; }).length ? r.length : NaN; }), p = g[1] - g[0], v = nb(q.dit); return [[p, k === 3 ? (v[0] - g[0]) / p + 1 : g[0] + (v[0] - 1) * p], [g[2] - g[1], q.bon]]; };
R.pb6V = function (k, q) {
  var v = nb(q.dit), t = [], i; if (k === 0) return [v[0] / v[1] + 1, q.bon]; if (k === 1) { for (i = 0; i <= v[2]; i++) if (2 * i + 3 * (v[2] - i) === v[3]) t.push(i, v[2] - i); return [t, cases(q)]; } if (k === 2) return [v[0] * v[1] * v[2], q.bon];
  if (k === 3) { for (i = 0; v[0] - i * v[1] !== v[2] && i < 99; i++); return [i, q.bon]; } var h = 0; for (i = 1; i < 99; i++) { h += v[1]; if (h >= v[0]) break; h -= v[2]; } return [[i, true], [q.bon, h === v[0]]];
};

/* ---------- la proportionnalité ---------- */
R.propV = function (k, q) { var v = vm(q.dit); return [[Math.round(v[1] * v[2] / v[0]), v[0] / 1000, v[1], v[2] / 1000], [q.bon, q.depart[0], q.depart[1], q.but]]; };
R.prixV = function (k, q) { var v = nb(q.dit), w = vm(q.dit); if (k === 0) return [v[1] / v[0] * v[2], q.bon]; if (k === 1) return [[v[1] / v[0] * v[3], v[2] / v[0] * v[3]], cases(q)]; if (k === 2) { var a = w[1] / w[0], b = w[3] / w[2]; return vrai(q, function (o) { return a === b ? /pareil/.test(o.t) : !/pareil/.test(o.t) && vm(o.t)[0] === (a < b ? w[0] : w[2]); }); } if (k === 3) return vrai(q, function (o) { return /savoir/.test(o.t); }); return [Math.round(w[1] * w[2] / w[0]), q.bon]; };
R.pourcentV = function (k, q) { var v = nb(q.dit); if (k < 3) return [[v[1] * v[0] / 100 * 1000, v[0]], [Math.round(q.bon), q.pct]]; if (k === 3) return vrai(q, function (o) { return pres(nb(o.t)[0] / 100, val(fracs(q.dit)[0])); }); return [100 * v[0] / v[1], q.bon]; };
R.reductionV = function (k, q) { var v = nb(q.dit); if (k === 4) { var p = q.options.map(function (o) { return / puis /.test(o.t) ? 100 * 0.9 * 0.9 : /pareil/.test(o.t) ? 999 : 100 * 0.8; }); return [p.indexOf(Math.min.apply(null, p)), q.bon]; } var r = Math.round(v[0] * v[1] * 10); return [[v[0] * 1000 - r, v[0] * 1000 - r, r, v[0] * 1000 + r][k], q.bon]; };
R.echelleV = function (k, q) { var v = nb(q.dit); if (k < 3) return [[1, v[1], q.n * v[1] * 1000], [v[0], q.vaut, q.bon]]; if (k === 3) return [v[2] / v[1], q.bon]; return [[v[4] * v[3] * 10, v[1]], [q.bon, v[3]]]; };
R.vitesseV = function (k, q) { var v = nb(q.dit); if (k === 2) return [[v[0] / 2, v[0] / 4], cases(q)]; return [k === 0 ? v[0] * v[1] : k === 1 ? v[0] / v[1] : k === 3 ? v[1] / v[0] : v[0] * (v[1] + v[2] / 60), q.bon]; };

/* ---------- les longueurs, les aires, les volumes ---------- */
var LG = { km: 1e6, m: 1000, dm: 100, cm: 10, mm: 1 }, MS = { kg: 1e6, g: 1000 }, CT = { L: 1000, cL: 10, mL: 1 }, TP = { h: 3600, min: 60, s: 1 };
// une mesure écrite, simple ou composée (« 3 km et 5 m »)
function mesure(t, U) { var s = 0; net(t).replace(/(\d+(?:,\d+)?) ([a-zA-Z]+)/g, function (x, a, u) { s += m1(a) * U[u] / 1000; }); return Math.round(s * 1000) / 1000; }
function convertir(q, U) { var u = /combien de ([a-zA-Z]+)/.exec(net(q.dit))[1]; return [Math.round(mesure(net(q.dit).split(',').slice(0, -1).join(','), U) / U[u] * (q.type === 'decimal' ? 1000 : 1)), q.bon]; }
R.unitesV = function (k, q) { if (k < 3) return convertir(q, LG); if (k === 3) return ordre(q, function (o) { return mesure(o.t, LG); }); var v = nb(q.dit); return [v[0] * v[1], q.bon]; };
R.tourCercleV = function (k, q) { var v = nb(q.dit); if (k < 3) return [[v[0], v[0] * 3140], [q.d, q.bon]]; if (k === 3) return [v[0] * 2 * 3140, q.bon]; var x = v[0] * Math.PI; return vrai(q, function (o) { var z = nb(o.t)[0]; return z < x && x < z * 1.1; }); };
function cotes(q) { return mots(q.vue).map(function (m) { return nb(m.t)[0]; }).filter(function (x) { return x; }); }
R.aireV = function (k, q) {
  var v = nb(q.dit), c; if (k === 0) { c = cotes(q); return [[c[0] * c[1], (c[0] - 1) + (c[1] - 1)], [q.bon, (q.vue.match(/<line|<path d="M[\d. ]+L/g) || []).length || c[0] + c[1] - 2]]; } if (k === 1) return [v[0] * v[1], q.bon]; if (k === 2) return [v[0] / v[1], q.bon]; if (k === 3) return [[v[2] * v[3] - v[0] * v[1], v[2], v[3]], [q.bon].concat(cotes(q))]; v = vm(q.dit); return [v[0] * v[1] / 1000, q.bon];
};
R.unitesAireV = function (k, q) { var v = nb(q.dit); if (k < 2) return [v[0] * 100, q.bon]; if (k === 2) return [v[0] * 10, q.bon]; if (k === 3) return vrai(q, function (o) { return o.t === 'cm²'; }); return [v[0] * v[1] / 10 * 1000, q.bon]; };
R.aireTriV = function (k, q) { if (k === 0) return vrai(q, function (o) { return /moitié/.test(o.t); }); var v = nb(q.dit); return [k < 4 ? v[0] * v[1] / 2 : v[0] * v[1] + v[2] * v[3] / 2, q.bon]; };
R.volumeV = function (k, q) { var v = nb(q.dit); if (k < 2) return [q.L * q.P * q.H * 1000, q.bon]; if (k < 4) return [[v[0], v[0], k === 2 ? v[1] : undefined], [q.v, q.sol[0] * q.sol[1] * q.sol[2], q.H]]; return [(q.vue.match(/class="cube"/g) || []).length, q.bon]; };
R.unitesVolumeV = function (k, q) { var v = nb(q.dit); if (k === 0) return vrai(q, function (o) { return mesure(o.t.replace(/ centilitres?/, ' cL').replace(/ litres?/, ' L'), CT) === 1000; }); if (k === 1) return [v[0] * 1000, q.bon]; if (k === 2) return convertir(q, CT); if (k === 3) return [v[0] * v[1] * v[2], q.bon]; return ordre(q, function (o) { return mesure(o.t, CT); }); };

/* ---------- les masses, les durées ---------- */
R.masseV = function (k, q) { var v = nb(q.dit), w = vm(q.dit); if (k < 2) return convertir(q, MS); if (k === 2) return ordre(q, function (o) { return mesure(o.t, MS); }); if (k === 3) return [v[0] * v[1], q.bon]; return [w[0] + w[1] / 1000 - w[2] / 1000, q.bon]; };
function hs(t) { return (net(t).match(/\d+ h(?: \d+)?/g) || []).map(function (x) { var z = nb(x); return z[0] * 60 + (z[1] || 0); }); }
R.uniteDureeV = function (k, q) { var v = nb(q.dit); if (k === 0) return [v[0] * 60 + v[1], q.bon]; if (k === 1) return [[Math.floor(v[0] / 60), v[0] % 60], cases(q)]; if (k === 2) return [vm(q.dit)[0] * 60 / 1000, q.bon]; if (k === 3) return [[Math.floor(v[0] / 24), v[0] % 24], cases(q)]; return ordre(q, function (o) { return mesure(o.t, TP); }); };
R.dureesV = function (k, q) { var v = nb(q.dit), h = hs(q.dit), x; if (q.type === 'temps') return [h, [q.debut, q.fin]]; if (k === 1) { x = (v[0] + v[2]) * 60 + v[1] + v[3]; return [[Math.floor(x / 60), x % 60], cases(q)]; } x = k === 3 ? h[0] - h[1] : v[0] * v[1]; return [[Math.floor(x / 60), x % 60], cases(q)]; };
R.pbDureeV = function (k, q) { var v = nb(q.dit), h = hs(q.dit)[0], m = (net(q.dit).match(/\d+(?= min)/g) || []).map(Number), x; if (k === 1) return [(v[0] + v[1]) * 7, q.bon]; if (k === 2) return [v[1] - v[0], q.bon]; if (k === 3) return [Math.ceil(v[0] / 100), q.bon]; x = k ? h - m[0] - m[1] : h + m[0] + m[1]; return [[Math.floor(x / 60), x % 60], cases(q)]; };

/* ---------- les angles et les figures ---------- */
function sorte(a) { return a < 90 ? 'aigu' : a === 90 ? 'droit' : a === 180 ? 'plat' : 'obtus'; }
// l'angle dessiné, mesuré sur le tracé
function trace(v) { var m = /class="[^"]*angle[^"]*"[^>]* d="M([\d.-]+) ([\d.-]+)L([\d.-]+) ([\d.-]+)L([\d.-]+) ([\d.-]+)"/.exec(v), z = m && m.slice(1).map(Number), a = z && Math.abs(Math.atan2(z[3] - z[1], z[0] - z[2]) - Math.atan2(z[3] - z[5], z[4] - z[2])) * 180 / Math.PI; return z ? Math.round(a > 180.5 ? 360 - a : a) : +/data-a="(\d+)"/.exec(v)[1]; }
R.anglesV = function (k, q) { var v = nb(q.dit); if (k === 0) return [sorte(trace(q.vue)), nom(q)]; if (k === 1) return [sorte(v[0]), nom(q)]; if (k === 2) return plusPres(q, trace(q.vue) * 1000); if (k === 3) return [90 - v[0], q.bon]; return [v[0] * 360 / 12, q.bon]; };
R.rapporteurV = function (k, q) { return [[q.bon < 90 ? 'aigu' : 'obtus', true], [/aigu/.test(q.aide) ? 'aigu' : 'obtus', q.tourne + q.bon <= 180 && q.tourne >= -40]]; };
R.tracerAngleV = function (k, q) { var v = nb(q.dit); return [v.length ? v[0] : /moitié/.test(q.dit) ? 45 : /et demi/.test(q.dit) ? 135 : 180 / 3, q.bon]; };
R.trianglesV = function (k, q) {
  var v = nb(q.dit); if (q.type === 'arcs') { var n = [q.a, q.b, q.c], u = n.filter(function (x, i) { return n.indexOf(x) === i; }).length; return [[v[0], v[1], true], [q.b, q.a, k === 0 ? u === 1 : k === 1 ? u === 2 : u === 3 || /arc/.test(q.aide)]]; }
  if (k === 2) return [/trois côtés de même/.test(q.dit) ? 'équilatéral' : /deux côtés/.test(q.dit) ? 'isocèle' : 'rectangle', nom(q)]; v.sort(function (a, b) { return a - b; }); return [v[0] + v[1] > v[2] ? 'oui' : 'non', nom(q)];
};
R.hauteurV = function (k, q) { var x = q.sommet[0]; return [[k === 3, true], [x < q.x1 || x > q.x2, k === 3 || x > q.x1 && x < q.x2]]; };
// la figure la plus précise, d'après ses sommets
function nature(p) { var n = p.length, V = p.map(function (a, i) { var b = p[(i + 1) % n]; return [b[0] - a[0], b[1] - a[1]]; }), L = V.map(function (v) { return Math.hypot(v[0], v[1]); }), par = function (a, b) { return Math.abs(a[0] * b[1] - a[1] * b[0]) < 1; }, dr = V.every(function (v, i) { var w = V[(i + 1) % n]; return Math.abs(v[0] * w[0] + v[1] * w[1]) < 1; }), eg = L.every(function (l) { return Math.abs(l - L[0]) < 0.6; }), P = [par(V[0], V[2]), n > 3 && par(V[1], V[3])]; if (n !== 4) return { 5: 'pentagone', 6: 'hexagone', 8: 'octogone' }[n]; return dr && eg ? 'carré' : dr ? 'rectangle' : eg ? 'losange' : P[0] && P[1] ? 'parallélogramme' : P[0] || P[1] ? 'trapèze' : 'rien'; }
function pol(v) { return /class="polygone" d="M([^z"]+)z"/.exec(v)[1].split('L').map(function (x) { return x.split(' ').map(Number); }); }
var VRAIS = { 'Un carré est aussi un rectangle': 0, 'Un carré est aussi un losange': 0, 'Un rectangle est toujours un carré': 1, 'Un losange a toujours quatre angles droits': 1, 'Les diagonales d’un rectangle ont la même longueur': 0, 'Les côtés opposés d’un parallélogramme sont parallèles': 0, 'Un trapèze a toujours quatre côtés égaux': 1 };
R.quadriV = function (k, q) {
  if (k === 0 || k === 3) return [nature(pol(q.vue)), nom(q)]; if (k === 1) { var t = q.dit; return [/seulement deux/.test(t) ? 'trapèze' : /pas d’angle droit/.test(t) ? 'losange' : /différentes/.test(t) ? 'rectangle' : 'carré', nom(q)]; } if (k === 2) return [q.items.map(function (o) { return VRAIS[o.t]; }), q.items.map(function (o) { return o.b; })];
  var X = function (i) { return [i % q.l, Math.floor(i / q.l)]; }, a = X(q.traits[0][0]), b = X(q.traits[0][1]), c = X(q.traits[1][1]), e = X(q.sol[0]), z = [], i; for (i = 0; i < q.l * q.h; i++) if (q.juste([i])) z.push(i); return [[a[0] + c[0] - b[0], a[1] + c[1] - b[1], z], [e[0], e[1], q.sol]];
};
R.cercleV = function (k, q) {
  var v = nb(q.dit), g; if (k === 0) return [v[0] * 2, q.bon]; if (k === 1) return [v[0] * 500, q.bon];
  if (k === 2) { g = /<(?:line|path)[^>]*class="rouge"[^>]*>/.exec(q.vue)[0]; g = (g.match(/(?:x1|y1|x2|y2)="[^"]+"/g) || []).map(function (x) { return +/"(.+)"/.exec(x)[1]; }); if (!g.length) g = nb(/d="([^"]+)"/.exec(/<path[^>]*class="rouge"[^>]*>/.exec(q.vue)[0])[1]); var au = function (x, y) { return Math.hypot(x - 120, y - 75) < 1; }, dist = Math.abs((g[2] - g[0]) * (75 - g[1]) - (120 - g[0]) * (g[3] - g[1])) / Math.hypot(g[2] - g[0], g[3] - g[1]); return [au(g[0], g[1]) || au(g[2], g[3]) ? 'rayon' : dist < 1.5 ? 'diamètre' : 'corde', nom(q)]; }
  if (k === 3) { var X = function (i) { return [i % q.l, Math.floor(i / q.l)]; }, o = X(q.sol[0]), p = X(q.sol[1]); return [[v[0], q.croix], [Math.hypot(o[0] - p[0], o[1] - p[1]), [q.sol[0]]]]; } return [v[1] < v[0] ? 'à l’intérieur du cercle' : v[1] === v[0] ? 'sur le cercle' : 'à l’extérieur du cercle', nom(q)];
};
R.construireV = function (k, q) {
  var P = {}, X = function (i) { return [i % q.l, Math.floor(i / q.l)]; }, t = [], bien = true; q.pts.forEach(function (p) { P[p[0]] = p[1]; }); var s = function (a, b) { t.push('s' + [P[a], P[b]].sort(function (x, y) { return x - y; }).join('-')); };
  q.dit.replace(/\[([A-E])([A-E])\]/g, function (x, a, b) { s(a, b); }); q.dit.replace(/centre ([A-E]) qui passe par ([A-E])/g, function (x, a, b) { t.push('c' + P[a] + '-' + P[b]); });
  if (/carré ABCD/.test(q.dit)) { s('A', 'B'); s('B', 'C'); s('C', 'D'); s('D', 'A'); bien = nature(['A', 'B', 'C', 'D'].map(function (l) { return X(P[l]).map(function (z) { return z * 10; }); })) === 'carré'; }
  (q.dit.match(/diamètre \[..\]/g) || []).forEach(function (d) { var a = X(P[d[10]]), b = X(P[d[11]]), o = X(P.A), c = X(P.B); if (a[0] + b[0] !== 2 * o[0] || a[1] + b[1] !== 2 * o[1] || Math.hypot(a[0] - o[0], a[1] - o[1]) !== Math.hypot(c[0] - o[0], c[1] - o[1])) bien = false; });
  return [[t.sort(), true], [q.etapes.map(function (e) { return e[0] + (e[0] === 's' ? [e[1], e[2]].sort(function (x, y) { return x - y; }).join('-') : e[1] + '-' + e[2]); }).sort(), bien]];
};
R.symetrieV = function (k, q) {
  var X = function (i) { return [i % q.l, Math.floor(i / q.l)]; }, a = X(q.axe[0]), b = X(q.axe[1]), u = [b[0] - a[0], b[1] - a[1]], n2 = u[0] * u[0] + u[1] * u[1], S = [].concat.apply([], q.traits).filter(function (x, i, t) { return t.indexOf(x) === i; });
  var I = S.map(function (i) { var p = X(i), t = ((p[0] - a[0]) * u[0] + (p[1] - a[1]) * u[1]) / n2, h = [a[0] + t * u[0], a[1] + t * u[1]]; return Math.round((2 * h[1] - p[1]) * q.l + 2 * h[0] - p[0]); }), tri = function (t) { return t.slice().sort(function (x, y) { return x - y; }); }; return [[tri(I), true], [tri(q.sol), !tri(S).some(function (x) { return I.indexOf(x) >= 0; })]];
};
R.agrandirV = function (k, q) {
  var v = nb(q.dit); if (k === 1) return [[v[0] * v[2], v[1] * v[2]], cases(q)]; if (k === 3) return ['non', nom(q)]; if (k === 4) return vrai(q, function (o) { return nb(o.t)[0] === v[0] * v[0]; });
  var X = function (i) { return [i % q.l, Math.floor(i / q.l)]; }, S = [].concat.apply([], q.traits), c = S.filter(function (x, i) { return S.indexOf(x) === i; }).map(X), e = c.map(function (p, i) { var a = c[(i + 1) % 3], b = c[(i + 2) % 3]; return [(a[0] - p[0]) * (b[0] - p[0]) + (a[1] - p[1]) * (b[1] - p[1]), p, a, b]; }).filter(function (z) { return z[0] === 0; })[0], o = X(q.croix[0]);
  return [e.slice(2).map(function (p) { return (o[1] + 2 * (p[1] - e[1][1])) * q.l + o[0] + 2 * (p[0] - e[1][0]); }).sort(), q.sol.slice().sort()];
};

/* ---------- les solides ---------- */
var FAS = { cube: [6, 12, 8], 'pavé droit': [6, 12, 8], 'pyramide à base carrée': [5, 8, 5], 'prisme à base triangulaire': [5, 9, 6], 'pyramide à base triangulaire': [4, 6, 4] };
R.solidesV = function (k, q) {
  var f = (/data-f="([^"]+)"/.exec(q.vue) || [])[1], c = FAS[f], v = nb(q.dit); if (k === 0) return [f, nom(q)]; if (k < 3) { var visible = (q.vue.match(/stroke-dasharray/g) || []).length; return [[c[/faces/.test(q.dit) ? 0 : /arêtes/.test(q.dit) ? 1 : 2], 2, 1], [q.bon, c[0] + c[2] - c[1], visible]]; }
  return [k === 3 ? (/pyramide/.test(q.dit) ? 2 * v[0] : 3 * v[0]) : 4 * somme(v.slice(0, 3)), q.bon];
};
// plier un patron de cube : chaque case reçoit la face où elle arrive
function plier(F) { var vu = {}, L = F.map(String), res = [], neg = function (v) { return v.map(function (x) { return -x; }); }; (function va(c, n, e, s) { if (vu[c] || L.indexOf(c) < 0) return; vu[c] = 1; res.push(n.map(function (x) { return x + 0 || 0; }).join()); var p = c.split(',').map(Number); va([p[0] + 1, p[1]].join(), e, neg(n), s); va([p[0] - 1, p[1]].join(), neg(e), n, s); va([p[0], p[1] + 1].join(), s, e, neg(n)); va([p[0], p[1] - 1].join(), neg(s), e, n); })(L[0], [0, 0, 1], [1, 0, 0], [0, 1, 0]); return res; }
R.patronV = function (k, q) {
  if (q.type === 'pliage') { var z = plier(q.faces); return [[6, z.filter(function (x, i) { return z.indexOf(x) === i; }).length === 6 ? 0 : 1], [z.length, q.bon]]; }
  var f = (q.vue.match(/class="face6"[^>]*/g) || []).map(function (t) { return [+/ width="([\d.]+)"/.exec(t)[1] / 11, +/ height="([\d.]+)"/.exec(t)[1] / 11].sort(function (a, b) { return a - b; }); }); if (k === 1) return [[6, 'un pavé droit'], [f.length, nom(q)]]; var v = nb(q.dit);
  if (k === 2) return [[somme(f.map(function (x) { return x[0] * x[1]; })), 2 * (v[0] * v[1] + v[0] * v[2] + v[1] * v[2])], [q.bon, q.bon]]; return [7 - nb(mots(q.vue).map(function (m) { return m.t; }).join(' '))[0], q.bon];
};

/* ---------- les données, le hasard ---------- */
// un tableau écrit : { colonnes, lignes: { nom: [cases] } }
function tab(v) { var L = v.match(/<tr>.*?<\/tr>/g).map(function (l) { return l.match(/<t[hd][^>]*>.*?<\/t[hd]>/g).map(net); }), T = { c: L[0].slice(1), l: {} }; L.slice(1).forEach(function (x) { T.l[x[0]] = x.slice(1); }); return T; }
R.tableauV = function (k, q) {
  var z = A.lireTab(q.vue), s = net(q.dit), T = { l: {} }, j; Object.keys(z).forEach(function (x) { T.c = Object.keys(z[x]); T.l[x] = T.c.map(function (c) { return z[x][c]; }); }); j = T.c.findIndex(function (c) { return s.indexOf(': ' + c) >= 0; }); var i = Object.keys(T.l).filter(function (x) { return s.indexOf(x) >= 0; })[0], S = function (x) { return somme(T.l[x].map(Number)); };
  if (k === 0) return [+T.l[i][j], q.bon]; if (k === 1) return [+T.l.CM1[j] + +T.l.CM2[j], q.bon]; if (k === 2) { var t = T.l[i]; return [[nb(q.dit)[0] - somme(t.filter(function (x) { return x !== '?'; }).map(Number)), 1], [q.bon, t.filter(function (x) { return x === '?'; }).length]]; } if (k === 3) return [[S('CM1') > S('CM2') ? 'CM1' : 'CM2', true], [nom(q), S('CM1') !== S('CM2')]]; return [Math.abs(S('CM1') - S('CM2')), q.bon];
};
R.lireCourbeV = function (k, q) {
  var M = mots(q.vue), P = (q.vue.match(/<circle class="pointc"[^>]*>/g) || []).map(function (c) { return [+/cx="([\d.]+)"/.exec(c)[1], +/cy="([\d.]+)"/.exec(c)[1]]; }), G = M.filter(function (m) { return !/h/.test(m.t); }), U = (G[0].y - G[8].y) / (nb(G[8].t)[0] - nb(G[0].t)[0]), T = {}; P.forEach(function (p) { T[net(M.filter(function (m) { return /h/.test(m.t) && Math.abs(m.x - p[0]) < 1; })[0].t)] = Math.round((G[0].y - 5 - p[1]) / U); });
  var h = net(q.dit).match(/\d+ h(?!\w)/g) || [], K = Object.keys(T), v = K.map(function (x) { return T[x]; }), mx = Math.max.apply(null, v); if (k === 0) return [T[h[0]], q.bon]; if (k === 1) return [[K[v.indexOf(mx)], 1], [net(nom(q)), v.filter(function (x) { return x === mx; }).length]]; if (k === 2) return [T[h[1]] > T[h[0]] ? 'elle monte' : T[h[1]] < T[h[0]] ? 'elle descend' : 'elle ne change pas', nom(q)]; if (k === 3) return [Math.abs(T[h[1]] - T[h[0]]), q.bon]; return [v.filter(function (x) { return x > nb(q.dit)[0]; }).length, q.bon];
};
R.courbeV = function (k, q) { var T = tab(q.vue); return [[T.c, T.l[Object.keys(T.l)[0]].map(Number)], [q.noms.map(net), q.valeurs]]; };
R.secteursV = function (k, q) {
  // chaque part est mesurée sur son arc ; la légende suit les couleurs
  var C = {}, S = q.vue.match(/<path class="secteur"[^>]*>/g).map(function (p) { var m = /L([\d.]+) ([\d.]+)A66 66 0 (\d) 1 ([\d.]+) ([\d.]+)z" fill="([^"]+)"/.exec(p).slice(1), a = Math.atan2(m[0] - 75, 75 - m[1]), b = Math.atan2(m[3] - 75, 75 - m[4]), x = (b - a) / 2 / Math.PI; x = ((x % 1) + 1) % 1; return [Math.round(x * 8) / 8, m[5]]; }); q.vue.replace(/background:([^"]+)"><\/i>([^<]+)</g, function (x, c, n) { C[n] = S.filter(function (s) { return s[1] === c; })[0][0]; });
  var N = Object.keys(C), v = nb(q.dit), qui = N.filter(function (n) { return net(q.dit).indexOf(k === 4 ? '« ' + n + ' »' : ': ' + n) >= 0; }), s = somme(N.map(function (n) { return C[n]; })), r;
  if (k === 0) { var mx = Math.max.apply(null, N.map(function (n) { return C[n]; })); r = vrai(q, function (o) { return C[o.t] === mx; }); } else if (k === 1) r = egalF(q, C[qui[0]]); else if (k === 3) r = vrai(q, function (o) { return nb(o.t)[0] === C[qui[0]] * 100; }); else r = [v[0] * somme(qui.map(function (n) { return C[n]; })), q.bon]; return [[r[0], 1, k === 4 ? 2 : k ? 1 : 0], [r[1], s, qui.length]];
};
R.moyenneV = function (k, q) { var v = nb(q.dit); if (k < 2) return [somme(q.piles) / q.piles.length, q.bon]; if (k === 2) return [somme(v) / 3, q.bon]; if (k === 3) return [4 * v[0] - v[1] - v[2] - v[3], q.bon]; return vrai(q, function (o) { return /pas forcément/.test(o.t); }); };
R.issuesV = function (k, q) { if (q.type === 'arbre') { var t = ['']; q.listes.forEach(function (l) { t = [].concat.apply([], t.map(function (x) { return l.map(function (y) { return x + '|' + y; }); })); }); return [t.filter(function (x, i) { return t.indexOf(x) === i; }).length, q.bon]; } var s = nb(q.dit)[0], c = 0, i, j; for (i = 1; i < 7; i++) for (j = 1; j < 7; j++) if (i + j === s) c++; return [c, q.bon]; };
R.chancesV = function (k, q) {
  var v = nb(q.dit); if (q.type === 'sac') return [[v[0], v[1]], [q.sol[0], q.sol[0] + q.sol[1]]]; if (k === 1) { var f = /nombre pair/.test(q.dit) ? function (x) { return x % 2 === 0; } : /un 6/.test(q.dit) ? function (x) { return x === 6; } : /plus grand que/.test(q.dit) ? function (x) { return x > v[0]; } : function (x) { return x < v[0]; }; n = [1, 2, 3, 4, 5, 6].filter(f).length; return vrai(q, function (o) { var z = nb(o.t); return z[0] === n && z[1] === 6; }); }
  if (k === 3) { var a = v[0] / (v[0] + v[1]), b = v[2] / (v[2] + v[3]); return [pres(a, b) ? 'c’est pareil' : a > b ? 'le sac A' : 'le sac B', nom(q)]; } return vrai(q, function (o) { return o.t === '1 chance sur 2'; });
};

/* ---------- les programmes ---------- */
var SENS = [[0, -1], [1, 0], [0, 1], [-1, 0]];
function suivre(q, sol) { var x = q.depart[0], y = q.depart[1], s = q.depart[2], i, e = function (l) { return l.some(function (c) { return c[0] === x && c[1] === y; }); }; for (i = 0; i < 30; i++) { if (x === q.but[0] && y === q.but[1]) return true; var o = e(q.rouges) ? sol[0] : e(q.bleues) ? sol[1] : ''; s = (s + (o === 'g' ? 3 : o === 'd' ? 1 : 0)) % 4; x += SENS[s][0]; y += SENS[s][1]; if (x < 0 || y < 0 || x >= q.l || y >= q.h) return false; } return false; }
R.conditionV = function (k, q) { var L = ['g', 'd'], T = []; L.forEach(function (a) { (q.bleues.length ? L : ['']).forEach(function (b) { if (suivre(q, [a, b])) T.push([a, b]); }); }); return [T, [q.sol]]; };
R.variableV = function (k, q) { var v = nb(q.dit), i, x, t = []; if (k === 0 || k === 2) { x = v[0]; for (i = 0; i < v[1]; i++) { x = k ? x * v[2] : x + v[2]; t.push(x); } return [t, cases(q)]; } if (k === 1) { x = v[0]; for (i = 0; i < v[1]; i++) x += v[2]; return [x, q.bon]; } if (k === 3) { x = v[v.length - 1]; return [x % 2 ? 3 * x + 1 : x / 2, q.bon]; } x = v[0]; for (i = 0; x < v[2]; i++) x += v[1]; return [i, q.bon]; };
R.boucleV = function (k, q) { if (k < 2) return Q1.boucleQ(k, q); var v = nb(q.dit), F = { 'un triangle': 3, 'un carré': 4, 'un pentagone': 5, 'un hexagone': 6, 'un octogone': 8 }; if (k === 2) return [[F[nom(q)], 360], [v[0], v[0] * v[2]]]; if (k === 3) return [v[0] * v[1], q.bon]; return [[360 / v[0], v[0]], [q.bon, F[/tracer (un \S+?),/.exec(q.dit)[1]]]]; };
