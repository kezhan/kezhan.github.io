/* Chaque question du CM1 refaite d'après ce que voit et entend l'enfant, comme refaire-ce2.js.
 * Une fonction par exercice : (k, question) → [réponse recalculée, réponse donnée]. verifier.js compare les deux sur des milliers de tirages.
 * Rien n'est repris de exos-cm1.js : les nombres sont relus dans la consigne et dans le dessin. Les décimaux se comptent en centièmes. */
'use strict';
var R = module.exports = {}, A = require('./refaire-ce1.js').outils, O = global.Exos, G = global.Gestes, FR = {}, n, d;
var seule = A.seule, nom = A.nom, cases = A.cases, compte = A.compte, total = A.total, mots = A.mots;
for (n = 1; n < 100; n++) for (d = 2; d < 101; d++) FR[O.fraction(n, d)] = [n, d];
// « 45 312 » se lit 45312 : l'espace des milliers est toujours insécable, sauf devant trois zéros écrits à la main
function net(t) { return String(t || '').replace(/<[^>]*>/g, ' ').replace(/(\d)\u00a0(?=\d{3}(?!\d))/g, '$1').replace(/(^|[^\d]) ?(1) (000)(?!\d)/g, '$1 $2$3').replace(/[\u00a0\s]+/g, ' ').trim(); }
function nb(t) { return (net(t).match(/\d+/g) || []).map(Number); }
// les nombres à virgule d'un texte, en centièmes
function c1(x) { var m = /^(\d+)(?:,(\d+))?$/.exec(x), f = m[2] || ''; if (f.length > 2) f = f.replace(/0+$/, ''); return m[1] * 100 + +(f + '00').slice(0, 2); }
function vg(t) { return (net(t).match(/\d+(?:,\d+)?/g) || []).map(c1); }
function vrai(q, f) { return [true, seule(q, f)]; }
function pres(a, b) { return Math.abs(a - b) < 1e-9; }
function val(f) { return f[0] / f[1]; }
// un calcul écrit, avec les priorités ; les nombres à virgule compris
function ev(t) { return net(t).replace(/[\s()]/g, '').split(/(?=[+−])/).reduce(function (s, x) { var m = /^([+−]?)(.+)$/.exec(x), v = m[2].split(/([×÷])/).reduce(function (p, y, i, T) { y = i % 2 ? y : +y.replace(',', '.'); return i % 2 ? p : i ? T[i - 1] === '×' ? p * y : p / y : y; }, 0); return m[1] === '−' ? s - v : s + v; }, 0); }
// une égalité à trou : tous les nombres essayés, un seul convient
function trou(q, max) { var e = net(q.vue).replace(/<[^>]*>/g, '').replace(/\ba\b|\bg\b/, '?').split('='), t = [], i, D = q.type === 'virgule' ? 100 : 1; for (i = 0; i <= (max || 3000); i++) { var x = String(i / D).replace('.', ','); if (Math.abs(ev(e[0].replace('?', x)) - ev(e[1].replace('?', x))) < 1e-9) t.push(i); } return [t, [q.bon]]; }
// un nombre en toutes lettres
var ML = { un: 1, une: 1, deux: 2, trois: 3, quatre: 4, cinq: 5, six: 6, sept: 7, huit: 8, neuf: 9, dix: 10, onze: 11, douze: 12, treize: 13, quatorze: 14, quinze: 15, seize: 16, vingt: 20, vingts: 20, trente: 30, quarante: 40, cinquante: 50, soixante: 60 };
function enLettres(t) { var T = 0, u = 0; t.trim().split('-').forEach(function (m) { if (m === 'et') return; if (m === 'mille') { T += (u || 1) * 1000; u = 0; } else if (/^cents?$/.test(m)) u = (u || 1) * 100; else if (/^vingts?$/.test(m) && u % 100 === 4) u += 76; else if (ML[m]) u += ML[m]; else u = NaN; }); return T + u; }
var RANG = { 'centaine de milliers': 1e5, 'dizaine de milliers': 1e4, millier: 1000, centaine: 100, dizaine: 10, 'unité': 1, 'dixième': 0.1, 'centième': 0.01 };
function vrac(t) { var s = 0; net(t).replace(/(\d+) (centaines? de milliers|dizaines? de milliers|milliers?|centaines?|dizaines?|unités?|dixièmes?|centièmes?)/g, function (x, a, m) { s += a * RANG[m.replace(/^(\S+?)s( |$)/, '$1$2')]; }); return Math.round(s * 100) / 100; }
function ordre(q, f) { var v = q.bon.map(function (i) { return f(q.items[i]); }); if (/décroissant/.test(q.dit)) v.reverse(); return [true, v.length === q.items.length && v.every(function (x, i) { return x === x && (!i || x > v[i - 1]); })]; }
function fracs(t) { return (net(t).match(/\d+\/\d+/g) || []).map(function (x) { return x.split('/').map(Number); }); }
// les fractions dessinées l'une sur l'autre, et ce qu'il y a autour : « 3 + 4/10 » ; un point d'interrogation est NaN
function calcVue(v, x) { return v.replace(/<i class="trou">\?<\/i>/g, '?').replace(/<span class="frac"><b>([^<]*)<\/b><b>([^<]*)<\/b><\/span>/g, ' $1÷$2 ').replace(/<[^>]*>/g, ' ').replace(/\?/g, x); }
// les bandes : chaque bande est une unité
function bande(v) { var y = {}, l = 0, m = 0; (v.match(/<rect class="part[^>]*>/g) || []).forEach(function (p) { y[/ y="(\d+)"/.exec(p)[1]] = 1; l++; if (/part mise/.test(p)) m++; }); return [m, l / Object.keys(y).length]; }
function ruban(q, x) { return [[true, true], [pres(val(q.bon), x), q.unites >= x && q.unites - x < 2 && q.bon[1] % 1 === 0]]; }
// une droite graduée à compléter : les nombres écrits donnent la graduation
function graduee(q, lire, but) { var L = []; q.noms.forEach(function (x, i) { if (x) L.push([i, lire(x)]); }); var p = (L[L.length - 1][1] - L[0][1]) / (L[L.length - 1][0] - L[0][0]), f = function (i) { return L[0][1] + (i - L[0][0]) * p; }, i = (but - L[0][1]) / p + L[0][0]; return [[Math.round(i), true, true], [q.bon, Math.abs(i - Math.round(i)) < 1e-6 && q.bon > 0 && q.bon < q.n, q.noms.length === q.n + 1 && !q.noms[q.bon] && L.length > 1 && L.every(function (z) { return pres(f(z[0]), z[1]); }) && q.valeurs.every(function (t, j) { return Math.abs(lire(t) - f(j)) < 1e-6; })]]; }
function un(x) { var f = /^(\d+)\/(\d+)$/.exec(x); return f ? f[1] / f[2] : c1(net(x)) / 100; }
function comparer(q, x, y) { return [x < y ? '<' : x > y ? '>' : '=', nom(q)]; }

/* ---------- les nombres ---------- */
R.relationQ = function (k, q) { var v = nb(q.dit); return [[v[0] / 1000, v[0] / 100, v[0] / v[1], v[0] * 1000 + v[1] * 10, v[0] * 10000 + v[1] * 100][k], q.bon]; };
R.ecrituresQ = function (k, q) { if (q.type === 'nombre') return [enLettres(net(q.vue)), q.bon]; var x = nb(q.dit)[0]; return vrai(q, function (o) { return (k === 2 ? enLettres(o.t) : ev(o.t)) === x; }); };
R.valeurQ = function (k, q) { var v = nb(q.dit), p = RANG[(/(centaines de milliers|dizaines de milliers|milliers|centaines|dizaines|unités)(?= (?:\?|en tout))/.exec(net(q.dit)) || ['', ''])[1].replace(/^(\S+?)s( |$)/, '$1$2')], s = String(v[0]); if (k === 0) return [Math.floor(v[0] / p) % 10, q.bon]; if (k === 1) return [[v[1] * Math.pow(10, s.length - 1 - s.indexOf(v[1])), s.indexOf(v[1])], [q.bon, s.lastIndexOf(v[1])]]; if (k === 2) return [Math.floor(v[0] / p), q.bon]; if (k === 3) return [vrac(q.dit), q.bon]; v = nb(q.vue).sort(); if (/grand/.test(q.dit)) v.reverse(); return [[+v.join(''), 6], [q.bon, v.length]]; };
R.comparerQ = function (k, q) { var v = nb(q.dit); if (k < 2) return comparer(q, v[0], v[1]); return vrai(q, function (o) { var z = nb(o.t); return k === 2 ? z[0] <= v[0] && v[0] <= z[1] : k === 3 ? z[0] === v[0] - 1 && z[1] === v[0] + 1 : z[0] > v[0] && z[0] < v[1]; }); };
R.rangerQ = function (k, q) { return ordre(q, function (o) { return nb(o.t)[0]; }); };
R.droiteQ = function (k, q) { return graduee(q, function (x) { return nb(x)[0]; }, nb(q.dit)[0]); };
R.suiteQ = function (k, q) { var t = mots(q.vue).map(function (m) { return m.t === '?' ? NaN : nb(m.t)[0]; }), i = t.findIndex(function (x) { return x !== x; }), T = []; for (n = -20000; n <= 20000; n++) if (n) { var o = i > 1 ? t[0] - 0 : NaN; if (i > 1 ? t[1] - t[0] === n && t.every(function (x, j) { return x !== x || x === o + j * n; }) : t[3] - t[2] === n && t.every(function (x, j) { return x !== x || x === t[3] - (3 - j) * n; })) T.push((i > 1 ? o : t[3] - 3 * n) + i * n); } return [T, [q.bon]]; };
R.arrondiQ = function (k, q) { var v = nb(q.dit), x = k < 3 ? v[0] : k === 3 ? v[0] + v[1] : v[0] * v[1], e = q.options.map(function (o) { return Math.abs(nb(o.t)[0] - x); }), m = Math.min.apply(null, e); return [[e.indexOf(m), 1, true], [q.bon, e.filter(function (y) { return y === m; }).length, k < 3 || m < 0.07 * x]]; };

/* ---------- les fractions ---------- */
R.fracPlusQ = function (k, q) { if (q.type === 'rubans') return ruban(q, val(fracs(q.dit)[0])); if (k === 3) return [bande(q.vue), cases(q)]; if (k === 4) { var v = nb(q.dit); return vrai(q, function (o) { return pres(val(FR[o.n]), v[1] / v[0]); }); } var b = bande(q.vue); return vrai(q, function (o) { return pres(val(FR[o.n]), val(b)); }); };
R.fracEntQ = function (k, q) { if (k === 0) { var f = fracs(q.dit)[0]; return [[Math.floor(val(f)), f[0] % f[1], f], cases(q).concat([bande(q.vue)])]; } if (k < 3) { var e = calcVue(q.vue, '#').split('='), t = []; for (n = 0; n < 300; n++) if (pres(ev(e[0].replace('#', n)), ev(e[1].replace('#', n)))) t.push(n); return [t, [q.bon]]; } f = fracs(q.dit)[0]; if (k === 3) return vrai(q, function (o) { var z = nb(o.t); return z[0] < val(f) && val(f) < z[1]; }); return vrai(q, function (o) { var z = o.n.split(' plus '); return pres(+z[0] + val(FR[z[1]]), val(f)) && pres(ev(calcVue(o.v)), val(f)); }); };
R.compFracQ = function (k, q) { if (k === 3) return ordre(q, function (o) { return o.t ? 1 : val(FR[o.n]); }); var m = /entre (\S+) et (\S+)/.exec(net(q.dit)); return comparer(q, un(m[1]), un(m[2])); };
R.egalFracQ = function (k, q) { var f = fracs(q.dit)[0]; if (q.type === 'rubans') { var z = ruban(q, val(f)); z[0].push(true); z[1].push(pres(val(bande(q.vue)), val(f)) && q.bon[1] % f[1] === 0 && q.bon[1] > f[1]); return z; } if (k < 3) { var e = calcVue(q.vue, '#').split('='), t = []; for (n = 0; n < 300; n++) if (pres(ev(e[0]), ev(e[1].replace('#', n)))) t.push(n); return [t, [q.bon]]; } return vrai(q, function (o) { return pres(val(FR[o.n]), val(f)); }); };
R.fracDroiteQ = function (k, q) { return graduee(q, un, un(/sur (\S+)\.$/.exec(q.dit)[1])); };
R.addFracQ = function (k, q) { var f = fracs(q.dit), x = / − /.test(q.dit) || /reste/.test(q.dit) ? val(f[0]) - val(f[1]) : val(f[0]) + val(f[1]); if (q.type === 'rubans') return ruban(q, x); if (k === 3) return [[Math.round(x * f[0][1]), Math.round((x - 1) * f[0][1])], cases(q)]; return vrai(q, function (o) { return pres(val(FR[o.n]), x); }); };

/* ---------- les nombres à virgule ---------- */
R.deciQ = function (k, q) { if (q.type === 'carre') { var x = val(fracs(q.dit)[0]) * 100; return [[Math.round(x), true], [q.bon, q.unites * 100 >= x]]; } if (k === 3) return [Math.round(vrac(q.dit.split(':')[0]) * 100), q.bon]; var e = calcVue(q.vue, '#').split('='), t = []; for (n = 0; n < 200; n++) if (pres(ev(e[0]), ev(e[1].replace('#', n)))) t.push(n); return [t, [q.bon]]; };
function pieges(q) { return q.pieges.every(function (p) { return p[0] !== q.bon && p[0] % 1 === 0 && p[1]; }); }
R.virguleQ = function (k, q) { if (k === 3) { var x = vg(q.dit)[0] / 100; return vrai(q, function (o) { return pres(val(FR[o.n]), x); }); } return [[Math.round(ev(calcVue(q.vue)) * 100), true], [q.bon, pieges(q)]]; };
function tableau(q, s) { return q.chiffres / Math.pow(10, q.chiffres.length + s - q.entiers); }
function coulisse(q, but) { var t = []; for (n = 0; n <= q.entiers + q.apres - q.chiffres.length; n++) if (Math.abs(tableau(q, n) - but) < 1e-9) t.push(n); return [t.concat([true]), [q.bon, q.depart !== q.bon]]; }
R.deciValQ = function (k, q) { if (k === 0) { var x = vg(q.dit)[0]; return [Math.floor(x / (/unités/.test(q.dit) ? 100 : /dixièmes/.test(q.dit) ? 10 : 1)) % 10, q.bon]; } if (k === 1) { var c = /que le (\d)/.exec(q.dit)[1], t = []; for (n = 0; n <= q.entiers + q.apres - q.chiffres.length; n++) if (q.chiffres[q.entiers - (/unités/.test(q.dit) ? 1 : 0) - n] === c) t.push(n); return [t.concat([1]), [q.bon, q.chiffres.split(c).length - 1]]; } if (k === 3) { var v = nb(q.dit)[0]; return coulisse(q, v / (/dixièmes/.test(q.dit) ? 10 : 100)); } return [[Math.round(vrac(q.dit.split(':')[1]) * 100), true], [q.bon, pieges(q)]]; };
R.deciCompQ = function (k, q) { var m = /entre (\S+) et (\S+)/.exec(net(q.dit)); return comparer(q, c1(m[1]), c1(m[2])); };
R.deciRangQ = function (k, q) { if (k < 3) return ordre(q, function (o) { return vg(o.t)[0]; }); var v = vg(q.dit); return vrai(q, function (o) { var z = vg(o.t); return k === 3 ? z[0] > v[0] && z[0] < v[1] : z[0] < v[0] && v[0] < z[1] && z[1] - z[0] === 10; }); };
R.deciDroiteQ = function (k, q) { return graduee(q, function (x) { return vg(x)[0]; }, vg(q.dit)[0]); };
R.deciFoisQ = function (k, q) { if (q.type === 'virgule') return [[Math.round(ev(q.vue) * 100), true], [q.bon, pieges(q)]]; var m = /(\d+) fois plus (grand|petit) que ([\d,]+)/.exec(net(q.dit)), x = c1(m[3]) / 100, z = coulisse(q, m[2] === 'grand' ? x * m[1] : x / m[1]); z[0].push(true); z[1].push(Math.abs(tableau(q, q.depart) - x) < 1e-9); return z; };

/* ---------- de tête ---------- */
R.tablesQ = function (k, q) { if (k === 1) return trou(q, 100); var v = nb(q.dit); if (k === 3) return [[Math.floor(v[1] / v[0]), v[1] % v[0]], cases(q)]; return [ev(q.vue), q.bon]; };
R.multiplesQ = function (k, q) { var m = nb(q.dit); if (q.type === 'choix') return vrai(q, function (o) { return o.t % m[0] === 0; }); if (k === 3) { n = m[1] + 1; while (n % m[0]) n++; return [n, q.bon]; } return [q.items.map(function (o) { return o.t % m[0] ? 1 : 0; }), q.items.map(function (o) { return o.b; })]; };
R.fois10Q = function (k, q) { return k === 3 ? (function () { var e = net(q.vue).split('='), t = [1, 10, 100, 1000, 10000].filter(function (x) { return ev(e[0].replace('?', x)) === ev(e[1]); }); return [t, [q.bon]]; })() : [ev(q.vue), q.bon]; };
R.doublesQ = function (k, q) { var v = nb(q.dit); return k === 0 ? [v[0] * 2, q.bon] : k === 1 ? [v[0] / 2, q.bon] : k === 2 ? [v[0] / 4, q.bon] : k === 3 ? trou(q, 60) : [[v[0] * 50, true], [q.bon, pieges(q)]]; };
R.compUnQ = function (k, q) { var v = vg(q.dit); return [[k === 4 ? v[1] - v[0] : v[1] - v[0], true], [q.bon, pieges(q)]]; };
R.addTeteQ = function (k, q) { return [[Math.round(ev(q.vue) * (q.type === 'virgule' ? 100 : 1)), true], [q.bon, q.type !== 'virgule' || pieges(q)]]; };
R.foisTeteQ = function (k, q) { return [ev(q.vue), q.bon]; };

/* ---------- les opérations posées ---------- */
function posees(q, t, moins) { var u = q.nombres.map(function (x) { return c1(x); }); return [[t, moins ? '−' : '+', moins ? t[0] - t[1] : total(t), true], [u, q.op, q.bon, u.every(function (x) { return x > 0; }) && q.bon > 0]]; }
R.poseeQ = function (k, q) { return posees(q, vg(q.dit), / − /.test(q.dit)); };
R.deciAddQ = function (k, q) { return posees(q, vg(q.dit)); };
R.deciSousQ = function (k, q) { return posees(q, vg(q.dit), true); };
R.foisPoseeQ = function (k, q) { var v = nb(q.dit), L = q.lignes.map(function (l) { return +l.slice(1).map(function (c) { return c && typeof c === 'object' ? c.r ? '' : c.b : c; }).join(''); }), u = v[1] % 10; return k < 2 ? [[v[0], v[1], v[0] * v[1]], L.slice(1)] : [[v[0], v[1], v[0] * u, v[0] * (v[1] - u), v[0] * v[1]], L]; };
R.divisionQ = function (k, q) { var v = nb(q.dit); return [[v[0], v[1], [Math.floor(v[0] / v[1]), v[0] % v[1]]], [q.n, q.d, q.bon]]; };
R.divResteQ = function (k, q) { var v = nb(q.dit); return k === 0 ? [[Math.floor(v[0] / v[1]), v[0] % v[1]], cases(q)] : k === 4 ? [/boites/.test(q.dit) ? v[0] * v[1] + v[2] : v[0] * v[1] + v[2], q.bon] : [[0, Math.ceil(v[0] / v[1]), Math.floor(v[0] / v[1]), v[0] % v[1]][k], q.bon]; };

/* ---------- les problèmes ---------- */
// le schéma : les longueurs des barres disent la même chose que les nombres ; la case à trouver porte le « ? »
function schema(q, x) { return [[x, 1, true], [q.bon, q.bons.filter(function (t) { return t === '?'; }).length, q.etiquettes.every(function (t, i) { return q.etiquettes.indexOf(t) === i; }) && q.bons.every(function (t) { return q.etiquettes.indexOf(t) >= 0; })]]; }
function parties(q) { var v = q.bons.map(function (t) { return t === '?' ? q.bon : nb(t)[0]; }); return v; }
R.pb1Q = function (k, q) { var v = nb(q.dit), t = q.dit, x = /Combien de visiteurs/.test(t) ? v[0] + v[1] : /lui reste/.test(t) ? v[0] - v[1] : /avant l’été/.test(t) ? v[1] - v[0] : /en a [\d\u00a0]+ de plus\./.test(t) ? v[0] + v[1] : /C’est [\d\u00a0]+ de plus qu[e’]/.test(t) ? v[0] - v[1] : NaN, z = schema(q, x), p = parties(q); z[0].push(true); z[1].push(k < 3 ? p[0] === p[1] + p[2] : p[1] === p[0] + p[2]); return z; };
R.pb2Q = function (k, q) { var v = nb(q.dit); return [[v[0] - v[1] + v[2], v[0] - v[1] - v[2], v[0] + v[0] + v[1], v[0] * v[1] + v[2], (v[0] - v[2]) / v[1]][k], q.bon]; };
R.pb3Q = function (k, q) { var v = nb(q.dit); if (k < 2) { var z = schema(q, k ? v[1] / v[0] : v[0] * v[1]), p = parties(q); z[0].push(p[0], v[0]); z[1].push(p[1] * v[0], q.barres[1].cases.length); return z; } return [k === 2 ? v[0] / v[1] : k === 3 ? v[0] * v[1] : v[0] * v[1] * v[2], q.bon]; };
R.pb4Q = function (k, q) { var v = nb(q.dit); if (k < 3) { var z = schema(q, k ? v[0] / v[1] : v[0] * v[1]), p = parties(q); z[0].push(p[1], v[1]); z[1].push(p[0] * v[1], q.barres[2].cases.length); return z; } return [k === 3 ? v[1] / v[0] : v[0] + v[0] * v[1], q.bon]; };
R.pb6Q = function (k, q) { var v = nb(q.dit), i, j, s = 0; if (k < 2) return [v.reduce(function (a, b) { return a * b; }), q.bon]; if (k === 2) { var t = {}; for (i = 100; i < 1000; i++) if (String(i).split('').sort().join() === v.slice(0, 3).map(String).sort().join()) t[i] = 1; return [Object.keys(t).length, q.bon]; } if (k === 3) { for (i = 0; i < v[0]; i++) for (j = 0; j < i; j++) s++; return [s, q.bon]; } var T = []; for (i = 0; i <= v[0]; i++) if (4 * i + 2 * (v[0] - i) === v[1]) T.push(i); return [T, [q.bon]]; };
R.inconnueQ = function (k, q) { if (k < 3) return trou(q); var v = nb(q.dit), t = []; for (n = 0; n < 1000; n++) if (k === 3 ? n * v[0] + v[1] === v[2] : 2 * n + v[1] === v[0]) t.push(n); return [t, [q.bon]]; };
R.motifQ = function (k, q) { var c = q.vue.split('class="etape6"').slice(1).map(function (g) { return compte(g.split('</g>')[0], /<rect/g); }), f = nb(q.dit)[0], a = c[1] - c[0], b = c[2] - c[1], x; if (a === b) x = c[0] + (f - 1) * a; else if (c.join() === '1,4,9') x = f * f; else if (c.join() === '1,3,6') { x = 0; for (n = 1; n <= f; n++) x += n; } return [x, q.bon]; };
var MULTIPLIE = /^(?:Un kilo de pommes|Un paquet contient|Un robinet|Il faut \d+ œufs)/;
R.proporQ = function (k, q) { if (q.type === 'tri') return [q.items.map(function (o) { return MULTIPLIE.test(o.t) ? 0 : 1; }), q.items.map(function (o) { return o.b; })]; if (k === 3) { var v = nb(q.dit); return [v[3] === 2 * v[1] && v[5] === v[4] * v[1] ? 'Oui' : 'Non', nom(q)]; } return [MULTIPLIE.test(q.dit) ? 'Oui, on peut multiplier' : 'Non, ça ne marche pas', nom(q)]; };
R.recetteQ = function (k, q) { var v = nb(q.dit); if (k === 1) return [[v[1] * v[3] / v[0], v[2] * v[3] / v[0]], cases(q)]; return [[v[0] * v[1], 0, v[1] / v[0] * v[2], v[1] / v[0] * v[2], v[1] / v[0] * v[4]][k], q.bon]; };

/* ---------- les grandeurs ---------- */
var UN = { km: 1e6, hm: 1e5, m: 1000, dm: 100, cm: 10, mm: 1, t: 1e6, kg: 1000, g: 1, hL: 1e5, L: 1000, dL: 100, cL: 10, mL: 1 };
function grandeur(t) { var s = 0, vu = false; net(t).replace(/(\d+(?:,\d+)?) (km|hm|dm|cm|mm|m|kg|g|t|hL|dL|cL|mL|L)(?![\wà-ÿ²])/g, function (x, a, u) { vu = true; s += c1(a) * UN[u] / 100; }); return vu ? s : NaN; }
function convertie(q) { var m = /^(.+?), combien de (\w+)(?: \?|, et combien de (\w+) en plus \?)$/.exec(net(q.dit)), g = grandeur(m[1]); if (m[3]) return [[Math.floor(g / UN[m[2]]), Math.round(g % UN[m[2]] / UN[m[3]])], cases(q)]; return [[Math.round(g / UN[m[2]] * (q.type === 'virgule' ? 100 : 1)), m[2]], [q.bon, q.u]]; }
R.unitesQ = function (k, q) { return k === 4 ? ordre(q, function (o) { return grandeur(o.t); }) : convertie(q); };
R.masseQ = function (k, q) { if (k < 3) return convertie(q); if (k === 3) return ordre(q, function (o) { return grandeur(o.t); }); var v = nb(q.dit); return [v[0] * v[1] + v[2], q.bon]; };
R.contenancesQ = function (k, q) { if (k < 3) return convertie(q); if (k === 3) return ordre(q, function (o) { return grandeur(o.t); }); var m = /de (\d+ cL).*avec (\d+ L)/.exec(net(q.dit)); return [grandeur(m[2]) / grandeur(m[1]), q.bon]; };
R.mesurerQ = function (k, q) { return [[true, true], [q.bon % 1 === 0 && q.bon > 0 && q.bon <= 66 && q.bon % 10 !== 0, q.decale !== 0 && Math.abs(q.decale) < 3]]; };
function plan(q) { return q.vue.match(/fill="#d9edc9"/) && /d="M([^"]+)z"/.exec(q.vue)[1].split('L').map(function (p) { return p.split(' ').map(Number); }); }
R.perimetreQ = function (k, q) { var P = plan(q), v = nb(mots(q.vue).map(function (m) { return m.t; }).join(' ; ')), d = nb(q.dit), D = A.droits(P); if (k === 0) return [[total(v), P.length], [q.bon, v.length]]; if (k === 1) return [[2 * total(v), 4], [q.bon, D]]; if (k === 2) return [[/côtés de/.test(q.dit) ? 4 * d[0] : d[0] / 4, 4], [q.bon, D]]; if (k === 3) return [[d[0] / 2 - v[0], 4], [q.bon, D]]; var e = P.map(function (p, i) { return A.longueur(p, P[(i + 1) % 6]); }), r = v.map(function (x, i) { return i; }); return [[total(v), 6, true], [q.bon, v.length, v[0] + v[2] === v[4] && v[1] + v[3] === v[5] && P.every(function (p, i) { var b = P[(i + 1) % 6]; return p[0] === b[0] || Math.abs(p[1] - b[1]) < 0.01; }) && r.length === 6 && e.every(function (x) { return x > 20; })]]; };
function carreaux(v) { return compte(v, /class="plein"/g) + compte(v, /class="demi"/g) / 2; }
R.aireQ = function (k, q) { if (k === 2) { var f = q.vue.split('<svg').slice(1).map(carreaux); return [f[0] === f[1] ? 'elles ont la même aire' : f[0] > f[1] ? 'la jaune' : 'la bleue', nom(q)]; } if (k === 3) { var x = {}, y = {}; q.vue.replace(/class="plein" x="(\d+)" y="(\d+)"/g, function (m, a, b) { x[a] = 1; y[b] = 1; }); var s = /viewBox="0 0 (\d+) (\d+)"/.exec(q.vue); return [[Object.keys(x).length * Object.keys(y).length, (s[1] - 6) / 30 * ((s[2] - 6) / 30)], [q.bon, q.bon]]; } return [carreaux(q.vue), q.bon]; };
var TOUR = /clôture|ruban|tour d’un lac|ncadrer/;
R.airePerQ = function (k, q) { if (k === 0) return [q.items.map(function (o) { return TOUR.test(o.t) ? 0 : 1; }), q.items.map(function (o) { return o.b; })]; var v = nb(q.dit.replace(/²/g, '')), s = q.sol, a = {}, p = 0, vu = [s[0]], i; s.forEach(function (x) { a[x] = 1; }); s.forEach(function (x) { [[x - 1, x % q.l > 0], [x + 1, x % q.l < q.l - 1], [x - q.l, true], [x + q.l, true]].forEach(function (y) { if (!y[1] || !a[y[0]]) p++; else if (vu.indexOf(y[0]) < 0) vu.push(y[0]); }); }); for (i = 0; i < 40; i++) vu.slice().forEach(function (x) { [[x - 1, x % q.l > 0], [x + 1, x % q.l < q.l - 1], [x - q.l, true], [x + q.l, true]].forEach(function (y) { if (y[1] && a[y[0]] && vu.indexOf(y[0]) < 0) vu.push(y[0]); }); }); return [[v[0], k === 1 ? 0 : v[1], v[0], k === 1 ? p : v[1]], [q.aire, q.perimetre, s.length, p]]; };
function prix(t) { var m = /(\d+)(?:,(\d\d))? ?€/.exec(net(t)); return m ? m[1] * 100 + +(m[2] || 0) : NaN; }
R.ticketQ = function (k, q) { var L = q.vue.split('<span>').slice(1).map(function (x) { return [net(/<i>(.*?)<\/i>/.exec(x)[1]), prix(/<u>(.*?)<\/u>/.exec(x)[1])]; }), T = {}, s = 0; L.forEach(function (l) { if (/^(total|billet)$/.test(l[0])) T[l[0]] = l[1]; else if (l[1] === l[1]) s += l[1]; }); return [[k === 3 ? L[0][1] * parseInt(L[1][0], 10) : k === 2 ? T.billet - s : k === 4 ? T.total - s : s, k === 2 ? s : 0, true], [q.bon, k === 2 ? T.total : 0, pieges(q)]]; };

/* ---------- les durées ---------- */
function hm(t) { var m = /(\d+) ?h(?: (\d+))?/.exec(t); return m ? m[1] * 60 + +(m[2] || 0) : NaN; }
function heures(t) { return (net(t).match(/\d+ h(?: \d+)?/g) || []).map(hm); }
function duree(t) { var h = /(\d+) heures?/.exec(t), m = /(\d+) minutes?/.exec(t); return (h ? h[1] * 60 : 0) + (m ? +m[1] : 0); }
R.heureQ = function (k, q) { if (q.type === 'aiguilles') return [heures(q.dit)[0] % 720, q.bon[0] % 12 * 60 + q.bon[1]]; var c = cases(q); return [A.lireMontre(q.vue) + (/après-midi/.test(q.dit) ? 720 : 0), c[0] * 60 + c[1]]; };
var EN = { heure: 3600, minute: 60, seconde: 1, jour: 86400 }, DITES = { 'Une demi-heure': 30, 'Un quart d’heure': 15, 'Trois quarts d’heure': 45, 'Une heure et demie': 90, 'Deux heures et quart': 135, 'Une heure et quart': 75, 'Deux heures et demie': 150 };
R.uniteDureeQ = function (k, q) { var t = net(q.dit); if (k === 3) return [DITES[t.split(',')[0]], q.bon]; if (k === 4) return vrai(q, function (o) { return hm(net(o.t)) === DITES[t.split(',')[0]]; }); var s = 0, d = t.split(', combien')[0]; d.replace(/(\d+) (heure|minute|seconde|jour)/g, function (x, a, u) { s += a * EN[u]; }); if (k < 2) return [s / EN[/combien (?:de |d’)(\w+?)s \?/.exec(t)[1]], q.bon]; var u = [/(heure|jour|minute)s enti/.exec(t)[1], /combien (?:de |d’)(\w+?)s en plus/.exec(t)[1]]; return [[Math.floor(s / EN[u[0]]), s % EN[u[0]] / EN[u[1]]], cases(q)]; };
R.dureesQ = function (k, q) { var h = heures(q.dit); return [h, [q.debut, q.fin]]; };
R.pbDureeQ = function (k, q) { var h = heures(q.dit)[0], t = net(q.dit), c = cases(q), x = k === 4 ? (function () { var m = t.split('.'); return duree(m[0]) + duree(m[1]); })() : k < 2 ? h + duree(t.split('dure ')[1]) : h - duree(t.split('. ').filter(function (z) { return /a duré|a fallu/.test(z); })[0]); return [x, c[0] * 60 + c[1]]; };

/* ---------- la géométrie ---------- */
function ouvertures(v) { return (v.match(/class="angle" d="M[^"]+"/g) || []).map(function (d) { var p = d.slice(18, -1).split('L').map(function (x) { return x.split(' ').map(Number); }), u = Math.atan2(p[0][1] - p[1][1], p[0][0] - p[1][0]) - Math.atan2(p[2][1] - p[1][1], p[2][0] - p[1][0]); u = Math.abs(u * 180 / Math.PI) % 360; return u > 180 ? 360 - u : u; }); }
function sorte(a) { return Math.abs(a - 90) < 1 ? 'un angle droit' : a < 90 ? 'un angle aigu' : 'un angle obtus'; }
R.anglesQ = function (k, q) {
  if (k === 0) return [sorte(ouvertures(q.vue)[0]), nom(q)]; var a;
  if (k === 1) { a = ouvertures(q.vue); return [a.indexOf(Math[/plus grand/.test(q.dit) ? 'max' : 'min'].apply(null, a)), q.bon]; }
  if (k === 2) { a = ouvertures(q.vue).map(sorte); var s = /Touche l’(angle \w+)/.exec(q.dit)[1]; return [[a.indexOf('un ' + s), 1], [q.bon, a.filter(function (x) { return x === 'un ' + s; }).length]]; }
  if (k === 3) { var p = /class="marque" data-s="\w" d="M([\d.]+) ([\d.]+)/.exec(q.vue), m = mots(q.vue).sort(function (x, y) { return Math.hypot(x.x - p[1], x.y - 6 - p[2]) - Math.hypot(y.x - p[1], y.y - 6 - p[2]); })[0].t; return vrai(q, function (o) { return o.n.split(' ')[2] === m && net(o.v)[1] === m; }); }
  return ordre(q, function (o) { return ouvertures(o.v)[0]; });
};
R.anglesFaireQ = function (k, q) { if (k < 2) { var w = /Construis (un angle \w+)/.exec(q.dit)[1], b = w === 'un angle droit' ? [90, 90] : w === 'un angle aigu' ? [15, 75] : [105, 165]; return [[b, w, true], [q.entre, sorte(q.bon), q.depart < b[0] || q.depart > b[1]]]; } var M = q.modele, R1 = Math.PI / 180, ok = [0, q.bon].every(function (g) { var x = M.x + Math.cos((M.tourne + g) * R1) * 80, y = M.y - Math.sin((M.tourne + g) * R1) * 80; return x > 0 && x < 172 && y > 0 && y < 176; }); return [[0, true, true], [q.bon % 15, q.bon !== q.depart && q.bon < 166, ok && M.x > 0 && M.x < 170 && M.y > 5 && M.y < 171]]; };
function pente(l) { return (Math.atan2(l[1] - l[3], l[2] - l[0]) * 180 / Math.PI + 360) % 180; }
function ecart(a, b) { var e = Math.abs(a - b) % 180; return e > 90 ? 180 - e : e; }
function lignes(v) { return (v.match(/<line x1="[-\d.]+" y1="[-\d.]+" x2="[-\d.]+" y2="[-\d.]+"/g) || []).map(function (x) { return x.match(/"[-\d.]+"/g).map(function (y) { return +y.slice(1, -1); }); }); }
function essais(q) { var N = q.l * q.h, t = [], i, j; for (i = 0; i < N; i++) if (q.n === 1) { if (q.juste([i])) t.push([i]); } else for (j = 0; j < N; j++) if (q.juste([i, j])) t.push([i, j]); return t; }
function pt(q, i) { return [i % q.l, Math.floor(i / q.l)]; }
function droites(k, q, perp) {
  var b = perp ? 90 : 0;
  if (q.type === 'touche') { var c = q.vue.split('class="cible"').slice(1).map(function (g) { var l = lignes(g); return ecart(pente(l[0]), pente(l[1])); }), t = c.map(function (e, i) { return Math.abs(e - b) < 1 ? i : -1; }).filter(function (i) { return i >= 0; }); return [[t, true], [[q.bon], c.every(function (e, i) { return i === q.bon || Math.abs(e - b) > 12; })]]; }
  if (q.type === 'pivoter') return [[true, 0, true], [q.depart !== (q.droite + b) % 180 && ecart(q.depart, q.droite + b) >= 20, q.depart % 5 + q.droite % 5, perp === (q.sorte === 'perp') && new RegExp(perp ? 'perpendiculaire' : 'parallèle').test(q.dit) && q.depart >= 0 && q.depart < 180]];
  if (q.type === 'points') { var A1 = pt(q, q.traits[0][0]), B = pt(q, q.traits[0][1]), o = pt(q, q.croix[0]), T = []; for (n = 0; n < q.l * q.h; n++) { var p = pt(q, n), u = [B[0] - A1[0], B[1] - A1[1]], v = [p[0] - o[0], p[1] - o[1]]; if (n !== q.croix[0] && (perp ? u[0] * v[0] + u[1] * v[1] === 0 : u[0] * v[1] - u[1] * v[0] === 0)) T.push([n]); } return [[T, true], [essais(q), T.length > 0]]; }
  var L = {}; (q.vue || '').replace(/<line x1="([-\d.]+)" y1="([-\d.]+)" x2="([-\d.]+)" y2="([-\d.]+)"[^>]*data-d="(\w)"/g, function (m, a, b1, c1b, d1, z) { L[z] = pente([+a, +b1, +c1b, +d1]); }); if (L.d !== undefined) return vrai(q, function (x) { return Math.abs(ecart(L[x.t], L.d) - b) < 1; });
  var f = net(q.dit); return [/d est parallèle à f, et la droite e est perpendiculaire/.test(f) ? 'perpendiculaires' : /toutes les deux perpendiculaires à la droite f|parallèle à f, et la droite e est parallèle/.test(f) ? 'parallèles' : '?', nom(q)];
}
R.perpQ = function (k, q) { return droites(k, q, true); };
R.paraQ = function (k, q) { return droites(k, q, false); };
// le codage : combien de petits traits sur chaque côté, combien de coins droits, et ce que mesure vraiment la figure
function codage(v) { var P = A.sommetsF(v)[0], e = (v.match(/class="egal" data-n="\d"/g) || []).map(function (x) { return +x.slice(-2, -1); }), c = compte(v, /class="droit"/g), l = P.map(function (p, i) { return A.longueur(p, P[(i + 1) % P.length]); }), pareils = Math.max.apply(null, [0].concat(e.map(function (x) { return e.filter(function (y) { return y === x; }).length; }))); return { P: P, e: e, c: c, l: l, pareils: pareils }; }
function triangle(v) { var c = codage(v); return c.c ? 'rectangle' : c.pareils === 3 ? 'équilatéral' : c.pareils === 2 ? 'isocèle' : 'quelconque'; }
function mesure(v) { var c = codage(v), l = c.l.map(function (x) { return Math.round(x); }).sort(function (a, b) { return a - b; }), t = triangle(v), dr = A.droits(c.P); return t === 'rectangle' ? dr === 1 : dr === 0 && (t === 'équilatéral' ? l[2] - l[0] < 2 : t === 'isocèle' ? l[2] - l[0] > 4 && (l[1] - l[0] < 1 || l[2] - l[1] < 1) : l[1] - l[0] > 3 && l[2] - l[1] > 3); }
R.trianglesQ = function (k, q) {
  if (k === 0) return [['un triangle ' + triangle(q.vue), true], [nom(q), mesure(q.vue)]];
  if (k === 1) { var c = q.vue.split('class="cible"').slice(1), w = /triangle (\S+)\.$/.exec(q.dit)[1], t = c.map(triangle), K = A.ciblesDe(q.vue); return [[1, w, true], [t.filter(function (x) { return x === w || w === 'isocèle' && x === 'équilatéral'; }).length, t[K.indexOf(q.bon)], c.every(mesure)]]; }
  if (k < 4) { var a = pt(q, q.traits[0][0]), b = pt(q, q.traits[0][1]), T = []; for (n = 0; n < q.l * q.h; n++) { var p = pt(q, n), l = [[a, b], [a, p], [b, p]].map(function (s) { return Math.pow(s[0][0] - s[1][0], 2) + Math.pow(s[0][1] - s[1][1], 2); }), plat = (b[0] - a[0]) * (p[1] - a[1]) - (b[1] - a[1]) * (p[0] - a[0]) === 0, m = Math.max.apply(null, l); if (!plat && (k === 2 ? l[0] === l[1] || l[0] === l[2] || l[1] === l[2] : total(l) === 2 * m)) T.push([n]); } return [[T, true], [essais(q), T.length > 0]]; }
  var v = nb(q.dit); return [/équilatéral/.test(q.dit) ? 3 * v[0] : v[1] - 2 * v[0], q.bon];
};
var VRAIS = ['un carré est un rectangle particulier', 'un carré est un losange particulier', 'les côtés opposés d’un rectangle sont parallèles', 'les diagonales d’un rectangle ont la même longueur', 'les diagonales d’un losange se coupent à angle droit'];
R.quadriQ = function (k, q) {
  if (k === 0) { var c = codage(q.vue); return [c.P.length !== 4 ? '?' : c.pareils === 4 ? c.c === 4 ? 'un carré' : 'un losange' : c.c === 4 ? 'un rectangle' : '?', nom(q)]; }
  if (k === 1) { var a = pt(q, q.traits[0][0]), b = pt(q, q.traits[0][1]), T = [], i, j; for (i = 0; i < 30; i++) for (j = 0; j < 30; j++) { var s = [a, pt(q, i), b, pt(q, j)], l = s.map(function (p, x) { var z = s[(x + 1) % 4]; return Math.pow(p[0] - z[0], 2) + Math.pow(p[1] - z[1], 2); }); if (i !== j && l.every(function (x) { return x === l[0]; })) T.push([i, j]); } return [[T, true], [essais(q), T.length > 0]]; }
  if (k === 2) { var A1 = pt(q, q.traits[0][0]), B = pt(q, q.traits[0][1]), D = pt(q, q.traits[1][1]), x = A1[0] + D[0] - B[0], y = A1[1] + D[1] - B[1]; return [[[[y * q.l + x]], 0], [essais(q), (A1[0] - B[0]) * (D[0] - B[0]) + (A1[1] - B[1]) * (D[1] - B[1])]]; }
  if (k === 3) return A.bienTrie(q, function (t) { return VRAIS.indexOf(A.petitNom(t)) >= 0 ? 'vrai' : 'faux'; });
  var t = net(q.dit); return [/^J’ai 3 côtés/.test(t) ? 'un triangle équilatéral' : /aucun angle droit/.test(t) ? 'un losange' : /un côté de/.test(t) ? 'un rectangle' : 'un carré', nom(q)];
};
R.cercleQ = function (k, q) {
  if (k === 0) { var v = nb(q.dit); return [[/^Le rayon/.test(q.dit) ? v[0] * 200 : v[0] * 50, true], [q.bon, pieges(q)]]; }
  if (k === 1) { v = nb(q.dit)[0]; if (/diamètre/.test(q.dit)) v /= 2; var o = q.croix[0], c = pt(q, o), T = []; for (n = 0; n < 30; n++) { var p = pt(q, n); if (Math.pow(p[0] - c[0], 2) + Math.pow(p[1] - c[1], 2) === v * v) T.push([o, n]); } return [[T, true], [essais(q), T.length > 1]]; }
  if (k === 2) { var M = []; q.vue.replace(/data-p="(\w)"[^>]*><circle cx="([\d.]+)" cy="([\d.]+)"/g, function (m, l, x, y) { M.push([l, Math.hypot(x - 100, y - 100)]); }); var s = /exactement/.test(q.dit) ? 0 : /moins/.test(q.dit) ? -1 : 1; return vrai(q, function (o) { var e = M.filter(function (m) { return m[0] === o.t; })[0][1] - 55; return s ? e * s > 10 : Math.abs(e) < 1; }); }
  if (k === 3) { var l = lignes(q.vue.replace(/ class="dansC"/g, ''))[0], a = Math.hypot(l[0] - 60, l[1] - 60), b = Math.hypot(l[2] - 60, l[3] - 60), L = Math.hypot(l[0] - l[2], l[1] - l[3]); return [a < 1 && Math.abs(b - 50) < 1 ? 'un rayon' : Math.abs(a - 50) < 1 && Math.abs(b - 50) < 1 ? Math.abs(L - 100) < 1 ? 'un diamètre' : 'une corde' : '?', nom(q)]; }
  var r = /corde de (\d+) m/.exec(net(q.dit))[1] * 100; return vrai(q, function (o) { return c1(new RegExp(o.t + ' est à ([\\d,]+) m', 'i').exec(net(q.dit))[1]) <= r; });
};
var EUL = { cube: [6, 8, 12], 'pavé': [6, 8, 12], pyramide: [5, 5, 8], prisme: [5, 6, 9] }, NOMSOL = { cube: 'un cube', 'pavé': 'un pavé droit', pyramide: 'une pyramide', prisme: 'un prisme droit', cylindre: 'un cylindre', 'cône': 'un cône', boule: 'une boule' };
R.solidesQ = function (k, q) {
  var s = (/data-nom="([^"]+)"/.exec(q.vue || '') || [])[1], v = nb(q.dit), t = net(q.dit); if (k === 0) return [NOMSOL[s], nom(q)]; if (k === 1) return [EUL[s], cases(q)];
  if (k === 2) { var f = t.replace(/^Mes faces : |\. Qui suis-je \?$/g, ''), w = { '2 triangles et 3 rectangles': 'prisme', '1 carré et 4 triangles': 'pyramide', '6 carrés': 'cube', '2 disques, et une surface courbe autour': 'cylindre', '1 disque, et une surface courbe qui finit en pointe': 'cône' }[f]; return [w, q.bon]; }
  if (k === 3) return [[EUL[s][2] * v[0], true], [q.bon, s === (/cube/.test(q.dit) ? 'cube' : 'prisme')]];
  return [NOMSOL[/triangles, les autres sont des rectangles/.test(t) ? 'prisme' : /pointe/.test(t) ? 'pyramide' : /6 faces, mais toutes ne sont pas pareilles/.test(t) ? 'pavé' : 'cube'], nom(q)];
};
// plier pour de vrai : chaque carré garde ses deux directions dans l'espace, et l'on regarde où tombe son centre
function pliees(cs) { var vu = {}, a = {}, X = function (u, v) { return [u[1] * v[2] - u[2] * v[1], u[2] * v[0] - u[0] * v[2], u[0] * v[1] - u[1] * v[0]]; }, m = function (u) { return [-u[0], -u[1], -u[2]]; }; cs.forEach(function (c) { a[c.join()] = 1; }); (function va(x, y, e, s) { var k = x + ',' + y, z = X(e, s); if (vu[k]) return; vu[k] = z.map(function (b) { return b + 0; }).join(); if (a[x + 1 + ',' + y]) va(x + 1, y, m(z), s); if (a[x - 1 + ',' + y]) va(x - 1, y, z, s); if (a[x + ',' + (y + 1)]) va(x, y + 1, e, m(z)); if (a[x + ',' + (y - 1)]) va(x, y - 1, e, z); })(cs[0][0], cs[0][1], [1, 0, 0], [0, 1, 0]); return cs.map(function (c) { return vu[c.join()]; }); }
function cube(cs) { var f = pliees(cs); return f.length === 6 && f.every(function (x, i) { return x && f.indexOf(x) === i; }); }
R.patronQ = function (k, q) { if (k === 2 || k === 3) return require('./refaire-ce2.js').patronD(k, q); var dedans = q.faces.concat(q.places || []).every(function (c, i, t) { return c[0] >= 0 && c[1] >= 0 && c[0] < q.l && c[1] < q.h && t.every(function (d, j) { return i === j || c.join() !== d.join(); }); }) && q.l < 6 && q.h < 5; if (k === 0) return [[cube(q.faces) ? 0 : 1, true], [q.bon, dedans && pliees(q.faces).every(Boolean)]]; return [[q.places.filter(function (w) { return cube(q.faces.concat([w])); }), true, true], [q.bons, dedans, q.bons.length > 0 && q.bons.length < q.places.length]]; };
// les tours de cubes comptées dans le dessin : une face de dessus par tour, à sa hauteur
function tours(v) { var h = /data-h="(\d+)"/.exec(v)[1].split('').map(Number); return h; }
function facesVues(v) { return (v.match(/fill="#(?:ffd97a|8fd0f0|a9dfb0)"/g) || []).length; }
R.assemblerQ = function (k, q) { var h = tours(q.vue), s = total(h); if (k === 2) return vrai(q, function (o) { return (o.v.match(/<rect[^>]*fill="([^"]+)"/g) || []).map(function (x) { return /#fff/.test(x) ? 0 : 1; }).join() === h.map(function (x) { return x ? 1 : 0; }).join(); }); return [[k === 4 ? 27 - s : s, s, true], [q.bon, facesVues(q.vue), O.visible(h)]]; };
// les lettres : on retourne le tracé, et on regarde s'il se superpose
function trace(d) { var P = [], c = [0, 0], deb = c; d.replace(/([MLHVAzZ])([-\d. ]*)/g, function (m, o, a) { var t = (a.match(/-?[\d.]+/g) || []).map(Number), i; function va(x, y) { for (i = 0; i <= 40; i++) P.push([c[0] + (x - c[0]) * i / 40, c[1] + (y - c[1]) * i / 40]); c = [x, y]; } if (o === 'M') { c = deb = [t[0], t[1]]; t.splice(0, 2); } if (o === 'z') va(deb[0], deb[1]); else if (o === 'H') t.forEach(function (x) { va(x, c[1]); }); else if (o === 'V') t.forEach(function (y) { va(c[0], y); }); else if (o === 'A') for (var j = 0; j < t.length; j += 7) { arc(c, t.slice(j, j + 7)).forEach(function (p) { P.push(p); }); c = [t[j + 5], t[j + 6]]; } else for (j = 0; j < t.length; j += 2) va(t[j], t[j + 1]); }); return P; }
function arc(a, t) { var x = (a[0] - t[5]) / 2, y = (a[1] - t[6]) / 2, rx = t[0], ry = t[1], l = x * x / rx / rx + y * y / ry / ry; if (l > 1) { rx *= Math.sqrt(l); ry *= Math.sqrt(l); } var k = Math.sqrt(Math.max(0, (rx * rx * ry * ry - rx * rx * y * y - ry * ry * x * x) / (rx * rx * y * y + ry * ry * x * x))) * (t[3] === t[4] ? -1 : 1), cx = k * rx * y / ry, cy = -k * ry * x / rx, X = cx + (a[0] + t[5]) / 2, Y = cy + (a[1] + t[6]) / 2, u = Math.atan2((y - cy) / ry, (x - cx) / rx), w = Math.atan2((-y - cy) / ry, (-x - cx) / rx) - u; if (t[4] && w < 0) w += 2 * Math.PI; if (!t[4] && w > 0) w -= 2 * Math.PI; var P = []; for (var i = 0; i <= 60; i++) P.push([X + rx * Math.cos(u + w * i / 60), Y + ry * Math.sin(u + w * i / 60)]); return P; }
var MEMO = {};
function pli(v, axe) { var d = /data-l="\w"><path d="([^"]+)"/.exec(v)[1], c = d + axe; if (c in MEMO) return MEMO[c]; var P = trace(d); return (MEMO[c] = P.every(function (p) { var r = axe === 'v' ? [100 - p[0], p[1]] : [p[0], 100 - p[1]]; return P.some(function (s) { return Math.hypot(s[0] - r[0], s[1] - r[1]) < 2.6; }); })); }
R.axesQ = function (k, q) {
  if (k === 0) { var x = /class="axe" data-x="(\w)" d="([^"]+)"/.exec(q.vue); return [[pli(q.vue, x[1]) ? 'Oui' : 'Non', x[1]], [nom(q), /^M50/.test(x[2]) ? 'v' : 'c']]; }
  if (k === 1 || k === 4) return [q.items.map(function (o) { var v = pli(o.t, 'v'), c = pli(o.t, 'c'); return v && c ? '?' : v ? 0 : c ? 1 : 2; }), q.items.map(function (o) { return o.b; })];
  if (k === 2) { if (/data-l=/.test(q.vue)) return [(pli(q.vue, 'v') ? 1 : 0) + (pli(q.vue, 'c') ? 1 : 0), q.bon]; return [{ 'carré': 4, rectangle: 2, losange: 2 }[A.classe(A.sommetsF(q.vue)[0])], q.bon]; }
  return vrai(q, function (o) { return o.t.split('').reverse().join('') === o.t && /^[AHIMOTUVWXYÔ]+$/.test(o.t); });
};
R.symetrieQ = function (k, q) { var M = G.morceaux, r = q.type === 'reflet', f = function (i) { return r ? (2 * q.axe - Math.floor(i / q.l)) * q.l + i % q.l : Math.floor(i / q.l) * q.l + 2 * q.axe - i % q.l; }, cote = function (i) { return r ? Math.floor(i / q.l) - q.axe : i % q.l - q.axe; }, t = [].concat.apply([], q.deja).map(cote); return [[M(q.l, q.deja.map(function (s) { return s.map(f); })), true], [M(q.l, q.modele), (t.every(function (x) { return x <= 0; }) || t.every(function (x) { return x >= 0; })) && q.deja.every(function (s) { return cote(s[0]) || cote(s[1]); })]]; };

/* ---------- les données et le hasard ---------- */
function tab(v) { var M = mots(v), c = M.filter(function (m) { return m.y === 31; }), l = M.filter(function (m) { return m.x === 41; }), r = {}; l.forEach(function (a) { r[a.t] = {}; c.forEach(function (b) { var z = M.filter(function (m) { return m.x === b.x && m.y === a.y; })[0].t; r[a.t][b.t] = z === '?' ? z : nb(z)[0]; }); }); return r; }
R.lireBarresQ = function (k, q) { var w = A.entre2(q.dit); if (k < 3) { var B = A.lireBarres(q.vue.replace(/>(\d)\u00a0(\d{3})</g, '>$1$2<')); return [k === 0 ? B[w[0]] : k === 1 ? B[w[0]] - B[w[1]] : total(Object.keys(B).map(function (x) { return B[x]; })), q.bon]; } var T = tab(q.vue), t = []; if (k === 3) { Object.keys(T).forEach(function (l) { var c = Object.keys(T[l]), v = c.map(function (x) { return T[l][x]; }); if (v.indexOf('?') < 0) t.push(v[0] + v[1] === v[2] ? 'ok' : 'faux'); else t.push(v[2] === '?' ? v[0] + v[1] : v[2] - (v[0] === '?' ? v[1] : v[0])); }); return [t.filter(function (x) { return x !== 'ok'; }), [q.bon]]; } var m = /de plus en (\S+) qu’en (\S+)/.exec(net(q.dit)), S = function (c) { return total(Object.keys(T).map(function (l) { return T[l][c]; })); }; return [S(m[1]) - S(m[2]), q.bon]; };
R.enqueteQ = function (k, q) { if (k < 3) { var T = tab(q.vue).nombre; return [[q.noms.map(function (x) { return T[x]; }), q.pas], [q.bon, nb(q.dit)[0]]]; } var v = nb(q.dit); if (k === 3) return [[v[0], v[1], v[0] + v[1], v[3], v[2], v[2] + v[3]], cases(q)]; var w = A.entre2(q.dit); return [[q.noms, q.pas, [v[1], 2 * v[1], v[1] - v[2]]], [[w[0], w[1], w[3]], v[0], q.bon]]; };
function chance(t) { var m = /^(\d+) chances? sur (\d+)$/.exec(net(t)); return m ? m[1] / m[2] : NaN; }
function boules(v) { var f = (v.match(/class="boule6"[^>]*fill="(#\w+)"/g) || []), x = f.map(function (z) { return { r: /#e2543b/.test(z), x: +/cx="(\d+)"/.exec(z)[1] }; }); return x; }
function part(t) { return t.filter(function (b) { return b.r; }).length / t.length; }
R.hasardQ = function (k, q) {
  var t = net(q.dit), F = [1, 2, 3, 4, 5, 6], m;
  if (k === 0) { m = /obtenir (.+?) \?/.exec(t)[1]; var c = nb(m), f = F.filter(function (x) { return /plus petit/.test(m) ? x < c[0] : /plus grand/.test(m) ? x > c[0] : /entre/.test(m) ? x >= c[0] && x <= c[1] : /pair/.test(m) ? x % 2 === 0 : x === c[0]; }).length; return [['C’est impossible', 'C’est possible, mais pas certain', 'C’est certain'][f === 6 ? 2 : f ? 1 : 0], nom(q)]; }
  if (k === 1) { m = /obtenir (.+?)\. Combien/.exec(t)[1]; c = nb(m); var p = /pièce/.test(t) ? 0.5 : F.filter(function (x) { return /plus grand/.test(m) ? x > c[0] : c.indexOf(x) >= 0; }).length / 6; return vrai(q, function (o) { return pres(chance(o.t), p); }); }
  if (k === 2) { var n1 = {}; (q.vue.match(/data-c="\w+"/g) || []).forEach(function (x) { x = x.slice(8, -1); n1[x] = (n1[x] || 0) + 1; }); var s = /le plus de/.test(t) ? 1 : -1, v = Object.keys(n1).sort(function (a, b) { return s * (n1[b] - n1[a]); }); return [['la ' + v[0], true, 8], [nom(q), n1[v[0]] !== n1[v[1]], total(v.map(function (x) { return n1[x]; }))]]; }
  if (k === 3) return vrai(q, function (o) { return pres(chance(o.t), part(boules(q.vue))); });
  var B = boules(q.vue), a = part(B.filter(function (b) { return b.x < 140; })), b = part(B.filter(function (z) { return z.x > 140; })); return [pres(a, b) ? 'c’est pareil' : a > b ? 'le sac A' : 'le sac B', nom(q)];
};
R.chancesQ = function (k, q) { var t = net(q.dit), r = q.sol[0], b = q.sol[1], juste = function (r, b) { if (!(r + b)) return false; var c = /avoir (\d+) chances? sur (\d+)/.exec(t), p = r / (r + b); return c ? pres(p, c[1] / c[2]) : /autant de chances/.test(t) ? r === b : /impossible/.test(t) ? r === 0 : /soit certain/.test(t) ? b === 0 : /plus probable/.test(t) ? r > b && b > 0 : /moins probable/.test(t) ? r < b && r > 0 : false; }, i, j, ok = true, nb1 = 0; for (i = 0; i < 10; i++) for (j = 0; j < 10; j++) { if (juste(i, j) !== G.sacJuste(q.veut, i, j)) ok = false; if (juste(i, j)) nb1++; } return [[true, true, true], [juste(r, b), ok, nb1 > 0]]; };

/* ---------- le code ---------- */
var FL = { 'avance': 'a', droite: 'd', gauche: 'g' };
function ordres(t) { var s = ''; t.replace(/avance de (\d+) cases?|tourne à (droite|gauche)/g, function (m, a, b) { if (a) while (a--) s += 'a'; else s += FL[b]; }); return s; }
function marche(p, s) { p = p.slice(); s.split('').forEach(function (c) { if (c === 'a') { p[0] += [0, 1, 0, -1][p[2]]; p[1] += [-1, 0, 1, 0][p[2]]; } else p[2] = (p[2] + (c === 'd' ? 1 : 3)) % 4; }); return p; }
function fois(s, x) { return new Array(x + 1).join(s); }
R.codeQ = function (k, q) {
  var v = nb(q.dit); if (k === 0) return [v[0] * v[1], q.bon]; if (k === 1) { var p = /data-p="(\w+)"/.exec(q.vue)[1]; return vrai(q, function (o) { return fois(ordres(o.n), nb(o.n)[0]) === p; }); }
  if (k === 2) { var d = /data-dep="([\d,]+)"/.exec(q.vue)[1].split(',').map(Number), f = marche(d, fois(ordres(net(q.dit)), v[0])), M = mots(q.vue).filter(function (m) { return Math.floor((m.x - 2) / 52) === f[0] && Math.floor((m.y - 2) / 52) === f[1]; }); return [[M.length, true], [1, M.length === 1 && M[0].t === q.bon]]; }
  if (k === 3) return [v[0] + v[1] * v[2], q.bon]; return [v[1] % 2 ? v[1] + v[0] : v[1] / 2, q.bon];
};
R.boucleQ = function (k, q) {
  var s = q.corps.join(''), p = q.depart, i, T = [], dedans = function (z) { return z[0] >= 0 && z[1] >= 0 && z[0] < q.l && z[1] < q.h; }, r = p.slice(), ok = dedans(p); fois(s, q.fois).split('').forEach(function (c) { r = marche(r, c); if (!dedans(r)) ok = false; });
  for (i = 1; i < 7; i++) { var f = marche(p, fois(s, i)); if (f[0] === q.but[0] && f[1] === q.but[1]) T.push(i); } var g = q.foisFixe ? nb(q.dit)[0] === q.foisFixe && q.foisFixe === q.fois : true; return [[q.but, true, true, true], [r.slice(0, 2), ok, g && q.corps.length < 5 && q.fois < 7, q.libre || T.length === 1 && T[0] > 1]];
};
Object.defineProperty(R, 'outils1', { value: { net: net, nb: nb, vrai: vrai, pres: pres, val: val, ev: ev, enLettres: enLettres, ordre: ordre, fracs: fracs, calcVue: calcVue, bande: bande, ruban: ruban, graduee: graduee, un: un, comparer: comparer } });      // pour refaire-cm2.js
