/* Chaque question du CE2 refaite d'après ce que voit et entend l'enfant, comme refaire-ce1.js.
 * Une fonction par exercice : (k, question) → [réponse recalculée, réponse donnée]. verifier.js compare les deux sur des milliers de tirages. */
'use strict';
var R = module.exports = {}, A = require('./refaire-ce1.js').outils, O = global.Exos, LETTRES = {}, n;
var texte = A.texte, seule = A.seule, nom = A.nom, cases = A.cases, compte = A.compte, lu = A.lu, val = A.val, NOMS = A.NOMS, total = A.total, mots = A.mots;
for (n = 0; n <= 10000; n++) LETTRES[O.lettres(n)] = n;
// « 3 452 » se lit 3452
function net(t) { return texte(t).replace(/(^|[^\d ] ?|[^\d] )(\d{1,2}) (\d{3})(?!\d)/g, '$1$2$3'); }
function nb(t) { return (net(t).match(/\d+/g) || []).map(Number); }
function calc(t) { t = net(t).replace(/[\s.()]/g, ''); return t.split(/(?=[+−])/).reduce(function (s, x) { var m = /^([+−]?)(.+)$/.exec(x), v = m[2].split(/([×÷])/).reduce(function (p, y, i, T) { return i % 2 ? p : i ? T[i - 1] === '×' ? p * y : p / y : +y; }, 0); return m[1] === '−' ? s - v : s + v; }, 0); }
// une égalité à trou : tous les nombres essayés, un seul doit convenir
function trou(q, max) { var e = net(q.vue).split('='), t = [], i; for (i = 0; i <= (max || 2000); i++) if (Math.abs(calc(e[0].replace('?', i)) - calc(e[1].replace('?', i))) < 1e-9) t.push(i); return [t, [q.bon]]; }
var VAUT = { millier: 1000, centaine: 100, dizaine: 10, 'unité': 1, caisse: 1000, paquet: 100, pochette: 10, boite: 100, sachet: 10 };
function vrac(t) { var s = 0; net(t).replace(/(\d+) (millier|centaine|dizaine|unité|caisse|paquet|pochette|boite|sachet)s?/g, function (x, n, m) { s += n * VAUT[m]; }); return s; }
function cubes(v) { return 1000 * compte(v, /class="millier"/g) + 100 * compte(v, /class="plaque"/g) + 10 * compte(v, /class="dix"/g) + compte(v, /#8fd0f0/g); }
function ordre(q, f) { var v = q.bon.map(function (i) { return f(q.items[i]); }); if (/décroissant/.test(q.dit)) v.reverse(); return [true, v.length === q.items.length && v.every(function (x, i) { return x === x && (!i || x > v[i - 1]); })]; }
function vrai(q, f) { return [true, seule(q, f)]; }
// les drapeaux d'une droite graduée, et ce que vaut leur place
function droite(q) { var M = mots(q.vue).map(function (m) { return [m.x, m.t]; }), g = M.filter(function (m) { return /^[\d\s\u00a0]+$/.test(m[1]); }).map(function (m) { return [m[0], nb(m[1])[0]]; }).sort(function (a, b) { return a[0] - b[0]; }), z = g[g.length - 1], f = {}; function v(x) { return g[0][1] + (x - g[0][0]) * (z[1] - g[0][1]) / (z[0] - g[0][0]); } M.filter(function (m) { return /^[ABCD]$/.test(m[1]); }).forEach(function (m) { f[m[1]] = v(m[0] - 12); }); return { v: v, f: f, traits: compte(q.vue, /y1="(76|72|80)"/g) }; }
function drapeau(q, but) { var f = droite(q).f, t = Object.keys(f).filter(function (l) { return Math.abs(f[l] - but) < 1e-6 * Math.max(1, but) + 0.004; }); return [[q.bon, 4], [t.join(), Object.keys(f).length]]; }

R.compterD = function (k, q) { return [k < 3 ? cubes(q.vue) : k === 3 ? vrac(q.dit) : vrac(q.dit.split('Voici')[1]), q.bon]; };
R.construireD = function (k, q) { return [k === 1 ? LETTRES[/Pose (.+) cubes/.exec(q.dit)[1]] : k === 3 ? vrac(q.dit) : nb(q.dit)[0], q.bon]; };
R.relationD = function (k, q) { var v = nb(q.dit); if (k === 0) return [[v[0] * 1000 / (/centaines/.test(q.dit) ? 100 : /dizaines/.test(q.dit) ? 10 : 1), v[0] * 1000], [q.bon, cubes(q.vue)]]; if (k === 1) return [v[0] * 100, q.bon]; if (k < 4) return [Math.floor(v[0] / (/ dix/.test(q.dit) ? 10 : 100)), q.bon]; return vrai(q, function (o) { return vrac(o.t) === v[0]; }); };
R.suiteD = function (k, q) { var t = mots(q.vue).map(function (m) { return m.t === '?' ? NaN : nb(m.t)[0]; }), i = t.findIndex(function (x) { return x !== x; }), j = i > 1 ? [0, 1] : [3, 4], p = t[j[1]] - t[j[0]]; return [[t[j[0]] + p * (i - j[0]), true], [q.bon, t.every(function (x, l) { return x !== x || x === t[j[0]] + p * (l - j[0]); })]]; };
R.ecrituresD = function (k, q) { var n = k === 0 ? cubes(q.vue) : k === 1 ? LETTRES[texte(q.vue)] : nb(q.dit)[0]; return k === 1 ? [n, q.bon] : vrai(q, function (o) { return (k === 2 ? LETTRES[o.t] : k === 3 ? vrac(o.t) : calc(o.t)) === n; }); };
R.valeurD = function (k, q) { var v = nb(q.dit), s = String(v[0]); if (k === 0) return [+s[/milliers/.test(q.dit) ? 0 : /centaines/.test(q.dit) ? 1 : /dizaines/.test(q.dit) ? 2 : 3], q.bon]; if (k === 1) return [[v[1] * Math.pow(10, 3 - s.indexOf(v[1])), s.indexOf(v[1])], [q.bon, s.lastIndexOf(v[1])]]; if (k < 4) return [vrac(q.dit), q.bon]; v.sort(); if (/grand/.test(q.dit)) v.reverse(); return [[+v.join(''), 4], [q.bon, v.length]]; };
R.comparerD = function (k, q) { var v = nb(q.dit); return vrai(q, function (o) { if (k < 2) return o.t === (v[0] < v[1] ? '<' : v[0] > v[1] ? '>' : '='); var z = nb(o.t); return k === 2 ? z[0] <= v[0] && v[0] <= z[1] : k === 3 ? z[0] === v[0] - 1 && z[1] === v[0] + 1 : z[0] > v[0] && z[0] < v[1]; }); };
R.rangerD = function (k, q) { return ordre(q, function (o) { return nb(o.t)[0]; }); };
R.droiteD = function (k, q) { var v = nb(q.dit), d = droite(q); if (q.type === 'touche') return drapeau(q, v[0]); return [[Math.round(d.v(+/class="ici" d="M([\d.]+) /.exec(q.vue)[1])), 11], [q.bon, d.traits]]; };

function fracs(t) { return (texte(t).match(/\d+\/\d+/g) || []).map(function (x) { return x.split('/').map(Number); }); }
function pres(a, b) { return Math.abs(a - b) < 1e-9; }
function empilees(v) { return (v.match(/<span class="frac"><b>[^<]*<\/b><b>[^<]*<\/b>/g) || []).map(function (x) { return x.match(/<b>([^<]*)</g).map(function (y) { y = y.slice(3, -1); return y === '?' ? NaN : +y; }); }); }
R.egalFracD = function (k, q) {
  var l = lu(q.vue || ''), f = fracs(q.dit); if (q.type === 'fraction') return [[Math.round(l.n / l.d * q.bon[1]), true], [q.bon[0], q.bon[1] % l.d === 0 && q.bon[1] < 13]]; if (k === 1) return vrai(q, function (o) { return pres(val(NOMS[o.n]), val(f[0])) && pres(l.n / l.d, val(f[0])); });
  if (k === 2) { var p = empilees(q.vue), i, t = []; for (i = 1; i < 60; i++) { var w = p[1].map(function (x) { return x === x ? x : i; }); if (pres(val(p[0]), val(w))) t.push(i); } return [t, [q.bon]]; }
  var g = q.dit.match(/([A-ZÉ][a-zéèë]+) mange/g).map(function (x) { return x.split(' ')[0]; }); return [pres(val(f[0]), val(f[1])) ? 'c’est pareil' : val(f[0]) > val(f[1]) ? g[0] : g[1], nom(q)];
};
// « 2 unités plus trois quarts d'unité »
function longueurU(t) { t = texte(t); var m = /(\d+) unités? plus (.+? d’unité|une demi-unité)/.exec(t); return +m[1] + (/demi/.test(m[2]) ? 0.5 : val(NOMS[m[2].replace(' d’unité', '')])); }
function bande(v) { return /class="long"[^>]* width="([\d.]+)"/.exec(v)[1] / +/class="unite"><rect[^>]* width="([\d.]+)"/.exec(v)[1]; }
R.mesFracD = function (k, q) {
  var d; if (q.type === 'cases') { d = nb(q.dit)[0]; var c = cases(q); return [[Math.round(bande(q.vue) * d), true], [c[0] * d + c[1], c[1] < d]]; } if (k === 1) return vrai(q, function (o) { return Math.abs(bande(o.v) - longueurU(q.dit)) < 0.001 && Math.abs(bande(o.v) - longueurU(o.n)) < 0.001; });
  if (k === 3) { d = { demi: 2, tiers: 3, quarts: 4, 'cinquièmes': 5, 'sixièmes': 6 }[/Combien de ([a-zè]+)/.exec(q.dit)[1]]; return [[Math.round(longueurU(q.dit) * d), Math.round(bande(q.vue) * d)], [q.bon, q.bon]]; } return drapeau(q, longueurU(q.dit));
};
R.compFracD = function (k, q) { if (k === 3) return ordre(q, function (o) { return val(NOMS[o.n]); }); var f = fracs(q.dit).map(val); if (k === 4) return [q.dit.match(/([A-ZÉ][a-zéèë]+) mange/g)[f[0] > f[1] ? 0 : 1].split(' ')[0], nom(q)]; return [f[0] < f[1] ? '<' : f[0] > f[1] ? '>' : '=', nom(q)]; };
R.addFracD = function (k, q) { var f = fracs(q.dit), x = / − |encore .* pizza|mange encore/.test(q.dit) ? val(f[0]) - val(f[1]) : val(f[0]) + val(f[1]); return q.type === 'fraction' ? [[Math.round(x * q.bon[1]), Math.max(f[0][1], f[1][1])], q.bon] : [[true, true], [seule(q, function (o) { return pres(val(NOMS[o.n]), x); }), x > 0 && x < 1.0001]]; };

/* ---------- les opérations et le calcul dans la tête ---------- */
function lignesDe(q) { return q.lignes.map(function (l) { return l.map(function (c) { return c && typeof c === 'object' ? c.r ? '' : c.b : c; }); }); }
function valeurs(q) { return lignesDe(q).map(function (l) { return +l.slice(1).join(''); }); }
R.poseeD = function (k, q) { var v = valeurs(q), e = calc(q.dit.split(': ')[1].replace(/\.$/, '')), moins = / − /.test(q.dit), t = v.slice(1, -1), m = moins ? t[0] - t[1] : total(t); return [[e, m, lignesDe(q)[2][0], true], [v[v.length - 1], e, moins ? '−' : '+', e > 0 && e < 10000]]; };
R.foisPoseeD = function (k, q) { var v = valeurs(q), z = nb(q.dit), n = z[0] * z[1]; return k < 3 ? [[z[0], z[1], n], v.slice(1)] : [[z[0], z[1], z[0] * (z[1] % 10), z[0] * (z[1] - z[1] % 10), n], v]; };
R.divisionD = function (k, q) { var v = nb(q.dit); if (k < 2) return [[v[0] / v[1], v[0], v[1], !k, v[0], v[1]], [q.bon, q.n, q.taille, !q.groupes, k ? v[3] : v[2], k ? v[2] : v[3]]]; if (k === 2) { var n = Math.max(v[0], v[1]), g = Math.min(v[0], v[1]); return vrai(q, function (o) { return calc(o.t) === n / g; }); } return trou(q); };
R.tablesD = function (k, q) { return trou(q); };
R.tablesxD = function (k, q) { if (k === 3) { var v = nb(q.dit); return [v[0] / v[1], q.bon]; } return trou(q); };
R.usuelsD = function (k, q) { var v = nb(q.dit); return k === 3 ? trou(q) : [k ? v[0] / 2 : v[0] * 2, q.bon]; };
R.fois10D = function (k, q) { var v = nb(q.dit); return k === 2 ? [[v[0], v[0] * v[1]], valeurs(q).slice(1)] : k === 3 ? [v[1] / v[0], q.bon] : [v[0] * v[1], q.bon]; };
function ruse(ok) { return function (k, q) { var v = nb(q.dit), m = /moins|enlève|lu /.test(q.dit), b = m ? v[0] - v[1] : v[0] + v[1]; if (q.type === 'sauts' && (q.depart !== v[0] || q.sol.length > q.max || total(q.sol) + q.depart !== b || q.sol.some(function (x) { return q.boutons.indexOf(x) < 0; }))) return ['sauts', 'impossibles']; return [[b, true], [q.bon, ok.indexOf(v[1]) >= 0]]; }; }
R.plus9D = ruse([8, 9, 18, 19, 28, 29, 38, 39]); R.moins9D = ruse([9, 19, 29, 39]);
R.fois48D = function (k, q) { var v = nb(q.dit); if (k < 3) return [[v[0] * 2, v[0] * 4, v[0] * 8].slice(0, v[1] === 8 ? 3 : 2), cases(q)]; return [v[0] * v[1], q.bon]; };
R.foisDizD = function (k, q) { var v = nb(q.dit); return k === 2 ? trou(q) : k === 3 ? vrai(q, function (o) { return calc(o.t) === v[0]; }) : [v[0] * v[1], q.bon]; };
R.produitD = function (k, q) { var v = nb(q.dit), c; if (q.type === 'nombre') return [v[0] * v[1], q.bon]; c = cases(q); return [[v[0] * v[3], v[0] * v[4], v[0] * v[1], v[1]], c.concat(v[3] + v[4])]; };

/* ---------- les problèmes : le calcul retrouvé d'après les mots ---------- */
R.pb1D = function (k, q) { var v = nb(q.dit), t = q.dit; return [[/dans la journée/.test(t) || /en a \d.* de plus/.test(t) || /de moins que/.test(t) ? v[0] + v[1] : /libres|enfants|de plus que/.test(t) ? v[0] - v[1] : /visiteurs de plus dimanche/.test(t) ? v[1] - v[0] : NaN, true], [q.bon, q.bon > 0]]; };
R.pb2D = function (k, q) { var v = nb(q.dit); return [[[v[0] - v[1], v[0] - v[1] + v[2]], v[0] - v[1] - v[2], [v[0] + v[1], v[0] + v[0] + v[1]], v[0] + v[1] - v[2], v[0] + v[0] - v[1]][k], q.type === 'cases' ? cases(q) : q.bon]; };
R.pb3D = function (k, q) { var v = nb(q.dit); if (k === 0) return /équipes/.test(q.dit) ? [[v[1] / v[0], v[1], v[0], v[0]], [q.bon, q.n, q.taille, q.nb]] : [[v[0] / v[1], v[0], v[1]], [q.bon, q.n, q.taille]]; return [k === 2 ? /photos/.test(q.dit) ? v[0] / v[1] : v[1] / v[0] : v[0] * v[1], q.bon]; };
R.pb4D = function (k, q) { var v = nb(q.dit), t = q.dit; return [/Combien de fois/.test(t) ? v[0] / v[1] : /C’est \d+ fois plus|en a \d+ fois moins|demande \d+ fois moins/.test(t) ? v[0] / v[1] : /C’est \d+ fois moins|fois plus/.test(t) ? v[0] * v[1] : NaN, q.bon]; };
R.pb5D = function (k, q) { var v = nb(q.dit); return [[[v[0] * v[1], v[0] * v[1] + v[2]], v[0] - v[1] * v[2], [v[0] + v[1], (v[0] + v[1]) / v[2]], v[0] * v[1] - v[2], v[0] * v[1] + v[2] * v[3]][k], q.type === 'cases' ? cases(q) : q.bon]; };
R.pb6D = function (k, q) { var v = nb(q.dit); if (k === 0) { var g = q.vue.split('class="bas"').map(function (x) { return compte(x, /class="piece"/g); }); return [g[0] * g[1], q.bon]; } return k === 1 ? [v, q.bon] : k === 4 ? [v[1] / v[0], q.bon] : [v[0] * v[1], q.bon]; };
//SUITE
