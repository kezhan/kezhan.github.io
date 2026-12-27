/* Chaque question du CE1 (à partir des fractions) refaite d'après ce que voit et entend l'enfant : la consigne, le dessin, les étiquettes.
 * Une fonction par exercice : (k, question) → [réponse recalculée, réponse donnée]. verifier.js compare les deux sur des milliers de tirages. */
'use strict';
var R = module.exports = {}, O = global.Exos, NOMS = {}, n, d;
for (n = 1; n < 21; n++) for (d = 2; d < 21; d++) NOMS[O.fraction(n, d)] = [n, d];
function texte(h) { return String(h || '').replace(/<[^>]*>/g, ' ').replace(/[\u00a0\s]+/g, ' ').trim(); }
function nb(t) { return (t.match(/\d+/g) || []).map(Number); }
// les fractions d'un texte, écrites 3/4 ou « trois quarts »
function fracs(t) { var s = [], m = t.toLowerCase().match(/\d+\/\d+/g); if (m) return m.map(function (x) { return x.split('/').map(Number); }); Object.keys(NOMS).sort(function (a, b) { return b.length - a.length; }).some(function (x) { if (t.toLowerCase().indexOf(x) >= 0) { s.push(NOMS[x]); return true; } return false; }); return s; }
function nom(q, i) { return q.options[i === undefined ? q.bon : i].n || q.options[i === undefined ? q.bon : i].t; }
function val(f) { return f[0] / f[1]; }
// ce qu'on lit dans un dessin partagé : parts coloriées, parts en tout, et si elles sont égales
function lu(v) { var p = v.match(/<[^>]*class="part[^>]*>/g) || [], l = p.map(function (x) { return +(/ width="([\d.]+)"/.exec(x) || [0, 0])[1]; }); return { n: p.filter(function (x) { return /part mise/.test(x); }).length, d: p.length, egales: Math.max.apply(null, l) - Math.min.apply(null, l) < 0.5 }; }
function seule(q, juste) { return q.options.filter(function (o, i) { return juste(o, i); }).length === 1 && juste(q.options[q.bon], q.bon); }      // une option, et une seule, convient

R.fracUnM = function (k, q) { if (k === 0) { var l = lu(q.vue); return [[l.n, l.d], NOMS[nom(q)]]; } if (k === 2) return [true, seule(q, function (o) { var x = lu(o.v), f = fracs(q.dit)[0]; return x.egales && x.n * f[1] === f[0] * x.d; })]; return k === 4 ? [fracs(q.dit)[0][1], q.bon] : [fracs(q.dit)[0], q.bon]; };
R.fracM = function (k, q) { if (k === 0) { var l = lu(q.vue); return [true, seule(q, function (o) { return val(NOMS[o.n]) === l.n / l.d; })]; } if (k < 3) return [fracs(q.dit)[0], q.bon]; if (k === 3) { if (/Je colorie/.test(q.dit)) return [val(fracs(q.dit)[0]) === 1, nom(q) === 'le tout']; l = lu(q.vue); return [true, seule(q, function (o) { return Math.abs(val(NOMS[o.n]) - 1 + l.n / l.d) < 1e-9; })]; } return [[fracs(q.dit)[0][0], q.vue.match(/data-k/g).length - 1], [q.bon, nb(q.dit)[2]]]; };
R.motsFracM = function (k, q) { var f = nb(texte(q.vue)); if (k < 2) return [/dénominateur/.test(q.dit) ? f[1] : f[0], q.bon]; if (k === 2) return [/dénominateur/.test(q.dit), /en combien de parts/.test(nom(q))]; if (k === 3) return [nb(q.dit), NOMS[nom(q)]]; f = lu(q.vue); return [/dénominateur/.test(q.dit) ? f.d : f.n, q.bon]; };
R.compFracM = R.compUnM = function (k, q) {
  if (k === 3) { var v = q.bon.map(function (i) { return val(NOMS[q.items[i].n]); }); return [v.slice().sort(function (a, b) { return a - b; }), v]; } var f = fracs(q.dit).map(val);
  if (k === 4) return [q.dit.match(/([A-ZÉ][a-zéèë]+) mange/g)[f[0] > f[1] ? 0 : 1].split(' ')[0], nom(q)]; return [f[0] < f[1] ? '<' : f[0] > f[1] ? '>' : '=', nom(q)];
};
R.addFracM = function (k, q) { var f = fracs(q.dit), x = k === 4 ? 1 - val(f[0]) : / − /.test(q.dit) ? val(f[0]) - val(f[1]) : val(f[0]) + val(f[1]); return k === 1 || k === 2 ? [Math.round(x * f[0][1]) + '/' + f[0][1], q.bon.join('/')] : [true, seule(q, function (o) { return Math.abs(val(NOMS[o.n]) - x) < 1e-9; })]; };

// une opération écrite « 12 + 5 », « 12 − 5 », « 3 × 4 »
function calc(t) { var m = t.replace(/[\u00a0\s.]/g, '').split(/([+−×])/), v = +m[0], i; for (i = 1; i < m.length; i += 2) v = m[i] === '+' ? v + +m[i + 1] : m[i] === '−' ? v - m[i + 1] : v * m[i + 1]; return v; }
// une égalité à trou : on essaie tous les nombres, un seul doit convenir
function trou(q) { var e = texte(q.vue).split('='), t = [], i; for (i = 0; i <= 1000; i++) if (calc(e[0].replace('?', i)) === calc(e[1].replace('?', i))) t.push(i); return [t, [q.bon]]; }
function cases(q) { return [].concat.apply([], q.lignes).filter(function (c) { return c && typeof c === 'object' && !c.r; }).map(function (c) { return +c.b; }); }
function compte(v, m) { return (v.match(m) || []).length; }
function saut(q) { return q.type === 'sauts' && q.sol.length <= q.max && q.sol.every(function (x) { return q.boutons.indexOf(x) >= 0; }) && q.depart === nb(q.dit)[0] && q.sol.reduce(function (a, b) { return a + b; }, q.depart) === q.bon; }
function plusMoins(q) { var v = nb(q.dit); return [/moins|enlève|mangé/.test(q.dit) ? v[0] - v[1] : v[0] + v[1], q.type === 'sauts' && !saut(q) ? 'sauts impossibles' : q.bon]; }

R.poseeM = function (k, q) { var L = q.lignes.map(function (l) { return l.map(function (c) { return c && typeof c === 'object' ? c.r ? '' : c.b : c; }); }), chiffres = L.map(function (l) { return +l.slice(1).join(''); }), moins = L[2][0] === '−', t = chiffres.slice(1, -1), n = moins ? t[0] - t[1] : t.reduce(function (a, b) { return a + b; }); return [[n, n, n < 1000 && n > 0, nb(q.dit)], [chiffres[chiffres.length - 1], calc(q.dit.split(': ')[1]), true, t]]; };
R.foisM = function (k, q) { var v = nb(q.dit); if (k === 0) { var a = compte(q.vue, /r="29"/g), c = compte(q.vue, /cerise/g); return [true, seule(q, function (o) { return calc(o.t) === c && / × /.test(o.t) && +o.t.split(' × ')[0] === a; })]; } if (k === 1) return [[v[0], v[1]], q.bon]; if (k === 2) return [[v[0] * v[1], v[0] * v[1]], [q.bon, compte(q.vue, /class="point"/g)]]; if (k === 3) { var e = texte(q.vue).split('='); return [true, seule(q, function (o) { return calc(e[0].replace('?', o.t)) === +e[1]; })]; } return [true, seule(q, function (o) { return calc(o.t) === calc(q.dit.split(': ')[1]); })]; };
R.commutM = function (k, q) { var v = nb(q.dit); if (k === 0) return [[v[3] * v[4], v[0] * v[1], 2 * v[2]], [q.bon, v[2], compte(q.vue, /class="point"/g)]]; if (k === 1) return [true, seule(q, function (o) { return calc(o.t) === v[0] * v[1]; })]; if (k === 2) return [[v[2], v[3], v[0] * v[1]], [q.bon[0], q.bon[1], q.bon[0] * q.bon[1]]]; if (k === 3) { var e = texte(q.vue).split('='); return [calc(e[0]) === calc(e[1]) ? 'vrai' : 'faux', nom(q)]; } return [v[0] * v[1], q.bon]; };
R.tablesM = function (k, q) { return trou(q); };
R.tablesxM = function (k, q) { var v = nb(q.dit); return k === 4 ? [v[0], v[1] * q.bon] : trou(q); };
R.usuelsM = function (k, q) { var v = nb(q.dit); return [/moitié/.test(q.dit) ? v[0] / 2 : /double/.test(q.dit) ? v[0] * 2 : /pièces/.test(q.dit) ? v[1] / v[0] : v[0] * v[1], q.bon]; };
R.pmdizM = R.plus9M = R.moins9M = function (k, q) { return plusMoins(q); };
R.moinspM = function (k, q) { return nb(q.dit)[1] < 9 ? plusMoins(q) : [0, 1]; };
R.fois10M = function (k, q) { var v = nb(q.dit); return k === 2 ? [v[0] * v[1], +cases(q).join('')] : k === 3 ? [v[1], q.bon * v[0]] : [v[0] * v[1], q.bon]; };
R.moitieM = function (k, q) { var n = nb(q.dit)[0]; if (q.type === 'nombre') return [n / 2, q.bon]; var m = q.lignes[0].slice(1).map(Number), c = cases(q); return [m.map(function (x) { return x / 2; }).concat([n / 2, n]), c.concat([m.reduce(function (a, b) { return a + b; })])]; };
R.produitM = function (k, q) { var v = nb(q.dit); if (q.type === 'nombre') return [[v[0] * v[1], v[1] > 10 && v[1] < 20 && v[0] < 10], [q.bon, true]]; var c = cases(q); return [[v[0] * v[3], v[0] * v[4], v[0] * v[1], v[1]], c.concat([v[3] + v[4]])]; };
// les histoires : le calcul retrouvé d'après les mots
R.pb1M = function (k, q) { var v = nb(q.dit), t = q.dit; return [/en tout/.test(t) ? v[0] + v[1] : /adultes|encore coller/.test(t) ? v[0] - v[1] : /Tom en a \d+ de plus/.test(t) ? v[0] + v[1] : /Tom en a \d+ de moins/.test(t) ? v[0] - v[1] : /au Parc \?/.test(t) ? v[1] - v[0] : /girafe/.test(t) ? v[0] - v[1] : /de plus que Hugo/.test(t) ? v[0] - v[1] : /de moins que Hugo/.test(t) ? v[0] + v[1] : NaN, q.bon]; };
R.pb2M = function (k, q) { var v = nb(q.dit); return [[[v[0] - v[1], v[0] - v[1] + v[2]], v[0] - v[1] - v[2], [v[1] + v[2], v[0] - v[1] - v[2]], v[0] + v[0] + v[1], v[0] + v[0] - v[1]][k], q.type === 'cases' ? cases(q) : q.bon]; };
R.pb3M = function (k, q) { var v = nb(q.dit); if (k === 0) return [[v[0] * v[1], v[0] * v[1]], [q.bon, compte(q.vue, /cerise/g)]]; if (k === 1) return [[v[1] / v[0], v[1], v[0], v[0]], [q.bon, q.n, q.taille, q.nb]]; if (k === 2) return [[v[0] / v[1], v[0], v[1]], [q.bon, q.n, q.taille]]; return [k === 3 ? v[0] * v[1] : v[0] / v[1], q.bon]; };
