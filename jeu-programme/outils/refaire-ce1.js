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
