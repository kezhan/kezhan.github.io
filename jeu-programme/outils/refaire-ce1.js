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

/* ---------- les longueurs et les masses ---------- */
// « 3 m 5 cm », « 1 km », « 1 000 g » : tout en centimètres, ou en grammes
function grandeur(t) { var s = 0, vu = false; t.replace(/[\u00a0\s]+/g, ' ').replace(/\b(\d) (\d{3})\b/g, '$1$2').replace(/(\d+) ?(km|cm|m|kg|g)(?![a-zà-ÿ])/g, function (x, n, u) { vu = true; s += n * { km: 100000, m: 100, cm: 1, kg: 1000, g: 1 }[u]; }); return vu ? s : NaN; }
function comparer(q) { var c = texte(q.vue).split('?').map(grandeur); return [c[0] < c[1] ? '<' : c[0] > c[1] ? '>' : '=', nom(q)]; }
function croissant(q, f) { var v = q.bon.map(function (i) { return f(q.items[i].t); }); return v.every(function (x, i) { return x === x && (!i || x > v[i - 1]); }) && v.length === q.items.length; }
function entre(t, a, b) { return t >= a && t <= b; }
function long1(v, re) { var m = re.exec(v); return m ? m.slice(1).map(Number) : []; }
var UN = { 'kilomètre': 'km', 'mètre': 'm', 'centimètre': 'cm', gramme: 'g', kilogramme: 'kg' };
// ce qui est raisonnable, écrit ici une deuxième fois : bornes en centimètres et en grammes, bonne unité
var LONG = { 'une fourmi': [0.3, 1.5], 'une trousse': [17, 25], 'la hauteur d’une porte': [190, 215], 'un grand pas d’adulte': [80, 110], 'un autobus': [1000, 1300], 'une feuille de cahier, en hauteur': [28, 32], 'un terrain de foot': [9000, 12000], 'un trajet d’un quart d’heure à pied': [80000, 130000], 'une voiture': [350, 480], 'la tour Eiffel': [32000, 33100] };
var MASSE = { 'un œuf': [50, 70], 'une pomme': [120, 220], 'un litre de lait': [1000, 1050], 'une tablette de chocolat': [80, 200], 'une feuille de papier': [4, 6], 'une baguette de pain': [230, 270], 'un chat': [3000, 6000], 'un vélo': [9000, 18000], 'un gros chien': [28000, 60000], 'un petit train en bois': [40, 90] };
var UNITE = { cm: 'crayon fourchette feuille chaussure téléphone cuillère stylo cahier', m: 'couloir autobus piscine arbre maison foot classe', km: 'avion étape route trajet rivière train', g: 'lettre œuf fraise gomme yaourt cuillère carotte chocolat', kg: 'vélo chaise valise pastèque chien table pack chat' };
function bonneUnite(t, U) { return U.filter(function (u) { return UNITE[u].split(' ').some(function (m) { return new RegExp('(^|[^a-zà-ÿ])' + m + '($|[^a-zà-ÿ])', 'i').test(t); }); }); }
function bienTrie(q, f) { return [q.items.map(function (o) { return f(o.t); }), q.items.map(function (o) { return q.boites[o.b]; })]; }
function petitNom(t) { return t.charAt(0).toLowerCase() + t.slice(1); }
function pese(q) { return q.bon === O.moins(q.bon, q.pieces).reduce(function (a, b) { return a + b; }, 0) && O.moins(q.bon, q.pieces).length < 9; }

R.unitesM = function (k, q) { var v = nb(q.dit), u; if (k === 0) return [UN[/« (.+?) »/.exec(q.dit)[1].trim()], nom(q)]; if (k === 1) { u = texte(q.vue).split(' '); return [u[1], UN[nom(q).split(' ')[1].slice(0, -1)]]; } if (k === 3) return [bonneUnite(q.dit, ['cm', 'm', 'km']).slice(0, 1), [nom(q)]]; return [k === 2 ? v[0] + v[1] : v[0] - v[1], q.bon]; };
R.choisirM = function (k, q) { var L3 = ['cm', 'm', 'km']; if (q.type === 'tri') return bienTrie(q, function (t) { var u = bonneUnite(t, L3); return Object.keys(UN).filter(function (x) { return UN[x] === u[0]; })[0] + 's'; }); if (k === 4) { var u = UN[/en (\S+)s /.exec(q.dit)[1]]; return [true, seule(q, function (o) { return bonneUnite(o.t, L3).join() === u; })]; } return [bonneUnite(q.dit, L3), [nom(q)]]; };
R.relationsM = function (k, q) { var v = nb(q.dit); if (k === 4) return [1000 - v[1], q.bon]; if (k === 3) { var c = cases(q); return [grandeur(q.lignes[0][0]), c[0] * 100 + c[1]]; } var e = texte(q.vue).split('='); return [grandeur(e[0]), grandeur(e[1].replace('?', q.bon))]; };
R.regleM = function (k, q) { var l = 0; q.vue.replace(/<line class="mesuree" x1="([\d.]+)"[^>]*x2="([\d.]+)"/g, function (x, a, b) { l += b - a; }).replace(/class="mesuree" data-l="(\d+)"/, function (x, a) { l += +a; }); if (k === 4) return [[l / 30, Math.min.apply(null, nb(texte(q.vue))) > 0], [q.bon, true]]; return [[l / 30, q.x0 + 12, 1], [q.bon, long1(q.vue, /class="mesuree"[^>]*(?:x1="|translate\()(\d+)/)[0] || 68, Math.min(1, Math.abs(q.decale))]]; };
R.longueursM = function (k, q) { if (k < 3) return comparer(q); if (k === 3) return [true, croissant(q, grandeur)]; var p = q.dit.split(', et '); return [grandeur(p[0]) - grandeur(p[1]), q.bon]; };
function reperes(T, k, q, sujet) { if (k === 4) { var v = q.bon.map(function (i) { return T[petitNom(q.items[i].t)]; }); return [true, v.every(function (x, i) { return !i || x[0] > v[i - 1][1]; })]; } if (k === 3) { var c = grandeur(q.dit); return [true, seule(q, function (o) { return entre(c, T[o.t][0], T[o.t][1]); })]; } var n = T[sujet.exec(q.dit)[1].trim()]; return [true, seule(q, function (o) { return entre(grandeur(o.t), n[0], n[1]); })]; }
R.reperesM = function (k, q) { return reperes(LONG, k, q, /pour (.+?)\s\?/); };
R.repMasseM = function (k, q) { return reperes(MASSE, k, q, /pour (.+?)\s\?/); };
R.estimerM = function (k, q) { if (k < 2) return [/ 1 m\./.test(q.dit) && q.bon > 0 && q.bon < 9, true]; if (k === 4) { var e = grandeur(q.dit), l = +/data-l="(\d+)"/.exec(q.vue)[1] / 40; return [e * l, grandeur(nom(q))]; } var h = O.echelle(/de l’arbre/.test(q.dit) ? 'arbre' : /maison/.test(q.dit) ? 'maison' : /lampadaire/.test(q.dit) ? 'lampadaire' : 'drapeau', grandeur(nom(q)) / 100, 1); return [[h, true], [q.vue, q.options.every(function (o, i) { var x = grandeur(o.t) / grandeur(nom(q)); return i === q.bon || x < 0.6 || x > 1.6; })]]; };
R.balanceM = function (k, q) {
  var P = {}, L = [];
  q.vue.split('<svg').slice(1).forEach(function (v) { var g = />([ABC])</.exec(v.split('class="gauche"')[1])[1], d = />([ABC])</.exec(v.split('class="droite"')[1])[1], yg = +/translate\(66 ([\d.]+)\)/.exec(v)[1], yd = +/translate\(234 ([\d.]+)\)/.exec(v)[1]; L.push(yg > yd ? [g, d] : [d, g]); });
  L.forEach(function (x) { P[x[0]] = P[x[0]] || 0; P[x[1]] = P[x[1]] || 0; }); if (L.length > 1) { var m = L[0][1] === L[1][0] ? L[0].concat(L[1][1]) : L[1].concat(L[0][1]); } else m = L[0]; if (q.type === 'ordre') return [m.slice().reverse(), q.bon.map(function (i) { return q.items[i].t; })]; return [/lourde/.test(q.dit) ? m[0] : m[m.length - 1], nom(q)];
};
R.unitesMasseM = function (k, q) { if (k === 0) return [UN[/« (.+?) »/.exec(q.dit)[1].trim()], nom(q)]; if (k < 3) return [true, pese(q) && q.genre === 'poids']; if (k === 3) return [bonneUnite(q.dit, ['g', 'kg']), [nom(q)]]; var v = nb(q.dit); return [v[0] + v[1], q.bon]; };
R.kiloM = function (k, q) { if (k < 2) { var e = texte(q.vue).split('=').map(function (t) { return t.replace('?', q.bon).split('+').map(grandeur).reduce(function (a, b) { return a + b; }); }); return [e[0], e[1]]; } if (k === 2) return [[grandeur(q.dit), true], [q.bon, pese(q)]]; if (k === 3) return [true, seule(q, function (o) { var v = nb(o.t); return v[0] * v[1] === 1000; })]; return [1000 - nb(q.dit)[1], q.bon]; };
R.massesM = function (k, q) { if (k < 3) return comparer(q); if (k === 3) return [true, croissant(q, grandeur)]; var v = nb(q.dit); return [v[0] - v[1], q.bon]; };
R.estMasseM = function (k, q) { var u = ['g', 'kg']; if (q.type === 'tri') return bienTrie(q, function (t) { return bonneUnite(t, u)[0] === 'g' ? 'grammes' : 'kilogrammes'; }); if (k === 1) return [bonneUnite(q.dit, u)[0] === 'g' ? 'moins de 1 kg' : 'plus de 1 kg', nom(q)]; return [grandeur(q.dit) * compte(q.vue, /class="objet"/g), grandeur(nom(q))]; };

/* ---------- la monnaie : tout en centimes ---------- */
function argent(t) { var s = 0, vu = false; t = t.replace(/[\u00a0\s]+/g, ' ').replace(/(\d+),(\d\d) ?€/g, function (x, e, c) { vu = true; s += e * 100 + +c; return ' '; }).replace(/(\d+) ?(?:€|euros?)/g, function (x, e) { vu = true; s += e * 100; return ' '; }).replace(/(\d+) ?(?:centimes?|c\.)/g, function (x, c) { vu = true; s += +c; return ' '; }); return vu ? s : NaN; }
function pieces(v) { return (v.match(/data-v="\d+"/g) || []).map(function (x) { return +x.slice(8, -1); }); }
function total(t) { return t.reduce(function (a, b) { return a + b; }, 0); }
// le nombre écrit sur la pièce ou le billet vaut bien ce qu'annonce data-v
function ecrit(v) { return v.split('class="argent" data-v="').slice(1).every(function (p) { var n = +/^\d+/.exec(p)[0], e = +/<text[^>]*>(\d+)/.exec(p)[1]; return n === (n < 100 ? e : e * 100); }); }
function eurosCents(q) { var c = cases(q); return c[0] * 100 + c[1]; }
R.centM = function (k, q) { if (k === 2) return [[argent(q.dit), true], [q.bon, pese(q)]]; if (k === 4) return [argent(q.lignes[0][0]), eurosCents(q)]; var e = texte(q.vue).split('=').map(function (t) { return total(t.replace('?', q.bon).split('+').map(argent)); }); return [e[0], e[1]]; };
R.deuxboursesM = function (k, q) { if (k === 3) { var v = q.vue.split('<svg').slice(1).map(function (x) { return total(pieces(x)); }); return [[v[0] > v[1] ? 'à gauche' : v[0] < v[1] ? 'à droite' : 'c’est pareil', true], [nom(q), ecrit(q.vue)]]; } v = q.vue.split('data-k="').slice(1).map(function (x) { return total(pieces(x)); }); var m = Math.max.apply(null, v); return [[v.indexOf(m), v.lastIndexOf(m), true], [q.bon, q.bon, ecrit(q.vue)]]; };
R.bourseM = function (k, q) { return [[total(pieces(q.vue)), true], [q.type === 'nombre' ? q.bon * 100 : eurosCents(q), ecrit(q.vue)]]; };
R.payerM = function (k, q) { return [[argent(q.dit), true], [q.bon, pese(q)]]; };
function prixVus(v) { return texte(v).match(/\d+(?:,\d\d)? ?€|\d+ centimes?/g).map(argent); }
R.achatsM = function (k, q) { var p = prixVus(q.vue); return [[total(p), true, /trois/.test(q.dit) ? 3 : 2], [q.bon, pese(q), p.length]]; };
R.rendreM = function (k, q) { if (k === 1) { var v = nb(q.dit); return [v[1] - v[0], q.bon]; } var p = prixVus(q.vue.split('</svg>')[0])[0], b = total(pieces(q.vue)); return [[b - p, b, true], [q.bon, argent(q.dit), pese(q) && ecrit(q.vue)]]; };
R.virguleM = function (k, q) { if (k === 0) { var p = argent(texte(q.vue)); return [true, seule(q, function (o) { return argent(o.t) === p; })]; } if (k === 1 || k === 3) return [argent(q.lignes[0][0]), eurosCents(q)]; if (k === 2) { p = argent(q.dit); return [true, seule(q, function (o) { return argent(o.t) === p; })]; } return [true, croissant(q, argent)]; };

/* ---------- l'heure, relue sur le dessin des aiguilles ---------- */
function lireMontre(v) { var a = function (c) { var m = new RegExp('class="' + c + '" x1="100" y1="100" x2="([\\d.]+)" y2="([\\d.]+)"').exec(v); return (Math.atan2(m[1] - 100, 100 - m[2]) / 2 / Math.PI + 1) % 1; }, m = Math.round(a('grande') * 60) % 60, h = a('petite') * 12, H = Math.round(h - m / 60); return Math.abs(h - m / 60 - H) < 0.05 ? (H + 12) % 12 * 60 + m : NaN; }
var L12 = {}; for (n = 1; n < 12; n++) L12[O.lettres(n).replace(/^un$/, 'une')] = n; L12.midi = 12;
// « trois heures et quart », « midi moins le quart » : en minutes, sur douze heures
function lireHeure(t) { var s = [], re = /(midi|[a-zà-ÿ]+(?= heures?))(?: heures?)?( et quart| et demie?| moins le quart)?/g, m; while ((m = re.exec(t))) if (L12[m[1]]) s.push((L12[m[1]] * 60 + (!m[2] ? 0 : /et quart/.test(m[2]) ? 15 : /demi/.test(m[2]) ? 30 : -15)) % 720); return s; }
function lireDuree(t) { var h = /(\d+)\s?h/.exec(t), m = /(\d+)\s?min/.exec(t); return (h ? h[1] * 60 : 0) + (m ? +m[1] : 0); }
function numerique(t) { var m = /(\d+)\s?h(?:\s(\d+))?/.exec(t); return m[1] * 60 + +(m[2] || 0); }
function hm(b) { return b[0] % 12 * 60 + b[1]; }
R.heureM = function (k, q) { if (k === 4) { var c = cases(q); return [lireMontre(q.vue), hm(c)]; } if (q.vue) { var v = lireMontre(q.vue); return [true, seule(q, function (o) { return lireHeure(o.t)[0] === v; })]; } v = lireHeure(q.dit)[0]; return [true, seule(q, function (o) { return lireMontre(o.v) === v; }) && q.options.every(function (o) { return lireHeure(o.n)[0] === lireMontre(o.v); })]; };
R.aiguillesM = function (k, q) { var h = lireHeure(q.dit)[0]; if (k === 4) return [[(h + (/demi-heure/.test(q.dit) ? 30 : 15)) % 720, h], [hm(q.bon), hm(q.depart)]]; return [h, hm(q.bon)]; };
R.matinM = function (k, q) { if (k === 0) return bienTrie(q, function (t) { return /10 heures|lève|commence|petit/i.test(t) ? 'le matin' : 'après midi'; }); if (k === 1) return [[lireHeure(q.dit)[0] / 60 + 12, lireMontre(q.vue) / 60], [q.bon, q.bon - 12]]; if (k === 3) return [nb(q.dit)[0] - 12, q.bon]; if (k === 4) { var v = lireMontre(q.vue) + (/l’après-midi/.test(q.dit) ? 720 : 0); return [true, seule(q, function (o) { return numerique(o.t) === v; })]; } var B = { 'on se lève': [6, 8], 'l’école commence': [8, 9], 'la récréation de 10 heures': [10, 11], 'le soleil se lève': [5, 9], 'le petit déjeuner': [6, 9], 'le gouter': [16, 17], 'l’école est finie': [16, 17], 'le bain du soir': [18, 20], 'le diner': [18, 20], 'l’histoire avant de dormir': [19, 21] }[petitNom(q.dit.split('.')[0])]; return [true, seule(q, function (o) { return entre(nb(o.t)[0], B[0], B[1]); })]; };
R.dureeUM = function (k, q) { if (k === 0) return [{ heure: 'h', minute: 'min' }[/« (.+?) »/.exec(q.dit)[1].trim()], nom(q)]; if (k === 1) return [/demi/.test(q.dit) ? 30 : /quart/.test(q.dit) ? 15 : 60, q.bon]; if (k === 2) return bienTrie(q, function (t) { return /nuit|journée|voyage|peinture/.test(t) ? 'heures' : 'minutes'; }); return k === 3 ? [lireDuree(q.dit), q.bon] : [60 - nb(q.dit)[0], q.bon]; };
R.dureesM = function (k, q) { var v = q.vue ? q.vue.split('<svg').slice(1).map(lireMontre) : lireHeure(q.dit); if (k < 3) { var c = q.type === 'cases' ? cases(q) : [q.bon, 0]; return [(v[1] - v[0] + 720) % 720, c[0] * 60 + c[1]]; } if (k === 3) { var a = (v[1] - v[0] + 720) % 720, b = (v[2] - v[0] + 720) % 720; return [a > b ? 'Lina' : a < b ? 'Tom' : 'c’est pareil', nom(q)]; } return [[(v[0] + lireDuree(q.dit)) % 720, v[0]], [hm(q.bon), hm(q.depart)]]; };

/* ---------- les solides et les figures ---------- */
var FORME = { de: 'cube', cadeau: 'cube', balle: 'boule', orange: 'boule', conserve: 'cylindre', tambour: 'cylindre', chaussures: 'pavé', brique: 'pavé', cornet: 'cône', plot: 'cône', tente: 'pyramide', toit: 'pyramide' };
var EULER = { cube: [6, 8, 12], 'pavé': [6, 8, 12], pyramide: [5, 5, 8] };      // faces, sommets, arêtes
function quoi(v) { var f = /data-f="([^"]+)"/.exec(v)[1]; return FORME[f] || f; }
function ciblesDe(v) { return (v.match(/data-k="[^"]*"/g) || []).map(function (x) { return x.slice(8, -1); }); }
function sansArticle(t) { return t.replace(/^(une|un|le|la) /, ''); }
function longueur(p, q) { return Math.hypot(p[0] - q[0], p[1] - q[1]); }
// un point du dessin d'un solide : sommet, arête (sur un trait) ou face, relu dans les tracés
function traces(v) { var L = []; v.replace(/<rect x="([\d.]+)" y="([\d.]+)" width="([\d.]+)" height="([\d.]+)"/g, function (m, x, y, l, h) { x = +x; y = +y; l = +l; h = +h; L.push([[x, y], [x + l, y], [x + l, y + h], [x, y + h]]); }); v.replace(/<path d="(M[^"]+z)"/g, function (m, d) { var P = [], c = [0, 0]; d.replace(/([MLlhvHV])([-\d. ]*)/g, function (z, o, n) { var t = (n.match(/-?[\d.]+/g) || []).map(Number); while (t.length) { if (o === 'M' || o === 'L') { c = [t.shift(), t.shift()]; if (o === 'M') o = 'L'; } else if (o === 'l') c = [c[0] + t.shift(), c[1] + t.shift()]; else if (o === 'h') c = [c[0] + t.shift(), c[1]]; else if (o === 'v') c = [c[0], c[1] + t.shift()]; P.push(c); } }); L.push(P); }); return L; }
function nature(v, p) { var T = traces(v), r = 'face'; T.forEach(function (P) { P.forEach(function (a, i) { var b = P[(i + 1) % P.length], d = longueur(a, b); if (longueur(a, p) < 1.5) r = 'sommet'; else if (r !== 'sommet' && d > 1 && Math.abs(longueur(a, p) + longueur(b, p) - d) < 0.4) r = 'arête'; }); }); return r; }
R.solidesM = function (k, q) { var b, t = ciblesDe(q.vue); if (k < 4) { b = sansArticle(k < 2 ? q.dit.replace('Touche ', '').replace('.', '') : /d’(.+?)\s\?/.exec(q.dit)[1]); return [[1, b], [t.filter(function (x) { return (FORME[x] || x) === b; }).length, FORME[q.bon] || q.bon]]; } return [[/aucune face plate/.test(q.dit) ? 'boule' : /disque dessous/.test(q.dit) ? 'cône' : /deux disques/.test(q.dit) ? 'cylindre' : /triangle/.test(q.dit) ? 'pyramide' : 'cube', 6], [q.bon, t.length]]; };
R.nomSolidesM = function (k, q) { return [quoi(q.vue), sansArticle(nom(q))]; };
R.decrireM = function (k, q) {
  if (k < 2) { var ok = true, n = 0; q.vue.replace(/data-k="([^"]+)"[^>]*><rect class="fond" x="([-\d.]+)" y="([-\d.]+)"/g, function (m, w, x, y) { n++; ok = ok && nature(q.vue.replace(/<g class="cible".*/, ''), [+x + 12, +y + 12]) === w; }); return [[true, 3, /sur une? (\S+)\./.exec(q.dit)[1]], [ok, n, q.bon]]; }
  if (k === 2) return [nature(q.vue, /data-p="([^"]+)"/.exec(q.vue)[1].split(' ').map(Number)), sansArticle(nom(q))];
  if (k === 3) return [EULER[quoi(q.vue)][/faces/.test(q.dit) ? 0 : /sommets/.test(q.dit) ? 1 : 2], q.bon];
  return [/5 faces|8 arêtes/.test(q.dit) ? 'pyramide' : /plus longues/.test(q.dit) ? 'pavé' : 'cube', sansArticle(nom(q))];
};
R.facesM = function (k, q) { if (k === 0) return [[6, 4], cases(q)]; if (k === 1) return bienTrie(q, function (t) { return /carrés|sont pareilles/.test(t) ? 'cube' : 'pavé'; }); if (k === 3) return [[2, 4], cases(q)]; return [k === 2 ? 6 - nb(q.dit)[0] : 6 * nb(q.dit)[0], q.bon]; };
R.batirM = function (k, q) { if (k === 3) { var e = EULER[quoi(q.vue)]; return [[e[1], e[2]], cases(q)]; } return [/cube/.test(q.dit) ? { 'carré': 6 } : /pavé/.test(q.dit) ? { grand: 2, long: 2, petit: 2 } : { 'carré': 1, triangle: 4 }, q.bon]; };
// une figure relue d'après ses sommets
function sommetsF(v) { return (v.match(/class="fig" d="M[^"]+z"/g) || []).map(function (d) { return d.slice(16, -2).split('L').map(function (p) { return p.split(' ').map(Number); }); }); }
function angles(P) { return P.map(function (b, i) { var a = P[(i + P.length - 1) % P.length], c = P[(i + 1) % P.length], u = Math.atan2(a[1] - b[1], a[0] - b[0]) - Math.atan2(c[1] - b[1], c[0] - b[0]); u = Math.abs(u * 180 / Math.PI) % 360; return u > 180 ? 360 - u : u; }); }
function droits(P) { return angles(P).filter(function (x) { return Math.abs(x - 90) < 0.7; }).length; }
function presque(P) { return angles(P).some(function (x) { return Math.abs(x - 90) >= 0.7 && Math.abs(x - 90) < 7; }); }
function classe(P) { if (!P) return 'cercle'; var l = P.map(function (p, i) { return longueur(p, P[(i + 1) % P.length]); }), eg = Math.max.apply(null, l) - Math.min.apply(null, l) < 0.6; if (P.length === 3) return droits(P) ? 'triangle rectangle' : 'triangle'; if (P.length === 4 && droits(P) === 4) return eg ? 'carré' : 'rectangle'; return P.length === 4 && eg ? 'losange' : 'autre'; }
R.motsGeoM = function (k, q) {
  var P = sommetsF(q.vue || '')[0], t; if (k < 2) { t = []; q.vue.replace(/data-k="([^"]+)"[^>]*><rect class="fond" x="([-\d.]+)" y="([-\d.]+)"/g, function (m, w, x, y) { t.push([w, [+x + 12, +y + 12]]); }); if (k === 1) { var i = 0; angles(P).forEach(function (x, j) { if (Math.abs(x - 90) < 0.7) i = j; }); return [[i, 1, true], [q.bon, droits(P), longueur(t[q.bon][1], P[i]) < 0.3]]; } var s = t.filter(function (x) { return P.some(function (p) { return longueur(p, x[1]) < 0.3; }); }).map(function (x) { return x[0]; }); return [[['sommet'], 2, / (sommet|côté)\./.exec(q.dit)[1]], [s, t.length, q.bon]]; }
  if (k === 2) return [/droits/.test(q.dit) ? droits(P) : P.length, q.bon]; if (k === 3) { if (!P) return ['le centre du cercle', nom(q)]; t = /data-p="([^"]+)"/.exec(q.vue)[1].split(' ').map(Number); return [P.some(function (p) { return longueur(p, t) < 0.3; }) ? 'un sommet' : 'un côté', nom(q)]; }
  return [/équerre|angle/.test(q.dit) ? 'une équerre' : /cercle/.test(q.dit) ? 'un compas' : /trait/.test(q.dit) ? 'une règle' : 'un sommet', nom(q)];
};
R.figuresM = function (k, q) {
  if (k === 0) { var c = classe(sommetsF(q.vue)[0]), noms = q.options.map(function (o) { return sansArticle(o.t); }); return [[c, false], [sansArticle(nom(q)), noms.indexOf('carré') >= 0 && noms.indexOf('rectangle') >= 0 && /^(carré|rectangle)$/.test(c)]]; }
  if (k === 3) return [/centre/.test(q.dit) ? 'cercle' : /aucun angle/.test(q.dit) ? 'triangle' : /3 côtés/.test(q.dit) ? 'triangle rectangle' : /longs/.test(q.dit) ? 'rectangle' : 'carré', sansArticle(nom(q))];
  var F = q.vue.split('data-k="').slice(1).map(function (v) { return sommetsF(v)[0]; }), b = /Touche le (.+)\./.exec(q.dit)[1], l = F.map(classe); return [[q.bon, 1, false], [l.indexOf(b), l.filter(function (x) { return x === b || b === 'rectangle' && x === 'carré' || b === 'triangle' && x === 'triangle rectangle'; }).length, F.some(function (P) { return P && presque(P); })]];
};
R.proprietesM = function (k, q) { var v = q.vue ? nb(texte(q.vue)) : []; if (k === 0) return [[v[0], 'carré'], [q.bon, classe(sommetsF(q.vue)[0])]]; if (k === 1) { var m = /M([\d.]+),([\d.]+)L([\d.]+),([\d.]+)" stroke/.exec(q.vue); return [[m[2] === m[4] ? Math.max(v[0], v[1]) : Math.min(v[0], v[1]), 'rectangle'], [q.bon, classe(sommetsF(q.vue)[0])]]; } if (k === 2) return [[4, 4], cases(q)]; if (k === 3) return bienTrie(q, function (t) { return /4 côtés égaux|4 angles droits|face à face/.test(t) ? 'vrai' : 'faux'; }); var c = classe(sommetsF(q.vue)[0]), eg = Math.min.apply(null, v) === Math.max.apply(null, v); return [[c === 'carré' ? 'oui' : 'non', c !== 'rectangle'], [nom(q), eg]]; };
R.outilsM = function (k, q) {
  if (k === 0 || k === 3) { var P = []; q.vue.replace(/<line x1="([\d.-]+)" y1="([\d.-]+)"/g, function (m, x, y) { P.push([+x + 7, +y + 7]); }); P = [P[0], P[2], P[4]]; var e = Math.abs((P[2][0] - P[0][0]) * (P[1][1] - P[0][1]) - (P[2][1] - P[0][1]) * (P[1][0] - P[0][0])) / longueur(P[0], P[2]); return [[e < 0.5 ? 'oui' : 'non', true], [nom(q), e < 0.5 || e > 7]]; }
  P = /class="angle" d="M([^"]+)"/.exec(q.vue)[1].split('L').map(function (p) { return p.split(' ').map(Number); }); var g = angles(P)[1], v = /class="regle" transform="translate\(([\d.]+) ([\d.]+)\)/.exec(q.vue); return [[Math.abs(g - 90) < 0.5 ? 'oui' : 'non', P[1][0], P[1][1]], [nom(q), +v[1], +v[2]]];
};
R.tracerM = function (k, q) {
  if (k === 4) return [[true, true, q.modele.length], [q.modele.every(function (s) { return s[0] !== s[1] && s[0] >= 0 && s[1] < 25; }), global.Gestes.morceaux(5, q.modele).join() !== global.Gestes.morceaux(5, q.modele.slice(1)).join(), nb(q.aide)[0]]];
  var xy = function (i) { return [i % q.l, Math.floor(i / q.l)]; }; if (k === 3) return [[q.croix[0], nb(q.dit)[0]], [q.sol[0], longueur(xy(q.sol[0]), xy(q.sol[1]))]];
  var p = q.traits.length === 2 ? [q.traits[0][0], q.traits[0][1], q.traits[1][1]] : q.traits[0].slice(); return [['rectangle', 'carré', 'triangle rectangle'][k], classe(p.concat(q.sol).map(xy))];
};


/* ---------- se repérer et les données ---------- */
// les cibles d'un dessin : { k, n nom, x, y, l, h }
function places(v) { var t = []; v.replace(/<g class="cible"([^>]*)><rect class="fond" x="([-\d.]+)" y="([-\d.]+)" width="([\d.]+)" height="([\d.]+)"/g, function (m, a, x, y, l, h) { t.push({ k: /data-k="([^"]*)"/.exec(a)[1], n: /aria-label="([^"]*)"/.exec(a)[1], x: +x, y: +y, l: +l, h: +h }); }); return t; }
// l'élément le plus proche dans une direction, sur la même ligne ou la même colonne
function vers(T, o, dx, dy, i) { var L = T.filter(function (p) { var X = p.x - o.x, Y = p.y - o.y; return dx ? Math.abs(Y) < 1 && X * dx > 1 : Math.abs(X) < 1 && Y * dy > 1; }).sort(function (a, b) { return Math.abs(a.x - o.x) + Math.abs(a.y - o.y) - Math.abs(b.x - o.x) - Math.abs(b.y - o.y); }); return L[(i || 1) - 1]; }
function article(t) { return t.replace(/^du /, 'le ').replace(/^(de |d’)/, ''); }
function nomme(T, n) { return T.filter(function (p) { return p.n === n; })[0]; }
var COTE = { 'au-dessus': [0, -1], 'en dessous': [0, 1], 'à droite': [1, 0], 'à gauche': [-1, 0] };
function objets(v) { var t = []; v.replace(/<rect x="([\d.]+)" y="([\d.]+)" width="94"[^>]*>(<g data-o="([^"]+)">)?/g, function (m, x, y, g, o) { t.push({ o: o || '', x: +x, y: +y }); }); return t; }
R.motsPosM = function (k, q) {
  var T = places(q.vue), m, o; if (k === 0) { m = /il juste (au-dessus|en dessous|à droite|à gauche) (d[ue’].+?)\s\?/.exec(q.dit.replace('y a-t-il', 'il')); m[2] = article(m[2]); return [vers(T, nomme(T, m[2]), COTE[m[1]][0], COTE[m[1]][1]).k, q.bon]; }
  if (k === 1) { m = /entre (.+) et (.+)\./.exec(q.dit); var A = nomme(T, m[1]), B = nomme(T, m[2]); return [T.filter(function (p) { return Math.abs(p.x - (A.x + B.x) / 2) < 1 && Math.abs(p.y - (A.y + B.y) / 2) < 1; })[0].k, q.bon]; }
  if (k === 2) { m = /juste (devant|derrière) (.+?)\s\?/.exec(q.dit); o = nomme(T, m[2]); var f = +/translate\((\d+) \d+\)"><g data-drapeau/.exec(q.vue)[1] > o.x ? 1 : -1; return [+vers(T, o, m[1] === 'devant' ? f : -f, 0).k, q.bon]; }
  if (k === 3) { var s = +/rotate\((\d+)\) scale/.exec(q.vue)[1] / 90, d = ['le haut', 'la droite', 'le bas', 'la gauche'].indexOf(/vers (.+?)\./.exec(q.dit)[1]), w = ['devant lui', 'à sa droite', 'derrière lui', 'à sa gauche'].indexOf(/est (devant lui|à sa droite|derrière lui|à sa gauche)/.exec(q.dit)[1]), g = [[0, -1], [1, 0], [0, 1], [-1, 0]][(s + w) % 4]; o = T.filter(function (p) { var X = p.x + p.l / 2 - 145, Y = p.y + p.h / 2 - 113; return X * g[0] + Y * g[1] > 50; }); return [[s, 1, o[0].k], [d, o.length, q.bon]]; }
  var E = objets(q.vue), noms = {}; T.forEach(function (p) { p.o = ''; }); m = /juste (au-dessus|en dessous) (d.+?) et juste (à droite|à gauche) (d.+?)\. Touche/.exec(q.dit); var ok = T.filter(function (p) { return [[m[1], m[2]], [m[3], m[4]]].every(function (c) { var x = p.x + 2 - COTE[c[0]][0] * 100, y = p.y + 2 - COTE[c[0]][1] * 80, e = E.filter(function (z) { return Math.abs(z.x - x) < 1 && Math.abs(z.y - y) < 1; })[0]; return e && e.o && nomObjet(e.o) === article(c[1]); }); }); return [[1, String(q.bon)], [ok.length, ok[0].k]];
};
var OBJETS_CP = global.Exos.dessins.OBJETS; function nomObjet(o) { return OBJETS_CP[o] ? OBJETS_CP[o][1] : { tente: 'la tente', toit: 'le toit pointu' }[o]; }
R.situerM = function (k, q) {
  var T = places(q.vue), lieu = function (l) { return +new RegExp('translate\\((\\d+) 0\\)"><g data-lieu="' + l + '"').exec(q.vue)[1]; }, dir = function (l) { return lieu(l) > 100 ? 1 : -1; }, m, o, p, c = /du côté de la (fenêtre|porte)|près de la (fenêtre|porte)/.exec(q.dit), d = c && dir((c[1] || c[2]).replace('ê', 'e'));
  if (k === 0) { m = /juste (devant|derrière) (.+?)\s\?/.exec(q.dit); p = vers(T, nomme(T, m[2]), 0, m[1] === 'devant' ? -1 : 1); }
  if (k === 1) p = vers(T, nomme(T, article(/à côté (d.+?), du/.exec(q.dit)[1])), d, 0);
  if (k === 2) { var y = T.map(function (z) { return z.y; }).filter(function (z, i, t) { return t.indexOf(z) === i; }).sort(function (a, b) { return a - b; }); m = /premier rang,/.test(q.dit) ? 0 : /milieu/.test(q.dit) ? 1 : 2; p = T.filter(function (z) { return z.y === y[m]; }).sort(function (a, b) { return (b.x - a.x) * d; })[0]; }
  if (k === 3) { m = /rang (?:que |qu’)(.+?), et dans la même colonne (?:que |qu’)(.+?)\./.exec(q.dit); p = T.filter(function (z) { return z.y === nomme(T, m[1]).y && z.x === nomme(T, m[2]).x; })[0]; }
  if (k === 4) { o = nomme(T, /^(\S+) se lève/.exec(q.dit)[1]); p = vers(T, vers(T, o, 0, /avance/.test(q.dit) ? -1 : 1), d, 0, nb(q.dit)[0]); }
  return [[+p.k, true], [q.bon, q.aide.slice(-p.n.length - 1, -1) === p.n]];
};
R.planM = function (k, q) {
  var V = { chambre: {}, plan: {} }, bouts = q.vue.split('data-vue="').slice(1); bouts.forEach(function (b) { var n = b.slice(0, b.indexOf('"')); b.replace(/data-m="([^"]+)" data-x="([\d.]+)" data-y="([\d.]+)"/g, function (m, o, x, y) { V[n][o] = [+x, +y]; }); });
  var tour = V.plan.porte[1] > V.chambre.porte[1], but = q.vue.indexOf('data-vue="chambre"') >= 0 && /class="cible"/.test(bouts[0]) ? 'chambre' : 'plan', de2 = but === 'plan' ? 'chambre' : 'plan', cherche = k === 1 || k === 4 ? Object.keys(V.chambre).filter(function (m) { return !V.plan[m]; })[0] : 'marque', x0 = { chambre: 4, plan: 200 }, p = V[de2][cherche], conv = function (z) { var c = (z[0] - x0[de2]) / 58, l = (z[1] - 23) / 58; if (tour) { c = 2 - c; l = 3 - l; } return [x0[but] + c * 58, 23 + l * 58]; }, w = conv(p), t = places(q.vue).filter(function (c) { return Math.abs(c.x - 1 - w[0]) < 1 && Math.abs(c.y - 1 - w[1]) < 1; })[0];
  var pareil = Object.keys(V[but]).every(function (m) { if (m === 'porte') return true; var z = conv(V[de2][m]); return z[0] === V[but][m][0] && z[1] === V[but][m][1]; }); return [[+t.k, true, tour], [q.bon, pareil, /demi-tour/.test(q.dit)]];
};
function pile(q) { return /data-t="([^"]+)"/.exec(q.vue)[1].split(' ').map(Number); }
function somme(t) { return t.reduce(function (a, b) { return a + b; }, 0); }
R.cubesM = function (k, q) { if (k === 1) return [somme(pile(q)), q.bon]; if (k === 3) { var n = somme(pile(q)); return [[n, n / 2], cases(q)]; } return [[nb(q.aide)[0], k === 4], [somme(q.modele), !!q.plan && nb(texte(q.plan)).join() === q.modele.join()]]; };
function suivre(d, p) { p.forEach(function (x) { d = global.Exos.pas(d, x); }); return d; }
function lirePas(t) { var p = []; t.split(', ').forEach(function (o) { if (/^avance/.test(o)) for (var i = nb(o)[0]; i > 0; i--) p.push('a'); else p.push(/droite/.test(o) ? 'd' : 'g'); }); return p; }
R.deplacementM = function (k, q) {
  var P; if (k !== 1 && k !== 3) { P = /class="robot" transform="translate\((\d+) (\d+)\) rotate\((\d+)\)/.exec(q.vue); P = [(P[1] - 30) / 60, (P[2] - 30) / 60, P[3] / 90]; }
  if (k === 0 || k === 4) { var f = suivre(P, lirePas(/Il fait : (.+?)\. Touche/.exec(q.dit)[1])); return [[f[1] * 6 + f[0], ['le haut', 'la droite', 'le bas', 'la gauche'][P[2]]], [q.bon, /vers (.+?)\./.exec(q.dit)[1]]]; }
  if (k === 2) { var but = /<path d="M([^"]+)" fill="none" stroke="#f2a52b"/.exec(q.vue)[1].split('L').map(function (c) { return c.split(' ').map(function (z) { return (z - 30) / 60; }).join(); }).join(' '); return [true, seule(q, function (o) { var d = P, c = [P.slice(0, 2).join()]; if (o.v.match(/data-f="./g).map(function (z) { return z.slice(-1); }).join('') !== lirePas(o.n).join('')) return false; lirePas(o.n).forEach(function (x) { d = global.Exos.pas(d, x); if (x === 'a') c.push(d.slice(0, 2).join()); }); return c.join(' ') === but; })]; }
  f = suivre(q.depart, q.sol); return [[f[0], f[1], k === 1 ? 2 : 3], [q.but[0], q.but[1], q.sol.filter(function (x) { return x !== 'a'; }).length]];
};
// les mots d'un dessin, et leur place
function mots(v) { var t = []; v.replace(/<text x="(-?[\d.]+)" y="(-?[\d.]+)"[^>]*>([^<]*)</g, function (m, x, y, s) { t.push({ x: +x, y: +y, t: s }); }); return t; }
function lireBarres(v) { var M = mots(v), e = M.filter(function (m) { return m.x === 32; }).sort(function (a, b) { return b.y - a.y; }), pas = (e[1].t - e[0].t) / (e[0].y - e[1].y), r = {}; v.replace(/class="barreD"><rect x="([\d.]+)" y="([\d.]+)" width="50" height="([\d.]+)"/g, function (m, x, y, h) { r[M.filter(function (w) { return w.x === +x + 25; })[0].t] = Math.round((e[0].y - 5 - y) * pas); }); return r; }
function lireTab(v) { var M = mots(v), c = M.filter(function (m) { return m.y === 31; }), l = M.filter(function (m) { return m.x === 41; }), r = {}; l.forEach(function (a) { r[a.t] = {}; c.forEach(function (b) { var z = M.filter(function (m) { return m.x === b.x && m.y === a.y; })[0].t; r[a.t][b.t] = z === '?' ? z : +z; }); }); return r; }
function entre2(t) { return (t.match(/« (.+?) »/g) || []).map(function (x) { return x.slice(2, -2); }); }
R.produireM = function (k, q) {
  var no, M, c; if (k < 2) { no = k ? [].concat.apply([], q.lignes).filter(function (x) { return typeof x === 'string'; }) : q.noms; M = mots(q.vue).map(function (m) { return m.t; }); return [no.map(function (n) { return M.filter(function (m) { return m === n; }).length; }).concat(M.length), (k ? cases(q) : q.bon).concat(somme(k ? cases(q) : q.bon))]; }
  if (k === 2) { M = lireTab(q.vue).nombre; return [q.noms.map(function (n) { return M[n]; }), q.bon]; }
  if (k === 3) { M = function (n, w) { return +new RegExp(n + ' a [^.]*?(\\d+) ' + w).exec(q.dit)[1]; }; return [[M('Lina', 'billes'), M('Lina', 'cartes'), M('Tom', 'billes'), M('Tom', 'cartes')], cases(q)]; }
  c = nb(q.dit); return [[c[0], c[0] + c[1], c[0] - c[2]].concat(q.noms), q.bon.concat([0, 1, 3].map(function (i) { return entre2(q.dit)[i === 3 ? 3 : i]; }))];
};
R.lireBarresM = function (k, q) { var B = lireBarres(q.vue), w = entre2(q.dit), no = Object.keys(B), v = no.map(function (n) { return B[n]; }); if (k === 0) return [B[w[0]], q.bon]; if (k === 1) { var x = Math[/plus/.test(q.dit) ? 'max' : 'min'].apply(null, v); return [[true, no.length], [seule(q, function (o) { return B[o.t] === x; }), q.options.length]]; } return [k === 3 ? somme(v) : B[w[0]] - B[w[1]], q.bon]; };
R.lireTableauM = function (k, q) {
  var T = lireTab(q.vue), l = Object.keys(T), c = Object.keys(T[l[0]]), dans = function (L) { var d = q.dit.slice(q.dit.indexOf('. ')); return L.filter(function (n) { return new RegExp('(^|[ ])' + n + '(?=[ .?]|$)').test(d); })[0]; }, i = dans(l), j = dans(c);
  if (k === 0) return [T[i][j], q.bon]; if (k === 1) return [l.indexOf(i) * c.length + c.indexOf(j), q.bon]; if (k === 2) return [i ? somme(c.map(function (x) { return T[i][x]; })) : somme(l.map(function (x) { return T[x][j]; })), q.bon];
  if (k === 3) { var m = Math.max.apply(null, l.map(function (x) { return T[x][j]; })); return [true, seule(q, function (o) { return T[o.t][j] === m; })]; }
  l.forEach(function (x) { c.forEach(function (y) { if (T[x][y] === '?') { i = x; j = y; } }); }); return [T[i].total - T[i][c[1 - c.indexOf(j)]], q.bon];
};

// repris par refaire-ce2.js
Object.defineProperty(R, 'outils', { value: { texte: texte, NOMS: NOMS, val: val, lu: lu, seule: seule, nom: nom, calc: calc, cases: cases, compte: compte, bienTrie: bienTrie, petitNom: petitNom, entre: entre, total: total, pieces: pieces, ecrit: ecrit, lireMontre: lireMontre, hm: hm, quoi: quoi, sansArticle: sansArticle, longueur: longueur, sommetsF: sommetsF, angles: angles, droits: droits, classe: classe, nature: nature, mots: mots, lireBarres: lireBarres, lireTab: lireTab, entre2: entre2, EULER: EULER, FORME: FORME, ciblesDe: ciblesDe } });
