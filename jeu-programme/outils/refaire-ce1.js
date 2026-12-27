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
