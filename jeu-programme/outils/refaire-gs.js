/* Chaque question de la grande section refaite d'après ce que voit et entend l'enfant (les objets dessinés, les mots dits), comme refaire-ce1.js.
 * Une fonction par exercice : (k, question) → [réponse recalculée, réponse donnée]. */
'use strict';
var R = module.exports = {};
function comb(re, t) { return (t.match(re) || []).length; }
function o(t) { return comb(/<g class="o /g, t); }
function nb(t) { return (t.match(/\d+/g) || []).map(Number); }
function groupe(t, c) { var i = t.indexOf('<g class="' + c + '">'), n = 0, re = /<g\b|<\/g>/g, m; re.lastIndex = i; while ((m = re.exec(t))) { n += m[0] === '</g>' ? -1 : 1; if (!n) return t.slice(i, m.index); } return ''; }
function boites(t) { return t.split('<g class="boite">').slice(1).map(o); }
// la carte donnée porte le bon chiffre et le bon nombre de jetons ; les autres, non
function cartes(q, n) { var x = q.options.map(function (c) { var c2 = +/>(\d+)<\/text>/.exec(c.v)[1], j = comb(/class="j"/g, c.v); return j && j !== c2 ? -1 : c2; }); return [[n, 1], [x[q.bon], x.filter(function (y) { return y === n; }).length]]; }
function seule(q, f) { var t = q.options.filter(f); return [[true, 1], [f(q.options[q.bon]), t.length]]; }
function perles(t) { return (t.match(/data-p="[^"]+"/g) || []).map(function (x) { return x.slice(8, -1); }); }
function structure(t) { var v = []; return t.map(function (x) { if (v.indexOf(x) < 0) v.push(x); return 'ABC'[v.indexOf(x)]; }).join(''); }
function extreme(t, g) { return t.indexOf(Math[g ? 'max' : 'min'].apply(null, t)); }
R.compterG = function (k, q) { return cartes(q, o(q.vue)); };
R.construireG = function (k, q) { var n = k === 4 ? o(q.vue) : nb(q.dit)[0]; return [[n, true], [q.bon, q.reserve > q.bon && q.reserve < 13]]; };
R.comparerG = function (k, q) { var t = boites(q.vue), i = extreme(t, /plus \?/.test(q.dit)); return [[i, 1], [q.bon, t.filter(function (x) { return x === t[i]; }).length]]; };
R.composerG = function (k, q) { return cartes(q, nb(q.dit)[0] - o(q.vue)); };
R.unplusG = function (k, q) { var n = o(groupe(q.vue, 'avant')); return n !== nb(q.dit)[0] ? [n, nb(q.dit)[0]] : cartes(q, /enlève/.test(q.dit) ? n - 1 : n + 1); };
R.chiffresG = function (k, q) {
  if (k < 2) { var L = {}, i; for (i = 0; i < 20; i++) L[global.Exos.lettres(i)] = i; return cartes(q, L[/nombre (.+)\./.exec(q.dit)[1]]); } if (k === 2) return cartes(q, o(q.vue)); if (k === 3) { var n = +/>(\d+)<\/text>/.exec(q.vue)[1], t = boites(q.vue); return [[n, 1], [t[q.bon], t.filter(function (x) { return x === n; }).length]]; }
  var v = q.items.map(function (x) { return +x.t; }); return [v.slice().sort(function (a, b) { return a - b; }), q.bon.map(function (i) { return v[i]; })];
};
// la place se compte à partir du drapeau, quel que soit le côté
R.rangG = function (k, q) { var x = [], re = /translate\((\d+) 6\)"><g class="cible" data-k="(\d+)"/g, m, d = +/translate\((\d+) 0\)"><g class="drapeau"/.exec(q.vue)[1]; while ((m = re.exec(q.vue))) x.push([Math.abs(+m[1] - d), m[2]]); x.sort(function (a, b) { return a[0] - b[0]; }); var mots = ['première', 'deuxième', 'troisième', 'quatrième', 'cinquième', 'sixième'], w = /la (\S+) voiture/.exec(q.dit)[1]; return [+x[w === 'dernière' ? x.length - 1 : mots.indexOf(w)][1], q.bon]; };
R.deplacerG = function (k, q) { var p = 1 + q.vue.split('class="pion"')[0].split('class="cible"').length - 2, d = nb(q.dit)[0]; return [/recule/.test(q.dit) ? p - d : p + d, q.bon]; };
R.partiesG = function (k, q) { if (k === 2) return cartes(q, +/etiquette"><text[^>]*>(\d+)/.exec(q.vue)[1] + o(q.vue)); if (k === 3) return cartes(q, nb(q.dit)[0] - o(q.vue)); return cartes(q, o(q.vue)); };
R.transformerG = function (k, q) { var x = o(groupe(q.vue, 'avant')), y = o(groupe(q.vue, 'apres')); return nb(q.dit).join() !== [x, y].join() || (y > x) !== /ajouté/.test(q.dit) ? [[x, y], nb(q.dit)] : cartes(q, Math.abs(x - y)); };
R.partagerG = function (k, q) { return cartes(q, k === 3 ? o(q.vue) / 2 : o(q.vue) / comb(/class="lapin"/g, q.vue)); };
var OB = global.Exos.dessins.OBJETS;
R.solidesG = function (k, q) { var s; if (k < 3) { s = / (\S+)\.$/.exec(q.dit)[1]; return seule(q, function (x) { return x.v.indexOf('sol-' + s + '"') > 0; }); } s = /sol-([^"]+)"/.exec(q.vue)[1]; return seule(q, function (x) { var f = Object.keys(OB).filter(function (y) { return OB[y][1] === x.n; })[0], c = OB[f][0]; return c === s || s === 'pavé' && c === 'cube' || s === 'cube' && c === 'pavé'; }); };
// la forme est relue dans le dessin : ses sommets, ses angles et ses côtés
function lire(v) { var m = /d="M([^"]+)z"/.exec(v); if (!m) return ['disque']; var p = m[1].split('L').map(function (x) { return x.split(' ').map(Number); }); if (p.length === 3) return ['triangle']; var c = p.map(function (x, i) { var y = p[(i + 1) % 4]; return Math.hypot(x[0] - y[0], x[1] - y[1]); }); return Math.abs(c[0] - c[1]) < 1 ? ['carré', 'rectangle'] : ['rectangle']; }
R.formesG = function (k, q) { if (k < 3) { var f = / (\S+)\.$/.exec(q.dit)[1]; return seule(q, function (x) { return lire(x.v).indexOf(f) >= 0; }); } var t = q.options.map(function (x) { return lire(x.v); }), m = ['triangle', 'disque', 'rectangle'].filter(function (f) { return t.filter(function (x) { return x.indexOf(f) >= 0; }).length === 3; }); return [[1, true], [m.length, t[q.bon].indexOf(m[0]) < 0]]; };
R.assemblerG = function (k, q) { var c = function (v) { return perles(v).sort().join('|'); }, m = c(q.vue); return seule(q, function (x) { return c(x.v) === m; }); };
function longueurs(t) { return (t.match(/data-l="\d+"/g) || []).map(function (x) { return +nb(x)[0]; }); }
R.longueurG = function (k, q) { if (!k) return [extreme(longueurs(q.vue), /long/.test(q.dit)), q.bon]; var t = q.items.map(function (x) { return longueurs(x.v)[0]; }), s = t.slice().sort(function (a, b) { return /plus long au/.test(q.dit) ? b - a : a - b; }); return [s, q.bon.map(function (i) { return t[i]; })]; };
R.memelongueurG = function (k, q) { return [longueurs(q.objet)[0] / 30, q.bon]; };
// ce que disent les balances : [plus lourd, plus léger] ; la gauche descend quand s vaut -1
function pesees(v) { return v.split('class="balance"').slice(1).map(function (b) { var p = (b.match(/data-o="[^"]+"/g) || []).map(function (x) { return x.slice(8, -1); }), s = +/data-s="(-?\d)"/.exec(b)[1]; return s ? s < 0 ? p : p.slice().reverse() : null; }); }
var NOMS = { 'la plume': 'plume', 'le ballon de baudruche': 'baudruche', 'la pomme': 'pomme', 'le livre': 'livre', 'la pierre': 'pierre', 'l’haltère': 'enclume' };
function ranger(v) { var p = pesees(v); if (p[0][1] === p[1][0]) return [p[0][0], p[0][1], p[1][1]]; return p[1][1] === p[0][0] ? [p[1][0], p[1][1], p[0][1]] : null; }
R.masseG = function (k, q) { if (k < 2) return [pesees(q.vue)[0][/lourd/.test(q.dit) ? 0 : 1], q.bon]; var g = ranger(q.vue); if (k === 4) return [g.slice().reverse(), q.bon.map(function (i) { return NOMS[q.items[i].n]; })]; return seule(q, function (x) { return NOMS[x.n] === g[/lourd/.test(q.dit) ? 0 : 2]; }); };
R.egalG = function (k, q) { var c = function (v) { return comb(/<rect/g, v); }, d = function (v) { return +/data-o="(\d+)"/.exec(v)[1]; }; if (k < 2) return seule(q, function (x) { return !pesees(x.v)[0]; }); if (k < 4) return seule(q, function (x) { return c(x.v) === d(q.vue); }); var t = q.vue.split('class="balance"').slice(1).map(function (b) { return [/data-o="([a-z]+)"/.exec(b)[1], d(b)]; }).sort(function (a, b) { return b[1] - a[1]; }); return seule(q, function (x) { return NOMS[x.n] === t[/lourd/.test(q.dit) ? 0 : 1][0]; }); };
// la plus courte répétition qui explique toute la suite
function apres(t) { for (var p = 2; p < 5; p++) if (t.length >= 2 * p && t.every(function (x, i) { return i < p || x === t[i - p]; })) return t[t.length - p]; return null; }
R.motifG = function (k, q) { var b = apres(perles(q.vue)); return seule(q, function (x) { return perles(x.v)[0] === b; }); };
R.intrusG = function (k, q) { return [[q.bon], global.Exos.reparerSuite(perles(q.vue))]; };
R.transcrireG = function (k, q) { var m = structure((q.vue.match(/class="o [a-z]+"/g) || [])); return seule(q, function (x) { return structure(perles(x.v)) === m; }); };
R.evolutifG = function (k, q) { var t = q.vue.split('class="tour"').slice(1).map(function (x) { return comb(/rx="3"/g, x); }), p = t[1] - t[0]; if (t.some(function (x, i) { return i && x - t[i - 1] !== p; })) return [t, 'régulier']; return seule(q, function (x) { return comb(/rx="3"/g, x.v) === t[3] + p; }); };
