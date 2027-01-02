/* Chaque question de la petite et de la moyenne section refaite d'après ce que voit et entend l'enfant : les objets dessinés (data-m), leur place, les mots dits. Comme refaire-gs.js, et sans rien prendre à exos-mat.js :
 * les noms, les familles, les syllabes et les histoires sont écrits ici une deuxième fois. Une fonction par exercice : (k, question) → [réponse recalculée, réponse donnée]. */
'use strict';
var R = module.exports = {};
var NB = { un: 1, une: 1, deux: 2, trois: 3, quatre: 4, cinq: 5, six: 6 }, SG = { œufs: 'o:oeuf', œuf: 'o:oeuf', salades: 'o:salade', salade: 'o:salade' };
function objets(t) { return (String(t || '').match(/<g class="o" data-m="[^"]+"/g) || []).map(function (x) { return x.slice(21, -1); }); }
// le nom du dessin, d'après le mot dit : au pluriel ou non
function dessinDe(mot) { mot = mot.replace(/[.,?!]/g, ''); if (SG[mot]) return SG[mot]; return /^(souris|noix|ours|bus)$/.test(mot) ? mot : mot.replace(/([ae])ux$/, '$1u').replace(/oux$/, 'ou').replace(/s$/, ''); }
function morceau(t, c) { var i = t.indexOf('<g class="' + c + '">'), n = 0, re = /<g\b|<\/g>/g, m; if (i < 0) return ''; re.lastIndex = i; while ((m = re.exec(t))) { n += m[0] === '</g>' ? -1 : 1; if (!n) return t.slice(i, m.index); } return ''; }
function cibles(t) { return t.split('<g class="cible" data-k="').slice(1); }
// une seule réponse convient, et c'est la bonne
function seule(q, f) { return [[true, 1], [!!f(q.options[q.bon]), q.options.filter(f).length]]; }
function touche(q, f) { var c = cibles(q.vue); return [[true, 1], [!!f(c[q.bon], q.bon), c.filter(f).length]]; }
function pareils(t, n, m) { var o = objets(t); return o.length === n && o.every(function (x) { return x === (m || o[0]); }); }
// on ne compte que des objets bien séparés, et qui ne sortent pas de leur carte
function separes(t, T) { var b = (t.match(/data-m="[^"]+" transform="translate\([-\d.]+ [-\d.]+\) scale\([\d.]+\)(?: translate\([-\d.]+ [-\d.]+\))?/g) || []).map(function (x) { var v = x.match(/translate\(([-\d.]+) ([-\d.]+)\) scale\(([\d.]+)\)/), m = /data-m="([^"]+)"/.exec(x)[1], I = global.ImagesFr[m], l = m.slice(0, 2) === 'o:' ? 48 : I && !global.Exos.mat.D[m] ? +I[0].split(' ')[2] : 100; return [+v[1], +v[2], v[3] * l]; }); return b.every(function (p, i) { return p[0] >= -1 && p[1] >= -1 && (!T || p[0] + p[2] <= T + 1 && p[1] + p[2] <= T + 1) && b.every(function (s, j) { return j <= i || Math.abs(p[0] - s[0]) >= p[2] - 1.5 || Math.abs(p[1] - s[1]) >= p[2] - 1.5; }); }); }
function carte(q, n, m) { return q.options.every(function (o) { return separes(o.v, 120); }) ? seule(q, function (o) { return pareils(o.v, n, m); }) : ['séparés', 'collés']; }
// « Donne trois carottes au lapin » : le nombre dit, le dessin à donner, le convive montré
function donner(q, n, mot, convive) { return [[n, dessinDe(mot), dessinDe(convive), true], [q.bon, objets(q.dessin)[0], objets(q.invites || q.vue)[0], q.reserve > q.bon && q.reserve - q.bon < 3]]; }
function phraseDonne(q) { var m = /^Donne (\S+) (\S+) (?:à l’|à la |au )(\S+)\.$/.exec(q.dit); return donner(q, NB[m[1]], m[2], m[3]); }

/* ---------- petite section, les nombres ---------- */
R.voirPs = R.voirMs = function (k, q) { if (q.type === 'panier') return phraseDonne(q); var m = /il (un|une|deux|trois|quatre|cinq|six)(?: seule?)?(?: (\S+))? \?$/.exec(q.dit); return carte(q, NB[m[1]], m[2] && dessinDe(m[2])); };
R.panierPs = function (k, q) { return phraseDonne(q); };
R.beaucoupPs = function (k, q) { var n = cibles(q.vue).map(function (c) { return objets(c).length; }), g = Math[/très peu/.test(q.dit) ? 'min' : 'max'].apply(null, n); return [[true, g], [Math.max(n[0], n[1]) >= 3 * Math.min(n[0], n[1]), n[q.bon]]]; };
R.chacunPs = function (k, q) { var m = /^Donne une? (\S+) à chaque (\S+)\.$/.exec(q.dit); return donner(q, q.bon, m[1], m[2]); };
R.taperPs = function (k, q) { return [[NB[/, (\S+) fois/.exec(q.dit)[1]], /cloche/.test(q.dit) ? 'cloche' : 'tambour', 'un,deux,trois,quatre,cinq'], [q.bon, objets(q.image)[0], q.compte.join()]]; };
// la forme est relue dans le trait : un cercle, trois sommets, ou un rectangle dont on compare les côtés
function forme(t) { var x = t.slice(t.indexOf('class="f"')), m; if (/<(circle|ellipse)/.test(x)) return 'rond'; m = /<rect [^>]*width="([\d.]+)" height="([\d.]+)"/.exec(x); if (m) return Math.abs(m[1] - m[2]) < 1 ? 'carré' : 'rectangle'; m = /<path d="([^"]+)"/.exec(x); return m && /^M[^LHV]+L[^LHV]+H[^LHVz]+z$/.test(m[1]) ? 'triangle' : '?'; }
R.formesPs = R.formeMs = function (k, q) { var b = q.boites.map(function (x) { return forme(x.v); }); return [q.items.map(function (o) { return b.indexOf(forme(o.v)); }), q.items.map(function (o) { return o.b; })]; };
// chaque morceau a exactement la forme et la taille de sa place ; à taille égale, les morceaux s'échangent
function tailleDe(t) { var f = forme(t), m; if (f === 'rond') { m = /rx="([\d.]+)" ry="([\d.]+)"/.exec(t); return f + [2 * m[1] + 4, 2 * m[2] + 4]; } if (f === 'triangle') { m = /M0 (-[\d.]+)L([\d.]+)/.exec(t); return f + [2 * m[2] + 4, -2 * m[1] + 4]; } m = /width="([\d.]+)" height="([\d.]+)"/.exec(t); return 'quatre côtés' + [+m[1] + 4, +m[2] + 4]; }
R.puzzlePs = function (k, q) { var T = q.trous.map(function (t) { return [t.c, tailleDe(t.vide)].join('|'); }).sort(), I = q.items.map(function (o) { return [o.c, tailleDe(o.d)].join('|'); }).sort(); return [T, I]; };
function longueurs(t) { return t.split('class="long"').slice(1).map(function (x) { var c = /<rect x="([\d.]+)" y="[\d.]+" width="([\d.]+)"[^>]*class="corps"/.exec(x), l = +/data-l="([\d.]+)"/.exec(x)[1]; return Math.abs(+c[1] + +c[2] - l) < 30 ? l : -1; }); }
R.longPs = function (k, q) { var l = longueurs(q.vue), s = l.slice().sort(function (a, b) { return a - b; }), g = /court/.test(q.dit) ? s[0] : s[s.length - 1]; return [[g, true], [l[q.bon], l.length === cibles(q.vue).length && s.every(function (x, i) { return x > 0 && (!i || x - s[i - 1] >= 25); })]]; };
// la hauteur est relue dans le dessin du modèle : des cubes posés l'un sur l'autre, ou un seul tronc ; l'ami nommé est celui qui attend en haut
R.tourPs = function (k, q) { var b = (q.modele.match(/<rect x="-31" y="-\d+" width="62" height="\d+"/g) || []).map(function (x) { var m = /y="-(\d+)" width="62" height="(\d+)/.exec(x); return [+m[1], +m[2]]; }), h = b.reduce(function (s, x) { return s + x[1]; }, 0), m = /que celle (?:du |de la |de l’)(\S+)\.$/.exec(q.dit); return [[h / 28, h, dessinDe(m[1]), k > 2 ? 1 : q.bon], [q.bon, Math.max.apply(null, b.map(function (x) { return x[0]; })), objets(q.ami)[0], b.length]]; };
R.pareilPs = function (k, q) { var l = longueurs(q.vue), m = l.shift(); return [[m, 1, true], [l[q.bon], l.filter(function (x) { return Math.abs(x - m) < 25; }).length, m > 0]]; };
R.motifPs = R.criMs = function (k, q) { var n = q.touches.map(function (t) { return t.n; }); return [q.suite.map(function (j) { return n[j]; }).join(', ') + '.', q.aide.toLowerCase()]; };

/* ---------- petite section, le langage ---------- */
var FAMILLE = { 'des animaux': 'chat lapin canard vache mouton poisson éléphant tortue grenouille lion', 'des fruits': 'pomme banane fraise cerise poire citron', 'de ce qui nous transporte': 'voiture train bus vélo avion bateau', 'des habits': 'chapeau botte manteau pantalon robe pull gant' };
var REPOND = { 'vole dans le ciel': 'avion', 'nage dans l’eau': 'poisson', 'sert à dormir': 'lit', 'se met sur la tête': 'chapeau', 'se met au pied': 'botte', 'protège de la pluie': 'parapluie', 'ouvre la porte': 'clé' };
function unDessin(m) { return function (o) { return objets(o.v)[0] === m; }; }
R.nommerPs = function (k, q) {
  var n = function (t) { return dessinDe(t.replace(/^(au |à la |à l’|la |le |l’)/, '')); }, O = q.objets.map(function (x) { return objets(x.v)[0]; }), B = q.betes.map(function (x) { return objets(x.v)[0]; }), m, t = [];
  if (k === 4) { m = /^Donne (au \S+) (?:ce qui )(.+)\.$/.exec(q.dit); t = [[REPOND[m[2]], n(m[1])]]; } else q.dit.slice(6, -1).split(', et ').forEach(function (x) { m = /^((?:la |le |l’)\S+) ((?:au |à la |à l’)\S+)$/.exec(x); t.push([n(m[1]), n(m[2])]); });
  return [[t, O.length, B.length], [q.ordres.map(function (o) { return [O[o[0]], B[o[1]]]; }), O.filter(function (x, i) { return O.indexOf(x) === i; }).length, B.filter(function (x, i) { return B.indexOf(x) === i; }).length]];
};
R.famillePs = function (k, q) { var F = q.boites.map(function (b) { return FAMILLE[b.n.replace('la boite ', '')].split(' '); }); return [[q.items.map(function (o) { return F.map(function (f, j) { return f.indexOf(objets(o.v)[0]) >= 0 ? j : ''; }).join(''); }).join(), true], [q.items.map(function (o) { return o.b; }).join(), q.boites.every(function (b, j) { return objets(b.v).every(function (m) { return F[j].indexOf(m) >= 0; }); })]]; };
var CRI = { meuh: 'vache', bêê: 'mouton', miaou: 'chat', coin: 'canard', cot: 'poule', croa: 'grenouille', hou: 'hibou' }, SON = { cloche: 'cloche', tambour: 'tambour', horloge: 'horloge', pluie: 'parapluie', trompette: 'trompette' };
R.sonsPs = function (k, q) { var m = q.cri ? CRI[q.cri.toLowerCase().split(/[ ,!]/)[0]] : SON[q.son]; return (q.voix || q.dit).toLowerCase().indexOf(m) >= 0 ? ['dit', 'la réponse'] : seule(q, unDessin(m)); };
var ECRIT = { bâton: 'baton' };
R.prochesPs = R.nasaleMs = function (k, q) { var m = /Touche (?:la|le) (\S+)\.$/.exec(q.dit)[1], P = k > -1 && ['main nain', 'carte tarte', 'fil cil', 'cube tube', 'pot pont', 'bateau baton', 'chat champ', 'nez nain'], v = q.options.map(function (o) { return objets(o.v)[0]; }); return [[ECRIT[m] || m, true], [v[q.bon], P.indexOf(v.join(' ')) >= 0 || P.indexOf(v.slice().reverse().join(' ')) >= 0]]; };
// la place est relue dans le dessin : au-dessus ou au-dessous du plateau, devant ou derrière
R.positionPs = R.placeMs = function (k, q) {
  var m = /^Pose (?:l’|la |le )(\S+) (.+)\.$/.exec(q.dit), t = q.trous.filter(function (x) { return x.c === q.items[0].c; }), b = [t[0].y - t[0].h / 2, t[0].y + t[0].h / 2], g = t[0].x - t[0].w / 2, d = t[0].x + t[0].w / 2, pl = /<rect x="(\d+)" y="(\d+)" width="(\d+)" height="14" rx="6" fill="#e6b06c"/.exec(q.fond), y = pl && +pl[2], ici = pl && g >= +pl[1] - 5 && d <= +pl[1] + +pl[3] + 5, w = m[2], v;
  if (/table/.test(w)) v = ici && (/^sous/.test(w) ? b[0] >= y : /^sur/.test(w) ? b[1] <= y + 4 && b[1] > y - 6 : b[1] < y - 60);
  else if (/boite/.test(w)) v = t[0].arriere && /M146 128h74v80/.test(q.fond) && g >= 145 && d <= 221 && b[0] < 128 && b[1] > 128;
  else if (w === 'derrière l’arbre') v = t[0].arriere && g < 178 && d > 196; else if (w === 'devant la maison') v = !t[0].arriere && g < 58 && d > 30 && b[1] > 198 && d < 121; else if (w === 'entre la maison et l’arbre') v = !t[0].arriere && g >= 89 && d <= 178; else if (w === 'sur le toit') v = b[0] < 40 && b[1] < 82;
  return [[true, dessinDe(m[1]), 1], [!!v, objets(q.items[0].d)[0], t.length]];
};
function ecrite(o) { return />([A-Z])<\/text>/.exec(o.v)[1]; }
function commence(l, mot) { return mot.normalize('NFD').charAt(0).toUpperCase() === l; }
R.lettrePs = function (k, q) { var l = /lettre ([A-Z])\.$/.exec(q.dit)[1], m = /^([A-Z]), comme (\S+)\.$/.exec(q.aide); return m[1] === l && commence(l, m[2]) ? seule(q, function (o) { return ecrite(o) === l && o.n === l; }) : [l, q.aide]; };
var COMPTINE = { 'souris verte': 'souris', 'dans les bois': 'loup', 'Au clair de': 'lune', 'sur l’eau': 'bateau', planter: 'chou', Meunier: 'moulin', mouille: 'grenouille', 'sur un mur': 'poule', reinette: 'pomme' };
R.comptinePs = function (k, q) { var c = Object.keys(COMPTINE).filter(function (x) { return q.voix.indexOf(x) >= 0; }), m = COMPTINE[c[0]]; return q.voix.toLowerCase().indexOf(m) < 0 || c.length !== 1 ? [c, q.voix] : seule(q, function (o) { return q.voix.toLowerCase().indexOf(objets(o.v)[0]) >= 0; }); };
// un chemin commence sous le dessin qui avance et finit sous le but ; sa forme est celle que dit l'aide
R.suivrePs = R.traceMs = function (k, q) {
  var p = q.pts, a = p[0], z = p[p.length - 1], tours = 0, i, g, sens = [], w; for (i = 1; i < p.length - 1; i++) { g = Math.atan2(p[i + 1][1] - p[i][1], p[i + 1][0] - p[i][0]) - Math.atan2(p[i][1] - p[i - 1][1], p[i][0] - p[i - 1][0]); while (g > Math.PI) g -= 2 * Math.PI; while (g < -Math.PI) g += 2 * Math.PI; tours += g; } for (i = 1; i < p.length; i++) { w = p[i][1] > p[i - 1][1] ? 'd' : p[i][1] < p[i - 1][1] ? 'm' : ''; if (w && sens[sens.length - 1] !== w) sens.push(w); } tours = Math.abs(tours / 2 / Math.PI); sens = sens.join('');
  var f = q.aide, droite = tours < 0.02, v = /couchée/.test(f) ? droite && a[1] === z[1] : /debout/.test(f) ? droite && a[0] === z[0] : /penchée/.test(f) ? droite && a[0] !== z[0] && a[1] !== z[1] : /un pont/.test(f) ? sens === 'md' : /Un rond/.test(f) ? tours > 0.75 && tours < 1 : /vagues/.test(f) ? /^m?dmdm?d?m?$/.test(sens) && tours < 0.5 : /ponts/.test(f) ? sens === 'mdmdmd' : /pointes/.test(f) ? sens === 'mdmd' : /boucles/.test(f) ? tours > 1.8 && tours < 2.2 && z[0] - a[0] > 200 : /spirale/.test(f) ? tours > 1.7 && Math.hypot(z[0] - 170, z[1] - 113) < 40 : false;
  return [[true, true], [v, objets(q.mobile).length === 1 && objets(q.but).length === 1 && q.dit.indexOf('oigt') > 0 || /^(Fais|Suis)/.test(q.dit)]];
};
var SENTI = [[/content|fête/, 'content'], [/triste|perdu/, 'triste'], [/colère|cassé/, 'colere'], [/peur|cacher/, 'peur']];
R.emotionPs = function (k, q) { var m = SENTI.filter(function (x) { return x[0].test(k < 3 ? q.dit : q.voix); }); return m.length !== 1 ? ['une émotion', m.length] : seule(q, unDessin(m[0][1])); };

/* ---------- moyenne section, les nombres ---------- */
R.autantMs = function (k, q) { var m = /^Mets autant d(?:e |’)(\S+) que d(?:e |’)(\S+)\.$/.exec(q.dit); return separes(q.vue) ? donner(q, objets(q.vue).length, m[1], m[2]) : ['séparés', 'collés']; };
R.quantiteMs = function (k, q) { return carte(q, objets(q.vue).length); };
R.comparerMs = function (k, q) { var n = cibles(q.vue).map(function (c) { return objets(c).length; }), b; if (k === 4) { b = objets(morceau(q.vue, 'modele')); return [[b.length, 1, 'abeille'], [n[q.bon], n.filter(function (x) { return x === b.length; }).length, b[0]]]; } b = Math[/moins/.test(q.dit) ? 'min' : 'max'].apply(null, n); return [[b, 1], [n[q.bon], n.filter(function (x) { return x === b; }).length]]; };
R.decomposerMs = function (k, q) { var v = objets(q.vue).filter(function (m) { return m === 'o:oeuf'; }).length, n = k < 3 ? (q.vue.match(/class="creux"/g) || []).length : NB[/a (\S+) œufs/.exec(q.dit)[1]]; if (k < 3) return [[n - v, 'o:oeuf', true, n], [q.bon, objets(q.dessin)[0], q.reserve > q.bon && q.reserve < q.vues.length, objets(q.vues[q.bon]).length]]; return carte(q, n - v, 'o:oeuf'); };
var RANG = { premier: 1, deuxième: 2, troisième: 3, quatrième: 4, cinquième: 5 };
R.rangMs = function (k, q) { var g = +/<g transform="translate\((\d+) 34\)"><g class="o" data-m="glace"/.exec(q.vue)[1], c = (q.vue.match(/translate\((\d+) 10\)"><g class="cible" data-k="(\d)"/g) || []).map(function (x) { var m = /\((\d+) 10.*"(\d)"/.exec(x); return [Math.abs(m[1] - g), +m[2]]; }).sort(function (a, b) { return a[0] - b[0]; }), w = /le (\S+) animal/.exec(q.dit)[1]; return [c[w === 'dernier' ? c.length - 1 : RANG[w] - 1][1], q.bon]; };
R.problemeMs = function (k, q) {
  var n = q.dit.toLowerCase().match(/\b(une?|deux|trois|quatre|cinq|six)\b/g).map(function (z) { return NB[z]; }), b = objets(q.bete)[0], f;
  if (k === 3) return [[n[1], n[1] / n[0], dessinDe(/Deux (\S+) partagent/.exec(q.dit)[1]), dessinDe(/ (\S+)\. Donne/.exec(q.dit)[1])], [q.total, q.bon, b, objets(q.part)[0]]];
  f = /^Donne une (\S+) à chacun dans la maison\.$/.exec(q.suite)[1]; return [[n[0], n[1], /sortir/.test(q.dit) ? n[0] - n[1] : n[0] + n[1], dessinDe(/^\S+ (\S+) sont/.exec(q.dit)[1]), f], [q.dedans, q.bougent, q.bon, b, objets(q.part)[0]]];
};
R.rangerMs = function (k, q) { var h = q.items.map(function (o) { return 114 - +/L22 (\d+)/.exec(o.v)[1]; }), s = h.slice().sort(function (a, b) { return a - b; }); if (/grand, |grand au/.test(q.dit)) s.reverse(); return [[s, true], [q.bon.map(function (i) { return h[i]; }), s.every(function (x, i) { return !i || Math.abs(x - s[i - 1]) >= 12; })]]; };
var KILOS = { éléphant: 5000, vache: 700, ours: 200, mouton: 60, poule: 2, 'o:caillou': 1, livre: 0.5, marteau: 0.6, ballon: 0.003, pomme: 0.15, fraise: 0.02, souris: 0.03, papillon: 0.001, gant: 0.05 };
R.masseMs = function (k, q) { var c = cibles(q.vue), m = c.map(function (x) { return KILOS[objets(x)[0]]; }), y = q.vue.match(/translate\(\d+ (-?\d+)\)"><g class="cible"/g).map(function (x) { return +/ (-?\d+)\)/.exec(x)[1]; }), l = /léger/.test(q.dit), i = m[0] > m[1] === l ? 1 : 0; return [[i, i, true], [q.bon, y[0] > y[1] === l ? 1 : 0, Math.max(m[0], m[1]) > 2 * Math.min(m[0], m[1])]]; };
// la règle est retrouvée sans connaitre la place cachée : le plus petit pas qui convient à tout ce qu'on voit
// la suite est relue dans la couleur et la forme des perles déjà enfilées : la plus courte qui se répète au moins deux fois
R.collierMs = function (k, q) { var C = { '#e2543b': 'rouge', '#2f8fd0': 'bleu', '#ffc93c': 'jaune', '#3fa66a': 'vert' }, n = q.perles.map(function (x) { return C[/fill="(#\w+)"/.exec(x.v)[1]]; }), t = q.suite.slice(0, q.depart).map(function (i) { return n[i]; }), P = 2, r = []; while (!t.every(function (x, i) { return i < P || x === t[i - P]; })) P++; for (var i = q.depart; i < q.suite.length; i++) r.push(t[i % P]); return [[r.join(), t.concat(r).join(', ') + '.', true, n.join()], [q.bon.map(function (i) { return n[i]; }).join(), q.aide.replace('On dit la suite : ', ''), 2 * P <= t.length, q.perles.map(function (x) { return x.n; }).join()]]; };
R.motifMs = function (k, q) { var t = objets(q.vue), h = t.indexOf('?'), P, r = {}, i; for (P = 2; P < 4; P++) { if (t.every(function (x, i) { return i === h || i + P === h || i + P >= t.length || t[i + P] === x; })) { for (i = h % P; i < t.length; i += P) if (i !== h) r[t[i]] = 1; break; } } return Object.keys(r).length === 1 ? seule(q, unDessin(Object.keys(r)[0])) : ['une seule suite', Object.keys(r)]; };

/* ---------- moyenne section, le langage ---------- */
var SYL = 'chat loup lit la-pin cha-peau mou-ton bal-lon ba-teau ca-nard pois-son man-teau tam-bour es-car-got pa-pil-lon cham-pi-gnon pan-ta-lon é-lé-phant hé-ris-son cho-co-lat'.split(' '), NBSYL = {}; SYL.forEach(function (x) { NBSYL[x.replace(/-/g, '')] = x.split('-').length; });
R.syllabeMs = function (k, q) {
  if (k < 3) { var m = /mot : (\S+)\.$/.exec(q.dit)[1]; return [[NBSYL[m], m, m, NBSYL[m]], [q.bon, objets(q.image)[0], q.mot, q.compte.length]]; }
  var s = q.secours.split('. ')[0].replace(/[ -]/g, ''); return NBSYL[s] !== q.voix.split('… ').length - 1 ? [NBSYL[s], q.voix] : seule(q, unDessin(s));
};
var OPPOSE = { 'un verre plein': 'verrevide', 'un verre vide': 'verreplein', 'une boite ouverte': 'boitefermee', 'une boite fermée': 'boiteouverte', 'une lampe allumée': 'lampeeteinte', 'une lampe éteinte': 'lampeallumee', 'un crayon long': 'crayoncourt', 'un crayon court': 'crayonlong', 'le jour': 'nuit', 'la nuit': 'jour', 'un enfant content': 'triste', 'un enfant triste': 'content' };
R.contraireMs = function (k, q) { var x = /^Voici (.+)\. Touche/.exec(q.dit)[1], y = objets(q.vue)[0]; return OPPOSE[Object.keys(OPPOSE).filter(function (z) { return OPPOSE[z] === OPPOSE[x]; })[0]] !== OPPOSE[x] || y === OPPOSE[x] ? [x, y] : seule(q, unDessin(OPPOSE[x])); };
var SUITES = ['o:bebe o:enfant o:adulte', 'o:oeuf o:poussinS poule', 'pomme pommecroquee trognon', 'o:graines o:germe o:plantepot', 'o:chenille o:chrysalide papillon', 'bonhomme bonhommefond flaqueneige', 'bougielongue bougiemoyenne bougiecourte'];
R.histoireMs = function (k, q) { var t = q.bon.map(function (i) { return objets(q.items[i].v)[0]; }).join(' '); return [[true, false], [SUITES.indexOf(t) >= 0, q.bon.join() === '0,1,2']]; };
// [un mot de l'histoire, un mot de la demande] → [quoi, à qui]
var QUI = [['faim', 'qui a faim', 'carotte', 'lapin'], ['perdu', 'l’a perdu', 'chapeau', 'souris'], ['dormir', 'fait du bruit', 'fleur', 'abeille'], ['nage', 'l’a aidé', 'étoile', 'grenouille'], ['hibou', 'rentre chez lui', 'clé', 'chat']];
R.personnageMs = function (k, q) { var h = QUI.filter(function (x) { return q.voix.indexOf(x[0]) > 0 && q.dit.indexOf(x[1]) > 0; }); return h.length !== 1 || q.voix.slice(-q.dit.length) !== q.dit ? [h, 'une histoire'] : [[h[0][2], h[0][3], 1, true], [objets(q.objets[q.ordres[0][0]].v)[0], objets(q.betes[q.ordres[0][1]].v)[0], q.ordres.length, q.dit.indexOf(h[0][2]) > 0]]; };
R.lettreMs = function (k, q) {
  if (k < 3) { var m = /lettre ([A-Z]), comme (\S+)\.$/.exec(q.dit); return commence(m[1], m[2]) ? seule(q, function (o) { return ecrite(o) === m[1]; }) : m.slice(1); }
  m = /mot (\S+)\. Touche la lettre ([A-Z])\./.exec(q.dit); var t = cibles(q.vue).map(function (x) { return />([A-Z])<\/text>/.exec(x)[1]; }); return objets(q.vue)[0] !== m[1] || t.join('') !== m[1].toUpperCase() ? [t, m[1]] : touche(q, function (c, i) { return t[i === undefined ? 0 : i] === m[2]; });
};
