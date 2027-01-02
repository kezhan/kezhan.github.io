/* Le langage de la grande section refait à part, sans rien prendre à exos-lg.js : les histoires, les familles, les rimes, les débuts, les sons et les lettres sont écrits ici une deuxième fois.
 * On relit ce que l'enfant voit (data-m : le dessin ; data-l : la lettre, data-e : son écriture) et ce qu'il entend (dit, voix). Une fonction par exercice : (k, question) → [réponse recalculée, réponse donnée]. */
'use strict';
var R = module.exports = {};
function objets(t) { return (String(t || '').match(/data-m="[^"]+"/g) || []).map(function (x) { return x.slice(8, -1).replace(/^o:/, ''); }); }
function lettres(t) { return (String(t || '').match(/data-l="[^"]+" data-e="[a-z]+"/g) || []).map(function (x) { var m = /data-l="([^"]+)" data-e="([a-z]+)"/.exec(x); return { l: m[1], e: m[2] }; }); }
function mot(t) { return lettres(t).map(function (x) { return x.l; }).join(''); }
function montre(o) { return objets(o.v)[0]; }
// une seule réponse convient, et c'est celle du jeu
function seule(q, f) { return [[true, 1], [!!f(q.options[q.bon]), q.options.filter(f).length]]; }
function dessin(q, m) { return seule(q, function (o) { return montre(o) === m; }); }
function sansAccent(t) { return t.normalize('NFD').replace(/[̀-ͯ]/g, '').replace(/œ/g, 'oe').toLowerCase(); }
function liste(t) { return t.split(' '); }
// le dessin d'un mot dit
var SIGNE = { œuf: 'oeuf', bœuf: 'boeuf', 'chou-fleur': 'choufleur', 'poisson-chat': 'poissonchat', 'poisson-lune': 'poissonlune' };
function signe(m) { return SIGNE[m] || m; }

/* ---------- écouter ---------- */
// la question → le dessin, et le mot de l'histoire qui le prouve
var ENTENDU = { 'Quel temps fait-il ?': ['neige', 'il neige'], 'Qu’est-ce que le renard trouve ?': ['carotte', 'trouve une carotte'], 'Où veut aller Lili ?': ['île', 'aller sur l’ile'], 'Comment Lili traverse-t-il l’eau ?': ['bateau', 'prête son bateau'], 'Qu’est-ce que la reine a perdu ?': ['couronne', 'perdu sa couronne'], 'Où dormait le chat ?': ['fauteuil', 'chat dort en rond sur le fauteuil'], 'Pourquoi l’écureuil est-il triste ? Il n’a pas…': ['pomme', 'rien à manger'], 'Qui partage sa pomme ?': ['hérisson', 'le hérisson coupe la pomme'], 'Qu’est-ce que l’abeille cherche ?': ['ruche', 'ne retrouve plus sa ruche'], 'Qu’est-ce qui aide l’abeille à trouver ?': ['miel', 'suit une odeur de miel'] };
R.histoireLg = function (k, q) { var e = ENTENDU[q.dit]; return q.voix.indexOf(e[1]) < 0 ? ['l’histoire dit', e[1]] : dessin(q, e[0]); };
var ORDRES = ['bebe enfant adulte vieux', 'oeuf poussinS poule', 'oeufs chenille chrysalide papillon', 'pomme pommecroquee trognon', 'graines germe plantepot', 'bonhomme bonhommefond flaqueneige', 'bougielongue bougiemoyenne bougiecourte'].map(liste);
R.avantLg = function (k, q) {
  var i = q.vue.indexOf('class="apres"'), visible = objets(q.vue.slice(0, i)).concat(objets(q.vue.slice(i)).slice(1)), o = ORDRES.filter(function (x) { return visible.every(function (m) { return x.indexOf(m) >= 0; }); }), a = o[0].indexOf(visible[0]), m = /juste après/.test(q.dit) ? o[0][a + 1] : /juste avant/.test(q.dit) ? o[0][a - 1] : o[0].indexOf(visible[1]) === a + 2 && o[0][a + 1];
  return o.length !== 1 || objets(q.vue.slice(i))[0] !== m ? ['une suite', o.length] : dessin(q, m);
};
var ACTES = [[/pomme/, 'pomme', 'pommecroquee', 'trognon'], [/jus/, 'verreplein', '', 'verrevide'], [/lampe/, 'lampeallumee', '', 'lampeeteinte'], [/boite/, 'boitefermee', '', 'boiteouverte'], [/neige/, 'bonhomme', 'bonhommefond', 'flaqueneige']];
R.tempsLg = function (k, q) { var a = ACTES.filter(function (x) { return x[0].test(q.dit); }), t = / va (manger|boire|éteindre|ouvrir|fondre)/.test(q.dit) ? 1 : /est en train de/.test(q.dit) ? 2 : / a (mangé|bu|éteint|ouvert|fondu)/.test(q.dit) ? 3 : 0; return a.length !== 1 || !t ? ['un acte', a.length] : dessin(q, a[0][t]); };
var INDICE = [[/parapluie.*bottes.*mouillées/, 'pluie'], [/bâille.*pyjama/, 'lit'], [/petites pattes.*petit trou/, 'souris'], [/souffle.*applaudit/, 'gâteau'], [/boule.*blanche.*carotte/, 'bonhomme'], [/hou, hou/, 'hibou'], [/se cache sous sa couverture/, 'peur'], [/cherché son chat.*gratte à la porte/, 'content']];
R.indiceLg = function (k, q) { var x = INDICE.filter(function (y) { return y[0].test(q.voix); }); return x.length !== 1 ? ['un indice', x.length] : dessin(q, x[0][1]); };

/* ---------- les mots ---------- */
var REGLE = { 'les fruits': 'pomme banane fraise cerise poire', 'les légumes': 'carotte radis chou salade haricots', 'les habits': 'manteau pantalon robe pull chaussure', 'les meubles': 'lit table chaise fauteuil placard', 'ce qui vole': 'avion hélicoptère papillon abeille', 'ce qui va sur l’eau ou dans l’eau': 'bateau caravelle poisson dauphin', 'les animaux': 'papillon poisson abeille dauphin', 'les machines': 'avion bateau hélicoptère caravelle', 'les outils': 'marteau pelle ciseaux', 'les instruments de musique': 'guitare tambour trompette', 'ce qui sert à table': 'bol tasse cuillere' };
function tri(q, F) { return [[q.items.map(function (o) { return F.map(function (f, j) { return f(o) ? j : ''; }).join(''); }).join(), q.boites.map(function (b, j) { return j; }).join()], [q.items.map(function (o) { return o.b; }).join(), q.boites.map(function (b) { return F.map(function (f, j) { return f(b) ? j : ''; }).join(''); }).join()]]; }
function deChaque(q, n) { return q.boites.every(function (b, j) { return q.items.filter(function (o) { return o.b === j; }).length === n; }); }
R.rangerLg = function (k, q) { return !deChaque(q, k === 1 || k === 3 || k === 2 && 0 ? 3 : 2) ? ['autant dans chaque boite', k] : tri(q, q.boites.map(function (b) { var l = liste(REGLE[b.n.replace('la boite : ', '')]); return function (o) { return l.indexOf(montre(o)) >= 0; }; })); };
var VIENT = { chaton: 'chat', lionceau: 'lion', ourson: 'ours', souriceau: 'souris', girafon: 'girafe', éléphanteau: 'éléphant', lapereau: 'lapin', louveteau: 'loup', renardeau: 'renard', pommier: 'pomme', cerisier: 'cerise', citronnier: 'citron', prunier: 'prune', dentiste: 'dent', fleuriste: 'fleur', chocolatier: 'chocolat', fromager: 'fromage' };
// les lettres rouges : le même début, et le plus long possible
R.familleLg = function (k, q) { var m = /(?:s’appelle|Voici) l(?:e |’)(\S+)\./.exec(q.dit)[1], b = VIENT[m], n = 0, e = q.vue.slice(q.vue.indexOf('class="apres"')), rouge = (e.match(/<g class="l"[^>]*stroke="#e2543b"/g) || []).length; while (n < b.length && m[n] === b[n]) n++; return mot(e) !== b + m || rouge !== 2 * n || n < 2 ? ['lettres rouges', rouge, mot(e)] : dessin(q, b); };
var SENS = [[/mange un éclair/, 'éclair'], [/éclair brille/, 'eclair-orage'], [/souris grignote/, 'souris'], [/souris de l’ordinateur/, 'sourisordi'], [/feuille tombe/, 'feuille'], [/dessine sur une feuille/, 'papier'], [/joue aux cartes/, 'carte'], [/pays sur la carte/, 'planisphere'], [/boulangerie/, 'baguette'], [/fée/, 'baguettemagique'], [/lèche/, 'glace'], [/lac a gelé/, 'glaçon']];
R.sensLg = function (k, q) { var x = SENS.filter(function (y) { return y[0].test(q.dit); }), i = SENS.indexOf(x[0]), autre = SENS[i % 2 ? i - 1 : i + 1][1]; return x.length !== 1 || !q.options.some(function (o) { return montre(o) === autre; }) ? ['les deux sens', x.length] : dessin(q, x[0][1]); };

/* ---------- couper, coller, rimer ---------- */
R.phraseLg = function (k, q) { var t = /mot\. (.+)\.$/.exec(q.dit)[1].split(/\s+/); return [[t.length, t.join(' ').toLowerCase()], [q.bon, q.compte.join(' ').toLowerCase()]]; };
// les mots à l'oreille : une écriture des sons, un signe par son (E é ou è, O o ou eau, U ou, A an, I in, N on, W oi, S ch, y ill, J j, R r, H eu)
var SONS = { chou: 'SU', fleur: 'flHR', choufleur: 'SUflHR', poisson: 'pWsN', chat: 'Sa', poissonchat: 'pWsNSa', lune: 'lyn', poissonlune: 'pWsNlyn', pot: 'pO', chapeau: 'SapO', pain: 'pI', seau: 'sO', pinceau: 'pIsO', pont: 'pN', pied: 'pjE', pompier: 'pNpjE',
  parapluie: 'paRaplwi', pluie: 'plwi', lapin: 'lapI', balai: 'balE', lait: 'lE', sapin: 'sapI', souris: 'suRi'.replace('u', 'U'), riz: 'Ri', château: 'SatO', pommier: 'pOmjE', pomme: 'pOm', dentiste: 'dAtist', dent: 'dA',
  île: 'il', fil: 'fil', hache: 'aS', vache: 'vaS', oie: 'Wa'.slice(0, 1), noix: 'nW', roi: 'RW', oeuf: 'Hf', boeuf: 'bHf', âne: 'an', canne: 'kan', loup: 'lU', clou: 'klU', pile: 'pil', fusée: 'fyzE', vélo: 'vElO', nuage: 'nyaJ', robot: 'RObO', ballon: 'balN', canard: 'kanaR', cadeau: 'kadO',
  bouton: 'bUtN', mouton: 'mUtN', moto: 'mOtO', bateau: 'batO', moulin: 'mUlI', gâteau: 'gatO', botte: 'bOt', gant: 'gA', rat: 'Ra', roue: 'RU', main: 'mI', nez: 'nE', nid: 'ni', lit: 'li', lion: 'ljN', nain: 'nI', poule: 'pUl',
  cochon: 'kOSN', coton: 'kOtN', copain: 'kOpI', canton: 'kAtN', moupin: 'mUpI', poiri: 'pWRi', souchon: 'sUSN', champignon: 'SApiGN', papillon: 'papijN', vache2: '' };
function son(m) { var s = SONS[signe(m)]; if (!s) throw new Error('refaire-lg : je ne sais pas dire ' + m); return s; }
function entendu(q, s) { return seule(q, function (o) { return son(montre(o)) === s; }); }
R.collerLg = function (k, q) { var m = /^(\S+), (\S+)\. Colle/.exec(q.dit), v = objets(q.vue); return v[0] !== m[1].toLowerCase() || v[1] !== m[2] ? ['les deux mots montrés', v.join()] : entendu(q, son(m[1].toLowerCase()) + son(m[2])); };
R.enleverLg = function (k, q) {
  var m = /^(\S+)\. J’enlève (la fin|le début)/.exec(q.dit), s = son(m[1].toLowerCase()), fin = m[2] === 'la fin';
  return seule(q, function (o) { var x = { pot: 'pO', seau: 'sO', riz: 'Ri', pluie: 'plwi', pain: 'pI', lait: 'lE', chat: 'Sa', pomme: 'pOm', dent: 'dA', lune: 'lyn' }[montre(o)]; return x && x.length < s.length && (fin ? s.indexOf(x) === 0 : s.slice(-x.length) === x); });
};
var RIME = { 'on': 'mouton bouton ballon poisson papillon hérisson dragon crayon', 'eau': 'bateau chapeau manteau gâteau château marteau cadeau', 'in': 'lapin sapin moulin pain main nain dauphin', 'ou': 'loup hibou chou', 'a': 'chat rat chocolat', 'i': 'souris tapis nid lit', 'an': 'éléphant gant dent serpent', 'é': 'nez clé fusée épée cheminée' };
function rime(m) { return Object.keys(RIME).filter(function (x) { return liste(RIME[x]).indexOf(m) >= 0; }).join('+') || '?' + m; }
R.rimeLg = function (k, q) { if (q.type === 'trier') return deChaque(q, k === 3 ? 2 : 3) ? tri(q, q.boites.map(function (b) { var f = rime(b.n.replace('ça rime avec ', '')); return function (o) { return rime(montre(o)) === f; }; })) : ['autant', k]; var m = /rime avec (\S+) \?$/.exec(q.dit)[1]; return seule(q, function (o) { return rime(montre(o)) === rime(m) && montre(o) !== m; }); };
R.melangeLg = function (k, q) { var m = son(/^Un (\S+) :/.exec(q.dit)[1]), S = { cochon: ['kO', 'SN'], mouton: ['mU', 'tN'], lapin: ['la', 'pI'], canard: ['ka', 'naR'], poisson: ['pW', 'sN'], souris: ['sU', 'Ri'], lion: ['ljN', 'ljN'], chat: ['Sa', 'Sa'], vache: ['vaS', 'vaS'] }; if (m === 'kAtN') m = 'katN'; return seule(q, function (o) { var x = objets(o.v); return S[x[0]][0] + S[x[1]][1] === m; }); };

/* ---------- les sons ---------- */
var DEBUT = { s: 'soleil sapin souris serpent', m: 'mouton moto maison main marteau moulin montagne', f: 'fusée feu fourmi fauteuil', v: 'vache vélo voiture', ch: 'chat chapeau château chou champignon chaussure', l: 'lapin lune lion loup lit livre', r: 'robot renard roue ruche rat robe', b: 'ballon bateau banane botte bougie', p: 'poisson pomme poule panier', n: 'nez nid niche nuage' };
function premier(m) { return Object.keys(DEBUT).filter(function (x) { return liste(DEBUT[x]).indexOf(m) >= 0; }).join('+') || '?' + m; }
R.debutLg = function (k, q) {
  if (q.type === 'trier') return deChaque(q, 2) ? tri(q, q.boites.map(function (b) { var s = premier(b.n.replace('ça commence comme ', '')); return function (o) { return premier(montre(o)) === s; }; })) : ['autant', k];
  var m = /commence comme (\S+) \?$/.exec(q.dit)[1], f = q.options.map(function (o) { return rime(montre(o)) === rime(m); }), piege = f.filter(Boolean).length;
  return piege !== (k === 4 ? 1 : 0) && !(f[q.bon] && k !== 4) ? ['le piège qui rime', piege] : seule(q, function (o) { return premier(montre(o)) === premier(m) && montre(o) !== m; });
};
R.sansLg = function (k, q) { var s = son(/^(\S+)\./.exec(q.dit)[1].toLowerCase()); return entendu(q, s.slice(1)); };
R.avecLg = function (k, q) { var m = /^(\S+)\. J’ajoute devant le son du début d(?:e |’)(\S+)\./.exec(q.dit); return entendu(q, son(m[2])[0] + son(m[1].toLowerCase())); };
R.changeLg = function (k, q) { var m = /^(\S+)\. .*celui d(?:e |’)(\S+)\. Quel/.exec(q.dit); return entendu(q, son(m[2])[0] + son(m[1].toLowerCase()).slice(1)); };

/* ---------- les lettres ---------- */
function toutes(q, e) { return q.options.every(function (o) { return lettres(o.v).length && lettres(o.v).every(function (x) { return x.e === e; }); }); }
R.prenomLg = function (k, q) { var m = mot(q.vue); return !toutes(q, 'cap') ? ['capitales', 'non'] : seule(q, function (o) { return mot(o.v) === m; }); };
R.motLg = function (k, q) { var m = /Où est écrit (\S+) \?$/.exec(q.dit)[1]; if (k < 2) { var a = q.options.map(function (o) { return mot(o.v).length; }).sort(function (x, y) { return x - y; }); if (a[1] - a[0] < 3) return ['long et court', a.join()]; } else if (objets(q.vue)[0] !== m) return ['le dessin', m]; if (k === 4 && q.options.some(function (o) { return mot(o.v)[0] !== m[0]; })) return ['même début', m]; return seule(q, function (o) { return sansAccent(mot(o.v)) === sansAccent(m); }); };
R.lettreLg = function (k, q) { if (k < 3) { var m = /commence (\S+) \?$/.exec(q.dit)[1]; return objets(q.vue)[0] !== m ? ['le dessin', m] : seule(q, function (o) { return mot(o.v) === sansAccent(m)[0]; }); } var L = /lettre ([A-Z])\./.exec(q.dit)[1].toLowerCase(); return mot(q.vue) !== L ? ['la lettre', L] : seule(q, function (o) { return sansAccent(montre(o))[0] === L; }); };
R.habitLg = function (k, q) {
  if (q.type === 'trier') { var e = q.items.map(function (o) { return lettres(o.v)[0]; }), b = q.boites.map(function (x) { return mot(x.v); }); return [[e.map(function (x) { return b.indexOf(x.l); }).join(), 'cur,cur,scr,scr', true], [q.items.map(function (o) { return o.b; }).join(), e.map(function (x) { return x.e; }).sort().join(), b[0] !== b[1]]]; }
  var L = /La lettre ([A-Z]) a/.exec(q.dit)[1].toLowerCase(), v = lettres(q.vue)[0], vers = ['scr', 'cap', 'cur'][k]; return v.l !== L || v.e === vers || !toutes(q, vers) ? ['l’habit', v.e] : seule(q, function (o) { return mot(o.v) === L; });
};
R.ecrireLg = function (k, q) { var m = sansAccent(/^Écris le mot (\S+)\./.exec(q.dit)[1]); return [[m, true, m], [sansAccent(q.bon.map(function (i) { return mot(q.items[i].v); }).join('')), new Set(m).size === m.length, sansAccent(objets(q.vue)[0])]]; };

/* ---------- tracer : la forme est relue dans les points ---------- */
// le sens du trait, en huit directions, sans répétition, et le nombre de boucles (le trait se croise)
function croise(P) { var n = 0, i, j; function cote(a, b, c) { return (b[0] - a[0]) * (c[1] - a[1]) - (b[1] - a[1]) * (c[0] - a[0]); } for (i = 0; i < P.length - 3; i++) for (j = i + 2; j < P.length - 1; j++) if (cote(P[i], P[i + 1], P[j]) * cote(P[i], P[i + 1], P[j + 1]) < 0 && cote(P[j], P[j + 1], P[i]) * cote(P[j], P[j + 1], P[i + 1]) < 0) n++; return n; }
function angles(P) { var a = P.slice(1).map(function (q, i) { return Math.atan2(q[1] - P[i][1], q[0] - P[i][0]); }), t = 0, i, x; for (i = 1; i < a.length; i++) { x = a[i] - a[i - 1]; while (x > Math.PI) x -= 2 * Math.PI; while (x < -Math.PI) x += 2 * Math.PI; t += x; } return t * 180 / Math.PI; }
// les pointes : le trait change de sens d'un coup
function pointes(P) { var n = 0, i, w = 3; for (i = w; i < P.length - w; i++) { var u = [P[i][0] - P[i - w][0], P[i][1] - P[i - w][1]], v = [P[i + w][0] - P[i][0], P[i + w][1] - P[i][1]], c = (u[0] * v[0] + u[1] * v[1]) / Math.hypot(u[0], u[1]) / Math.hypot(v[0], v[1]); if (c < 0.2) { n++; i += w + 1; } } return n; }
R.forme = function (P) { var a = P[0], z = P[P.length - 1], x = P.map(function (p) { return p[0]; }), y = P.map(function (p) { return p[1]; }), l = Math.max.apply(0, x) - Math.min.apply(0, x), h = Math.max.apply(0, y) - Math.min.apply(0, y); return { tour: Math.round(angles(P)), pointes: pointes(P), boucles: croise(P), l: Math.round(l), h: Math.round(h), haut: a[1] < 113, finHaut: z[1] < 113, finDroite: z[0] > a[0] }; };
R.lettreTracee = function (P) {
  var f = R.forme(P); if (f.l < 6) return 'i'; if (!f.haut) return '?';
  if (f.pointes === 1 && f.finDroite) return f.finHaut ? 'v' : 'l'; if (f.pointes === 2) return 'z'; if (f.pointes === 3) return 'w';
  if (f.pointes) return '?'; if (f.tour < -290) return 'o'; if (f.tour < -190) return 'c'; if (f.finHaut && f.finDroite) return 'u'; var t1 = angles(P.slice(0, Math.floor(P.length / 2))); if (Math.abs(t1) > 60 && t1 * (f.tour - t1) < 0) return 's'; if (!f.finHaut && !f.finDroite && f.tour > 60) return 'j'; return '?';
};
R.capitaleLg = function (k, q) { return [/lettre ([A-Z])/.exec(q.dit)[1].toLowerCase(), R.lettreTracee(q.pts)]; };
R.cursiveLg = function (k, q) { var m = q.lettres, n = k > 2 ? /mot (\S+),/.exec(q.dit)[1] : k === 2 ? 'ee' : /lettre ([A-Z])/.exec(q.dit)[1].toLowerCase(); return [[n, n.length], [m, croise(q.pts)]]; };
