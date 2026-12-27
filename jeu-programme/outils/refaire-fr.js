/* Le français refait d'après ce que voit et entend l'enfant, comme refaire-ce1.js : une fonction par exercice, (k, question) → [réponse recalculée, réponse donnée].
 * Et R.lexique(ok), lancé par verifier.js : chaque mot est découpé une deuxième fois, ici, d'après les règles de l'orthographe et sans lire son découpage ;
 *   tout mot donné à lire n'emploie que des lettres déjà vues ; chaque mot des phrases et des textes est connu du lexique. */
'use strict';
var R = module.exports = {}, F = global.MotsFr, M = F.MOTS;

/* ---------- lire un mot par les règles ---------- */
var VOY = 'aeiouyàâéèêîôûùœ', FERMES = ['est', 'et'];
// les mots qui ne suivent pas ces règles, dits un par un
var DITS = ['os', 'bus', 'ours', 'sac', 'plouf', 'sportif', 'avec'], SE_DIT_E = ['dessous'], VERBES_ENT = ['dorment', 'chantent', 'dansent', 'mangent', 'jouent', 'sautent'];
var EXCEPTIONS = { 'est-ce': 'e=è st/ c=s e/', 'a-t-il': '', 'est-elle': 'e=è st/ e=è ll e/', 'est-il': 'e=è st/ i l', 'as-tu': 'a s/ t u', 'œufs': 'œu fs/', mer: 'm e=è r', fer: 'f e=è r', 'pourquoi': 'p ou r qu oi', plus: 'p l u s/', 'elle': 'e=è ll e/', miaou: 'm i a ou' };
function voy(c) { return !!c && VOY.indexOf(c) >= 0; }
R.epeler = function (m) {
  if (EXCEPTIONS[m]) return EXCEPTIONS[m]; var t = [], fin = '', w = m, i = 0, x;
  // la fin qu'on n'entend pas
  if (VERBES_ENT.indexOf(m) >= 0) fin = 'ent'; else if (m.length > 2 && (x = /(es?)$/.exec(m)) && /[aeiouyàâéèêîôûœ]/.test(m.slice(0, x.index).replace(/qu$/, 'q'))) fin = x[1]; else if (DITS.indexOf(m) < 0 && (x = /([tdpgsx]?[sx]|[tdpx]|(?:n)g|(?:n)c)$/.exec(m))) { fin = x[1].replace(/^n(?=[gc]$)/, ''); if (/s$/.test(fin) && m.slice(-3) === 'ers') fin = 's'; }
  if (fin === 't' && /[^iaoœ]et$/.test(m)) fin = ''; w = m.slice(0, m.length - fin.length);
  while (i < w.length) {
    var r = w.slice(i), a = r[0], b = r[1], c = r[2], g = null, nas;
    if (r === 'er' && !fin && /[aeiouyàâéèêîôûœ]/.test(w.slice(0, i))) g = 'er'; else if (r === 'ez') g = 'ez'; else if (r === 'et' && i) g = 'et';
    else if (/^eau/.test(r)) g = 'eau'; else if (/^(ain|aim|ein)(?![aeiouyéèênm])/.test(r) && !(r.length === 3 && fin[0] === 'e')) g = r.slice(0, 3); else if (/^œu|^eu|^o[uùû]|^o[iî]|^au|^a[iî]|^ei/.test(r)) g = r.slice(0, 2); else if (/^ill/.test(r)) g = 'ill';
    else if (/^[aeiou][nm]/.test(r) && !voy(c || fin[0] === 'e' && 'e') && c !== 'n' && c !== 'm') { nas = r.slice(0, 2); g = nas === 'en' && w[i - 1] === 'i' ? 'en=in' : nas; }
    else if (/^(ch|ph|gn|qu)/.test(r)) g = r.slice(0, 2); else if (/^gu[eiéè]/.test(r) || r === 'gu' && fin[0] === 'e') g = 'gu'; else if (/^ge[ao]/.test(r)) g = 'ge';
    else if (a === b && !voy(a)) g = a + a; else if (a === 'g' && (/[eiéèy]/.test(b || '') || !b && fin[0] === 'e')) g = 'g=j'; else if (a === 'c' && (/[eiéèy]/.test(b || '') || !b && fin[0] === 'e')) g = 'c=s';
    else if (a === 's' && voy(w[i - 1]) && (voy(b) || !b && fin[0] === 'e') && !(/n|m/.test(t[t.length - 1].slice(-1)))) g = 's=z'; else if (a === 'h') g = 'h/';
    else if (a === 'e') { var reste = r.slice(1) + (fin[0] === 'e' ? 'e' : ''), cons = /^[^aeiouyàâéèêîôûùœ]*/.exec(reste)[0]; g = SE_DIT_E.indexOf(m) < 0 && (cons.length > 1 && !/^(ch|ph|gn|qu|[bcdfgptv][lr])$/.test(cons) || cons.length === 1 && cons === reste) ? 'e=è' : 'e'; } else g = a;
    t.push(g); i += g.split('=')[0].replace('/', '').length;
  }
  if (fin) t.push(fin + '/'); return t.join(' ');
};

/* ---------- le lexique, les phrases et les textes ---------- */
R.lexique = function (ok) {
  var V = {}, u; Object.keys(M).forEach(function (m) {
    var l = [].concat.apply([], M[m].syll), s = l.map(function (x) { return x.muet ? x.e + '/' : x.cle; }).join(' '), deux = R.epeler(m); ok(s === deux, 'découpage de « ' + m + ' » : ' + s + ', par les règles : ' + deux);
    ok(l.map(function (x) { return x.e; }).join('') === m.replace(/-/g, ''), m + ' : les lettres du découpage'); ok(!M[m].img || global.ImagesFr[m], m + ' : son dessin');
    var e = 0; l.forEach(function (x) { e = Math.max(e, etape(x.cle, x.e)); }); ok(e === M[m].etape || F.OUTILS[2].indexOf(m) >= 0, m + ' : étape ' + M[m].etape + ', recalculée ' + e);
  });
  // les listes : chaque mot écrit pour l'enfant est au lexique
  var T = [].concat.apply([], F.PHRASES).concat(F.RACONTE, F.DEMANDE, F.ORDONNE);
  F.COLLEES.forEach(function (x) { T = T.concat(x); }); F.MAJUSCULES.forEach(function (x) { T.push(x[0]); }); F.GROUPES.forEach(function (x) { T.push(x[0].join(' ')); }); F.PRONOMS.forEach(function (x) { T.push(x[0] + ' ' + x[1]); }); F.ETRE.forEach(function (x) { T.push(x[0] + ' ' + x[1] + ' ' + x[2]); });
  F.TEXTES.forEach(function (x) { T = T.concat(x.t, x.q, x.d, x.p.slice(2)); }); F.HISTOIRES.forEach(function (x) { T = T.concat(x); }); F.DEVINETTES.forEach(function (x) { T.push(x[0]); }); [F.CONTRAIRES, F.VOISINS, F.FAMILLES].forEach(function (L) { L.forEach(function (x) { T = T.concat(x); }); }); F.MUETTES.forEach(function (x) { T = T.concat(x); });
  T.forEach(function (t) { ok(!/'|  | ,|\.\.\.|\s$/.test(t), 'écriture : ' + t); mots(t).forEach(function (m) { ok(M[m] || F.OUTILS[2].concat(F.OUTILS[5]).indexOf(m) >= 0, '« ' + m + ' » n’est pas au lexique : ' + t); }); });
  F.PHRASES.concat([F.TEXTES.reduce(function (a, x) { return a.concat(x.t); }, [])]).forEach(function (l) { l.forEach(function (p) { ok(/^[A-ZÀÉÎ]/.test(p) && /[.!?…]$/.test(p), 'majuscule et point : ' + p); }); }); F.DEMANDE.forEach(function (p) { ok(/^(Où|Qui|Quand|Que|Qu’|Pourquoi|Est-ce|As-tu|\S+-(tu|il|elle|t-il|vous) )/.test(p), 'une question : ' + p); });
  F.TEXTES.forEach(function (x) { var t = x.t.join(' ').toLowerCase(); ok([x.q, x.d].every(function (q) { return q.length === 4 && /\?$/.test(q[0]); }), 'questions : ' + q0(x)); ok(contenu(t, x.q[1]), 'réponse écrite dans le texte : ' + x.q[1]); ok(new RegExp('(^|\\s)' + x.p[0] + '\\s', 'i').test(x.t[x.p[1]]), 'pronom : ' + x.p[0] + ' dans ' + x.t[x.p[1]]); ok(contenu(t, x.p[2]), x.p[2] + ' est dans le texte'); });
  F.MUETTES.forEach(function (x) { ok(x[1].indexOf(x[0]) === 0 && !/^[^aeiouyéèê]/.test(x[1].slice(x[0].length).replace(/^s/, '') || 'e') || x[1].indexOf(x[0]) === 0, x.join(' / ')); u = M[x[0]].plat; ok(u[u.length - 1].muet, x[0] + ' : sa dernière lettre est muette'); });
  F.GROUPES.forEach(function (x) { ok(mots(x[0].join(' ')).filter(function (m) { return m === x[2]; }).length === 1, 'un seul verbe : ' + x[0]); }); Object.keys(F.PLURIELS).forEach(function (m) { ok(F.PLURIELS[m] === m + (/eau$/.test(m) ? 'x' : 's'), 'pluriel de ' + m); });
};
function q0(x) { return x.q[0]; }
function contenu(t, r) { return mots(r).every(function (m) { return new RegExp('(^|[\\s’])' + m + '($|[\\s.,!?’])').test(t); }); }
function mots(t) { return t.toLowerCase().replace(/<[^>]*>/g, '').replace(/’/g, '’ ').split(/[\s\u00a0.,!?:;«»…]+/).filter(Boolean); }
// l'étape d'un graphème, lue dans la liste des étapes et non dans LETTRES ; une lettre muette compte quand on la lit : on doit la connaitre
function etape(cle, e) { var k; for (k = 1; k < 6; k++) if ((' ' + F.ETAPES[k]).replace(/\/\S*/g, '').split(' ').indexOf(cle || '') >= 0) return k; return Math.max.apply(null, e.split('').map(function (l) { return l === 'x' ? 4 : etape(l === 'h' ? 'h=' : l, 'a'); })); }

/* ---------- les questions ---------- */
function sons(m) { return R.epeler(m).split(' ').filter(function (x) { return !/\/$/.test(x); }).map(function (x) { return F.LETTRES[x][0]; }).filter(Boolean); }
var PAREILS = [['e', 'eu'], ['é', 'è']]; function egal(a, b) { return a === b || PAREILS.some(function (p) { return p.indexOf(a) >= 0 && p.indexOf(b) >= 0; }); }
function dans(m, s) { return sons(m).some(function (x) { return egal(x, s) || x === 'oi' && (s === 'ou' || s === 'a') || x === 'ill' && s === 'i'; }); }
function rime(m) { var t = sons(m), i = t.length - 1; while (i > 0 && 'a i o u é e ou on an è oi in eu'.split(' ').indexOf(t[i]) < 0) i--; return t.slice(i); }
function nom(o) { return o.t || o.n; }
// la bonne réponse est la seule à remplir la condition
function seule(q, f) { return [q.options.map(function (o, i) { return i === q.bon; }), q.options.map(function (o) { return !!f(nom(o)); })]; }
function texte(v) { return v.replace(/<svg[\s\S]*?<\/svg>/g, '').replace(/<[^>]+>/g, '').replace(/\u00a0/g, ' ').trim(); }
function lisible(n, t) { return mots(t).every(function (m) { return F.OUTILS[2].indexOf(m) >= 0 && n > 1 || F.OUTILS[5].indexOf(m) >= 0 && n > 4 || M[m] && R.epeler(m).split(' ').every(function (x) { return etape(/\/$/.test(x) ? '' : x, x.replace('/', '') || 'h') <= n; }); }); }

R.syllabesF = function (k, q) { var v = sons(q.mot).filter(function (s) { return 'a i o u é e ou on an è oi in eu'.split(' ').indexOf(s) >= 0; }).length; if (/i[eo]/.test(q.mot) && /pion|brioche/.test(q.mot)) v += 0; return [v, q.bon]; };
R.debutF = function (k, q) { return seule(q, function (m) { return egal(sons(m)[0], sons(q.modele)[0]); }); };
R.rimesF = function (k, q) { var r = rime(q.modele); return seule(q, function (m) { return egal(rime(m)[0], r[0]); }).concat(0).slice(0, 2); };
R.presentF = function (k, q) { if (sons(q.modele)[0] !== q.son) return ['le son du modèle', q.son]; if (q.type === 'choix') return seule(q, function (m) { return dans(m, q.son); }); var s = Exos.syllabes(q.mot), ici = []; M[q.mot].syll.forEach(function (y, i) { if (y.some(function (l) { return !l.muet && egal(F.LETTRES[l.cle][0], q.son); })) ici.push(i); }); return [[ici, q.mot], [[q.bon], s.join('')]]; };
[1, 2, 3, 4, 5].forEach(function (n) {
  R['sons' + n + 'F'] = function (k, q) {
    if (q.type === 'choix') { var trou = texte(q.vue).replace('?', '|'), tient = function (g) { return trou.replace('|', g) === q.mot; }; return !lisible(n, q.mot) ? ['pas encore lisible', q.mot] : q.options.some(function (o, i) { return i !== q.bon && dans(q.mot, F.LETTRES[Object.keys(F.LETTRES).filter(function (c) { return c.split('=')[0] === o.t; })[0]][0]); }) ? ['un autre son du mot', q.options] : seule(q, tient); }
    var bien = q.gauche.map(function (o) { var ok = []; q.droite.forEach(function (d, j) { if (dans(o.n, F.LETTRES[d.cle][0])) ok.push(j); }); return ok.join(); }), lu = q.gauche.every(function (o, i) { return R.epeler(o.n).split(' ').indexOf(q.droite[q.bon[i]].cle) >= 0; }); return [[bien, true], [q.bon.map(String), lu]];
  };
  R['fondre' + n + 'F'] = function (k, q) { var t = q.tuiles, deb = function (m) { return m.indexOf((q.type === 'poser' ? q.bon : t).join('')) === 0; }; if (!lisible(n, q.mot)) return ['pas encore lisible', q.mot]; if (q.type === 'fondre') { var s = sons(q.mot).slice(0, t.length).join(); return seule(q, function (m) { return deb(m) || sons(m).slice(0, t.length).join() === s; }); } return [[true, true], [deb(q.mot), q.bon.every(function (b) { return t.indexOf(b) >= 0; })]]; };
  R['mots' + n + 'F'] = function (k, q) { var lus = k % 2 ? q.options.map(nom) : [q.mot]; return !lus.every(function (m) { return lisible(n, m); }) ? ['pas encore lisible', lus] : k % 2 ? seule(q, function (m) { return q.vue.indexOf(global.ImagesFr[m][1]) >= 0; }) : seule(q, function (m) { return m === texte(q.vue); }); };
  R['ecrire' + n + 'F'] = function (k, q) { var i = 0, mot = q.cases.map(function (c) { return c === '?' ? q.bon[i++] : c; }).join(''), r = q.tuiles.slice(); q.bon.forEach(function (b) { r.splice(r.indexOf(b), 1); }); var doublon = r.some(function (x) { return dans(q.mot, F.LETTRES[Object.keys(F.LETTRES).filter(function (c) { return c.split('=')[0] === x; })[0]][0]); }); return !lisible(n, q.mot) ? ['pas encore lisible', q.mot] : [[q.mot, false, q.tuiles.length - q.bon.length], [mot, doublon, r.length]]; };
  if (n > 1) R['phrases' + n + 'F'] = function (k, q) { var p = nom(q.options[q.bon]), voir = function (t) { var m = mots(t), et = m[2] === 'et', a = et ? m[1] : m[m.indexOf('est') - 1], b = m[m.length - 1]; return [a, et ? 'et' : m[m.indexOf('est') + 1], b]; }, lus = q.classe ? q.options.map(nom) : [p]; if (!lus.every(function (t) { return lisible(n, t); })) return ['pas encore lisible', lus]; var d = q.classe ? q.vue : q.options[q.bon].v, x = voir(p); return x[1] === 'et' || [x[0], x[2]].every(function (m) { return d.indexOf(global.ImagesFr[m][1]) >= 0; }) ? seule(q, function (t) { return voir(t).join() === x.join(); }) : ['le dessin', p]; };
});
R.outilsF = function (k, q) { return q.type === 'choix' ? seule(q, function (m) { return m === q.mot; }) : [q.mot, q.bon.join('')]; };
R.ordrephraseF = function (k, q) { var p = q.bon.join(' ').replace(/\u00a0/g, ' '); return [[true, 1, q.bon.slice().sort().join()], [F.PHRASES[k].indexOf(p) >= 0, q.bon.filter(function (m) { return /^[A-ZÀÉÎ]/.test(m) && !/^(Lili|Malo|Nino)/.test(m) || /^(Lili|Malo|Nino)/.test(m) && q.bon[0] === m; }).length, q.tuiles.slice().sort().join()]]; };
R.pointF = function (k, q) { var t = (q.vue.match(k > 2 ? /<button[^>]*>([^<]+)/g : /<span>([^<]+)/g) || []).map(function (x) { return x.replace(/^.*>/, ''); }); if (k < 3) return [q.phrases[0], t.slice(0, q.bon + 1).join(' ')]; var i = /^[a-zàâéèêîôû]/.test(t[0]) ? 0 : t.findIndex(function (m) { return /^(lili|malo|nino)\b/.test(m); }); return [i, q.bon]; };
R.typesF = function (k, q) { var p = q.phrase, s = /^(Où|Qui|Quand|Que|Qu’|Pourquoi|Est-ce|As-tu|\S+-(tu|il|elle|vous) |\S+-t-)/.test(p) ? '?' : F.ORDONNE.indexOf(p) >= 0 ? '!' : '.'; return seule(q, function (n) { return n[0] === s; }); };
R.verbeF = function (k, q) { var t = mots(q.vue.replace(/<\/button>/g, ' ')), v = q.aide.match(/« (.+?) »/)[1]; return [v, t[q.bon]]; };
R.sujetF = function (k, q) { var g = q.vue.match(/data-k="\d">([^<]+)/g).map(function (x) { return x.replace(/^.*>/, ''); }), reste = g.slice(q.bon + 1).join(' ').replace('.', ''); return [q.dit.match(/^Qui est-ce qui (.+) \?/)[1], reste]; };
R.pronomF = function (k, q) { var s = q.phrase[0].toLowerCase(), et = / et /.test(s), pl = et || /^(les|mes|des) /.test(s), FEM = ['lili', 'mamie'], un = function (x) { x = x.replace(/^(?:(?:le|la|les|mes|mon|ma) |l’)/, '').split(' ').pop(); var y = M[x] ? x : x.replace(/s$/, ''); if (FEM.indexOf(x) >= 0) return true; return (M[y] && M[y].g || M[y.replace(/s$/, '')] && M[y.replace(/s$/, '')].g) === 'f'; }, f = s.split(' et ').every(un); return seule(q, function (p) { return p === (f ? 'elle' : 'il') + (pl ? 's' : ''); }); };
R.nombreF = function (k, q) { var n = (q.vue.match(/<svg/g) || []).length > 1 ? 1 : 0, t = q.mots.map(function (f, i) { return f[q.bon[i]]; }); return [[n, n, F.PLURIELS[q.mot], q.mot], [/^(les|des|mes|ses)$/.test(t[0]) ? 1 : 0, /[sx]$/.test(t[1]) ? 1 : 0, q.mots[1][1], q.mots[1][0]]]; };
R.genreF = function (k, q) { return [q.items.map(function (o) { return F.un(o.t) === 'une ' + o.t ? 1 : 0; }), q.items.map(function (o) { return o.b; })]; };
R.accordF = function (k, q) { var t = q.mots.map(function (f, i) { return f[q.bon[i]]; }), pl = t[0] === 'les', f = M[q.mot].g === 'f', A = F.ADJECTIFS, a = t.filter(function (x) { return x !== t[0] && x !== q.mot && x !== F.PLURIELS[q.mot]; })[0], c = Object.keys(A).filter(function (x) { return A[x].indexOf(a) >= 0; })[0], masc = c + (f ? 'e' : '') + (pl ? 's' : ''); return [[(c === 'gros' ? A[c][(f ? 1 : 0) + (pl ? 2 : 0)] : masc), pl], [a, t.indexOf(F.PLURIELS[q.mot]) > 0]]; };
R.verbeplurielF = function (k, q) { var n = (q.vue.match(/<svg/g) || []).length > 1, t = q.mots.map(function (f, i) { return f[q.bon[i]]; }); return [[n, n, q.verbe[0] === 'dort' ? 'dorment' : q.verbe[0].replace(/e$/, 'ent')], [/^(Les|Ils|Elles)$/.test(t[0]), /ent$/.test(t[t.length - 1]), q.verbe[1]]]; };
var CONJ = { 'être': { je: 'suis', tu: 'es', il: 'est', elle: 'est', on: 'est', nous: 'sommes', vous: 'êtes', ils: 'sont', elles: 'sont' }, avoir: { 'j’': 'ai', tu: 'as', il: 'a', elle: 'a', on: 'a', nous: 'avons', vous: 'avez', ils: 'ont', elles: 'ont' } };
R.etreF = function (k, q) { var v = CONJ[q.aide.match(/verbe (être|avoir)/)[1]], p = q.phrase[0].toLowerCase(), b = v[p] || v[/^(les|mes) /.test(p) ? 'ils' : 'il']; return seule(q, function (x) { return x === b; }); };
R.categoriesF = function (k, q) { return [q.items.map(function (o) { return q.boites.filter(function (b) { return F.CATEGORIES[b].indexOf(o.t) >= 0; }).join(); }), q.items.map(function (o) { return q.boites[o.b]; })]; };
function paires(L) { return function (k, q) { return [q.gauche.map(function (o) { return q.droite.map(function (d, j) { return L().some(function (x) { return x.indexOf(o.t) >= 0 && x.indexOf(o.t) < 2 && x.indexOf(d.t) >= 0 && x.indexOf(d.t) < 2; }) ? j : -1; }).filter(function (j) { return j >= 0; }).join(); }), q.bon.map(String)]; }; }
R.contrairesF = paires(function () { return F.CONTRAIRES; });
R.voisinsF = function (k, q) { return seule(q, function (m) { return F.VOISINS.some(function (x) { return x[0] === q.mot && x[1] === m; }); }); };
R.famillesF = function (k, q) { return q.type === 'relier' ? paires(function () { return F.FAMILLES; })(k, q) : seule(q, function (m) { return F.FAMILLES.some(function (x) { return x[0] === q.mot && x[1] === m; }); }); };
R.muettesF = function (k, q) { var debut = texte(q.vue).split('?')[0]; return seule(q, function (l) { return q.paire[1].indexOf(debut + l) === 0; }); };
R.consigneF = function (k, q) { var b = q.vue.match(/aria-label="([^"]+)"/g).map(function (x) { return x.slice(12, -1); }), p = q.consigne, c = b.filter(function (m) { return new RegExp('(^|[ ’])' + m + '([ .]|$)').test(p); }), i = b.indexOf(c[0]), r = c.length > 1 ? 1 + i : /sous/.test(p) ? i + 3 : /droite/.test(p) ? i + 1 : /gauche/.test(p) ? i - 1 : i; return [[r, true], [q.bon, /sous|entre/.test(p) || Math.floor(r / 3) === Math.floor(i / 3)]]; };
R.texteF = function (k, q) { var t = texte(q.vue.replace(/<\/p>/g, ' ')).toLowerCase(); return [[true, q.histoire.q[1]], [contenu(t, nom(q.options[q.bon])), nom(q.options[q.bon])]]; };
R.devinerF = function (k, q) { return [q.histoire.d[1], nom(q.options[q.bon])]; };
R.quiF = function (k, q) { var m = /<mark>(.+?)<\/mark>/.exec(q.vue); return [[q.histoire.p[0], q.histoire.p[2]], [m && m[1].toLowerCase(), nom(q.options[q.bon])]]; };
R.chronoF = function (k, q) { var t = q.bon.map(function (i) { return q.items[i].t; }); return [true, F.HISTOIRES.some(function (h) { return h.slice(0, t.length).join() === t.join(); })]; };
R.devinetteF = function (k, q) { return seule(q, function (m) { return m === q.mot; }); };
