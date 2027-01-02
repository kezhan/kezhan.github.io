/* Le français du CE1 refait d'après ce que voit et entend l'enfant : une fonction par exercice, (k, question) → [réponse recalculée, réponse donnée].
 * Ce que des règles savent faire l'est par des règles écrites ici, sans lire celles d'exos-fr-ce1.js : le féminin, le pluriel, les accords, la conjugaison, m devant m b p, g gu ge, l'ordre alphabétique, les réponses écrites dans un texte.
 * Ce qui demande de comprendre (un sous-entendu, un synonyme, un titre) a été relu une deuxième fois, et la réponse notée ici à part.
 * Et R.lexiqueCE1(ok), lancé par verifier.js : chaque mot des textes est dans lexique-ce1.txt, passé au correcteur puis relu. */
'use strict';
var fs = require('fs'), path = require('path'), R = module.exports = {}, C = global.FrCE1, M = global.MotsFr.MOTS, IM = global.ImagesFr;
function liste(t) { return t.trim().split(/\s+/); }
function table(t) { var o = {}; t.trim().split(/\s*\n\s*/).forEach(function (l) { var x = l.split(' = '); o[x[0]] = x[1]; }); return o; }
function nom(o) { return o.t || o.n; }
function texte(h) { return h.replace(/<svg.*?<\/svg>/g, ' ').replace(/<\/(p|button|b)>/g, ' ').replace(/<[^>]*>/g, '').replace(/\u00a0/g, ' ').replace(/\s+/g, ' ').trim(); }
function cibles(h) { return h.match(/data-k="\d+">([^<]*)/g).map(function (x) { return x.replace(/^.*>/, '').replace(/\u00a0/g, ' '); }); }
function seule(q, test) { var t = []; q.options.forEach(function (o, i) { if (test(nom(o))) t.push(i); }); return [t, [q.bon]]; }
function voyelle(m) { return /^[aeiouyàâéèêîôûœh]/i.test(m); }
function boites(q, f) { return [q.items.map(function (o) { return f(o.t, o); }), q.items.map(function (o) { return q.boites[o.b]; })]; }
function liens(q, va) { return [q.gauche.map(function (g) { return q.droite.map(function (d, j) { return va(nom(g), nom(d)) ? j : -1; }).filter(function (j) { return j >= 0; }).join(); }), q.bon.map(String)]; }
function finale(m) { return /(euille|euil|eille|eil|aille|ail|ouille|ouil)$/.exec(m)[1]; }
function trou(q, x) { var d = texte(q.vue).split('?'); return seule(q, function (o) { return d[0].replace(/ $/, '') + o + d[1].replace(/^ /, '') === q.mot && o === x; }); }

/* ---------- les sons et les lettres ---------- */
R.soleilF = function (k, q) { return q.type === 'relier' ? liens(q, function (m, f) { return finale(m) === f; }) : trou(q, finale(q.mot)); };
var UNE = liste('abeille oreille bouteille corbeille merveille médaille paille bataille taille feuille citrouille grenouille nouille');
R.ailleF = function (k, q) { var fin = function (m) { return UNE.indexOf(m) >= 0 ? 'ille' : 'il'; }; if (q.type === 'choix') return trouArt(q, fin(q.mot)); return boites(q, function (t, o) { var f = fin(o.mot); return t.indexOf(f === 'ille' ? 'une ' : 'un ') === 0 && t.split(' ')[1].replace('…', '') + f === o.mot ? (f === 'ille' ? 'une … ille' : 'un … il') : 'mal écrit ' + o.mot; }); };
function trouArt(q, x) { var d = texte(q.vue).replace(' ?', '?').replace('?', '').replace(/^une? /, ''), a = texte(q.vue).split(' ')[0]; return a !== (UNE.indexOf(q.mot) >= 0 ? 'une' : 'un') ? ['article', a] : seule(q, function (o) { return d + o === q.mot && o === x; }); }
// « lire à trous » : pour chaque phrase, relue à part, le mot qui va
var PHRASES = table('Deux plus trois, c’est une *. = addition\nJe sais nager : je fais de la *. = natation\nLa sorcière prépare une * magique. = potion\nÀ l’école, on joue dehors pendant la *. = récréation\nPour ma fête, je t’envoie une *. = invitation\nAvant de traverser la rue, fais bien *. = attention\nNino a cent cailloux : quelle belle * ! = collection\nLe chat dort sur un * bien mou. = coussin\nMon * Malo habite à la ferme. = cousin\nUn * nage dans la rivière. = poisson\nNe bois pas cette bouteille : c’est du * ! = poison\nÀ la fin du repas, on mange le *. = dessert\nDans le *, il fait chaud et il n’y a que du sable. = désert\nLe renard invente une * pour voler le fromage. = ruse');
function dephrase(q) { return seule(q, function (o) { return PHRASES[texte(q.vue).replace('?', '*')] === o; }); }
R.tionF = function (k, q) { return q.type === 'choix' ? dephrase(q) : boites(q, function (m) { return /[^s]tion$/.test(m) ? 'comme dans potion' : 'comme dans tigre'; }); };
R.xF = function (k, q) { return boites(q, function (m) { return /x$/.test(m) ? 'on ne l’entend pas' : /^ex[aeiouhéè]/.test(m) ? 'comme dans examen' : 'comme dans taxi'; }); };
var ZED = liste('maison fraise cerise fusée rose vase valise oiseau musique cuisine'), CEDILLE = liste('garçon leçon glaçon balançoire français façade maçon hameçon'), JE = liste('pigeon nageoire bourgeon plongeon girafe nuage fromage bougie magie genou orange');
R.poissonF = function (k, q) { return /\*/.test((q.phrase || [''])[0]) ? dephrase(q) : trou(q, ZED.indexOf(q.mot) >= 0 ? 's' : 'ss'); };
R.cedilleF = function (k, q) { return q.type === 'ranger' ? boites(q, function (m) { return /ç|c[eiéèêy]/.test(m) ? 'comme dans citron' : 'comme dans carotte'; }) : trou(q, CEDILLE.indexOf(q.mot) >= 0 ? 'ç' : 'c'); };
R.guitareF = function (k, q) { var apres = texte(q.vue).split('?')[1], doux = /^\s*[eiéèêy]/.test(apres), j = JE.indexOf(q.mot) >= 0; return trou(q, j ? (doux ? 'g' : 'ge') : doux ? 'gu' : 'g'); };
R.jambeF = function (k, q) { return trou(q, /^\s*[mbp]/.test(texte(q.vue).split('?')[1]) ? 'm' : 'n'); };
var MUET = liste('renard cheval cerise chemin melon requin secret');
R.accentsF = function (k, q) { return trou(q, MUET.indexOf(q.mot) >= 0 ? 'e' : /^\s*[^aeiouyéè\s]+e$/.test(texte(q.vue).split('?')[1]) ? 'è' : 'é'); };

/* ---------- lire ---------- */
R.eclairF = function (k, q) { return q.duree < 600 ? ['trop vite', q.duree] : seule(q, function (m) { return m === q.mot; }); };
// on ne souffle jamais juste après ces mots-là
var COLLE = liste('le la les un une des son mon ce sur dans après toute a petit vieille gros grand roi nuage couronne aux');
R.paquetsF = function (k, q) { return seule(q, function (t) { return !t.split(' / ').slice(0, -1).some(function (g) { return COLLE.indexOf(g.split(' ').pop().toLowerCase()) >= 0; }); }); };
var CLOCHENT = liste('lit bain chameau bœuf gâteau râteau droit culotte dune pleurs jeu pains');
R.clocheF = function (k, q) { var t = []; cibles(q.vue).forEach(function (m, i) { if (CLOCHENT.indexOf(m.replace('.', '')) >= 0) t.push(i); }); return [t, [q.bon]]; };
function plat(t) { return ' ' + t.toLowerCase().replace(/[^a-zà-ÿœ0-9]+/g, ' ').trim() + ' '; }
var VIDES = liste('le la les un une des du de d l à au en dans sur sous avec pour qui il elle se a');
// les réponses qu'une seule phrase du texte donne : on la retrouve, et on lit la réponse dedans
var LIRE = [[/chapeau est-il tombé/, /Il est tombé (.+?)\./], [/^Qui éteint/, /(\S+) éteint la lumière/], [/arrosé le mercredi/, /Le mercredi, il arrose (.+?) !/], [/gonfler/, /(La \S+) fait gonfler/], [/éclaire la Lune/, /c’est (.+?) qui l’éclaire/], [/dans la bosse/, /il y a (.+?), et pas/]];
function ecrit(q, t, question) { t = t.replace(/\u00a0/g, ' '); var l = LIRE.filter(function (x) { return x[0].test(question); })[0]; if (l) { var r = l[1].exec(t); return seule(q, function (o) { return r && plat(o) === plat(r[1]); }); } return seule(q, function (o) { return liste(plat(o)).filter(function (m) { return VIDES.indexOf(m) < 0; }).every(function (m) { return plat(t).indexOf(' ' + m + ' ') >= 0; }); }); }
R.souffleF = function (k, q) { return ecrit(q, q.texte, q.question); };

/* ---------- la phrase ---------- */
var FORMES = liste('range danse parles courent jouons a aime est écoute oublient habite');
R.negationF = function (k, q) { var t = texte(q.vue).split(' '), i = t.findIndex(function (m) { return FORMES.indexOf(m) >= 0; }); t.splice(i, 1, voyelle(t[i]) ? 'n’' + t[i] : 'ne ' + t[i], 'pas'); return [t.join(' '), q.bon.join(' ').replace('n’ ', 'n’')]; };
var REPOND = { 'Où': /^Dans/, Quand: /^À/, Qui: /^C’est/, Pourquoi: /^Parce/, Combien: /ai / };
R.questionF = function (k, q) { return q.type === 'relier' ? liens(q, function (a, b) { return REPOND[a.split(' ')[0]].test(b); }) : seule(q, function (t) { return /\?$/.test(t); }); };
R.changeF = function (k, q) { var a = texte(/<p[^>]*>(.*?)<\/p>/.exec(q.vue)[1]).split(', ')[1].split(' '), t = []; cibles(q.vue).forEach(function (m, i) { if (m !== a[i]) t.push(i); }); return [t, [q.bon]]; };
R.sujetloinF = function (k, q) { var t = [], d = plat(q.dit.split(' ?')[0]); cibles(q.vue).forEach(function (g, i) { if (/^(le|la|les|un|une|des|deux) /i.test(g) && !/,/.test(g) && d.indexOf(plat(g)) < 0) t.push(i); }); return [t, [q.bon]]; };
var SORTES = { 'déterminant': liste('le la les un une des ma mon son cette ce'), verbe: liste('souffle tremble chante hurle tombe rit vole crie plongent saute trébuche déborde frappe ouvre'), adjectif: liste('gros petite vieux violette joyeux étourdie affamé') };
R.naturesF = function (k, q) { var phrase = plat(texte(q.vue)); return q.items.some(function (o) { return phrase.indexOf(' ' + o.t + ' ') < 0; }) ? ['dans la phrase', q.items] : boites(q, function (m) { return Object.keys(SORTES).filter(function (s) { return SORTES[s].indexOf(m) >= 0; })[0] || 'nom'; }); };

/* ---------- conjuguer, avec d'autres tables ---------- */
var QUI = { je: 0, 'j’': 0, tu: 1, il: 2, elle: 2, nous: 3, vous: 4, ils: 5, elles: 5 }, IRR = {
  'être': { p: 'suis es est sommes êtes sont', i: 'étais étais était étions étiez étaient', f: 'serai seras sera serons serez seront' }, avoir: { p: 'ai as a avons avez ont', i: 'avais avais avait avions aviez avaient', f: 'aurai auras aura aurons aurez auront' } };
var JOUER = { p: 'joue joues joue jouons jouez jouent', i: 'jouais jouais jouait jouions jouiez jouaient', f: 'jouerai joueras jouera jouerons jouerez joueront' };
function conj(v, n, t) { if (IRR[v]) return IRR[v][t].split(' ')[n]; var r = v.replace(/er$/, ''), m = JOUER[t].split(' ')[n].replace('jou', r); return /[gc]$/.test(r) && /^[ao]/.test(m.slice(r.length)) ? r.replace(/g$/, 'ge').replace(/c$/, 'ç') + m.slice(r.length) : m; }
function personne(s) { s = s.toLowerCase(); return QUI[s] !== undefined ? QUI[s] : /^(les|des) /.test(s) ? 5 : 2; }
var MOMENT = { 'Hier': 'i', 'En ce moment': 'p', 'Maintenant': 'p', 'Demain': 'f' }, INF = C.VERBES.concat(C.ACTIONS.map(function (x) { return x[2]; }), ['manger', 'lancer', 'être', 'avoir']);
// « Hier, j’arrosais les tomates. » : le moment, la personne, le verbe, tout est retrouvé dans la phrase
function analyser(p) {
  p = p.replace(/\u00a0/g, ' ').replace(/\.$/, ''); var m = /^(?:(Hier|En ce moment|Demain), )?(j’|(?:le|la|les|des) \S+|\S+) ?(\S+) (.+)$/i.exec(p); if (!m) return null;
  var n = personne(m[2]), t = ['i', 'p', 'f'].filter(function (t) { return INF.some(function (v) { return conj(v, n, t) === m[3]; }); }); return { quand: m[1] && MOMENT[m[1]], n: n, temps: t.join(), verbe: m[3], suite: m[4], elision: (m[2].toLowerCase() === 'j’') === (n === 0 && voyelle(m[3])) };
}
function juste(p) { var a = analyser(p); return !!a && a.elision && a.temps === a.quand; }
R.infinitifF = function (k, q) { return liens(q, function (f, v) { var x = f.split(' '), n = personne(x[0]); return ['p', 'i', 'f'].some(function (t) { return conj(v, n, t) === x[1]; }); }); };
R.tempsF = function (k, q) { return boites(q, function (t) { var a = analyser(t); return a && a.elision ? { i: 'Hier', p: 'Maintenant', f: 'Demain' }[a.temps] : 'mal conjugué ' + t; }); };
function temps(k, q) {
  if (q.type === 'relier') return liens(q, function (p, v) { return conj(q.verbe, personne(p), q.temps) === v; });
  if (q.type === 'accorder') { var t = []; q.mots[1].forEach(function (v, i) { var a = q.mots[0][0]; if (juste(a + (/’$/.test(a) ? '' : ' ') + v + ' ' + q.mots[2][0])) t.push(i); }); return [t, [q.bon[1]]]; }
  var h = texte(q.vue); return seule(q, function (v) { var a = analyser(h.replace('?', v)); return juste(h.replace('?', v)) || a && a.quand === 'f' && /p/.test(a.temps); });      // « demain, je joue » se dit aussi : jamais proposé
}
R.erpresentF = R.erfuturF = R.erimparfaitF = R.etretempsF = R.avoirtempsF = temps;
R.transformeF = function (k, q) { var d = analyser(texte(q.vue)), vers = MOMENT[q.dit.match(/: (\S+)\./)[1].replace(/^./, function (c) { return c.toUpperCase(); })]; return seule(q, function (t) { var a = analyser(t); return juste(t) && a.quand === vers && a.n === d.n && a.suite === d.suite; }); };
R.mangeonsF = function (k, q) { var h = texte(q.vue), x = /^(\S+) (\S+?) ?\? ?(\S+)$/.exec(h), n = personne(x[1]); return seule(q, function (o) { return ['p', 'i'].some(function (t) { return ['manger', 'nager', 'plonger', 'ranger', 'lancer', 'avancer'].some(function (v) { return conj(v, n, t) === x[2] + o + x[3]; }); }); }); };

/* ---------- le genre et le nombre ---------- */
var FEM = { prince: 'princesse', maitre: 'maitresse', loup: 'louve', acteur: 'actrice', blanc: 'blanche', gros: 'grosse', gentil: 'gentille', beau: 'belle', vieux: 'vieille', long: 'longue', doux: 'douce' };
function feminin(m) { return FEM[m] || (/(en|on)$/.test(m) ? m + 'ne' : /er$/.test(m) ? m.replace(/er$/, 'ère') : /(eur|eux)$/.test(m) ? m.replace(/.$/, 'se') : /f$/.test(m) ? m.replace(/f$/, 've') : m + 'e'); }
function pluriel(m) { return /[sxz]$/.test(m) ? m : /al$/.test(m) ? m.replace(/al$/, 'aux') : /(eau|eu)$/.test(m) ? m + 'x' : m + 's'; }
R.femininF = function (k, q) { var sans = function (t) { return t.replace(/^une? /, ''); }; if (q.type === 'relier') return liens(q, function (a, b) { return feminin(sans(a)) === sans(b) && (!/^un /.test(a) || /^une /.test(b)); }); var f = q.mots[0][0] === 'une', t = q.mots.map(function (m, i) { return m[q.bon[i]]; }); return [[q.mots[0][0]].concat(q.mots.slice(1).map(function (m) { return f ? feminin(m[0]) : m[0]; })), t]; };
R.plurielF = function (k, q) { return boites(q, function (m) { var p = pluriel(m); return p === m ? 'rien' : /al$/.test(m) ? 'al → aux' : '+ ' + p.slice(-1); }); };
R.groupeF = function (k, q) { var n = (q.vue.match(/<svg/g) || []).length > 1, f = M[q.mot].g === 'f', t = q.mots.map(function (m, i) { return m[q.bon[i]]; }), a = f ? feminin(q.adj) : q.adj, m = q.mot; if (n) { a = pluriel(a); m = pluriel(m); } var d = n ? ['les', 'mes'] : f ? ['la', 'ma'] : ['le', 'mon'], av = C.AVANT.indexOf(q.adj) >= 0; return [[true, av ? a : m, av ? m : a, 1], [d.indexOf(t[0]) >= 0, t[1], t[2], q.mots[0].filter(function (x) { return d.indexOf(x) >= 0; }).length]]; };
R.enleverF = function (k, q) { var c = cibles(q.vue), quoi = q.dit.match(/est (?:le |la |l’)(\S+) \?/)[1], t = []; c.forEach(function (m, i) { if (i && i < c.length - 1 && m !== quoi) t.push(i); }); return [t, [q.bon]]; };
var NOMS = { 'château': 'm', chat: 'm', bateau: 'm', chapeau: 'm', lapin: 'm', 'éléphant': 'm', avion: 'm', ours: 'm', arbre: 'm', escargot: 'm', voiture: 'f', souris: 'f', jupe: 'f', pomme: 'f', maison: 'f', fleurs: 'p', lions: 'p', chaussettes: 'p', moutons: 'p', poules: 'p' };
R.determF = function (k, q) { return liens(q, function (d, g) { var s = g.split(' ').map(function (m) { return NOMS[m]; }).filter(Boolean)[0], v = voyelle(g); return /^(des|les|mes|ces)$/.test(d) ? s === 'p' : /^(une|la|ma|cette)$/.test(d) ? s === 'f' : s === 'm' && (d === 'cet' || d === 'l’' ? v : d === 'le' || d === 'ce' ? !v : true); }); };

/* ---------- les petits mots : le verbe est-il déjà là ? ---------- */
var DEJA = /(^| )(arrive|va|joue|donne|prends|apprend|sont|mange|dansent|cours|chante|font|a|est) /;
R.homoaF = function (k, q) { return petits(q, function (av) { return DEJA.test(av + ' ') ? 'à' : 'a'; }); };
R.homoetF = function (k, q) { return petits(q, function (av, ap) { return DEJA.test(av + ' ') || / (sont|dansent|font) /.test(' ' + ap.replace('.', '') + ' ') ? 'et' : 'est'; }); };
R.homoonF = function (k, q) { return petits(q, function (av, ap) { return /^(ira|prend|mange|dort|parle|flotte|rit|les nourrit|applaudit)/.test(ap) ? 'on' : 'ont'; }); };
R.homosonF = function (k, q) { return petits(q, function (av) { return /(^| )(les \S+|mes \S+|ses \S+|elles|ils|où)$/i.test(av) ? 'sont' : 'son'; }); };
function petits(q, f) {
  if (q.type === 'choix') { var p = texte(q.vue).split(/ \? /); return seule(q, function (o) { return f(p[0], p[1]) === o; }); }
  var t = q.mots.map(function (m, i) { return m[q.bon[i]]; }); return [q.mots.map(function (m, i) { return m.length < 2 ? m[0] : f(t.slice(0, i).join(' '), t.slice(i + 1).join(' ')); }), t.map(function (m, i) { return q.mots[i].length > 1 ? m.toLowerCase() : m; })];
}

/* ---------- les mots ---------- */
var PAREIL = table('énorme = immense\ncontente = joyeuse\ncommence = débute\namusant = drôle\njette = lance\nrépare = arrange\ndélicieux = excellent\nmalin = rusé\nbavarde = discute\ngrimpe = monte\nhurle = crie\nbelle = jolie');
var ENVERS = table('plein = vide\nouverte = fermée\ngentil = méchant\nmonte = descend\nfacile = difficile\nlente = rapide\nperd = trouve\ndebout = assise\npleure = rit\nlarge = étroit\nparti = arrivé\nsombre = clair');
function jaune(q) { return /<mark>(.*?)<\/mark>/.exec(q.vue)[1]; }
R.synonymesF = function (k, q) { return seule(q, function (m) { return PAREIL[jaune(q)] === m; }); };
R.contrairephraseF = function (k, q) { return q.type === 'relier' ? liens(q, function (a, b) { return ENVERS[a] === b; }) : seule(q, function (m) { return ENVERS[jaune(q)] === m; }); };
R.prefixeF = function (k, q) {
  if (/^Que veut/.test(q.dit)) { var x = /^(re|dé|in|im)(.+)$/.exec(q.mot); return seule(q, function (s) { return s === { re: x[2] + ' encore une fois', 'dé': 'faire le contraire de ' + x[2], in: 'pas ' + x[2], im: 'pas ' + x[2] }[x[1]]; }); }
  var s = q.dit.match(/« (.+) »/)[1], m = texte(q.vue).replace(/^\? ?/, ''), d = /encore/.test(s) ? 're' : /contraire/.test(s) ? 'dé' : /^[mbp]/.test(m) ? 'im' : 'in'; return s.indexOf(m) < 0 || d + m !== q.mot ? ['mot', q.mot] : seule(q, function (o) { return o === d; });
};
var MOTS = liste('maisonnette fillette clochette chaton ourson chanteur danseur nageur pommier cerisier jardinier dentiste fleuriste doucement lentement rapidement');
R.suffixeF = function (k, q) { var s = q.dit.match(/« (.+) »/)[1], f = /^une petite/.test(s) ? 'ette' : /^un petit/.test(s) ? 'on' : /arbre|jardin/.test(s) ? 'ier' : /soigne|vend/.test(s) ? 'iste' : /^celui/.test(s) ? 'eur' : 'ment', d = texte(q.vue).replace(/ ?\?/, ''); return seule(q, function (o) { return o === f && MOTS.indexOf(d + o) >= 0; }); };
var INTRUS = liste('danger terrible laine joue champ fleuve ventre coffre boisson grange poison nageur jambon marmite');
R.intrusF = function (k, q) { var t = []; cibles(q.vue).forEach(function (m, i) { if (INTRUS.indexOf(m) >= 0) t.push(i); }); return [t, [q.bon]]; };
var ORDRE = new Intl.Collator('fr').compare;
R.alphabetF = function (k, q) { var t = q.items.map(nom); return [t.slice().sort(ORDRE), q.bon.map(function (i) { return t[i]; })]; };
R.dicoF = function (k, q) { return seule(q, function (p) { var x = /^d(?:e |’)(\S+) à (\S+)$/.exec(p); return ORDRE(x[1], q.mot) < 0 && ORDRE(q.mot, x[2]) < 0; }); };
var SENS = table('fraise = un dessert très froid\ncoiffe = un miroir\nlac = de l’eau gelée\nveste = ce qui ferme un vêtement\nnez = une petite bosse sur la peau\nlampe = ce qu’on pousse pour allumer\npain = de l’argent\ncuisine = une partie de la maison\nloup = une histoire jouée au théâtre\nroi = un carton pour jouer\npirate = le dessin d’un pays\nMamie = un petit mot envoyé par la poste\nfromage = un petit animal\nclique = un objet pour l’ordinateur\nchêne = une partie de l’arbre\ndessine = un morceau de papier\nchien = une partie de la bouche\nMei = les mots qu’on parle dans un pays');
R.sensF = function (k, q) { var p = plat(texte(q.vue)), c = Object.keys(SENS).filter(function (m) { return p.indexOf(plat(m)) >= 0; }); return c.length !== 1 ? ['un seul indice', c] : seule(q, function (s) { return s === SENS[c[0]]; }); };

/* ---------- comprendre : la réponse relue, et l'indice qui doit être dans le texte ---------- */
function dansTexte(q) { return texte(/<div class="texte">.*<\/div>/.exec(q.vue)[0]); }
R.recitF = R.docF = function (k, q) { return ecrit(q, dansTexte(q), q.dit); };
var INDICES = table('À quoi sert maintenant le bonnet ? = à égoutter les pâtes : passoire, cuisine des pâtes\nPourquoi le loup gémit-il ? = Il a mal aux dents. : se tient la joue, Ouvrez grand\nQue se passe-t-il dehors ? = Il y a un orage. : Boum, Une lumière traverse\nQui gagne la course ? = l’escargot : il passe la ligne, La gourmande dort\nQue fête-t-on ? = l’anniversaire de Malo : petites flammes, souffle très fort\nPourquoi Madame Pic prend-elle un parapluie ? = à cause du robot : il arrose le facteur, grand soleil\nEn quelle saison est-on ? = en automne : feuilles mortes, pommiers\nQue prépare Zoé ? = des crêpes : la farine, dans la poêle');
R.sousentenduF = function (k, q) { var x = (INDICES[q.dit] || ' : rien').split(' : '), t = dansTexte(q); return x[1].split(', ').some(function (i) { return t.indexOf(i) < 0; }) ? ['indices', x[1]] : seule(q, function (o) { return o === x[0]; }); };
var REPRISES = table('le petit animal cuisine = le hérisson\nLe pauvre docteur tremble = le lapin\nmurmure la petite fille = Lina\nLa gourmande dort = la limace\nIl ferme les yeux = Malo\nil arrose les roses = le robot\nil crie : « Tempête = le capitaine\nIl attend la deuxième = le chien');
R.repriseF = function (k, q) { var t = dansTexte(q), c = Object.keys(REPRISES).filter(function (x) { return t.indexOf(x) >= 0; }), i = q.vue.indexOf('<mark>'), avant = texte(q.vue.slice(0, i)).length, ici = c.length === 1 ? t.indexOf(c[0]) : -99; return c.length !== 1 || avant < ici - 2 || avant > ici + 12 ? ['le mot en jaune', c, avant, ici] : seule(q, function (o) { return o === REPRISES[c[0]]; }); };
var TITRES = table('Le bonnet à trous = passoire\nLe loup chez le dentiste = Ouvrez grand\nUne nuit d’orage = Boum\nL’escargot et la limace = font la course\nUne fête pour Malo = fait un vœu\nLe robot arroseur = robot pour arroser\nLe pirate qui avait peur de l’eau = a peur de l’eau\nLe chien gourmand = Miam');
R.titreF = function (k, q) { var t = dansTexte(q); return seule(q, function (o) { return TITRES[o] && t.indexOf(TITRES[o]) >= 0; }); };
// chaque moment, et les mots du texte où il se passe : ils doivent se suivre
var MOMENTS = table('Hugo a froid. = a très froid\nIl tricote un bonnet. = Il tricote\nLa taupe rit. = La taupe rit\nHugo cuisine des pâtes. = cuisine des\nLe loup ne mange pas. = ne mange pas\nIl va au cabinet. = Au cabinet\nLe lapin lui parle. = lui dit\nLe loup ouvre la gueule. = ouvre la gueule\nUn bruit réveille Lina. = bruit réveille\nElle plonge sous la couette. = elle plonge\nElle parle à son chien. = N’aie pas peur\nElle tremble aussi. = tremble aussi\nLa course commence. = font la course\nLa limace s’arrête. = elle s’arrête\nL’escargot passe la ligne. = passe la ligne\nLa limace dort encore. = dort dans\nMalo entre. = Malo entre\nMamie éteint la lumière. = Mamie éteint\nMalo voit des flammes. = voit alors\nIl souffle très fort. = et souffle\nLe robot arrose les roses. = arrose les roses\nIl arrose le chat. = arrose le chat\nIl arrose le facteur. = arrose le facteur\nMadame Pic prend un parapluie. = avec un parapluie\nZoé mélange la farine et les œufs. = la farine et mélange\nElle fait sauter une crêpe. = fait sauter\nLa crêpe tombe sur le chien. = retombe sur\nFilou en attend une autre. = attend la deuxième');
R.ordrerecitF = function (k, q) { var t = q.histoire.t.join(' '), p = q.items.map(function (o) { return MOMENTS[nom(o)] ? t.indexOf(MOMENTS[nom(o)]) : -1; }); return p.indexOf(-1) >= 0 ? ['un moment perdu', p] : [p.map(function (x, i) { return i; }).sort(function (a, b) { return p[a] - p[b]; }), q.bon]; };
// chaque phrase vraie ou fausse, et le bout de texte qui la prouve ou la contredit
var VRAI = table('Le hérisson dort en hiver. = presque tout l’hiver\nIl mange des limaces. = des limaces\nIl sort la nuit. = La nuit, il cherche\nLa reine pond les œufs. = qui pond les œufs\nLe miel vient du nectar. = Avec ce nectar\nLa ruche est la maison des abeilles. = vivent dans une ruche\nElle respire à la surface. = à la surface pour respirer\nElle est plus grande que l’éléphant. = le plus grand animal\nSon petit boit du lait. = allaite son petit\nIl y a du sel dans la pâte. = du sel\nLe pain cuit au four. = cuit dans un four\nLa pâte gonfle. = fait gonfler\nDes gens ont marché sur la Lune. = ont marché\nLa Lune tourne autour de la Terre. = tourne autour de la Terre\nLes astronautes ont pris une fusée. = en fusée\nLe chameau a deux bosses. = Le chameau en a deux\nLe dromadaire peut rester plusieurs jours sans boire. = plusieurs jours sans boire\nSes cils le protègent du sable. = du sable');
var FAUX = table('Le hérisson dort toute la nuit. = La nuit, il cherche\nIl mange des pommes de pin. = des insectes et des limaces\nSes piquants sont sur son ventre. = sur le dos\nLa reine ne pond pas. = qui pond\nLes abeilles fabriquent du fromage. = fabriquent le miel\nLe nectar vient des cailloux. = de fleur en fleur\nLa baleine bleue est un poisson. = pas un poisson\nLe krill est plus gros qu’elle. = petites crevettes\nLa baleine bleue n’a pas de petit. = son petit\nOn fait le pain sans farine. = il faut de la farine\nLe sel fait gonfler la pâte. = La levure fait gonfler\nLe four est froid. = très chaud\nLa Lune fabrique sa lumière. = ne fabrique pas\nPersonne n’est allé sur la Lune. = sont allés là-haut\nLa Lune tourne autour de la fusée. = autour de la Terre\nLe dromadaire a deux bosses. = une seule bosse\nSa bosse est pleine d’eau. = et pas de l’eau\nLe dromadaire n’a pas de cils. = Ses longs cils');
R.vraifauxF = function (k, q) { var t = dansTexte(q), T = /vraie/.test(q.dit) ? VRAI : FAUX, U = T === VRAI ? FAUX : VRAI; return q.options.some(function (o) { var p = T[nom(o)] || U[nom(o)]; return !p || t.indexOf(p) < 0; }) ? ['une preuve', q.options.map(nom)] : seule(q, function (o) { return T[o]; }); };
var NOUVEAUX = table('hiberne = Il dort pendant l’hiver.\nbutinent = Elles vont de fleur en fleur.\nallaite = Elle lui donne du lait.\npétrit = Il travaille la pâte.\nastronautes = des gens qui voyagent dans l’espace\ncils = des poils au bord des yeux');
R.motnouveauF = function (k, q) { return seule(q, function (o) { return NOUVEAUX[jaune(q)] === o; }); };

/* ---------- écrire ---------- */
R.invariablesF = function (k, q) { var r = q.tuiles.slice(); q.bon.forEach(function (b) { r.splice(r.indexOf(b), 1); }); return [[q.mot, true, true], [q.bon.join(''), plat(q.voix.split('. ')[1]).indexOf(' ' + q.mot + ' ') >= 0, r.every(function (x) { return q.bon.indexOf(x) < 0; })]]; };
function accordee(t) {      // la phrase dictée, mot à mot : le nombre du sujet, celui du verbe, et rien d'autre à la place
  var m = t.replace('.', '').split(' '), pl = /^(les|deux|mes|ses|nous)$/i.test(m[0]), v = m.filter(function (x) { return /^(manges|chantons|dorment|picorent|jouent|sautent|est|ont|sont|a)$/.test(x); }); return v.length === 1 && /^[A-ZÀÉ]/.test(t) && /\.$/.test(t) && (m[0] === 'Tu' ? /es$/.test(v[0]) : m[0] === 'Nous' ? /ons$/.test(v[0]) : pl ? /nt$/.test(v[0]) && (/s$/.test(m[1])) : /^(est|a)$/.test(v[0]));
}
R.dicteeF = function (k, q) { var t = q.bon.join(' '), plus = q.tuiles.slice(); q.bon.forEach(function (b) { plus.splice(plus.indexOf(b), 1); }); return [['Écris : ' + t, true, true], [q.voix, accordee(t), plus.length > 0 && plus.every(function (x) { return q.bon.indexOf(x) < 0; })]]; };
R.legendeF = function (k, q) { var le = function (m) { return (voyelle(m) && m !== 'hibou' && m !== 'hérisson' ? 'l’' : M[m].g === 'f' ? 'la ' : 'le ') + m; }, d = q.dessin, p = le(d[0]) + ' est ' + d[1] + ' ' + le(d[2]) + '.'; return [[p.charAt(0).toUpperCase() + p.slice(1), true, 0], [q.bon.join(' '), [d[0], d[2]].every(function (m) { return q.vue.indexOf(IM[m][1]) >= 0; }), q.tuiles.filter(function (t) { return t === (d[1] === 'sur' ? 'sous' : 'sur'); }).length - 1]]; };
R.troisdessinsF = function (k, q) { var im = q.trois[0].split(' '), qui = function (p) { return im.filter(function (m) { return plat(p).indexOf(' ' + m + ' ') >= 0; }); }; return [[im.map(function (m) { return [m]; }), true, 0], [q.bon.map(qui), im.every(function (m, i, a) { var y = q.vue.indexOf(IM[m][1]); return y >= 0 && (!i || y > q.vue.indexOf(IM[a[i - 1]][1])); }), q.tuiles.filter(function (t) { return q.bon.indexOf(t) < 0 && qui(t).length; }).length]]; };
var RELIE = table('Il pleut, je prends mon parapluie. = alors\nLili a faim elle n’a rien mangé. = parce que\nLe loup souffle, la maison ne bouge pas. = mais\nMalo met son pyjama, il se couche. = puis\nPapi sourit je lui fais un bisou. = quand\nVeux-tu une pomme une poire ? = ou\nJe suis fatigué, je continue à courir. = mais\nLe dragon tousse il a avalé de la fumée. = parce que\nMamie casse les œufs, elle les mélange. = puis\nLa route est glissante, papi marche doucement. = alors');
R.liensF = function (k, q) { return seule(q, function (o) { return RELIE[texte(q.vue).replace(' ?', '')] === o; }); };
var JUSTES = 'Les chats dorment.|Des canards nagent.|Lili est contente.|Nous avons faim.|Tu manges une pomme.|Où est mon chapeau ?|Les lions ont peur.|Papi a mal à la tête.|Ses amis sont partis.|Le petit lapin saute.'.split('|');
R.corrigerF = function (k, q) { var lu = function (c) { return q.mots.map(function (f, i) { return f[c[i]]; }).join(' ').replace(/\u00a0/g, ' '); }, sols = [[]]; q.mots.forEach(function (f) { sols = [].concat.apply([], sols.map(function (s) { return f.map(function (x, i) { return s.concat(i); }); })); }); return [sols.filter(function (s) { return JUSTES.indexOf(lu(s)) >= 0; }), [q.bon]]; };

/* ---------- le lexique ---------- */
R.motsCE1 = function () { var t = []; (function voir(x) { if (typeof x === 'string') t.push(x); else if (x && typeof x === 'object') (Array.isArray(x) ? x : Object.keys(x).map(function (c) { return x[c]; })).forEach(voir); })(Object.keys(C).filter(function (c) { return !/^(RARES|S|C|G|M|ACCENTS|PREFIXES|SUFFIXES|FINS|GECE|INVARIABLES|PAREILS|NATURES|HOMO2|DESSINS)$/.test(c); }).map(function (c) { return C[c]; }).concat([C.RARES.map(function (x) { return x[0] + x[1]; }), [C.S, C.C, C.G, C.M, C.ACCENTS].map(function (l) { return l.map(function (x) { return x.join(''); }); }), C.PREFIXES.map(function (x) { return [x[1], x[0] + x[1]]; }), C.SUFFIXES.map(function (x) { return [x[0], x[1] + x[2]]; }), C.GECE.map(function (x) { return x[0] + ' ' + x.slice(1).join(''); }), C.INVARIABLES.map(function (x) { return [x[0], x[1].replace(/\./g, ''), x[2]]; }), C.NATURES.map(function (p) { return p.map(function (x) { return x[0]; }); }), Object.keys(C.HOMO2).map(function (c) { return C.HOMO2[c].join(' ').replace(/\*/g, ''); }), C.DESSINS])); var vus = {}; t.join(' ').replace(/[*+→]/g, ' ').toLowerCase().split(/[^a-zà-ÿœ-]+/).forEach(function (m) { m = m.replace(/^-+|-+$/g, ''); if (m) vus[m] = 1; }); return Object.keys(vus).sort(); };
R.lexiqueCE1 = function (ok) { var L = {}; liste(fs.readFileSync(path.join(__dirname, 'lexique-ce1.txt'), 'utf8').replace(/^#.*$/mg, '')).forEach(function (m) { L[m] = 1; }); R.motsCE1().forEach(function (m) { ok(L[m], 'CE1 : « ' + m + ' » n’est pas dans lexique-ce1.txt'); }); };
