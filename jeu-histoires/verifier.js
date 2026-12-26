// Contrôle des histoires : node verifier.js
// On vérifie que chaque histoire a ses images, que chaque question a une seule bonne réponse,
// que la typographie est propre, et que les histoires de l'atelier s'accordent dans toutes les combinaisons.
'use strict';
var H = require('./grands.js'), D = require('./dessins.js'), erreurs = 0, total = 0;
function dire(ok, quoi, detail) { total++; if (!ok) erreurs++; if (!ok || process.argv.indexOf('-v') > 0) console.log((ok ? '  ok   ' : '  FAUX ') + quoi + (detail ? ' : ' + detail : '')); }
function unique(t) { return new Set(t).size === t.length; }
var HUMEURS = D.listes.humeurs, LISTES = D.listes;

/* ---------- Les images ---------- */
function scene(s) {
  if (!s || LISTES.lieux.indexOf(s.l) < 0) return 'lieu inconnu';
  if (s.c && ['jour', 'soir', 'nuit', 'pluie'].indexOf(s.c) < 0) return 'ciel inconnu';
  var p = (s.a || []).filter(function (a) { return LISTES.persos.indexOf(a[0]) < 0 || HUMEURS.indexOf(a[4]) < 0 || !(a[1] >= 0 && a[1] <= 400 && a[2] > 0 && a[2] <= 300); });
  if (p.length) return 'personnage, humeur ou place inconnus : ' + p[0][0];
  var o = (s.o || []).filter(function (x) { return LISTES.objets.indexOf(x[0]) < 0; });
  if (o.length) return 'objet inconnu : ' + o[0][0];
  if (D.scene(s).indexOf('undefined') >= 0 || D.scene(s).indexOf('NaN') >= 0) return 'dessin cassé';
  return '';
}
var persosDe = function (s) { return (s.a || []).map(function (a) { return a[0]; }); };

/* ---------- La typographie (textes tapés avec des espaces et des apostrophes simples) ---------- */
function typo(t) {
  if (typeof t !== 'string' || !t.trim()) return 'texte vide';
  if (/ {2}|^ | $| \n|\n /.test(t)) return 'espace en trop';
  if (/[’`]|\.\.\.|"/.test(t)) return 'apostrophe courbe, guillemet droit ou trois points tapés à la main';
  if (/[^ \n«—][?!;:»]/.test(t.replace(/[?!…][?!]/g, 'x!').replace(/…[?!]/g, ''))) return 'il manque une espace avant ? ! ; : »';
  if (/ [,.…)]/.test(t) || /[,;:](?![ \n]|$)/.test(t) || /[.?!…](?![ \n»]|$)/.test(t)) return 'espace mal placée autour de la ponctuation';
  if (/«(?! )|(?<! )»|—(?! )/.test(t)) return 'espace manquante après « ou — , ou avant »';
  if ((t.match(/«/g) || []).length !== (t.match(/»/g) || []).length) return 'guillemets non refermés';
  return '';
}
function phrase(t) { return typo(t) || (/^[—« ]*[A-ZÀÂÉÈÊÎÔÛÇ]/.test(t) ? '' : 'pas de majuscule au début') || (/[.!?…»]$/.test(t) ? '' : 'pas de ponctuation à la fin'); }
// Élisions et contractions oubliées : « de un », « que il », « à le »…
function elisions(t) {
  var m = t.match(/(^|[\s'«(])(de|le|la|que|ne|se|me|te|je|ce|jusque|parce que)\s+[aàâeéèêiîoôuûAÀÂEÉÈÊIÎOÔUÛ]/) || t.match(/(^|\s)(si il|si ils|à le|à les|de le|de les)\s/i);
  return m ? 'élision ou contraction oubliée : « ' + m[0].trim() + ' »' : '';
}

/* ---------- 4 ans ---------- */
H.LIVRES['4'].forEach(function (h) {
  var n = h.pages.length, r = '', tous = [];
  h.pages.forEach(function (p) { r = r || scene(p.s) || phrase(p.t) || elisions(p.t); tous = tous.concat(persosDe(p.s)); });
  dire(!r && (n === 3 || n === 4), h.id + ' : ' + n + ' pages illustrées', r);
  dire(!phrase(h.titre.replace(/$/, '.')), h.id + ' : titre', phrase(h.titre + '.'));
  dire(unique(h.pages.map(function (p) { return JSON.stringify(p.s); })), h.id + ' : images toutes différentes (pour les remettre en ordre)');
  // la suite : deux images, une seule est la vraie fin
  r = scene(h.suite.faux) || phrase(h.suite.q);
  if (!r && h.pages.some(function (p) { return JSON.stringify(p.s) === JSON.stringify(h.suite.faux); })) r = 'la fausse suite est une image de l\'histoire';
  dire(!r, h.id + ' : deviner la suite', r);
  // qui ? un seul bon personnage, présent dans l'histoire
  var q = h.qui, choix = [q.bon].concat(q.autres);
  r = phrase(q.q) || (choix.every(function (c) { return H.PERSOS[c] && LISTES.persos.indexOf(c) >= 0; }) ? '' : 'personnage inconnu') || (unique(choix) && choix.length === 3 ? '' : 'il faut trois personnages différents') || (tous.indexOf(q.bon) >= 0 ? '' : 'le bon personnage n\'est pas dans l\'histoire');
  dire(!r, h.id + ' : qui a fait quoi', r);
  // l'émotion : celle que le personnage montre sur l'image
  var e = h.emotion, page = h.pages[e.page], acteur = page && page.s.a.filter(function (a) { return a[0] === e.qui; })[0], hs = [e.bon].concat(e.autres);
  r = phrase(e.q) || (acteur ? '' : 'personnage absent de l\'image') || (acteur[4] === e.bon ? '' : 'l\'image montre « ' + acteur[4] + ' », pas « ' + e.bon + ' »') || (unique(hs) && hs.length === 3 && hs.every(function (x) { return H.HUMEURS[x]; }) ? '' : 'il faut trois humeurs différentes et connues') ||
    (e.q.indexOf(H.PERSOS[e.qui].nom) >= 0 ? '' : 'la question ne nomme pas le personnage');
  dire(!r, h.id + ' : émotion', r);
  // l'intrus : un autre lieu et d'autres personnages, pour qu'aucun doute ne soit possible
  var i = h.intrus;
  r = scene(i) || (h.pages.some(function (p) { return p.s.l === i.l; }) ? 'même lieu que l\'histoire' : '') || (persosDe(i).some(function (p) { return tous.indexOf(p) >= 0; }) ? 'un personnage de l\'histoire est sur l\'image intruse' : '');
  dire(!r, h.id + ' : image intruse', r);
});

/* ---------- 7 ans ---------- */
var TYPES = ['qui', 'ou', 'quand', 'pourquoi', 'quoi', 'devine'];
H.LIVRES['7'].forEach(function (h) {
  var r = '', texte = h.pages.map(function (p) { return p.t; }).join(' ');
  h.pages.forEach(function (p) { p.t.split('\n').forEach(function (l) { r = r || phrase(l) || elisions(l); }); r = r || scene(p.s); });
  dire(!r && h.pages.length === 4, h.id + ' : 4 pages illustrées (début, milieu, milieu, fin)', r);
  dire(unique(h.pages.map(function (p) { return JSON.stringify(p.s); })), h.id + ' : images toutes différentes');
  // questions : trois réponses différentes, la bonne en premier ; aucune mauvaise réponse n'est écrite telle quelle dans le texte
  r = '';
  h.questions.forEach(function (q) {
    r = r || (TYPES.indexOf(q.type) >= 0 ? '' : 'type inconnu') || phrase(q.q) || (/ \?$/.test(q.q) ? '' : 'une question finit par « ? »') || (q.r.length === 3 && unique(q.r.map(function (x) { return x.toLowerCase(); })) ? '' : 'il faut trois réponses différentes') ||
      q.r.map(function (x) { return typo(x) || elisions(x) || (/^[A-ZÀÉ]/.test(x) ? '' : 'réponse sans majuscule') || (/[.!?]$/.test(x) ? 'réponse avec un point final' : ''); }).filter(Boolean)[0] || '';
  });
  dire(!r && h.questions.length >= 4, h.id + ' : ' + h.questions.length + ' questions à une seule bonne réponse', r);
  dire(h.questions.some(function (q) { return q.type === 'devine'; }) && new Set(h.questions.map(function (q) { return q.type; })).size >= 3, h.id + ' : des questions variées, dont une à deviner');
  // vrai ou faux
  r = h.vf.map(function (v) { return phrase(v[0]) || elisions(v[0]) || (typeof v[1] === 'boolean' ? '' : 'ni vrai ni faux'); }).filter(Boolean)[0] || '';
  var vrais = h.vf.filter(function (v) { return v[1]; }).length;
  dire(!r && h.vf.length === 4 && vrais >= 1 && vrais <= 3 && unique(h.vf.map(function (v) { return v[0]; })), h.id + ' : vrai ou faux (des vrais et des faux)', r);
  // phrases à remettre en ordre
  r = h.ordre.map(function (p) { return phrase(p) || elisions(p); }).filter(Boolean)[0] || '';
  dire(!r && h.ordre.length === 4 && unique(h.ordre), h.id + ' : quatre phrases à ordonner', r);
  // mots de liaison : chaque trou a trois mots différents, le bon en premier ; la phrase complétée est propre
  var trous = h.liaison.match(/\{[^}]+\}/g) || [], plein = h.liaison.replace(/\{([^|}]+)[^}]*\}/g, '$1');
  r = trous.map(function (t) { var m = t.slice(1, -1).split('|'); return m.length === 3 && unique(m.map(function (x) { return x.toLowerCase(); })) ? '' : 'trou mal formé ' + t; }).filter(Boolean)[0] || phrase(plein) || elisions(plein);
  h.liaison.split(/\{[^}]+\}/).forEach(function (bout, k) { // un trou en début de phrase porte une majuscule, sinon une minuscule
    if (k >= trous.length) return; var debut = k === 0 ? !bout : /[.!?] $/.test(bout), mots = trous[k].slice(1, -1).split('|');
    if (mots.some(function (m) { return (m.charAt(0) === m.charAt(0).toUpperCase()) !== debut; })) r = r || 'majuscule mal placée dans ' + trous[k];
  });
  dire(!r && trous.length === 3, h.id + ' : trois mots de liaison', r);
  // ponctuation : la même phrase avec . ? ! ; la situation dit laquelle choisir
  r = h.ponct.map(function (p) {
    return phrase(p.qui) || typo(p.base) || elisions(p.base) || (/[.?!…]$/.test(p.base) ? 'la phrase de base ne doit pas finir par un signe' : '') || (['.', '?', '!'].indexOf(p.bon) >= 0 ? '' : 'signe inconnu') ||
      (p.bon === '?' && !/question|demande/.test(p.qui) ? 'la situation n\'annonce pas une question' : '') || (p.bon === '!' && !/cri/.test(p.qui) ? 'la situation n\'annonce pas un cri' : '') || (p.bon === '.' && !/calme|tout bas/.test(p.qui) ? 'la situation n\'annonce pas une voix calme' : '') ||
      (p.bon !== '?' && /question|demande/.test(p.qui) || p.bon !== '!' && /cri(?!er\b)/.test(p.qui) ? 'la situation annonce deux signes' : '');
  }).filter(Boolean)[0] || '';
  dire(!r && h.ponct.length === 2 && h.ponct[0].bon !== h.ponct[1].bon, h.id + ' : ponctuation', r);
  // le titre
  r = [h.titre].concat(h.autres).map(function (t) { return typo(t) || elisions(t) || (/^[A-ZÀÉ]/.test(t) ? '' : 'titre sans majuscule') || (/\.$/.test(t) ? 'titre avec un point' : ''); }).filter(Boolean)[0] || '';
  dire(!r && h.autres.length === 2 && unique([h.titre].concat(h.autres)), h.id + ' : trois titres, un seul bon', r);
  dire(texte.split(/\s+/).length >= 35 && texte.split(/\s+/).length <= 110, h.id + ' : longueur du texte (' + texte.split(/\s+/).length + ' mots)');
});
/* ---------- La série difficile ---------- */
H.LIVRES['9'].forEach(function (h) {
  var r = '', texte = h.pages.map(function (p) { return p.t; }).join('\n'), acteurs = [];
  function net(t, fin) { return (fin ? phrase(t) : typo(t)) || elisions(t); }
  h.pages.forEach(function (p) { p.t.split('\n').forEach(function (l) { r = r || net(l, true); }); r = r || scene(p.s); acteurs = acteurs.concat(persosDe(p.s)); });
  dire(!r && h.pages.length === 4 && unique(h.pages.map(function (p) { return JSON.stringify(p.s); })), h.id + ' : 4 pages illustrées', r);
  var n = texte.split(/\s+/).length; dire(n >= 130 && n <= 260, h.id + ' : longueur du texte (' + n + ' mots)');
  r = h.questions.map(function (q) { return (TYPES.indexOf(q.type) >= 0 ? '' : 'type inconnu') || net(q.q, true) || (/ \?$/.test(q.q) ? '' : 'sans point d\'interrogation') || (q.r.length === 3 && unique(q.r) ? '' : 'il faut trois réponses') || q.r.map(function (x) { return net(x) || (/^[A-ZÀÉ]/.test(x) && !/[.!?]$/.test(x) ? '' : 'réponse mal écrite : ' + x); }).filter(Boolean)[0]; }).filter(Boolean)[0] || '';
  dire(!r && h.questions.length === 4 && h.questions.filter(function (q) { return q.type === 'devine'; }).length >= 2, h.id + ' : quatre questions, dont deux à déduire', r);
  r = h.preuves.map(function (q) { return net(q.q, true) || (q.r.length === 3 && unique(q.r) ? '' : 'il faut trois phrases') || q.r.map(function (x) { return texte.indexOf(x) >= 0 ? phrase(x) : 'phrase absente du texte : ' + x; }).filter(Boolean)[0]; }).filter(Boolean)[0] || '';
  dire(!r && h.preuves.length === 2, h.id + ' : les preuves sont des phrases du texte', r);
  r = h.mots.map(function (m) { return net(m[1], true) || (m.length === 5 && unique(m.slice(2)) ? '' : 'il faut trois sens') || (texte.toLowerCase().indexOf(m[0]) >= 0 ? '' : 'mot absent du texte : ' + m[0]) || (m[1].toLowerCase().indexOf(m[0].replace(/^une /, '')) >= 0 ? '' : 'mot absent de sa phrase : ' + m[0]) || m.slice(2).map(function (x) { return net(x) || (/^[A-ZÀÉ]/.test(x) ? '' : 'sens sans majuscule'); }).filter(Boolean)[0]; }).filter(Boolean)[0] || '';
  dire(!r && h.mots.length === 2, h.id + ' : deux mots compris par leur phrase', r);
  r = h.pensees.map(function (p) { var c = [p.bon].concat(p.autres); return net(p.t, true) || (c.length === 3 && unique(c) && c.every(function (x) { return H.PERSOS[x]; }) ? '' : 'personnage inconnu') || (acteurs.indexOf(p.bon) >= 0 ? '' : 'personnage absent de l\'histoire'); }).filter(Boolean)[0] || '';
  dire(!r && h.pensees.length >= 1, h.id + ' : à qui est cette pensée', r);
  r = h.ordre.map(function (p) { return net(p, true); }).filter(Boolean)[0] || ''; dire(!r && h.ordre.length === 4 && unique(h.ordre), h.id + ' : quatre moments à ordonner', r);
  var trous = h.liaison.match(/\{[^}]+\}/g) || [], plein = h.liaison.replace(/\{([^|}]+)[^}]*\}/g, '$1');
  r = trous.map(function (t) { var m = t.slice(1, -1).split('|'); return m.length === 3 && unique(m) ? '' : 'trou mal formé ' + t; }).filter(Boolean)[0] || net(plein, true);
  h.liaison.split(/\{[^}]+\}/).forEach(function (bout, k) { if (k >= trous.length) return; var debut = k === 0 ? !bout : /[.!?] $/.test(bout); if (trous[k].slice(1, -1).split('|').some(function (m) { return (m.charAt(0) === m.charAt(0).toUpperCase()) !== debut; })) r = r || 'majuscule mal placée dans ' + trous[k]; });
  dire(!r && trous.length === 3, h.id + ' : trois mots de liaison', r);
  r = h.resume.map(function (t) { return net(t, true); }).filter(Boolean)[0] || ''; dire(!r && h.resume.length === 3 && unique(h.resume), h.id + ' : trois résumés', r);
  var l = h.resume.map(function (t) { return t.length; }); dire(l[0] <= Math.max(l[1], l[2]) * 1.45, h.id + ' : le bon résumé ne se voit pas à sa longueur', l.join(', '));
  dire(!net(h.titre), h.id + ' : titre', net(h.titre));
});
var titres = H.LIVRES['4'].concat(H.LIVRES['7'], H.LIVRES['9']).map(function (h) { return h.titre; }), ids = H.LIVRES['4'].concat(H.LIVRES['7'], H.LIVRES['9']).map(function (h) { return h.id; });
dire(unique(titres) && unique(ids) && titres.length === 18, 'dix-huit histoires, dix-huit titres différents');

/* ---------- L'atelier ---------- */
// Les seules formes variables permises. Héros : masculin|féminin. Ami : singulier|pluriel, ou les quatre formes.
var ACCORDS = {
  h: ['il|elle', 'Il|Elle', 'lui|elle', 'de lui|d\'elle', 'inquiet|inquiète', 'rassuré|rassurée', 'affamé|affamée', 'perdu|perdue', 'petit|petite', 'passé|passée', 'content|contente', 'fatigué|fatiguée', 'heureux|heureuse'],
  a: ['passe|passent', 'regarde|regardent', 'retrouve|retrouvent', 'montre|montrent', 'partage|partagent', 'indique|indiquent', 'pousse|poussent', 'joue|jouent', 'se régale|se régalent', 'son|leur', 'je vais|nous allons',
    'dit-il|dit-elle|disent-ils|disent-elles', 'son nouvel ami|sa nouvelle amie|ses nouveaux amis|ses nouvelles amies']
};
// Hors des accolades, aucun mot qui dépende du genre ou du nombre ne doit traîner.
var VARIABLES = /(^|[^a-zà-ÿ'-])(il|elle|ils|elles|inquiet|inquiète|rassurée?|affamée?|perdue?|petite?|passée?|contente?|fatiguée?|heureux|heureuse|seule?|amie?s?|regardent|retrouvent|montrent|partagent|indiquent|poussent|jouent|passent|disent)(?![a-zà-ÿ-])/i;
var modeles = [];
Object.keys(H.MODELES).forEach(function (k) { modeles.push(['modèle ' + k, H.MODELES[k]]); });
H.PROBLEMES.forEach(function (p) { ['t7', 'aide', 't4a', 't4b'].forEach(function (k) { modeles.push(['problème ' + p.id + '.' + k, p[k]]); }); });
H.FINS.forEach(function (f) { ['t7', 't4'].forEach(function (k) { modeles.push(['fin ' + f.id + '.' + k, f[k]]); }); });
modeles.forEach(function (m) {
  var r = '', nu = m[1].replace(/\{[^}]+\}/g, 'X'), pour4 = /4|t4a|t4b/.test(m[0].split('.').pop()) || /4$/.test(m[0]);
  (m[1].match(/\{[^}]+\}/g) || []).forEach(function (t) {
    var x = t.slice(1, -1), deux = x.indexOf(':');
    if (deux > 0) { if ((ACCORDS[x.slice(0, deux)] || []).indexOf(x.slice(deux + 1)) < 0) r = r || 'accord inconnu ' + t; }
    else if (['h', 'h.quoi', 'l.ou', 'l.coin', 'l.abri', 'a.un', 'a.le', 'A.le', 'A.un'].indexOf(x) < 0) r = r || 'champ inconnu ' + t;
    if (pour4 && /^[aA]/.test(x)) r = r || 'pas d\'ami dans les histoires des 4 ans : ' + t;
  });
  if (VARIABLES.test(nu)) r = r || 'mot variable hors accolades : « ' + nu.match(VARIABLES)[2] + ' »';
  dire(!r, m[0], r);
});
// Les cartes elles-mêmes
var r0 = '';
H.HEROS.forEach(function (h) { if (!(h.g === 'm' ? /^un /.test(h.quoi) : h.g === 'f' && /^une /.test(h.quoi)) || !H.PERSOS[h.q] || H.PERSOS[h.q].g !== h.g || H.PERSOS[h.q].nom !== h.nom) r0 = r0 || h.id; });
dire(!r0, 'héros : genre, nom et présentation cohérents', r0);
r0 = '';
H.AIDES.forEach(function (a) {
  var ok = a.n === 1 ? (a.g === 'm' ? /^un /.test(a.un) && /^(le |l')/.test(a.le) : /^une /.test(a.un) && /^(la |l')/.test(a.le)) : /^(deux|trois|quatre) /.test(a.un) && /^les /.test(a.le) && /s$/.test(a.un);
  if (!ok || LISTES.persos.indexOf(a.q) < 0 || ['m', 'f'].indexOf(a.g) < 0) r0 = r0 || a.id;
});
dire(!r0, 'amis : genre, nombre et articles cohérents', r0);
dire(H.AIDES.some(function (a) { return a.g === 'm' && a.n === 1; }) && H.AIDES.some(function (a) { return a.g === 'f' && a.n === 1; }) && H.AIDES.some(function (a) { return a.g === 'm' && a.n > 1; }) && H.AIDES.some(function (a) { return a.g === 'f' && a.n > 1; }), 'amis : masculin et féminin, singulier et pluriel');
r0 = ''; H.LIEUX.forEach(function (l) { if (LISTES.lieux.indexOf(l.l) < 0 || !l.ou || !l.coin || !l.abri) r0 = r0 || l.id; });
dire(!r0, 'lieux complets', r0);
[H.HEROS, H.LIEUX, H.PROBLEMES, H.AIDES, H.FINS].forEach(function (t) { dire(unique(t.map(function (c) { return c.id; })) && unique(t.map(function (c) { return c.carte; })) && t.every(function (c) { return !typo(c.carte); }), 'cartes « ' + t[0].carte + ' »… : noms uniques et propres'); });

// Toutes les combinaisons : le texte est propre et chaque mot variable porte la bonne forme.
var combis = 0, pb = {};
function noter(quoi, ou) { if (!pb[quoi]) pb[quoi] = ou; }
['4', '7'].forEach(function (age) {
  H.HEROS.forEach(function (h) { H.LIEUX.forEach(function (l) { H.PROBLEMES.forEach(function (p) { H.FINS.forEach(function (f) {
    (age === '7' ? H.AIDES : [null]).forEach(function (a) {
      combis++;
      var ou = [age, h.id, l.id, p.id, a ? a.id : '-', f.id].join('/'), c = H.composer(age, { h: h.id, l: l.id, p: p.id, f: f.id, a: a && a.id });
      if (!c || c.pages.length !== 4) return noter('histoire non assemblée', ou);
      if (typo(c.titre) || elisions(c.titre) || !/^[A-ZÉ]/.test(c.titre)) noter('titre : ' + (typo(c.titre) || elisions(c.titre) || 'majuscule'), ou + ' « ' + c.titre + ' »');
      c.pages.forEach(function (pg) {
        var s = scene(pg.s); if (s) noter('image : ' + s, ou);
        if (/[{}|]|undefined|null/.test(pg.t)) noter('accolade ou champ vide dans le texte', ou);
        pg.t.split('\n').forEach(function (ligne) { var x = phrase(ligne) || elisions(ligne); if (x) noter(x, ou + ' « ' + ligne + ' »'); });
        if (pg.s.a[0][0] !== h.q) noter('le héros n\'est pas sur l\'image', ou);
      });
      // accords : on réécrit chaque modèle en marquant les mots variables, puis on compare à la forme attendue
      var attendu = function (mots, qui) { return qui === 'h' ? mots[h.g === 'f' ? 1 : 0] : mots.length === 4 ? mots[(a.n > 1 ? 2 : 0) + (a.g === 'f' ? 1 : 0)] : mots[a.n > 1 ? 1 : 0]; };
      modeles.forEach(function (m) {
        if (!a && /\{[aA]/.test(m[1])) return;
        var tags = m[1].match(/\{[^}]+:[^}]+\}/g) || [], k = 0;
        H.ecrire(m[1], h, l, a, function (mot) { var t = tags[k++].slice(1, -1), deux = t.indexOf(':'); if (mot !== attendu(t.slice(deux + 1).split('|'), t.charAt(0))) noter('accord faux dans ' + m[0], ou + ' : ' + mot); return mot; });
      });
      // et un contrôle indépendant : aucun pronom du mauvais genre pour le héros dans les pages où il est seul
      var seul = age === '4' ? c.pages.map(function (pg) { return pg.t; }).join(' ') : c.pages[0].t + ' ' + c.pages[1].t;
      if (new RegExp('(^|[^a-zà-ÿ\'-])' + (h.g === 'f' ? 'ils?' : 'elles?') + '(?![a-zà-ÿ-])', 'i').test(seul)) noter('pronom du mauvais genre pour le héros', ou);
      if (age === '7') {
        var aide = c.pages[2].t, pluriel = /(passent|disent)/.test(aide), fem = /dit-elle|disent-elles/.test(aide);
        if (pluriel !== (a.n > 1) || fem !== (a.g === 'f')) noter('l\'ami est mal accordé', ou);
        if (aide.indexOf(a.un) < 0) noter('l\'ami n\'est pas présenté', ou);
      }
    });
  }); }); }); });
});
Object.keys(pb).forEach(function (k) { dire(false, k, pb[k]); });
dire(!Object.keys(pb).length, combis + ' histoires d\'atelier assemblées et accordées (toutes les combinaisons, 4 ans et 7 ans)');

console.log(erreurs ? '\n' + erreurs + ' problème(s) sur ' + total + ' contrôles.' : '\nTout est bon : ' + total + ' contrôles.');
process.exit(erreurs ? 1 : 0);
